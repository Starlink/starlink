#!/usr/bin/env python3
"""Test the files that KAPPA writes on each graphics device.

Usage:
    python3 -I filedevice_test.py --starlink DIR [-v] [FileDeviceTest.NAME ...]
    python3 -I filedevice_test.py --record DIR

DIR is an installed Starlink that has KAPPA and PSMERGE.  The first form tests
the plots of that Starlink.  The second makes the file that the tests compare
places and image sizes with, filedevice_baseline.json beside this script, and
is meant for a Starlink whose PGPLOT is Tim Pearson's.

Only the standard library is needed.  Ghostscript, Poppler and Fontconfig read
the plots, and a test is skipped if a program that it needs is missing.

Every command runs with its own home directory, parameter files and graphics
database, all of them temporary.
"""

from __future__ import annotations

import argparse
import base64
import functools
import json
import os
import re
import resource
import shutil
import signal
import struct
import subprocess
import sys
import tempfile
import unittest
import zlib
from collections.abc import Callable
from pathlib import Path
from typing import Any, ClassVar, NamedTuple, TypeVar
from xml.etree import ElementTree

BASELINE = Path(__file__).resolve().with_name("filedevice_baseline.json")

# Seconds that one command may take.
TIME_LIMIT = 60

# The environment variables that a command gets from the caller as they are.
KEPT_VARIABLES = ("PATH", "LANG", "TMPDIR")

# The devices whose layout is compared with the baseline, and the pictures on
# them: the whole page, and one in each corner.
LAYOUT_DEVICES = ("ps_l", "ps_p", "pscol_l", "pscol_p", "epsf_l", "epsfcol_l")
LAYOUT_PICTURES = {
    "page": ("mode=cc", "fraction=1.0"),
    "bottom left": ("mode=bl", "fraction=0.3"),
    "bottom right": ("mode=br", "fraction=0.3"),
    "top left": ("mode=tl", "fraction=0.3"),
    "top right": ("mode=tr", "fraction=0.3"),
}

# A picture that encloses a plot and its labels on a landscape page, and is at
# a different distance from each edge.
FRAME = ("mode=xy", "lbound=[0.1,0.05]", "ubound=[1.3,0.93]")

# The width and height of the large image.
LARGE = 3000

# A device of each type, the default name of its file, and how the file starts.
FILE_DEVICES = (
    ("ps_l", "pgplot.ps", b"%!PS-Adobe-"),
    ("pscol_l", "pgplot.ps", b"%!PS-Adobe-"),
    ("epsf_l", "pgplot.ps", b"%!PS-Adobe-"),
    ("epsfcol_l", "pgplot.ps", b"%!PS-Adobe-"),
    ("aps_l", "pgplot.ps", b"%!PS-Adobe-"),
    ("apscol_l", "pgplot.ps", b"%!PS-Adobe-"),
    ("pdf_l", "pgplot.pdf", b"%PDF-"),
    ("svg_l", "pgplot.svg", b"<?xml "),
    ("png", "pgplot.png", b"\x89PNG\r\n"),
    ("tpng", "pgplot.png", b"\x89PNG\r\n"),
)

# The devices that add a plot to those that are in the file.
ACCUMULATING_DEVICES = {"aps_l", "apscol_l"}

# Commands that open the device and draw nothing.
COMMANDS_WITHOUT_A_PLOT = (
    ("gdset",),
    ("gdstate",),
    ("picdef", "mode=cc", "outline=no"),
    ("piclabel", "label=here"),
    ("picsel", "label=here"),
    ("piclist", "picnum=1"),
)

NEW_DEVICES = {"pdf_l", "pdf_p", "svg_l", "svg_p"}
REMOVED_DEVICES = {
    "gif_l",
    "gif_p",
    "hpgl2",
    "hpgl_l",
    "hpgl_p",
    "tek_4010",
    "tek_4107",
    "wd_l",
    "wd_p",
    "xterm",
}

WINDOW_DEVICES = {"xserve", "xwindows", "x2windows", "x3windows", "x4windows"}

# Points in the units that an SVG file can give its size in.
SVG_UNITS = {"": 0.75, "px": 0.75, "pt": 1.0, "in": 72.0}

Test = TypeVar("Test", bound=Callable[..., None])


class CommandFailure(AssertionError):
    """A command ended with an error, or took too long."""


class Size(NamedTuple):
    """The width and height of a page or an image."""

    width: float
    height: float


class Box(NamedTuple):
    """The smallest box around the marks on a page, in points."""

    left: float
    bottom: float
    right: float
    top: float


class Page(NamedTuple):
    """A page as Ghostscript draws it, with three bytes for each pixel."""

    width: int
    height: int
    pixels: bytes

    def is_gray(self) -> bool:
        """Say whether every pixel has equal red, green and blue."""
        red, green, blue = (self.pixels[i::3] for i in range(3))
        return red == green == blue

    def is_blank(self) -> bool:
        """Say whether every pixel is white."""
        return self.pixels.count(255) == len(self.pixels)

    def has_image(self) -> bool:
        """Say whether there is an image on the page.

        Lines and text are drawn without smoothing, so they have only the few
        levels of the colors that they are drawn in.
        """
        return len(set(self.pixels[1::3])) > 64

    def difference(self, other: Page) -> int:
        """Count the pixels that are not the same in another page."""
        if (self.width, self.height) != (other.width, other.height):
            raise ValueError("the pages have different sizes")
        return sum(
            self.pixels[i : i + 3] != other.pixels[i : i + 3]
            for i in range(0, len(self.pixels), 3)
        )


class Session:
    """A directory for plots, with the state that Starlink keeps for a user."""

    def __init__(self, starlink: Path, root: Path) -> None:
        self.starlink = starlink
        self.root = root
        self.plots = root / "plots"
        home = root / "home"
        for directory in (self.plots, home):
            directory.mkdir(parents=True)
        self.environment = {
            name: os.environ[name] for name in KEPT_VARIABLES if name in os.environ
        }
        self.environment.update(
            HOME=str(home),
            ADAM_USER=str(home),
            AGI_USER=str(home),
            HDS_SCRATCH=str(home),
            LD_LIBRARY_PATH=library_path(starlink),
            ADAM_NOPROMPT="1",
            ADAM_EXIT="1",
            STARLINK_DIR=str(starlink),
            KAPPA_DIR=str(starlink / "bin" / "kappa"),
            PGPLOT_DIR=str(starlink / "bin"),
        )

    def execute(
        self, *command: str, size_limit: int | None = None
    ) -> subprocess.CompletedProcess[bytes]:
        """Run a command in the directory of the plots, whatever its result.

        It cannot write more than size_limit bytes to any file, as on a disk
        that has no more room.
        """
        prepare = None
        if size_limit is not None:
            prepare = functools.partial(limit_files, size_limit)
        try:
            return subprocess.run(
                command,
                cwd=self.plots,
                env=self.environment,
                stdin=subprocess.DEVNULL,
                capture_output=True,
                timeout=TIME_LIMIT,
                check=False,
                preexec_fn=prepare,
            )
        except subprocess.TimeoutExpired:
            raise CommandFailure(
                f"took more than {TIME_LIMIT} seconds: {' '.join(command)}"
            ) from None

    def run(self, *command: str) -> bytes:
        """Run a command that must succeed, and return what it prints."""
        result = self.execute(*command)
        if result.returncode != 0:
            raise CommandFailure(
                f"exit {result.returncode}: {' '.join(command)}\n{messages(result)}"
            )
        return result.stdout

    def kappa(self, task: str, *parameters: str) -> str:
        """Run a KAPPA task that must succeed, and return what it prints."""
        return self.run(self.kappa_path(task), *parameters).decode()

    def kappa_error(
        self, task: str, *parameters: str, size_limit: int | None = None
    ) -> str:
        """Run a KAPPA task that must fail, and return its messages."""
        result = self.execute(self.kappa_path(task), *parameters, size_limit=size_limit)
        # The status is 1 after an error.  After a crash it is the number of the
        # signal, as a task handles the signal itself, or the number negated.
        if result.returncode != 1:
            raise CommandFailure(
                f"exit {result.returncode} instead of an error: "
                f"{task} {' '.join(parameters)}\n{messages(result)}"
            )
        return messages(result)

    def kappa_path(self, task: str) -> str:
        """Return the path of a KAPPA task."""
        return str(self.starlink / "bin" / "kappa" / task)

    def outline(self, device: str, *picture: str) -> None:
        """Draw the outline of a new picture of the graphics database."""
        self.kappa("picdef", *picture, "outline=yes", f"device={device}")

    def display(self, device: str, *parameters: str) -> None:
        """Draw KAPPA's image of M31, which has sky coordinates."""
        self.kappa(
            "display",
            f"in={self.m31()}",
            "mode=percentiles",
            "percentiles=[5,95]",
            f"device={device}",
            *parameters,
        )

    def contour(self, device: str) -> None:
        """Draw contours of M31 over the plot that is there."""
        self.kappa(
            "contour",
            f"ndf={self.m31()}",
            "clear=no",
            "mode=percentiles",
            "percentiles=[80,95,99]",
            f"device={device}",
        )

    def m31(self) -> str:
        """Return the name of a copy of KAPPA's image of M31."""
        copy = self.root / "m31.sdf"
        if not copy.exists():
            shutil.copyfile(self.kappa_path("m31.sdf"), copy)
        return "../m31"

    def noise(self) -> str:
        """Return the name of an image of random numbers from 0 to 1000."""
        if not (self.root / "noise.sdf").exists():
            self.kappa(
                "creframe",
                "out=../noise",
                "mode=rl",
                "low=0",
                "high=1000",
                "lbound=[1,1]",
                "ubound=[1000,1000]",
            )
        return "../noise"

    def display_large(self, device: str, *parameters: str) -> None:
        """Draw an image of LARGE by LARGE pixels."""
        if not (self.root / "large.sdf").exists():
            self.kappa(
                "creframe",
                "out=../large",
                "mode=ra",
                "low=0",
                "high=1000",
                "dirn=1",
                "lbound=[1,1]",
                f"ubound=[{LARGE},{LARGE}]",
            )
        self.kappa(
            "display",
            "in=../large",
            "mode=scale",
            "low=0",
            "high=1000",
            f"device={device}",
            *parameters,
        )

    def files(self) -> set[str]:
        """Return the names of the files that the commands wrote."""
        return {path.name for path in self.plots.iterdir()}

    def box(self, name: str) -> Box:
        """Return the box around the marks on the only page of a file."""
        result = self.execute("gs", "-q", "-dBATCH", "-dNOPAUSE", "-sDEVICE=bbox", name)
        text = messages(result)
        boxes = re.findall(r"%%HiResBoundingBox: (\S+) (\S+) (\S+) (\S+)", text)
        if result.returncode != 0 or len(boxes) != 1:
            raise CommandFailure(f"{len(boxes)} pages in {name}\n{text}")
        return Box(*(round(float(edge), 2) for edge in boxes[0]))

    def pages(self, name: str) -> list[Page]:
        """Return the pages of a PostScript or PDF file, at 72 dots per inch."""
        directory = Path(tempfile.mkdtemp(dir=self.root))
        output = directory / "%03d.ppm"
        self.run("gs", "-q", "-sDEVICE=ppmraw", "-r72", "-o", str(output), name)
        return [read_ppm(path) for path in sorted(directory.iterdir())]

    def page(self, name: str) -> Page:
        """Return the only page of a PostScript or PDF file."""
        pages = self.pages(name)
        if len(pages) != 1:
            raise AssertionError(f"{len(pages)} pages in {name}")
        return pages[0]

    def pdf_page_size(self, name: str) -> Size:
        """Return the size in points of the only page of a PDF file."""
        text = self.run("pdfinfo", name).decode()
        pages = re.search(r"^Pages: +(\d+)$", text, re.MULTILINE)
        size = re.search(r"^Page size: +(\S+) x (\S+) pts", text, re.MULTILINE)
        if pages is None or size is None or pages[1] != "1":
            raise AssertionError(f"{name} does not have one page:\n{text}")
        return Size(float(size[1]), float(size[2]))

    def image_sizes(self, name: str) -> list[Size]:
        """Return the size in pixels of each image in a file."""
        path = self.plots / name
        if path.suffix == ".ps":
            return ps_image_sizes(path)
        if path.suffix == ".svg":
            return svg_image_sizes(path)
        lines = self.run("pdfimages", "-list", name).decode().splitlines()
        columns = lines[0].split()
        width, height = columns.index("width"), columns.index("height")
        # The second line is a rule.
        return [
            Size(int(fields[width]), int(fields[height]))
            for fields in (line.split() for line in lines[2:])
        ]


def library_path(starlink: Path) -> str:
    """Return where Linux looks for the libraries of a Starlink's programs.

    Its own directory comes first, which a Starlink that has been moved needs.
    The caller's directories follow, as they can have the run-time libraries of
    a compiler.  Those of a Starlink, which all have the library EMS, are left
    out: the programs could find a library there that their own Starlink lacks.
    """
    directories = os.environ.get("LD_LIBRARY_PATH", "").split(":")
    kept = [
        name for name in directories if name and not list(Path(name).glob("libems.*"))
    ]
    return ":".join([str(starlink / "lib"), *kept])


def limit_files(size: int) -> None:
    """Limit the size of the files that this process can write.

    A write beyond the limit is an error, and also sends a signal that ends the
    process.  The signal is blocked, as the run-time library of gfortran sets a
    handler for it even if it is ignored.
    """
    signal.pthread_sigmask(signal.SIG_BLOCK, {signal.SIGXFSZ})
    hard_limit = resource.getrlimit(resource.RLIMIT_FSIZE)[1]
    resource.setrlimit(resource.RLIMIT_FSIZE, (size, hard_limit))


def messages(result: subprocess.CompletedProcess[bytes]) -> str:
    """Return all that a command prints, with its long lines joined again."""
    text = (result.stdout + result.stderr).decode(errors="replace")
    return re.sub(r"\n!? {5,}", " ", text)


def read_ppm(path: Path) -> Page:
    """Read an image that Ghostscript made with its ppmraw device."""
    data = path.read_bytes()
    header = re.match(rb"P6\s(?:#.*\n)*(\d+)\s(\d+)\s255\s", data)
    if header is None:
        raise ValueError(f"{path} is not an image")
    page = Page(int(header[1]), int(header[2]), data[header.end() :])
    if len(page.pixels) != 3 * page.width * page.height:
        raise ValueError(f"{path} is not complete")
    return page


def png_size(data: bytes) -> Size:
    """Return the width and height in the header of a PNG file."""
    signature, name = struct.unpack_from(">8s4x4s", data)
    if signature != b"\x89PNG\r\n\x1a\n" or name != b"IHDR":
        raise ValueError("not a PNG file")
    return Size(*struct.unpack_from(">II", data, 16))


def png_is_blank(data: bytes) -> bool:
    """Say whether nothing is drawn on the page in a PNG file.

    Paper is black or transparent, so that every byte of the image is zero,
    those that give the filter of each row included.
    """
    size = png_size(data)
    rows = b""
    start = 8
    while start < len(data):
        length, name = struct.unpack_from(">I4s", data, start)
        if name == b"IDAT":
            rows += data[start + 8 : start + 8 + length]
        start += 12 + length
    pixels = zlib.decompress(rows)
    if len(pixels) < size.width * size.height * 3:
        raise ValueError("the image is not complete")
    return not any(pixels)


def svg_is_blank(path: Path) -> bool:
    """Say whether nothing is drawn on the page in an SVG file but white.

    Paper is painted white, so a file without any color is not a blank page.
    Whether there are spaces in a color depends on the version of Cairo.
    """
    colors = re.findall(r"rgb\(([^)]*)\)", path.read_text())
    white = {"".join(color.split()) for color in colors} == {"100%,100%,100%"}
    return white and not svg_image_sizes(path)


def svg_page_size(path: Path) -> Size:
    """Return the size of an SVG file in points."""
    root = ElementTree.parse(path).getroot()
    lengths = []
    for name in ("width", "height"):
        text = root.get(name, "")
        length = re.fullmatch(r"([\d.]+)([a-z]*)", text)
        if length is None or length[2] not in SVG_UNITS:
            raise AssertionError(f"{path.name} has the {name} {text!r}")
        lengths.append(float(length[1]) * SVG_UNITS[length[2]])
    return Size(*lengths)


def svg_image_sizes(path: Path) -> list[Size]:
    """Return the size in pixels of each image in an SVG file."""
    prefix = "data:image/png;base64,"
    sizes = []
    for image in ElementTree.parse(path).iter("{http://www.w3.org/2000/svg}image"):
        link = image.get("{http://www.w3.org/1999/xlink}href", "")
        if not link.startswith(prefix):
            raise AssertionError(f"{path.name} has an image that is not PNG")
        start = link[len(prefix) : len(prefix) + 64]
        sizes.append(png_size(base64.b64decode(start)))
    return sizes


def ps_image_sizes(path: Path) -> list[Size]:
    """Return the size in pixels of each image in a PostScript file.

    PGPLOT gives the size in the operands of "image", and Cairo in a
    dictionary.
    """
    sizes = re.findall(
        rb"^(\d+) (\d+) 8 \[|^\s*/Width (\d+)\s+/Height (\d+)",
        path.read_bytes(),
        re.MULTILINE,
    )
    return [Size(int(a or c), int(b or d)) for a, b, c, d in sizes]


def layout_box(session: Session, device: str, picture: str) -> Box:
    """Draw the outline of a picture, and return the box around it."""
    session.outline(device, *LAYOUT_PICTURES[picture])
    return session.box("pgplot.ps")


def merged_box(session: Session) -> Box:
    """Merge an outline and an image inside it, and return the box around both."""
    session.outline("epsf_l;outline.ps", *FRAME)
    session.display("epsf_l;image.ps")
    transformation = ("-s0.5x0.5", "-t100x100")
    merged = session.run(
        str(session.starlink / "bin" / "psmerge"),
        *transformation,
        "outline.ps",
        *transformation,
        "image.ps",
    )
    (session.plots / "merged.ps").write_bytes(merged)
    return session.box("merged.ps")


def record(starlink: Path) -> None:
    """Write the baseline from the plots of a Starlink."""
    with tempfile.TemporaryDirectory() as directory:
        root = Path(directory)
        session = Session(starlink, root / "creator")
        session.outline("ps_l", *FRAME)
        if b"\n%%Creator: PGPLOT " not in (session.plots / "pgplot.ps").read_bytes():
            raise SystemExit(f"{starlink} does not have Tim Pearson's PGPLOT")

        boxes = {}
        for device in LAYOUT_DEVICES:
            session = Session(starlink, root / device)
            for picture in LAYOUT_PICTURES:
                boxes[f"{device} {picture}"] = layout_box(session, device, picture)

        session = Session(starlink, root / "accumulating")
        session.display("aps_l")
        session.contour("aps_l")
        session.outline("aps_l", *FRAME)
        boxes["accumulating"] = session.box("pgplot.ps")

        boxes["psmerge"] = merged_box(Session(starlink, root / "psmerge"))

        session = Session(starlink, root / "large")
        session.display_large("ps_l")
        (image,) = session.image_sizes("pgplot.ps")
        baseline = {
            "ghostscript": session.run("gs", "--version").decode().strip(),
            "boxes": boxes,
            "large image": image,
        }
    BASELINE.write_text(json.dumps(baseline, indent=2) + "\n")


def needs(*programs: str) -> Callable[[Test], Test]:
    """Skip a test if a program that reads the plots is missing."""
    missing = [program for program in programs if shutil.which(program) is None]
    return unittest.skipIf(missing, f"not found: {', '.join(missing)}")


class FileDeviceTest(unittest.TestCase):
    """The files that KAPPA writes."""

    starlink: ClassVar[Path]
    baseline: ClassVar[dict[str, Any]]

    def setUp(self) -> None:
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)

    def session(self, name: str = "session") -> Session:
        """Return a new session."""
        return Session(self.starlink, self.root / name)

    def assert_size(self, size: Size, width: float, height: float) -> None:
        """Check the size of a page in points."""
        self.assertAlmostEqual(size.width, width, delta=0.05)
        self.assertAlmostEqual(size.height, height, delta=0.05)

    def assert_box(self, box: Box, name: str, tolerance: float) -> None:
        """Compare a box with the baseline, with a tolerance in points."""
        expected = Box(*self.baseline["boxes"][name])
        for edge, value, wanted in zip(Box._fields, box, expected):
            self.assertAlmostEqual(
                value, wanted, delta=tolerance, msg=f"{edge} edge, {box}, {expected}"
            )

    def test_default_names(self) -> None:
        """A plot has the default name, and the format, of its device."""
        for device, name, start in FILE_DEVICES:
            with self.subTest(device=device):
                session = self.session(device)
                session.outline(device, "mode=cc")
                self.assertEqual(session.files(), {name})
                data = (session.plots / name).read_bytes()
                self.assertEqual(data[: len(start)], start)

    @needs("pdfinfo")
    def test_page_sizes(self) -> None:
        """Pages have PGPLOT's size, 10.5 by 7.8 inches for PDF and SVG."""
        session = self.session()
        for device, width, height in (("l", 756, 561.6), ("p", 561.6, 756)):
            with self.subTest(device=f"pdf_{device}"):
                session.outline(f"pdf_{device}", "mode=cc")
                self.assert_size(session.pdf_page_size("pgplot.pdf"), width, height)
            with self.subTest(device=f"svg_{device}"):
                session.outline(f"svg_{device}", "mode=cc")
                size = svg_page_size(session.plots / "pgplot.svg")
                self.assert_size(size, width, height)
        with self.subTest(device="png"):
            session.outline("png", "mode=cc")
            size = png_size((session.plots / "pgplot.png").read_bytes())
            self.assertEqual(size, (850, 680))

    @needs("gs")
    def test_ps_layout(self) -> None:
        """Pictures are at the same place on paper as in the baseline."""
        for device in LAYOUT_DEVICES:
            session = self.session(device)
            for picture in LAYOUT_PICTURES:
                with self.subTest(device=device, picture=picture):
                    box = layout_box(session, device, picture)
                    self.assert_box(box, f"{device} {picture}", 1)

    @needs("pdfimages")
    def test_image_resolution(self) -> None:
        """A large image keeps as many pixels as in the baseline."""
        session = self.session()
        expected = Size(*self.baseline["large image"])
        for device, name in (
            ("ps_l", "pgplot.ps"),
            ("pdf_l", "pgplot.pdf"),
            ("svg_l", "pgplot.svg"),
        ):
            with self.subTest(device=device):
                session.display_large(device)
                (image,) = session.image_sizes(name)
                self.assertGreaterEqual(image.width, expected.width)
                self.assertGreaterEqual(image.height, expected.height)

    @needs("pdfimages")
    def test_only_one_image(self) -> None:
        """Lines and labels on an image do not become images themselves."""
        session = self.session()
        for device, name in (("pdf_l", "pgplot.pdf"), ("svg_l", "pgplot.svg")):
            with self.subTest(device=device):
                session.display_large(device, "style='grid=1,labelling=interior'")
                self.assertEqual(len(session.image_sizes(name)), 1)

    @needs("pdftotext")
    def test_labels_are_text(self) -> None:
        """The labels in a PDF file can be searched."""
        session = self.session()
        session.display("pdf_l")
        text = session.run("pdftotext", "pgplot.pdf", "-").decode()
        self.assertIn("Right ascension", text)
        self.assertIn("Declination", text)

    @needs("gs")
    def test_monochrome(self) -> None:
        """Only the color devices draw in color."""
        session = self.session()
        for device, gray in (("ps_l", True), ("pscol_l", False)):
            with self.subTest(device=device):
                session.display(device)
                page = session.page("pgplot.ps")
                self.assertTrue(page.has_image())
                self.assertIs(page.is_gray(), gray)

    @needs("gs")
    def test_accumulating_eps(self) -> None:
        """An accumulating device adds each plot to the same page."""
        session = self.session()
        session.display("aps_l")
        image = session.page("pgplot.ps")
        self.assertTrue(image.has_image())
        session.contour("aps_l")
        both = session.page("pgplot.ps")
        self.assertTrue(both.has_image())
        self.assertGreater(image.difference(both), 1000)
        session.outline("aps_l", *FRAME)
        self.assertEqual(session.files(), {"pgplot.ps"})
        self.assertTrue(session.page("pgplot.ps").has_image())
        self.assert_box(session.box("pgplot.ps"), "accumulating", 6)

    @needs("gs")
    def test_overwriting(self) -> None:
        """Any other device replaces the plot that was in the file."""
        for device, name, _ in FILE_DEVICES:
            if device in ACCUMULATING_DEVICES:
                continue
            with self.subTest(device=device):
                plots: list[bytes | Page] = []
                for old_plot in ("kept", "removed"):
                    session = self.session(f"{device} {old_plot}")
                    session.display(device)
                    path = session.plots / name
                    if old_plot == "removed":
                        path.unlink()
                    session.contour(device)
                    self.assertEqual(session.files(), {name})
                    # PostScript and PDF files have the time in them.
                    if path.suffix in (".ps", ".pdf"):
                        page = session.page(name)
                        self.assertFalse(page.has_image())
                        self.assertFalse(page.is_blank())
                        plots.append(page)
                    else:
                        plots.append(path.read_bytes())
                self.assertTrue(plots[0] == plots[1], "the old plot has an effect")

    def test_gdset(self) -> None:
        """GDSET gives the file's name, and says if plots are added to it."""
        for device, name, _ in FILE_DEVICES:
            accumulates = device in ACCUMULATING_DEVICES
            with self.subTest(device=device):
                text = self.session(device).kappa("gdset", f"device={device}")
                text = " ".join(text.split())
                self.assertIn(f"All output will go to file {name} by default.", text)
                self.assertIs(
                    "will be appended to any existing file" in text, accumulates
                )
                self.assertIs(
                    "will overwrite any existing file" in text, not accumulates
                )

    @needs("gs")
    def test_psmerge(self) -> None:
        """PSMERGE can move and scale plots, and put them on one page."""
        session = self.session()
        self.assert_box(merged_box(session), "psmerge", 6)
        self.assertTrue(session.page("merged.ps").has_image())

    @needs("pdffonts", "fc-match")
    def test_ps_font(self) -> None:
        """PGPLOT_PS_FONT chooses the font of the labels."""
        session = self.session()
        session.environment["PGPLOT_PS_FONT"] = "Times"
        # The labels of this plot have no character that Times can lack.
        session.display("pdf_l")
        family = session.run("fc-match", "--format=%{family[0]}", "Times").decode()
        allowed = ("Times", family.replace(" ", ""))
        lines = session.run("pdffonts", "pgplot.pdf").decode().splitlines()
        # The first two lines are a heading.  A name can start with the mark
        # of a font that is not embedded whole, six letters and a plus sign.
        fonts = [re.sub(r"^[A-Z]{6}\+", "", line.split()[0]) for line in lines[2:]]
        self.assertTrue(fonts)
        for font in fonts:
            self.assertTrue(font.startswith(allowed), f"{font} is not {allowed}")

    def test_commands_without_a_plot(self) -> None:
        """A command that draws nothing does not change or make a file."""
        for device, name, _ in FILE_DEVICES:
            session = self.session(device)
            with self.subTest(device=device, file="none"):
                session.kappa("gdset", f"device={device}")
                self.assertEqual(session.files(), set())
            session.display(device)
            plot = (session.plots / name).read_bytes()
            for command in COMMANDS_WITHOUT_A_PLOT:
                with self.subTest(device=device, command=command[0]):
                    session.kappa(*command, f"device={device}")
                    self.assertEqual(session.files(), {name})
                    data = (session.plots / name).read_bytes()
                    self.assertTrue(data == plot, "the file has changed")

    @needs("gs", "pdfinfo")
    def test_clearing(self) -> None:
        """GDCLEAR gives one blank page, whether or not there is a plot."""
        for device, name, _ in FILE_DEVICES:
            session = self.session(device)
            for before in ("no file", "a plot"):
                with self.subTest(device=device, before=before):
                    if before == "a plot":
                        session.display(device)
                    session.kappa("gdclear", f"device={device}")
                    self.assertEqual(session.files(), {name})
                    path = session.plots / name
                    if path.suffix == ".png":
                        self.assertTrue(png_is_blank(path.read_bytes()))
                    elif path.suffix == ".svg":
                        self.assertTrue(svg_is_blank(path))
                        self.assert_size(svg_page_size(path), 756, 561.6)
                    else:
                        self.assertTrue(session.page(name).is_blank())
                    if path.suffix == ".pdf":
                        self.assert_size(session.pdf_page_size(name), 756, 561.6)

    def test_unwritable(self) -> None:
        """A file that cannot be written is an error that names the file."""
        session = self.session()
        text = session.kappa_error("picdef", "mode=cc", "device=no/such/dir/x.ps/ps")
        self.assertIn('Cannot open output file "no/such/dir/x.ps"', text)
        self.assertNotIn("Unknown graphics device", text)
        self.assertEqual(session.files(), set())

    def test_full_disk(self) -> None:
        """A plot that cannot be written whole is an error that names the file."""
        for device in ("ps_l", "pdf_l", "svg_l", "png", "aps_l"):
            with self.subTest(device=device):
                session = self.session(device)
                # Noise makes a plot that is larger than the files that KAPPA
                # keeps for a user.
                display = (
                    "display",
                    f"in={session.noise()}",
                    "mode=scale",
                    "low=0",
                    "high=1000",
                    f"device={device}",
                )
                session.kappa(*display)
                (name,) = session.files()
                path = session.plots / name
                plot = path.read_bytes()
                # There also is room for Cairo's temporary file, which has all of
                # a PostScript plot but its header.
                text = session.kappa_error(*display, size_limit=len(plot) - 1000)
                accumulates = device in ACCUMULATING_DEVICES
                new = f"AGIPS_{name}" if accumulates else name
                self.assertIn(f"The plot could not be written: {new}: ", text)
                self.assertNotIn("HDF5", text)
                self.assertEqual(session.files(), {name})
                if accumulates:
                    self.assertTrue(path.read_bytes() == plot, "the file has changed")

    @needs("gs")
    def test_damaged_target(self) -> None:
        """If a plot cannot be added to a file, the only error says so."""
        session = self.session()
        target = session.plots / "pgplot.ps"
        contour = ("contour", f"ndf={session.m31()}", "mode=pe", "percentiles=[95]")
        for number, command in enumerate((contour, ("gdclear",)), start=1):
            with self.subTest(command=command[0]):
                target.write_text("Not a plot\n")
                text = session.kappa_error(*command, "device=aps_l")
                self.assertIn("'pgplot.ps' is not a complete EPS file", text)
                self.assertIn(f"The new plot is in 'AGIPS{number}_pgplot.ps'", text)
                self.assertNotIn("Invalid picture identifier", text)
                self.assertNotIn("programming error", text)
                self.assertEqual(target.read_text(), "Not a plot\n")
                # The next plot can be drawn once the file is out of the way.
                target.unlink()
                session.contour("aps_l")
                self.assertFalse(session.page("pgplot.ps").is_blank())
                target.unlink()

    def test_removed_device(self) -> None:
        """The error for a removed device names others to use."""
        session = self.session()
        text = session.kappa_error("picdef", "mode=cc", "device=gif_l")
        self.assertIn("'gif_l' is no longer available", text)
        self.assertIn("'png'", text)
        self.assertIn("'pdf_l'", text)
        self.assertEqual(session.files(), set())

    def test_window_device(self) -> None:
        """The error for a window says that there are only files."""
        for device in sorted(WINDOW_DEVICES):
            with self.subTest(device=device):
                session = self.session(device)
                text = session.kappa_error("picdef", "mode=cc", f"device={device}")
                self.assertIn(f"'{device}' is a window", text)
                self.assertIn("draws in files only", text)
                self.assertIn("'png'", text)
                self.assertIn("'pdf_l'", text)
                self.assertNotIn("Unknown device type", text)
                self.assertEqual(session.files(), set())

    def test_gdnames(self) -> None:
        """The list of devices has those that can be opened, and no others."""
        text = self.session().kappa("gdnames")
        names = set(re.findall(r"^(\w+) +\([\w/]+\) ", text, re.MULTILINE))
        self.assertLessEqual(NEW_DEVICES | {"png", "ps_l", "aps_l"}, names)
        self.assertEqual((REMOVED_DEVICES | WINDOW_DEVICES) & names, set())


def main() -> None:
    """Run the tests, or record the baseline."""
    parser = argparse.ArgumentParser(description="Test the files that KAPPA writes.")
    action = parser.add_mutually_exclusive_group(required=True)
    action.add_argument("--starlink", type=Path, metavar="DIR", help="test DIR")
    action.add_argument(
        "--record", type=Path, metavar="DIR", help="write the baseline from DIR"
    )
    arguments, others = parser.parse_known_args()

    starlink: Path = (arguments.starlink or arguments.record).resolve()
    if not (starlink / "bin" / "kappa" / "kapview_mon").exists():
        parser.error(f"KAPPA is not installed in {starlink}")

    if arguments.record:
        if others:
            parser.error(f"not known: {' '.join(others)}")
        record(starlink)
        return

    FileDeviceTest.starlink = starlink
    FileDeviceTest.baseline = json.loads(BASELINE.read_text())
    unittest.main(argv=[sys.argv[0], *others])


if __name__ == "__main__":
    main()
