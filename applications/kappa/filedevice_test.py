#!/usr/bin/env python3
"""Test the files that KAPPA writes on each graphics device.

Usage:
    python3 -I filedevice_test.py --starlink DIR [-v] [FileDeviceTest.NAME ...]
    python3 -I filedevice_test.py --record DIR

DIR is an installed Starlink that has KAPPA and PSMERGE.  The first form tests
the plots of that Starlink.  The second makes the file that the tests compare
places and image sizes with, filedevice_baseline.json beside this script, and
is meant for a Starlink whose PGPLOT is Tim Pearson's.

Only the standard library is needed.  Ghostscript, Poppler, Librsvg and
Fontconfig read the plots, and a test is skipped if a program that it needs is
missing.

plot_session.py runs the commands, with a home directory, parameter files and
windows that are only there for the test.
"""

from __future__ import annotations

import argparse
import json
import re
import shutil
import sys
import tempfile
import time
from collections.abc import Callable
from pathlib import Path
from typing import Any, ClassVar

# Python does not look for modules beside this file if it runs with -I.
sys.path.insert(0, str(Path(__file__).resolve().parent))

from plot_session import (
    CORNERS,
    PLOT_COLORS,
    WINDOW_SIZE,
    Box,
    Page,
    PlotTest,
    Session,
    Size,
    error_lines,
    installed_starlink,
    messages,
    needs,
    png_is_blank,
    png_size,
    run_tests,
    svg_is_blank,
    svg_page_size,
    threads,
)

BASELINE = Path(__file__).resolve().with_name("filedevice_baseline.json")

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
    ("apdf_l", "pgplot.pdf", b"%PDF-"),
    ("apdf_p", "pgplot.pdf", b"%PDF-"),
    ("asvg_l", "pgplot.svg", b"<?xml "),
    ("asvg_p", "pgplot.svg", b"<?xml "),
    ("png", "pgplot.png", b"\x89PNG\r\n"),
    ("tpng", "pgplot.png", b"\x89PNG\r\n"),
)

# The devices that add a plot to those that are in the file.
ACCUMULATING_DEVICES = {"aps_l", "apscol_l", "apdf_l", "apdf_p", "asvg_l", "asvg_p"}

# Those that PGPLOT itself adds to, the names of their files, and the devices
# that replace the same file.
ADDING_DEVICES = (
    ("apdf_l", "pgplot.pdf", "pdf_l"),
    ("asvg_l", "pgplot.svg", "svg_l"),
)
ADDING_PORTRAIT_DEVICES = (
    ("apdf_p", "pgplot.pdf", "pdf_p"),
    ("asvg_p", "pgplot.svg", "svg_p"),
)

# The size in points of a landscape page.
PAGE = (756, 561.6)

# A PostScript page has the paper around it.  PGPLOT turns a landscape page to
# the left, and leaves so many points at the left and bottom edges of the paper.
PAPER_EDGES = (25.2, 18)

# Colors that are not in the palette, as KAPPA takes them and as they are in a
# page.
ORANGE = ("#ffbb12", b"\xff\xbb\x12")
TEAL = ("#00aa55", b"\x00\xaa\x55")
VIOLET = ("#7733cc", b"\x77\x33\xcc")

# The devices whose colors are checked, and the names of their files.
COLOR_DEVICES = (
    ("pdf_l", "pgplot.pdf"),
    ("svg_l", "pgplot.svg"),
    ("png", "pgplot.png"),
    ("pscol_l", "pgplot.ps"),
)

# Small files that another program could have written.
OTHER_FILES = {
    "pgplot.pdf": """\
%PDF-1.4
1 0 obj
<< /Type /Catalog /Pages 2 0 R >>
endobj
2 0 obj
<< /Type /Pages /Kids [3 0 R] /Count 1 >>
endobj
3 0 obj
<< /Type /Page /Parent 2 0 R /MediaBox [0 0 72 72] >>
endobj
trailer
<< /Root 1 0 R >>
%%EOF
""",
    "pgplot.svg": """\
<svg xmlns="http://www.w3.org/2000/svg" width="72" height="72"/>
""",
}

# Commands that open the device and draw nothing.
COMMANDS_WITHOUT_A_PLOT = (
    ("gdset",),
    ("gdstate",),
    ("picdef", "mode=cc", "outline=no"),
    ("piclabel", "label=here"),
    ("picsel", "label=here"),
    ("piclist", "picnum=1"),
)

# Commands that run one after the other in a process: the first, which draws
# nothing, the second, which draws in another file or on another device, that
# file, and the message of the one that fails.  The last but one of the first
# commands fails before it releases its device, and the last cannot open it.
SHARED_PROCESSES: tuple[tuple[str, str, str | None, str | None], ...] = (
    (
        "gdset device={old}",
        "linplot ndf=../m31(,150) device={new}",
        "new",
        None,
    ),
    (
        "gdset device={old}",
        "gdclear device={other}",
        "other",
        None,
    ),
    (
        "piclist picnum=1 device={old}",
        "contour ndf=../m31 device={new}",
        None,
        "Parameter HEIGHTS has no value",
    ),
    (
        "piclist picnum=99 device={old}",
        "linplot ndf=../m31(,150) device={new}",
        "new",
        "Parameter PICNUM has no value",
    ),
    (
        "linplot ndf=../m31(,150) device={bad}",
        "linplot ndf=../m31(,150) device={new}",
        "new",
        "Problems opening workstation",
    ),
)

# A command of PISA that draws and then asks if it should do that AGAIN, which
# is an error if the answer is a null value.
PISAFIT = (
    "pisafit in={pisa}/frame positions={pisa}/frame_stars.acc minmode=n radius=9"
    " weighted=f background=492.2 again={again} device={device}"
)

NEW_DEVICES = {
    "pdf_l",
    "pdf_p",
    "svg_l",
    "svg_p",
    "apdf_l",
    "apdf_p",
    "asvg_l",
    "asvg_p",
}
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

# The devices that are windows, and the names of those.
WINDOW_DEVICES = {
    "xserve": "xserve",
    "xwindows": "xwindows",
    "x2windows": "xwindows2",
    "x3windows": "xwindows3",
    "x4windows": "xwindows4",
}

# Other names of the device xwindows.
WINDOW_NAMES = ("xwindow", "xw", "XWINDOWS", "XWindow", "XW", "xwindows/gwm", "/gwm")

# Commands from documents and scripts that make the window xwindows, and its size.
XMAKE_COMMANDS = (
    # SUN/95
    ("-geom 600x450 -fg yellow -bg black", (600, 450)),
    ("-height 500 -width 850 -colours 64", (850, 500)),
    ("-height 500 -width 730", (730, 500)),
    # SUN/45 and SC/6
    ("-overlay -ovcolour green", WINDOW_SIZE),
    ("-overlay -ovcolour blue", WINDOW_SIZE),
    # SUN/237 and TRENDVIEW
    ("-width 1200 -height 900", (1200, 900)),
    # SC/20, where the name is the last word
    ("-width 1500 -height 1000", (1500, 1000)),
    # SUN/86 and SUN/219
    ("-g 400x300 -bg green -fg blue", (400, 300)),
    ("-c 16", WINDOW_SIZE),
    ("-colour 128 -geometry 900x600", (900, 600)),
)

# Other options of xmake, and the size of the window.
XMAKE_OPTIONS = (
    ("", WINDOW_SIZE),
    ("-geometry 600x400+300+300", (600, 400)),
    ("-geometry =600X400+-300+0", (600, 400)),
    ("-geom +512+368", WINDOW_SIZE),
    # A side that is not given is that of 800 by 600, as in GWM.
    ("-geom 640", (640, 600)),
    ("-geom x480+20", (800, 480)),
    ("-width 640", (640, 512)),
    ("-h 300", (780, 300)),
    ("-height 480 -geometry 600x400", (600, 480)),
    ("-nooverlay -interactive -nointeractive -borderwidth 0 -iconic", WINDOW_SIZE),
    ("-ove -ovc red -noo -in -noi -bo 3 -ic -t title -co 4", WINDOW_SIZE),
    ("-bw 2", WINDOW_SIZE),
)

# Options of xmake, and what the window program is asked for.  It has the rest from
# the user's X defaults file.
XMAKE_REQUESTS: tuple[tuple[tuple[str, ...], tuple[str, ...]], ...] = (
    ((), ()),
    (("-width", "900"), ("--width", "900")),
    (("-height", "300"), ("--height", "300")),
    (
        ("-height", "480", "-geometry", "600x400"),
        ("--size", "600x400", "--height", "480"),
    ),
    (("-bg", "black"), ("--background", "black")),
    (("-fg", "#336699"), ("--foreground", "#336699")),
    (("-overlay", "-colours", "64"), ()),
    (("-geom", "+512+368"), ("--position", "512,368")),
    (("-geom", "-0-0"), ()),
    (("-geom", "9x8+7"), ("--size", "9x8", "--position", "7,0")),
    (("-geom", "9x8+-7+-6"), ("--size", "9x8", "--position", "-7,-6")),
    # A place that counts from the right or lower edge of the screen
    (("-geom", "9x8-0-0"), ("--size", "9x8")),
    (("-geom", "9x8-0+5"), ("--size", "9x8")),
    (
        ("-title", "Two words", "-iconic"),
        ("--title", "Two words", "--iconic"),
    ),
)

# A geometry in the user's X defaults file, and the size of the window that xmake
# makes with it and some options.
XMAKE_DEFAULTS = "gwm*geometry: 600x450+50+80\n"
XMAKE_WITH_DEFAULTS = (
    ("", (600, 450)),
    ("-geometry +10+10", (600, 450)),
    ("-geometry -0-0", (600, 450)),
    ("-geometry +10+10 -width 900", (900, 450)),
    ("-geometry 700x500", (700, 500)),
)

# What xmake refuses, and what its message says.
XMAKE_ERRORS = (
    ("", "No window name"),
    ("xwindows xwindows2", "only be one window name"),
    ("xwindows -size 3x4", "no option -size"),
    ("xwindows -f white", "-f can be more than one option"),
    ("xwindows -i", "-i can be more than one option"),
    ("xwindows -title", "-title has no value"),
    ("xwindows -geometry wide", "value of -geometry cannot be wide"),
    ("xwindows -geometry 600x", "value of -geometry cannot be 600x"),
    ("xwindows -geometry 600x400+1+2+3", "value of -geometry cannot be"),
    ("xwindows -width 10.5", "value of -width cannot be 10.5"),
    ("xwindows -height -5", "value of -height cannot be -5"),
    ("xwindows -width 0", "value of -width cannot be 0"),
    ("xwindows -height 0", "value of -height cannot be 0"),
    ("xwindows -geometry 0x512", "size cannot be 0x512"),
    ("xwindows -bg nocolor", 'No color has the name "nocolor"'),
)


def turned_page(page: Page) -> Page:
    """Return a landscape PostScript page as it is in a PDF file."""
    width, height = (int(length) for length in PAGE)
    left, bottom = (int(length) for length in PAPER_EDGES)
    pixels = bytearray()
    for row in range(height):
        for column in range(width):
            place = (page.height - 1 - bottom - column) * page.width + left + row
            pixels += page.pixels[3 * place : 3 * place + 3]
    return Page(width, height, bytes(pixels))


def turned_box(box: Box) -> Box:
    """Return a box on a landscape PostScript page as it is in a PDF file."""
    left, bottom = PAPER_EDGES
    return Box(
        box.bottom - bottom,
        left + PAGE[1] - box.right,
        box.top - bottom,
        left + PAGE[1] - box.left,
    )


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


class FileDeviceTest(PlotTest):
    """The files that KAPPA writes."""

    baseline: ClassVar[dict[str, Any]]

    def assert_size(self, size: Size, width: float, height: float) -> None:
        """Check the size of a page in points."""
        self.assertAlmostEqual(size.width, width, delta=0.05)
        self.assertAlmostEqual(size.height, height, delta=0.05)

    def assert_box(self, box: Box, name: str, tolerance: float) -> None:
        """Compare a box with the baseline, with a tolerance in points."""
        self.assert_same_box(box, Box(*self.baseline["boxes"][name]), tolerance)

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

    @needs("pdftotext")
    def test_minus_signs(self) -> None:
        """Negative numbers on axes have a minus sign, and a date has hyphens.

        AST formats these numbers.  Giza gets them as text, and finds their minus
        signs with its heuristic.
        """
        session = self.session()
        date = "2026-12-31"
        # The first has numbers such as -2E-09, and the second powers of ten.
        plots = (
            ("small", "(XA/25-0.5)*1E-9", "", {"-50", "-10", "-2E-09", "5E-10"}),
            ("powers", "10**(XA/10-5)", "ymap=log", {"-50", "-10", "10", "-5", "-1"}),
        )
        for name, expression, axis, numbers in plots:
            with self.subTest(plot=name):
                session.kappa(
                    "maths",
                    f"exp='{expression}'",
                    f"out=../{name}",
                    "type=_REAL",
                    "lbound=-50",
                    "ubound=50",
                )
                session.kappa(
                    "linplot",
                    f"ndf=../{name}",
                    "device=pdf_l",
                    f"style='title=Field {date}'",
                    *axis.split(),
                )
                text = session.run("pdftotext", "pgplot.pdf", "-").decode()
                self.assertIn(date, text)
                words = set(text.replace(date, "").split())
                expected = {n.replace("-", "\N{MINUS SIGN}") for n in numbers}
                self.assertLessEqual(expected, words)
                self.assertEqual([word for word in words if "-" in word], [])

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

    @needs("gs", "pdfimages", "pdfinfo")
    def test_adding(self) -> None:
        """Three commands give the page that an accumulating EPS file has."""
        session = self.session("eps")
        session.draw_all("apscol_l")
        expected = turned_page(session.page("pgplot.ps"))
        expected_box = turned_box(session.box("pgplot.ps"))
        for device, name, _ in ADDING_DEVICES:
            with self.subTest(device=device):
                session = self.session(device)
                session.draw_all(device)
                self.assertEqual(session.files(), {name})
                self.assert_size(session.page_size(name), *PAGE)
                self.assertEqual(len(session.image_sizes(name)), 1)
                self.assert_same_box(session.box(name), expected_box, 1)
                self.assert_same_plot(session.page(name), expected)

    @needs("gs", "pdfimages")
    def test_adding_in_corners(self) -> None:
        """Commands can draw in a picture at each corner of the page."""
        session = self.session("eps")
        for mode in CORNERS:
            session.select_corner("apscol_l", mode)
            session.draw_all("apscol_l")
        expected = turned_page(session.page("pgplot.ps"))
        expected_box = turned_box(session.box("pgplot.ps"))
        for device, name, _ in ADDING_DEVICES:
            with self.subTest(device=device):
                session = self.session(device)
                for mode in CORNERS:
                    session.select_corner(device, mode)
                    session.draw_all(device)
                self.assertEqual(len(session.image_sizes(name)), len(CORNERS))
                self.assert_same_box(session.box(name), expected_box, 1)
                page = session.page(name)
                for mode in CORNERS:
                    with self.subTest(corner=mode):
                        self.assert_same_plot(page.corner(mode), expected.corner(mode))

    @needs("gs", "pdfimages")
    def test_clearing_a_corner(self) -> None:
        """A command that clears its picture leaves the others as they are."""
        for device, name, _ in ADDING_DEVICES:
            with self.subTest(device=device):
                session = self.session(device)
                session.select_corner(device, "tr")
                session.draw_all(device)
                session.select_corner(device, "bl")
                session.draw_all(device)
                before = session.page(name)
                session.display(device, "axes=no")
                page = session.page(name)
                self.assertEqual(len(session.image_sizes(name)), 2)
                self.assertTrue(page.corner("tr") == before.corner("tr"))

                session = self.session(f"{device} once")
                session.select_corner(device, "tr")
                session.draw_all(device)
                session.select_corner(device, "bl")
                session.display(device, "axes=no")
                self.assertTrue(page == session.page(name), "the old plot is there")

    def test_file_does_not_grow(self) -> None:
        """A plot that is drawn again and again takes the room of one."""
        for device, name, _ in ADDING_DEVICES:
            with self.subTest(device=device):
                session = self.session(device)
                session.select_corner(device, "bl")
                sizes = []
                for _ in range(20):
                    session.display(device)
                    sizes.append((session.plots / name).stat().st_size)
                # The size of what is compressed can differ a little.
                self.assertLess(max(sizes[2:]), sizes[1] + 100)

    @needs("gs", "pdfinfo")
    def test_starting_again(self) -> None:
        """A script gives the same page after GDCLEAR, or one of a new size."""
        for device, name, _ in ADDING_DEVICES:
            with self.subTest(device=device):
                session = self.session(device)
                session.draw_all(device)
                page = session.page(name)
                session.kappa("gdclear", f"device={device}")
                session.draw_all(device)
                self.assertTrue(page == session.page(name), "the page has changed")

                # The width is in thousandths of an inch, and is the shorter side.
                session.environment["PGPLOT_PS_WIDTH"] = "5000"
                session.kappa("gdclear", f"device={device}")
                session.draw_all(device)
                self.assert_size(session.page_size(name), PAGE[0], 360)
                expected = self.session(f"{device} once")
                expected.environment["PGPLOT_PS_WIDTH"] = "5000"
                expected.draw_all(device)
                self.assertTrue(session.page(name) == expected.page(name))

    @needs("gs", "pdfimages")
    def test_adding_a_script(self) -> None:
        """A script that does not start with GDCLEAR adds to the plot."""
        for device, name, _ in ADDING_DEVICES:
            with self.subTest(device=device):
                session = self.session(device)
                session.select_corner(device, "tl")
                session.draw_all(device)
                first = session.page(name)
                self.assertTrue(first.corner("br").is_blank())
                session.select_corner(device, "br")
                session.draw_all(device)
                both = session.page(name)
                self.assertTrue(both.corner("tl") == first.corner("tl"))
                self.assertEqual(len(session.image_sizes(name)), 2)

                session = self.session(f"{device} second")
                session.select_corner(device, "br")
                session.draw_all(device)
                self.assertTrue(both.corner("br") == session.page(name).corner("br"))

    @needs("gs")
    def test_adding_at_once(self) -> None:
        """Two users can add to one file, new or not, at the same time."""
        for device, name, _ in ADDING_DEVICES:
            for file in ("old", "new"):
                with self.subTest(device=device, file=file):
                    pages = []
                    for workers in (1, 2):
                        users = [
                            self.session(f"{device} {file} {workers} {mode}")
                            for mode in ("tl", "br")
                        ]
                        users[1].plots = users[0].plots
                        users[0].m31()
                        if file == "old":
                            users[0].outline(device, *LAYOUT_PICTURES["page"])
                        for user, mode in zip(users, ("tl", "br")):
                            user.select_corner(device, mode)
                        with threads(workers) as pool:
                            list(pool.map(Session.display, users, (device, device)))
                        self.assertEqual(users[0].files(), {name})
                        pages.append(users[0].page(name))
                    self.assertTrue(pages[1].corner("tl").has_image())
                    self.assertTrue(pages[1].corner("br").has_image())
                    self.assertTrue(pages[0] == pages[1], "a plot is not the same")

    @needs("gs")
    def test_replacing_what_was_added(self) -> None:
        """The other device for a file replaces the plots that were added."""
        for device, name, other in ADDING_DEVICES + ADDING_PORTRAIT_DEVICES:
            with self.subTest(device=other):
                session = self.session(device)
                session.draw_all(device)
                session.contour(other)
                alone = self.session(other)
                alone.contour(other)
                page = session.page(name)
                self.assertFalse(page.is_blank())
                self.assertTrue(page == alone.page(name), "the old plot is there")

    @needs("gs")
    def test_file_of_another_program(self) -> None:
        """A file that cannot be added to is an error, and is not changed."""
        contour = ("mode=pe", "percentiles=[95]")
        for device, name, _ in ADDING_DEVICES:
            session = self.session(device)
            path = session.plots / name
            commands = (("contour", f"ndf={session.m31()}", *contour), ("gdclear",))
            for command in commands:
                with self.subTest(device=device, command=command[0]):
                    path.write_text(OTHER_FILES[name])
                    text = session.kappa_error(*command, f"device={device}")
                    reason = text.index(f'Cannot add to "{name}", which has no saved')
                    self.assertLess(reason, text.index("Problems opening workstation"))
                    self.assertNotIn("Invalid picture identifier", text)
                    self.assertNotIn("programming error", text)
                    self.assertEqual(path.read_text(), OTHER_FILES[name])
                    self.assertEqual(session.files(), {name})
                    # The next plot can be drawn once the file is out of the way.
                    path.unlink()
                    session.contour(device)
                    self.assertFalse(session.page(name).is_blank())

    @needs("gs", "pdfimages", "pdfinfo")
    def test_adding_portrait(self) -> None:
        """The portrait devices add plots to a portrait page."""
        for device, name, other in ADDING_PORTRAIT_DEVICES:
            with self.subTest(device=device):
                session = self.session(device)
                session.display(device)
                self.assert_size(session.page_size(name), *PAGE[::-1])
                alone = self.session(other)
                alone.display(other)
                self.assertTrue(session.page(name) == alone.page(name))
                session.contour(device)
                session.mark(device)
                self.assert_size(session.page_size(name), *PAGE[::-1])
                self.assertEqual(len(session.image_sizes(name)), 1)
                page = session.page(name)
                for what, color in PLOT_COLORS.items():
                    self.assertIsNotNone(page.color_box(color), what)

    @needs("pdfimages")
    def test_adding_through_a_link(self) -> None:
        """A symbolic link stays one, and the file that it names is changed."""
        for device, name, _ in ADDING_DEVICES:
            with self.subTest(device=device):
                session = self.session(device)
                link = session.plots / name
                target = session.root / name
                link.symlink_to(f"../{name}")
                commands: list[Callable[[str], None]]
                commands = [session.display, session.contour, session.mark]
                sizes = []
                for command in commands:
                    command(device)
                    self.assertTrue(link.is_symlink())
                    self.assertFalse(target.is_symlink())
                    sizes.append(target.stat().st_size)
                self.assertEqual(sizes, sorted(set(sizes)))
                self.assertEqual(len(session.image_sizes(name)), 1)
                self.assertEqual(session.files(), {name})

    @needs("pdfimages")
    def test_adding_to_a_grid(self) -> None:
        """Labels on an image, and lines on both, do not become images."""
        for device, name, _ in ADDING_DEVICES:
            with self.subTest(device=device):
                session = self.session(device)
                session.display(device, "style='grid=1,labelling=interior'")
                session.contour(device)
                self.assertEqual(len(session.image_sizes(name)), 1)

    @needs("gs")
    def test_shared_colors(self) -> None:
        """A palette and a color table are for both devices of a file."""
        pairs = (("epsfcol_l", "apscol_l", "pgplot.ps"),) + tuple(
            (other, device, name)
            for device, name, other in ADDING_DEVICES + ADDING_PORTRAIT_DEVICES
        )
        for one, two, name in pairs:
            plain = self.session(f"{one} plain")
            plain.display(one)
            for device, other in ((one, two), (two, one)):
                with self.subTest(set_for=device, used_by=other):
                    pages = []
                    for used in (device, other):
                        session = self.session(f"{device} {used}")
                        table = session.kappa_path("heat_lut")
                        session.kappa(
                            "lutable",
                            "mapping=linear",
                            "coltab=external",
                            f"lut={table}",
                            f"device={device};table",
                        )
                        session.kappa(
                            "palentry",
                            "palnum=1",
                            "colour=red",
                            f"device={device};palette",
                        )
                        session.display(used)
                        pages.append(session.page(name))
                    self.assertIsNotNone(pages[0].color_box(PLOT_COLORS["positions"]))
                    self.assertFalse(pages[0] == plain.page(name))
                    self.assertTrue(pages[0] == pages[1], "the colors differ")

        # They are not for another file, even if there is no other table.
        plain, session = self.session("plain pdf"), self.session("ps and pdf")
        session.kappa(
            "lutable",
            "mapping=linear",
            "coltab=external",
            f"lut={session.kappa_path('heat_lut')}",
            "device=apscol_l;table",
        )
        plain.display("pdf_l")
        session.display("pdf_l")
        self.assertTrue(
            session.page("pgplot.pdf") == plain.page("pgplot.pdf"), "the colors differ"
        )

    def assert_exact(self, device: str, name: str, parameter: str) -> None:
        """Check a parameter of DISPLAY that gives something a color.

        A color that is not in the palette must be where red is otherwise.
        """
        color, pixel = ORANGE
        red, exact = self.session(f"{device} red"), self.session(f"{device} exact")
        for session, value in ((red, "red"), (exact, color)):
            image = session.bad_square()
            session.display(device, parameter.format(value), image=image)
        places = exact.page(name).places(pixel)
        expected = red.page(name).places(PLOT_COLORS["positions"])
        self.assertGreater(len(expected), 0)
        self.assertTrue(places == expected, f"{len(places)}, {len(expected)}")

    @needs("gs")
    def test_exact_colors(self) -> None:
        """A color of a style that is not in the palette is in the file."""
        for device, name in COLOR_DEVICES:
            with self.subTest(device=device):
                # In a PNG file, only the middle of a wide line has its color.
                style = "style='colour(border)={},width(border)=4'"
                self.assert_exact(device, name, style)

    @needs("gs")
    def test_exact_bad_pixels(self) -> None:
        """Bad pixels have a color that is not in the palette."""
        for device, name in COLOR_DEVICES:
            with self.subTest(device=device):
                self.assert_exact(device, name, "badcol={}")

    @needs("gs")
    def test_data_as_pens(self) -> None:
        """Data that are not pens of an image have the color of pen 1."""
        for device, name in (*COLOR_DEVICES, ("aps_l", "pgplot.ps")):
            with self.subTest(device=device):
                pages: list[Page] = []
                # The last pen of an image is 271.  Colors have those after it.
                for values in ("xa", "qif(xa>271,0.5,xa)"):
                    session = self.session(f"{device} {len(pages)}")
                    session.kappa(
                        "maths",
                        f"exp='{values}+0.5+0*xb'",
                        "out=../pens",
                        "type=_real",
                        "lbound=[241,1]",
                        "ubound=[400,100]",
                    )
                    session.kappa(
                        "display",
                        "in=../pens",
                        "scale=no",
                        "axes=no",
                        "key=no",
                        f"badcol={VIOLET[0]}",
                        "border=yes",
                        f"borstyle='colour={ORANGE[0]}'",
                        f"device={device}",
                    )
                    pages.append(session.page(name))
                self.assertTrue(pages[0] == pages[1], "the colors differ")

    def test_bad_pixels_in_an_ndf(self) -> None:
        """An NDF of color numbers has one of the palette for bad pixels."""
        session = self.session()
        image = session.bad_square()
        session.display("png", f"badcol={ORANGE[0]}", "out=../shown", image=image)
        session.kappa(
            "colcomp",
            *(f"{name}={image}" for name in ("inr", "ing", "inb")),
            "percentiles=[5,95]",
            "device=png",
            f"badcol={ORANGE[0]}",
            "out=../composite",
            "lut=../table",
            "ppm=composite.ppm",
        )
        for name in ("shown", "composite"):
            with self.subTest(ndf=name):
                session.kappa("stats", f"ndf='../{name}(110:190,60:140)'")
                numbers = {
                    session.kappa("parget", parameter, "stats").strip()
                    for parameter in ("minimum", "maximum")
                }
                # Orange is the nearest color in the palette.
                self.assertEqual({float(number) for number in numbers}, {8})
        colors = (session.plots / "composite.ppm").read_text()
        self.assertIn(" ".join(str(level) for level in ORANGE[1]), colors)

    @needs("gs")
    def test_adding_exact_colors(self) -> None:
        """Each command keeps its colors, and does not get those of another."""
        for device, name, _ in ADDING_DEVICES:
            with self.subTest(device=device):
                plain = self.session(f"{device} plain")
                plain.display(device)
                plain.contour(device)
                expected = plain.page(name)

                # The first command also gives a color to the curves, which it
                # does not draw.  The third would draw in that color if the
                # number of its pen were in the graphics database.
                session = self.session(device)
                session.display(
                    device,
                    f"style='colour(border)={ORANGE[0]},colour(curves)={VIOLET[0]}'",
                )
                session.contour(
                    device, f"style='colour(curves)={TEAL[0]}'", "percentiles=[90]"
                )
                session.contour(device, "style=!")
                page = session.page(name)
                self.assertEqual(
                    page.color_box(ORANGE[1]),
                    expected.color_box(PLOT_COLORS["border"]),
                )
                self.assertIsNotNone(page.color_box(TEAL[1]))
                self.assertIsNone(page.color_box(VIOLET[1]))
                contours = PLOT_COLORS["contours"]
                self.assertEqual(page.color_box(contours), expected.color_box(contours))

    @needs("gs")
    def test_hash_in_a_style(self) -> None:
        """A # starts a color on the command line, or else a comment."""
        orange, teal = ORANGE[0], TEAL[0]
        border, ticks = PLOT_COLORS["border"], PLOT_COLORS["ticks"]
        red = PLOT_COLORS["positions"]
        # The style, and the colors of the border and of the ticks.
        cases = (
            (f"colour(border)={orange}", ORANGE[1], ticks),
            (f"width(border)=2,colour(border)={orange.upper()}", ORANGE[1], ticks),
            (f"colour(border)={orange},colour(ticks)={teal}", ORANGE[1], TEAL[1]),
            (f"colour(border,ticks)={orange} # both", ORANGE[1], ORANGE[1]),
            (f"^../comments,colour(ticks)={teal}", red, TEAL[1]),
            (f"^../comments,colour(border)={orange}", ORANGE[1], ticks),
            (f"+colour(border)={orange}", ORANGE[1], ticks),
            ("colour(border)=red # note,colour(ticks)=red", red, ticks),
            ("colour(border)=red#ffbb1,colour(ticks)=red", red, ticks),
            ("colour(border)=red#ffbb123,colour(ticks)=red", red, ticks),
        )
        (self.root / "comments").write_text(
            f"colour(border)=red # {orange}\n{teal}\nwidth(border)=2 {teal}\n"
        )
        for number, (style, *colors) in enumerate(cases):
            with self.subTest(style=style):
                session = self.session(str(number))
                shutil.copy(self.root / "comments", session.root)
                session.display("pdf_l", f"style='{style}'")
                page = session.page("pgplot.pdf")
                for color in {border, ticks, red, ORANGE[1], TEAL[1]}:
                    found = page.color_box(color) is not None
                    self.assertEqual(found, color in colors, color.hex())

    @needs("gs")
    def test_style_is_kept(self) -> None:
        """The next command has the same colors, unless they were temporary."""
        for prefix, kept in (("", True), ("+", False)):
            with self.subTest(prefix=prefix):
                session = self.session("kept" if kept else "temporary")
                style = f"{prefix}colour(border)={ORANGE[0]}"
                session.display("pdf_l", f"style='{style}'")
                self.assertIsNotNone(session.page("pgplot.pdf").color_box(ORANGE[1]))
                session.display("pdf_l")
                box = session.page("pgplot.pdf").color_box(ORANGE[1])
                self.assertEqual(box is not None, kept)

    def test_attributes_in_the_history(self) -> None:
        """The history of an NDF has the attributes that the user typed."""
        session = self.session()
        (session.root / "file").write_text("system(1)=galactic # not #ffbb12\n")
        attributes = f"^../file,title=Like {ORANGE[0]}"
        session.kappa("hisset", f"ndf={session.m31()}", "mode=normal")
        session.kappa(
            "collapse",
            f"in={session.m31()}",
            "out=../row",
            "axis=2",
            f"wcsatts='{attributes}'",
        )
        history = session.kappa("hislist", "ndf=../row")
        text = " ".join(history.split())
        self.assertIn(f"WCSATTS=@{attributes} ", text)
        self.assertIn(f'system(1)=galactic, title=Like {ORANGE[0]}"', text)

    @needs("gs")
    def test_exact_pens(self) -> None:
        """The pens of contours and curves can have colors of their own."""
        pens = f"pens='colour={ORANGE[0]};width=2,colour={TEAL[0]}'"
        session = self.session()
        session.contour("pdf_l", "clear=yes", pens)
        contours = session.page("pgplot.pdf")
        session.kappa(
            "mlinplot",
            f"ndf={session.m31()}",
            "lnindx='100,200'",
            "absaxs=1",
            "device=pdf_l",
            pens,
        )
        for page in (contours, session.page("pgplot.pdf")):
            self.assertIsNotNone(page.color_box(ORANGE[1]))
            self.assertIsNotNone(page.color_box(TEAL[1]))

    def check_shared_process(self, device: str, suffix: str, number: int) -> None:
        """Compare two commands in one process with each in a process of its own."""
        first, second, plot, message = SHARED_PROCESSES[number]
        other = ("pdf_l", ".pdf") if suffix == ".png" else ("png", ".png")
        files = {
            "old": f"old{suffix}",
            "new": f"new{suffix}",
            "other": f"other{other[1]}",
        }
        devices = {
            "old": f"{device};{files['old']}",
            "new": f"{device};{files['new']}",
            "other": f"{other[0]};{files['other']}",
            "bad": f"{device};no/such/directory/{files['old']}",
        }
        commands = [command.format(**devices) for command in (first, second)]

        alone = self.session(f"{device} {number} alone")
        alone.display(devices["old"])
        before = (alone.plots / files["old"]).read_bytes()
        shared = self.session(f"{device} {number} shared")
        shutil.copytree(alone.root, shared.root, dirs_exist_ok=True)

        failures = 0
        for command in commands:
            task, *parameters = command.split()
            result = alone.execute(alone.kappa_path(task), *parameters)
            failures += result.returncode != 0
        self.assertEqual(failures, 0 if message is None else 1)
        text = shared.icl(*commands)

        for session in (alone, shared):
            after = (session.plots / files["old"]).read_bytes()
            self.assertTrue(after == before, f"{files['old']} has changed\n{text}")
        self.assertEqual(shared.files(), alone.files(), text)
        self.assertEqual(text.count("ADAMERR"), failures, text)
        if message is not None:
            self.assertIn(message, text)
        if plot is not None:
            self.assertEqual(alone.files(), {files["old"], files[plot]})
        for name in alone.files() - {files["old"]}:
            same = shared.page(name) == alone.page(name)
            self.assertTrue(same, f"{name} has another plot\n{text}")

    @needs("gs")
    def test_one_process(self) -> None:
        """Commands in one process leave the same files as each in its own."""
        self.need_programs("icl")
        with threads(4) as pool:
            checks = [
                (
                    {"device": device, "first": first, "second": second},
                    pool.submit(
                        self.check_shared_process, device, Path(name).suffix, number
                    ),
                )
                for device, name, _ in FILE_DEVICES
                for number, (first, second, *_) in enumerate(SHARED_PROCESSES)
            ]
        for commands, check in checks:
            with self.subTest(**commands):
                check.result()

    def check_pisa(self, device: str, suffix: str) -> None:
        """Compare commands of PISA in one process with each in its own."""
        pisa = self.starlink / "bin" / "pisa"
        files = {f"old{suffix}", f"new{suffix}"}
        commands = [
            PISAFIT.format(pisa=pisa, again=again, device=f"{device};{name}{suffix}")
            for again, name in (("!", "old"), ("f", "new"))
        ]
        alone = self.session(f"{device} alone")
        alone.environment["PISA_DIR"] = str(pisa)
        alone.display(f"{device};old{suffix}")
        shared = self.session(f"{device} shared")
        shared.environment["PISA_DIR"] = str(pisa)
        shutil.copytree(alone.root, shared.root, dirs_exist_ok=True)

        results = []
        for command in commands:
            task, *parameters = command.split()
            result = alone.execute(str(pisa / task), *parameters, merge=True)
            results.append(result.returncode)
        self.assertEqual(results, [1, 0], messages(result))
        text = shared.icl(*commands, monolith="pisa/pisa_mon")

        self.assertEqual(text.count("ADAMERR"), 1, text)
        self.assertIn("Parameter AGAIN is in NULL state", text)
        self.assertLessEqual(files, alone.files())
        self.assertEqual(shared.files(), alone.files(), text)
        for name in files:
            same = shared.page(name) == alone.page(name)
            self.assertTrue(same, f"{name} has another plot\n{text}")

    @needs("gs")
    def test_pisa_in_one_process(self) -> None:
        """PISAFIT closes its device after an error, so the next can plot."""
        self.need_programs("icl", "pisa/pisa_mon", "pisa/pisafit")
        with threads(4) as pool:
            checks = [
                (device, pool.submit(self.check_pisa, device, Path(name).suffix))
                for device, name, _ in FILE_DEVICES
            ]
        for device, check in checks:
            with self.subTest(device=device):
                check.result()

    def test_pisa_without_an_image(self) -> None:
        """PISAFIT keeps its messages and status if it has not opened a device."""
        self.need_programs("icl")
        pisa = self.starlink / "bin" / "pisa"
        for task, monolith in (("pisafit", "pisa_mon"), ("pisafit4", "pisa_mon4")):
            with self.subTest(task=task):
                self.need_programs(f"pisa/{monolith}", f"pisa/{task}")
                good = PISAFIT.format(pisa=pisa, again="f", device="ps_l;good.ps")
                good = good.replace("pisafit", task, 1)
                bad = good.replace(f"in={pisa}/frame", "in=nothing", 1)
                bad = bad.replace("good.ps", "bad.ps")

                session = self.session(task)
                session.environment["PISA_DIR"] = str(pisa)
                # The texts of the status values are found from the path.
                path = f"{self.starlink / 'bin'}:{session.environment['PATH']}"
                session.environment["PATH"] = path
                _, *parameters = bad.split()
                result = session.execute(str(pisa / task), *parameters, merge=True)
                alone = messages(result)
                self.assertEqual(result.returncode, 1, alone)
                shared = session.icl(good, bad, monolith=f"pisa/{monolith}")

                status = "No user available for input"
                self.assertIn(f"Application exit status PAR__NOUSR, {status}", alone)
                self.assertEqual(shared.count("ADAMERR"), 1, shared)
                self.assertIn(f"ADAMERR  %PAR, {status}", shared)
                errors = error_lines(alone)
                self.assertIn("File 'nothing.sdf' does not seem to exist", errors[0])
                self.assertEqual(errors[-1], "PISAFIT: error producing fit")
                self.assertNotIn("Graphics package not active", errors)
                self.assertEqual(error_lines(shared), errors)
                self.assertEqual(session.files(), {"good.ps"})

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

    def test_gdset_null(self) -> None:
        """GDSET says that the device null draws nothing and writes no file."""
        for name, device in (("name", "null"), ("type", "/null")):
            with self.subTest(device=device):
                session = self.session(name)
                text = session.kappa("gdset", f"device={device}")
                self.assertEqual(
                    " ".join(text.split()),
                    "Nothing will be drawn by default, and no file will be written.",
                )
                session.kappa("linplot", f"ndf={session.m31()}(,150)")
                self.assertEqual(session.files(), set())
                self.assertEqual(session.window_names(), [])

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
                    else:
                        self.assertTrue(session.page(name).is_blank())
                    if path.suffix in (".pdf", ".svg"):
                        size = PAGE[::-1] if device.endswith("_p") else PAGE
                        self.assert_size(session.page_size(name), *size)

    def test_unwritable(self) -> None:
        """A file that cannot be written is an error that names the file."""
        session = self.session()
        text = session.kappa_error("picdef", "mode=cc", "device=no/such/dir/x.ps/ps")
        self.assertIn('Cannot open output file "no/such/dir/x.ps"', text)
        self.assertNotIn("Unknown graphics device", text)
        self.assertEqual(session.files(), set())

    def test_full_disk(self) -> None:
        """A plot that cannot be written whole is an error that names the file."""
        for device in ("ps_l", "pdf_l", "svg_l", "png", "aps_l", "apdf_l", "asvg_l"):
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
                new = f"AGIPS_{name}" if device == "aps_l" else name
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

    def test_null_device(self) -> None:
        """The device null has the pictures of a plot, and makes no file or window."""
        for name, device in (("name", "null"), ("type", "/null")):
            with self.subTest(device=device):
                session = self.session(name)
                session.plots.chmod(0o500)
                session.kappa("gdclear", f"device={device}")
                session.display(device)
                session.contour(device)
                for number, comment in enumerate(("DISPLAY", "CONTOUR"), start=1):
                    session.kappa(
                        "piclist", "name=data", f"picnum={number}", f"device={device}"
                    )
                    text = session.kappa("gdstate", f"device={device}")
                    self.assertIn("The current picture is a DATA picture", text)
                    self.assertIn(f"Comment: KAPPA_{comment}", text)
                self.assertEqual(session.files(), set())
                self.assertEqual(session.window_names(), [])

    def test_removed_device(self) -> None:
        """The error for a removed device names others to use."""
        session = self.session()
        text = session.kappa_error("picdef", "mode=cc", "device=gif_l")
        self.assertIn("'gif_l' is no longer available", text)
        self.assertIn("'png'", text)
        self.assertIn("'pdf_l'", text)
        self.assertEqual(session.files(), set())

    def test_window_device(self) -> None:
        """Each window has the plot of its own device, and there is no file."""
        session = self.session()
        for number, (device, name) in enumerate(WINDOW_DEVICES.items(), start=1):
            with self.subTest(device=device):
                session.outline(device, "mode=cc", f"fraction={number / 10}")
                self.assertIn(name, session.window_names())
        self.assertEqual(session.window_names(), sorted(WINDOW_DEVICES.values()))
        self.assertEqual(session.files(), set())
        plots = {session.window(name).pixels for name in WINDOW_DEVICES.values()}
        self.assertEqual(len(plots), len(WINDOW_DEVICES))

    def test_drawing_in_a_window(self) -> None:
        """Commands add to a window, which shows what a PNG file of its size does."""
        expected = self.session("png").display_in_png(*WINDOW_SIZE)
        session = self.session()
        session.display("xwindows")
        image = session.window("xwindows")
        self.assertEqual(image.difference(expected), 0)
        session.contour("xwindows")
        session.mark("xwindows")
        for what in ("contours", "positions"):
            with self.subTest(what=what):
                color = PLOT_COLORS[what]
                self.assertEqual(image.places(color), [])
                self.assertTrue(session.window("xwindows").places(color))
        # Most of the image is as it was, between the contours.
        drawn = image.width * image.height - len(image.places(bytes(3)))
        changed = image.difference(session.window("xwindows"))
        self.assertLess(changed, drawn / 2)

    def test_window_names(self) -> None:
        """The device xwindows has short names, in upper case too."""
        session = self.session()
        for name in WINDOW_NAMES:
            with self.subTest(name=name):
                session.outline(name, "mode=cc")
                self.assertEqual(session.window_names(), ["xwindows"])

    def test_no_window(self) -> None:
        """The error for a window that cannot be opened names other devices."""
        session = self.session()
        session.environment["GIZA_WINDOW_PROGRAM"] = "/no/such/program"
        for device in WINDOW_DEVICES:
            with self.subTest(device=device):
                text = session.kappa_error("picdef", "mode=cc", f"device={device}")
                self.assertIn("/no/such/program", text)
                self.assertIn("Problems opening workstation", text)
                self.assertIn(f"'{device}' is a window", text)
                self.assertIn("'png'", text)
                self.assertIn("'pdf_l'", text)
                self.assertEqual(session.files(), set())

    def xmake(self, session: Session, *arguments: str) -> None:
        """Make a window, with xmake as a user finds it."""
        session.run(str(self.starlink / "bin" / "xmake"), *arguments)

    def test_xmake(self) -> None:
        """The commands in the documents make a window, and KAPPA draws in it."""
        session = self.session()
        for options, size in XMAKE_COMMANDS:
            for last in (False, True):
                words = options.split()
                words.insert(len(words) if last else 0, "xwindows")
                with self.subTest(command=" ".join(words)):
                    self.xmake(session, *words)
                    self.assertEqual(session.window_names(), ["xwindows"])
                    page = session.window("xwindows")
                    self.assertEqual((page.width, page.height), size)
                    session.outline("xwindows", "mode=cc")
                    plot = session.window("xwindows")
                    self.assertEqual((plot.width, plot.height), size)
                    self.assertGreater(plot.difference(page), 0)
                    session.run(str(self.starlink / "bin" / "xdestroy"), "xwindows")
                    self.assertEqual(session.window_names(), [])

    def test_xmake_colors(self) -> None:
        """The colors of xmake are those of the paper and of the first pen."""
        session = self.session()
        self.xmake(session, "xwindows", "-bg", "lightblue", "-fore", "#336699")
        self.assertEqual(session.window("xwindows").pixels[:3], b"\xad\xd8\xe6")
        text = session.kappa("gdstate", "device=xwindows")
        for pen, *color in ((0, 0.678, 0.847, 0.902), (1, 0.2, 0.4, 0.6)):
            values = " +".join(f"{part:.3f}" for part in color)
            self.assertRegex(text, f"(?m)^ +{pen} +{values} ")

    def test_xmake_options(self) -> None:
        """xmake has the options of GWM, which can be abbreviated."""
        session = self.session()
        for options, size in XMAKE_OPTIONS:
            with self.subTest(options=options):
                self.xmake(session, "window", *options.split())
                page = session.window("window")
                self.assertEqual((page.width, page.height), size)
                session.run(str(self.starlink / "bin" / "xdestroy"), "window")

    def test_xmake_with_defaults(self) -> None:
        """xmake has the size in the user's file, unless it is given another one."""
        session = self.session()
        path = Path(session.environment["HOME"]) / ".Xdefaults"
        path.write_text(XMAKE_DEFAULTS)
        for options, size in XMAKE_WITH_DEFAULTS:
            with self.subTest(options=options):
                self.xmake(session, "window", *options.split())
                page = session.window("window")
                session.run(str(self.starlink / "bin" / "xdestroy"), "window")
                self.assertEqual((page.width, page.height), size)

    def test_xmake_requests(self) -> None:
        """xmake asks the window program for the place, the title and the display."""
        session = self.session()
        stub = session.root / "giza-window"
        stub.write_text(
            '#!/bin/sh\nprintf "%s\\n" "$DISPLAY/$WAYLAND_DISPLAY" "$@" > ../request\n'
        )
        stub.chmod(0o700)
        session.environment["GIZA_WINDOW_PROGRAM"] = str(stub)
        program = str(self.starlink / "bin" / "xmake")

        def request() -> list[str]:
            return (session.root / "request").read_text().splitlines()

        for options, wanted in XMAKE_REQUESTS:
            with self.subTest(options=options):
                result = session.execute(program, "name", *options)
                self.assertEqual(result.returncode, 0)
                self.assertEqual(request(), ["/", "make", "name", *wanted])
                other_edge = "-0" in " ".join(options)
                self.assertIs(b"upper left corner" in result.stderr, other_edge)

        # The display of the caller stays as it is if it is named.
        session.environment.update(DISPLAY=":8", WAYLAND_DISPLAY="wayland-8")
        for command in ("xmake", "xdestroy"):
            for option in ("-d", "-disp", "-display"):
                for display, seen in ((":8", ":8/wayland-8"), (":9", ":9/")):
                    with self.subTest(command=command, option=option, display=display):
                        path = str(self.starlink / "bin" / command)
                        session.run(path, option, display, "window")
                        self.assertEqual(request()[0], seen)

    def test_xmake_errors(self) -> None:
        """xmake says what is wrong, and makes no window."""
        session = self.session()
        program = str(self.starlink / "bin" / "xmake")
        for arguments, wanted in XMAKE_ERRORS:
            with self.subTest(arguments=arguments):
                result = session.execute(program, *arguments.split())
                self.assertEqual(result.returncode, 1)
                text = result.stderr.decode()
                self.assertRegex(text, "^xmake: ")
                self.assertIn(wanted, text)
                self.assertNotIn("giza-window", text)
                self.assertNotIn("--", text)
                self.assertEqual(result.stdout, b"")
                self.assertEqual(session.window_names(), [])
        self.xmake(session, "xwindows")
        result = session.execute(program, "xwindows", "-width", "200")
        self.assertEqual(result.returncode, 1)
        self.assertEqual(result.stderr, b"xmake: There is already a window xwindows\n")
        self.assertEqual(session.window("xwindows").width, WINDOW_SIZE[0])

    def test_xmake_unusable_defaults(self) -> None:
        """xmake makes a window, and says which lines of the user's file it cannot use."""
        session = self.session()
        path = Path(session.environment["HOME"]) / ".Xdefaults"
        # The value of the last line is not UTF-8.
        lines = (
            b"gwm*geometry: wide\ngwm*background: nocolor\ngwm*foreground: gr\xfcn\n"
        )
        path.write_bytes(lines)
        for name in ("xwindows", "xwindows2"):
            with self.subTest(name=name):
                program = str(self.starlink / "bin" / "xmake")
                result = session.execute(program, name)
                self.assertEqual((result.returncode, result.stdout), (0, b""))
                text = result.stderr.decode("latin-1")
                found = re.findall(
                    r'(?m)^xmake: The value "(.*)" of (\w+) in (.*) cannot be used$',
                    text,
                )
                self.assertEqual(
                    found,
                    [
                        ("wide", "geometry", str(path)),
                        ("nocolor", "background", str(path)),
                        ("gr\xfcn", "foreground", str(path)),
                    ],
                )
                self.assertEqual(len(text.splitlines()), len(found))
                page = session.window(name)
                self.assertEqual((page.width, page.height), WINDOW_SIZE)
                self.assertFalse(any(page.pixels))
        # A command that makes a window does not say it.
        result = session.execute(session.kappa_path("gdclear"), "device=x3windows")
        self.assertEqual((result.returncode, messages(result).strip()), (0, ""))
        self.assertIn("xwindows3", session.window_names())

    def test_help(self) -> None:
        """xmake and xdestroy say how they are used, and do nothing else."""
        session = self.session()
        # Nothing may need the window program.
        session.environment["GIZA_WINDOW_PROGRAM"] = "/none"
        for command, option in (("xmake", "-geometry"), ("xdestroy", "-display")):
            program = str(self.starlink / "bin" / command)
            for asked in ("-help", "--help", "-h"):
                for others in ((), ("xwindows",), ("xwindows", "-display", ":8")):
                    with self.subTest(command=command, asked=asked, others=others):
                        result = session.execute(program, *others, asked)
                        self.assertEqual((result.returncode, result.stderr), (0, b""))
                        text = result.stdout.decode()
                        self.assertRegex(text, f"^Usage: {command} name ")
                        self.assertRegex(text, f"(?m)^  {option} ")
                        self.assertLess(max(map(len, text.splitlines())), 80)

        # The help of xmake has all its options, and a value is not one of them.
        text = session.run(str(self.starlink / "bin" / "xmake"), "-help").decode()
        script = (self.starlink / "bin" / "xmake").read_text()
        found = re.search(r'(?s)^options="(.*?)"', script, re.MULTILINE)
        self.assertIsNotNone(found)
        for option in found[1].split() if found else ():
            self.assertRegex(text, rf"(?<!\S){option}\b")
        session.environment.pop("GIZA_WINDOW_PROGRAM")
        self.xmake(session, "window", "-title", "-help")
        self.assertEqual(session.window_names(), ["window"])

    def test_xmake_after_closing(self) -> None:
        """xmake makes a window anew if its user has closed it."""
        session = self.session()
        program = str(self.starlink / "bin" / "xmake")
        # A window whose name starts with that of another is left as it is.
        others = ["my", "my window 2"]
        for name in others:
            self.xmake(session, name)
        session.close("my")
        others[0] += "\tclosed"
        for name in ("xwindows", "my window", " *", "x.indows"):
            with self.subTest(name=name):
                self.xmake(session, name, "-bg", "red")
                session.close(name)
                self.assertIn(f"{name}\tclosed", session.window_names())
                result = session.execute(program, name, "-geometry", "600x400")
                self.assertEqual((result.returncode, result.stderr), (0, b""))
                self.assertIn(name, session.window_names())
                page = session.window(name)
                self.assertEqual((page.width, page.height), (600, 400))
                self.assertFalse(any(page.pixels), "the paper is not black")
                self.assertLess(set(others), set(session.window_names()))

    def test_xmake_keeps_a_window(self) -> None:
        """xmake removes no window if it makes none, not even a closed one."""
        session = self.session()
        program = str(self.starlink / "bin" / "xmake")
        # The name of the last one ends with that of the window that is open.
        for name in ("xwindows", "xwindows2", "my xwindows2"):
            self.xmake(session, name)
        session.outline("xwindows", "mode=cc")
        session.close("xwindows")
        session.close("my xwindows2")
        names = session.window_names()
        closed = {"xwindows\tclosed", "my xwindows2\tclosed"}
        self.assertEqual(set(names), closed | {"xwindows2"})
        plot = session.window("xwindows").pixels
        wrong = [options.split() for options, _ in XMAKE_ERRORS if options]
        wrong += [["xwindows\tclosed"], ["xwindows\nxwindows"], ["xwindows2"]]
        for arguments in wrong:
            with self.subTest(arguments=arguments):
                result = session.execute(program, *arguments)
                self.assertEqual(result.returncode, 1)
                self.assertEqual(session.window_names(), names)
                self.assertEqual(session.window("xwindows").pixels, plot)

    def test_window_program_is_missing(self) -> None:
        """xmake and xdestroy fail if they cannot run the window program."""
        session = self.session()
        session.environment["GIZA_WINDOW_PROGRAM"] = "/none"
        for command in ("xmake", "xdestroy"):
            with self.subTest(command=command):
                path = str(self.starlink / "bin" / command)
                result = session.execute(path, "xwindows")
                self.assertEqual(result.returncode, 1)
                self.assertIn(b"/none", result.stderr)

    def test_xdestroy(self) -> None:
        """xdestroy removes one window, and a missing one is only a message."""
        session = self.session()
        program = str(self.starlink / "bin" / "xdestroy")
        self.xmake(session, "xwindows")
        self.xmake(session, "xwindows2")
        for left in (["xwindows2"], ["xwindows2"]):
            result = session.execute(program, "xwindows")
            self.assertEqual(result.returncode, 0)
            self.assertEqual(session.window_names(), left)
        self.assertEqual(result.stderr, b"xdestroy: There is no window xwindows\n")
        for arguments in ((), ("xwindows2", "other"), ("xwindows2", "-geometry")):
            with self.subTest(arguments=arguments):
                result = session.execute(program, *arguments)
                self.assertEqual(result.returncode, 1)
                self.assertRegex(result.stderr.decode(), "^xdestroy: ")
                self.assertEqual(session.window_names(), ["xwindows2"])

    def test_output_of_a_command(self) -> None:
        """A SMURF script gets the output of a command that starts the window program.

        It does not wait for the end of that program, and writes no file.
        """
        self.need_programs("smurf/starutil.py")
        for buffer in (True, False):
            with self.subTest(buffer=buffer):
                session = self.session(f"buffer {buffer}")
                command = f"$KAPPA_DIR/display in={session.m31()} mode=faint "
                command += "device=xwindows; status=$?; touch ../end; exit $status"
                script = session.root / "script.py"
                script.write_text(
                    "import sys\n"
                    f"sys.path.insert(0, {str(self.starlink / 'bin' / 'smurf')!r})\n"
                    "import starutil\n"
                    f"text = starutil.invoke({command!r}, buffer={buffer})\n"
                    "print('OUTPUT', repr(text))\n"
                )
                session.plots.chmod(0o500)
                text = session.run(sys.executable, str(script)).decode()
                end = (session.root / "end").stat().st_mtime
                self.assertLess(time.time() - end, 5)
                self.assertRegex(text, "OUTPUT .*Data will be scaled from")
                self.assertEqual(session.window_names(), ["xwindows"])

    def test_gdnames(self) -> None:
        """The list of devices has those that can be opened, and no others."""
        text = self.session().kappa("gdnames")
        names = set(re.findall(r"^(\w+) +\([\w/]+\) ", text, re.MULTILINE))
        self.assertLessEqual(NEW_DEVICES | {"png", "ps_l", "aps_l", "null"}, names)
        self.assertLessEqual(set(WINDOW_DEVICES), names)
        self.assertEqual(REMOVED_DEVICES & names, set())


def main() -> None:
    """Run the tests, or record the baseline."""
    parser = argparse.ArgumentParser(description="Test the files that KAPPA writes.")
    action = parser.add_mutually_exclusive_group(required=True)
    action.add_argument("--starlink", type=Path, metavar="DIR", help="test DIR")
    action.add_argument(
        "--record", type=Path, metavar="DIR", help="write the baseline from DIR"
    )
    arguments, others = parser.parse_known_args()

    starlink = installed_starlink(parser, arguments.starlink or arguments.record)
    if arguments.record:
        if others:
            parser.error(f"not known: {' '.join(others)}")
        record(starlink)
        return

    FileDeviceTest.baseline = json.loads(BASELINE.read_text())
    run_tests(starlink, others)


if __name__ == "__main__":
    main()
