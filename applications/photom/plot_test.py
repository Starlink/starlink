#!/usr/bin/env python3
"""Test the plots of PHOTOM in files and in windows, with a program as the user.

Usage:
    python3 -I plot_test.py --starlink DIR [-v] [PhotomTest.NAME ...]

DIR is an installed Starlink that has PHOTOM, KAPPA and giza-window.

Only the standard library is needed.  plot_session.py, which KAPPA's tests share,
runs the commands, with a home directory, parameter files and windows that are
only there for the test.  The windows are on no screen.
"""

from __future__ import annotations

import argparse
import functools
import itertools
import subprocess
import sys
import unittest
from collections.abc import Callable
from pathlib import Path
from typing import NamedTuple

# Python does not look for modules in this directory if it runs with -I.
KAPPA = Path(__file__).resolve().parent.parent / "kappa"
sys.path.insert(0, str(KAPPA))

from plot_session import (
    LEFT,
    MIDDLE,
    RIGHT,
    TIME_LIMIT,
    WINDOW_SIZE,
    CommandFailure,
    Page,
    PlotTest,
    Session,
    installed_starlink,
    messages,
    read_png,
    run_tests,
)
from window_test import WINDOW, with_user

# The image that PHOTOM has for its test, which has 64 by 64 pixels.
SIZE = 64

# Stars of that image that are far from its edges and from each other.
STARS = ((36.8, 10.1), (53.6, 13.2), (38.5, 51.8))

# A place without a star.
SKY = (25.0, 28.0)

# Data values that show the stars.
LEVELS = ("low=2600", "high=4500")

# How the stars are measured.
MEASURE = ("semim=4", "eccen=0", "angle=0", "photon=1", "optima=no")

# Lines that are wide enough to have pixels of the full color.
WIDE = "width(curves)=5"

RED = b"\xff\x00\x00"
GREEN = b"\x00\xff\x00"
BLUE = b"\x00\x00\xff"
YELLOW = b"\xff\xff\x00"

Action = Callable[[], None]


class Result(NamedTuple):
    """What PHOTOM writes about a star to its file of results."""

    x: float
    y: float
    magnitude: float
    sky: float
    signal: float


def execute(
    session: Session, task: str, *parameters: str, lines: tuple[str, ...] = ()
) -> subprocess.CompletedProcess[bytes]:
    """Run a task of PHOTOM with what a user types, whatever its result."""
    command = [str(session.starlink / "bin" / "photom" / task), *parameters]
    environment = dict(session.environment)
    if lines:
        # PHOTOM gets its commands at a prompt.
        del environment["ADAM_NOPROMPT"]
    with session.started(
        command,
        environment,
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
    ) as process:
        typed = "".join(f"{line}\n" for line in lines).encode()
        try:
            output, _ = process.communicate(typed, timeout=TIME_LIMIT)
        except subprocess.TimeoutExpired:
            raise CommandFailure(
                f"took more than {TIME_LIMIT} seconds: {' '.join(command)}"
            ) from None
    return subprocess.CompletedProcess(command, process.returncode, output)


def photom(
    session: Session, task: str, *parameters: str, lines: tuple[str, ...] = ()
) -> str:
    """Run a task of PHOTOM that must succeed, and return what it prints."""
    result = execute(session, task, *parameters, lines=lines)
    if result.returncode != 0:
        raise CommandFailure(
            f"exit {result.returncode}: {' '.join(result.args)}\n{messages(result)}"
        )
    return messages(result)


def photom_error(
    session: Session, task: str, *parameters: str, lines: tuple[str, ...] = ()
) -> str:
    """Run a task of PHOTOM that must fail, and return what it prints."""
    result = execute(session, task, *parameters, lines=lines)
    # The status is 1 after an error.  After a crash it is another one.
    if result.returncode != 1:
        raise CommandFailure(
            f"exit {result.returncode} instead of an error: "
            f"{' '.join(result.args)}\n{messages(result)}"
        )
    return messages(result)


def results(session: Session, name: str = "photom.dat") -> list[Result]:
    """Read the file of results."""
    stars = []
    for line in (session.plots / name).read_text().splitlines():
        if line.strip() and not line.startswith("#"):
            _, x, y, magnitude, _, sky, signal, *_ = line.split()
            stars.append(
                Result(*(float(word) for word in (x, y, magnitude, sky, signal)))
            )
    return stars


def show(session: Session, image: str, *parameters: str) -> None:
    """Fill the height of the window with an image."""
    photom(session, "photgrey", image, *whole(SIZE), *LEVELS, *parameters)


def whole(size: int) -> tuple[str, ...]:
    """Return the parameters of PHOTGREY for all of an image."""
    return "xstart=1", f"xend={size}", "ystart=1", f"yend={size}"


def place(x: float, y: float) -> tuple[float, float]:
    """Return where a position of the image is in the window, in pixels."""
    width, height = WINDOW_SIZE
    scale = height / SIZE
    return (width - height) / 2 + x * scale, height - y * scale


def click(
    session: Session, position: tuple[float, float], button: int = LEFT
) -> Action:
    """Return a click at a position of the image."""
    return functools.partial(session.click, WINDOW, *place(*position), button)


def press(session: Session, key: str) -> Action:
    """Return a press of a key."""
    return functools.partial(session.press, WINDOW, key)


class PhotomTest(PlotTest):
    """The tasks of PHOTOM that draw something."""

    @classmethod
    def setUpClass(cls) -> None:
        """Skip the tests if there is no PHOTOM."""
        if not (cls.starlink / "bin" / "photom" / "photom_mon").exists():
            raise unittest.SkipTest("not found: photom/photom_mon")

    @property
    def image(self) -> str:
        """Return the parameter with the image of PHOTOM's own test."""
        return f"in={self.starlink}/share/photom/testphotom"

    def measured(self, session: Session, *parameters: str) -> list[Result]:
        """Measure the stars at positions in a file."""
        positions = session.plots / "positions.dat"
        positions.write_text(
            "".join(f"{number} {x} {y}\n" for number, (x, y) in enumerate(STARS, 1))
        )
        photom(
            session,
            "photom",
            *(self.image, "resfile=from_file.dat", *MEASURE, *parameters),
            lines=("f", "positions.dat", "e"),
        )
        return results(session, "from_file.dat")

    def interact(
        self,
        session: Session,
        *actions: Action,
        image: str | None = None,
        parameters: tuple[str, ...] = (),
        commands: tuple[str, ...] = ("m", "e"),
    ) -> str:
        """Run PHOTOM while a user clicks."""
        return with_user(
            session,
            functools.partial(
                photom,
                session,
                "photom",
                *(image or self.image, "resfile=photom.dat", f"device={WINDOW}"),
                *(*MEASURE, *parameters),
                lines=commands,
            ),
            *actions,
        )

    def assert_same(self, found: list[Result], expected: list[Result]) -> None:
        """Compare measurements of stars."""
        self.assertEqual(len(found), len(expected))
        for star, other in zip(found, expected):
            self.assertAlmostEqual(star.x, other.x, delta=0.06)
            self.assertAlmostEqual(star.y, other.y, delta=0.06)
            self.assertAlmostEqual(star.magnitude, other.magnitude, delta=0.01)
            self.assertAlmostEqual(star.sky, other.sky, delta=1)

    def assert_circle(
        self, page: Page, color: bytes, center: tuple[float, float], radius: float
    ) -> None:
        """Check that all pixels of a color are on a circle in the image."""
        x, y = place(*center)
        radius *= WINDOW_SIZE[1] / SIZE
        places = page.places(color)
        self.assertGreater(len(places), 4 * radius)
        for row, column in places:
            distance = ((column + 0.5 - x) ** 2 + (row + 0.5 - y) ** 2) ** 0.5
            self.assertAlmostEqual(distance, radius, delta=4)

    def test_measure(self) -> None:
        """Stars that are clicked at have the values of those in a file."""
        session = self.session()
        show(session, self.image, f"device={WINDOW}")
        text = self.interact(
            session,
            *(click(session, star) for star in STARS),
            click(session, STARS[0], RIGHT),
        )
        self.assertIn("press the left mouse button or 1 to measure a star", text)
        self.assertNotIn("to measure the sky", text)
        self.assert_same(results(session), self.measured(session))

    def test_keys(self) -> None:
        """The keys 1 and 0 do the same as the buttons, where the cursor is."""
        session = self.session()
        show(session, self.image, f"device={WINDOW}")
        self.interact(
            session,
            *(click(session, STARS[0]), press(session, "1"), press(session, "0")),
        )
        self.assert_same(results(session), 2 * self.measured(session)[:1])

    def test_position_without_centroid(self) -> None:
        """A star is measured where the user clicks if there is no centroiding."""
        session = self.session()
        show(session, self.image, f"device={WINDOW}")
        self.interact(
            session,
            click(session, (20.25, 40.75)),
            press(session, "."),
            parameters=("centro=no",),
        )
        (star,) = results(session)
        self.assertAlmostEqual(star.x, 20.25, delta=0.13)
        self.assertAlmostEqual(star.y, 40.75, delta=0.13)

    def test_outside(self) -> None:
        """Positions beside the image are ignored, and do not end the command."""
        session = self.session()
        show(session, self.image, f"device={WINDOW}")
        self.interact(
            session,
            click(session, (-5, 30)),
            click(session, STARS[1]),
            click(session, STARS[1], RIGHT),
        )
        self.assert_same(results(session), self.measured(session)[1:2])

    def test_apertures(self) -> None:
        """The apertures have their radii and colors, and STYLE changes them."""
        styles = {
            "none": (GREEN, RED),
            "sky": (GREEN, YELLOW),
            "star": (YELLOW, RED),
        }
        for name, (star_color, sky_color) in styles.items():
            with self.subTest(changed=name):
                session = self.session(name)
                show(session, self.image, f"device={WINDOW}")
                self.interact(
                    session,
                    click(session, SKY, MIDDLE),
                    click(session, STARS[0]),
                    press(session, "."),
                    parameters=(
                        "concen=no",
                        f"style='{WIDE},colour({name})=yellow'",
                    ),
                )
                page = session.window(WINDOW)
                (star,) = results(session)
                self.assert_circle(page, star_color, (star.x, star.y), 4)
                self.assert_circle(page, sky_color, SKY, 4)

    def test_style_of_all(self) -> None:
        """A color for all curves is used for each aperture."""
        session = self.session()
        show(session, self.image, f"device={WINDOW}")
        self.interact(
            session,
            click(session, STARS[0]),
            press(session, "."),
            parameters=(f"style='{WIDE},colour=yellow'",),
        )
        page = session.window(WINDOW)
        self.assertFalse(page.places(GREEN) or page.places(RED))
        self.assertGreater(len(page.places(YELLOW)), 300)

    def test_optimal(self) -> None:
        """The first star is the PSF star, and has a blue aperture."""
        session = self.session()
        show(session, self.image, f"device={WINDOW}")
        text = self.interact(
            session,
            click(session, STARS[2]),
            click(session, STARS[1]),
            press(session, "."),
            parameters=("optima=yes", "clip=4", "see=3", f"style='{WIDE}'"),
        )
        first = text.index("to measure the PSF star")
        self.assertGreater(text.index("to measure a star"), first)
        page = session.window(WINDOW)
        self.assert_circle(page, BLUE, STARS[2], 4)
        self.assert_circle(page, GREEN, STARS[1], 4)

    def test_shape(self) -> None:
        """The aperture gets the shape that the user selects, and is used."""
        session = self.session()
        show(session, self.image, f"device={WINDOW}")
        text = self.interact(
            session,
            # The first change is of the semi-major axis, the others are of the
            # eccentricity and the angle.
            *(click(session, SKY, button) for button in (MIDDLE, LEFT, MIDDLE)),
            *(press(session, key) for key in "2120"),
            commands=("i", "v", "e"),
        )
        words = [line.split() for line in text.splitlines()]
        shown = [line[-1] for line in words if line[:1] == ["SEMI-MAJOR"]]
        self.assertEqual(shown, ["4.00", "4.40"])
        shown = [line[-1] for line in words if line[:1] == ["ECCENTRICITY"]]
        self.assertEqual(shown, ["0.00", "0.20", "0.40"])
        shown = [line[-1] for line in words if line[:1] == ["ORIENTATION"]]
        self.assertEqual(shown, ["0.0", "7.5"])
        for value, expected in (("semim", 4.4), ("eccen", 0.4), ("angle", 7.5)):
            found = session.run(
                *(str(self.starlink / "bin" / "kappa" / "parget"), value, "photom")
            )
            self.assertAlmostEqual(float(found), expected, places=4)

    def test_origin(self) -> None:
        """The pixel origin of the image changes the positions, but not the values."""
        session = self.session()
        session.kappa("ndfcopy", self.image, "out=moved")
        session.kappa("setorigin", "moved", "origin=[101,-49]")
        show(session, "in=moved", f"device={WINDOW}")
        self.interact(
            session,
            *(click(session, star) for star in STARS),
            press(session, "."),
            image="in=moved",
        )
        expected = [
            star._replace(x=star.x + 100, y=star.y - 50)
            for star in self.measured(session)
        ]
        self.assert_same(results(session), expected)

    def test_other_image(self) -> None:
        """An image can be measured on the display of another one."""
        session = self.session()
        session.kappa("ndfcopy", self.image, "out=sky")
        session.kappa(
            *("setsky", "sky", "positions=!", "coords=eq(j2000)", "epoch=2000"),
            *("projtype=gnomonic", "lon='10 0 0'", "lat='20 0 0'", "refcode=cc"),
            *("pixelsize=1", "orient=0"),
        )
        session.kappa("compave", "sky", "out=small", "compress=2")
        session.kappa(
            *("display", "small", "mode=scale", *LEVELS, "axes=no", "margin=0"),
            f"device={WINDOW}",
        )
        text = self.interact(
            session,
            *(click(session, star) for star in STARS),
            press(session, "."),
            image="in=sky",
        )
        self.assertRegex(text, "SKY Domain")
        self.assert_same(results(session), self.measured(session))

    def test_large_aperture(self) -> None:
        """An aperture that needs more workspace is measured as in a file."""
        session = self.session()
        session.kappa("pixdupe", self.image, "out=large", "expand=6")
        center = SIZE / 2, SIZE / 2
        (session.plots / "positions.dat").write_text(f"1 {3 * SIZE} {3 * SIZE}\n")
        photom(
            session,
            *("photgrey", "in=large", *whole(6 * SIZE), *LEVELS, f"device={WINDOW}"),
        )
        self.interact(
            session,
            # Each click makes the aperture larger.
            *(click(session, center, MIDDLE) for _ in range(4)),
            click(session, center, RIGHT),
            click(session, center),
            click(session, center, RIGHT),
            image="in=large",
            parameters=(
                *("semim=100", "concen=no", "centro=no", "skyest=4"),
                *("sky=2700", "skysig=10", "skymag=50"),
            ),
            commands=("i", "m", "f", "positions.dat", "v", "e"),
        )
        clicked, from_file = results(session)
        self.assertEqual(clicked.signal, from_file.signal)
        self.assertEqual(clicked.magnitude, from_file.magnitude)

    def test_no_image(self) -> None:
        """PHOTOM says so if there is no image on the display."""
        session = self.session()
        session.kappa("gdclear", f"device={WINDOW}")
        text = photom_error(
            session,
            "photom",
            *(self.image, "resfile=photom.dat", f"device={WINDOW}", *MEASURE),
            lines=("m", "e"),
        )
        self.assertIn("Image has not been properly displayed", text)

    def test_no_cursor(self) -> None:
        """PHOTOM says so if the device has no cursor."""
        session = self.session()
        show(session, self.image, "device=image.ps/ps")
        text = photom_error(
            session,
            "photom",
            *(self.image, "resfile=photom.dat", "device=image.ps/ps", *MEASURE),
            lines=("m", "e"),
        )
        self.assertIn("Device not suitable. It does not have a cursor", text)

    def test_closed_window(self) -> None:
        """The results are kept if the user closes the window."""
        session = self.session()
        show(session, self.image, f"device={WINDOW}")
        text = with_user(
            session,
            functools.partial(
                photom_error,
                session,
                "photom",
                *(self.image, "resfile=photom.dat", f"device={WINDOW}", *MEASURE),
                lines=("m", "e"),
            ),
            click(session, STARS[0]),
            functools.partial(session.close, WINDOW),
        )
        self.assertIn("The graphics cursor could not be read", text)
        self.assert_same(results(session), self.measured(session)[:1])

    def test_null_device(self) -> None:
        """PHOTOM goes on without a device, and can ask for one again."""
        session = self.session()
        text = photom(
            session,
            *("photom", self.image, "resfile=photom.dat", *MEASURE),
            lines=("m", "!", "i", "!", "v", "e"),
        )
        self.assertEqual(text.count("DEVICE - "), 2, text)
        self.assertIn("Semim", text)

    def test_one_process(self) -> None:
        """Tasks that run in one process each close the device."""
        session = self.session()
        (session.plots / "positions.dat").write_text("1 10 10\n")
        limits = " ".join((*whole(SIZE), *LEVELS))
        text = session.icl(
            f"photgrey {self.image} {limits} device=one.png/png",
            "photgrey nosuchimage",
            f"photgrey {self.image} {limits} device=no/such/directory/a.png/png",
            f"photgrey {self.image} {limits} axes=yes device=two.png/png",
            f"photopt {self.image} semim=3 eccen=0 angle=0 padu=1 sature=1e9 "
            "inner=1.5 outer=2.5 np=50 range=90 device=three.png/png",
            monolith="photom/photom_mon",
        )
        self.assertNotIn("contexts", text)
        for name in ("one.png", "two.png", "three.png"):
            self.assertTrue((session.plots / name).exists(), text)

    def test_photgrey_section(self) -> None:
        """A part of an image has its own pixels, and the co-ordinates of the whole."""
        session = self.session()
        photom(
            session,
            *("photgrey", self.image, "xstart=21", "xend=52", "ystart=5"),
            *("yend=36", *LEVELS, "device=part.png/png"),
        )
        page = read_png(session.plots / "part.png")
        self.assertTrue(page.is_gray())
        session.kappa("piclist", "name=data", "picnum=last", "device=part.png/png")
        text = session.kappa("gdstate", "device=part.png/png", "frame=pixel")
        for expected in ("20", "52", "4", "36"):
            self.assertRegex(text, rf"(?<![\d.]){expected}(\.0*)?(?![\d.])")

    def test_photgrey_axes(self) -> None:
        """Axes are drawn on request, in the style of the user."""
        session = self.session()
        show(session, self.image, "device=plain.png/png")
        self.assertTrue(read_png(session.plots / "plain.png").is_gray())
        style = "style='colour(border)=yellow,width(border)=5'"
        show(session, self.image, "axes=yes", style, "device=axes.png/png")
        page = read_png(session.plots / "axes.png")
        self.assertGreater(len(page.places(YELLOW)), 1000)

    def test_photopt(self) -> None:
        """PHOTOPT draws six graphs in the current picture, in the style of the user."""
        session = self.session()
        command = (
            *("photopt", self.image, "semim=3", "eccen=0", "angle=0", "padu=1"),
            *("sature=1e9", "inner=1.5", "outer=2.5", "np=50", "range=90"),
        )
        style = "style='colour(curves)=yellow,width(curves)=3,colour(markers)=red'"
        photom(session, *command, style, "device=graphs.png/png")
        page = read_png(session.plots / "graphs.png")
        self.assertGreater(len(page.places(YELLOW)), 1000)
        rows = sorted({row for row, _ in page.places(RED)})
        gaps = [after - row for row, after in itertools.pairwise(rows)]
        # There are three graphs with markers.
        self.assertEqual(sum(gap > page.height / 20 for gap in gaps), 2)

        # They can be in a part of the page, and do not clear the rest.
        session.kappa("gdclear", "device=half.png/png")
        session.select_corner("half.png/png", "tr")
        photom(session, *command, "device=half.png/png")
        page = read_png(session.plots / "half.png")
        used = [
            offset // 3
            for offset in range(0, len(page.pixels), 3)
            if page.pixels[offset : offset + 3] != page.pixels[:3]
        ]
        self.assertTrue(used)
        self.assertGreater(min(offset % page.width for offset in used), page.width / 2)
        self.assertLess(max(offset // page.width for offset in used), page.height / 2)

        text = photom_error(session, *command, "device=!")
        self.assertIn("PHOTOPT: Error drawing the differences.", text)


def main() -> None:
    """Run the tests."""
    parser = argparse.ArgumentParser(description="Test the plots of PHOTOM.")
    parser.add_argument(
        "--starlink", type=Path, metavar="DIR", required=True, help="test DIR"
    )
    arguments, others = parser.parse_known_args()
    run_tests(installed_starlink(parser, arguments.starlink), others)


if __name__ == "__main__":
    main()
