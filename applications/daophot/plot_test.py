#!/usr/bin/env python3
"""Test DAOGREY, DAOPLOT and DAOCURS, with a program as the user.

Usage:
    python3 -I plot_test.py --starlink DIR [-v] [DaophotTest.NAME ...]

DIR is an installed Starlink that has DAOPHOT, KAPPA and giza-window.

Only the standard library is needed.  plot_session.py, which KAPPA's tests share,
runs the commands, with a home directory, parameter files and windows that are
only there for the test.  The windows are on no screen.
"""

from __future__ import annotations

import argparse
import functools
import subprocess
import sys
import unittest
from collections.abc import Callable
from pathlib import Path

# Python does not look for modules in this directory if it runs with -I.
KAPPA = Path(__file__).resolve().parent.parent / "kappa"
sys.path.insert(0, str(KAPPA))

from plot_session import (
    LEFT,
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

# The images are square and have this many pixels on each side.
SIZE = 64

# Stars, in the co-ordinates of DAOPHOT.  The first pixel has its center at 1.
STARS = ((36.8, 10.1), (53.6, 23.2), (38.5, 51.8))

# The color of the crosses, and half of their size in pixels of the image.
GREEN = b"\x66\xff\x00"
RED = b"\xff\x00\x00"

# Lines that are wide enough to have pixels of the full color.
WIDE = "width(curves)=5"

ARM = 2

Action = Callable[[], None]


def execute(
    session: Session, task: str, *parameters: str
) -> subprocess.CompletedProcess[bytes]:
    """Run a task of DAOPHOT, whatever its result."""
    command = [str(session.starlink / "bin" / "daophot" / task), *parameters]
    with session.started(
        command,
        stdin=subprocess.DEVNULL,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
    ) as process:
        try:
            output, _ = process.communicate(timeout=TIME_LIMIT)
        except subprocess.TimeoutExpired:
            raise CommandFailure(
                f"took more than {TIME_LIMIT} seconds: {' '.join(command)}"
            ) from None
    return subprocess.CompletedProcess(command, process.returncode, output)


def daophot(session: Session, task: str, *parameters: str) -> str:
    """Run a task of DAOPHOT that must succeed, and return what it prints."""
    result = execute(session, task, *parameters)
    if result.returncode != 0:
        raise CommandFailure(
            f"exit {result.returncode}: {' '.join(result.args)}\n{messages(result)}"
        )
    return messages(result)


def daophot_error(session: Session, task: str, *parameters: str) -> str:
    """Run a task of DAOPHOT that must fail, and return what it prints."""
    result = execute(session, task, *parameters)
    # The status is 1 after an error.  After a crash it is another one.
    if result.returncode != 1:
        raise CommandFailure(
            f"exit {result.returncode} instead of an error: "
            f"{' '.join(result.args)}\n{messages(result)}"
        )
    return messages(result)


def make_image(session: Session, name: str, x: int = 1, y: int = 1) -> str:
    """Make an image of noise from 0 to 1 whose first pixel has these indices."""
    session.kappa(
        "creframe",
        *("mode=rr", "low=0", "high=1", f"lbound=[{x},{y}]", f"out={name}"),
        f"ubound=[{x + SIZE - 1},{y + SIZE - 1}]",
    )
    return name


def show(
    session: Session,
    image: str,
    *parameters: str,
    first: int = 1,
    last: int = SIZE,
    device: str = WINDOW,
) -> str:
    """Display a square part of an image with DAOGREY."""
    limits = (f"xstart={first}", f"xend={last}", f"ystart={first}", f"yend={last}")
    levels = ("low=0", "high=1")
    return daophot(
        session, "daogrey", image, *limits, *levels, f"device={device}", *parameters
    )


def positions(session: Session) -> str:
    """Write the stars to a file as FIND does, and return the parameter for it."""
    rows = "".join(
        f"{number:6d}{x:9.3f}{y:9.3f}{15:9.3f}{0:9.3f}\n"
        for number, (x, y) in enumerate(STARS, 1)
    )
    (session.plots / "stars.coo").write_text(
        " NL   NX   NY  LOWBAD HIGHBAD  THRESH     AP1  PH/ADU  RNOISE    FRAD\n"
        f"  1{SIZE:5d}{SIZE:5d}     0.0 32000.0    1.00    3.00    1.00    1.00"
        "    1.00\n\n" + rows
    )
    return "pfile=stars.coo"


def overlay(session: Session, style: str) -> str:
    """Draw crosses at the stars in the window."""
    parameters = (positions(session), f"device={WINDOW}", f"style='{style}'")
    return daophot(session, "daoplot", *parameters)


def place(x: float, y: float, first: int = 1, last: int = SIZE) -> tuple[float, float]:
    """Return where a position is in a window that shows a part of the image."""
    width, height = WINDOW_SIZE
    scale = height / (last - first + 1)
    column = (width - height) / 2 + (x - first + 0.5) * scale
    return column, height - (y - first + 0.5) * scale


def click(session: Session, where: tuple[float, float], button: int = LEFT) -> Action:
    """Return a click at a place in the window."""
    return functools.partial(session.click, WINDOW, *where, button)


class DaophotTest(PlotTest):
    """The tasks of DAOPHOT that draw something."""

    @classmethod
    def setUpClass(cls) -> None:
        """Skip the tests if there is no DAOPHOT."""
        if not (cls.starlink / "bin" / "daophot" / "daogrey").exists():
            raise unittest.SkipTest("not found: daophot/daogrey")

    def measure(self, session: Session, *actions: Action) -> list[tuple[float, ...]]:
        """Return the positions that DAOCURS writes while a user acts."""
        text = with_user(
            session,
            functools.partial(
                daophot, session, "daocurs", "rfile=curs.dat", f"device={WINDOW}"
            ),
            *actions,
        )
        self.assertIn("Press right hand mouse button", text)
        lines = (session.plots / "curs.dat").read_text().splitlines()
        self.assertEqual([line.split()[0] for line in lines], list("123")[: len(lines)])
        for line in lines:
            self.assertIn(line.strip(), text)
        return [tuple(float(word) for word in line.split()[1:]) for line in lines]

    def assert_crosses(
        self, page: Page, color: bytes, first: int = 1, last: int = SIZE
    ) -> None:
        """Check that there are crosses at the stars and nowhere else."""
        places = page.places(color)
        self.assertTrue(places)
        scale = WINDOW_SIZE[1] / (last - first + 1)
        for star in STARS:
            column, row = place(*star, first, last)
            near = [
                (x, y)
                for y, x in places
                if max(abs(x + 0.5 - column), abs(y + 0.5 - row)) < (ARM + 1) * scale
            ]
            places = [(y, x) for y, x in places if (x, y) not in near]
            for axis, center in enumerate((column, row)):
                low = min(point[axis] for point in near)
                high = max(point[axis] for point in near) + 1
                self.assertAlmostEqual(low, center - ARM * scale, delta=2)
                self.assertAlmostEqual(high, center + ARM * scale, delta=2)
        self.assertEqual(places, [])

    def test_crosses(self) -> None:
        """DAOPLOT draws crosses at the stars of an image shown by DAOGREY."""
        session = self.session()
        show(session, make_image(session, "image"))
        overlay(session, WIDE)
        self.assert_crosses(session.window(WINDOW), GREEN)

    def test_part(self) -> None:
        """The co-ordinates are those of the whole image, whatever its origin."""
        session = self.session()
        part = (5, 60)
        image = make_image(session, "image", -20, 300)
        show(session, image, first=part[0], last=part[1])
        overlay(session, WIDE)
        self.assert_crosses(session.window(WINDOW), GREEN, *part)
        found = self.measure(
            session,
            *(click(session, place(*star, *part)) for star in STARS),
            click(session, place(30, 30), RIGHT),
        )
        self.assertEqual(len(found), len(STARS))
        for position, star in zip(found, STARS):
            self.assertAlmostEqual(position[0], star[0], delta=0.1)
            self.assertAlmostEqual(position[1], star[1], delta=0.1)

    def test_display(self) -> None:
        """An image that KAPPA displays can be used too."""
        session = self.session()
        image = make_image(session, "image", 100, -50)
        session.kappa(
            "display",
            *(image, "mode=scale", "low=0", "high=1", "axes=no", f"device={WINDOW}"),
        )
        overlay(session, WIDE)
        self.assert_crosses(session.window(WINDOW), GREEN)
        found = self.measure(
            session,
            click(session, place(*STARS[1])),
            functools.partial(session.press, WINDOW, "0"),
        )
        self.assertEqual(len(found), 1)
        self.assertAlmostEqual(found[0][0], STARS[1][0], delta=0.1)
        self.assertAlmostEqual(found[0][1], STARS[1][1], delta=0.1)

    def test_closed_window(self) -> None:
        """The positions are kept if the user closes the window."""
        session = self.session()
        show(session, make_image(session, "image"))
        found = self.measure(
            session,
            click(session, place(*STARS[0])),
            functools.partial(session.close, WINDOW),
        )
        self.assertEqual(len(found), 1)

    def test_style(self) -> None:
        """The user can choose the color of the crosses."""
        session = self.session()
        show(session, make_image(session, "image"))
        overlay(session, f"{WIDE},colour(curves)=red")
        self.assert_crosses(session.window(WINDOW), RED)

    def test_file(self) -> None:
        """An image in a file is gray, and can have axes."""
        session = self.session()
        image = make_image(session, "image")
        show(session, image, device="plain.png/png")
        plain = read_png(session.plots / "plain.png")
        self.assertTrue(plain.is_gray())
        self.assertTrue(plain.has_image())
        show(session, image, "axes=yes", device="axes.png/png")
        axes = read_png(session.plots / "axes.png")
        self.assertGreater(axes.difference(plain), 0)

    def test_errors(self) -> None:
        """What cannot work ends with an error that says why."""
        session = self.session()
        image = make_image(session, "image")
        stars = positions(session)
        text = daophot_error(session, "daoplot", stars, f"device={WINDOW}")
        self.assertIn("There is no image on the display", text)
        show(session, image, device="plain.png/png")
        text = daophot_error(session, "daocurs", "rfile=curs.dat", "device=png")
        self.assertIn("It has no cursor", text)
        text = daophot_error(session, "daoplot", f"device={WINDOW}", "pfile=none.coo")
        self.assertIn("File could not be opened", text)


def main() -> None:
    """Run the tests."""
    parser = argparse.ArgumentParser(description="Test the plots of DAOPHOT.")
    parser.add_argument(
        "--starlink", type=Path, metavar="DIR", required=True, help="test DIR"
    )
    arguments, others = parser.parse_known_args()
    run_tests(installed_starlink(parser, arguments.starlink), others)


if __name__ == "__main__":
    main()
