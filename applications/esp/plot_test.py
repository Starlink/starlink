#!/usr/bin/env python3
"""Test the plots of ESP in files and in windows, with a program as the user.

Usage:
    python3 -I plot_test.py --starlink DIR [-v] [EspTest.NAME ...]

DIR is an installed Starlink that has ESP, KAPPA and giza-window.

Only the standard library is needed.  plot_session.py, which KAPPA's tests share,
runs the commands, with a home directory, parameter files and windows that are
only there for the test.  The windows are on no screen.
"""

from __future__ import annotations

import argparse
import functools
import math
import re
import shutil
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


class Galaxy(NamedTuple):
    """A round galaxy, of which the brightness falls exponentially."""

    x: float
    y: float
    scale: float


# The image has 100 by 100 pixels.  The positions are pixel co-ordinates, and
# each is the center of a pixel.
SIZE = 100
GALAXIES = (Galaxy(29.5, 64.5, 4), Galaxy(69.5, 29.5, 6))
SKY = 100
PEAK = 1000

# Terms for MATHS that have no order that can be seen.
NOISE = (
    "sin(12.9898*xa*xb+78.233*xb)",
    "sin(37.719*xa*xb+11.135*xa)",
    "sin(93.9898*xa*xb+67.345*xb)",
)

# Parameters of all tasks that measure a galaxy.
MEASURE = (f"back={SKY}", "sigma=5", "psize=1", "zerop=25", "ardfil=!")
PROFILE = ("mode=true", "autol=no", "frzori=yes", "outcat=!", *MEASURE)
SECTOR = ("autol=no", "surf=yes", "radisp=r", *MEASURE)
GAUFIT = (
    *("lsqfit=yes", "calcsd=no", "fwhm=yes", "maxiter=-1", "autol=no", "nsigma=2"),
    *("angcon=yes", "angoff=0", "model=fitted", "modtyp=r", "psize=1", "sigma=5"),
    f"back={SKY}",
)

# Lines that are wide enough to have pixels of the full color.
WIDE = "width=5"

RED = b"\xff\x00\x00"
GREEN = b"\x00\xff\x00"
YELLOW = b"\xff\xff\x00"
MAGENTA = b"\xff\x00\xff"

Action = Callable[[], None]


def execute(
    session: Session, task: str, *parameters: str, lines: tuple[str, ...] = ()
) -> subprocess.CompletedProcess[bytes]:
    """Run a task of ESP with what a user types, whatever its result."""
    command = [str(session.starlink / "bin" / "esp" / task), *parameters]
    environment = dict(session.environment)
    if lines:
        # The user answers prompts.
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


def esp(
    session: Session, task: str, *parameters: str, lines: tuple[str, ...] = ()
) -> str:
    """Run a task of ESP that must succeed, and return what it prints."""
    result = execute(session, task, *parameters, lines=lines)
    text = messages(result)
    if result.returncode != 0 or "Application exit status" in text:
        raise CommandFailure(
            f"exit {result.returncode}: {' '.join(result.args)}\n{text}"
        )
    return text


def esp_error(
    session: Session, task: str, *parameters: str, lines: tuple[str, ...] = ()
) -> str:
    """Run a task of ESP that must report an error, and return what it prints."""
    result = execute(session, task, *parameters, lines=lines)
    text = messages(result)
    # The status is 0 or 1 after an error.  After a crash it is another one.
    if result.returncode not in (0, 1) or "!!" not in text:
        raise CommandFailure(
            f"exit {result.returncode} instead of an error: "
            f"{' '.join(result.args)}\n{text}"
        )
    return text


def numbers(session: Session, name: str) -> list[list[float]]:
    """Return the values in a file of results, without the names of files."""
    rows = []
    for line in (session.plots / name).read_text().splitlines():
        try:
            rows.append([float(word) for word in line.split()])
        except ValueError:
            continue
    return [row for row in rows if row]


def value(text: str, name: str) -> float:
    """Return the value that a task prints after a name."""
    lines = [line for line in text.splitlines() if line.strip().startswith(name)]
    if len(lines) != 1:
        raise CommandFailure(f"{name} is not in one line of:\n{text}")
    return float(lines[0].split(":")[1].split()[0])


def drawn(page: Page) -> list[tuple[int, int]]:
    """Return the row and the column of each pixel that is not background."""
    return [
        divmod(offset // 3, page.width)
        for offset in range(0, len(page.pixels), 3)
        if page.pixels[offset : offset + 3] != page.pixels[:3]
    ]


def place(x: float, y: float) -> tuple[float, float]:
    """Return where a position of the image is in the window, in pixels."""
    width, height = WINDOW_SIZE
    scale = height / SIZE
    return (width - height) / 2 + x * scale, height - y * scale


def click(session: Session, x: float, y: float, button: int = LEFT) -> Action:
    """Return a click at a position of the image."""
    return functools.partial(session.click, WINDOW, *place(x, y), button)


def press(session: Session, key: str) -> Action:
    """Return a press of a key."""
    return functools.partial(session.press, WINDOW, key)


def select(session: Session, x: float, y: float) -> tuple[Action, Action]:
    """Return a click that shows a position and the key that selects it."""
    return click(session, x, y), press(session, ".")


def select_galaxy(session: Session, galaxy: Galaxy, radius: float) -> list[Action]:
    """Return what the user does to select a galaxy and its outer limit."""
    return [
        *select(session, galaxy.x, galaxy.y),
        *select(session, galaxy.x + radius, galaxy.y),
    ]


def select_on_graph(session: Session, *fractions: float) -> list[Action]:
    """Return what the user does to select positions across the window."""
    actions: list[Action] = []
    width, height = WINDOW_SIZE
    for fraction in fractions:
        actions.append(
            functools.partial(session.click, WINDOW, fraction * width, height / 2, LEFT)
        )
        actions.append(press(session, "."))
    return actions


class EspTest(PlotTest):
    """The tasks of ESP that draw something."""

    @classmethod
    def setUpClass(cls) -> None:
        """Skip the tests if there is no ESP."""
        if not (cls.starlink / "bin" / "esp" / "esp_mon").exists():
            raise unittest.SkipTest("not found: esp/esp_mon")

    def with_image(self, name: str = "session", device: str = WINDOW) -> Session:
        """Return a session with an image of two galaxies on the display."""
        session = self.session(name)
        parts = (
            f"{PEAK}*exp(-sqrt((xa-{x})**2+(xb-{y})**2)/{scale})"
            for x, y, scale in GALAXIES
        )
        session.kappa(
            *("maths", f"exp='{SKY}+{'+'.join(parts)}'", "type=_real", "out=image"),
            *("lbound=[1,1]", f"ubound=[{SIZE},{SIZE}]"),
        )
        self.show(session, "image", device)
        return session

    def show(self, session: Session, image: str, device: str = WINDOW) -> None:
        """Fill the height of the window with an image."""
        session.kappa(
            *("display", image, "mode=scale", "low=100", "high=400"),
            *("axes=no", "margin=0", f"device={device}"),
        )

    def interact(
        self,
        session: Session,
        actions: list[Action],
        task: str,
        *parameters: str,
        lines: tuple[str, ...] = (),
    ) -> str:
        """Run a task while a user clicks."""
        work = functools.partial(esp, session, task, *parameters, lines=lines)
        return with_user(session, work, *actions)

    def assert_same(self, session: Session, name: str, other: str) -> None:
        """Compare two files of results."""
        found, expected = numbers(session, name), numbers(session, other)
        self.assertGreater(len(found), 5)
        self.assertEqual(found, expected)

    def assert_circle(
        self, page: Page, color: bytes, galaxy: Galaxy, radius: float
    ) -> None:
        """Check that a color is on a circle, and at its center."""
        x, y = place(galaxy.x, galaxy.y)
        radius *= WINDOW_SIZE[1] / SIZE
        places = page.places(color)
        distances = [
            math.hypot(column + 0.5 - x, row + 0.5 - y) for row, column in places
        ]
        on_circle = [distance for distance in distances if distance > radius / 2]
        self.assertGreater(len(on_circle), 4 * radius)
        for distance in on_circle:
            self.assertAlmostEqual(distance, radius, delta=4)
        # The rest is the cross.
        self.assertGreater(len(distances) - len(on_circle), 10)
        self.assertLess(min(distances), 3)

    def assert_quadrant(self, before: Page, after: Page) -> None:
        """Check that a graph covers the top right of the image, not the left."""
        left, right = (
            {
                offset
                for offset in range(0, len(before.pixels) // 2, 3)
                if before.pixels[offset : offset + 3]
                != after.pixels[offset : offset + 3]
                and (offset // 3 % before.width < before.width // 2 - 2) == is_left
            }
            for is_left in (True, False)
        )
        self.assertGreater(len(right), 1000)
        self.assertFalse(left)

    def assert_scale(self, text: str, galaxy: Galaxy) -> None:
        """Check that a fit has found the scale length of a galaxy."""
        found = value(text, "Scale length spiral")
        self.assertAlmostEqual(found, galaxy.scale, delta=0.03 * galaxy.scale)

    def test_profile_of_a_selected_galaxy(self) -> None:
        """A galaxy that is clicked at has the profile of one at a typed position."""
        for task in ("ellpro", "ellfou"):
            with self.subTest(task=task):
                session = self.with_image(task)
                galaxy = GALAXIES[1]
                parameters = (*PROFILE, "again=no", "same=no")
                text = self.interact(
                    session,
                    select_galaxy(session, galaxy, 20),
                    task,
                    *("cursor=yes", *parameters, f"imgdev={WINDOW}"),
                    *("out=clicked.dat", "device=clicked.png/png"),
                    f"style='{WIDE},colour(curves)=yellow,colour(markers)=yellow'",
                )
                self.assertIn("Using", text)
                self.assertIn("Select the centre of the galaxy to be profiled.", text)
                self.assertIn("Indicate the outer limit of the galaxy.", text)
                self.assertRegex(text, r"= 69\.[45]\d*, +a2 = 29\.[45]")
                page = session.window(WINDOW)
                self.assert_circle(page, YELLOW, galaxy, 20)
                esp(
                    session,
                    *(task, "in=image", "cursor=no", *parameters, "rlim=20"),
                    f'origin="{galaxy.x} {galaxy.y}"',
                    *("out=typed.dat", "device=typed.png/png"),
                )
                self.assert_same(session, "clicked.dat", "typed.dat")
                self.assertGreater(
                    len(drawn(read_png(session.plots / "clicked.png"))), 1000
                )
                self.assertGreater(
                    len(drawn(read_png(session.plots / "typed.png"))), 1000
                )

    def test_profile_in_a_quadrant(self) -> None:
        """A graph can be put on the image, which is found again after that."""
        session = self.with_image()
        before = session.window(WINDOW)
        text = self.interact(
            session,
            [
                *select_galaxy(session, GALAXIES[1], 10),
                click(session, 75, 90),
                press(session, "."),
                *select_galaxy(session, GALAXIES[1], 10),
                click(session, 90, 75),
                press(session, "."),
            ],
            *("ellpro", "cursor=yes", *PROFILE, "same=yes", f"imgdev={WINDOW}"),
            *("out=!", "style='colour=red'"),
            # The other galaxy, and the values for it.
            lines=("yes", str(SKY), "no", "!", "no"),
        )
        self.assertEqual(text.count("defining the quadrant"), 2, text)
        self.assertEqual(text.count("Using"), 1, text)
        self.assert_quadrant(before, session.window(WINDOW))

    def test_quitting(self) -> None:
        """The user can leave the program instead of selecting something."""
        galaxy = GALAXIES[0]
        actions = {"center": 0, "limit": 2, "quadrant": 4}
        for name, count in actions.items():
            with self.subTest(at=name):
                session = self.with_image(name)
                work = functools.partial(
                    esp_error,
                    *(session, "ellfou", "cursor=yes", *PROFILE, "again=no"),
                    *("same=yes", f"imgdev={WINDOW}", "out=result.dat"),
                )
                text = with_user(
                    session,
                    work,
                    *select_galaxy(session, galaxy, 10)[:count],
                    # Other keys are ignored.
                    press(session, "q"),
                    press(session, "2"),
                )
                self.assertIn("You have opted to leave the program", text)
                self.assertFalse((session.plots / "result.dat").exists())

    def test_position_beside_the_image(self) -> None:
        """A position that is not on the image is refused."""
        session = self.with_image()
        galaxy = GALAXIES[1]
        text = self.interact(
            session,
            [
                *select(session, -5, 50),
                *select_galaxy(session, galaxy, 2),
            ],
            *("ellpro", "cursor=yes", *PROFILE, "again=no", "same=no", "device=!"),
            *(f"imgdev={WINDOW}", "out=clicked.dat", "colour=2"),
            f"style='{WIDE},colour(curves)=yellow'",
        )
        self.assertIn("is not within the image", text)
        self.assertIn("Command line COLOUR value used", text)
        # The limit is too small, so that it is the default one, which is larger
        # than the image.  COLOUR is stronger than the style.
        page = session.window(WINDOW)
        self.assertFalse(page.places(YELLOW))
        self.assertGreater(len(page.places(RED)), 10)

    def test_sector(self) -> None:
        """A sector that is selected gives the scale length of the galaxy."""
        session = self.with_image()
        galaxy = GALAXIES[0]
        text = self.interact(
            session,
            [
                *select(session, galaxy.x, galaxy.y),
                *select(session, galaxy.x + 20, galaxy.y),
                *select(session, galaxy.x + 10, galaxy.y + 10),
            ],
            *("sector", "cursor=yes", *SECTOR, "again=no", "same=no", "mirror=yes"),
            *(f"imgdev={WINDOW}", "device=clicked.png/png", "fitlim=[2,12]"),
            *("out=clicked.dat", f"style='{WIDE},colour(curves)=yellow'"),
        )
        self.assertIn("Select centre of the outer limit of the sector.", text)
        self.assert_scale(text, galaxy)
        page = session.window(WINDOW)
        # The sectors have straight edges to the galaxy, and are 90 degrees wide.
        rows, columns = zip(*page.places(YELLOW))
        left, _ = place(galaxy.x - 20, galaxy.y)
        right, _ = place(galaxy.x + 20, galaxy.y)
        _, top = place(galaxy.x, galaxy.y + 20 / math.sqrt(2))
        _, bottom = place(galaxy.x, galaxy.y - 20 / math.sqrt(2))
        self.assertAlmostEqual(min(columns), left, delta=5)
        self.assertAlmostEqual(max(columns), right, delta=5)
        self.assertAlmostEqual(min(rows), top, delta=5)
        self.assertAlmostEqual(max(rows), bottom, delta=5)
        self.assertGreater(len(drawn(read_png(session.plots / "clicked.png"))), 1000)

    def test_narrow_sector(self) -> None:
        """A sector in any direction has the selected width."""
        session = self.with_image()
        galaxy = GALAXIES[0]
        x, y = place(galaxy.x, galaxy.y)
        # The limits are 20 pixels from the center, 10 degrees beside the axes.
        long, short = 20 * math.cos(math.pi / 18), 20 * math.sin(math.pi / 18)
        for name, dx, dy, other in (
            ("up", short, long, (-short, long)),
            ("down", short, -long, (-short, -long)),
            ("left", -long, short, (-long, -short)),
        ):
            with self.subTest(direction=name):
                self.show(session, "image")
                self.interact(
                    session,
                    [
                        *select(session, galaxy.x, galaxy.y),
                        *select(session, galaxy.x + dx, galaxy.y + dy),
                        *select(session, galaxy.x + other[0], galaxy.y + other[1]),
                    ],
                    *("sector", "cursor=yes", *SECTOR, "again=no", "same=no"),
                    *("mirror=no", f"imgdev={WINDOW}", "device=!", "out=!"),
                    f"style='{WIDE},colour(curves)=yellow'",
                )
                size = WINDOW_SIZE[1] / SIZE
                for row, column in session.window(WINDOW).places(YELLOW):
                    offset = ((column - x) / size, (y - row) / size)
                    # The sector is 40 degrees wide.
                    along = (offset[0] * dx + offset[1] * dy) / 20
                    across = (offset[0] * dy - offset[1] * dx) / 20
                    self.assertGreater(along, -1)
                    self.assertLess(
                        abs(across), along * math.tan(math.pi / 9) + 1, offset
                    )

    def test_limits_of_a_sector(self) -> None:
        """The user can select the range of the fits on the graph."""
        session = self.with_image()
        galaxy = GALAXIES[0]
        text = self.interact(
            session,
            [
                *select(session, galaxy.x, galaxy.y),
                *select(session, galaxy.x + 20, galaxy.y),
                *select(session, galaxy.x + 10, galaxy.y + 10),
                # The second range is wide enough.
                *select_on_graph(session, 0.5, 0.5, 0.7, 0.3),
            ],
            *("sector", "cursor=yes", *SECTOR, "again=no", "same=no", "mirror=no"),
            *(f"imgdev={WINDOW}", f"device={WINDOW}", "out=!"),
            f"style='{WIDE},colour(spiral)=yellow,colour(ell)=magenta'",
        )
        self.assertIn("is too narrow to be used", text)
        self.assert_scale(text, galaxy)
        page = session.window(WINDOW)
        self.assertGreater(len(page.places(YELLOW)), 300)
        self.assertGreater(len(page.places(MAGENTA)), 300)

    def test_sector_in_a_quadrant(self) -> None:
        """The graph of a sector on the image has its limits and fits there."""
        session = self.with_image()
        before = session.window(WINDOW)
        galaxy = GALAXIES[1]
        text = self.interact(
            session,
            [
                *select(session, galaxy.x, galaxy.y),
                *select(session, galaxy.x + 20, galaxy.y),
                *select(session, galaxy.x + 10, galaxy.y + 10),
                *select(session, 80, 80),
                *select(session, 65, 75),
                *select(session, 85, 75),
            ],
            *("sector", "cursor=yes", *SECTOR, "again=no", "same=yes", "mirror=no"),
            *(f"imgdev={WINDOW}", "out=!", f"style='{WIDE},colour(spiral)=yellow'"),
        )
        self.assert_scale(text, galaxy)
        after = session.window(WINDOW)
        self.assert_quadrant(before, after)
        self.assertTrue(after.corner("tr").places(YELLOW))
        self.assertFalse(after.corner("br").places(YELLOW))

    def test_length_of_a_sector(self) -> None:
        """A selected length is in pixels, whatever the size of the pixels."""
        session = self.with_image()
        galaxy = GALAXIES[0]
        points = []
        for size in (1, 2):
            text = self.interact(
                session,
                [
                    *select(session, galaxy.x, galaxy.y),
                    *select(session, galaxy.x + 20, galaxy.y),
                    *select(session, galaxy.x + 10, galaxy.y + 10),
                ],
                *("sector", "cursor=yes", *SECTOR, f"psize={size}", "again=no"),
                *("same=no", "mirror=no", f"imgdev={WINDOW}", "device=!", "out=!"),
            )
            points.append(value(text, "Number of data points"))
        self.assertAlmostEqual(points[0], 20, delta=1)
        self.assertEqual(points[0], points[1])

    def test_sector_without_a_cursor(self) -> None:
        """The origin of a sector can be typed, and must be in the image."""
        session = self.with_image(device="image.png/png")
        galaxy = GALAXIES[0]
        parameters = (
            *("in=image", "cursor=no", *SECTOR, "again=no", "mirror=no", "rlim=20"),
            *("posang=90", "angwid=90", "fitlim=[2,12]", "device=!", "out=!"),
        )
        text = esp(session, "sector", *parameters, f'origin="{galaxy.x} {galaxy.y}"')
        self.assert_scale(text, galaxy)
        text = esp_error(session, "sector", *parameters, 'origin="150 40"')
        self.assertIn("(150.5,40.5) outside NDF (1,1)..(100,100)", text)

    def test_error_before_the_image(self) -> None:
        """An error before the image is opened is reported."""
        session = self.with_image(device="image.png/png")
        for task in ("ellpro", "ellfou", "gaufit"):
            with self.subTest(task=task):
                text = esp_error(session, task, "mode=no", "in=image")
                self.assertIn("Parameter INFILE has no value", text)

    def profile_in_a_file(self, session: Session) -> str:
        """Measure a galaxy, and return the name of the file."""
        esp(
            session,
            *("ellpro", "in=image", "cursor=no", *PROFILE, "again=no", "rlim=25"),
            *('origin="69.5 29.5"', "out=profile.dat", "device=!"),
        )
        return "profile.dat"

    def test_profile_with_many_ellipses(self) -> None:
        """A profile can have more ellipses than an ellipse has points."""
        session = self.session()
        session.kappa(
            *("maths", f"exp='{SKY}+20000*exp(-sqrt((xa-99.5)**2+(xb-99.5)**2)/25)'"),
            *("type=_real", "out=image", "lbound=[1,1]", "ubound=[200,200]"),
        )
        esp(
            session,
            *("ellpro", "in=image", "cursor=no", *PROFILE, "again=no", "rlim=60"),
            *('origin="99.5 99.5"', "fine=0.02", "lim1=100", "lim2=0.001"),
            *("device=graph.png/png", "out=profile.dat"),
        )
        rows = [row for row in numbers(session, "profile.dat") if len(row) > 8]
        self.assertGreater(len(rows), 1000)
        self.assertGreater(len(drawn(read_png(session.plots / "graph.png"))), 1000)

    def test_profile_of_a_tilted_galaxy(self) -> None:
        """The profile follows the isophotes at any position angle.

        The image is constant along them, so the count is that of the model, and there is
        no scatter and no structure.
        """
        session = self.session()
        ratio, scale, peak = 0.6, 12, 2000
        for angle in (-60, 30):
            tilt = math.radians(angle)
            x, y = "(xa-99.5)", "(xb-99.5)"
            distance = f"sqrt((({x}*pc-{y}*ps)/{ratio})**2+({x}*ps+{y}*pc)**2)"
            session.kappa(
                *("maths", f"exp='{SKY}+{peak}*exp(-{distance}/{scale})'"),
                *(f"pc={math.cos(tilt):.6f}", f"ps={math.sin(tilt):.6f}"),
                *("type=_real", "out=image", "lbound=[1,1]", "ubound=[200,200]"),
            )
            name = f"profile{angle}.dat"
            with self.subTest(angle=angle):
                esp(
                    session,
                    *("ellfou", "in=image", "cursor=no", *PROFILE, "again=no"),
                    *('origin="99.5 99.5"', "rlim=40", "device=!", f"out={name}"),
                )
                rows = [row for row in numbers(session, name) if len(row) == 9]
                # The table of the ellipses is followed by that of their descriptors.
                half = len(rows) // 2
                # The pixels are coarse near the center, and RLIM cuts the last ones off.
                profile = [
                    (ellipse, descriptors[1:])
                    for ellipse, descriptors in zip(rows[:half], rows[half:])
                    if 10 < ellipse[3] < 35
                ]
                self.assertGreater(len(profile), 3)
                for ellipse, descriptors in profile:
                    radius, count, position_angle, axis_ratio, scatter = ellipse[3:8]
                    expected = peak * math.exp(-radius / scale)
                    self.assertAlmostEqual(position_angle, angle, delta=2)
                    self.assertAlmostEqual(axis_ratio, ratio, delta=0.03)
                    self.assertAlmostEqual(count / expected, 1, delta=0.03)
                    self.assertLess(scatter, 0.02 * expected)
                    self.assertLess(max(abs(value) for value in descriptors), 0.03)

    def test_graphs(self) -> None:
        """GRAPHS puts the points and the fits on one page, in several forms."""
        session = self.with_image(device="image.png/png")
        name = self.profile_in_a_file(session)
        for radius in "rqls":
            for result in ("s", "b", "c", "e", "fs1"):
                with self.subTest(radius=radius, result=result):
                    plot = f"{result}{radius}.png"
                    text = esp(
                        session,
                        *("graphs", "mode=true", "cursor=no", f"infile={name}"),
                        *(f"whatd={result}", f"radisp={radius}", "rrange=no"),
                        *("fitlim=[2,20]", "out=!", "again=no"),
                        *(f"device={plot}/png", "lowlim=0.5"),
                        f"style='{WIDE},colour(spi)=yellow,colour(ell)=magenta'",
                    )
                    self.assert_scale(text, GALAXIES[1])
                    page = read_png(session.plots / plot)
                    for color in (YELLOW, MAGENTA):
                        drawn = len(page.places(color)) > 100
                        self.assertEqual(drawn, result in "sbc", plot)
        self.assertEqual(len(list(session.plots.glob("*_*.png"))), 0)

    def test_limits_of_graphs(self) -> None:
        """A position on the graph can be selected again, until the user is happy."""
        session = self.with_image()
        name = self.profile_in_a_file(session)
        width, height = WINDOW_SIZE
        middle, right = (
            functools.partial(session.click, WINDOW, x * width, height / 2, LEFT)
            for x in (0.35, 0.7)
        )
        text = self.interact(
            session,
            [
                # There must be at least one position.
                press(session, "."),
                *(right, middle, press(session, ".")),
                *(middle, press(session, " "), right, press(session, ".")),
            ],
            *("graphs", "mode=true", "cursor=yes", f"infile={name}", "whatd=s"),
            *("radisp=r", "rrange=no", "out=!", "again=no", f"device={WINDOW}"),
        )
        self.assertIn("No points selected!!!", text)
        self.assert_scale(text, GALAXIES[1])
        used = next(line for line in text.splitlines() if "Range used" in line)
        low, high = (float(word) for word in used.split(":")[1].split(","))
        self.assertAlmostEqual(low, 6, delta=3)
        self.assertAlmostEqual(high, 17, delta=3)

    def test_graph_without_a_cursor(self) -> None:
        """The keyboard gives the limits if the device has no cursor."""
        session = self.with_image(device="image.png/png")
        name = self.profile_in_a_file(session)
        text = esp(
            session,
            *("graphs", "mode=true", "cursor=yes", f"infile={name}", "whatd=s"),
            *("radisp=r", "rrange=no", "out=!", "again=no", "fitlim=[2,20]"),
            "device=graph.png/png",
        )
        self.assertRegex(text, r"Range used \(arc sec\): +2\.00, +20\.00")

    def test_lowest_radius_of_a_sector(self) -> None:
        """GRAPHS does not use the center of a sector in the fits."""
        session = self.with_image(device="image.png/png")
        galaxy = GALAXIES[0]
        esp(
            session,
            *("sector", "in=image", "cursor=no", *SECTOR, "again=no", "mirror=no"),
            *("rlim=20", "posang=90", "angwid=90", "fitlim=[2,12]", "device=!"),
            *(f'origin="{galaxy.x} {galaxy.y}"', "out=sector.dat"),
        )
        text = esp(
            session,
            *("graphs", "mode=true", "infile=sector.dat", "whatd=s", "radisp=r"),
            *("cursor=no", "rrange=yes", "out=!", "again=no", "lowlim=3"),
            "device=graph.png/png",
        )
        self.assertRegex(text, r"Range used \(arc sec\): +3\.00, ")

    def test_sources(self) -> None:
        """Sources that are clicked at have the parameters of those in a file."""
        session = self.session()
        # GAUFIT needs sources that are not round, and noise.
        parts = (
            f"{PEAK}*exp(-((xa-{x})**2/{2 * scale**2}+(xb-{y})**2/{scale**2})/2)"
            for x, y, scale in GALAXIES
        )
        session.kappa(
            *("maths", f"exp='{SKY}+3*{NOISE[0]}+{'+'.join(parts)}'", "type=_real"),
            *("out=image", "lbound=[1,1]", f"ubound=[{SIZE},{SIZE}]"),
        )
        self.show(session, "image")
        actions = [
            functools.partial(session.click, WINDOW, *place(x, y), button)
            for galaxy in GALAXIES
            for x, y, button in (
                (galaxy.x, galaxy.y, MIDDLE),
                (galaxy.x, galaxy.y, LEFT),
                (galaxy.x + 10.3, galaxy.y, LEFT),
            )
        ]
        text = self.interact(
            session,
            [*actions, click(session, 50, 50, RIGHT)],
            *("gaufit", "mode=yes", *GAUFIT, f"imgdev={WINDOW}", "out=clicked.dat"),
            f"style='{WIDE},colour(curves)=yellow,colour(markers)=yellow'",
        )
        self.assertIn("You have opted to quit source selection", text)
        page = session.window(WINDOW)
        x, _ = place(50, 50)
        for galaxy, half in zip(GALAXIES, (range(int(x)), range(int(x), page.width))):
            part = [place for place in page.places(YELLOW) if place[1] in half]
            self.assertGreater(len(part), 300)
            center = place(galaxy.x, galaxy.y)
            for row, column in part:
                distance = math.hypot(column - center[0], row - center[1])
                self.assertLess(distance, 11 * WINDOW_SIZE[1] / SIZE)
        # The fits depend a lot on the positions, of which there are three for each
        # source: that of the middle button, the source and its limit.
        shown = re.findall(r"a1 = ([\d.]+), +a2 = ([\d.]+)", text)
        self.assertEqual(len(shown), 3 * len(GALAXIES))
        # The radius is the distance between two pixels.
        places = [(math.ceil(float(x)), math.ceil(float(y))) for x, y in shown]
        (session.plots / "sources.dat").write_text(
            "".join(
                f"{source[0] - 0.5} {source[1] - 0.5} {math.dist(source, limit)}\n"
                for source, limit in zip(places[1::3], places[2::3])
            )
        )
        esp(
            session,
            *("gaufit", "mode=no", "in=image", "infile=sources.dat", *GAUFIT),
            "out=typed.dat",
        )
        self.assert_same(session, "clicked.dat", "typed.dat")

    def test_source_without_a_peak(self) -> None:
        """A position without a source does not spoil the others."""
        session = self.with_image(device="image.png/png")
        galaxy = GALAXIES[0]
        (session.plots / "sources.dat").write_text(
            f"90 90 5\n{galaxy.x} {galaxy.y} 8\n"
        )
        text = esp(
            session,
            *("gaufit", "mode=no", "in=image", "infile=sources.dat", *GAUFIT[1:]),
            *("lsqfit=no", "xinc=1", "yinc=1", "sainc=1", "sbinc=1", "pinc=1"),
            *("anginc=1", "niter=3", "out=sources.out"),
        )
        self.assertIn("1 Could not fit a Gaussian to this source.", text)
        self.assertNotRegex(text, r"NaN|\*\*\*\*")
        # The brightest source is the first one.  These are pixel indices.
        fits = [row for row in numbers(session, "sources.out") if len(row) == 6]
        self.assertEqual(len(fits), 2)
        self.assertLess(math.dist(fits[0][:2], (galaxy.x + 0.5, galaxy.y + 0.5)), 1)

    def test_histogram(self) -> None:
        """HISTPEAK draws the histogram and its chords in the style of the user."""
        session = self.session()
        session.kappa(
            *("maths", f"exp='{SKY}+20*({'+'.join(NOISE)})'", "type=_real"),
            *("out=image", "lbound=[1,1]", f"ubound=[{SIZE},{SIZE}]"),
        )
        esp(
            session,
            *("histpeak", "in=image", "use=w", "sfact=5", "ardfil=!"),
            *("device=histogram.png/png", f"style='{WIDE},colour(chords)=yellow'"),
        )
        page = read_png(session.plots / "histogram.png")
        self.assertTrue(page.places(YELLOW))

    def test_histogram_with_mode_zero(self) -> None:
        """An image with a mode of zero has a histogram like others."""
        session = self.session()
        session.kappa(
            *("maths", "exp='nint(3*sin(xa*0.7)*cos(xb*1.3))'", "type=_real"),
            *("out=image", "lbound=[1,1]", "ubound=[60,60]"),
        )
        text = esp(
            session,
            *("histpeak", "in=image", "use=w", "sfact=0", "ardfil=!"),
            "device=histogram.png/png",
        )
        self.assertRegex(text, r"Unsmoothed: +0\.000 +Smoothed: +0\.000")
        self.assertGreater(len(drawn(read_png(session.plots / "histogram.png"))), 1000)

    def test_origin(self) -> None:
        """The pixel origin of the image does not change what is selected."""
        session = self.with_image()
        session.kappa("wcsframe", "image", "pixel")
        session.kappa("ndfcopy", "image", "out=moved")
        session.kappa("setorigin", "moved", "origin=[101,-49]")
        galaxy = GALAXIES[1]
        parameters = (*("ellpro", "cursor=yes", *PROFILE), "again=no", "same=no")
        for name in ("image", "moved"):
            self.show(session, name)
            self.interact(
                session,
                select_galaxy(session, galaxy, 20),
                *(*parameters, f"imgdev={WINDOW}", "device=!", f"out={name}.dat"),
            )
        found = numbers(session, "moved.dat")
        expected = numbers(session, "image.dat")
        self.assertEqual(len(found), len(expected))
        different = [
            (row, other) for row, other in zip(found, expected) if row != other
        ]
        # Only the position in pixel co-ordinates has changed.
        self.assertEqual(different, [([169.5, -20.5], [69.5, 29.5])])

    def test_pixel_size(self) -> None:
        """The pixel size is that on the sky, whatever the current frame and origin are."""
        session = self.session()
        galaxy = Path(__file__).resolve().parent / "ic3374c.sdf"
        cases = (
            ("sky", (0, 0), "12:36:38.4 62:13:07"),
            ("pixel", (0, 0), "92.6 95.6"),
            ("grid", (0, 0), "93.1 96.1"),
            ("sky", (200000, -300000), "12:36:38.4 62:13:07"),
        )
        for number, (frame, shift, center) in enumerate(cases):
            with self.subTest(frame=frame, shift=shift):
                image = f"image{number}"
                shutil.copy(galaxy, session.plots / f"{image}.sdf")
                lower = ",".join(str(1 + offset) for offset in shift)
                session.kappa("setorigin", image, f"origin=[{lower}]")
                session.kappa("wcsframe", image, frame)
                text = esp(
                    session,
                    *("ellpro", f"in={image}", "cursor=no", "mode=true", "autol=no"),
                    *(f'origin="{center}"', "frzori=yes", "back=760", "sigma=12"),
                    *("zerop=27.5", "ardfil=!", "rlim=20", "outcat=!", "again=no"),
                    *("device=!", f"out={image}.dat"),
                )
                self.assertRegex(text, r"pixels are +0\.961 arcseconds")
                results = (session.plots / f"{image}.dat").read_text().splitlines()
                line = results.index("## Pixel size (arc secs): ") + 1
                self.assertAlmostEqual(float(results[line]), 0.9608, delta=0.0002)

    def test_other_image(self) -> None:
        """An image can be measured on the display of another one."""
        session = self.with_image("other", "image.png/png")
        session.kappa(
            *("setsky", "image", "positions=!", "coords=eq(j2000)", "epoch=2000"),
            *("projtype=gnomonic", "lon='10 0 0'", "lat='20 0 0'", "refcode=cc"),
            *("pixelsize=1", "orient=0"),
        )
        session.kappa("compave", "image", "out=small", "compress=2")
        self.show(session, "small")
        galaxy = GALAXIES[1]
        parameters = (*PROFILE, "again=no", "same=no", "device=!")
        text = self.interact(
            session,
            select_galaxy(session, galaxy, 20),
            *("ellpro", "in=image", "cursor=yes", *parameters, f"imgdev={WINDOW}"),
            "out=clicked.dat",
        )
        self.assertRegex(text, "SKY Domain")
        session.kappa("wcsframe", "image", "pixel")
        esp(
            session,
            *("ellpro", "in=image", "cursor=no", *parameters, "rlim=20"),
            *(f'origin="{galaxy.x} {galaxy.y}"', "out=typed.dat"),
        )
        self.assertEqual(
            [row for row in numbers(session, "clicked.dat") if len(row) > 5],
            [row for row in numbers(session, "typed.dat") if len(row) > 5],
        )

    def test_no_image(self) -> None:
        """ESP says so if there is no image on the display."""
        session = self.session()
        session.kappa("gdclear", f"device={WINDOW}")
        for task, parameters in (
            ("ellpro", (*PROFILE, "cursor=yes", "again=no", "same=no", "device=!")),
            ("sector", (*SECTOR, "cursor=yes", "again=no", "mirror=no")),
            ("gaufit", (*GAUFIT, "mode=yes")),
        ):
            with self.subTest(task=task):
                text = esp_error(
                    session, task, *parameters, f"imgdev={WINDOW}", "out=!"
                )
                self.assertIn("There is no image on the display", text)

    def test_no_cursor(self) -> None:
        """ESP says so if the display has no cursor."""
        session = self.with_image(device="image.ps/ps")
        text = esp_error(
            session,
            *("gaufit", "mode=yes", *GAUFIT, "out=!", "imgdev=image.ps/ps"),
        )
        self.assertIn("Device not suitable. It does not have a cursor", text)

    def test_closed_window(self) -> None:
        """ESP says so if the user closes the window."""
        session = self.with_image()
        text = with_user(
            session,
            functools.partial(
                esp_error,
                *(session, "ellpro", "cursor=yes", *PROFILE, "again=no", "same=no"),
                *(f"imgdev={WINDOW}", "device=!", "out=!"),
            ),
            click(session, *GALAXIES[0][:2]),
            functools.partial(session.close, WINDOW),
        )
        self.assertIn("The graphics cursor could not be read", text)

    def test_null_device(self) -> None:
        """The results do not need a graph, except for those of GRAPHS."""
        session = self.with_image(device="image.png/png")
        name = self.profile_in_a_file(session)
        self.assertTrue(numbers(session, name))
        text = esp(
            session,
            *("histpeak", "in=image", "use=w", "sfact=0", "ardfil=!", "device=!"),
        )
        self.assertIn("Median", text)
        text = esp(
            session,
            *("graphs", "mode=true", "cursor=no", f"infile={name}", "whatd=s"),
            *("radisp=r", "rrange=yes", "out=!", "again=no", "device=!"),
        )
        self.assertIn("The attempt to use a display failed", text)

    def test_one_process(self) -> None:
        """Tasks that run in one process each close the device."""
        session = self.with_image(device="image.png/png")
        name = self.profile_in_a_file(session)
        graphs = (
            f"graphs mode=true cursor=no infile={name} whatd=s radisp=r "
            "rrange=yes out=! again=no"
        )
        histpeak = "histpeak in=image use=w sfact=0 ardfil=!"
        text = session.icl(
            f"{graphs} device=one.png/png",
            f"{graphs} device=no/such/directory/a.png/png",
            "histpeak in=nosuchimage",
            f"{histpeak} device=two.png/png",
            f"{graphs} device=three.png/png",
            monolith="esp/esp_mon",
        )
        self.assertNotIn("contexts", text)
        for plot in ("one.png", "two.png", "three.png"):
            self.assertTrue((session.plots / plot).exists(), text)

    def test_part_of_the_page(self) -> None:
        """A graph can be in a part of the page, and does not clear the rest."""
        session = self.with_image(device="image.png/png")
        name = self.profile_in_a_file(session)
        session.kappa("gdclear", "device=half.png/png")
        session.select_corner("half.png/png", "tr")
        esp(
            session,
            *("graphs", "mode=true", "cursor=no", f"infile={name}", "whatd=s"),
            *("radisp=r", "rrange=yes", "out=!", "again=no", "device=half.png/png"),
        )
        page = read_png(session.plots / "half.png")
        places = drawn(page)
        self.assertGreater(len(places), 1000)
        self.assertGreater(min(column for _, column in places), page.width / 2)
        self.assertLess(max(row for row, _ in places), page.height / 2)


def main() -> None:
    """Run the tests."""
    parser = argparse.ArgumentParser(description="Test the plots of ESP.")
    parser.add_argument(
        "--starlink", type=Path, metavar="DIR", required=True, help="test DIR"
    )
    arguments, others = parser.parse_known_args()
    run_tests(installed_starlink(parser, arguments.starlink), others)


if __name__ == "__main__":
    main()
