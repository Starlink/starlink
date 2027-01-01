#!/usr/bin/env python3
"""Test KAPPA in windows, with a program in the place of a user who clicks there.

Usage:
    python3 -I window_test.py --starlink DIR [-v] [WindowTest.NAME ...]

DIR is an installed Starlink that has KAPPA and giza-window.

Only the standard library is needed.  Poppler reads the plots in PDF files, and
a test is skipped if it is missing.

plot_session.py runs the commands, with a home directory, parameter files and
windows that are only there for the test.  The windows are on no screen.
"""

from __future__ import annotations

import argparse
import functools
import math
import re
import sys
import time
from collections.abc import Callable
from itertools import groupby
from pathlib import Path
from typing import NamedTuple, TypeVar

# Python does not look for modules beside this file if it runs with -I.
sys.path.insert(0, str(Path(__file__).resolve().parent))

from plot_session import (
    CORNERS,
    PLOT_COLORS,
    RIGHT,
    TIME_LIMIT,
    WINDOW_SIZE,
    Box,
    CommandFailure,
    Page,
    PlotTest,
    Session,
    error_lines,
    installed_starlink,
    messages,
    needs,
    read_ppm,
    run_tests,
    threads,
)

# The device that has the window of the same name.
WINDOW = "xwindows"

# The size of an enlarged window, in which the thinnest line has two pixels.
LARGE_WINDOW = (2 * WINDOW_SIZE[0], 2 * WINDOW_SIZE[1])

# The size of a window that has another shape than its page.
WIDE_WINDOW = (1700, 900)

# Pixels to the inch in a window.
WINDOW_RESOLUTION = 85

# A user's file with the colors and the size of windows, and the color wheat.
WINDOW_DEFAULTS = "gwm*background: wheat\ngwm*xwindows*geometry: 600x450\n"
DEFAULT_SIZE = (600, 450)
WHEAT = b"\xf5\xde\xb3"

# White paper, as in a file.
PAPER = {"PGPLOT_BACKGROUND": "white", "PGPLOT_FOREGROUND": "black"}

RED = PLOT_COLORS["positions"]

# The levels in the even and in the odd rows of an image of stripes.
STRIPES = {frozenset({0}), frozenset({255})}

# A pixel of M31, and its size in seconds of arc.
PIXEL = (201, 81)
PIXEL_SIZE = 36

# Opposite corners that a user clicks at, in pixels from the upper left corner
# of a window, on the image of M31 and beside it.
ON_IMAGE = ((300, 150), (420, 230))
BESIDE_IMAGE = ((20, 300), (140, 420))

# What a command says if the page of a device has another size than the graphics
# database.
CHANGED_SIZE = ("Display has changed size", "Deleting previous database entries")

# What a command that waits for the cursor says if the user closes the window.
NO_CURSOR = "The graphics cursor could not be read. The window may have been closed."

# Commands that wait for the cursor.
CURSOR_COMMANDS = (
    ("cursor", "maxpos=2"),
    ("picdef", "mode=cursor"),
    ("piccur",),
    ("zaplin", "in=../m31", "out=zapped", "mode=cursor", "lincol=region"),
    ("segment", "in1=../m31", "in2=!", "out=inside", "mode=cursor", "maxpoly=1"),
    ("lutview", "mode=cursor"),
    ("centroid", "ndf=../m31", "mode=cursor"),
    ("beamfit", "ndf=../m31", "mode=cursor", "beams=1"),
    ("ardgen", "ardout=../region", "shape=circle"),
)

# Commands for one process, among them two that fail, and the windows that they
# draw in.  The third one waits for a click.
SHARED_PROCESS = (
    "display in=../m31 mode=percentiles percentiles=[5,95] device=xwindows",
    "gdset device=xwindows",
    "cursor plot=mark maxpos=1 device=xwindows",
    "piclist picnum=99 device=xwindows",
    "linplot ndf=../m31(,150) device=no/such/device",
    "linplot ndf=../m31(,150) device=x2windows",
    "contour ndf=../m31 clear=no mode=percentiles percentiles=[80,95] device=xwindows",
)
SHARED_WINDOWS = ("xwindows", "xwindows2")
SHARED_FAILURES = 2

Result = TypeVar("Result")


class Position(NamedTuple):
    """A position on M31, in seconds of arc and in pixels."""

    ra: float
    dec: float
    x: float
    y: float


def seconds(text: str) -> float:
    """Return the seconds in a number such as 0:42:44.3."""
    hours, minutes, rest = (float(part) for part in text.split(":"))
    return 3600 * hours + 60 * minutes + rest


def with_user(
    session: Session, work: Callable[[], Result], *actions: Callable[[], None]
) -> Result:
    """Do some work while a user acts each time that it waits for the cursor."""
    with threads(1) as pool:
        future = pool.submit(work)
        try:
            for action in actions:
                stop = time.monotonic() + TIME_LIMIT
                while not session.is_awaited(WINDOW):
                    if future.done():
                        # This raises the error, if the work has ended with one.
                        result = future.result()
                        raise CommandFailure(f"nobody waits for {WINDOW}:\n{result}")
                    if time.monotonic() > stop:
                        raise CommandFailure(f"nobody waits for {WINDOW}")
                    time.sleep(0.01)
                action()
            return future.result()
        except BaseException:
            # Nobody clicks any more.
            session.end_commands()
            raise


def changed_box(before: Page, after: Page) -> Box:
    """Return the box around what is different, from the upper left corner."""
    width = before.width
    places = [
        divmod(i // 3, width)
        for i in range(0, len(before.pixels), 3)
        if before.pixels[i : i + 3] != after.pixels[i : i + 3]
    ]
    if not places:
        raise AssertionError("nothing has changed")
    rows, columns = zip(*places)
    return Box(min(columns), min(rows), max(columns) + 1, max(rows) + 1)


def box_of(corners: tuple[tuple[int, int], tuple[int, int]]) -> Box:
    """Return the box that has two opposite corners."""
    (x1, y1), (x2, y2) = corners
    return Box(min(x1, x2), min(y1, y2), max(x1, x2), max(y1, y2))


def base_shape(session: Session, device: str) -> float:
    """Return the width of the base picture of a device in units of its height."""
    text = session.kappa("gdstate", "outline=no", f"device={device}")
    for sentence in CHANGED_SIZE:
        if sentence in text:
            raise AssertionError(text)
    if "The current picture is a BASE picture" not in text:
        raise AssertionError(text)
    width, height = (float(end) for end in re.findall(r"0\.000 to (\S+)", text))
    return width / height


def without_smoothing(page: Page) -> Page:
    """Return a page on which each pixel has the color that covers most of it.

    That is right for the colors of PLOT_COLORS, and makes an image black and
    white.
    """
    levels = bytes(255 * (level > 127) for level in range(256))
    return page._replace(pixels=page.pixels.translate(levels))


def largest_difference(page: Page, other: Page, size: int) -> float:
    """Divide two pages into squares, and compare the brightness of each."""
    differences = []
    for top in range(0, page.height - size + 1, size):
        for left in range(0, page.width - size + 1, size):
            total = 0
            for row in range(top, top + size):
                start = 3 * (row * page.width + left)
                total += sum(page.pixels[start : start + 3 * size])
                total -= sum(other.pixels[start : start + 3 * size])
            differences.append(abs(total) / (3 * size * size))
    return max(differences)


class WindowTest(PlotTest):
    """KAPPA in the windows of giza-window."""

    def draw_on_paper(self, draw: Callable[[Session, str], None]) -> tuple[Page, Page]:
        """Return a plot in an enlarged window, and as Poppler draws it from a PDF file.

        The page of the file has the size of that of the window.
        """
        window = self.session("window")
        window.environment.update(PAPER)
        draw(window, WINDOW)
        window.resize(WINDOW, *LARGE_WINDOW)

        file = self.session("file")
        file.environment.update(PAPER)
        # In thousandths of an inch, for a page that is not turned.
        for name, length in zip(("HEIGHT", "WIDTH"), WINDOW_SIZE):
            size = round(1000 * length / WINDOW_RESOLUTION)
            file.environment[f"PGPLOT_PS_{name}"] = str(size)
        draw(file, "apdf_l")
        width, height = LARGE_WINDOW
        file.run(
            "pdftoppm",
            "-singlefile",
            *("-scale-to-x", str(width), "-scale-to-y", str(height)),
            *("-aa", "no", "-aaVector", "no"),
            "pgplot.pdf",
            "../page",
        )
        return window.window(WINDOW), read_ppm(file.root / "page.ppm")

    @needs("pdftoppm")
    def test_same_image_as_a_file(self) -> None:
        """An image with its axes is the same in a window and in a PDF file."""
        page, expected = self.draw_on_paper(Session.display)
        self.assertLess(largest_difference(page, expected, 32), 16)

    @needs("pdftoppm")
    def test_same_plot_as_a_file(self) -> None:
        """Three commands give the same plot in a window and in a PDF file."""
        page, expected = self.draw_on_paper(Session.draw_all)
        self.assert_same_plot(without_smoothing(page), expected)

    @needs("pdftoppm")
    def test_panels(self) -> None:
        """Commands can draw in a picture at each corner of a window."""

        def draw(session: Session, device: str) -> None:
            for mode in CORNERS:
                session.select_corner(device, mode)
                session.draw_all(device)

        page, expected = self.draw_on_paper(draw)
        page = without_smoothing(page)
        for mode in CORNERS:
            with self.subTest(corner=mode):
                self.assert_same_plot(page.corner(mode), expected.corner(mode))

    def marked_image(self, session: Session) -> str:
        """Return the name of a copy of M31, in which PIXEL is bad."""
        column, row = PIXEL
        session.kappa(
            "chpix",
            f"in={session.m31()}",
            "out=../marked",
            f"section='{column},{row}'",
            "newval=bad",
        )
        return "../marked"

    def check_cursor(self, session: Session) -> None:
        """Click at the only red pixel, and compare what CURSOR says with PIXEL."""
        places = session.window(WINDOW).places(RED)
        self.assertGreater(len(places), 0)
        y, x = (sum(numbers) / len(places) + 0.5 for numbers in zip(*places))
        text = with_user(
            session,
            functools.partial(
                session.kappa, "cursor", "maxpos=1", "showpixel=yes", f"device={WINDOW}"
            ),
            functools.partial(session.click, WINDOW, x, y),
        )
        number = r"([\d:.]+)"
        found = re.search(rf"{number} +{number}\s+\({number} +{number}\)", text)
        if found is None:
            self.fail(f"no position:\n{text}")
        position = Position(
            seconds(found[1]), seconds(found[2]), float(found[3]), float(found[4])
        )

        # The middle of a pixel is half a pixel below its number.
        middle = [number - 0.5 for number in PIXEL]
        text = session.kappa(
            "wcstran",
            f"ndf={session.m31()}",
            f"posin='{middle[0]} {middle[1]}'",
            "framein=PIXEL",
            "frameout=SKY",
        )
        found = re.search(r"RA = (\S+)  Dec = (\S+)", text)
        if found is None:
            self.fail(f"no position:\n{text}")
        wanted = Position(seconds(found[1]), seconds(found[2]), *middle)

        self.assertAlmostEqual(position.x, wanted.x, delta=1)
        self.assertAlmostEqual(position.y, wanted.y, delta=1)
        self.assertAlmostEqual(position.dec, wanted.dec, delta=PIXEL_SIZE)
        # RA is in seconds of time.
        scale = 15 * math.cos(math.radians(wanted.dec / 3600))
        difference = scale * (position.ra - wanted.ra)
        self.assertAlmostEqual(difference, 0, delta=PIXEL_SIZE)

    def test_cursor(self) -> None:
        """CURSOR gives the pixel and the sky position of a click."""
        for corner in (None, "tr"):
            session = self.session(f"corner {corner}")
            image = self.marked_image(session)
            if corner is not None:
                # What is there first must not be taken for the image.
                session.select_corner(WINDOW, "bl")
                session.display(WINDOW)
                session.select_corner(WINDOW, corner)
            session.display(WINDOW, "badcol=red", image=image)
            with self.subTest(corner=corner, size=WINDOW_SIZE):
                self.check_cursor(session)
            for size in (LARGE_WINDOW, WIDE_WINDOW):
                session.resize(WINDOW, *size)
                with self.subTest(corner=corner, size=size):
                    self.check_cursor(session)

    def click_at(
        self, session: Session, *places: tuple[int, int]
    ) -> list[Callable[[], None]]:
        """Return a click at each of some places."""
        return [functools.partial(session.click, WINDOW, *place) for place in places]

    def test_picdef(self) -> None:
        """PICDEF makes a picture between two clicks, and DISPLAY draws there."""
        session = self.session()
        session.display(WINDOW)
        before = session.window(WINDOW)
        with_user(
            session,
            functools.partial(
                session.kappa, "picdef", "mode=cursor", f"device={WINDOW}"
            ),
            *self.click_at(session, *BESIDE_IMAGE),
        )
        outlined = session.window(WINDOW)
        wanted = box_of(BESIDE_IMAGE)
        self.assert_same_box(changed_box(before, outlined), wanted, 2)
        session.display(WINDOW, "axes=no")
        image = changed_box(outlined, session.window(WINDOW))
        # The picture and the image are square.
        self.assert_same_box(image, wanted, 4)

    def test_piccur(self) -> None:
        """PICCUR selects the picture that is clicked at, or keeps the old one."""
        session = self.session()
        for mode in ("bl", "tr"):
            session.select_corner(WINDOW, mode)
            session.display(WINDOW)
        width, height = WINDOW_SIZE
        lower_left = (width // 4, 3 * height // 4)
        for key, corner in (("d", "tr"), (".", "bl")):
            with self.subTest(key=key):
                before = session.window(WINDOW)
                with_user(
                    session,
                    functools.partial(session.kappa, "piccur", f"device={WINDOW}"),
                    *self.click_at(session, lower_left),
                    functools.partial(session.press, WINDOW, key),
                )
                session.kappa("gdclear", "current=yes", f"device={WINDOW}")
                # Only the picture in the corner is empty now.
                box = changed_box(before, session.window(WINDOW))
                left = 0 if corner[1] == "l" else width / 2
                top = 0 if corner[0] == "t" else height / 2
                self.assertGreater(box.top - box.bottom, 100)
                self.assertTrue(left <= box.left < box.right <= left + width / 2, box)
                self.assertTrue(top <= box.bottom < box.top <= top + height / 2, box)

    def test_zaplin(self) -> None:
        """ZAPLIN replaces the region between two clicks."""
        session = self.session()
        session.display(WINDOW)
        # It asks for the next region until it is told that there is none.
        answers = session.root / "answers"
        answers.write_text("exit\n")
        del session.environment["ADAM_NOPROMPT"]
        command = " ".join(
            (
                session.kappa_path("zaplin"),
                *("in=../m31", "out=../zapped", "mode=cursor", "lincol=region"),
                *("zaptype=bad", f"device={WINDOW}", "<../answers"),
            )
        )
        with_user(
            session,
            functools.partial(session.run, "/bin/sh", "-c", command),
            *self.click_at(session, *ON_IMAGE),
        )
        session.display(WINDOW, "badcol=red", image="../zapped")
        page = session.window(WINDOW)
        rows, columns = zip(*page.places(RED))
        box = Box(min(columns), min(rows), max(columns) + 1, max(rows) + 1)
        self.assert_same_box(box, box_of(ON_IMAGE), 2)

    def test_segment(self) -> None:
        """SEGMENT copies what is inside a polygon that is clicked."""
        session = self.session()
        session.display(WINDOW)
        with_user(
            session,
            functools.partial(
                session.kappa,
                "segment",
                *(f"in1={session.m31()}", "in2=!", "out=../inside"),
                *("mode=cursor", "maxpoly=1", f"device={WINDOW}"),
            ),
            *self.click_at(session, (300, 150), (460, 150), (300, 310)),
            functools.partial(session.click, WINDOW, 300, 150, RIGHT),
        )
        session.display(WINDOW, "badcol=red", image="../inside")
        page = session.window(WINDOW)
        red = {(column, row) for row, column in page.places(RED)}
        # Places on both sides of each edge.
        for x, y in ((310, 160), (440, 155), (305, 290), (370, 230)):
            self.assertNotIn((x, y), red)
        for x, y in ((290, 230), (380, 140), (390, 240), (470, 145), (290, 320)):
            self.assertIn((x, y), red)

    def test_lutview(self) -> None:
        """LUTVIEW draws the color table between two clicks."""
        session = self.session()
        session.display(WINDOW)
        before = session.window(WINDOW)
        with_user(
            session,
            functools.partial(
                session.kappa, "lutview", "mode=cursor", f"device={WINDOW}"
            ),
            *self.click_at(session, *BESIDE_IMAGE),
        )
        after = session.window(WINDOW)
        box, wanted = changed_box(before, after), box_of(BESIDE_IMAGE)
        # It is as wide as the picture, and has a height that suits that.
        self.assertAlmostEqual(box.left, wanted.left, delta=2)
        self.assertAlmostEqual(box.right, wanted.right, delta=2)
        self.assertGreaterEqual(box.bottom, wanted.bottom)
        self.assertLessEqual(box.top, wanted.top)
        self.assertGreater(len({after.pixels[i : i + 3] for i in self.inside(box)}), 64)

    def inside(self, box: Box) -> list[int]:
        """Return the indices of the pixels in a box in the window."""
        width = WINDOW_SIZE[0]
        return [
            3 * (row * width + column)
            for row in range(int(box.bottom), int(box.top))
            for column in range(int(box.left), int(box.right))
        ]

    def test_closing_while_a_command_waits(self) -> None:
        """A command that waits ends with an error if its window is closed."""
        for command in CURSOR_COMMANDS:
            with self.subTest(command=command[0]):
                session = self.session(command[0])
                session.display(WINDOW)
                plot = session.window(WINDOW)
                text = with_user(
                    session,
                    functools.partial(
                        session.kappa_error, *command, f"device={WINDOW}"
                    ),
                    functools.partial(session.close, WINDOW),
                )
                self.assertEqual(error_lines(text)[0], NO_CURSOR)
                self.assertEqual(session.window_names(), [f"{WINDOW}\tclosed"])
                # The next command opens it with its plot.
                session.kappa("gdset", f"device={WINDOW}")
                self.assertEqual(session.window_names(), [WINDOW])
                self.assertTrue(session.window(WINDOW) == plot)

    def test_clearing_a_panel(self) -> None:
        """A command that clears its picture leaves the others as they are."""
        session, once = self.session("twice"), self.session("once")
        for mode in ("tr", "bl"):
            session.select_corner(WINDOW, mode)
            session.draw_all(WINDOW)
        before = session.window(WINDOW)
        session.display(WINDOW, "axes=no")
        page = session.window(WINDOW)
        self.assertTrue(page.corner("tr") == before.corner("tr"))
        self.assertFalse(page.corner("bl") == before.corner("bl"))

        once.select_corner(WINDOW, "tr")
        once.draw_all(WINDOW)
        once.select_corner(WINDOW, "bl")
        once.display(WINDOW, "axes=no")
        self.assertTrue(page == once.window(WINDOW), "the old plot is there")

    def test_gdclear(self) -> None:
        """GDCLEAR leaves an empty window, for a new plot."""
        session = self.session()
        session.display(WINDOW)
        plot = session.window(WINDOW)
        session.contour(WINDOW)
        session.kappa("gdclear", f"device={WINDOW}")
        self.assertEqual(session.window_names(), [WINDOW])
        self.assertEqual(set(session.window(WINDOW).pixels), {0})
        session.display(WINDOW)
        self.assertTrue(session.window(WINDOW) == plot)

    def check_gdclear(self, session: Session, size: tuple[int, int]) -> None:
        """Check that a cleared window has an empty page of its size, and a plot there."""
        self.assertEqual(session.window_names(), [WINDOW])
        page = session.window(WINDOW)
        self.assertEqual((page.width, page.height), size)
        self.assertEqual(set(page.pixels), {0})
        shape = base_shape(session, WINDOW)
        self.assertAlmostEqual(shape, size[0] / size[1], delta=0.002)
        self.check_new_plot(session, size)

    def check_new_plot(self, session: Session, size: tuple[int, int]) -> None:
        """Check that the next plot in a window is that of a page of a size."""
        session.display(WINDOW)
        with self.subTest("the same plot as in a PNG file of that size"):
            name = f"file of {size[0]} by {size[1]} pixels"
            image = self.session(name).display_in_png(*size)
            self.assertEqual(session.window(WINDOW).difference(image), 0)

    def test_gdclear_after_a_resize(self) -> None:
        """GDCLEAR gives the next plot the shape and the size of the window."""
        session = self.session()
        session.display(WINDOW)
        for size in (WIDE_WINDOW, (500, 700), WINDOW_SIZE):
            with self.subTest(size=size):
                session.resize(WINDOW, *size)
                text = session.kappa("gdclear", f"device={WINDOW}")
                self.assertEqual(text.strip(), "")
                self.check_gdclear(session, size)

    def test_gdclear_with_another_background(self) -> None:
        """GDCLEAR paints the whole window in the background of the user's palette."""
        session = self.session()
        session.kappa("palentry", "palnum=0", "colour=white", f"device={WINDOW}")
        session.resize(WINDOW, *WIDE_WINDOW)
        session.kappa("gdclear", f"device={WINDOW}")
        self.assertTrue(session.window(WINDOW).is_blank())

    def test_gdclear_of_the_current_picture(self) -> None:
        """GDCLEAR with CURRENT changes neither the page nor the other pictures."""
        session = self.session()
        for mode in ("tr", "bl"):
            session.select_corner(WINDOW, mode)
            session.display(WINDOW)
        pictures = session.kappa("piclist", "picnum=!", f"device={WINDOW}")
        session.resize(WINDOW, *LARGE_WINDOW)
        before = session.window(WINDOW)
        text = session.kappa("gdclear", "current=yes", f"device={WINDOW}")
        self.assertEqual(text.strip(), "")
        page = session.window(WINDOW)
        self.assertEqual((page.width, page.height), LARGE_WINDOW)
        self.assertTrue(page.corner("tr") == before.corner("tr"))
        # The picture is in the lower left quarter, a pixel or two from its edges.
        left = page.corner("bl")
        inside = [
            left.pixels[3 * (row * left.width + 4) : 3 * (row + 1) * left.width - 12]
            for row in range(4, left.height - 4)
        ]
        self.assertFalse(any(any(row) for row in inside))
        self.assertEqual(
            session.kappa("piclist", "picnum=!", f"device={WINDOW}"), pictures
        )

    def test_gdclear_with_panels(self) -> None:
        """GDCLEAR clears all panels and forgets them, whichever is the current one."""
        session = self.session()
        for mode in ("tr", "bl"):
            session.select_corner(WINDOW, mode)
            session.display(WINDOW)
        session.resize(WINDOW, *WIDE_WINDOW)
        session.kappa("gdclear", f"device={WINDOW}")
        self.check_gdclear(session, WIDE_WINDOW)

    def test_gdclear_of_a_closed_window(self) -> None:
        """GDCLEAR opens a closed window as it was, which then has a size as any other."""
        session = self.session()
        session.display(WINDOW)
        session.resize(WINDOW, *WIDE_WINDOW)
        session.close(WINDOW)
        session.kappa("gdclear", f"device={WINDOW}")
        self.check_gdclear(session, WIDE_WINDOW)

    def test_gdclear_in_one_process(self) -> None:
        """A process that has used the old pictures goes on with the new page."""
        self.need_programs("icl")
        session = self.session()
        session.display(WINDOW)
        session.resize(WINDOW, *WIDE_WINDOW)
        display = (
            f"display in={session.m31()} mode=percentiles percentiles=[5,95] "
            f"device={WINDOW}"
        )
        clear = f"gdclear device={WINDOW}"
        text = session.icl(display, clear, display, clear, display)
        for sentence in ("ADAMERR", *CHANGED_SIZE):
            self.assertNotIn(sentence, text)
        self.check_new_plot(session, WIDE_WINDOW)

    def test_gdclear_of_a_file(self) -> None:
        """GDCLEAR leaves the page of a file as it is, whatever windows there are."""
        session = self.session()
        session.kappa("gdclear", "device=pdf_l")
        size = session.pdf_page_size("pgplot.pdf")
        plot = session.page("pgplot.pdf")
        self.assertTrue(plot.is_blank())
        shape = base_shape(session, "pdf_l")
        self.assertAlmostEqual(shape, size.width / size.height, delta=0.002)

        session.display(WINDOW)
        session.resize(WINDOW, *WIDE_WINDOW)
        session.kappa("gdclear", "device=pdf_l")
        self.assertEqual(session.pdf_page_size("pgplot.pdf"), size)
        self.assertEqual(base_shape(session, "pdf_l"), shape)

    def stripes(self, session: Session, *upper_bounds: int) -> str:
        """Return the name of an array of 0 and 1000 in turn along its last axis."""
        axis = "abc"[len(upper_bounds) - 1]
        others = "".join(f"+0*x{other}" for other in "abc"[: len(upper_bounds) - 1])
        session.kappa(
            "maths",
            f"exp='1000*mod(nint(x{axis}-0.5),2){others}'",
            "type=_real",
            f"lbound={[1] * len(upper_bounds)}",
            f"ubound={list(upper_bounds)}",
            "out=../stripes",
        )
        return "../stripes"

    def test_detail_of_an_image(self) -> None:
        """An image has more detail if it is displayed again in a larger window."""
        session = self.session()
        for name, number in zip(("WIDTH", "HEIGHT"), WINDOW_SIZE):
            session.environment[f"PGPLOT_PNG_{name}"] = str(number)
        # Two elements for each pixel, and one for each in the larger window.
        size = 2 * WINDOW_SIZE[1]
        image = self.stripes(session, size, size)
        draw = ("axes=no", "margin=0", "mode=scale", "low=0", "high=1000")

        def display(device: str) -> str:
            """Display the image, and return the bounds of the picture."""
            session.kappa("display", f"in={image}", *draw, f"device={device}")
            return session.kappa("gdstate", "outline=no", f"device={device}")

        def rows(page: Page) -> list[int]:
            """Return the level of each row of the image, but not at its edges."""
            levels = page.pixels[3 * (page.width // 2) :: 3 * page.width]
            return list(levels[4:-4])

        place = display(WINDOW)
        self.assertEqual(len(set(rows(session.window(WINDOW)))), 1)
        display("png")
        file = (session.plots / "pgplot.png").read_bytes()
        self.assertEqual(len(set(rows(session.page("pgplot.png")))), 1)

        session.resize(WINDOW, *LARGE_WINDOW)
        self.assertEqual(len(set(rows(session.window(WINDOW)))), 1)
        self.assertEqual(display(WINDOW), place)
        levels = rows(session.window(WINDOW))
        self.assertEqual({frozenset(levels[::2]), frozenset(levels[1::2])}, STRIPES)
        display("png")
        self.assertTrue((session.plots / "pgplot.png").read_bytes() == file)

        # The first size has too few pixels for it again.
        session.resize(WINDOW, *WINDOW_SIZE)
        self.assertEqual(display(WINDOW), place)
        self.assertEqual(len(set(rows(session.window(WINDOW)))), 1)

    def test_detail_in_a_part_of_the_page(self) -> None:
        """An image in a corner of a larger window has the detail for its own size."""
        session = self.session()
        session.select_corner(WINDOW, "tr")
        session.display(WINDOW)
        session.select_corner(WINDOW, "bl")
        # Two elements for each pixel of the picture in that corner, which is 0.45 of
        # the page, and one for each in the larger window.
        size = 2 * int(0.45 * WINDOW_SIZE[1])
        image = self.stripes(session, size, size)
        draw = ("axes=no", "margin=0", "mode=scale", "low=0", "high=1000")

        def rows() -> list[int]:
            """Return the levels up the middle of the image, but not at its edges."""
            page = session.window(WINDOW).corner("bl")
            levels = page.pixels[3 * (page.width // 2) :: 3 * page.width]
            return list(levels[len(levels) // 8 : -4])

        session.kappa("display", f"in={image}", *draw, f"device={WINDOW}")
        # The mean of two elements, and not one of them.
        self.assertEqual(len(set(rows())), 1)
        self.assertTrue(set(rows()).isdisjoint({0, 255}))
        session.resize(WINDOW, *LARGE_WINDOW)
        other = session.window(WINDOW).corner("tr")
        text = session.kappa("display", f"in={image}", *draw, f"device={WINDOW}")
        for sentence in CHANGED_SIZE:
            self.assertNotIn(sentence, text)
        levels = rows()
        self.assertEqual(set(levels), {0, 255})
        # A picture whose size is not a whole number has a row twice here and there.
        self.assertGreater(len(list(groupby(levels))), 0.98 * len(levels))
        self.assertTrue(session.window(WINDOW).corner("tr") == other)

    def test_detail_of_a_spectrum(self) -> None:
        """CLINPLOT averages fewer channels of a long spectrum in a larger window."""
        session = self.session()
        cube = self.stripes(session, 2, 2, 2 * WINDOW_SIZE[0])

        def height() -> int:
            """Return the number of rows in which there is some of the red curve."""
            page = session.window(WINDOW)
            pixels = zip(*(page.pixels[i::3] for i in range(3)))
            places = (
                place
                for place, (red, green, blue) in enumerate(pixels)
                if red > max(green, blue) + 64
            )
            return len({place // page.width for place in places})

        def clinplot(device: str) -> None:
            """Draw one spectrum with a red curve."""
            session.kappa(
                "clinplot",
                f"ndf={cube}",
                "nx=1",
                "ny=1",
                "ybot=0",
                "ytop=1000",
                "specstyle='colour(curve)=red'",
                f"device={device}",
            )

        clinplot(WINDOW)
        self.assertLess(height(), 10)
        clinplot("png")
        file = (session.plots / "pgplot.png").read_bytes()
        session.resize(WINDOW, *LARGE_WINDOW)
        self.assertLess(height(), 20)
        clinplot(WINDOW)
        self.assertGreater(height(), LARGE_WINDOW[1] // 2)
        clinplot("png")
        self.assertTrue((session.plots / "pgplot.png").read_bytes() == file)

        # Each of these spectra has less than half a sample, and is drawn with one.
        session.resize(WINDOW, 120, 80)
        cube = self.stripes(session, 100, 2, 50)
        spectra = (f"ndf={cube}", "nx=100", "ny=2", "mode=histogram")
        session.kappa("clinplot", *spectra, f"device={WINDOW}")

    def test_gdset(self) -> None:
        """After GDSET, commands that name no device draw in the window."""
        plots = []
        for chosen in (True, False):
            session = self.session(f"chosen {chosen}")
            device = [] if chosen else [f"device={WINDOW}"]
            if chosen:
                session.kappa("gdset", WINDOW)
            image, mode = session.m31(), "mode=percentiles"
            session.kappa("display", image, mode, "percentiles=[5,95]", *device)
            contours = ("clear=no", mode, "percentiles=[80,95]")
            session.kappa("contour", image, *contours, *device)
            self.assertEqual(session.files(), set())
            plots.append(session.window(WINDOW))
        self.assertTrue(plots[0] == plots[1])

    def test_two_windows(self) -> None:
        """Two windows have their own plots, and their own pictures."""
        session = self.session("both")
        session.select_corner(WINDOW, "tr")
        session.display(WINDOW)
        first = session.window(WINDOW)
        session.display("x2windows")
        self.assertEqual(session.window_names(), ["xwindows", "xwindows2"])
        self.assertTrue(session.window(WINDOW) == first)
        second = session.window("xwindows2")
        session.contour(WINDOW)
        self.assertTrue(session.window("xwindows2") == second)
        session.contour("x2windows")

        for device, window in ((WINDOW, WINDOW), ("x2windows", "xwindows2")):
            with self.subTest(device=device):
                alone = self.session(device)
                if device == WINDOW:
                    alone.select_corner(device, "tr")
                alone.display(device)
                alone.contour(device)
                self.assertTrue(session.window(window) == alone.window(window))

    def test_one_process(self) -> None:
        """Commands in one process leave the same windows as each in its own."""
        self.need_programs("icl")
        alone, shared = self.session("alone"), self.session("shared")
        for session in (alone, shared):
            session.outline(WINDOW, "mode=cc")
            session.m31()

        def run_each() -> list[str]:
            """Return the messages of the commands that fail."""
            failures = []
            for command in SHARED_PROCESS:
                task, *parameters = command.split()
                result = alone.execute(alone.kappa_path(task), *parameters)
                if result.returncode != 0:
                    failures.append(f"{command}\n{messages(result)}")
            return failures

        place = (300, 200)
        failures = with_user(alone, run_each, *self.click_at(alone, place))
        self.assertEqual(len(failures), SHARED_FAILURES, failures)
        run_all = functools.partial(shared.icl, *SHARED_PROCESS)
        text = with_user(shared, run_all, *self.click_at(shared, place))
        self.assertEqual(text.count("ADAMERR"), SHARED_FAILURES, text)
        self.assertEqual(shared.window_names(), list(SHARED_WINDOWS))
        for window in SHARED_WINDOWS:
            with self.subTest(window=window):
                page = shared.window(window)
                self.assertGreater(len(set(page.pixels)), 1)
                self.assertTrue(page == alone.window(window), text)

    def test_windows_of_other_sizes(self) -> None:
        """The graphics database starts again with each window that XMAKE makes."""
        session, file = self.session("window"), self.session("file")
        programs = self.starlink / "bin"
        plots = []
        for size in (WINDOW_SIZE, (600, 450), WINDOW_SIZE):
            geometry = f"{size[0]}x{size[1]}"
            session.run(str(programs / "xmake"), WINDOW, "-geometry", geometry)
            session.display(WINDOW)
            page = session.window(WINDOW)
            self.assertEqual((page.width, page.height), size)
            self.assertEqual(page.difference(file.display_in_png(*size)), 0)
            pictures = session.kappa("piclist", "picnum=!", f"device={WINDOW}")
            plots.append((page, pictures))
            session.run(str(programs / "xdestroy"), WINDOW)
            self.assertEqual(session.window_names(), [])
        self.assertTrue(plots[0][0] == plots[2][0])
        self.assertEqual(plots[0][1], plots[2][1])

    def session_with_defaults(self, name: str = "session") -> Session:
        """Return a session whose user has a file with defaults for windows."""
        session = self.session(name)
        path = Path(session.environment["HOME"]) / ".Xdefaults"
        path.write_text(WINDOW_DEFAULTS)
        return session

    def check_blank_window(
        self, session: Session, name: str, size: tuple[int, int], color: bytes
    ) -> None:
        """Check that a window has a size and only one color."""
        page = session.window(name)
        self.assertEqual((page.width, page.height), size)
        self.assertEqual(page.pixels[:3], color)
        self.assertTrue(page.pixels == color * (size[0] * size[1]))

    def test_defaults_of_a_window(self) -> None:
        """The user's X defaults file has the size and the colors of new windows."""
        session = self.session_with_defaults()
        for device, name, size in (
            (WINDOW, WINDOW, DEFAULT_SIZE),
            ("x2windows", "xwindows2", WINDOW_SIZE),
        ):
            with self.subTest(device=device):
                text = session.kappa("gdclear", f"device={device}")
                self.assertEqual(text.strip(), "")
                self.check_blank_window(session, name, size, WHEAT)
                text = session.kappa("gdstate", f"device={device}")
                self.assertRegex(text, r"(?m)^ +0 +0\.961 +0\.871 +0\.702 +Wheat$")

    def test_options_of_xmake(self) -> None:
        """XMAKE has the properties that are not given from the X defaults file."""
        session = self.session_with_defaults()
        xmake = str(self.starlink / "bin" / "xmake")
        for options, name, size, color in (
            (("-width", "900"), WINDOW, (900, 450), WHEAT),
            (("-bg", "black"), "xwindows2", WINDOW_SIZE, bytes(3)),
        ):
            with self.subTest(options=options):
                session.run(xmake, name, *options)
                self.check_blank_window(session, name, size, color)

    @needs("gs", "pdfinfo")
    def test_defaults_and_files(self) -> None:
        """The X defaults file has no effect on the plot in a file."""
        plots = []
        for session in (self.session("none"), self.session_with_defaults("file")):
            spectrum = f"ndf={session.m31()}(,150)"
            session.kappa("linplot", spectrum, "device=pdf_l")
            plots.append(
                (session.pdf_page_size("pgplot.pdf"), session.page("pgplot.pdf"))
            )
        self.assertFalse(plots[0][1].is_blank())
        self.assertTrue(plots[0] == plots[1])

    def test_closed_window(self) -> None:
        """A command that adds to a closed window opens it with what it had."""
        session, other = self.session("closed"), self.session("open")
        for each in (session, other):
            each.display(WINDOW)
        session.close(WINDOW)
        self.assertEqual(session.window_names(), [f"{WINDOW}\tclosed"])
        for each in (session, other):
            each.contour(WINDOW)
        self.assertEqual(session.window_names(), [WINDOW])
        self.assertTrue(session.window(WINDOW) == other.window(WINDOW))

    def test_exact_color(self) -> None:
        """A color that is not in the palette is in the window."""
        session = self.session()
        session.kappa(
            "linplot",
            f"ndf={session.m31()}(,150)",
            "style='colour(curve)=#ffbb12'",
            f"device={WINDOW}",
        )
        orange = b"\xff\xbb\x12"
        self.assertGreater(len(session.window(WINDOW).places(orange)), 50)


def main() -> None:
    """Run the tests."""
    parser = argparse.ArgumentParser(description="Test KAPPA in windows.")
    parser.add_argument(
        "--starlink", type=Path, metavar="DIR", required=True, help="test DIR"
    )
    arguments, others = parser.parse_known_args()
    run_tests(installed_starlink(parser, arguments.starlink), others)


if __name__ == "__main__":
    main()
