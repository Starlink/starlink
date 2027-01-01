#!/usr/bin/env python3
"""Test the plots of PAMELA in files, in windows and in KAPPA's pictures.

Usage:
    python3 -I plot_test.py --starlink DIR [-v] [PlotTaskTest.NAME ...]

DIR is an installed Starlink that has PAMELA, KAPPA and giza-window.

Only the standard library is needed.  Poppler and Ghostscript read the plots in
files, and a test is skipped if the one that it needs is missing.

plot_session.py, which KAPPA's tests share, runs the commands, with a home
directory, parameter files and windows that are only there for the test.  The
windows are on no screen.
"""

from __future__ import annotations

import argparse
import functools
import math
import os
import re
import select
import shutil
import subprocess
import sys
import tempfile
import time
import unittest
from collections.abc import Callable
from pathlib import Path
from typing import ClassVar, NamedTuple

# Python does not look for modules in this directory if it runs with -I.
KAPPA = Path(__file__).resolve().parent.parent / "kappa"
sys.path.insert(0, str(KAPPA))

import plot_session
from plot_session import (
    TIME_LIMIT,
    CommandFailure,
    Page,
    PlotTest,
    Session,
    installed_starlink,
    join_lines,
    limit_files,
    messages,
    needs,
    run_tests,
)
from window_test import WINDOW, with_user

# The first and the last column and row of each frame, and what is used of them.
BOUNDS = ("lbound=[1,1]", "ubound=[100,200]")
COLUMNS = ("xstart=20", "xend=80")
ROWS = ("ystart=1", "yend=200")

DETECTOR = ("readout=3", "photon=1")

# A device whose file cannot be made.
NO_DIRECTORY = "no/such/directory/plot.ps/cps"
NOT_OPENED = "Problems opening workstation"

# A number in what KAPPA prints.
NUMBER = r"(-?[\d.]+(?:E[-+]?\d+)?)"

WHITE = b"\xff\xff\xff"
RED = b"\xff\x00\x00"
GREEN = b"\x00\xff\x00"
MAGENTA = b"\xff\x00\xff"
BLACK = b"\x00\x00\x00"

# Axes whose border has a color and a width that nothing else has.
BORDER = "style='colour(border)=magenta,width(border)=5'"

# What REGPIC says about a region of which it uses nothing.
NOT_IN_FRAME = "No column of this region is in the frame"


class Star(NamedTuple):
    """The files that belong to the spectrum of a star in a frame."""

    frame: str
    track: str
    region: str
    sky: str
    fractions: str

    def parameters(self) -> tuple[str, ...]:
        """Return the parameters of the tasks that use what is known of the star."""
        return f"track={self.track}", f"region={self.region}", f"sky={self.sky}"


# The spectrum of the first one is parallel to the columns.  The others go from
# column 40 to column 60, in a straight line and in a parabola.
STRAIGHT = Star("frame", "trace", "regions", "sky", "fractions")
TILTED = Star("tilted", "tilt", "tilt_regions", "tilt_sky", "tilt_fractions")
CURVED = Star("curved", "curve", "curve_regions", "curve_sky", "curve_fractions")

# The column of the tilted star in row 0, and the columns per row.
TILTED_PATH = (39.95, 0.1)


class Limits(NamedTuple):
    """The values at the edges of a plot."""

    left: float
    right: float
    bottom: float
    top: float


class Task(NamedTuple):
    """A task that plots, and what its plot is with the input of make_input."""

    name: str
    # The labels of the axes, and the title if there is one.
    labels: tuple[str, ...]
    limits: Limits
    # The parameter that names the data, and all others but the device.
    data: str
    parameters: tuple[str, ...]
    # The limits for data that are all ten and for data that are all bad, or the
    # message if there is no plot.  They are None if there need not be a plot, or if
    # its limits depend on the noise.
    constant: Limits | str | None
    empty: Limits | str | None
    # What a user types while the task runs.
    lines: tuple[str, ...] = ()
    # What is different from another plot of the same task.
    kind: str = ""

    def title(self) -> str:
        """Return a name for the plot, also for a directory."""
        return f"{self.name}{self.kind}"


FIT = ("output=fitted", "thrlo=-3", "thrhi=3", "ncycle=5", "plot=yes", "auto=yes")

REDUCTION = ("flat=flat", "dload=no", *ROWS, *DETECTOR)

PROFILE = (
    *REDUCTION,
    "npoly=3",
    "sizex=1",
    "thresh=4",
    "nslow=2",
    "badval=60000",
    "nblock=1",
    "nmed=5",
)

EXTRACTION = (
    "spect=extracted",
    *REDUCTION,
    "zaprats=yes",
    "ratlo=-4",
    "rathi=4",
    "eps=0.02",
    "iave=1",
    "plot=yes",
)

POLFIT = Task(
    "polfit",
    ("Pixel number", "Spectrum + fit"),
    Limits(0, 101, 101, 200),
    "input=spectrum",
    (*FIT, "npoly=2"),
    Limits(0, 101, 5, 15),
    "Too few good pixels to fit.",
)

SPLFIT = Task(
    "splfit",
    ("Pixel number", "Spectrum + fit"),
    Limits(0, 101, 101, 200),
    "input=spectrum",
    (*FIT, "nspline=2"),
    Limits(0, 101, 5, 15),
    "Too few good pixels to fit.",
)

PICSTAT = Task(
    "picstat",
    ("Counts", "Number of pixels", "Pixel histogram"),
    # The bins are 3 wide around the median of 51, and a full one has 600 pixels.
    Limits(-99, 201, 0, 720),
    "image=ramp",
    ("streg=regions.txt", "clip=2.5", "plot=yes", "range=5", "nbin=100"),
    # The bins are 1 wide, and one has all 20,000 pixels.
    Limits(-40, 60, 0, 24000),
    "There were no valid pixels.",
)

PROFIT = Task(
    "profit",
    ("Y position", "Fraction"),
    # The brightest column has this part of the light, 1 / (3 sqrt(pi)).
    Limits(-10, 211, -0.2 * 0.188, 1.2 * 0.188),
    "image=frame",
    ("fract=profile", *STRAIGHT.parameters(), *PROFILE, "plot=yes"),
    None,
    "There are no good blocks to fit.",
    ("",) * 40,
)

OPTEXT = Task(
    "optext",
    ("X-column", "Profile", "ROW 60"),
    # The cosmic ray has 1000 counts, and 10 of them are those of the sky.
    Limits(41, 59, -99, 1089),
    "image=struck",
    ("fract=fractions", *STRAIGHT.parameters(), *EXTRACTION),
    None,
    None,
    ("y",),
)

PPLOT = Task(
    "pplot",
    ("Pixels", "Image value", "Mean X profile of file"),
    # The axis goes from 0.5 to 99.5, and the values from 1 to 100.
    Limits(0, 100, 0, 110),
    "image=ramp",
    ("xstart=1", "xend=100", *ROWS, "dirn=x", "auto=yes"),
    # This frame has no axis, and the numbers of its columns go to 100.
    Limits(0, 110, 5, 15),
    Limits(0, 100, -0.5, 0.5),
)

NOISE = Task(
    "noise",
    ("Mean value", "RMS fluctuation", "Noise analysis"),
    Limits(0.1, 1e5, 1, 1000),
    "files=ramp.txt",
    ("xstart=1", "xend=100", *ROWS, "nxbox=10", "nybox=10"),
    Limits(0.1, 1e5, 1, 1000),
    Limits(0.1, 1e5, 1, 1000),
    ("3 1 0", ""),
)


IMAGE_TITLE = "frame(20:80,1:200)"

REGIONS = (
    *("flat=flat", "dload=no", "trace=yes", "track=trace", "region=others"),
    *(*COLUMNS, *ROWS, "method=t"),
)

REGPIC_PROFILE = Task(
    "regpic",
    ("X pixels", "Average profile", IMAGE_TITLE),
    Limits(19.5, 80.5, 0, 250),
    "image=frame",
    (*REGIONS, "grey=no", "nwidth=1", "auto=no", "limits=[0,250]"),
    Limits(19.5, 80.5, 0, 250),
    Limits(19.5, 80.5, 0, 250),
    ("22,38", "62,78", "Q", "42,58"),
    kind="-profile",
)

REGPIC_IMAGE = Task(
    "regpic",
    ("X pixels", "Y pixels", IMAGE_TITLE),
    Limits(19.5, 80.5, 0.5, 200.5),
    "image=frame",
    (*REGIONS, "grey=yes", "auto=no", "limits=[0,250]"),
    Limits(19.5, 80.5, 0.5, 200.5),
    Limits(19.5, 80.5, 0.5, 200.5),
    ("22,20,38,180", "62,20,78,180", "Q", "42,20,58,180"),
    kind="-image",
)

TRACKING = (
    *("flat=flat", "old=no", "track=other", "nspline=2", "order=4", "nfpoly=2"),
    *(*COLUMNS, *ROWS, "pick=yes", "nobj=1", "iobj=1", "iblock=20", "ypos=100"),
    *("width=20", "esig=5", "fwhm=0", *DETECTOR, "clip=4", "nblock=2", "psig=4"),
    *("tcycle=1", "change=1"),
)

TRACK_IMAGE = Task(
    "track",
    ("Column number, i", "Row number, j", IMAGE_TITLE),
    Limits(19.5, 80.5, 0.5, 200.5),
    "image=frame",
    (*TRACKING, "plot=yes", "auto=no", "limits=[0,250]"),
    "Failed to fit spline",
    "Not enough objects located",
    ("y", "n"),
    kind="-image",
)

TRACK_FIT = TRACK_IMAGE._replace(
    labels=("Y position", "X position - order 2 fit", IMAGE_TITLE),
    # The residuals are up to 0.026, and there is a tenth beyond them.
    limits=Limits(0, 201, -0.126, 0.126),
    lines=("n", "y"),
    kind="-fit",
)

FRACTIONS = (
    *("region=regions", "sky=sky", "spect=extracted", *REDUCTION, "old=no"),
    *("npoly=3", "profit=polynomials", "thresh=4", "nblock=4", "nmed=5"),
    *("zaprats=yes", "ratlo=-4", "rathi=4", "eps=0.02", "plot=yes"),
)

EXTOPT_CUTS = Task(
    "extopt",
    ("X-column", "Fraction", "Profiles"),
    Limits(41, 59, 0, 1),
    "image=struck",
    FRACTIONS,
    None,
    "Insufficient OK blocks to fit polys",
    ("y", "n", "n"),
    kind="-cuts",
)

EXTOPT_FIT = EXTOPT_CUTS._replace(
    labels=("Y-row", "Fraction", "Fit of column 42"),
    limits=Limits(0, 201, -0.1, 1.1),
    lines=("n", "y", "E", "n"),
    kind="-fit",
)

EXTOPT_REJECTED = EXTOPT_CUTS._replace(
    labels=("X-column", "Profile", "ROW 60"),
    limits=Limits(41, 59, -99, 1089),
    lines=("n", "n", "y", "y"),
    kind="-rejected",
)

# The column and the row in the middle of the squares of mark_frame.
MARKS = ((25, 40), (75, 160))

# Whether a plot is in the right half of a window, and the size that the window gets
# while a task waits for the cursor.
WINDOWS = (
    ("whole", False, None),
    ("half", True, None),
    ("larger", True, (1170, 900)),
)

# With this style only the data are white.
MAGENTA_AXES = "style='colour=magenta'"

SELECTIONS = (REGPIC_PROFILE, REGPIC_IMAGE)
TRACKS = (TRACK_IMAGE, TRACK_FIT)
EXTRACTIONS = (EXTOPT_CUTS, EXTOPT_FIT, EXTOPT_REJECTED)
TASKS = (
    *(POLFIT, SPLFIT, PICSTAT, PROFIT, OPTEXT, PPLOT, NOISE),
    *(*SELECTIONS, *TRACKS, *EXTRACTIONS),
)


def execute(
    session: Session,
    task: str,
    *parameters: str,
    lines: tuple[str, ...] = (),
    size_limit: int | None = None,
) -> subprocess.CompletedProcess[bytes]:
    """Run a task of PAMELA with what a user types, whatever its result.

    It cannot write more than size_limit bytes to any file.
    """
    prepare = None
    if size_limit is not None:
        prepare = functools.partial(limit_files, size_limit)
    command = [str(session.starlink / "bin" / "pamela" / task), *parameters]
    with session.started(
        command,
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        preexec_fn=prepare,
    ) as process:
        typed = "".join(f"{line}\n" for line in lines).encode()
        try:
            output, _ = process.communicate(typed, timeout=TIME_LIMIT)
        except subprocess.TimeoutExpired:
            raise CommandFailure(
                f"took more than {TIME_LIMIT} seconds: {' '.join(command)}"
            ) from None
    return subprocess.CompletedProcess(command, process.returncode, output)


def pamela(
    session: Session, task: str, *parameters: str, lines: tuple[str, ...] = ()
) -> str:
    """Run a task of PAMELA that must succeed, and return what it prints."""
    result = execute(session, task, *parameters, lines=lines)
    text = messages(result)
    if result.returncode != 0:
        raise CommandFailure(
            f"exit {result.returncode}: {task} {' '.join(parameters)}\n{text}"
        )
    return text


def pamela_error(
    session: Session,
    task: str,
    *parameters: str,
    lines: tuple[str, ...] = (),
    size_limit: int | None = None,
) -> str:
    """Run a task of PAMELA that must fail, and return what it prints."""
    result = execute(session, task, *parameters, lines=lines, size_limit=size_limit)
    text = messages(result)
    # The status is 1 after an error.  After a crash it is another one.
    if result.returncode != 1:
        raise CommandFailure(
            f"exit {result.returncode} instead of an error: "
            f"{task} {' '.join(parameters)}\n{text}"
        )
    return text


def abort_at_device(session: Session, task: Task) -> str:
    """Give up when a task asks for another device for its first plot.

    The first question of the task itself takes all that has been typed.  So the
    answer for the device has to come later.
    """
    environment = dict(session.environment)
    del environment["ADAM_NOPROMPT"]
    command = [
        str(session.starlink / "bin" / "pamela" / task.name),
        *(task.data, *task.parameters, "device=plotter"),
    ]
    reader, writer = os.pipe()
    with (
        open(reader, "rb") as typed,
        open(writer, "wb", buffering=0) as keyboard,
        session.started(
            command,
            environment,
            stdin=typed,
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
        ) as process,
    ):
        keyboard.write("".join(f"{line}\n" for line in task.lines).encode())
        stop = time.monotonic() + TIME_LIMIT
        while select.select([typed], [], [], 0)[0]:
            if process.poll() is not None or time.monotonic() > stop:
                raise CommandFailure(f"{task.name} asked nothing")
            time.sleep(0.01)
        keyboard.write(b"!!\n")
        output, _ = process.communicate(timeout=TIME_LIMIT)
    if process.returncode != 1:
        raise CommandFailure(f"exit {process.returncode}:\n{output.decode()}")
    return output.decode()


def error_lines(text: str) -> list[str]:
    """Return the error messages, also one on the line of a question before it."""
    return plot_session.error_lines(re.sub(r"(?<=[^\n])!! ", "\n!! ", text))


def draw(session: Session, task: Task, *parameters: str) -> str:
    """Run a task with its own data and parameters, and others."""
    return pamela(
        session, task.name, task.data, *task.parameters, *parameters, lines=task.lines
    )


def make_input(session: Session) -> None:
    """Make the input of all tasks in the directory of the plots.

    The frame has the spectrum of a star along its columns, which is at the same
    place in all rows, on a sky of ten counts.
    """
    for name, expression in (
        ("frame", "200*exp(-((XA-49.5)/3)**2)+10+3*sin(97*XA*XB)"),
        # Each pixel has the number of its column.
        ("ramp", "XA+0.5+0*XB"),
    ):
        session.kappa(
            "maths", f"exp='{expression}'", f"out={name}", "type=_REAL", *BOUNDS
        )
    for name, mean in (("flat", 1), ("constant", 10)):
        session.kappa("creframe", f"out={name}", "mode=FL", f"mean={mean}", *BOUNDS)
    for name, original, section, value in (
        ("empty", "ramp", "1:100,1:200", "bad"),
        ("struck", "frame", "50,60", "1000"),
    ):
        session.kappa(
            "chpix",
            f"in={original}",
            f"out={name}",
            f"section='{section}'",
            f"newval={value}",
        )
    session.kappa(
        "maths",
        "exp='XA+100.5'",
        "out=spectrum",
        "type=_REAL",
        "lbound=1",
        "ubound=100",
    )
    for name in ("constant", "empty"):
        session.kappa("ndfcopy", f"in='{name}(,1)'", f"out={name}_row", "trim=yes")
        (session.plots / f"{name}.txt").write_text(f"{name}\n")
    (session.plots / "ramp.txt").write_text("ramp\nconstant\n")
    (session.plots / "regions.txt").write_text("1 100 1 200\n")

    reduce_star(session, STRAIGHT)


def make_tilted(session: Session) -> None:
    """Make the frame with the tilted spectrum."""
    session.kappa(
        "maths",
        "exp='200*exp(-((XA-39.5-0.1*XB)/3)**2)+10+3*sin(97*XA*XB)'",
        f"out={TILTED.frame}",
        "type=_REAL",
        *BOUNDS,
    )


def reduce_star(session: Session, star: Star) -> None:
    """Make the files that OPTEXT needs for the spectrum of a star."""
    track_star(session, star)
    choose_regions(session, star, star.region, "grey=no", "device=regions.ps/cps")
    pamela(session, "skyfit", *sky_parameters(star, star.sky))
    pamela(
        session,
        "profit",
        f"image={star.frame}",
        f"fract={star.fractions}",
        *star.parameters(),
        *PROFILE,
        "plot=no",
    )


def sky_parameters(star: Star, name: str) -> tuple[str, ...]:
    """Return the parameters with which SKYFIT fits the sky beside a star."""
    return (
        f"image={star.frame}",
        "flat=flat",
        "dload=no",
        f"region={star.region}",
        "trace=yes",
        f"track={star.track}",
        f"sky={name}",
        *COLUMNS,
        *ROWS,
        "npoly=2",
        "thresh=4",
        *DETECTOR,
    )


def track_star(session: Session, star: Star) -> str:
    """Find the place of the star in each row, and return what TRACK prints."""
    return pamela(session, "track", *track_parameters(star))


def track_parameters(star: Star) -> tuple[str, ...]:
    """Return the parameters with which TRACK finds a star, without a plot."""
    return (
        f"image={star.frame}",
        "flat=flat",
        "old=no",
        f"track={star.track}",
        "nspline=2",
        "order=4",
        "nfpoly=2",
        *COLUMNS,
        *ROWS,
        "pick=yes",
        "nobj=1",
        "iobj=1",
        "iblock=20",
        "ypos=100",
        "plot=no",
        "width=20",
        "esig=5",
        "fwhm=0",
        *DETECTOR,
        "clip=4",
        "nblock=2",
        "psig=4",
        "tcycle=1",
        "change=1",
    )


def choose_regions(
    session: Session,
    star: Star,
    name: str,
    *parameters: str,
    lines: tuple[str, ...] = ("22,38", "62,78", "Q", "42,58"),
) -> str:
    """Choose the columns of the sky and of the star, and return what REGPIC prints."""
    return pamela(
        session,
        "regpic",
        f"image={star.frame}",
        "flat=flat",
        "dload=no",
        "trace=yes",
        f"track={star.track}",
        f"region={name}",
        *COLUMNS,
        *ROWS,
        "auto=yes",
        "nwidth=1",
        "method=t",
        *parameters,
        lines=lines,
    )


def other_data(task: Task, name: str) -> str:
    """Return the parameter for data that are named by what they have."""
    parameter = task.data.split("=")[0]
    ending = {"files": ".txt", "input": "_row"}.get(parameter, "")
    return f"{parameter}={name}{ending}"


def select_half(session: Session, device: str, side: str) -> None:
    """Let the next plot be in a half of the page, and give that a name."""
    session.kappa(
        "picdef",
        f"mode=c{side[0]}",
        "fraction=[0.5,1]",
        "outline=no",
        f"device={device}",
    )
    session.kappa("piclabel", f"label={side}", f"device={device}")


def open_window(session: Session, is_half: bool = False) -> None:
    """Open the window, and select the whole of it or its right half."""
    session.kappa("gdclear", f"device={WINDOW}")
    if is_half:
        select_half(session, WINDOW, "right")


def gray_levels(page: Page) -> set[int]:
    """Return the levels between black and white that the pixels of an image have."""
    pixels = zip(*(page.pixels[i::3] for i in range(3)))
    return {red for red, *others in pixels if others == [red, red]} - {0, 255}


def mark_frame(session: Session, original: str) -> None:
    """Make a frame with two squares of three by three pixels beside the star."""
    for number, (column, row) in enumerate(MARKS):
        name = f"marked{number}"
        session.kappa(
            "chpix",
            f"in={original}",
            f"out={name}",
            f"section='{column - 1}:{column + 1},{row - 1}:{row + 1}'",
            "newval=1000",
        )
        original = name


def clicks_on_image(
    session: Session,
    pixels: tuple[tuple[int, int, str], ...],
    size: tuple[int, int] | None = None,
) -> tuple[Callable[[], None], ...]:
    """Return what a user does who clicks at pixels of the frame of mark_frame.

    The user presses some keys at each of them, and gives the window another size
    before that.  The marks show where the pixels are.  They have to be the only
    white things in the window, but the user looks only once.
    """
    marks: list[tuple[float, float]] = []

    def look() -> None:
        if size is not None:
            session.resize(WINDOW, *size)
        places = session.window(WINDOW).places(WHITE)
        columns = [column for _, column in places]
        middle = (min(columns) + max(columns)) / 2
        for is_right in (False, True):
            mark = [place for place in places if (place[1] > middle) == is_right]
            y, x = ((min(ends) + max(ends) + 1) / 2 for ends in zip(*mark))
            marks.append((x, y))

    def click(column: int, row: int) -> None:
        if not marks:
            look()
        (left, lower), (right, upper) = marks
        (first, bottom), (last, top) = MARKS
        session.click(
            WINDOW,
            left + (column - first) * (right - left) / (last - first),
            lower + (row - bottom) * (upper - lower) / (top - bottom),
        )

    actions: list[Callable[[], None]] = []
    for column, row, keys in pixels:
        actions.append(functools.partial(click, column, row))
        actions += (functools.partial(session.press, WINDOW, key) for key in keys)
    return tuple(actions)


def shown_coordinates(text: str) -> list[tuple[float, float]]:
    """Return the coordinates that a task has printed for the key S."""
    pattern = rf"Coordinates are X: +{NUMBER}, Y: +{NUMBER}"
    return [(float(x), float(y)) for x, y in re.findall(pattern, text)]


def region_limits(session: Session, name: str) -> tuple[float, float]:
    """Return the first and the last column of the object that REGPIC has stored."""
    trace = str(session.starlink / "bin" / "hdstrace")
    text = session.run(trace, f"{name}.more.pamela.regpic").decode()
    found = [
        re.search(rf"^ *{edge} +<_REAL> +{NUMBER}", text, re.MULTILINE)
        for edge in ("LEFT", "RIGHT")
    ]
    if None in found:
        raise AssertionError(f"no limits:\n{text}")
    left, right = (float(match.group(1)) for match in found if match)
    return left, right


def sky_columns(session: Session, name: str) -> tuple[int, int]:
    """Return the first column of the sky, and how many there are."""
    text = session.kappa("stats", f"ndf={name}")
    total = re.search(rf"Pixel sum +: +{NUMBER}", text)
    first = re.search(r"Maximum pixel value +: +1\n +At pixel +: +\((\d+)\)", text)
    if total is None or first is None:
        raise AssertionError(f"no sky:\n{text}")
    return int(first.group(1)), int(float(total.group(1)))


def mean(session: Session, data: str) -> float:
    """Return the mean of all values."""
    text = session.kappa("stats", f"ndf={data}")
    found = re.search(rf"Pixel mean +: +{NUMBER}", text)
    if found is None:
        raise AssertionError(f"no mean:\n{text}")
    return float(found.group(1))


def values(session: Session, data: str, component: str = "data") -> list[float]:
    """Return the values of all pixels, where a bad one is not a number.

    It is an error if a task has written a value that is not a number.
    """
    log = session.plots / "values.txt"
    log.unlink(missing_ok=True)
    session.kappa(
        "look",
        f"ndf={data}",
        f"comp={component}",
        "mode=all",
        "format=vlist",
        f"logfile={log.name}",
        "quiet=yes",
    )
    found = []
    for text in log.read_text().split():
        value = math.nan if text == "BAD" else float(text)
        if text != "BAD" and not math.isfinite(value):
            raise AssertionError(f"{data} has the value {text}")
        found.append(value)
    return found


def pixel_values(
    session: Session, name: str, columns: tuple[int, int], rows: tuple[int, int]
) -> dict[tuple[int, int], float]:
    """Return the values of the pixels in some columns and rows."""
    section = f"{columns[0]}:{columns[1]},{rows[0]}:{rows[1]}"
    pixels = [
        (column, row)
        for row in range(rows[0], rows[1] + 1)
        for column in range(columns[0], columns[1] + 1)
    ]
    return dict(zip(pixels, values(session, f"'{name}({section})'"), strict=True))


def pamela_extension(session: Session, name: str) -> list[str]:
    """Return the components of the PAMELA extension of an NDF, and their values."""
    trace = str(session.starlink / "bin" / "hdstrace")
    text = session.run(trace, f"{name}.more.pamela", "full=yes").decode()
    # The first line has the name of the file.
    return text.strip().splitlines()[1:]


def chi_squared(text: str) -> float:
    """Return the reduced chi-squared of the last fit of PROFIT."""
    found = re.findall(rf"Reduced Chi-squared of fit = {NUMBER}", text)
    if not found:
        raise AssertionError(f"no fit:\n{text}")
    return float(found[-1])


def half(page: Page, side: str) -> Page:
    """Return the left or the right half of a page."""
    width = page.width // 2
    left = 0 if side == "left" else page.width - width
    starts = (3 * (row * page.width + left) for row in range(page.height))
    return Page(
        width, page.height, b"".join(page.pixels[i : i + 3 * width] for i in starts)
    )


def current_picture(session: Session, device: str) -> str:
    """Return what KAPPA says about the picture that is current on a device."""
    text = session.kappa("gdstate", "outline=no", f"device={device}")
    return join_lines(text.partition("The following Frames")[0])


def data_limits(session: Session, device: str) -> Limits:
    """Return the limits of the last plot, and leave it as the current picture."""
    session.kappa("piclist", "name=data", "picnum=last", f"device={device}")
    text = current_picture(session, device)
    ends = re.findall(rf"Axis \d .*? : {NUMBER} to {NUMBER}", text)
    if "The current picture is a DATA picture" not in text or len(ends) != 2:
        raise AssertionError(f"no limits:\n{text}")
    return Limits(*(float(end) for pair in ends for end in pair))


def drawn_values(page: Page, limits: Limits, color: bytes) -> Limits:
    """Return the values of the axes between which a plot with BORDER has a color."""
    border = page.color_box(MAGENTA)
    if border is None:
        raise AssertionError("the plot has no border")
    places = [
        (page.height - row, column)
        for row, column in page.places(color)
        if border.bottom < page.height - row < border.top
        and border.left < column < border.right
    ]
    if not places:
        raise AssertionError("the plot has nothing with the color")
    x_scale = (limits.right - limits.left) / (border.right - border.left)
    y_scale = (limits.top - limits.bottom) / (border.top - border.bottom)
    rows, columns = zip(*places)
    return Limits(
        limits.left + (min(columns) - border.left) * x_scale,
        limits.left + (max(columns) + 1 - border.left) * x_scale,
        limits.bottom + (min(rows) - 1 - border.bottom) * y_scale,
        limits.bottom + (max(rows) - border.bottom) * y_scale,
    )


def drawn_columns(
    page: Page, limits: Limits, color: bytes, value: float
) -> list[float]:
    """Return where lines with a color cross a height in a plot with BORDER."""
    border = page.color_box(MAGENTA)
    if border is None:
        raise AssertionError("the plot has no border")
    part = (value - limits.bottom) / (limits.top - limits.bottom)
    height = border.bottom + part * (border.top - border.bottom)
    line = page.height - 1 - int(height)
    columns = [column for row, column in page.places(color) if row == line]
    # A line can be some pixels wide.
    starts = [column for column in columns if column - 1 not in columns]
    ends = [column + 1 for column in columns if column + 1 not in columns]
    scale = (limits.right - limits.left) / (border.right - border.left)
    return [
        limits.left + ((start + end) / 2 - border.left) * scale
        for start, end in zip(starts, ends)
    ]


class PlotTaskTest(PlotTest):
    """The tasks of PAMELA that draw one plot at a time."""

    input: ClassVar[Path]

    @classmethod
    def setUpClass(cls) -> None:
        """Make the input of the tasks once for all tests."""
        if not (cls.starlink / "bin" / "pamela" / "pamela_mon").exists():
            raise unittest.SkipTest("not found: pamela/pamela_mon")
        directory = tempfile.TemporaryDirectory()
        cls.addClassCleanup(directory.cleanup)
        session = Session(cls.starlink, Path(directory.name) / "session")
        make_input(session)
        cls.input = session.plots

    def session(self, name: str = "session") -> Session:
        """Return a new session that has the input of the tasks."""
        session = super().session(name)
        shutil.copytree(self.input, session.plots, dirs_exist_ok=True)
        return session

    def assert_limits(self, limits: Limits, expected: Limits) -> None:
        """Compare limits, with a tolerance of a hundredth of the plot."""
        width = expected.right - expected.left
        height = expected.top - expected.bottom
        for edge, value, wanted, size in zip(
            Limits._fields, limits, expected, (width, width, height, height)
        ):
            self.assertAlmostEqual(
                value, wanted, delta=0.01 * size, msg=f"{edge}: {limits}"
            )

    def assert_text(self, session: Session, expected: tuple[str, ...]) -> None:
        """Look for texts on the page of a PDF file."""
        text = session.run("pdftotext", "pgplot.pdf", "-").decode()
        for line in expected:
            self.assertIn(line, " ".join(text.split()))

    @needs("pdftotext")
    def test_labels(self) -> None:
        """The labels of the axes and the title are on the page."""
        for task in TASKS:
            with self.subTest(task=task.title()):
                session = self.session(task.title())
                draw(session, task, "device=pdf_l")
                self.assert_text(session, task.labels)

    def test_limits(self) -> None:
        """The graphics database has a picture with the limits of the plot."""
        for task in TASKS:
            with self.subTest(task=task.title()):
                session = self.session(task.title())
                draw(session, task, "device=pdf_l")
                self.assert_limits(data_limits(session, "pdf_l"), task.limits)

    def test_logarithmic_axes(self) -> None:
        """CURSOR gives the values at a click in the plot of NOISE."""
        session = self.session()
        draw(session, NOISE, BORDER, f"device={WINDOW}")
        page = session.window(WINDOW)
        box = page.color_box(MAGENTA)
        if box is None:
            self.fail("the plot has no border")
        x = (box.left + box.right) / 2
        y = page.height - (box.bottom + box.top) / 2
        for frame, expected in (
            ("AGI_WORLD", (100, 31.6)),
            ("NDC", (x / page.width, 1 - y / page.height)),
        ):
            with self.subTest(frame=frame):
                text = with_user(
                    session,
                    functools.partial(
                        session.kappa,
                        "cursor",
                        "maxpos=1",
                        f"frame={frame}",
                        f"device={WINDOW}",
                    ),
                    functools.partial(session.click, WINDOW, x, y),
                )
                found = re.search(rf"^ *{NUMBER} +{NUMBER} *$", text, re.MULTILINE)
                if found is None:
                    self.fail(f"no position:\n{text}")
                for value, wanted in zip(found.groups(), expected):
                    self.assertAlmostEqual(float(value), wanted, delta=0.02 * wanted)

    def draw_left_half(self, session: Session, device: str) -> None:
        """Draw an image in the left half of the page, and select the right half."""
        select_half(session, device, "left")
        session.kappa(
            "display", "in=frame", "mode=scale", "low=0", "high=200", f"device={device}"
        )
        select_half(session, device, "right")

    @needs("gs")
    def test_panel(self) -> None:
        """A plot in the right half of a page leaves the left half as it is."""
        device = "apdf_l"
        for task in TASKS:
            with self.subTest(task=task.title()):
                session = self.session(task.title())
                self.draw_left_half(session, device)
                before = session.page("pgplot.pdf")
                picture = current_picture(session, device)
                draw(session, task, f"device={device}")
                after = session.page("pgplot.pdf")
                self.assertTrue(half(after, "left") == half(before, "left"))
                self.assertFalse(half(after, "right") == half(before, "right"))
                # The half is still the current picture.
                self.assertEqual(current_picture(session, device), picture)
                for side in ("left", "right"):
                    session.kappa("picsel", f"label={side}", f"device={device}")
                    self.assertIn(f"Label: {side}", current_picture(session, device))

    def test_old_devices(self) -> None:
        """The names of devices in old scripts still work."""
        for task in TASKS:
            with self.subTest(task=task.title()):
                session = self.session(task.title())
                draw(session, task, "device=plot.ps/cps")
                self.assertIn("plot.ps", session.files())
                draw(session, task, "device=/xserve")
                self.assertEqual(session.window_names(), ["xserve"])
                self.assertGreater(len(set(session.window("xserve").pixels)), 1)

    def test_constant(self) -> None:
        """Data with one value, or with none, give a plot or a clear message."""
        for task in TASKS:
            session = self.session(task.title())
            for name, expected in (("constant", task.constant), ("empty", task.empty)):
                with self.subTest(task=task.title(), data=name):
                    parameters = (
                        other_data(task, name),
                        *task.parameters,
                        f"device={name}.pdf/pdf",
                    )
                    if isinstance(expected, str):
                        text = pamela_error(
                            session, task.name, *parameters, lines=task.lines
                        )
                        self.assertEqual(error_lines(text), [expected])
                        # Only this task has drawn a plot before it ends.
                        self.assertEqual(
                            f"{name}.pdf" in session.files(), task is TRACK_IMAGE
                        )
                        continue
                    text = pamela(session, task.name, *parameters, lines=task.lines)
                    self.assertNotRegex(text, "PGPLOT|giza|NaN|Infinity")
                    if expected is not None:
                        self.assert_limits(
                            data_limits(session, f"{name}.pdf/pdf"), expected
                        )

    def test_no_device(self) -> None:
        """A file that cannot be made is an error, which changes no picture."""
        device = "apdf_l"
        for task in TASKS:
            session = self.session(task.title())
            self.draw_left_half(session, device)
            picture = current_picture(session, device)
            file = session.plots / "pgplot.pdf"
            for name in (NO_DIRECTORY, device):
                with self.subTest(task=task.title(), device=name):
                    # The file with the left half cannot be changed.
                    file.chmod(0o400)
                    try:
                        text = pamela_error(
                            session,
                            task.name,
                            task.data,
                            *task.parameters,
                            f"device={name}",
                            lines=task.lines,
                        )
                    finally:
                        file.chmod(0o600)
                    self.assertIn(NOT_OPENED, error_lines(text))
                    self.assertEqual(current_picture(session, device), picture)

    def test_device_without_a_file(self) -> None:
        """The device null has the picture of a plot, and makes no file."""
        for task in TASKS:
            with self.subTest(task=task.title()):
                session = self.session(task.title())
                # These tasks write no results.
                if task in (PICSTAT, PPLOT, NOISE):
                    session.plots.chmod(0o500)
                draw(session, task, "device=/null")
                files = session.files()
                session.plots.chmod(0o700)
                limits = data_limits(session, "null")
                draw(session, task, "device=pdf_l")
                self.assertEqual(session.files() - files, {"pgplot.pdf"})
                self.assert_limits(limits, data_limits(session, "pdf_l"))

    def test_unknown_device(self) -> None:
        """A name that is not one of a device is an error."""
        for task in TASKS:
            with self.subTest(task=task.title()):
                session = self.session(task.title())
                text = pamela_error(
                    session,
                    task.name,
                    task.data,
                    *task.parameters,
                    "device=plotter",
                    lines=task.lines,
                )
                self.assertIn("Unknown graphics device 'plotter' specified.", text)

    def test_abort(self) -> None:
        """Two exclamation marks as the answer for the device end the task."""
        # PPLOT uses its default without a question.
        for task in (task for task in TASKS if task is not PPLOT):
            with self.subTest(task=task.title()):
                session = self.session(task.title())
                del session.environment["ADAM_NOPROMPT"]
                text = pamela_error(
                    session,
                    task.name,
                    task.data,
                    *task.parameters,
                    lines=("!!", *task.lines),
                )
                self.assertEqual(len(re.findall("^DEVICE - ", text, re.MULTILINE)), 1)
                self.assertRegex(error_lines(text)[0], "[Aa]bort.*DEVICE")
                self.assertNotIn("pgplot.ps", session.files())

    def test_unknown_name_is_forgotten(self) -> None:
        """A name that is not one of a device is not suggested the next time."""
        session = self.session()
        del session.environment["ADAM_NOPROMPT"]
        for lines in (("plotter", "!"), ("!",)):
            text = pamela_error(
                session, "polfit", POLFIT.data, *POLFIT.parameters, lines=lines
            )
            prompts = re.findall(r"^DEVICE - .*", text, re.MULTILINE)
            self.assertEqual(len(prompts), len(lines), text)
            for prompt in prompts:
                self.assertNotIn("/@plotter/", prompt)

    def test_long_device_name(self) -> None:
        """A device can have the longest name that GDSET takes."""
        for task in TASKS:
            with self.subTest(task=task.title()):
                session = self.session(task.title())
                ending = "/plot.pdf/pdf"
                directory = "directory/" * 11
                directory += "d" * (132 - len(directory) - len(ending))
                (session.plots / directory).mkdir(parents=True)
                session.kappa("gdset", directory + ending)
                draw(session, task)
                self.assertTrue((session.plots / directory / "plot.pdf").exists())

    @needs("gs")
    def test_exchanged_limits(self) -> None:
        """An axis can have its larger value at the bottom or on the left."""
        found = []
        for name, limits in (("upright", "[0,300]"), ("exchanged", "[300,0]")):
            session = self.session(name)
            draw(
                session,
                POLFIT,
                "auto=no",
                f"limits={limits}",
                BORDER,
                "device=pdf_l",
            )
            # GDSTATE shows the smaller value of an axis first.
            self.assert_limits(data_limits(session, "pdf_l"), Limits(0, 101, 0, 300))
            page = session.page("pgplot.pdf")
            border = page.color_box(MAGENTA)
            curve = page.color_box(GREEN)
            if border is None or curve is None:
                self.fail("the plot has no border or no fit")
            found.append((curve.bottom - border.bottom, border.top - curve.top))
        # The fit goes from 101 to 200, so that the two plots are mirror images.
        (below, above), (below_exchanged, above_exchanged) = found
        self.assertAlmostEqual(below, above_exchanged, delta=2)
        self.assertAlmostEqual(above, below_exchanged, delta=2)

    def test_gdset(self) -> None:
        """The tasks draw on the device that GDSET has chosen, and ask for none."""
        for task in TASKS:
            with self.subTest(task=task.title()):
                session = self.session(task.title())
                session.kappa("gdset", "pdf_l")
                draw(session, task)
                self.assertIn("pgplot.pdf", session.files())
        with self.subTest(task="regpic"):
            session = self.session("regpic")
            session.kappa("gdset", "pdf_l")
            choose_regions(session, STRAIGHT, "others", "grey=no")
            self.assertIn("pgplot.pdf", session.files())

    def test_no_plot(self) -> None:
        """A task that shall not plot needs no device."""
        for task in TASKS:
            if "plot=yes" not in task.parameters:
                continue
            with self.subTest(task=task.title()):
                session = self.session(task.title())
                parameters = (item for item in task.parameters if item != "plot=yes")
                pamela(session, task.name, task.data, *parameters, "plot=no")

    def test_null_device(self) -> None:
        """The null value for the device is an error with a message of its own."""
        for task in TASKS:
            with self.subTest(task=task.title()):
                session = self.session(task.title())
                text = pamela_error(
                    session,
                    task.name,
                    task.data,
                    *task.parameters,
                    "device=!",
                    lines=task.lines,
                )
                (line,) = error_lines(text)
                self.assertRegex(line, "DEVICE is null")

    @needs("gs")
    def test_boxes_of_noise(self) -> None:
        """The boxes of NOISE start in row 2 if there is space, as row 1 has none below."""
        session = self.session()
        # Row 181 is then the last one of the six boxes.  It is bright, so that the
        # highest box has a larger mean than the others.
        session.kappa(
            "chpix",
            "in=constant",
            "out=bright",
            "section=',181:200'",
            "newval=3000",
        )
        (session.plots / "bright.txt").write_text("bright\n")
        pamela(
            session,
            "noise",
            "files=bright.txt",
            "xstart=1",
            "xend=100",
            *ROWS,
            "nxbox=100",
            "nybox=30",
            BORDER,
            "device=pdf_l",
            lines=("",),
        )
        page = session.page("pgplot.pdf")
        points = drawn_values(page, Limits(-1, 5, 0, 3), BLACK)
        # The mean of the eight pixels around those of row 180 and of row 181.
        total = 28 * 10 + (5 * 10 + 3 * 3000) / 8 + (3 * 10 + 5 * 3000) / 8
        self.assertAlmostEqual(points.right, math.log10(total / 30), delta=0.05)

    def test_noise_ends_at_error(self) -> None:
        """NOISE reports its first error and no others that follow from it."""
        session = self.session()
        (session.plots / "frames.txt").write_text("ramp\nmissing\nconstant\n")
        (session.plots / "row.txt").write_text("constant_row\n")
        for data, device, expected in (
            (NOISE.data, NO_DIRECTORY, NOT_OPENED),
            ("files=frames.txt", "plot.pdf/pdf", "File 'missing.sdf' does not seem"),
            ("files=row.txt", "plot.pdf/pdf", "Images must be 2D"),
        ):
            with self.subTest(data=data, device=device):
                text = pamela_error(
                    session,
                    "noise",
                    data,
                    *NOISE.parameters,
                    f"device={device}",
                    lines=NOISE.lines,
                )
                errors = "\n".join(error_lines(text))
                self.assertIn(expected, errors)
                self.assertLessEqual(errors.count("Images must be 2D"), 1)
                self.assertNotIn("Requested region outside range of file", errors)

    def test_order_of_corners(self) -> None:
        """REGPIC takes the two corners of a region in any order."""
        session = self.session()
        # A column of a corner has a meaning only with the row of the same corner.
        make_tilted(session)
        track_star(session, TILTED)
        contents = []
        for lines in (
            ("22,20,42,180", "Q", "34,20,66,180"),
            ("42,180,22,20", "Q", "66,180,34,20"),
        ):
            choose_regions(
                session,
                TILTED,
                "corners",
                "grey=yes",
                "device=corners.ps/cps",
                lines=lines,
            )
            trace = str(session.starlink / "bin" / "hdstrace")
            contents.append(session.run(trace, "corners", "nlines=all").decode())
        self.assertEqual(*contents)

    def test_end_of_track(self) -> None:
        """TRACK goes on in the direction of the end after its last block."""
        session = self.session()
        session.kappa(
            "maths",
            "exp='200*exp(-((XA-39.5-20*(XB/200)**2)/3)**2)+10+3*sin(97*XA*XB)'",
            f"out={CURVED.frame}",
            "type=_REAL",
            *BOUNDS,
        )
        text = track_star(session, CURVED)
        found = dict(re.findall(rf"Y = {NUMBER}, X = +{NUMBER}", text))
        for row, column in (("1", 40), ("100.5", 45), ("200", 59.9)):
            self.assertAlmostEqual(float(found[row]), column, delta=0.1)

    def test_track_with_many_splines(self) -> None:
        """A track goes on after its last block however its knots are rounded."""
        session = self.session()
        star = Star("long", "long_track", "long_regions", "long_sky", "long_fractions")
        rows = 2121
        bounds = ("lbound=[1,1]", f"ubound=[100,{rows}]")
        session.kappa(
            "maths",
            f"exp='200*exp(-((XA-39.5-20*(XB/{rows})**2)/3)**2)+10+3*sin(97*XA*XB)'",
            f"out={star.frame}",
            "type=_REAL",
            *bounds,
        )
        session.kappa("creframe", "out=long_flat", "mode=FL", "mean=1", *bounds)
        # The sum of 31 parts of the range of these blocks is less than the range.
        size = ("flat=long_flat", f"yend={rows}")
        text = pamela(
            session,
            "track",
            *track_parameters(star),
            *size,
            "nspline=31",
            "nblock=4",
        )
        found = dict(re.findall(rf"Y = {NUMBER}, X = +{NUMBER}", text))
        self.assertAlmostEqual(float(found[str(rows)]), 60, delta=0.1)
        choose_regions(
            session, star, star.region, *size, "grey=no", "device=regions.ps/cps"
        )
        self.assertEqual(region_limits(session, star.region), (42, 58))

    def test_order_of_splines(self) -> None:
        """The other tasks use a track whose splines are not cubic."""
        session = self.session()
        make_tilted(session)
        for order in (2, 3, 6, 20):
            with self.subTest(order=order):
                star = TILTED._replace(track=f"track{order}")
                text = pamela(
                    session, "track", *track_parameters(star), f"order={order}"
                )
                found = dict(re.findall(rf"Y = {NUMBER}, X = +{NUMBER}", text))
                for row, column in (("1", 40), ("100.5", 50), ("200", 60)):
                    self.assertAlmostEqual(float(found[row]), column, delta=0.1)
                name = f"regions{order}"
                # The corners are in the first and the last row.
                choose_regions(
                    session,
                    star,
                    name,
                    "grey=yes",
                    "device=corners.ps/cps",
                    lines=("22,1,28,1", "Q", "32,1,68,200"),
                )
                left, right = region_limits(session, name)
                self.assertAlmostEqual(left, 42, delta=0.1)
                self.assertAlmostEqual(right, 58, delta=0.1)

    def test_tracks_in_one_process(self) -> None:
        """Each task uses its own track, also after a task that has failed."""
        session = self.session()
        make_tilted(session)
        reduce_star(session, TILTED)
        skies = (
            (STRAIGHT, "first", STRAIGHT.sky),
            (TILTED, "second", TILTED.sky),
            (STRAIGHT, "none", None),
            (TILTED, "third", TILTED.sky),
        )
        text = session.icl(
            *(
                " ".join(
                    (
                        "skyfit",
                        *sky_parameters(star, name),
                        # SKYFIT asks for the first column after the track.
                        *(("xstart=!",) if original is None else ()),
                    )
                )
                for star, name, original in skies
            ),
            monolith="pamela/pamela_mon",
        )
        self.assertEqual(text.count("Mean fits/row"), 3, text)
        for _, name, original in skies:
            if original is not None:
                session.kappa(
                    "maths",
                    "exp='abs(IA-IB)'",
                    f"ia={name}",
                    f"ib={original}",
                    "out=difference",
                )
                self.assertEqual(mean(session, "difference"), 0, name)

    def test_corners_along_track(self) -> None:
        """The corners are ordered by their distance from the tilted spectrum."""
        session = self.session()
        make_tilted(session)
        track_star(session, TILTED)
        # The spectrum is at column 41 in row 10, and at column 59 in row 190.  So the
        # corner with the larger column is the left one.
        choose_regions(
            session,
            TILTED,
            "corners",
            "grey=yes",
            "device=corners.ps/cps",
            lines=("31,190,29,10", "Q", "51,190,49,10"),
        )
        left, right = region_limits(session, "corners")
        self.assertAlmostEqual(left, 42, delta=0.1)
        self.assertAlmostEqual(right, 58, delta=0.1)
        self.assertEqual(sky_columns(session, "corners"), (22, 17))

    def test_region_beyond_frame(self) -> None:
        """The columns of a region that are in the frame count for the sky."""
        session = self.session()
        make_tilted(session)
        track_star(session, TILTED)
        # The spectrum is nine columns farther to the left in row 10 than in the
        # middle, and as many farther to the right in row 190.  The frame that is
        # used has the columns 20 to 80.
        choose_regions(
            session,
            TILTED,
            "corners",
            "grey=yes",
            "device=corners.ps/cps",
            lines=("22,190,38,190", "62,10,78,10", "Q", "51,190,67,190"),
        )
        self.assertEqual(sky_columns(session, "corners"), (20, 10 + 10))
        text = choose_regions(
            session,
            TILTED,
            "beyond",
            "grey=yes",
            "device=corners.ps/cps",
            lines=("73,10,79,10", "31,190,47,190", "Q", "51,190,67,190"),
        )
        self.assertEqual(text.count(NOT_IN_FRAME), 1, text)
        self.assertEqual(sky_columns(session, "beyond"), (22, 17))

    @needs("gs")
    def test_object_beyond_middle_row(self) -> None:
        """REGPIC draws the object where it is, also if only some rows have it."""
        session = self.session()
        make_tilted(session)
        track_star(session, TILTED)
        # The spectrum is nine columns farther to the left in row 10 than in the
        # middle.  So the first object is beyond the frame in the middle, and the
        # second one is so with one of its ends.
        for columns in ((72, 79), (62, 79)):
            with self.subTest(columns=columns):
                choose_regions(
                    session,
                    TILTED,
                    "beyond",
                    "grey=yes",
                    BORDER.replace(",", ",colour(ticks)=magenta,", 1),
                    "device=pdf_l",
                    lines=("22,20,38,20", "Q", f"{columns[0]},10,{columns[1]},10"),
                )
                page = session.page("pgplot.pdf")
                drawn = drawn_columns(page, REGPIC_IMAGE.limits, GREEN, 10)
                self.assertEqual(len(drawn), 2, drawn)
                for found, column in zip(drawn, columns):
                    self.assertAlmostEqual(found, column, delta=0.5)
                # Nothing is drawn beside the frame.
                green, border = (page.color_box(color) for color in (GREEN, MAGENTA))
                if green is None or border is None:
                    self.fail("the plot has no border")
                self.assertLess(green.right, border.right)

    def assert_fractions(
        self,
        session: Session,
        name: str,
        columns: tuple[int, int],
        rows: tuple[int, int],
        path: tuple[float, float],
        delta: float = 0.015,
    ) -> None:
        """Compare what PROFIT finds in some rows with the light between two columns.

        The path of the star is its column in row 0 and the columns per row.  The
        middle of the first pixel is at 1.
        """
        found = pixel_values(session, name, columns, rows)
        for row in range(rows[0], rows[1] + 1):
            center = path[0] + path[1] * row
            # The object is what is within eight columns of the star.
            first = max(columns[0], round(center - 8))
            last = min(columns[1], round(center + 8))
            light = {
                i: math.exp(-(((i - center) / 3) ** 2)) for i in range(first, last + 1)
            }
            for column, part in light.items():
                self.assertAlmostEqual(
                    found[column, row],
                    part / sum(light.values()),
                    delta=delta,
                    msg=f"{name}: column {column}, row {row}",
                )

    def tilted_session(self) -> Session:
        """Return a session with what PROFIT needs for the tilted spectrum."""
        session = self.session()
        make_tilted(session)
        reduce_star(session, TILTED)
        return session

    def test_object_leaves_frame(self) -> None:
        """PROFIT uses the part of the object that is in the frame."""
        session = self.tilted_session()
        # The star is in the last of these columns in row 100, and leaves them.
        text = pamela(
            session,
            "profit",
            f"image='{TILTED.frame}(1:50,)'",
            "fract=leaving",
            *TILTED.parameters(),
            *PROFILE,
            "plot=yes",
            "device=pdf_l",
            lines=("",) * 40,
        )
        self.assertLess(chi_squared(text), 1)
        # At least half of the light is in the frame in these rows.
        self.assert_fractions(session, "leaving", (1, 50), (1, 105), TILTED_PATH)
        # The whole object is in other columns.
        self.assertEqual(mean(session, "'leaving(,195:200)'"), 0)

    def test_object_at_edge(self) -> None:
        """PROFIT fits an object that is never completely in the frame."""
        session = self.session()
        # Column 60 is beside the object.
        session.kappa(
            "chpix",
            f"in={STRAIGHT.frame}",
            "out=bright",
            "section='60,1:200'",
            "newval=1000",
        )
        text = pamela(
            session,
            "profit",
            "image='bright(47:,)'",
            "fract=edge",
            *STRAIGHT.parameters(),
            *PROFILE,
            "plot=no",
        )
        self.assertLess(chi_squared(text), 1)
        self.assert_fractions(session, "edge", (47, 100), (1, 200), (50, 0))

    def test_rows_without_flux(self) -> None:
        """The fractions of PROFIT are 0 where its fit finds no light in the frame."""
        session = self.tilted_session()
        pamela(
            session,
            "profit",
            f"image='{TILTED.frame}(1:50,)'",
            "fract=leaving",
            *TILTED.parameters(),
            *PROFILE,
            "sizex=0.5",
            "plot=no",
        )
        # The last part of the object leaves the frame in these rows.
        found = pixel_values(session, "leaving", (50, 50), (170, 200))
        for pixel, fraction in found.items():
            self.assertGreaterEqual(fraction, 0, msg=pixel)
        for row in range(181, 201):
            self.assertEqual(found[50, row], 0, msg=row)
        for zap in ("yes", "no"):
            with self.subTest(zaprats=zap):
                pamela(
                    session,
                    "optext",
                    f"image='{TILTED.frame}(1:50,)'",
                    "fract=leaving",
                    *TILTED.parameters(),
                    *EXTRACTION,
                    f"zaprats={zap}",
                    "plot=no",
                )
                spectrum = values(session, "extracted")
                self.assertGreater(min(spectrum[:105]), 0)
                self.assertTrue(all(map(math.isnan, spectrum[180:])), spectrum[180:])

    def test_few_blocks_at_edge(self) -> None:
        """PROFIT fits an object of which a part is in the frame in few blocks."""
        session = self.tilted_session()
        gentle = Star("gentle", "drift", "drift_regions", "drift_sky", "")
        session.kappa(
            "maths",
            "exp='200*exp(-((XA-48.5-0.01*XB)/3)**2)+10+3*sin(97*XA*XB)'",
            f"out={gentle.frame}",
            "type=_REAL",
            *BOUNDS,
        )
        track_star(session, gentle)
        choose_regions(
            session, gentle, gentle.region, "grey=no", "device=regions.ps/cps"
        )
        pamela(session, "skyfit", *sky_parameters(gentle, gentle.sky))
        gentle_path = (48.995, 0.01)
        for star, last, rows, block, checked, path in (
            (TILTED, 50, (14, 200), 4, (14, 105), TILTED_PATH),
            (gentle, 56, (1, 200), 20, (1, 200), gentle_path),
            (gentle, 57, (1, 200), 10, (1, 200), gentle_path),
            (gentle, 57, (1, 200), 20, (1, 200), gentle_path),
        ):
            with self.subTest(frame=star.frame, last=last, block=block):
                text = pamela(
                    session,
                    "profit",
                    f"image='{star.frame}(1:{last},{rows[0]}:{rows[1]})'",
                    "fract=few",
                    *star.parameters(),
                    *PROFILE,
                    "sizex=0.5",
                    f"nblock={block}",
                    "plot=no",
                )
                self.assertLess(chi_squared(text), 1)
                self.assert_fractions(session, "few", (1, last), checked, path)

    def test_bad_rows_at_edge(self) -> None:
        """PROFIT fits what is left of an object that is complete in bad rows only."""
        session = self.tilted_session()
        for last, bad, size, block in (
            (50, 60, 0.5, 1),
            (50, 60, 1, 1),
            (48, 12, 0.5, 1),
            (48, 12, 1, 1),
            (48, 12, 0.5, 4),
            (48, 12, 1, 5),
        ):
            with self.subTest(last=last, bad=bad, size=size, block=block):
                session.kappa(
                    "chpix",
                    f"in={TILTED.frame}",
                    "out=holed",
                    f"section='1:100,1:{bad}'",
                    "newval=bad",
                )
                text = pamela(
                    session,
                    "profit",
                    f"image='holed(1:{last},)'",
                    "fract=rest",
                    *TILTED.parameters(),
                    *PROFILE,
                    f"sizex={size}",
                    f"nblock={block}",
                    "plot=no",
                )
                self.assertLess(chi_squared(text), 1)
                self.assert_fractions(
                    session, "rest", (1, last), (bad + 1, 85), TILTED_PATH
                )

    def test_large_blocks_at_edge(self) -> None:
        """PROFIT fits an object of which a part is hardly in the frame in its blocks."""
        session = self.tilted_session()
        # The first row is that of the first complete block.
        for last, bad, first, size, order in (
            (53, 0, 35, 0.5, 2),
            (48, 12, 17, 0.5, 3),
            (50, 12, 17, 0.5, 3),
            (50, 60, 65, 1, 3),
        ):
            with self.subTest(last=last, bad=bad):
                frame = TILTED.frame
                if bad:
                    frame = "holed"
                    session.kappa(
                        "chpix",
                        f"in={TILTED.frame}",
                        f"out={frame}",
                        f"section='1:100,1:{bad}'",
                        "newval=bad",
                    )
                rows = (1 if bad else first, 200)
                pamela(
                    session,
                    "profit",
                    f"image='{frame}(1:{last},{rows[0]}:{rows[1]})'",
                    "fract=rest",
                    *TILTED.parameters(),
                    *PROFILE,
                    f"sizex={size}",
                    f"npoly={order}",
                    "nblock=8",
                    "plot=no",
                )
                # The star moves by 0.8 columns in a block, so that the fractions
                # are less exact than with small blocks.
                self.assert_fractions(
                    session, "rest", (1, last), (first, 85), TILTED_PATH, 0.06
                )

    def bright_session(self, tilt: float) -> tuple[Session, Star]:
        """Return a session with a bright star, and what is known of the star.

        It moves by a part of a column to the left in each row.
        """
        session = self.session()
        # All of the sky is as bright as this frame.
        star = Star("bright", "way", "way_regions", "constant", "")
        session.kappa(
            "maths",
            f"exp='5000*exp(-((XA-50+{tilt}*(XB-100))/3)**2)+10+3*sin(97*XA*XB)'",
            f"out={star.frame}",
            "type=_REAL",
            *BOUNDS,
        )
        track_star(session, star)
        choose_regions(session, star, star.region, "grey=no", "device=regions.ps/cps")
        return session, star

    def test_longer_last_block(self) -> None:
        """The fractions of PROFIT are right if its last block has more rows."""
        session, star = self.bright_session(0.02)
        # The last block has 15 rows, and the others have 12.  The edge of the
        # frame cuts the object only in the first case.
        for first in (44, 1):
            with self.subTest(first=first):
                pamela(
                    session,
                    "profit",
                    f"image='{star.frame}({first}:100,1:195)'",
                    "fract=long",
                    *star.parameters(),
                    *PROFILE,
                    "sizex=0.5",
                    "thresh=3",
                    "nslow=10",
                    "nblock=12",
                    "plot=no",
                )
                self.assert_fractions(
                    session, "long", (first, 100), (1, 195), (52.51, -0.02)
                )

    def test_longer_last_block_of_extopt(self) -> None:
        """The spectrum of EXTOPT is right if its last block has more rows."""
        session, star = self.bright_session(0.01)
        pamela(session, "skyfit", *sky_parameters(star, "star_sky"))
        # The last block has 79 rows, and the others have 40.
        pamela(
            session,
            "extopt",
            f"image='{star.frame}(,1:199)'",
            f"region={star.region}",
            "sky=star_sky",
            *EXTOPT_CUTS.parameters[2:],
            "nblock=40",
            "plot=no",
        )
        flux = 5000 * 3 * math.sqrt(math.pi)
        for row, value in enumerate(values(session, "extracted"), start=1):
            self.assertAlmostEqual(value / flux, 1, delta=0.01, msg=row)

    def test_more_coefficients_than_pixels(self) -> None:
        """PROFIT ends with an error if its fit has no chi-squared."""
        session = self.tilted_session()
        # Three rows are good.
        for rows, name, result in (
            ("1:100", "tilted", "part"),
            ("104:200", "part", "few"),
        ):
            session.kappa(
                "chpix",
                f"in={name}",
                f"out={result}",
                f"section='1:100,{rows}'",
                "newval=bad",
            )
        for name, star, order, block in (
            (STRAIGHT.frame, STRAIGHT, 5, 20),
            ("few", TILTED, 4, 1),
        ):
            with self.subTest(data=name):
                text = pamela_error(
                    session,
                    "profit",
                    f"image={name}",
                    "fract=many",
                    *star.parameters(),
                    *PROFILE,
                    "sizex=0.5",
                    f"npoly={order}",
                    f"nblock={block}",
                    "plot=no",
                )
                self.assertIn("no valid Chi-squared", join_lines(text))

    def test_corner_outside(self) -> None:
        """REGPIC asks again for a corner that is not in the frame."""
        session = self.session()
        choose_regions(
            session,
            STRAIGHT,
            "corners",
            "grey=yes",
            "device=corners.ps/cps",
            lines=(
                "22,20,38,201",
                "22,0,38,180",
                "22,20,81,180",
                "22,20,38,180",
                "Q",
                "42,20,58,201",
                "44,20,56,180",
            ),
        )
        for limit, expected in zip(region_limits(session, "corners"), (44, 56)):
            self.assertAlmostEqual(limit, expected, delta=0.1)
        self.assertEqual(sky_columns(session, "corners"), (22, 17))

    def make_dark(self) -> Session:
        """Return a session with a dark, and with a frame to which it is added."""
        session = self.session()
        session.kappa("creframe", "out=dark", "mode=FL", "mean=100", *BOUNDS)
        session.kappa("add", "in1=frame", "in2=dark", "out=exposed")
        return session

    @needs("gs")
    def test_dark_in_plot(self) -> None:
        """The points that PROFIT plots are where the fit is, also with a dark."""
        session = self.make_dark()
        pamela(
            session,
            "profit",
            "image=exposed",
            *PROFIT.parameters,
            "dload=yes",
            "dark=dark",
            BORDER,
            "device=pdf_l",
            # Column 50 of the columns 42 to 58.
            lines=(*"s" * 8, "", "a"),
        )
        page = session.page("pgplot.pdf")
        limits = data_limits(session, "pdf_l")
        points, fit = (drawn_values(page, limits, color) for color in (BLACK, RED))
        self.assertAlmostEqual(points.bottom, fit.bottom, delta=0.01)
        self.assertAlmostEqual(points.top, fit.top, delta=0.01)

    def test_bad_dark(self) -> None:
        """PROFIT leaves out a row with a bad pixel in the dark, like one in the data."""
        session = self.make_dark()
        # The fit uses two columns beside the 42 to 58 of the star.
        for column in (40, 60):
            with self.subTest(column=column):
                session.kappa(
                    "chpix",
                    "in=dark",
                    f"out=dark{column}",
                    f"section='{column},100'",
                    "newval=bad",
                )
                text = pamela(
                    session,
                    "profit",
                    "image=exposed",
                    f"fract=profile{column}",
                    *STRAIGHT.parameters(),
                    *PROFILE,
                    "dload=yes",
                    f"dark=dark{column}",
                    "plot=no",
                )
                self.assertIn("There were 0 negative and 1 bad blocks", text)

    @needs("gs")
    def test_bad_pixel_in_row(self) -> None:
        """OPTEXT marks a bad pixel of the row at zero, in its column."""
        session = self.session()
        session.kappa(
            "chpix", "in=struck", "out=holed", "section='54,60'", "newval=bad"
        )
        pamela(
            session,
            "optext",
            "image=holed",
            *OPTEXT.parameters,
            BORDER,
            "device=pdf_l",
            lines=OPTEXT.lines,
        )
        page = session.page("pgplot.pdf")
        border = page.color_box(MAGENTA)
        if border is None:
            self.fail("the plot has no border")
        x_scale = (border.right - border.left) / (OPTEXT.limits.right - 41)
        y_scale = (border.top - border.bottom) / (OPTEXT.limits.top + 99)
        marks = {
            (
                round(41 + (column - border.left) / x_scale),
                round((page.height - row - border.bottom) / y_scale - 99, -2),
            )
            for row, column in page.places(RED)
        }
        # The other mark is that of the cosmic ray.
        self.assertEqual(marks, {(50, 1000), (54, 0)})

    def test_spectrum_without_bad_pixel(self) -> None:
        """OPTEXT leaves a bad pixel out of the spectrum also with ZAPRATS=NO."""
        session = self.session()
        session.kappa("chpix", "in=frame", "out=holed", "section='50,60'", "newval=bad")
        pamela(
            session,
            "optext",
            "image=holed",
            f"fract={STRAIGHT.fractions}",
            *STRAIGHT.parameters(),
            "spect=extracted",
            *REDUCTION,
            "zaprats=no",
            "iave=1",
            "plot=no",
        )
        whole, row = (mean(session, f"'extracted({rows})'") for rows in ("61:90", "60"))
        self.assertAlmostEqual(row, whole, delta=0.05 * whole)

    def test_limits_of_row(self) -> None:
        """The limits of a plot of OPTEXT do not depend on other rows."""
        session = self.session()
        make_tilted(session)
        reduce_star(session, TILTED)
        # The spectrum leaves the column of the brighter cosmic rays in one of their
        # rows.  The last plot is that of the row of the other one.
        original = TILTED.frame
        for name, position, value in (
            ("bright", "36,43:50", 3000),
            ("both", "58,180", 1000),
        ):
            session.kappa(
                "chpix",
                f"in={original}",
                f"out={name}",
                f"section='{position}'",
                f"newval={value}",
            )
            original = name
        pamela(
            session,
            "optext",
            "image=both",
            f"fract={TILTED.fractions}",
            *TILTED.parameters(),
            *EXTRACTION,
            "device=pdf_l",
            lines=("y",) * 9,
        )
        self.assert_limits(data_limits(session, "pdf_l"), Limits(49, 67, -99, 1089))

    @needs("gs")
    def test_errors_along_y(self) -> None:
        """PPLOT draws the errors of a profile along Y at their height."""
        session = self.session()
        session.kappa("ndfcopy", "in=constant", "out=varied")
        session.kappa("setvar", "ndf=varied", "variance=100")
        # The mean of 100 pixels has an error of 1, in all rows.
        pamela(
            session,
            "pplot",
            "image=varied",
            "xstart=1",
            "xend=100",
            *ROWS,
            "dirn=y",
            "auto=no",
            "limits=[0,200,0,2]",
            BORDER,
            "device=pdf_l",
        )
        page = session.page("pgplot.pdf")
        errors, border = page.color_box(RED), page.color_box(MAGENTA)
        if errors is None or border is None:
            self.fail("the plot has no errors or no border")
        middle = (border.bottom + border.top) / 2
        self.assertAlmostEqual(errors.bottom, middle, delta=3)
        self.assertAlmostEqual(errors.top, middle, delta=3)
        self.assertGreater(
            errors.right - errors.left, 0.9 * (border.right - border.left)
        )

    @needs("gs")
    def test_clear(self) -> None:
        """The plot is added to what is there if CLEAR is false."""
        device = "apdf_l"
        for task in TASKS:
            with self.subTest(task=task.title()):
                session = self.session(task.title())
                session.kappa(
                    "display",
                    "in=ramp",
                    "mode=scale",
                    "low=0",
                    "high=99",
                    BORDER,
                    f"device={device}",
                )
                for clear, is_there in (("no", True), ("yes", False)):
                    before = session.page("pgplot.pdf")
                    draw(session, task, f"clear={clear}", f"device={device}")
                    after = session.page("pgplot.pdf")
                    self.assertNotEqual(after.pixels, before.pixels)
                    self.assertEqual(after.color_box(MAGENTA) is not None, is_there)

    @needs("gs")
    def test_linplot_over_plot(self) -> None:
        """LINPLOT adds a curve to a plot at the values of its axes."""
        device = "apdf_l"
        session = self.session()
        draw(session, POLFIT, BORDER, f"device={device}")
        before = session.page("pgplot.pdf").color_box(MAGENTA)
        session.kappa(
            "linplot",
            "ndf=spectrum",
            "clear=no",
            "style='colour(curves)=red'",
            f"device={device}",
        )
        page = session.page("pgplot.pdf")
        self.assertEqual(page.color_box(MAGENTA), before)
        curve = drawn_values(page, POLFIT.limits, RED)
        # KAPPA has the center of the first pixel at 0.5.
        for found, expected in zip(curve, (0.5, 99.5, 101, 200)):
            self.assertAlmostEqual(found, expected, delta=0.6)

    @needs("pdftotext")
    def test_style(self) -> None:
        """STYLE changes the labels and the title, also those of the next plot."""
        labels = ("Abscissa", "Ordinate", "Another title")
        names = ("label(1)", "label(2)", "title")
        style = ",".join(f"{name}={label}" for name, label in zip(names, labels))
        for task in TASKS:
            with self.subTest(task=task.title()):
                session = self.session(task.title())
                draw(session, task, f"style='{style}'", "device=pdf_l")
                self.assert_text(session, labels)
                draw(session, task, "device=pdf_l")
                self.assert_text(session, labels)

    def assert_places(
        self, found: list[tuple[float, float]], expected: list[tuple[int, int]]
    ) -> None:
        """Compare places in pixels of the frame, to half a pixel."""
        self.assertEqual(len(found), len(expected), found)
        for place, pixel in zip(found, expected):
            for value, wanted in zip(place, pixel):
                self.assertAlmostEqual(value, wanted, delta=0.5, msg=f"{place}")

    def test_regpic_cursor(self) -> None:
        """REGPIC gets the pixel that a user clicks at in its image."""
        regions = ((25, 40), (35, 160), (42, 60), (58, 140))
        clicks = (
            *((*regions[0], "sc"), (*regions[1], "sc"), (*regions[1], "q")),
            *((*regions[2], "sc"), (*regions[3], "sc")),
        )
        for name, is_half, size in WINDOWS:
            with self.subTest(name=name):
                session = self.session(name)
                mark_frame(session, "frame")
                open_window(session, is_half)
                text = with_user(
                    session,
                    functools.partial(
                        choose_regions,
                        session,
                        STRAIGHT._replace(frame="marked1"),
                        "others",
                        *("grey=yes", "method=c", "trace=no"),
                        *("auto=no", "limits=[0,1000]"),
                        *(MAGENTA_AXES, f"device={WINDOW}"),
                        lines=(),
                    ),
                    *clicks_on_image(session, clicks, size),
                )
                self.assert_places(shown_coordinates(text), list(regions))
                self.assertEqual(region_limits(session, "others"), (42, 58))
                self.assertEqual(sky_columns(session, "others"), (25, 11))

    def test_regpic_cursor_in_profile(self) -> None:
        """REGPIC gets the column that a user clicks at in its profile."""
        columns = (22, 38, 42, 58)
        for name, is_half, size in WINDOWS:
            with self.subTest(name=name):
                session = self.session(name)
                open_window(session, is_half)

                def click(column: int, session: Session = session) -> None:
                    page = session.window(WINDOW)
                    box = page.color_box(MAGENTA)
                    if box is None:
                        self.fail("the plot has no border")
                    width = (box.right - box.left) / 61
                    x = box.left + (column - 19.5) * width
                    session.click(WINDOW, x, page.height / 2)

                actions: list[Callable[[], None]] = []
                if size is not None:
                    actions.append(functools.partial(session.resize, WINDOW, *size))
                for column, keys in zip(columns, ("sc", "scq", "sc", "sc")):
                    actions.append(functools.partial(click, column))
                    actions += (
                        functools.partial(session.press, WINDOW, key) for key in keys
                    )
                text = with_user(
                    session,
                    functools.partial(
                        choose_regions,
                        session,
                        STRAIGHT,
                        "others",
                        *("grey=no", "method=c", "trace=no"),
                        *(BORDER, f"device={WINDOW}"),
                        lines=(),
                    ),
                    *actions,
                )
                found = [x for x, _ in shown_coordinates(text)]
                self.assertEqual(len(found), len(columns), text)
                for value, column in zip(found, columns):
                    self.assertAlmostEqual(value, column, delta=0.5)
                self.assertEqual(region_limits(session, "others"), (42, 58))
                self.assertEqual(sky_columns(session, "others"), (22, 17))

    def test_regpic_limits(self) -> None:
        """Two clicks from top to bottom give the limits of those in the other order."""
        session = self.session()
        make_tilted(session)
        track_star(session, TILTED)
        mark_frame(session, TILTED.frame)
        open_window(session)
        # The spectrum is at column 41 in row 10, and at column 59 in row 190.
        limits = []
        for sky, star in (
            (((31, 190), (29, 10)), ((51, 190), (49, 10))),
            (((29, 10), (31, 190)), ((49, 10), (51, 190))),
        ):
            clicks = (
                *((*sky[0], "c"), (*sky[1], "c"), (*sky[1], "q")),
                *((*star[0], "c"), (*star[1], "c")),
            )
            with_user(
                session,
                functools.partial(
                    choose_regions,
                    session,
                    TILTED._replace(frame="marked1"),
                    "corners",
                    *("grey=yes", "method=c", "auto=no", "limits=[0,1000]"),
                    *(MAGENTA_AXES, f"device={WINDOW}"),
                    lines=(),
                ),
                *clicks_on_image(session, clicks),
            )
            left, right = region_limits(session, "corners")
            self.assertAlmostEqual(left, 42, delta=0.5)
            self.assertAlmostEqual(right, 58, delta=0.5)
            limits.append((left, right, *sky_columns(session, "corners")))
        self.assertEqual(*limits)

    def test_track_cursor(self) -> None:
        """TRACK gets the pixel that a user clicks at in its image."""
        pixels = (*MARKS, (50, 100))
        clicks = tuple(
            (column, row, keys) for (column, row), keys in zip(pixels, ("s", "s", "sc"))
        )
        for name, is_half, size in WINDOWS:
            with self.subTest(name=name):
                session = self.session(name)
                mark_frame(session, "frame")
                open_window(session, is_half)
                text = with_user(
                    session,
                    functools.partial(
                        pamela,
                        session,
                        "track",
                        "image=marked1",
                        *(item for item in TRACKING if item != "pick=yes"),
                        *("pick=no", "plot=yes", "auto=no", "limits=[0,1000]"),
                        *(MAGENTA_AXES, f"device={WINDOW}"),
                        lines=("c", "n"),
                    ),
                    *clicks_on_image(session, clicks, size),
                )
                self.assert_places(shown_coordinates(text), list(pixels))
                self.assert_star_found(text)

    def assert_star_found(self, text: str) -> None:
        """Check that TRACK has found the star of make_input in all rows."""
        found = re.findall(rf"Y = {NUMBER}, X = +{NUMBER}", text)
        self.assertGreater(len(found), 2, text)
        for _, column in found:
            self.assertAlmostEqual(float(column), 50, delta=0.1)

    def test_point_without_cursor(self) -> None:
        """TRACK asks for the pixel at the terminal if there is no cursor."""
        parameters = tuple(item for item in TRACKING if item != "pick=yes")
        for name, plot, files in (
            ("file", ("plot=yes", "auto=yes", "device=pdf_l"), {"pgplot.pdf"}),
            ("nothing", ("plot=no",), set()),
        ):
            with self.subTest(name=name):
                session = self.session(name)
                before = session.files()
                text = pamela(
                    session,
                    "track",
                    "image=frame",
                    *parameters,
                    "pick=no",
                    *plot,
                    lines=("50,100", "n"),
                )
                self.assert_star_found(text)
                self.assertEqual(session.files() - before - {"other.sdf"}, files)

    def test_closed_window(self) -> None:
        """REGPIC asks at the terminal after a user has closed its window."""
        for task in SELECTIONS:
            with self.subTest(task=task.title()):
                session = self.session(task.title())
                open_window(session)
                text = with_user(
                    session,
                    functools.partial(
                        pamela,
                        session,
                        "regpic",
                        task.data,
                        *(item for item in task.parameters if item != "method=t"),
                        *("method=c", f"device={WINDOW}"),
                        lines=task.lines,
                    ),
                    functools.partial(session.close, WINDOW),
                )
                self.assertEqual(text.count("There is no cursor"), 1, text)
                left, right = region_limits(session, "others")
                self.assertAlmostEqual(left, 42, delta=0.1)
                self.assertAlmostEqual(right, 58, delta=0.1)

    def pages(self, session: Session) -> list[str]:
        """Return the text on each page of the PDF file."""
        text = session.run("pdftotext", "pgplot.pdf", "-").decode()
        *pages, rest = (" ".join(page.split()) for page in text.split("\f"))
        self.assertEqual(rest, "")
        return pages

    @needs("gs")
    def test_image_without_range(self) -> None:
        """A user is told why an image is blank if its two limits are the same."""
        for task in (REGPIC_IMAGE, TRACK_IMAGE):
            for limits, is_blank in (("[0,250]", False), ("[10,10]", True)):
                with self.subTest(task=task.title(), limits=limits):
                    session = self.session(f"{task.title()}-{is_blank}")
                    parameters = (
                        item for item in task.parameters if "limits=" not in item
                    )
                    text = pamela(
                        session,
                        task.name,
                        task.data,
                        *parameters,
                        f"limits={limits}",
                        "device=pdf_l",
                        lines=task.lines,
                    )
                    self.assertEqual("The image is blank" in text, is_blank, text)
                    self.assertNotIn("giza", text)
                    page = session.page("pgplot.pdf")
                    self.assertEqual(not gray_levels(page), is_blank)

    def test_regpic_bad_columns(self) -> None:
        """REGPIC draws the good parts of a profile, wherever the bad ones are."""
        session = self.session()
        for name, columns in (("first", "20"), ("last", "80"), ("two", "79:80")):
            session.kappa(
                "chpix",
                "in=frame",
                f"out={name}",
                f"section='{columns},1:200'",
                "newval=bad",
            )
        whole = REGPIC_PROFILE.limits
        for name in ("frame", "first", "last", "two", "empty"):
            for scale in ("auto=no", "auto=yes"):
                with self.subTest(data=name, scale=scale):
                    parameters = [
                        item
                        for item in REGPIC_PROFILE.parameters
                        if not item.startswith(("auto=", "limits="))
                    ]
                    device = f"{name}-{scale[5:]}.svg/svg"
                    pamela(
                        session,
                        "regpic",
                        f"image={name}",
                        *parameters,
                        scale,
                        *(("limits=[0,250]",) if scale == "auto=no" else ()),
                        f"device={device}",
                        lines=REGPIC_PROFILE.lines,
                    )
                    limits = data_limits(session, device)
                    if scale == "auto=no":
                        self.assert_limits(limits, whole)
                    elif name == "empty":
                        self.assert_limits(limits, whole._replace(bottom=-0.5, top=0.5))
                    else:
                        # The scale comes from the sky, which has 10 counts.
                        self.assertLess(limits.bottom, 10)
                        self.assertGreater(limits.top, 10)
                        self.assertLess(limits.top, 210)

    @needs("gs")
    def test_automatic_range(self) -> None:
        """A bad pixel does not count for the automatic range of an image."""
        for task in (REGPIC_IMAGE, TRACK_IMAGE):
            parameters = [
                "auto=yes" if item == "auto=no" else item
                for item in task.parameters
                if not item.startswith("limits=")
            ]
            pages = []
            for name in ("frame", "hole", "empty"):
                with self.subTest(task=task.title(), data=name):
                    session = self.session(f"{task.title()}-{name}")
                    session.kappa(
                        "chpix",
                        "in=frame",
                        "out=hole",
                        "section='21,3'",
                        "newval=bad",
                    )
                    result = execute(
                        session,
                        task.name,
                        f"image={name}",
                        *parameters,
                        "device=pdf_l",
                        lines=task.lines,
                    )
                    text = messages(result)
                    # TRACK finds no spectrum in an empty frame.
                    is_error = task is TRACK_IMAGE and name == "empty"
                    self.assertEqual(result.returncode, int(is_error), text)
                    pages.append(gray_levels(session.page("pgplot.pdf")))
                    self.assertEqual(
                        "lower and upper limit are both 0." in text, name == "empty"
                    )
            whole, hole, empty = pages
            self.assertGreater(len(whole), 20)
            self.assertGreater(len(hole), len(whole) // 2)
            self.assertFalse(empty)

    @needs("pdftotext", "gs")
    def test_image_and_fit(self) -> None:
        """TRACK draws the fit over its image, and the residuals in another plot."""
        session = self.session("line")
        draw(session, TRACK_IMAGE, BORDER, "device=pdf_l")
        self.assertEqual(len(self.pages(session)), 1)
        line = drawn_values(session.page("pgplot.pdf"), TRACK_IMAGE.limits, RED)
        # The star is at column 50.
        self.assertAlmostEqual(line.left, 50, delta=0.5)
        self.assertAlmostEqual(line.right, 50, delta=0.5)
        self.assertAlmostEqual(line.bottom, 0.5, delta=2)
        self.assertAlmostEqual(line.top, 200.5, delta=2)

        both = TRACK_IMAGE._replace(lines=("y", "y"))
        session = self.session("pages")
        draw(session, both, "device=pdf_l")
        pages = self.pages(session)
        self.assertEqual(len(pages), 2, pages)
        for page, plot in zip(pages, TRACKS):
            for label in plot.labels:
                self.assertIn(label, page)

        for device in (WINDOW, "apdf_l"):
            with self.subTest(device=device):
                shown = []
                for name, task in (("both", both), ("last", TRACK_FIT)):
                    session = self.session(f"{name}-{device}")
                    self.draw_left_half(session, device)
                    draw(session, task, f"device={device}")
                    if device != WINDOW:
                        self.assertEqual(len(self.pages(session)), 1)
                    shown.append(self.shown(session, device))
                self.assertTrue(shown[0] == shown[1], "the image is still there")

    @needs("pdftotext", "gs")
    def test_extopt_pages(self) -> None:
        """Each plot of EXTOPT has its own page, or replaces the last one."""
        lines = ("y", "y", "", "", "E", "y", "y")
        fits = [f"Fit of column {column}" for column in (42, 43, 44)]
        titles = ["Profiles", *fits, "ROW 60"]
        session = self.session("pages")
        draw(session, EXTOPT_CUTS._replace(lines=lines), "device=pdf_l")
        pages = self.pages(session)
        self.assertEqual(len(pages), len(titles), pages)
        for page, title in zip(pages, titles):
            self.assertIn(title, page)

        for device in (WINDOW, "apdf_l"):
            for name, typed in (("last", lines), ("fit", ("n", *lines[1:-2], "n"))):
                with self.subTest(device=device, name=name):
                    session = self.session(f"{name}-{device}")
                    self.draw_left_half(session, device)
                    before = self.shown(session, device)
                    draw(
                        session,
                        EXTOPT_CUTS._replace(lines=typed),
                        f"device={device}",
                    )
                    after = self.shown(session, device)
                    self.assertTrue(half(after, "left") == half(before, "left"))
                    self.assertFalse(half(after, "right") == half(before, "right"))
                    plot = EXTOPT_REJECTED if name == "last" else EXTOPT_FIT
                    title = "ROW 60" if name == "last" else fits[-1]
                    self.assert_limits(data_limits(session, device), plot.limits)
                    if device != WINDOW:
                        (page,) = self.pages(session)
                        for other in {*titles} - {title}:
                            self.assertNotIn(other, page)
                        self.assertIn(title, page)

    def shown(self, session: Session, device: str) -> Page:
        """Return what is in the window or on the only page of the PDF file."""
        if device == WINDOW:
            return session.window(WINDOW)
        return session.page("pgplot.pdf")

    @needs("pdftotext")
    def test_extopt_skip(self) -> None:
        """S leaves out the plot of the next column, and E those of all others."""
        for name, lines, plots, questions in (
            # The object has 17 columns.
            ("all", ("n", "y", *[""] * 17, "n"), 17, 17),
            ("skipped", ("n", "y", "s", "", "S", "s", "", "e", "n"), 3, 6),
            ("first", ("n", "y", "e", "n"), 1, 1),
            ("none", ("n", "n", "n"), 0, 0),
        ):
            with self.subTest(name=name):
                session = self.session(name)
                text = draw(session, EXTOPT_CUTS._replace(lines=lines), "device=pdf_l")
                self.assertEqual(text.count("<CR> for next plot"), questions)
                self.assertEqual("pgplot.pdf" in session.files(), plots > 0)
                if plots:
                    self.assertEqual(len(self.pages(session)), plots)

    @needs("pdfinfo", "pdftotext", "gs")
    def test_two_plots(self) -> None:
        """Each plot of OPTEXT has a page of its own, or replaces the last one."""
        session = self.session()
        session.kappa(
            "chpix", "in=struck", "out=twice", "section='50,120'", "newval=1000"
        )
        for device, pages, replaced in (("pdf_l", "2", False), ("apdf_l", "1", True)):
            with self.subTest(device=device):
                if replaced:
                    (session.plots / "pgplot.pdf").unlink()
                    self.draw_left_half(session, device)
                    before = session.page("pgplot.pdf")
                pamela(
                    session,
                    "optext",
                    "image=twice",
                    *OPTEXT.parameters,
                    f"device={device}",
                    lines=("y", "y"),
                )
                information = session.run("pdfinfo", "pgplot.pdf").decode()
                self.assertRegex(information, rf"Pages: +{pages}\n")
                text = session.run("pdftotext", "pgplot.pdf", "-").decode()
                titles = re.findall(r"ROW +(\d+)", text)
                self.assertEqual(titles, ["120"] if replaced else ["60", "120"])
                if replaced:
                    after = session.page("pgplot.pdf")
                    self.assertTrue(half(after, "left") == half(before, "left"))

    def test_shown_at_question(self) -> None:
        """A user sees the plot when a task asks what else to draw."""
        for task, before in (
            (NOISE, 0),
            (PROFIT, 0),
            (REGPIC_PROFILE, 0),
            (REGPIC_IMAGE, 0),
            (TRACK_IMAGE, 1),
            (EXTOPT_CUTS, 1),
            (EXTOPT_FIT, 2),
        ):
            typed = [f"{line}\n".encode() for line in task.lines]
            with self.subTest(task=task.title()):
                session = self.session(task.title())
                with session.started(
                    [
                        str(session.starlink / "bin" / "pamela" / task.name),
                        task.data,
                        *task.parameters,
                        BORDER,
                        f"device={WINDOW}",
                    ],
                    stdin=subprocess.PIPE,
                    stdout=subprocess.DEVNULL,
                    stderr=subprocess.DEVNULL,
                ) as process:
                    if process.stdin is None:
                        self.fail("nobody can type")
                    process.stdin.write(b"".join(typed[:before]))
                    process.stdin.flush()
                    stop = time.monotonic() + TIME_LIMIT
                    while (
                        WINDOW not in session.window_names()
                        or session.window(WINDOW).color_box(MAGENTA) is None
                    ):
                        self.assertIsNone(process.poll(), "nobody saw the plot")
                        self.assertLess(time.monotonic(), stop, "there is no plot")
                        time.sleep(0.05)
                    process.communicate(b"".join(typed[before:]), timeout=TIME_LIMIT)
                self.assertEqual(process.returncode, 0)

    def test_full_disk(self) -> None:
        """A plot that cannot be written is an error."""
        for task in TASKS:
            with self.subTest(task=task.title()):
                # The plot is the largest file that the task writes, also with the
                # graphics database of a new session.
                session = self.session(task.title())
                draw(session, task, "device=plot.svg/svg")
                size = (session.plots / "plot.svg").stat().st_size
                text = pamela_error(
                    self.session(f"{task.title()}-full"),
                    task.name,
                    task.data,
                    *task.parameters,
                    "device=plot.svg/svg",
                    lines=task.lines,
                    size_limit=size - 1000,
                )
                self.assertRegex(
                    error_lines(text)[0], "The plot could not be written: plot.svg: "
                )

    @needs("gs")
    def test_results_without_plot(self) -> None:
        """A task that has its results writes them, also if their plot fails."""
        for task, names in (
            (EXTOPT_REJECTED, ("extracted", "polynomials")),
            (OPTEXT, ("extracted",)),
            (PROFIT, ("profile",)),
            (PICSTAT, ()),
        ):
            for problem in ("directory", "disk"):
                with self.subTest(task=task.title(), problem=problem):
                    session = self.session(f"{task.title()}-{problem}")
                    draw(session, task, "device=plot.svg/svg")
                    size = (session.plots / "plot.svg").stat().st_size
                    for name in names:
                        session.kappa("ndfcopy", f"in={name}", f"out=whole_{name}")
                        (session.plots / f"{name}.sdf").unlink()
                    failing = self.session(f"{task.title()}-{problem}-fails")
                    text = pamela_error(
                        failing,
                        task.name,
                        task.data,
                        *task.parameters,
                        f"device={NO_DIRECTORY}"
                        if problem == "directory"
                        else "device=plot.svg/svg",
                        lines=task.lines,
                        size_limit=None if problem == "directory" else size - 1000,
                    )
                    self.assertRegex(
                        error_lines(text)[0], f"{NOT_OPENED}|The plot could not be"
                    )
                    for name in names:
                        shutil.copy(failing.plots / f"{name}.sdf", session.plots)
                        text = session.kappa(
                            "ndfcompare", f"in1={name}", f"in2=whole_{name}"
                        )
                        self.assertIn("No differences were found", text)
                        self.assertEqual(
                            pamela_extension(session, name),
                            pamela_extension(session, f"whole_{name}"),
                        )
                    if task is PICSTAT:
                        median = failing.kappa(
                            "parget", "parname=pic_median", "applic=picstat"
                        )
                        self.assertAlmostEqual(float(median), 51, delta=0.5)

    def test_neither_plot_nor_results(self) -> None:
        """Both errors are reported, and once, if the results cannot be written too."""
        session = self.session()
        draw(session, PROFIT, "device=plot.svg/svg")
        plot, results = (
            (session.plots / name).stat().st_size
            for name in ("plot.svg", "profile.sdf")
        )
        # The files of the user's parameters are smaller than both.
        limit = min(plot, results) - 1000
        for device, message in (
            (NO_DIRECTORY, NOT_OPENED),
            ("plot.svg/svg", "The plot could not be written: plot.svg: "),
        ):
            with self.subTest(device=device):
                text = pamela_error(
                    self.session(device.replace("/", "-")),
                    PROFIT.name,
                    PROFIT.data,
                    *PROFIT.parameters,
                    f"device={device}",
                    lines=PROFIT.lines,
                    size_limit=limit,
                )
                self.assertIn(message, error_lines(text)[0])
                for error in (message, "Error ending an NDF context"):
                    self.assertEqual(join_lines(text).count(error), 1, error)

    def test_rows_without_spectrum(self) -> None:
        """The rows are bad that an extraction has not reached."""
        for task in (EXTOPT_REJECTED, OPTEXT):
            with self.subTest(task=task.title()):
                session = self.session(task.title())
                # The plot of row 60 is the first one.
                text = abort_at_device(session, task)
                self.assertRegex(text, "[Aa]bort")
                for component in ("data", "variance"):
                    found = values(session, "extracted", component)
                    self.assertGreater(min(found[:60]), 0)
                    self.assertTrue(all(map(math.isnan, found[60:])), found[60:])
        with self.subTest(task=EXTOPT_FIT.title()):
            session = self.session(EXTOPT_FIT.title())
            pamela_error(
                session,
                EXTOPT_FIT.name,
                EXTOPT_FIT.data,
                *EXTOPT_FIT.parameters,
                f"device={NO_DIRECTORY}",
                lines=EXTOPT_FIT.lines,
            )
            for name in ("extracted", "polynomials"):
                self.assertTrue(all(map(math.isnan, values(session, name))), name)

    def test_failure_closes_device(self) -> None:
        """A task that ends after it has opened the device leaves a whole file."""
        frame = (
            "plot=yes",
            "auto=yes",
            "device=plot.pdf/pdf",
        )
        tracking = tuple(
            item
            for item in track_parameters(STRAIGHT)
            if item.split("=")[0] not in ("plot", "nobj", "nblock", "track")
        )
        for name, task, parameters, message in (
            (
                "objects",
                "track",
                (*tracking, *frame, "track=other", "nobj=90", "nblock=2"),
                "Not enough objects located",
            ),
            (
                "spline",
                "track",
                (*tracking, *frame, "track=other", "nobj=1", "nblock=200"),
                "Failed to fit spline",
            ),
        ):
            with self.subTest(name=name):
                session = self.session(name)
                text = pamela_error(session, task, *parameters, lines=("y",))
                self.assertIn(message, error_lines(text))
                self.assertGreater(len(set(session.page("plot.pdf").pixels)), 1)

    def test_plot_after_failure(self) -> None:
        """A plot is in its own file after a task that ended with an open device."""
        session = self.session()
        text = session.icl(
            " ".join(
                (
                    "regpic",
                    "image=frame",
                    "flat=flat",
                    "dload=no",
                    "trace=no",
                    "region=other",
                    *COLUMNS,
                    *ROWS,
                    "grey=no",
                    "auto=yes",
                    "nwidth=1",
                    "method=c",
                    "device=first.pdf/pdf",
                )
            ),
            " ".join((POLFIT.name, POLFIT.data, *POLFIT.parameters, "device=pdf_l")),
            monolith="pamela/pamela_mon",
        )
        self.assertIn("Cursor not possible on device first.pdf/", text)
        self.assertNotIn("No current picture", text)
        self.assertIn("pgplot.pdf", session.files())
        self.assert_limits(data_limits(session, "pdf_l"), POLFIT.limits)

    def test_one_process(self) -> None:
        """Tasks in one process draw after one of them could not."""
        session = self.session()
        # The others read what a user types.
        tasks = [task for task in TASKS if not task.lines]
        text = session.icl(
            *(
                " ".join((task.name, task.data, *task.parameters, f"device={device}"))
                for task in tasks
                for device in (NO_DIRECTORY, WINDOW)
            ),
            monolith="pamela/pamela_mon",
        )
        self.assertEqual(text.count(NOT_OPENED), len(tasks), text)
        self.assertEqual(session.window_names(), [WINDOW])
        self.assertIn("a BASE picture", current_picture(session, WINDOW))
        self.assert_limits(data_limits(session, WINDOW), tasks[-1].limits)


def main() -> None:
    """Run the tests."""
    parser = argparse.ArgumentParser(description="Test the plots of PAMELA.")
    parser.add_argument(
        "--starlink", type=Path, metavar="DIR", required=True, help="test DIR"
    )
    arguments, others = parser.parse_known_args()
    run_tests(installed_starlink(parser, arguments.starlink), others)


if __name__ == "__main__":
    main()
