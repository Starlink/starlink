"""Run KAPPA for a test, and read the plots that it makes in files and windows.

filedevice_test.py and window_test.py import this module.

Every command runs with its own home directory, parameter files and graphics
database, all of them temporary.  Windows are on no screen, and the program that
has them is stopped at the end of each test, also if Control-C or SIGTERM ends
it.
"""

from __future__ import annotations

import argparse
import base64
import contextlib
import functools
import os
import pty
import re
import resource
import select
import shutil
import signal
import socket
import struct
import subprocess
import sys
import tempfile
import threading
import time
import unittest
import zlib
from collections.abc import Callable, Iterator, Sequence
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from typing import Any, ClassVar, NamedTuple, TypeVar
from xml.etree import ElementTree

# Seconds that one command may take.
TIME_LIMIT = 60

# The environment variables that a command gets from the caller as they are.
KEPT_VARIABLES = ("PATH", "LANG", "TMPDIR")

# The width and height of the large image.
LARGE = 3000

# The modes of PICDEF for a picture in each corner of the page.  With this
# size they do not touch.
CORNERS = ("bl", "br", "tl", "tr")
CORNER_SIZE = "fraction=0.45"

# What has a color of its own when M31 is drawn with contours and positions.
PLOT_COLORS = {
    "border": b"\x00\x00\xff",
    "ticks": b"\x00\xff\x00",
    "numbers": b"\x00\xff\xff",
    "contours": b"\xff\xff\x00",
    "positions": b"\xff\x00\x00",
}

# Positions on the image of M31.
POSITIONS = """\
0:39:00 40:30:00
0:42:44 41:16:00
0:46:00 42:20:00
0:48:00 40:10:00
"""

# The size in pixels of the window xwindows.
WINDOW_SIZE = (780, 512)

# The seconds after which the window program ends if it shows no window.  It can
# start after the command that needs it was interrupted, and nobody stops it then.
WINDOW_IDLE = 30

# Messages for the window program and its answers, and the version of them.
MESSAGE_HELLO = 1
MESSAGE_LIST = 9
MESSAGE_PICTURE = 11
MESSAGE_EVENT = 12
MESSAGE_WELCOME = 101
MESSAGE_DONE = 103
MESSAGE_NAMES = 105
MESSAGE_PNG = 106
MESSAGE_VERSION = 2

# What a user can do in a window.
EVENT_KEY = 1
EVENT_BUTTON = 2
EVENT_RESIZE = 4
EVENT_CLOSE = 5

# The numbers of the mouse buttons.
LEFT, MIDDLE, RIGHT = 1, 2, 3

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
    """A page as Ghostscript draws it, or a PNG file, with three bytes a pixel."""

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
        """Say whether there is an image on a page that is drawn without smoothing.

        Lines and text have only the few levels of the colors that they are
        drawn in there, which is so on the pages that Ghostscript draws.  With
        smoothing, as in a window and in a PNG file, they can have as many as an
        image.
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

    def corner(self, mode: str) -> Page:
        """Return a quarter of the page, for a mode of PICDEF."""
        width, height = self.width // 2, self.height // 2
        left = 0 if mode[1] == "l" else self.width - width
        top = 0 if mode[0] == "t" else self.height - height
        starts = (3 * (row * self.width + left) for row in range(top, top + height))
        return Page(
            width, height, b"".join(self.pixels[i : i + 3 * width] for i in starts)
        )

    def places(self, color: bytes) -> list[tuple[int, int]]:
        """Return the row and the column of each pixel that has a color."""
        return [
            divmod(i // 3, self.width)
            for i in range(0, len(self.pixels), 3)
            if self.pixels[i : i + 3] == color
        ]

    def color_box(self, color: bytes) -> Box | None:
        """Return the box around the pixels that have a color, if there are any."""
        places = self.places(color)
        if not places:
            return None
        rows, columns = zip(*places)
        return Box(
            min(columns),
            self.height - 1 - max(rows),
            max(columns) + 1,
            self.height - min(rows),
        )


class Interruption:
    """Control-C and other signals that end the tests, as a KeyboardInterrupt.

    It is the only exception that unittest does not take for a failed test.  It is
    raised once, and not before the end of a block that holds it back.
    """

    def __init__(self) -> None:
        self.has_come = False
        self.is_waiting = False
        self.holding = 0

    def listen(self) -> None:
        """Handle the signals from now on, but not those that the caller ignores."""
        for number in (signal.SIGINT, signal.SIGTERM, signal.SIGHUP):
            if signal.getsignal(number) != signal.SIG_IGN:
                signal.signal(number, self.handle)

    def handle(self, _number: int, _frame: object) -> None:
        """Handle a signal.  Python calls this in the main thread."""
        if self.has_come:
            return
        self.has_come = True
        if self.holding:
            self.is_waiting = True
        else:
            raise KeyboardInterrupt

    @contextlib.contextmanager
    def held_back(self) -> Iterator[None]:
        """Do something that has to be complete.  Other threads are never interrupted."""
        if not in_main_thread():
            yield
            return
        self.holding += 1
        try:
            yield
        finally:
            self.holding -= 1
            if self.is_waiting and not self.holding:
                self.is_waiting = False
                raise KeyboardInterrupt


INTERRUPTION = Interruption()


def in_main_thread() -> bool:
    """Say whether this is the thread that handles signals."""
    return threading.current_thread() is threading.main_thread()


class Session:
    """A directory for plots, with the state that Starlink keeps for a user."""

    def __init__(self, starlink: Path, root: Path) -> None:
        self.starlink = starlink
        self.root = root
        self.plots = root / "plots"
        # The path of the directory of the window program has to be short.
        self.windows = root / "w"
        self.processes: set[subprocess.Popen[bytes]] = set()
        home = root / "home"
        for directory in (self.plots, home):
            directory.mkdir(parents=True)
        # Nobody else may have access to it.
        self.windows.mkdir(mode=0o700)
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
            # Windows are on no screen, and the program that has them is one for
            # this session only.  DISPLAY is not among the variables, so no
            # command finds an X server.
            SDL_VIDEO_DRIVER="dummy",
            GIZA_WINDOW_DIR=str(self.windows),
            GIZA_WINDOW_IDLE=str(WINDOW_IDLE),
            GIZA_WINDOW_TEST="1",
        )

    @contextlib.contextmanager
    def started(
        self,
        command: Sequence[str],
        environment: dict[str, str] | None = None,
        **options: Any,
    ) -> Iterator[subprocess.Popen[bytes]]:
        """Start a command in the directory of the plots, which ends with the block.

        It has a process group of its own, so that Control-C does not reach it, and
        so that all its programs can be ended.  The window program is not among them.
        """
        if INTERRUPTION.has_come and not in_main_thread():
            raise CommandFailure("the tests were interrupted")
        process = None
        try:
            with INTERRUPTION.held_back():
                process = subprocess.Popen(
                    command,
                    cwd=self.plots,
                    env=environment or self.environment,
                    start_new_session=True,
                    **options,
                )
                self.processes.add(process)
            yield process
        finally:
            if process is not None:
                with INTERRUPTION.held_back(), process:
                    self.processes.discard(process)
                    kill_group(process)

    def end_commands(self) -> None:
        """End the commands that other threads run."""
        for process in self.processes.copy():
            kill_group(process)

    def execute(
        self, *command: str, size_limit: int | None = None, merge: bool = False
    ) -> subprocess.CompletedProcess[bytes]:
        """Run a command in the directory of the plots, whatever its result.

        It cannot write more than size_limit bytes to any file, as on a disk
        that has no more room.  If merge is true, all that it prints is in
        stdout, in the order in which a user sees it.
        """
        prepare = None
        if size_limit is not None:
            prepare = functools.partial(limit_files, size_limit)
        with self.started(
            command,
            stdin=subprocess.DEVNULL,
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT if merge else subprocess.PIPE,
            preexec_fn=prepare,
        ) as process:
            try:
                output, errors = process.communicate(timeout=TIME_LIMIT)
            except subprocess.TimeoutExpired:
                raise CommandFailure(
                    f"took more than {TIME_LIMIT} seconds: {' '.join(command)}"
                ) from None
        return subprocess.CompletedProcess(command, process.returncode, output, errors)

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
        result = self.execute(
            self.kappa_path(task), *parameters, size_limit=size_limit, merge=True
        )
        # The status is 1 after an error.  After a crash it is the number of the
        # signal, as a task handles the signal itself, or the number negated.
        if result.returncode != 1:
            raise CommandFailure(
                f"exit {result.returncode} instead of an error: "
                f"{task} {' '.join(parameters)}\n{messages(result)}"
            )
        return messages(result)

    def icl(self, *commands: str, monolith: str = "kappa/kapview_mon") -> str:
        """Run commands in one process, and return what they print.

        ICL runs them, and keeps the monolith, the program that has all their
        tasks, until its end.
        """
        program = self.starlink / "bin" / monolith
        tasks = sorted({command.split()[0] for command in commands})
        # ICL stops reading a file at a command that fails, and goes on with the
        # next file.
        texts = ["".join(f"define {task} {program}\n" for task in tasks)]
        texts += [f"{command} accept\n" for command in commands]
        scripts = [self.root / f"commands{number}.icl" for number in range(len(texts))]
        for script, lines in zip(scripts, texts):
            script.write_text(lines)

        # ICL finds a program of its own on the path, and needs a terminal.
        directory = self.starlink / "bin"
        environment = {**self.environment, "TERM": "dumb"}
        environment["PATH"] = f"{directory}:{environment['PATH']}"
        del environment["ADAM_EXIT"]
        terminal, end = pty.openpty()
        with (
            open(terminal, "r+b", buffering=0) as screen,
            self.started(
                [str(directory / "icl"), *map(str, scripts)],
                environment,
                stdin=end,
                stdout=end,
                stderr=end,
            ),
        ):
            os.close(end)
            text = b""
            stop = time.monotonic() + TIME_LIMIT
            leaving = False
            while select.select([screen], [], [], max(0, stop - time.monotonic()))[0]:
                try:
                    data = screen.read(65536)
                except OSError:  # how Linux says that all programs have ended
                    data = b""
                if not data:
                    break
                text += data
                # It asks for a command when it has done those in the files.
                if b"ICL> " in text and not leaving:
                    screen.write(b"exit\r")
                    leaving = True
            else:
                raise CommandFailure(
                    f"took more than {TIME_LIMIT} seconds: icl\n{text.decode()}"
                )
        return text.decode()

    def kappa_path(self, task: str) -> str:
        """Return the path of a KAPPA task."""
        return str(self.starlink / "bin" / "kappa" / task)

    def outline(self, device: str, *picture: str) -> None:
        """Draw the outline of a new picture of the graphics database."""
        self.kappa("picdef", *picture, "outline=yes", f"device={device}")

    def display(self, device: str, *parameters: str, image: str | None = None) -> None:
        """Draw KAPPA's image of M31, which has sky coordinates, or another."""
        self.kappa(
            "display",
            f"in={image or self.m31()}",
            "mode=percentiles",
            "percentiles=[5,95]",
            f"device={device}",
            *parameters,
        )

    def display_in_png(self, width: int, height: int) -> Page:
        """Return KAPPA's image of M31 in a PNG file, which has a size in pixels."""
        self.environment["PGPLOT_PNG_WIDTH"] = str(width)
        self.environment["PGPLOT_PNG_HEIGHT"] = str(height)
        self.display("png")
        return self.page("pgplot.png")

    def contour(self, device: str, *parameters: str) -> None:
        """Draw contours of M31 over the plot that is there."""
        self.kappa(
            "contour",
            f"ndf={self.m31()}",
            "clear=no",
            "mode=percentiles",
            "percentiles=[80,95,99]",
            f"device={device}",
            *parameters,
        )

    def mark(self, device: str) -> None:
        """Mark positions on the plot of M31 that is there."""
        if not (self.root / "positions.FIT").exists():
            (self.root / "positions.txt").write_text(POSITIONS)
            self.kappa(
                "listmake",
                "outcat=../positions",
                "mode=file",
                "file=../positions.txt",
                f"ndf={self.m31()}",
            )
        self.kappa(
            "listshow",
            "incat=../positions",
            "plot=mark",
            "style='colour(markers)=red,size(markers)=4'",
            f"device={device}",
        )

    def draw_all(self, device: str) -> None:
        """Draw an image, contours and positions with a command for each."""
        self.display(device)
        self.contour(device)
        self.mark(device)

    def select_corner(self, device: str, mode: str) -> None:
        """Let the next plot be in a corner of the page."""
        self.kappa(
            "picdef", f"mode={mode}", CORNER_SIZE, "outline=no", f"device={device}"
        )

    def m31(self) -> str:
        """Return the name of a copy of KAPPA's image of M31."""
        copy = self.root / "m31.sdf"
        if not copy.exists():
            shutil.copyfile(self.kappa_path("m31.sdf"), copy)
        return "../m31"

    def bad_square(self) -> str:
        """Return the name of a copy of M31 with a square of bad pixels."""
        if not (self.root / "bad.sdf").exists():
            self.kappa(
                "chpix",
                f"in={self.m31()}",
                "out=../bad",
                "section='101:200,51:150'",
                "newval=bad",
            )
        return "../bad"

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

    def window_program(self, *command: str) -> str:
        """Run a command of giza-window, and return what it prints."""
        return self.run(str(self.starlink / "bin" / "giza-window"), *command).decode()

    def window_names(self) -> list[str]:
        """Return the names of the windows."""
        return self.window_program("list").splitlines()

    def window_socket(self) -> socket.socket | None:
        """Return a connection to the window program, if it is running."""
        for path in self.windows.iterdir():
            if path.is_socket():
                connection = socket.socket(socket.AF_UNIX)
                connection.settimeout(TIME_LIMIT)
                try:
                    connection.connect(str(path))
                except ConnectionRefusedError:
                    connection.close()
                else:
                    return connection
        return None

    def ask_window_program(self, question: int, contents: bytes, answer: int) -> bytes:
        """Send a message to the window program, and return the contents of its answer."""
        connection = self.window_socket()
        if connection is None:
            raise AssertionError("there is no window")
        with connection:
            version = struct.pack("<I", MESSAGE_VERSION)
            ask(connection, MESSAGE_HELLO, version, MESSAGE_WELCOME)
            return ask(connection, question, contents, answer)

    def window(self, name: str) -> Page:
        """Return what is in a window."""
        path = self.root / "window.png"
        path.write_bytes(
            self.ask_window_program(MESSAGE_PICTURE, packed_text(name), MESSAGE_PNG)
        )
        return read_png(path)

    def is_awaited(self, name: str) -> bool:
        """Say whether a program waits for the cursor of a window."""
        data = self.ask_window_program(MESSAGE_LIST, b"", MESSAGE_NAMES)
        while data:
            end = 4 + struct.unpack_from("<I", data)[0]
            waiting = struct.unpack_from("<2xi", data, end)[0]
            if data[4:end].decode() == name:
                return bool(waiting)
            data = data[end + 6 :]
        return False

    def act(
        self,
        name: str,
        event: int,
        *,
        code: int = 0,
        text: str = "",
        place: tuple[float, float] = (0, 0),
        size: tuple[int, int] = (0, 0),
    ) -> None:
        """Do in a window what a user can do there."""
        contents = packed_text(name) + struct.pack("<BII", event, code, 0)
        contents += packed_text(text) + struct.pack("<ddIIB", *place, *size, 0)
        self.ask_window_program(MESSAGE_EVENT, contents, MESSAGE_DONE)

    def click(self, name: str, x: float, y: float, button: int = LEFT) -> None:
        """Click in a window, at a place in pixels from its upper left corner."""
        self.act(name, EVENT_BUTTON, code=button, place=(x, y))

    def press(self, name: str, key: str) -> None:
        """Press the key of a character in a window."""
        self.act(name, EVENT_KEY, code=ord(key), text=key)

    def close(self, name: str) -> None:
        """Close a window, as a user does."""
        self.act(name, EVENT_CLOSE)

    def resize(self, name: str, width: int, height: int) -> None:
        """Change the size of a window, and wait until its plot is painted again."""
        self.act(name, EVENT_RESIZE, size=(width, height))
        stop = time.monotonic() + TIME_LIMIT
        while time.monotonic() < stop:
            page = self.window(name)
            if (page.width, page.height) == (width, height):
                return
            time.sleep(0.02)
        raise CommandFailure(f"{name} does not get the size {width} by {height}")

    def end_windows(self) -> None:
        """End the window program, if it is running."""
        connection = self.window_socket()
        if connection is None:
            return
        with connection:
            process = peer_process(connection)
        try:
            self.window_program("stop")
            wait_for_end(process)
        except (CommandFailure, TimeoutError):
            with contextlib.suppress(ProcessLookupError):
                os.kill(process, signal.SIGKILL)
            raise

    def files(self) -> set[str]:
        """Return the names of the files that the commands wrote."""
        return {path.name for path in self.plots.iterdir()}

    def readable(self, name: str) -> str:
        """Return the name of a plot for Ghostscript, which cannot read SVG files.

        Skip the test, or the part of it, if a program that reads them is needed
        and missing.
        """
        if not name.endswith(".svg"):
            return name
        if shutil.which("rsvg-convert") is None:
            raise unittest.SkipTest("not found: rsvg-convert")
        converted = str(Path(tempfile.mkdtemp(dir=self.root)) / "page.pdf")
        self.run("rsvg-convert", "--format=pdf", f"--output={converted}", name)
        return converted

    def box(self, name: str) -> Box:
        """Return the box around the marks on the only page of a file."""
        result = self.execute(
            "gs", "-q", "-dBATCH", "-dNOPAUSE", "-sDEVICE=bbox", self.readable(name)
        )
        text = messages(result)
        boxes = re.findall(r"%%HiResBoundingBox: (\S+) (\S+) (\S+) (\S+)", text)
        if result.returncode != 0 or len(boxes) != 1:
            raise CommandFailure(f"{len(boxes)} pages in {name}\n{text}")
        return Box(*(round(float(edge), 2) for edge in boxes[0]))

    def pages(self, name: str) -> list[Page]:
        """Return the pages of a file that is not PNG, at 72 dots per inch."""
        directory = Path(tempfile.mkdtemp(dir=self.root))
        output = directory / "%03d.ppm"
        self.run(
            "gs",
            "-q",
            "-sDEVICE=ppmraw",
            "-r72",
            "-o",
            str(output),
            self.readable(name),
        )
        return [read_ppm(path) for path in sorted(directory.iterdir())]

    def page(self, name: str) -> Page:
        """Return the only page of a file, with every pixel of a PNG file."""
        if name.endswith(".png"):
            return read_png(self.plots / name)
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

    def page_size(self, name: str) -> Size:
        """Return the size in points of the only page of a PDF or SVG file."""
        if name.endswith(".svg"):
            return svg_page_size(self.plots / name)
        return self.pdf_page_size(name)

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


def ask(
    connection: socket.socket, question: int, contents: bytes, answer: int
) -> bytes:
    """Send a message to the window program, and return the contents of its answer.

    A message has its type and the length of its contents before them.
    """
    connection.sendall(struct.pack("<II", question, len(contents)) + contents)
    with connection.makefile("rb") as stream:
        kind, length = struct.unpack("<II", stream.read(8))
        data = stream.read(length)
    if kind != answer:
        raise AssertionError(f"the window program answers {kind}: {data!r}")
    return data


def packed_text(text: str) -> bytes:
    """Return a text as it is in a message, after its length."""
    data = text.encode()
    return struct.pack("<I", len(data)) + data


def peer_process(connection: socket.socket) -> int:
    """Return the number of the process at the other end of a connection."""
    if sys.platform == "darwin":
        # SOL_LOCAL and LOCAL_PEERPID of <sys/un.h>
        return connection.getsockopt(0, 2)
    data = connection.getsockopt(socket.SOL_SOCKET, socket.SO_PEERCRED, 12)
    return int(struct.unpack("iII", data)[0])


def wait_for_end(process: int) -> None:
    """Wait until a process that is not one of this program has ended."""
    stop = time.monotonic() + 5
    while time.monotonic() < stop:
        try:
            os.kill(process, 0)
        except ProcessLookupError:
            return
        time.sleep(0.02)
    raise TimeoutError(f"the process {process} does not end")


def kill_group(process: subprocess.Popen[bytes]) -> None:
    """End a process that has a group of its own, and all others in that group."""
    if process.poll() is None:
        # It can end just now, which macOS calls a lack of permission.
        with contextlib.suppress(ProcessLookupError, PermissionError):
            os.killpg(process.pid, signal.SIGKILL)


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
    return join_lines((result.stdout + (result.stderr or b"")).decode(errors="replace"))


def join_lines(text: str) -> str:
    """Join the parts of long lines in what a command prints."""
    return re.sub(r"\r?\n!? {5,}", " ", text)


def error_lines(text: str) -> list[str]:
    """Return the error messages of an application, without its exit status."""
    # The command itself follows the exit status.
    text, *_ = join_lines(text).split("!  Application exit status")
    return [line[3:].strip() for line in text.splitlines() if line.startswith("!")]


def read_ppm(path: Path) -> Page:
    """Read a page that Ghostscript or Poppler has drawn, as a PPM file."""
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


def png_rows(data: bytes) -> bytes:
    """Return the rows of a PNG file, each after a byte that gives its filter."""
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
    return pixels


def png_is_blank(data: bytes) -> bool:
    """Say whether nothing is drawn on the page in a PNG file.

    Paper is black or transparent, so that every byte of the image is zero,
    those that give the filter of each row included.
    """
    return not any(png_rows(data))


def read_png(path: Path) -> Page:
    """Read a PNG file that has a byte for each color, and may have opacity."""
    data = path.read_bytes()
    width, height = (int(length) for length in png_size(data))
    depth, kind = struct.unpack_from(">BB", data, 24)
    if depth != 8 or kind not in {2, 6}:
        raise ValueError(f"{path} has the depth {depth} and the type {kind}")
    step = 3 if kind == 2 else 4
    rows = png_rows(data)
    pixels = bytearray()
    above = bytearray(step * (width + 1))
    for start in range(0, len(rows), step * width + 1):
        # A pixel of zeros comes before each row, as the filters need it.
        row = bytearray(step) + rows[start + 1 : start + 1 + step * width]
        rule = rows[start]
        for i in range(step, len(row)) if rule else ():
            left, up, corner = row[i - step], above[i], above[i - step]
            if rule == 1:
                guess = left
            elif rule == 2:
                guess = up
            elif rule == 3:
                guess = (left + up) // 2
            else:
                guess = min(
                    (left, up, corner), key=lambda near: abs(left + up - corner - near)
                )
            row[i] = (row[i] + guess) & 255
        above = row
        if step == 3:
            pixels += row[step:]
        else:
            for i in range(step, len(row), step):
                pixels += row[i : i + 3]
    if len(pixels) != 3 * width * height:
        raise ValueError(f"{path} is not complete")
    return Page(width, height, bytes(pixels))


def svg_is_blank(path: Path) -> bool:
    """Say whether nothing is drawn on the page in an SVG file, not even white.

    The page has no background, so that what is behind it shows.
    Everything that Cairo draws has a color or is an image.
    """
    return "rgb(" not in path.read_text() and not svg_image_sizes(path)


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


def needs(*programs: str) -> Callable[[Test], Test]:
    """Skip a test if a program that reads the plots is missing."""
    missing = [program for program in programs if shutil.which(program) is None]
    return unittest.skipIf(missing, f"not found: {', '.join(missing)}")


@contextlib.contextmanager
def threads(number: int) -> Iterator[ThreadPoolExecutor]:
    """Have some threads, which begin nothing new after an error or an interruption."""
    pool = ThreadPoolExecutor(number)
    try:
        yield pool
        pool.shutdown()
    except BaseException:
        pool.shutdown(cancel_futures=True)
        raise


class PlotTest(unittest.TestCase):
    """What the tests of files and those of windows have in common."""

    starlink: ClassVar[Path]

    def setUp(self) -> None:
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)

    def run(
        self, result: unittest.TestResult | None = None
    ) -> unittest.TestResult | None:
        """Run the test, and clean up if it is interrupted, which unittest does not."""
        try:
            return super().run(result)
        finally:
            self.doCleanups()

    def doCleanups(self) -> None:
        """End the windows and remove the files, which a signal does not interrupt."""
        with INTERRUPTION.held_back():
            super().doCleanups()

    def session(self, name: str = "session") -> Session:
        """Return a new session, whose windows end with the test."""
        session = Session(self.starlink, self.root / name)
        self.addCleanup(session.end_windows)
        return session

    def need_programs(self, *paths: str) -> None:
        """Skip the test if a program is not installed."""
        for path in paths:
            if not (self.starlink / "bin" / path).exists():
                self.skipTest(f"not found: {path}")

    def assert_same_box(self, box: Box, expected: Box, tolerance: float) -> None:
        """Compare two boxes, with a tolerance in points."""
        for edge, value, wanted in zip(Box._fields, box, expected):
            self.assertAlmostEqual(
                value, wanted, delta=tolerance, msg=f"{edge} edge, {box}, {expected}"
            )

    def assert_same_plot(self, page: Page, expected: Page) -> None:
        """Compare the places of everything that has a color of its own.

        The tolerance is that of the layout, a point, and a pixel more, as a
        page has only whole pixels.
        """
        for what, color in PLOT_COLORS.items():
            box, wanted = page.color_box(color), expected.color_box(color)
            if box is None or wanted is None:
                self.fail(f"no {what}: {box}, {wanted}")
            for edge, value, limit in zip(Box._fields, box, wanted):
                self.assertAlmostEqual(
                    value, limit, delta=2, msg=f"{edge} edge of the {what}"
                )


def installed_starlink(parser: argparse.ArgumentParser, directory: Path) -> Path:
    """Return the path of a Starlink that has KAPPA, or end with an error."""
    starlink = directory.resolve()
    if not (starlink / "bin" / "kappa" / "kapview_mon").exists():
        parser.error(f"KAPPA is not installed in {starlink}")
    return starlink


def run_tests(starlink: Path, arguments: list[str]) -> None:
    """Run the tests of the main program with a Starlink, and exit."""
    PlotTest.starlink = starlink
    INTERRUPTION.listen()
    try:
        unittest.main(argv=[sys.argv[0], *arguments])
    except KeyboardInterrupt:
        sys.exit("The tests were interrupted")
