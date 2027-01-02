#!/usr/bin/env python3
"""Run the display benchmark in GAIA, DS9 or the fake test adapter.

The application runs with a private HOME, ADAM_USER, HDS_SCRATCH, AGI_USER
and RTD_REMOTE_DIR, in a session of its own, and is stopped through that
session when the benchmark finishes, fails or times out.
"""

from __future__ import annotations

import argparse
import getpass
import os
import shlex
import signal
import socket
import subprocess
import sys
import tempfile
import time
from collections.abc import Sequence
from pathlib import Path

import make_data

HERE = Path(__file__).resolve().parent
BENCH_TCL = HERE / "bench.tcl"
ADAPTERS = {
    "gaia": HERE / "gaia_adapter.tcl",
    "ds9": HERE / "ds9_adapter.tcl",
    "fake": HERE / "tests" / "fake_adapter.tcl",
}

# Extra GAIA command-line options; the adapter sizes the image area itself.
GAIA_OPTIONS: list[str] = []

DS9_GEOMETRY = "1400x1200"
REMOTE_WAIT = 120.0
STOP_GRACE = 10.0


def make_private_env(base: Path) -> dict[str, str]:
    """Return an environment whose per-user directories are all in ``base``."""
    base.mkdir(parents=True, exist_ok=True)
    env = dict(os.environ)
    env.pop("WAYLAND_DISPLAY", None)
    for name, sub in (
        ("HOME", "home"),
        ("ADAM_USER", "adam"),
        ("HDS_SCRATCH", "scratch"),
        ("AGI_USER", "agi"),
        ("RTD_REMOTE_DIR", "home"),
    ):
        path = base / sub
        path.mkdir(exist_ok=True)
        env[name] = str(path)
    return env


def start_app(
    argv: Sequence[str], env: dict[str, str], cwd: Path
) -> subprocess.Popen[bytes]:
    """Start a program in a new session, so it can be stopped as a group."""
    return subprocess.Popen(list(argv), env=env, cwd=cwd, start_new_session=True)


def stop_app(proc: subprocess.Popen[bytes], grace: float = STOP_GRACE) -> None:
    """Stop a program started by ``start_app``, and its session."""
    for sig in (signal.SIGTERM, signal.SIGKILL):
        try:
            os.killpg(proc.pid, sig)
        except ProcessLookupError:
            break
        try:
            proc.wait(timeout=grace)
            break
        except subprocess.TimeoutExpired:
            continue
    # Children left in the session after the leader exits.
    try:
        os.killpg(proc.pid, signal.SIGKILL)
    except ProcessLookupError:
        pass
    if proc.poll() is None:
        proc.wait()


def wait_for_file(path: Path, deadline: float, proc: subprocess.Popen[bytes]) -> bool:
    """Wait until ``path`` has contents, the program exits, or the deadline."""
    while time.monotonic() < deadline:
        if path.exists() and path.stat().st_size > 0:
            return True
        if proc.poll() is not None:
            return path.exists() and path.stat().st_size > 0
        time.sleep(0.2)
    return False


class RtdRemote:
    """A connection to GAIA's remote-control socket."""

    def __init__(
        self,
        remote_dir: Path,
        deadline: float,
        proc: subprocess.Popen[bytes] | None = None,
    ) -> None:
        remote = remote_dir / ".rtd-remote"
        while True:
            try:
                _pid, host, port = remote.read_text().split()[:3]
                self.sock = socket.create_connection((host, int(port)), timeout=30)
                break
            except (OSError, ValueError):
                if proc is not None and proc.poll() is not None:
                    raise RuntimeError(
                        f"GAIA exited with status {proc.returncode} before its remote control started"
                    ) from None
                if time.monotonic() > deadline:
                    raise TimeoutError(f"no GAIA remote control in {remote}") from None
                time.sleep(0.5)
        self.file = self.sock.makefile("rwb")

    def send(self, command: str) -> str:
        """Run a Tcl command in GAIA and return its result."""
        line = "remotetcl {" + command + "}\n"
        self.file.write(line.encode())
        self.file.flush()
        reply = self.file.readline().split()
        if len(reply) != 2:
            raise ConnectionError("GAIA closed the remote-control connection")
        status, length = reply
        result = self.file.read(int(length)).decode() if int(length) > 0 else ""
        if int(status) != 0:
            raise RuntimeError(result)
        return result

    def close(self) -> None:
        self.file.close()
        self.sock.close()


def tcl_path(path: Path) -> str:
    """A path as a braced Tcl word."""
    return "{" + str(path) + "}"


def runner_script(adapter: Path) -> str:
    """Tcl that loads the benchmark and an adapter and starts the run."""
    return (
        f"source {tcl_path(BENCH_TCL)}\n"
        f"source {tcl_path(adapter)}\n"
        "after idle ::bench::main\n"
    )


def ipc_ids() -> set[tuple[str, str]]:
    """The user's System V shared memory segments and semaphore sets."""
    user = getpass.getuser()
    ids = set()
    for kind in ("-m", "-s"):
        out = subprocess.run(["ipcs", kind], capture_output=True, text=True).stdout
        for line in out.splitlines():
            fields = line.split()
            if len(fields) >= 3 and fields[0].startswith("0x") and fields[2] == user:
                ids.add((kind, fields[1]))
    return ids


def remove_ipc(ids: set[tuple[str, str]]) -> None:
    for kind, ident in sorted(ids):
        subprocess.run(["ipcrm", kind, ident], check=False)
        print(f"removed IPC {kind} {ident}")


def build_command(args: argparse.Namespace, runner: Path) -> list[str]:
    """The command that starts the application."""
    if args.app == "gaia":
        return [str(args.prefix / "bin" / "gaia" / "gaia.sh"), *GAIA_OPTIONS]
    if args.app == "ds9":
        # No XPA or SAMP: DS9 then neither registers with a name server the
        # user may be running nor does their work for each command.
        return [
            str(args.ds9),
            "-xpa",
            "no",
            "-samp",
            "no",
            "-geometry",
            DS9_GEOMETRY,
            "-source",
            str(runner),
        ]
    return [str(args.prefix / "bin" / "wish"), str(runner)]


def read_text(path: Path) -> str:
    try:
        return path.read_text().strip()
    except OSError:
        return ""


def run(args: argparse.Namespace) -> int:
    """Run one benchmark and return the exit status."""
    paths = []
    for name in args.sets.split(","):
        if name not in make_data.SETS:
            print(f"unknown set: {name}", file=sys.stderr)
            return 2
        path = args.data / f"{name}.fits"
        if not make_data.is_complete(path, make_data.SETS[name]):
            print(f"missing or incomplete {path}: run make_data.py", file=sys.stderr)
            return 2
        paths.append(path.resolve())
    args.out.parent.mkdir(parents=True, exist_ok=True)

    with tempfile.TemporaryDirectory(prefix="bench-") as tmp:
        work = Path(tmp)
        env = make_private_env(work)
        done = work / "done"
        progress = work / "progress"
        env.update(
            BENCH_DATA=" ".join(str(p) for p in paths),
            BENCH_OUT=str(args.out.resolve()),
            BENCH_DONE=str(done),
            BENCH_LABEL=args.label,
            BENCH_QUICK="1" if args.quick else "0",
            BENCH_PROGRESS=str(progress),
        )
        runner = work / "runner.tcl"
        runner.write_text(runner_script(ADAPTERS[args.app]))
        command = build_command(args, runner)
        print("running:", shlex.join(command), flush=True)
        deadline = time.monotonic() + args.timeout
        ipc_before = ipc_ids()
        proc = start_app(command, env, work)
        if args.pid_file:
            args.pid_file.write_text(f"{proc.pid}\n")
        try:
            if args.app == "gaia":
                remote = RtdRemote(
                    Path(env["RTD_REMOTE_DIR"]),
                    min(deadline, time.monotonic() + REMOTE_WAIT),
                    proc,
                )
                try:
                    remote.send(runner_script(ADAPTERS["gaia"]).replace("\n", "; "))
                finally:
                    remote.close()
            finished = wait_for_file(done, deadline, proc)
        except (TimeoutError, RuntimeError, OSError) as exc:
            print(f"failed to start the benchmark: {exc}", file=sys.stderr)
            return 1
        finally:
            stop_app(proc)
            # Shared memory and semaphores that the application left behind.
            remove_ipc(ipc_ids() - ipc_before)
        if not finished:
            where = read_text(progress) or "start-up"
            if proc.returncode is not None and time.monotonic() < deadline:
                print(f"{args.app} exited in {where}", file=sys.stderr)
            else:
                print(f"timed out in {where}", file=sys.stderr)
            return 1
        result = read_text(done)
        if result != "ok":
            print(result, file=sys.stderr)
            return 1
    print(f"results in {args.out}")
    return 0


def main(argv: Sequence[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--app", choices=sorted(ADAPTERS), required=True)
    parser.add_argument(
        "--data", type=Path, required=True, help="directory of make_data.py"
    )
    parser.add_argument("--sets", required=True, help="comma-separated data set names")
    parser.add_argument(
        "--label", required=True, help="display label, such as x11-local"
    )
    parser.add_argument(
        "--out", type=Path, required=True, help="JSON-lines file to append to"
    )
    parser.add_argument(
        "--prefix",
        type=Path,
        default=Path(os.environ.get("STARLINK_DIR", "/star")),
        help="Starlink installation (GAIA and the fake adapter's wish)",
    )
    parser.add_argument("--ds9", type=Path, help="the ds9 program")
    parser.add_argument("--quick", action="store_true", help="run every operation once")
    parser.add_argument(
        "--timeout", type=float, default=1800.0, help="seconds (default 1800)"
    )
    parser.add_argument(
        "--pid-file", type=Path, help="write the application's process id here"
    )
    args = parser.parse_args(argv)
    if args.app == "ds9" and args.ds9 is None:
        parser.error("--app ds9 needs --ds9")
    return run(args)


if __name__ == "__main__":
    sys.exit(main())
