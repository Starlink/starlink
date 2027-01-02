#!/usr/bin/env python3
"""Check that GAIA shows the images of RTD's real-time camera.

Starts rtdServer on a free port, GAIA attached to the camera BENCHCAM (as
UKIRT quick look did, with -ukirt_ql), and RTD's test camera tRtd sending
512 by 512 images five times a second.  Then asks GAIA three times, a
second apart, whether it is attached, the size of its image and two pixel
values.  It passes if GAIA is attached every time, the size is tRtd's, and
the pixel values change.  System V IPC objects that the run created are
removed afterward.
"""

from __future__ import annotations

import argparse
import getpass
import socket
import subprocess
import sys
import tempfile
import time
from collections.abc import Sequence
from pathlib import Path

import run_bench

CAMERA = "BENCHCAM"
WIDTH = 512
HEIGHT = 512
INTERVAL_MS = 200

QUERY = (
    "set i [[lindex [skycat::SkyCat::get_skycat_images] 0] get_image]; "
    "list [$i camera attach] [$i width] [$i height] "
    "[$i get 256 256 image] [$i get 100 400 image]"
)


def free_port() -> int:
    """A TCP port that nothing is listening on now."""
    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        return int(sock.getsockname()[1])


def wait_for_port(port: int, deadline: float) -> bool:
    while time.monotonic() < deadline:
        try:
            with socket.create_connection(("127.0.0.1", port), timeout=1):
                return True
        except OSError:
            time.sleep(0.2)
    return False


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


def check(prefix: Path, seconds: float) -> int:
    before = ipc_ids()
    procs: list[subprocess.Popen[bytes]] = []
    answers: list[list[str]] = []
    with tempfile.TemporaryDirectory(prefix="camera-") as tmp:
        work = Path(tmp)
        env = run_bench.make_private_env(work)
        port = free_port()
        env.update(RTD_SERVER_PORT=str(port), RTD_CAMERA=CAMERA)
        try:
            server = run_bench.start_app(
                [str(prefix / "bin" / "rtdServer"), "-p", str(port)], env, work
            )
            procs.append(server)
            if not wait_for_port(port, time.monotonic() + 10):
                print(f"rtdServer did not listen on port {port}", file=sys.stderr)
                return 1
            gaia = run_bench.start_app(
                [str(prefix / "bin" / "gaia" / "gaia.sh"), "-ukirt_ql", "1"],
                env,
                work,
            )
            procs.append(gaia)
            remote = run_bench.RtdRemote(
                Path(env["RTD_REMOTE_DIR"]), time.monotonic() + run_bench.REMOTE_WAIT
            )
            try:
                camera = run_bench.start_app(
                    [
                        str(prefix / "bin" / "tRtd"),
                        "-c",
                        CAMERA,
                        "-t",
                        str(INTERVAL_MS),
                        "-W",
                        str(WIDTH),
                        "-H",
                        str(HEIGHT),
                    ],
                    env,
                    work,
                )
                procs.append(camera)
                deadline = time.monotonic() + seconds
                while time.monotonic() < deadline:
                    fields = remote.send(QUERY).split()
                    if fields[1:3] == [str(WIDTH), str(HEIGHT)]:
                        break
                    time.sleep(0.5)
                for _ in range(3):
                    answers.append(remote.send(QUERY).split())
                    time.sleep(1.0)
            finally:
                remote.close()
        except (OSError, RuntimeError, TimeoutError) as exc:
            print(f"camera check failed: {exc}", file=sys.stderr)
            return 1
        finally:
            for proc in reversed(procs):
                run_bench.stop_app(proc)
            remove_ipc(ipc_ids() - before)

    for answer in answers:
        print(
            "attached={} width={} height={} values={}".format(*answer[:3], answer[3:])
        )
    attached = all(a[0] == "1" for a in answers)
    sized = all(a[1:3] == [str(WIDTH), str(HEIGHT)] for a in answers)
    changing = len({tuple(a[3:]) for a in answers}) > 1
    ok = len(answers) == 3 and attached and sized and changing
    print(
        "PASS" if ok else f"FAIL: attached={attached} sized={sized} changing={changing}"
    )
    return 0 if ok else 1


def main(argv: Sequence[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument(
        "--prefix", type=Path, required=True, help="Starlink installation"
    )
    parser.add_argument(
        "--seconds", type=float, default=20.0, help="time to wait for the first image"
    )
    args = parser.parse_args(argv)
    return check(args.prefix, args.seconds)


if __name__ == "__main__":
    sys.exit(main())
