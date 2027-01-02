"""Tests of run_bench.py with the fake adapter."""

import json
import socket
import os
import subprocess
import sys
import threading
import time
from pathlib import Path

import pytest

import make_data
import run_bench

HERE = Path(__file__).resolve().parent
DRIVER = HERE.parent / "run_bench.py"
PREFIX = os.environ.get("STARLINK_DIR", "/sdf/data/rubin/user/timj/star-dev")

needs_display = pytest.mark.skipif(
    not os.environ.get("DISPLAY"), reason="needs an X display (run under xvfb-run.sh)"
)


@pytest.fixture(scope="module")
def data(tmp_path_factory: pytest.TempPathFactory) -> Path:
    out = tmp_path_factory.mktemp("data")
    make_data.write_set(out, make_data.SETS["quick-f32"])
    return out


def drive(
    tmp_path: Path, data: Path, *extra: str, env: dict[str, str] | None = None
) -> subprocess.CompletedProcess[str]:
    command = [
        sys.executable,
        str(DRIVER),
        "--app",
        "fake",
        "--prefix",
        PREFIX,
        "--data",
        str(data),
        "--sets",
        "quick-f32",
        "--label",
        "test",
        "--out",
        str(tmp_path / "out.jsonl"),
        "--quick",
        *extra,
    ]
    full_env = dict(os.environ)
    full_env.update(env or {})
    return subprocess.run(
        command, text=True, capture_output=True, env=full_env, timeout=120
    )


@needs_display
def test_fake_run(tmp_path: Path, data: Path) -> None:
    result = drive(tmp_path, data)
    assert result.returncode == 0, result.stdout + result.stderr
    lines = (tmp_path / "out.jsonl").read_text().splitlines()
    ops = {json.loads(line)["op"] for line in lines}
    assert "cut_drag" in ops and "load" in ops


@needs_display
def test_timeout_stops_app_and_reports_op(tmp_path: Path, data: Path) -> None:
    pid_file = tmp_path / "pid"
    start = time.monotonic()
    result = drive(
        tmp_path,
        data,
        "--timeout",
        "20",
        "--pid-file",
        str(pid_file),
        env={"FAKE_HANG": "cmap"},
    )
    assert time.monotonic() - start < 40
    assert result.returncode != 0
    assert "timed out in quick-f32 cmap_change" in result.stdout + result.stderr
    pid = int(pid_file.read_text())
    with pytest.raises(ProcessLookupError):
        os.kill(pid, 0)


@needs_display
def test_leftover_ipc_is_removed_and_reported(tmp_path: Path, data: Path) -> None:
    before = run_bench.ipc_ids()
    result = drive(
        tmp_path,
        data,
        "--timeout",
        "20",
        env={"FAKE_HANG": "cmap", "FAKE_IPC": sys.executable},
    )
    assert result.returncode != 0
    assert run_bench.ipc_ids() - before == set()
    assert "removed IPC -m" in result.stdout + result.stderr


def test_private_home(tmp_path: Path, data: Path) -> None:
    env = run_bench.make_private_env(tmp_path / "private")
    real_home = Path.home()
    assert Path(env["HOME"]) != real_home
    assert Path(env["HOME"]).is_relative_to(tmp_path)
    for name in ("ADAM_USER", "HDS_SCRATCH", "AGI_USER", "RTD_REMOTE_DIR"):
        assert Path(env[name]).is_relative_to(tmp_path), name
    assert "WAYLAND_DISPLAY" not in env

    remote = real_home / ".rtd-remote"
    before = (
        (remote.stat().st_mtime_ns, remote.read_bytes()) if remote.exists() else None
    )
    drive(tmp_path, data, "--timeout", "30")
    after = (
        (remote.stat().st_mtime_ns, remote.read_bytes()) if remote.exists() else None
    )
    assert before == after


def test_remote_reports_closed_connection(tmp_path: Path) -> None:
    server = socket.create_server(("127.0.0.1", 0))
    port = server.getsockname()[1]
    (tmp_path / ".rtd-remote").write_text(f"1 127.0.0.1 {port}\n")

    def accept_and_close() -> None:
        conn, _ = server.accept()
        conn.recv(1024)
        conn.close()

    thread = threading.Thread(target=accept_and_close)
    thread.start()
    remote = run_bench.RtdRemote(tmp_path, time.monotonic() + 10)
    with pytest.raises(ConnectionError, match="GAIA closed"):
        remote.send("set x 1")
    remote.close()
    thread.join()
    server.close()
