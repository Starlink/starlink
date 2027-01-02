"""Tests of ds9_adapter.tcl in a real DS9, when BENCH_DS9 names one and there is a display."""

from __future__ import annotations

import os
import subprocess
from pathlib import Path

import pytest

HERE = Path(__file__).resolve().parent
BENCH = HERE.parent / "bench.tcl"
ADAPTER = HERE.parent / "ds9_adapter.tcl"
DS9 = os.environ.get("BENCH_DS9", "")

pytestmark = pytest.mark.skipif(
    not (DS9 and os.environ.get("DISPLAY")), reason="needs BENCH_DS9 and a display"
)


def run_in_ds9(tmp_path: Path, body: str) -> str:
    """Run Tcl in DS9 after loading the adapter; return what it wrote to OUT."""
    out = tmp_path / "out"
    script = tmp_path / "script.tcl"
    script.write_text(
        f"source {BENCH}\nsource {ADAPTER}\n"
        f"after 500 {{\n  set f [open {out} w]\n{body}\n  close $f\n  exit\n}}\n"
    )
    env = dict(os.environ, HOME=str(tmp_path))
    subprocess.run(
        [DS9, "-xpa", "no", "-samp", "no", "-source", str(script)],
        env=env,
        timeout=120,
        check=False,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    return out.read_text()


def test_rejected_command_raises(tmp_path: Path) -> None:
    body = (
        "  puts $f [catch {::bench::app::cmap nosuchmap} msg]\n"
        "  puts $f [catch {::bench::app::ds9 nosuchcommand 1} msg]\n"
        "  puts $f [catch {::bench::app::cmap heat} msg]\n"
    )
    assert run_in_ds9(tmp_path, body).split() == ["1", "1", "0"]
