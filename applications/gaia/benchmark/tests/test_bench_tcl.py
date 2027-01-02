"""Tests of bench.tcl, run with tclsh and the fake adapter."""

from __future__ import annotations

import json
import os
import subprocess
from pathlib import Path

import pytest

import make_data

HERE = Path(__file__).resolve().parent
BENCH = HERE.parent / "bench.tcl"
FAKE = HERE / "fake_adapter.tcl"
PREFIX = Path(os.environ.get("STARLINK_DIR", "/sdf/data/rubin/user/timj/star-dev"))
TCLSH = PREFIX / "bin" / "tclsh"

IMAGE_OPS = {
    "load",
    "zoom_2",
    "zoom_0.5",
    "zoom_0.125",
    "pan_half",
    "cut_drag",
    "cmap_change",
}
CUBE_OPS = IMAGE_OPS | {"plane_step", "animate"}


@pytest.fixture(scope="module")
def data(tmp_path_factory: pytest.TempPathFactory) -> Path:
    out = tmp_path_factory.mktemp("data")
    for name in ("quick-f32", "quick-cube"):
        make_data.write_set(out, make_data.SETS[name])
    return out


def run_bench(
    tmp_path: Path,
    files: list[Path],
    quick: bool = True,
    extra_env: dict[str, str] | None = None,
    script: str = "bench::main",
) -> tuple[list[dict[str, object]], str]:
    """Run bench.tcl under tclsh and return the records and done text."""
    out = tmp_path / "out.jsonl"
    done = tmp_path / "done"
    env = dict(os.environ)
    env.update(
        BENCH_DATA=" ".join(str(f) for f in files),
        BENCH_OUT=str(out),
        BENCH_DONE=str(done),
        BENCH_LABEL="test",
        BENCH_QUICK="1" if quick else "0",
        BENCH_PROGRESS=str(tmp_path / "progress"),
    )
    env.update(extra_env or {})
    program = f"source {BENCH}\nsource {FAKE}\n{script}\n"
    subprocess.run(
        [str(TCLSH)], input=program, text=True, env=env, check=True, timeout=120
    )
    records = []
    if out.exists():
        records = [json.loads(line) for line in out.read_text().splitlines()]
    return records, done.read_text().strip()


def ops_for(records: list[dict[str, object]], dataset: str) -> set[object]:
    return {r["op"] for r in records if r["dataset"] == dataset}


def test_all_ops_written(tmp_path: Path, data: Path) -> None:
    records, done = run_bench(
        tmp_path, [data / "quick-f32.fits", data / "quick-cube.fits"]
    )
    assert done == "ok"
    assert ops_for(records, "quick-f32") == IMAGE_OPS
    assert ops_for(records, "quick-cube") == CUBE_OPS
    first = records[0]
    for key in (
        "app",
        "app_version",
        "tk_version",
        "windowing",
        "label",
        "host",
        "cpus",
        "loadavg",
        "date",
        "dataset",
        "op",
        "reps",
        "ms",
        "median_ms",
        "min_ms",
        "steps",
        "canvas",
    ):
        assert key in first, key
    assert first["canvas"] == [1200, 1000]
    steps = {r["op"]: r["steps"] for r in records if r["dataset"] == "quick-cube"}
    assert steps["cut_drag"] == 50
    assert steps["plane_step"] == 50
    assert steps["animate"] == 4
    assert steps["load"] == 1


def test_sync_waits_for_deferred_paint(tmp_path: Path, data: Path) -> None:
    records, _ = run_bench(tmp_path, [data / "quick-f32.fits"])
    zooms = [r for r in records if str(r["op"]).startswith("zoom_")]
    assert len(zooms) == 3
    for record in zooms:
        assert isinstance(record["min_ms"], float)
        assert record["min_ms"] >= 30.0


def test_timer_includes_server_round_trip(tmp_path: Path, data: Path) -> None:
    # A stand-in for Tk's winfo whose pointerxy (the X round trip) takes 60 ms.
    script = (
        "proc winfo {args} {\n"
        '    if {[lindex $args 0] eq "pointerxy"} {after 60}\n'
        "    return {0 0}\n"
        "}\n"
        "bench::main"
    )
    records, done = run_bench(tmp_path, [data / "quick-f32.fits"], script=script)
    assert done == "ok"
    for record in records:
        assert isinstance(record["min_ms"], float)
        assert record["min_ms"] >= 60.0, record["op"]


def test_records_load_before_and_after(tmp_path: Path, data: Path) -> None:
    records, _ = run_bench(tmp_path, [data / "quick-f32.fits"])
    for record in records:
        assert isinstance(record["loadavg_before"], float)
        assert isinstance(record["loadavg"], float)


def test_reps(tmp_path: Path, data: Path) -> None:
    records, done = run_bench(tmp_path, [data / "quick-f32.fits"], quick=False)
    assert done == "ok"
    by_op = {r["op"]: r for r in records}
    pan_ms = by_op["pan_half"]["ms"]
    load_ms = by_op["load"]["ms"]
    assert isinstance(pan_ms, list) and len(pan_ms) == 10
    assert isinstance(load_ms, list) and len(load_ms) == 3
    assert by_op["pan_half"]["reps"] == 10


def test_json_escaping(tmp_path: Path) -> None:
    out = tmp_path / "escaped"
    script = (
        f"set f [open {out} w]\n"
        'puts -nonewline $f [bench::json_string "a\\"b\\\\c\\n\\t\\x01"]\n'
        "close $f\n"
    )
    done = tmp_path / "done"
    done.write_text("")
    env = dict(os.environ)
    program = f"source {BENCH}\n{script}"
    subprocess.run([str(TCLSH)], input=program, text=True, env=env, check=True)
    assert json.loads(out.read_text()) == 'a"b\\c\n\t\x01'


def test_error_is_reported(tmp_path: Path, data: Path) -> None:
    records, done = run_bench(
        tmp_path, [data / "quick-f32.fits"], extra_env={"FAKE_FAIL": "cmap"}
    )
    assert done.startswith("error:")
    assert "cmap_change" in done
    assert "cut_drag" in ops_for(records, "quick-f32")


def test_progress_file(tmp_path: Path, data: Path) -> None:
    copy = tmp_path / "copy"
    run_bench(
        tmp_path,
        [data / "quick-f32.fits"],
        extra_env={"FAKE_PROGRESS_COPY": str(copy)},
    )
    assert "quick-f32 cut_drag" in copy.read_text().splitlines()


def test_two_argument_min_and_max(tmp_path: Path, data: Path) -> None:
    # TclX 8.4, which GAIA loads, replaces min and max with math functions
    # of exactly two arguments.
    script = (
        "proc ::tcl::mathfunc::min {a b} {expr {$a < $b ? $a : $b}}\n"
        "proc ::tcl::mathfunc::max {a b} {expr {$a > $b ? $a : $b}}\n"
        "bench::main"
    )
    records, done = run_bench(tmp_path, [data / "quick-f32.fits"], script=script)
    assert done == "ok"
    assert ops_for(records, "quick-f32") == IMAGE_OPS
