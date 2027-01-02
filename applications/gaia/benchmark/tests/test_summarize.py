"""Tests of summarize.py."""

from __future__ import annotations

import json
from pathlib import Path

import summarize


def record(app: str, op: str, ms: list[float], **extra: object) -> dict[str, object]:
    fields: dict[str, object] = {
        "app": app,
        "label": "x11-local",
        "dataset": "f32-4k",
        "op": op,
        "ms": ms,
        "median_ms": sorted(ms)[len(ms) // 2],
        "steps": 1,
        "cpus": 16,
        "loadavg": 0.5,
    }
    fields.update(extra)
    return fields


def write(path: Path, records: list[dict[str, object]]) -> Path:
    path.write_text("".join(json.dumps(r) + "\n" for r in records))
    return path


def test_table(tmp_path: Path) -> None:
    path = write(
        tmp_path / "r.jsonl",
        [
            record("gaia", "load", [100.0, 100.0, 100.0]),
            record("ds9", "load", [80.0, 80.0, 80.0]),
            record("gaia", "cut_drag", [500.0, 500.0, 500.0], steps=50),
        ],
    )
    tables = summarize.tables(summarize.read([path]))
    table = tables["f32-4k"]
    assert table.columns == [("gaia", "x11-local"), ("ds9", "x11-local")]
    assert table.cell("load", ("gaia", "x11-local")) == "100.00"
    assert table.cell("load", ("ds9", "x11-local")) == "80.00"
    assert table.cell("cut_drag", ("gaia", "x11-local")) == "10.00"
    assert table.cell("cut_drag", ("ds9", "x11-local")) == ""
    text = summarize.render(tables, markdown=True)
    assert "| load |" in text


def test_summary_flags_spread_and_load(tmp_path: Path) -> None:
    path = write(
        tmp_path / "r.jsonl",
        [
            record("gaia", "load", [10.0, 20.0]),
            record("gaia", "pan_half", [5.0, 5.0], loadavg=30.0, cpus=16),
        ],
    )
    table = summarize.tables(summarize.read([path]))["f32-4k"]
    assert table.cell("load", ("gaia", "x11-local")).endswith("*")
    assert table.cell("pan_half", ("gaia", "x11-local")).endswith("!")


def test_busy_at_start_of_op_is_flagged(tmp_path: Path) -> None:
    path = write(
        tmp_path / "r.jsonl",
        [
            record(
                "gaia",
                "pan_half",
                [5.0, 5.0],
                loadavg_before=30.0,
                loadavg=0.5,
                cpus=16,
            )
        ],
    )
    table = summarize.tables(summarize.read([path]))["f32-4k"]
    assert table.cell("pan_half", ("gaia", "x11-local")).endswith("!")
