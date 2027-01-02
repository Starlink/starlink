#!/usr/bin/env python3
"""Print tables of benchmark results, one per data set.

Each cell is the median time of one step of an operation, in milliseconds.
A cell ends with "*" when the slowest repetition took more than 1.5 times
as long as the fastest, and with "!" when the machine's load average was
above half its number of CPUs.
"""

from __future__ import annotations

import argparse
import json
import sys
from collections.abc import Sequence
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any

OPS = [
    "load",
    "zoom_2",
    "zoom_0.5",
    "zoom_0.125",
    "pan_half",
    "cut_drag",
    "cmap_change",
    "plane_step",
    "animate",
]
SPREAD_LIMIT = 1.5

Column = tuple[str, str]


def read(paths: Sequence[Path]) -> list[dict[str, Any]]:
    """Read every record of some JSON-lines files, in order."""
    records = []
    for path in paths:
        for line in path.read_text().splitlines():
            if line.strip():
                records.append(json.loads(line))
    return records


def cell_text(record: dict[str, Any]) -> str:
    """The text of one cell: time per step, and its marks."""
    text = f"{record['median_ms'] / record['steps']:.2f}"
    times = record["ms"]
    if times and min(times) > 0 and max(times) / min(times) > SPREAD_LIMIT:
        text += "*"
    load = max(record["loadavg"], record.get("loadavg_before", 0.0))
    if record["cpus"] and load > record["cpus"] / 2:
        text += "!"
    return text


@dataclass
class Table:
    """The results for one data set."""

    dataset: str
    columns: list[Column] = field(default_factory=list)
    cells: dict[tuple[str, Column], str] = field(default_factory=dict)

    def add(self, record: dict[str, Any]) -> None:
        column = (record["app"], record["label"])
        if column not in self.columns:
            self.columns.append(column)
        self.cells[(record["op"], column)] = cell_text(record)

    def cell(self, op: str, column: Column) -> str:
        return self.cells.get((op, column), "")

    def ops(self) -> list[str]:
        present = {op for op, _ in self.cells}
        return [op for op in OPS if op in present] + sorted(present - set(OPS))


def tables(records: Sequence[dict[str, Any]]) -> dict[str, Table]:
    """Tables by data set; a later record replaces an earlier one."""
    result: dict[str, Table] = {}
    for record in records:
        dataset = record["dataset"]
        result.setdefault(dataset, Table(dataset)).add(record)
    return result


def render(all_tables: dict[str, Table], markdown: bool) -> str:
    """The tables as Markdown or as aligned plain text."""
    out = []
    for table in all_tables.values():
        header = ["op"] + [f"{app} {label}" for app, label in table.columns]
        rows = [[op] + [table.cell(op, c) for c in table.columns] for op in table.ops()]
        out.append(f"{'### ' if markdown else ''}{table.dataset} (ms per step)")
        out.append("")
        if markdown:
            out.append("| " + " | ".join(header) + " |")
            out.append("|" + "---|" * len(header))
            out += ["| " + " | ".join(row) + " |" for row in rows]
        else:
            widths = [
                max(len(r[i]) for r in [header, *rows]) for i in range(len(header))
            ]
            for row in [header, *rows]:
                out.append("  ".join(text.ljust(w) for text, w in zip(row, widths)))
        out.append("")
    return "\n".join(out)


def main(argv: Sequence[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("files", nargs="+", type=Path, help="JSON-lines result files")
    parser.add_argument("--markdown", action="store_true", help="write Markdown tables")
    args = parser.parse_args(argv)
    print(render(tables(read(args.files)), args.markdown))
    return 0


if __name__ == "__main__":
    sys.exit(main())
