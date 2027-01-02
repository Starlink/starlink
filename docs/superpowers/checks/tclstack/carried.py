#!/usr/bin/env python3
"""Check that Starlink's changes to a package survived a move to a new release.

A package repository has the unmodified upstream releases tagged on its
``vendor`` branch and Starlink's version on ``master``.  Given the old and
new release tags and the old and new Starlink commits, this compares the
files Starlink changed in each with the rulings recorded for the package in
``UPSTREAM.md``, where every changed file is listed under ``## PACKAGE`` as

    - `path`, `path`: *kept* | *replaced* | *dropped*, with the reason.

It reports a file that Starlink changed in the old version and not in the
new one unless it is ruled *dropped* or *replaced*; a file ruled *dropped*
or *replaced* that the new version still changes; and a changed file with
no ruling.  Generated files are ignored.  It exits 1 if it reports anything.
"""

from __future__ import annotations

import argparse
import re
import subprocess
import sys
from collections.abc import Sequence
from pathlib import Path, PurePosixPath

# A ruling line: a list item naming one or more files in backquotes before
# the first ruling word.
RULING = re.compile(r"^\s*-\s+((?:`[^`]+`[,\s]*)+):\s*\*(kept|replaced|dropped)\*")
PATH = re.compile(r"`([^`]+)`")
GONE = ("replaced", "dropped")


def changed_files(repo: Path, base: str, head: str) -> set[str]:
    """The files that differ between ``base`` and ``head``."""
    proc = subprocess.run(
        ["git", "-C", str(repo), "diff", "--name-only", base, head],
        check=True,
        capture_output=True,
        text=True,
    )
    return {line for line in proc.stdout.splitlines() if line}


def is_generated(path: str, files: set[str]) -> bool:
    """Whether ``path`` is made by the autotools from another file."""
    name = PurePosixPath(path)
    if name.name in ("configure", "aclocal.m4"):
        return True
    if name.name == "Makefile.in":
        return str(name.with_name("Makefile.am")) in files
    return False


def tracked_files(repo: Path, commit: str) -> set[str]:
    proc = subprocess.run(
        ["git", "-C", str(repo), "ls-tree", "-r", "--name-only", commit],
        check=True,
        capture_output=True,
        text=True,
    )
    return set(proc.stdout.splitlines())


def rulings(notes: Path, package: str) -> dict[str, str]:
    """The ruling for each file in the ``## package`` section of ``notes``."""
    found: dict[str, str] = {}
    inside = False
    for line in notes.read_text().splitlines():
        if line.startswith("## "):
            inside = line[3:].strip() == package
            continue
        match = RULING.match(line) if inside else None
        if match:
            for path in PATH.findall(match.group(1)):
                found[path] = match.group(2)
    return found


def problems(
    repo: Path,
    old_tag: str,
    old_master: str,
    new_tag: str,
    new_master: str,
    notes: Path,
    package: str,
) -> list[str]:
    """A description of each Starlink change that is lost, stale or unruled."""
    files = tracked_files(repo, old_master) | tracked_files(repo, new_master)
    old = {
        p
        for p in changed_files(repo, old_tag, old_master)
        if not is_generated(p, files)
    }
    new = {
        p
        for p in changed_files(repo, new_tag, new_master)
        if not is_generated(p, files)
    }
    ruled = rulings(notes, package)
    found = []
    for path in sorted(old | new):
        ruling = ruled.get(path)
        if ruling is None:
            found.append(
                f"{path}: changed by Starlink but has no ruling under ## {package}"
            )
        elif path in old and path not in new and ruling not in GONE:
            found.append(f"{path}: ruled {ruling} but not carried to {new_master}")
        elif path in new and ruling in GONE:
            found.append(f"{path}: ruled {ruling} but still changed in {new_master}")
    return found


def main(argv: Sequence[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("repo", type=Path, help="the package repository")
    parser.add_argument("old_tag", help="the old upstream release tag")
    parser.add_argument("old_master", help="Starlink's commit on the old release")
    parser.add_argument("new_tag", help="the new upstream release tag")
    parser.add_argument("new_master", help="Starlink's commit on the new release")
    parser.add_argument("--upstream", type=Path, required=True, help="UPSTREAM.md")
    parser.add_argument(
        "--package", required=True, help="the section name in UPSTREAM.md"
    )
    args = parser.parse_args(argv)
    found = problems(
        args.repo,
        args.old_tag,
        args.old_master,
        args.new_tag,
        args.new_master,
        args.upstream,
        args.package,
    )
    for line in found:
        print(line)
    return 1 if found else 0


if __name__ == "__main__":
    sys.exit(main())
