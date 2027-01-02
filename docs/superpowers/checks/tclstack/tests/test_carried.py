"""Tests of carried.py on a made-up package repository."""

from __future__ import annotations

import subprocess
from pathlib import Path

import carried


def git(repo: Path, *args: str) -> str:
    env = {
        "GIT_AUTHOR_NAME": "t",
        "GIT_AUTHOR_EMAIL": "t@example.org",
        "GIT_COMMITTER_NAME": "t",
        "GIT_COMMITTER_EMAIL": "t@example.org",
        "PATH": "/usr/bin:/bin",
    }
    proc = subprocess.run(
        ["git", "-C", str(repo), *args],
        env=env,
        check=True,
        capture_output=True,
        text=True,
    )
    return proc.stdout.strip()


def commit(repo: Path, files: dict[str, str], message: str) -> str:
    for name, text in files.items():
        path = repo / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    git(repo, "add", "-A")
    git(repo, "commit", "-q", "-m", message)
    return git(repo, "rev-parse", "HEAD")


def make_repo(tmp_path: Path, new_master: dict[str, str]) -> tuple[Path, str, str]:
    """A repository with releases v1 and v2, and a master on each.

    The old master patches ``src/a.c`` and regenerates ``configure``; the new
    master, on v2, has the files in ``new_master``.
    """
    repo = tmp_path / "repo"
    repo.mkdir()
    git(repo, "init", "-q", "-b", "vendor")
    commit(repo, {"src/a.c": "a1\n", "src/b.c": "b1\n", "configure": "c1\n"}, "v1")
    git(repo, "tag", "v1")
    git(repo, "switch", "-q", "-c", "old")
    old = commit(repo, {"src/a.c": "a1 patched\n", "configure": "c1 regen\n"}, "patch")
    git(repo, "switch", "-q", "vendor")
    commit(repo, {"src/a.c": "a2\n", "src/b.c": "b2\n", "configure": "c2\n"}, "v2")
    git(repo, "tag", "v2")
    git(repo, "switch", "-q", "-c", "new")
    new = (
        commit(repo, new_master, "new master")
        if new_master
        else git(repo, "rev-parse", "HEAD")
    )
    return repo, old, new


def upstream(tmp_path: Path, text: str) -> Path:
    path = tmp_path / "UPSTREAM.md"
    path.write_text(text)
    return path


def check(repo: Path, old: str, new: str, notes: Path) -> list[str]:
    return carried.problems(repo, "v1", old, "v2", new, notes, "Pkg")


def test_patch_not_carried_is_reported(tmp_path: Path) -> None:
    repo, old, new = make_repo(tmp_path, {})
    notes = upstream(tmp_path, "## Pkg\n\n- `src/a.c`: *kept*, a fix.\n")
    found = check(repo, old, new, notes)
    assert any("src/a.c" in p and "not carried" in p for p in found)


def test_patch_carried_is_accepted(tmp_path: Path) -> None:
    repo, old, new = make_repo(tmp_path, {"src/a.c": "a2 patched\n"})
    notes = upstream(tmp_path, "## Pkg\n\n- `src/a.c`: *kept*, a fix.\n")
    assert check(repo, old, new, notes) == []


def test_dropped_patch_is_accepted(tmp_path: Path) -> None:
    repo, old, new = make_repo(tmp_path, {})
    for ruling in ("dropped", "replaced"):
        notes = upstream(
            tmp_path, f"## Pkg\n\n- `src/a.c`: *{ruling}*, upstream does it.\n"
        )
        assert check(repo, old, new, notes) == []


def test_dropped_patch_still_on_master_is_reported(tmp_path: Path) -> None:
    repo, old, new = make_repo(tmp_path, {"src/a.c": "a2 patched\n"})
    notes = upstream(tmp_path, "## Pkg\n\n- `src/a.c`: *dropped*, upstream does it.\n")
    found = check(repo, old, new, notes)
    assert any("src/a.c" in p and "still changed" in p for p in found)


def test_change_without_ruling_is_reported(tmp_path: Path) -> None:
    repo, old, new = make_repo(
        tmp_path, {"src/a.c": "a2 patched\n", "src/b.c": "b2 new\n"}
    )
    notes = upstream(tmp_path, "## Pkg\n\n- `src/a.c`: *kept*, a fix.\n")
    found = check(repo, old, new, notes)
    assert any("src/b.c" in p and "no ruling" in p for p in found)


def test_rulings_of_another_package_do_not_count(tmp_path: Path) -> None:
    repo, old, new = make_repo(tmp_path, {})
    notes = upstream(
        tmp_path,
        "## Other\n\n- `src/a.c`: *dropped*, elsewhere.\n\n## Pkg\n\nNothing.\n",
    )
    found = check(repo, old, new, notes)
    assert any("src/a.c" in p for p in found)


def test_generated_configure_is_never_reported(tmp_path: Path) -> None:
    repo, old, new = make_repo(tmp_path, {"src/a.c": "a2 patched\n"})
    notes = upstream(tmp_path, "## Pkg\n\n- `src/a.c`: *kept*, a fix.\n")
    assert not any("configure" in p for p in check(repo, old, new, notes))


def test_main_exit_status(tmp_path: Path) -> None:
    repo, old, new = make_repo(tmp_path, {})
    notes = upstream(tmp_path, "## Pkg\n\n- `src/a.c`: *kept*, a fix.\n")
    args = [
        str(repo),
        "v1",
        old,
        "v2",
        new,
        "--upstream",
        str(notes),
        "--package",
        "Pkg",
    ]
    assert carried.main(args) == 1


def test_one_ruling_covers_several_files(tmp_path: Path) -> None:
    repo, old, new = make_repo(
        tmp_path, {"src/a.c": "a2 patched\n", "src/b.c": "b2 new\n"}
    )
    notes = upstream(tmp_path, "## Pkg\n\n  - `src/a.c`, `src/b.c`: *kept*, fixes.\n")
    assert check(repo, old, new, notes) == []
