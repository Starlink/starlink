"""Tests of check_stack.py against fake installations."""

from __future__ import annotations

import json
import os
from pathlib import Path

import check_stack
import pytest


def fake_prefix(tmp_path: Path, result: dict[str, object]) -> Path:
    """An installation whose Tcl interpreters all print ``result``."""
    prefix = tmp_path / "prefix"
    (prefix / "bin").mkdir(parents=True)
    line = check_stack.MARKER + json.dumps(result)
    for name in ("tclsh8.6", "wish8.6"):
        script = prefix / "bin" / name
        script.write_text(f"#!/bin/sh\ncat <<'EOF'\nstartup noise\n{line}\nEOF\n")
        script.chmod(0o755)
    return prefix


def run(
    prefix: Path, tmp_path: Path, *extra: str
) -> tuple[int, dict[str, dict[str, object]]]:
    out = tmp_path / "out.json"
    status = check_stack.main(["--prefix", str(prefix), "--out", str(out), *extra])
    return status, json.loads(out.read_text())


def test_check_fails_outside_prefix(tmp_path: Path) -> None:
    result = {"ok": True, "detail": "", "loaded_from": ["/elsewhere/lib/tcl8.6"]}
    prefix = fake_prefix(tmp_path, result)
    status, out = run(prefix, tmp_path, "--only", "tcl")
    assert status == 1
    assert out["tcl"]["status"] == "fail"
    assert "outside" in str(out["tcl"]["detail"])


def test_check_passes_inside_prefix(tmp_path: Path) -> None:
    prefix = tmp_path / "prefix"
    result = {"ok": True, "detail": "", "loaded_from": [str(prefix / "lib" / "tcl8.6")]}
    fake_prefix(tmp_path, result)
    status, out = run(prefix, tmp_path, "--only", "tcl")
    assert status == 0
    assert out["tcl"]["status"] == "pass"


def test_versions_one_each(tmp_path: Path) -> None:
    prefix = tmp_path / "prefix"
    result = {
        "ok": True,
        "detail": "8.6.13",
        "loaded_from": [str(prefix / "lib")],
        "versions": {"tdom": ["0.8.3", "0.9.6"], "Itcl": ["4.2.3"]},
    }
    fake_prefix(tmp_path, result)
    status, out = run(prefix, tmp_path, "--only", "versions")
    assert status == 1
    assert out["versions"]["status"] == "fail"
    assert "tdom" in str(out["versions"]["detail"])
    assert "Itcl" not in str(out["versions"]["detail"])


def test_expect_accepts_known_failure(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    prefix = tmp_path / "prefix"
    result = {"ok": False, "detail": "broken", "loaded_from": [str(prefix / "lib")]}
    fake_prefix(tmp_path, result)
    expect = tmp_path / "expect.json"
    expect.write_text(json.dumps({"tcl": {"status": "fail", "detail": "broken"}}))
    status, out = run(prefix, tmp_path, "--only", "tcl", "--expect", str(expect))
    assert status == 0
    assert out["tcl"]["status"] == "fail"
    assert "tcl fail (expected)" in capsys.readouterr().out


def test_unknown_check_is_refused(tmp_path: Path) -> None:
    prefix = fake_prefix(tmp_path, {"ok": True, "detail": "", "loaded_from": []})
    with pytest.raises(SystemExit):
        run(prefix, tmp_path, "--only", "nosuch")


def test_env_is_clean(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> None:
    for name in (
        "TCLLIBPATH",
        "TCL_LIBRARY",
        "TK_LIBRARY",
        "LD_LIBRARY_PATH",
        "STARLINK",
    ):
        monkeypatch.setenv(name, "/somewhere/else")
    prefix = tmp_path / "prefix"
    env = check_stack.clean_env(prefix, tmp_path / "work")
    for name in (
        "TCLLIBPATH",
        "TCL_LIBRARY",
        "TK_LIBRARY",
        "LD_LIBRARY_PATH",
        "STARLINK",
    ):
        assert name not in env
    assert env["PATH"].split(os.pathsep)[0] == str(prefix / "bin")
    assert env["STARLINK_DIR"] == str(prefix)
    assert Path(env["HOME"]).is_relative_to(tmp_path / "work")


def test_env_uses_the_prefix_profile(tmp_path: Path) -> None:
    prefix = tmp_path / "prefix"
    (prefix / "etc").mkdir(parents=True)
    (prefix / "etc" / "profile").write_text(
        'export KAPPA_DIR="$STARLINK_DIR/bin/kappa"\n'
        'export LD_LIBRARY_PATH="$STARLINK_DIR/lib"\n'
        'export PATH="$PATH:$STARLINK_DIR/starjava/bin"\n'
    )
    env = check_stack.clean_env(prefix, tmp_path / "work")
    assert env["KAPPA_DIR"] == str(prefix / "bin" / "kappa")
    assert env["LD_LIBRARY_PATH"] == str(prefix / "lib")
    path = env["PATH"].split(os.pathsep)
    assert path[0] == str(prefix / "bin")
    assert str(prefix / "starjava" / "bin") in path


def test_profile_library_path_outside_prefix_is_dropped(tmp_path: Path) -> None:
    prefix = tmp_path / "prefix"
    (prefix / "etc").mkdir(parents=True)
    (prefix / "etc" / "profile").write_text(
        'export LD_LIBRARY_PATH="$STARLINK_DIR/lib:/elsewhere/lib"\n'
    )
    env = check_stack.clean_env(prefix, tmp_path / "work")
    assert env["LD_LIBRARY_PATH"] == str(prefix / "lib")
