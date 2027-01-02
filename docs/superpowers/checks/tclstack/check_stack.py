#!/usr/bin/env python3
"""Check that a Starlink installation's Tcl/Tk stack and its programs work.

Each check runs a program of the installation given by ``--prefix`` in an
environment built only from that prefix, with a private HOME, ADAM_USER,
HDS_SCRATCH and AGI_USER, and under the caller's DISPLAY.  A check fails if
its own test fails or if any file it loaded lies outside the prefix.
"""

from __future__ import annotations

import argparse
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time
from collections.abc import Callable, Sequence
from dataclasses import dataclass, field
from pathlib import Path
from typing import Protocol

REPO = Path(__file__).resolve().parents[4]
sys.path.insert(0, str(REPO / "applications" / "gaia" / "benchmark"))

import run_bench  # noqa: E402

HERE = Path(__file__).resolve().parent
CHECKS_TCL = HERE / "checks.tcl"
BENCH = REPO / "applications" / "gaia" / "benchmark"
DEFAULT_DATA = Path("/sdf/data/rubin/user/timj/work/scratch/native-tk/data")
MARKER = "@@check "

# Caller variables passed on to the programs; everything else comes from
# the prefix.
PASSED_ON = ("DISPLAY", "XAUTHORITY", "USER", "LOGNAME", "TERM", "TMPDIR")

# Variables removed even when the prefix's profile sets them.
DROPPED = (
    "TCLLIBPATH",
    "TCL_LIBRARY",
    "TK_LIBRARY",
    "STARLINK",
    "WAYLAND_DISPLAY",
    "_",
)

SYSTEM_PATH = "/usr/local/bin:/usr/bin:/bin"

# Libraries whose resolution by the dynamic linker shows which installation
# a program uses.
TCL_LIBRARIES = re.compile(r"lib(tcl|tk|itcl|itk|tclx|tdom|tkimg|BLT|Img)[^/]*\.so")

PROGRAM_WAIT = 20
TIMEOUT = 180.0
GAIA_QUERY_FILE = (
    "[[lindex [skycat::SkyCat::get_skycat_images] 0] get_image] cget -file"
)
# Tcl run in GAIA that lists, one per line, its Tcl library, its program,
# its loaded shared libraries and the files behind every loaded package.
GAIA_QUERY_LOADED = (
    "set paths [list [info library] [info nameofexecutable]];"
    " if {[info exists ::tk_library]} {lappend paths $::tk_library};"
    " foreach l [info loaded] {lappend paths [lindex $l 0]};"
    " foreach pkg [package names] {"
    " set v [package provide $pkg];"
    " if {$v eq {}} continue;"
    ' foreach w [regexp -all -inline {/[^\\s"\\{\\}\\]\\[;]+} [package ifneeded $pkg $v]] {'
    " if {[file exists $w]} {lappend paths $w}}};"
    " join [lsort -unique $paths] \\n"
)


class Remote(Protocol):
    """A connection that runs Tcl in a running program."""

    def send(self, command: str) -> str: ...


@dataclass
class Result:
    ok: bool
    detail: str
    loaded_from: list[str] = field(default_factory=list)
    versions: dict[str, list[str]] = field(default_factory=dict)


@dataclass
class Context:
    prefix: Path
    work: Path
    env: dict[str, str]
    data: Path


#: The variables naming a directory of the work area, with its name there.
#: XDG_RUNTIME_DIR, with a session bus address that leads nowhere, keeps
#: the programs, and the libraries they use such as SDL, from reaching the
#: user's desktop session and starting its services.
PRIVATE_DIRECTORIES = (
    ("HOME", "home"),
    ("ADAM_USER", "adam"),
    ("HDS_SCRATCH", "scratch"),
    ("AGI_USER", "agi"),
    ("RTD_REMOTE_DIR", "home"),
    ("XDG_RUNTIME_DIR", "runtime"),
)


def clean_env(prefix: Path, work: Path) -> dict[str, str]:
    """The environment for running programs of ``prefix``.

    It is what the prefix's ``etc/profile`` sets up for a login that has
    only the variables in PASSED_ON, less the variables in DROPPED and the
    LD_LIBRARY_PATH directories outside the prefix, with the
    prefix's own directories first on PATH.
    """
    work.mkdir(parents=True, exist_ok=True)
    env = {name: os.environ[name] for name in PASSED_ON if name in os.environ}
    env.update(STARLINK_DIR=str(prefix), PATH=SYSTEM_PATH, LC_ALL="C")
    for name, sub in PRIVATE_DIRECTORIES:
        path = work / sub
        path.mkdir(exist_ok=True)
        env[name] = str(path)
    os.chmod(env["XDG_RUNTIME_DIR"], 0o700)
    env["DBUS_SESSION_BUS_ADDRESS"] = "unix:path=" + str(
        work / "runtime" / "no-session-bus"
    )
    profile = prefix / "etc" / "profile"
    if profile.exists():
        proc = subprocess.run(
            ["/bin/sh", "-c", f'. "{profile}" >/dev/null 2>&1; env -0'],
            env=env,
            capture_output=True,
            check=True,
        )
        private = {
            name: env[name]
            for name in [name for name, _ in PRIVATE_DIRECTORIES]
            + ["DBUS_SESSION_BUS_ADDRESS"]
        }
        env = dict(
            item.split("=", 1)
            for item in proc.stdout.decode(errors="replace").split("\0")
            if "=" in item
        )
        env.update(private)
    for name in DROPPED:
        env.pop(name, None)
    # Programs without a run path, such as RTD's tRtd, rely on the profile's
    # LD_LIBRARY_PATH; only its directories inside the prefix are kept.
    inside = [
        p
        for p in env.pop("LD_LIBRARY_PATH", "").split(os.pathsep)
        if p and not outside([p], prefix)
    ]
    if inside:
        env["LD_LIBRARY_PATH"] = os.pathsep.join(inside)
    first = [
        str(prefix / "bin"),
        str(prefix / "bin" / "startcl"),
        str(prefix / "buildsupport" / "bin"),
    ]
    rest = [
        p
        for p in env.get("PATH", SYSTEM_PATH).split(os.pathsep)
        if p and p not in first
    ]
    env["PATH"] = os.pathsep.join(first + rest)
    return env


def parse_report(text: str) -> Result:
    """The result in a report line of checks.tcl."""
    for line in reversed(text.splitlines()):
        if line.startswith(MARKER):
            raw = json.loads(line[len(MARKER) :])
            return Result(
                ok=bool(raw["ok"]),
                detail=str(raw["detail"]),
                loaded_from=[str(p) for p in raw["loaded_from"]],
                versions={
                    str(k): [str(v) for v in vs]
                    for k, vs in raw.get("versions", {}).items()
                },
            )
    tail = " | ".join(text.strip().splitlines()[-3:])
    return Result(False, f"no report; output ended: {tail}")


def run_process(
    command: Sequence[str],
    ctx: Context,
    timeout: float = TIMEOUT,
    env: dict[str, str] | None = None,
) -> tuple[int | None, str]:
    """Run ``command`` in a session of its own and return its status and output.

    The status is None if it was stopped at the timeout.
    """
    log = ctx.work / "output.log"
    with open(log, "wb") as out:
        proc = subprocess.Popen(
            list(command),
            env=ctx.env if env is None else env,
            cwd=ctx.work,
            stdin=subprocess.DEVNULL,
            stdout=out,
            stderr=subprocess.STDOUT,
            start_new_session=True,
        )
        try:
            status: int | None = proc.wait(timeout=timeout)
        except subprocess.TimeoutExpired:
            status = None
        run_bench.stop_app(proc)
    return status, log.read_text(errors="replace")


def tcl_check(ctx: Context, interpreter: str, name: str, *args: str) -> Result:
    command = [str(ctx.prefix / "bin" / interpreter), str(CHECKS_TCL), name, *args]
    _status, output = run_process(command, ctx)
    return parse_report(output)


def linked_libraries(ctx: Context, binary: Path) -> list[str]:
    """The Tcl/Tk libraries that the dynamic linker resolves for ``binary``."""
    env = dict(ctx.env, LD_LIBRARY_PATH=str(ctx.prefix / "lib"))
    proc = subprocess.run(["ldd", str(binary)], env=env, capture_output=True, text=True)
    paths = []
    for line in proc.stdout.splitlines():
        parts = line.split("=>")
        if len(parts) == 2 and TCL_LIBRARIES.search(parts[0]):
            path = parts[1].split("(")[0].strip()
            paths.append(path or parts[0].strip())
    return paths


def check_versions(ctx: Context) -> Result:
    tclsh = tcl_check(ctx, "tclsh8.6", "versions", "Itcl", "Tclx", "tdom")
    wish = tcl_check(ctx, "wish8.6", "versions", "Tk", "Itk", "Iwidgets", "Img", "BLT")
    versions = {**tclsh.versions, **wish.versions}
    ok = tclsh.ok and wish.ok
    detail = f"tclsh8.6 {tclsh.detail}; wish8.6 {wish.detail}"
    return Result(ok, detail, tclsh.loaded_from + wish.loaded_from, versions)


def simple(interpreter: str, name: str) -> Callable[[Context], Result]:
    def check(ctx: Context) -> Result:
        return tcl_check(ctx, interpreter, name)

    return check


def check_tkimg(ctx: Context) -> Result:
    return tcl_check(ctx, "wish8.6", "tkimg", str(ctx.work))


def check_adam(ctx: Context) -> Result:
    kappa_mon = ctx.prefix / "bin" / "kappa" / "kappa_mon"
    return tcl_check(ctx, "awish", "adam", str(kappa_mon), str(ctx.work / "ramp"))


def program(interpreter: str, script: str, *args: str) -> Callable[[Context], Result]:
    def check(ctx: Context) -> Result:
        path = ctx.prefix / "bin" / script
        return tcl_check(
            ctx, interpreter, "program", str(path), str(PROGRAM_WAIT), *args
        )

    return check


def script_wrapper(ctx: Context, package: str, script: str) -> Path:
    """A package directory whose ``script`` runs through checks.tcl.

    ADAM tasks such as Polka and CCDALIGN find their Tcl scripts through the
    package's ``*_DIR`` variable, and their other files relative to it, such
    as ``$POLPACK_DIR/../../help``.  The directory returned is in a copy of
    the prefix's layout made of links to the real files, except that its
    ``script`` keeps the real one's leading comment lines, with the lines
    they continue (which may start it with ``exec``), then runs the real one
    under checks.tcl's ``program`` check, which writes its report to the file
    named by CHECK_REPORT.
    """
    root = ctx.work / "prefix"
    wrapper = root / "bin" / package
    wrapper.mkdir(parents=True)
    for path in ctx.prefix.iterdir():
        if path.name != "bin":
            (root / path.name).symlink_to(path)
    for path in (ctx.prefix / "bin").iterdir():
        if path.name != package:
            (root / "bin" / path.name).symlink_to(path)
    real = ctx.prefix / "bin" / package
    for path in real.iterdir():
        if path.name != script:
            (wrapper / path.name).symlink_to(path)
    header = []
    continued = False
    for line in (real / script).read_text().splitlines():
        if not (line.startswith("#") or continued):
            break
        header.append(line)
        continued = line.endswith("\\")
    program_args = f"[list program {real / script} {PROGRAM_WAIT}]"
    (wrapper / script).write_text(
        "\n".join(header)
        + "\n"
        + "if {![info exists argv]} { set argv {} }\n"
        + f"set argv [concat {program_args} $argv]\n"
        + "set argc [llength $argv]\n"
        + f"source {CHECKS_TCL}\n"
    )
    (wrapper / script).chmod(0o755)
    return wrapper


def make_ramp(ctx: Context, name: str = "ramp") -> tuple[Path | None, str]:
    """An 8 by 8 NDF made by KAPPA's CREFRAME, or None and the error.

    It has a POLPACK extension with an analyser angle, ANLANG, as POLIMP
    gives a single-beam image.
    """
    ramp = ctx.work / name
    kappa = ctx.prefix / "bin" / "kappa"
    commands = [
        [
            str(kappa / "creframe"),
            "mode=rl",
            "low=0",
            "high=63",
            "dirn=1",
            "lbound=[1,1]",
            "ubound=[8,8]",
            f"out={ramp}",
        ],
        [
            str(kappa / "setext"),
            f"ndf={ramp}",
            "xname=POLPACK",
            "xtype=POLPACK",
            "option=put",
            "cname=ANLANG",
            "ctype=_REAL",
            "shape=0",
            "cvalue=0.0",
            "noloop",
        ],
    ]
    for command in commands:
        status, output = run_process(command, ctx, timeout=60)
        if status != 0 or not ramp.with_suffix(".sdf").exists():
            name = Path(command[0]).name
            return None, f"{name} failed: {output.strip()[-200:]}"
    return ramp, ""


def wrapped_task(
    ctx: Context, package: str, script: str, task: str, *params: str
) -> Result:
    """Run the ADAM task ``task`` of ``package`` with its ``script`` wrapped."""
    report = ctx.work / f"{task}-report"
    env = dict(
        ctx.env,
        CHECK_REPORT=str(report),
        **{f"{package.upper()}_DIR": str(script_wrapper(ctx, package, script))},
    )
    command = [str(ctx.prefix / "bin" / package / task), *params]
    _status, output = run_process(command, ctx, timeout=PROGRAM_WAIT + 60, env=env)
    if not report.exists():
        tail = " | ".join(output.strip().splitlines()[-3:])
        return Result(False, f"no report from {script}; output ended: {tail}")
    return parse_report(report.read_text())


def check_polka(ctx: Context) -> Result:
    ramp, error = make_ramp(ctx)
    if ramp is None:
        return Result(False, error)
    out = ctx.work / "out"
    return wrapped_task(
        ctx,
        "polpack",
        "Polka.tcl",
        "polka",
        f"in={ramp}",
        f"out={out}",
        f"out_s={out}_s",
        "dualbeam=false",
        "starthelp=false",
        "accept",
    )


def check_ccdalign(ctx: Context) -> Result:
    names = []
    for name in ("ramp1", "ramp2"):
        ramp, error = make_ramp(ctx, name)
        if ramp is None:
            return Result(False, error)
        names.append(str(ramp))
    listing = ctx.work / "ndfs.lis"
    listing.write_text("\n".join(names) + "\n")
    return wrapped_task(
        ctx, "ccdpack", "ccdalign.tcl", "ccdalign", f"in=^{listing}", "accept"
    )


def gaia_libraries(ctx: Context) -> list[str]:
    return [str(ctx.prefix / "bin" / "gaia" / "gaia.sh")] + linked_libraries(
        ctx, ctx.prefix / "bin" / "gaia" / "gaia_wish"
    )


def gaia_loaded_from(remote: Remote) -> list[str]:
    """Where a running GAIA's Tcl library, program and packages came from."""
    return [line for line in remote.send(GAIA_QUERY_LOADED).splitlines() if line]


def check_gaia(ctx: Context) -> Result:
    command = [
        sys.executable,
        str(BENCH / "run_bench.py"),
        "--app",
        "gaia",
        "--quick",
        "--data",
        str(ctx.data),
        "--sets",
        "quick-f32,quick-cube",
        "--label",
        "check",
        "--out",
        str(ctx.work / "bench.jsonl"),
        "--prefix",
        str(ctx.prefix),
        "--timeout",
        "600",
    ]
    status, output = run_process(command, ctx, timeout=700)
    tail = " | ".join(output.strip().splitlines()[-2:])
    return Result(
        status == 0, f"run_bench status {status}: {tail}", gaia_libraries(ctx)
    )


def check_gaiadisp(ctx: Context) -> Result:
    image = ctx.data / "quick-f32.fits"
    gaia = run_bench.start_app(
        [str(ctx.prefix / "bin" / "gaia" / "gaia.sh")], ctx.env, ctx.work
    )
    try:
        deadline = time.monotonic() + run_bench.REMOTE_WAIT
        remote = run_bench.RtdRemote(Path(ctx.env["RTD_REMOTE_DIR"]), deadline, gaia)
        try:
            status, output = run_process(
                [str(ctx.prefix / "bin" / "gaia" / "gaiadisp.sh"), str(image)],
                ctx,
                timeout=120,
            )
            if status != 0:
                return Result(
                    False, f"gaiadisp status {status}: {output.strip()[-200:]}"
                )
            shown = ""
            deadline = time.monotonic() + 60
            while time.monotonic() < deadline:
                shown = remote.send(GAIA_QUERY_FILE)
                if Path(shown).name == image.name:
                    return Result(
                        True,
                        f"GAIA shows {shown}",
                        gaia_libraries(ctx) + gaia_loaded_from(remote),
                    )
                time.sleep(1)
            return Result(
                False, f"GAIA shows {shown!r}, not {image}", gaia_libraries(ctx)
            )
        finally:
            remote.close()
    except (OSError, RuntimeError, TimeoutError) as exc:
        return Result(False, str(exc))
    finally:
        run_bench.stop_app(gaia)


def check_gaia3d(ctx: Context) -> Result:
    env = dict(
        ctx.env,
        TCL_LIBRARY=str(ctx.prefix / "lib" / "tcl8.6"),
        LD_LIBRARY_PATH=str(ctx.prefix / "lib"),
    )
    command = [
        str(ctx.prefix / "bin" / "gaia" / "gaia_wish"),
        str(CHECKS_TCL),
        "gaia3d",
    ]
    _status, output = run_process(command, ctx, env=env)
    return parse_report(output)


def check_camera(ctx: Context) -> Result:
    command = [
        sys.executable,
        str(BENCH / "camera_check.py"),
        "--prefix",
        str(ctx.prefix),
    ]
    status, output = run_process(command, ctx)
    last = output.strip().splitlines()[-1:] or [""]
    return Result(status == 0 and "PASS" in last[0], last[0], gaia_libraries(ctx))


CHECKS: dict[str, Callable[[Context], Result]] = {
    "versions": check_versions,
    "tcl": simple("tclsh8.6", "tcl"),
    "tk": simple("wish8.6", "tk"),
    "itcl": simple("wish8.6", "itcl"),
    "iwidgets": simple("wish8.6", "iwidgets"),
    "tclx": simple("tclsh8.6", "tclx"),
    "tdom": simple("tclsh8.6", "tdom"),
    "tkimg": check_tkimg,
    "blt": simple("bltwish", "blt"),
    "adam": check_adam,
    "lutedit": program("awish", "kappa/lutedit.tcl"),
    "stardemo": program("awish", "kappa/stardemo.tcl", "-nopaging"),
    "polka": check_polka,
    "ccdalign": check_ccdalign,
    "gaia": check_gaia,
    "gaiadisp": check_gaiadisp,
    "gaia3d": check_gaia3d,
    "camera": check_camera,
}


def outside(paths: Sequence[str], prefix: Path) -> list[str]:
    """The paths in ``paths`` that are not inside ``prefix``."""
    roots = {str(prefix), os.path.realpath(prefix)}
    bad = []
    for path in paths:
        if not path:
            continue
        candidates = {path, os.path.realpath(path)}
        if not any(c == r or c.startswith(r + "/") for c in candidates for r in roots):
            bad.append(path)
    return bad


def evaluate(name: str, result: Result, prefix: Path) -> tuple[str, str]:
    """The status and detail of a check from its result."""
    problems = []
    if not result.ok:
        problems.append(result.detail)
    bad = outside(result.loaded_from, prefix)
    if bad:
        problems.append("loaded from outside the prefix: " + ", ".join(bad))
    if name == "versions":
        several = {pkg: vs for pkg, vs in result.versions.items() if len(vs) != 1}
        if several:
            problems.append(
                "not exactly one version: "
                + ", ".join(
                    f"{pkg} {' '.join(vs) or 'none'}"
                    for pkg, vs in sorted(several.items())
                )
            )
    if problems:
        return "fail", "; ".join(problems)
    return "pass", result.detail


def run_check(name: str, prefix: Path, data: Path) -> dict[str, object]:
    with tempfile.TemporaryDirectory(prefix=f"check-{name}-") as tmp:
        work = Path(tmp)
        ctx = Context(prefix, work, clean_env(prefix, work), data)
        try:
            result = CHECKS[name](ctx)
        except Exception as exc:  # A check that breaks is a failed check.
            result = Result(False, f"{type(exc).__name__}: {exc}")
        # Evaluated before the work area goes, since the paths a program
        # was loaded from may lead into the prefix through links there.
        status, detail = evaluate(name, result, prefix)
        shutil.rmtree(work, ignore_errors=True)
    return {"status": status, "detail": detail, "loaded_from": result.loaded_from}


def main(argv: Sequence[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument(
        "--prefix", type=Path, required=True, help="Starlink installation"
    )
    parser.add_argument(
        "--out", type=Path, required=True, help="JSON file of the results"
    )
    parser.add_argument("--only", help="comma-separated names of the checks to run")
    parser.add_argument("--expect", type=Path, help="results whose failures are known")
    parser.add_argument(
        "--data",
        type=Path,
        default=DEFAULT_DATA,
        help="directory of make_data.py's data sets",
    )
    args = parser.parse_args(argv)
    names = list(CHECKS)
    if args.only:
        names = args.only.split(",")
        unknown = [n for n in names if n not in CHECKS]
        if unknown:
            parser.error(f"unknown checks: {', '.join(unknown)}")
    expected: dict[str, dict[str, object]] = {}
    if args.expect:
        expected = json.loads(args.expect.read_text())
    before = run_bench.ipc_ids()
    results: dict[str, dict[str, object]] = {}
    failed = False
    try:
        for name in names:
            results[name] = run_check(name, args.prefix, args.data)
            status = results[name]["status"]
            note = ""
            if status == "fail":
                if expected.get(name, {}).get("status") == "fail":
                    note = " (expected)"
                else:
                    failed = True
            print(f"{name} {status}{note} {results[name]['detail']}", flush=True)
    finally:
        run_bench.remove_ipc(run_bench.ipc_ids() - before)
        args.out.write_text(json.dumps(results, indent=2) + "\n")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
