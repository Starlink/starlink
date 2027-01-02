"""List the VTK classes gaia3d uses and whether VTK's WebGPU backend has them.

Usage: webgpu_audit.py --gaia3d DIR --vtk-src DIR

A class is backend-dependent when one of VTK's OpenGL2 modules
(Rendering/OpenGL2, Rendering/VolumeOpenGL2) overrides it through the object
factory, or when it is defined only in those modules.  A backend-dependent
class has WebGPU support when Rendering/WebGPU overrides it too, or defines a
class of the same name.

The object factory overrides are read from the modules' CMakeLists.txt: the
vtk_object_factory_declare(BASE ... OVERRIDE ...) calls, with set(),
list(APPEND) and foreach(... IN LISTS ...) followed so that the usual
BASE "vtk${name}" loops are expanded.  Conditions are not evaluated: every
branch of an if() is read, so an override made on any platform counts.

The result is a Markdown table on standard output.
"""

from __future__ import annotations

import argparse
import re
import sys
from collections import Counter
from dataclasses import dataclass
from pathlib import Path

CLASS = re.compile(r"\bvtk[A-Z]\w+")
COMMAND = re.compile(r"(\w+)\s*\(((?:[^()]|\([^()]*\))*)\)", re.S)
ARGUMENT = re.compile(r'"([^"]*)"|(\S+)')
VARIABLE = re.compile(r"\$\{(\w+)\}")
OPENGL_MODULES = ("Rendering/OpenGL2", "Rendering/VolumeOpenGL2")
WEBGPU_MODULE = "Rendering/WebGPU"


@dataclass(frozen=True)
class Row:
    """One line of the table; ``webgpu`` is None for classes that do not depend on the backend."""

    name: str
    uses: int
    backend: bool
    webgpu: bool | None


def class_uses(gaia3d: Path) -> dict[str, int]:
    """Count each ``vtkName`` in gaia3d's Tcl library and its C/C++ sources."""
    counts: Counter[str] = Counter()
    files = sorted((gaia3d / "library").glob("*.tcl")) + sorted(
        p for p in (gaia3d / "generic").glob("*") if p.is_file()
    )
    for path in files:
        counts.update(CLASS.findall(path.read_text(errors="replace")))
    return dict(counts)


def strip_comments(text: str) -> str:
    """Remove CMake line comments, leaving quoted strings alone."""
    out = []
    for line in text.splitlines():
        quoted = False
        for i, ch in enumerate(line):
            if ch == '"':
                quoted = not quoted
            elif ch == "#" and not quoted:
                line = line[:i]
                break
        out.append(line)
    return "\n".join(out)


def parse(text: str) -> list[tuple[str, list[str]]]:
    """The commands of a CMake file, as (lower-case name, arguments)."""
    commands = []
    for match in COMMAND.finditer(strip_comments(text)):
        args = [q if u == "" else u for q, u in ARGUMENT.findall(match.group(2))]
        commands.append((match.group(1).lower(), args))
    return commands


def substitute(value: str, variables: dict[str, list[str]]) -> str:
    """Replace ``${name}`` with the variable's value, where it is known."""

    def replace(m: re.Match[str]) -> str:
        name = m.group(1)
        return ";".join(variables[name]) if name in variables else m.group(0)

    return VARIABLE.sub(replace, value)


def run(
    commands: list[tuple[str, list[str]]],
    variables: dict[str, list[str]],
    bases: set[str],
) -> None:
    """Follow set, list(APPEND), foreach and vtk_object_factory_declare."""
    i = 0
    while i < len(commands):
        name, raw = commands[i]
        args = [substitute(a, variables) for a in raw]
        if name == "foreach":
            depth, j = 1, i + 1
            while j < len(commands) and depth:
                if commands[j][0] == "foreach":
                    depth += 1
                elif commands[j][0] == "endforeach":
                    depth -= 1
                j += 1
            body = commands[i + 1 : j - 1]
            var = args[0]
            if len(args) > 2 and args[1] == "IN" and args[2] == "LISTS":
                items = [
                    v for listname in args[3:] for v in variables.get(listname, [])
                ]
            elif len(args) > 2 and args[1] == "IN" and args[2] == "ITEMS":
                items = args[3:]
            else:
                items = args[1:]
            for item in items:
                variables[var] = [item]
                run(body, variables, bases)
            variables.pop(var, None)
            i = j
            continue
        if name == "set" and args:
            values = [a for a in args[1:] if a not in ("PARENT_SCOPE", "CACHE")]
            variables[args[0]] = [v for a in values for v in a.split(";") if v]
        elif name == "list" and len(args) >= 2 and args[0] == "APPEND":
            variables.setdefault(args[1], []).extend(args[2:])
        elif name == "vtk_object_factory_declare" and "BASE" in args:
            base = args[args.index("BASE") + 1]
            if not VARIABLE.search(base):
                bases.add(base)
        i += 1


def factory_bases(text: str) -> set[str]:
    """The BASE classes of the object factory overrides declared in a CMakeLists.txt."""
    bases: set[str] = set()
    run(parse(text), {}, bases)
    return bases


def module_overrides(module: Path) -> set[str]:
    path = module / "CMakeLists.txt"
    return factory_bases(path.read_text()) if path.exists() else set()


def module_classes(module: Path) -> set[str]:
    """The classes a module defines, one header per class."""
    return {p.stem for p in module.rglob("vtk*.h")}


def audit(gaia3d: Path, vtk_src: Path) -> list[Row]:
    """One row for each VTK class gaia3d uses, most used first."""
    opengl: set[str] = set()
    for module in OPENGL_MODULES:
        opengl |= module_overrides(vtk_src / module) | module_classes(vtk_src / module)
    webgpu_dir = vtk_src / WEBGPU_MODULE
    webgpu = module_overrides(webgpu_dir) | module_classes(webgpu_dir)
    rows = []
    for name, uses in class_uses(gaia3d).items():
        backend = name in opengl
        rows.append(Row(name, uses, backend, (name in webgpu) if backend else None))
    return sorted(rows, key=lambda r: (not r.backend, -r.uses, r.name))


def render(rows: list[Row]) -> str:
    lines = ["| Class | Uses | Backend-dependent | WebGPU |", "|---|---:|---|---|"]
    for r in rows:
        webgpu = "–" if r.webgpu is None else ("yes" if r.webgpu else "no")
        lines.append(
            f"| `{r.name}` | {r.uses} | {'yes' if r.backend else 'no'} | {webgpu} |"
        )
    return "\n".join(lines)


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--gaia3d", type=Path, required=True)
    parser.add_argument("--vtk-src", type=Path, required=True)
    options = parser.parse_args(argv)
    print(render(audit(options.gaia3d, options.vtk_src)))
    return 0


if __name__ == "__main__":
    sys.exit(main())
