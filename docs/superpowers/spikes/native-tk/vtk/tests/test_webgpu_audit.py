"""Tests of webgpu_audit on a small made-up gaia3d and VTK tree."""

from __future__ import annotations

from pathlib import Path

import webgpu_audit


def make_tree(tmp_path: Path) -> tuple[Path, Path]:
    gaia3d = tmp_path / "gaia3d"
    (gaia3d / "library").mkdir(parents=True)
    (gaia3d / "generic").mkdir()
    (gaia3d / "library" / "Scene.tcl").write_text(
        "set a [vtkActor new]\nset v [vtkVolume new]\nvtkActor another\nvtkSmartVolumeMapper m\n"
    )
    (gaia3d / "generic" / "helper.C").write_text(
        "#include <vtkActor.h>\nvtkImageData *d;\n"
    )

    vtk = tmp_path / "vtk"
    gl = vtk / "Rendering" / "OpenGL2"
    gl.mkdir(parents=True)
    (gl / "CMakeLists.txt").write_text(
        "set(opengl_overrides\n  Actor)\n"
        "foreach (opengl_override IN LISTS opengl_overrides)\n"
        '  vtk_object_factory_declare(\n    BASE "vtk${opengl_override}"\n'
        '    OVERRIDE "vtkOpenGL${opengl_override}")\nendforeach ()\n'
        "if (SOMETHING)\n  vtk_object_factory_declare(\n    BASE vtkVolume\n"
        "    OVERRIDE vtkOpenGLVolume)\nendif ()\n"
    )
    vol = vtk / "Rendering" / "VolumeOpenGL2"
    vol.mkdir(parents=True)
    (vol / "CMakeLists.txt").write_text("set(classes\n  vtkSmartVolumeMapper)\n")
    (vol / "vtkSmartVolumeMapper.h").write_text("class vtkSmartVolumeMapper;\n")
    wg = vtk / "Rendering" / "WebGPU"
    wg.mkdir(parents=True)
    (wg / "CMakeLists.txt").write_text(
        "set(webgpu_overrides\n  Actor\n)\n"
        "foreach(webgpu_override IN LISTS webgpu_overrides)\n"
        '  vtk_object_factory_declare(\n    BASE "vtk${webgpu_override}"\n'
        '    OVERRIDE "vtkWebGPU${webgpu_override}")\nendforeach()\n'
    )
    return gaia3d, vtk


def test_uses_counts_tcl_and_generic(tmp_path: Path) -> None:
    gaia3d, _ = make_tree(tmp_path)
    uses = webgpu_audit.class_uses(gaia3d)
    assert uses == {
        "vtkActor": 3,
        "vtkVolume": 1,
        "vtkSmartVolumeMapper": 1,
        "vtkImageData": 1,
    }


def test_factory_overrides_follow_foreach_and_if(tmp_path: Path) -> None:
    _, vtk = make_tree(tmp_path)
    text = (vtk / "Rendering" / "OpenGL2" / "CMakeLists.txt").read_text()
    assert webgpu_audit.factory_bases(text) == {"vtkActor", "vtkVolume"}


def test_rows(tmp_path: Path) -> None:
    gaia3d, vtk = make_tree(tmp_path)
    rows = {r.name: r for r in webgpu_audit.audit(gaia3d, vtk)}
    assert (rows["vtkActor"].backend, rows["vtkActor"].webgpu) == (True, True)
    assert (rows["vtkVolume"].backend, rows["vtkVolume"].webgpu) == (True, False)
    assert (
        rows["vtkSmartVolumeMapper"].backend,
        rows["vtkSmartVolumeMapper"].webgpu,
    ) == (
        True,
        False,
    )
    assert (rows["vtkImageData"].backend, rows["vtkImageData"].webgpu) == (False, None)
    assert rows["vtkActor"].uses == 3


def test_table_is_markdown(tmp_path: Path) -> None:
    gaia3d, vtk = make_tree(tmp_path)
    table = webgpu_audit.render(webgpu_audit.audit(gaia3d, vtk))
    lines = table.splitlines()
    assert lines[0] == "| Class | Uses | Backend-dependent | WebGPU |"
    assert "| `vtkVolume` | 1 | yes | no |" in lines
    assert "| `vtkImageData` | 1 | no | – |" in lines
