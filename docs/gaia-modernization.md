# GAIA modernization: outdated and abandoned dependencies

GAIA (and the skycat/rtd code it builds on) depends on a set of Tcl/Tk extensions and third-party packages, many of which are no longer maintained upstream.
Several of them now block routine modernization: BLT will not compile as C23 (the default for gcc 15 and later), and the Tcl-level SOAP/XML-RPC code is roughly 20 years old.
This issue lists each dependency, how GAIA uses it, and what replacing or updating it would involve.

Usage counts below cover `applications/gaia`, `thirdparty/eso/skycat/skycat` and `applications/ccdpack` (which also uses BLT).

## Summary

| Dependency | Version in tree | Upstream status | Used for | Proposed action | Effort |
|---|---|---|---|---|---|
| BLT (wizeblt) | 2.4z-based fork | Abandoned; our fork is effectively upstream | `blttable`, `busy`, `vector`, `graph`, `winop`, `bgexec`, `kill` | Replace with tkblt + Tk built-ins | Medium–large |
| TclSOAP (in `tcllibs`) | 1.6.8 | Abandoned | SAMP / XML-RPC, VO SOAP calls | Replace with a small XML-RPC layer on tdom + `http` | Medium |
| tcllib (in `tcllibs`) | 1.8 | Maintained (2.0) | `httpd`, `uri`, `log`, `ncgi`, `ftp` | Update to current tcllib | Small–medium |
| tclhttpd (in `tcllibs`) | 3.5.1 | Inactive | HTTP server pieces | Check whether still needed after the tcllib update | Small |
| TclXML / TclDOM (in `tcllibs`) | 3.1 / 3.0 | Abandoned | Apparently unused by GAIA's Tcl code (see below) | Confirm and drop | Small |
| iwidgets | 4.1.1 | Unmaintained | 60 widget uses | Move to ttk widgets | Medium–large |
| itk | 4.1.0 | Minimal maintenance | Needed by iwidgets and GAIA's megawidgets | Keep for now; revisit after iwidgets | — |
| itcl | 4.2.3 | Maintained (ships with Tcl) | Object system | Keep | — |
| tdom | 0.8.3 | Maintained (0.9.x) | XML parsing in Tcl | Update | Small |
| TclX | 8.4.1 | Maintained again (8.6.x) | Misc commands, `kill` | Update | Small |
| VTK | 6.1.0 + local patches | Maintained, but Tcl support ended with 7.1 | gaia3d (3D cube viewer) | Update to 7.1.1, the last release with Tcl wrapping (details below) | Medium–large |
| Mesa | 7.0.1 | Maintained, but this version dates from 2007 | OpenGL for VTK | Update alongside VTK if the OpenGL2 backend is used | Medium |
| CMake (bundled with VTK) | 3.0.2 | Maintained | Building VTK | Update alongside VTK | Small |
| skycat / rtd / tclutil / cat | 3.1.2 | Abandoned by ESO | Image display core | Already ours; carries the same BLT/iwidgets work | — |
| Tcl/Tk | 8.6.13 | Maintained | — | Update to the latest 8.6 release (and build Tk Aqua on macOS); Tcl/Tk 9 is a separate, later project | Small |

## BLT

BLT is the only dependency that currently blocks C23: autoconf 2.73 compiles it with `-std=gnu23`, and its roughly 2,100 K&R-style function definitions (plus macro-generated definitions, `()` declarations and varargs code) do not compile in that mode.
gcc 15 and later default to C23, so BLT will fail there even with its current configure script.
Original BLT stopped at 2.4z (around 2002), and the wizeblt fork we track has been inactive for more than a decade.

The maintained descendant is [tkblt](https://github.com/wjoye/tkblt), kept by the SAOImage DS9 developers for Tcl/Tk 8.6 and later.
It provides only the graph and vector widgets.

### What GAIA, skycat and ccdpack use

| BLT feature | Uses | Where | Replacement |
|---|---|---|---|
| `blt::blttable` (table geometry manager) | 129 | gaia, skycat | Tk `grid`; not in tkblt, so every use needs rewriting |
| `blt::busy` (plus some unqualified `busy` via `namespace import blt::*`) | 103+ | gaia, skycat, ccdpack | `tk busy`, built into Tk 8.6; mostly a rename |
| `blt::vector` | 41 | gaia, skycat | tkblt |
| `blt::graph` and the graph helper procs (zoom stack, legend, crosshairs, closest point) | 9 + ~40 | gaia, skycat | tkblt, which ships an equivalent helper library |
| C API: `Blt_GetVector`, `Blt_ResetVector` | ~10 | skycat rtd (`tclutil/generic/Blt_GraphElement.c`) | tkblt's vector C API; check that the signatures match |
| `blt::winop quantize` | 2 | gaia image and cube-animation export | No Tk equivalent; needs a different approach to GIF colour reduction |
| `blt::winop warpto` | 1 | gaia demo | `event generate ... -warp 1` |
| `blt::bgexec` | 1 | gaia | `open |` pipe with `fileevent` |
| `blt::kill` | 2 | skycat batch | TclX `kill` (already a GAIA dependency) |
| `Blt_Init` | 1 | ccdpack's `ccdwish` | Load the package at run time, or drop it once ccdpack uses `tk busy` |

### Plan

- [ ] Replace `blt::busy` with `tk busy` in gaia, skycat and ccdpack.
- [ ] Rewrite `blttable` layouts with `grid`.
- [ ] Replace `winop`, `bgexec` and `kill`.
- [ ] Remove `namespace import -force blt::*` from `tclutil/library/TclutilInit.tcl` and qualify the remaining commands.
- [ ] Build tkblt as a new third-party component and move `graph`/`vector` (Tcl and C API) to it.
- [ ] Remove wizeblt from the tree.

After this, BLT no longer needs converting to modern C at all.

## tcllibs bundle

`thirdparty/tclsys/tcllibs` bundles old snapshots of tcllib 1.8, tclhttpd 3.5.1, TclXML 3.1, TclDOM 3.0 and TclSOAP 1.6.8.

- **TclSOAP** provides `SOAP::`, `XMLRPC` and `rpcvar`.
  GAIA uses XML-RPC for SAMP (`gaia/library/SampClient.tcl`, `gaia/library/GaiaXMLRPC.tcl`) and SOAP in the VO client code (`gaiavo/library`).
  SAMP interoperability with TOPCAT, Aladin and DS9 therefore depends on an abandoned package.
  A small XML-RPC client/server on top of tdom and Tcl's `http` package would replace it.
- **tcllib**: GAIA uses `httpd` (20 `package require`s), `uri`, `log`, `ncgi` and `ftp`.
  Current tcllib (2.0) provides these; check for API changes in `httpd` in particular.
- **TclXML / TclDOM**: the many `dom::` references in GAIA are in the xerces-c generated C++ VOTable classes, not TclDOM.
  The Tcl code uses tdom.
  If nothing else needs TclXML/TclDOM, they can be dropped.

- [ ] Replace TclSOAP (SAMP XML-RPC and VO SOAP).
- [ ] Update tcllib and check the `httpd` users.
- [ ] Confirm TclXML/TclDOM/tclhttpd are unused and remove them.

## iwidgets and itk

iwidgets 4.1.1 is effectively unmaintained, and itk survives mainly to support it.
GAIA and skycat use 60 iwidgets references, mostly `tabnotebook` (14), `scrolledframe` (11), `messagedialog`, `optionmenu`, `entryfield`, `labeledwidget` and `scrolledcanvas`.
These all have ttk or plain Tk equivalents (`ttk::notebook`, a canvas-based scrolled frame, `tk_messageBox`, `ttk::combobox`, `ttk::entry`), but each use is a rewrite.

- [ ] Replace iwidgets with ttk/Tk widgets.
- [ ] Then decide whether GAIA's own itk megawidgets stay on itk or move to plain itcl + Tk.

## tdom and TclX

Both have maintained upstreams and should be simple updates.

- [ ] Update tdom from 0.8.3 to the current 0.9.x release.
- [ ] Update TclX from 8.4.1 to the current 8.6.x release.

## VTK

gaia3d (the 3D cube viewer) uses VTK through its Tcl wrapping and the `vtkTkRenderWidget`.
The tree has VTK 6.1.0 with local patches (compiler version detection for gcc 6–10, current Apple clang, a glxext fix for EAO's CentOS 6 builds, install-path tweaks for the Tcl scripts, and a libc++ const-comparator fix).
VTK is built with a bundled CMake 3.0.2, against X11 (`VTK_USE_X`, no Cocoa) and the bundled Mesa 7.0.1, with `VTK_WRAP_TCL` and `Module_vtkRenderingTk`.

VTK 7.1.1 is the last release that supports Tcl wrapping.
Updating to it buys time, but it is also a dead end: VTK 8 and later have neither Tcl wrapping nor a Tk render widget.

### How gaia3d uses VTK

- About 90 VTK classes from Tcl, mainly image data, poly data, actors and mappers, `vtkImageImport`, `vtkMarchingCubes`/`vtkDiscreteMarchingCubes`, `vtkFixedPointVolumeRayCastMapper`, `vtkLODProp3D`, `vtkImagePlaneWidget`, `vtkOrientationMarkerWidget`, `vtkRenderLargeImage` and the image writers.
- C++: `vtkAstTransform` (a `vtkWarpTransform` subclass bridging AST mappings), the `Grf3dVtk` AST graphics module, and `Gaia3dVtkTcl.C`, which uses the Tcl wrapper internals in `vtkTclUtil.h`.
- `gaia3d/library/bindings.tcl` is a modified copy of VTK's `vtkinteraction` Tcl bindings and calls its internal helpers (`::vtk::set_widget_variable_value` and friends).

### Impact of moving to VTK 7.1.1

- **Rendering backend.**
  VTK 7 made the OpenGL2 backend the default, and it needs OpenGL 3.2.
  The bundled Mesa 7.0.1 provides OpenGL 2.1, and XQuartz's GLX on macOS is also limited to 2.1.
  There are two options:
  - Build 7.1 with the legacy backend (`VTK_RENDERING_BACKEND=OpenGL`), which works with the existing Mesa and with XQuartz.
    This is the smaller change, but the legacy backend is gone in later VTK releases.
  - Use the OpenGL2 backend and update the bundled Mesa to a current release that provides OpenGL 3.2 or later.
    Current Mesa builds with meson and needs Python (mako) and, for the faster llvmpipe software renderer, LLVM; softpipe avoids the LLVM dependency.
    On macOS, VTK and Tk should move to native Cocoa (Tk Aqua), which provides OpenGL 4.1 without XQuartz; this is the chosen direction for macOS (see the RTD issue for the rest of the X11 removal).
- **CMake.**
  VTK 7.1 needs a newer CMake than the bundled 3.0.2 (believed to be 3.3 or later; to be confirmed).
  Update the bundled CMake to a current release; this is a self-contained change.
- **C++ API changes in gaia3d.**
  `vtkTypeRevisionMacro` and `vtkCxxRevisionMacro` in `vtkAstTransform` must become `vtkTypeMacro` (the revision macros were deprecated in VTK 6).
  `Gaia3dVtkTcl.C` and `bindings.tcl` depend on VTK's Tcl wrapper internals and must be checked against the 7.1 versions.
  Classes used from Tcl need checking against the 7.0/7.1 removals; the commonly removed legacy classes (for example `vtkVolumeRayCastMapper`) are not among those GAIA uses.
- **Local patches.**
  The compiler-detection and glxext patches should be obsolete in 7.1.
  The current-compiler fixes (libc++ comparators, Apple clang) may still be needed, since 7.1 dates from 2017.
  The hard-coded `-std=gnu++11` in `thirdparty/kitware/vtk/Makefile.am` should be reviewed.

### Longer term

Because VTK 8 and later have no Tcl interface, keeping gaia3d beyond 7.1 means a different architecture.
For example, the 3D view could be driven entirely from C++ commands registered by gaia3d (its own Tk widget hosting a VTK render window), or the viewer could move to a separate process.
This decision should be made before investing heavily in the 7.1 update.

- [ ] Decide between "VTK 7.1.1 with the legacy OpenGL backend as a holding position" and a longer-term gaia3d redesign.
- [ ] Update the bundled CMake.
- [ ] On macOS, build VTK against native Cocoa and Tk Aqua with the OpenGL2 backend.
- [ ] On Linux, choose between legacy OpenGL with the current Mesa and OpenGL2 with an updated Mesa (or the system OpenGL).
- [ ] Update VTK to 7.1.1, port `vtkAstTransform` and `Gaia3dVtkTcl.C`, and re-sync `bindings.tcl`.

## Suggested order

1. BLT → tkblt + Tk built-ins (removes the C23 blocker).
2. TclSOAP replacement (keeps SAMP working on a maintained stack).
3. tcllib, tdom and TclX updates.
4. iwidgets → ttk.
5. VTK decision and update.
6. Tcl/Tk 9, once the above are done.
