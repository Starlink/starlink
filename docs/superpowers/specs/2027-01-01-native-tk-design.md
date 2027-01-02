# Native Tk for GAIA and StarTcl

## Intent

GAIA, KAPPA's `stardemo` and `lutedit`, POLPACK's Polka and CCDPACK's `ccdwish` are Tcl/Tk programs.
Today they need X11: the bundled Tk is built for X11 on every platform, and the C and C++ code behind them calls Xlib and its extensions directly.
On macOS they therefore need XQuartz.

The end state is:

- **no Starlink code calls Xlib**, or links libX11, except through the X-style functions that Tk itself publishes on every platform;
- on macOS, Tk is built as Tk Aqua and everything runs natively, without XQuartz;
- on Linux, Tk stays Tk's X11 build, which runs on X11 desktops and on Wayland desktops through XWayland.
  Tk has no Wayland backend, in 8.6 or 9.0, and this is accepted for now;
- GAIA keeps every feature it has, including the 3D cube viewer gaia3d, and its image display is no slower than now;
- the StarTcl widget draws through Giza, so that `stardemo`, `lutedit`, Polka and `ccdwish` work again on the `graphics-giza` work.

This is the design for the Tcl/Tk side of the move away from X11.
It takes in project 2 of `docs/superpowers/specs/2026-12-26-graphics-on-giza-design.md` (the StarTcl widget), option A of `docs/gaia-rtd-modernization.md`, and the VTK, BLT and package-update parts of `docs/gaia-modernization.md`.
The Giza work on `graphics-giza` stays focused on everything that is not Tcl.

The two GAIA documents are also Starlink issues #94 (RTD) and #93 (dependencies).
There GAIA's author points out that skycat's display code is very tight and that its performance must be checked, and that he is unsure how much the 3D rendering is used.
The decision here is to keep gaia3d.

## Branches

The work is on the branch `native-tk`, started from the tip of `graphics-giza`.
The branches are stacked on GitHub: `native-tk` is rebased onto `graphics-giza` as that moves, and merges after it.
Each stage below is its own plan and, where it helps review, its own branch stacked on the one before.

## Goals

- GAIA, `stardemo`, `lutedit`, Polka, `ccdwish` and the CCDPACK Tcl tools run on Tk Aqua on macOS with no X11 libraries loaded.
- The same programs run on Linux under X11 and under Wayland with XWayland.
- No Starlink C, C++ or Fortran file, including skycat, RTD, GAIA, StarTcl and gaia3d, calls an Xlib function that Tk does not provide on Aqua and Windows, or an X extension (MIT-SHM, X SYNC).
  The Xlib names that Tk emulates (`XPutImage`, `XDrawLines`, `XFillRectangles`, GCs and so on, as declared by Tk's `tkIntXlibDecls.h` and used by Tk's own canvas) are allowed.
- Nothing links `gwm_link`, `starX_link` or `-lX11` directly.
  Tk and VTK may link libX11 on Linux themselves.
- GAIA's image display is at least as fast as SAOImage DS9's on the same machine and images, and as close as possible to GAIA's speed today (see "Performance").
  Speed is planned work from the start, not a remedy held in reserve.
- gaia3d runs on a maintained VTK release that renders through Cocoa on macOS, and its code does not stand in the way of VTK's WebGPU backend (Metal on macOS, Vulkan on Linux) when that is ready.
- Nothing is done that would stop GAIA, gaia3d included, from working over `ssh -Y`, although gaia3d there is not required now.
- `stardemo` works at the end, on native Tk, as the closing demonstration for both this work and the Giza work.
- Every third-party package that is updated follows the vendor scheme (below), so the differences from upstream are always visible.
- New C and C++ code builds with Tcl/Tk 9 as well as 8.6, so that a later move to Tcl/Tk 9 is a version bump for it.

## Non-goals

- Tcl/Tk 9.
  This work moves to the latest Tcl/Tk 8.6.
  Tcl/Tk 9, and iwidgets, which has not been ported to it, come later.
- A native Wayland Tk, or any Tk replacement such as an SDL-based Tk.
- A GPU image display (option B of the RTD document) or a new viewer outside Tk (option C).
- Replacing iwidgets with ttk, replacing TclSOAP, and updating the pure-Tcl packages in `tcllibs`.
  None of them touches X11; they stay in `docs/gaia-modernization.md`.
- Native Windows.
- Updating Mesa, or making gaia3d work over `ssh -Y`, in this work.

## Anti-goals

- **A slower GAIA.**
  Panning, zooming and changing contrast or the color map on a large image must not get worse.
- **Losing a GAIA feature**, gaia3d included, to get there.
- **Local changes to upstream packages that nobody can see.**
  Every patch sits on `master` of the package's repository above an untouched `vendor` import.
- **A second drawing cache.**
  The StarTcl widget uses the same saved-drawing code as `giza-window`; it does not re-implement step storage, replay or the connection protocol.
- **A long stretch where macOS GAIA does not work.**
  Until the final switch to Aqua, macOS keeps building the X11 Tk and running under XQuartz.

## Current state (as found)

### Tcl/Tk and its packages

- Tcl and Tk 8.6.13 are submodules (`thirdparty/tclsys/tcl`, `thirdparty/tclsys/tk`).
  `thirdparty/tclsys/tk/configure.ac` runs `unix/configure` with the X11 paths and without `--enable-aqua`, so macOS gets the X11 Tk.
- The submodules already use the vendor scheme: a `vendor` branch with the upstream code, tags such as `v8.6.9`, and Starlink's patches on `master`.
  VTK (`thirdparty/kitware/vtk/VTK`) is the same.
- Other Tcl packages are submodules too: itcl, itk, iwidgets, tclx, tdom, tkimg, and BLT (`thirdparty/tclsys/blt/wizeblt`; the Starlink organization has `wizeblt` and `blt` repositories, the latter with `vendor` and tags).
  `tcllibs` is in the tree, and is not changed here.
- Tk is built as either X11 or Aqua for a whole installation.
  Once it is Aqua, every extension that loads into it has to work with Aqua at once.

### Image display in GAIA

- `rtdimage` is a Tk image type (`RtdImage`, from skycat's `TkImage`).
  `RtdImage.tcl` creates it and shows it with `$canvas create image`, so the image and every overlay are on one Tk canvas.
- `RtdImage.C` (about line 1020) fills a client-side `XImage` with scaled, color-mapped pixels.
  With MIT-SHM it puts that image straight into the window; without it, it puts it into a pixmap and copies the pixmap with `XCopyArea`.
  The path without MIT-SHM already exists and is used whenever SHM is unavailable.
- The parts that are there only for speed or old hardware are MIT-SHM (`ImageDisplay.C`), X SYNC (`RtdImage.C`, `ErrorHandler.*`, for the real-time camera), and PseudoColor color-cell animation (`ImageColor.C`, `colormaps.C`), which needs an 8-bit display.
  Every display now is TrueColor, so every GAIA user already runs the TrueColor code.
- The other files with X calls are `TkImage.C` (`XCreatePixmap`), `ImageZoom.C`, `RtdCmds.C`, GAIA's canvas items (`rtdMark.c`, `rtdSegment.c`, `rtdPolyline.c`, `rtdRotBoxEllipse.c`), `StarRtdImage.C` and `tkhtml`.
  Almost all of their calls are drawing calls that Tk emulates; `docs/gaia-rtd-modernization.md` has the table of exceptions.
  `rtdWord.c` and `rotated.c` are unused and are deleted.

### The real-time camera and remote control

- GAIA still uses RTD's real-time camera support: `Gaia.tcl` attaches to the camera at start-up for UKIRT quick look (line 818) and handles camera events (line 1685), `GaiaImageCtrl.tcl` has `camera_post_command`, and `GaiaImagePanel.tcl` shows a camera status.
  UKIRT no longer operates, but it is not known whether anyone else relies on this route.
- The camera code itself (`RtdCamera.C`, `rtdevt/`: `rtdServer`, `rtdClient`, `rtdImageEvent.c`, `rtdSem.c`) makes no X calls.
  It uses System V shared memory, semaphores and a socket to `rtdServer`.
- X SYNC is used only in `RtdImage.C` and `ImageDisplay.C`, as an optional aid to throughput, and `XSyncSetPriority` was already removed from it.
- `gaiadisp`, and ORAC-DR, which does the same, talk to GAIA through RTD's remote-control socket (`RtdRemote.C`, the `remotetcl` command), which is not the camera and makes no X calls.

### How SAOImage DS9 does it

DS9 has the same design as RTD and runs on Tk Aqua (Tcl/Tk 9.0.4 at present):

- `tksao` registers Tk canvas item types and draws into pixmaps from `Tk_GetPixmap`;
- it draws with the Xlib-named functions that Tk provides, and supports TrueColor only;
- the code specific to Aqua is a few `#ifdef MAC_OSX_TK` blocks, for the alpha byte of 32-bit pixels, and for copying from a pixmap, where it uses `XGetImage` and `TkPutImage` in place of `XCopyArea` (`tksao/widget/widget.C`, `WidgetCopyArea`);
- it builds tkblt (from `SAOImageDS9/tkblt-maintenance`), tkimg 2.1 and `tkhtml1` (from `SAOImageDS9/tkhtml1-maintenance`) for Aqua.

GAIA follows the same recipe.

### The StarTcl widget

- `applications/startcl` has `tkGwm.c` (the widget), `tkGwmCanv.c` (the canvas item `gwm`) and `tkGwmPrint.c`, 3,600 lines over GWM and Xlib.
  Its options include `-name`/`-gwmname`, `-width`, `-height`, `-colours`, `-mincolours`, `-overlay`, `-crosshair`, and print options (`-printformat`, `-paperwidth`, JPEG quality); the canvas item has `clear`, `get`, `set` and `ovclear`.
- Users: KAPPA's `stardemo` and `lutedit`, POLPACK's Polka, and CCDPACK's `Gwmview`, `Ndfview`, `Ndfalign`, `Ndfchoose`, `CCDGeometry`.
- **`ccdwish` draws into its own widget from the same process**: `ccdpack/main/ndfdrawpair.c` and `ndf.c` open PGPLOT themselves.
  `stardemo` and `lutedit` instead run KAPPA tasks, which are other processes, that draw into the widget.
- `lutedit` changes the color table of an image that is already displayed and expects the widget to show the change.

### giza-window

- In `thirdparty/giza/giza/window`, only `giza-window.c` calls SDL.
  The saved drawing (`giza-window-sheet.c`), the defaults, the connections, the cursor code and the server do not.
- The sheet and defaults are already a small convenience library (`libsheet.la`) for the tests; the rest is built only into the program.
- The windows design already lets another program own a named window: `_giza_screen_open` tries a socket named from the display and the window name first, and `giza-window` otherwise.

### gaia3d and VTK

- gaia3d uses VTK 6.1 through VTK's Tcl wrapping: about 11,900 lines of Tcl in `gaia3d/library` creating objects of 82 VTK classes, plus C++ (`vtkAstTransform`, `Grf3dVtk`, `Gaia3dVtkTcl.C`) and a modified copy of VTK's `vtkinteraction` Tcl bindings.
- VTK 8 and later have no Tcl wrapping.
  They do still have `Rendering/Tk`, kept for Python's Tkinter: `vtkTkRenderWidget` and `vtkTkImageViewerWidget`, with Cocoa support in `vtkCocoaTkUtilities.mm`.
  The widget takes its render window as a string `Addr=0x…` holding a pointer.
- VTK on macOS renders through OpenGL in a Cocoa view.
  VTK also has a WebGPU backend (`Rendering/WebGPU`, over Dawn or wgpu), which maps to Metal on macOS and Vulkan on Linux and has native Cocoa, Xlib and Wayland windows (`vtkCocoaHardwareWindow` and so on).
  It is newer than the OpenGL backend and does not yet cover all of it.
- `vtkTkRenderWidget` knows only the OpenGL render windows (`vtkCocoaRenderWindow`, `vtkXOpenGLRenderWindow`, `vtkWin32OpenGLRenderWindow`), so a WebGPU render window cannot be put in Tk with it as it stands.

## Approaches

### Order of the switch to Aqua

1. **Clean first, switch last (chosen).**
   All the code is made to use only what Tk provides while still building against the X11 Tk.
   Each step is tested on Linux straight away, and macOS keeps working under XQuartz.
   The switch to Aqua on macOS is the last stage, and only problems specific to Aqua should be left for it.
2. **Switch first.**
   Build Tk Aqua on macOS at once and fix whatever breaks.
   Aqua problems are found early, but GAIA and StarTcl on macOS stay broken for most of the work.
3. **Build both Tk variants on macOS.**
   No broken stretch, but twice the builds and tests throughout.

### Which Tk

1. **The latest Tcl/Tk 8.6 (chosen).**
   The smaller step; every package Starlink carries supports it.
   New code is written to build on 9 too.
2. **Tcl/Tk 9.0 now.**
   DS9 shows it works with Aqua and it has the newest Aqua fixes, but it adds a port to Tcl 9 of every Starlink Tcl extension and of iwidgets.

### Image display

1. **Port RTD to the Tk-provided drawing functions, as DS9 does (chosen).**
   The architecture, the canvas and all the Tcl stay.
2. **A GPU display**, and 3. **a new viewer**, as described in `docs/gaia-rtd-modernization.md`, are left for later decisions.

### The StarTcl widget

1. **A Tk widget and canvas item over the `giza-window` drawing code, made into a library (chosen).**
   The widget is the owner of its named window in the windows protocol, keeps the saved drawing, and paints it with Cairo onto its part of the canvas.
   Resizing repaints from the steps so plots stay sharp, and printing writes vector PDF, SVG or PostScript from the same steps.
2. **Embed an SDL window from `giza-window` inside Tk.**
   Placing a foreign native window in Tk is fragile on Aqua and not possible under Wayland.
3. **Keep a separate cache in StarTcl.**
   Duplicates the saved drawing and the protocol.

### gaia3d

1. **Modern VTK with gaia3d driving it from C++ (chosen).**
   gaia3d stops creating VTK objects from Tcl; its Tcl code calls gaia3d commands implemented in C++, which own the VTK pipeline and show it in VTK's own `vtkTkRenderWidget`.
   GAIA is already mostly C++, so this is not a change of language for the project.
2. **VTK 7.1.1, the last release with Tcl wrapping**, as a holding position.
   Smaller, but a dead end, and its Tk widget and OpenGL backend predate current macOS.
3. **Patch Tcl wrapping back into modern VTK.**
   A local fork of VTK's wrapping tools to carry indefinitely.

## Design

### Third-party packages: the vendor scheme

Every package that is updated is updated the same way, in its own repository:

1. the unmodified upstream release is committed to the `vendor` branch and tagged with its version (for example `v8.6.17`);
2. that release is merged to `master`, where Starlink's patches are re-applied or dropped;
3. the Starlink superproject moves its submodule to the new `master` commit.

So `git diff v<version> master` in a package is exactly Starlink's change.
tkblt is the only package new to Starlink; its repository starts with its upstream release on `vendor`.
Only the maintainer of this repository creates repositories and pushes branches and tags.
Work carries on against local commits in the package repositories, and the maintainer pushes them at the end of each stage, before the superproject commits that point at them are pushed (my call).

The packages updated here are the ones with compiled code that meets Tk or the window system:

| Package | Now | Change |
|---|---|---|
| Tcl, Tk | 8.6.13 | Latest 8.6 release; Tk built with `--enable-aqua` on macOS in the final stage |
| itcl, itk | 4.2.3, 4.1.0 | Latest releases that support 8.6 |
| tkimg | in tree | Latest 2.x |
| TclX | 8.4.1 | Latest 8.6.x |
| tdom | 0.8.3 | Latest 0.9.x |
| tkblt | new | From the DS9-maintained repository (`SAOImageDS9/tkblt-maintenance`) |
| BLT | wizeblt | Removed once nothing uses it |
| tkhtml (in GAIA) | in tree | Compare with `SAOImageDS9/tkhtml1-maintenance` and take its Aqua fixes |
| VTK | 6.1.0 | Latest 9.x release |
| CMake (bundled) | 3.0.2 | A current release, as VTK 9 needs one |

Which upstream repository tkblt comes from (DS9's or the original `wjoye/tkblt`) is left to the builder, who should pick the one with Tk 8.6 and Aqua fixes and record why.

### BLT

BLT goes as `docs/gaia-modernization.md` describes: `blt::busy` to `tk busy`, `blttable` to `grid`, `bgexec` and `kill` to Tcl and TclX, `winop` to other code, and `graph`/`vector` (Tcl and the C API in `Blt_GraphElement.c`) to tkblt.
The two uses of `winop quantize` for GIF export need their own replacement, for example writing GIF through tkimg or dropping to PNG; which one is left to the builder, but the export must keep working.

### RTD and GAIA's canvas items

The DS9 recipe, applied to skycat's `rtd` and `tclutil` and to GAIA:

- TrueColor only.
  The PseudoColor and private-colormap code goes from `ImageColor.C` and `colormaps.C`.
  A color-map change re-does the lookup into the displayed image, which is what happens on every display today.
- MIT-SHM goes from `ImageDisplay.C`; the path through a pixmap becomes the only one, unless the measurements show that the Tk-provided path cannot match DS9, in which case a direct `XPutImage` into the window (which Tk provides) is tried before anything else.
- X SYNC goes.
- The real-time camera is kept (my proposal, from the findings above): only its use of X SYNC goes, and the rest makes no X calls.
  Stage 0 checks that it still works, with RTD's own `rtdServer` and test client, before and after.
  If it turns out to depend on X in a way not found here, the options (keep it on Linux only, or remove it with its Tcl) come back to the maintainer.
- `XCreatePixmap`/`XFreePixmap` become `Tk_GetPixmap`/`Tk_FreePixmap`; `XWarpPointer` becomes `event generate -warp 1`.
- `rtdWord.c` and `rotated.c` are deleted.
- 32-bit pixels are written with the alpha byte set, and the copy from a pixmap has an Aqua path, as in DS9's `WidgetCopyArea`.
- GAIA's own canvas items keep their drawing calls, which Tk provides, and are checked on Aqua in the last stage.

### Performance

**The targets.**
GAIA must be at least as fast as SAOImage DS9, its direct competitor, on the same machine with the same data, and preferably as fast as GAIA is now.
The data that matter are the ones used routinely: images of 4k by 4k and larger, and spectral cubes.

**The benchmark**, built in stage 0 before anything changes:

- data: a 4k by 4k and an 8k by 8k float image, a 16-bit integer image, and a spectral cube of a few hundred planes of at least 1k by 1k (the exact sizes are the builder's call, and are recorded);
- operations, each timed from the command to the window being painted: load and first display, zoom in and out by factors of 2 and 1/2 and 1/8, pan by half a window, a contrast or cut-level drag (many small changes in a row), a color-map change, and stepping and animating through the planes of the cube;
- GAIA is driven from Tcl (through its remote-control socket or a `-source`-style script), and DS9 through its own Tcl (`-source`) or XPA, with each operation followed by the application's `update` and a wait for the display, so both are timed the same way;
- platforms: Linux with a local X server, Linux on a Wayland desktop through XWayland, and macOS; GAIA under XQuartz on macOS is the "now" figure there, and DS9 is run as its Aqua build;
- the results are kept in the repository with the machines and versions, and the benchmark is rerun after stages 3 and 7.

GAIA's own `RtdPerf` timers can help split the time between scaling, color lookup and copying.
The window size is fixed (for example 1200 by 1000) so that the numbers compare.

**Speed is built in with the port, in stage 3**, not held in reserve:

- the scaling and color lookup (the `ImageData` templates for each FITS type) are multithreaded over rows, and written so the compiler can vectorize them;
- the scaled image is cached, so a color-map change re-does only the lookup, and a contrast change only the scaling of what is visible;
- only the visible part of the image is converted, as RTD's `displaymode 1` does now, and that becomes the default if it measures faster;
- the copy to the screen is made once: the finished pixels go straight from RTD's buffer to the window through Tk, with no second copy through a pixmap where Tk allows it, and on Aqua without DS9's extra `XGetImage` round trip if the measurements show it matters;
- cube animation reuses buffers between planes, with no new allocation per plane.

How the threads are managed (a small pool kept for the life of the image, or a portable parallel-for) is left to the builder, as long as it works with Tcl's threading and builds on Linux and macOS.

If GAIA is still slower than DS9 after this on any platform, the maintainer decides whether the stage can finish.

### The StarTcl widget on Giza

#### A library from giza-window

The code of `giza-window` that does not call SDL becomes a library, inside Giza, that both `giza-window` and the StarTcl widget link: the saved drawing, replay into a Cairo surface, the server side of the protocol (connections, named windows, the cursor requests), and the defaults.
`giza-window.c` keeps only SDL: creating windows, showing the painted picture, and turning events into the library's calls.
The slot the library leaves for "the display" is what the widget fills from Tk.
The library calls no toolkit; it takes a Cairo surface to paint into and tells its display when a region has changed.

This is a change to the Giza fork, and affects how the window program is offered upstream (step 6 of "Working with Giza" in the Giza design); the Giza branch is where it happens, and `graphics-giza` takes the updated submodule.

#### The widget

- The `gwm` widget and canvas item keep their names, options and subcommands, so the Tcl of `stardemo`, `lutedit`, Polka and CCDPACK does not change.
  Options that only made sense on 8-bit displays (`-colours`, `-mincolours`, `-overlay`, `-ovcolour`, and the overlay offsets) are accepted and ignored, as `xmake` does with them; `ovclear` does nothing.
- Each widget owns a named window in the windows protocol, under its `-name`.
  KAPPA tasks started from `stardemo` or `lutedit` find it through the socket named from that window, and draw into it as they would into `xwindows`.
- The widget paints the saved drawing with Cairo into an image surface of its own size, and puts the surface onto the canvas with Tk's image functions.
  It paints only the new steps after each message, and everything after a resize.
  Performance is not the concern here; the caching and replay of the steps are.
- **Drawing from the same process.**
  `ccdwish` calls PGPLOT in the thread that runs the Tk event loop, so it must not go through a socket that the same event loop serves.
  When Giza opens a window that is owned by a widget in the same process, it hands its steps to the library directly.
  How Giza learns that (a registration call from the widget, or a lookup in the library) is left to the builder.
- **Color-table changes.**
  `lutedit` changes the color table of a displayed image.
  The saved drawing keeps the color numbers of image steps and the color table, so the widget repaints those steps with the new table.
  This is the "changing color tables live" that the Giza design leaves out for `giza-window`; it is needed here.
- The cursor: Tcl bindings on the canvas keep working as now.
  A PGPLOT cursor request (`PGCURS`, `PGBAND`) in a widget is served by the library, with the rubber-band shapes drawn by the widget.
- **Printing** writes the saved drawing to a file device through Giza: PostScript and EPS as now, and PDF and SVG in addition, all as vectors.
  JPEG output, if still used, is made from a replay at the requested size, not from the screen.
- `tkGwmPrint.c`'s own PostScript writer, the GWM calls and `-lX11` go, and StarTcl stops using `gwm_link`.
- GWM itself is retired when the Giza work's project 3 no longer needs it either.

#### Retina

It is not known whether a Cairo picture put on a Tk Aqua canvas is shown at the display's full resolution.
This is settled by a spike before the widget is built (below).
If Tk shows it at full resolution, the widget paints at the backing scale and uses Tk's image functions as planned.
If it does not, the widget needs an Aqua-specific path to draw the surface at full resolution (for example a small Objective-C function that draws a `CGImage` into the widget's `NSView`, as Tk's own image code does); the design of the widget and the library does not change, only how the finished surface reaches the screen.
The same answer decides whether RTD can show images at full resolution on Retina displays; RTD at point resolution is acceptable, as it is what XQuartz gives now.

### gaia3d on modern VTK

- VTK moves to the latest 9.x release, built with the updated bundled CMake, with the OpenGL2 backend, Cocoa on macOS, X11 on Linux, and `Rendering/Tk` enabled.
  VTK links libX11 on Linux itself; that is VTK's, not Starlink's, code.
- The OpenGL on Linux is the system's, as VTK 9 needs OpenGL 3.2 and the bundled Mesa 7.0.1 provides 2.1.
  A newer bundled Mesa (llvmpipe), for machines and remote sessions without OpenGL 3.2, is later work; nothing here may rule it out, so the build keeps the option to point VTK at a chosen OpenGL library.
- **Ready for Metal and Vulkan.**
  gaia3d's C++ uses only VTK's classes that do not depend on the backend (`vtkRenderWindow`, `vtkRenderer`, mappers and actors made through VTK's object factory), and no `vtkOpenGL*` class or OpenGL call.
  Putting the render window into Tk is done in one gaia3d class, which starts by using `vtkTkRenderWidget` with the OpenGL render windows.
  When VTK's WebGPU backend covers what gaia3d uses (volume rendering, image planes, picking, offscreen rendering for export), that class gains a WebGPU path: it hands the widget's native window (the `NSView` on Aqua, the X window on Linux) to a `vtkCocoaHardwareWindow` or `vtkXlibHardwareWindow`, which is the part `vtkTkRenderWidget` lacks.
  The OpenGL path stays selectable after that, because it is the one that can work over `ssh -Y`.
  The switch to WebGPU is not part of this work; stage 0's VTK spike records what the WebGPU backend in the chosen VTK release lacks for gaia3d.
- gaia3d's VTK pipeline moves from Tcl to C++.
  The Tcl code keeps the user interface (dialogs, options, menus) and calls gaia3d commands for what it now does by creating VTK objects: loading a cube, iso-surfaces, volume rendering, image planes, the AST grid and markers, the orientation marker, interaction, and export.
  The C++ side keeps its objects per view and registers Tcl commands with ordinary Tcl C APIs.
- The render window is shown with VTK's `vtkTkRenderWidget`, given the C++ render window as `Addr=0x…`.
  `bindings.tcl`, the modified copy of VTK's Tcl interaction bindings, is replaced by a VTK interactor style in C++ driven by Tk events.
- `vtkAstTransform` and `Grf3dVtk` move to VTK 9's API.
- `Gaia3dVtkTcl.C`, which uses the internals of VTK's Tcl wrapping, is replaced by the new commands.
- VTK 9 is built against the X11 Tk while the rest of the work is going on, so gaia3d can be tested on Linux and under XQuartz before the switch.

How the gaia3d commands are grouped, and their names, are left to the builder.
The features are listed from the present Tcl before the port starts, so that the new version can be checked against them.

### The switch to Aqua

The last stage turns on `--enable-aqua` for Tk on macOS, and Cocoa for VTK, and fixes what is specific to Aqua:

- GAIA's canvas items and RTD's drawing on Aqua;
- the StarTcl widget on Aqua, including Retina;
- `vtkTkRenderWidget` in Tk Aqua 8.6;
- `tkhtml` and tkimg on Aqua;
- that no process loads libX11: checked with `otool -L` on every Tcl/Tk program and extension, and at run time.

Linux is not changed by this stage.

## Order of work

Each stage ends with something that can be shown, and Linux and macOS (under XQuartz until the last stage) work after every stage.

0. **Measurements and spikes.**
   - The benchmark, run on GAIA as it is and on DS9.
   - The real-time camera exercised with `rtdServer` and RTD's test client.
   - Retina: a Cairo picture shown in a Tk Aqua 8.6 canvas, at full resolution or not.
   - `vtkTkRenderWidget` from VTK 9 with a trivial C++ pipeline, in Tk Aqua 8.6 and in the X11 Tk on Linux, and a note of what VTK's WebGPU backend lacks for gaia3d.
   Either spike can change the design, and the design is revisited if one does.
1. **Tcl/Tk and package updates** through the vendor scheme, still X11, with GAIA and StarTcl working as before.
2. **BLT removed**, tkblt added.
3. **RTD and GAIA to the Tk-provided functions, with the speed work**, and the benchmark run again.
4. **The giza-window library** in Giza, with `giza-window` rebuilt on it and its tests passing.
5. **The StarTcl widget on Giza**: `stardemo`, `lutedit`, Polka and CCDPACK's Tcl tools, including `ccdwish` drawing in its own process.
   This is the Giza design's project 2; its closing demonstration, `stardemo` working, is shown here on Linux.
6. **gaia3d on VTK 9.**
7. **The switch to Aqua on macOS**, and the last performance measurement.
   `stardemo` and GAIA are shown working on macOS without XQuartz.
8. **Documentation**: SUN/214 (GAIA), SUN/186 and SUN/219 (StarTcl), and the notes in `docs/gaia-*.md` brought up to date.

Stages 2 and 3, and stages 4–5 and 6, do not depend on each other and can be done in either order.

**Steps on a Mac** (the Retina and VTK spikes, the XQuartz and DS9 benchmark, anything checked by eye on macOS, and all of stage 7) are written as steps for the maintainer to run on their own Mac, with the results to expect, as in the Giza plans (my call).
Work on Linux does not wait for them, except work that a spike could change: the widget's way of reaching the screen waits for the Retina spike, and the gaia3d port waits for the VTK spike.

## Testing

- **Performance**: the benchmark of stage 0, on GAIA and DS9, repeated after stages 3 and 7, recorded in the repository with the machines used.
- **The real-time camera**: `rtdServer` and RTD's test client drive GAIA before and after stage 3.
- **Remote control**: `gaiadisp` opening an image in a running GAIA, as ORAC-DR does.
- **GAIA**: a scripted session where that is possible (load an image and a cube, change the display, draw regions and contours, overlay a catalogue, save), plus a written check-list by eye for what cannot be scripted, run on Linux X11, Linux Wayland with XWayland, and macOS.
- **StarTcl**: the widget's painting tested without a display, by replaying saved drawings into the widget's surface and comparing with `giza-window`'s; `stardemo`, `lutedit`, Polka and CCDPACK's tools checked by eye.
- **gaia3d**: each feature in the list made before the port, checked by eye against the present version.
- **No X11**: on macOS, every installed Tcl/Tk program and extension is checked for libX11 with `otool -L`; in the source, a check that no Starlink file calls an Xlib function outside Tk's list.
- Tests that open windows follow the rules of the Giza work: none appears on the maintainer's screen unless the maintainer runs it.

## Risks

- **Tk Aqua's drawing speed.**
  Tk Aqua since 8.6.10 draws everything in `drawRect`, and puts each `XPutImage` through a `CGImage`.
  DS9 lives with this, and DS9 is the bar, but GAIA on Aqua may not reach its speed under XQuartz.
- **Removing MIT-SHM on Linux** may slow full-window updates on a local X server; the speed work is meant to more than make up for it.
- **Comparing GAIA with DS9 fairly** is not straightforward, as each has its own notion of when a display is finished; the benchmark must wait for the painted window in both.
- **VTK's WebGPU backend** may be slow to cover volume rendering and the widgets gaia3d uses.
- **Retina**, as above.
- **`vtkTkRenderWidget` on Tk Aqua** is maintained for Python's Tkinter and may have problems that Tk 8.6 under Tcl does not hide; the spike finds out.
- **The gaia3d port is large**: about 11,900 lines of Tcl to move, of which a good part becomes C++.
- **OpenGL on Linux remote sessions**: VTK 9 needs OpenGL 3.2, which an `ssh -Y` session or an old machine may not give.
- **Stacked branches**: `native-tk` depends on `graphics-giza` for Giza and on the Giza fork for the library; rebases will be frequent while both are active.

## Left to the builder

- The choice of tkblt repository, with the reason recorded.
- The replacement for `winop quantize` in GIF export.
- How Giza finds a widget in the same process.
- The grouping and names of gaia3d's C++ commands, and the split between Tcl and C++ inside gaia3d.
- The exact benchmark data sizes, how each application is driven, and how results are recorded.
- How the scaling and lookup threads are managed.
