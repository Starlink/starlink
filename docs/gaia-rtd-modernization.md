# GAIA image display: removing the X11 dependency and modernizing RTD

GAIA displays images through RTD, the ESO real-time display library inherited from skycat.
RTD talks to X11 directly, which is why GAIA on macOS still needs XQuartz.
This issue looks at what ties RTD to X11 and at the options for replacing or modernizing it, from a native Tk port to a GPU-rendered display.

Related: the GAIA dependency modernization issue (BLT, tcllibs, iwidgets, VTK).

## How image display works today

- `rtdimage` is a Tk *image type* implemented in C++ (`RtdImage`, derived from skycat's `TkImage`), and is shown as an item on a Tk canvas.
  GAIA subclasses it twice: `Skycat : RtdImage` and `StarRtdImage : Skycat`.
- Everything GAIA draws over the image lives on the same Tk canvas, but it gets there by two different routes:
  - **Through AST's graphics interface (Grf).**
    Coordinate grids and borders (`astGrid`, `astBorder`, `astPlot` in `StarRtdImage.C`), contours (`astPolyCurve` in `Contour.C`) and the spectral plot axes (`gaiaSpectralPlot.c`) are drawn by AST, which calls GAIA's Grf module `grf_tkcan.c`.
    That module turns AST's lines, markers and text into canvas items (`rtd_segment`, `rtd_polyline`, `rtd_mark` and standard rotated `text`).
    The 3D viewer has its own Grf module (`grf3d_gaia.c` and `Grf3dVtk.C`), which draws AST grids and markers into VTK.
  - **Directly as canvas items, without AST.**
    Interactive regions and ARD shapes are created and edited from Tcl (skycat's `CanvasDraw.tcl` and GAIA's ARD classes) as `rtd_ellipse`, `rtd_rotbox`, `polygon`, `rectangle`, `line` and `oval` items.
    Catalogue symbols are created as canvas items by C++ (`Skycat.C`, `StarRtdImage.C`).
    Labels, the magnifier and other annotations are plain canvas items made from Tcl.
- GAIA adds its own canvas item types in C (`rtd_mark`, `rtd_word`, `rtd_segment`, `rtd_polyline`, `rtd_ellipse`, `rtd_rotbox`).
- The data path is `ImageData` (templated per FITS type: byte, short, ushort, int, int64, float, double) → scaling and colour lookup → an `XImage` → the window.
- About 35,000 lines of C++ in `rtd/generic`, 30,000 lines of C/C++ in `gaia/generic`, and roughly 135,000 lines of Tcl across GAIA and skycat, much of it built around the canvas and the `rtdimage` command interface (about 60 distinct image subcommands used from GAIA's Tcl).

## What ties it to X11

Direct Xlib use is concentrated in a few files:

| Area | Files | X11 features used | Status in Tk Aqua (checked against Tk 8.6.13 `macosx/`) |
|---|---|---|---|
| Colour maps | `rtd/generic/ImageColor.C`, `colormaps.C` | PseudoColor visuals, private colormaps, `XAllocColorCells`/`XStoreColors` for colormap "animation" | `XAllocColor`, `XCreateColormap`, `XFreeColors` and `XQueryColors` exist; `XAllocColorCells` and `XStoreColors` do not. Must become a pure RGB lookup |
| Image blitting | `rtd/generic/ImageDisplay.C`, `ImageZoom.C`, `tclutil/generic/TkImage.C` | `XCreateImage`/`XPutImage`, MIT-SHM (`XShm*`), `XCopyArea`, `XCreatePixmap`/`XFreePixmap` | `XCreateImage`, `XPutImage`, `XCopyArea` and `XGetImage` (ZPixmap) are implemented. `XCreatePixmap`/`XFreePixmap` are not; use `Tk_GetPixmap`/`Tk_FreePixmap`. MIT-SHM is not available |
| Synchronisation | `RtdImage.C`, `tclutil/generic/ErrorHandler.h` | X SYNC extension (`XSyncInitialize`), `XQueryExtension`, `XSync` | `XSync` exists; the SYNC extension and `XQueryExtension` do not. Only used for real-time throughput |
| Canvas items | `gaia/generic/rtd*.c` | Lines, polygons, rectangles, arcs, fills | `XDrawLine(s)`, `XFillPolygon`, `XDrawRectangle`, `XFillRectangle`, `XDrawArc` and `XFillArc` are implemented; needs testing |
| Rotated text | `gaia/generic/rotated.c` (xvertext), used only by the `rtd_word` canvas item, which nothing creates any more (`grf_tkcan.c` switched to standard `text`) | Renders text into 1-bit pixmaps with `XCreatePixmap` and reads them back with `XGetImage(..., XYPixmap)` | Not portable: `XGetImage` explicitly does not handle XYPixmap on macOS. Delete `rtd_word` and `rotated.c`; Tk 8.6 canvas text supports `-angle` natively |
| Pointer warp | `RtdImage.C` | `XWarpPointer` | `XWarpPointer` is a no-op stub; `event generate -warp 1` is implemented |

Other parts of the stack also require X11 on macOS today: BLT (X11 only; to be replaced, see the dependency issue), VTK built with `VTK_USE_X` (moving to Cocoa), and Tk itself built for X11.

RTD also carries ESO real-time camera support (`rtdServer`, `rtdClient`, shared-memory image events, `RtdCamera`, the performance tools), which GAIA does not need for normal use and which adds IPC and X SYNC code.

## Options

### A. Port RTD to native Tk (no X11), keep the architecture

Remove the X11-only paths and render through Tk's portable interfaces:

- Treat every display as TrueColor: the colour lookup produces RGB(A) pixels in C++, and colormap changes re-render the image rather than rewriting colour cells.
  The TrueColor path already exists in `ImageColor.C`; the PseudoColor path is removed.
- Blit with Tk's `XPutImage` emulation (or `Tk_PhotoPutBlock` where a photo image is more convenient); drop MIT-SHM and X SYNC.
- Replace `rotated.c` with native rotated canvas text, and check GAIA's canvas items under Tk Aqua.
- Drop the real-time camera and server code.
- Build Tk as Tk Aqua on macOS, and make the whole GAIA stack (Tcl extensions, VTK via Cocoa) native.

Precedent: SAOImage DS9 is a Tk application with its own C++ image widget (`tksao`) and runs natively on macOS without X11, so this route is known to work.
The DS9 8.6 macOS arm64 app bundle ships Tcl/Tk 8.6.14 as frameworks and links Cocoa, with no X11 libraries.

Pros: keeps the canvas, all overlays and almost all of the Tcl; the change is concentrated in a few RTD files; removes XQuartz.
Cons: rendering stays on the CPU.
That is fine for typical images (scaling and lookup can be multithreaded and vectorized), but large mosaics, cubes and interactive contrast or colormap changes on big images will not be as fluid as a GPU display.

### B. GPU-rendered image display inside Tk

Replace the raster pipeline of `rtdimage` with a GPU path: upload the data as a floating-point texture, and do scaling, the intensity transfer table and the colour map in a fragment shader.
Pan, zoom, contrast and colour-map changes then cost almost nothing, independent of image size.

The rendering API could be:

- **Metal on macOS and Vulkan on Linux** (natively, or Vulkan everywhere with MoltenVK on macOS), as several modern astronomy image viewers now do.
- **WebGPU native** (wgpu-native or Dawn), one API that maps onto Metal, Vulkan and Direct3D 12.
- **OpenGL 4.1**, the lowest common denominator; deprecated on macOS but still working, and what VTK already uses.

The hard part is not the shaders but composition with the Tk canvas.
A GPU surface is a native child view or window; Tk cannot draw canvas items on top of it.
So either:

- render the image on the GPU, read the result back and hand it to Tk as an image, which keeps the canvas but gives back much of the GPU's interactive advantage; or
- move the overlays into the GPU view as well.
  For grids, contours and anything else AST draws, that is a new AST Grf module, a well-defined interface GAIA already implements twice (Tk canvas and VTK).
  Regions, ARD shapes and catalogue symbols are the hard part: they are Tk canvas items created and edited from Tcl, so moving them means reimplementing GAIA's interaction layer (selection, dragging, editing of shapes, bindings) outside the Tk canvas, which is most of GAIA.

Pros: the best interactive performance; scales to very large images and cubes.
Cons: either limited benefit (read-back) or a rewrite of the overlay and interaction layer; adds a GPU dependency for headless and remote use.

### C. New viewer outside Tk

Build (or adopt) a modern viewer and treat GAIA's analysis functions as services behind it.
Possible stacks:

- **Qt 6**, whose rendering hardware interface (QRhi) targets Metal, Vulkan, Direct3D and OpenGL, with a scene graph for overlays.
- **A web front end** (WebGL/WebGPU in the browser, C++ or Python back end), as CARTA does for radio data.
- **The Python ecosystem**: Ginga, glue or napari, with GAIA's AST/NDF/KAPPA functionality exposed through Python (pyast and the Starlink Python bindings).

Pros: a maintained UI toolkit with modern rendering, no Tcl/Tk legacy.
AST-drawn graphics would carry over through a new Grf module for whichever toolkit is chosen.
Cons: effectively a new application; 135,000 lines of Tcl to replace or abandon; risk of losing GAIA-specific functionality (ARD, CUPID, spectral and cube tools, SAMP integration) along the way.

## Recommendation

1. **Do option A first.**
   It removes X11 from macOS GAIA with work concentrated in a handful of RTD files, and it lines up with the BLT removal and the move of VTK to Cocoa.
   It also gives a clean, X11-free `rtdimage` interface to build on.
2. **Make the CPU path fast.**
   Multithread and vectorize the scaling and colour lookup, and cache the scaled image so colour-map changes only redo the lookup.
   Measure on large images and cubes before deciding whether a GPU path is worth its cost.
3. **Treat GPU rendering as a later, separate decision (option B).**
   A useful first step would be a GPU-rendered *pan/magnifier or cube-animation view*, which needs no overlays, to gain experience with Metal/Vulkan or WebGPU without touching the canvas.
4. **Keep option C in mind as the long-term direction** if GAIA's Tcl code base becomes too costly to maintain, rather than as the route for removing X11.

## Checklist for option A

- [ ] Remove the PseudoColor and private-colormap code from `ImageColor.C` and `colormaps.C`; make colour-map changes re-render the image.
- [ ] Remove MIT-SHM and X SYNC use from `ImageDisplay.C` and `RtdImage.C`.
- [ ] Replace `XCreatePixmap`/`XFreePixmap` in `TkImage.C` with `Tk_GetPixmap`/`Tk_FreePixmap`.
- [ ] Delete the unused `rtd_word` canvas item and `rotated.c`.
- [ ] Replace `XWarpPointer` with `event generate -warp`.
- [ ] Remove the real-time camera and server components (`rtdServer`, `rtdClient`, image events, `RtdCamera`, performance tools) and their Tcl front ends in GAIA.
- [ ] Update the bundled Tcl/Tk to the latest 8.6 release, which carries several years of Tk Aqua fixes since 8.6.13.
- [ ] Build Tcl/Tk as Tk Aqua on macOS and check GAIA's custom canvas items there.
- [ ] Profile scaling and colour lookup on large images; multithread where it matters.
