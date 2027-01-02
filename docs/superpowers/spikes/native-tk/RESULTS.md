# Stage 0 results: native Tk benchmark and spikes

## Status

| Part | Here (build host) | Maintainer |
|---|---|---|
| Benchmark, Linux | Xvfb run of both applications (below) | to run: `x11-local` and `xwayland` |
| Benchmark, Mac | – | to run: GAIA `xquartz`, DS9 `aqua` |
| Camera | `PASS` under Xvfb | to run with a real display |
| Retina spike | areas `a`, `b` `sharp` at scale 1 (probe works) | to run on a Retina Mac |
| VTK spike | `PASS` under Xvfb | to run on the Mac |
| WebGPU audit | done (below) | – |
| Stage 1 stack | checks pass and GAIA no slower under Xvfb (below) | to run: the same commits in a copy of the XQuartz installation, `check_stack.py` and the benchmark as `xquartz-ntk` |

## Benchmark

### Build host, under Xvfb

Machine `slac-build` in `applications/gaia/benchmark/results/MACHINES.md`; files `results/2027-01-01-slac-build-{gaia,ds9}-xvfb.jsonl`.
The node is shared and was busy (load average 27 to 46 on 128 threads), and Xvfb draws in software, so these numbers show that the benchmark runs on both applications; they do not decide how GAIA compares with DS9.
GAIA ran on Tk 8.6.13 and DS9 on Tk 9.0.3, and GAIA sends its images with MIT-SHM while DS9 does not; every time includes a round trip to the X server, so both are timed until the server has drawn what it was sent.
GAIA's cube set was not run: the installed `gaia_wish` crashes opening any NDF cube, because it was linked against `libhdf5.so.103` while HDS now uses `libhdf5.so.310` (the crash is in `H5E_clear_stack`, from `hdsOpen` in `gaiaCreateNDF`).
GAIA needs relinking before its cube operations can be measured.

Each cell is the median time of one step in milliseconds; `*` marks a cell whose slowest repetition took more than 1.5 times as long as its fastest, and `!` (absent here) one measured while the load average was above half the CPUs.

#### f32-4k (ms per step)

| op | ds9 xvfb | gaia xvfb |
|---|---|---|
| load | 518.96 | 71.65 |
| zoom_2 | 56.55 | 14.95 |
| zoom_0.5 | 58.13 | 11.76 |
| zoom_0.125 | 30.28 | 6.39 |
| pan_half | 54.90 | 11.17 |
| cut_drag | 61.05 | 11.54 |
| cmap_change | 57.73 | 17.48 |

#### f32-8k (ms per step)

| op | ds9 xvfb | gaia xvfb |
|---|---|---|
| load | 1829.82 | 97.91 |
| zoom_2 | 57.03 | 17.75 |
| zoom_0.5 | 57.38 | 19.16 |
| zoom_0.125 | 52.72 | 20.95 |
| pan_half | 54.93 | 18.67 |
| cut_drag | 60.51 | 11.35 |
| cmap_change | 56.46 | 23.52 |

#### i16-4k (ms per step)

| op | ds9 xvfb | gaia xvfb |
|---|---|---|
| load | 283.60 | 66.59 |
| zoom_2 | 55.26 | 14.29 |
| zoom_0.5 | 56.67 | 11.42 |
| zoom_0.125 | 30.16 | 6.17 |
| pan_half | 53.65 | 10.38* |
| cut_drag | 59.00 | 10.55 |
| cmap_change | 54.82 | 16.12 |

#### cube-f32 (ms per step)

| op | ds9 xvfb |
|---|---|
| load | 107.73 |
| zoom_2 | 59.70 |
| zoom_0.5 | 31.12 |
| zoom_0.125 | 23.38 |
| pan_half | 43.43 |
| cut_drag | 40.17 |
| cmap_change | 35.67 |
| plane_step | 39.54 |
| animate | 39.56 |


On every image operation here GAIA is faster than DS9: 2.4 to 5.6 times for zoom, pan, cut and color map changes, and 4 to 19 times for loading.
DS9's time follows the area it draws: about 21 ms per command plus about 30 ms per million screen pixels (30 ms for the 512 × 512 pixels of f32-4k at zoom 1/8, 53 ms for the 1024 × 1000 of f32-8k at zoom 1/8, and 21 ms for the 256 × 256 quick set), which gives the 55 to 60 ms of a full 1200 × 1000 image area.
Nothing here shows GAIA slower than DS9, so stage 3's speed work has no known starting point yet; the maintainer's runs on real displays decide that.

### Maintainer's Linux machine (`x11-local`, `xwayland`)

To be filled in from `summarize.py --markdown`, with, for each operation, how GAIA compares with DS9, and any operation where GAIA is slower.
Leave out `pan_half` on `cube-f32` from the comparison: GAIA cannot scroll an image narrower than its image area, so it times no work there (see the benchmark's `README.md`).

### Maintainer's Mac (`xquartz`, `aqua`)

To be filled in in the same way.

## Stage 1

### Installed versions

Stage 1 updated the Tcl/Tk stack of the `star-ntk` installation, a copy of `star-dev`, with each package's release imported on its `vendor` branch and Starlink's changes ruled on in `thirdparty/tclsys/UPSTREAM.md`:

| package | `star-dev` | `star-ntk` |
|---|---|---|
| Tcl | 8.6.13 | 8.6.19 |
| Tk | 8.6.13 | 8.6.19 |
| itcl | 4.2.3 | 4.3.9 |
| itk | 4.1.0 | 4.2.3 |
| iwidgets | 4.1.1 | 4.1.1 |
| TclX | 8.4 | 8.6.3 |
| tdom | 0.8.3 | 0.9.6 |
| tkimg | 1.4.16 | 2.2.0 |
| BLT | 2.5 | 2.5 |

BLT, tcllibs, StarTcl, skycat, KAPPA, CCDPACK, POLPACK and GAIA were rebuilt against the new stack; the obsolete PGPLOT, which `star-dev` still holds from before Giza replaced it, is not installed.

### Checks

`docs/superpowers/checks/tclstack/star-ntk.json` has every check passing on `star-ntk`: the versions of each package, Tcl's and Tk's own commands, itcl, iwidgets, TclX, tdom, tkimg, BLT, an ADAM task, LUTEDIT, STARDEMO, POLKA, CCDALIGN, GAIA's benchmark, GAIA's display of an image, gaia3d and the camera check.
Every file the checks loaded is in `star-ntk`.
On `star-dev` (`baseline-star-dev.json`) GAIA's benchmark fails loading the cube, because its `gaia_wish` was linked against an older HDF5; the rebuilt GAIA opens cubes.

### Speed

Files `applications/gaia/benchmark/results/2027-01-01-slac-build-gaia-xvfb-{dev,ntk}.jsonl`, on `slac-build` under Xvfb, with `star-dev` run before and after `star-ntk` in one X session, each with only its own installation's settings.
The load average was 15 to 17 on 128 threads.
`star-dev`'s column is the faster of its two runs.

#### f32-4k (ms per step)

| op | gaia xvfb-dev | gaia xvfb-ntk |
|---|---|---|
| load | 69.69 | 66.76 |
| zoom_2 | 14.49 | 14.90 |
| zoom_0.5 | 11.69 | 10.84 |
| zoom_0.125 | 6.30 | 6.10 |
| pan_half | 11.11 | 10.28 |
| cut_drag | 11.41 | 10.55 |
| cmap_change | 16.78 | 16.05 |

#### f32-8k (ms per step)

| op | gaia xvfb-dev | gaia xvfb-ntk |
|---|---|---|
| load | 95.68 | 95.05 |
| zoom_2 | 16.81 | 16.90 |
| zoom_0.5 | 18.92 | 18.22 |
| zoom_0.125 | 20.77 | 20.73 |
| pan_half | 18.24 | 17.57 |
| cut_drag | 11.33 | 10.52 |
| cmap_change | 23.27 | 22.67 |

#### i16-4k (ms per step)

| op | gaia xvfb-dev | gaia xvfb-ntk |
|---|---|---|
| load | 64.50 | 64.95 |
| zoom_2 | 14.11 | 14.41 |
| zoom_0.5 | 10.27 | 10.33 |
| zoom_0.125 | 5.70 | 5.65 |
| pan_half | 10.11 | 10.11 |
| cut_drag | 10.52 | 10.50 |
| cmap_change | 16.01 | 16.13 |

#### cube-f32 (ms per step)

| op | gaia xvfb-ntk |
|---|---|
| load | 130.60 |
| zoom_2 | 14.93 |
| zoom_0.5 | 5.60 |
| zoom_0.125 | 2.42 |
| pan_half | 0.09 |
| cut_drag | 9.56 |
| cmap_change | 15.00 |
| plane_step | 11.71 |
| animate | 11.56 |

On every image operation `star-ntk`'s median is within 3% of the faster `star-dev` run or faster than it, by up to 7.5% (cut dragging and panning on f32-4k, cut dragging on f32-8k); the two `star-dev` runs differ by at most 2.9%.
So the new stack costs GAIA no speed here.

These are GAIA's first cube numbers.
Loading the 1024 × 1024 × 256 cube takes 131 ms, against DS9's 108 ms in stage 0, and each other cube operation but the pan is 2.4 to 9.6 times faster than DS9's: 11.7 ms a plane step and 11.6 ms an animation frame, against 39.5 and 39.6 ms.
The cube's pan does not measure a redraw: at zoom 1 its 1024 columns fit in the 1200-pixel canvas, so GAIA's canvas has nothing to scroll (0.09 ms), while DS9 moves the image (43 ms).

## Camera

`applications/gaia/benchmark/camera_check.py` under Xvfb on the build host: `PASS`.
`rtdServer`, GAIA with `-ukirt_ql 1` and `tRtd` at 512 × 512 attached (`camera attach` 1), and the pixel values changed between frames (9, 24, 39).
No processes or SysV IPC objects were left behind.
The real-display run is the maintainer's.

## Retina spike

Probe in `retina/`.
On the build host, areas `a` (photo) and `b` (`XPutImage` item) are `sharp` at scale 1, which shows the probe and `png_check.py` work; a blank region reads `blurred` as a control.
Found on the way, from Tk 8.6.19's source:

- Tk Aqua makes every pixmap at one pixel per point, and the canvas draws its items through such a pixmap, so no canvas item can reach the backing scale in Tk 8.6 however it draws.
  This predicts `a` and `b` will not be `sharp` on a Retina Mac.
- `TkMacOSXSetupDrawingContext` is not exported, so area `c` is a small Tk window that draws a `CGImage` with the view's own context inside `drawRect:` (`retina/retinaprobe_aqua.m`).

Effect on the design: if the Mac run confirms this, the StarTcl widget takes the Aqua-only path of the design's "Retina" section (a window, not a canvas item, drawing a `CGImage` into its `NSView`), and RTD stays at point resolution on Retina, which the design accepts.
The widget's way of reaching the screen (stage 5) waits for the Mac result.

## VTK spike

Probe in `vtk/`: VTK v9.7.3's `vtkTkRenderWidget` shows a scene made in C++ (smart volume mapper, marching-cubes surface, image plane widget, orientation marker) and passes all four checks under Xvfb: backend `vtkXOpenGLRenderWindow`, export at 600 × 500 with the scene drawn, 800 × 600 after resizing, and the camera turning on a button 1 drag.
VTK took 906 s to build with `-j 32`.
Found on the way:

- VTK 9.7.3 builds its Tk module only with Python wrapping on, although the module uses no Python; a one-line patch (`vtk/vtk-use-tk-without-python.patch`) makes `VTK_USE_TK` a plain option.
  Under the vendor scheme our VTK carries it on `master`.
- The widget refuses a render window that already has a window, and enabling VTK's interactor or widgets renders; gaia3d's C++ must enable them after the widget has taken the render window.
- On X11 the widget casts any render window to `vtkXOpenGLRenderWindow`.

Effect on the design: none so far on Linux; stage 6 goes ahead as designed if the Mac run passes.
The VTK package of stage 1 needs the patch above.

## What VTK's WebGPU backend lacks for gaia3d

`vtk/webgpu_audit.py --gaia3d applications/gaia/gaia3d --vtk-src VTK` was run against VTK v9.7.3.
A class is backend-dependent when `Rendering/OpenGL2` or `Rendering/VolumeOpenGL2` overrides it through the object factory, or defines it; WebGPU is `yes` when `Rendering/WebGPU` overrides or defines it too.

The classes gaia3d names directly that depend on the backend are all in WebGPU except `vtkTextActor`.
The table does not show classes that gaia3d's classes create internally, and three of those matter:

- `vtkFixedPointVolumeRayCastMapper` (gaia3d's volume rendering) computes on the CPU but shows its result through `vtkRayCastImageDisplayHelper`, which OpenGL2 overrides and WebGPU does not.
- `vtkImagePlaneWidget` makes a `vtkTexture` (in WebGPU) and a `vtkTextActor` (not in WebGPU).
- The GPU volume mapper that `vtkSmartVolumeMapper` picks, `vtkGPUVolumeRayCastMapper`, is not in WebGPU.

WebGPU in v9.7.3 therefore lacks volume rendering and text, which gaia3d needs.
These, and `vtkImageSliceMapper`, `vtkTextMapper` and `vtkTextActor3D`, are the OpenGL2 overrides that WebGPU does not have.
The OpenGL backend stays gaia3d's backend; WebGPU can be taken up once VTK has these, with the Tk widget changed to host it (see `vtk/README.md`: the widget casts to `vtkXOpenGLRenderWindow` on X11).

| Class | Uses | Backend-dependent | WebGPU |
|---|---:|---|---|
| `vtkPolyDataMapper` | 12 | yes | yes |
| `vtkRenderer` | 12 | yes | yes |
| `vtkActor` | 8 | yes | yes |
| `vtkProperty` | 8 | yes | yes |
| `vtkCamera` | 2 | yes | yes |
| `vtkRenderWindow` | 2 | yes | yes |
| `vtkTextActor` | 2 | yes | no |
| `vtkAstTransform` | 41 | no | – |
| `vtkImageData` | 22 | no | – |
| `vtkG3DText` | 12 | no | – |
| `vtkImageImport` | 12 | no | – |
| `vtkMath` | 12 | no | – |
| `vtkPolyData` | 12 | no | – |
| `vtkLookupTable` | 11 | no | – |
| `vtkFollower` | 9 | no | – |
| `vtkG3DTxExt` | 9 | no | – |
| `vtkTransformPolyDataFilter` | 9 | no | – |
| `vtkColorTransferFunction` | 8 | no | – |
| `vtkForwardTransform` | 8 | no | – |
| `vtkUnsignedCharArray` | 8 | no | – |
| `vtkVectorText` | 8 | no | – |
| `vtkTclCommandArgStruct` | 7 | no | – |
| `vtkTransform1` | 7 | no | – |
| `vtkCommand` | 6 | no | – |
| `vtkG3DAttr` | 6 | no | – |
| `vtkPoints` | 6 | no | – |
| `vtkAbstractTransform` | 5 | no | – |
| `vtkBackwardTransform` | 5 | no | – |
| `vtkG3DCap` | 5 | no | – |
| `vtkG3DFlush` | 5 | no | – |
| `vtkG3DLine` | 5 | no | – |
| `vtkG3DMark` | 5 | no | – |
| `vtkG3DQch` | 5 | no | – |
| `vtkSuperquadricSource` | 5 | no | – |
| `vtkImageStencil` | 4 | no | – |
| `vtkLightKit` | 4 | no | – |
| `vtkMatrix4x4` | 4 | no | – |
| `vtkObject` | 4 | no | – |
| `vtkProgrammableGlyphFilter` | 4 | no | – |
| `vtkPropAssembly` | 4 | no | – |
| `vtkTkRenderWidget` | 4 | no | – |
| `vtkTransform` | 4 | no | – |
| `vtkArrayData` | 3 | no | – |
| `vtkDataSetMapper` | 3 | no | – |
| `vtkDoubleArray` | 3 | no | – |
| `vtkIdList` | 3 | no | – |
| `vtkPolyDataToImageStencil` | 3 | no | – |
| `vtkWarpTransform` | 3 | no | – |
| `vtkDataSet` | 2 | no | – |
| `vtkFixedPointVolumeRayCastMapper` | 2 | no | – |
| `vtkImagePlaneWidget` | 2 | no | – |
| `vtkIndent` | 2 | no | – |
| `vtkIntArray` | 2 | no | – |
| `vtkLODActor` | 2 | no | – |
| `vtkLODProp3D` | 2 | no | – |
| `vtkLineSource` | 2 | no | – |
| `vtkPropCollection` | 2 | no | – |
| `vtkTclUtil` | 2 | no | – |
| `vtkTk` | 2 | no | – |
| `vtkUniformGrid` | 2 | no | – |
| `vtkVolumeProperty` | 2 | no | – |
| `vtkAxesActor` | 1 | no | – |
| `vtkCellArray` | 1 | no | – |
| `vtkCellType` | 1 | no | – |
| `vtkCxxRevisionMacro` | 1 | no | – |
| `vtkDataSetAlgorithm` | 1 | no | – |
| `vtkDiscreteMarchingCubes` | 1 | no | – |
| `vtkGenericRenderWindowInteractor` | 1 | no | – |
| `vtkGetMacro` | 1 | no | – |
| `vtkImagePlaneWideget` | 1 | no | – |
| `vtkJPEGWriter` | 1 | no | – |
| `vtkLargeRenderedImage` | 1 | no | – |
| `vtkLinearExtrusionFilter` | 1 | no | – |
| `vtkMarchingCubes` | 1 | no | – |
| `vtkObjectFactory` | 1 | no | – |
| `vtkOrientationMarkerWidget` | 1 | no | – |
| `vtkOutlineFilter` | 1 | no | – |
| `vtkOutlineSource` | 1 | no | – |
| `vtkPNGWriter` | 1 | no | – |
| `vtkPiecewiseFunction` | 1 | no | – |
| `vtkPointData` | 1 | no | – |
| `vtkPostScriptWriter` | 1 | no | – |
| `vtkProp` | 1 | no | – |
| `vtkRenderLargeImage` | 1 | no | – |
| `vtkSetMacro` | 1 | no | – |
| `vtkStandardNewMacro` | 1 | no | – |
| `vtkTIFFWriter` | 1 | no | – |
| `vtkTemp` | 1 | no | – |
| `vtkTextProperty` | 1 | no | – |
| `vtkTypeRevisionMacro` | 1 | no | – |
| `vtkVector` | 1 | no | – |

Effect on the design: gaia3d is built for the OpenGL backend, with nothing that rules out WebGPU later.
Moving to WebGPU needs VTK to add volume rendering and text to it, and `vtkTkRenderWidget` to host a non-OpenGL window.
