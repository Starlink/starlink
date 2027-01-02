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

## Benchmark

### Build host, under Xvfb

Machine `slac-build` in `applications/gaia/benchmark/results/MACHINES.md`; files `results/2027-01-01-slac-build-{gaia,ds9}-xvfb.jsonl`.
The node is shared and was busy (load average 33 to 40 on 128 threads), and Xvfb draws in software, so these numbers show that the benchmark runs on both applications; they do not decide how GAIA compares with DS9.
GAIA's cube set was not run: the installed `gaia_wish` crashes opening any NDF cube, because it was linked against `libhdf5.so.103` while HDS now uses `libhdf5.so.310` (the crash is in `H5E_clear_stack`, from `hdsOpen` in `gaiaCreateNDF`).
GAIA needs relinking before its cube operations can be measured.

#### f32-4k (ms per step)

| op | ds9 xvfb | gaia xvfb |
|---|---|---|
| load | 519.35 | 70.21 |
| zoom_2 | 56.83 | 14.54 |
| zoom_0.5 | 61.46 | 11.72 |
| zoom_0.125 | 29.73 | 6.31 |
| pan_half | 54.96 | 11.23 |
| cut_drag | 60.39 | 11.53 |
| cmap_change | 56.96 | 17.03 |

#### f32-8k (ms per step)

| op | ds9 xvfb | gaia xvfb |
|---|---|---|
| load | 1829.78 | 97.82 |
| zoom_2 | 57.20 | 16.94 |
| zoom_0.5 | 57.09 | 18.71 |
| zoom_0.125 | 52.66 | 21.35 |
| pan_half | 56.53 | 18.75 |
| cut_drag | 60.82 | 11.35 |
| cmap_change | 56.55 | 23.29 |

#### i16-4k (ms per step)

| op | ds9 xvfb | gaia xvfb |
|---|---|---|
| load | 283.91 | 70.35 |
| zoom_2 | 56.05 | 15.71 |
| zoom_0.5 | 56.05 | 11.89* |
| zoom_0.125 | 29.25 | 6.24 |
| pan_half | 53.12 | 10.92 |
| cut_drag | 59.17 | 10.60 |
| cmap_change | 54.84 | 15.91 |

#### cube-f32 (ms per step)

| op | ds9 xvfb |
|---|---|
| load | 111.84 |
| zoom_2 | 58.12 |
| zoom_0.5 | 30.98 |
| zoom_0.125 | 23.06 |
| pan_half | 44.20* |
| cut_drag | 40.07 |
| cmap_change | 35.61 |
| plane_step | 39.42 |
| animate | 39.94 |


On every image operation here GAIA is faster than DS9: about 3 to 5 times for zoom, pan, cut and color map changes, and 4 to 19 times for loading.
DS9's interactive operations sit near a floor of about 55 ms whatever the image size (about 20 ms on the 256² quick set), which suggests a fixed cost per command in DS9 under Xvfb rather than work on the pixels; GAIA uses MIT-SHM and DS9 does not.
Nothing here shows GAIA slower than DS9, so stage 3's speed work has no known starting point yet; the maintainer's runs on real displays decide that.

### Maintainer's Linux machine (`x11-local`, `xwayland`)

To be filled in from `summarize.py --markdown`, with, for each operation, how GAIA compares with DS9, and any operation where GAIA is slower.

### Maintainer's Mac (`xquartz`, `aqua`)

To be filled in in the same way.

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
