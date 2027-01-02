# Stage 0 results: native Tk benchmark and spikes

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
