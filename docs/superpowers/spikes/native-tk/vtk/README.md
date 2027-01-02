# VTK spike

This spike asks whether VTK 9, which has no Tcl wrapping, can still show gaia3d's kind of scene in Tk when the scene is made and driven from C++.
The scene is put on screen by VTK's own `vtkTkRenderWidget`, which VTK 9 still ships in its `RenderingTk` module.

`vtkprobe.cxx` is a Tcl package that builds a 64³ synthetic cube shown three ways: with `vtkSmartVolumeMapper`, as a `vtkMarchingCubes` surface and with a `vtkImagePlaneWidget`.
It also adds a `vtkOrientationMarkerWidget`.
It passes Tk's mouse events to a `vtkGenericRenderWindowInteractor` with `vtkInteractorStyleTrackballCamera`.
Every object is made through VTK's object factory, so no `vtkOpenGL*` class is named, as in gaia3d's C++ to come.

| Command | Result |
|---|---|
| `vtkprobe::create` | builds the scene; returns `Addr=0x…` of the render window, for `vtkTkRenderWidget -rw` |
| `vtkprobe::event TYPE X Y` | `press1`, `motion`, `release1`, `wheelup` or `wheeldown` at X Y |
| `vtkprobe::camera` | the camera position |
| `vtkprobe::export PATH` | renders with `vtkWindowToImageFilter` and writes a PNG |
| `vtkprobe::backend` | the render window's class name |

`probe.tcl -test` checks four things:

1. the backend is `vtkXOpenGLRenderWindow` on X11 or `vtkCocoaRenderWindow` on Aqua;
2. a 600 × 500 export in which more than 5% of the pixels differ from the background;
3. an 800 × 600 export after `wm geometry . 800x600`;
4. the camera moves after a button 1 drag sent with `event generate`.

## What the spike found

- **VTK 9.7.3 builds `RenderingTk` only with Python wrapping.**
  `VTK_USE_TK` is a `cmake_dependent_option` on `VTK_WRAP_PYTHON`, so with Python wrapping off it is forced off, and the module is dropped without a message.
  The widget uses no Python.
  `vtk-use-tk-without-python.patch` makes `VTK_USE_TK` a plain option, and `build-vtk.sh` applies it.
  Under the vendor scheme, this patch is one that our VTK would carry on `master`.
- **A `VTK_GROUP_ENABLE_*` group set to `NO` forbids the dependencies of the modules asked for** (for example `ImagingMath` for `RenderingVolumeOpenGL2`), so `build-vtk.sh` sets the groups to `DONT_WANT`.
- **The widget refuses a render window that already has its own window.**
  Enabling the interactor or an interaction widget renders, which creates that window.
  So `vtkprobe` enables them from an idle callback after `vtkTkRenderWidget` has taken the render window; gaia3d's C++ has to keep that order.
- **`vtkImagePlaneWidget` takes button 1 presses on the plane**, as gaia3d relies on; the camera test drags clear of the plane.
- **On X11 the widget casts any render window to `vtkXOpenGLRenderWindow`** (`vtkTkRenderWidget_MakeRenderWindow`), so it can only host the OpenGL backend there; a WebGPU window would need a change to the widget.
- At exit VTK warns that the Tk widget is destroyed before its render window; gaia3d should release the render window before destroying the widget.

## On Linux (done)

```sh
./build-vtk.sh $P $S/vtk 32      # VTK v9.7.3: 906 s, then 115 s to add RenderingTk
cmake -S . -B $S/vtk/probe-build -DVTK_DIR=$S/vtk/install/lib64/cmake/vtk-9.7 -DTCLTK_PREFIX=$P
cmake --build $S/vtk/probe-build
HOME=$(mktemp -d) LD_LIBRARY_PATH=$S/vtk/install/lib64:$P/lib ../xvfb/xvfb-run.sh \
    $P/bin/wish probe.tcl -vtk $S/vtk/install/lib64 -lib $S/vtk/probe-build/vtkprobe.so -test
```

This prints `PASS` under Xvfb, with Mesa's software GLX.
Use the system `cmake` and compilers, not those of another environment such as conda.

## On the Mac (maintainer)

1. Build Tcl and Tk for Aqua as in `../retina/README.md` (`$MS/tk-aqua`).
2. Build VTK against it: `./build-vtk.sh $MS/tk-aqua $MS/vtk $(sysctl -n hw.ncpu)`.
   Expected: `$MS/vtk/install/lib/libvtkRenderingTk-9.7.dylib` exists.
   Note the build time.
3. Build the probe:
   `cmake -S . -B $MS/vtk/probe-build -DVTK_DIR=$MS/vtk/install/lib/cmake/vtk-9.7 -DTCLTK_PREFIX=$MS/tk-aqua && cmake --build $MS/vtk/probe-build`.
4. Run the test:
   `DYLD_LIBRARY_PATH=$MS/vtk/install/lib $MS/tk-aqua/bin/wish8.6 probe.tcl -vtk $MS/vtk/install/lib -lib $MS/vtk/probe-build/vtkprobe.dylib -test`.
   Expected: `PASS`.
5. Run it again without `-test` and use the window by hand.
   Rotate with button 1 and zoom with the wheel, resize the window, and move it to another screen if there is one.
   Check whether the picture is at full Retina resolution: thin lines and the axes' labels should be as crisp as the window's title.
6. Put in `../RESULTS.md`: the test result, what worked and what did not by hand, the Retina answer, the Mac model, the macOS version and the build time.

What the results mean:

- If it passes, gaia3d's port (stage 6) goes ahead as designed.
- If the widget fails in Tk Aqua 8.6, the design is revisited before stage 6, with what failed.
