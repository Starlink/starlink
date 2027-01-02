# Retina spike

This spike asks whether Tk Aqua 8.6 shows a Cairo picture at the full resolution of a Retina display.
The answer decides how the StarTcl widget reaches the screen on macOS, and whether RTD can show images at full resolution there.

`probe.tcl` shows the same 200 × 200 point test picture in three areas:

| Area | How the picture gets there |
|---|---|
| `a` | Cairo at 1× into a Tk photo with `Tk_PhotoPutBlock`, shown as a canvas image item |
| `b` | Cairo at 1× drawn with Tk's `XPutImage` by a canvas item's display procedure, as RTD does |
| `c` | Cairo at the window's backing scale, drawn as a `CGImage` into the toplevel's `NSView` from inside `drawRect:` (macOS only) |

The picture is white with a checkerboard of 1 device pixel squares in its top left quarter, 1 device pixel lines at 0°, 45° and 90° in its top right quarter, and text at 8, 12 and 24 points below.
`png_check.py` looks at the checkerboard in a screenshot and prints `sharp` when more than 90% of adjacent device pixels differ, `blurred` when fewer than 10% do, and `unclear` otherwise.
A picture doubled pixel for pixel gives about 50%, which is `unclear`.

## Why area `c` is a window, not a canvas item

Tk 8.6.19 makes every Aqua pixmap at one pixel per point (`XCreatePixmap` in `macosx/tkMacOSXSubwindows.c` sets the bitmap size to the size in points), and the canvas draws all its items into such a pixmap before copying it to the window.
So a canvas item cannot reach the backing scale however it draws.
`TkMacOSXSetupDrawingContext`, which Tk's own image code uses to draw into a window, is `MODULE_SCOPE` and cannot be called from an extension.
Area `c` is therefore a small Tk window (`retinaprobe::cgview`, in `retinaprobe_aqua.m`) placed on the canvas as a window item.
It takes the view from the public stub `TkMacOSXGetRootControl` and draws with the view's own `CGContext` while Tk is inside `drawRect:`, which is where Tk Aqua handles Expose events and runs idle callbacks.

## Files

- `build-tk-aqua.sh`: builds the newest Tcl and Tk 8.6 release (newest `core-8-6-N` tag) for Aqua into `$MS/tk-aqua`, with Tk's private headers.
- `build-probe.sh PREFIX OUTDIR`: builds `retinaprobe.dylib` (macOS) or `retinaprobe.so` against the Tk in `PREFIX`, with the Tcl and Tk stubs and Cairo from `pkg-config`.
- `retinaprobe.c`, `retinaprobe.h`, `retinaprobe_aqua.m`: the probe library.
- `probe.tcl ?-lib PATH? ?-shot FILE.png?`: shows the three areas and prints `area NAME X Y W H` in points, in screen coordinates, then `scale S`.
- `png_check.py SCREENSHOT.png X Y W H SCALE`: the check; X Y are relative to the screenshot's top left corner.

## On Linux (done)

Areas `a` and `b` run against the X11 Tk of the Starlink build, under Xvfb, at scale 1:

```sh
./build-probe.sh $P $S/retina
HOME=$(mktemp -d) ../xvfb/xvfb-run.sh $P/bin/wish probe.tcl -lib $S/retina/retinaprobe.so -shot $S/retina/linux.png
python3 png_check.py $S/retina/linux.png 30 30 200 200 1   # area a
python3 png_check.py $S/retina/linux.png 260 30 200 200 1  # area b
```

Both print `sharp`, as scale 1 has nothing to lose; this shows that the probe and the check work.
Build with the system `pkg-config` first on `PATH`: a Cairo from another environment (conda, for one) does not match the FreeType that Tk loads, and `load` fails with an undefined symbol.

## On a Retina Mac (maintainer)

1. Install Cairo: `brew install cairo pkg-config`.
2. Build Tcl and Tk for Aqua: `MS=~/scratch/native-tk ./build-tk-aqua.sh`.
   Expected: the last line is `Tk 8.6.N aqua`.
3. Build the probe: `./build-probe.sh $MS/tk-aqua $MS/retina`.
4. Run it, on the Retina display, and leave the window open:
   `$MS/tk-aqua/bin/wish8.6 probe.tcl -lib $MS/retina/retinaprobe.dylib`.
   Expected: three `area` lines and `scale 2.0`.
5. For each area, from another terminal, take a screenshot of exactly that area, using the numbers its `area` line printed:
   `screencapture -x -R X,Y,200,200 $MS/retina/NAME.png`.
   Give Terminal permission to record the screen if macOS asks.
6. Check each one: `python3 png_check.py $MS/retina/NAME.png 0 0 200 200 2`.
7. Look at the window too: area `c` should be upright and in its place, level with `a` and `b`.
   If it is missing or misplaced, note that; the placement code, not the resolution, is then at fault.
8. Put in `../RESULTS.md`: the result for each area (`sharp`, `blurred` or `unclear`, and the fraction it printed), the Mac model, the macOS version, the Tk patch level and the backing scale.

What the results mean:

- If `a` or `b` is `sharp`, the StarTcl widget and RTD can use Tk's image functions as planned.
- If only `c` is `sharp`, the widget gets the Aqua-only path of the design's "Retina" section (a window drawing a `CGImage` into its `NSView`, as `retinaprobe_aqua.m` does), and RTD stays at point resolution.
- If none is `sharp`, the design is revisited before stage 5.
