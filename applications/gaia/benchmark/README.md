# GAIA and DS9 display benchmark

This directory times the same image display operations in GAIA and in SAOImage DS9, on the same data and machine.
It is not built or installed.

## What is measured

Each operation is timed from the command to the window being painted.
Both applications are Tk programs, and both adapters wait for the paint in the same way (`update idletasks` and `update`), so the times compare.
After the adapter's wait, `bench.tcl` makes a round trip to the X server (`winfo pointerxy .`), so the time also covers the server drawing what it was sent.
This matters because GAIA sends its image with MIT-SHM, which returns to GAIA before the server has copied the pixels, while DS9 sends it through the socket.

| Operation | What is timed | Repetitions |
|---|---|---|
| `load` | Opening the file and showing it at zoom 1 | 3 |
| `zoom_2`, `zoom_0.5`, `zoom_0.125` | Changing the zoom from 1 | 5 |
| `pan_half` | Moving the view by half the width of the window | 10 |
| `cut_drag` | 50 cut-level changes in a row, as when dragging | 3 |
| `cmap_change` | Changing between the `grey` and `heat` color maps | 10 |
| `plane_step` | 50 cube planes in a row (cubes only) | 3 |
| `animate` | Every plane of a cube once (cubes only) | 1 |

Every operation also runs once untimed first.
The image area is 1200 by 1000 screen pixels in both applications.

## Data

`make_data.py --out DIR` writes the sets below, about 1.4 GB in all.
A set that is already there and complete is kept.

| Name | Size | Type |
|---|---|---|
| `f32-4k` | 4096 × 4096 | 32-bit float |
| `f32-8k` | 8192 × 8192 | 32-bit float |
| `i16-4k` | 4096 × 4096 | 16-bit integer |
| `cube-f32` | 1024 × 1024 × 256 | 32-bit float spectral cube |
| `quick-f32`, `quick-cube` | 256 × 256, 128 × 128 × 16 | for tests |

## Running it

Python 3.9 or later with numpy, and a display.
Close other programs first, and do not use the machine during the run.

```
python3 make_data.py --out DATA
python3 run_bench.py --app gaia --prefix $STARLINK_DIR --data DATA \
    --sets f32-4k,f32-8k,i16-4k,cube-f32 --label LABEL \
    --out results/YYYY-MM-DD-MACHINE-gaia-LABEL.jsonl
python3 run_bench.py --app ds9 --ds9 /path/to/ds9 --data DATA \
    --sets f32-4k,f32-8k,i16-4k,cube-f32 --label LABEL \
    --out results/YYYY-MM-DD-MACHINE-ds9-LABEL.jsonl
```

`LABEL` says what drew the window: `x11-local` (Linux, X11 session), `xwayland` (Linux, Wayland session), `xquartz` (GAIA on macOS today), `aqua` (native macOS), or `xvfb` (tests only).
Add the machine to `results/MACHINES.md`: CPU, memory, GPU, operating system, desktop, screen size and scale, and the versions of GAIA, DS9 and Tk.

The application runs with its own temporary `HOME`, `ADAM_USER`, `HDS_SCRATCH`, `AGI_USER` and `RTD_REMOTE_DIR`, so a GAIA you are already running is not disturbed.
It is stopped when the run ends, fails, or exceeds `--timeout` (1800 s by default).

## Reading the results

```
python3 summarize.py --markdown results/*.jsonl
```

This prints one table per data set, with the median time of one step in milliseconds.
A cell ends with `*` when the slowest repetition took more than 1.5 times as long as the fastest, and with `!` when the machine was busy (load average above half its CPUs at the start or the end of the operation); such numbers should be measured again.
GAIA scrolls its canvas to pan, and cannot scroll an image narrower than the image area at zoom 1, while DS9 pans freely; so `pan_half` on `cube-f32` (1024 wide) and the quick sets does not compare the two applications.

## Adapters

`gaia_adapter.tcl` and `ds9_adapter.tcl` define, in namespace `::bench::app`, the procedures that `bench.tcl` calls:
`open PATH`, `zoom FACTOR`, `pan DX DY`, `cut LOW HIGH`, `cmap NAME`, `nplanes`, `plane N`, `sync` and `info`.
`info` must work before an image is loaded.
Because an adapter defines `info` and `open`, code inside the namespace must call Tcl's own commands as `::info` and `::open`.

## Tests

```
python3 -m pytest tests
```

The tests that start a Tk program need a display and are skipped without one.
