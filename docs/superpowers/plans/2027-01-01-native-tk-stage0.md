# Native Tk Stage 0: Benchmark and Spikes Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Before any code changes, measure GAIA and SAOImage DS9 on the same data and machines, show that RTD's real-time camera works, and answer the two questions that could change the design: whether a Cairo picture can be shown at full Retina resolution in Tk Aqua 8.6, and whether VTK 9's `vtkTkRenderWidget` works in Tk 8.6 from C++ with no Tcl wrapping.

**Architecture:** A benchmark in `applications/gaia/benchmark/` runs the same timed operations in either application through a small Tcl adapter per application, and writes one JSON line per measurement.
A Python driver starts the application in a private environment, waits for the run to finish, and stops it by process id.
The spikes are throwaway programs under `docs/superpowers/spikes/native-tk/`, each with a script that gives a yes or no.

**Tech Stack:** Tcl/Tk 8.6 (the installed 8.6.13 on Linux, the latest 8.6 release built as Tk Aqua for the Mac spikes), C with the Tcl and Tk stubs, C++17, Cairo, VTK 9.7.3, CMake 3.26, Python 3.9 or later with numpy, Apptainer (Xvfb on the build host).

**Spec:** `docs/superpowers/specs/2027-01-01-native-tk-design.md`, stage 0 of "Order of work", with "Performance", "The real-time camera and remote control", "Retina" and "gaia3d on modern VTK".

## Global Constraints

- Never push, and never post to GitHub. Only the maintainer does either.
- Paths: `W=/sdf/data/rubin/user/timj/work/starlink/.claude/worktrees/native-tk` (this branch), `P=/sdf/data/rubin/user/timj/star-dev` (installed Starlink, **read-only for this plan**), `S=/sdf/data/rubin/user/timj/work/scratch/native-tk` (data, builds and containers; never committed).
  On the Mac, the maintainer chooses `MS` (scratch) and `MP` (their Starlink prefix) and the steps use those names.
- The build host (this SDF machine, x86_64 Rocky Linux 9) has no display. Nothing here opens a window on a real screen: programs that need one run under Xvfb from `$S/xvfb.sif` (Task 4) with `WAYLAND_DISPLAY` unset. Only the maintainer runs things on a real display.
- Every program that is started is stopped by its process id (or its own process group, which the driver created). Nobody runs `pkill` or `killall`.
- Every GAIA run has its own temporary `HOME`, `ADAM_USER`, `HDS_SCRATCH` and `AGI_USER`, so the user's `~/.rtd-remote` and any GAIA they are running are never touched.
- System V IPC objects are removed only if this plan's run created them: the ids seen after a run and not before, owned by the user.
- Network access only to fetch sources or images into `$S` or `$MS` (VTK from `https://github.com/Kitware/VTK.git`, Tcl/Tk from `https://github.com/tcltk`, the Rocky Linux container image, DS9 binaries). Nothing is added to the Starlink build or to the submodules in this stage.
- The benchmark is kept. The spikes are throwaway: they get no tests beyond the yes-or-no script, and `docs/superpowers/spikes/native-tk/` is deleted before `native-tk` is merged.
- Tcl code runs on Tcl 8.6 and Tcl 9. C uses `Tcl_Size` through `#ifndef TCL_SIZE_MAX / typedef int Tcl_Size` and the stubs.
- Python passes `ruff check`, `ruff format --check` and `mypy --strict`. The only third-party module is numpy.
- Comments describe the code as it is, not its history or this plan.
- Prose has one sentence per line, in American English.
- Corrections to a commit of this plan use `git commit --fixup`.
- Commits end with these two lines and nothing else:
  ```
  Generated with AI

  Co-Authored-By: SLAC AI
  ```

## Review Focus

1. **The timer stopping before the window is painted.** An application that defers its redraw to an idle callback must still be timed up to the paint. Test in Task 2 (`test_sync_waits_for_deferred_paint`).
2. **An application that hangs or crashes during a run.** The driver must stop it after the timeout, report which operation it was on, and leave no process or IPC behind. Test in Task 3 (`test_timeout_stops_app_and_reports_op`).
3. **A user already running GAIA.** The benchmark must not connect to, or overwrite the `~/.rtd-remote` of, the user's GAIA. Test in Task 3 (`test_private_home`).
4. **A busy shared machine.** Results from a loaded machine must be marked, not silently mixed with good ones. Test in Task 3 (`test_summary_flags_spread_and_load`).
5. **A partly written data set** left by an interrupted `make_data.py`. It must be written again, not used. Test in Task 1 (`test_partial_file_is_rewritten`).

## Files

| File | Responsibility |
|---|---|
| `applications/gaia/benchmark/make_data.py` | Writes the benchmark FITS files and their statistics |
| `applications/gaia/benchmark/bench.tcl` | Operations, timing and JSON output, shared by both applications |
| `applications/gaia/benchmark/gaia_adapter.tcl` | The operations for GAIA |
| `applications/gaia/benchmark/ds9_adapter.tcl` | The operations for DS9 |
| `applications/gaia/benchmark/run_bench.py` | Starts an application, runs the benchmark, stops it |
| `applications/gaia/benchmark/summarize.py` | Tables from result files |
| `applications/gaia/benchmark/tests/` | Tests of the above, with `fake_adapter.tcl` |
| `applications/gaia/benchmark/results/` | Recorded results, with `MACHINES.md` |
| `applications/gaia/benchmark/README.md` | How to run it |
| `applications/gaia/benchmark/camera_check.py` | Drives GAIA from `rtdServer` and `tRtd` |
| `docs/superpowers/spikes/native-tk/xvfb/` | Container definition and `xvfb-run.sh` |
| `docs/superpowers/spikes/native-tk/retina/` | Tk Aqua build script, `retinaprobe.c`, `probe.tcl`, `png_check.py` |
| `docs/superpowers/spikes/native-tk/vtk/` | VTK build script, `vtkprobe.cxx`, `probe.tcl`, `webgpu_audit.py` |
| `docs/superpowers/spikes/native-tk/RESULTS.md` | What each spike showed, and what it means for the design |

The benchmark directory is not built or installed; no `Makefile.am` changes.

---

### Task 1: Benchmark data

**Files:**
- Create: `applications/gaia/benchmark/make_data.py`
- Test: `applications/gaia/benchmark/tests/test_make_data.py`

**Interfaces:**
- Produces: `make_data.py --out DIR [--sets NAME,...]`, writing `DIR/<name>.fits` and `DIR/<name>.json`.
  The JSON has `{"name", "shape": [nx, ny] or [nx, ny, nz], "bitpix", "min", "max", "p01", "p99", "sha256"}`, with `p01`/`p99` the 1st and 99th percentiles.
- Produces: `SETS: dict[str, DataSet]` and `write_set(out: Path, ds: DataSet) -> Path`, `DataSet` a frozen dataclass `(name: str, shape: tuple[int, ...], bitpix: int)`.

The sets, exactly:

| Name | Shape | BITPIX |
|---|---|---|
| `f32-4k` | 4096 × 4096 | -32 |
| `f32-8k` | 8192 × 8192 | -32 |
| `i16-4k` | 4096 × 4096 | 16 |
| `cube-f32` | 1024 × 1024 × 256 | -32, spectral third axis |
| `quick-f32` | 256 × 256 | -32 |
| `quick-cube` | 128 × 128 × 16 | -32, spectral third axis |

Content: a smooth gradient, 2000 Gaussian sources (30 for the quick sets), and noise, all from `numpy.random.default_rng(20270101)`, so that the histogram and cuts behave like sky data.
Every file has a celestial TAN WCS (`RA---TAN`, `DEC--TAN`, 1 arcsec pixels); the cubes add `CTYPE3 = 'VRAD'`, `CUNIT3 = 'km/s'`, so GAIA opens them as spectral cubes.
The FITS header is written by the script (80-character cards, padded to 2880 bytes), with no astropy.
Large sets are written plane by plane or in row blocks, so memory stays below 1 GB.
A file is written under a temporary name and renamed; an existing file whose size and `sha256` match its JSON is kept, and anything else is written again.

- [ ] **Step 1: Write the failing tests** in `tests/test_make_data.py`:
  - `test_header_is_valid_fits`: for `quick-f32`, the file length is a multiple of 2880, every header card is 80 ASCII characters, the header has `SIMPLE = T`, `BITPIX = -32`, `NAXIS = 2`, `NAXIS1 = 256`, `NAXIS2 = 256`, `CTYPE1 = 'RA---TAN'`, and ends with `END`.
  - `test_cube_is_spectral`: `quick-cube` has `NAXIS = 3`, `NAXIS3 = 16`, `CTYPE3 = 'VRAD'`.
  - `test_data_are_big_endian_and_match_stats`: decoding the data of `quick-f32` as `>f4` gives the `min`, `max`, `p01` and `p99` of its JSON to within 1e-6 relative.
  - `test_deterministic`: writing `quick-f32` twice into two directories gives the same `sha256`.
  - `test_existing_file_is_kept`: a second run does not change the file's modification time.
  - `test_partial_file_is_rewritten`: after truncating the FITS file to half its length, a run writes it again and its `sha256` matches the JSON.
  - `test_int16_set`: a 64 × 64 set with `bitpix=16`, written with `write_set`, has `BITPIX = 16` and decodes as `>i2`.
- [ ] **Step 2: Run them to see them fail.**
  Run: `cd $W/applications/gaia/benchmark && python3 -m pytest tests/test_make_data.py -q`
  Expected: errors, as `make_data` does not exist.
- [ ] **Step 3: Write `make_data.py`** as specified above.
- [ ] **Step 4: Run the tests, ruff and mypy.**
  Run: `python3 -m pytest tests/test_make_data.py -q && ruff check . && ruff format --check . && mypy --strict make_data.py tests/test_make_data.py`
  Expected: all pass.
- [ ] **Step 5: Write the full sets** into `$S/data` and note the time taken.
  Run: `python3 make_data.py --out $S/data`
  Expected: six FITS files and six JSON files; `cube-f32.fits` is 1,073,747,520 bytes if its header fits in one 2880-byte block (the 1,073,741,824 bytes of data padded to 1,073,744,640, plus the header).
- [ ] **Step 6: Commit** `make_data.py` and its tests: `benchmark: write the data sets for the GAIA and DS9 benchmark`.

### Task 2: The benchmark core in Tcl

**Files:**
- Create: `applications/gaia/benchmark/bench.tcl`
- Test: `applications/gaia/benchmark/tests/fake_adapter.tcl`, `applications/gaia/benchmark/tests/test_bench_tcl.py`

**Interfaces:**
- Consumes: the JSON statistics of Task 1.
- Produces: the **adapter contract**. An adapter defines these procedures in namespace `::bench::app`:

  | Procedure | Meaning |
  |---|---|
  | `open PATH` | Load a FITS file and display it at zoom 1, linear scale, cuts `p01`–`p99`, color map `grey`; do not wait |
  | `zoom FACTOR` | FACTOR is one of `1`, `2`, `0.5`, `0.125` |
  | `pan DX DY` | Move the view by DX, DY screen pixels |
  | `cut LOW HIGH` | Set the display cuts in data values |
  | `cmap NAME` | NAME is `grey` or `heat` |
  | `nplanes` | Number of planes (1 for an image) |
  | `plane N` | Show plane N, counting from 1 |
  | `sync` | Return only when everything asked for so far is painted |
  | `info` | A dict with `app`, `app_version`, `canvas_width`, `canvas_height`, and any extra keys the adapter wants recorded (GAIA: `shm`) |

- Produces: `bench::main` (no arguments), which reads the environment variables below, runs every operation on every data set, writes results, writes the done file, and returns.

  | Variable | Meaning |
  |---|---|
  | `BENCH_DATA` | Space-separated FITS paths; each has its JSON beside it |
  | `BENCH_OUT` | JSON-lines file to append to |
  | `BENCH_DONE` | File to write `ok` or `error: MESSAGE` into at the end |
  | `BENCH_LABEL` | Display label, such as `x11-local`, `xwayland`, `xquartz`, `aqua`, `xvfb` |
  | `BENCH_QUICK` | If `1`, every operation runs once, for tests |
  | `BENCH_PROGRESS` | File that holds the name of the current operation |

- Produces: `bench::json_object DICT` and `bench::json_string STRING`, which escape `"`, `\` and control characters.

The operations, exactly (each is run once untimed first, then timed `reps` times; `ms` is wall time from `clock microseconds` around the script, which ends with `app::sync`):

| `op` | Timed script | `reps` | Applies to |
|---|---|---|---|
| `load` | `open PATH; sync` | 3 | all |
| `zoom_2`, `zoom_0.5`, `zoom_0.125` | `zoom F; sync`, with `zoom 1; sync` untimed before each repetition | 5 | all |
| `pan_half` | `pan ±(canvas_width/2) 0; sync`, alternating sign | 10 | all |
| `cut_drag` | 50 × (`cut p01 H; sync`), with H going from `p99` to `max` in 50 equal steps | 3 | all |
| `cmap_change` | `cmap heat; sync` or `cmap grey; sync`, alternating | 10 | all |
| `plane_step` | 50 × (`plane N; sync`), N going up from 1 | 3 | cubes |
| `animate` | `plane N; sync` for every plane | 1 | cubes |

One JSON object per line, with keys: `app`, `app_version`, `tk_version` (`info patchlevel`), `windowing` (`tk windowingsystem`), `label`, `host`, `cpus`, `loadavg` (from `/proc/loadavg` or `sysctl -n vm.loadavg`, the first number), `date` (ISO 8601 UTC), `dataset`, `op`, `reps`, `ms` (a list), `median_ms`, `min_ms`, `steps` (50 for `cut_drag` and `plane_step`, the plane count for `animate`, else 1), `canvas` (`[w, h]`), and the extra `info` keys.

- [ ] **Step 1: Write `tests/fake_adapter.tcl`**, an adapter whose operations each take a known time: `zoom` schedules its "paint" with `after 30` and `sync` waits for it with `vwait`, so a correct `sync` measures at least 30 ms; `open` takes 10 ms; `nplanes` is 4 for a path containing `cube`.
- [ ] **Step 2: Write the failing tests** in `tests/test_bench_tcl.py`. Each runs `$P/bin/tclsh` on a small script that sources `bench.tcl` and the fake adapter, with the Task 1 quick sets:
  - `test_all_ops_written`: with `BENCH_QUICK=1`, the output has one line for each op of the table for `quick-f32`, and the cube ops as well for `quick-cube`; `BENCH_DONE` contains `ok`.
  - `test_sync_waits_for_deferred_paint`: every `zoom_*` line has `min_ms >= 30`.
  - `test_reps`: without `BENCH_QUICK`, `pan_half` has 10 values in `ms` and `load` has 3.
  - `test_json_escaping`: `bench::json_string` turns `a"b\c` plus a newline and a tab into valid JSON, as checked by Python's `json.loads`.
  - `test_error_is_reported`: when the adapter's `cmap` raises an error, `BENCH_DONE` starts with `error:` and names `cmap_change`, and the lines before it are still written.
  - `test_progress_file`: while `cut_drag` runs, `BENCH_PROGRESS` holds `quick-f32 cut_drag` (checked by a fake `cut` that copies the file's contents).
- [ ] **Step 3: Run them to see them fail.** Run: `python3 -m pytest tests/test_bench_tcl.py -q`. Expected: fail, as `bench.tcl` does not exist.
- [ ] **Step 4: Write `bench.tcl`.** It reads each data set's JSON with a small parser limited to the flat keys Task 1 writes (no tcllib).
- [ ] **Step 5: Run the tests, ruff and mypy.** Expected: all pass.
- [ ] **Step 6: Commit**: `benchmark: time display operations through an adapter`.

### Task 3: The driver and the summary

**Files:**
- Create: `applications/gaia/benchmark/run_bench.py`, `applications/gaia/benchmark/summarize.py`, `applications/gaia/benchmark/README.md`
- Test: `applications/gaia/benchmark/tests/test_run_bench.py`, `applications/gaia/benchmark/tests/test_summarize.py`

**Interfaces:**
- Consumes: the `BENCH_*` variables and `bench::main` of Task 2.
- Produces: `run_bench.py --app {gaia,ds9,fake} --data DIR --sets NAME,... --label LABEL --out FILE.jsonl [--prefix P] [--ds9 PATH] [--quick] [--timeout SECONDS]`, with exit status 0 only if the done file says `ok`.
- Produces: `summarize.py FILE.jsonl... [--markdown]`, which prints one table per data set: operations as rows, one column per `(app, label)`, each cell `median_ms` per step, and marks a cell with `*` if `max(ms)/min(ms) > 1.5` and with `!` if `loadavg > cpus / 2`.

How each application is run:

- **Everything:** a temporary directory is the new `HOME`, with `ADAM_USER`, `HDS_SCRATCH` and `AGI_USER` in it. The application is started with `start_new_session=True`. When it ends, or times out, the driver stops it: `SIGTERM` to its process group, then `SIGKILL` after 10 s. This happens in a `finally`, so an exception or Ctrl-C does the same. The default timeout is 1800 s.
- **`gaia`:** `$PREFIX/bin/gaia/gaia.sh` with the image area set to 1200 × 1000 screen pixels (the options for this are found in GAIA's and skycat's Tcl, and the adapter checks the result through `info`). The driver waits up to 120 s for `$HOME/.rtd-remote`, connects to the port it names, and sends `remotetcl {source bench.tcl; source gaia_adapter.tcl; after 0 bench::main}`. The message format is the one `$P/bin/gaia/gaiadisp` uses in `send_to_gaia`; the driver copies it from there. It then waits for the done file.
- **`ds9`:** `DS9 -geometry 1400x1200 -source RUNNER`, where `RUNNER` is a temporary Tcl file that sources `bench.tcl` and `ds9_adapter.tcl` and does `after idle bench::main`. The DS9 frame is set to 1200 × 1000 by the adapter.
- **`fake`:** `$PREFIX/bin/wish` with the fake adapter, for the tests.
- On a timeout, the driver reads `BENCH_PROGRESS` and reports `timed out in DATASET OP`.

- [ ] **Step 1: Write the failing tests** in `tests/test_run_bench.py`, using `--app fake` under Xvfb if `DISPLAY` is set, and skipped with the reason otherwise:
  - `test_fake_run`: a quick run exits 0, and its output has the ops of Task 2.
  - `test_timeout_stops_app_and_reports_op`: with a fake adapter whose `cmap` never returns and `--timeout 20`, the driver exits non-zero within 40 s, prints `timed out in quick-f32 cmap_change`, and the application's process id no longer exists.
  - `test_private_home`: the driver's environment for the application has a `HOME` that is not the user's, and the user's `~/.rtd-remote`, if any, has the same modification time and contents afterward (this test runs without a display).
- [ ] **Step 2: Write the failing tests** in `tests/test_summarize.py`, on hand-written JSON lines:
  - `test_table`: two apps and one label give two columns, and `cut_drag` shows `median_ms / 50`.
  - `test_summary_flags_spread_and_load`: a line with `ms = [10, 20]` is marked `*`, and one with `loadavg = 30, cpus = 16` is marked `!`.
- [ ] **Step 3: Run them to see them fail.** Expected: fail.
- [ ] **Step 4: Write `run_bench.py` and `summarize.py`.**
- [ ] **Step 5: Run the tests without a display**, and ruff and mypy. Expected: the display tests are skipped with the reason, the rest pass.
- [ ] **Step 6: Write `README.md`**: what is measured, the sets, how to run it for GAIA and DS9 on Linux and macOS, how to record the machine in `results/MACHINES.md`, and how to read the summary.
- [ ] **Step 7: Commit**: `benchmark: run GAIA or DS9 in a private environment and summarize the results`.

### Task 4: Xvfb on the build host, and GAIA's adapter

**Files:**
- Create: `docs/superpowers/spikes/native-tk/xvfb/xvfb.def`, `docs/superpowers/spikes/native-tk/xvfb/xvfb-run.sh`
- Create: `applications/gaia/benchmark/gaia_adapter.tcl`

**Interfaces:**
- Produces: `xvfb-run.sh COMMAND...`, which starts Xvfb from `$S/xvfb.sif` on the first free display number from 90 up, with screen `1600x1400x24` and `-nolisten tcp`, waits up to 10 s for `/tmp/.X11-unix/X<n>`, runs COMMAND with `DISPLAY=:<n>` and `WAYLAND_DISPLAY` unset, then stops that Xvfb by its process id and returns COMMAND's status.
- Produces: the GAIA adapter, implementing the contract of Task 2 through GAIA's image widget (`rtdimage` subcommands, and the canvas for panning), with `info` including `shm`: whether RTD is using MIT-SHM, from RTD's `-usexshm` setting.

`xvfb.def` starts from `docker://rockylinux/rockylinux:9` and installs `xorg-x11-server-Xvfb`, `mesa-dri-drivers` and `xorg-x11-xauth`.
Apptainer shares `/tmp` and the IPC namespace with the host by default, which X clients on the host and MIT-SHM both need.

- [ ] **Step 1: Build the container.**
  Run: `apptainer build --fakeroot $S/xvfb.sif $W/docs/superpowers/spikes/native-tk/xvfb/xvfb.def`
  Expected: `$S/xvfb.sif` exists.
  If `--fakeroot` is refused on SDF, stop and tell the maintainer; the display tests then run only on their Linux machine, and the later tasks say which steps that affects.
- [ ] **Step 2: Check it.** Run: `xvfb-run.sh $P/bin/wish <<< 'puts [winfo screen .]; exit'`. Expected: `:90.0` or the display it chose, and no Xvfb left running (`ps -u $USER | grep Xvfb` is empty).
- [ ] **Step 3: Run Task 3's display tests under Xvfb.** Expected: all pass.
- [ ] **Step 4: Write `gaia_adapter.tcl`.** The procedures are found from GAIA's own Tcl: loading as `GaiaImageCtrl` does it, zoom and color maps as the View and Color menus do, cuts as `GaiaImageCtrl`'s cut-level dialog does, and planes as `GaiaCube` does when its slider moves. `sync` is `update idletasks; update`, followed by a second `update` while RTD has a redraw pending.
- [ ] **Step 5: Run GAIA on the quick sets under Xvfb.**
  Run: `xvfb-run.sh python3 run_bench.py --app gaia --prefix $P --data $S/data --sets quick-f32,quick-cube --label xvfb --quick --out $S/results/gaia-xvfb-quick.jsonl`
  Expected: exit 0, every op present, `canvas` is `[1200, 1000]`, and `shm` is recorded.
- [ ] **Step 6: Run GAIA on the full sets under Xvfb** and print the summary. This is not a recorded result, because the host is shared and Xvfb is not a real display. It shows that the full sets fit in the timeout and finds operations that take much longer than the rest.
- [ ] **Step 7: Commit** the container files and the adapter: `benchmark: drive GAIA through its image widget`.

### Task 5: The real-time camera

**Files:**
- Create: `applications/gaia/benchmark/camera_check.py`

**Interfaces:**
- Consumes: `run_bench.py`'s private environment and process handling (imported from it, not copied).
- Produces: `camera_check.py --prefix P [--seconds 20]`, with exit status 0 if GAIA showed the camera's images.

The check:

1. Record the user's System V shared memory and semaphore ids (`ipcs -m -s`).
2. Start `$P/bin/rtdServer`, then GAIA with `-ukirt_ql 1` and the camera name `BENCHCAM` (through `RTD_CAMERA` or GAIA's `-camera` option), then `$P/bin/tRtd -c BENCHCAM`, with its speed option set to 5 images a second.
3. Through `.rtd-remote`, ask GAIA three times, one second apart, whether its image is attached to the camera (`camera attach`), its width and height, and a value that `tRtd` changes from one image to the next (found in `tRtd.C`).
4. Stop `tRtd`, GAIA and `rtdServer` by process id, in that order.
5. Remove only the IPC ids that are new and the user's, and report them.

Passing: attached in all three answers, the size equal to `tRtd`'s image size, and the value different between at least two of them.

- [ ] **Step 1: Write `camera_check.py`.**
- [ ] **Step 2: Run it under Xvfb.** Run: `xvfb-run.sh python3 camera_check.py --prefix $P`. Expected: exit 0, and `ipcs -m -s` afterward shows the same ids as before.
  If it fails, find out why before going on: a fault in the check is fixed; a fault in RTD's camera path as it is today is recorded in `RESULTS.md` (Task 10) for the maintainer, since stage 3 has to keep the camera working.
- [ ] **Step 3: Run ruff and mypy, then commit**: `benchmark: check GAIA's real-time camera with rtdServer and tRtd`.

### Task 6: DS9's adapter

**Files:**
- Create: `applications/gaia/benchmark/ds9_adapter.tcl`

**Interfaces:**
- Consumes: the adapter contract of Task 2 and `--app ds9` of Task 3.

The adapter uses DS9's own command layer, the one that XPA and SAMP commands go through, found in the `library` directory of DS9's sources (`SAOImageDS9/SAOImageDS9` on GitHub).
It does not call XPA, so no time is spent between processes.
`heat` and `grey` are DS9's `heat` and `grey` maps; scale `linear`, cuts with `scale limits`; the cube planes with DS9's cube dialog command.
`sync` is `update idletasks; update`, as in GAIA's adapter, so both are timed the same way.
`info` gives DS9's version.

- [ ] **Step 1: Get DS9 for the build host.** Download the current Linux x86_64 release from the DS9 site into `$S/ds9`, verify its checksum if one is published, and record the version.
- [ ] **Step 2: Write `ds9_adapter.tcl`.**
- [ ] **Step 3: Run DS9 on the quick sets under Xvfb.**
  Run: `xvfb-run.sh python3 run_bench.py --app ds9 --ds9 $S/ds9/ds9 --data $S/data --sets quick-f32,quick-cube --label xvfb --quick --out $S/results/ds9-xvfb-quick.jsonl`
  Expected: exit 0, every op present, `canvas` is `[1200, 1000]`.
- [ ] **Step 4: Check that both programs do the same work.** For `quick-f32` at zoom 1 after `open`, capture both windows (`xwd -root` in the container, or Tk's `image create photo -format window` through tkimg if that is available) and check by eye that each shows the whole image with cuts `p01`–`p99` and the grey map. Write down any difference that would make the timings unfair, such as DS9 smoothing or drawing a colorbar.
- [ ] **Step 5: Commit**: `benchmark: drive DS9 through its command layer`.

### Task 7: The Retina spike

**Files:**
- Create: `docs/superpowers/spikes/native-tk/retina/build-tk-aqua.sh`, `retinaprobe.c`, `probe.tcl`, `png_check.py`, `README.md`

**Interfaces:**
- Produces: `probe.tcl`, which opens one window with three 200 × 200 point areas, each showing the same Cairo test picture (a checkerboard of 1-device-pixel squares, 1-device-pixel lines at 0°, 45° and 90°, and text at 8, 12 and 24 points), reached in three ways:

  | Area | How the picture gets there |
  |---|---|
  | `a` | Cairo at 1× into a Tk photo with `Tk_PhotoPutBlock`, shown as a canvas image item |
  | `b` | Cairo at 1× drawn with `XPutImage` (Tk's) into a canvas item's drawable, as RTD does |
  | `c` | Cairo at the window's backing scale into a `CGImage`, drawn into the item's rectangle through Tk Aqua's drawing context (`TkMacOSXSetupDrawingContext` from Tk's private headers); macOS only |

  It prints `area NAME X Y W H` in points for each area, in screen coordinates, then the backing scale.
- Produces: `png_check.py SCREENSHOT.png X Y W H SCALE`, which decodes the PNG with `zlib` (no other modules), and prints `sharp` if more than 90% of horizontally adjacent device pixels in the checkerboard differ, `blurred` if fewer than 10% do, and `unclear` otherwise.

`build-tk-aqua.sh` builds the latest 8.6 release of Tcl and Tk (the newest `core-8-6-*` tag) from `https://github.com/tcltk/tcl` and `tk` into `$MS/tk-aqua`, with `--enable-aqua` for Tk, and installs Tk's private headers.
`retinaprobe.c` builds against that Tk and the Cairo of Homebrew, with the stubs.
On Linux, the same `probe.tcl` runs areas `a` and `b` against `$P`'s Tk, as a check that the code works.

- [ ] **Step 1: Write the four files and `README.md`**, whose steps the maintainer follows on the Mac.
- [ ] **Step 2: Build and run on the build host under Xvfb** (areas `a` and `b`, scale 1), and take a screenshot with `xwd` in the container.
  Expected: `png_check.py` prints `sharp` for both, as scale 1 has nothing to lose.
- [ ] **Step 3: Commit**: `spike: probe whether Tk Aqua shows Cairo pictures at full resolution`.
- [ ] **Step 4 (maintainer, on a Retina Mac):** run `build-tk-aqua.sh`, build the probe, run `probe.tcl`, take a screenshot of each area with `screencapture -x -R X,Y,W,H`, and run `png_check.py` on each.
  The result for each area (`sharp`, `blurred` or `unclear`), the Mac model, macOS version, Tk patch level and backing scale go in `RESULTS.md`.
  - If `a` or `b` is `sharp`: the StarTcl widget and RTD can use Tk's image functions as planned.
  - If only `c` is `sharp`: the widget gets the Aqua-only path of the design's "Retina" section, and RTD stays at point resolution.
  - If none is `sharp`: the design is revisited before stage 5.

### Task 8: The VTK spike

**Files:**
- Create: `docs/superpowers/spikes/native-tk/vtk/build-vtk.sh`, `vtkprobe.cxx`, `CMakeLists.txt`, `probe.tcl`, `README.md`

**Interfaces:**
- Produces: a Tcl package `vtkprobe` (C++, a shared library loaded with `load`) with these commands:

  | Command | Result |
  |---|---|
  | `vtkprobe::create` | Builds a render window with a 64³ synthetic volume shown three ways: `vtkSmartVolumeMapper`, a `vtkMarchingCubes` surface, and a `vtkImagePlaneWidget`; adds a `vtkOrientationMarkerWidget`; returns `Addr=0x…` for the render window |
  | `vtkprobe::event TYPE X Y` | Passes a Tk mouse event (`press1`, `motion`, `release1`, `wheelup`, `wheeldown`) to a `vtkGenericRenderWindowInteractor` with `vtkInteractorStyleTrackballCamera` |
  | `vtkprobe::camera` | The camera position, as three numbers |
  | `vtkprobe::export PATH` | Renders offscreen with `vtkWindowToImageFilter` and writes a PNG |
  | `vtkprobe::backend` | The render window's class name |

  No `vtkOpenGL*` class is named in `vtkprobe.cxx`; everything is made through VTK's object factory, as gaia3d's C++ will be.
- Produces: `probe.tcl`, which loads VTK's `vtkRenderingTk` library and `vtkprobe`, creates `vtkTkRenderWidget .r -width 600 -height 500 -rw [vtkprobe::create]`, binds the mouse to `vtkprobe::event`, and, with `-test`, does the checks below and prints `PASS` or `FAIL: REASON`.

`build-vtk.sh` clones VTK at tag `v9.7.3` into `$S/vtk/src` (or `$MS` on the Mac), and builds it into `$S/vtk/install` with `BUILD_SHARED_LIBS=ON`, `VTK_USE_TK=ON`, `VTK_WRAP_PYTHON=OFF`, `VTK_BUILD_TESTING=OFF`, every `VTK_GROUP_ENABLE_*` set to `NO`, and `YES` for the modules `RenderingTk`, `RenderingOpenGL2`, `RenderingVolumeOpenGL2`, `InteractionWidgets`, `InteractionStyle`, `FiltersCore`, `ImagingCore` and `IOImage`.
It takes the Tcl and Tk to build against as arguments: `$P` on Linux, `$MS/tk-aqua` (Task 7) on the Mac, where `TK_INTERNAL_PATH` points at Tk's private headers.

The checks of `probe.tcl -test`:

1. `vtkprobe::backend` is `vtkXOpenGLRenderWindow` on Linux and `vtkCocoaRenderWindow` on the Mac.
2. After the window is shown, `vtkprobe::export` writes a 600 × 500 PNG in which more than 5% of the pixels differ from the background.
3. After `wm geometry` makes the widget 800 × 600, the export is 800 × 600.
4. After `event generate` sends a press, ten motions and a release of button 1 across the widget, `vtkprobe::camera` has changed.

- [ ] **Step 1: Write the files.**
- [ ] **Step 2: Build VTK on the build host.** Run: `build-vtk.sh $P $S/vtk` with `-j 32`. Expected: `$S/vtk/install/lib64/libvtkRenderingTk-9.7.so` exists. Record the build time.
- [ ] **Step 3: Build the probe and run the test under Xvfb.** Run: `xvfb-run.sh $P/bin/wish probe.tcl -test`. Expected: `PASS`.
  If GLX is missing in Xvfb, say what is missing; the maintainer then runs the test on their Linux machine, and the result of this step is recorded as not run here.
- [ ] **Step 4: Commit**: `spike: VTK 9 render widget in Tk, driven from C++`.
- [ ] **Step 5 (maintainer, on the Mac):** build VTK and the probe against `$MS/tk-aqua`, and run `probe.tcl -test`, then use the window by hand: rotate, zoom, resize, move it to another screen if there is one, and check whether the picture is at full Retina resolution. The results go in `RESULTS.md`.
  - If it passes: gaia3d's port (stage 6) goes ahead as designed.
  - If the widget fails in Tk Aqua 8.6: the design is revisited before stage 6, with what failed.

### Task 9: What VTK's WebGPU backend lacks for gaia3d

**Files:**
- Create: `docs/superpowers/spikes/native-tk/vtk/webgpu_audit.py`

**Interfaces:**
- Produces: `webgpu_audit.py --gaia3d DIR --vtk-src DIR`, which prints a Markdown table.

The audit:

1. The VTK classes gaia3d uses: every `vtk[A-Z]\w+` in `gaia3d/library/*.tcl` and `gaia3d/generic/*`, with its count.
2. For each, whether VTK's OpenGL2 modules (`Rendering/OpenGL2`, `Rendering/VolumeOpenGL2`) override it through the object factory (the `vtk_object_factory_declare` calls with `BASE` and `OVERRIDE` in their `CMakeLists.txt`). Those are the classes whose implementation depends on the backend.
3. For each of those, whether `Rendering/WebGPU` overrides it too.
4. The table: class, uses, `backend-dependent` yes or no, `WebGPU` yes or no.

- [ ] **Step 1: Write the failing test** `tests/test_webgpu_audit.py` beside it, on a tiny made-up tree: a Tcl file using `vtkActor` and `vtkVolume`, an OpenGL2 `CMakeLists.txt` overriding both, and a WebGPU one overriding only `vtkActor`. Expected row values: `vtkActor` yes/yes, `vtkVolume` yes/no.
- [ ] **Step 2: Run it to see it fail, write the script, run it to see it pass**, with ruff and mypy.
- [ ] **Step 3: Run it** on `$W/applications/gaia/gaia3d` and `$S/vtk/src`, and put the table in `RESULTS.md`.
- [ ] **Step 4: Commit**: `spike: list what VTK's WebGPU backend lacks for gaia3d`.

### Task 10: Recorded results and what they mean

**Files:**
- Create: `applications/gaia/benchmark/results/MACHINES.md`, `docs/superpowers/spikes/native-tk/RESULTS.md`
- Add: result files in `applications/gaia/benchmark/results/`, named `YYYY-MM-DD-MACHINE-APP-LABEL.jsonl`

- [ ] **Step 1 (maintainer, on their Linux machine):** run the full benchmark for GAIA from their Starlink installation and for DS9, on an X11 session (`x11-local`) and on a Wayland session (`xwayland`), with nothing else busy, following `README.md`. Record the machine in `MACHINES.md`: CPU, memory, GPU, distribution, desktop, screen size and scale, and versions of GAIA, DS9 and Tk.
- [ ] **Step 2 (maintainer, on the Mac):** the same for GAIA under XQuartz (`xquartz`) and for DS9's Aqua build (`aqua`).
- [ ] **Step 3 (maintainer):** run `camera_check.py` on their Linux machine as well, with a real display.
- [ ] **Step 4: Write `RESULTS.md`**: the summary tables from `summarize.py --markdown`; for each operation, how GAIA compares with DS9 on each machine; the camera result; the Retina, VTK and WebGPU results of Tasks 7 to 9; and, for each spike, whether it changes the design and where.
  Where GAIA is already slower than DS9 on an operation, say so; stage 3's speed work starts there.
- [ ] **Step 5: Commit** the results and `RESULTS.md`: `native-tk: record the stage 0 benchmark and spike results`.
- [ ] **Step 6:** Tell the maintainer what the results mean for the design, and whether stage 1 can start as designed.
