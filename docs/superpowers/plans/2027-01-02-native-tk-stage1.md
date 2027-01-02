# Native Tk stage 1: Tcl/Tk and package updates

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Move Starlink to the latest Tcl/Tk 8.6 and to current itcl, itk, TclX, tdom and tkimg through the vendor scheme, still on X11, with GAIA and StarTcl working as before and no slower.

**Architecture:**
Each package is imported unmodified on its `vendor` branch, tagged, and merged into `master`, where Starlink's patches are carried forward or dropped with a record.
The new stack, and every component that links to it, is built from the `native-tk` worktree into a new prefix, `star-ntk`, made as a copy of `star-dev`, so `star-dev` and the `graphics-giza` work are untouched.
A set of checks, run first on `star-dev` as the baseline and then on `star-ntk`, shows that the programs still start and work, and stage 0's benchmark shows GAIA is no slower.

**Tech Stack:** Tcl/Tk 8.6, itcl 4, itk 4, TclX, tdom, tkimg, the Starlink autotools build (`bootstrap`, `configure`, `make install`), git submodules, Python 3 with the standard library for the checks, Xvfb.

**Spec:** `docs/superpowers/specs/2027-01-01-native-tk-design.md` (sections "Third-party packages: the vendor scheme", "Order of work" item 1, "Testing").
Stage 0's plan and results: `docs/superpowers/plans/2027-01-01-native-tk-stage0.md`, `docs/superpowers/spikes/native-tk/RESULTS.md`.

## Paths

- `W=/sdf/data/rubin/user/timj/work/starlink/.claude/worktrees/native-tk`: the worktree, branch `native-tk`, stacked on `graphics-giza`.
- `P=/sdf/home/t/timj/rubin-user/star-dev`: the current installation. Read-only for this plan.
- `PN=/sdf/home/t/timj/rubin-user/star-ntk`: the new installation, a copy of `P` made in Task 1. The two paths have the same length, so paths inside binaries can be rewritten in place.
- `S=/sdf/data/rubin/user/timj/work/scratch/native-tk`: scratch (data, downloads, logs, local scripts). Stage 0's data sets are in `$S/data`, Xvfb in `$S/xvfb.sif`.
- `MS`: the maintainer's scratch directory on their Mac.
- `X=$W/docs/superpowers/spikes/native-tk/xvfb/xvfb-run.sh`: runs a command with its own Xvfb display.

## Global Constraints

- Never push, and never post on GitHub. Package repositories and the superproject get local commits and tags only; the maintainer pushes them at the end of the stage, package repositories first (spec: "Only the maintainer of this repository creates repositories and pushes branches and tags").
- Vendor scheme, as the spec states: "the unmodified upstream release is committed to the `vendor` branch and tagged with its version", "that release is merged to `master`, where Starlink's patches are re-applied or dropped", "the Starlink superproject moves its submodule to the new `master` commit". `git diff v<version> master` in a package must be exactly Starlink's change.
- An import is the upstream release source tarball, as the earlier imports were (Tcl's includes `pkgs/` and `manifest.uuid`). Its URL and SHA-256 go in the commit message `Import vX.Y.Z`.
- Versions: Tcl and Tk, the newest `core-8-6-N` release (8.6.19 when this was written); itcl and itk, the newest releases that support Tcl 8.6 (itcl 4.3.9, itk 4.2.3 when written); TclX, the newest 8.6.x (8.6.3, already imported); tdom, the newest 0.9.x (0.9.6, already imported, untagged); tkimg, the newest 2.x (2.1.1, already imported). Check each at the start of its task; a newer release replaces the number here, with a ruling.
- Still X11: Tk is configured exactly as now, without `--enable-aqua`. macOS keeps the X11 Tk until stage 7.
- Not in this stage: BLT's removal and tkblt (stage 2), tkhtml (GAIA's own code, with RTD in stage 3), VTK and CMake (stage 6), iwidgets, TclSOAP and `tcllibs` updates (non-goals). BLT (`wizeblt`) and VTK 6.1 are rebuilt or kept as they are and must still work.
- `P` is never written. Everything is installed into `PN`.
- Builds run with a clean environment from `$S/env.sh` (Task 1): `STARLINK_DIR=$PN`, `PATH` starting with `$PN/bin:$PN/bin/startcl:$PN/buildsupport/bin`, and no `TCLLIBPATH`, `TCL_LIBRARY`, `TK_LIBRARY`, `LD_LIBRARY_PATH` or `STARLINK` from the caller.
- No window on the maintainer's screen: every test that opens a window runs under `$X`. Stop processes by pid, never `pkill` or `killall`.
- Network: fetches from the Starlink GitHub repositories and upstream release downloads only, into `W`'s submodules and `$S/downloads`.
- Python is standard library only, and passes `ruff check`, `ruff format --check` and `mypy --strict`, using the tools in `/sdf/group/rubin/sw/conda/envs/lsst-scipipe-14.2.1/bin`.
- Comments and docs describe the code as it is, with no history; prose has one sentence per line and American spelling.
- Commit messages end with `Generated with AI`, a blank line, and `Co-Authored-By: SLAC AI`. Fixups use `git commit --fixup`.
- New C code, if any, builds with Tcl/Tk 9 as well as 8.6 (spec goal).
- No Starlink patch is carried forward unexamined. Each one is first reviewed against the new release and against what it is for, and gets one of these rulings, in this order of preference:
  - *dropped*: upstream now does it, or nothing in the tree needs it any more (the search that showed this is recorded), or it serves a platform Starlink no longer builds on;
  - *replaced*: the same effect is had without patching the package, such as a public API or a change in the Starlink code that needed it, and that change is made in this stage;
  - *kept*: only when neither is possible, with the reason. A kept patch that fixes an upstream bug gets a report drafted in `UPSTREAM.md` under "To report", for the maintainer to file.
- Programs that draw through a GWM canvas item (`lutedit`, `stardemo`, Polka, CCDPACK's tools) need X11 until stage 5 moves the `gwm` item to Giza. Stage 1 only checks that they still run with the new Tk, and its checks use no X11 tools themselves.

## Review Focus

1. **A check that tests the wrong installation.** A leftover `TCLLIBPATH`, `LD_LIBRARY_PATH` or `STARLINK_DIR` would make a check of `PN` load `P`'s libraries and pass. Every check reports where `info library` and each package were loaded from, and fails if that is outside the prefix under test (Task 2, `test_check_fails_outside_prefix`).
2. **Two versions of a package in one installation.** If the old `tdom0.8.3` or `itcl4.2.3` stays in `PN`, `package require` still picks the new one, but a program that names the old version or file keeps working by accident. Each package must have exactly one version installed (Task 2, `test_versions_one_each`), and `build-component.sh` removes a component's old files by its manifest before installing (Task 1).
3. **A Starlink patch lost in a merge, or kept when it is no longer needed.** Every file that Starlink changed in the old version is changed in the new version too, or is listed in `thirdparty/tclsys/UPSTREAM.md` as dropped or replaced, with the reason (Tasks 3–6, `carried.py`); and `git diff v<version> master` in each package holds only the changes ruled *kept*.
4. **A program that names an old version.** `package require -exact`, a `load` of a versioned file, or a link flag with an old version number in a dependent's sources breaks only at run time. The sources of the dependents are searched for the old version numbers (Task 7, step 1).
5. **Something not rebuilt that relies on Tk's internals.** VTK 6.1's Tcl wrappers are not rebuilt and link `libtk8.6.so`. gaia3d's packages must load in the new `gaia_wish` (Task 2's `gaia3d` check, run in Task 7).

---

### Task 1: The worktree's submodules, the new prefix and the build script

**Files:**
- Create (not committed): `$S/make-prefix.sh`, `$S/build-component.sh`, `$S/env.sh`

**Interfaces:**
- Produces: `$S/env.sh`, sourced by every build and check; `$S/make-prefix.sh`, which makes `$PN`; `$S/build-component.sh COMPONENT_DIR...`, which builds and installs components from `W` into `PN`, with logs in `$S/logs/COMPONENT.log`.

- [ ] **Step 1: Initialize the submodules the stage builds** in `W`: `thirdparty/tclsys/tcl`, `tk`, `itcl/itcl`, `itcl/itk`, `itcl/iwidgets`, `tclx/tclx`, `tdom/tdom`, `tkimg/tkimg`, `blt/wizeblt` and `thirdparty/eso/skycat/skycat`, each with `git -C $W submodule update --init --reference /sdf/data/rubin/user/timj/work/starlink/<path> <path>`.
  Expected: `git -C $W submodule status <path>` shows each at the commit that `graphics-giza` records, with no `-` or `+`, and each has the remote branches `origin/vendor` and `origin/master`.
- [ ] **Step 2: Write `$S/env.sh`** as in Global Constraints, with `LC_ALL=C`, `FC=gfortran`, `F77=gfortran`, `CC=gcc`, `CXX=g++`, no `CFLAGS`/`CXXFLAGS`/`FFLAGS`, and `STARCONF_DEFAULT_STARLINK` and `STARCONF_DEFAULT_PREFIX` set to `$PN` (as `sourceme-example.sh`).
- [ ] **Step 3: Write and run `$S/make-prefix.sh`.**
  It refuses to run if `$PN` exists. It copies `$P` to `$PN` with `cp -a`, replaces the bytes `/sdf/home/t/timj/rubin-user/star-dev` with `/sdf/home/t/timj/rubin-user/star-ntk` in every regular file that has them, and points every symbolic link whose target contains `star-dev` at the same place under `star-ntk`.
  Expected: `rg -l -a star-dev $PN` prints nothing; `readelf -d $PN/bin/gaia/gaia_wish` shows the RPATH `/sdf/home/t/timj/rubin-user/star-ntk/lib`; `$PN/bin/tclsh8.6` run on `puts [info library]` prints a path under `$PN`.
- [ ] **Step 4: Write `$S/build-component.sh`.**
  For each directory argument, with `env.sh` sourced: if `$PN/manifests/<component>` exists, remove the files it lists and the manifest (the component's id is the `<component id>` of its `component.xml`); then `./bootstrap`, `./configure --prefix=$PN --without-stardocs`, `make`, `make install`, in that order, in `$W/<dir>`. It stops at the first failure, keeping the whole output in `$S/logs/<component>.log` and printing its last 30 lines.
- [ ] **Step 5: Check the script on a component whose new source is already in the tree:** `$S/build-component.sh thirdparty/tclsys/tdom`.
  Expected: exit 0; `echo 'puts [package require tdom]' | $PN/bin/tclsh8.6` prints `0.9.6`; `$PN/lib/tdom0.8.3` no longer exists.
  Nothing is committed in this task.

### Task 2: The checks

**Files:**
- Create: `docs/superpowers/checks/tclstack/check_stack.py`, `checks.tcl`, `README.md`, `tests/test_check_stack.py`, `tests/conftest.py`

**Interfaces:**
- Consumes: `$S/env.sh` (the checks build their own environment in the same way, from `--prefix`); stage 0's `applications/gaia/benchmark/run_bench.py` (`make_private_env`, `RtdRemote`) and `camera_check.py`.
- Produces: `check_stack.py --prefix DIR --out FILE.json [--only NAME,...] [--expect FILE.json]`, which runs the checks below against the installation in `DIR`, writes `{name: {"status": "pass"|"fail", "detail": str, "loaded_from": [paths]}}`, prints one line `NAME pass|fail DETAIL` per check, and exits 1 if any check fails.
  With `--expect`, a check whose status matches the one in that file counts as expected (for known failures of the baseline).
  `checks.tcl NAME` is the Tcl side, run in the interpreter each check names, which prints one JSON object.

The checks, each run with a private `HOME`, `ADAM_USER`, `HDS_SCRATCH` and `AGI_USER` (from `run_bench.make_private_env`), and, where they open windows, under the caller's `DISPLAY`:

| Name | Interpreter | What passes |
|---|---|---|
| `versions` | `tclsh8.6` and `wish8.6` | prints `info patchlevel` and the version of each of `Itcl`, `Itk`, `Iwidgets`, `Tclx`, `tdom`, `Img`, `BLT`; each package has exactly one version in `package versions` |
| `tcl` | `tclsh8.6` | `clock format`, `encoding convertto utf-8`, `zlib`, `info library` under the prefix |
| `tk` | `wish8.6` | a canvas with text, line and image items is drawn and read back with `image create photo -format window` |
| `itcl` | `wish8.6` with `package require Itk` | an `itcl::class` with a method, and an `itk::Widget` subclass mapped |
| `iwidgets` | `wish8.6` | an `iwidgets::entryfield` and `iwidgets::combobox` mapped |
| `tclx` | `tclsh8.6` | `keylset`/`keylget`, `lassign`, `id user` |
| `tdom` | `tclsh8.6` | parses an XML string and answers an XPath query |
| `tkimg` | `wish8.6` | writes a photo as PNG, JPEG and GIF with `Img` and reads each back with the same size |
| `blt` | `bltwish` | a `blt::graph` with a `blt::vector` element mapped |
| `adam` | `awish` | `adamtask kappa $PN/bin/kappa/kappa_mon`, then `kappa obeyw creframe "mode=fl mean=1 lbound=[1,1] ubound=[8,8] out=<tmp>/ramp"` completes and `<tmp>/ramp.sdf` exists |
| `lutedit` | `awish` | `$PN/bin/kappa/lutedit.tcl` creates its main toplevel within 20 s with no background error |
| `stardemo` | `awish` | `$PN/bin/kappa/stardemo.tcl -nopaging` creates its main toplevel within 20 s with no background error |
| `polka` | the `$PN/bin/polpack/polka` ADAM task, which runs `$POLPACK_DIR/Polka.tcl` as a command | with an 8×8 NDF made by `$PN/bin/kappa/creframe`, `polka in=<tmp>/ramp out=<tmp>/out dualbeam=false` run with `POLPACK_DIR` set to a directory holding a wrapper `Polka.tcl` (see below); the wrapper reports Polka's main toplevel within 20 s with no background error |
| `ccdalign` | `ccdwish` | `$PN/bin/ccdpack/ccdalign.tcl`'s main toplevel within 20 s with no background error |
| `gaia` | `gaia.sh` | stage 0's `run_bench.py --app gaia --quick --sets quick-f32,quick-cube` exits 0 |
| `gaiadisp` | `gaia.sh` and `gaiadisp` | `gaiadisp` opens `$S/data/quick-f32.fits` in a running GAIA, and GAIA's remote control then reports that file as its image |
| `gaia3d` | `gaia_wish` | gaia3d's VTK packages load (`package require vtk`, as gaia3d does) |
| `camera` | `rtdServer`, `gaia.sh`, `tRtd` | stage 0's `camera_check.py` prints `PASS` |

The program checks `lutedit`, `stardemo`, `polka` and `ccdalign` run the program through a wrapper in `checks.tcl` that sets `argv`, defines `bgerror` to record errors, sources the program, and after the wait reports the toplevels other than `.`, any recorded error, and `loaded_from` (`info library`, `[info nameofexecutable]`, and `package ifneeded` of every loaded package), then exits.
For `polka` the wrapper is a `Polka.tcl` with the same `#!` lines as the real one, which sets `POLPACK_DIR` back to `$PN/bin/polpack` before sourcing the real script, and writes its report to a file named in the environment, because `polka` sends the script's output to a temporary file.

- [ ] **Step 1: Write the failing tests** in `tests/test_check_stack.py`, against fake prefixes made in `tmp_path` (a shell script standing in for `tclsh8.6` that prints a fixed JSON object):
  - `test_check_fails_outside_prefix`: a check whose `loaded_from` has a path outside `--prefix` fails, with `outside` in its detail.
  - `test_versions_one_each`: `versions` with `{"tdom": ["0.8.3", "0.9.6"]}` fails, naming `tdom`.
  - `test_expect_accepts_known_failure`: a failing check that fails in the `--expect` file too gives exit 0, and the line says `fail (expected)`.
  - `test_env_is_clean`: the environment that `check_stack.py` builds for a prefix has no `TCLLIBPATH`, `TCL_LIBRARY`, `TK_LIBRARY`, `LD_LIBRARY_PATH` or `STARLINK`, and its `PATH` starts with the prefix's `bin`.
- [ ] **Step 2: Run them**: `python -m pytest -q docs/superpowers/checks/tclstack/tests`. Expected: 4 failures, because `check_stack` does not exist.
- [ ] **Step 3: Write `check_stack.py`, `checks.tcl` and `README.md`** (how to run the checks on a prefix, and what each checks). Run the tests again. Expected: 4 passed; ruff and mypy clean.
- [ ] **Step 4: The baseline.** Run `$X python check_stack.py --prefix $P --out $S/checks/baseline-star-dev.json`.
  Expected: every check passes except `gaia` on `quick-cube`, which fails because `P`'s `gaia_wish` needs `libhdf5.so.103` (stage 0's finding). Any other failure is investigated now, and is either fixed in the check or recorded as a baseline failure with its cause in the README.
  Copy the file to `docs/superpowers/checks/tclstack/baseline-star-dev.json`.
- [ ] **Step 5: The same on `PN`**, before anything is rebuilt except tdom: `$X python check_stack.py --prefix $PN --out $S/checks/ntk-start.json --expect docs/superpowers/checks/tclstack/baseline-star-dev.json`.
  Expected: exit 0, with every `loaded_from` under `$PN`.
- [ ] **Step 6: Commit**: `tclstack: checks that the Tcl/Tk stack and its programs work`.

### Task 3: Tcl

**Files:**
- Modify: the submodule `thirdparty/tclsys/tcl` (`vendor`, `master`, tag `v8.6.N`); `thirdparty/tclsys/UPSTREAM.md` (create)
- Create: `docs/superpowers/checks/tclstack/carried.py`, `tests/test_carried.py`

**Interfaces:**
- Produces: `carried.py REPO OLD_TAG OLD_MASTER NEW_TAG NEW_MASTER --upstream UPSTREAM.md --package NAME`, which lists every file that `git diff OLD_TAG OLD_MASTER` changes and `git diff NEW_TAG NEW_MASTER` does not, other than generated files (`configure`, `*/configure`, `aclocal.m4`, `Makefile.in` when a `Makefile.am` beside it exists) and files that `UPSTREAM.md` lists as *dropped* or *replaced* under `## NAME`, and exits 1 if there is any. It also exits 1 if a file listed as *dropped* or *replaced* is still changed by `git diff NEW_TAG NEW_MASTER`.
- Produces: `thirdparty/tclsys/UPSTREAM.md`, one `## PACKAGE` section each: upstream URL of the release, version, vendor tag, the `master` commit the superproject uses, and the Starlink changes by file, each marked *kept*, *replaced* (by what, where) or *dropped*, with the reason and the evidence; and a `## To report` section of drafted upstream bug reports for the maintainer to file.

- [ ] **Step 1: The failing test** `test_carried.py`, on a repository made in `tmp_path` with tags `v1`, `v2` and two master commits: a file patched on the old master and not on the new one is reported; the same file listed as *dropped* or *replaced* under the package's section of a made-up `UPSTREAM.md` is not; a file listed as *dropped* but still patched on the new master is reported; a changed `configure` is never reported. Run: expected failure, no module.
- [ ] **Step 2: Write `carried.py`; run the test.** Expected: pass; ruff and mypy clean.
- [ ] **Step 3: Import the release on `vendor`.** In the submodule: `git switch vendor` (tracking `origin/vendor`); remove every tracked file; unpack `tcl8.6.N-src.tar.gz` (downloaded to `$S/downloads`, SHA-256 recorded) into the working tree without its top directory; `git add -A`; commit `Import v8.6.N` with the URL and SHA-256; tag `v8.6.N`.
  Expected: `git diff v8.6.13 v8.6.N --stat` shows only upstream's changes, and `git status` is clean.
- [ ] **Step 4: Merge into `master`** (`git switch master`, tracking `origin/master`; `git merge v8.6.N`).
  Then make `master` hold only the patches the review (step 5) rules *kept*: dropped ones are reverted, replaced ones are reverted once their replacement is committed.
  Regenerate `unix/configure` from Starlink's `unix/configure.in` (or `configure.ac` if upstream renamed it) with the autoconf that the previous `Regenerate unix/configure` commit used, as its own commit.
  Update the version in `component.xml.in`, `component.xml` and `configure.ac` to `8.6.N`, as the previous `Update version number` commits did.
- [ ] **Step 5: Review, record and check the patches.** Review each patch under the Global Constraints rule, starting from the findings below, and confirm or overturn each finding with evidence (the upstream code, a search of the tree, a build).
  - `generic/tclClock.c` defines `HAVE_TM_ZONE` on Cygwin: likely *dropped*, if no Starlink build supports Cygwin any more and 8.6.N's configure detects `tm_zone` there.
  - `library/init.tcl` retries `source` of `tclIndex` when `open` fails, for virtual file systems: likely *dropped*; no code in the tree uses tclvfs, starkits or zipfs.
  Write the `## Tcl` section of `UPSTREAM.md`, then run `carried.py thirdparty/tclsys/tcl v8.6.13 <old master> v8.6.N master --package Tcl`. Expected: exit 0.
- [ ] **Step 6: Build and test.** `$S/build-component.sh thirdparty/tclsys/tcl`; then Tcl's own tests: `make -C $W/thirdparty/tclsys/tcl/unix test` under `env.sh`, output in `$S/logs/tcl-test.log`.
  Expected: the build exits 0; the tests print `Failed 0`, or each failure is shown to fail the same way with upstream's unpatched `v8.6.N` built in `$S/build/tcl-vendor`, and is then recorded as environmental in the log's summary in `UPSTREAM.md`.
- [ ] **Step 7: Checks.** `$X python check_stack.py --prefix $PN --only versions,tcl,tclx,tdom,adam --out $S/checks/ntk-tcl.json`. Expected: `versions` shows `8.6.N` for `tclsh8.6`; all pass.
- [ ] **Step 8: Commit** in the superproject: the submodule pointer, `UPSTREAM.md`, `carried.py` and its test: `tcl: update Tcl to 8.6.N`.

### Task 4: Tk

**Files:**
- Modify: the submodule `thirdparty/tclsys/tk` (`vendor`, `master`, tag `v8.6.N`); `thirdparty/tclsys/UPSTREAM.md`

**Interfaces:**
- Consumes: Task 3's Tcl in `PN`, `carried.py`.

- [ ] **Step 1: Import, tag and merge** as Task 3's steps 3 and 4, with `tk8.6.N-src.tar.gz`.
  Starlink's source patches are reviewed as Task 3 step 5. Findings to confirm or overturn (checked against 8.6.19 and 9.0.3):
  - `generic/tkFrame.c` sets `length = 0` before `Tcl_GetStringFromObj`, which always sets it: only silences a compiler warning; *dropped*.
  - `unix/tkUnixFont.c` works around writing through a `const char *`; 8.6.19 casts it itself: *dropped*.
  - `generic/tkImage.c` passes `0, 0` instead of `x, y` to `TkPostscriptImage`: still an upstream bug in 8.6.19 and 9.0.3 (the `XImage` is read from a pixmap drawn at 0,0, so a partly visible image is read out of bounds); *kept*, with a report drafted.
  - `generic/tkCanvLine.c` sets the outline color before a stippled arrowhead: still an upstream bug (`grestore gsave` discards the color set for the line); *kept*, but rewritten to use the same state-dependent color (active, disabled) that the line uses, and a report drafted.
  - `generic/tkCanvImg.c` adds `getTkImageType()`, used only by RTD's `tkCanvasPsImage.c` to replace the `image` item's `postscriptProc` for every canvas: *replaced* if RTD can instead give the `rtdimage` image type its own `Tk_ImagePostscriptProc` (public since Tk 8.3), keeping RTD's PostScript output the same (checked by printing a GAIA canvas with an image to PostScript before and after and comparing); failing that, RTD finds the `image` type through public API, and the ruling says why the first way does not work. The RTD change is committed in skycat's repository.
- [ ] **Step 2: `## Tk` in `UPSTREAM.md`, and `carried.py`.** Expected: exit 0.
- [ ] **Step 3: Build and test.** `$S/build-component.sh thirdparty/tclsys/tk`; Tk's tests under `$X` with `make -C $W/thirdparty/tclsys/tk/unix test`, as Task 3 step 6 (upstream's unpatched Tk for comparison in `$S/build/tk-vendor`).
- [ ] **Step 4: Checks** `versions,tk,tkimg,blt,itcl,iwidgets`, as Task 3 step 7. Expected: `wish8.6` is `8.6.N`; all pass (BLT and itcl are still the old builds, against the new Tk).
- [ ] **Step 5: Commit**: `tk: update Tk to 8.6.N`.

### Task 5: itcl and itk

**Files:**
- Modify: the submodules `thirdparty/tclsys/itcl/itcl` (tag `v4.3.M`) and `thirdparty/tclsys/itcl/itk` (tag `v4.2.K`); `thirdparty/tclsys/UPSTREAM.md`

- [ ] **Step 1: Import, tag and merge each**, as Task 3 steps 3 and 4, with upstream's `itcl4.3.M.tar.gz` and `itk4.2.K.tar.gz` release tarballs.
  If Tcl 8.6.N's tarball bundles a newer itcl under `pkgs/`, that one is used instead, and the ruling says so.
  itk's Starlink change to `library/Toplevel.itk` is a GAIA hook in a general package: `TabbedGaia.tcl` sets `::gaiauseid` so that the next `itk::Toplevel` is created with `-use`. It also removes lines from the destructor. The finding to confirm is *replaced*: the `-use` moves into GAIA, in a GAIA class that creates its hull with `-use`, so that itk is not patched; the destructor lines are dropped or kept depending on what 4.2.K's destructor does, with the reason. GAIA also carries its own copy, `applications/gaia/gaia/library/Toplevel.itk`; find whether it is ever loaded, and remove it if it is not, or if the GAIA class replaces it. The `tabbedgaia.sh` tabs still work afterwards (`gaia` check, plus a `TabbedGaia` with two tabs under `$X`, each showing an image).
- [ ] **Step 2: `## itcl` and `## itk` in `UPSTREAM.md`, and `carried.py` for both.** Expected: exit 0.
- [ ] **Step 3: Build and test.** `$S/build-component.sh thirdparty/tclsys/itcl` (which also builds iwidgets); `make test` in the itcl and itk build directories (itk under `$X`), as Task 3 step 6.
- [ ] **Step 4: Checks** `versions,itcl,iwidgets`. Expected: `Itcl` `4.3.M` and `Itk` `4.2.K`, each the only version; all pass.
- [ ] **Step 5: Commit**: `itcl: update itcl to 4.3.M and itk to 4.2.K`.

### Task 6: TclX, tdom and tkimg

**Files:**
- Modify: the submodules `thirdparty/tclsys/tclx/tclx`, `tdom/tdom` (tag `v0.9.6`), `tkimg/tkimg`; `thirdparty/tclsys/UPSTREAM.md`

TclX 8.6.3, tdom 0.9.6 and tkimg 2.1.1 are already on `vendor` and merged; `PN` still has the old TclX 8.4 and tkimg 1.4.16 that `P` was built with.

- [ ] **Step 1: Newer releases.** If upstream has a newer TclX 8.6.x, tdom 0.9.x or tkimg 2.x than those, import and merge it as in Task 3; otherwise record that the imported one is current.
- [ ] **Step 2: Tag tdom's import.** On tdom's `vendor`, tag the `Drop of tdom 0.9.6` commit `v0.9.6`, after checking that its tree is the unmodified 0.9.6 release (compare with the release tarball, SHA-256 recorded).
- [ ] **Step 3: Review the patches as Task 3 step 5, then `## TclX`, `## tdom` and `## tkimg` in `UPSTREAM.md`, and `carried.py` for each.** Expected: exit 0.
  The finding to confirm for tkimg's `window/window.c` (a K&R definition of `xerrorhandler` turned into a prototype, needed by C23 compilers): *kept* if the newest tkimg still has the K&R form, with a report drafted; *dropped* if it does not.
- [ ] **Step 4: Build and test.** `$S/build-component.sh thirdparty/tclsys/tclx thirdparty/tclsys/tdom thirdparty/tclsys/tkimg`; each one's `make test` as Task 3 step 6 (tkimg under `$X`).
- [ ] **Step 5: Checks** `versions,tclx,tdom,tkimg`. Expected: `Tclx` 8.6, `tdom` 0.9.6, `Img` 2.1.1, each the only version; all pass.
- [ ] **Step 6: Commit**: `tclsys: tag tDOM 0.9.6 and install the current TclX, tDOM and tkimg`.

### Task 7: The components that link the stack

**Files:**
- Modify only where a dependent names an old version (step 1), or does not build against the new stack.

The components, in build order: `thirdparty/tclsys/blt`, `thirdparty/tclsys/tcllibs`, `applications/startcl`, `libraries/obsolete/pgplot`, `thirdparty/eso/skycat`, `applications/kappa`, `applications/ccdpack`, `applications/polpack`, `applications/gaia`.
They are the components whose installed files in `P` link `libtcl8.6`, `libtk8.6`, itcl, itk, TclX, tdom, tkimg or BLT, except VTK, which links only Tcl's and Tk's public libraries and is left to stage 6.

- [ ] **Step 1: Search for old versions** in the sources and build files of those components: `rg -n '8\.6\.13|4\.2\.3|4\.1\.0|tclx8\.4|Tclx 8\.4|0\.8\.3|1\.4\.16|-exact' <dirs> -g '!configure' -g '!*.log'`.
  Expected: no hit that names a package version or versioned file; each hit is either changed to not name a version (commit per component, `<component>: do not name the version of <package>`) or shown to be unrelated.
- [ ] **Step 2: Build them** with `$S/build-component.sh` in the order above.
  Expected: each exits 0. A build failure caused by the new stack is fixed in the component, with a commit that says what changed in the stack; the fix builds against the old stack too (checked by building that component against `P`'s headers in `$S/build/old-<component>`).
- [ ] **Step 3: No installed file needs the old libraries.** `readelf -d` on every executable and shared library in `$PN/bin` and `$PN/lib`: none needs `libitcl4.2.3.so`, `libitk4.1.0.so`, `libtclx8.4.so` or `libtdom0.8.3.so`, and no directory `$PN/lib/{itcl4.2.3,itk4.1.0,tclx8.4,tdom0.8.3,Img1.4.16}` exists.
- [ ] **Step 4: All checks**: `$X python check_stack.py --prefix $PN --out $S/checks/ntk-all.json --expect docs/superpowers/checks/tclstack/baseline-star-dev.json`.
  Expected: exit 0, and `gaia` now passes on `quick-cube` too, because `gaia_wish` is relinked against the current HDF5. Copy the file to `docs/superpowers/checks/tclstack/star-ntk.json`.
- [ ] **Step 5: Commit** any component changes and `star-ntk.json`: `tclstack: record the checks of the updated stack`.

### Task 8: GAIA's speed

**Files:**
- Create: `applications/gaia/benchmark/results/2027-MM-DD-slac-build-gaia-xvfb-ntk.jsonl`, `…-gaia-xvfb-dev.jsonl`
- Modify: `docs/superpowers/spikes/native-tk/RESULTS.md` (a section "Stage 1")

- [ ] **Step 1: Run stage 0's benchmark on both installations**, alternating, in one session under `$X`: `P` on the image sets, then `PN` on the image sets and `cube-f32`, then `P` again, with labels `xvfb-dev` and `xvfb-ntk`.
- [ ] **Step 2: Compare.** `summarize.py --markdown` on the files.
  Expected: on each image operation, `PN`'s median is within 10% of the faster of `P`'s two runs, or the difference is within the two `P` runs' own spread. An operation outside both is investigated before the stage is done (a profile of the operation in both builds with `perf record` on `gaia_wish`).
- [ ] **Step 3: Write "Stage 1" in `RESULTS.md`**: the tables, the comparison, the first GAIA cube numbers, the check results, and which versions are now installed.
- [ ] **Step 4: Commit**: `native-tk: record GAIA's speed on the updated Tcl/Tk stack`.

### Task 9: Hand-over

**Files:**
- Modify: `thirdparty/tclsys/UPSTREAM.md` (a section "To push")

- [ ] **Step 1: Write "To push"**: for each package repository, the branches and tags to push (`vendor`, the new tag, `master`), in the order Tcl, Tk, itcl, itk, TclX, tdom, tkimg, skycat (if Task 4 changed RTD), and then the superproject branch `native-tk`; each with the exact `git -C <path> push origin <refs>` command for the maintainer to run.
  Expected: `git -C <path> log origin/master..master --oneline` for each package lists exactly the commits of this stage.
  Check that `## To report` has one drafted report per *kept* upstream bug, each with the Tk/Tcl version it was checked against, a minimal script that shows it, and the patch; they are for the maintainer to file, and nothing is posted.
- [ ] **Step 2 (maintainer, on the Mac):** build the same commits into a copy of the maintainer's XQuartz installation (as the Giza plans' `make-prefix.sh`), run `check_stack.py --prefix` on it, and stage 0's benchmark with the label `xquartz-ntk`; put the results in `RESULTS.md`.
  Expected: the same checks pass as on the old installation, and GAIA is no slower.
- [ ] **Step 3: Commit**: `tclsys: list what to push for the Tcl/Tk stack update`.
