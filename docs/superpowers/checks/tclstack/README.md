# Checks of the Tcl/Tk stack

`check_stack.py` checks that a Starlink installation's Tcl/Tk stack, and the programs built on it, still work.
It is run on an installation before and after a change to the stack, and the two sets of results are compared.

## Running

```sh
docs/superpowers/spikes/native-tk/xvfb/xvfb-run.sh \
    python3 docs/superpowers/checks/tclstack/check_stack.py \
    --prefix /path/to/star --out results.json
```

- `--only NAME,...` runs only the named checks.
- `--expect FILE.json` takes an earlier results file; a check that failed there too is reported as `fail (expected)` and does not make the run fail.
- `--data DIR` is the directory of the benchmark's data sets (`applications/gaia/benchmark/make_data.py`), used by the GAIA checks.

The run prints one line per check, `NAME pass|fail DETAIL`, writes every result to the `--out` file, and exits 1 if a check failed that was not expected to.
Checks that open windows need a display; `xvfb-run.sh` gives each run its own.
Only the standard library is used, and Python 3.9 is enough.

## The environment

Each check runs in a new directory with its own `HOME`, `ADAM_USER`, `HDS_SCRATCH`, `AGI_USER` and `RTD_REMOTE_DIR`.
Its environment is what the installation's `etc/profile` sets up for a login that has only `DISPLAY`, `XAUTHORITY`, `USER`, `LOGNAME`, `TERM` and `TMPDIR` from the caller.
`TCLLIBPATH`, `TCL_LIBRARY`, `TK_LIBRARY` and `STARLINK` are then removed, as are the directories of `LD_LIBRARY_PATH` outside the installation, and the installation's `bin`, `bin/startcl` and `buildsupport/bin` come first on `PATH`.
The profile's `LD_LIBRARY_PATH` is kept because some programs, such as RTD's `tRtd`, have no run path of their own.

Every check reports where it loaded its files from: the Tcl library, the interpreter, and the files of every package it loaded, or, for the GAIA checks, the Tcl/Tk libraries that `gaia_wish` resolves.
A check fails if any of them is outside the installation, so that a check cannot pass by using another installation.
Any System V IPC objects the programs leave behind are removed at the end of the run.

## The checks

| Name | Program | Passes when |
|---|---|---|
| `versions` | `tclsh8.6`, `wish8.6` | `Itcl`, `Tclx`, `tdom`, `Tk`, `Itk`, `Iwidgets`, `Img` and `BLT` load, and each has exactly one version installed |
| `tcl` | `tclsh8.6` | `clock format`, `encoding convertto` and `zlib` work |
| `tk` | `wish8.6` | a canvas with a line, text and an image item is read back with tkimg's `window` format, with the right size and pixels |
| `itcl` | `wish8.6` | an itcl class's method runs, and an itk widget is mapped |
| `iwidgets` | `wish8.6` | an entry field and a combo box are mapped and work |
| `tclx` | `tclsh8.6` | `keylset`, `keylget`, `lassign` and `id user` work |
| `tdom` | `tclsh8.6` | an XML document is parsed and queried with XPath |
| `tkimg` | `wish8.6` | a photo is written as PNG, JPEG and GIF and read back at the same size |
| `blt` | `bltwish` | a graph with a vector element is mapped |
| `adam` | `awish` | KAPPA's monolith is started with `adamtask`, and `creframe` run through it makes an NDF |
| `lutedit` | `awish` | KAPPA's `lutedit.tcl` shows its main window |
| `stardemo` | `awish` | KAPPA's `stardemo.tcl -nopaging` shows its main window |
| `polka` | POLPACK's `polka` task | Polka's Tcl interface shows its main window |
| `ccdalign` | CCDPACK's `ccdalign` task | the `ccdalign.tcl` interface shows its main window |
| `gaia` | `gaia.sh` | the benchmark's `run_bench.py --quick` on `quick-f32` and `quick-cube` succeeds |
| `gaiadisp` | `gaia.sh`, `gaiadisp.sh` | `gaiadisp` loads `quick-f32.fits` into a running GAIA, which then reports that file |
| `gaia3d` | `gaia_wish` | the VTK Tcl packages that gaia3d uses load |
| `camera` | `rtdServer`, `gaia.sh` | the benchmark's `camera_check.py` passes |

The program checks run the program's own Tcl script through the `program` check of `checks.tcl`.
That check waits 20 seconds and passes if the program then shows a main window, with no background error and no dialog (a transient toplevel, or one of class `Dialog`), since a program that starts cleanly shows neither.
Polka and CCDALIGN are ADAM tasks that find their Tcl scripts through `POLPACK_DIR` and `CCDPACK_DIR`.
Their checks point that variable at a copy of the installation's layout made of links, in which the script runs the real one under `checks.tcl`.
They are given 8 by 8 ramp images made by KAPPA's `creframe`, with the POLPACK extension item `ANLANG` that Polka needs, and Polka is started with `starthelp=false`, as the installations are built without their documentation.
