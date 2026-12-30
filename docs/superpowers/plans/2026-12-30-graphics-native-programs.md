# Native PGPLOT Programs Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Every program that uses native PGPLOT works as well with Giza as with Pearson's PGPLOT, PAMELA's plots join KAPPA's, Starlink builds on Linux systems without SDL3, and a program on another machine can draw in a native window here.

**Architecture:** SDL3 becomes a third-party component that is built only if the system has none, and only `giza-window` contains it.
`giza-window ssh HOST` forwards the socket that Giza already uses, so drawing commands and not pictures cross the network.
PAMELA gets three small routines on top of `KPG1_PLOT`, which own the pictures and the axes, and its tasks keep their own PGPLOT calls for the data.

**Tech Stack:** C99 (Giza), Fortran 77 (PAMELA, SPECX), Autotools, CMake 3.16 or later (only to build SDL3), OpenSSH 6.7 or later, Python 3 standard library (tests).

**Spec:** `docs/superpowers/specs/2026-12-26-graphics-on-giza-design.md`, stage 4 of "Order of work", with "PAMELA moves to KAPLIBS and AST", "Programs that open PGPLOT devices themselves" and "Bundled Cairo and SDL3".
Two things differ from it, for the maintainer to decide with this plan:

1. **Bundled Cairo is not in this plan.** Every Linux system that Starlink targets has Cairo, Rocky Linux 9 included, and Homebrew has it. It needs Meson, Ninja and four more libraries. It is only necessary for a macOS release that runs without Homebrew, and becomes a plan of its own before such a release.
   Whether it is ever needed on Linux depends on the oldest release to support, which Task 1 looks at.
2. **Windows for programs on another machine are new** (Task 2). The maintainer asked for them on 2026-12-30, and a trial with KAPPA worked with the present protocol.

Stage 5 is SUN/95, project 2 the StarTcl widget, and project 3 the GKS programs, FIGARO included.

## Global Constraints

- Never push, and never post to GitHub. Only the maintainer does either.
- Never write to `/Users/timj/star-gnu`, which has Pearson's PGPLOT for comparisons.
- Paths used below: `G=/Users/timj/work/starlink/scratch/giza/src` (Giza clone, branch `starlink`), `W=/Users/timj/work/starlink/scratch/graphics` (git worktree of branch `graphics-giza`), `P=/Users/timj/star-giz` (private prefix), `S=/Users/timj/work/starlink/scratch/giza` (local helpers, not committed).
- Commits that exist in `G` and `W` when this plan starts stay as they are. Corrections to a commit of this plan use `git commit --fixup`.
- Commits end with `Co-Authored-By: Claude Opus 5.6 <noreply@anthropic.com>` and nothing else.
- **No window appears on the maintainer's screen.** Tests set `SDL_VIDEO_DRIVER=dummy` or use Xvfb, and have their own `GIZA_WINDOW_DIR`. Only the maintainer runs things on a real display.
- Every program that is started is stopped again by its process id. Nobody runs `pkill` or `killall`.
- Anything that draws extreme sizes or more than 50,000 marks runs under `$S/guard SECONDS MEGABYTES COMMAND`, with at most 60 s and 900 MB. No random, damaged or crafted lists.
- In the VM only `~/giza-check` is written, with limits on time and memory. Nothing is installed there without the maintainer.
- Every ADAM program runs with its own temporary `ADAM_USER`, `AGI_USER`, `HDS_SCRATCH` and `HOME`.
- The Bash tool runs zsh: unquoted variables are not split into words, and unmatched globs are errors.
- `libgiza` gains no dependency. Only `giza-window` links with SDL3. No program of this plan links libX11, libXt or `libgwm`.
- A build never fetches anything from the network. Sources are submodules.
- Each Giza commit could be offered upstream alone. Generated files are a separate commit, `build: regenerate`.
- When Giza changes, commit in `G`, fetch that commit into `thirdparty/giza/giza` from `G`, commit the new version in `W` with its line in `thirdparty/giza/UPSTREAM.md`, and install it in `P` with `$S/build-component.sh thirdparty/giza`.
- When a rule comes from PGPLOT, port it from `libraries/obsolete/pgplot`. Do not approximate it.
- Comments describe the code as it is, not its history, this plan, or earlier mistakes.
- Prose has one sentence per line, in American English. Python passes `ruff check`, `ruff format --check` and `mypy --strict`.
- A change that a user can see has an entry in the package's news file.

## Review Focus

1. **A checkout on a machine without SDL3 where `make configure-deps` was skipped.** `./configure` must stop with a sentence that says to run it, not with an error about pkg-config. Test in Task 1.
2. **The connection to the other machine ends while a command there waits for the cursor.** The command must end with an error, and the window here must stay usable. Test in Task 2.
3. **A PAMELA script with `device=plot.ps/cps`, or with `/xserve`.** It must work as before, and write to the same file. Test in Task 5.
4. **A profile that is constant, or has only bad pixels.** PGPLOT drew empty axes, but AST refuses a plot without height. The task must draw axes with some height and go on. Test in Task 5.
5. **`extopt`, which makes a plot for every column that the user asks for.** In a file each must have its own page, and in a panel only that panel may be replaced. Test in Task 6.

## Files

| File | Responsibility |
|---|---|
| `thirdparty/sdl3/` (new component, submodule `SDL`) | SDL3 for systems without it, as a static library |
| `thirdparty/giza/configure.ac` | Finds SDL3 in the system or in the prefix |
| Giza `window/giza-window-ssh.c`, `.h` (new) | `giza-window ssh` |
| Giza `src/giza-screen-connect.c` | `GIZA_WINDOW_SOCKET` |
| `$S/pages/` (new, not committed) | Every PGPLOT routine that Starlink calls, drawn with both libraries |
| `applications/specx/misc/graphcap.txt` | SPECX's devices |
| `applications/pamela/src/pam_plot.f`, `pam_axes.f`, `pam_done.f`, `PAM_PLT` (new) | PAMELA's pictures and axes |
| `applications/pamela/pamela.ifd.in` | `DEVICE`, `CLEAR` and `STYLE` of each task |
| `applications/pamela/plot_test.py` (new) | PAMELA's plots, with the helpers of `applications/kappa/plot_session.py` |

---

### Task 1: SDL3 for systems without it

**Files:**
- Create: `thirdparty/sdl3/{bootstrap,configure.ac,Makefile.am,component.xml.in}`, submodule `thirdparty/sdl3/SDL`
- Modify: `.gitmodules`, `thirdparty/configure.ac` (`AC_CONFIG_SUBDIRS`), `thirdparty/giza/configure.ac`, `Makefile.dependencies`, `componentset.xml`, `README` ("Prerequisites")

**Interfaces:**
- Produces: component `sdl3`, which installs `lib/libSDL3.a`, `include/SDL3/` and `lib/pkgconfig/sdl3.pc`, or only its manifest if the system has SDL 3.2 or later. Configure option `--with-bundled-sdl3` builds it in any case.

Decisions:

- The submodule is `https://github.com/libsdl-org/SDL.git` at tag `release-3.4.22` (`4efb4a0d95`), with `shallow = true`. Perl's submodule also names its upstream repository, so no fork is needed.
- The pattern is `thirdparty/mesa3d/mesa`: targets `sdl3-src` and `sdl3-stamp`, and `STAR_SPECIAL_INSTALL_COMMAND` for the manifest.
- CMake is the first of these that is there: one of version 3.16 or later on `PATH`, the one that Starlink's VTK has built, or one that is built from `thirdparty/kitware/vtk/cmake` in a directory of its own and not installed.
- CMake options: `-DCMAKE_BUILD_TYPE=Release -DCMAKE_INSTALL_LIBDIR=lib -DSDL_STATIC=ON -DSDL_SHARED=OFF -DSDL_TEST_LIBRARY=OFF -DSDL_TESTS=OFF -DSDL_EXAMPLES=OFF -DSDL_INSTALL_DOCS=OFF`, and `OFF` for `SDL_AUDIO`, `SDL_JOYSTICK`, `SDL_HAPTIC`, `SDL_HIDAPI`, `SDL_SENSOR`, `SDL_CAMERA`, `SDL_POWER`, `SDL_DIALOG`, `SDL_TRAY` and `SDL_GPU`. A trial took 58 s on the Mac and 30 s in the VM.
- Giza's own `configure` runs inside `thirdparty/giza/configure`, so SDL3 has to be installed before that: `STAR_DECLARE_DEPENDENCIES([configure], [sdl3])`, which `make configure-deps` honors as it does for Perl and Tcl.
- `thirdparty/giza/configure.ac` puts `$prefix/lib/pkgconfig` in front of `PKG_CONFIG_PATH` for its own checks and for the nested `configure`.

- [ ] **Step 1: Write the check that fails.** Make `$S/sdl3/no-sdl3.sh`, which configures `thirdparty/giza` with `PKG_CONFIG_LIBDIR` set to a directory that has the `.pc` files of Cairo, FreeType, Fontconfig and what they need, but not `sdl3.pc`.
  Run it before the change. Expected: it stops with "Giza needs the development files of SDL 3.2 or later".
- [ ] **Step 2: Add the component,** and regenerate `Makefile.dependencies` and `componentset.xml` as the commit `pamela: link with Giza` did.
- [ ] **Step 3: Change the message** of `thirdparty/giza/configure.ac` for the case that neither has SDL3: `Giza needs SDL 3.2 or later. Install its development files, or run "make configure-deps" in the top directory to build Starlink's copy`.
- [ ] **Step 4: Check on the Mac.** Run `no-sdl3.sh` with an empty prefix. Expected: the new message (Review Focus 1). Build `sdl3` with `--with-bundled-sdl3` into `$P`, and run it again. Expected: `giza-window` is built, `otool -L` shows no `libSDL3`, and `make check` in Giza's `test/window` passes 7 and skips 1.
- [ ] **Step 5: Find the oldest Linux that works.** The maintainer wants to know which releases can be supported with the Cairo that they have:

  | Release | Cairo | CMake | SDL3 |
  |---|---|---|---|
  | Rocky Linux 8 | 1.15.12 | 3.26.5 | none |
  | Ubuntu 22.04 | 1.16.0 | 3.22.1 | none |
  | Rocky Linux 9 | 1.17.4 | 3.31.8 | none |

  `$S/linux/old-linux.sh RELEASE COMMAND...` unpacks the official container or base image for aarch64 (`dl.rockylinux.org`, `cdimage.ubuntu.com`), with its checksum verified, in `~/giza-check/old/RELEASE` in the VM, and runs commands in it with `bwrap --unshare-user --uid 0`, which works there without root.
  Get these packages, or those of the same purpose, with its package manager, and if that cannot set the owners of files without root, download and unpack them: a C, C++ and Fortran compiler, `make`, `cmake`, `pkgconf`, and the development files of Cairo, FreeType, Fontconfig, X11 (`Xext`, `Xrandr`, `Xcursor`, `Xi`, `Xfixes`, `Xss`, `Xtst`), Wayland with its protocols, `xkbcommon`, `libdecor` if there is one, and EGL, and Xvfb.
  In each, build SDL3 and Giza as the components do, and run Giza's `make check`.
  Expected: SDL's configure reports `SDL_X11` as `ON`, and `SDL_WAYLAND` where the release has Wayland 1.18 or later. All tests pass, with `test-window-x11` not skipped.
  A test that fails only for the age of Cairo is a finding: correct Giza if the correction is small, as for the color bar that Cairo up to 1.17.4 smooths in SVG files, and otherwise report what a user would see.
  The result is a table of releases in `$S/linux/releases.md`: what works, what is different, and what is missing.
- [ ] **Step 6: Documentation.** `README` names SDL3 as optional, the oldest releases that Step 5 found to work, and their packages. `docs/build-followups.md` gets an entry for the bundled Cairo, with what it is needed for.
- [ ] **Step 7: Commit** as `sdl3: add SDL 3.4.22 for systems without it` and `giza: use Starlink's SDL3 if the system has none`.

### Task 2: Windows here for programs on another machine

**Files:**
- Create: Giza `window/giza-window-ssh.c`, `window/giza-window-ssh.h`, `test/window/test-window-ssh`
- Modify: Giza `window/giza-window.c` (`main`, `show_usage`), `src/giza-screen-connect.c`, `test/window/Makefile.am`, `.gitignore`

**Interfaces:**
- Consumes: the protocol of `src/giza-screen-protocol-private.h`, which does not change. `GIZA_SCREEN_PROTOCOL` stays 1.
- Produces: the command `giza-window ssh [OPTION-OF-SSH]... HOST [COMMAND]`, and the environment variable `GIZA_WINDOW_SOCKET`.
  `int _giza_window_ssh (int argc, char **argv);` in `giza-window-ssh.h` returns the status of `ssh`.

What it does:

1. It connects to the window program here, or starts it, and keeps that connection until `ssh` ends. The window program does not stop while a connection is open, which matters since the other machine cannot start it.
2. It runs `ssh -o ExitOnForwardFailure=yes -o ServerAliveInterval=15 -R REMOTE:LOCAL [OPTION]... HOST SCRIPT`, with `-t` if its input is a terminal.
   REMOTE is `/tmp/giza-` and 32 hexadecimal digits from `/dev/urandom`. `sshd` makes that socket with the mode 600.
   The letters of options that take a value are those of `ssh(1)`, so that HOST is found.
   SCRIPT is `env GIZA_WINDOW_SOCKET=REMOTE sh -c '...'`, as the login shell that reads it can be `tcsh`. It runs COMMAND with the user's own shell, or that shell with `-l` if there is no COMMAND, removes REMOTE, and returns the status of COMMAND.
3. With `GIZA_WINDOW_SOCKET` set, the library connects to that socket only. It never starts a window program then, and never looks for another. If nobody answers, the error is `The windows of the machine that you logged in from cannot be reached`.
4. If the protocols differ, the error says which side is older: `giza-window on the machine that you logged in from is older than this giza`, or `newer`.
5. The check that the other end belongs to the same user stays. It holds on both machines, as `ssh` and `sshd` run as the user.

- [ ] **Step 1: Write `test/window/test-window-ssh`.** A stand-in for `ssh`, first on `PATH`, reads `-R`, makes a symbolic link from REMOTE to LOCAL, and runs SCRIPT with `$SHELL -c` in an environment without `GIZA_WINDOW_DIR`. The test needs no network, and runs with `sh`, and with `tcsh` if there is one. It checks that
  - `giza-window ssh host giza-window make there` makes the window `there` in the window program of the caller, and leaves no file `REMOTE`;
  - the status of COMMAND is returned (`exit 7` gives 7);
  - options before HOST reach `ssh` unchanged and in their order (`-p 2222 -o X=Y`), and a COMMAND with quotes and spaces arrives as `ssh` would deliver it;
  - the window program is still there after `GIZA_WINDOW_IDLE=1` and 3 s without a window, while the command runs, and ends after it;
  - with `GIZA_WINDOW_SOCKET=/tmp/none`, `giza-window make` fails with the sentence of point 3 and starts nothing.
- [ ] **Step 2: Add to `test-window-cursor.c`:** `test_lost_connection` puts a relay between a program that waits for the cursor and the window program, and ends the relay. The program must end within 2 s with an error, and the next program must get the cursor of the same window (Review Focus 2).
- [ ] **Step 3: Run both.** Expected: FAIL with "This is not one of its commands".
- [ ] **Step 4: Implement.** Use `execvp` for `ssh` and an array of arguments. No text goes through a shell on this side.
- [ ] **Step 5: Run Giza's `make check`** on the Mac and in the VM. Expected: all pass.
- [ ] **Step 6: Try it with real `ssh`.** `$S/remote/try.sh` runs `giza-window ssh` from the Mac to the VM with the dummy driver on both sides, and there KAPPA's `display`, `contour` and `cursor` on `xwindows`, with a click sent on the Mac.
  Expected: the picture equals that of a local window pixel by pixel, apart from the text, whose fonts are those of the Mac, and `cursor` prints the position of the click.
  Repeat it through a relay that adds 100 ms to each direction, and record how long `display` takes over it and over `ssh -Y` to Xvfb.
- [ ] **Step 7: Document it** in `giza-window --help` and in `agi.news`, with this warning: `Programs on the other machine can draw in your windows and read your clicks in them. Use it only with machines that you trust.`
- [ ] **Step 8: Commit** as `window: show the windows of programs on another machine`.

### Task 3: Every PGPLOT routine, with both libraries

**Files:**
- Create: `$S/pages/{pages.f,compare.py,README.md}` (not committed)
- Modify: Giza, where a difference is a fault

The native programs, AGI and KAPLIBS call 73 routines of PGPLOT, and Giza has all of them.
The GKS programs call 55 more, 13 of which Giza lacks. Of these only `PGSETC` is called outside `libraries/pgp`, by FIGARO, which is part of project 3.

- [ ] **Step 1: Write `pages.f`.** It calls the 73 routines, and the 42 others that Giza has. One page for each group, with every argument that PGPLOT documents: axes (`PGBOX`, `PGENV`, `PGTBOX`, all options, logarithmic and reversed axes), text (`PGTEXT`, `PGPTXT`, `PGMTXT`, `PGQTXT`, every escape sequence), lines and markers (all of -8 to 127), fills, `PGERR*`, `PGARRO`, `PGCONT`, `PGCONB`, `PGGRAY`, `PGIMAG`, `PGPIXL`, `PGLDEV`, viewports and windows (`PGSVP`, `PGVSIZ`, `PGVSTD`, `PGWNAD`, `PGPAPER`, `PGSUBP`), and every inquiry, whose numbers are printed on the page.
  Include limits that are reversed, that are equal, and that are outside the plot.
- [ ] **Step 2: Write `compare.py`.** It builds `pages.f` with Pearson's library of `/Users/timj/star-gnu` and with Giza's, runs each with `/CPS` and `/VCPS`, turns the pages into PNG with Ghostscript, and makes `$S/pages/index.html` with both side by side and the numbers that differ.
- [ ] **Step 3: Go through all differences.** Each gets one line in `README.md`: a fault of Giza, or accepted with the reason. Fonts, smoothing and the decisions in `$S/rulings*.md` are accepted already.
- [ ] **Step 4: Fix each fault in Giza,** test first, in its own commit, in `test/C/`.
- [ ] **Step 5: Add to `$S/later.md`,** for project 3: FIGARO needs `PGSETC`, another name of `PGSCH`, and uses `PGETXT`, which does nothing in Giza.

### Task 4: SPECX and the other native programs

**Files:**
- Modify: `applications/specx/misc/graphcap.txt`, `applications/specx/specx.news`, Giza or a program where a difference is a fault
- Delete: `applications/specx/misc/graphcap.txt.native`, `applications/specx/misc/graphcap.txt.stlink`, which nothing installs

- [ ] **Step 1: Write `$S/specx/devices.py`,** which starts SPECX for each name in the installed `graphcap.txt`, draws one map and one spectrum, and checks that there is a file of the right type and size, or a window.
  Run it. Expected: FAIL for `gwm`, `retro`, `ikon`, `tek_4010`, `tek_4014`, `vt125`, `ln03_*` and `gif_*`, which Giza does not have.
- [ ] **Step 2: Change the table.** Remove the names that Giza does not have, and add, in the format of the others:

```
33  pdf_l          /pdf           F  F  T  T    specx_pgplot.pdf
33  pdf_p          /vpdf          F  F  T  T    specx_pgplot.pdf
34  svg_l          /svg           F  F  T  T    specx_pgplot.svg
34  svg_p          /vsvg          F  F  T  T    specx_pgplot.svg
35  png            /png           F  F  T  T    specx_pgplot.png
```

  SPECX accepts the shortest unique start of a name, so check that every old name that stays is still unique.
- [ ] **Step 3: Run it again.** Expected: PASS. Draw three plots in one session on `pdf_l`. Expected: one file with three pages.
- [ ] **Step 4: Compare the plots of each program** beside Pearson's, with `$S/compare.py`:
  - PISA: `pisafit`, `pisaplot`, `pisagrey`, each also in `pisa_mon4`;
  - CCDPACK: `drawndf`, `plotlist` and `picinfo`;
  - POLPACK: `polplot`, with vectors, a key, and polar and equatorial axes;
  - SURF: `scuover`, `despike`, `scuplot`, `sdip`, with the maintainer's data as in stage 3;
  - OBSERVE: each of its plots;
  - POLMAP: each command that draws (`iplot.f`, `quplot.f`, `triplot.f`, `tpoly.f`, `contdef.f`, `text.f`, `drawline.f`), and each range that is set with the cursor;
  - SPECX: spectra, maps in gray and color, contours, and channel maps.
  A plot that is not compared gets a line in `$S/compare/index.html` that says why.
- [ ] **Step 5: Correct what is a fault,** each with a test and its own commit. `$S/later.md` has four to start with: PISAFIT's limits without a value (`pisafit.f:837`, `pisafit4.f:840`), PISAPLOT's and PISAGREY's status after a device that cannot be opened, and the legend of OBSERVE for a star that never rises.
- [ ] **Step 6: Commit** the table as `specx: draw in PDF, SVG and PNG files`.

### Task 5: PAMELA's plots as pictures

**Files:**
- Create: `applications/pamela/src/pam_plot.f`, `pam_axes.f`, `pam_done.f`, `PAM_PLT`, `applications/pamela/plot_test.py`
- Modify: `applications/pamela/src/{polfit,splnfit,noise,picstat,profit,optext,pplot}.f`, `src/Makefile.am`, `Makefile.am`, `configure.ac`, `pamela.ifd.in`
- Delete: `src/{plotfit,pgstart,pgstop,pgsetlims}.f`, and `SPLFITR` and `POLYFITR` with what only they call. A search shows no caller.

**Interfaces:**
- Consumes: `KPG1_PLOT`, `KPG1_ASGRD`, `KPG1_PGCLR`, `KPG1_PGCLS` of KAPLIBS.
- Produces:

```fortran
      SUBROUTINE PAM_PLOT( TASK, LIMITS, LOGAX, XLABEL, YLABEL, TITLE, STATUS )
C     CHARACTER*(*) TASK        name of the task, as NOISE
C     REAL LIMITS(4)            X1, X2, Y1, Y2: the values themselves, also with LOGAX
C     LOGICAL LOGAX             both axes are logarithmic
      SUBROUTINE PAM_AXES( STATUS )
      SUBROUTINE PAM_DONE( STATUS )
```

Rules for them:

- The first `PAM_PLOT` of a task opens `DEVICE` and clears the current picture if `CLEAR` is true. A later one makes a new page if the current picture was the whole device, and clears that picture otherwise. It never waits for a key.
- It saves a `FRAME` and a `DATA` picture (`KPG1_PLOT` with `'NEW'`, `PAMELA_<TASK>`, an aspect ratio of 0), and leaves the PGPLOT window at `LIMITS`, or at their logarithms to base 10 with `LOGAX`. So the task goes on with its own `PGLINE`, `PGPOINT`, `PGBIN`, `PGGRAY` and `PGCURSE` in the coordinates that it has now.
- `PAM_AXES` draws the axes with AST after the data, with `LogPlot(1)=1,LogPlot(2)=1` for `LOGAX`, and leaves the window as it was. The labels and the title are defaults, which `STYLE` can change. Colors, fonts and widths of the axes are those of KAPPA's plots, and no longer light blue and yellow.
- Limits without width get some: half of the value on each side, or 0.5 if it is zero.
- `PAM_DONE` can be called at any time, also after an error or without a plot, and leaves the picture that was current before the task as the current one, as KAPPA does.
- A device that cannot be opened is an error in every task. `optext` ignored it, and `noise` went on drawing.

Parameters: in all ten tasks `DEVICE` has `association <-GLOBAL.GRAPHICS_DEVICE`, as in KAPPA. `CLEAR` (`_LOGICAL`, `vpath DEFAULT`, default `TRUE`) and `STYLE` (`LITERAL`, `vpath CURRENT,DEFAULT`, default `!`) are new in the seven tasks of this task, and are never asked for. Task 6 adds them to the other three. `DEVICE` is asked for at the same place in the order of the questions as now.

- [ ] **Step 1: Write `plot_test.py`,** which makes its frame and flat field with KAPPA's `maths` and `creframe`, as `$S/w8/prog/track.py` does. For each of the seven tasks, by name of the task. The helpers come from `../kappa/plot_session.py`, which `sys.path` names as `window_test.py` does:
  - `test_labels`: with `device=pdf_l`, `pdftotext` finds the two labels and the title that the task has now, for `noise` "Mean value", "RMS fluctuation" and "Noise analysis";
  - `test_limits`: KAPPA's `gdstate` gives a `DATA` picture with the limits that the task has now, for `noise` 0.1 to 100,000 and 1 to 1000. KAPPA's `cursor`, clicked in the middle of the plot of `noise` in a window, reports 100 and 31.6 within 2 percent, so the saved Plot has the logarithmic axes too;
  - `test_panel`: after `display` in the left half and `picdef` for the right half of `apdf_l`, the plot changes no pixel of the left half, and `picsel` finds both pictures;
  - `test_old_devices`: `device=plot.ps/cps` writes `plot.ps`, and `device=/xserve` draws in the window `xserve` (Review Focus 3);
  - `test_constant`: a frame with one value everywhere, and one with only bad pixels in the region, end without an error of AST (Review Focus 4);
  - `test_no_device`: a file in a directory that does not exist is an error, and the next KAPPA command still finds the picture that was current;
  - `test_gdset`: after `gdset pdf_l` no `device=` is needed, and no question is asked.
- [ ] **Step 2: Run it.** `python3 -I applications/pamela/plot_test.py --starlink $P`. Expected: FAIL for all but `test_old_devices`.
- [ ] **Step 3: Write the three routines,** and change `polfit` and `splnfit`, whose plots are the simplest. Expected: their tests pass.
- [ ] **Step 4: Change `picstat`, `profit`, `optext`, `pplot` and `noise`.** `noise` goes on to plot logarithms. The two faults of `optext` and `pplot` found on the way get their own commits: `YPLOT(I)` where `IX` is meant (`optext.f`), and `SUM1`, which is never set to zero in the Y direction (`pplot.f`), each with a test of the values that are drawn.
- [ ] **Step 5: Compare the values with those of the old programs.** `$S/pamela/values.py` runs each task of `/Users/timj/star-gnu` and of `$P` with the same input, cuts out the inside of the axes, scales both to 1000 by 1000 pixels, and reports the largest distance from a data pixel of one to the nearest of the other. Expected: at most 3 pixels. It makes a page with both beside each other for the maintainer.
- [ ] **Step 6: Declare what PAMELA links:** `kaplibs_link_adam` in `Makefile.am`, and `kaplibs`, `agi` and `ast` in `STAR_DECLARE_DEPENDENCIES`. Regenerate `Makefile.dependencies` and `componentset.xml`.
- [ ] **Step 7: Run all tests of PAMELA and KAPPA.** Commit as `pamela: remove routines that nothing calls`, `pamela: save plots as pictures of the graphics database`, and the two corrections.

### Task 6: PAMELA's images, cursors and series of plots

**Files:**
- Modify: `applications/pamela/src/{regpic,get_lim,plotreg,track,get_point,extopt}.f`, `pamela.ifd.in`, `plot_test.py`

**Interfaces:**
- Consumes: `PAM_PLOT`, `PAM_AXES`, `PAM_DONE` of Task 5.

- [ ] **Step 1: Write the tests.**
  - `test_regpic_cursor` and `test_track_cursor`: clicks at known places in a window give the pixel numbers there, within half a pixel, also when the plot is in the right half of the window, and when the window was made larger.
  - `test_regpic_limits`: two clicks from top to bottom and from bottom to top give the same limits. `get_lim.f` swaps them wrongly now (`Y1 = Y2` and then `Y2 = Y1`), and compares `Y2` with the limit of X.
  - `test_image_and_fit`: `track` draws its image, and then the fit over it, in one picture. The residuals are a new page in a file, and replace the image in a window.
  - `test_extopt_pages`: five plots on `pdf_l` give five pages. In the right half of `apdf_l` they leave the left half as it was, and the last one is there (Review Focus 5).
  - `test_extopt_skip`: `S` and `E` at the terminal do what they do now.
- [ ] **Step 2: Run them.** Expected: FAIL.
- [ ] **Step 3: Change the tasks,** and give them `CLEAR` and `STYLE`. Each opens its device once. `track` puts its image in the `DATA` picture, whose place replaces the viewport from 0.2 to 0.8. Images are drawn before the axes. `PGIDEN` goes, as it writes over the whole window.
- [ ] **Step 4: Run all tests, and `$S/pamela/values.py` for these three.** Expected: PASS.
- [ ] **Step 5: Describe PAMELA's changes** in its help (`pamela.ifd.in`), `html/` and `README`: `gdset`, `CLEAR`, `STYLE`, plots beside KAPPA's, and that a device on the command line is no longer kept for the next task.
- [ ] **Step 6: Commit** as `pamela: draw images and series of plots as pictures`, with the correction of `get_lim.f` before it.

### Task 7: Proof

- [ ] **Step 1: Clean build** of `sdl3`, `giza`, `agi`, `kaplibs`, `kappa` and all programs of this plan in a new prefix made with `$S/make-prefix.sh`, and `$S/check-links.sh`. Expected: no program but `ndfpack_mon` and `ccdwish` reaches libX11, libXt or `libgwm`.
- [ ] **Step 2: All tests on the Mac:** Giza, AGI, KAPLIBS, KAPPA's `filedevice_test.py` and `window_test.py`, and PAMELA's `plot_test.py`.
- [ ] **Step 3: The same in the VM,** `window_test.py` included, which has not run on Linux yet, and Giza on the older releases of Task 1.
- [ ] **Step 4: A review of the whole branch** since the commit `agi: keep the current picture if a device cannot be opened` by a fresh reviewer, and one round of corrections.
- [ ] **Step 5: For the maintainer,** a page `$S/stage4-report.md` with the comparisons to look at, and what needs hands:
  - `giza-window ssh` from the Mac to the VM, with `display` and `cursor`;
  - PAMELA's `track` and `regpic` with the cursor beside a KAPPA image;
  - SPECX in a window, and in a PDF file.
- [ ] **Step 6: Update** `$S/pr96.md` and `$S/later.md`, and in the spec the sections that this plan changes: "Bundled Cairo and SDL3", and "Window program" with `giza-window ssh`.
