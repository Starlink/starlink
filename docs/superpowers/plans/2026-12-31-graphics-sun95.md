# SUN/95 and Window Defaults Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** SUN/95 describes the new graphics in the manual's own voice, its plots are drawn by today's KAPPA with proper fonts, and `~/.Xdefaults` sets the size and the colors of windows again.

**Architecture:** `giza-window` reads the X defaults file itself, without an X server, when it makes a window.
A program or `xmake` says which properties of a window were chosen, and the file fills in only the others.
A script draws the figures of SUN/95 from KAPPA's own data, and the manual is changed in commits that contain nothing else.

**Tech Stack:** C99 (Giza), POSIX shell, LaTeX (`starlink.cls`, `pdflatex`), KAPPA commands, Python 3 standard library (tests).

**Spec:** `docs/superpowers/specs/2026-12-26-graphics-on-giza-design.md`, stage 5 of "Order of work", with "Print files" and "Fonts".
Decisions of the maintainer on 2026-12-31 that go beyond it:

1. `giza-window` reads `~/.Xdefaults`, so that the lines that people have for GWM count again.
   Giza's own name for such lines would be `giza*...`. The name `gwm` is for compatibility with existing installations, and is Starlink's concern and not Giza's, so it is a commit of its own.
   Environment variables for the same purpose are not in this plan, and can come later.
2. Commits that change SUN/95 change only `sun95.tex` and its image files, so that they can be moved or deferred.
3. The text of SUN/95 follows the existing style of the manual, whose main author cares about it.
4. The plots are drawn again with proper fonts.
5. The second page of a PNG or SVG plot goes to `plot_2.png` and not to `plot.png_2`, which was PGPLOT's rule: most systems do not know the second one as a picture.

## Global Constraints

- Never push, and never post to GitHub. Only the maintainer does either.
- Never write to `/Users/timj/star-gnu`, which has Pearson's PGPLOT for comparisons.
- Paths used below: `G=/Users/timj/work/starlink/scratch/giza/src` (Giza clone, branch `starlink`), `W=/Users/timj/work/starlink/scratch/graphics` (git worktree of branch `graphics-giza`), `P=/Users/timj/star-giz` (private prefix), `S=/Users/timj/work/starlink/scratch/giza` (local helpers, not committed).
- The commits of the first four stages are pushed in `G` and `W`, and are not rewritten in this plan. Corrections to a commit of this plan use `git commit --fixup`.
- Commits end with `Co-Authored-By: Claude Opus 5.6 <noreply@anthropic.com>` and nothing else.
- **A commit that changes `applications/kappa/sun95.tex` changes only that file and `applications/kappa/sun95_*.pdf`.** Its subject starts with `KAPPA: `, as its main author writes it. No other commit may need one of these commits, and they come last on the branch, in one row.
- **No window appears on the maintainer's screen.** Tests set `SDL_VIDEO_DRIVER=dummy` or use Xvfb, unset `DISPLAY` and `WAYLAND_DISPLAY`, and have their own `GIZA_WINDOW_DIR`. Only the maintainer runs things on a real display.
- Every program that is started is stopped again by its process id. Nobody runs `pkill` or `killall`.
- Anything that draws extreme sizes or more than 50,000 marks runs under `$S/guard SECONDS MEGABYTES COMMAND`, with at most 60 s and 900 MB. No random, damaged or crafted lists.
- In the VM only `~/giza-check` is written, through `$S/linux/vm.sh COMMAND`, with limits on time and memory. Nothing is installed there without the maintainer.
- Every ADAM program runs with its own temporary `ADAM_USER`, `AGI_USER`, `HDS_SCRATCH` and `HOME`. No test reads the maintainer's `~/.Xdefaults`.
- The Bash tool runs zsh: unquoted variables are not split into words, and unmatched globs are errors.
- `libgiza` and `giza-window` gain no dependency, and do not link with an X library.
- Each Giza commit could be offered upstream alone. Generated files are a separate commit, `build: regenerate`.
- When Giza changes, commit in `G`, fetch that commit into `thirdparty/giza/giza` from `G`, commit the new version in `W` with its line in `thirdparty/giza/UPSTREAM.md`, and install it in `P` with `$S/build-component.sh thirdparty/giza`.
- Where X or GWM has a rule, follow it: `man XrmGetResource`, `man XParseGeometry`, `man XParseColor`, and `libraries/gwm/gwmXrefresh.c`. Do not approximate it.
- Comments describe the code as it is, not its history, this plan, or earlier mistakes.
- Except in SUN/95, prose has one sentence per line, in American English. SUN/95 has British spelling, `co-ordinate`, wrapped lines, and its own macros.
- Python passes `ruff check`, `ruff format --check` and `mypy --strict`.

## Review Focus

1. **An old `~/.Xdefaults` with lines for many other programs,** general lines such as `*background: grey` and `*geometry: 80x24`, comments, continued lines and lines that are not valid. Lines for others have no effect, a general line counts as it did for GWM, and nothing in the file stops a plot. Test in Task 1.
2. **A user who gives only one property to `xmake`,** such as `-width 900`, while the file has a geometry and colors. The option wins, and the file gives the rest. Tests in Tasks 1 and 2.
3. **A program and a `giza-window` of different versions,** on this machine or on two. The program must say what to do, as it does now. Test in Task 1.
4. **A reader who types the commands of a changed passage of SUN/95 one after the other.** They must give the plot that the figure shows. Test in Tasks 3 and 4.
5. **The SUN/95 commits are left out.** The rest of the branch must build, pass its tests, and have no document that refers to them. Test in Task 5.

## Files

| File | Responsibility |
|---|---|
| Giza `window/giza-window-defaults.c`, `.h` (new) | Reads the X defaults file and finds the value of a property of a window |
| Giza `src/giza-screen-protocol.c`, `src/giza-screen-protocol-private.h` | Which properties of a window were chosen; protocol 4 |
| Giza `test/window/test-window-defaults.c` (new) | The rules of the file |
| Giza `src/giza-page.c` (`_giza_page_filename`) | The names of the files of a plot with more than one page |
| `thirdparty/giza/xmake.in` | Passes on only the options that were given |
| `applications/kappa/sun95_figures.sh` (new, not installed) | Draws the ten figures of SUN/95 that show plots |
| `applications/kappa/sun95.tex`, `sun95_gd1.pdf` … `sun95_gd9.pdf`, `sun95_ardwork.pdf` | The manual |
| `$S/sun95/` (new, not committed) | Builds the manual, and compares old and new pages |

---

### Task 1: Giza reads the defaults of windows

**Files:**
- Create: `G/window/giza-window-defaults.c`, `G/window/giza-window-defaults.h`, `G/test/window/test-window-defaults.c`
- Modify: `G/window/giza-window-server.c` (`_giza_do_open`, `_giza_do_make`), `G/window/giza-window.c` (`make_window`, `read_options`, the usage text), `G/window/Makefile.am`, `G/src/giza-screen-protocol.c`, `G/src/giza-screen-protocol-private.h`, `G/src/giza-driver-screen.c` (`_giza_open_window`, `_giza_open_device_screen`), `G/test/window/Makefile.am`, `G/test/window/test-window-server.c`, `G/test/run-test.sh` (a `HOME` of its own for each test), and the documents that describe `giza-window`

**Interfaces:**
- Produces, in `giza-window-defaults.h`:
  - `void _giza_apply_window_defaults (giza_screen_make_t *make);` fills in the properties of a new window that were not chosen.
  - `char *_giza_find_default (const char *text, const char *window, const char *property, const char *property_class);` is the value in the text of such a file, to be freed, or NULL. The tests use it.
- Produces, in `giza_screen_request_t`: `unsigned int chosen;`, a sum of `GIZA_CHOSEN_WIDTH`, `GIZA_CHOSEN_HEIGHT`, `GIZA_CHOSEN_BACKGROUND` and `GIZA_CHOSEN_FOREGROUND`. `GIZA_SCREEN_PROTOCOL` is 4.

**Rules:**
- The file is `$HOME/.Xdefaults`, or `$HOME/.Xresources` if there is none. It is read where the window is, each time that a window is made, so a change counts for the next new window. Only a regular file of at most 1 MiB is read.
- The syntax is that of `man XrmGetResource` under "FILE SYNTAX": `!` comments, `#include "file"` relative to the including file (at most 8 deep), continued lines, `\n`, `\\`, `\nnn`, `?`, and `*` against `.`. Lines that are not valid are skipped.
- A property has the full name `giza.WINDOW.PROPERTY` and the full class `Giza.WINDOW.PROPERTY-CLASS`, with the window's name in both, as `XtGetSubresources` has it in `gwmXrefresh.c`. `man XrmGetResource` under "MATCHING RULES" says which of several lines wins. Among lines that do equally well the last one wins.
- Properties: `geometry`/`Geometry`, `background`/`Background`, `foreground`/`Foreground`, `title`/`Title`, `iconic`/`Iconic`.
- `geometry` has the form of `XParseGeometry`, and is read as `xmake` reads `-geometry`: a size that is not given is that of 800x600, and a place that counts from the right or lower side of the screen is left to the window system. It gives the width, the height and the place that were not chosen.
- Colors are those that `_giza_find_colour` knows, and what `man XParseColor` has for `#` with 3, 6, 9 or 12 digits and `rgb:r/g/b`.
- `iconic` is one of the words that Xt takes for a Boolean, in upper or lower case.
- A value that cannot be used is skipped, and the default of the program counts. `giza-window` writes one line to its error output that names the file, the line's property and the value.
- Order: what was chosen, then the file, then `PGPLOT_BACKGROUND` and `PGPLOT_FOREGROUND`, then the usual page in white on black. A window that is there keeps what it has.
- A device with a size from its caller has chosen it. One with the usual size has not.
- A window without a name, which is that of `/XWINDOW`, takes the lines that count for every window.
- **Second commit:** the name `gwm` and the class `Gwm` count as well as `giza` and `Giza`. A line that names either does better than one that names no program, as in X. If a line for each does equally well, that of `giza` wins.

- [ ] **Step 1: Write the failing tests of the rules** in `test-window-defaults.c`, with `_giza_find_default`. At least these, each with the value that `XrmGetResource` gives:

| Lines | Window, property | Value |
|---|---|---|
| `giza*background: wheat` | `xwindows`, background | `wheat` |
| `giza*background: a`, `giza*xwindows2*background: b` | `xwindows`; `xwindows2` | `a`; `b` |
| `giza*xwindows2*background: b`, then `giza*background: a` | `xwindows2` | `b` |
| `*background: a`, `giza*background: b` | `xwindows` | `b` |
| `Giza*Background: a`, `giza*background: b` | `xwindows` | `b` |
| `giza.?.background: a` | `xwindows` | `a` |
| `giza.background: a` | `xwindows` | none, as a level is missing |
| `giza*geometry: 600x450` with spaces and tabs around it | `xwindows`, geometry | `600x450` |
| `! giza*background: a`, `xterm*background: b`, `giza*background` without a colon | `xwindows` | none |
| `giza*title: a \` and `b` on the next line | `xwindows`, title | `a b` |

  If an X library is on the machine, a throwaway program in the scratch folder that calls `XrmGetStringDatabase` and `XrmGetResource` confirms the table and 200 more combinations of these patterns. It is not committed.
- [ ] **Step 2: Run them.** Expected: they do not compile.
- [ ] **Step 3: Write `giza-window-defaults.c`** for the name `giza`.
- [ ] **Step 4: Write the failing tests of windows** in `test-window-server.c`, each with a `HOME` of its own: a device takes the size, the colors and the place from the file; `make` with `--size` or with one color keeps that and takes the rest; two windows have different defaults; `PGPLOT_BACKGROUND` counts only without a line in the file; a window that is there keeps its page when the file changes; `~/.Xresources` counts only without `~/.Xdefaults`; an unknown color and a geometry of `80x99999999` leave the defaults; a program with protocol 3 gets `GIZA_OTHER_VERSION`.
- [ ] **Step 5: Add `chosen` to the protocol, and use the file** in `_giza_do_open` and `_giza_do_make`, before the window is created and not when it is there.
  `giza-window make` gets `--width N` and `--height N`, which choose one side and win over `--size`. The usage text names the file.
- [ ] **Step 6: Run all of Giza's tests** with both page styles. Expected: 76 and 1 skipped in C, 30 in Fortran, 9 and 1 skipped for windows.
- [ ] **Step 7: Commit**, `feat: take the defaults of windows from the X defaults file`, with a document for users that has an example.
- [ ] **Step 8: The same for `gwm`**, first with failing tests: `Gwm*background: a` counts; `gwm*xwindows*geometry` counts; `*background: a` and `gwm*background: b` give `b`; `giza*background: a` and `gwm*background: b` give `a`; `gwm*xwindows*background: b` and `giza*background: a` give `b` for `xwindows`. Commit, `feat: accept GWM's names in the X defaults file`.
- [ ] **Step 9: The time limit of a test.** `test-window-server.c:1865` allows 0.05 s of work in a second after the screen has refused a picture. Under SDL's dummy driver an idle `giza-window` needs 0.04 to 0.05 s on Linux. Measure the idle program for the same time before the refusals, in the same test, and allow that and 0.05 s. Commit, `test: compare the work after a refusal with that of an idle program`.
- [ ] **Step 10: The names of numbered files.** `_giza_page_filename` puts `_N` before the extension, which starts at the last `.` of the file's name. A `.` in the name of a directory does not count, and neither does one that starts the file's name. A name without an extension gets `_N` at its end. The first page keeps the name that was given.
  Failing tests first, in `test-png-pgplot.c`, `test-svg-pgplot.c` or their like: `p.png` gives `p_2.png`; `a.b/p` gives `a.b/p_2`; `.p` gives `.p_2`; `m31.v1.png` gives `m31.v1_2.png`; SVG does the same. Change the other tests and every document of Giza that has the old names. Giza's own pages keep `p_0000.png`. Commit, `feat: put the number of a page before the extension of its file`.

---

### Task 2: Starlink takes the new Giza

**Files:**
- Modify: `W/thirdparty/giza/giza`, `W/thirdparty/giza/UPSTREAM.md`, `W/thirdparty/giza/xmake.in`, `W/libraries/gwm/sun130.tex`, `W/applications/kappa/window_test.py`, `W/applications/kappa/kappa.news.in`, `W/applications/kappa/libkapview/gdset.f`, `W/applications/kappa/filedevice_test.py`, `W/docs/build-followups.md`

**Interfaces:**
- Consumes: `giza-window make NAME [--width N] [--height N] ...` of Task 1.
- Produces: `xmake`, whose options win over the file one by one. `P` has the new Giza.

- [ ] **Step 1: Write the failing tests** in `window_test.py`, with a `HOME` that has a `.Xdefaults`:
  `test_defaults_of_a_window`: with `gwm*background: wheat` and `gwm*xwindows*geometry: 600x450`, `gdclear device=xwindows` gives a window of 600 by 450 whose palette entry 0 is Wheat in `gdstate`, and `x2windows` has 780 by 512 and Wheat.
  `test_options_of_xmake`: with the same file, `xmake xwindows -width 900` gives 900 by 450 in wheat, and `xmake xwindows2 -bg black` 780 by 512 in black.
  `test_defaults_and_files`: with the same file, a PDF file of `linplot` is the same as without it.
- [ ] **Step 2: Take the commits of Task 1, and change `xmake.in`**: it passes `--width`, `--height`, colors, title and place only if they were given, and `-geometry` as a whole.
  One commit, `giza, kappa: let ~/.Xdefaults set the size and the colors of windows`, with SUN/130's paragraph on the file (it counts again, for `background`, `foreground`, `geometry`, `iconic` and `title`, needs no `xrdb`, and other files that `xrdb` loaded are not seen), the news of KAPPA, and `UPSTREAM.md`.
  The news also says that further pages of a PNG or SVG plot are in `plot_2.png` and so on, where PGPLOT had `plot.png_2`, and that scripts with the old names have to be changed. `rg` finds what else in the repository has the old names, tests included.
- [ ] **Step 3: `gdset null`** prints "All output will go to file pgplot by default" (`libkapview/gdset.f:121-150`). It has to say that nothing is drawn and no file is written. Failing test first in `filedevice_test.py`, then the change. One commit.
- [ ] **Step 4: PISA and `make -j`.** Add the failure of PISA's build with `make -j` to `docs/build-followups.md`, as it is described in `$S/later.md`, after seeing it happen or not in a copy outside the repository. One commit.
- [ ] **Step 5: Run** `filedevice_test.py`, `window_test.py`, AGI's, KAPLIBS's and ONE's `make check`, and PAMELA's `plot_test.py`. Expected: 60 and more, 31, 2, 3, 2 and 66, all pass.

---

### Task 3: The figures of SUN/95

**Files:**
- Create: `W/applications/kappa/sun95_figures.sh`, and in `$S/sun95/` the new images and a page with old and new side by side
- The images are not committed in this task. Task 4 commits them with the text.

**Interfaces:**
- Produces: `sun95_figures.sh DIRECTORY`, which writes `sun95_gd1.pdf` … `sun95_gd9.pdf` and `sun95_ardwork.pdf` there. It needs `KAPPA_DIR` and `pdflatex`. The exact `xmake` command for the example, for Task 4.

**Rules:**
- The commands are those of the text in "The Graphics Database in Action" (figures 1 to 8), "An Example" (9) and "Doing it the ARD Way" (10), with the same data, parameters and styles. `CURSOR` and `PICDEF MODE=CURSOR` need a mouse: `LISTSHOW` and `PICDEF MODE=XY` take their place, at the positions that the text prints.
- Figures 1 to 8 show a window of 850 by 500 pixels made with `xmake xwindows -height 500 -width 850 -fg black -bg grey`: black axes, a black and a white curve, all visible on the grey page. They are vector PDF from an accumulating device, with the page's shape set by `PGPLOT_PS_WIDTH` and `PGPLOT_PS_HEIGHT`, and the grey page put behind it. There is no window frame.
- The plot in a figure is the one that the window has: compare each with the picture of a hidden window that got the text's commands.
- Figure 9 comes from the PostScript file of the text's commands, with `PGPLOT_PS_FONT` set to `Times`, turned into PDF without loss. Only the drawn part of the page is kept.
- All text is real text in embedded fonts. Images are the data's pixels, neither smoothed nor resampled.
- The script has a prologue in the style of the other scripts of KAPPA, and says in it which figure belongs to which section.

- [ ] **Step 1: Write the script**, and run each set of commands in its own temporary directories.
- [ ] **Step 2: Check** with `pdffonts` that every figure has embedded fonts, with `pdfimages -list` that images have the size of the data, and with rendered pages at 60 and at 300 dots per inch that they are readable at the size that they have in the manual.
- [ ] **Step 3: Write `$S/sun95/figures.html`** with old and new, one pair per figure, and a line on every difference that is not only the font or the frame.
- [ ] **Step 4: Commit the script** alone, `kappa: add the script that draws the figures of SUN/95`, with `EXTRA_DIST` if other files like it have that.

---

### Task 4: The text of SUN/95

**Files:**
- Modify: `W/applications/kappa/sun95.tex`, `W/applications/kappa/sun95_gd1.pdf` … `sun95_gd9.pdf`, `W/applications/kappa/sun95_ardwork.pdf`
- In a commit of its own before these: `W/applications/kappa/libkapview/{colcomp,clinplot,display,gdclear}.f`, only the sentences that SUN/95 repeats

**Style:** Read 1,500 lines of sections 2 to 8 first, by Currie and Berry, and write like them.
British spelling (`colour`, `grey`, `centre`), `co-ordinate`, lines wrapped at about 75 characters, two spaces after a full stop, `\texttt`, `\htmlref`, `\xlabel` with `\label`, `terminalv` for commands, and the macros at the head of the document.
No sentence that is still true is changed. No heading, label or `\xlabel` goes, as other documents link to them.

- [ ] **Step 1: Build the manual before any change** in `$S/sun95/`, with a file there that defines `\htmlref`, `\htmladdnormallink` and `\htmladdimg`, which TeX Live 2025 does not have. Keep that PDF, and write a script that builds the manual again and lists the pages that differ.
- [ ] **Step 2: Our earlier additions.** They are the difference of `applications/kappa/sun95.tex` between `master` and the end of stage 4. Give them the manual's style, with the same content. The prologues that repeat the same sentences get the same words in a commit before it. Commit, `KAPPA: Give the notes on the new graphics devices the style of SUN/95.`
- [ ] **Step 3: "Selecting a Graphics Device" and "X-windows"** (lines 2253 to 2396). `GWM` no longer manages the windows: a program called `giza-window` does, and needs no X server on macOS, and works under Wayland and X11 on Linux. Windows still persist between applications and are shared by them.
  From another machine: `giza-window ssh` in place of `ssh`, or `DISPLAY` and `xdisplay` if there is an X server.
  `xmake` stays, with its example. The paragraph on the X-defaults file stays with `background`, `foreground` and `geometry` in place of `colours`, says that the names of windows may be left out, and that no `xrdb` is needed. The rule on `x2windows` and `xwindows2` stays.
  What happens when a window is resized or closed is in the release notes, and comes here in two or three sentences: a plot is enlarged with its window, GDCLEAR gives the next plot the new size, and a closed window comes back.
  Commit, `KAPPA: Describe the new windows in SUN/95.`
- [ ] **Step 4: "The Graphics Database in Action"** (3824 to 4423) and the ARD example (6640 to 6650). The `xmake` command is that of Task 3, and the paragraph on sparing colours goes, as it is no longer true. The ten new images, at a width that fits the page. Sentences that describe the appearance of a figure are checked against it. Commit, `KAPPA: Draw the figures of SUN/95 again.`
- [ ] **Step 5: "Working With PostScript Files"** (4607 to 5225). Its first paragraph recommends a screen-shot as the simplest way, and says that the figures of the chapter are screen-shots: both are no longer true, and an accumulating device is the simplest way.
  Everything that the section says about PostScript holds for PDF, but for PSMERGE: say so once, near the start.
  The prototype's page has the shape 1.346, and its window 500 by 673 pixels. `epsf_p` in the output of GDSTATE is `aps_p`, and the bounds are 1.346.
  All devices have proper fonts, so the paragraph on `PGPLOT_PS_FONT` (4866 to 4877) says that it chooses the font of a print file, which is otherwise like Helvetica. The Times example stays.
  Commit, `KAPPA: Update the advice on PostScript files in SUN/95.`
- [ ] **Step 6: The colour table** (6049 to 6300) and the tutorial (440 to 520): check each sentence on 8-bit displays, 256 pens and workstations against what the programs do, and change only what is wrong. If something changes, commit, `KAPPA: Correct the notes on colour tables in SUN/95.`
- [ ] **Step 7: The release notes** get `~/.Xdefaults` where they say that X resources have no effect, and the names of further pages, `plot_2.png` in place of `plot.png_2`, in the commit of Step 3.
- [ ] **Step 8: Run every command of each changed passage** in its order, with hidden windows, and compare the output with the text. The digits of an unchanged example stay, unless a reader would be misled.
- [ ] **Step 9: Build the manual again.** Expected: no new error or undefined reference, and only the pages of the changed passages differ.

---

### Task 5: The whole branch

- [ ] **Step 1: The order of the commits.** Those of SUN/95 are the last ones, in one row. `git log --format=%s -- applications/kappa/sun95.tex` and `git show --stat` of each show that nothing else is in them.
- [ ] **Step 2: Without them.** In a worktree outside the repository at the commit before the first of them: KAPPA builds, its tests pass, and `rg` finds no document that refers to text that is only in them.
- [ ] **Step 3: Linux.** `$S/linux/final-vm-send.sh` and `final-vm.sh` build everything in the VM and run all tests.
- [ ] **Step 4: SUN/223 and SC/22.** Their advice on `PGPLOT_PS_FONT` works as they say. They are not changed.
- [ ] **Step 5: `$S/sun95/changes.pdf`** for the maintainer: each changed page, old beside new.

---

### Task 6: Minus signs (Giza)

**Why:** PGPLOT's line font draws every `-` as a long minus sign. The fonts that Giza uses have a short hyphen for `-`, so `-1` looks wrong. The maintainer decided on 31 December 2026:

1. Where Giza draws a number that it made itself, a negative one has U+2212 MINUS SIGN. This is exact, not a guess.
2. In the text of a program Giza guesses. The guess is called a heuristic in the code, in the documentation and in the commit message, as it will be discussed with Giza's developer as a point of its own, and may become a pull request of its own. Whether an environment variable turns it off is decided in that discussion: do not add one, but make the rule one function with one caller, so that a switch would be one line.

**Files (in `G`, branch `starlink`, now at `c08573e`):**
- Modify: `src/giza-format-number.c` and its callers in `src/giza-box.c`, `src/giza-axis.c`, `src/giza-box-time.c`; `src/giza-pgplot-text.c`; `README.md`
- Test: `test/C/` (a new test, or additions to `test-text-pgplot.c`, `test-format-number.c`, `test-box-axes.c`, whichever fits best)

- [ ] **Step 1: Failing test for Giza's own numbers.** The numbers of PGBOX, PGAXIS and PGTBOX, with linear, logarithmic, exponential (`x10^-5`) and time labels, have U+2212 where they are negative, and no ASCII hyphen, on PGPLOT's pages and on Giza's own. Numbers that are not negative are unchanged.
- [ ] **Step 2: Implement it** in one place that all these labels go through. `giza_format_number`, and so PGNUMB, still return an ASCII hyphen: it is a string for the program, which may read it, count its bytes, or have room for no more. Check every buffer, as the character has three bytes in place of one. Check everything that measures a label or looks at its first character.
- [ ] **Step 3: Commit**, `feat: draw a minus sign before the negative numbers of axes`.
- [ ] **Step 4: Failing test for the heuristic**, on PGPLOT's pages, with the table below. Test the text that is drawn, and that PGLEN and PGQTXT measure what is drawn.
- [ ] **Step 5: Implement the heuristic** in the reader of PGPLOT's text (`giza-pgplot-text.c`), so that drawing and measuring use it alike. Text on Giza's own pages is not changed. The rule: an ASCII `-` is drawn as U+2212 if
  - a digit follows directly, or a `.` and then a digit; and
  - directly before it is no letter, digit, marker, `.`, `_`, `-`, `)`, `]` or `}`. The start of the string, a blank, `\u`, `\d` and any other ASCII character allow it. Of the other characters only U+00B1, U+00D7, U+00F7 and U+2190 to U+22FF allow it, and the rest count as letters. `\f`, `\b` and other escapes that draw nothing are passed over: the character before them counts.
  - As an exception, `e` or `E` directly before it allows it if a digit, or a digit and a `.`, is directly before the letter.

| Text | Minus | Hyphen |
|---|---|---|
| `-1 %/cm`, `-30:15`, `-.5`, `x = -1`, `(-3,-4)`, `+/-5`, `km s\u-1\d`, `x10\u-5\d`, `\x10\u-5\d`, `1.5E-3`, `2e-07`, `1.E-05` | each | |
| `2026-12-31`, `10-20`, `NGC-1068`, `3C-273`, `HD\fr-1`, `f(x)-1`, `a--5`, `-`, `- 5`, `-x`, `K-band`, `\ga-1` | | each |

- [ ] **Step 6: What the rule must not break.** A program that gives U+2212 itself, as `\(2231)` or as three bytes from C or Fortran, gets it as now. An incomplete or invalid UTF-8 character next to the `-`, and a `-` at the very end of a string, are safe. A font without U+2212 still draws something that looks like a minus sign: try `\fs` and two fonts of `PGPLOT_PS_FONT`, and look at the result.
- [ ] **Step 7: README.md** says in a few sentences, next to what it says about PGPLOT's text: that this is a heuristic, its rule, that a wrong guess gives the long line that PGPLOT draws for every hyphen, and how a program says exactly what it wants (`\(2231)` or U+2212 for a minus sign).
- [ ] **Step 8: Commit**, `feat: guess which hyphens in PGPLOT's text are minus signs`. The message says that it is a heuristic, why, and what a wrong guess does. This commit can be left out alone: nothing in Step 3's commit or later needs it.
- [ ] **Step 9:** if a `Makefile.am` changed, a commit `build: regenerate`, made in the way of the earlier ones.
- [ ] **Step 10:** All of Giza's tests, C, Fortran and windows, with both page styles.

---

### Task 7: Starlink takes the minus signs, and the order of the commits

**Files (in `W`):** `thirdparty/giza/giza` (submodule), `thirdparty/giza/UPSTREAM.md`, `applications/kappa/kappa.news.in`, `applications/kappa/filedevice_test.py`, `libraries/kaplibs/kaplibs_run_test`, `applications/kappa/sun95_figures.sh`, `docs/superpowers/plans/2026-12-31-graphics-sun95.md`

- [ ] **Step 1: The submodule** goes from `c08573e` to `b60bc95` of `G`. `UPSTREAM.md` gets the two lines for its commits from the end of `task-6-report.md`, and in "Differences", at "On PGPLOT's pages", "Text", what is different from PGPLOT: which `-` is a minus sign, that this is a heuristic, and that PGPLOT's own fonts draw every `-` long. Install Giza in `P` with `$S/build-component.sh thirdparty/giza`.
- [ ] **Step 2: A failing test first, then the check with the new Giza,** in `filedevice_test.py`: a KAPPA plot whose axis labels, which AST formats, are negative has U+2212 before them and no hyphen, and so do its exponents if it has any; a title with a date such as `2026-12-31` keeps its hyphens. Show that it fails with the Giza installed before Step 1.
- [ ] **Step 3: `kappa.news.in`** gets one short item, in its style. SUN/95 is not changed: its text is finished and has been handed to the maintainer.
- [ ] **Step 4: Commit** Steps 1 to 3 as `giza, kappa: draw minus signs before negative numbers`.
- [ ] **Step 5: Two corrections** as fixups. `env | sed` stops on macOS at a value that is not UTF-8, so that the variables after it stay set: `env | LC_ALL=C sed`, in `libraries/kaplibs/kaplibs_run_test:59` (fixup of `kaplibs: keep the user's settings of plots out of the tests`) and `applications/kappa/sun95_figures.sh:230` (fixup of `kappa: add the script that draws the figures of SUN/95`). Show both with a variable such as `ZZ=gr\374n` before `KAPPA_DIR` and `PGPLOT_BACKGROUND`.
- [ ] **Step 6: The plan** gets the text of `task-6-brief.md` and of this file after its last task, as a fixup of the commit that adds the plan.
- [ ] **Step 7: The figures of SUN/95** drawn again with `sun95_figures.sh` into a scratch directory look the same as the committed ones (compare drawn pages). They have no negative numbers. If one differs, stop and report.
- [ ] **Step 8: All suites:** `filedevice_test.py`, `window_test.py`, PAMELA's `plot_test.py`, `make check` in `libraries/agi`, `libraries/kaplibs` and `libraries/one`.
- [ ] **Step 9: The order of the commits.** A backup branch `graphics-giza-stage5-unsquashed` at the present head. Then a rebase of the commits of this plan, on top of the pushed ones, that squashes all `fixup!` and `amend!` commits and puts the five `KAPPA:` commits last, in their present order. The commit on prologues, `kappa: give the notes on windows and colours the style of the prologues`, and the commits of this task come before them. Check afterwards:
  - The tree is the same as that of the backup branch.
  - `git show --stat` of each of the last five commits has only `applications/kappa/sun95.tex` and `applications/kappa/sun95_*.pdf`, and no earlier commit has them.
  - Each commit has the one trailer, and no subject starts with `fixup!` or `amend!`.
  - The submodule of the head is `b60bc95`.
  - The last pushed commit is still an ancestor.
