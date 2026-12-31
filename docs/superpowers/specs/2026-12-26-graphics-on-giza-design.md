# Starlink graphics on Giza: live windows and print files without X11

## Intent

Starlink's graphics date from the 1980s and have accumulated several drawing APIs: native PGPLOT, PGPLOT over GKS, SGS, IDI, GNS, NCAR and SNX.
All live display goes through X11.
There is no PDF or SVG output, and on macOS every plot needs XQuartz.

The end state is one drawing API for every Starlink application:

- applications call PGPLOT, and AGI keeps track of the pictures;
- [Giza](https://github.com/danieljprice/giza) implements PGPLOT, drawing with Cairo;
- windows are native on macOS and Linux, and no Starlink program links libX11 itself;
- the same script that draws in a window can be rerun to produce a publication-quality PDF, SVG or EPS file;
- all text uses modern outline fonts, in windows as well as in files, and the Hershey stroked fonts are no longer needed.

The property that must survive is Starlink's task-based plotting.
Separate commands build up one plot: `display` draws an image, `contour` adds contours, `listshow` adds markers.
Each is a separate program that starts, draws and exits.

GAIA is out of scope; `docs/gaia-modernization.md` covers it.

## The whole program

This is four projects.
**This document is the design for project 1**, which is done first.
Project 3 follows it, and project 2 comes much later: having every application on PGPLOT is worth more, and people can test the branch in the meantime.
The numbers are names, as other documents use them.

1. **Giza, the saved drawing, the window program and the device names**, proven on KAPPA and the other programs that already use native PGPLOT.
2. **The StarTcl widget** (`tkGwm`) on native Tk, for CCDPACK, POLPACK's Polka, and KAPPA's `lutedit` and `stardemo`.
3. **Moving the remaining applications off GKS and SGS**, then retiring GKS, SGS, PGP, SNX, NCAR, IDI, GNS and Graphpar.
4. **A successor to `psmerge`** that stacks, scales and rotates PDF and SVG plots as vectors.

Project 1 must leave the later ones possible, but does not have to do any of their work.

Project 3 goes in this order, decided by how the programs are used:

1. ESP and PHOTOM, which are often used together with KAPPA.
2. The programs that mostly need relinking: Figaro, ECHOMOP, CURSA, PERIOD and PONGO, with DAOPHOT's plotting tools.
3. DIPSO, which is a standalone interactive program and is rarely scripted with others.
4. TSP, which is not widely used.

**Drawing code that has to be rewritten goes straight to KAPLIBS and AST**, and not to plain PGPLOT calls, so that it is rewritten once.
`KPG1_PLOT` opens the device, stores the picture in AGI and can align it with an existing plot, and `KPG1_GTWCS` and `KPG1_ASGET` take the coordinates from an NDF, whichever of its WCS and AXIS components it has.
After `KPG1_PLOT` the PGPLOT window is in millimeters, so code that draws in pixels or data values has to draw through the AST Plot.

- This applies to ESP, PHOTOM, DAOPHOT's plotting tools, DIPSO and TSP in project 3, and to PAMELA in project 1.
- Figaro is relinked with Giza, which retiring GKS and PGP needs, and is not converted to AST in this work.
  That is later work, as its support status is close to that of SPECX.
- SPECX is not converted at all.
- PISA, POLMAP, ECHOMOP and CURSA also draw their own axes with PGPLOT.
  They can be converted later, one at a time, as nothing here makes their code change.
- PERIOD, PONGO and OBSERVE do not read NDFs, so they would gain little.

### One branch until the changeover is complete

All of this is done on a long-lived branch, `graphics-giza`, which is merged when projects 1 to 3 are finished.
Nobody else is working on the graphics code, so rebasing the branch should be simple.
No code is written to let the old and new graphics work together, and on the branch, until each part has been moved:

- GKS programs do not share windows or AGI pictures with KAPPA;
- Polka, `lutedit` and `stardemo`, and CCDPACK's `pairndf`, `idicurs`, `ccdalign` and the geometry window of `xreduce` do not work, because nothing can draw inside the StarTcl widget until project 2;
- DIPSO and ECHOMOP have to build, but need not plot correctly.
  They load native and GKS PGPLOT together, which has worked only because both ended up in the same X11 window.

**`stardemo` is the closing demonstration.**
It embeds KAPPA's plots in a Tcl/Tk interface, so it uses the recording, the window code, AGI and the widget together.
It has to work, on native Tk and without XQuartz, at the end of project 2 and again before the branch is merged.

## Current state (as found)

### Drawing libraries

- The PGPLOT API has three implementations with the same symbol names: native `libpgplot`, `libpgplot_star` (adds the GWM driver) and `libpgp` (PGPLOT over GKS).
- The AGI database code is built twice: `libagi` draws through `libpgp`, SGS and IDI; `libagp` draws through native PGPLOT.
- These programs already use native PGPLOT only: `kappa_mon`, `kapview_mon`, `ndfpack_mon`, `observe`, `pisa_mon`, `pisa_mon4`, `polpack_mon`, `specx`, `surf_mon`, `ccdpack_reg`, `ccdpack_res`, `pamela_mon` and `polmap`.
  `ccdwish` does too, but it draws in the StarTcl widget and so belongs to project 2.
- `dipso`, `ech_ftrdb`, `ech_scrn2d` and `echmono` load both native PGPLOT and the GKS version in one process.
- The rest (DAOPHOT, ESP, Figaro, PHOTOM, PONGO, TSP, CURSA, PERIOD) use GKS in some way.
  About 25,000 lines are in files that call GKS, SGS, NCAR or SNX directly, mostly in DIPSO, TSP, ESP and PHOTOM.
  Most of Figaro, ECHOMOP, CURSA, PERIOD and PONGO only needs relinking.

### X11

| Where | X11 code | What it is for |
|---|---|---|
| `libraries/gwm` | 46 files, 7,300 lines | Named windows that outlive the program that draws in them |
| `libraries/idi` | 7 files, 6,900 lines | Image display; no application calls it now |
| `libraries/gks` | 11 files, 4,500 lines | GKS window driver |
| PGPLOT drivers | `gwmdriv.c`, `xwdriv.c`, `pgxwin_server.c` | `/GWM`, `/XWINDOW`, `/XSERVE` |
| `applications/startcl` | 3 files, 3,600 lines | The `tkGwm` widget, its canvas item, and printing |
| `applications/ccdpack` | 2 files | Include X11 headers but make no X11 calls |
| `applications/starx` | link script | Supplies `-lX11` to everything else |

KAPLIBS contains no X11 code.
KAPPA's only GUI code is `kps1_tkast.c` (used by `wcsshow`), which uses Tk and makes no X11 calls.
**No application draws or handles windows with X11 itself, except through the StarTcl widget.**
Applications load libX11 only because `pgplot_link`, `gwm_link` and `starX_link` tell them to.

### GNS and Graphpar

- `libagp` does not use GNS.
  Its device names come from one table, `libraries/agi/agp/pgnames.txt`, which is compiled in.
  KAPPA's `GDNAMES` prints that table by calling `AGP_GDLST`.
  The "GNS names" in it (`xwindows`, `ps_l`, `epsfcol_p`) are only labels that AGP translates.
- GNS is called by GKS, SGS, PGP, IDI, `libagi`, Graphpar and KAPLIBS's `kgs` directory, and by six application files: `soft.f`, `gr_fotor.f` and `gr_list.f` in Figaro, and `pho1_prcur.f` and `setsgs.f` in PHOTOM, and `inquire.f` in PONGO.
- Graphpar has three parts.
  `SGS_ASSOC` is used by TSP (seven files) and PHOTOM's `PHOTOPT`.
  `GKS_GSTAT` is used through `libkgs`.
  No live code calls the `PGP_ASSOC` family.

## Goals of project 1

- The programs listed above as native PGPLOT users draw through Giza.
- Commands run one after another build up one window, on macOS without XQuartz and on Linux under both X11 and Wayland.
- `/xwindows` (and `x2windows` to `x4windows`), `/xserve` and every PostScript device name keep working, so existing scripts run unchanged.
- New devices write PDF and SVG, including versions that accumulate over several commands.
- Labels are drawn with modern fonts on every device, with nothing for the user to set.
  SUN/95 now tells users to set `PGPLOT_PS_FONT` to avoid PGPLOT's "lower-quality fonts", and that works only for PostScript.
- A color given by name or as a code such as `@ffbb12` is drawn exactly, on every device.
  KAPPA now replaces it with the nearest of 16 palette pens, unless `palentry` has set a pen to that color first.
- Lines and text in print files are vectors, and images keep all their pixels up to the resolution of the file.
- Drawing and window features that are useful to others are written as contributions to Giza, not kept in Starlink.

## Non-goals of project 1

- GAIA, the StarTcl widget, `psmerge`'s successor, and any GKS or SGS application.
- Text with exactly the same size and shape as PGPLOT's Hershey fonts.
  Better-looking text is one of the gains, and small changes in layout are accepted for it.
- Native Windows.
  Starlink runs there through WSL, which provides Linux windows.
  The window program should avoid anything that rules Windows out.
- Semi-transparent colors, and images with a full RGB value for each pixel.
  Giza has the first already and Cairo can do both, but PGPLOT's calls have no way to ask for them.
  Nothing in the saved drawing should rule them out.
  In PostScript, Cairo turns the parts of a plot that overlap a semi-transparent shape into a bitmap; PDF and SVG keep them as vectors.
- Changing color tables live in a window that has already been drawn.
  The saved drawing keeps the information that would need.

## Anti-goals

- **A plot that can only be captured from the screen.**
  Print files are never made from window-resolution pixels.
- **Breaking `ps_l` scripts.**
  A script that ends with files for `psmerge` must give the same layout as before.
- **A long-lived private fork of Giza.**
  Anything still carried locally must be listed, with its upstream status.
- **Waiting for upstream.**
  The branch must build and be usable while changes are under review there.

## Approaches

### Overall

1. **A shared saved drawing on Giza (chosen).**
   Each command adds its drawing steps to a saved drawing, and windows and files are produced from it.
   It gives live windows, vector files and accumulation from one mechanism, in a maintained library.
   The cost is new code: recording, replay and a window program.
2. **Keep Pearson's PGPLOT and replace its window server.**
   It would be the smallest change to applications.
   However, PGPLOT is not maintained, its license is awkward for redistribution, `pgxwin_server` would need rewriting because its protocol is X11, and PDF and SVG drivers would have to be written too.
3. **Run the old libraries on the GKS from the GR framework.**
   It is maintained, but it lacks 22 of the 83 GKS routines Starlink uses, its window closes when the program exits, and Starlink would still have several APIs.

### Where to record

1. **Inside Giza, where it puts ink on the page (chosen).**
   Giza draws in 34 places in 9 source files, not counting the rubber-band cursor.
   About five kinds of step cover them all.
   It works for the Fortran, C and native Giza interfaces, and a replay cannot come out different because of forgotten PGPLOT state.
   It is only sensible because the change is being offered to Giza.
2. **At the PGPLOT calls, in a Starlink copy of Giza's PGPLOT layer.**
   It needs no change to Giza's core, but over a hundred calls would have to be recorded, including every one that sets state.
   C programs would need the same again.
3. **Cairo calls, with Cairo's own script format.**
   The prototype did this.
   Color numbers are lost by that point, and Cairo's reader reverses the colors of compressed images.

### Where a window's drawing is kept

1. **In the window program's memory (chosen).**
   There are no files to place, lock or clean up, and a window lasts as long as it does now.
2. **In a file for each window.**
   The drawing would survive logging out, but the files need a home, and AGI's default directory is the user's home directory.
3. **Nowhere: keep only the painted picture**, as `pgxwin_server` and GWM do.
   It is the simplest, but an enlarged window would be blurred or stay at its old size, and a closed window could not be restored.
   PDF and SVG files need the drawing steps anyway, so leaving them out of windows saves little.

### The window program

1. **SDL3 (chosen).**
   One source file works on macOS, X11, Wayland and Windows, and SDL loads the X11 or Wayland libraries at run time, so nothing links them.
   Giza paints the picture in memory and SDL only shows it.
   SDL3 has the permissive zlib license.
2. **Separate native programs** in Cocoa, Xlib, Wayland and so on.
   There are no new dependencies, but there are several programs to maintain.
3. **A Tk widget in a small script.**
   It would share code with StarTcl.
   Tk has no native Wayland support, though, and it is not known whether it can show full-resolution pictures on Retina displays.
4. **The existing `goosh-gh/giza-server`.**
   It has windows that outlive the program on macOS and Linux.
   It is sent a finished image of the whole plot, so a later program cannot add to it, and it has no license at present.
   Working with its author is the preferred outcome if upstream wants that (see Working with Giza).

## What the prototype showed

A throwaway prototype ran the installed KAPPA programs, unmodified, on macOS with no X display.
It recorded Cairo calls (option 3 above), so it proves the approach but not the chosen recording point.

- `display`, `contour`, `listshow` and `cursor` worked as separate commands on one native window, and `cursor` returned correct sky positions, including inside an AGI panel.
- The same script wrote PDF, SVG and EPS files.
  A PDF merged from separate files was pixel-identical to one that accumulated, and rerunning a script that starts with `gdclear` did not stack plots.
- A 3000 by 3000 image kept all its pixels in the PDF, but `display` averaged it to 500 by 500 for the window.
  Rerunning the script for print therefore still matters.
- For a plot of six panels built by 18 commands, painting only the new steps took 19 ms or less, however full the window was.
  Repainting everything took 180 ms by the end, and about 250 ms after a resize.
- An SDL3 window program of 54 lines, with no platform code, gave the same picture to the pixel as a Cocoa one.
- Color 0 shapes could be turned into real holes in PDF and SVG while keeping them vector.

The prototype passed steps to the window through a file, so sending them directly is not yet tried.
Also not tried: Linux, Wayland, rubber-band cursors, plots of several pages, and any program other than KAPPA.

## How it works

```
a command:  application > AGI/AGP > PGPLOT calls > Giza
                                                     |
   window device: new steps sent to  <---------------+--------------->  file device: drawing written to
   the window program, which keeps                                      a PDF, SVG, EPS or PNG file
   the drawing in memory
```

### Saved drawing

A saved drawing is a list of steps in the order they were drawn.
There is **one per window or file, not one per AGI picture**, because pictures can overlap and nest.
AGI's database continues to record where each picture is, and is otherwise unchanged.

- The kinds of step are: draw a line, fill a shape, draw text, draw an image, and clear the page.
- Each step has its position, line style and clipping, and its color as **both the color number and the RGB value at the time**.
  Images drawn from color numbers keep the numbers and the color table.
- Text is kept as text and the name of a font, not as outlines, and the font itself is never stored.
- The format has a version number, and a reader rejects a version it does not know with a clear message.
- Steps that are completely hidden by a later solid rectangle in color 0 are dropped, so redisplaying in one panel all day does not make the drawing grow.
  The accumulating EPS devices already do this for whole pictures.

**A window's drawing is held in memory by the window program and is never written to disk.**
Nothing is added to the home directory or to `AGI_USER`.

For a PDF or SVG file, the drawing is inside the file: a file attachment in PDF and a metadata element in SVG.
This is what lets the next command add to an accumulating file, and lets project 4 merge files as vectors.
Accumulating EPS files carry it in comments.
Plain PostScript and EPS files do not carry it, because `psmerge` does not need it and it makes them larger.
Adding to a file takes a lock, and the file is replaced in a single operation, so two commands at once cannot corrupt it or lose each other's steps.

### Drawing

While a command runs, Giza answers questions such as text sizes immediately, as it does now, and records each step.

- **Window:** the new steps are sent to the window program after each PGPLOT call, or after `PGEBUF` if the command uses `PGBBUF`, as with PGPLOT's own window devices.
  So the plot is complete whenever a command waits for its user.
- **File:** the file is written when the device is closed, and always from the saved drawing.
  It is written under a temporary name and then renamed.
  A file is therefore complete after every command, and there is no "finish" step and no new `GD*` command.

`/APPEND`, which AGP already adds when it opens a device, means "continue the saved drawing" for windows and accumulating files.
Other file devices ignore it and overwrite, as `ps_l` does now.

### Erasing

PGPLOT has no transparent background.
AST clears the space behind each label by filling a box in color 0, and AGP clears a picture in the same way.
AST and the Grf modules do not have to change.
AGP skips the fill for hardcopy devices unless they are accumulating EPS ones (`agp_nview.f`), so the new accumulating devices must be added to that test.

| Output | A solid shape in color 0 |
|---|---|
| Window, `png` | Painted in the background color |
| `tpng` | Pixels become transparent, as now |
| PDF, SVG | Everything drawn earlier is clipped to leave a hole |
| PostScript and EPS | Painted white, as now |

PDF and SVG files have no page background.
The clipping for PDF and SVG is worked out from the complete drawing when the file is written.
It must not turn any part of the page into a bitmap.

### Window program

One program owns the windows and keeps them open between commands.
**This is the approach of `pgxwin_server` and GWM.**
Both keep a window open from a background process, with a copy of its picture in a pixmap, so that it stays visible without being redrawn.
What does not carry over is how the picture gets there: each command draws into that pixmap itself, which works only because the X server lets one program draw into another's.
macOS and Wayland do not allow that, so here commands send their drawing steps and the window program paints them.

It keeps the painted picture as well as the steps.
Uncovering or moving a window shows the picture again and redraws nothing.
The steps are used only when the picture has to be made at a new size, or a closed window is opened again.

There is one window program for each user, machine and display, so that two remote logins do not draw on each other's screens.
Commands find it through a private socket in the system's directory for temporary per-user files, not in the home directory.
The way a window is found by name must allow another program to own it, because in project 2 KAPPA has to draw in a window that belongs to the StarTcl widget.
The first command that needs it starts it, and it is found beside Giza or through an environment variable.
It is a separate program, so no application links SDL.

It has to provide everything that GWM and `pgxwin_server` are used for now:

- several named windows, whose size, title, foreground and background can be set;
- painting only the new steps, into a picture kept in memory, so that nothing incomplete is ever shown;
- a full repaint from the drawing after a resize, at the display's real resolution;
- cursor position, mouse buttons and keys, with the crosshair, line, box and range cursors of `PGBAND`;
- bringing a window to the front when it is waiting for the cursor.

GWM's color-table allocation and overlay planes are for 8-bit displays and are not carried over.

**The page of a window has a fixed size**, set when its drawing is created or by `xmake`.
Resizing the window scales the page to fit, keeping its shape, with a margin if the shapes differ.
`PGQVSZ` therefore reports the same size before and after.
This matters because AGI deletes all the pictures of a device whose size has changed by more than 0.1% (`agi1_fetcu.f`).
The size is also the same on Retina and ordinary displays.

A window can say how many pixels of the screen its page covers at the moment.
KAPPA's `display` and `clinplot` and CCDPACK's `drawndf` average their data for that number, through AGI's `AGP_NPIX`.
So a user who makes a window larger and runs `display` again sees more detail of a large image, and the place of the plot stays the same.
The window itself never averages an image, and it never smooths one, so that data do not appear to have a higher resolution than they have.

The user closing a window does not delete its drawing, which the window program keeps for as long as it runs.
The next command that draws there opens the window again with its earlier contents, which matches the AGI database, since that still lists the pictures.
`gdclear` clears both, and gives the next plot a page of the size and shape that the window has then.
`gdclear current` changes neither the page nor the database.
Drawings are lost when the user logs out or the window program stops, as they are now with X11.
If a window is closed while a command is waiting for the cursor, the command gets PGPLOT's cursor failure return and does not hang.

If there is no display, or the window program cannot start, the command reports that it cannot open a window and suggests a file device.
The step is not lost silently.

`xmake` and `xdestroy` remain as small commands that talk to the window program, because scripts and documents use them.
Options that only made sense on 8-bit displays are accepted and ignored.
`gwmXrefresh`, and the workaround for it in SMURF's `starutil.py`, are no longer needed.

**Programs on another machine draw in the windows of the user's own screen** if the user logs in with `giza-window ssh` in the place of `ssh`.
It runs the user's own `ssh`, and has it pass the socket of the window program to the other machine.
Only the drawing steps go over the network, so a window is resized without delay, and neither machine needs X11.
`ssh -Y` works too, and shows the windows of the other machine's `giza-window` through X11.

### Exact colors

PGPLOT's calls choose a color by pen number, and AST and KAPPA are written around that, so pen numbers stay.
A pen can be set to any color, and each step of the saved drawing keeps the RGB value it was drawn with, so setting a pen again never changes what is already drawn.

- `KPG1_PLCIP`, the one KAPLIBS routine that finds the nearest pen, uses a palette pen if one has exactly the requested color.
  Otherwise it sets a spare pen to that color and returns it.
- Spare pens are outside KAPPA's 16 palette pens and the pens used for images.
  Giza has 272 pens against 256 in PGPLOT's PostScript driver, and the number is a constant that can be raised.
- If no spare pen is left, the nearest color is used, as now.
- Plots that already ask for a color outside the palette change, because they now get that color.
- `#ffbb12` in a style on the command line is ignored without a message, although SUN/95 gives that form as an example; only `@ffbb12` works.
  Either it is made to work or SUN/95 is corrected.

### Print files

- PostScript, EPS, PDF and SVG devices report 1000 units to the inch, which is what PGPLOT's PostScript driver reports now, so programs choose the same averaging as before.
  `png` and `tpng` keep their present size and resolution.
- Color 0 is white and color 1 is black.
- Landscape PostScript and EPS are drawn rotated on a portrait page, with the same size and bounding box rules as PGPLOT, so that `psmerge` offsets in existing scripts still work.
- Landscape PDF and SVG are landscape pages and are not rotated.
- The page of a PDF or SVG file is PGPLOT's plotting area, 10.5 by 7.8 inches by default, with no paper margin, because these files are mostly placed in papers and slides.
- `PGPLOT_PS_FONT` continues to choose the font, and applies to PDF and SVG too.
  SUN/95, SUN/223 and SC/22 tell users to set it.
- Text in PDF files is real text in embedded fonts, so it can be searched and copied.
  In SVG files Cairo writes text as shapes, which look the same anywhere but cannot be edited as text.
- A program that starts a new page adds a page to PostScript and PDF files, and starts a numbered file for SVG and PNG.
  In a window or an accumulating file it clears the page.

### Fonts

- PGPLOT's font numbers, and therefore AST's `Font` attribute, keep their meaning: 1 is a sans-serif font, 2 is roman, 3 is italic and 4 is script.
  Giza uses Arial, Times, Times italic and the system's cursive font.
- PGPLOT's text escapes for Greek letters, superscripts and subscripts work, as do Hershey symbol numbers, which Giza translates to Unicode characters.
  Two symbols in OBSERVE's key, 850 and 901, have no translation in Giza yet and come out as a missing-character mark, so they are added to its table.
- Fonts come from the machine, and a missing one is replaced by the nearest available, so the same script can look slightly different on another machine.
- The font file `grfont.dat` is no longer installed once Pearson's PGPLOT and `libpgp` are retired.

### Device names

`pgnames.txt` remains the only list of devices, and `GDNAMES` continues to print it.

| Names | Behavior |
|---|---|
| `xwindows`, `x2windows` to `x4windows`, `xserve` | Windows with those names in the window program |
| `ps_*`, `pscol_*`, `epsf_*`, `epsfcol_*` | As now; each command overwrites the file |
| `aps_*`, `apscol_*` | As now; accumulate over several commands |
| `pdf_l`, `pdf_p`, `svg_l`, `svg_p` | New; each command overwrites the file, like `ps_l` |
| `apdf_l`, `apdf_p`, `asvg_l`, `asvg_p` | New; accumulate, like `aps_l` |
| `png`, `tpng` | As now |
| `/GWM`, `/XSERVE` (given directly to PGPLOT, as PAMELA does) | Windows that stay open; the default window for `/GWM` is still `xwindows` |
| `/XWINDOW` (given directly to PGPLOT, as SPECX does) | A window that closes with the program, as in PGPLOT |
| `gif_*`, `hpgl_*`, `hpgl2`, `wd_*`, `xterm`, `tek_*` | Removed; the error message suggests `png` or a PDF device |

Each new name has its own AGI workstation name, so that pictures from different devices are not mixed.
The default file names are `pgplot.pdf` and `pgplot.svg`, beside the present `pgplot.ps`.

#### Programs that open PGPLOT devices themselves

These do not use AGI, so their plots do not combine with KAPPA's, and that does not change.
Opening a device without `/APPEND` clears it, as in PGPLOT.

- **SPECX** is a long-running interactive program that was adopted by Starlink and is not closely integrated.
  It keeps its device open, starts pages itself, and decides when files are written.
  It needs an ordinary PGPLOT window that stays responsive while the program waits for typed commands, and its list of devices (`graphcap.txt`) needs PDF and SVG entries.
- **POLMAP** is a standalone interactive program, and **OBSERVE** is an ADAM task that makes one plot.

#### PAMELA moves to KAPLIBS and AST

PAMELA is scripted like KAPPA, but its tasks open PGPLOT directly, so they ignore AGI pictures and always take the whole window.
Project 1 changes them to draw with the KAPLIBS routines that use AGI and AST, so that a PAMELA plot can go in a panel beside KAPPA's, and KAPPA's picture and cursor commands work on it.

- Ten of its 18 tasks plot: `extopt`, `noise`, `optext`, `picstat`, `polfit`, `pplot`, `profit`, `regpic`, `splfit` and `track`.
  They open a device in 13 places.
- They open and close their device with KAPLIBS, as KAPPA does, so that they also get the user's palette, and draw their axes with AST, so that KAPPA's plot styles apply.
- **`PGENV` cannot stay**, and is called 13 times in these tasks.
  It clears the whole window and draws its axes over all of it, whatever the current AGI picture is.
  `KPG1_PLOT` or `KPG1_GRAPH` replaces it.
  Which one, for each task, is settled in the plan for that stage.
- `noise` has logarithmic axes: it takes the logarithms itself and lets `PGENV` label them.
  It will plot the values themselves and set AST's `LogPlot` attribute for both axes, as `linplot` does, with its present limits, 0.1 to 100,000 and 1 to 1000.
  `KPG1_GRAPH` honors `LogPlot` in a style too, but chooses its default limits without regard to it, and AST ignores `LogPlot` without a message when an axis includes zero.
- `track` also sets viewports as fractions of the window, and these have to become fractions of the picture.
- Each plot is saved in AGI as a `FRAME` picture and a `DATA` picture with its axis limits.
- A task clears the current picture before it plots, where it now clears the window.
- `DEVICE` takes its value from `GLOBAL.GRAPHICS_DEVICE`, as in KAPPA, so `gdset` applies to PAMELA too.
  This replaces the two separate settings PAMELA has now, `GLOBAL.PAM_DEVICE` and `GLOBAL.DEVICE`.
  Scripts that give `device=/xserve` still work.
- `plotfit.f` and `pgstart.f`, which ask for a device at the terminal, appear to have no live callers and are removed if that is confirmed.

This works with the present graphics as well as with Giza, so it can be done and tested by itself.
The plots will not look the same as now, because AST draws the axes, so they are compared for their values and not for their appearance.
Whether `extopt` and `track`, which open the device more than once, should open it only once is left to the builder.

#### Starting an accumulating file again

An accumulating file starts again when it is renamed or deleted, when a new file name is given, or after `gdclear`.
Rerunning a script that does not clear first adds to the old plot, which is also true of `aps_l` now; the documentation should say so.

## Libraries and building

- Giza is a submodule in `thirdparty/giza`, from a fork in the Starlink organization, in the same way as GSL and CFITSIO.
  That fork does not exist yet, and the maintainer has to create it.
- Giza's `libpgplot` and `libcpgplot` replace Pearson's.
  `pgplot_link` and `pgplot_link_adam` return Giza's libraries, and accept `-star` without needing it.
  Applications and `libagp` therefore change by relinking, apart from PAMELA.
- `starX_link` and `gwm_link` no longer appear in the link line of any program moved by project 1.
- Giza is always built from its submodule.
- SDL3 follows the pattern of `thirdparty/mesa3d/mesa`: the system's copy is used if a suitable one is found, and otherwise the bundled one is built.
  A configure option forces the bundled copy, for binary releases that must run on a machine without Homebrew.
  Cairo is that of the system for now.
  See "Bundled Cairo and SDL3" below.
- Giza needs a configure option to build without X11, which it does not have now.
  Some packaged versions of Cairo load libX11 themselves; that needs no X server and is acceptable.
- `PGSETC`, which Giza lacks, is called twice by Figaro and is a small addition.
  `PGETXT` does nothing in Giza and is used once by Figaro.

Pearson's PGPLOT is retired in project 1, since every program that uses it directly is relinked then.
That includes `ccdwish`, which builds but does not plot until project 2.
`libpgp` and GKS stay until project 3, GWM until project 2 as well, and the programs that use only those are not touched.

### Bundled Cairo and SDL3

**SDL3 comes with Starlink**, as `thirdparty/sdl3`.
It is built if the system has no SDL 3.2 or later, or if `configure` gets `--with-bundled-sdl3`.
It uses the system's CMake if that is 3.16 or later, and otherwise the one that is bundled for VTK.
Rocky Linux 9 and Ubuntu 22.04 and 24.04 have no package of it.
On Linux it needs the development files of X11 and Wayland to support them.

**Cairo is that of the system**, and bundling it is put off.
Giza builds and passes its tests with the oldest Cairo of the systems that are supported, which is 1.15.12 in Rocky Linux 8.
So only a binary release that must run on a machine without Homebrew needs a copy of Cairo.
Cairo 1.18.6 was built in a scratch area on macOS with FreeType, Fontconfig, libpng and pixman in 28 s, with its X11 support turned off, and Giza passed its tests with it.

It costs more to bundle than SDL3:

- it builds only with Meson and Ninja, which Starlink does not have or use now.
  Meson is Python and can run from a submodule, like the bundled CMake; Ninja has to be installed or bundled too;
- it brings four more libraries, which become Starlink's to keep up to date with security fixes;
- its own download mechanism must be turned off, with the four libraries as submodules, because a build must not fetch code from the network;
- on macOS its FreeType and Fontconfig support has to be asked for, because Giza needs it and Cairo leaves it out by default.

### What is retired and what stays, after project 3

**Retired libraries move to `libraries/obsolete`; they are not deleted from git, at least at first.**
Each one moves when its last user has gone, in a commit of its own, as was done for JPL (commit `2791728535`):

- the directory is moved with `git mv`;
- its `component.xml.in` gets the new path and `status="obsolete"`;
- it is taken out of the parent's `configure.ac`, `componentset.xml`, `Makefile.dependencies` and the top-level `Makefile.in`, and its `.gitignore` entries are updated.

It is then neither built nor installed.
Nothing that is still built may depend on it.

| Component | What happens |
|---|---|
| AGI database, and `libagp` drawing through PGPLOT | Stay; become the only AGI |
| `pgnames.txt`, `GDNAMES`, `GDSET`, `GDCLEAR`, `GDSTATE` | Stay |
| StarTcl | Stays, with a widget that shows the same saved drawing |
| Pearson's PGPLOT (`thirdparty/caltech/pgplot`) | Retired in project 1 |
| GKS, SGS, PGP, SNX, IDI, NCAR (`thirdparty/knoxville/ncar`) | Retired in project 3 |
| GNS | Retired in project 3; its familiar device names live on in `pgnames.txt` |
| Graphpar | Retired in project 3, when TSP, PHOTOM and KAPLIBS's `kgs` no longer need it |
| GWM, and `applications/starx` with `starX_link` | Retired when both project 3 and project 2 are done, as GKS and StarTcl link them |
| `libagi`'s SGS, IDI and PGP drawing, and KAPLIBS's `kgs` | Retired in project 3, as `libraries/obsolete/agi` and `libraries/obsolete/kgs` |

PGPLOT and NCAR go to `libraries/obsolete` as well, so that everything retired is in one place, although they come from `thirdparty`.
`applications/starx` goes to `applications/obsolete`.

## Working with Giza

The parts that others can use are written in Giza from the start, on branches in the fork, and offered in small steps.
Each step is useful without the next.

1. The bounding box fixes (Giza pull request 138), and the other fixes in small pull requests of their own, `PGQVP` first.
2. Contours drawn as continuous lines.
   Giza draws each small piece of a contour separately, which makes the file about 10 times larger than PGPLOT's and makes broken line styles look solid on a fine grid.
   This affects programs that call PGPLOT's contour routines, such as Figaro's `icont` and SPECX, but not KAPPA's `contour`.
   Giza also uses dots for negative contours where PGPLOT uses dashes, and Starlink needs dashes.
3. File devices: configure without X11, a resolution setting for a caller's own Cairo surface, print colors, and PostScript rotation as an option.
4. The saved drawing: recording, replay, `/APPEND`, accumulating files, and holes in PDF and SVG.
5. A device whose windows stay open, which sends drawing steps to a window program.
   Giza's issue 85 asks for this.
6. The window program, in whatever place upstream prefers: in Giza as an optional extra, as its own project, or by extending `giza-server`.

Giza's maintainer wants it to build with only standard system libraries.
Steps 1 to 5 therefore add no dependency to the library beyond Cairo and sockets.

AGP's use of the drawing, the Starlink device names and `xmake` are Starlink's own and stay here.
If upstream declines a step, or takes it in another form, Starlink carries it on the fork and records that in a short list kept with the submodule.
A step that upstream wants done differently is changed in the fork to match, unless it breaks a goal above.

Only the maintainer of this repository pushes branches or posts to Giza.

## Order of work

Each stage ends with something that can be shown.

1. **Giza replaces PGPLOT for file devices.**
   KAPPA writes PostScript, PNG, PDF and SVG through Giza, with one command per file.
2. **Saved drawing.**
   The accumulating devices work, with holes in PDF and SVG, and exact colors.
3. **Window program**, on macOS, Linux X11 and Linux Wayland.
   Linux has had no testing at all, so a minimal window there comes first in this stage.
4. **Everything else that uses native PGPLOT**, PAMELA's move to KAPLIBS and AST, and the bundled SDL3.
5. **Documentation:** SUN/95's sections on devices and combining plots, and the notes on fonts and removed devices.

## Testing

- **Automatic, no display needed:** a script of KAPPA commands is run for each file device and checked for the number of pages, page size, bounding box, the resolution of images, and the absence of any other bitmap.
  Cases include AGI panels at each corner of the page, interior axis labels over a grid, a cleared panel, rerunning after `gdclear`, two commands at once, and a PAMELA plot in one panel with a KAPPA image in another.
- **Automatic, with SDL's off-screen driver:** windows, resizing, painting only new steps compared with a full repaint, and cursor events sent to the window program.
- **`psmerge`:** existing EPS scripts give the same page layout as with Pearson's PGPLOT.
- **By eye:** a set of plots from each moved application, beside the same plots from Pearson's PGPLOT.
- **On real screens:** a Retina Mac, Linux X11 and Linux Wayland, with real mouse clicks and each `PGBAND` cursor.
- **In Giza:** every contribution has tests in Giza's own suite.

Project 1 is finished when the listed native PGPLOT programs pass these tests on macOS and Linux, XQuartz is not needed for them on macOS, and none of them links libX11, libXt or `libgwm`.

`ndfpack_mon` is an exception to the last two points until project 2, because `wcsshow` loads Tk, which is the X11 version at present.

## Risks

- **Linux is untested.**
  SDL chooses between Wayland and X11 at run time, and the choice depends on the desktop.
- **Text sizes differ slightly from PGPLOT's**, so labels may move or collide in layouts that were tuned by hand.
- **Holes are worked out for every erased box**, and a plot with hundreds of them has not been timed.
  The prototype took 0.7 s for 16 boxes.
  A white box is an acceptable fallback if this proves slow.
- **File size.**
  An accumulating EPS from the prototype was 3.2 MB, against 0.66 MB from Pearson's PGPLOT.
  Of that, 2.4 MB was five complete copies of Times-Roman, because Cairo's own recorder stores the whole font each time the text size changes.
  Storing only the font's name brings the file to about 0.64 MB, and a plain EPS without the saved drawing is about 0.38 MB.
  Images are smaller than now, because Cairo compresses them.
  Lines and markers are larger, by about 2 and 6 times, because Cairo writes full coordinates and spells out every marker.
  Each file also carries the characters it uses from each font, about 15 to 35 KB.
- **Giza is licensed under LGPL version 3.**
  Starlink code is generally "GPL version 2 or later", which is compatible.
  Any file that is version 2 only must be found before release.

## Left to the builder

- The layout of the saved drawing, the messages between Giza and the window program, and how files are locked.
- When an idle window program with no open windows stops.
- How hidden steps are found.
- Names of functions, environment variables and the window program.
- How the test plots are compared.
- How `xmake` and `xdestroy` are written.
