# Saved Drawing Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** `display`, `contour` and `listshow` run one after another on `apdf_l` or `asvg_l` build one vector file, erased areas in PDF and SVG are transparent, and `#ffbb12` is drawn as `#ffbb12`.

**Architecture:** Giza keeps a list of drawing steps for each PDF or SVG page in PGPLOT's style, and writes the page by replaying the list onto the same kind of recording surface that it draws on now.
The list is stored in the file, so that a device opened with `/APPEND` can read it, add its own steps and replace the file.
AGP gets four accumulating devices that use this, and KAPLIBS uses spare pens for colors that are not in the palette.

**Tech Stack:** C99 and Fortran 90 (Giza), Cairo, Fortran 77 (AGI, KAPLIBS), Python 3 standard library (tests), Poppler, qpdf, librsvg, Ghostscript.

**Spec:** `docs/superpowers/specs/2026-12-26-graphics-on-giza-design.md`, stage 2 of "Order of work".
The maintainer has approved three departures from it, which take precedence:

1. In a PDF file the list is private program data (`/PieceInfo` in the catalog), not a file attachment.
2. The accumulating EPS devices (`aps_*`, `apscol_*`) keep AGP's present merging.
3. Every PDF and SVG file in PGPLOT's page style carries the list, including those of `pdf_l` and `svg_l`.

Windows are stage 3, programs other than KAPPA are stage 4, SUN/95 is stage 5, and merging PDF files is project 4.

## Global Constraints

- Never push, and never post to GitHub. Only the maintainer does either.
- Never write to `/Users/timj/star-gnu`. It is the reference for Pearson's PGPLOT.
- Paths used below: `G=/Users/timj/work/starlink/scratch/giza/src` (Giza clone, branch `starlink`), `W=/Users/timj/work/starlink/scratch/graphics` (git worktree of branch `graphics-giza`), `P=/Users/timj/star-giz` (private prefix), `S=/Users/timj/work/starlink/scratch/giza` (local helpers, not committed).
- Commits that exist when this plan starts are pushed. Do not rewrite them: new work goes on top, and corrections to a commit of this plan use `git commit --fixup`.
- Commits end with `Co-Authored-By: Claude Opus 5.6 <noreply@anthropic.com>` and nothing else.
- The Bash tool runs zsh: unquoted variables are not split into words, and unmatched globs are errors.
- Every ADAM program is run with its own temporary `ADAM_USER`, `AGI_USER`, `HDS_SCRATCH` and `HOME`.
- Each Giza commit is self-contained and could be offered upstream alone. When it changes `configure.ac` or a `Makefile.am`, run `autoreconf -fi` and commit the generated files separately as `build: regenerate`.
- Giza's own page style, PostScript, EPS, PNG, MP4 and window devices do not change, except where a task says so.
- Giza gains no dependency beyond Cairo. In particular it does not call zlib or libpng itself.
- Cairo 1.14 and later are supported, with a check of `CAIRO_VERSION` around anything newer.
- Comments describe the code as it is, not its history, this plan, or earlier mistakes.
- When a rule comes from PGPLOT, port it from `libraries/obsolete/pgplot`; do not approximate it.
- Prose files have one sentence per line, in American English. Python passes `ruff check`, `ruff format --check` and `mypy --strict`.
- No part of a PDF or SVG page may become a bitmap, except images that the program draws.
- When Giza changes, commit in `G`, fetch that commit into the submodule `thirdparty/giza/giza` from `G`, commit the new version in `W` with its line in `thirdparty/giza/UPSTREAM.md`, and install it in `P` with `$S/build-component.sh thirdparty/giza`.

## Review Focus

1. **A command that fails while it replaces an accumulating file**, for example on a full disk. The file must still have the old plot, whole, and the command must fail. Test in Task 4.
2. **A PDF that another program has saved again**, such as Preview or `qpdf`, which looks like the user's plot but has lost its list. The command must fail with a message naming the file and what to do, and must not touch it. Test in Task 4.
3. **A file that is a symbolic link, or in a directory that cannot be written.** The link must stay a link, and the second must fail when the device is opened. Test in Task 4.
4. **Another page size than that of the file**, after a change of `PGPLOT_PS_WIDTH` between two commands. The page must keep its size and the new steps must be on it. Test in Task 4, and with `gdclear` in Task 5.
5. **A catalog of 100 000 markers.** The plot must be written in seconds, and the list must not be much larger than the plot. Tests in Tasks 2 and 4.

## Files

| File | Responsibility |
|---|---|
| Giza `src/giza-drawing.c`, `-private.h` (new) | Every call that puts ink on a page; the list of steps; replaying it |
| Giza `src/giza-drawing-holes.c` (new) | Which steps are hidden, and what is cut out of the others |
| Giza `src/giza-drawing-file.c`, `-private.h` (new) | The list as bytes, and those bytes in a PDF or SVG file |
| Giza `src/giza-output-file.c` | Error of the last write; replacing a file in one operation, under a lock |
| Giza `src/giza-page.c`, `giza-driver-{pdf,svg}.c` | Pages written from steps; `/APPEND` |
| Giza `src/giza-colour-index.c`, `giza-shared.h` | Spare pens |
| `libraries/agi/agp/pgnames.txt`, `agp1_accum.f` (new), `agp1_pgbeg.f`, `agp_nview.f`, `agp_deact.f`, `agp_deass.f` | Accumulating devices, and errors when a plot is written |
| `libraries/kaplibs/kpg/kpg1_plcip.f`, `kpg1_gdput.f`, `kpg1_asset.f` | Exact colors |
| `applications/kappa/filedevice_test.py` | KAPPA run on every file device |
| `$S/same_pixels.py` (new) | Local helper that compares pages before and after |

---

### Task 1: Report a plot that was not written

**Files:**
- Modify in Giza: `src/giza-output-file.c`, `src/giza-output-file-private.h`, `src/giza-page.c`, `src/giza-driver-png.c`, `src/giza-drivers.c` (`giza_query_device`), `src/giza-cpgplot.c` (`cpggray`, `cpgimag`), `test/C/Makefile.am`
- Create in Giza: `test/C/test-write-error.c`, `test/C/test-equal-levels.c`
- Modify in Starlink: `libraries/agi/agp_deact.f`, `libraries/agi/agp_deass.f`, `applications/kappa/filedevice_test.py`

**Interfaces:**
- Produces: `void _giza_keep_write_error (const char *name, const char *reason)`, which prints the present message and keeps the first one, and `giza_query_device ("write error", …)`, which `PGQINF ('WRITE ERROR', …)` reaches. The value is `<file name>: <reason>`, or empty with length 0 if there was none. It is kept from when a device is closed until the next one is opened.
- Produces: `AGP_DEACT` returns `SAI__ERROR` with the message `The plot could not be written: <value>`.

Four faults from stage 1, which are separate commits.

- [ ] **Step 1: Write the failing test** `test-write-error.c`: with `SIGXFSZ` ignored and `setrlimit (RLIMIT_FSIZE, …)` at 1000 bytes, in PGPLOT's page style, for each of `/PS`, `/PDF`, `/SVG` and `/PNG`:

```c
  CHECK (cpgopen (device) > 0);
  draw_something_larger_than_the_limit ();
  cpgclos ();
  cpgqinf ("WRITE ERROR", value, &length);
  CHECK (length > 0 && strstr (value, file_name) != NULL);
  /* and with the limit removed */
  CHECK (cpgopen (device) > 0);
  cpgqinf ("WRITE ERROR", value, &length);
  CHECK (length == 0);
```

- [ ] **Step 2: Run it to see it fail**, then implement it. Every place that now prints `Error writing output file` goes through `_giza_keep_write_error`. Run Giza's whole suite. Commit as `devices: say after closing whether a file could not be written`.

- [ ] **Step 3: Keep an older `/PS` file when Cairo has no temporary file.** Add to the same test: a file with known content, `TMPDIR` set to a directory that does not exist, `/PS`, draw, close. The content must be unchanged and `WRITE ERROR` must be set. `_giza_finish_output` checks `cairo_surface_status` before it opens the file. Commit as `fix: keep the old file if cairo cannot make the new one`.

- [ ] **Step 4: Follow PGPLOT for equal levels.** `test-equal-levels.c` draws `PGGRAY` with `FG` = `BG` and `PGIMAG` with `A1` = `A2` on `/SVG` and checks that the page has no `<image`. Port the test and warning from `pggray.f` and `pgimag.f`. Check `pgwedg.f`, `pgconf.f` and `pgpixl.f` for the same kind of test, and port any that Giza lacks. Commit as `fix: draw no image with PGGRAY and PGIMAG if both levels are equal`.

- [ ] **Step 5: Report it in AGP.** `AGP_DEACT` calls `PGQINF( 'WRITE ERROR', … )` after `PGEND`, and reports only if `STATUS` was good and the length is above 0 and the value is not `?`, which is what Pearson's PGPLOT returns. If the new file of an accumulating EPS device failed, nothing is merged and the old plot stays.
`AGP_DEASS` annuls only `AGI__GRPNA` from `AGP_DEACT` and what `AGI_END` returns for a missing picture, and returns every other error.

- [ ] **Step 6: Test with KAPPA** in `filedevice_test.py`: `test_full_disk`, which runs `display` of a large noisy image on `ps_l`, `pdf_l`, `svg_l`, `png` and `aps_l` with `RLIMIT_FSIZE` set in the child below the size of the plot and above that of the HDS files, and expects a nonzero status and `could not be written` in the output.
`AGP_DEASS` is used by CCDPACK and not by KAPPA: build `applications/ccdpack` against the new AGI in `P`, and check by hand that `drawndf` on `aps_l` gives a nonzero status if `pgplot.ps` is a file that is not EPS, and still gives 0 for an ordinary plot. Put both commands and their output in the report.

- [ ] **Step 7: Commit** as `agi: report a plot that could not be written` and `kappa: test plots that cannot be written`, after the one that moves the submodule.

---

### Task 2: Record what is drawn as steps

**Files:**
- Create in Giza: `src/giza-drawing.c`, `src/giza-drawing-private.h`, `test/C/test-drawing-steps.c`
- Modify in Giza: every place found by the command in Step 3, `src/giza-page.c`, `src/giza-private.h`, `src/Makefile.am`, `test/C/Makefile.am`
- Create: `$S/same_pixels.py`

**Interfaces:**
- Produces, in `giza-drawing-private.h`. On a device without a list each of these does what Cairo's own function does now:

```c
typedef struct giza_drawing giza_drawing_t;

/* Ink. The path, color, line style and font are those of the current context. */
void _giza_ink_stroke (int keep_path);
void _giza_ink_stroke_inside (const cairo_path_t *outline);  /* hatching */
void _giza_ink_fill (int keep_path);
void _giza_ink_text (const char *text);      /* moves the current point past it */
void _giza_ink_image (cairo_surface_t *image, const uint16_t *indices,
                      cairo_extend_t extend, cairo_filter_t filter, int see_through);
void _giza_ink_clear (void);

/* The clip, which a step has to know exactly. Cairo rounds what it returns. */
void _giza_clip_reset (void);
void _giza_clip_rectangle (double x, double y, double width, double height); /* user units */

giza_drawing_t *_giza_drawing_create (void);
void _giza_drawing_destroy (giza_drawing_t *drawing);
int  _giza_drawing_length (const giza_drawing_t *drawing);   /* number of steps */
int  _giza_drawing_has_ink (const giza_drawing_t *drawing);  /* anything inside its clip */
void _giza_drawing_replay (const giza_drawing_t *drawing, cairo_t *context);
```

- Produces: `giza_drawing_t *drawing` in `giza_device_t`, not `NULL` on a PDF or SVG device with one of PGPLOT's pages.
- A step has its kind (line, fill, text, image or clear), its path or text or image, the matrix, the color index and the color, the line width, dashes, ends and corners, the font and its matrix, the operator, and the clip. What consecutive steps have in common is stored once.

- [ ] **Step 1: Keep the pages of the present version.** Write `$S/same_pixels.py` with two commands: `draw DIRECTORY`, which runs the plots of `compare.py` on `pdf_l` and `svg_l` with `P`, and all of Giza's test programs in PGPLOT's page style with those devices; and `compare BEFORE AFTER`, which turns every page into pixels at 150 dots to the inch with `pdftoppm` and `rsvg-convert`, and reports for each page the number of pixels that differ and the largest difference. Run `draw $S/before` before anything in `G` changes.

- [ ] **Step 2: Write the failing test** `test-drawing-steps.c`, on `/PDF` and `/SVG` in PGPLOT's page style:
  - `_giza_drawing_length` goes up by one for each of `PGLINE`, `PGRECT`, `PGPTXT` of one plain word, and `PGGRAY`; and after `PGERAS` the last step is a clear.
  - `PGPTXT` of `A\u2\dB` has every character where it is on `/PNG`: compare the advance that `PGQTXT` gives with the current point after each string.
  - A line that is wholly outside the viewport leaves `_giza_drawing_has_ink` false, and the page is not output.
  - A hatched `PGCIRC` has ink only inside the circle: replay it on an image surface and look at the pixels outside.
  - Drawing after the color of a pen has changed keeps the old color in the earlier step.
  - `cpgpt` with 100 000 points in symbol 1, and closing the device, takes less than 5 s.

- [ ] **Step 3: Send every ink call through the new file.** This lists them, and prints nothing but `giza-drawing.c`, the window and cursor code (`giza-band.c`, `giza-cursor-routines.c`, `giza-driver-{xw,osxcocoa}.*`, `giza-driver-mp4.c`), the end of a page (`cairo_show_page`, and `cairo_paint` in `giza-driver-png.c` and `_giza_page_paint`) and the squares of `giza-stroke.c`, which are for pixels, when the task is complete:

```bash
rg -n 'cairo_(stroke|fill|paint|mask|show|clip|reset_clip)' $G/src -g '*.c'
```

  Hatching in `giza-fill.c` uses `_giza_ink_stroke_inside`. `cairo_save` and `cairo_restore` around a change of clip have to restore the clip of the steps too.

- [ ] **Step 4: Write the page from the steps.** On a device with a list nothing is drawn on `Dev[id].surface`, which stays as the surface that text is measured on. When a page is complete, `_giza_page_begin` makes a new recording, `_giza_drawing_replay` draws on it, and `_giza_page_paint` paints that on the file as now, so that coordinates and text are rounded in the same way. `_giza_page_is_drawn` uses `_giza_drawing_has_ink`.

- [ ] **Step 5: Compare.** Run Giza's whole suite in its default configuration and with `--enable-pgplot-pages`. Install in `P`, run `python3 -I $S/same_pixels.py draw $S/after`, then `compare`.
Expected: no page has a pixel that differs. If one does, find the cause; the report lists any that remains, with the reason.

- [ ] **Step 6: Commit** as `pages: keep a list of what is drawn on PDF and SVG pages`.

---

### Task 2b: Dashes that carry on, and connected lines in one piece

KAPPA's `linplot`, and every other program that draws with `PGMOVE` and `PGDRAW` or `PGBIN`, draws a line as many short ones.
Giza strokes each on its own, which has two results:
the dash pattern starts again at each piece, so a dashed line with many points is solid;
and the files are large (40 000 points in `linplot`: 0.35 MB with the old PGPLOT on `ps_l`, 2.5 MB now).

**Files:**
- Modify in Giza: `src/giza-stroke.c`, `src/giza-line-style.c`, `src/giza-line-style-private.h`, `src/giza-private.h`, `src/giza-drawing.c`, `src/giza-page.c`, and the text and marker functions that restart the pattern
- Create in Giza: `test/C/test-line-pieces.c`
- Modify: `$S/compare.py` (dashed and solid `linplot`)

**Interfaces:**
- Consumes: the list of Task 2.
- Produces: `_giza_restart_dashes (void)`, in `giza-line-style-private.h`; and `page->holes`, which is true for PDF, VPDF, SVG and VSVG only. Task 3 leaves holes, and Task 4 stores the list, where `page->holes` is true.

**Rules, all for PGPLOT's pages only. Giza's own style does not change:**
- The place in the dash pattern belongs to the device, and is kept as `grlin1.f` keeps it (`GRIPAT`, `GRPOFF`): which dash or gap, and how far into it. The next line goes on from there, over `PGMOVE`, a change of color or width, and a new page.
- Only what is inside the viewport moves the place on, as in `grlin0.f`, where each piece is clipped before `grlin1.f` sees it.
- If a change of width has made the dash or gap shorter than the place in it, the next one starts.
- The pattern starts again where PGPLOT calls `GRSLS`: in `PGSLS`, also with the style that is already set, in `PGUNSA`, `PGOPEN`, `PGCONX`, text and markers. Read the sources to see when: `grfa.f`, `grrec0.f` and `grmker.f` get there only on devices that cannot fill or mark by themselves.
- This holds on every device: files, `/PNG` and windows.
- In a list, a line that starts exactly where the last step ends becomes part of that step if the two have the same pen, which must be opaque with round ends and corners, and neither is hatching. The offset of the dashes is the same if the new one is where the old line ends. A move of the pen, or anything else drawn in between, starts a new step.
- PostScript pages get a list too, for the same smaller files. They do not get holes, and their list is not stored.

- [ ] **Step 1: Write the failing test** `test-line-pieces.c`:
  - A smooth curve of 1000 points in line style 2, once with `PGLINE` and once with `PGMOVE` and `PGDRAW`, on `/PNG`, `/PDF`, `/SVG` and `/PS`: the dashes are in the same places, and there are as many gaps as the length of the curve gives. The same for `PGBIN`.
  - Two halves of the curve with a `PGMOVE` to another place between them: the pattern goes on. With `PGSLS (2)` or `PGTEXT` between them: it starts again.
  - A curve that leaves the viewport and comes back: the first dash inside goes on from the place where the line left.
  - Two devices open at once, drawn on in turn: neither moves the other's pattern.
  - 1000 `PGDRAW` calls make one step. A change of color, width, style or viewport, a `PGMOVE` to another place, and text each start another.
  - A line in a color with alpha 0.5 is not joined.
  - 200 000 `PGDRAW` calls, and closing the device, take less than 5 s on `/PDF`.
- [ ] **Step 2: Run it to see it fail, then implement in two commits:** `lines: carry the dashes on from one line to the next`, then `pages: join connected lines, also in PostScript`. Run Giza's suite in both configurations after each.
- [ ] **Step 3: Compare with the old PGPLOT.** Install in `P`. With `linplot` from `/Users/timj/star-gnu` and from `P`, plot `sin(xa/150)` with 1000 points in style 2 and width 3 and in styles 3, 4 and 5, in line and in histogram mode, on `ps_l`. Turn both into pixels at 300 dots to the inch. Expected: the same dashes in the same places inside the frame, to within the width of the line. Add these plots to `compare.py`.
- [ ] **Step 4: Compare with the last version.** `same_pixels.py draw`, now also with `ps_l`, and `compare`. PostScript has no pages in `$S/before`: draw them with the Giza of the commit before this task. Expected: pages with solid lines differ only in the smoothing where pieces meet; look at each kind of page that differs more.
- [ ] **Step 5: Measure.** `linplot` with 40 000 and 200 000 points, in line and histogram mode, on `ps_l`, `pdf_l` and `svg_l`: size, time, and the time that `pdftoppm` or `gs` needs to show it, before and after. Expected: `ps_l` in line mode with 40 000 points is smaller than 1 MB.

---

### Task 3: Holes

**Files:**
- Create in Giza: `src/giza-drawing-holes.c`, `test/C/test-drawing-holes.c`
- Modify in Giza: `src/giza-drawing.c`, `src/giza-drawing-private.h`, `src/Makefile.am`, `test/C/Makefile.am`

**Interfaces:**
- Consumes: `giza_drawing_t` and `_giza_drawing_replay` from Task 2, and `page->holes` from Task 2b. A PostScript page has a list but no holes: its fills in color 0 are painted, as now.
- Produces: `int _giza_drawing_prune (giza_drawing_t *drawing)`, which removes hidden steps and returns how many. `_giza_drawing_replay` leaves the holes.

**Rules:**
- A hole is a solid fill in color index 0 whose color is white, which is that of the paper, with one outline that does not cross itself. Curves are flattened first. Every other fill in color 0 is painted, as now, because a hole would not show the color that the program asked for.
- A hole is cut out of each earlier step that it touches. Later steps are not affected.
- A step is hidden if one later hole contains all of it, its line width included, or if a later step is identical to it and opaque, or if a clear comes after it. Hidden steps are removed.
- A clear while color 0 is white leaves the page transparent. With another color in color 0 it paints the page, as now.
- A hole that touches no remaining step is removed. The page still counts as drawn on.
- For one step, a hole inside another is left out. The others are put together in as few clips as possible: holes whose boxes do not overlap share one path, made of a rectangle larger than the page and their outlines, with the even-odd rule. Holes that do overlap go into another clip. Clips are not nested one for each hole, because readers of SVG limit how deep elements may be nested.

- [ ] **Step 1: Write the failing test** `test-drawing-holes.c`. Replay on an ARGB image surface to look at pixels, and on `/PDF` and `/SVG` to look at the file:
  - A line under a box in color 0: alpha is 0 in the box, and 255 on the line beside it. A line drawn after the box is whole.
  - An image, 100 grid lines and 300 rotated boxes with a word in each: exactly one `/Subtype /Image` in the PDF and one `<image` in the SVG, no element of the SVG nested deeper than 20, the words are still text in the PDF, and closing the device takes less than 5 s.
  - Overlapping holes, and one hole inside another: alpha is 0 in all of them. This is what the even-odd rule gets wrong if they share a path.
  - An image and its frame drawn 50 times in one panel, which is cleared with `PGRECT` in color 0 before each: `_giza_drawing_length` is the same after the second and the fiftieth.
  - A five-pointed star that crosses itself, and a box after `PGSCR (0, 0., 0., 1.)`: painted, with alpha 255.
  - A box outlined or hatched in color 0, and a line and text in color 0: painted.
  - `PGERAS`: no step but the clear remains, and the page is output.
  - Every case replayed on white has the pixels that it has with holes switched off, within 1 level inside and outside the edges of the boxes.

- [ ] **Step 2: Run it to see it fail, implement it, run Giza's suite in both configurations.**

- [ ] **Step 3: Look at real plots.** Install in `P` and run `same_pixels.py draw` and `compare` with `$S/before` again. Expected: differences only at the edges of erased boxes. Put a KAPPA plot with interior labels over an image on a colored background, as PDF and as SVG, and look at both. Check that `pdfimages -list` shows one image.

- [ ] **Step 4: Commit** as `pages: leave holes in PDF and SVG where color 0 is filled`.

---

### Task 4: Store the list, and add to it

**Files:**
- Create in Giza: `src/giza-drawing-file.c`, `src/giza-drawing-file-private.h`, `test/C/test-drawing-file.c`, `test/C/test-append.c`
- Modify in Giza: `src/giza-output-file.c`, `src/giza-output-file-private.h`, `src/giza-page.c`, `src/giza-driver-pdf.c`, `src/giza-driver-svg.c`, `src/giza-drivers.c`, `src/giza-private.h:117`, `src/Makefile.am`, `test/C/Makefile.am`

**Interfaces:**
- Consumes: `giza_drawing_t`, `_giza_drawing_prune` and `_giza_drawing_replay`.
- Produces:

```c
/* The pages of a file */
typedef struct {
  double width, height;          /* inches */
  giza_drawing_t *drawing;
} giza_saved_page_t;

typedef struct {
  int npages;
  giza_saved_page_t *pages;
} giza_saved_file_t;

/* Return 0, or one of GIZA_SAVED_DAMAGED, _NEWER, _FOREIGN or _NO_MEMORY */
int _giza_saved_encode (const giza_saved_file_t *saved, unsigned char **data, size_t *length);
int _giza_saved_decode (const unsigned char *data, size_t length, giza_saved_file_t *saved);
int _giza_saved_put (int type, unsigned char **file, size_t *length, const giza_saved_file_t *saved);
int _giza_saved_get (int type, const unsigned char *file, size_t length, giza_saved_file_t *saved);
```

- Produces: `/PDF/APPEND`, `/VPDF/APPEND`, `/SVG/APPEND` and `/VSVG/APPEND` in PGPLOT's page style.

**The bytes of a list**, all little-endian, described in full at the top of `giza-drawing-file.c`:
- `GIZADRAW`, the version as a 32-bit integer (1), the length of the rest, its 32-bit FNV-1a checksum, and the number of pages.
- For each page its width and height as 64-bit numbers and the number of records, then the records: a type, a length and the contents. The types are pen, font, path and picture, which later records refer to by number, and the five kinds of step.
- Coordinates are 32-bit numbers. This is finer than Cairo's own rounding.
- A path is stored relative to its first point and once for all steps that have the same one, so that a marker costs a few bytes each time it is used.
- An image from color indices with at most 256 different ones is an 8-bit PNG of positions in a table, and the table has the index and the color of each. Any other image is a PNG of its colors. The PNG is made and read with Cairo's stream functions. Without those (`CAIRO_HAS_PNG_FUNCTIONS`) the pixels are stored as they are.

**Where the bytes go:**
- PDF: `cairo_pdf_surface_restrict_to_version (…, CAIRO_PDF_VERSION_1_4)`, so that Cairo writes a table of objects that can be added to. After the end of Cairo's file comes an update with a stream object and a copy of the catalog that also has `/PieceInfo << /Giza << /LastModified (D:…) /Private n 0 R >> >>`.
- SVG: `<metadata><giza:drawing xmlns:giza="https://github.com/danieljprice/giza">` with the bytes in base 64, before the last `</svg>`.
- If the file that Cairo wrote does not have the expected form, the plot is written without the list and a warning is given.

**Rules for `/APPEND`:**
- When the device is opened the file is read. The page has the size of its last page, unless that has nothing on it. A file that does not exist, or has no bytes, is as good as an empty one.
- The new steps are held until the device is closed. Then the file is locked and read again, its last page gets the new steps, hidden steps are removed, the new file is written beside the old one under a temporary name and renamed, and the lock is released. A file that has gone in the meantime is written with the new steps alone.
- Earlier pages of the file stay as they are. As in PGPLOT, the first `PGPAGE` after opening with `/APPEND` does not clear the page. Any later one clears it, and does not start another page or file.
- If nothing was drawn, the file is not touched.
- A symbolic link is followed, and the file that it leads to is replaced. The new file has the permissions of the old one.
- The lock is `flock` on the file itself, opened for reading and writing, and taken again if the name leads to another file by the time that it is granted. If the file system has no locks, a warning is given and the file is replaced without one.
- Opening fails, with the file left alone, and with one of these messages: `Cannot add to "<name>", which was not written by Giza`, `Cannot add to "<name>", which is damaged`, `Cannot add to "<name>", which was written by a newer version of Giza`, each followed by `Delete it or give another name`; `Cannot add to "<name>", which is not an ordinary file`; or, if the directory cannot be written, the message for a file that cannot be opened.
- In Giza's own page style, and for other files, `/APPEND` is ignored as now.

- [ ] **Step 1: Write the failing test** `test-drawing-file.c`: a drawing with every kind of step, two pages, an image with 272 colors, one with alpha and text with characters outside ASCII is encoded and decoded, and replays to the same pixels. Decoding fails cleanly, with no error under `-fsanitize=address,undefined`, for the bytes cut off at every length, for each byte changed in turn with the checksum corrected, and for counts and lengths of `0xffffffff`. Version 2 gives `GIZA_SAVED_NEWER`.

- [ ] **Step 2: Implement `_giza_saved_encode` and `_giza_saved_decode`**, and run it. Every count, length and reference is checked against what is left before it is used.

- [ ] **Step 3: Add tests for whole files**: `_giza_saved_get` returns what `_giza_saved_put` stored, for PDF and SVG. The text of a plot may contain `</svg>`, `endobj` and `startxref`. Files that `qpdf` or `rsvg-convert` wrote again give `GIZA_SAVED_FOREIGN`; keep small ones as byte strings in the test, so that it needs neither program.

- [ ] **Step 4: Implement them.** SVG pages go through `_giza_create_output_surface` like PDF, and both are held in memory until the list has been added. By hand, check that `qpdf --check` and Ghostscript accept the PDF, `pdfdetach -list` shows no attachment, and `xmllint --noout` and `rsvg-convert` accept the SVG.

- [ ] **Step 5: Write the failing test** `test-append.c`, for PDF and SVG:
  - Three devices opened one after another with `/APPEND` give the same pixels as one device that draws the same.
  - Two processes that each add 20 lines, one at a time and at once, leave 40.
  - With `RLIMIT_FSIZE` below the new size the old file has the same bytes as before, no temporary file is left, and `WRITE ERROR` is set.
  - A foreign, a damaged and a newer file each fail to open with their message, and have the same bytes afterwards.
  - A symbolic link stays one. The mode 0640 stays. A directory without write permission fails at `PGOPEN`.
  - `PGPLOT_PS_WIDTH` set to another size before the second device: the page keeps its size, and has both plots.
  - The first `PGPAGE` keeps the old plot, a second clears it, and the file has one page.
  - `/PDF` without `/APPEND` replaces the file, and `/PDF/APPEND` then adds to that one.
  - Opening and closing with nothing drawn leaves the same bytes.

- [ ] **Step 6: Implement it, and run Giza's suite in both configurations.** `giza-private.h:117` and the description of `giza_open_device` say what `/APPEND` does.

- [ ] **Step 7: Measure.** For the file with and without the list: KAPPA's `display` of a 3000 by 3000 image, `display`, `contour` and `listshow` of `m31`, a plot of 300 labels, and 100 000 markers. Report the sizes and times. If any file is more than twice as large with the list, say so in the report's first line; the maintainer has asked to hear of it, and the work goes on meanwhile.

- [ ] **Step 8: Run `same_pixels.py` again**, compared with the pages of Task 3. Expected: no pixel differs. **Commit** in two parts: `pages: store the list of what is drawn in PDF and SVG files` and `devices: add to a PDF or SVG file with /APPEND`.

---

### Task 5: Starlink's accumulating devices

**Files:**
- Create: `libraries/agi/agp1_accum.f`
- Modify: `libraries/agi/agp/pgnames.txt`, `libraries/agi/agp/agp1_pgbeg.f`, `libraries/agi/agp/agp_nview.f:252-275`, `libraries/agi/agi_eps` (common block), `libraries/agi/agi_block.f`, `libraries/agi/Makefile.am`, `libraries/agi/agpdevices_test.f`, `applications/kappa/filedevice_test.py`

**Interfaces:**
- Consumes: `/PDF/APPEND` and the others from Task 4.
- Produces: the devices below, `AGP1_ACCUM( DEVNAM, STATUS )`, and in common `ACCUM`, a logical value that is true while the open device adds to a PDF or SVG file.

```
apdf_l/      APDF/         -/   AGI_APDF/ Accumulating PDF, landscape/
apdf_p/     AVPDF/         -/  AGI_AVPDF/ Accumulating PDF, portrait/
asvg_l/      ASVG/         -/   AGI_ASVG/ Accumulating SVG, landscape/
asvg_p/     AVSVG/         -/  AGI_AVSVG/ Accumulating SVG, portrait/
```

- [ ] **Step 1: Write the failing tests** in `agpdevices_test.f`: the four names, with and without a file name, give the devices and AGI names above; `AGP1_ACCUM` turns `fig.pdf/APDF` into `fig.pdf/PDF` with `ACCUM` true, leaves `fig.pdf/PDF` with `ACCUM` false, and does the same for the other three; existing abbreviations of device names mean what they did.

- [ ] **Step 2: Implement them.** `AGP1_ACCUM` follows `AGP1_EPSCH`, without its temporary file. `AGP1_PGBEG` does not add `/APPEND` for `PDF`, `VPDF`, `SVG` and `VSVG` unless `ACCUM` is true, and adds it for every other device as now. `AGP_NVIEW` fills a cleared picture in color 0 if `ACCUM` is true.

- [ ] **Step 3: Give the reason when a device cannot be opened.** The message `Problems opening workstation` stays, and Giza's own message about the file is seen by the user before it. Check that with a foreign `pgplot.pdf` and `apdf_l`.

- [ ] **Step 4: Add to `filedevice_test.py`**, for `apdf_l` and `asvg_l`, and for the portrait pair where it says so. `ACCUMULATING_DEVICES` and `FILE_DEVICES` get all four:
  - `display`, `contour` and `listshow` give one page with one image, and the page matches that of one `apscol_l` file from the same commands within the tolerance that the test for page layout uses.
  - The same with AGI panels made by `picdef`, at each corner of the page.
  - A panel that is cleared by a second `display` has the second plot only, and the other panels are unchanged. `display` 20 times in one panel does not make the file grow after the second.
  - `gdclear`, and the script again: the same page as the first time. `gdclear`, another `PGPLOT_PS_WIDTH`, and the script: a page of the new size.
  - A script without `gdclear` adds to the plot.
  - Two commands at once, each with its own `AGI_USER`, on one file: both plots are there.
  - `pdf_l` after `apdf_l` replaces the plot. A foreign `pgplot.pdf` gives a nonzero status and stays.
  - The portrait devices give a portrait page.

- [ ] **Step 5: Build** `libraries/agi`, `libraries/kaplibs` if it needs it, and `applications/kappa`, run their tests, and `$S/check-links.sh`. **Commit** as `agi: add accumulating PDF and SVG devices` and `kappa: test the accumulating PDF and SVG devices`.

---

### Task 6: Exact colors

**Files:**
- Modify in Giza: `src/giza-shared.h:69`, `src/giza-colour-private.h:43`, `src/giza-colour-index.c`, `src/giza-drivers.c` (`giza_query_device`)
- Create in Giza: `test/C/test-spare-colours.c`
- Modify in Starlink: `libraries/kaplibs/kpg/kpg1_plcip.f`, `kpg1_pgcol.f` (its description), `kpg1_gdput.f`, `kpg1_asset.f`
- Create in Starlink: a test program for these in `libraries/kaplibs`, in the way that directory has its tests now
- Modify: `applications/kappa/filedevice_test.py`

**Interfaces:**
- Produces in Giza: `GIZA_COLOUR_INDEX_LAST` (335). `PGSCR`, `PGSCI`, `PGQCR` and Giza's own calls accept indices to 335 on every device. `GIZA_COLOUR_INDEX_MAX` stays 271, and is still what `PGQCOL` returns, the limit of `PGSCIR` and that of images.
- Produces: `PGQINF ('SPARE COLORS', …)`, which gives three numbers such as `272 275 335`: the first spare index, the next that has not been set on this device, and the last. When all are set the second is 336. Opening a device makes them all unset.

- [ ] **Step 1: Giza.** Write `test-spare-colours.c`: the value of `SPARE COLORS` when a device is opened, after `PGSCR (272, …)`, and for two devices open at once, each with its own; a line in index 300 has its color on `/PNG`, `/SVG` and `/PS`; `PGQCOL` returns 0 and 271; an image with `PGSCIR (16, 335)` uses none above 271. Implement it. Commit as `colours: add 64 spare color indices above those of images`.

- [ ] **Step 2: `KPG1_PLCIP`.** The test calls it with `/PNG` open: a palette color gives its pen; `#ffbb12` gives 272 and `PGQCR( 272 )` returns that color to within 1/255; asked again it gives 272; another color gives 273; the 65th color gives the nearest in the palette, as now. An exact match in the palette comes first, then a spare pen that has the color, then a new spare pen, then the nearest. If the answer to `SPARE COLORS` is `?`, it does what it does now. A device with two pens is treated as now.

- [ ] **Step 3: `KPG1_GDPUT`.** In the copy that it saves, `Colour` is cleared for each element that has a pen above what `PGQCOL` returns. Get the list of elements from AST's documentation of `Colour(element)` (SUN/210), with the forms for a single axis. The Plot that the caller has does not change. Find the other places that write a Plot into AGI (`rg -n "'AST_PLOT'"` in `libraries` and `applications`) and treat them in the same way if they do not call `KPG1_GDPUT`. Test: a Plot with `Colour(border)` 272 and `Colour(title)` 2 comes back with the first unset and the second 2.

- [ ] **Step 4: `#ffbb12` on the command line.** In `KPG1_ASSET`, for the text that is given for the parameter itself and not for the contents of a file, a `#` that is followed by exactly six hexadecimal digits, and then by the end or a character that is neither a letter nor a digit, stands for a color. `@` already does this in every place. Any other `#` starts a comment as now, and so does every `#` in a style file. Read `KPG1_GTGRP`, `GRP_GROUP` and `GRP_GRPEX` first to find where the text can be told from a file's contents. The value that is saved for the parameter is what the user typed. Test: `style="colour(border)=#ffbb12"`, the same in a list with other settings and after `^file,`, `#ffbb12` in a style file, which stays a comment, and `# note` in a list.

- [ ] **Step 5: With KAPPA**, in `filedevice_test.py`: `display` with `style="colour(border)=#ffbb12"` has that color in the file on `pdf_l`, `svg_l`, `png` and `pscol_l`. On `apdf_l`, `display` with one new color and `contour` with another keep both, and a third command that uses the saved Plot draws nothing in the wrong color.

- [ ] **Step 6: Build** the components, run their tests, and commit as `kaplibs: draw colors that are not in the palette exactly`, `kaplibs: accept #rrggbb in a style on the command line` and `kappa: test exact colors`.

---

### Task 7: Proof

**Files:**
- Modify: `$S/compare.py`, `applications/kappa/kappa.news`, `libraries/agi/agi.news`, `libraries/kaplibs/kaplibs.news`, `thirdparty/giza/UPSTREAM.md`, `$S/linux/README.md`
- Create: `$S/stage2-report.md`

- [ ] **Step 1: Compare by eye.** `compare.py` also runs one script (`display`, `contour`, `listshow`, and a panel cleared and drawn again) on `apscol_l`, `apdf_l` and `asvg_l`, and shows the three pages side by side, the last two on white and on a colored background. Look at every one.

- [ ] **Step 2: Run everything once more from a clean build** of Giza, AGI, KAPLIBS and KAPPA: Giza's suite in both configurations, `make check` in `libraries/agi` and `libraries/kaplibs`, `filedevice_test.py`, `check-links.sh`, `ruff`, `mypy`. Check that nothing new is in `~/adam` or `~/agi_*`.

- [ ] **Step 3: Write the news** in the style of each file: the four devices, that rerunning a script without `gdclear` adds to the plot, that erased areas in PDF and SVG are transparent, that colors outside the palette are now exact, that `#ffbb12` works on the command line and not in a style file, and that a plot that cannot be written gives an error.

- [ ] **Step 4: Bring `UPSTREAM.md` up to date**, with the hash of every new Giza commit, and the Linux steps with what is new to test there.

- [ ] **Step 5: Commit** as `agi, kaplibs, kappa: describe the accumulating PDF and SVG devices in the news`. The report has the commits, the sizes and times of Task 4, what differs between the three pages, and a reminder that `starlink` in the Giza fork has to be pushed before the branch.
