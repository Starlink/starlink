# Giza File Devices Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** KAPPA writes PostScript, EPS, PDF, SVG and PNG files through Giza, one command per file, with the page layout that Pearson's PGPLOT gives now.

**Architecture:** Giza gains a "PGPLOT page style", in which print devices draw on a Cairo recording surface at 1000 units per inch and each finished page is painted onto the file with that device's own scale and rotation.
Giza then becomes the component `thirdparty/giza`, supplies `pgplot_link` and `pgplot_link_adam`, and replaces Pearson's PGPLOT, which moves to `libraries/obsolete/pgplot`.
Applications change only by relinking, apart from AGP's device table and one `gdset` message.

**Tech Stack:** C99 and Fortran 90 (Giza), Cairo, autotools, Fortran 77 (AGI, KAPPA), Python 3 standard library (tests), Ghostscript, Poppler, librsvg.

**Spec:** `docs/superpowers/specs/2026-12-26-graphics-on-giza-design.md`, stage 1 of "Order of work" and steps 1 to 3 of "Working with Giza".

This is the first of five plans for project 1.
Saved drawings, accumulating PDF and SVG files, holes in PDF and SVG, and exact colors are stage 2; windows are stage 3; checking the programs other than KAPPA, PAMELA's move to AGI, bundled Cairo, and Hershey symbols 850 and 901 are stage 4; documentation is stage 5.
Two items from the design's list for Giza are left out because nothing needs them now: a resolution setting for a caller's own Cairo surface, which only the prototype used, and PGPLOT's rarely used `PGPLOT_PS_EOF`, `_MARKERS`, `_DRAW_BBOX` and `_VERBOSE_TEXT` settings and `PGPLOT_IDENT`.
**From Task 8 until stage 3, no window device works on the branch.**

## Global Constraints

- Never push, and never post to GitHub. Only the maintainer does either.
- Never write to `/Users/timj/star-gnu`. It is the reference for Pearson's PGPLOT.
- Paths used below: `G=/Users/timj/work/starlink/scratch/giza/src` (Giza clone, branch `starlink`), `W=/Users/timj/work/starlink/scratch/graphics` (git worktree of branch `graphics-giza`), `P=/Users/timj/star-giz` (private prefix, the same length as `/Users/timj/star-gnu` so that paths inside binaries can be patched).
- The Bash tool runs zsh: unquoted variables are not split into words, and unmatched globs are errors.
- Commits end with `Co-Authored-By: Claude Opus 5.6 <noreply@anthropic.com>` and nothing else. Corrections to an earlier commit use `git commit --fixup`.
- Each Giza task is one self-contained commit that could be offered upstream alone. When it changes `configure.ac` or a `Makefile.am`, run `autoreconf -fi` and commit the generated files separately as `build: regenerate`.
- Giza's default behavior does not change: its existing tests pass in the default configuration after every task, except where a task names the test it changes.
- Giza gains no dependency beyond Cairo.
- Comments describe the code as it is, not its history, this plan, or earlier mistakes.
- When a rule comes from PGPLOT, port it from `thirdparty/caltech/pgplot`; do not approximate it.
- Prose files have one sentence per line, in American English. Python passes `ruff check` and `mypy --strict`.
- Print devices report 1000 units to the inch. `png` and `tpng` stay at 850 by 680 pixels and 85 pixels to the inch.
- Print pages: color 0 is white and color 1 is black. The PDF and SVG page is PGPLOT's plotting area, 10.5 by 7.8 inches by default, with no margin.

## Review Focus

1. **A large image.** `PGCONT` on a 3000 by 3000 array crashes Giza now (checked: segmentation fault, because the data are copied to the stack). It must draw the contours. Test in Task 2.
2. **An output file that cannot be written**, such as one in a directory that does not exist. The command must fail when it opens the device, with a message naming the file. Tests in Tasks 4 and 11.
3. **A device that is opened and closed with nothing drawn**, as `gdclear` does. The file must be a valid document with one blank page. Tests in Tasks 4 and 11.
4. **Awkward file names**: spaces, dots in directory names, quotes, upper and lower case types. Test in Task 3.
5. **A font that the machine lacks**, chosen with `PGPLOT_PS_FONT`. Another font must be used, the text must stay text, and the command must succeed. Test in Task 7.

## Files

| File | Responsibility |
|---|---|
| Giza `configure.ac` | `--without-x`, `--disable-cocoa`, `--enable-pgplot-pages` |
| Giza `src/giza-contour-trace.c`, `-private.h` (new) | Joins contour pieces into continuous lines |
| Giza `src/giza-device-names.c`, `-private.h` (new) | Reads a device string, and holds the table of device names |
| Giza `src/giza-page.c`, `-private.h` (new) | Page style, page geometry, painting a finished page on its file |
| Giza `src/giza-driver-{ps,pdf,svg,png}.c` | Use the page code in PGPLOT style |
| Giza `src/giza-colour-index.c`, `giza-render.c`, `giza-fill.c` | Gray output and transparent color 0 |
| Giza `src/giza-set-font.c` | `PGPLOT_PS_FONT` |
| Giza `test/C/check.h` (new) | `CHECK`, `slurp`, `count` for the new tests |
| `thirdparty/giza/` (new) | Component wrapper, link scripts, `UPSTREAM.md`, submodule `giza` |
| `libraries/agi/agp/pgnames.txt`, `agp1_fndty.f` | New and removed device names |
| `libraries/agi/agpdevices_test.f` (new) | Tests for the device table |
| `applications/kappa/filedevice_test.py`, `filedevice_baseline.json` (new) | KAPPA run on every file device |
| `/Users/timj/work/starlink/scratch/giza/{make-prefix,build-component}.sh`, `compare.py` | Local helpers, not committed |

---

### Task 1: Build Giza without X11 or Cocoa

**Files:**
- Create: `$G` (clone), `test/C/check.h`, `test/C/test-no-window-device.c`
- Modify: `configure.ac`, `src/giza-driver-xw-private.h:24`, `src/giza-io.c` (`_giza_default_device`, `_giza_prompt_for_device`), `test/C/Makefile.am`

**Interfaces:**
- Produces: configure options `--without-x` and `--disable-cocoa`; the macro `GIZA_NO_X11`, defined through `X11_CFLAGS`.
- Produces: `test/C/check.h` with `static int failures;`, `CHECK(condition)` (prints file, line and condition, and adds to `failures`), `static char *slurp (const char *path)` (whole file as a string, `NULL` if unreadable) and `static int count (const char *text, const char *word)`. Each new test's `main` returns `failures`.

- [ ] **Step 1: Make the clone**

```bash
G=/Users/timj/work/starlink/scratch/giza/src
git clone https://github.com/danieljprice/giza.git $G
git -C $G fetch origin pull/138/head
git -C $G checkout -b starlink FETCH_HEAD
git -C $G am /Users/timj/work/starlink/scratch/giza/0001-fix-measure-giza_get_viewport-from-the-bottom-left-i.patch
```

If `git -C $G log --oneline -10` already shows "measure giza_get_viewport from the bottom left", the maintainer has added the fix to the pull request; leave out the `git am`.

- [ ] **Step 2: Record the starting point**

Run: `cd $G && ./configure --prefix=$G/inst FC=gfortran && make -j8 && make check 2>&1 | rg "^# (TOTAL|PASS|FAIL|ERROR)"`
Expected: `# FAIL: 0` and `# ERROR: 0` for both test directories. Note the totals.

- [ ] **Step 3: Write the failing test** in `test/C/test-no-window-device.c`, added to `auto_ctests`

```c
#ifndef GIZA_NO_X11
  return 77;                                   /* automake's "skipped" */
#else
  CHECK (giza_open_device ("/xw", "t") <= 0);
  CHECK (giza_open_device ("/null", "t") > 0); /* a failed open leaves giza usable */
  giza_close_device ();
  return failures;
#endif
```

- [ ] **Step 4: Run it to see it fail**

Run: `cd $G && autoreconf -fi && ./configure --without-x --disable-cocoa --prefix=$G/inst FC=gfortran && make -j8 && make -C test/C check TESTS=test-no-window-device; otool -L src/.libs/libgiza.dylib | rg "X11|Cocoa"`
Expected: the test reports SKIP, and `otool` lists libX11 and Cocoa, because the options are not known yet.

- [ ] **Step 5: Add the options in `configure.ac`**

`AC_ARG_WITH([x])` and `AC_ARG_ENABLE([cocoa])`, both on by default.
`--without-x` skips the X11 and Cairo Xlib checks, and sets `HAVE_X11=no`, `HAVE_CAIRO_XLIB=no`, `X11_LIBS=` and `X11_CFLAGS=-DGIZA_NO_X11`.
`--disable-cocoa` sets `HAVE_OSXCOCOA=no` with empty `OSXCOCOA_CFLAGS` and `OSXCOCOA_LIBS`.
The guard at `giza-driver-xw-private.h:24` becomes `#if defined (CAIRO_HAS_XLIB_SURFACE) && !defined (GIZA_NO_X11)`.
`_giza_default_device` returns the X11 device if it is built, otherwise Cocoa if that is built, otherwise `GIZA_DEVICE_NULL`, and the prompt names whichever it is.

- [ ] **Step 6: Run both configurations**

Run Step 4's command again, then a clean default build as in Step 2.
Expected: without X11, the new test passes and `otool` prints nothing; in the default build the totals match Step 2 plus one skipped test.

- [ ] **Step 7: Commit**

```bash
git add configure.ac src test && git commit -m "configure: add --without-x and --disable-cocoa"
```

---

### Task 2: Draw contours as continuous lines

**Files:**
- Create: `src/giza-contour-trace.c`, `src/giza-contour-trace-private.h`, `test/C/test-contour-lines.c`, `test/F90/test-pgcont-large.f90`
- Modify: `src/giza-contour.c` (`giza_contour`, `giza_contour_blanked`, `giza_contour_labelled`, `giza_contour_float`), `src/giza-histogram.c:162,231`, `src/Makefile.am`, `test/C/Makefile.am`, `test/F90/Makefile.am`

**Interfaces:**
- Produces:

```c
typedef struct giza_trace giza_trace_t;
giza_trace_t *_giza_trace_new (int sizex, int sizey);
/* key1 and key2 identify the grid point or triangle side that each end lies on */
int  _giza_trace_add (giza_trace_t *t, long key1, double x1, double y1,
                      long key2, double x2, double y2);
void _giza_trace_stroke (giza_trace_t *t, cairo_t *context); /* one path per line, then empties t */
void _giza_trace_free (giza_trace_t *t);
```

- [ ] **Step 1: Write the failing tests**

`test-contour-lines.c` contours a 201 by 201 array on `/svg` and counts `<path` in the file:

```c
/* one circular contour of a Gaussian */
CHECK (count (svg, "<path") - count (empty_svg, "<path") == 1);
CHECK (count (svg, " Z") >= 1);                       /* a closed contour is a closed path */
/* the same at level -0.5 of the negated Gaussian, with ncont > 0 */
CHECK (count (negative_svg, "stroke-dasharray") == 1);
/* two separate Gaussians at one level */
CHECK (count (two_svg, "<path") - count (empty_svg, "<path") == 2);
/* a level that passes exactly through a column of grid points: data = i, level 100 */
CHECK (count (ramp_svg, "<path") - count (empty_svg, "<path") == 1);
/* giza_contour_blanked with a blanked column through the center gives open lines, not closed ones */
CHECK (count (blanked_svg, " Z") == count (empty_svg, " Z"));
```

`test-pgcont-large.f90` calls `PGCONT` and `PGCONB` with a 3000 by 3000 allocatable array on `/PDF` and reaches the end of the program.

- [ ] **Step 2: Run them to see them fail**

Run: `make -C test/C check TESTS=test-contour-lines; make -C test/F90 check TESTS=test-pgcont-large`
Expected: both FAIL, the second with a segmentation fault.

- [ ] **Step 3: Implement the tracing**

Joining goes by key, not by comparing coordinates, because neighboring cells calculate a shared crossing point in a different order and can differ in the last bit.
With `v` a grid point's index `j*sizex + i`, the keys are `4*v` for the grid point itself, `4*v+1` for the side to its right, `4*v+2` for the side above it, and `4*v+3` for the center of the cell to its upper right.
The four half-diagonals of a cell come after all of those: `4*sizex*sizey + 4*v + corner`, with `corner` 0 to 3 as in `im` and `jm`.
A piece with the same key at both ends, or with the same two keys as an earlier piece, is dropped, because neighboring triangles both report a contour that runs along their shared side.
`_giza_trace_stroke` starts from the points that an odd number of pieces use, follows each line to its other end, then does the remaining closed ones with `cairo_close_path`, and strokes each line separately so that dashes run along it.
A hash table from key to pieces keeps this linear in the number of pieces.

`giza_contour` and `giza_contour_blanked` loop over levels on the outside and strokes once for each level.
With `ncont > 0`, negative levels use `GIZA_LS_SHORT_DASH`, which is PGPLOT's rule, and the line style is restored afterwards.
`giza_contour_labelled` places its labels along traced lines, with its spacing arguments unchanged.

- [ ] **Step 4: Move the copies off the stack**

`giza_contour_float` and the two histogram functions allocate their double copies with `malloc`, and report an error and return if that fails.

- [ ] **Step 5: Run all tests**

Run: `make check 2>&1 | rg "^# (FAIL|ERROR)|^FAIL"`
Expected: no failures. `test-cpgconb` and `test-cpgconl` still pass.

- [ ] **Step 6: Commit**

```bash
git add src test && git commit -m "contour: draw each contour as one line, and dash negative ones"
```

---

### Task 3: PGPLOT's device names

**Files:**
- Create: `src/giza-device-names.c`, `src/giza-device-names-private.h`, `test/C/test-device-names.c`, `test/F90/test-pgbeg.f90`
- Modify: `src/giza-drivers.c` (`giza_open_device_size`, `giza_query_device`; remove `_giza_split_device_string` and `_giza_device_to_int`), `src/giza-io.c`, `src/giza-private.h`, `src/giza-driver-svg.c`, `src/giza-pgplot.f90` (`PGBEG`, `PGQINF`), `src/giza-cpgplot.c` (`cpgbeg`, `cpgqinf`), the three `Makefile.am`

**Interfaces:**
- Produces:

```c
typedef struct {
  const char *name;   /* upper case, no slash, e.g. "VCPS" */
  int type;           /* GIZA_DEVICE_... */
  int mono;           /* 1 for PS and VPS */
  int transparent;    /* 1 for TPNG */
} giza_device_kind_t;

typedef struct {
  char file[GIZA_MAX_DEVSTRING];   /* "" if none was given */
  const giza_device_kind_t *kind;  /* NULL unless the status is 0 */
  int append;
} giza_device_spec_t;

#define GIZA_DEVSPEC_UNKNOWN   1
#define GIZA_DEVSPEC_AMBIGUOUS 2
#define GIZA_DEVSPEC_NO_TYPE   3
int _giza_parse_device (const char *text, giza_device_spec_t *spec); /* 0 if understood */
```

- Produces: `GIZA_DEVICE_VSVG`; `Dev[id].kind` (`const giza_device_kind_t *`) and `Dev[id].append`; the `giza_query_device` item `"pgplot type"`, which returns `kind->name`.

- [ ] **Step 1: Write the failing tests**

`test-device-names.c` checks file, name, append and status for each of these:

```c
{ "x.ps/VCPS",              "x.ps",              "VCPS", 0, 0 },
{ "x.ps/vcps/APPEND",       "x.ps",              "VCPS", 1, 0 },
{ "/ps",                    "",                  "PS",   0, 0 },
{ "/VCP",                   "",                  "VCPS", 0, 0 },
{ "/P",                     "",                  NULL,   0, GIZA_DEVSPEC_AMBIGUOUS },
{ "x/GIF",                  "x",                 NULL,   0, GIZA_DEVSPEC_UNKNOWN },
{ "/APPEND",                "",                  NULL,   1, GIZA_DEVSPEC_NO_TYPE },
{ "out.v2/my plot.ps/cps",  "out.v2/my plot.ps", "CPS",  0, 0 },
{ "\"a/b.ps\"/PS",          "a/b.ps",            "PS",   0, 0 },
{ "dir/plot.svg",           "dir/plot.svg",      "SVG",  0, 0 },
{ "  x.png/tpng  ",         "x.png",             "TPNG", 0, 0 },
```

`test-pgbeg.f90`:

```fortran
if (PGBEG(0,'a.ps/VCPS',1,1) /= 1) nfail = nfail + 1
if (PGBEG(0,'b.ps/VCPS/APPEND',1,1) /= 1) nfail = nfail + 1   ! closes a.ps first
call PGQINF('TYPE', text, n);     if (text(1:n) /= 'VCPS') nfail = nfail + 1
call PGQINF('DEV/TYPE', text, n); if (text(1:n) /= 'b.ps/VCPS') nfail = nfail + 1
call PGQINF('HARDCOPY', text, n); if (text(1:n) /= 'YES') nfail = nfail + 1
call PGEND
if (PGBEG(0,'a/NOSUCH',1,1) == 1) nfail = nfail + 1
```

- [ ] **Step 2: Run them to see them fail**

Run: `make -C test/C check TESTS=test-device-names; make -C test/F90 check TESTS=test-pgbeg`
Expected: the first does not compile, and the second FAILS.

- [ ] **Step 3: Implement `_giza_parse_device`**

The rules are those of `src/grpars.f` and `src/grdtyp.f` in Pearson's PGPLOT: trailing `/APPEND` first, then the type after the last `/`, an exact name before an abbreviation, and quotes removed from the file name.
Names that share type, `mono` and `transparent` do not make an abbreviation ambiguous.
If the text after the last `/` is not a type, Giza's existing rule applies: the file extension gives the type, and the file name is kept whole.
The table has every name `_giza_device_to_int` accepts now, plus `VCPS`, `TPNG` and `VSVG`.
The error for an unknown or ambiguous type names the text that was given.

- [ ] **Step 4: Use it when opening and asking about devices**

File devices ignore `append`.
`giza_query_device ("type", ...)` still returns the form `/ps`, and only `PGQINF` and `cpgqinf` use `"pgplot type"`, for the items `TYPE` and `DEV/TYPE`.
`PGBEG` and `cpgbeg` close every open device first, then return 1 on success and the value from `PGOPEN` otherwise, as `pgbeg.f` does.

- [ ] **Step 5: Run all tests**

Run: `make check 2>&1 | rg "^# (FAIL|ERROR)|^FAIL"`
Expected: no failures.

- [ ] **Step 6: Commit**

```bash
git add src test && git commit -m "devices: accept PGPLOT's device names, abbreviations and /APPEND"
```

---

### Task 4: PGPLOT's pages for PostScript, PDF and SVG

**Files:**
- Create: `src/giza-page.c`, `src/giza-page-private.h`, `test/C/test-page-pgplot.c`
- Modify: `configure.ac`, `src/giza.h`, `src/giza-shared.h`, `src/giza-fortran.F90`, `src/giza-private.h`, `src/giza-driver-ps.c`, `src/giza-driver-pdf.c`, `src/giza-driver-svg.c`, `src/giza-drivers.c`, `src/giza-paper.c`, `src/giza-line-width.c`, `src/giza-line-style.c`, `src/Makefile.am`, `test/C/Makefile.am`

**Interfaces:**
- Consumes: `Dev[id].kind` from Task 3.
- Produces, public in C and in `giza.mod`:

```c
#define GIZA_PAGE_STYLE_GIZA   0
#define GIZA_PAGE_STYLE_PGPLOT 1
int  giza_set_page_style (int style);   /* used by the next device opened; 0 if the style exists */
void giza_get_page_style (int *style);
```

- Produces, private:

```c
typedef struct {
  double width, height;              /* drawing area as the caller sees it, inches */
  double area_width;                 /* PGPLOT_PS_WIDTH, inches */
  double paper_width, paper_height;  /* PostScript only, inches */
  double hoffset, voffset;           /* PostScript only, inches */
  double units_per_inch;             /* 1000, or 85 for PNG */
  double line_unit_mm;               /* thickness of line width 1: 0.127, or 0.25 in Giza style */
  int rotated;                       /* landscape PostScript */
  int full_bbox;                     /* PGPLOT_PS_BBOX=MAX */
} giza_page_t;

void _giza_page_init (giza_page_t *page, const giza_device_kind_t *kind,
                      double width, double height, int units); /* 0, 0, 0 for the default size */
cairo_surface_t *_giza_page_begin (const giza_page_t *page);  /* recording surface */
void _giza_page_paint (const giza_page_t *page, cairo_surface_t *drawing, cairo_surface_t *file);
void _giza_page_filename (const char *name, int page_number, char *out, int len);
```

- Produces: `Dev[id].page` (`giza_page_t`), `Dev[id].file` (the file's surface), and the configure option `--enable-pgplot-pages`, which sets the style used before any call to `giza_set_page_style`.

- [ ] **Step 1: Write the failing test** `test-page-pgplot.c`, all in PGPLOT style and through `cpgplot.h`

`corner_box` draws the outline of the 1 inch square at the lower left of the page, and `full_box` the outline of the whole page.
Each expected box comes from the formula in `psdriv.f`, and is met to within 1 point on each side.

```c
CHECK (bbox_is (corner_box ("c.ps/CPS"),  514, 18, 587, 91));    /* landscape is rotated */
CHECK (bbox_is (corner_box ("c.ps/VCPS"),  25, 18,  98, 91));
CHECK (bbox_is (full_box ("f.ps/CPS"),     25, 18, 587, 775));
/* PGPLOT_PS_WIDTH=4000 HEIGHT=5000 HOFFSET=1000 VOFFSET=2000 */
CHECK (bbox_is (full_box ("s.ps/CPS"),     72, 144, 361, 505));
/* PGPLOT_PS_BBOX=MAX, exact */
CHECK (count (slurp (corner_box ("m.ps/CPS")), "%%BoundingBox: 25 18 587 774") == 1);

CHECK (strncmp (ps, "%!PS-Adobe-3.0 EPSF-3.0", 23) == 0);
CHECK (count (landscape_ps, "%%Orientation: Landscape") == 1);
CHECK (count (portrait_ps, "%%Orientation: Portrait") == 1);
CHECK (count (three_page_ps, "%%Pages: 3") == 1);

/* a horizontal line of width 40 is 0.2 inches, 14.4 points, thick */
CHECK (abs (bbox_thickness ("w.ps/VCPS") - 14) <= 1);

cpgqvsz (1, &x1, &x2, &y1, &y2);  CHECK (near (x2 - x1, 10.5) && near (y2 - y1, 7.8));
cpgqvsz (3, &x1, &x2, &y1, &y2);  CHECK (near (x2 - x1, 10500) && near (y2 - y1, 7800));
CHECK (count (svg, "viewBox=\"0 0 756 561.6\"") == 1);            /* /SVG  */
CHECK (count (vsvg, "viewBox=\"0 0 561.6 756\"") == 1);           /* /VSVG */

/* names: defaults, a name without an extension, and later pages */
CHECK (exists ("pgplot.ps") && exists ("pgplot.pdf") && exists ("pgplot.svg"));
CHECK (exists ("plain") && !exists ("plain.pdf"));                /* "plain/PDF" */
CHECK (exists ("s.svg") && exists ("s.svg_2") && !exists ("s.svg_1"));

/* a file that cannot be written */
int first = cpgopen ("ok.ps/CPS");
CHECK (cpgopen ("no/such/dir/x.ps/CPS") <= 0);
cpgqid (&now);  CHECK (now == first);

/* nothing drawn */
CHECK (count (empty_ps, "%%Pages: 1") == 1 && bbox_is_numeric (empty_ps));

/* two devices at once: each keeps its own page */
CHECK (interleaved_boxes_match ("i.ps/CPS", "i.ps2/VCPS"));

CHECK (giza_set_page_style (7) != 0);
```

- [ ] **Step 2: Run it to see it fail**

Run: `make -C test/C check TESTS=test-page-pgplot`
Expected: it does not compile, because `giza_set_page_style` is not declared.

- [ ] **Step 3: Implement `_giza_page_init`**

Defaults in inches: area width 7.8, area height 10.5, horizontal offset 0.35, vertical offset 0.25, on paper 8.5 by 11.
`PGPLOT_PS_WIDTH`, `_HEIGHT`, `_HOFFSET` and `_VOFFSET` are whole numbers of thousandths of an inch; a width or height that is not positive is ignored.
The width and height apply to PDF and SVG too, and the offsets do not.
The paper grows if the offset plus the area is larger than it.
A landscape page is the area turned on its side, so its `width` is the area's height.
An explicit size, or `PGPAP` before anything is drawn, changes `width` and `height` only.

- [ ] **Step 4: Implement the drawing and painting**

`Dev[id].surface` is the recording surface, `Dev[id].width` and `height` are thousandths of an inch, `deviceUnitsPermm` is 1000/25.4 and `deviceUnitsPerPixel` is 1.
At a new page and at close, the drawing is painted on the file and replaced by an empty one.
With `S = 72/1000`, the matrix from drawing to file is

```c
/* rotated */
cairo_matrix_init (&m, 0, -S, S, 0,
                   72 * (page->hoffset + page->area_width - page->height),
                   72 * (page->paper_height - page->voffset));
/* PostScript, not rotated */
cairo_matrix_init (&m, S, 0, 0, S, 72 * page->hoffset,
                   72 * (page->paper_height - page->voffset - page->height));
/* PDF and SVG */
cairo_matrix_init (&m, S, 0, 0, S, 0, 0);
```

PostScript files always use `cairo_ps_surface_set_eps`, add `%%Orientation` with `cairo_ps_surface_dsc_comment`, and with `full_bbox` add their own `%%BoundingBox`, which Cairo then uses in place of its own: `NINT` of `hoffset`, `voffset`, `area_width + hoffset` and area height plus `voffset`, in points.

- [ ] **Step 5: Implement opening, names and closing**

Opening checks that the file can be written, by opening it for writing, and reports the file name if it cannot; the Cairo surface is made when the first page is painted, so that `PGPAP` can still change the size.
Closing without drawing paints one blank page.
Names are used as given, the default is `pgplot` plus the extension, and page `n` of an SVG file after the first is `<name>_<n>`, which is the rule in `pndriv.c`.
`/EPS`, which PGPLOT does not have, behaves as in Giza style.
Line widths and the dots in line styles use `Dev[id].page.line_unit_mm` in place of the constant 0.25.

- [ ] **Step 6: Run the tests in both configurations**

Run: `make check 2>&1 | rg "^# (FAIL|ERROR)|^FAIL"`, then `./configure --enable-pgplot-pages --without-x --disable-cocoa --prefix=$G/inst FC=gfortran && make -j8 && make -C test/C check TESTS=test-page-pgplot`
Expected: no failures in the default configuration, and PASS in the second. Giza's older tests are only required to pass in the default configuration.

- [ ] **Step 7: Check that text and images survive the recording**

Run: with a PDF from `test/F90/test-2D` in PGPLOT style, `pdftotext` and `pdfimages -list`, and `pdfinfo` on a PDF of three pages.
Expected: the axis label is in the text, there is one image with the array's own width and height, and `Pages: 3`.

- [ ] **Step 8: Commit**

```bash
git add configure.ac src test && git commit -m "pages: add PGPLOT's page layout as an option"
```

---

### Task 5: PGPLOT's PNG devices

**Files:**
- Create: `test/C/test-png-pgplot.c`
- Modify: `src/giza-driver-png.c`, `src/giza-page.c`, `src/giza-colour-index.c:64`, `src/giza-render.c:246,431,694`, `src/giza-draw-background.c`, `test/C/Makefile.am`

**Interfaces:**
- Consumes: `giza_set_page_style`, `_giza_page_filename`, `Dev[id].kind->transparent`.
- Produces: `void _giza_set_source (int ci)`, the only place that turns a color number into a Cairo source for lines, shapes and text.

- [ ] **Step 1: Write the failing test**, reading the files back with `cairo_image_surface_create_from_png`

```c
CHECK (width == 850 && height == 680);                         /* "/PNG" and "/TPNG" */
CHECK (exists ("pgplot.png"));
CHECK (exists ("p.png") && exists ("p.png_2"));                /* two pages */
/* PGPLOT_PNG_WIDTH=400, PGPLOT_PNG_HEIGHT=300 */
CHECK (small_width == 400 && small_height == 300);
cpgqvsz (3, &x1, &x2, &y1, &y2); /* still 85 dots to the inch: */
cpgqvsz (1, &u1, &u2, &v1, &v2); CHECK (near ((x2 - x1) / (u2 - u1), 85));

/* on /PNG the background is black, and a line of width 1 is one full pixel */
CHECK (pixel (png, 5, 5) == 0xff000000);
CHECK (pixel (png, line_x, line_y) == 0xffffffff);

/* on /TPNG a color 0 box over a filled red one leaves nothing */
CHECK (pixel (tpng, 5, 5) >> 24 == 0);
CHECK (pixel (tpng, in_red_x, in_red_y) == 0xffff0000);
CHECK (pixel (tpng, in_hole_x, in_hole_y) >> 24 == 0);
/* and so does a color 0 pixel in an image drawn over it with cpgpixl */
CHECK (pixel (tpng, in_blank_pixel_x, in_blank_pixel_y) >> 24 == 0);
```

- [ ] **Step 2: Run it to see it fail**

Run: `make -C test/C check TESTS=test-png-pgplot`
Expected: FAIL, first on the size.

- [ ] **Step 3: Implement**

A PNG page is drawn directly, with no recording surface.
In PGPLOT style it has 85 units to the inch, and line width 1 is the larger of 0.127 mm and one pixel.
On a transparent device, color 0 is painted as fully transparent with `CAIRO_OPERATOR_SOURCE`, images use that operator too, and the background is not painted.
Every other device keeps `CAIRO_OPERATOR_OVER`.

- [ ] **Step 4: Run all tests**

Run: `make check 2>&1 | rg "^# (FAIL|ERROR)|^FAIL"`
Expected: no failures.

- [ ] **Step 5: Commit**

```bash
git add src test && git commit -m "png: add PGPLOT's page size and its transparent device"
```

---

### Task 6: Print colors and monochrome PostScript

**Files:**
- Create: `test/C/test-print-colours.c`
- Modify: `src/giza-colour-index.c`, `src/giza-render.c`, `src/giza-fill.c:151,157`, `src/giza-colour-palette.c`, `src/giza-pgplot.f90` (`PGOPEN`), `src/giza-cpgplot.c` (`cpgopen`), `test/C/Makefile.am`

**Interfaces:**
- Consumes: `_giza_set_source` (Task 5), `Dev[id].kind->mono`, `giza_get_page_style`.
- Produces: `void _giza_output_rgb (double *red, double *green, double *blue)`, which every color passes through on its way to Cairo.

- [ ] **Step 1: Write the failing test**

```c
/* after cpgopen on CPS, PDF and SVG */
cpgqcr (0, &r, &g, &b);  CHECK (r == 1 && g == 1 && b == 1);
cpgqcr (1, &r, &g, &b);  CHECK (r == 0 && g == 0 && b == 0);
cpgqcr (2, &r, &g, &b);  CHECK (r == 1 && g == 0 && b == 0);
/* on PNG */
cpgqcr (0, &r, &g, &b);  CHECK (r == 0 && g == 0 && b == 0);

/* on /PS, before any color is set: 0 white, 1 to 13 black, then two grays */
cpgqcr (7, &r, &g, &b);   CHECK (r == 0 && g == 0 && b == 0);
cpgqcr (14, &r, &g, &b);  CHECK (near (r, 0.33) && near (g, 0.33));
cpgqcr (15, &r, &g, &b);  CHECK (near (r, 0.67));

/* a pen set to a color is read back unchanged but drawn as 0.30R + 0.59G + 0.11B */
cpgscr (20, 1, 0, 0);  cpgqcr (20, &r, &g, &b);  CHECK (r == 1 && g == 0);
CHECK (rendered_gray ("m.ps", BOX_IN_PEN_20)      == 77);    /* 0.30 * 255, within 1 */
CHECK (rendered_gray ("m.ps", CPGPIXL_OF_PEN_20)  == 77);
CHECK (rendered_gray ("m.ps", CPGIMAG_RED_TABLE)  == 77);
/* PGPLOT_PS_COLOR set: /PS is in color */
CHECK (rendered_red ("c.ps", BOX_IN_PEN_20) == 255);
```

`rendered_gray` runs `gs -q -dSAFER -dBATCH -dNOPAUSE -sDEVICE=png16m -r72` and reads one pixel; the test returns 77 (skipped) if `gs` is not found.

- [ ] **Step 2: Run it to see it fail**

Run: `make -C test/C check TESTS=test-print-colours`
Expected: FAIL at the first check that uses `cpgopen` on a print device in PGPLOT style, or at `/PS`.

- [ ] **Step 3: Implement**

`PGOPEN` and `cpgopen` set colors by one shared C function, `void _giza_init_pgplot_colours (void)`, so the two interfaces cannot differ.
The conversion to gray is applied when drawing, and never to the stored color.
It applies only in PGPLOT style: in Giza style `/ps` stays in color.

- [ ] **Step 4: Run all tests**

Run: `make check 2>&1 | rg "^# (FAIL|ERROR)|^FAIL"`
Expected: no failures.

- [ ] **Step 5: Commit**

```bash
git add src test && git commit -m "colours: use print colors on print devices, and gray for /PS"
```

---

### Task 7: `PGPLOT_PS_FONT`

**Files:**
- Create: `test/C/test-ps-font.c`
- Modify: `src/giza-set-font.c` (`_giza_init_font`), `src/giza-set-font-private.h`, `src/giza-text.c` (`_giza_switch_font`), `src/giza-pgplot.f90` (`PGSCF`), `src/giza-cpgplot.c` (`cpgscf`), `test/C/Makefile.am`

**Interfaces:**
- Produces: `void _giza_set_pgplot_font (int number)`, called by `PGSCF`, `cpgscf` and `_giza_switch_font`, which now each have their own list of families.
- Produces: `const char *_giza_print_family (void)`: the family for the current device, or `NULL` to use Giza's own fonts.

- [ ] **Step 1: Write the failing test**, reading `giza_get_font` after each `cpgscf`

```c
/* a device starts in font 1, as in PGPLOT, and not in Giza's default, Times */
CHECK (family_after_open ("f.ps/CPS", NULL) is "Arial");
CHECK (family_after_open ("f.ps/CPS", "Courier") is "Courier");
/* unset, and "no" */
CHECK (family_after ("f.ps/CPS", NULL, 2) is "Times"  &&  family_after ("f.ps/CPS", "no", 1) is "Arial");
/* the first three letters are enough, in either case */
CHECK (family_after ("f.ps/CPS", "hel", 2) is "Helvetica");
CHECK (family_after ("f.pdf/PDF", "COURIER", 1) is "Courier");
CHECK (family_after ("f.svg/SVG", "Times", 1) is "Times");
CHECK (family_after ("f.ps/CPS", "NewCentury", 1) is "New Century Schoolbook");
CHECK (family_after ("f.ps/CPS", "Zapf", 1) is "Zapf Chancery");
/* fonts 1 to 4 are normal, italic, bold, and bold italic, as are \fn \fr \fi \fs in text */
CHECK (style_after ("f.ps/CPS", "Times", 1) is NORMAL, NORMAL);
CHECK (style_after ("f.ps/CPS", "Times", 2) is ITALIC, NORMAL);
CHECK (style_after ("f.ps/CPS", "Times", 3) is NORMAL, BOLD);
CHECK (style_after ("f.ps/CPS", "Times", 4) is ITALIC, BOLD);
/* not for PNG, and not in Giza style */
CHECK (family_after ("f.png/PNG", "Courier", 1) is "Arial");
/* a font this machine does not have still gives text and no error */
CHECK (cpgopen_and_label ("z.pdf/PDF", "Zapf", "Galaxy") == 0);
```

`is` stands for a `strcasecmp` comparison, and `style_after` reads the slant and weight in `Dev[id].Font`.

- [ ] **Step 2: Run it to see it fail**

Run: `make -C test/C check TESTS=test-ps-font`
Expected: FAIL at `"hel"`.

- [ ] **Step 3: Implement**

The name rules are those of `GRPSFF` and the `FONTNAME` table in `psdriv.f`.
With no family chosen, fonts 1 to 4 are Arial, Times, Times italic and the cursive font, as now.
In PGPLOT style, opening a device calls `_giza_set_pgplot_font (1)`, unless `GIZA_FONT` is set, which still wins.

- [ ] **Step 4: Run all tests, and check a PDF by hand**

Run: `make check 2>&1 | rg "^# (FAIL|ERROR)|^FAIL"; pdftotext test/C/z.pdf -`
Expected: no failures, and `Galaxy`.

- [ ] **Step 5: Commit**

```bash
git add src test && git commit -m "fonts: choose the font of print files with PGPLOT_PS_FONT"
```

---

### Task 8: Giza as a Starlink component, and Pearson's PGPLOT retired

**Files:**
- Create: `thirdparty/giza/{bootstrap,configure.ac,Makefile.am,component.xml.in,pgplot_link.in,pgplot_link_adam.in,UPSTREAM.md,.gitignore}`, submodule `thirdparty/giza/giza`
- Create (not committed): `/Users/timj/work/starlink/scratch/giza/make-prefix.sh`, `build-component.sh`
- Move: `thirdparty/caltech/pgplot` to `libraries/obsolete/pgplot`; remove `thirdparty/caltech`
- Modify: `thirdparty/configure.ac:16`, `.gitmodules`, `.gitignore`, `componentset.xml`, `Makefile.dependencies`, `Makefile.in`, and the `STAR_DECLARE_DEPENDENCIES` lines naming `pgplot` in `libraries/agi/configure.ac:32,35`, `libraries/kaplibs/configure.ac:28,29`, `applications/surf/configure.ac:41,42`, `applications/specx/configure.ac:83`, `applications/polmap/configure.ac:29`, `applications/ccdpack/configure.ac:85`, `applications/cursa/configure.ac:44`

**Interfaces:**
- Produces: `pgplot_link [-star]` and `pgplot_link_adam`, `libpgplot`, `libcpgplot`, `libgiza`, `cpgplot.h`, and the component id `giza`.
- Produces: `make-prefix.sh`, which creates `$P`, and `build-component.sh <component directory>...`, which builds and installs components from `$W` into `$P`.

- [ ] **Step 1: Make the worktree** with superpowers:using-git-worktrees, at `$W` on branch `graphics-giza`, without checking out any submodule.

- [ ] **Step 2: Write and run `make-prefix.sh`**

It stops if `$P` exists.
Otherwise it runs `cp -Rc /Users/timj/star-gnu $P`; replaces the bytes `/Users/timj/star-gnu` with `/Users/timj/star-giz` in every file that has them, except where a `-` follows, as in `/Users/timj/star-gnu-tools`; signs each changed Mach-O file with `codesign -f -s -`; points any symbolic link into the old prefix at the new one; and removes the files listed under `<files>` in `$P/manifests/pgplot`, and that manifest, except `grfont.dat` and `rgb.txt`, which `libraries/pgp` also installs.

Run: `rg -l -uu -a '/Users/timj/star-gnu([^-]|$)' $P | wc -l; ls $P/lib | rg '^libc?pgplot'`
Expected: `0`, then nothing.

- [ ] **Step 3: Write `build-component.sh`**

For each argument, with `$P/buildsupport/bin`, `$P/bin` and `/Users/timj/star-gnu-tools/bin` first on `PATH` and `STARLINK=$P`: `./bootstrap`, `./configure --prefix=$P --without-stardocs`, `make`, `make install`, stopping at the first failure and keeping the output in `/Users/timj/work/starlink/scratch/giza/logs/`.

- [ ] **Step 4: Write the failing check**

```bash
print "      INTEGER PGBEG,I\n      I=PGBEG(0,'/PDF',1,1)\n      CALL PGENV(0.,1.,0.,1.,0,0)\n      CALL PGEND\n      IF(I.NE.1) STOP 1\n      END" > t.f
gfortran t.f -L$P/lib $($P/bin/pgplot_link) -o t && ./t && pdfinfo pgplot.pdf | rg "Page size"
```

Expected now: `no such file or directory: /Users/timj/star-giz/bin/pgplot_link`.

- [ ] **Step 5: Add the submodule and the component**

```bash
cd $W
git -c protocol.file.allow=always submodule add -b starlink $G thirdparty/giza/giza
git config -f .gitmodules submodule.thirdparty/giza/giza.url ../giza.git
git config -f .gitmodules --unset submodule.thirdparty/giza/giza.branch
```

`.gitmodules` then has the address the maintainer's fork will have, and this clone's own configuration keeps using `$G`.
When a later task changes Giza, commit there, then update the submodule from `$G` and commit the new version here.

`configure.ac` and `Makefile.am` follow `thirdparty/erfa`, with `AC_INIT(giza, 2.0.2, starlink@jiscmail.ac.uk)`, no call to the submodule's `bootstrap.sh`, and these options for its `configure`: `--prefix=$prefix --without-x --disable-cocoa --enable-pgplot-pages`, plus `--disable-shared` if it was given.
`component.xml.in` has `support="S"`.
`STAR_DECLARE_DEPENDENCIES([link], [chr mers psx])`.
Add `giza` to `AC_CONFIG_SUBDIRS` in `thirdparty/configure.ac`.

- [ ] **Step 6: Write the link scripts**

Both keep the form of the scripts they replace, including the `awk` step that removes duplicates.
`pgplot_link` returns `-lpgplot -lcpgplot -lgiza` and the Cairo, FreeType and Fontconfig libraries that `pkg-config` gives at configure time, accepts `-star` and ignores it, and still rejects other arguments.
`pgplot_link_adam` returns `-lpgppar_adam`, the same libraries, then `psx_link_adam`, `chr_link_adam` and `err_link_adam`.
Neither calls `gwm_link`, `gwm_link_adam` or `starX_link`.

- [ ] **Step 7: Write `UPSTREAM.md`**

One line for each commit on the `starlink` branch after Giza's `main`: what it does, and its status upstream ("in pull request 138", or "not offered yet").

- [ ] **Step 8: Build it and run the check**

Run: `/Users/timj/work/starlink/scratch/giza/build-component.sh thirdparty/giza`, then Step 4's commands.
Expected: `Page size: 756 x 561.6 pts`.
Also run `$P/bin/pgplot_link_adam | rg "gwm|X11"`, expecting nothing, and `$P/bin/pgplot_link -star`, expecting the same output as without `-star`.

- [ ] **Step 9: Commit the component**

```bash
git add .gitmodules thirdparty/giza thirdparty/configure.ac && git commit -m "giza: add as a component that provides the PGPLOT library"
```

- [ ] **Step 10: Retire Pearson's PGPLOT**, following commit `2791728535`

`git mv` the directory; set its new path and `status="obsolete" support="U"` in `component.xml.in`; remove `thirdparty/caltech`, which holds nothing else, from `thirdparty/configure.ac` and from git; change `pgplot` to `giza` in the listed `configure.ac` files, and in `Makefile.dependencies` (31 lines, plus the build rule and `SUPPORTED_COMPONENTS`), `Makefile.in` and `componentset.xml`; and move the `.gitignore` entries.
Leave the files in `applications/obsolete` alone.

- [ ] **Step 11: Check that nothing still built depends on it**

Run: `cd $W && git grep -nE "caltech|MANIFESTS\)/pgplot|\bpgplot_star\b|XaPgplot|tkpgplot|pgxwin_server" -- . ':!libraries/obsolete' ':!applications/obsolete' ':!docs'`
Expected: only text in comments and user documents, which stage 5 corrects. List any that remain in the commit message.

- [ ] **Step 12: Commit**

```bash
git commit -m "pgplot: stop building and move to obsolete directory"
```

---

### Task 9: PDF and SVG device names, and the removed devices

**Files:**
- Create: `libraries/agi/agpdevices_test.f`
- Modify: `libraries/agi/agp/pgnames.txt`, `libraries/agi/agp/agp1_fndty.f`, `libraries/agi/Makefile.am:44-47,92`, `applications/kappa/libkapview/gdset.f:113`

**Interfaces:**
- Consumes: `AGP1_TRANS( PARAM, USPEC, PSPEC, AGINAM, STATUS )`, which exists.
- Produces: the device names `pdf_l`, `pdf_p`, `svg_l` and `svg_p`.

- [ ] **Step 1: Write the failing test** `agpdevices_test.f`, added to `check_PROGRAMS` and `TESTS`, linked with `libagp.la` and `err_link`

It calls `AGP1_TRANS( ' ', name, ... )` for each name and checks both results, ignoring case in the first.

| Name | PGPLOT device | AGI name |
|---|---|---|
| `pdf_l` | `/PDF` | `AGI_PDF` |
| `pdf_p` | `/VPDF` | `AGI_VPDF` |
| `svg_l` | `/SVG` | `AGI_SVG` |
| `svg_p` | `/VSVG` | `AGI_VSVG` |
| `fig.svg/svg` | `fig.svg/SVG` | `AGI_SVG` |
| `ps_l` | `/PS` | `AGI_2701_0` |
| `epsfcol_p` | `/VCPS` | `AGI_2722_0` |
| `tpng` | `/TPNG` | `AGI_TPNG` |

For `gif_l`, `x.gif/GIF`, `hpgl2`, `wd_p`, `xterm` and `tek_4010` it checks that `STATUS` is `SAI__ERROR` and that the message from `ERR_LOAD` contains `png` and `pdf_l`.
For `nosuch` it checks that the message still says `Unknown graphics device`.

- [ ] **Step 2: Run it to see it fail**

Run: `build-component.sh libraries/agi`, then `make -C $W/libraries/agi check TESTS=agpdevices_test`
Expected: FAIL at `pdf_l`.

- [ ] **Step 3: Change the table**

Add four lines to `pgnames.txt` beside the `png` ones, with the values above and descriptions `PDF file, landscape`, `PDF file, portrait`, `SVG file, landscape` and `SVG file, portrait`.
Remove `gif_l`, `gif_p`, `hpgl_l`, `hpgl_p`, `hpgl2`, `xterm`, `wd_l`, `wd_p`, `tek_4010` and `tek_4107`.

- [ ] **Step 4: Report removed devices in `AGP1_FNDTY`**

When nothing matches, compare the name with the removed GNS and PGPLOT names (`GIF`, `VGIF`, `HPGL`, `VHPGL`, `HPGL2`, `WD`, `VWD`, `XTERM`, `TEK4010`, `TEK4100`).
If it is one of them, the message is: `Graphics device '^TYPE' is no longer available. Use 'png', or a PDF device such as 'pdf_l'.`

- [ ] **Step 5: Tell `gdset` users about PDF and SVG files**

`gdset.f:113` prints the output file name only for types containing `PS`; make it do so for `PDF` and `SVG` as well.

- [ ] **Step 6: Run the test**

Run: Step 2's commands. Expected: PASS.

- [ ] **Step 7: Commit**

```bash
git add libraries/agi applications/kappa/libkapview/gdset.f && git commit -m "agp: add PDF and SVG devices and remove those Giza does not have"
```

---

### Task 10: Relink every program that uses native PGPLOT

**Files:**
- Modify, only where a build or the check below fails: the `*_link` scripts and `Makefile.am` files of the components listed in Step 2

**Interfaces:**
- Consumes: `build-component.sh`, `pgplot_link`, `pgplot_link_adam`.
- Produces: a complete `$P` in which no program loads Pearson's PGPLOT.

- [ ] **Step 1: Write the check** as `/Users/timj/work/starlink/scratch/giza/check-links.sh`

For `kappa/kappa_mon`, `kappa/kapview_mon`, `kappa/ndfpack_mon`, `observe`, `pisa/pisa_mon`, `pisa/pisa_mon4`, `polpack/polpack_mon`, `specx`, `surf/surf_mon`, `ccdpack/ccdpack_reg`, `ccdpack/ccdpack_res`, `pamela/pamela_mon` and `polmap/polmap` in `$P/bin`, `otool -L` must list `libpgplot.2.dylib` and none of `libX11`, `libXt`, `libgwm`, `libpgplot_star` and `libpgplot.0`.
`ndfpack_mon` may list `libX11`, because its Tk does.
It also searches every Mach-O file in `$P/bin` and `$P/lib` for `libpgplot_star`, `libpgplot.0` and `libcpgplot.0`.
It names each file that fails and exits with 1 if there are any.

Run it now. Expected: every program fails.

- [ ] **Step 2: Build in this order**

```bash
build-component.sh libraries/agi libraries/kaplibs applications/kappa
build-component.sh applications/{ccdpack,pisa,polpack,surf,specx,polmap,observe,pamela,cursa}
build-component.sh applications/{dipso,echomop}
```

DIPSO, ECHOMOP and `ccdwish` have to build, and need not plot.
If a program picks up `gwm_link` or `starX_link` from its own script, remove it there.
If one fails to link because of a symbol that only Pearson's library had, stop and report the symbol.

- [ ] **Step 3: Run the check**

Expected: no failures.

- [ ] **Step 4: Run one KAPPA command**

```bash
export ADAM_USER=$(mktemp -d) AGI_USER=$ADAM_USER HDS_SCRATCH=$ADAM_USER ADAM_NOPROMPT=1 KAPPA_DIR=$P/bin/kappa
cd $ADAM_USER && $KAPPA_DIR/display in=$KAPPA_DIR/m31 mode=percentiles percentiles="[5,95]" device=pdf_l </dev/null
pdfimages -list pgplot.pdf
```

Expected: `pgplot.pdf` with one image.

- [ ] **Step 5: Commit** each changed component separately, as `<component>: link with Giza`.

---

### Task 11: Run KAPPA on every file device

**Files:**
- Create: `applications/kappa/filedevice_test.py`, `applications/kappa/filedevice_baseline.json`
- Modify: `applications/kappa/Makefile.am:334` (`EXTRA_DIST`)

**Interfaces:**
- Consumes: an installed Starlink, given by `--starlink DIR`.
- Produces: `python3 -I filedevice_test.py --starlink DIR` (runs the tests) and `--record DIR` (writes the baseline from Pearson's PGPLOT).

Each test runs in its own temporary directory with private `ADAM_USER`, `AGI_USER` and `HDS_SCRATCH`, `ADAM_NOPROMPT=1`, `ADAM_EXIT=1` and no `DISPLAY`.
A command fails the test if it exits with an error or takes more than 60 seconds.
The input is `m31.sdf` from KAPPA and a 3000 by 3000 image made with `creframe`.
The tests are not part of `make check`, because they need KAPPA installed.

- [ ] **Step 1: Write the script and record the baseline**

The baseline holds, for each case below that names it, the box from `gs -sDEVICE=bbox` and the image size, from `/Users/timj/star-gnu`.

Run: `python3 -I filedevice_test.py --record /Users/timj/star-gnu`
Expected: a JSON file with a box for every PostScript case. Check that its `ps_l` full-page outline (`picdef` with `outline=yes`) is 25, 18, 587, 775 to within 1 point.

- [ ] **Step 2: Write the tests**

| Test | What it asserts |
|---|---|
| `test_default_names` | `ps_l`, `epsf_l`, `pdf_l`, `svg_l` and `png` write `pgplot.ps`, `.ps`, `.pdf`, `.svg` and `.png` |
| `test_page_sizes` | PDF 756 by 561.6 points and one page (`pdfinfo`), `pdf_p` 561.6 by 756, SVG the same, PNG 850 by 680 |
| `test_ps_layout` | For `ps_l`, `ps_p`, `pscol_l`, `pscol_p`, `epsf_l`, `epsfcol_l`: the outline of the whole page, and of an AGI picture at each corner, is within 1 point of the baseline |
| `test_image_resolution` | `display` of the large image on `ps_l`, `pdf_l` and `svg_l` keeps as many pixels as the baseline |
| `test_only_one_image` | The same plot with a grid and interior labels has exactly one image in PDF and SVG |
| `test_labels_are_text` | `pdftotext` finds `Right ascension` and `Declination` in `pdf_l` |
| `test_monochrome` | `ps_l` rendered by `gs` has no pixel whose red, green and blue differ, and `pscol_l` has some |
| `test_accumulating_eps` | `display` then `contour clear=no` on `aps_l` leave one file with one page and both plots, and its box matches the baseline to 6 points |
| `test_overwriting` | The same two commands on `ps_l` leave only the contours |
| `test_psmerge` | `psmerge -s0.5x0.5 -t100x100` of two EPS files gives the baseline's box to 6 points |
| `test_ps_font` | With `PGPLOT_PS_FONT=Times`, every font `pdffonts` lists for `pdf_l` is a Times or its substitute from `fc-match Times` |
| `test_nothing_drawn` | `gdclear` on `ps_l` and `pdf_l` succeeds, and `gs` and `pdfinfo` read the result as one page |
| `test_unwritable` | `device=no/such/dir/x.ps/ps` exits with an error whose text has the file name |
| `test_removed_device` | `device=gif_l` exits with an error whose text has `png` and `pdf_l` |
| `test_gdnames` | `gdnames` lists the four new names and none of the removed ones |

- [ ] **Step 3: Run them**

Run: `python3 -I filedevice_test.py --starlink /Users/timj/star-giz`
Expected: `OK` with 15 tests.
Fix a failure in the component that causes it, as a `--fixup` commit there; if the fix is in Giza, add a test for it to Giza's suite too, and move the submodule.
Do not widen a tolerance to make a test pass without saying so in the commit message.

- [ ] **Step 4: Check the script**

Run: `ruff check filedevice_test.py && mypy --strict filedevice_test.py`
Expected: no complaints.

- [ ] **Step 5: Commit**

```bash
git add applications/kappa && git commit -m "kappa: add tests of plots on every file device"
```

---

### Task 12: Something to look at

**Files:**
- Create (not committed): `/Users/timj/work/starlink/scratch/giza/compare.py`, and its output in `/Users/timj/work/starlink/scratch/giza/compare/`
- Modify: `thirdparty/giza/UPSTREAM.md`

- [ ] **Step 1: Write `compare.py`**

It runs the same commands from `/Users/timj/star-gnu` and `$P` on `pscol_l`, renders both at 100 dots to the inch, and writes `index.html` with each pair side by side, the file sizes, and links to the PDF and SVG from `$P`.
The plots are: `display` with a key and axes; `contour` over an image on `apscol_l`; `linplot` with a style; `display` with a grid and interior labels; `histogram`; four AGI panels; `lutview`; and `ps_l` in gray.

- [ ] **Step 2: Look at every pair**

List each difference other than fonts and text size, and either fix it or describe it in the report to the maintainer.
File sizes should be near those measured for the design: about 0.38 MB against 0.66 MB for the image, contour and marker plot.

- [ ] **Step 3: Run everything once more from clean**

Run: Giza's `make check` in the default configuration, `check-links.sh`, `agpdevices_test`, and `filedevice_test.py`.
Expected: no failures.

- [ ] **Step 4: Bring `UPSTREAM.md` up to date, commit, and report**

The report gives the path of `index.html`, the differences found, the Giza commits that are ready to be offered, and a reminder that the submodule cannot be fetched by anyone else until the maintainer creates `Starlink/giza` and pushes the `starlink` branch to it.
