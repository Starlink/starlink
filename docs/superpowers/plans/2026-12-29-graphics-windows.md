# Live Windows Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** `display`, `contour`, `listshow` and `cursor`, run one after another on `xwindows` or `xserve`, build up and read one native window on macOS and Linux, with no change to scripts and no X11 in any Starlink program.

**Architecture:** A separate program, `giza-window`, owns the windows and keeps running between commands.
Giza gets a window device that records steps as its PDF and SVG devices do, and sends the new ones to that program through a private socket, in the format that the files already carry.
The program keeps the steps of each window, paints them with Cairo in memory, and shows the picture with SDL3.

**Tech Stack:** C99 (Giza and the window program), Cairo, SDL3 3.2 or later (the window program only), Unix sockets, Fortran 77 (AGI), POSIX shell (`xmake`, `xdestroy`), Python 3 standard library (tests).

**Spec:** `docs/superpowers/specs/2026-12-26-graphics-on-giza-design.md`, stage 3 of "Order of work", with "Window program", "Drawing" and "Device names".
The maintainer has approved the following, which takes precedence:

1. The window program stops one hour after its last window is closed. Until then a closed window keeps its drawing, and the next command that draws there opens it again.
2. New `xmake` and `xdestroy` replace those of GWM, which are no longer installed. GKS programs still open X11 windows through GWM.
3. Tests without a display use SDL's `dummy` driver, as its `offscreen` driver needs OpenGL and does not start on macOS.

PAMELA, SPECX's PDF and SVG entries and the bundled Cairo are stage 4, SUN/95 is stage 5, the StarTcl widget is project 2, and GKS programs are project 3.

## Global Constraints

- Never push, and never post to GitHub. Only the maintainer does either.
- Never write to `/Users/timj/star-gnu`.
- Paths used below: `G=/Users/timj/work/starlink/scratch/giza/src` (Giza clone, branch `starlink`), `W=/Users/timj/work/starlink/scratch/graphics` (git worktree of branch `graphics-giza`), `P=/Users/timj/star-giz` (private prefix), `S=/Users/timj/work/starlink/scratch/giza` (local helpers, not committed).
- Commits that exist when this plan starts are pushed in `G` and `W`. Do not rewrite them: new work goes on top, and corrections to a commit of this plan use `git commit --fixup`.
- Commits end with `Co-Authored-By: Claude Opus 5.6 <noreply@anthropic.com>` and nothing else.
- **No window appears on the maintainer's screen.** Every test and every trial sets `SDL_VIDEO_DRIVER=dummy` and its own `GIZA_WINDOW_DIR`. Only the maintainer runs `giza-window` on a real display.
- **Every program that is started is stopped again**, by its process id, also when a test fails. Nobody runs `pkill` or `killall`.
- Any program that draws extreme sizes or more than 50,000 marks runs under `$S/guard SECONDS MEGABYTES COMMAND`, with at most 60 s and 900 MB (1500 MB with sanitizers), in the foreground. The program under test may start `giza-window` detached, which the guard does not see, so such a test starts `giza-window` itself, under a guard of its own.
- No random, damaged or crafted messages beyond the few cases that a test names.
- The Bash tool runs zsh: unquoted variables are not split into words, and unmatched globs are errors.
- Every ADAM program is run with its own temporary `ADAM_USER`, `AGI_USER`, `HDS_SCRATCH` and `HOME`.
- Each Giza commit is self-contained and could be offered upstream alone. When it changes `configure.ac` or a `Makefile.am`, run `autoreconf -fi` and commit the generated files separately as `build: regenerate`.
- `libgiza` gains no dependency: sockets only. Only `giza-window` links with SDL3.
- Without the window program Giza is configured, built and behaves as before, and `/XSERVE` stays the X11 device there. The X11 and Cocoa devices do not change, except where a task says so.
- PDF, SVG, PostScript, EPS and PNG files do not change by a byte, except where a task says so.
- Cairo 1.14 and later are supported.
- Comments describe the code as it is, not its history, this plan, or earlier mistakes.
- When a rule comes from PGPLOT, port it from `libraries/obsolete/pgplot` (`drivers/xwdriv.c`, `drivers/gwmdriv.c`, `src/`); do not approximate it.
- Prose files have one sentence per line, in American English. Python passes `ruff check`, `ruff format --check` and `mypy --strict`.
- When Giza changes, commit in `G`, fetch that commit into the submodule `thirdparty/giza/giza` from `G`, commit the new version in `W` with its line in `thirdparty/giza/UPSTREAM.md`, and install it in `P` with `$S/build-component.sh thirdparty/giza`.

## Review Focus

1. **A script that captures the output of the command that starts `giza-window`**, as SMURF's Python scripts and `$(...)` in a shell do. The command must return at once, and nothing of the caller may stay open in `giza-window`. Test in Task 2.
2. **Ctrl-C, or a crash, in a command that waits for the cursor.** The window must be usable by the next command, without the crosshair of the old one. Test in Task 4.
3. **`giza-window` is killed, or is of another version after an upgrade, while AGI still lists the pictures.** The next command must say what happened or start a new one, and never hang. Test in Task 2.
4. **A catalog of 250,000 markers in a window**, which took a second with X11. It must be shown in seconds, and the messages must stay within the limits of the list. Test in Task 3.
5. **Typing in the terminal while plots appear.** A plot must not take the keyboard focus. Only a request for the cursor brings the window to the front. Checked by the maintainer in Task 7.

## Files

| File | Responsibility |
|---|---|
| Giza `src/giza-screen-protocol.c`, `-private.h` (new) | Messages between a program and the window program, as bytes on a socket |
| Giza `src/giza-screen-connect.c`, `-private.h` (new) | Finding, starting and talking to the window program |
| Giza `src/giza-driver-screen.c`, `-private.h` (new) | The window device |
| Giza `src/giza-band.c` | Drawing the cursor's shape, now also for the window program |
| Giza `window/giza-window-sheet.c`, `.h` (new) | A window's page: its steps, its picture, repainting. No SDL |
| Giza `window/giza-window-server.c`, `.h` (new) | Connections and named windows. No SDL |
| Giza `window/giza-window.c` (new) | SDL windows, events, and the commands `make`, `destroy`, `list`, `stop` |
| `thirdparty/giza/xmake.in`, `xdestroy.in` (new) | GWM's commands, for `giza-window` |
| `libraries/agi/agp/*.f` | Windows as devices of AGP again |
| `applications/kappa/window_test.py` (new) | KAPPA run on windows, with clicks |

In Giza's source a window is the range of world coordinates (`PGSWIN`), so names in the library that are about a window on the screen have `screen` in them.

---

### Task 1: A minimal window on Linux and macOS

**Files:**
- Create: `$S/linux/window-probe.c`, `$S/linux/window-probe.md` (local helpers, not committed)

The design names Linux as the untried part, and the answers decide details of Tasks 4 and 5.
On macOS the open question is the keyboard focus: a program that is not in an application bundle has to declare itself to be an application before its windows can get keys, and that must not take the focus from the terminal.
Tasks 2 and 3 do not wait for the answers.

- [ ] **Step 1: Write `window-probe.c`**, one file that needs only SDL3 and Cairo: a resizable window of 780 by 512 with a test picture (a grid, text at three sizes, a diagonal, a 1-pixel checkerboard) painted by Cairo at the window's pixel size. It prints the SDL and Cairo versions, the video driver, `WAYLAND_DISPLAY` and `DISPLAY`, the size in points and pixels, every key, button and resize, and whether the window has the focus.
  Keys drive the trials: `c` crosshair, `w` places the pointer at the center and prints where it is 200 ms later, `r` waits 3 seconds and then raises the window and asks for the focus, `h` hides the window and shows it again after 2 seconds without asking for the focus, `q` ends. Closing the window prints so and ends.
  The window first appears 3 seconds after the program starts, without asking for the focus, so that the maintainer can type in the terminal meanwhile and see where the keys go. On macOS try `SDL_HINT_MAC_BACKGROUND_APP` with the activation policies `accessory` and `regular`, set through the Objective-C runtime, chosen by an argument.
- [ ] **Step 2: Try it with the `dummy` driver**, with the events pushed by the program itself when it gets the argument `--self-test`.
- [ ] **Step 3: Write `window-probe.md`**: the packages, one command to compile, what to press, once as it is and once with `SDL_VIDEO_DRIVER=x11`, and which printed lines to send back. For the Mac: the same with each of the two policies.
- [ ] **Step 4: Hand it to the maintainer.** If the distribution has no SDL3 package, the bundled SDL3 build of stage 4 becomes the next task, following `thirdparty/mesa3d`.

---

### Task 2: The window program

**Files:**
- Create in Giza: `src/giza-screen-protocol.c`, `src/giza-screen-protocol-private.h`, `src/giza-screen-connect.c`, `src/giza-screen-connect-private.h`, `window/giza-window.c`, `window/giza-window-server.c`, `window/giza-window-server.h`, `window/giza-window-sheet.c`, `window/giza-window-sheet.h`, `window/Makefile.am`, `test/window/Makefile.am`, `test/window/test-window-sheet.c`, `test/window/test-window-server.c`
- Modify in Giza: `configure.ac`, `Makefile.am`, `src/Makefile.am`, `README.md`

**Interfaces:**
- Consumes: `_giza_saved_encode`, `_giza_saved_decode`, `_giza_drawing_create`, `_giza_drawing_add`, `_giza_drawing_replay`, `_giza_drawing_destroy` of `giza-drawing-file-private.h` and `giza-drawing-private.h`.
- Produces: the option `--with-window-program` of `configure`, off by default, which needs `sdl3` 3.2 or later from pkg-config, defines `_GIZA_HAS_SCREEN` and builds and installs `giza-window` in `bindir`.
- Produces, in `giza-screen-protocol-private.h`:

```c
#define GIZA_SCREEN_PROTOCOL 1        /* changes with any change of a message */

/* A message is its type, the number of bytes of its contents, both 32 bits with the lowest
 * byte first, and its contents. A program sends HELLO first and waits for an answer to each
 * message but STEPS. One connection is one open device. */
typedef enum {
  GIZA_MESSAGE_HELLO = 1,    /* version */
  GIZA_MESSAGE_OPEN,         /* giza_screen_request_t: opens or finds a window */
  GIZA_MESSAGE_STEPS,        /* a list of one page, which is added */
  GIZA_MESSAGE_PAGE,         /* width, height: clears the window, and gives it that page */
  GIZA_MESSAGE_CURSOR,       /* giza_cursor_request_t of Task 4; refused until then */
  GIZA_MESSAGE_CLOSE,        /* answered when all steps are painted */
  GIZA_MESSAGE_MAKE, GIZA_MESSAGE_DESTROY, GIZA_MESSAGE_LIST, GIZA_MESSAGE_STOP,
  GIZA_MESSAGE_PICTURE,      /* for tests: the painted picture as a PNG file */
  GIZA_MESSAGE_EVENT,        /* for tests: a key, a button, a movement, a resize or a close */
  GIZA_MESSAGE_WELCOME = 101, GIZA_MESSAGE_OPENED, GIZA_MESSAGE_DONE, GIZA_MESSAGE_KEY,
  GIZA_MESSAGE_NAMES, GIZA_MESSAGE_PNG, GIZA_MESSAGE_FAILED   /* a sentence for the user */
} giza_message_type_t;

typedef struct {
  char name[GIZA_MAX_DEVSTRING];      /* "" with is_private */
  int is_private;                     /* the window goes when the connection ends */
  int append;                         /* what is there stays */
  int width, height;                  /* of a new window's page, in pixels */
  double units_per_inch;
  double background[3], foreground[3]; /* of a new window */
  char title[GIZA_MAX_DEVSTRING];     /* "" for the name */
} giza_screen_request_t;

typedef struct {                      /* what OPENED says */
  int width, height;
  double units_per_inch;
  double background[3], foreground[3];
} giza_screen_page_t;
```

- Produces, in `giza-screen-connect-private.h`. A function that fails returns nonzero, and `_giza_screen_error` then has the reason as a sentence:

```c
typedef struct giza_screen giza_screen_t;
giza_screen_t *_giza_screen_open (const giza_screen_request_t *request,
                                  giza_screen_page_t *page);      /* NULL if it fails */
int  _giza_screen_send (giza_screen_t *screen, const giza_drawing_t *steps,
                        double width, double height);             /* inches */
int  _giza_screen_change_page (giza_screen_t *screen, int width, int height);
int  _giza_screen_close (giza_screen_t *screen);      /* waits until all is painted */
const char *_giza_screen_error (void);
int  _giza_screen_directory (char *path, size_t size);   /* creates it, for its user only */
```

- Produces, in `window/giza-window-sheet.h`, with no use of SDL:

```c
typedef struct giza_sheet giza_sheet_t;
giza_sheet_t *_giza_sheet_create (int width, int height, double units_per_inch,
                                  const double background[3]);
void _giza_sheet_destroy (giza_sheet_t *sheet);
int  _giza_sheet_add (giza_sheet_t *sheet, giza_drawing_t *steps);  /* paints only these */
void _giza_sheet_clear (giza_sheet_t *sheet, int width, int height);
int  _giza_sheet_resize (giza_sheet_t *sheet, int width, int height); /* pixels; repaints */
cairo_surface_t *_giza_sheet_picture (const giza_sheet_t *sheet);
void _giza_sheet_to_page (const giza_sheet_t *sheet, double *x, double *y);   /* from pixels */
void _giza_sheet_to_picture (const giza_sheet_t *sheet, double *x, double *y);
```

Decisions that hold for the whole task:

- **The socket** is in `GIZA_WINDOW_DIR` if that is set, otherwise in `$XDG_RUNTIME_DIR/giza`, or on macOS in `giza` below `confstr (_CS_DARWIN_USER_TEMP_DIR)`, or else in `/tmp/giza-<uid>`. The directory has mode 0700. If it exists and is a link, belongs to somebody else or is open to others, that is an error. The name of the socket has a short hash of `WAYLAND_DISPLAY` or, without it, `DISPLAY`, as the path must fit in 104 characters. Both ends check the user of the other one (`getpeereid`, or `SO_PEERCRED` on Linux).
- **Another program can own a window**, as StarTcl's widget will in project 2. `_giza_screen_open` first tries a socket whose name has the hash of the display and that of the window's name, and uses the window program if nobody answers there. The protocol is the same.
- **The program is found** by `GIZA_WINDOW_PROGRAM`, then as `../bin/giza-window` from the directory of `libgiza` (`dladdr`), then in the `bindir` of `configure`, then in `PATH`.
- **It is started** in a session of its own, with `/dev/null` for its input and output, in `/`, and with every other file descriptor closed but one: a pipe on which it says that it is ready, or in one sentence why it cannot start. The program that starts it waits for that at most 10 s. A lock in the directory sees to it that two commands at once start one. It is started with `exec` and never only with `fork`, which Cocoa does not allow.
- **The main thread** has SDL, all windows and all painting. Another one waits for sockets, reads whole messages, and hands them over in order. A program that has nothing to do uses no processor time.
- **A window is painted** at its size in pixels, `SDL_GetWindowSizeInPixels`, with the page scaled to fit, its shape kept, and the background color around it.

- [ ] **Step 1: Write the failing test** `test-window-sheet.c`: a drawing with every kind of step (that of `test-drawing-file.c`, moved to a header that both include) is added in one part, in three, and step by step, at 780 by 512, 1560 by 1024 and 1000 by 400. All three pictures of a size are equal in every byte, and equal to the one after `_giza_sheet_resize` to another size and back. The corners of the 1000 by 400 picture have the background color, and `_giza_sheet_to_page` and `_giza_sheet_to_picture` undo each other.
- [ ] **Step 2: Implement `giza-window-sheet.c`**, and run it.
- [ ] **Step 3: Write the failing test** `test-window-server.c`, with `SDL_VIDEO_DRIVER=dummy`, a `GIZA_WINDOW_DIR` made with `mkdtemp`, and `GIZA_WINDOW_TEST=1`, without which `PICTURE` and `EVENT` are refused:
  - The first `_giza_screen_open` starts the program. A second process that opens the same name gets the same window, and its steps are added.
  - A process that captures the output of one that starts the program (`popen`) reads the end of it within 2 s, while the program keeps running.
  - Eight processes at once, each with 20 lines, start one program and leave 160 lines.
  - Without `append` the window is cleared. A private window is gone after its connection ends, and after its process is killed.
  - A directory of mode 0755, and one that is a link, give an error that names it.
  - The program is killed between two commands: the next one starts a new one. It is killed while a connection is open: `_giza_screen_send` or `_giza_screen_close` fails within 2 s with "The window program has stopped".
  - A program that answers `HELLO` with another version gives "The window program that is running is from another version of giza. Close its windows or run: giza-window stop".
  - `SDL_VIDEO_DRIVER=none-such` gives an error with SDL's reason, and no process is left.
  - A process that listens on the socket for the name `mine` gets the messages for that window, and the window program those for the others. After it has ended, `mine` is a window of the window program.
  - A `STEPS` message with a wrong checksum, and one whose length is above the limit, end that connection only.
- [ ] **Step 4: Implement the protocol, the connection and the server**, and run it.
- [ ] **Step 5: Write `giza-window.c`** with the commands `make NAME [--size WxH] [--position X,Y] [--title T] [--background C] [--foreground C] [--iconic]`, `destroy NAME`, `list` and `stop`. `make` for a window that exists and `destroy` for one that does not are errors, as with GWM. Colors are names or `#rrggbb`, read as `PGPLOT_BACKGROUND` is. `make` starts the program if it does not run, and the others do not. A window that the user closes is hidden and keeps its drawing, and `OPEN` shows it again. A new window or a plot does not take the focus: set `SDL_HINT_WINDOW_ACTIVATE_WHEN_SHOWN` to 0, and on macOS `SDL_HINT_MAC_BACKGROUND_APP` to 1 with the activation policy that `window-probe.c` has as its default.
- [ ] **Step 6: Let it end** one hour after the last window was closed and the last connection ended, or `GIZA_WINDOW_IDLE` seconds if that is set. Test it with 1 s.
- [ ] **Step 7: Run Giza's suite** in four configurations: with and without `--with-window-program`, and with and without `--enable-pgplot-pages`. Run the two new tests also under `-fsanitize=address,undefined`. Without the option no file of `window/` is compiled, and `nm` shows no `_giza_screen` symbol in `libgiza`.
- [ ] **Step 8: Commit** as `window: add a program that keeps windows open`, with its `build: regenerate` commit.

---

### Task 3: Giza's window devices

**Files:**
- Create in Giza: `src/giza-driver-screen.c`, `src/giza-driver-screen-private.h`, `test/window/test-window-device.c`
- Modify in Giza: `src/giza-shared.h` (`GIZA_DEVICE_SCREEN`), `src/giza-device-names.c`, `src/giza-device-names-private.h`, `src/giza-drivers.c`, `src/giza-page.c`, `src/giza-page-private.h`, `src/giza-paper.c`, `src/giza-draw-background.c`, `src/giza-colour-palette.c`
- Modify in Starlink: `thirdparty/giza/configure.ac`, `thirdparty/giza/UPSTREAM.md`, `README`

**Interfaces:**
- Consumes: all of `giza-screen-connect-private.h`.
- Produces: these devices, where `_GIZA_HAS_SCREEN` is defined. `giza_device_kind_t` gets `const char *window`, the name of the window that a blank file name stands for, and `int lasting`.

| Type | Window | Page | When the device closes |
|---|---|---|---|
| `/GWM` | the file name, or `xwindows` | 780 by 512 | stays |
| `/XSERVE`, `/XS` | the file name, or `xserve` | 867 by 669 | stays |
| `/XWINDOW`, `/XW`, `/XWIN` | private | 867 by 669 | goes, after PGPLOT's prompt |

- Produces: `PGQINF` gives `YES` for `CURSOR`, `NO` for `HARDCOPY`, and the type and file name as the device was opened. If the connection is lost, `WRITE ERROR` has `<window name>: <reason>`, so that `AGP_DEACT` reports it.

Decisions:

- `/XWINDOW` stays the X11 device if Giza has that, and is the private window otherwise.
- A window has PGPLOT's pages in both page styles, as there is no earlier behavior to keep: 85 units to the inch as for PNG, one unit to a pixel, white on black unless the window, `PGPLOT_BACKGROUND` or `PGPLOT_FOREGROUND` says something else, and the sizes, text rules and dashes of `giza-page.c`.
- The page is one with a list (`page.listed`) and without holes. The surface of the device is only used to measure, as for PDF.
- A window that exists keeps its page and colors, and `PGQVSZ` gives that page. `PGPAP` followed by `PGPAGE` changes it.
- New steps are sent when the device is closed or changes its page, at `PGUPDT`, before a cursor, and whenever a call flushes the device, which it does not while the program buffers (`PGBBUF`), as PGPLOT calls `GRTERM`. They are sent in parts of at most `MARKS_IN_PART` marks, so that a long list stays within the limits of `giza-drawing-limits.c`.
- Text in a font that was loaded from a file is sent as filled shapes, as a list cannot name such a font.
- The prompt when a device is closed is that of `pgclos.f`, which asks only if the window goes away.

- [ ] **Step 1: Write the failing test** `test-window-device.c`, which reads pictures with `PICTURE`:
  - The table above: names, sizes from `PGQVSZ (3, …)`, `PGQINF`, and which windows are left when the program has ended.
  - A plot with lines, dashes, text, an image and markers on `/GWM` has the picture of the same plot on `/PNG` of 780 by 512 (`PGPLOT_PNG_WIDTH`, `PGPLOT_PNG_HEIGHT`), but for at most 1% of the pixels, those at the edges of lines and text.
  - Three programs with `/GWM/APPEND` give the same picture as one that draws all of it. `/GWM` without it clears the window at the first `PGPAGE`.
  - `PGPAGE` in the middle of a program clears the window. The prompt of `PGASK (1)` appears only at the second page, and never when a `/GWM` or `/XSERVE` device is closed.
  - `2/XSERVE` and `/XSERVE` are two windows.
  - Two devices are open at the same time, and `PGSLCT` changes between them.
  - A window made by `giza-window make --size 600x450 --foreground yellow` keeps that size and color.
  - 250,000 markers: shown within 5 s, under the guard, with a process footprint of `giza-window` below 900 MB. What is drawn is in the window while a program waits, with and without `PGBBUF` and `PGEBUF`.
  - `giza-window` killed in the middle of a plot sets `WRITE ERROR`, and the program goes on to its end.
- [ ] **Step 2: Implement the device**, and run Giza's suite in the four configurations of Task 2. Every file that the suite writes is as before: compare with `$S/same_pixels.py`.
- [ ] **Step 3: Measure** the time from `PGOPEN` to `PGCLOS` for the first command, which starts the program, and for the second, both with one line, and for an image of 3000 by 3000. Put it in the report. If an ordinary command takes more than 0.1 s longer than on `/PNG`, find out why.
- [ ] **Step 4: Commit** as `devices: add windows that stay open`.
- [ ] **Step 5: Switch it on in Starlink.** `thirdparty/giza/configure.ac` looks for `sdl3` and passes `--with-window-program`. Without SDL3 it ends with an error that names the packages, as for Cairo. `README` lists them. Commit as `giza: build the window program`.

---

### Task 4: The cursor

Needs the answers from Task 1.

**Files:**
- Modify in Giza: `src/giza-band.c`, `src/giza-band-private.h`, `src/giza-driver-screen.c`, `src/giza-screen-protocol.c`, `src/giza-screen-connect.c`, `src/giza-get-key-press.c`, `src/giza-cursor-routines.c`, `src/giza-drivers.c`, `window/giza-window.c`, `window/giza-window-server.c`
- Create in Giza: `test/window/test-window-cursor.c`, `test/C/test-pen-position.c`

**Interfaces:**
- Produces: `void _giza_draw_band (cairo_t *context, const giza_band_shape_t *shape, double x, double y)`, which `_giza_refresh_band` and the window program both use. `giza_band_shape_t` has the mode, the anchor points, the color, the line width and style, and the size of the area.
- Produces: `giza_cursor_request_t` (that shape in the units of the page, and where to put the pointer, or not), and `int _giza_screen_cursor (giza_screen_t *screen, const giza_cursor_request_t *request, double *x, double *y, char *ch)`, which returns 0, or nonzero if there is no cursor any more.

Decisions:

- Buttons 1, 2 and 3 give `A`, `D` and `X`, and the wheel gives nothing. A key gives its character if that is one byte. The arrow keys move the pointer by 1 pixel of the page, and by 10 with Shift. This is `gwmdriv.c`, whose keypad and modifier rules are ported too.
- The window comes to the front and gets the focus when a program asks for the cursor, and shows a crosshair pointer while it waits. If the window is closed or hidden it is opened first.
- If the system does not let a program place the pointer, the band starts at the requested position and stays there until the pointer moves. A key that is pressed before that gives that position.
- `PGCURS` and `PGBAND` return 0 and `CH` is `char(0)` if the window is closed, or the window program stops, while they wait. `PGLCUR`, `PGNCUR` and `PGOLIN` then end with the points that they have, as in `pglcur.f`, `pgncur.f` and `pgolin.f`.
- Two programs that ask for the cursor of the same window get it one after the other.
- `giza_set_motion_callback` has no effect on this device, and its description says so.

- [ ] **Step 1: Write the failing test** `test-window-cursor.c`, with keys and clicks from `EVENT`:
  - Each button, a letter, Return, a character outside ASCII, which is ignored, and both sizes of step for the arrow keys. The position is right to half a pixel, at the size of the page and after a resize to twice and to 1000 by 400. A click in the margin gives the nearest point of the page.
  - For each mode of `PGBAND`, the picture while it waits differs from the one before, and after it the picture is what it was.
  - `PGBAND` with `POSN` 1 and a key without any movement gives the requested position.
  - The window is closed while a program waits: it gets 0 and `char(0)` within 1 s. `PGLCUR` ends.
  - The program is killed while it waits: the band is gone, and the next program gets the cursor.
  - The first program to ask gets the first click, and the second one the next.
  - `giza_wait_fd_or_click` returns for a click, for its file descriptor, and for the closed window.
- [ ] **Step 2: Move the drawing of the band into `_giza_draw_band`** with no change for the X11 and Cocoa devices, as a commit of its own: `cursor: draw the band with one function`.
- [ ] **Step 3: Implement the cursor**, and run the suite in the four configurations. Commit as `devices: read the cursor of windows that stay open`.
- [ ] **Step 4: Keep the position of the pen.** `test-pen-position.c` compares `PGQPOS`, and what `PGDRAW` then draws, on `/PNG` after `PGLINE`, `PGTEXT`, `PGPTXT`, `PGPT`, `PGRECT`, `PGPOLY`, `PGCIRC` and `PGSVP`, with what the PGPLOT source says for each (`src/` of `libraries/obsolete/pgplot`). The program `evidence/pen.c` of stage 2 is a start. Implement it in the PGPLOT layer or below it, whichever the sources ask for. No file of the suite may change. Commit as `fix: go on from where PGPLOT leaves the pen`.

---

### Task 5: Resizing, closing and long sessions

**Files:**
- Modify in Giza: `window/giza-window-sheet.c`, `window/giza-window.c`, `window/giza-window-server.c`, `src/giza-drawing-holes.c`, `src/giza-drawing.c`, `src/giza-drawing-private.h`
- Create in Giza: `test/window/test-window-session.c`

**Interfaces:**
- Produces: `int _giza_drawing_forget_covered (giza_drawing_t *drawing)`, for a list without holes, which returns the number of steps that it removes. It is a function of its own, as `_giza_drawing_prune` is also called for PostScript pages, whose files do not change. It removes a step if all of its ink, with the width of its line and one pixel more, is under a later step that is opaque: a rectangle that is filled, or an image. The step that covers it stays.
- Produces: `size_t _giza_drawing_bytes (const giza_drawing_t *drawing)`, the memory that the steps take, with shared parts counted once.

Decisions:

- While a window is being resized its picture is stretched, and it is painted again when the size has been the same for 0.1 s.
- When a user closes a window it is hidden, with its steps and its picture's size kept. `OPEN` with `append` shows it again, and `gdclear` leaves an empty one. `xdestroy` removes it.
- Quitting the program from its menu or the Dock removes all windows, and a program that waits for a cursor gets the failure of Task 4.
- The steps of one window can take `GIZA_WINDOW_MEMORY` megabytes, 500 if that is not set. Beyond it, the older half becomes one image step with the picture at its present size, and this is repeated as often as it takes.

- [ ] **Step 1: Write the failing test** `test-window-session.c`:
  - An image, its clear, axes and labels in one of four panels, drawn 200 times: after the third time the number of steps and the bytes do not grow, and the picture equals that of a new window with only what can be seen.
  - A line that sticks out of the rectangle that covers it by its own width stays.
  - With `GIZA_WINDOW_MEMORY=20`, images that are not covered add up to 100 MB: the footprint stays below 200 MB, and the picture at the same size does not change.
  - Resize to 1560 by 1024: lines and text are painted again, and an image pixel is a block of 2 by 2.
  - 20 resizes within 0.5 s cause at most three repaints.
  - Close, then a command with `append`: the window is there again with both plots.
- [ ] **Step 2: Implement it**, and run the suite. The PDF and SVG files of `test-drawing-holes` are the same byte for byte.
- [ ] **Step 3: Measure** the drawing of 18 commands in six panels, as in the design, and a repaint of all of it at 1560 by 1024. The prototype took 19 ms and 250 ms. Report both.
- [ ] **Step 4: Commit** as `window: forget what cannot be seen, and limit the memory`.

---

### Task 6: Starlink's windows

**Files:**
- Create: `thirdparty/giza/xmake.in`, `thirdparty/giza/xdestroy.in`
- Modify: `thirdparty/giza/configure.ac`, `thirdparty/giza/Makefile.am`, `libraries/gwm/Makefile.am`, `libraries/agi/agp/agp1_fndty.f`, `libraries/agi/agp/agp_gdlst.f`, `libraries/agi/agp/agp1_pgbeg.f`, `libraries/agi/agp/agp1_windw.f`, `libraries/agi/agp/pgnames.txt` (the descriptions), `libraries/agi/agpdevices_test.f`, `applications/smurf/scripts/starutil.py.in`, `applications/kappa/filedevice_test.py` (`test_window_device`, `test_gdnames`)

**Interfaces:**
- Consumes: `/GWM`, `/XSERVE`, and `giza-window make` and `destroy`.
- Produces: `xwindows`, `x2windows`, `x3windows`, `x4windows` and `xserve` open windows, with the AGI names that they have in `pgnames.txt`, and are listed by `gdnames`.

- [ ] **Step 1: Change the tests in `agpdevices_test.f`** first: the five names are found, also as `xw`, `x2w` and `XWINDOWS`, and `x` stays ambiguous; `AGP_CURAG` gives `AGI_3800_1` for `xwindows` and `AGI_3801_2` for `x2windows` with a window open; the size in AGI's base picture is 0 to 780 and 0 to 512.
- [ ] **Step 2: Implement it.** `AGP1_FNDTY` no longer refuses a window, and `AGP_GDLST` lists it. If a window cannot be opened, `AGP1_PGBEG` reports after "Problems opening workstation" that `png`, or a PDF device such as `pdf_l`, needs no window. `AGP1_WINDW` stays for that.
- [ ] **Step 3: Write `xmake` and `xdestroy`** as shell scripts for `giza-window`. The options are those of `gwmXrefresh.c`, with every abbreviation that is not ambiguous, as Xt accepts, and Xt's own `-display`. The name can come before or after the options, as in SC/20. `-width` and `-height` are used by DATACUBE's `trendview` and by SUN/95: find out from `gwmXrefresh.c` and Xt what they did, and accept them. `-colours`, `-overlay`, `-nooverlay`, `-ovcolour`, `-borderwidth`, `-interactive` and `-nointeractive` are accepted and do nothing. Test each line that contains `xmake` or `xdestroy` in SUN/95, SUN/45, SUN/237, SC/6, SC/15 and SC/20.
- [ ] **Step 4: Stop installing GWM's `xmake` and `xdestroy`.** They stay in the source. `gwmXrefresh`, which GKS needs, is still installed.
- [ ] **Step 5: Remove the workaround in `starutil.py`.** `invoke` with `buffer` true captures the output directly, with no file in the current directory, and its description no longer speaks of GWM. Test: a script that calls `invoke` for `display` on `xwindows`, which starts `giza-window`, returns within 5 s of the end of the command, with the output of the command.
- [ ] **Step 6: Build** `thirdparty/giza`, `libraries/gwm`, `libraries/agi`, `libraries/kaplibs`, `applications/kappa` and the scripts of `applications/smurf`, run their tests and `$S/check-links.sh`. No program and no library but `giza-window` loads SDL3. **Commit** as `agi: draw in windows again`, `giza: replace xmake and xdestroy`, `smurf: capture the output of commands that open a window`.

---

### Task 7: Proof

**Files:**
- Create: `applications/kappa/window_test.py`, `$S/stage3-report.md`
- Modify: `applications/kappa/kappa.news`, `libraries/agi/agi.news`, `thirdparty/giza/UPSTREAM.md`, `$S/linux/README.md`

- [ ] **Step 1: Write `window_test.py`**, which shares its way of running commands with `filedevice_test.py`, through a module that both import. It has a small client for `PICTURE` and `EVENT`. With the `dummy` driver:
  - `display`, `contour` and `listshow` on `xwindows` give the picture of the same commands on `apdf_l`, painted by Poppler at the same size, within the tolerance that the tests for file devices use.
  - `cursor` returns the pixel and sky position of a click on a known pixel of M31, in the whole window and in an AGI panel, and after the window was made larger.
  - `picdef mode=cursor`, `piccur`, `zaplin`, `segment` and `lutview` with a cursor each run to their end with clicks, and each ends with an error if the window is closed while it waits.
  - AGI panels, a cleared panel, `gdclear`, `gdset xwindows`, and `x2windows` beside `xwindows`, with their own pictures.
  - The same commands in one ICL-like process, as `test_one_process` does.
  - `xmake` with another size, `display`, `xdestroy`, `xmake` with the old size, `display`: AGI starts again each time and nothing fails.
  - A closed window is opened again by `contour clear=no`, with the image.
  - `linplot style="colour(curve)=#ffbb12"` has that color.
- [ ] **Step 2: Try the other programs** that use native PGPLOT, one plot each in a window, with the `dummy` driver, and look at the pictures: CCDPACK (`drawndf`), PISA (`pisaplot`, `pisagrey`), POLPACK, SURF if there are data, OBSERVE, PAMELA (`track` on `/xserve`), POLMAP and SPECX with their cursors. SPECX on `/XWINDOW` stays responsive while it waits for typed commands.
- [ ] **Step 3: Run everything once more from a clean build**: Giza's suite in the four configurations, `make check` in `libraries/agi` and `libraries/kaplibs`, `filedevice_test.py`, `window_test.py`, `check-links.sh`, `ruff`, `mypy`. The pages of file devices are those of stage 2, by `same_pixels.py`. No process is left, and nothing new is in the home directory.
- [ ] **Step 4: Write the news** in the style of each file: windows without X11, that enlarging one enlarges the plot, that a closed one comes back, that X resources (`~/.Xdefaults`) no longer set its size or colors, and which options of `xmake` do nothing.
- [ ] **Step 5: Bring `UPSTREAM.md` and the Linux steps up to date.** The steps have a short list of real clicks, for the Mac and for the VM under Wayland and X11: typing in the terminal while a plot appears, the crosshair, each `PGBAND` shape, a resize, closing during `cursor`, `x2windows`, a Retina display, and `ssh -Y`. Each has the result to expect.
- [ ] **Step 6: Commit** as `kappa: test windows` and `agi, kappa: describe the windows in the news`, and write the report: the commits, the times, what was not tested, and a reminder that `starlink` in the Giza fork has to be pushed before the branch.
