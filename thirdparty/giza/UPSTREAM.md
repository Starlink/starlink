# Changes to Giza

Giza is developed at <https://github.com/danieljprice/giza>.
The submodule `giza` records a commit on the branch `starlink`, which is Giza's `main` at `d16fb02` followed by the commits below, oldest first.
The commits named `build: regenerate` are not listed: they bring `configure` and the `Makefile.in` files up to date.
The first of them is for a newer version of the build tools.

## In pull request 138

| Commit | What it does |
|---|---|
| `92420a5` | Includes descenders and subscripts in the box that `giza_qtext` returns. |
| `c9705ad` | Fits that box to text that does not touch the baseline. |
| `840b4a0` | Returns PGPLOT's string lengths from `PGLEN` and `giza_qtextlen`. |
| `620c154` | Draws a marker at the start of a string wherever the string is placed. |
| `2aef0f5` | Pins gcc 15 in the Ubuntu test, so that `sudo make install` finds the compiler. |

## Not offered yet

"PGPLOT's pages" are those of the page style that `0255aaa` adds.
A line that does not mention them applies to Giza's own style too.

| Commit | What it does |
|---|---|
| `c09dc01` | Measures `giza_get_viewport` from the bottom left in all units. |
| `6cb2f00` | Adds `--without-x` and `--disable-cocoa` to `configure`. |
| `b4aa5a0` | Draws each contour as one line, dashes negative ones as PGPLOT does, and copes with large arrays. |
| `d1fc10f` | Accepts PGPLOT's device names, abbreviations and `/APPEND`. |
| `0255aaa` | Adds PGPLOT's page layout for PostScript, PDF and SVG files, chosen with `giza_set_page_style` or `--enable-pgplot-pages`. |
| `a794c8a` | Does not leave the outline of the viewport in the path, where the next line drew it. |
| `e6db64f` | Keeps a color index for each device. |
| `c2d8990` | Adds PGPLOT's page size for PNG files, and its transparent device `/TPNG`. |
| `47f7b40` | Makes each test select the page style that it expects. |
| `322407f` | Keeps a color table for each device. |
| `db25a32` | Uses PGPLOT's sizes for text, markers and dashes on its pages. |
| `ca7f85f` | Uses PGPLOT's width for `PGSLW` on its pages. |
| `8c8c029` | Reads text by PGPLOT's rules on its pages, where only a backslash is special. |
| `f916b84` | Limits the components of a color to 0 to 1 in Giza's own style. |
| `ae8f7ad` | Uses PGPLOT's first colors on its print pages, and gray on `/PS` and `/VPS`. |
| `6ba9cc3` | Sets the first colors from `PGPLOT_BACKGROUND` and `PGPLOT_FOREGROUND` on PGPLOT's pages, and finds color names in PGPLOT's `rgb.txt` there. |
| `56c8da4` | Refuses a color with components outside 0 to 1 on PGPLOT's pages. |
| `5129aba` | Chooses the font of print files with `PGPLOT_PS_FONT` on PGPLOT's pages, and draws characters that a font lacks in another font there. |
| `2d40f95` | Gives the size of an SVG file in points on PGPLOT's pages, whatever the version of Cairo. |
| `969f15b` | Gives the box that `PGQTXT` returns, and the background of `PGSTBG`, PGPLOT's margin on its pages. |
| `d559cb2` | Places the numbers of `PGBOX` on an axis that goes from a larger to a smaller value. |
| `b272284` | Draws the ticks, grid lines and numbers of `PGBOX` at the ends of an axis, for ends in single and in double precision. |
| `23c43df` | Draws `PGBIN` as a line along the tops of the bins. |
| `573823f` | Gives the first text its right size and place on Giza's own pages, also after a change of panels or paper. |
| `023cc15` | Chooses the same interval of `PGBOX` for axes of the same length, such as 0 to 1 and 0.1 to 1.1. |
| `383902e` | Uses the size of the panel and not of the page on Giza's own pages, for the standard margins of a viewport, the width of a color bar and the intervals that `PGBOX` and `PGAXIS` choose, and lets the panels of a Cairo device follow its size. |
| `340747a` | Measures `PGVSIZ`, `PGQVP` and `PGQVSZ` in the current panel in all units. |
| `1c586e7` | Writes a file when it is complete, and not when the device is opened: PostScript and PDF when the device is closed, and the types with one file for each page at the end of the page. |
| `494da25` | Does not fill contours for a range of `PGCONF` that is outside the array. |
| `9d75928` | Stops asking for a device when the input has ended. |
| `5f25dc0` | Does not count values below the range of `PGHIST`. |
| `72aeaff` | Draws no axis with `PGAXIS` if both ends have the same value. |
| `2539bc0` | Keeps all settings over a new page when all levels of `PGSAVE` are in use, and gives each level its own font in Giza's own style. |
| `ffe5350` | Keeps the settings of `PGSAVE` when another device is opened. |
| `8736069` | Returns an empty name from `PGQINF` for `USER` if the system has none. |
| `dc11b46` | Does not trim beyond the end of a device name that starts with a blank. |
| `69e55dd` | Gives `PGSHLS` the hues of PGPLOT. |
| `bb476e9` | Ends the default name for files that has the largest length. |
| `7824e5a` | Reads `PGPLOT_DEV`, `PGPLOT_TYPE` and `PGPLOT_ENVOPT`. |
| `df48bab` | Updates the web pages in `docs/documentation`, and was made by a workflow of the fork. |
| `0294482` | Returns the first file that could not be written, and the reason, from `PGQINF` for `WRITE ERROR`, which PGPLOT does not have. |
| `941ccf7` | Keeps an older PostScript file if Cairo cannot create its temporary file. |
| `4f78e87` | Draws no image with `PGGRAY`, `PGIMAG` and `PGWEDG` if both levels are equal, and nothing with `PGCONF` if the first is not below the second. |
| `799e352` | Keeps what is drawn on a page of a PDF or SVG file as a list of steps until the page is complete, and reports an image that Cairo refuses. |
| `0a83da3` | Carries the pattern of dashes on from one line to the next on PGPLOT's pages, until PGPLOT starts it again. |
| `399668d` | Joins connected lines on PostScript, PDF and SVG pages into one, up to 1000 pieces, and keeps a list of steps for PostScript pages too. |
| `6af75f3` | Leaves a hole in PDF and SVG pages where an area is filled in color 0 while that is white, and removes what cannot be seen before a page is written. |
| `5b04b73` | Draws bytes that are not UTF-8 as Latin-1 in Giza's own style, where they ended the page. |
| `6d468fd` | Gives bitmaps in SVG files 300 pixels to the inch on PGPLOT's pages, as in Giza's own style. |
| `fd0a566` | Stores the list of what is drawn in PDF and SVG files with PGPLOT's pages, and does not read one that could take too much to draw. |
| `07dc1a9` | Draws the color bar of `PGWEDG` on PGPLOT's pages with sharp steps, and not blended with what is beside it. |
| `b18d03a` | Writes an SVG page with many scattered marks on PGPLOT's pages in a time that goes with their number, by painting a page with more than 1000 marks in parts. |
| `8f5ec2e` | Finds the bounding box of a PostScript page on PGPLOT's pages in a time that goes with the number of marks. |
| `3479de4` | Draws `PGGRAY` on PGPLOT's pages in shades from color 1 at the foreground level to color 0 at the background level, and reverses `PGIMAG` and `PGWEDG` there if the first level is the larger one. |
| `a49124c` | Draws part of an array in its place with `PGGRAY` and `PGIMAG` from Fortran, which put its first element where element (1,1) belongs. |
| `5ea6e98` | Places the contours and arrows of `PGCONT`, `PGCONS`, `PGCONB`, `PGCONL`, `PGCONF` and `PGVECT` as PGPLOT does if the transformation rotates or shears them. |
| `61dbdd2` | Follows PGPLOT's rules for images on its pages: `PGSITF` with an unknown number sets the linear function, `PGSCIR` can set an empty range, there is no image for one, `PGIMAG` and `PGGRAY` refuse elements that the array does not have, and `PGWEDG` draws a gray bar if it is given only an edge. |
| `9482439` | Adds to the last page of a PDF or SVG file on PGPLOT's pages with `/APPEND`, and replaces the file only when there is a complete new one. Several programs can add to one file at the same time, also if it is new. |
| `a637627` | Adds the color numbers 272 to 335, which images by value do not use, and returns the first and last of them and the next that is free from `PGQINF` for `SPARE COLORS`, which PGPLOT does not have. |
| `317d3c1` | Draws text in gray where fontconfig asks for the colored parts of the pixels of a screen, as Ubuntu does. |
| `56fbadc` | Keeps the ending of a file name as it is given, so that `Upper.PDF` is not written as `Upper.pdf`. |
| `4be0023` | Gives the files of two tests other names than those of their programs. |
| `78c6c9f` | Compares the places of the numbers of an axis in a test, and not the pixels, which depend on the order in which they are drawn. |
| `2d14ef3` | Makes the tests of ticks independent of the font. |
| `cc3510a` | Gives the number of a symbol room for every `int`, which gcc warned about. |
| `9f31565` | Leaves out the test of the box of a nabla if no font has one. |
| `b1d9b59` | Leaves out the test of the colored font of a Mac if fontconfig does not find it. |
| `a254dee` | Makes the test of mirrored windows independent of the font. |
| `3dd1a53` | Makes the test of the size of text pass with a font whose blanks are as wide as its letters. |
| `c0ca91d` | Makes four tests read the SVG files of Cairo before 1.17.6. |
| `12c5c25` | Makes the test of the box of text find a dot that lies between two pixels, as with Cairo before 1.17.4. |
| `533df19` | Adds `giza-window`, a program that keeps windows open after the programs that draw in them have ended, with `--with-window-program`. It needs SDL 3.2, and nothing else is linked with that. |
| `5d5ccdd` | Adds the windows `/GWM`, `/XSERVE` and `/XWINDOW` of that program, with PGPLOT's pages. The first two stay open, and keep their page and colors for the next program. |
| `d192930` | Moves the connections of `giza-window` to a file of their own. |
| `c44583c` | Draws the band of the cursor with one function, which a window program can use too. |
| `6fa6ed2` | Returns 1 from `PGCURS` and `PGBAND` if there is a cursor, and otherwise 0, a character of 0 and the position as it was. |
| `8de4604` | Reads the cursor of the windows of `giza-window`, draws its band there, and gives it to one program after the other. |
| `4b98089` | Marks points with `PGOLIN`, `PGNCUR` and `PGLCUR` as PGPLOT does: as many as `MAXPT`, in the current color, with the cursor at the same places, and `D` in `PGNCUR` deletes the nearest one. |
| `d023bcd` | Goes on with `PGDRAW` from where PGPLOT leaves the pen after each routine that draws, also if the viewport, the window or the page has changed, and returns that place from `PGQPOS`. |
| `4a22d8c` | Goes on in the new panel after `PGPAGE`, with the viewport and the window that are set, also in `giza_change_page`. |
| `af7b7ca` | Draws the points for which `PGPNTS` has no symbol with the first one. |
| `f147f64` | Refuses `PGHIST` without data, without bins, or with an upper end of the range that is not above the lower one. |
| `acbe4de` | Forgets what cannot be seen any more in a window, and makes an image of its older half when it takes more than 500 megabytes, or `GIZA_WINDOW_MEMORY`. Stretches the picture while a window is resized, and paints it again at the end. |
| `4073e0c` | Goes on with the programs that draw while the user drags the edge of a window on macOS, with SDL 3.4 or later. |
| `b731eac` | Closes a window with Command-W on macOS, minimizes it with Command-M, and ends `giza-window` with Command-Q. |
| `437e4ef` | Tells macOS that `giza-window` is in use while it shows a window or a program has one open, so that it is no candidate for App Nap. |
| `0c83004` | Marks the windows that the user has closed in `giza-window list`. |
| `aff606a` | Paints a window that is back on the screen under X11 window managers that set only `WM_STATE`. Reports an error to the program that draws if the screen goes on to refuse the picture of a window. A window that takes the whole screen gives it back before it is closed. |
| `ea73bce` | Shows the windows of X11 without OpenGL, which many X servers on another machine do not have. |
| `f8c27f8` | Adds `giza-window ssh`, which lets programs on another machine draw in windows on this one, and `GIZA_WINDOW_SOCKET`, which it sets there. |
| `4be73f1` | Makes viewers of SVG files keep the pixels of images sharp, unless all images on a page are meant to be smooth. |
| `b9ca7b4` | Lets `giza-window` write how it is used after `--help`, `-h` and `help`, and without a command. |
| `e7d9cb4` | Waits up to 60 seconds, in place of 10, for the window program in a session of `ssh`, where an X server on another machine can be slow. |
| `67ec4a7` | Centers the last field of the first label of `PGTBOX` on its tick. |
| `afa2915` | Does not write fields of the first label of `PGTBOX` again in the second one if the first is at zero. |
| `fcc4811` | Writes the fraction of a second in the labels of `PGTBOX` with its leading zeros. |
| `21735a6` | Chooses the ticks of `PGTBOX` as PGPLOT does, also if the given interval is not shorter than the axis or is below a millisecond. |
| `3614f9b` | Ignores a viewport whose edges are equal or in the wrong order. |
| `81058a2` | Ignores a window if both ends of an axis are equal. |
| `ded343f` | Keeps the fill style that was set when `PGARRO` draws an arrow. |
| `1b0dc07` | Draws no line around the solid head of an arrow. |
| `640cdcc` | Takes all angles and vents in `PGSAH`, and only the fill styles 1 and 2. |
| `62c2e6c` | Uses PGPLOT's fill style and hatching for numbers that are not valid. |
| `6b4914b` | Counts the lines of a hatched area from the zero of the world coordinates, so that areas beside each other fit. |
| `ef21094` | Draws the image of `PGPIXL` with its first element on the left at the bottom. |
| `9576299` | Returns the right number from the Fortran `PGRND`, which passed an address in place of the value. |
| `18ed115` | Has no current device after `PGCLOS` and `PGEND`, so that `PGQID` returns 0. |
| `e03e72f` | Returns `?` or a blank from `PGQINF` where PGPLOT does, and the date with the name of the month. |
| `f69ff67` | Uses color 1 in `PGSCI` for a color number that does not exist. |
| `a34f8ed` | Draws the lines and areas of `PGHIST` as PGPLOT does for each of its options, in the current fill style. |
| `e57cb8c` | Draws the rows of `PGHI2D` as histograms, as PGPLOT does, and does not read after the end of `X` or of the array. |
| `ef49c35` | Takes world coordinates as small as 1.E-37. |
| `82831c8` | Draws the symbols of `PGPT` above 127 on PGPLOT's pages, and not the letter A. |
| `d012842` | Uses scales of the same length in `PGENV` only if `JUST` is 1. |
| `728e34e` | Writes the text of `PGIDEN` in font 1 and color 1 on PGPLOT's pages, at PGPLOT's place, and its date in English in all languages. |
| `c983923` | Leaves the middle of a polygon empty where it crosses itself twice, as in a star. An older Giza refuses to add to a PDF or SVG file with filled areas, and an older `giza-window` refuses this library. |
| `67e3b1b` | Leaves 5% on both sides of the curve of `PGFUNX`, `PGFUNY` and `PGFUNT`. |
| `3ca12ab` | Applies `PGPLOT_ENVOPT` to the axes of `PGHIST`, `PGFUNX`, `PGFUNY` and `PGFUNT`. |
| `e6ea506` | Chooses the interval of `PGTBOX`, and its first and last label, in the precision of the limits, for example on an axis from 0 to 0.9 or from 0.4 to 1.8. |
| `a5b6145` | Writes the labels of `PGTBOX` at the ends of an axis also at large times, for example at 42 minutes on one from 176424840 to 176427720 seconds. |
| `d27424b` | Gives the marks of degrees, minutes and seconds of arc in a superscript on PGPLOT's pages, as `PGTBOX` writes them, the size that they have beside the digits, so that they are about as large as PGPLOT's. |
| `a026021` | Draws the contours of `PGCONS` and `PGCONB` straight from edge to edge of a cell, and connects them in a saddle, where a level crosses all four edges, by the elements beside the cell that are in the range of the call, as PGPLOT does. `giza_contour` and `PGCONT` stay as they are. |
| `3668d7d` | Ends a wait for the cursor that the program has left by a jump out of the handler of a signal, as SPECX does after control-C, so that the next `PGCURS` in that window works. |
| `433bb6b` | Lets a program close a device again after a jump out of `PGCLOS`, for windows and files. The files that such a jump leaves open are closed when the next device is opened. |
| `9057063` | Lets the library ask `giza-window` how large its page is on the screen, in the screen's own pixels, and how large the window is. The number of the protocol is 3. |
| `b7b1a1d` | Returns the size of the page in pixels of the screen from `PGQINF` for `PAGE PIXELS`, and the size of the window as `PGPAP` takes it for `WINDOW SIZE`, which PGPLOT does not have. The answer is `?` for a device that is not a window. |
| `b758f5c` | Draws a circle for a negative radius of `PGCIRC`, whose size is that of the radius. |
| `30a2fe5` | Closes a device without waiting for a lock that a jump out of closing another one has left. |
| `6a3c019` | Forgets the context and the window of a device before they are freed, so that a jump out of closing it leaves none that is used again. |
| `d60365a` | Limits the wait for `giza-window` at the end of a program also if `giza-window` reads nothing. |
| `c555933` | Makes two tests of windows independent of how much a socket takes, which is much more on Linux than on macOS. |
| `be2c400` | Fills the region of errors that `PGERRB` and `giza_error_bars` draw with a direction of 7 to 9 also where a curve with a loop covers it twice. |
| `47f2548` | Says on which side of the points `giza_error_bars` fills with a direction of 7 and 8. |
| `b5dbab0` | Lets nobody else use the socket of `giza-window ssh` on the other machine, also if the settings of `sshd` there would allow it. |
| `556c6a5` | Says to install the same release on both machines if a program that draws through `giza-window ssh` has another version of Giza. |
| `5c9fc6c` | Writes down which older versions of the protocol `giza-window` has to know. |
| `d2b31f0` | Uses American spelling in a comment. |
| `6a81292` | Makes two tests count the lines in the SVG files of Cairo before 1.18. |
| `fe3e167` | Returns the size of `/NULL` in pixels from `PGQVP` and `PGQVSZ`, where it was infinite, so that a program that chooses the detail of an image by it can draw there. |
| `2d405f8` | Makes the test of `PGFUNX`, `PGFUNY` and `PGFUNT` draw on `/NULL`, so that it passes with Giza's own pages too. |
| `5c53680` | Takes the size, the place, the colors, the title and the iconic state of a new window from `~/.Xdefaults`, or from `~/.Xresources` without it, unless the program or an option of `giza-window make` chooses them. Adds the options `--width` and `--height`, and colors such as `rgb:33/66/99`. The number of the protocol is 4. |
| `38dc059` | Accepts lines for `gwm` in that file, as Starlink's users have them, beside those for `giza`. |
| `8d03da2` | Makes a test of windows compare the work of `giza-window` with that of an idle one, which is not the same on each machine. |
| `c08573e` | Puts the number of a page before the extension of a PNG or SVG file on PGPLOT's pages, so that the second page of `plot.png` is `plot_2.png`. |
| `dd1361a` | Draws U+2212 before the negative numbers and times of axes, in both page styles. `PGNUMB` still returns a hyphen. |
| `b60bc95` | Guesses which hyphens in a program's text are minus signs, on PGPLOT's pages. This is a heuristic, and can be left out. |

## Changes for programs that call Giza's own functions

These functions behave differently from those of `main`, in both page styles unless a line says otherwise.
Their versions for single precision and for Fortran change with them.

Arguments that make no sense:

- `giza_set_viewport` ignores a viewport whose edges are equal or in the wrong order.
  It took the default viewport for equal edges, and exchanged those in the wrong order.
  It no longer prints the edges on standard output.
- `giza_set_window` and `giza_set_window_equal_scale` ignore a window if both ends of an axis are equal, where they took the default window.
  That is a warning now, and was an error.
- `giza_set_environment` draws no box then.
- `giza_set_colour_index` takes color 1 for a number that does not exist, and `giza_set_fill` takes hollow.
  Both ignored such a number.
- `giza_set_arrow_style` takes any angle and any cutback.
- `giza_circle` draws a circle for a negative radius, whose size is that of the radius.

Areas and arrows:

- `giza_polygon` leaves the parts of an area empty that its outline goes around twice, as in the middle of a star.
  That is also so for hatched areas.
- `giza_set_hatching_style` counts the lines from the zero of the world coordinates, and the phase moves them sideways.
  A distance of 0 is 1, and a negative one draws no lines.
  The first is a warning now, and was an error when something was filled.
  In Giza's own style the smallest distance is one unit of the device.
- `giza_arrow` draws no line around a solid head, which is slightly smaller for that, and keeps the fill style that was set.
  An arrow without length is a dot, if lines have round ends.

Axes, numbers and curves:

- `giza_box_time` chooses other ticks, writes the leading zeros of fractions of a second, and has other first and last labels.
  An interval that is too small or too large for the axis is a warning now, and was an error.
- `giza_box_time_float` is for a window in single precision, so that at large times it can have other labels at the ends of an axis than `giza_box_time`.
- Numbers are equal only if they are exactly the same, so world coordinates can be as small as 1.E-37.
- `giza_function_x`, `giza_function_y` and `giza_function_t` leave 5% on both sides of the curve.
- `giza_print_id` writes the date in English in all languages.
- `giza_box`, `giza_axis` and `giza_box_time` draw U+2212 before negative numbers, where they drew a hyphen.
  `giza_format_number` still returns a hyphen.

Devices:

- `giza_get_device_id` returns 0 if no device is open.

## Differences from PGPLOT that remain

PGPLOT here is Tim Pearson's library, version 5.2.
Starlink's build of Giza turns PGPLOT's page style on, which applies to PostScript, PDF, SVG and PNG files.
The windows of `giza-window`, which are `/GWM`, `/XSERVE` and `/XWINDOW`, have PGPLOT's pages in both styles.

### On PGPLOT's pages

Text:

- Text is drawn in the fonts of the computer and not with PGPLOT's lines, so most of it is narrower.
  The line width that `PGSLW` sets does not make it bolder.
- The box that `PGQTXT` returns has PGPLOT's margin around the letters of another font, so its sides are in slightly different places.
  For the default size of text those of a capital differ by up to 0.03 inch.
- `PGLEN` returns the length of what is drawn.
  PGPLOT's differs from that for superscripts and subscripts, which it measures at 0.6 of the size and draws at 0.75, and for `\b`, which it ignores.
- A `-` in the text of a program is the short hyphen of the font, unless it seems to be a minus sign, which is drawn as U+2212.
  This is a heuristic, as nothing in the text says which one is meant.
  PGPLOT's own fonts draw every `-` as a line that is as long as a minus sign.
  With `PGPLOT_PS_FONT`, PGPLOT draws the font's hyphen for every `-` in PostScript files.
  A digit has to follow the `-`, or a point and a digit, and there can be no letter, digit, graph marker or one of `._-)]}` directly before it, except for the `E` or `e` of a number.
  So `x = -1`, `10\u-5\d` and `1.5E-3` have minus signs, and `2026-12-31`, `10-20` and `NGC-1068` have hyphens.
  It guesses wrong for `5 -10`, if that is a range, and for `x-1`.
  `\(2231)` is always a minus sign, and `\m45` is always a hyphen.
  AST formats the numbers on KAPPA's axes, so all their minus signs come from this heuristic (`b60bc95`) and none from `dd1361a`: without it they are hyphens, and `test_minus_signs` in KAPPA's `filedevice_test.py` fails.
- Capitals are equally high in all the fonts that `PGPLOT_PS_FONT` names.
  PGPLOT's are 10% higher in Times and Helvetica and 20% higher in New Century, and 14% lower in Courier.
- `\(nnnn)` with the number of a letter draws that letter in the current font.
  PGPLOT draws it in the font that the number belongs to, so `\(0001)` is a small A.
- 31 of PGPLOT's symbols, such as `\(0236)` and `\(2296)`, have no character and are left out with a warning.
- The sun `\(2281)` is 6% wider and higher.
- The arrows are longer, `\(2261)` and `\(2263)` by 48% and `\(2262)` and `\(2264)` by 39%.
  `PGLEN` returns 13% more than PGPLOT's for the first two and 9% less for the others.
- Marker characters in strings have the sizes of PGPLOT's PostScript markers in PostScript, PDF and SVG files.
  PGPLOT uses those of its font, so Giza's `\m8` and `\m9` are 30% smaller there, and `\m12`, `\m13` and `\m18` are 16 to 46% larger.
- The boxes that `PGQTXT` returns for `\m8` to `\m10`, `\m19` and `\m28` to `\m31` are 0.024 to 0.048 inch wider than PGPLOT's, at the default size of text, and most of them are higher too.
  That of `\m11` is 0.048 inch less high, so the marker reaches out of it.

Markers and lines:

- Markers 10, 12, 18 and 28 to 31 have the right size and slightly different shapes.
  Marker 10 has smooth sides, the lower points of the stars are a little lower, and the arrow heads have two lines and not four.
- Large filled markers on PNG are solid, where PGPLOT leaves gaps between its lines.
- The dashes of `PGRECT` and `PGARRO` are in other places, as Giza draws the sides of a rectangle and the shaft of an arrow in another direction.
- The lines of a hatched area all start at the same place in the pattern of dashes, and the next line starts there too.
  PGPLOT carries the pattern on through them.
- After a change to a thinner line the pattern goes on where PGPLOT's does.
  PGPLOT also draws a short piece backward from the start of the line there, which Giza does not.
- A line on the edge of the viewport has half its width in PostScript, as Giza cuts it there.
- Lines and text are smoothed on PNG and in windows.

Contours:

- `PGCONL` draws the contour itself, with a gap at each label that is as wide as the text, without PGPLOT's margin.
  PGPLOT draws only the labels, each on a box in color 0 that hides the line of an earlier `PGCONT`.
  In Giza that line stays visible below the label.
- `PGCONL` counts its intervals along the line from its start, so the labels are in other places, and their baseline and not their middle is on the contour.
- `PGCONX` calls the user's routine for each piece of a contour by itself, in the order of the grid, so a pattern of dashes does not run along the contour.
  It does not dash negative contours, and it leaves a short gap where a contour goes exactly through a point of the grid.
  It has a copy of the code that `PGCONT` used before `b4aa5a0`.

Colors:

- The highest color number for images is 271 and not 255, so `PGQCIR` returns 16 and 271 and images have 256 colors and not 240.
- The color numbers 272 to 335 are for `PGSCI`, `PGSCR` and `PGPIXL` only, and have the first color 1 of the device until they are set.
  `PGQCOL` returns 271.
- A color number that is changed after something was drawn in it does not change the drawing on PNG or in a window.
  Color 0 is the exception on PNG, and in a window it is the background from the next page on.
- Color numbers from 16 up are a ramp of grays until they are set.
  In PGPLOT they are black in PostScript and one gray on PNG.
- `PGGRAY` draws in the shades that there are if `PGSCIR` leaves 16 color numbers or fewer, and sets their colors.
  PGPLOT then draws random dots in color 1, between which what was drawn before is seen, and sets no colors.
  If the first number for `PGSCIR` is above the second, `PGGRAY` draws nothing and gives a warning, as `PGIMAG` does in both, and PGPLOT draws those dots.
- A PDF or SVG page has no background, and an area that is filled in color 0 while that is white is a hole in it.
  Lines, text and other marks in color 0 are painted, and so are an area whose outline crosses itself and every area if color 0 is not white.
  On a page with thousands of such areas over thousands of lines the last ones can be painted too.
  PGPLOT has neither type of file.
- Giza has transparent colors, and PGPLOT does not.
  One transparent item makes the whole page of a PostScript file a bitmap.

Files:

- A file that is there is only replaced if something is drawn or the page is erased.
  PGPLOT replaces a PostScript file as soon as the device is opened.
- If there is no such file and nothing is drawn, `PGPAGE` leaves a file with one empty page, and without it there is no file.
  PGPLOT leaves a PostScript file without pages.
- Each page of a PNG or SVG device is a file, and from the second one on the number is before the extension, as in `plot_2.png`, where PGPLOT has `plot.png_2`.
- If a program ends without closing the device, there is no new PostScript or PDF file, and an older one stays.
  PGPLOT leaves the part of a PostScript file that it has written.
- A PNG file is one pixel smaller each way than PGPLOT's when `PGPAP` sets its size.
- With `/APPEND` a PDF or SVG file is added to, and the page keeps the size that it has in the file.
  The first `PGPAGE` does not clear the page, and later ones do.
  The file is replaced when the device is closed, and stays as it is if nothing is drawn or if the new one cannot be written.
  PGPLOT has neither type of file, and ignores `/APPEND` for PostScript and PNG files, as Giza does.
- `/APPEND` is an error for a PDF or SVG file without a list of what is drawn, such as one of another program.
- A PDF or SVG file has the list of what is drawn in it, which no viewer shows.
  Giza writes a file without one, and gives a warning, if something in it is of a kind that a list cannot have: letters that are larger than 8 inches, or a font in several colors or from a file.
  That is also so if drawing it again could take many seconds or too much memory, of which a small file can have 700 MB and a large one up to 2 GB.
  About 700,000 dots, 600,000 small circles, 450,000 markers, 500,000 separate lines or one line through 1.9 million points are within that.
  So are at least 5 images of 3000 by 3000 pixels in an SVG file and 11 in a PDF file, and more of them if their pixels differ.
  In an SVG file it is also so if the images that `giza_render` continues beyond their sides cover more than about 900 square inches, and in both types if the area that one of them is padded to has more than 32,760 of its pixels along a side.

Windows:

- `/GWM`, `/XSERVE` and `/XWINDOW` are windows of `giza-window`, on X11, Wayland and macOS, and need neither GWM nor `pgxwin_server`.
  `/GWM` and `/XSERVE` differ only in the name and the size of a new window, and a name is the same window for both.
- `NAME/XSERVE` can have any name, where PGPLOT takes a number and a display.
- `/XWINDOW` always has a new window.
  A number before it is only in the title, and a display before it has to be the one in `DISPLAY`.
- A new window has the size, the place, the colors, the title and the iconic state that `~/.Xdefaults` has for `giza` or `gwm`, and without a line there the colors that `PGPLOT_BACKGROUND` and `PGPLOT_FOREGROUND` name.
  One that is there keeps those that it was made with.
  Lines for `pgxwin`, which is PGPLOT's program for windows, have no effect.
- The first thing that is drawn clears a window, as in PGPLOT, also without a call of `PGPAGE`.
  A polygon, an image or a dot of `PGPT` with -1 that is wholly outside of the viewport does not, where PGPLOT begins a new picture for it.
- With `/APPEND` the first `PGPAGE` does not clear the window, and later ones do.
  PGPLOT never clears a `/GWM` window then, and ignores `/APPEND` for `/XSERVE`.
  A window with a plot on it keeps its size until it is cleared, as a file does, and `PGPAP` gives a warning.
- Several programs can ask for the cursor of one window, and get it one after the other.
  The window comes to the front and has the keyboard while a program waits.
  A program that waits for a click before it clears the window keeps no other one from the cursor, and gets a click only if nobody waits for the cursor.
  A program that jumps out of `PGCURS` keeps the cursor until it uses the window again.
- `PGCLOS` waits until `giza-window` has painted everything.
  If a program has left a wait by a jump, and `giza-window` still does not answer, `PGCLOS` gives it five seconds and then closes the device with an error.
- If the window system does not let a program place the pointer, as with some on Wayland, the cursor starts at the position that `PGCURS` or `PGBAND` asks for, and stays there until the pointer moves.
- If the user closes the window while a program waits, `PGCURS` and `PGBAND` return 0 and a character of 0, and the next call opens it again.
- A window that the user closes keeps its size and what is drawn in it, and the next program that opens it shows it again.
  That lasts until `giza-window` ends, which is an hour after the last window was closed, or at once with Command-Q on macOS.
  In a session of `ssh` it is a minute, as `ssh` waits at the end for all programs that use its display.
  It also waits for a window that is open, and `giza-window stop` closes all windows and ends at once.
- When what is drawn in a window takes more than 500 megabytes, the older half becomes an image, which is not sharper in a larger window.

### In both page styles

- `PGDRAW` goes on from, and `PGQPOS` returns, the end of the last line that Giza draws, which is not PGPLOT's where Giza draws other lines or draws them in another order.
  That is so after `PGCONT`, `PGCONX`, `PGCONS`, `PGCONB` and `PGCONL`, and after `PGAXIS` where its ticks differ.
  `PGPIXL` never moves the pen, where PGPLOT's does if the pixels of the image are smaller than those of the device.
- The width and the height of a panel are a whole number of pixels, points or, on PGPLOT's print pages, thousandths of an inch.
  If the size of the page is not a multiple of that, each panel is up to one of them smaller than PGPLOT's, and the panels leave a strip free at the right and at the top.
- `PGPANL` with a panel that does not exist selects the first column or row, where PGPLOT gives a warning and stays in the current panel.
- `PGSCLP` with 0 turns clipping off until there is a call with 1.
  PGPLOT clips again when the viewport, the window, the panel or the page changes, though `PGQCLP` returns 0 all the time.
  The next `PGBOX`, `PGAXIS`, `PGGRAY` or `PGSCLP` with 0 ends that, and so does `PGUNSA` if there was no clipping at the `PGSAVE`.
  A call with 1 clips from the next viewport, panel or page on, where PGPLOT clips at once.
- `PGSAVE` and `PGUNSA` do not keep whether there is clipping, where PGPLOT's do.
- `PGOLIN`, `PGNCUR` and `PGLCUR` also take keys that PGPLOT does not have: Return for `X`, Backspace for `D`, and `q` or Escape, which return no points.
  A `MAXPT` of 0 or less is an error, where PGPLOT refuses each `A`.
  What `D` erases of lines, and of symbols that are drawn with lines, is wider by one pixel on each side than what was drawn, as lines have smooth edges.
  Characters and the filled polygons -3 and below keep faint edges, and in Giza's own style dots and filled symbols do too.
  The windows of the X11 and macOS devices of Giza, which are there without `giza-window`, leave the pointer where it is.
- `PGBOX` calculates in double precision, and PGPLOT in single precision.
  So it draws some numbers, ticks and grid lines at the end of an axis that PGPLOT leaves out, for example -1.4 on an axis from -1.4 to -1.7.
  A narrow window at large values, such as a day of a Julian date, has its numbers and ticks in the right places, where PGPLOT writes `*` or wrong numbers.
- `PGBOX` can choose another interval where the best one is on the limit between two.
  With large numbers it has 0.2 on an axis from 1.9 to 2.9 and 0.02 on one from 0 to 0.1, where PGPLOT has 0.5 and 0.05.
  PGPLOT's rounding decides there, so it can have different intervals on two axes of the same length.
- `PGTBOX` writes the label at the end of an axis also where PGPLOT's rounding leaves it out, for example at 0.36 on one from 0.36 to 0.45.
  On some axes that run towards zero PGPLOT writes no labels, for example from 1.8 to 0.4 and from -1.8 to -0.4.
  With hundredths or thousandths of a second such a label can be outside the axis by about half of its last digit, for example `56.06` on one from 78956.0625 to 78956.1875.
- `PGTBOX` can leave out the label at an end of an axis if the numbers of single precision are far apart there, for example both on one from 600000.1 to 600000.7 seconds.
  That can be from 524288 seconds on with tenths in the labels, from 131072 with hundredths and from 16384 with thousandths, and with other labels where such numbers are as far apart as the ticks.
  PGPLOT writes most of these labels, but has some labels there in the wrong place, with the wrong time or twice.
- `PGRND` can return the next larger number for one that is round already, for example 0.5 and not 0.2 for 0.2.
  `PGAXIS` chooses its interval in the same way, for example 0.5 and not 0.2 on an axis from 0.1 to 1.1.
- `PGBOX` draws the grid of option `G` only when option `T` is also given, and with option `A` it leaves out the tick at 0.
- `PGAXIS` with a given step can leave out the tick and the number at the end of an axis, for example at 1 on an axis from 0 to 1 with a step of 0.2.
  From a larger to a smaller value it draws none at all.
  With option `L` it has a number at every power of ten and ticks between them, where PGPLOT takes larger steps on a long axis.
- If `PGVECT` chooses the scale and the transformation rotates the array, the longest arrow is as long as the smaller distance between two elements.
  PGPLOT takes the smaller of `TR(2)` and `TR(3)` together and `TR(5)` and `TR(6)` together, which is another length unless both directions have the same scale.
  An element that is blank in only one of the two arrays counts for the longest arrow, and in PGPLOT it does not.
- `PGCONF` also fills where the value is equal to the second level, and PGPLOT only where it is below it.
- `PGCONT` and `PGCONL`, and also `PGCONX`, divide each cell between four elements into four triangles that meet at its center, which has the mean of the four, and PGPLOT draws a straight line from edge to edge.
  So a contour of a coarse array has other corners.
  In a saddle, where the level crosses all four edges of a cell, one loop can be two, or the reverse.
  Giza connects the two corners above the level if the mean is not below it, and otherwise the two below it.
  PGPLOT connects the two below the level, except in some cells where a closed contour comes back to its start.
  Giza's way stays, as it is better.
  On random smooth functions with a known contour, and 3 to 10 elements to the shortest wave, its lines are 0.6 to 4.2% closer to that contour.
  With 3 or 4 elements it connects 65 to 72% of the saddles in the right way, and PGPLOT 46 to 54%.
- `PGCONS` and `PGCONB` draw the same lines as PGPLOT, but join the pieces of all cells to lines, so that dashes go on around a contour.
  A contour around a single element that is equal to the level has no length, and is a dot in PGPLOT only.
  A cell with a NaN or an infinite element at a corner is left out, where PGPLOT calls `PGMOVE` and `PGDRAW` with coordinates that are NaN.
- On a page with panels `PGERAS` erases the whole page, where PGPLOT erases the current panel.
  `PGIDEN` writes in the lower right corner of the page, where PGPLOT writes in that of the first column of panels.
- `PGHIST` can have more than 200 bins, which PGPLOT refuses.
  With option 3 it draws all the bins as one area, and PGPLOT draws each by itself, between which fine lines can be seen.
- `PGCTAB` calculates the contrast in another way unless it is 1, and ignores the brightness.
- `PGFUNX`, `PGFUNY` and `PGFUNT` take any number of points, where PGPLOT uses 1000 in the first and refuses more in the others.
- `PGUNSA` does not take the pen back to where it was at the `PGSAVE`.
- `PGQCS`, `PGQVP` and `PGQVSZ` return device units if `UNITS` is not valid, where PGPLOT returns fractions of the page, and `PGLEN` returns a length where PGPLOT returns nothing.
- `PGSLS` with 6 is a line with long dashes, which PGPLOT does not have.
- `PGERRB` with a `DIR` of 7 fills the area between the points and the upper ends of the errors, with 8 that between the points and the lower ends, and with 9 that between both ends.
  PGPLOT draws nothing.
- `PGCIRC` with a negative radius draws a circle, where PGPLOT draws an octagon of that size.
  Areas in fill style 1 without a width or a height are not seen, where PGPLOT draws a thin line.
- `PGSCH` with a negative size sets it to 0, and PGPLOT keeps the number.
- The file name `-` makes a file with that name, where PGPLOT writes to standard output.
- A file name that ends in `.png`, `.svg`, `.pdf`, `.ps`, `.eps` or `.mp4` needs no type, and PGPLOT takes the one in `PGPLOT_TYPE`.
- Without `PGPLOT_DEV` a blank device name is an error, and an empty answer to the question for a device opens a window if Giza has one.
  PGPLOT opens the null device for both.
- `PGPLOT_BUFFER` and `PGPLOT_IDENT` are not read.
  With them PGPLOT starts to buffer its output when a device is opened, and writes the user's name and the date on the pages of a PostScript file.

### Where Giza's own page style is used

- `PGSCR` takes a value outside 0 to 1 as the nearer of the two, where PGPLOT refuses the color with a warning.
- `PGGRAY` draws the foreground level white and the background level black, whatever the colors 1 and 0 are, and a gray bar of `PGWEDG` is always black at the lower level.
  `PGIMAG` draws the same image if its two levels are exchanged.
- `/EPS`, `/NULL` and Giza's own X11 and macOS windows always have Giza's own page, with its size, text and line widths.
  The box that `PGQTXT` returns has no margin there.
- `PGPT` draws the letter A for all symbols above 127.
- When that style is chosen for the other devices, the Fortran `PGOPEN` starts with white on black for PostScript, PDF and SVG files, and `cpgopen` with black on white.
