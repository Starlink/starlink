# Upstream packages of the Tcl/Tk stack

Each package under `thirdparty/tclsys` is a repository with the unmodified upstream releases on its `vendor` branch, each tagged with its version, and Starlink's version on `master`.
`git diff <tag> master` in a package is exactly Starlink's change.
This file records, for each package, the release in use and a ruling on every file Starlink changes:

- *kept*: the change is still needed, with the reason;
- *replaced*: the same effect is had some other way, named here, without changing the upstream file;
- *dropped*: the change is no longer needed, with the evidence.

`docs/superpowers/checks/tclstack/carried.py` checks these rulings against the repositories.

## Tcl

- Release: Tcl 8.6.19, <https://sourceforge.net/projects/tcl/files/Tcl/8.6.19/tcl8.6.19-src.tar.gz>, SHA-256 `667c2d3302c90d9d8c7285a3de744ee8ad97e725b959b4049a0f45a1d7a65238`.
- Vendor tag: `v8.6.19`.
- Starlink's files, which are not in the release:
  - `.gitignore`: *kept*, the build products.
  - `bootstrap`: *kept*, the Starlink bootstrap.
  - `component.xml.in`, `component.xml`: *kept*, the Starlink component description, with the version 8.6.19.
  - `configure.ac`: *kept*, the Starlink configuration, which configures `unix` and installs from it. Its install command installs the private headers (`tclInt.h` and the others, which BLT and skycat use) in place of the bundled packages, by setting `INSTALL_PACKAGE_TARGETS=install-private-headers`, and adds the link `tclsh` to `tclsh8.6`.
  - `Makefile.am`: *kept*, runs `binaries libraries doc` in `unix` for `all`, which leaves out the packages bundled in `pkgs`; Starlink builds itcl and the others separately.
- Changes to upstream's files:
  - `unix/Makefile.in`: *replaced*. It left the bundled packages out of `all` and `install`, installed the private headers and made the `tclsh` link; the wrapper's make targets, variables and install command now do these.
  - `unix/configure.in`: *replaced*. It added `AC_PROG_LN_S` for the `tclsh` link, which the wrapper's `configure.ac` now does, and disabled upstream's Darwin settings except the install name; 8.6.19's settings are used unchanged, and they include the install name. `unix/configure` is upstream's, not regenerated.
  - `make.config.in`: *dropped*; nothing in Starlink reads `make.config`.
  - `generic/tclClock.c`: *dropped*. It defined `HAVE_TM_ZONE` on Cygwin, where the configure test failed; Starlink is not built on Cygwin.
  - `library/init.tcl`: *dropped*. It retried `source tclIndex` when `open` failed, for virtual file systems; nothing in Starlink uses tclvfs, a starkit or zipfs (searched in `applications`, `libraries`, `thirdparty/eso` and `thirdparty/tclsys/tcllibs`).
- Tests: `make test` in `unix` passes 43937 of 47334 tests, skips 3396 and fails one, `unixFCmd-21.1`, whose new directory inherits the set-group-ID bit of the build directory on its file system (`042777` for `040777`); the test passes with `-tmpdir` in a directory without that bit. Tcl's own files are upstream's unchanged, so upstream's build behaves the same.

## Tk

- Release: Tk 8.6.19, <https://sourceforge.net/projects/tcl/files/Tcl/8.6.19/tk8.6.19-src.tar.gz>, SHA-256 `819e4b60ff0ff37595673d69848a90377503366728a310ec9c7af0ef4eb7d013`.
- Vendor tag: `v8.6.19`.
- Starlink's files, which are not in the release:
  - `.gitignore`: *kept*, the build products.
  - `bootstrap`: *kept*, the Starlink bootstrap.
  - `component.xml.in`, `component.xml`: *kept*, the Starlink component description, with the version 8.6.19.
  - `configure.ac`: *kept*, the Starlink configuration, which configures `unix` and installs from it. Its install command installs the public and private headers, adds `tk3d.h` and `tkFont.h`, which BLT includes (`blt/wizeblt/generic/bltTkInt.h`), and adds the link `wish` to `wish8.6`.
  - `Makefile.am`: *kept*, runs the make targets in `unix`.
- Changes to upstream's files:
  - `unix/Makefile.in`: *replaced*. It installed `tk3d.h`, `tkFont.h` and the other private headers and made the `wish` link; the wrapper's install command now does these.
  - `unix/configure.in`: *replaced*. It added `AC_PROG_LN_S` for the `wish` link, which the wrapper's `configure.ac` now does. `unix/configure` is upstream's, not regenerated.
  - `make.config.in`: *dropped*; nothing in Starlink reads `make.config`.
  - `unix/tkUnixFont.c`: *dropped*. It avoided writing through a `const char *` in `FindSubFontForChar`; 8.6.19 casts the pointer itself, and the file compiles without warnings.
  - `generic/tkFrame.c`: *dropped*. It set `length` before `Tcl_GetStringFromObj`, which always sets it; the file compiles without warnings.
  - `generic/tkCanvImg.c`: *dropped*. It exported `getTkImageType`, through which RTD replaced the PostScript procedure of the canvas `image` item to print only the visible part of a large image. RTD's `rtdimage` type now has its own image PostScript procedure (`RtdImage::postscript` in skycat), so nothing uses the item type.
  - `generic/tkImage.c`: *dropped*. It corrected `Tk_PostscriptImage`, which reads the region at the requested offset from a pixmap holding it at 0,0 (see "To report"). Tk's callers always ask for the region at 0,0; only RTD's replacement of the `image` item asked for another, and that replacement is gone.
  - `generic/tkCanvLine.c`: *kept*. A stippled line's arrowheads are drawn after a `grestore gsave`, which discards the color set for the line, so in PostScript they come out black. `ArrowheadPostscript` sets the color again, taking the active or disabled color when the line uses one. Tested by `canvPs-7.1` to `canvPs-7.3`, which fail without the change.
  - `tests/canvPs.test`: *kept*, the tests `canvPs-7.1` to `canvPs-7.3` for the arrowhead color.
- Tests: `make test` in `unix`, under Xvfb, passes 9225 of 10090 Tk tests and skips 865, and passes 551 of 572 ttk tests and skips 21, with no failures.
- RTD's PostScript for an image larger than its canvas, printed zoomed and scrolled from a canvas with a border, and printed where the image fits across but not down, renders the same, pixel for pixel, as with the old Tk and the old replacement of the `image` item.

## To report

Drafts for the upstream maintainers; none has been sent.

### Tk: stippled line arrowheads lose their color in PostScript

In Tk 8.6.19 and 9.0.3, `canvas postscript` draws the arrowheads of a line with `-stipple` in black whatever the line's `-fill`.
`LinePostscript` sets the color and strokes the line, then writes `grestore gsave` before each arrowhead, which discards the color; `ArrowheadPostscript` sets the color only when there is no stipple.
A fix is to call `Tk_CanvasPsColor` with the line's color (or its active or disabled color) in `ArrowheadPostscript` after the path.
To reproduce:

```tcl
canvas .c; pack .c
.c create line 10 50 90 50 -arrow last -fill red -stipple gray50 -width 3
update
set ps [.c postscript -prolog 0]
string range $ps [string last "grestore gsave" $ps] end
# expected to contain "1.000 0.000 0.000 setrgbcolor"
```

### Tk: `Tk_PostscriptImage` outputs the wrong part of an image without a PostScript procedure

For an image type without its own PostScript procedure, `Tk_PostscriptImage` draws the region `x`, `y`, `width`, `height` into a pixmap at 0,0 and then calls `TkPostscriptImage` with `x` and `y`, which reads the pixmap from `x`, `y`.
With a nonzero offset the output is shifted, or partly outside the pixmap.
A fix is to pass 0,0 to `TkPostscriptImage` in `generic/tkImage.c`.
Tk's own callers pass 0,0, so only extensions calling `Tk_PostscriptImage` with an offset see it.
