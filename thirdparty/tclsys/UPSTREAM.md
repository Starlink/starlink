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
  - `generic/tkCanvImg.c`: *dropped*. It exported `getTkImageType`, through which RTD replaced the PostScript procedure of the canvas `image` item to print only the visible part of a large image. RTD's `rtdimage` type now has its own image PostScript procedure (`RtdImage::PostscriptImage` in skycat), which the `rtdimage` types that Skycat and GAIA register in its place use too, so nothing uses the item type.
  - `generic/tkImage.c`: *dropped*. It corrected `Tk_PostscriptImage`, which reads the region at the requested offset from a pixmap holding it at 0,0 (see "To report"). Tk's callers always ask for the region at 0,0; only RTD's replacement of the `image` item asked for another, and that replacement is gone.
  - `generic/tkCanvLine.c`: *kept*. A stippled line's arrowheads are drawn after a `grestore gsave`, which discards the color set for the line, so in PostScript they come out black. `ArrowheadPostscript` sets the color again, taking the active or disabled color when the line uses one. Tested by `canvPs-7.1` to `canvPs-7.3`, which fail without the change.
  - `tests/canvPs.test`: *kept*, the tests `canvPs-7.1` to `canvPs-7.3` for the arrowhead color.
- Tests: `make test` in `unix`, under Xvfb, passes 9225 of 10090 Tk tests and skips 865, and passes 551 of 572 ttk tests and skips 21, with no failures.
- RTD's PostScript for an image larger than its canvas, printed zoomed and scrolled from a canvas with a border, and printed where the image fits across but not down, renders the same, pixel for pixel, as with the old Tk and the old replacement of the `image` item.

## itcl

- Release: itcl 4.3.9, the copy in Tcl 8.6.19's `pkgs/itcl4.3.9` (<https://sourceforge.net/projects/tcl/files/Tcl/8.6.19/tcl8.6.19-src.tar.gz>, SHA-256 `667c2d3302c90d9d8c7285a3de744ee8ad97e725b959b4049a0f45a1d7a65238`), which is newer than the last release on its own (4.2.3 at <https://sourceforge.net/projects/incrtcl/>).
- Vendor tag: `v4.3.9`.
- The Starlink wrapper `thirdparty/tclsys/itcl` (its `configure.ac`, `Makefile.am` and `component.xml.in`) builds itcl, itk and iwidgets; it is in the main repository, not the itcl one.
  Its `tclconfig` is a link to itcl's, which itk's `configure` uses through `../tclconfig` as in upstream's bundle; its install command links the libraries that itcl and itk install in their package directories (such as `lib/itcl4.3.9/libitcl4.3.9.so`) into `lib`, where GAIA and CCDPACK link them with `-litcl4.3.9` and `-litk4.2.3`.
  Its `make.config`, which nothing reads, is gone.
- Changes to upstream's files:
  - `.gitignore`: *kept*, the build products; 4.3.9 has none of its own.
  - `generic/itclCmd.c`: *kept*, two changes ruled separately:
    - the array name in `itcl::scope` ends at the first `(`, as in Tcl, so that an index holding parentheses, such as `values_(label(1))`, works (see "To report"); GAIA's 341 calls of `scope` on array elements build their indices at run time. Tested by `scope-6.1`, which fails without the change;
    - the name `scope` gives a common variable, set from the class object's namespace, is *dropped*: 4.3.9 names common variables correctly (checked for public, protected and private commons), while with the change 4.2.3 left out the variable's name.
  - `tests/scope.test`: *kept*, the test `scope-6.1`.
  - `tclconfig/tcl.m4`, `configure`: *kept*, the macOS install name `@rpath/` for the shared library, so that an installation can be moved; `configure` is upstream's with the same one-line change, not regenerated.
  - `Makefile.in`: *replaced*. It installed the libraries in `lib` instead of `lib/itcl4.3.9`, which the wrapper's links now do, and built `itclsh`, which is *dropped*: only obsolete makefiles use it.
  - `tclAppInit.c`: *dropped*, the main program of `itclsh`.
  - `pkgIndex.tcl.in`: *replaced*. It loaded the library from `lib`; the library is in the package directory again.
  - `configure.ac`: *dropped*. It used Tcl's public headers in place of the private ones; Tcl's install command now installs the private headers, as Tcl's ruling says.

## itk

- Release: itk 4.2.3, <https://github.com/tcltk/itk/archive/refs/tags/itk-4-2-3.tar.gz>, the GitHub mirror of the tag `itk-4-2-3` at <https://core.tcl-lang.org/itk>, SHA-256 `bc5ed347212fce403e04d3161cd429319af98da47effd3e32e20d2f04293b036`. It is the last tagged release, and the one Fedora packages; later version numbers, up to 4.2.7, are on the trunk without a tag or release file.
- Vendor tag: `v4.2.3`.
- Changes to upstream's files:
  - `.gitignore`: *kept*, upstream's with the build products it leaves out and the `tclconfig` link that `configure` makes.
  - `configure`: *kept*, the macOS install name `@rpath/` for the shared library, as for itcl; 4.2.3 has no `tclconfig` of its own, so the change is in upstream's generated `configure`.
  - `tclconfig/tcl.m4`: *dropped*; 4.2.3 uses the bundle's `tclconfig`, which is itcl's.
  - `library/Toplevel.itk`: *replaced*. It created the hull of the next `itk::Toplevel` with `-use $::gaiauseid`, for GAIA's tabs; `TabbedGaia.tcl` now sets `*Gaia.use` in the option database, from which Tk's `toplevel` takes `-use`, while it creates a tab's GAIA. GAIA's own copy of the file, which its `tclIndex` loaded in place of itk's, is removed. The change also removed the destructor's deletion of the hull component and of the remaining components, with no reason recorded; 4.2.3's destructor is used.
  - `Makefile.in`: *replaced*. It installed the libraries in `lib`, which the wrapper's links now do, and `itkConfig.sh` in `lib`; nothing reads `itkConfig.sh`, and 4.2.3 installs it in its package directory.
  - `pkgIndex.tcl.in`: *replaced*, as for itcl.
  - `configure.in`: *dropped*. It installed `itkDecls.h`, which `itk.h` includes, used Tcl's public headers, and generated `itkConfig.sh`, which 4.2.3 generates itself.
    4.2.3 installs `itk.h` without `itkDecls.h`, so `itk.h` cannot be compiled against (reported below).
    CCDPACK, the one Starlink program that included it, now loads Itcl and Itk with `package require`, and BLT's `#include "itk.h"` is under `HAVE_ITK_H`, which its configure never defines.
  - `itkConfig.sh.in`: *dropped*, with `configure.in`.

## TclX

- Release: TclX 8.6.3, the tree of the tag `v8.6.3` at <https://github.com/flightaware/tclx>; it is the newest 8.6 release, and 9.0.0 needs Tcl 9.
- Vendor tag: `v8.6.3`.
- Changes to upstream's files:
  - `.gitignore`: *dropped*; 8.6.3's own `.gitignore` covers the build products.
  - `Makefile.in`: *replaced*. It installed the shared library in `lib`, where GAIA links it with `-ltclx8.6`, and made `pkgIndex.tcl` load it from there, so the test suite could not load it from the build directory; the library stays in its package directory and the wrapper links it into `lib`, as for itcl.
  - `configure.in`: *kept*, the macOS install name `@rpath/` for the shared library, as for itcl, which GAIA's programs and libraries search; TEA 3.9 records none on Darwin.
  - `tclconfig/tcl.m4`: *dropped*.
    Of its changes, the Cygwin case is TEA 3.9's own, and Darwin's install name is in `configure.in`.
    `CC="$CC $CFLAGS"` put CFLAGS on the link line; the build passes no link-only flags in CFLAGS, and by autoconf's convention such flags belong in LDFLAGS.
    Removing `-fomit-frame-pointer` allowed `-pg`, which no Starlink build uses.
  - `generic/tclExtdInt.h`: *dropped*; 8.6.3 calls `Tcl_Panic`, and reads `errorLine` with `Tcl_GetErrorLine`, itself.
  - `generic/tclXdup.c`: *dropped*; 8.6.3 calls `Tcl_Panic`, and reads `errorLine` with `Tcl_GetErrorLine`, itself.
  - `generic/tclXfcntl.c`: *dropped*; 8.6.3 calls `Tcl_Panic`, and reads `errorLine` with `Tcl_GetErrorLine`, itself.
  - `generic/tclXhandles.c`: *dropped*; 8.6.3 calls `Tcl_Panic`, and reads `errorLine` with `Tcl_GetErrorLine`, itself.
  - `generic/tclXprofile.c`: *dropped*; 8.6.3 calls `Tcl_Panic`, and reads `errorLine` with `Tcl_GetErrorLine`, itself.
  - `generic/tclXselect.c`: *dropped*; 8.6.3 calls `Tcl_Panic`, and reads `errorLine` with `Tcl_GetErrorLine`, itself.
  - `generic/tclXsignal.c`: *dropped*; 8.6.3 calls `Tcl_Panic`, and reads `errorLine` with `Tcl_GetErrorLine`, itself.
  - `generic/tclXstring.c`: *dropped*; 8.6.3 calls `Tcl_Panic`, and reads `errorLine` with `Tcl_GetErrorLine`, itself.
  - `generic/tclXutil.c`: *dropped*; 8.6.3 calls `Tcl_Panic`, and reads `errorLine` with `Tcl_GetErrorLine`, itself.
  - `win/tclXwinOS.c`: *dropped*; 8.6.3 calls `Tcl_Panic`, and reads `errorLine` with `Tcl_GetErrorLine`, itself.
  - `unix/tclXunixOS.c`: *dropped*; 8.6.3 no longer declares `floor` and `ceil` itself.
  - `library/tclx.tcl`: *dropped*; 8.6.3's `tclx.tcl` sources its library files, which the index replaced for a standalone binary Starlink no longer builds.
  - `library/tclIndex`: *dropped*; 8.6.3's `tclx.tcl` sources its library files, which the index replaced for a standalone binary Starlink no longer builds.
  - `unix/config/config.guess`: *dropped*; 8.6.3 uses `tclconfig`.
  - `unix/config/config.sub`: *dropped*; 8.6.3 uses `tclconfig`.
  - `unix/config/install-sh`: *dropped*; 8.6.3 uses `tclconfig`.
  - `unix/config/install.sh`: *dropped*; 8.6.3 uses `tclconfig`.
  - `unix/tools/bldmanhelp`: *dropped*; 8.6.3 has its own tools in `unix/tools`.
  - `unix/tools/cphelpdir`: *dropped*; 8.6.3 has its own tools in `unix/tools`.
  - `unix/tools/cpmanpages`: *dropped*; 8.6.3 has its own tools in `unix/tools`.
  - `unix/tools/instcopy`: *dropped*; 8.6.3 has its own tools in `unix/tools`.
  - `unix/tclxConfig.sh.in`: *dropped*; nothing reads `tclxConfig.sh`.

## tdom

- Release: tdom 0.9.6, <https://tdom.org/downloads/tdom-0.9.6-src.tar.gz>, SHA-256 `6d24734aef46d1dc16f3476685414794d6a4e65f48079e1029374477104e8319`; it is the newest release.
- Vendor tag: `v0.9.6`, on the commit "Drop of tdom 0.9.6", whose tree is the release's.
- Changes to upstream's files:
  - `.gitignore`: *kept*, the build products.
  - `Makefile.in`: *dropped*. It added a space to the hand-written `pkgIndex.tcl` rule; 0.9.6 generates `pkgIndex.tcl` from `pkgIndex.tcl.in` with `configure`.
  - `generic/dom.c`: *dropped*. It removed the limit of 254 namespaces in a document, which 0.9.6 no longer has.
  - `generic/tcldom.c`: *dropped*; 0.9.6 reads `errorLine` with `Tcl_GetErrorLine`.
  - `generic/tclexpat.c`: *dropped*; 0.9.6 includes `unistd.h` without the `_POSIX_SOURCE` test.

## tkimg

- Release: tkimg 2.2.0, <https://sourceforge.net/projects/tkimg/files/tkimg/2.2/tkimg%202.2.0/Img-2.2.0.tar.gz>, SHA-256 `83db7ab9310ff373293bf868161a968e1ed2c6416c42f6cf89b3948cd1fd485c`; it is the newest release, and supports Tcl/Tk 8.6 and later.
- Vendor tag: `v2.2.0`.
- Changes to upstream's files:
  - `.gitignore`: *kept*, the build products.
  - `window/window.c`: *dropped*. It turned the K&R definition of `xerrorhandler` into a prototype, which C23 compilers need; 2.2.0 has the prototype.
  - `Makefile.in`: *replaced*.
    It passed `DESTDIR` to the staging install of each format and read the staged files from under `DESTDIR`; upstream stages them in the build directory and installs them under `INSTALL_ROOT`, which the wrapper now sets to `DESTDIR` without also passing `DESTDIR`.
    It also left out the manual pages, which need `dtplite`; the wrapper runs upstream's `install-libraries` target instead of `install`.
  - `tclconfig/tcl.m4`: *dropped*. `CC="${CC} ${CFLAGS}"` put CFLAGS on the link line; 2.2.0's link line carries LDFLAGS, where by autoconf's convention link flags belong.
  - `configure` and the formats' `configure`: generated; 2.2.0's are used.

## To push

For the maintainer to run, in this order, from the top of the superproject; each package's `vendor` branch and release tag go before its `master`, which merges them, and the packages go before the superproject, which points at their `master`s.
Each `master` is ahead of `origin/master` by only this update's commits.

- Tcl (`Import v8.6.19`, `Merge v8.6.19`):
  `git -C thirdparty/tclsys/tcl push origin vendor v8.6.19 master`
- Tk (`Import v8.6.19`, `Merge v8.6.19`, with the arrowhead fix and its tests):
  `git -C thirdparty/tclsys/tk push origin vendor v8.6.19 master`
- itcl (`Import v4.3.9`, `Merge v4.3.9`):
  `git -C thirdparty/tclsys/itcl/itcl push origin vendor v4.3.9 master`
- itk (`Import v4.2.3`, `Merge v4.2.3`):
  `git -C thirdparty/tclsys/itcl/itk push origin vendor v4.2.3 master`
- TclX (`Leave the shared library in the package directory`; its `vendor` and `v8.6.3` are already pushed):
  `git -C thirdparty/tclsys/tclx/tclx push origin master`
- tdom (the tag `v0.9.6` on the pushed `Drop of tdom 0.9.6`; `vendor` and `master` are already pushed):
  `git -C thirdparty/tclsys/tdom/tdom push origin v0.9.6`
- tkimg (`Import v2.2.0`, `Merge v2.2.0`):
  `git -C thirdparty/tclsys/tkimg/tkimg push origin vendor v2.2.0 master`
- skycat (`rtd: give rtdimage its own PostScript procedure`, `skycat: give Skycat's rtdimage type RTD's PostScript procedure`):
  `git -C thirdparty/eso/skycat/skycat push origin master`
- The superproject branch, which is on `graphics-giza` (already pushed):
  `git push origin native-tk`

## To report

Drafts for the upstream maintainers; none has been sent.

### Tk: stippled line arrowheads lose their color in PostScript

Checked against Tk 8.6.19 and 9.0.3.
`canvas postscript` draws the arrowheads of a line with `-stipple` in black whatever the line's `-fill`.
`LinePostscript` sets the color and strokes the line, then writes `grestore gsave` before each arrowhead, which discards the color; `ArrowheadPostscript` sets the color only when there is no stipple.
To reproduce:

```tcl
canvas .c; pack .c
.c create line 10 50 90 50 -arrow last -fill red -stipple gray50 -width 3
update
set ps [.c postscript -prolog 0]
string range $ps [string last "grestore gsave" $ps] end
# expected to contain "1.000 0.000 0.000 setrgbcolor"
```

The patch, with tests `canvPs-7.1` to `canvPs-7.3` in `tests/canvPs.test` (the plain, active and disabled colors):

```diff
--- a/generic/tkCanvLine.c
+++ b/generic/tkCanvLine.c
@@ -2608,6 +2608,7 @@ ArrowheadPostscript(
 				 * arrowhead polygon. */
     Tcl_Obj *psObj)		/* Append postscript to this object. */
 {
+    XColor *color;
     Pixmap stipple;
     Tk_State state = linePtr->header.state;
 
@@ -2615,12 +2616,19 @@ ArrowheadPostscript(
 	state = Canvas(canvas)->canvas_state;
     }
 
+    color = linePtr->outline.color;
     stipple = linePtr->outline.stipple;
     if (Canvas(canvas)->currentItemPtr == (Tk_Item *) linePtr) {
+	if (linePtr->outline.activeColor!=NULL) {
+	    color = linePtr->outline.activeColor;
+	}
 	if (linePtr->outline.activeStipple!=None) {
 	    stipple = linePtr->outline.activeStipple;
 	}
     } else if (state == TK_STATE_DISABLED) {
+	if (linePtr->outline.disabledColor!=NULL) {
+	    color = linePtr->outline.disabledColor;
+	}
 	if (linePtr->outline.activeStipple!=None) {
 	    stipple = linePtr->outline.disabledStipple;
 	}
@@ -2628,6 +2636,16 @@ ArrowheadPostscript(
 
     Tcl_ResetResult(interp);
     Tk_CanvasPsPath(interp, canvas, arrowPtr, PTS_IN_ARROW);
+
+    /*
+     * A stippled line's arrowheads follow a "grestore gsave", which discards
+     * the color set for the line, so set it again.
+     */
+
+    if (Tk_CanvasPsColor(interp, canvas, color) != TCL_OK) {
+	return TCL_ERROR;
+    }
+
     Tcl_AppendObjToObj(psObj, Tcl_GetObjResult(interp));
 
     if (stipple != None) {
```

### Tk: `Tk_PostscriptImage` outputs the wrong part of an image without a PostScript procedure

Checked against Tk 8.6.19.
For an image type without its own PostScript procedure, `Tk_PostscriptImage` draws the region `x`, `y`, `width`, `height` into a pixmap at 0,0 and then calls `TkPostscriptImage` with `x` and `y`, which reads the pixmap from `x`, `y`.
With a nonzero offset the output is shifted, or partly outside the pixmap.
Tk's own callers pass 0,0, so a script cannot show it; an extension whose image type has no `postscriptProc` shows it by calling `Tk_PostscriptImage(image, interp, tkwin, psInfo, 10, 10, w, h, 0)` on an image whose left and top 10 pixels differ from the rest, and finding those pixels missing from the output.
Starlink's RTD no longer relies on this path, since its image type now has its own PostScript procedure.
The patch:

```diff
--- a/generic/tkImage.c
+++ b/generic/tkImage.c
@@ -814,7 +814,7 @@ Tk_PostscriptImage(
 
 	return TCL_OK;
     }
-    result = TkPostscriptImage(interp, tkwin, psinfo, ximage, x, y,
+    result = TkPostscriptImage(interp, tkwin, psinfo, ximage, 0, 0,
 	    width, height);
 
     XDestroyImage(ximage);
```

### itcl: `itcl::scope` mishandles an array index holding parentheses

Checked against itcl 4.3.9 with Tcl 8.6.19.
`itcl::scope arr(label(1))` in a class method fails with `variable "arr(label" not found in class`.
`Itcl_ScopeCmd` takes the array name to end at the last `(` before the first `)`, while Tcl ends it at the first `(`.
To reproduce (the test `scope-6.1` in `tests/scope.test` also covers a protected common):

```tcl
package require itcl
itcl::class ScopeParens {
    public common arr
    method s {name} {itcl::scope $name}
}
ScopeParens sp
sp s arr(label(1))
# expected ::ScopeParens::arr(label(1))
```

The patch:

```diff
--- a/generic/itclCmd.c
+++ b/generic/itclCmd.c
@@ -714,7 +714,7 @@ Itcl_ScopeCmd(
      *  below.
      */
     for (p=token; *p != '\0'; p++) {
-	if (*p == '(') {
+	if (*p == '(' && !openParen) {
 	    openParen = p;
 	}
 	else if (*p == ')' && openParen) {
```

### itk: the installed `itk.h` includes `itkDecls.h`, which is not installed

Checked against itk 4.2.3 and the trunk.
`configure.ac` installs `generic/itk.h` and `generic/itkInt.h` with `TEA_ADD_HEADERS`, but `itk.h` includes `itkDecls.h`, so a program that includes the installed `itk.h` does not compile.
To reproduce, after `make install`:

```sh
printf '#include <itk.h>\n' | cc -I"$prefix/include" -fsyntax-only -x c -
# fatal error: itkDecls.h: No such file or directory
```

The patch (with `configure` regenerated):

```diff
--- a/configure.ac
+++ b/configure.ac
@@ -111,7 +111,7 @@ TEA_ADD_SOURCES([
 	        itkUtil.c
                 itkStubInit.c
                 ])
-TEA_ADD_HEADERS([generic/itk.h generic/itkInt.h])
+TEA_ADD_HEADERS([generic/itk.h generic/itkDecls.h generic/itkInt.h])
 TEA_ADD_INCLUDES([${ITCL_INCLUDES} -I\"`${CYGPATH} ${srcdir}/generic`\"])
 TEA_ADD_LIBS([])
 TEA_ADD_CFLAGS([])
```
