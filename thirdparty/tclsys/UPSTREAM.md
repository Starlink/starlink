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
