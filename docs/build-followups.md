# Build follow-ups

Issues found while rebasing onto the GNU autotools and making the libraries record their own dependencies (branches `autotools-gnu` and `autotools-stage4`).
They are deferred, not forgotten.

## Linking

### Split `subpar` out of the `pcs` component

`liberr_adam` calls eight `subPar*` routines (for example `subParFindpar`, `subParSync`, `subParWrmsg`) but cannot link `libsubpar_adam`, so the macOS loader resolves them at run time.
`libsubpar_adam` itself uses only EMS, so there is no run-time cycle.
The cycle is in the build order: `subpar` is built inside the `pcs` component, and `pcs` declares a build dependency on `mers` because `dtask` uses MERS.
Within `pcs`, only `dtask` and `task` (the task fixed part) call ERR and MSG; `subpar` and the libraries it uses report through EMS.
The real dependency chain is therefore EMS, then `subpar`, then `liberr_adam`, then `dtask`/`task`.
Moving `subpar` and what it needs (`ams`, `msp`, `sock`, `string`, `lex`, `misc`, `atimer`, `parsecon`) into a component that does not need MERS would let `liberr_adam` link it.

### Remaining run-time symbol lookups

A few libraries still leave symbols for the loader to resolve, for example `libsubpar_adam` (`hds_start_`), `libpar_adam`, `libmessys_adam` and several ADAM layers.
List them with `nm -m <lib> | grep "dynamically looked up"` after a full macOS build and add the missing dependencies.

### Libraries without LIBADD

About 20 installed libraries record no dependencies, among them `snx`, `fio`/`fio_adam`, `thr`, `hlp`, `kapgrf`, `shl_adam`, `gsd`, `ary`, `starutil`, `prm`, `libatimer`, `jpl` and `mag`.

Of the Figaro libraries, `fda`, `dta`, `figgen` and `figtio` now name their Starlink dependencies.
Their dependencies on other Figaro libraries (`dta` on `figich`, `figfit` on `figtio`, `figgen` and `figich`) are still left to the caller, because Figaro's `SUBDIRS` builds `dta` and `fit` before those libraries.
`dsa` and `fig` are not done: `dsa` and `fda` define the same `dsa_*` and `dta_*` routines as alternative implementations, and `fig` needs a choice of AGI or AGP and of PGP or native PGPLOT.
Only the obsolete JCMTDR links them.

Several ADAM libraries call PAR or SUBPAR without naming them in their LIBADD: `agi_adam`, `agp_adam`, `ard_adam`, `atl_adam`, `ctg`, `cvg_adam`, `err_adam`, `fio_adam`, `grp_adam`, `idi_adam`, `ndg_adam` and `shl_adam`.
This works because every ADAM program links PAR and SUBPAR itself, but with `--as-needed` (the Ubuntu default) a library must name what it uses or an executable that does not list the dependency fails to link.
`err_adam` and the other libraries built before `pcs` need the `subpar` split first.
The script `adamdeps.py` used to find these compares each installed library's undefined symbols with the exports of the `_adam` libraries and with the libraries its LIBADD names.

### AST graphics module chosen at link time

AST uses the first `astG*` functions the dynamic linker finds, and on Linux that is the first in breadth-first load order.
Most libraries link AST's null graphics modules through plain `ast_link`, so a program's real graphics module wins only if it is a direct dependency of the program.
The rule is therefore that no library may depend on a graphics module: `libkpg_grf` leaves the `GRF_` routines and `astG*` to `libkapgrf`, which `kaplibs_link` adds to the program link (and `kaplibs_link -nokapgrf` omits for `libdipso`), and `ast_pgplot` is only ever linked by programs.
`docs/ast-runtime-plugins-design.md` proposes removing the link-time choice from AST in a future major release.

### AST error module chosen at run time

`ast_link` selects `ast_err` (reports through MERS) and `ast_link -ems` or `ast_link_adam` selects `ast_ems` (reports through EMS).
`libast` leaves `astPutErr` to the loader, so a program can load both.
AST has an API for installing the error handler at run time, which would remove the link-time choice.
AST deliberately does not link `libpal`; it bundles `ast_pal`, which duplicates four PAL functions.

### Static ADAM programs

`liberr_adam` and `libndf_adam` select their ADAM routines from load-time constructors.
A program linked against the static archives does not pull in those objects unless something references them.

### Giza's link options name versioned directories

`pgplot_link`, `pgplot_link_adam` and the `.la` files of Giza, such as `libgiza.la`, hold the directories that `pkg-config` gave for Cairo, FreeType and Fontconfig when Giza was configured.
With Homebrew the ones for Cairo and Fontconfig have the version in them, for example `/opt/homebrew/Cellar/cairo/1.18.6/lib`.
After an upgrade of either, Giza has to be configured and installed again before anything else is linked.
Programs that are linked already are not affected, because they load the libraries through `/opt/homebrew/opt`.

### `hdsWild` is not implemented

In the HDS library that chooses between v4 and v5, `hdsWild` and `hdsEwild` print "Special code required" and abort, and HDS v5 reports them as not implemented.
HDS v4 has a working `hdsWild_v4`, which uses an integer search context.
Figaro's `FLA_NWILD` calls `HDS_WILD`, so it aborts today.

## Graphics

### IDI needs a PseudoColor or GrayScale visual

IDI refuses windows with a TrueColor visual, which is all that most current X servers offer.
It works under `Xvfb -screen 0 1024x768x8`.

### Remove GKS and SGS

The PGPLOT API has three implementations with the same symbol names: native `libpgplot`, `libpgplot_star` (Starlink drivers such as GWM) and `libpgp` (PGPLOT over GKS).
The AGI database code is compiled into both `libagi` (drawing through `libpgp`) and `libagp` (drawing through PGPLOT).
DIPSO loads both AGI libraries and all three PGPLOTs, because `libkgs` links `libagi` and `libkpg_grf` links `libagp`.
ECHOMOP links `libpgp` ahead of KAPLIBS, which brings in `libagp` and `libpgplot_star`.
On Linux, where the first library to define a symbol wins, mixing them draws everything through `libpgp` in DIPSO and ECHOMOP, and broke KAPPA's `DISPLAY` while `libkpg_grf_adam` linked `libagi_adam`.
`libkgs` also links `libgkspar_adam` for `GKS_GSTAT`; DIPSO carries its own `gks_gstat.f`, which belongs in GKS.
Removing GKS and SGS is the planned next step.

### Cairo is not bundled

Giza draws with the Cairo of the system, which has to be 1.14 or later.
SDL3 is built from `thirdparty/sdl3` where the system has none, and Cairo has no such component.
A macOS release that runs without Homebrew needs one, because macOS has no Cairo.
Linux does not need one so far.
Giza's tests pass with the Cairo of Rocky Linux 8 (1.15.12), Ubuntu 22.04 (1.16.0) and Rocky Linux 9 (1.17.4), and older releases have not been tested.

Cairo builds only with Meson and Ninja, which Starlink does not have.
FreeType, Fontconfig, libpng and pixman have to be bundled with it, as submodules and with Meson's own downloads turned off.
A trial of this on macOS is in "Bundled Cairo and SDL3" of `docs/superpowers/specs/2026-12-26-graphics-on-giza-design.md`.

## Build system

### `make_h` relies on the environment

`libraries/kaplibs/kpg/make_h` finds `cgeneric.h` through `STARLINK_DIR` or `STARCONF_DEFAULT_PREFIX` and hard-codes `gcc`.
NDF's `make_h.in` now uses configure's include options; the kaplibs script should be generated the same way.

### Flat-namespace libraries from nested upstream builds on macOS

The libtool 2.4.6 shipped in upstream packages links with `-flat_namespace` on macOS when `MACOSX_DEPLOYMENT_TARGET` is unset.
The HDF5 wrapper now sets it, but `libgsl`, `libgslcblas` and the GAIA libraries are still built flat.
A flat-namespace library binds its symbols to whichever loaded library defines them first, so two versions of a library in one process interfere.
Either set the deployment target for every nested configure or fix it once in starconf.

### HDF5 2.0

HDF5 1.14.6 is the last release with an Autotools build; HDF5 2.0 needs CMake 3.26 or later.
Moving to 2.x means rewriting the `thirdparty/hdfgroup/hdf5` wrapper to drive CMake.

### Message files listed in both `STAR_PREDIST_SOURCES` and `EXTRA_DIST`

Bootstrap prints about 20 automake warnings of the form "distributed file x_err.msg listed in STAR_PREDIST_SOURCES" (AGI, HDS, ARY, NDF, PRM, EMS and others).
`STAR_MESSGEN(x_err.msg)` declares the message file with `STAR_PREDIST_SOURCES`, which makes it a marker: when it is present, configure assumes a checkout ("pre-distribution") and enables the rules that regenerate files.
That design (2004) expects the `.msg` file to be left out of release tarballs, which ship the generated message files instead.
In 2005 the `.msg` files were deliberately added to `EXTRA_DIST`, because `CLEANFILES` deletes the generated files, so a tarball needs the `.msg` file to rebuild them after `make clean`.
The automake check, unchanged from the original fork, reports that conflict: such a tarball would be taken for a checkout.
The warnings are harmless while Starlink is built from git, so they are left for now.
Options for resolving it:

- Follow the original design: remove the `.msg` files from `EXTRA_DIST` and move the generated message files from `CLEANFILES` to `MAINTAINERCLEANFILES`.
- Follow the 2005 practice: stop `STAR_MESSGEN` using the `.msg` file as the marker, and give packages another marker if the pre/post-distribution distinction is still wanted.
- Decide whether per-package release tarballs are still needed at all.

### Duplicate monolith `.ifl` rules

PAMELA, PHOTOM, PISA, SMURF, SURF and TSP print "overriding commands for target `x_mon.ifl`" on every `make`.
For a monolith with an `x_mon_TASKS` variable, automake writes a rule that builds `x_mon.ifl` by concatenating the task `.ifl` files.
These packages also list `x_mon.ifl` in their own `IFL_FILES` rule, which runs `ifd2star` on the `.ifd` file, so make uses that later rule instead.
The original Starlink automake fork wrote the same rule, so the warnings predate the rebase and the build behaves as before.
Fix each package by dropping `x_mon.ifl` from `IFL_FILES` if `ifd2star` output for the tasks is enough, or have automake skip its rule when the Makefile.am already defines one.

### KAPPA, CCDPACK and PISA do not build with parallel jobs

They need `make -j1` after a `make clean`; with more jobs, KAPPA fails for one reason, and CCDPACK and PISA for another.

KAPPA's `Makefile.am` has the rule `$(IFL_FILES) $(DYNSCRIPTS): kappa.ifd`, whose recipe makes all of these files at once.
Make runs the recipe for each file that is missing, several at the same time, and each run edits `kappa.csh` and `kappa.icl` through the same file `temp`.
The build then stops with `mv: temp: No such file or directory`.
CCDPACK's rule for its `.ifl` files has the same form, but `ccdhelp.ifl` is in `BUILT_SOURCES`, so one run makes them all before the others are needed.
PISA's rule has this form too, and with `make -j4` its recipe runs up to four times at once.
That does not stop the build, as the recipe has no file `temp`, but all of them write the same files.
Let one file have the recipe and the others depend on it, as `libraries/agi/agp/Makefile.am` does for the files of `make_agp_files`.

CCDPACK stops where it links its monoliths and `ccdhelp`, and PISA where it links `pisa_mon`, `pisa_mon4` and `pisahelp`.
`alink` (`libraries/pcs/dtask/ailink.in.m4`) writes `dtask_applic.f`, compiles it and `dtask_main.f`, and removes most of these files again, always under the same names in the current directory.
Two of them at the same time take each other's files away, with messages such as `'dtask_applic.lo' is not a valid libtool object` or `mv: rename dtask_applic.loT to dtask_applic.lo: No such file or directory`.
`dtask_applic.f` contains the call of the task, so a program could also be linked with that of another one without any message.
This concerns every directory with more than one ADAM program, KAPPA's included.
Let `alink` use file names that contain the name of the program.
A comment in `alink` says that `make check` needs `dtask_applic.o` and `dtask_applic.lo` after linking, so the check rules have to know the new names.

### Moving off the Starlink automake fork

If FSF accepts the Fortran macros on autoconf's `starlink/fsf` branch, Starlink can use stock autoconf.
Automake is different: the 11 commits on its `starlink/local` branch add Starlink-only features, and automake has no extension mechanism, so its primaries, languages and strictness levels can only be changed by patching it.
Carrying those commits on a current GNU base is the present arrangement.
There are two ways to stop carrying them, both large enough to be projects of their own.

The scale: outside `thirdparty` there are 458 `Makefile.am` and 230 `configure.ac` files in 177 components.
Of the `Makefile.am` files, 138 use link scripts (`` `X_link` ``), 118 stardocs rules, 54 `MONOLITHS` and 51 `MESSAGES`.

#### Stock automake

Some of the automake commits could be replaced with features stock automake already has:

- The `star*` installation directories: any `xxxdir` variable works with the existing primaries (`stardocsdir` with `stardocs_DATA`), and starconf can `AC_SUBST` the directories.
- The `startree` strictness: `foreign` strictness and warning options.
- `STAR_CPPFLAGS`, `STAR_FFLAGS`, `STAR_FCFLAGS` and `STAR_LDFLAGS`: each `Makefile.am`, or a shared fragment it includes, sets the `AM_*FLAGS` variables from them.
- Compiling `.f` files with `FC`: stock automake compiles `.f` as Fortran 77, so configure would set `F77` and `FFLAGS` to the same compiler and flags as `FC`.
- Link scripts in `LDADD`: an explicit `prog_DEPENDENCIES` keeps them out of the dependencies.
- Component manifests: the install already stages into a temporary directory, and the manifest can be listed from that tree.

`MONOLITHS`, `MESSAGES` and the link variables for each mix of languages have no stock equivalent.
They would become hand-written rules in a starconf-supplied `star.mk`, using `-local` and `-hook` targets, `BUILT_SOURCES`, `EXTRA_DIST` and `AM_EXTRA_RECURSIVE_TARGETS`.
That loses automake's own install, clean and dist handling for them, which the fragment would have to rebuild, and every `Makefile.am` would need editing.

#### CMake

If every `Makefile.am` has to change anyway, moving the Starlink components to CMake is the alternative to weigh.
CMake functions are its extension mechanism, so the Starlink rules become functions in a module shipped with starconf (for example `starlink_add_monolith`, `starlink_messgen`, `starlink_stardocs`) instead of patches to the build tool.
It would also address several items in this document:

- `target_link_libraries` records each library's dependencies and propagates them, which is the "every library links what it calls" rule.
- Installed CMake package files would replace the link scripts for components built with CMake.
- CMake sets `$ORIGIN` and `@rpath` run-time search paths itself (see Relocatable installation, and GitHub issue #61).
- It scans Fortran module dependencies, which automake does not, and supports gfortran and flang.
- `install_manifest.txt` gives the component manifest.
- Ninja builds are much faster than recursive make.

The top-level build already treats each component as a unit that is built, installed into the prefix and recorded in a manifest (`Makefile.dependencies`).
Components could therefore move one at a time, with autotools and CMake components side by side.
A CMake component that is used by autotools components would still need its link script during the transition; the script could be generated from the CMake package files.

The work:

- The Fortran and C configure checks that CNF and other libraries depend on, such as BOZ constants, `%VAL` and `%LOC`, the `RECL` unit and the name of the Fortran `main`, would need CMake equivalents of the `AC_FC_*` macros.
- The generated and compiled files: generic routine expansion, interface files (`.ifl` compiled to `.ifc` by `compifl`), help libraries (`.hlp` compiled to `.shl` by `hlib`), message files from `messgen`, and stardocs (LaTeX and HTML).
- Tcl, Perl and Java applications, and the bootstrap of the build tools themselves.
- Third-party packages keep their own build systems; the top level would continue to coordinate them.
- Agreement from EAO and others who build Starlink from source.

The proposed first step is a short design and a prototype of three or four representative components: a C library (EMS or CNF), a Fortran library with generic routines, a small ADAM monolith with message and interface files, and one stardocs document.
That would show whether the CMake functions stay small and give an estimate for the rest of the tree.
Until then, the automake fork on its 1.20 base remains the build.

### Other

- The copy of `starconf.m4` in `gaiavo`.
- Stale `.gitignore` and `STARLINK_BRANCHES` files in the autotools forks.
- A whole-tree build with `FC=flang`.
- BLT: replace it (for example with tkblt) or convert its K&R definitions, which clang rejects as C23.

## 64-bit

### Pointers held in default INTEGER

Some code keeps a pointer in a default `INTEGER` and passes it with `%VAL` instead of `%VAL( CNF_PVAL( ... ) )`, which loses the upper half of the address on a 64-bit system.
ECHOMOP does this throughout: the `IADDR_*` pointers in `ECH_MAPPING.INC` are default `INTEGER` and are passed by `%VAL` about 770 times.
SURF's `dream2surf.f` and KAPPA's `mem2d.f` (through the `C1_IP` array in `C1_COM`) do the same.
ESP passes `%VAL( 0 )` as a null array argument in `gau2_donsg.f` and `gau2_outim.f`, which gives a 4-byte zero where the callee expects an 8-byte address.

## Unsigned plain char

Plain `char` is unsigned on AArch64 Linux, and `_BYTE` data is now handled as `signed char` in the C generic header, PRM, ARY, NDF, KAPLIBS, KAPPA, SMURF and GAIA.
Two related problems were left alone:

- SExtractor (`applications/extractor`) reads FITS `BITPIX=8` data, which is unsigned by definition, through plain `char` in `readimage.c` and its `fits` routines.
- GAIA's `gaiaNDF.c` copies `_BYTE` images to `_WORD` with `CHUNK_COPY`, which does not turn `VAL__BADB` into `VAL__BADW`.

## Messages

- The ADAM message formatter (`libraries/mers/msg1Form_adam.c`) parses text after substituting `^` tokens, and EMS doubles only `%` in token values.
  A `$name` in a token value is therefore read as a parameter reference, and is output as `$<name>` when no such parameter exists.
  Doubling `$` as well needs a change to `ems1Form`, which handles only `%`.
- PRM's `NUM_TEST` and `NUM_WASOK` test the IEEE exception flags, so they report exceptions raised by any code since the flags were last cleared, including library calls the caller does not check.
  The `VAL_` and `VEC_` routines and `CCD1_FITLM` now clear the flags first, but the other callers that clear once before a loop of calls may still report exceptions from code they call.

## Demos

- In kapdemo on Linux (Ubuntu VM, Xft with RGB subpixel rendering), magenta and black fragments are drawn below the "Fast" and "Slow" labels of the paging speed scale, and survive a redraw.
  The same labels and fonts in a plain `wish` script render cleanly, so the cause is specific to the stardemo layout.
- `applications/echomop/echomop.sh.in` defines `ECHBROWSE` and `ECHWWW` to run a command named `showme -f ... &` (the whole quoted string), which does not exist.

## NCAR

- `tlocal` reports that `GBYTES` fails several of its checks (bit chunks crossing a word boundary, the last bits of a word), yet its summary counts no errors and it exits successfully.
  NCAR's bit packing should be checked on 64-bit compilers, and the test made to count these failures.

## GSL

- Upgrade from GSL 1.16 (2013) to the current GSL 2.x release.
  Users: SMURF (22 files), and one file each in CUPID, GAIA, SURF and KAPLIBS.
  Mostly `gsl_vector_` and `gsl_matrix_`, with `gsl_multifit_` (SMURF 22 lines, SURF 12, GAIA 11), `gsl_multimin_`, `gsl_rng_`/`gsl_ran_` and `gsl_spline_`/`gsl_interp_`.
  GSL 2.0 changed the `gsl_multifit_fdfsolver` interface (the Jacobian is no longer a field of the solver) and `gsl_multifit_linear`, so those call sites need porting, with their results checked against the current ones.
  The rest should mostly carry over unchanged.
  Check whether the Starlink commits in the fork (such as the Solaris `finite()` backport and the vector and matrix test-file fix) still apply or are obsolete.
  Redo the build glue: the wrapper `configure.ac` that copies `config.guess` and `config.sub`, and the test changes on the `autotools-gnu` branch.
  The fork's change making `scale`, `add_constant` and `add_diagonal` take the element type is GSL 2.7's own change, so it drops out on upgrade.

## Perl

- On macOS, `t/porting/libperl.t` fails in Perl 5.36.3's `make test` (run by `make thirdparty-check`).
  Apple's LLVM `nm` names archive members `op.o:` rather than `libperl.a(op.o):`, so the test's `nm -m` parser finds no object name and dies.
  It is a test-only problem: the other 2536 test scripts pass and the installed Perl is unaffected.
  Upstream fixed the parser in 2023 (probably `b1db177`, "porting/libperl.t: handle nm output on Mac OS Ventura 13.4") and later skips the test on maintenance releases.
  Any Perl update needs agreement with EAO, which depends critically on Starlink Perl; until then, leave it, or backport only the test fix.

## Relocatable installation

The goal is an installation that finds every library through the run-time search paths of the binaries themselves, with no `DYLD_LIBRARY_PATH` or `LD_LIBRARY_PATH`, and that keeps working when it is moved or unpacked somewhere other than where it was built.
This is the usual practice for modern relocatable software on both macOS and Linux.

### Current state

- macOS: the TEA-built Tcl packages (Skycat, GAIA, BLT, incr Tcl and Tk) and VTK name their libraries `@rpath/<name>` and set `@loader_path` run-time search paths, so they work without `DYLD_LIBRARY_PATH` and from a moved installation.
  The libraries built with libtool still have absolute install names (the usual libtool behavior on Darwin), so they work in place but the rest of Starlink cannot be moved.
- Linux: libtool and the TEA `tcl.m4` write the absolute install directory into each binary's `RUNPATH`, so everything works in place without `LD_LIBRARY_PATH`, but a moved installation needs `LD_LIBRARY_PATH`.
  This is unchanged from before, and `LD_LIBRARY_PATH` works reliably there because, unlike macOS, Linux does not remove it when a script is run.
- Both: `etc/profile` sets `DYLD_LIBRARY_PATH` or `LD_LIBRARY_PATH`, which a complete fix would make unnecessary.

### Plan

1. Every library links what it calls (`LIBADD`), so each library records its own dependencies.
   This is largely done, and it matters on Linux because a `RUNPATH` applies only to the direct dependencies of the binary that has it, so each library needs its own.
2. Name and find libraries relative to the binary that loads them:
   - macOS: install names `@rpath/<name>`, with `LC_RPATH` entries `@loader_path` for libraries in `lib` and `@loader_path/../lib` (or `@loader_path/../../lib` for `bin/<package>`) for programs.
   - Linux: `RUNPATH` entries `$ORIGIN` for libraries in `lib`, and `$ORIGIN/../lib` (or `$ORIGIN/../../lib`) for programs.
     In Makefiles this has to be written `$$ORIGIN` and quoted against the shell, and `-Wl,-z,origin` may be needed on older toolchains.
3. Get libtool-built binaries to use these.
   Libtool (still in 2.6.2) names Darwin libraries `-install_name $rpath/$soname`, where `$rpath` is the absolute `-rpath $(libdir)` from automake, and writes that absolute directory into Linux `RUNPATH`s.
   It has no built-in way to use `@rpath` or `$ORIGIN`.
   Programs installed in `bin/<package>` by packages built with `per-package-dirs` need a different path back to `lib`, whichever option is used.
   The options, in order of preference:
   - Linux, no patch: starconf adds `-Wl,-rpath,'$$ORIGIN/../lib'` (or `$$ORIGIN/../../lib`, and `$$ORIGIN` for libraries) to the default `LDFLAGS`.
     Libtool passes `-Wl,` flags through, so binaries get the `$ORIGIN` entry alongside libtool's absolute one.
     The absolute entry is harmless in practice, but the loader searches it, so an unrelated copy at the original prefix could be picked up; the pre-packaging step below can remove it.
   - Darwin, upstream patch: an opt-in libtool option to name libraries `@rpath/$soname`.
     This is self-contained and generally useful, so it is a better candidate for FSF than the Starlink-specific patches, but means carrying one local patch until it is accepted.
   - Either platform, pre-packaging step: a script run once over the staged installation just before the distribution tarball is made, by whoever builds the distribution, not by the user installing it.
     The binaries are built normally with absolute names, and the script rewrites them in place:
     - macOS: `install_name_tool -id @rpath/<name>` on each library, `-change <absolute> @rpath/<name>` on every binary that refers to it, `-add_rpath` with the `@loader_path` entries, and `-delete_rpath` for any absolute ones, then `codesign -f -s -` to re-sign (arm64 refuses to load a binary whose signature no longer matches).
     - Linux: `patchelf --set-rpath` with the `$ORIGIN` entries, replacing the absolute ones.
     - Then scan every binary for remaining absolute or bare references to the build prefix, and fail if any are found.
     The new names are shorter than the absolute ones, so changing them always fits, but adding `LC_RPATH` entries needs spare space in the Mach-O header.
     Libtool does not link with `-headerpad_max_install_names` (TEA does); a libtool-built `libast` had only 64 bytes to spare after adding one entry, so starconf should add that flag to the default Darwin `LDFLAGS` before relying on this.
     This is not the conda approach of building with padded placeholder prefixes for the user to rewrite at install time: the tarball ships finished, relocatable binaries, and installing is just unpacking.
     It also leaves the build tree and an in-place `make install` untouched, so developers keep working binaries without it.
4. Do the same for the builds that bypass libtool:
   - TEA `tcl.m4`: the Darwin `SHLIB_LD` already has `@rpath`; the Linux `LD_SEARCH_FLAGS` (`-Wl,-rpath,${LIB_RUNTIME_DIR}`) needs `$ORIGIN` paths, passed through the wrapper `configure.ac` files as `LDFLAGS` is now for macOS (Skycat, GAIA's `teagaia`, BLT).
   - VTK: `CMAKE_INSTALL_RPATH` set to `$ORIGIN;$ORIGIN/../lib` on Linux, as it is set to the `@loader_path` equivalents on macOS.
   - Other non-libtool builds (Tcl and Tk themselves, and any hand-written link rules) need checking with `otool -L`/`otool -l` and `readelf -d`.
5. Scripts installed with the build prefix written into them work out the prefix from their own location instead.
   `etc/profile` has it in 14 places and `bin/gaia/gaia.sh` in four (its `DYLD_LIBRARY_PATH` and `LD_LIBRARY_PATH` settings); other startup scripts need checking.
6. Drop the `DYLD_LIBRARY_PATH` and `LD_LIBRARY_PATH` settings from `etc/profile` and `gaia.sh` once nothing needs them.
7. Test by installing, moving the installation, unsetting both variables, and running programs directly and through `/bin/sh` scripts, then scanning every installed binary for absolute or bare library references.

## FIGARO

- About 20 Fortran `OPEN` statements in FIGARO still use the VMS-era `STATUS='NEW'`, which fails on Unix when the file already exists.
  `figaro3/sdist.f` now uses `STATUS='REPLACE'` for `sdist.dat`; the others need checking one by one, since some (such as `fig_ecs_write.f`) already handle an existing file.

## GAIA

GAIA's VO support needs a refresh of its own, outside the build work: the items below are what the build branch found, with only stopgap fixes applied.

- GAIA's VOTable reader handles only the TABLEDATA serialization; BINARY, BINARY2 and FITS data are not read.
  `querytap` asks TAP services for TABLEDATA, but cone search, SIAP and VOTables loaded from files still fail when a server or file uses another serialization.
- The VOTable classes are generated by CodeSynthesis XSD from `gaiavo/VOTable1.*.xsd`, but the generator is not part of the build.
  VOTable 1.5 was accepted by adding it by hand to the version enumeration in `VOTable1.4.xsd` and in the generated `VOTable1.4.C` and `VOTable1.4.hxx`; any new 1.5 elements are still unknown to the parser.
  Regenerate from the official 1.5 schema (and update the bundled `xsd/cxx` runtime headers to match), or replace the generated classes with a lighter reader.
- GAIA cannot fetch `https` URLs: `querytap` fails with `Unsupported URL type "https"` because the Tcl `http` package has no TLS handler registered.
  Many VO services and catalog servers now accept only `https`, or redirect `http` to it, so every server GAIA reaches over HTTP is affected.
  The fix is to build TLS support for Tcl (for example `tcltls` against OpenSSL) and register it with `http::register https 443 ::tls::socket`; whether the SkyCat catalog code uses the same `http` package needs checking.
- The built-in RegTAP registries now point at `http://reg.g-vo.org/tap` and `http://voparis-rr.obspm.fr/tap`; the previous GAVO endpoints at AIP and ARI Heidelberg had gone.
  Other built-in server lists are probably just as stale: the older registry interface in `GaiaVORegV1Query.tcl` (NVO, AstroGrid), the TAP server snapshot in `gaiavo/library/GaiaTAPServers.vot`, and the SkyCat catalog configuration.
- The registry query for cone-search services returns `QUERY_STATUS` `OVERFLOW`: the result hits the registry's row limit, so the service list GAIA shows is truncated.
- The helper scripts `querytap`, `querytapthings`, `querycone`, `querysiap`, `querynedcone` and `querynedobject` each carry an identical copy of a `fetch` procedure that follows redirects and rejects HTTP error statuses.
  Move it into one file installed with the scripts and loaded by each, and check whether the in-process HTTP code in `gaiavo/library/ClientSide.tcl` and `Utilities.tcl` should use it too.
  The scripts for the older registry interface (`queryreg`, `querynvoreg`, `queryastrogridreg`) were left as they are, since the services they query are almost certainly gone.
- NED's `nph-objsearch` CGI interface, used by `querynedcone` and `querynedobject`, now answers 503 Service Unavailable; those scripts need porting to NED's current object and cone-search services.

## KAPPA

### The release notes of V2.7 are not complete

The notes of KAPPA 2.7 have only the changes that come with Giza.
Before the release somebody has to go through git and add what else has changed since V2.6.
These notes belong in `kappa.news.in` and in the release notes of SUN/95, in the section for V2.7 of each.
KAPPA 2.6-12 was in 2025A, as in 2023A, and 2.6-13 was never in a release.

The notes of V2.6 were begun in `d0c96b0f53` (2018-09-20) and last edited in `9276617ac2` (written 2022-04-10).
`git log 9276617ac2..` on `applications/kappa`, with its programs in `libkappa` and `libkapview`, and on `libraries/kaplibs` lists the candidates.
Git puts some changes that were written after that date before `9276617ac2`, because it was merged later.
`git log d0c96b0f53..9276617ac2` on the same directories shows these, and earlier changes that never got a note.

After `9276617ac2`, and not in a release yet:

- CLINPLOT has a new parameter DOWNSAMPLE, and takes four pixels for each point in the histogram modes and not in the line mode (`72d83934a1`).
- CENTRE of SQORST has the new options Edge and Middle, which align the pixels of tiles (`1b7fa1f966`).
- STATS gives the right skewness and kurtosis if KAPPA_THREADS is more than 2 (`0c85851839`).
- COMPICK no longer reads beyond the end of its input (`f9c9603a2b`).
- DISPLAY no longer crashes on AArch64 Linux (`646ef172e5`), and MFITTREND no longer ignores its mask there (`4db0800d05`).
- `stardemo` works without the X11 fonts, and Pause works with automatic paging (`55fc92f249`, `2284abefa3`).

After `9276617ac2`, and in 2025A without a note:

- MLINPLOT draws up to 1000 lines (`d43de1105d`).
  Its documentation still says 100.
- The key of DISPLAY with a negative second value of KEYPOS has the full height of a picture that is taller than wide (`a57c50e752`).

Before `9276617ac2` in git, and in 2023A or earlier without a note:

- BLOCK is now in C, uses several threads, and supports huge NDFs (`40a5da1cdf`, `c00b4fd5e9`, `2aa9bf2b56`, `2b32090b98`).
- CHANMAP supports huge NDFs (`7e2be05274`), but the list of such commands in the notes of V2.6 does not have it.
- BEAMFIT uses the fixed FWHM of each beam, and not that of the first beam for all of them (`90e48e6f2c`).
- NOMAGIC gives the noise the level that SIGMA asks for (`92729cc25b`).
- NORMALIZE draws vertical error bars of the right length, and no longer of zero length (`17be25b8b1`).
- FITSEDIT and FITSHEAD are Bourne shell scripts, and no longer need the C shell (`43cf152095`).
- The parameter CENTRE of SQORST (`50a781ce97`) and the option BOTH of METHOD in NDFCOMPRESS (`26cd08ed61`) are in `kappa.news.in`, but not in the notes of SUN/95.

## HDF5

- HDF5 1.14.6 can crash in `H5_term_library` (through `H5F__close_cb` and `H5I_find_id`) when the same file has three or more open file identifiers at exit or at `H5close`.
  Closing each identifier with `H5Fclose` first never crashes.
  HDS v5 now closes its files in an exit handler, so Starlink no longer triggers it, but the fault is worth reporting upstream with a reproducer (`H5Fcreate` a file with one group, `H5Fopen` it three times, return from `main`), after checking whether HDF5 2.x still has it.

## Verification still needed

- A full macOS rebuild after the library layering and the starconf `-commons use_dylibs` change, which needs a fresh bootstrap.
- A Linux build of the same.
