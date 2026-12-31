# AST: choosing graphics and error plugins at run time

Status: proposal for a future major release of AST.
Starlink currently works around the problem described here with link-line changes (see "Interim workaround").

## The problem

AST leaves three groups of symbols undefined in `libast` and expects the final link to supply them:

- the 2D graphics interface: `astGAttr`, `astGBBuf`, `astGCap`, `astGEBuf`, `astGFlush`, `astGLine`, `astGMark`, `astGQch`, `astGScales`, `astGText`, `astGTxExt`;
- the 3D graphics interface: `astG3DAttr`, `astG3DCap`, `astG3DFlush`, `astG3DLine`, `astG3DMark`, `astG3DQch`, `astG3DText`, `astG3DTxExt`;
- error delivery: `astPutErr_`.

`ast_link` chooses the implementations on the command line.
With no options it adds the null graphics modules (`ast_grf_2.0`, `ast_grf_3.2`, `ast_grf_5.6`, `ast_grf3d`, which report "No graphics facilities are available") and an error module (`ast_err`, or `ast_ems` with `-ems`, or `ast_drama`).
`-pgplot` adds `ast_pgplot`, and `-grf`, `-grf_v3.2` and similar leave some or all of the graphics interface to the application, as KAPLIBS (`grf_kaplibs.c`), GAIA (`grf_tkcan.c`) and CCDPACK (`grf_ccdpack.c`) do.

This works when one executable is linked statically, because the linker takes the first definition on the command line.
It breaks down with shared libraries that record their own dependencies:

- A library that calls AST must link `libast` and so must also name a graphics module, or its link leaves `libast`'s graphics symbols unresolved.
  The obvious choice, plain `ast_link`, pins the null modules into that library's dependencies (`DT_NEEDED` on Linux, recorded in the libtool `.la` file everywhere).
- On Linux the dynamic linker binds every reference to the first definition in breadth-first load order.
  A program that wants the KAPLIBS or PGPLOT graphics loses whenever a null module is reached first, which happens as soon as any library it uses linked `ast_link` without graphics options.
  KAPPA `DISPLAY` failed this way with "astGAttr: No graphics facilities are available".
- On macOS, two-level namespaces hide the problem for libraries but `libast` itself has to be linked with `-undefined dynamic_lookup`, and the result still depends on load order.
- Every library that links AST must make a graphics choice it has no business making, and every executable must repeat the choice consistently.
  The same applies to the error module, where a library that wants EMS reporting and a program that wants plain reporting cannot both be satisfied.

## What AST already has

`plot.c` (11 call sites) and `plot3d.c` are the only callers of the graphics interface, and `error.c` is the only caller of `astPutErr` (one call site).

`astGrfSet`, `astGrfPush` and `astGrfPop` register graphics functions at run time, but only on a single Plot, and only while that Plot's `Grf` attribute is non-zero.
The registered functions take the Plot's `GrfContext` KeyMap as their first argument, so they have a different signature from the link-time interface.
Copies of a Plot and Plots read from a Channel do not carry the registrations.
This suits PyAST, which draws through Python callbacks, but is awkward for a library such as KAPLIBS that would have to register on every Plot it creates or receives.

For errors, `astSetPutErr` (added in 2017, with `astSetPutErrWrapper` for other languages) registers a handler that `error.c` uses instead of the link-time `astPutErr`.
In the thread-safe build the registered handler is stored in AST's per-thread globals (`astGLOBAL(Error,PutErr)`), so it applies only to the thread that registered it, and `libast` still refers to `astPutErr_` for the fallback.

## Proposal

Replace link-time resolution with process-wide registration of function tables, keeping the per-Plot `astGrfSet` mechanism as an override.

### In libast

- Build the null graphics implementations (the current `grf_2.0.c`, `grf_3.2.c`, `grf_5.6.c` and `grf3d.c`) and a default error reporter into `libast`, as static functions.
  The default error reporter should match the current CMake default (`err_null.c`).
  `libast` then has no undefined graphics or error symbols and needs no `-undefined dynamic_lookup` on macOS.
- Add registration functions taking tables with the existing link-time signatures, so that plugin code changes little, for example:

  ```c
  typedef struct AstGrfFuns {
     int (* GAttr)( int, double, double *, int );
     int (* GBBuf)( void );
     ...
  } AstGrfFuns;

  void astGrfRegister( const AstGrfFuns *funs );
  void astGrf3DRegister( const AstGrf3DFuns *funs );
  void astPutErrRegister( void (* puterr)( int, const char * ) );
  ```

  For errors this extends `astSetPutErr`: the per-thread handler it sets can stay as the first choice, with the process-wide registered handler (or the built-in default) as the fallback in place of the link-time `astPutErr_`.

  A NULL entry falls back to the built-in null implementation, which covers plugins written for older versions of the interface (the role of `grf_3.2` and `grf_5.6` today).
- In `plot.c`, `plot3d.c` and `error.c`, replace the direct calls with calls through the registered tables.
  `astGrfSet` on a Plot with `Grf` set still takes precedence.
- Registration happens once at load time, but the tables should still be swapped atomically or under the existing graphics mutex, because Plot already serializes graphics calls with `LOCK_MUTEX2`.
- Report a warning (not an error) if a second non-null table replaces an earlier one, since that indicates two plugins loaded into one process.

### Plugins register themselves at load time

Each plugin library makes its functions `static` (or gives them unique names) and registers them from a load-time constructor (`__attribute__((constructor))`, supported by GCC and Clang on every platform Starlink builds for; Starlink already uses this for the ADAM environment hooks).
Constructors run after those of the libraries a library depends on, so a plugin always registers after `libast` has set its defaults, and a more specific library registers after a more general one.

This answers the two questions that make run-time selection look hard:

- No initialization call is needed in KAPLIBS or in each application: loading `libkapgrf` is enough.
- Plugins no longer share symbol names, so several can coexist in one process and the choice does not depend on link order or on the dynamic linker's search order.

AST's own plugins convert the same way: `grf_pgplot.c`, `grf3d_pgplot.c`, `grf_log.c`, `grf3d_log.c`, `grf_plplot.c`, `grf3d_plplot.c`, `err_ems.c`, `err_drama.c`.

### Compatibility

- `ast_link` can keep printing the same libraries; they now register instead of supplying symbols.
- Code that defines `astGAttr` and the rest itself and links with `-grf`, `-grf_v2.0`, `-grf_v3.2`, `-grf_v5.6` or `-mygrf` keeps working if those options add a small static shim whose constructor registers the application's `astG*` functions (with NULL for functions the stated interface version lacks).
  The shim refers to the `astG*` names, so they are still resolved from the application at link time, exactly as now.
- Static archives drop objects that nothing references, which would lose a constructor-only object.
  `ast_link` must force the registration object in (for example with `-u` on a symbol it defines, or whole-archive linking as the CMake build already does for its satellites).
- The per-Plot `astGrfSet` interface and PyAST are unaffected.

Removing the `astG*` and `astPutErr_` symbols from the link-time interface is an API change, so this belongs in a new major release of AST.

### Starlink changes after the AST release

- KAPLIBS `grf_kaplibs.c`, GAIA `grf_tkcan.c` and CCDPACK `grf_ccdpack.c` register their functions at load instead of defining `astG*`.
- Library `_LIBADD`s link `libast` and the error plugin they want (`ast_ems`) and make no graphics choice.
- `ast_link` and `ast_link_adam` shrink to `-last` plus the chosen plugins.
- A later step could select a graphics device back-end at run time (for example by name, loading the plugin with `dlopen`), which fits the longer-term aim of replacing GKS, SGS and the PGPLOT variants with window-server back-ends chosen by device name.

## Interim workaround

Until AST changes, graphics are chosen only when an executable is linked:

- Every library `_LIBADD` (and the `thr_link` scripts, and `libndf`'s `ASTEMS_LINK`) uses `ast_link -grf -grf3d` or `ast_link_adam -grf -grf3d`, which links `libast` without any graphics module.
- The executable's link scripts make the choice, as they did before libraries recorded their dependencies: `kaplibs_link_adam` adds `-lkapgrf` and `ast_link_adam -grf` for its graphics variants, PGPLOT-only programs use `ast_link -pgplot`, and programs without graphics use plain `ast_link`.
- On Linux an executable whose link scripts make no choice fails to link with undefined `astG*` references, so missing choices show up in the build.
  On macOS they show up only when the program draws.
