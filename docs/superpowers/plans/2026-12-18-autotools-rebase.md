# Autotools Rebase onto GNU Upstream Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Rebuild Starlink's autoconf, automake and libtool forks as labeled patch branches on GNU's real git history at the latest releases, with a full patch inventory, and show that `prm`, `chr` and `sst` build with them.

**Architecture:** Clone GNU Savannah repositories as `<tool>-gnu` next to the existing fork submodules and add the old fork as a remote.
Split each fork's net diff into topic commits replayed on the matching old upstream tag (verified identical to the fork), then rebase those onto the latest release, dropping obsolete topics.
Build the tools into a separate prefix and build the three test components in a parent-repo worktree.

**Tech Stack:** git, GNU autoconf/automake/libtool/m4, Perl (automake), M4sh, zsh, gfortran, Starlink starconf.

**Spec:** `docs/superpowers/specs/2026-12-18-autotools-rebase-design.md` (parent repo, branch `autotools-gnu`).

## Global Constraints

- Never push to any remote and never create GitHub repositories; Tim does that.
- Never modify, rewrite, or commit to the existing `Starlink/<tool>` fork repositories at `thirdparty/fsf/autotools/<tool>/<tool>`, and never replace the installed fork tools.
- Parent-repo commits go on branch `autotools-gnu` (or the stage-4 branches named below), never `master`, and add explicit paths only (the working tree holds unrelated uncommitted work).
- New repositories: `thirdparty/fsf/autotools/<tool>/<tool>-gnu`, cloned from `https://git.savannah.gnu.org/git/<tool>.git`, not registered as submodules.
- Branches in each `<tool>-gnu`: `starlink/fsf-base`, `starlink/local-base` (stage 2), `starlink/fsf`, `starlink/local` (stage 3).
- Old bases: autoconf `v2.69`, automake `v1.15.1`, libtool `v2.4.2`. Targets: autoconf `v2.73`, automake `v1.20`, libtool `v2.6.2`, m4 `v1.4.21` (unpatched). Re-check for newer releases in Task 1.
- Old fork tips: autoconf `bacc079`, automake `f864a84`, libtool `7b1cbca`; their tarball-import bases are the `vendor` branch commits `39d96cc`, `fc4cb95`, `a7c2826`.
- Starlink-only commits: subject starts with `[starlink]`; body says "Starlink-specific", credits original author(s), lists old fork commit hashes; changed `.am`/`.pm`/`.m4` code carries a one-line comment marking it Starlink-specific.
- Generic commits (`starlink/fsf`): no prefix, upstream commit-message and ChangeLog style, body credits original author(s) and lists old fork hashes.
- Only compilers that preprocess for themselves are supported (gfortran, flang); the separate-preprocessor FPP layer is dropped at stage 3.
- Platforms: macOS arm64 and Linux x86_64 are built and tested; Linux aarch64 is checked by the stage-0 scan only. Tim runs the Linux steps.
- Inventory: `docs/autotools-patch-inventory.md` in the parent repo; every carried, dropped, or obsolete topic has a row with its reason.
- Markdown: one sentence per line, American spelling.

## Review Focus

- A hunk in the fork diff that falls into no topic and is silently lost: the Task 4/6/7 equivalence check must show an empty diff, and every excluded path must be listed in the exclusion list in `fork-netdiff`.
- A file the fork changed that is generated in the tarball but hand-written in git (or the reverse), e.g. `doc/*.texi` vs `version.texi`, `bin/automake.in` vs `bin/automake`: the equivalence check runs on upstream-git paths, and a tag-vs-tarball difference on a touched file is recorded in the inventory.
- `[starlink]` labels drifting from the inventory: Task 13 checks every `starlink/local` commit subject against the inventory's Starlink-only rows.
- Dropping the FPP layer breaks `.F` handling in a Starlink component in a way `prm` and `sst` don't show (e.g. `.F` files listed in `*_SOURCES` with `include` of generated files): the inventory's 29-component migration list records each component's FPP usage pattern, not just its name.
- New automake producing different monolith or stardocs rules for the same `Makefile.am`: Task 9 compares the Starlink-specific rule blocks in old- and new-automake output for `sst` and `chr`.

---

## File Structure

Parent repo (`~/work/starlink`, branch `autotools-gnu`):
- Create `buildsupport/misc/fork-netdiff`: generic tool printing a vendored package's net local diff with generated files excluded; reusable for other thirdparty packages.
- Create `thirdparty/fsf/autotools/fork-netdiff.exclude`: autotools-specific exclusions (Starlink scaffolding, help2man pages); used by every split and equivalence check here.
- Create `docs/autotools-patch-inventory.md`: the inventory (sections: Platform scan, autoconf, automake, libtool, m4, FPP migration list, Stage-4 results).
- Create `thirdparty/fsf/autotools/build-gnu-tools`: builds m4, autoconf, automake, libtool from the `-gnu` clones into a given prefix.

New repositories (untracked by the parent):
- `thirdparty/fsf/autotools/{autoconf,automake,libtool}/<tool>-gnu`.

---

### Task 1: Clone upstream repositories and the net-diff helper

**Files:**
- Create: `buildsupport/misc/fork-netdiff`
- Create: `thirdparty/fsf/autotools/fork-netdiff.exclude`
- Create: `thirdparty/fsf/autotools/{autoconf/autoconf-gnu,automake/automake-gnu,libtool/libtool-gnu}` (clones)

**Interfaces:**
- Produces: `fork-netdiff [--exclude-from FILE]... [--no-default-excludes] <repo-dir> <base-rev> <tip-rev> [git-diff-options...] [-- <paths>...]` — runs `git -C <repo-dir> diff <options> <base> <tip> -- <paths, default .> <exclude pathspecs>`; exit status of git; `--help` prints usage.
  Built-in default exclusions (generic autotools output): `configure`, `**/Makefile.in`, `aclocal.m4`, `**/*.info*`, `**/stamp-vti`, `**/version.texi`, `INSTALL`, `build-aux/*`, `config.guess`, `config.sub`, `install-sh`, `missing`, `depcomp`, `compile`, `ltmain.sh`, `**/autom4te.cache/**`, `.gitignore`.
  Exclude file format: one git pathspec per line (prefixed `:!` by the tool), `#` comments and blank lines ignored.
- Produces: `thirdparty/fsf/autotools/fork-netdiff.exclude` containing `config/*` (libtool), `doc/*.1` (help2man), `component.xml*`, `STARLINK_BRANCHES`, `bootstrap*`, `README.Starlink`.
- All later uses in this plan written as `fork-netdiff` mean `buildsupport/misc/fork-netdiff --exclude-from thirdparty/fsf/autotools/fork-netdiff.exclude`.
- Produces: in each `<tool>-gnu`, remote `starlink-old` = the local fork path, fetched, so `starlink-old/master` and `starlink-old/vendor` resolve.

- [ ] **Step 1:** Clone each repository from Savannah into its `<tool>-gnu` path (m4 is not cloned; it is built from its release tarball in Task 11).
- [ ] **Step 2:** In each clone, add and fetch remote `starlink-old` pointing at `../<tool>` (the fork submodule).
- [ ] **Step 3:** Verify: `git -C <clone> rev-parse v2.69^{commit}` (and `v1.15.1`, `v2.4.2`, and each target tag) succeed; run `git ls-remote --tags` to confirm no newer release than the targets, and update the Global Constraints line if there is one.
  If the libtool old-base tag is spelled differently (the vendor branch is described as `2.4.2`), record the actual name here.
- [ ] **Step 4:** Write `fork-netdiff` (POSIX sh or zsh, executable, header comment explaining its purpose for finding local patches in vendored packages) and the exclude file.
- [ ] **Step 5:** Verify: `fork-netdiff automake/automake-gnu starlink-old/vendor bacc079` fails (wrong repo), and `fork-netdiff autoconf/autoconf-gnu starlink-old/vendor bacc079 --stat` lists exactly `configure.ac`, `doc/autoconf.texi`, `lib/autoconf/fortran.m4`, `lib/autoconf/libs.m4`, `tests/acfortran.at`, `tests/fortran.at` (plus any file the stat earlier hid under `.in` exclusions that is in fact hand-written — inspect and adjust the exclusion list, e.g. `bin/*.in` must NOT be excluded for automake).
- [ ] **Step 6:** Commit both on `autotools-gnu`: `git commit -m "Add fork-netdiff for finding local patches in vendored packages" -- buildsupport/misc/fork-netdiff thirdparty/fsf/autotools/fork-netdiff.exclude`.

### Task 2: Stage 0 platform scan and inventory skeleton

**Files:**
- Create: `docs/autotools-patch-inventory.md`

**Interfaces:**
- Produces: inventory row format used by all later tasks — table columns `Topic | Tool | Class (generic/starlink/obsolete/unused) | Status (carried/dropped) | Old commits | Starlink uses | Notes`.

- [ ] **Step 1:** Create the inventory with the sections listed in File Structure and the row format above.
- [ ] **Step 2:** For each platform-specific hunk, check the target release: libtool `-undefined dynamic_lookup` for Darwin 11+ (grep `libtool.m4` at `v2.6.2`); X11 `/opt/X11` in autoconf `libs.m4` at `v2.73`; `config.guess`/`config.sub` shipped with each target release recognizing `aarch64-apple-darwin*`, `x86_64-pc-linux-gnu`, `aarch64-unknown-linux-gnu` (run the shipped `config.sub` on each triple; expect it to echo the triple back).
- [ ] **Step 3:** Grep every fork diff (`fork-netdiff ... | rg '^\+.*(darwin|linux|cygwin|mingw|aix|solaris|osf|hpux)'`) for other host-specific branches and check each the same way.
- [ ] **Step 4:** Record one row per platform item with the evidence (file and line at the target tag); record m4 as "no patches" and libtool's `STAR_MANIFEST_DIR` hunk as Starlink-only.
- [ ] **Step 5:** Commit the inventory on `autotools-gnu`.

### Task 3: autoconf stage 1 — topic split

**Files:**
- Modify: `docs/autotools-patch-inventory.md` (autoconf section)

**Interfaces:**
- Consumes: `fork-netdiff`, inventory row format.
- Produces: an ordered topic list for autoconf in the inventory, each topic naming its hunks (file + macro name) — Task 4 applies exactly this list.

- [ ] **Step 1:** List every hunk of `fork-netdiff autoconf/autoconf-gnu starlink-old/vendor bacc079`.
- [ ] **Step 2:** Group into topics: at minimum, FPP layer (Preprocessed Fortran language, `AC_PROG_FPP`, `_AC_*FPP*`, `AC_CHECK_FC_FPP`, `AC_CHECK_FC_FREEFORM_FPP`, `AC_FPP_SRCEXT`), one topic per `AC_FC_*` macro, `HAVE_FC_MAIN`, `AC_PROG_CC_C99`, X11 `/opt/X11`, and `configure.ac` (Starlink build only). Docs and tests go with their macro.
- [ ] **Step 3:** For each topic, find origin with `git -C autoconf/autoconf-gnu log starlink-old/vendor..bacc079 -- <path>` and `-S<macro>`; record authors, old hashes, Starlink usage count (`rg -l --glob configure.ac -w <macro>` in the parent), and class. Macros with zero uses are class `unused`.
- [ ] **Step 4:** Commit the inventory.

### Task 4: autoconf stage 2 — replay on v2.69 and verify

**Files:**
- Branches in `autoconf/autoconf-gnu`: `starlink/fsf-base`, `starlink/local-base`

**Interfaces:**
- Consumes: Task 3 topic list.
- Produces: the two `-base` branches; Task 10 rebases them.

- [ ] **Step 1:** Branch `starlink/fsf-base` from `v2.69`; apply generic topics in inventory order, one commit each, labeled per Global Constraints.
- [ ] **Step 2:** Branch `starlink/local-base` from `starlink/fsf-base`; apply Starlink-only topics, `[starlink]`-labeled.
- [ ] **Step 3:** Equivalence check — expected: no output:
  `fork-netdiff autoconf/autoconf-gnu starlink/local-base bacc079 -- $(fork-netdiff autoconf/autoconf-gnu starlink-old/vendor bacc079 --name-only)`.
  Also run `fork-netdiff autoconf/autoconf-gnu v2.69 starlink-old/vendor --stat` and record in the inventory any tag-vs-tarball difference on a touched file.
- [ ] **Step 4:** Verify the testsuite still runs at this base: bootstrap and `make check TESTSUITEFLAGS='-k fortran'` (macOS); expected: same pass/fail as recorded for plain `v2.69` (run that too and record both).

### Task 5: automake stage 1 — topic split

**Files:**
- Modify: `docs/autotools-patch-inventory.md` (automake section)

**Interfaces:**
- Consumes: `fork-netdiff`.
- Produces: automake topic list, as in Task 3.

- [ ] **Step 1:** List hunks of `fork-netdiff automake/automake-gnu starlink-old/vendor f864a84`.
- [ ] **Step 2:** Group into topics. Generic: FPP compile (`FPP_COMPILE_EXT`, `.fpp`/`.F*` suffix registration, `lang-compile.am` FPP rules). Starlink-only, one topic each: `startree` strictness, `MONOLITHS` (`monoliths.am` and its `automake.in` handling), `stardocs` (`starlink_stardocs.am`), messgen (`starlink_messgen.am`), install manifests and `STAR_SPECIAL_INSTALL_COMMAND` (`install.am`, `data.am`, `libs.am`, `ltlib*.am`, `progs.am`, `scripts.am`, `mans.am`, `python.am`, `lisp.am`, `java.am`, `texinfos.am`), `STAR_FCFLAGS`, `starlink.am`, `configure.ac`/`amversion.m4` (Starlink build). Any hunk that fits none becomes its own topic.
- [ ] **Step 3:** Record origin, authors, hashes, Starlink usage, class, as in Task 3.
- [ ] **Step 4:** Commit the inventory.

### Task 6: automake stage 2 — replay on v1.15.1 and verify

Same as Task 4 with automake values: base `v1.15.1`, fork tip `f864a84`.
Testsuite check: `make check TESTS='t/fort*.sh t/fortran*.sh t/strictness*.sh'` (adjust globs to the files that exist) on plain `v1.15.1` and on `starlink/local-base`; expected: no new failures.

### Task 7: libtool stages 1–2

- [ ] **Step 1:** Using the Task 2 scan, list libtool topics; expected only `STAR_MANIFEST_DIR` (Starlink-only) and the Darwin tweak.
- [ ] **Step 2:** If every topic is obsolete or belongs in starconf (`STAR_MANIFEST_DIR` is only needed if Starlink's `make install-manifest` covers libltdl), record that and do not create branches; delete `libtool/libtool-gnu` from the plan's later tasks by noting it in the inventory.
- [ ] **Step 3:** Otherwise replay and verify as in Task 4 with base `v2.4.2`, tip `7b1cbca`.
- [ ] **Step 4:** Commit the inventory.

### Task 8: autoconf stage 3 — rebase onto v2.73

**Interfaces:**
- Consumes: Task 4 branches.
- Produces: `starlink/fsf` and `starlink/local` in `autoconf-gnu`.

- [ ] **Step 1:** Create `starlink/fsf` by rebasing `starlink/fsf-base` onto `v2.73` (`git rebase --onto v2.73 v2.69`), dropping the FPP-layer topic and any topic Task 2 marked obsolete.
- [ ] **Step 2:** For each `AC_FC_*` topic, check whether `v2.73` already provides the macro or an equivalent (grep `lib/autoconf/fortran.m4` and `doc/autoconf.texi`); drop if so and record the replacement.
  For class `unused` topics, keep only if Norman/Tim would want to offer them; default keep, recorded.
- [ ] **Step 3:** Resolve conflicts in the style of the new `fortran.m4` (e.g. `m4_foreach`, `AS_*` helpers it uses); update `ChangeLog` entries per upstream practice only if upstream still keeps a hand-written ChangeLog at `v2.73`.
- [ ] **Step 4:** Rebase `starlink/local-base` onto `starlink/fsf` to give `starlink/local`.
- [ ] **Step 5:** Test: bootstrap and `make check TESTSUITEFLAGS='-k fortran'`; expected: no failures beyond those plain `v2.73` shows (run both). The fork's `tests/fortran.at` additions must be present and passing for every carried macro.
- [ ] **Step 6:** Update inventory statuses and commit it.

### Task 9: automake stage 3 — rebase onto v1.20

Same shape as Task 8 with base `v1.15.1`, target `v1.20`, giving `starlink/fsf` and `starlink/local`.

- [ ] **Step 1:** Drop the FPP compile topic; `.F`/`.F90` must use automake's native `PPFCCOMPILE` path. If `starlink/fsf` is then empty, it equals `v1.20` and that is recorded.
- [ ] **Step 2:** Rebase each Starlink-only topic, adding the one-line Starlink-specific comment to each changed `.am`/`.pm` block.
  `STAR_FCFLAGS` must be inserted into the native `PPFCCOMPILE` and `FCCOMPILE` commands, since the FPP command it lived in is gone.
- [ ] **Step 3:** Test (upstream): `make check` for the same test globs as Task 6 plus `t/fort*`; expected: no new failures against plain `v1.20`.
- [ ] **Step 4:** Test (characterization): run old automake (installed fork) and new `starlink/local` automake on copies of `applications/sst` and `libraries/chr` (after `starconf` + aclocal for each), and diff the monolith, stardocs, messgen and install-manifest rule blocks in the two `Makefile.in` outputs; expected: same rules, modulo upstream's own changes to surrounding variables. Record differences in the inventory.
- [ ] **Step 5:** Update inventory and commit it.

### Task 10: libtool stage 3

Only if Task 7 created branches: rebase onto `v2.6.2` as in Task 8; test with `make check` on libtool's link tests for Darwin (`tests/darwin.at`); expected no new failures.

### Task 11: Build the new toolchain into a separate prefix

**Files:**
- Create: `thirdparty/fsf/autotools/build-gnu-tools`

**Interfaces:**
- Produces: `build-gnu-tools <prefix>` — builds m4 `v1.4.21` (release tarball), then autoconf, automake and (if carried) libtool from `starlink/local` into `<prefix>`, in that order, each using the tools already installed in `<prefix>` on `PATH`. Default prefix `~/star-gnu-tools`.

- [ ] **Step 1:** Decide the bootstrap route (builder's call per spec): `make dist` from each `starlink/local` built with the host tools, then configure from the tarball; document which in the script header.
- [ ] **Step 2:** Write the script.
- [ ] **Step 3:** Run it on macOS arm64; verify `<prefix>/bin/autoconf --version` shows `2.73`, `automake --version` shows `1.20`, `m4 --version` shows `1.4.21`, and `aclocal --print-ac-dir` is under `<prefix>`.
- [ ] **Step 4:** Commit the script; Tim runs it on Linux x86_64 and reports the same checks.

### Task 12: Stage 4 preparation — WIP commits and baseline

**Interfaces:**
- Produces: branch `macos-build-wip` (parent repo, from `master`) with one commit per fix or package; `stage4` worktree.

- [ ] **Step 1:** With Tim present, from the current working tree: `git switch -c macos-build-wip master` (uncommitted changes carry over); commit the changes one package or fix per commit, subject `WIP: <package>: <what>`. For modified submodules (`libext/ast` and any others), commit inside the submodule on a branch `macos-build-wip` first, then commit the submodule pointer. Expected end state: `git status` clean apart from build products; then `git switch autotools-gnu`.
- [ ] **Step 2:** Create worktree `../starlink-stage4` on branch `autotools-stage4` from `autotools-gnu`; cherry-pick only the WIP commits needed to build starconf, messgen and the dependencies of `prm`, `chr`, `sst`.
- [ ] **Step 3:** Baseline: in the worktree, with the old forks, build and test `prm`, `chr`, `sst` into prefix `~/star-baseline`; record the commands and results (including pre-existing failures) in the inventory's Stage-4 section. Tim repeats on Linux.

### Task 13: Stage 4 — build with the new tools

- [ ] **Step 1:** In the worktree, convert `libraries/prm/configure.ac` and `applications/sst/configure.ac` from `AC_PROG_FPP` to `AC_FC_PP_SRCEXT([F])` (plus `AC_FC_PP_DEFINE` where `FPP_DEF*` variables are used); adjust `Makefile.am` only as needed. Commit on `autotools-stage4`.
- [ ] **Step 2:** With `~/star-gnu-tools/bin` first on `PATH`, bootstrap, build, and test the three components into `~/star-gnu`; compare with the baseline. Expected: same test results; `sst` monolith links and its tasks run.
- [ ] **Step 3:** Fix new breakage in the patch branches (re-run that tool's Task 8/9/10 tests) or in component sources (commit on `autotools-stage4`); record each fix in the inventory.
- [ ] **Step 4:** Tim repeats Step 2 on Linux x86_64.
- [ ] **Step 5:** Label check: every subject on `git log v1.20..starlink/local` (and autoconf, libtool equivalents) that is not on `starlink/fsf` starts with `[starlink]`, and matches a Starlink-only inventory row; every `starlink/fsf` commit matches a generic row.
- [ ] **Step 6:** Fill the inventory's FPP migration list: for each of the 29 `configure.ac` files using `AC_PROG_FPP`, the component, its `.F`/`.fpp` usage pattern, and the replacement spelling. Commit the inventory.
