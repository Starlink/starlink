# Rebasing Starlink's autotools forks onto GNU upstream

## Intent

Starlink carries forks of autoconf, automake, libtool, and m4 that were adopted around 2004 (Gray et al. 2005, ASPC 347, 119) and last re-based around 2013–2017.
The forks live in `thirdparty/fsf/autotools/<tool>/<tool>` as submodules pointing at `github.com/Starlink/<tool>`.
Their `vendor` branches are tarball imports, so they share no history with GNU's git repositories.

Copyright permission now exists to hand the generic patches (mainly Fortran support) to the FSF.
The substantive work was done by Norman Gray and Peter Draper while employed by CCLRC/STFC, and the research council gave blanket permission; Norman Gray will make the submission.
JAC/EAO staff made no substantive changes to code that matters, so authorship does not restrict which topics can go on `starlink/fsf`.
The long-term goal is for Starlink to build with unmodified GNU autotools plus starconf, installed from an environment such as conda-forge (as Rubin does), with Starlink installed into that environment.

This project is the first step toward that goal:

1. Produce a complete inventory of every Starlink patch to the four tools, with its purpose and current status.
2. Rebuild each fork as branches on top of GNU's real git history at the latest release, with generic and Starlink-only patches clearly separated and labeled.
3. Keep Starlink building with the rebased tools.

Moving the Starlink-only features into starconf is a later, separate project that this one sets up.
The next milestone after this project is building the standard Starlink software from a clean parent-repo branch with these tools as the default; conda-forge comes after that.

## Goals

- An inventory document listing every patch topic per tool, classified as *generic* (candidate for the FSF), *Starlink-only*, or *obsolete* (superseded upstream or unused by Starlink), with evidence.
- For each tool with patches to carry, a repository seeded from GNU Savannah git with:
  - `starlink/fsf`: generic patches on the latest upstream release tag, one topic per commit, suitable for sending upstream.
  - `starlink/local`: Starlink-only patches on top of `starlink/fsf`.
- Every Starlink-only commit is marked as such in its subject and body (see Labeling).
- A representative set of low-level Starlink Fortran libraries, plus one monolith package, builds and passes its tests using tools built from `starlink/local` (see Stage 4).

## Non-goals

- Submitting patches to the FSF, or reworking them for FSF acceptability.
  Once this project is done, a follow-on step rewrites the `starlink/fsf` topics into a form the FSF is more likely to accept; this project only separates and labels them.
- Moving monoliths, stardocs, manifests, or other Starlink-only features into starconf.
- The conda-forge packaging.
- Preserving the old commit-by-commit history; the old repositories remain as the historical record.

## Anti-goals

- Silently losing a behavior Starlink depends on while rebasing.
  Every dropped patch must be recorded in the inventory with the reason.
- Mixing Starlink-only changes into commits on `starlink/fsf`, which would make them unsendable.
- Rewriting or force-pushing the existing `Starlink/<tool>` repositories.

## Current state (as found)

| Tool | Fork base | Latest upstream release | What the fork changes |
|------|-----------|-------------------------|-----------------------|
| autoconf | 2.69 | v2.73 | ~1,700 lines in `lib/autoconf/fortran.m4`, plus docs (`doc/autoconf.texi`) and tests (`tests/fortran.at`, `tests/acfortran.at`); a one-line `libs.m4` change (X11 in `/opt/X11`). |
| automake | 1.15.1 | v1.20 | ~1,000 lines in `bin/automake.in` plus `lib/am/*.am` and `lib/Automake/*.pm`; mixes generic FPP support with Starlink-only features. |
| libtool | 2.4.2 | v2.6.2 | Starlink build scaffolding; a macOS 11 `-undefined dynamic_lookup` tweak in `libtool.m4`; a `STAR_MANIFEST_DIR` addition in `libltdl/configure.ac`. |
| m4 | 1.4.17 | v1.4.21 | Nothing beyond `.gitignore` ("Revert to vendor sources"). |

Starlink-only automake features in use across the tree:

- `bin_MONOLITHS` / `check_MONOLITHS` with `<mon>_TASKS` (about 55 `Makefile.am` files): the ADAM monolith build (`lib/am/monoliths.am`).
- `stardocs_DATA` (about 218 uses): documentation install (`lib/am/starlink_stardocs.am`).
- Install manifests and `STAR_SPECIAL_INSTALL_COMMAND` (`lib/am/install.am` and others).
- Messgen rules (`lib/am/starlink_messgen.am`).
- `startree` strictness (`lib/Automake/Options.pm`, `ChannelDefs.pm`).
- `STAR_FCFLAGS` in the Fortran compile command.
- `lib/am/starlink.am`.

Generic Fortran features, with the number of Starlink `configure.ac` files using each:

- `AC_PROG_FPP` and the "Preprocessed Fortran" language (29), with the matching automake `.F`/`.fpp` handling via `FPP_COMPILE_EXT`.
- `AC_FC_OPEN_SPECIFIERS` (15), `AC_FC_CHECK_INTRINSICS` (9), `AC_FC_RECL_UNIT` (8), `AC_FC_HAVE_PERCENTLOC` (6), `AC_FC_HAVE_OLD_TYPELESS_BOZ` (6), `AC_FC_HAVE_BOZ` (5), `AC_FC_HAVE_TYPELESS_BOZ` (4), `AC_FC_HAVE_VOLATILE` (1).
- Unused by Starlink: `AC_FC_HAVE_PERCENTVAL`, `AC_FC_LITERAL_BACKSLASH`, `AC_FC_CHECK_HEADERS`, `AC_FC_CHECK_MOD_PATH_FLAG`, `AC_FPP_SRCEXT`.

The `thirdparty/fsf/autotools/<tool>/` wrapper directories (component `configure.ac`, `bootstrap_*` scripts, `README.Starlink`) sit outside the submodules and stay in the parent repository.
The forks check in generated files (`configure`, `Makefile.in`, `*.info`) so they build without bootstrapping, because they are the tools that bootstrap everything else.

## Approaches considered

**A. Replay the old commits.**
Cherry-pick the 83 autoconf and 188 automake non-merge commits onto upstream.
This keeps the original authorship, but most of that history is CVS/SVN noise (regenerated files, tarball-import merges, fix-ups), and conflicts would mostly be in commits that shouldn't survive.

**B. Split the net diff into topics, in two stages. Chosen.**
Split the net diff (fork tip versus its tarball base) into topic commits, apply them to the matching real upstream tag where they should apply cleanly, check that nothing was lost, then rebase onto the latest release.
This produces the inventory and the branches together, with a verified checkpoint between the stages.

**C. Rewrite against modern upstream.**
Reimplement each feature fresh on the latest release.
This is cleanest for the FSF, but it is the most work and gives no guarantee that Starlink's behavior is preserved, and keeping Starlink building comes first.

## Decisions

- **Fortran compilers:** only modern compilers that preprocess for themselves need to be supported (gfortran, flang, and other current compilers).
  Support for a separate `fpp`/`cpp` step for 1990s-era compilers is not needed.
- **Platforms:** macOS arm64 and Linux x86_64 are tested.
  Linux aarch64 is assumed to be handled by upstream, which the platform scan (stage 0) confirms rather than tests.
- **Authorship:** every generic topic is eligible for `starlink/fsf` (see Intent).

## Design

### Repositories

- New repositories are cloned from GNU Savannah git with full history, named `<tool>-gnu` (`autoconf-gnu`, `automake-gnu`, and `libtool-gnu` if libtool keeps any patch).
- They are created locally at `thirdparty/fsf/autotools/<tool>/<tool>-gnu`, next to the existing `<tool>/<tool>` submodule, so the Starlink build files in `thirdparty/fsf/autotools/<tool>/` stay one level up as they do now.
  They are plain clones, not yet registered as submodules.
- Tim creates the matching `Starlink/<tool>-gnu` GitHub repositories and pushes later.
- The existing `Starlink/<tool>` repositories are left unchanged.
- The parent repository's submodules switch to the new repositories only after Starlink builds with them (stage 4).

### Stage 0: platform-support scan

Before any rebasing, check each platform-specific patch against the latest upstream release, so that patches upstream already handles are dropped instead of rebased.
Cover at least: the libtool macOS `-undefined dynamic_lookup` handling (macOS 11 and later, arm64), X11 location detection in `libs.m4` (`/opt/X11`), `config.guess`/`config.sub` recognition of `aarch64-apple-darwin*`, `x86_64-pc-linux-gnu`, and `aarch64-unknown-linux-gnu`, and any other host-specific `case` branches in the fork diffs.
Record the result for each in the inventory.

### Stage 1: inventory and topic split at the old base

For each tool:

1. Diff the fork tip against its `vendor` base, excluding generated files (`configure`, `Makefile.in`, `aclocal.m4`, `*.info`, `stamp-vti`, `version.texi`, `INSTALL`, man pages generated by help2man) and Starlink scaffolding (`component.xml*`, `STARLINK_BRANCHES`, bootstrap wrappers, `.gitignore`).
2. Group the remaining hunks into topics; one topic is one feature or fix, with its code, docs, and tests together.
3. Use the old commit log (`git log -- <path>`) to find each topic's origin, author, date, and purpose.
4. Classify each topic as generic or Starlink-only, and record it in the inventory.

### Stage 2: replay on the matching upstream tag

1. Check out the upstream tag matching the fork base (`v2.69`, `v1.15.1`, and the corresponding libtool tag) and branch `starlink/fsf-base` from it.
2. Apply the generic topics as commits, then branch `starlink/local-base` and apply the Starlink-only topics.
3. Check: the diff between `starlink/local-base` and the fork tip, restricted to non-generated files, must be empty apart from scaffolding that was deliberately excluded.
   Any difference is either fixed or explained in the inventory.

### Stage 3: rebase onto the latest release

1. Rebase `starlink/fsf-base` onto the latest release tag (autoconf `v2.73`, automake `v1.20`, libtool `v2.6.2`; confirm at the time) to give `starlink/fsf`, one topic at a time.
2. For each topic, decide whether it is still needed:
   - Obsolete because upstream now provides it: drop it, and record what replaces it and any Starlink `configure.ac`/`Makefile.am` changes that need.
   - The separate-preprocessor FPP layer (`AC_PROG_FPP`, the "Preprocessed Fortran" language, `_AC_PROG_FPP*`, `_AC_TEST_FPP`, `AC_CHECK_FC_FPP`, and automake's `FPP_COMPILE_EXT`/`FPP_PREPROCESS_EXT` handling) is dropped, given the compiler decision above.
     Starlink components move to upstream `AC_FC_PP_SRCEXT`/`AC_FC_PP_DEFINE` and automake's native `.F`/`.F90` support.
     The inventory lists every component that uses `AC_PROG_FPP` (29 `configure.ac` files) and the replacement spelling.
     Whether a thin `AC_PROG_FPP` compatibility macro in starconf would ease the migration is left to the builder; it must not go into the autotools patches.
   - Unused by Starlink (the five macros listed above): keep it on `starlink/fsf` only if it is worth offering to the FSF; record the decision either way.
   - Otherwise: resolve conflicts, keeping the patch minimal and in upstream's current style.
3. Rebase `starlink/local-base` onto `starlink/fsf` to give `starlink/local`.
4. Keep the `-base` branches as the stage-2 checkpoint.

### Labeling

- Commit subjects on `starlink/local` start with `[starlink]`.
  Commit subjects on `starlink/fsf` carry no prefix and follow the upstream project's commit-message and ChangeLog conventions.
- Every commit body says whether it is generic or Starlink-only, credits the original author(s), and lists the old `Starlink/<tool>` commit hashes it came from.
- Starlink-only code gets a short comment naming it as Starlink-specific where a `.am`, `.pm`, or `.m4` file is changed, so it stays recognizable once merged into a tree.
- The inventory carries the same classification, so each label can be checked against it.

### Stage 4: build selected Starlink components with the new tools

The parent repository's working tree is mid-way through other incremental build fixes, so stage 4 does not attempt the full tree.

Preparation, before the baseline:

- Commit the uncommitted macOS build fixes in the parent repository (and inside any modified submodules) as separate work-in-progress commits, one per fix or per package, on their own branch.
  Keeping them separate allows only the ones the stage-4 build needs to be cherry-picked.
- The existing install in `~/star` is not a reliable baseline: it was built with conda compilers that have since moved, so its library link references are stale.
  The baseline is built afresh into its own prefix.
- Stage 4 builds in a `git worktree` of the parent repository, on a branch made from `autotools-gnu` plus the cherry-picked fixes, so the main working tree is not disturbed.

Steps 2–5 run on both macOS arm64 and Linux x86_64.

1. The test set is `prm` and `chr` (low-level Fortran libraries using the Fortran macros) and `sst` (a small `bin_MONOLITHS` package), plus their build dependencies such as starconf.
   If none of these exercise `stardocs_DATA` or messgen, add the smallest component that does (builder's call).
2. Baseline: build and test that set with the current forks first, and record the results, including any failures that already exist.
3. Build `starlink/local` of each tool, plus m4 at its latest release unpatched, into a separate prefix that does not replace the installed forks.
4. Bootstrap, build, and test the same set with the new tools, in a separate worktree or checkout of the parent repository, and compare against the baseline.
5. Fix new breakage either in the patches (if a dropped or rebased patch was wrong) or in the component sources (if modern autotools need a different spelling); record each fix in the inventory.
   Component-source fixes go on a parent-repo integration branch and use the modern spellings only; they do not need to keep working with the old forks (my call: the switch happens in one go later, so dual compatibility is wasted work).
6. Switching the parent repository's submodules and wrappers over to the new repositories is left for after this project, once the rest of the tree is ready.

### Deliverables

- `docs/autotools-patch-inventory.md` in the parent repository: per tool, one row per topic with classification, status (carried / obsolete / dropped-unused), origin commits, Starlink usage counts, and notes.
- The new repositories with `starlink/fsf-base`, `starlink/local-base`, `starlink/fsf`, `starlink/local`.
- A Starlink build using the new tools.

## Constraints

- Never push to remotes; Tim does all pushing and creates the GitHub repositories.
- The existing forks, installed tools, and parent-repository submodules are left untouched.
- Uncommitted changes in the fork working trees (for example `build-aux/config.guess` and `config.sub` in autoconf) are not part of the patch set; these files come from upstream `config` anyway (my call).
- The tools must still be buildable without already having the same tools installed (the bootstrap problem); see "Left to the builder".

## Left to the builder

- Exactly how to split hunks into topics, and the order of commits within each branch.
- How to make the rebased tools buildable inside the Starlink tree without a prior autotools install: commit generated files on a top-level `starlink/generated` branch (matching current practice), or build from `make dist` tarballs produced from `starlink/local`.
- Which upstream tag is "latest" if a new release appears during the work.
- How to drive the stage-4 Starlink build (in a separate checkout or worktree, so the working tree is not disturbed).
