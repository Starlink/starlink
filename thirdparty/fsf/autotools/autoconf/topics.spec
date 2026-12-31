# Topic split of the Starlink autoconf fork (2.69 tarball import 39d96cc
# to fork tip bacc079) for buildsupport/misc/fork-split-topics.
# Line numbers: "-" = vendor (2.69) file, "+" = fork-tip file.
# See docs/autotools-patch-inventory.md for the rationale of each topic.

topic ac-func-link-try   generic  Fortran: declare the function EXTERNAL in AC_LANG_FUNC_LINK_TRY(Fortran 77)
topic ac-compiler-list   generic  Fortran: reorder and extend the compiler search lists
topic ac-fc-main         generic  AC_FC_MAIN: define HAVE_F77_MAIN or HAVE_FC_MAIN for a non-C main
topic ac-fc-srcext       generic  AC_FC_SRCEXT: append to FCFLAGS_ext instead of replacing it
topic ac-fc-freeform     generic  AC_FC_FREEFORM: also try -qfree=f90 and document more flags
topic ac-fc-modext-clean generic  AC_FC_MODULE_EXTENSION: remove conftest files after the check
topic ac-whitespace      obsolete Fortran: whitespace and quoting changes
topic ac-x11-opt         obsolete AC_PATH_X: search /opt/X11/include
topic ac-fpp             generic  Fortran: add the Preprocessed Fortran language and AC_PROG_FPP
topic ac-check-intrinsics generic Fortran: add AC_FC_CHECK_INTRINSICS
topic ac-recl-unit       generic  Fortran: add AC_FC_RECL_UNIT
topic ac-open-specifiers generic  Fortran: add AC_FC_OPEN_SPECIFIERS
topic ac-check-headers   unused   Fortran: add AC_FC_CHECK_HEADERS
topic ac-percentval      unused   Fortran: add AC_FC_HAVE_PERCENTVAL
topic ac-percentloc      generic  Fortran: add AC_FC_HAVE_PERCENTLOC
topic ac-boz             generic  Fortran: add AC_FC_HAVE_BOZ
topic ac-typeless-boz    generic  Fortran: add AC_FC_HAVE_TYPELESS_BOZ
topic ac-old-typeless-boz generic Fortran: add AC_FC_HAVE_OLD_TYPELESS_BOZ
topic ac-volatile        generic  Fortran: add AC_FC_HAVE_VOLATILE
topic ac-literal-backslash unused Fortran: add AC_FC_LITERAL_BACKSLASH
topic ac-mod-path-flag   unused   Fortran: add AC_FC_CHECK_MOD_PATH_FLAG
topic ac-starlink-name   starlink [starlink] Rename the package to Starlink Autoconf

# configure.ac: package name and bug address.
file ac-starlink-name configure.ac

# lib/autoconf/libs.m4
file ac-x11-opt lib/autoconf/libs.m4

# lib/autoconf/fortran.m4
range ac-fpp             lib/autoconf/fortran.m4 + 29-68
range ac-fpp             lib/autoconf/fortran.m4 - 157-170
range ac-fpp             lib/autoconf/fortran.m4 + 197-213
range ac-func-link-try   lib/autoconf/fortran.m4 - 210-213
range ac-func-link-try   lib/autoconf/fortran.m4 + 253-274
range ac-fpp             lib/autoconf/fortran.m4 + 291-369
range ac-compiler-list   lib/autoconf/fortran.m4 - 320-322
range ac-compiler-list   lib/autoconf/fortran.m4 + 426-437
range ac-fpp             lib/autoconf/fortran.m4 - 359
range ac-fpp             lib/autoconf/fortran.m4 + 474-475
range ac-fc-main         lib/autoconf/fortran.m4 + 999-1001
range ac-fc-srcext       lib/autoconf/fortran.m4 - 1179-1182
range ac-fc-srcext       lib/autoconf/fortran.m4 + 1298-1301
range ac-fpp             lib/autoconf/fortran.m4 + 1309-1405
range ac-fc-freeform     lib/autoconf/fortran.m4 - 1353
range ac-fc-freeform     lib/autoconf/fortran.m4 + 1569-1572
range ac-whitespace      lib/autoconf/fortran.m4 - 1364
range ac-whitespace      lib/autoconf/fortran.m4 + 1583
range ac-fc-freeform     lib/autoconf/fortran.m4 - 1369
range ac-fc-freeform     lib/autoconf/fortran.m4 + 1588
range ac-whitespace      lib/autoconf/fortran.m4 - 1380-1538
range ac-whitespace      lib/autoconf/fortran.m4 + 1599-1606
range ac-open-specifiers lib/autoconf/fortran.m4 + 1834-1876
range ac-fc-modext-clean lib/autoconf/fortran.m4 + 1975
range ac-check-intrinsics lib/autoconf/fortran.m4 + 2123-2160
range ac-recl-unit       lib/autoconf/fortran.m4 + 2161-2259
range ac-check-headers   lib/autoconf/fortran.m4 + 2260-2288
range ac-percentval      lib/autoconf/fortran.m4 + 2289-2310
range ac-percentloc      lib/autoconf/fortran.m4 + 2311-2334
range ac-boz             lib/autoconf/fortran.m4 + 2335-2360
range ac-typeless-boz    lib/autoconf/fortran.m4 + 2361-2400
range ac-old-typeless-boz lib/autoconf/fortran.m4 + 2401-2439
range ac-volatile        lib/autoconf/fortran.m4 + 2440-2462
range ac-literal-backslash lib/autoconf/fortran.m4 + 2463-2499
range ac-mod-path-flag   lib/autoconf/fortran.m4 + 2500-2548
range ac-fpp             lib/autoconf/fortran.m4 + 2549-3525

# doc/autoconf.texi
range ac-fpp             doc/autoconf.texi + 410
range ac-fpp             doc/autoconf.texi + 7009
range ac-check-intrinsics doc/autoconf.texi + 8509-8524
range ac-percentval      doc/autoconf.texi + 8525-8532
range ac-percentloc      doc/autoconf.texi + 8533-8540
range ac-boz             doc/autoconf.texi + 8541-8550
range ac-typeless-boz    doc/autoconf.texi + 8551-8560
range ac-old-typeless-boz doc/autoconf.texi + 8561-8570
range ac-volatile        doc/autoconf.texi + 8571-8579
range ac-open-specifiers doc/autoconf.texi + 8580-8599
range ac-recl-unit       doc/autoconf.texi + 8600-8618
range ac-fpp             doc/autoconf.texi + 8619-8789

# tests/fortran.at: the free-form check moves inside the GNU block so it
# runs last, which the new tests need.
range ac-check-intrinsics tests/fortran.at - 68-70
range ac-check-intrinsics tests/fortran.at + 68-77
range ac-open-specifiers tests/fortran.at + 78-110
range ac-recl-unit       tests/fortran.at + 111-116
range ac-check-intrinsics tests/fortran.at + 117-126
