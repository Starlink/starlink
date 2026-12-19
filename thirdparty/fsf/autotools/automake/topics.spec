# Topic split of the Starlink automake fork (1.15.1 tarball import fc4cb95
# to fork tip f864a84) for buildsupport/misc/fork-split-topics.
# Line numbers: "-" = vendor (1.15.1) file, "+" = fork-tip file.
# See docs/autotools-patch-inventory.md for the rationale of each topic.

topic am-whitespace      obsolete Whitespace and call-style changes in automake.in
topic am-fpp             generic  Fortran: support AC_PROG_FPP preprocessed Fortran
topic am-star-name       starlink [starlink] Rename the package to Starlink Automake 1.15.1-starlink
topic am-star-checkout-fixup starlink [starlink] Restore timestamps of checked-in generated files
topic am-star-startree   starlink [starlink] Add the startree strictness and make it the default
topic am-star-f-as-fc    starlink [starlink] Compile .f files with the FC compiler
topic am-star-flags      starlink [starlink] Add STAR_CPPFLAGS, STAR_FFLAGS, STAR_FCFLAGS and STAR_LDFLAGS
topic am-star-link-scripts starlink [starlink] Accept `X_link` scripts in LDADD
topic am-star-linkmagic  starlink [starlink] Add per-language-mix link magic variables
topic am-star-core       starlink [starlink] Trace STAR_* macros and add Starlink rules
topic am-star-manifest   starlink [starlink] Record installed files in component manifests
topic am-star-messgen    starlink [starlink] Add the MESSAGES primary for messgen
topic am-star-stardocs   starlink [starlink] Add star* installation directories and stardocs rules
topic am-star-monoliths  starlink [starlink] Add the MONOLITHS primary for ADAM monoliths

# Whole files.
file am-star-checkout-fixup Makefile.am
file am-star-name         configure.ac
file am-star-name         m4/amversion.m4
file am-star-startree     lib/Automake/ChannelDefs.pm
file am-star-startree     lib/Automake/Options.pm
file am-fpp               lib/am/lang-compile.am
file am-star-linkmagic    lib/am/program.am
file am-star-linkmagic    lib/am/ltlibrary.am
file am-star-manifest     lib/am/data.am
file am-star-manifest     lib/am/install.am
file am-star-manifest     lib/am/java.am
file am-star-manifest     lib/am/libs.am
file am-star-manifest     lib/am/lisp.am
file am-star-manifest     lib/am/ltlib.am
file am-star-manifest     lib/am/mans.am
file am-star-manifest     lib/am/progs.am
file am-star-manifest     lib/am/python.am
file am-star-manifest     lib/am/scripts.am
file am-star-manifest     lib/am/texinfos.am
file am-star-core         lib/am/starlink.am
file am-star-messgen      lib/am/starlink_messgen.am
file am-star-stardocs     lib/am/starlink_stardocs.am
file am-star-monoliths    lib/am/monoliths.am

# lib/am/Makefile.inc: list the new .am files.
range am-star-monoliths   lib/am/Makefile.inc + 52
range am-star-core        lib/am/Makefile.inc + 58
range am-star-messgen     lib/am/Makefile.inc + 59
range am-star-stardocs    lib/am/Makefile.inc + 60

# bin/automake.in.  handle_monoliths is a copy of handle_programs; align
# the original tail of handle_programs with itself rather than the copy.
align bin/automake.in 2474-2502 2597-2626

range am-star-core        bin/automake.in + 4
range am-star-core        bin/automake.in + 29-39
range am-star-manifest    bin/automake.in + 88
range am-fpp              bin/automake.in + 412-416
range am-star-core        bin/automake.in + 417-420
range am-star-stardocs    bin/automake.in + 421-427
range am-star-flags       bin/automake.in + 650
range am-star-flags       bin/automake.in - 637-648
range am-star-flags       bin/automake.in + 667-678
range am-star-flags       bin/automake.in - 837-839
range am-star-flags       bin/automake.in + 867-869
range am-star-f-as-fc     bin/automake.in - 848
range am-star-f-as-fc     bin/automake.in + 878-881
range am-star-flags       bin/automake.in - 852-865
range am-star-flags       bin/automake.in + 885-898
range am-star-f-as-fc     bin/automake.in - 866
range am-star-f-as-fc     bin/automake.in + 899-902
range am-fpp              bin/automake.in + 905-952
range am-fpp              bin/automake.in - 870-872
range am-star-flags       bin/automake.in - 873
range am-fpp              bin/automake.in - 874-916
range am-fpp              bin/automake.in + 954-958
range am-star-flags       bin/automake.in + 959
range am-fpp              bin/automake.in + 960-1014
range am-star-flags       bin/automake.in - 923
range am-star-flags       bin/automake.in + 1021
range am-star-link-scripts bin/automake.in + 2279-2301
range am-whitespace       bin/automake.in - 2428
range am-whitespace       bin/automake.in + 2549
range am-star-linkmagic   bin/automake.in + 2595-2596
range am-star-linkmagic   bin/automake.in - 2482-2488
range am-star-linkmagic   bin/automake.in + 2605-2612
range am-whitespace       bin/automake.in - 2494-2498
range am-whitespace       bin/automake.in + 2618-2622
range am-star-monoliths   bin/automake.in + 2627-2882
range am-star-linkmagic   bin/automake.in + 3169-3276
range am-star-stardocs    bin/automake.in - 3540
range am-star-stardocs    bin/automake.in + 3960-4008
range am-star-core        bin/automake.in + 4214-4251
range am-star-messgen     bin/automake.in + 4783-4933
range am-star-manifest    bin/automake.in + 5029-5114
range am-star-manifest    bin/automake.in - 4390
range am-star-manifest    bin/automake.in + 5115-5116
range am-star-core        bin/automake.in + 5145-5161
range am-star-core        bin/automake.in + 5720-5790
range am-star-core        bin/automake.in + 5914-6239
range am-star-startree    bin/automake.in + 6332-6340
range am-fpp              bin/automake.in + 6441-6458
range am-fpp              bin/automake.in + 6711-6726
range am-whitespace       bin/automake.in - 6946
range am-whitespace       bin/automake.in + 7914
range am-star-monoliths   bin/automake.in + 8086-8088
range am-star-monoliths   bin/automake.in - 7159
range am-star-stardocs    bin/automake.in - 7193-7203
range am-star-stardocs    bin/automake.in + 8122-8137
range am-star-startree    bin/automake.in + 8705
range am-star-monoliths   bin/automake.in + 8714
range am-star-messgen     bin/automake.in + 8738
range am-star-core        bin/automake.in + 8748-8750
range am-star-startree    bin/automake.in + 8893-8959
range am-star-startree    bin/automake.in - 8005
range am-whitespace       bin/automake.in - 8241-8246
range am-whitespace       bin/automake.in + 9183-9191
