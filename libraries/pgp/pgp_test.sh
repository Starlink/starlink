#!/bin/sh
#+
#  Name:
#     pgp_test.sh

#  Purpose:
#     Automake test script for PGP.

#  Description:
#     Runs pgp_test, which asks for a graphics device on standard input,
#     on the GKS PostScript device, and checks that it exits
#     successfully and writes a PostScript file.

#  Exit Value:
#     Zero for success, otherwise failure.
#-

work=pgp_test.dir
rm -rf $work
mkdir $work || exit 1
cd $work || exit 1

echo 'ps_l;pgp_test.ps' | ../pgp_test
status=$?
if test $status -ne 0; then
   exit $status
fi
if head -c 2 pgp_test.ps 2> /dev/null | grep '^%!' > /dev/null; then
   exit 0
fi
echo "pgp_test.sh: pgp_test did not write the PostScript file pgp_test.ps" >&2
exit 1
