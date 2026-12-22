#!/bin/sh
#+
#  Name:
#     cat_test.sh

#  Purpose:
#     Automake test script for CAT.

#  Description:
#     Runs cat_test, which creates the small text list catalogue
#     testcat.TXT, and compares the catalogue with testcat.TXT.out.
#     cat_test opens the catalogue as a new file, so any copy left by an
#     earlier run is removed first.

#  Exit Value:
#     Zero for success, otherwise failure.
#-

srcdir=${srcdir-.}
rm -f testcat.TXT
./cat_test
status=$?
if test $status -ne 0; then
   rm -f testcat.TXT
   exit $status
fi
if cmp testcat.TXT $srcdir/testcat.TXT.out; then
   rm -f testcat.TXT
   exit 0
fi
diff $srcdir/testcat.TXT.out testcat.TXT
echo "cat_test.sh: testcat.TXT differs from testcat.TXT.out" >&2
rm -f testcat.TXT
exit 1
