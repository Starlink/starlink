#!/bin/sh
#+
#  Name:
#     Subplex.sh

#  Purpose:
#     Automake test script for PDA_SUBPLX.

#  Description:
#     Runs Subplex, which reads the description of its minimization
#     problem from standard input, on the problem in Subplex.in, and
#     checks that the minimization ends with its tolerance satisfied.

#  Exit Value:
#     Zero for success, otherwise failure.
#-

srcdir=${srcdir-.}
out=Subplex.log.tmp
./Subplex < $srcdir/Subplex.in > $out 2>&1
status=$?
cat $out
if test $status -ne 0; then
   rm -f $out
   exit $status
fi
if grep 'iflag =  0' $out > /dev/null; then
   rm -f $out
   exit 0
fi
rm -f $out
echo "Subplex.sh: the minimization did not satisfy its tolerance" >&2
exit 1
