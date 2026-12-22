#!/bin/sh
#+
#  Name:
#     sgs_examples.sh

#  Purpose:
#     Automake test script for the SGS example programs.

#  Description:
#     Runs sgs_test, sgsx1 and sgsx2, each of which asks for a
#     workstation on standard input, on the GKS PostScript device with
#     an output file of its own, and checks that each one exits
#     successfully and writes a PostScript file.

#  Exit Value:
#     Zero for success, otherwise failure.
#-

work=sgs_examples.dir
rm -rf $work
mkdir $work || exit 1
cd $work || exit 1

status=0
for prog in sgs_test sgsx1 sgsx2; do
   echo "ps_l;$prog.ps" | ../$prog > $prog.log 2>&1
   result=$?
   if test $result -ne 0; then
      cat $prog.log
      echo "sgs_examples.sh: $prog failed with status $result" >&2
      status=1
   elif head -c 2 $prog.ps 2> /dev/null | grep '^%!' > /dev/null; then
      echo "PASS: $prog"
   else
      cat $prog.log
      echo "sgs_examples.sh: $prog did not write the PostScript file $prog.ps" >&2
      status=1
   fi
done
exit $status
