#!/bin/sh
#+
#  Name:
#     ncar_examples.sh

#  Purpose:
#     Automake test script for the NCAR example programs.

#  Description:
#     Runs each NCAR example program on the GKS PostScript workstation,
#     with an output file of its own, in a work directory of its own.
#     The T* examples ask for the number of a GKS workstation type on
#     standard input, and their output file is named by the GCON74
#     environment variable. EXAMPL asks for an SGS workstation name.
#     The test checks that each example exits successfully, writes a
#     PostScript file, and reports no NCAR error.

#  Exit Value:
#     Zero for success, otherwise failure.
#-

#  GKS workstation type of the A4 landscape PostScript printer.
pstype=2701

top=`pwd`
work=ncar_examples.dir
rm -rf $work
mkdir $work || exit 1

status=0
for prog in exampl tautog tcnqck tcnsmt tcnsup tconan tconaq tconas \
            tconre tdashc tdashl tdashp tdashs tezmap tgrida thafto \
            thstgr tisohr tisosr tpwrtx tpwry tpwrzi tpwrzs tpwrzt \
            tsrfac tthree tvelvc; do
   mkdir $work/$prog || exit 1
   cd $work/$prog || exit 1
   if test $prog = exampl; then
      echo "ps_l;$prog.ps" | $top/$prog > $prog.log 2>&1
   else
      echo $pstype | GCON74=$prog.ps $top/$prog > $prog.log 2>&1
   fi
   result=$?
   if test $result -ne 0; then
      cat $prog.log
      echo "ncar_examples.sh: $prog failed with status $result" >&2
      status=1
   elif grep '^ *ERROR  *[0-9][0-9]* IN' $prog.log > /dev/null; then
      cat $prog.log
      echo "ncar_examples.sh: $prog reported an NCAR error" >&2
      status=1
   elif head -c 2 $prog.ps 2> /dev/null | grep '^%!' > /dev/null; then
      echo "PASS: $prog"
   else
      cat $prog.log
      echo "ncar_examples.sh: $prog did not write the PostScript file $prog.ps" >&2
      status=1
   fi
   cd $top || exit 1
done
exit $status
