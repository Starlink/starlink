#!/bin/sh
#+
#  Name:
#     pgdemo.sh

#  Purpose:
#     Automake test script for the PGPLOT demonstration programs.

#  Description:
#     Runs each of the PGPLOT demonstrations that need no cursor input.
#     Each one asks for a graphics device on standard input, and is
#     given the PostScript device with an output file of its own.
#     PGPLOT does not ask for confirmation between pages on a
#     non-interactive device, so the demonstrations run unattended.
#     The font file is taken from the build tree. The test checks that
#     each demonstration exits successfully and writes a PostScript
#     file.

#  Exit Value:
#     Zero for success, otherwise failure.
#-

PGPLOT_FONT=`pwd`/../fonts/grfont.dat
export PGPLOT_FONT

work=pgdemo.dir
rm -rf $work
mkdir $work || exit 1
cd $work || exit 1

status=0
for demo in pgdemo1 pgdemo2 pgdemo3 pgdemo4 pgdemo7 pgdemo8 pgdemo9 \
            pgdemo10 pgdemo11 pgdemo12 pgdemo15 pgdemo16 pgdemo17; do
   echo "$demo.ps/PS" | ../$demo > $demo.log 2>&1
   result=$?
   if test $result -ne 0; then
      cat $demo.log
      echo "pgdemo.sh: $demo failed with status $result" >&2
      status=1
   elif head -c 2 $demo.ps 2> /dev/null | grep '^%!' > /dev/null; then
      echo "PASS: $demo"
   else
      cat $demo.log
      echo "pgdemo.sh: $demo did not write the PostScript file $demo.ps" >&2
      status=1
   fi
done
exit $status
