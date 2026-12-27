#!/bin/sh
#+
#  Name:
#     cpgdemo.sh

#  Purpose:
#     Automake test script for the C binding of PGPLOT.

#  Description:
#     Runs cpgdemo, which asks for a graphics device on standard input,
#     on the PostScript device, with the font file from the build tree,
#     and checks that it exits successfully and writes a PostScript
#     file. PGPLOT does not ask for confirmation between pages on a
#     non-interactive device, so the demonstration runs unattended.

#  Exit Value:
#     Zero for success, otherwise failure.
#-

PGPLOT_FONT=`pwd`/../fonts/grfont.dat
export PGPLOT_FONT

work=cpgdemo.dir
rm -rf $work
mkdir $work || exit 1
cd $work || exit 1

echo 'cpgdemo.ps/PS' | ../cpgdemo
status=$?
if test $status -ne 0; then
   exit $status
fi
if head -c 2 cpgdemo.ps 2> /dev/null | grep '^%!' > /dev/null; then
   exit 0
fi
echo "cpgdemo.sh: cpgdemo did not write the PostScript file cpgdemo.ps" >&2
exit 1
