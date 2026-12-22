#!/bin/sh
#+
#  Name:
#     observetest.sh

#  Purpose:
#     Automake test script for OBSERVE.

#  Description:
#     Runs OBSERVE with the answers to its prompts read from
#     observe_test.dat, and checks that it succeeds and plots the
#     visibility graph to a PostScript file.

#  Exit Value:
#     Zero for success, non-zero for failure.
#-

srcdir=`cd ${srcdir-.} && pwd` || exit 1
work=observetest.dir
rm -rf $work
mkdir $work $work/adam || exit 1
cd $work || exit 1

#  Make the task exit with a non-zero status when it reports an error,
#  and keep its parameter files out of the user's ADAM directory.
ADAM_EXIT=1
ADAM_USER=`pwd`/adam
export ADAM_EXIT ADAM_USER

#  PGPLOT needs its font file, which is installed with PGPLOT.
if test -z "$PGPLOT_FONT" && test -z "$PGPLOT_DIR" && test -n "$STARLINK_DIR"; then
   PGPLOT_DIR=$STARLINK_DIR/bin/
   export PGPLOT_DIR
fi

echo "Running OBSERVE test"
../observe < $srcdir/observe_test.dat
status=$?
cd ..

if test $status -ne 0; then
   echo "OBSERVE failed with exit status $status"
   exit 1
fi
if ! head -1 $work/pgplot.ps 2>/dev/null | grep '^%!PS' > /dev/null; then
   echo "OBSERVE did not write a PostScript plot to pgplot.ps"
   exit 1
fi
rm -rf $work
exit 0
