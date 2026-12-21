#!/bin/sh
#+
#  Name:
#     agitest.sh

#  Purpose:
#     Automake test script for AGI.

#  Description:
#     Runs agi_test on the X-windows device, which has both the GKS
#     and the IDI support that the test needs. IDI needs a PseudoColor
#     or GrayScale visual, which desktop X servers no longer provide,
#     so the test runs on its own Xvfb server with an 8-bit screen.
#     The test is skipped when Xvfb is not available. The AGI
#     database is kept in a work directory, since the test clears the
#     database entry for the device.

#  Exit Value:
#     Zero for success, 77 if skipped, otherwise failure.
#-

xvfb=
for dir in `echo "$PATH" | sed 's/:/ /g'` /opt/X11/bin; do
   if test -x "$dir/Xvfb"; then
      xvfb=$dir/Xvfb
      break
   fi
done
if test -z "$xvfb"; then
   echo "agitest.sh: Xvfb is not available, so the test is skipped"
   exit 77
fi

work=agitest.dir
rm -rf $work
mkdir $work || exit 1
AGI_USER=`pwd`/$work
export AGI_USER

#  PGPLOT needs its font file, which is installed with PGPLOT.
if test -z "$PGPLOT_FONT" && test -z "$PGPLOT_DIR" && test -n "$STARLINK_DIR"; then
   PGPLOT_DIR=$STARLINK_DIR/bin/
   export PGPLOT_DIR
fi

#  Start the X server, which writes the number of the display it
#  chooses to file descriptor 3.
$xvfb -displayfd 3 -screen 0 1024x768x8 -nolisten tcp \
   3> $work/display 2> $work/xvfb.log &
xpid=$!
trap 'kill $xpid 2> /dev/null' 0 1 2 15

tries=0
while test ! -s $work/display; do
   tries=`expr $tries + 1`
   if test $tries -gt 30; then
      echo "agitest.sh: Xvfb did not start"
      cat $work/xvfb.log
      exit 1
   fi
   sleep 1
done
DISPLAY=:`cat $work/display`
export DISPLAY

echo xwindows | ./agi_test
status=$?
exit $status
