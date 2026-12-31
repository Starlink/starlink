#!/bin/sh
#+
#  Name:
#     gnsrun_idi.sh

#  Purpose:
#     Automake test script for gnsrun_idi.

#  Description:
#     Runs gnsrun_idi, which lists the IDI workstations and then asks
#     for one on which to draw a test message. The test answers with
#     the X-windows device. IDI needs a PseudoColor or GrayScale
#     visual, which desktop X servers no longer provide, so the test
#     runs on its own Xvfb server with an 8-bit screen, and is skipped
#     when Xvfb is not available. gnsrun_idi exits successfully even
#     when IDI fails, so the test also checks that the device was
#     opened and that no failure was reported.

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
   echo "gnsrun_idi.sh: Xvfb is not available, so the test is skipped"
   exit 77
fi

work=gnsrun_idi.dir
rm -rf $work
mkdir $work || exit 1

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
      echo "gnsrun_idi.sh: Xvfb did not start"
      cat $work/xvfb.log
      exit 1
   fi
   sleep 1
done
DISPLAY=:`cat $work/display`
export DISPLAY

echo xwindows | ./gnsrun_idi > $work/out 2>&1
status=$?
cat $work/out
if test $status -ne 0; then
   exit $status
fi
if grep 'Please see your system manager' $work/out > /dev/null; then
   echo "gnsrun_idi.sh: gnsrun_idi reported a failure" >&2
   exit 1
fi
if grep 'will be opened' $work/out > /dev/null; then
   exit 0
fi
echo "gnsrun_idi.sh: gnsrun_idi did not open the IDI device" >&2
exit 1
