#!/bin/sh
#+
#  Name:
#     sgs_test.sh

#  Purpose:
#     Automake test script for sgs_test.

#  Description:
#     Runs the sgs_test ADAM task, which draws a box and a line of text
#     through SGS on the device given by its DEVICE parameter. The test
#     uses a PostScript device, which writes the plot to sgs_test.ps in a
#     work directory rather than needing a display, and checks that the
#     file is PostScript. The work directory also holds the task's
#     parameter file. The interface file gives the DEVICE parameter
#     the keyword V_DEVICE.

#  Exit Value:
#     Zero for success, otherwise failure.
#-

workdir=sgs_test.dir
rm -rf $workdir
mkdir $workdir || exit 1
ADAM_USER=`pwd`/$workdir
export ADAM_USER

( cd $workdir && ../sgs_test 'v_device=ps_l;sgs_test.ps' ) || exit 1

if head -c 2 $workdir/sgs_test.ps 2>/dev/null | grep '^%!' > /dev/null; then
    exit 0
else
    echo "sgs_test did not write PostScript to sgs_test.ps" >&2
    exit 1
fi
