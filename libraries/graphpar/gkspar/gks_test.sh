#!/bin/sh
#+
#  Name:
#     gks_test.sh

#  Purpose:
#     Automake test script for gks_test.

#  Description:
#     Runs the gks_test ADAM task, which draws a box and a line of text
#     on the workstation given by its DEVICE parameter. The test uses a
#     PostScript device, which writes the plot to gks_test.ps in a work
#     directory rather than needing a display, and checks that the file
#     is PostScript. The work directory also holds the task's parameter
#     file.

#  Exit Value:
#     Zero for success, otherwise failure.
#-

workdir=gks_test.dir
rm -rf $workdir
mkdir $workdir || exit 1
ADAM_USER=`pwd`/$workdir
export ADAM_USER

( cd $workdir && ../gks_test 'device=ps_l;gks_test.ps' ) || exit 1

if head -c 2 $workdir/gks_test.ps 2>/dev/null | grep '^%!' > /dev/null; then
    exit 0
else
    echo "gks_test did not write PostScript to gks_test.ps" >&2
    exit 1
fi
