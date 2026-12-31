#!/bin/sh
#+
#  Name:
#     pgp_test.sh

#  Purpose:
#     Automake test script for pgp_test.

#  Description:
#     Runs the pgp_test ADAM task, which draws a histogram through
#     PGPLOT on the device given by its DEVICE parameter. The test uses
#     the ps_l PostScript device, which writes the plot to pgp_test.ps
#     in a work directory rather than needing a display, and checks that
#     the file is PostScript. The work directory also holds the task's
#     parameter file.

#  Exit Value:
#     Zero for success, otherwise failure.
#-

workdir=pgp_test.dir
rm -rf $workdir
mkdir $workdir || exit 1
ADAM_USER=`pwd`/$workdir
export ADAM_USER

( cd $workdir && ../pgp_test 'device=ps_l;pgp_test.ps' ) || exit 1

if head -c 2 $workdir/pgp_test.ps 2>/dev/null | grep '^%!' > /dev/null; then
    exit 0
else
    echo "pgp_test did not write PostScript to pgp_test.ps" >&2
    exit 1
fi
