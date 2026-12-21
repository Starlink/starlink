#!/bin/sh
#+
#  Name:
#     gnsrun_gks.sh

#  Purpose:
#     Automake test script for gnsrun_gks.

#  Description:
#     Runs gnsrun_gks, which lists the GKS workstations and then asks
#     for one on which to draw a test plot. The test answers with a
#     PostScript device, which writes the plot to gks74.ps in a work
#     directory rather than needing a display, and checks that the
#     file is PostScript.

#  Exit Value:
#     Zero for success, otherwise failure.
#-

workdir=gnsrun_gks.dir
rm -rf $workdir
mkdir $workdir || exit 1

( cd $workdir && echo ps_l | ../gnsrun_gks ) || exit 1

if head -c 2 $workdir/gks74.ps 2>/dev/null | grep '^%!' > /dev/null; then
    exit 0
else
    echo "gnsrun_gks did not write PostScript to gks74.ps" >&2
    exit 1
fi
