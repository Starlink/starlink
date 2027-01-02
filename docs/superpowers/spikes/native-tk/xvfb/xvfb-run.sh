#!/bin/bash
# Run a command on a private Xvfb display started from xvfb.sif.
#
# Usage: xvfb-run.sh COMMAND [ARG...]
#
# The image is $XVFB_SIF, or xvfb.sif in $S (default
# /sdf/data/rubin/user/timj/work/scratch/native-tk).  The display is the
# first free one from :90 up, with a 1600x1400x24 screen and no TCP.
# WAYLAND_DISPLAY is unset for the command.  Xvfb is stopped by its
# process id when the command ends, and the command's status is returned.

set -u
S=${S:-/sdf/data/rubin/user/timj/work/scratch/native-tk}
SIF=${XVFB_SIF:-$S/xvfb.sif}

if [ $# -eq 0 ]; then
    echo "usage: $0 COMMAND [ARG...]" >&2
    exit 2
fi
if [ ! -f "$SIF" ]; then
    echo "$0: no Xvfb image at $SIF" >&2
    exit 2
fi

n=90
while [ -e "/tmp/.X11-unix/X$n" ] || [ -e "/tmp/.X$n-lock" ]; do
    n=$((n + 1))
done

apptainer exec "$SIF" Xvfb ":$n" -screen 0 1600x1400x24 -nolisten tcp \
    >"${TMPDIR:-/tmp}/xvfb-$n.log" 2>&1 &
xvfb_pid=$!
trap 'kill "$xvfb_pid" 2>/dev/null; wait "$xvfb_pid" 2>/dev/null' EXIT

for _ in $(seq 100); do
    [ -S "/tmp/.X11-unix/X$n" ] && break
    if ! kill -0 "$xvfb_pid" 2>/dev/null; then
        echo "$0: Xvfb did not start; see ${TMPDIR:-/tmp}/xvfb-$n.log" >&2
        exit 2
    fi
    sleep 0.1
done
if [ ! -S "/tmp/.X11-unix/X$n" ]; then
    echo "$0: Xvfb :$n did not appear within 10 s" >&2
    exit 2
fi

env -u WAYLAND_DISPLAY DISPLAY=":$n" "$@"
