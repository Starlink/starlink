#!/bin/bash
# Build the retinaprobe library against the Tk installed in PREFIX.
#
#   ./build-probe.sh PREFIX OUTDIR
#
# On macOS PREFIX is $MS/tk-aqua from build-tk-aqua.sh and Cairo comes from
# Homebrew (brew install cairo pkg-config); the library is
# OUTDIR/retinaprobe.dylib.  Elsewhere it is OUTDIR/retinaprobe.so, built
# against the Tk in PREFIX for X11.
set -euo pipefail
prefix=${1:?usage: build-probe.sh PREFIX OUTDIR}
out=${2:?usage: build-probe.sh PREFIX OUTDIR}
here=$(cd "$(dirname "$0")" && pwd)
mkdir -p "$out"
cairo=$(pkg-config --cflags --libs cairo)
common=(-O2 -Wall -Wextra -DUSE_TCL_STUBS -DUSE_TK_STUBS -I"$prefix/include")
stubs=(-L"$prefix/lib" -ltkstub8.6 -ltclstub8.6)
if [ "$(uname)" = Darwin ]; then
    # shellcheck disable=SC2086
    cc "${common[@]}" -DMAC_OSX_TK -dynamiclib -undefined dynamic_lookup \
        -o "$out/retinaprobe.dylib" "$here/retinaprobe.c" \
        -x objective-c "$here/retinaprobe_aqua.m" \
        $cairo "${stubs[@]}" -framework Cocoa
    echo "$out/retinaprobe.dylib"
else
    # shellcheck disable=SC2086
    cc "${common[@]}" -fPIC -shared -o "$out/retinaprobe.so" \
        "$here/retinaprobe.c" $cairo "${stubs[@]}"
    echo "$out/retinaprobe.so"
fi
