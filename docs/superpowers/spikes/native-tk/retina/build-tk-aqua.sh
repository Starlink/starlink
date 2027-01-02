#!/bin/bash
# Build the newest Tcl and Tk 8.6 release (the newest core-8-6-N tag) with
# Tk's Aqua windowing system, into $MS/tk-aqua, with Tk's private headers.
#
#   MS=/path/to/mac/scratch ./build-tk-aqua.sh
set -euo pipefail
: "${MS:?set MS to a scratch directory}"
prefix=$MS/tk-aqua
src=$MS/tk-aqua-src
mkdir -p "$src"

newest_tag() {
    git ls-remote --tags "$1" 'core-8-6-*' | awk '{print $2}' |
        sed 's,refs/tags/,,' | grep -E '^core-8-6-[0-9]+$' | sort -V | tail -1
}

for pkg in tcl tk; do
    url=https://github.com/tcltk/$pkg
    tag=$(newest_tag "$url")
    if [ ! -d "$src/$pkg" ]; then
        git clone --quiet --depth 1 --branch "$tag" "$url" "$src/$pkg"
    fi
    echo "$pkg $tag"
done

jobs=$(sysctl -n hw.ncpu 2>/dev/null || echo 4)

cd "$src/tcl/unix"
./configure --prefix="$prefix" --enable-threads --enable-64bit
make -j"$jobs"
make install install-private-headers

cd "$src/tk/unix"
./configure --prefix="$prefix" --with-tcl="$prefix/lib" --enable-aqua \
    --enable-threads --enable-64bit
make -j"$jobs"
make install install-private-headers

"$prefix/bin/wish8.6" <<'TCL'
puts "Tk [info patchlevel] [tk windowingsystem]"
exit
TCL
