#!/bin/bash
# Build VTK 9 with its Tk render widget, and only the modules gaia3d needs,
# against the Tcl and Tk installed in TCLTK_PREFIX.
#
#   ./build-vtk.sh TCLTK_PREFIX OUTDIR [JOBS]
#
# The source goes in OUTDIR/src (tag v9.7.3), the build in OUTDIR/build and
# the installation in OUTDIR/install.  On Linux TCLTK_PREFIX is the Starlink
# installation; on macOS it is $MS/tk-aqua from ../retina/build-tk-aqua.sh,
# whose Tk private headers the widget needs there.
set -euo pipefail
prefix=${1:?usage: build-vtk.sh TCLTK_PREFIX OUTDIR [JOBS]}
out=${2:?usage: build-vtk.sh TCLTK_PREFIX OUTDIR [JOBS]}
jobs=${3:-8}
tag=v9.7.3

if [ ! -d "$out/src" ]; then
    git clone --quiet --depth 1 --branch "$tag" \
        https://gitlab.kitware.com/vtk/vtk.git "$out/src"
fi

# VTK offers VTK_USE_TK only with Python wrapping, although the Tk render
# widget needs no Python; the patch makes it a plain option.
here=$(cd "$(dirname "$0")" && pwd)
if git -C "$out/src" apply --check "$here/vtk-use-tk-without-python.patch" 2>/dev/null; then
    git -C "$out/src" apply "$here/vtk-use-tk-without-python.patch"
fi

if [ "$(uname)" = Darwin ]; then
    ext=dylib
    platform=(-DTK_INTERNAL_PATH="$prefix/include")
else
    ext=so
    platform=()
fi

modules=(RenderingTk RenderingOpenGL2 RenderingVolumeOpenGL2
         InteractionWidgets InteractionStyle FiltersCore ImagingCore IOImage)
enable=()
for m in "${modules[@]}"; do
    enable+=(-DVTK_MODULE_ENABLE_VTK_$m=YES)
done
# DONT_WANT rather than NO: a group set to NO also forbids the modules that
# the enabled ones depend on.
groups=()
for g in Imaging MPI Qt Rendering StandAlone Views Web; do
    groups+=(-DVTK_GROUP_ENABLE_$g=DONT_WANT)
done

start=$(date +%s)
cmake -S "$out/src" -B "$out/build" \
    -DCMAKE_BUILD_TYPE=Release \
    -DCMAKE_INSTALL_PREFIX="$out/install" \
    -DBUILD_SHARED_LIBS=ON \
    -DVTK_USE_TK=ON \
    -DVTK_WRAP_PYTHON=OFF \
    -DVTK_BUILD_TESTING=OFF \
    -DVTK_BUILD_ALL_MODULES=OFF \
    "${groups[@]}" "${enable[@]}" \
    -DTCL_INCLUDE_PATH="$prefix/include" \
    -DTK_INCLUDE_PATH="$prefix/include" \
    -DTCL_LIBRARY="$prefix/lib/libtcl8.6.$ext" \
    -DTK_LIBRARY="$prefix/lib/libtk8.6.$ext" \
    -DTCL_TCLSH="$prefix/bin/tclsh8.6" \
    -DTK_WISH="$prefix/bin/wish8.6" \
    "${platform[@]}"
cmake --build "$out/build" -j "$jobs"
cmake --install "$out/build"
echo "VTK $tag built in $(( $(date +%s) - start )) s"
