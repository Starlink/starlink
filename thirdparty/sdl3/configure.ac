dnl    Process this file with autoconf to produce a configure script

dnl    The version is that of the SDL release which the submodule is at.
AC_INIT([sdl3],[3.4.22],[starlink@jiscmail.ac.uk])

dnl    Require autoconf-2.50 at least
AC_PREREQ([2.50])
dnl    Require Starlink automake
AM_INIT_AUTOMAKE(1.8.2-starlink)

dnl    A file of the component itself: the submodule is only needed to build SDL3.
AC_CONFIG_SRCDIR([component.xml.in])

dnl    Include defaults for Starlink configurations
STAR_DEFAULTS

dnl    We may want to invoke make recursively
AC_PROG_MAKE_SET

AC_ARG_WITH([bundled-sdl3],
   [AS_HELP_STRING([--with-bundled-sdl3],
      [build SDL3 even if the system has it (default: only if it does not)])],
   [], [with_bundled_sdl3=no])

dnl    Check for an SDL3 in the system. If there is one, and we have not been
dnl    told to proceed regardless, then this component will not build anything.
dnl    A copy in the prefix was installed by this component.
AC_PATH_PROG([PKG_CONFIG], [pkg-config])
MAIN_TARGET="sdl3-src"
AC_MSG_CHECKING([for SDL 3.2 or later in the system])
if test "X$with_bundled_sdl3" != "Xno"; then
   AC_MSG_RESULT([skipped])
elif test -n "$PKG_CONFIG" && $PKG_CONFIG --atleast-version=3.2.0 sdl3 \
     && test "`$PKG_CONFIG --variable=prefix sdl3`" != "$prefix"; then
   sdl_version=`$PKG_CONFIG --modversion sdl3`
   AC_MSG_RESULT([$sdl_version])
   MAIN_TARGET="sdl3-stamp"
else
   AC_MSG_RESULT([no])
fi
AC_SUBST([MAIN_TARGET])

dnl    Ensure that we have the submodule if SDL3 has to be built.
if test "$MAIN_TARGET" = "sdl3-src" \
   && test ! -f "$srcdir/SDL/CMakeLists.txt"; then
   AC_MSG_ERROR([SDL3 has to be built, which needs its source. Run "git submodule update --init thirdparty/sdl3/SDL" in the top directory to get it])
fi

dnl    SDL3 needs CMake 3.16 or later.  Use that of the system, or else that of
dnl    VTK, which is part of Starlink: the program if VTK is built, or else its
dnl    source, from which make builds a copy in the directory cmake.
AC_ARG_VAR([CMAKE], [CMake 3.16 or later, to build SDL3])
CMAKE_TARGET=
CMAKE_SOURCE=`cd .. && pwd`/kitware/vtk/cmake
if test "$MAIN_TARGET" = "sdl3-src"; then
   AC_CHECK_PROGS([CMAKE], [cmake], [cmake])
   AC_MSG_CHECKING([for CMake 3.16 or later])
   cmake_found=
   for cmake in "$CMAKE" "$CMAKE_SOURCE/bin/cmake"; do
      cmake_version=`$cmake --version 2>/dev/null | sed -n 's/^cmake version //p'`
      AS_VERSION_COMPARE([${cmake_version:-0}], [3.16], [],
         [cmake_found=$cmake], [cmake_found=$cmake])
      test -z "$cmake_found" || break
   done
   if test -n "$cmake_found"; then
      CMAKE=$cmake_found
      AC_MSG_RESULT([$CMAKE, version $cmake_version])
   elif test -f "$CMAKE_SOURCE/bootstrap"; then
      dnl    VTK builds CMake in its source.  CMake then refuses to be built
      dnl    elsewhere from it while one of these is there, which "make clean"
      dnl    does not remove.
      cmake_left=
      for file in Bootstrap.cmk CMakeCache.txt Source/cmConfigure.h \
                  Source/CTest/Curl/config.h Utilities/cmThirdParty.h \
                  Utilities/cmcurl/lib/curl_config.h \
                  Utilities/cmlibarchive/config.h Utilities/cmliblzma/config.h \
                  Utilities/cmnghttp2/config.h; do
         test ! -e "$CMAKE_SOURCE/$file" || cmake_left="$cmake_left $file"
      done
      if test -n "$cmake_left"; then
         AC_MSG_RESULT([no])
         AC_MSG_ERROR([SDL3 has to be built, which needs CMake, and $CMAKE_SOURCE has a part of an earlier build. Install CMake 3.16 or later, or remove these from that directory:$cmake_left])
      fi
      CMAKE=cmake/bin/cmake
      CMAKE_TARGET=$CMAKE
      AC_MSG_RESULT([no, so make builds it from $CMAKE_SOURCE])
   else
      AC_MSG_RESULT([no])
      AC_MSG_ERROR([SDL3 has to be built, which needs CMake. Install CMake 3.16 or later, or run "git submodule update --init thirdparty/kitware/vtk/cmake" in the top directory to get the source of Starlink's copy])
   fi
fi
AC_SUBST([CMAKE_TARGET])
AC_SUBST([CMAKE_SOURCE])

dnl    Use a special install so we can keep the manifest correct.
STAR_SPECIAL_INSTALL_COMMAND([
    if test $(MAIN_TARGET) = "sdl3-src"; then
       cd build && $(MAKE) DESTDIR=$$DESTDIR install;
    fi])

AC_CONFIG_FILES([Makefile component.xml])

AC_OUTPUT
