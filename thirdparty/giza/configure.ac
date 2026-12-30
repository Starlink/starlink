dnl    Process this file with autoconf to produce a configure script

dnl    The version is that of the Giza release which the submodule follows.
AC_INIT(giza, 2.0.2, starlink@jiscmail.ac.uk)

dnl    Require autoconf-2.50 at least
AC_PREREQ(2.50)

AM_INIT_AUTOMAKE(1.8.2-starlink)

dnl    Ensure that we have the submodule
AC_CONFIG_SRCDIR([giza/configure.ac])

STAR_DEFAULTS

dnl    We may want to invoke make recursively
AC_PROG_MAKE_SET

dnl    Starlink's own SDL3 is in the prefix.  This is for Giza's configure too.
PKG_CONFIG_PATH="$prefix/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
export PKG_CONFIG_PATH

dnl    The link scripts name the libraries that Giza itself needs.
AC_PATH_PROG([PKG_CONFIG], [pkg-config])
AC_MSG_CHECKING([for Cairo, FreeType and Fontconfig])
if test -n "$PKG_CONFIG" \
   && GIZA_DEPLIBS=`$PKG_CONFIG --libs cairo freetype2 fontconfig 2>/dev/null`; then
   AC_MSG_RESULT([$GIZA_DEPLIBS])
else
   AC_MSG_RESULT([no])
   AC_MSG_ERROR([Giza needs pkg-config and the development files of Cairo, FreeType and Fontconfig])
fi
AC_SUBST([GIZA_DEPLIBS])

dnl    Only the program that shows windows is linked with SDL.
AC_MSG_CHECKING([for SDL 3.2 or later])
if $PKG_CONFIG --atleast-version=3.2.0 sdl3; then
   sdl_version=`$PKG_CONFIG --modversion sdl3`
   AC_MSG_RESULT([$sdl_version])
else
   AC_MSG_RESULT([no])
   AC_MSG_ERROR([Giza needs SDL 3.2 or later. Install its development files, or run "make configure-deps" in the top directory to build Starlink's copy])
fi

dnl    The component sdl3 installs SDL3 if the system has none.
STAR_DECLARE_DEPENDENCIES([configure], [sdl3])

dnl    To configure Giza, run ./configure in the subdirectory.  Its
dnl    configure script is part of its source.

#  Look for --disable-shared and pass it on.
star_extra_items=
for ac_arg in $ac_configure_args; do
   case $ac_arg in
      *-disable-shared*)
         star_extra_items="--disable-shared"
      ;;
   esac
done
export star_extra_items
(
   cd giza; \
   cmd="./configure --prefix=$prefix \
                    --without-x \
                    --disable-cocoa \
                    --enable-pgplot-pages \
                    --with-window-program \
                    $star_extra_items"; \
   echo $cmd; \
   $cmd; \
) || AC_MSG_ERROR([failed to configure nested giza source tree])

dnl    Declare the run-time and link-time dependencies of this package:
dnl    pgplot_link_adam uses their link scripts. It also names
dnl    libpgppar_adam, which is in graphpar. Each component that uses
dnl    pgplot_link_adam declares that dependency.
STAR_DECLARE_DEPENDENCIES([link], [chr mers psx])

dnl    Install using a staging area to get the files of Giza listed in
dnl    the manifest with the link scripts.  No manifest is written if either
dnl    command fails.
STAR_SPECIAL_INSTALL_COMMAND([
   ( cd giza && $(MAKE) DESTDIR=$$DESTDIR install ) && \
   $(MAKE) DESTDIR=$$DESTDIR install-exec
])

AC_CONFIG_FILES([Makefile component.xml])
AC_CONFIG_FILES([pgplot_link], [chmod +x pgplot_link])
AC_CONFIG_FILES([pgplot_link_adam], [chmod +x pgplot_link_adam])
AC_CONFIG_FILES([xmake], [chmod +x xmake])
AC_CONFIG_FILES([xdestroy], [chmod +x xdestroy])

AC_OUTPUT
