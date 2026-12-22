dnl    Process this file with autoconf to produce a configure script
AC_REVISION($Revision$)

dnl    Initialisation: package name and version number
AC_INIT(blt, 2.5.2, starlink@jiscmail.ac.uk)

dnl    Require autoconf-2.50 at least
AC_PREREQ(2.50)
dnl    Require Starlink automake
AM_INIT_AUTOMAKE(1.8.2-starlink)

dnl    Sanity-check: name a file in the source directory -- if this
dnl    isn't found then configure will complain
AC_CONFIG_SRCDIR([wizeblt/configure.in])

dnl    We may want to invoke make recursively
AC_PROG_MAKE_SET

dnl    Include defaults for Starlink configurations
STAR_DEFAULTS

STAR_DECLARE_DEPENDENCIES([build], [tcl tk])

dnl    Locate a suitable Starlink Tcl/Tk for this build.
STAR_PATH_TCLTK(8.6, tk)

dnl    Allow user control over Tcl and Tk.
AC_ARG_WITH(tcl, [  --with-tcl              directory containing tcl configuration (tclConfig.sh)],
            with_tclconfig=${withval})
AC_ARG_WITH(tk, [  --with-tk              directory containing tk configuration (tkConfig.sh)],
            with_tkconfig=${withval})

dnl    If no Tcl/Tk given explicitly use the Starlink versions.
if test "$with_tcl" = ""; then
   with_tcl="$TCL_PREFIX/lib"
fi
if test "$with_tk" = ""; then
   with_tk="$TCL_PREFIX/lib"
fi

dnl    To configure BLT, run ./configure in the subdirectory.
dnl   Look for --disable-shared and pass it on.
star_extra_items=
for ac_arg in $ac_configure_args; do
   case $ac_arg in 
      *-disable-shared*)
         star_extra_items="--disable-shared"
      ;;
   esac
done
export star_extra_items

dnl    Refresh the nested package's config.sub and config.guess, which
dnl    predate current hosts such as arm64 and aarch64, from the copies
dnl    that come with automake.
star_aux_dir=
for star_automake in automake "$STARCONF_DEFAULT_PREFIX/buildsupport/bin/automake"
do
    star_aux_dir=`$star_automake --print-libdir 2>/dev/null` || star_aux_dir=
    if test -n "$star_aux_dir" && test -f "$star_aux_dir/config.sub" \
       && test -f "$star_aux_dir/config.guess"; then
        break
    fi
    star_aux_dir=
done
if test -n "$star_aux_dir"; then
   cp "$star_aux_dir/config.sub" wizeblt/cf/config.sub \
   && cp "$star_aux_dir/config.guess" wizeblt/cf/config.guess \
   && chmod +x wizeblt/cf/config.sub wizeblt/cf/config.guess
else
   AC_MSG_WARN([unable to find a modern config.sub/config.guess for wizeblt])
fi

dnl    On macOS the BLT libraries are named by their run-time search path
dnl    (@rpath), and the programs, installed in bin, search the lib
dnl    directory relative to their own location, so the installation can
dnl    be moved.
AC_CANONICAL_HOST
star_blt_rpath=""
case "$host_os" in
   darwin*)
      star_blt_rpath="-Wl,-rpath,@loader_path/../lib"
      ;;
esac

(
   cd wizeblt; \
   if test -n "$star_blt_rpath"; then \
      LDFLAGS="$LDFLAGS $star_blt_rpath"; \
      export LDFLAGS; \
   fi; \
   cmd="./configure --prefix=$prefix \
                    --srcdir=. \
                    $star_extra_items \
                    --cache-file=../config.cache \
                    --with-tcl=$with_tcl \
                    --with-tk=$with_tk"; \
   echo $cmd; \
   $cmd; \
) || AC_MSG_ERROR([failed to configure wizeblt subdirectory])
           
STAR_SPECIAL_INSTALL_COMMAND([
   ( cd wizeblt; $(MAKE) INSTALL_ROOT=$$DESTDIR DESTDIR=$$DESTDIR install );
])

AC_CONFIG_FILES([Makefile component.xml])

AC_OUTPUT
