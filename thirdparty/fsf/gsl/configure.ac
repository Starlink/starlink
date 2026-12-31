dnl    Process this file with autoconf to produce a configure script
AC_REVISION($Revision: 19893 $)

dnl    Initialisation: package name and version number
AC_INIT(gsl, 1.16, starlink@jiscmail.ac.uk)

dnl    Require autoconf-2.50 at least
AC_PREREQ(2.50)
dnl    Require Starlink automake
AM_INIT_AUTOMAKE(1.8.2-starlink)

dnl    Sanity-check: name a file in the source directory -- if this
dnl    isn't found then configure will complain
AC_CONFIG_SRCDIR([gsl/configure.ac])

dnl    Include defaults for Starlink configurations
STAR_DEFAULTS

dnl    We may want to invoke make recursively
AC_PROG_MAKE_SET

dnl    GSL likes a C99 compiler to handle the inlining of functions.
dnl    When we have a C99 compiler that isn't GCC we need to define
dnl    GSL_C99_INLINE to make this work.
AC_PROG_CC
if test "$GCC" != "yes"; then
   case $ac_prog_cc_stdc in
      c99|c11|c23) CC="$CC -DGSL_C99_INLINE" ;;
   esac
fi

dnl    To configure gsl, run ./configure in the subdirectory.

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
   cp "$star_aux_dir/config.sub" gsl/config.sub \
   && cp "$star_aux_dir/config.guess" gsl/config.guess \
   && chmod +x gsl/config.sub gsl/config.guess
else
   AC_MSG_WARN([unable to find a modern config.sub/config.guess for gsl])
fi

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
   cd gsl; \
   cmd="./configure --prefix=$prefix \
                    --srcdir=. \
                    $star_extra_items \
                    --cache-file=../config.cache"; \
   echo $cmd; \
   $cmd; \
)
           
STAR_SPECIAL_INSTALL_COMMAND([
   ( cd gsl; $(MAKE) INSTALL_ROOT=$$DESTDIR DESTDIR=$$DESTDIR install );
])

AC_CONFIG_FILES([Makefile component.xml])

AC_OUTPUT
