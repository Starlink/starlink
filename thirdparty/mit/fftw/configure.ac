dnl    Process this file with autoconf to produce a configure script
AC_REVISION($Revision: 19893 $)

dnl    Initialisation: package name and version number
AC_INIT(fftw, 3.3.4, starlink@jiscmail.ac.uk)

dnl    Require autoconf-2.50 at least
AC_PREREQ(2.50)
dnl    Require Starlink automake
AM_INIT_AUTOMAKE(1.8.2-starlink)

dnl    Sanity-check: name a file in the source directory -- if this
dnl    isn't found then configure will complain
AC_CONFIG_SRCDIR([fftw/configure.ac])

dnl    Include defaults for Starlink configurations
STAR_DEFAULTS

dnl    We may want to invoke make recursively
AC_PROG_MAKE_SET

dnl    Conditional defining whether we build with POSIX thread support.
dnl    We do this by default.
star_extra_items=
AC_ARG_WITH([pthreads],
            [ --with-pthreads   Build package with POSIX threads support],
            [if test "$withval" = "yes"; then
               use_pthreads="yes"
             else
               use_pthreads="no"
             fi],
            [use_pthreads="yes"])
if test "$use_pthreads" = "yes"; then
   AC_CHECK_LIB([pthread], [pthread_create], ,[use_pthreads="no"])
   if test "$use_pthreads" = "yes"; then
      star_extra_items="--enable-threads"
   fi
fi

dnl    To configure fftw, run ./configure in the subdirectory.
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
   cp "$star_aux_dir/config.sub" fftw/config.sub \
   && cp "$star_aux_dir/config.guess" fftw/config.guess \
   && chmod +x fftw/config.sub fftw/config.guess
else
   AC_MSG_WARN([unable to find a modern config.sub/config.guess for fftw])
fi

#  Look for --disable-shared and pass it on.
for ac_arg in $ac_configure_args; do
   case $ac_arg in 
      *-disable-shared*)
         star_extra_items="$star_extra_items --disable-shared"
      ;;
   esac
done
export star_extra_items
(
   cd fftw; \
   MAKEINFO=true; export MAKEINFO; \
   cmd="./configure --prefix=$prefix \
                    --srcdir=. \
                    $star_extra_items \
                    --cache-file=../config.cache"; \
   echo $cmd; \
   $cmd; \
) || AC_MSG_ERROR([failed to configure nested fftw source tree])
           
STAR_SPECIAL_INSTALL_COMMAND([
   ( cd fftw; $(MAKE) INSTALL_ROOT=$$DESTDIR DESTDIR=$$DESTDIR install );
])

AC_CONFIG_FILES([Makefile component.xml])

AC_OUTPUT
