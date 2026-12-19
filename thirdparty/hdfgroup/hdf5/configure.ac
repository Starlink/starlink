dnl    Process this file with autoconf to produce a configure script

dnl    Initialisation: package name and version number
AC_INIT([hdf5],[1.8.13],[starlink@jiscmail.ac.uk])
AC_CONFIG_AUX_DIR([.])

dnl    Require autoconf-2.50 at least
AC_PREREQ([2.69])
dnl    Require Starlink automake
AM_INIT_AUTOMAKE(1.8.2-starlink)

dnl    Sanity-check: name a file in the source directory -- if this
dnl    isn't found then configure will complain
AC_CONFIG_SRCDIR([configure.ac])

dnl    Include defaults for Starlink configurations
STAR_DEFAULTS

dnl    To configure HDF5 proper we just run ./configure in the
dnl    hdf5 sub-directory. Do not invoke AC_CONFIG_SUBDIRS,
dnl    since that prompts autoreconf to try to reconfigure that directory, and
dnl    automake to assume it's allowed to play there, too.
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
    cp "$star_aux_dir/config.sub" hdf5/bin/config.sub \
    && cp "$star_aux_dir/config.guess" hdf5/bin/config.guess \
    && chmod +x hdf5/bin/config.sub hdf5/bin/config.guess
else
    AC_MSG_WARN([unable to find a modern config.sub/config.guess for hdf5])
fi

(
    cd hdf5
    H5_CFLAGS="-fPIC -Wno-error=implicit-function-declaration -Wno-incompatible-function-pointer-types" \
        ./configure --prefix=$prefix --enable-threadsafe --disable-hl
) || AC_MSG_ERROR([failed to configure nested hdf5 source tree])

dnl    Find required versions of the programs we need for configuration
LT_INIT
AC_PROG_MAKE_SET

dnl    Install using a staging area to get all files listed in
dnl    in the manifest. Also install "starperl" script.
STAR_SPECIAL_INSTALL_COMMAND([
   ( cd hdf5; $(MAKE) DESTDIR=$$DESTDIR install );
])

dnl    If you wish to configure extra files, you can add them to this
dnl    declaration.
AC_CONFIG_FILES([Makefile component.xml])

dnl    This is the bit that does the actual work
AC_OUTPUT
