## Process this file with automake to produce Makefile.in

# This build order is important, it is one of several which builds all
# of the PCS component dependencies before they're required.  dtask comes
# early because it generates the DTASK_ERR message files that other
# directories include.  The shared libraries libsubpar_adam and
# libdtask_adam are linked in this directory, after the convenience
# libraries they are made from, and hdspar links against libsubpar_adam,
# so it comes after this directory.
SUBDIRS = messys adam atimer lex subpar dtask task sock msp ams misc string \
	parsecon . hdspar pcs-docs
## Missing from above list: adamnet -- redundant, and may not work

lib_LTLIBRARIES = libsubpar_adam.la libdtask_adam.la

bin_PROGRAMS = compifl
compifl_SOURCES = compifl.f
# compifl has a surprisingly large list of dependencies, but this is,
# I think, mostly a result of poor orthogonality between the PCS
# libraries.  The list here is effectively "`ems_link_adam`
# `string_link_adam` `chr_link_adam` `subpar_link_adam`", but with
# the PCS libraries replaced by the corresponding PCS libtool
# libraries, to ensure that this is built using local, rather than
# installed, libraries.
compifl_LDADD = \
	libsubpar_adam.la \
	lex/liblex_adam.la \
	ams/libams_adam.la \
	string/libstring_adam.la \
	atimer/libatimer.la \
	msp/libmsp.la \
	misc/libmisc_adam.la \
	sock/libsock.la \
	`hds_link` `ems_link` `hlp_link` `psx_link` @CURSES_LIB@

# We are building libsubpar_adam.la from convenience libraries.  However,
# the libraries contain Fortran source, and so must be assembled into
# a library using the F77 or FC languages, rather than the C linker
# (this matters on OSX, since the OSX linker has a big downer on
# common blocks, and needs the Fortran voodoo to make it happy).  In
# order to make this happen, we list a dummy Fortran file as a
# source.  This is enough to tell automake to use Fortran in the link.
libsubpar_adam_la_SOURCES = dummy_routine.f
libsubpar_adam_la_LIBADD = \
	ams/libams_adam.la \
	atimer/libatimer.la \
	msp/libmsp.la \
	sock/libsock.la \
	string/libstring_adam.la \
	lex/liblex_adam.la \
	misc/libmisc_adam.la \
	`chr_link` \
	`ems_link` \
	`hds_link_adam` \
	`hlp_link_adam` \
	`psx_link_adam` \
	@CURSES_LIB@ \
	subpar/libsubpar_convenience.la \
	parsecon/libparsecon_convenience.la

# libdtask_adam holds both the DTASK and TASK routines, which call each
# other, so they are built as convenience libraries and linked together
# here.  The application-specific routine DTASK_APPLIC is left undefined:
# alink and ilink compile it into each task.  As for libsubpar_adam, a
# Fortran source (which need not exist) makes automake link with Fortran.
nodist_EXTRA_libdtask_adam_la_SOURCES = dtask_dummy.f
libdtask_adam_la_SOURCES =
libdtask_adam_la_LIBADD = \
	dtask/libdtask_convenience.la \
	task/libtask_convenience.la \
	libsubpar_adam.la \
	ams/libams_adam.la \
	atimer/libatimer.la \
	string/libstring_adam.la \
	`err_link_adam` `ems_link_adam` `chr_link_adam` `psx_link_adam` \
	`cnf_link` `starmem_link`

dist_starnews_DATA = pcs.news
dist_pkgdata_DATA = LICENCE
