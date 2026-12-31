## Process this file with automake to produce Makefile.in

# Use common set of include files.
AM_FCFLAGS = -I../include

lib_LTLIBRARIES = libfigtio.la

libfigtio_la_LIBADD = `err_link`

libfigtio_la_SOURCES = \
	$(F_ROUTINES)

F_ROUTINES = tio_noxst.f

