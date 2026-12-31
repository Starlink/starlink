## Process this file with automake to produce Makefile.in

noinst_LTLIBRARIES = libgetaline.la
bin_SCRIPTS = getaline_link

libgetaline_la_SOURCES = $(C_ROUTINES)
libgetaline_la_LIBADD = @LIBS@
manl_MANS = get_aline.l

C_ROUTINES = get_aline.c


# Testing
TESTS = getalinetest.sh

check_PROGRAMS = csample fsample
check_SCRIPTS = getalinetest.sh
noinst_HEADERS = get_aline.h
EXTRA_DIST = getalinetest.sh

fsample_SOURCES = fsample.f
csample_SOURCES = csample.c

# Readline libraries are automatically added by configure
fsample_LDADD = libgetaline.la
csample_LDADD = libgetaline.la


