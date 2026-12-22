## Process this file with automake to produce Makefile.in

# Build the pgbind and cpgdemo programs

noinst_PROGRAMS = pgbind
pgbind_SOURCES = $(PGBIND_ROUTINES)
PGBIND_ROUTINES = pgbind.c

# Use the pgbind program to generate the source files cpgplot.c and cpgplot.h

C_WRAPPERS = cpgplot.c
PUBLIC_INCLUDES = cpgplot.h

cpgplot.c cpgplot.h: pgbind
	grep -h '^C%' ../src/pg*.f > ./pgbind_prototypes
	./pgbind bsd -h -w pgbind_prototypes

# Build the actual library

lib_LTLIBRARIES = libcpgplot.la
libcpgplot_la_SOURCES = $(C_WRAPPERS)
libcpgplot_la_LIBADD = ../libpgplot.la
include_HEADERS = $(PUBLIC_INCLUDES)

# Build the test

PGXLIBS = $(X_LIBS) $(X_EXTRA_LIBS) $(X_PRE_LIBS) -lX11
PGPNGLIBS = -lpng -lz


# cpgdemo asks for a graphics device, which cpgdemo.sh supplies.
TESTS = cpgdemo.sh
check_PROGRAMS = cpgdemo
check_SCRIPTS = cpgdemo.sh
EXTRA_DIST = cpgdemo.sh
cpgdemo_SOURCES = $(DEMO_ROUTINES)
DEMO_ROUTINES = cpgdemo.c
cpgdemo_LDADD = libcpgplot.la ../libpgplot.la $(PGXLIBS) $(PGPNGLIBS) @FCLIBS@ 

CLEANFILES = $(C_WRAPPERS) $(PUBLIC_INCLUDES) pgbind_prototypes

clean-local:
	-rm -rf cpgdemo.dir

