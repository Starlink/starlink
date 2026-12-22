## Process this file with automake to produce Makefile.in

# pgdemo.sh runs the demonstrations that need no cursor input on a
# PostScript device.  pgdemo5, pgdemo6, pgdemo13 and pgdemo14 read the
# cursor of an interactive device, so they are built to check that they
# link but are not run.
TESTS = pgdemo.sh
check_SCRIPTS = pgdemo.sh
EXTRA_DIST = pgdemo.sh

clean-local:
	-rm -rf pgdemo.dir

check_PROGRAMS = pgdemo1 pgdemo2 pgdemo3 pgdemo4 pgdemo5 pgdemo6     \
pgdemo7 pgdemo8 pgdemo9 pgdemo10 pgdemo11 pgdemo12 pgdemo13 pgdemo14 \
pgdemo15 pgdemo16 pgdemo17

PGXLIBS = $(X_LIBS) $(X_EXTRA_LIBS) $(X_PRE_LIBS) -lX11
PGPNGLIBS = -lpng -lz

pgdemo1_SOURCES = pgdemo1.f
pgdemo1_LDADD = ../libpgplot.la $(PGXLIBS) $(PGPNGLIBS)
pgdemo2_SOURCES = pgdemo2.f
pgdemo2_LDADD = ../libpgplot.la $(PGXLIBS) $(PGPNGLIBS)
pgdemo3_SOURCES = pgdemo3.f
pgdemo3_LDADD = ../libpgplot.la $(PGXLIBS) $(PGPNGLIBS)
pgdemo4_SOURCES = pgdemo4.f
pgdemo4_LDADD = ../libpgplot.la $(PGXLIBS) $(PGPNGLIBS)
pgdemo5_SOURCES = pgdemo5.f
pgdemo5_LDADD = ../libpgplot.la $(PGXLIBS) $(PGPNGLIBS)
pgdemo6_SOURCES = pgdemo6.f
pgdemo6_LDADD = ../libpgplot.la $(PGXLIBS) $(PGPNGLIBS)
pgdemo7_SOURCES = pgdemo7.f
pgdemo7_LDADD = ../libpgplot.la $(PGXLIBS) $(PGPNGLIBS)
pgdemo8_SOURCES = pgdemo8.f
pgdemo8_LDADD = ../libpgplot.la $(PGXLIBS) $(PGPNGLIBS)
pgdemo9_SOURCES = pgdemo9.f
pgdemo9_LDADD = ../libpgplot.la $(PGXLIBS) $(PGPNGLIBS)
pgdemo10_SOURCES = pgdemo10.f
pgdemo10_LDADD = ../libpgplot.la $(PGXLIBS) $(PGPNGLIBS)
pgdemo11_SOURCES = pgdemo11.f
pgdemo11_LDADD = ../libpgplot.la $(PGXLIBS) $(PGPNGLIBS)
pgdemo12_SOURCES = pgdemo12.f
pgdemo12_LDADD = ../libpgplot.la $(PGXLIBS) $(PGPNGLIBS)
pgdemo13_SOURCES = pgdemo13.f
pgdemo13_LDADD = ../libpgplot.la $(PGXLIBS) $(PGPNGLIBS)
pgdemo14_SOURCES = pgdemo14.f
pgdemo14_LDADD = ../libpgplot.la $(PGXLIBS) $(PGPNGLIBS)
pgdemo15_SOURCES = pgdemo15.f
pgdemo15_LDADD = ../libpgplot.la $(PGXLIBS) $(PGPNGLIBS)
pgdemo16_SOURCES = pgdemo16.f
pgdemo16_LDADD = ../libpgplot.la $(PGXLIBS) $(PGPNGLIBS)
pgdemo17_SOURCES = pgdemo17.f
pgdemo17_LDADD = ../libpgplot.la $(PGXLIBS) $(PGPNGLIBS)

