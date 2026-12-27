## Process this file with automake to produce Makefile.

if HAVE_TK

  lib_LTLIBRARIES = libtkpgplot.la
  libtkpgplot_la_SOURCES = $(C_ROUTINES)
  libtkpgplot_la_LIBADD = @TCL_LIBS@ @TK_LIBS@ \
                          $(X_PRE_LIBS) $(X_LIBS) $(X_EXTRA_LIBS) \
                          `starX_link`

  include_HEADERS = $(PUBLIC_INCLUDES)

  C_ROUTINES = tkpgplot.c

  PUBLIC_INCLUDES = tkpgplot.h rvpgplot.h

  AM_CFLAGS = -DPG_PPU -I../

endif
