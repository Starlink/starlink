## Process this file with automake to produce Makefile.in

@SET_MAKE@

RECURSIVE_TARGETS = all check

$(RECURSIVE_TARGETS):
	( cd giza; $(MAKE) $@; )

## Library linking scripts, and the commands that make and remove windows.
bin_SCRIPTS = pgplot_link pgplot_link_adam xmake xdestroy

##  Automake really requires local versions for these targets.
distclean-local:
	( cd giza; $(MAKE) distclean )

clean-local:
	( cd giza; $(MAKE) clean )

EXTRA_DIST = giza UPSTREAM.md

##  Before distributing subdirectories we need to clean up and remove any
##  softlinks.
dist-hook:
	rm -rf `find $(distdir) -type l`
	(cd $(distdir)/giza; make distclean)
