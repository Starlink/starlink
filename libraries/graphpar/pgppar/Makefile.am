## Process this file with automake to produce Makefile.in

dist_bin_SCRIPTS = pgp_link_adam

lib_LTLIBRARIES = libpgppar_adam.la

libpgppar_adam_la_SOURCES = $(F_ROUTINES) $(BLOCKDATA_ROUTINES) \
        $(PRIVATE_INCLUDES)
# The PGPLOT routines are left to the program, which links either native
# PGPLOT (pgplot_link_adam) or the GKS-based PGP (pgp_link_adam).
libpgppar_adam_la_LIBADD = `par_link_adam` `subpar_link_adam` \
	`err_link_adam` `ems_link_adam` `chr_link_adam`

F_ROUTINES = pgp1_activ.f pgp1_chkun.f pgp1_getud.f pgp_assoc.f \
pgp_deact.f  pgp1_fndud.f pgp_annul.f  pgp_cancl.f

PRIVATE_INCLUDES = pgpenv_par pgpgo_cmn pgppa_cmn

BLOCKDATA_ROUTINES = pgp1_blk.f

# Testing

# pgp_test is ADAM monolith

TESTS = pgppar_test pgp_test.sh

check_PROGRAMS = pgppar_test
check_MONOLITHS = pgp_test
check_SCRIPTS = pgp_test.sh

# Not sure why pthread is needed on linux. Need to investigate
# no variable pgp_test_TASKS -- pgp_test is an ATASK
pgp_test_SOURCES = pgp_test.f
pgp_test_LDADD = $(LDADD) `$(srcdir)/pgp_link_adam` `par_link_adam` -lpthread

pgppar_test_SOURCES = pgppar_test.f
pgppar_test_LDADD = libpgppar_adam.la `$(srcdir)/pgp_link_adam` `par_link_adam`

CLEANFILES = pgp_test pgp_test.ifc

clean-local:
	-rm -rf pgp_test.dir

EXTRA_DIST = pgp_test.sh


