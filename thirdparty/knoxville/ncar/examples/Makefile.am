## Process this file with automake to produce Makefile.in

# The examples other than tlocal ask for a workstation, so they are run
# on a PostScript workstation by ncar_examples.sh.
TESTS = tlocal ncar_examples.sh
check_SCRIPTS = ncar_examples.sh

check_PROGRAMS = exampl tcnqck tconan tconre tdashp tgrida tisohr     \
tpwrtx tpwrzs tthree tcnsmt tconaq tdashc tdashs thafto tisosr \
tpwry tpwrzt tvelvc tautog tcnsup tconas tdashl tezmap thstgr tlocal  \
tpwrzi tsrfac


exampl_SOURCES = exampl.f
exampl_LDADD = ../libncar.la ../libncar_user.la ../libncar_dashsupr.la ../libncar_conpms.la `gks_link` `sgs_link`

tautog_SOURCES = tautog.f ncarex.F
tautog_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TAUTOG
tautog_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tcnqck_SOURCES = tcnqck.f ncarex.F
tcnqck_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TCNQCK
tcnqck_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tcnsmt_SOURCES = tcnsmt.f ncarex.F
tcnsmt_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TCNSMT
tcnsmt_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tcnsup_SOURCES = tcnsup.f ncarex.F
tcnsup_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TCNSUP
tcnsup_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tconan_SOURCES = tconan.f ncarex.F
tconan_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TCONAN
tconan_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tconaq_SOURCES = tconaq.f ncarex.F
tconaq_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TCONAQ
tconaq_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tconas_SOURCES = tconas.f ncarex.F
tconas_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TCONAS
tconas_LDADD = ../libncar.la ../libncar_conras.la ../libncar_user.la `gks_link`

tconre_SOURCES = tconre.f ncarex.F
tconre_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TCONRE
tconre_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tdashc_SOURCES = tdashc.f ncarex.F
tdashc_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TDASHC
tdashc_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tdashl_SOURCES = tdashl.f ncarex.F
tdashl_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TDASHL
tdashl_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tdashp_SOURCES = tdashp.f ncarex.F
tdashp_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TDASHP
tdashp_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tdashs_SOURCES = tdashs.f ncarex.F
tdashs_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TDASHS
tdashs_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tezmap_SOURCES = tezmap.f ncarex.F
tezmap_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TEZMAP
tezmap_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tgrida_SOURCES = tgrida.f ncarex.F
tgrida_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TGRIDA
tgrida_LDADD = ../libncar.la ../libncar_user.la `gks_link`

thafto_SOURCES = thafto.f ncarex.F
thafto_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=THAFTO
thafto_LDADD = ../libncar.la ../libncar_user.la `gks_link`

thstgr_SOURCES = thstgr.f ncarex.F
thstgr_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=THSTGR
thstgr_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tisohr_SOURCES = tisohr.f ncarex.F
tisohr_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TISOHR
tisohr_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tisosr_SOURCES = tisosr.f ncarex.F
tisosr_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TISOSR
tisosr_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tlocal_SOURCES = tlocal.f
tlocal_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tpwrtx_SOURCES = tpwrtx.f ncarex.F
tpwrtx_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TPWRTX
tpwrtx_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tpwry_SOURCES = tpwry.f ncarex.F
tpwry_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TPWRY
tpwry_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tpwrzi_SOURCES = tpwrzi.f ncarex.F
tpwrzi_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TPWRZI
tpwrzi_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tpwrzs_SOURCES = tpwrzs.f ncarex.F
tpwrzs_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TPWRZS
tpwrzs_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tpwrzt_SOURCES = tpwrzt.f ncarex.F
tpwrzt_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TPWRZT
tpwrzt_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tsrfac_SOURCES = tsrfac.f ncarex.F
tsrfac_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TSRFAC
tsrfac_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tthree_SOURCES = tthree.f ncarex.F
tthree_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TTHREE
tthree_LDADD = ../libncar.la ../libncar_user.la `gks_link`

tvelvc_SOURCES = tvelvc.f ncarex.F
tvelvc_CPPFLAGS = $(AM_CPPFLAGS) -DNCAREX_TEST=TVELVC
tvelvc_LDADD = ../libncar.la ../libncar_user.la `gks_link`

EXTRA_DIST = ncar_examples.sh

clean-local:
	-rm -rf ncar_examples.dir
