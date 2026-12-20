## Process this file with automake to produce Makefile.in

lib_LTLIBRARIES = libaif.la libaif_adam.la

libaif_la_SOURCES = $(F_ROUTINES)
libaif_la_LIBADD = `hds_link` `fio_link` `err_link` `chr_link`
libaif_adam_la_SOURCES = $(ADAM_F_ROUTINES)
libaif_adam_la_LIBADD = libaif.la `fio_link_adam` `par_link_adam` \
	`subpar_link_adam` `err_link_adam`

F_ROUTINES = aif_antmp.f aif_getvm.f aif_temp.f aif_opfio.f

ADAM_F_ROUTINES = aif_asfio.f aif_flnam.f aif_ptfnm.f
