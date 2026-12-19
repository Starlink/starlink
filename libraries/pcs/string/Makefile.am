## Process this file with automake to produce Makefile.in

dist_bin_SCRIPTS = string_link_adam

lib_LTLIBRARIES = libstring_adam.la

libstring_adam_la_SOURCES = \
	$(F_ROUTINES)
libstring_adam_la_LIBADD = `chr_link_adam` `ems_link_adam`

F_ROUTINES = str_buildarr.f \
             str_arrchar.f \
             str_ianyl.f \
             str_ianyr.f \
             str_inanyl.f \
             str_inanyr.f \
             str_pack.f \
             str_split.f \
             str_stripquot.f
