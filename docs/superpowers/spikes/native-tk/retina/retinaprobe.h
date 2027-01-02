/* Functions shared by retinaprobe.c and retinaprobe_aqua.m. */

#ifndef RETINAPROBE_H
#define RETINAPROBE_H

#include <cairo.h>
#include <tcl.h>

/* The test picture at SCALE device pixels per point, 200 x 200 points. */
cairo_surface_t *retinaprobe_picture(int scale);

/* The backing scale of the main screen; 1 where there is none. */
double retinaprobe_backing_scale(void);

#ifdef MAC_OSX_TK
/* Creates retinaprobe::cgview. */
int retinaprobe_aqua_init(Tcl_Interp *interp);
#endif

#endif
