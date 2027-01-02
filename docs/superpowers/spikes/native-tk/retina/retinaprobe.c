/*
 * retinaprobe: show one Cairo test picture in Tk in three ways, so that a
 * screenshot can tell which ways keep every device pixel on a Retina display.
 *
 * Tcl commands (package Retinaprobe):
 *
 *   retinaprobe::photo PHOTO
 *       Draws the picture at 1x (200 x 200 pixels) into the Tk photo PHOTO
 *       with Tk_PhotoPutBlock.  (Area a.)
 *
 *   CANVAS create ximage X Y
 *       A canvas item, 200 x 200 with its top left corner at X Y, whose
 *       display procedure draws the picture at 1x with Tk's XPutImage into
 *       the canvas's drawable, as RTD does.  (Area b.)
 *
 *   retinaprobe::cgview PATH
 *       (macOS only) A 200 x 200 point window that draws the picture at the
 *       backing scale of its view as a CGImage.  See retinaprobe_aqua.m.
 *       (Area c.)
 *
 *   retinaprobe::scale
 *       The backing scale of the main screen on macOS; 1 elsewhere.
 *
 * The picture, in device pixels for a picture of N x N device pixels:
 *   - white background;
 *   - top left quarter: a checkerboard of 1 device pixel squares;
 *   - top right quarter: 1 device pixel lines at 0, 45 and 90 degrees;
 *   - bottom half: text at 8, 12 and 24 points.
 */

#include <stdlib.h>
#include <string.h>

#include <cairo.h>
#include <tcl.h>
#include <tk.h>
#include <X11/Xutil.h>

#include "retinaprobe.h"

/* Tcl 8.6 has no Tcl_Size; Tcl 9 uses it for counts of objects. */
#ifndef TCL_SIZE_MAX
typedef int Tcl_Size;
#endif

#define SIZE 200

/* Draw the test picture into an ARGB32 surface of (SIZE*scale)^2 pixels. */
cairo_surface_t *
retinaprobe_picture(int scale)
{
    int n = SIZE * scale;
    cairo_surface_t *surface =
        cairo_image_surface_create(CAIRO_FORMAT_ARGB32, n, n);
    cairo_t *cr = cairo_create(surface);
    unsigned char *data;
    int stride, x, y;
    static const int points[] = {8, 12, 24};
    int i;

    cairo_set_source_rgb(cr, 1, 1, 1);
    cairo_paint(cr);

    /* 1 device pixel lines in the top right quarter. */
    cairo_set_source_rgb(cr, 0, 0, 0);
    cairo_set_line_width(cr, 1);
    cairo_set_antialias(cr, CAIRO_ANTIALIAS_NONE);
    cairo_move_to(cr, n / 2 + 4, 10.5);
    cairo_line_to(cr, n - 4, 10.5);
    cairo_move_to(cr, n / 2 + 10.5, 20);
    cairo_line_to(cr, n / 2 + 10.5, n / 2 - 4);
    cairo_move_to(cr, n / 2 + 20.5, 20.5);
    cairo_line_to(cr, n - 4.5, n / 2 - 4.5);
    cairo_stroke(cr);

    /* Text in the bottom half, sized in points. */
    cairo_set_antialias(cr, CAIRO_ANTIALIAS_DEFAULT);
    cairo_select_font_face(cr, "sans-serif", CAIRO_FONT_SLANT_NORMAL,
                           CAIRO_FONT_WEIGHT_NORMAL);
    y = n / 2;
    for (i = 0; i < 3; i++) {
        y += (points[i] + 4) * scale;
        cairo_set_font_size(cr, points[i] * scale);
        cairo_move_to(cr, 4 * scale, y);
        cairo_show_text(cr, "Retina 0123 Wg");
    }
    cairo_destroy(cr);

    /* The checkerboard is written pixel by pixel so that it is exact. */
    cairo_surface_flush(surface);
    data = cairo_image_surface_get_data(surface);
    stride = cairo_image_surface_get_stride(surface);
    for (y = 0; y < n / 2; y++) {
        unsigned int *row = (unsigned int *)(data + y * stride);
        for (x = 0; x < n / 2; x++) {
            row[x] = ((x + y) & 1) ? 0xff000000u : 0xffffffffu;
        }
    }
    cairo_surface_mark_dirty(surface);
    return surface;
}

/* ---- Area a: a photo filled with Tk_PhotoPutBlock. ---- */

static int
PhotoCmd(ClientData cd, Tcl_Interp *interp, int objc, Tcl_Obj *const objv[])
{
    Tk_PhotoHandle photo;
    Tk_PhotoImageBlock block;
    cairo_surface_t *surface;
    int result;

    (void)cd;
    if (objc != 2) {
        Tcl_WrongNumArgs(interp, 1, objv, "photo");
        return TCL_ERROR;
    }
    photo = Tk_FindPhoto(interp, Tcl_GetString(objv[1]));
    if (photo == NULL) {
        Tcl_SetObjResult(interp, Tcl_ObjPrintf("no photo \"%s\"",
                                               Tcl_GetString(objv[1])));
        return TCL_ERROR;
    }
    surface = retinaprobe_picture(1);

    /* Cairo ARGB32 is B, G, R, A in memory on little-endian machines. */
    block.pixelPtr = cairo_image_surface_get_data(surface);
    block.width = SIZE;
    block.height = SIZE;
    block.pitch = cairo_image_surface_get_stride(surface);
    block.pixelSize = 4;
    block.offset[0] = 2;
    block.offset[1] = 1;
    block.offset[2] = 0;
    block.offset[3] = 3;
    result = Tk_PhotoPutBlock(interp, photo, &block, 0, 0, SIZE, SIZE,
                              TK_PHOTO_COMPOSITE_SET);
    cairo_surface_destroy(surface);
    return result;
}

/* ---- Area b: a canvas item drawn with XPutImage. ---- */

typedef struct {
    Tk_Item header;
    double x, y;
    cairo_surface_t *surface;
    GC gc;
} XImageItem;

static void
XImageBbox(XImageItem *item)
{
    item->header.x1 = (int)item->x;
    item->header.y1 = (int)item->y;
    item->header.x2 = (int)item->x + SIZE;
    item->header.y2 = (int)item->y + SIZE;
}

static int
XImageCoords(Tcl_Interp *interp, Tk_Canvas canvas, Tk_Item *itemPtr,
             Tcl_Size objc, Tcl_Obj *const objv[])
{
    XImageItem *item = (XImageItem *)itemPtr;

    (void)canvas;
    if (objc == 0) {
        Tcl_Obj *list = Tcl_NewListObj(0, NULL);
        Tcl_ListObjAppendElement(interp, list, Tcl_NewDoubleObj(item->x));
        Tcl_ListObjAppendElement(interp, list, Tcl_NewDoubleObj(item->y));
        Tcl_SetObjResult(interp, list);
        return TCL_OK;
    }
    if (objc != 2 ||
        Tcl_GetDoubleFromObj(interp, objv[0], &item->x) != TCL_OK ||
        Tcl_GetDoubleFromObj(interp, objv[1], &item->y) != TCL_OK) {
        Tcl_SetObjResult(interp, Tcl_NewStringObj("expected x y", -1));
        return TCL_ERROR;
    }
    XImageBbox(item);
    return TCL_OK;
}

static int
XImageCreate(Tcl_Interp *interp, Tk_Canvas canvas, Tk_Item *itemPtr,
             Tcl_Size objc, Tcl_Obj *const objv[])
{
    XImageItem *item = (XImageItem *)itemPtr;

    item->surface = NULL;
    item->gc = NULL;
    if (XImageCoords(interp, canvas, itemPtr, objc, objv) != TCL_OK) {
        return TCL_ERROR;
    }
    item->surface = retinaprobe_picture(1);
    return TCL_OK;
}

static int
XImageConfigure(Tcl_Interp *interp, Tk_Canvas canvas, Tk_Item *itemPtr,
                Tcl_Size objc, Tcl_Obj *const objv[], int flags)
{
    (void)canvas; (void)itemPtr; (void)objv; (void)flags;
    if (objc != 0) {
        Tcl_SetObjResult(interp, Tcl_NewStringObj("no options", -1));
        return TCL_ERROR;
    }
    return TCL_OK;
}

static void
XImageDelete(Tk_Canvas canvas, Tk_Item *itemPtr, Display *display)
{
    XImageItem *item = (XImageItem *)itemPtr;

    (void)canvas;
    if (item->gc != NULL) {
        Tk_FreeGC(display, item->gc);
    }
    if (item->surface != NULL) {
        cairo_surface_destroy(item->surface);
    }
}

static void
XImageDisplay(Tk_Canvas canvas, Tk_Item *itemPtr, Display *display,
              Drawable drawable, int x, int y, int width, int height)
{
    XImageItem *item = (XImageItem *)itemPtr;
    Tk_Window tkwin = Tk_CanvasTkwin(canvas);
    XImage *image;
    short dx, dy;

    (void)x; (void)y; (void)width; (void)height;
    if (item->gc == NULL) {
        XGCValues values;
        item->gc = Tk_GetGC(tkwin, 0, &values);
    }
    image = XCreateImage(display, Tk_Visual(tkwin), 24, ZPixmap, 0,
                         (char *)cairo_image_surface_get_data(item->surface),
                         SIZE, SIZE, 32,
                         cairo_image_surface_get_stride(item->surface));
    if (image == NULL) {
        return;
    }
    image->byte_order = LSBFirst;
    Tk_CanvasDrawableCoords(canvas, item->x, item->y, &dx, &dy);
    XPutImage(display, drawable, item->gc, image, 0, 0, dx, dy, SIZE, SIZE);

    /* The pixels belong to the Cairo surface. */
    image->data = NULL;
    XDestroyImage(image);
}

static double
XImagePoint(Tk_Canvas canvas, Tk_Item *itemPtr, double *point)
{
    XImageItem *item = (XImageItem *)itemPtr;
    double dx = 0, dy = 0;

    (void)canvas;
    if (point[0] < item->x) {
        dx = item->x - point[0];
    } else if (point[0] > item->x + SIZE) {
        dx = point[0] - item->x - SIZE;
    }
    if (point[1] < item->y) {
        dy = item->y - point[1];
    } else if (point[1] > item->y + SIZE) {
        dy = point[1] - item->y - SIZE;
    }
    return dx > dy ? dx : dy;
}

static int
XImageArea(Tk_Canvas canvas, Tk_Item *itemPtr, double *rect)
{
    XImageItem *item = (XImageItem *)itemPtr;

    (void)canvas;
    if (rect[2] <= item->x || rect[0] >= item->x + SIZE ||
        rect[3] <= item->y || rect[1] >= item->y + SIZE) {
        return -1;
    }
    if (rect[0] <= item->x && rect[2] >= item->x + SIZE &&
        rect[1] <= item->y && rect[3] >= item->y + SIZE) {
        return 1;
    }
    return 0;
}

static void
XImageScale(Tk_Canvas canvas, Tk_Item *itemPtr, double ox, double oy,
            double sx, double sy)
{
    XImageItem *item = (XImageItem *)itemPtr;

    (void)canvas;
    item->x = ox + sx * (item->x - ox);
    item->y = oy + sy * (item->y - oy);
    XImageBbox(item);
}

static void
XImageTranslate(Tk_Canvas canvas, Tk_Item *itemPtr, double dx, double dy)
{
    XImageItem *item = (XImageItem *)itemPtr;

    (void)canvas;
    item->x += dx;
    item->y += dy;
    XImageBbox(item);
}

static Tk_ItemType ximageType = {
    "ximage",               /* name */
    sizeof(XImageItem),     /* itemSize */
    XImageCreate,           /* createProc */
    NULL,                   /* configSpecs */
    XImageConfigure,        /* configureProc */
    XImageCoords,           /* coordProc */
    XImageDelete,           /* deleteProc */
    XImageDisplay,          /* displayProc */
    TK_CONFIG_OBJS,         /* flags */
    XImagePoint,            /* pointProc */
    XImageArea,             /* areaProc */
    NULL,                   /* postscriptProc */
    XImageScale,            /* scaleProc */
    XImageTranslate,        /* translateProc */
    NULL,                   /* indexProc */
    NULL,                   /* icursorProc */
    NULL,                   /* selectionProc */
    NULL,                   /* insertProc */
    NULL,                   /* dTextProc */
    NULL,                   /* nextPtr */
    NULL, 0, NULL, NULL
};

static int
ScaleCmd(ClientData cd, Tcl_Interp *interp, int objc, Tcl_Obj *const objv[])
{
    (void)cd; (void)objc; (void)objv;
    Tcl_SetObjResult(interp, Tcl_NewDoubleObj(retinaprobe_backing_scale()));
    return TCL_OK;
}

#ifndef MAC_OSX_TK
double
retinaprobe_backing_scale(void)
{
    return 1.0;
}
#endif

int
Retinaprobe_Init(Tcl_Interp *interp)
{
    if (Tcl_InitStubs(interp, "8.6-", 0) == NULL ||
        Tk_InitStubs(interp, "8.6-", 0) == NULL) {
        return TCL_ERROR;
    }
    Tk_CreateItemType(&ximageType);
    Tcl_CreateObjCommand(interp, "retinaprobe::photo", PhotoCmd, NULL, NULL);
    Tcl_CreateObjCommand(interp, "retinaprobe::scale", ScaleCmd, NULL, NULL);
#ifdef MAC_OSX_TK
    if (retinaprobe_aqua_init(interp) != TCL_OK) {
        return TCL_ERROR;
    }
#endif
    return Tcl_PkgProvide(interp, "Retinaprobe", "0.1");
}
