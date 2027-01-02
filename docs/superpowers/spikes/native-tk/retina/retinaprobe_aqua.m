/*
 * retinaprobe::cgview PATH (macOS only): a 200 x 200 point Tk window that
 * draws the test picture as a CGImage, at the backing scale of the window,
 * straight into the NSView that Tk draws the toplevel into.
 *
 * Tk Aqua only lets drawing happen inside -[NSView drawRect:], where Tk
 * turns the dirty area into Expose events and runs idle callbacks.  The
 * display procedure therefore draws only when it finds itself inside
 * drawRect (the view is the focus view and there is a current graphics
 * context); otherwise it asks for the view to be redrawn, which brings it
 * back inside drawRect through the Expose event.
 *
 * All Tk windows of a toplevel share one NSView, so the window's place in
 * the view is the sum of its offsets up to the toplevel.  The view is not
 * flipped: its origin is at the bottom left.
 */

#import <Cocoa/Cocoa.h>
#include <math.h>
#include <tk.h>

#include "retinaprobe.h"

#define SIZE 200

typedef struct {
    Tk_Window tkwin;
    int pending;
} CgView;

double
retinaprobe_backing_scale(void)
{
    return [[NSScreen mainScreen] backingScaleFactor];
}

static void
CgViewDisplay(ClientData cd)
{
    CgView *v = (CgView *)cd;
    NSView *view;
    NSGraphicsContext *context;
    CGContextRef ctx;
    CGSize device;
    CGColorSpaceRef space;
    CGDataProviderRef provider;
    CGImageRef image;
    cairo_surface_t *surface;
    Tk_Window w;
    int x = 0, y = 0, scale, n, stride;
    CGFloat height;

    v->pending = 0;
    if (!Tk_IsMapped(v->tkwin)) {
        return;
    }
    view = (NSView *)TkMacOSXGetRootControl(Tk_WindowId(v->tkwin));
    context = [NSGraphicsContext currentContext];
    if (view == nil) {
        return;
    }
    if (context == nil || [NSView focusView] != view) {
        [view setNeedsDisplay:YES];
        return;
    }
    ctx = [context CGContext];

    for (w = v->tkwin; !Tk_IsTopLevel(w); w = Tk_Parent(w)) {
        x += Tk_X(w);
        y += Tk_Y(w);
    }
    height = [view bounds].size.height;

    device = CGContextConvertSizeToDeviceSpace(ctx, CGSizeMake(1, 1));
    scale = (int)lround(fabs(device.width));
    if (scale < 1) {
        scale = 1;
    }
    surface = retinaprobe_picture(scale);
    n = SIZE * scale;
    stride = cairo_image_surface_get_stride(surface);

    space = CGColorSpaceCreateDeviceRGB();
    provider = CGDataProviderCreateWithData(
        NULL, cairo_image_surface_get_data(surface), (size_t)stride * n, NULL);
    image = CGImageCreate(n, n, 8, 32, stride, space,
                          kCGImageAlphaPremultipliedFirst |
                              kCGBitmapByteOrder32Little,
                          provider, NULL, false, kCGRenderingIntentDefault);

    CGContextSaveGState(ctx);
    CGContextSetInterpolationQuality(ctx, kCGInterpolationNone);
    CGContextDrawImage(ctx, CGRectMake(x, height - y - SIZE, SIZE, SIZE),
                       image);
    CGContextRestoreGState(ctx);

    CGImageRelease(image);
    CGDataProviderRelease(provider);
    CGColorSpaceRelease(space);
    cairo_surface_destroy(surface);
}

static void
CgViewEvent(ClientData cd, XEvent *event)
{
    CgView *v = (CgView *)cd;

    if (event->type == Expose || event->type == MapNotify) {
        if (!v->pending) {
            v->pending = 1;
            Tcl_DoWhenIdle(CgViewDisplay, v);
        }
    } else if (event->type == DestroyNotify) {
        if (v->pending) {
            Tcl_CancelIdleCall(CgViewDisplay, v);
        }
        ckfree(v);
    }
}

static int
CgViewCmd(ClientData cd, Tcl_Interp *interp, int objc, Tcl_Obj *const objv[])
{
    CgView *v;
    Tk_Window tkwin;

    (void)cd;
    if (objc != 2) {
        Tcl_WrongNumArgs(interp, 1, objv, "path");
        return TCL_ERROR;
    }
    tkwin = Tk_CreateWindowFromPath(interp, Tk_MainWindow(interp),
                                    Tcl_GetString(objv[1]), NULL);
    if (tkwin == NULL) {
        return TCL_ERROR;
    }
    Tk_SetClass(tkwin, "Cgview");
    Tk_GeometryRequest(tkwin, SIZE, SIZE);
    v = (CgView *)ckalloc(sizeof(CgView));
    v->tkwin = tkwin;
    v->pending = 0;
    Tk_CreateEventHandler(tkwin, ExposureMask | StructureNotifyMask,
                          CgViewEvent, v);
    Tcl_SetObjResult(interp, objv[1]);
    return TCL_OK;
}

int
retinaprobe_aqua_init(Tcl_Interp *interp)
{
    Tcl_CreateObjCommand(interp, "retinaprobe::cgview", CgViewCmd, NULL, NULL);
    return TCL_OK;
}
