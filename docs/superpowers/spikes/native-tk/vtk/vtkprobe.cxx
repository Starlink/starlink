// vtkprobe: a VTK 9 scene made and driven from C++, shown in Tk through
// VTK's vtkTkRenderWidget.
//
// Tcl commands (package Vtkprobe):
//
//   vtkprobe::create           build the scene; returns "Addr=0x..." of the
//                              render window, for vtkTkRenderWidget -rw
//   vtkprobe::event TYPE X Y   pass a Tk mouse event to the interactor; TYPE
//                              is press1, motion, release1, wheelup or
//                              wheeldown; X Y are in Tk window coordinates
//   vtkprobe::camera           the camera position, three numbers
//   vtkprobe::export PATH      render offscreen and write a PNG
//   vtkprobe::backend          the render window's class name
//
// Every VTK object is made through VTK's object factory (the New() of the
// generic class), so nothing here names the rendering backend.

#include <cmath>
#include <cstdio>
#include <cstring>

#include <tcl.h>

#include <vtkActor.h>
#include <vtkAxesActor.h>
#include <vtkCamera.h>
#include <vtkColorTransferFunction.h>
#include <vtkFloatArray.h>
#include <vtkGenericRenderWindowInteractor.h>
#include <vtkImageData.h>
#include <vtkImagePlaneWidget.h>
#include <vtkInteractorStyleTrackballCamera.h>
#include <vtkMarchingCubes.h>
#include <vtkNew.h>
#include <vtkOrientationMarkerWidget.h>
#include <vtkPNGWriter.h>
#include <vtkPiecewiseFunction.h>
#include <vtkPointData.h>
#include <vtkPolyDataMapper.h>
#include <vtkProperty.h>
#include <vtkRenderWindow.h>
#include <vtkRenderer.h>
#include <vtkSmartPointer.h>
#include <vtkSmartVolumeMapper.h>
#include <vtkVolume.h>
#include <vtkVolumeProperty.h>
#include <vtkWindowToImageFilter.h>

namespace {

constexpr int N = 64;

struct Scene {
    vtkSmartPointer<vtkRenderWindow> window;
    vtkSmartPointer<vtkRenderer> renderer;
    vtkSmartPointer<vtkImageData> volume;
    vtkSmartPointer<vtkGenericRenderWindowInteractor> interactor;
    vtkSmartPointer<vtkImagePlaneWidget> plane;
    vtkSmartPointer<vtkOrientationMarkerWidget> marker;
};

Scene *scene = nullptr;

// A 64^3 cube holding two Gaussian blobs.
vtkSmartPointer<vtkImageData> make_volume() {
    auto image = vtkSmartPointer<vtkImageData>::New();
    image->SetDimensions(N, N, N);
    image->SetSpacing(1, 1, 1);
    vtkNew<vtkFloatArray> values;
    values->SetName("values");
    values->SetNumberOfValues(static_cast<vtkIdType>(N) * N * N);
    vtkIdType i = 0;
    for (int z = 0; z < N; z++) {
        for (int y = 0; y < N; y++) {
            for (int x = 0; x < N; x++) {
                double a = std::pow(x - 22.0, 2) + std::pow(y - 30.0, 2) + std::pow(z - 32.0, 2);
                double b = std::pow(x - 44.0, 2) + std::pow(y - 36.0, 2) + std::pow(z - 28.0, 2);
                values->SetValue(i++, static_cast<float>(100.0 * std::exp(-a / 60.0) +
                                                         70.0 * std::exp(-b / 30.0)));
            }
        }
    }
    image->GetPointData()->SetScalars(values);
    return image;
}

// Enabling the interactor and the widgets renders, which makes the render
// window's own window; vtkTkRenderWidget refuses a render window that has
// one.  So they are enabled from an idle callback, after the widget has
// given the render window its Tk window.
void enable_interaction(ClientData) {
    // The interactor receives Tk's events through vtkprobe::event.
    scene->interactor = vtkSmartPointer<vtkGenericRenderWindowInteractor>::New();
    scene->interactor->SetRenderWindow(scene->window);
    vtkNew<vtkInteractorStyleTrackballCamera> style;
    scene->interactor->SetInteractorStyle(style);
    scene->interactor->Initialize();

    // A slice through the cube.
    scene->plane = vtkSmartPointer<vtkImagePlaneWidget>::New();
    scene->plane->SetInteractor(scene->interactor);
    scene->plane->SetInputData(scene->volume);
    scene->plane->SetPlaneOrientationToZAxes();
    scene->plane->SetSliceIndex(N / 2);
    scene->plane->DisplayTextOn();
    scene->plane->On();

    // Axes in a corner.
    vtkNew<vtkAxesActor> axes;
    scene->marker = vtkSmartPointer<vtkOrientationMarkerWidget>::New();
    scene->marker->SetOrientationMarker(axes);
    scene->marker->SetInteractor(scene->interactor);
    scene->marker->SetViewport(0.0, 0.0, 0.2, 0.2);
    scene->marker->SetEnabled(1);
    scene->marker->InteractiveOff();

    scene->window->Render();
}

int CreateCmd(ClientData, Tcl_Interp *interp, int objc, Tcl_Obj *const objv[]) {
    if (objc != 1) {
        Tcl_WrongNumArgs(interp, 1, objv, "");
        return TCL_ERROR;
    }
    if (scene != nullptr) {
        Tcl_SetObjResult(interp, Tcl_NewStringObj("the scene exists already", -1));
        return TCL_ERROR;
    }
    scene = new Scene;
    scene->window = vtkSmartPointer<vtkRenderWindow>::New();
    scene->renderer = vtkSmartPointer<vtkRenderer>::New();
    scene->renderer->SetBackground(0.1, 0.1, 0.2);
    scene->window->AddRenderer(scene->renderer);

    auto volume_data = make_volume();
    scene->volume = volume_data;

    // Volume rendering.
    vtkNew<vtkSmartVolumeMapper> volume_mapper;
    volume_mapper->SetInputData(volume_data);
    vtkNew<vtkColorTransferFunction> colors;
    colors->AddRGBPoint(0, 0, 0, 0);
    colors->AddRGBPoint(50, 1, 0.5, 0);
    colors->AddRGBPoint(100, 1, 1, 1);
    vtkNew<vtkPiecewiseFunction> opacity;
    opacity->AddPoint(0, 0);
    opacity->AddPoint(20, 0);
    opacity->AddPoint(100, 0.3);
    vtkNew<vtkVolumeProperty> property;
    property->SetColor(colors);
    property->SetScalarOpacity(opacity);
    property->SetInterpolationTypeToLinear();
    vtkNew<vtkVolume> volume;
    volume->SetMapper(volume_mapper);
    volume->SetProperty(property);
    scene->renderer->AddVolume(volume);

    // An iso-surface.
    vtkNew<vtkMarchingCubes> surface;
    surface->SetInputData(volume_data);
    surface->SetValue(0, 40);
    vtkNew<vtkPolyDataMapper> surface_mapper;
    surface_mapper->SetInputConnection(surface->GetOutputPort());
    surface_mapper->ScalarVisibilityOff();
    vtkNew<vtkActor> surface_actor;
    surface_actor->SetMapper(surface_mapper);
    surface_actor->GetProperty()->SetColor(0.3, 0.8, 1.0);
    surface_actor->GetProperty()->SetOpacity(0.5);
    scene->renderer->AddActor(surface_actor);

    scene->renderer->ResetCamera();
    scene->renderer->GetActiveCamera()->Azimuth(30);
    scene->renderer->GetActiveCamera()->Elevation(20);

    Tcl_DoWhenIdle(enable_interaction, nullptr);

    char addr[64];
    std::snprintf(addr, sizeof(addr), "Addr=%p", static_cast<void *>(scene->window.Get()));
    Tcl_SetObjResult(interp, Tcl_NewStringObj(addr, -1));
    return TCL_OK;
}

int need_scene(Tcl_Interp *interp) {
    if (scene == nullptr) {
        Tcl_SetObjResult(interp, Tcl_NewStringObj("no scene: call vtkprobe::create", -1));
        return TCL_ERROR;
    }
    return TCL_OK;
}

int EventCmd(ClientData, Tcl_Interp *interp, int objc, Tcl_Obj *const objv[]) {
    int x, y;
    if (objc != 4) {
        Tcl_WrongNumArgs(interp, 1, objv, "type x y");
        return TCL_ERROR;
    }
    if (need_scene(interp) != TCL_OK || Tcl_GetIntFromObj(interp, objv[2], &x) != TCL_OK ||
        Tcl_GetIntFromObj(interp, objv[3], &y) != TCL_OK) {
        return TCL_ERROR;
    }
    if (scene->interactor == nullptr) {
        Tcl_SetObjResult(interp, Tcl_NewStringObj("the interactor is not enabled yet", -1));
        return TCL_ERROR;
    }
    const char *type = Tcl_GetString(objv[1]);
    auto *iren = scene->interactor.Get();
    const int *size = scene->window->GetSize();
    iren->UpdateSize(size[0], size[1]);
    iren->SetEventInformationFlipY(x, y, 0, 0);
    if (std::strcmp(type, "press1") == 0) {
        iren->LeftButtonPressEvent();
    } else if (std::strcmp(type, "motion") == 0) {
        iren->MouseMoveEvent();
    } else if (std::strcmp(type, "release1") == 0) {
        iren->LeftButtonReleaseEvent();
    } else if (std::strcmp(type, "wheelup") == 0) {
        iren->MouseWheelForwardEvent();
    } else if (std::strcmp(type, "wheeldown") == 0) {
        iren->MouseWheelBackwardEvent();
    } else {
        Tcl_SetObjResult(interp, Tcl_ObjPrintf("unknown event type \"%s\"", type));
        return TCL_ERROR;
    }
    return TCL_OK;
}

int CameraCmd(ClientData, Tcl_Interp *interp, int objc, Tcl_Obj *const objv[]) {
    if (objc != 1) {
        Tcl_WrongNumArgs(interp, 1, objv, "");
        return TCL_ERROR;
    }
    if (need_scene(interp) != TCL_OK) {
        return TCL_ERROR;
    }
    double p[3];
    scene->renderer->GetActiveCamera()->GetPosition(p);
    Tcl_Obj *list = Tcl_NewListObj(0, nullptr);
    for (double v : p) {
        Tcl_ListObjAppendElement(interp, list, Tcl_NewDoubleObj(v));
    }
    Tcl_SetObjResult(interp, list);
    return TCL_OK;
}

int ExportCmd(ClientData, Tcl_Interp *interp, int objc, Tcl_Obj *const objv[]) {
    if (objc != 2) {
        Tcl_WrongNumArgs(interp, 1, objv, "path");
        return TCL_ERROR;
    }
    if (need_scene(interp) != TCL_OK) {
        return TCL_ERROR;
    }
    vtkNew<vtkWindowToImageFilter> grab;
    grab->SetInput(scene->window);
    grab->SetInputBufferTypeToRGB();
    grab->ReadFrontBufferOff();
    grab->ShouldRerenderOn();
    grab->Update();
    vtkNew<vtkPNGWriter> writer;
    writer->SetFileName(Tcl_GetString(objv[1]));
    writer->SetInputConnection(grab->GetOutputPort());
    writer->Write();
    return TCL_OK;
}

int BackendCmd(ClientData, Tcl_Interp *interp, int objc, Tcl_Obj *const objv[]) {
    if (objc != 1) {
        Tcl_WrongNumArgs(interp, 1, objv, "");
        return TCL_ERROR;
    }
    if (need_scene(interp) != TCL_OK) {
        return TCL_ERROR;
    }
    Tcl_SetObjResult(interp, Tcl_NewStringObj(scene->window->GetClassName(), -1));
    return TCL_OK;
}

}  // namespace

extern "C" int Vtkprobe_Init(Tcl_Interp *interp) {
    if (Tcl_InitStubs(interp, "8.6-", 0) == nullptr) {
        return TCL_ERROR;
    }
    Tcl_CreateObjCommand(interp, "vtkprobe::create", CreateCmd, nullptr, nullptr);
    Tcl_CreateObjCommand(interp, "vtkprobe::event", EventCmd, nullptr, nullptr);
    Tcl_CreateObjCommand(interp, "vtkprobe::camera", CameraCmd, nullptr, nullptr);
    Tcl_CreateObjCommand(interp, "vtkprobe::export", ExportCmd, nullptr, nullptr);
    Tcl_CreateObjCommand(interp, "vtkprobe::backend", BackendCmd, nullptr, nullptr);
    return Tcl_PkgProvide(interp, "Vtkprobe", "0.1");
}
