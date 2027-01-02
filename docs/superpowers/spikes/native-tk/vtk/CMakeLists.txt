# Build the vtkprobe Tcl package against an installed VTK 9 and Tcl.
#
#   cmake -S . -B BUILD -DVTK_DIR=OUTDIR/install/lib64/cmake/vtk-9.7 \
#         -DTCLTK_PREFIX=PREFIX
#   cmake --build BUILD
cmake_minimum_required(VERSION 3.16)
project(vtkprobe CXX)

set(CMAKE_CXX_STANDARD 17)
set(TCLTK_PREFIX "" CACHE PATH "Where Tcl and Tk are installed")

find_package(VTK 9.7 REQUIRED COMPONENTS
  RenderingOpenGL2
  RenderingVolumeOpenGL2
  RenderingAnnotation
  InteractionWidgets
  InteractionStyle
  FiltersCore
  ImagingCore
  IOImage)

find_library(TCL_STUB tclstub8.6 PATHS "${TCLTK_PREFIX}/lib" NO_DEFAULT_PATH REQUIRED)

add_library(vtkprobe MODULE vtkprobe.cxx)
target_include_directories(vtkprobe PRIVATE "${TCLTK_PREFIX}/include")
target_compile_definitions(vtkprobe PRIVATE USE_TCL_STUBS)
target_link_libraries(vtkprobe PRIVATE ${VTK_LIBRARIES} "${TCL_STUB}")
set_target_properties(vtkprobe PROPERTIES PREFIX "" OUTPUT_NAME vtkprobe)
if (APPLE)
  set_target_properties(vtkprobe PROPERTIES SUFFIX ".dylib")
endif ()

# Registers the OpenGL2 object factory overrides, so that vtkRenderWindow::New()
# and the other generic New() calls make the backend's classes.
vtk_module_autoinit(TARGETS vtkprobe MODULES ${VTK_LIBRARIES})
