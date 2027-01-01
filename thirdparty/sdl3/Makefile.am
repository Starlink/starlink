## Process this file with automake to produce Makefile.in

@SET_MAKE@

MAIN_TARGET = @MAIN_TARGET@

#  Only what giza-window uses: windows, their events, and the drawing of a
#  picture in them.  The library is static, so that no other program finds it.
CMAKE_OPTIONS = \
	-DCMAKE_BUILD_TYPE=Release \
	-DCMAKE_INSTALL_PREFIX=$(prefix) \
	-DCMAKE_INSTALL_LIBDIR=lib \
	-DSDL_STATIC=ON \
	-DSDL_SHARED=OFF \
	-DSDL_TEST_LIBRARY=OFF \
	-DSDL_TESTS=OFF \
	-DSDL_EXAMPLES=OFF \
	-DSDL_INSTALL_DOCS=OFF \
	-DSDL_AUDIO=OFF \
	-DSDL_JOYSTICK=OFF \
	-DSDL_HAPTIC=OFF \
	-DSDL_HIDAPI=OFF \
	-DSDL_SENSOR=OFF \
	-DSDL_CAMERA=OFF \
	-DSDL_POWER=OFF \
	-DSDL_DIALOG=OFF \
	-DSDL_TRAY=OFF \
	-DSDL_GPU=OFF \
	-DCMAKE_PROJECT_SDL3_INCLUDE=$(abs_srcdir)/x11-options.cmake

#  We can't override target `all', but `all-local' is the approved hook.
all-local: $(MAIN_TARGET)

#  Build SDL3 outside its source.
sdl3-src: $(CMAKE_TARGET)
	$(CMAKE) -G "Unix Makefiles" -S SDL -B build $(CMAKE_OPTIONS)
	cd build && $(MAKE)

#  Don't build SDL3.  Just create a stamp file.
sdl3-stamp:
	rm -f $@
	{ date; \
	  echo "SDL3 found in system -- no need to build our own"; } >$@

#  Build the CMake that VTK uses, outside its source and with the settings of
#  VTK's Makefile.am, if configure found none.  It is not installed.
cmake/bin/cmake:
	test -d cmake || mkdir cmake
	( cd cmake && CMAKE_OSX_DEPLOYMENT_TARGET= MACOSX_DEPLOYMENT_TARGET= CXXFLAGS="$(CXXFLAGS) -std=gnu++11" $(CMAKE_SOURCE)/bootstrap -- -DCMAKE_OSX_DEPLOYMENT_TARGET:STRING= -DBUILD_TESTING:BOOL=OFF )
	( cd cmake && CMAKE_OSX_DEPLOYMENT_TARGET= MACOSX_DEPLOYMENT_TARGET= CXXFLAGS="$(CXXFLAGS) -std=gnu++11" $(MAKE) cmake )

clean-local:
	rm -rf build cmake

#  We need to distribute the source.
EXTRA_DIST = SDL x11-options.cmake

CLEANFILES = sdl3-stamp
