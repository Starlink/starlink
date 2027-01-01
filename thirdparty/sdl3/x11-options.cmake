# The extensions of X11 that SDL3 is built with.  CMake reads this file as soon
# as SDL has declared its project.
#
# SDL stops with an error if the development files of an extension are missing,
# unless its option is OFF.  The windows work without any of them, and so those
# that are missing are left out.

if(UNIX AND NOT APPLE)

  # giza-window uses none of these.
  foreach(extension XDBE XSCRNSAVER XSHAPE XTEST)
    set(SDL_X11_${extension} OFF CACHE BOOL "Not used by giza-window" FORCE)
  endforeach()

  # This is how SDL itself looks for them.  SDL needs XInput for Xfixes.
  find_package(X11)
  if(X11_FOUND)
    set(missing)
    foreach(library Xcursor Xi Xfixes Xrandr)
      if(NOT X11_${library}_FOUND)
        list(APPEND missing ${library})
      endif()
    endforeach()
    if("Xi" IN_LIST missing)
      list(APPEND missing Xfixes)
      list(REMOVE_DUPLICATES missing)
    endif()

    foreach(library IN LISTS missing)
      if(library STREQUAL "Xi")
        set(extension XINPUT)
      else()
        string(TOUPPER ${library} extension)
      endif()
      message(STATUS "SDL3 is built without ${library}, as its development files were not found")
      set(SDL_X11_${extension} OFF CACHE BOOL "Not found" FORCE)
    endforeach()
  endif()

endif()
