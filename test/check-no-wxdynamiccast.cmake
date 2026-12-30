# Checks that no source uses wxDynamicCast() to find out a window's type.
#
# wxWidgets' wxDynamicCast(obj, T) does a static_cast to T* first and only
# then asks whether obj is a T. Where it isn't -- the very case such a check
# is written for -- that static_cast is undefined behaviour, which UBSan
# reports as an invalid downcast. It did so in every run of the unit tests
# that docked or floated a sidebar (FloatingPaneHeight.cpp) or clicked a
# symbol button (CharButton.cpp). dynamic_cast<T *>() gives the same answer
# without that, and works for every class, not only wxObject's.
# A CMake script so it runs on every platform without a build.
cmake_minimum_required(VERSION 3.16)

file(GLOB_RECURSE sources "${SOURCE_DIR}/src/*.cpp" "${SOURCE_DIR}/src/*.h")
set(failures "")
foreach(f IN LISTS sources)
  file(STRINGS "${f}" lines REGEX "wxDynamicCast(This)?[ \t]*\\(")
  foreach(line IN LISTS lines)
    string(STRIP "${line}" line)
    # Comments may name it
    if(line MATCHES "^(//|\\*|/\\*)")
      continue()
    endif()
    file(RELATIVE_PATH rel "${SOURCE_DIR}" "${f}")
    string(APPEND failures "  ${rel}: ${line}\n")
  endforeach()
endforeach()
if(failures)
  message(FATAL_ERROR
    "wxDynamicCast() static_casts before it checks the type, which is "
    "undefined behaviour whenever the check fails (UBSan: \"downcast of "
    "address ... which does not point to an object of type\"). Use "
    "dynamic_cast<T *>() instead:\n${failures}")
endif()
message(STATUS "No source uses wxDynamicCast().")
