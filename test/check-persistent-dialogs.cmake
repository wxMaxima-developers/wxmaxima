# Checks that every dialog that has its size and position remembered by
# wxPersistenceManager sends its destroy event from its own destructor.
#
# The persistence manager saves the geometry when the window's destroy event
# arrives, treating the window as a wxTopLevelWindow. wxWidgets sends that
# event from a base class destructor -- on wxQt (3.3) from ~wxWindow, when the
# object isn't a wxTopLevelWindow any more -- so saving called a function
# through the wrong vtable and crashed every such dialog on closing. Frames
# are fine: ~wxFrameBase sends the event itself. See
# FindReplaceDialog::~FindReplaceDialog().
#
# The check is textual: a source file that calls RegisterAndRestore(this) and
# whose header declares N classes derived from a dialog class must contain at
# least N calls to SendDestroyEvent() in the header and source together.
# A CMake script so it runs on every platform without a build.
#
# It also checks that nothing calls wxPersistenceManager's own
# RegisterAndRestore(): wxWidgets' geometry restore hands wxConfig an
# uninitialised int, which made startup assert at random ("int overflow in
# wxConfig::Read"). wxm::RegisterAndRestore() (src/PersistentTLW.h) avoids it.
cmake_minimum_required(VERSION 3.16)

file(GLOB_RECURSE sources "${SOURCE_DIR}/src/*.cpp")
set(failures "")
foreach(cpp IN LISTS sources)
  file(READ "${cpp}" cppText)
  if(cppText MATCHES "wxPersistenceManager::Get\\(\\)\\.RegisterAndRestore\\(")
    string(APPEND failures
      "  ${cpp}: calls wxPersistenceManager::Get().RegisterAndRestore(); "
      "use wxm::RegisterAndRestore() from PersistentTLW.h\n")
  endif()
  if(NOT cppText MATCHES "RegisterAndRestore\\(this\\)")
    continue()
  endif()
  string(REGEX REPLACE "\\.cpp$" ".h" header "${cpp}")
  if(NOT EXISTS "${header}")
    continue()
  endif()
  file(READ "${header}" headerText)
  string(REGEX MATCHALL "public (wxDialog|wxPropertySheetDialog|wxScrolled<wxDialog>)[^a-zA-Z_]"
         dialogs "${headerText}")
  list(LENGTH dialogs dialogCount)
  if(dialogCount EQUAL 0)
    continue()
  endif()
  string(REGEX MATCHALL "SendDestroyEvent\\(\\)" sends "${headerText}${cppText}")
  list(LENGTH sends sendCount)
  if(sendCount LESS dialogCount)
    string(APPEND failures
      "  ${header}: ${dialogCount} dialog class(es), "
      "${sendCount} SendDestroyEvent() call(s)\n")
  endif()
endforeach()

if(failures)
  message(FATAL_ERROR
    "Windows registered with wxPersistenceManager the wrong way. A dialog's "
    "destructor has to call SendDestroyEvent() (or it crashes on closing with "
    "wxQt; see FindReplaceDialog::~FindReplaceDialog()), and registering goes "
    "through wxm::RegisterAndRestore():\n${failures}")
endif()
message(STATUS "Every persistent dialog sends its destroy event itself.")
