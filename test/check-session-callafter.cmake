# Checks that what a worksheet's session defers waits in the session.
#
# A session (WorksheetSession, one per tab) and the window showing it don't
# live equally long: a tab can close while its window stays, and it can move
# to another window while the one it came from closes. A call deferred with
# Window().AsWindow()->CallAfter() waits in the window, so it could run once
# its session was deleted -- using the helper it captured -- or never run,
# lost with the window a tab was dragged out of. WorksheetSession::CallAfter()
# queues it in the session's own event handler, which drops it with the
# session and follows it to another window.
# A CMake script so it runs on every platform without a build.
cmake_minimum_required(VERSION 3.16)

file(GLOB_RECURSE sources "${SOURCE_DIR}/src/*.cpp" "${SOURCE_DIR}/src/*.h")
set(failures "")
foreach(f IN LISTS sources)
  file(STRINGS "${f}" lines REGEX "AsWindow\\(\\)[ \t]*->[ \t]*CallAfter")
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
    "A call deferred through the session's window can outlive the session "
    "or be lost with the window. Use WorksheetSession::CallAfter() "
    "(m_session.CallAfter(...)) instead:\n${failures}")
endif()
message(STATUS "Every deferred call of a session waits in the session.")
