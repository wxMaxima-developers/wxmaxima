# Checks that no translation changes the placeholders of a format string.
#
# wxWidgets formats a translated message with the translation as the format
# (wxLogMessage(_("Maxima not found as %s"), path)). A translation with a "%s"
# more, or a "%d" where the original has "%s", makes it read an argument that
# was never passed, or read one as the wrong type: garbage, or a crash, in
# the language that translation is for. xgettext marks every such msgid as
# c-format, and msgfmt --check-format compares the placeholders -- but only
# when asked to, which building the catalogues doesn't. Fuzzy entries are
# skipped, as msgfmt leaves them out of the compiled catalogue anyway.
# A CMake script so it runs on every platform without a build.
cmake_minimum_required(VERSION 3.16)

file(GLOB catalogues "${SOURCE_DIR}/locales/wxMaxima/*.po")
set(failures "")
foreach(po IN LISTS catalogues)
  execute_process(
    COMMAND "${MSGFMT}" --check-format -o "${WORK_DIR}/check-format.mo" "${po}"
    RESULT_VARIABLE result
    ERROR_VARIABLE errors
    OUTPUT_QUIET)
  if(NOT result EQUAL 0)
    file(RELATIVE_PATH rel "${SOURCE_DIR}" "${po}")
    string(APPEND failures "${rel}:\n${errors}\n")
  endif()
endforeach()
file(REMOVE "${WORK_DIR}/check-format.mo")
list(LENGTH catalogues count)
if(count EQUAL 0)
  message(FATAL_ERROR "No translations found in ${SOURCE_DIR}/locales/wxMaxima.")
endif()
if(failures)
  message(FATAL_ERROR
    "These translations don't use the same placeholders as the text they "
    "translate, which makes wxWidgets read arguments that were never "
    "passed:\n${failures}")
endif()
message(STATUS "The placeholders of all ${count} translations match.")
