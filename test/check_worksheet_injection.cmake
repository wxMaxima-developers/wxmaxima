# -*- mode: cmake -*-
#
# Regression guard: nothing written in a worksheet file, or in the name of its
# folder, may run as Lisp or Maxima code just because the file was opened.
#
# wxMaxima tells Maxima about such texts in ":lisp-quiet" commands. The names
# of the watched variables and the file's own path used to be pasted between
# plain quotes there, so a quote in them ended the string and the rest ran as
# Lisp. A cell's uuid was escaped, but a line break ends a ":lisp" command even
# inside a string, so what followed it was read as Maxima input.
#
# This script opens a worksheet that tries all of that with
# `wxmaxima --batch`. Each attempt would create a directory next to the
# worksheet, which is easy to look for without relying on wxMaxima's output
# (which can't be captured reliably on Windows, see
# check_maxima_spawn_count.cmake).
#
# Parameters (all passed as -D on the cmake -P command line):
#   WXMAXIMA  - path to the wxmaxima executable
#   WORKDIR   - an existing directory to create the worksheet in

cmake_minimum_required(VERSION 3.16)

set(testdir "${WORKDIR}/worksheet_injection")
file(REMOVE_RECURSE "${testdir}")
set(folder "${testdir}/plain")
if(NOT WIN32)
  # Windows doesn't allow quotes in file names.
  set(folder "${testdir}/x\" ($system \"mkdir injected_by_folder\") \"")
endif()
file(MAKE_DIRECTORY "${folder}")

# wxMaxima inverts the case of variable names on the way to Lisp, hence the
# capitals. The uuid's &#10; is a line break.
file(WRITE "${testdir}/content.xml"
"<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<wxMaximaDocument version=\"1.5\" zoom=\"100\" variables_num=\"1\"
 variables_0=\"x&quot; (ENSURE-DIRECTORIES-EXIST &quot;INJECTED_BY_VARIABLE/&quot;) &quot;\">
<cell type=\"code\" uuid=\"x&#10;:lisp (ensure-directories-exist (string '|injected_by_uuid/|))&#10;\">
<input><editor type=\"input\"><line>1+1;</line></editor></input>
</cell>
</wxMaximaDocument>
")
execute_process(
  COMMAND "${CMAKE_COMMAND}" -E tar cf "${folder}/worksheet.wxmx" --format=zip content.xml
  WORKING_DIRECTORY "${testdir}"
  RESULT_VARIABLE zip_rc)
if(NOT zip_rc EQUAL 0)
  message(FATAL_ERROR "Could not create the worksheet.")
endif()

execute_process(
  COMMAND "${WXMAXIMA}" --batch --exit-on-error "${folder}/worksheet.wxmx"
  WORKING_DIRECTORY "${testdir}"
  TIMEOUT 100
  RESULT_VARIABLE run_rc)

# GLOB_RECURSE lists every directory it enters, whether or not its name matches
# the pattern, so the names have to be filtered by hand. The filter doesn't
# match the folder whose own name contains such a text, as that one goes on
# after it.
file(GLOB_RECURSE injected LIST_DIRECTORIES true "${testdir}/*")
list(FILTER injected INCLUDE REGEX "/[^/]*(injected_by|INJECTED_BY)_[A-Za-z]+[^/A-Za-z\"]*$")
if(injected)
  message(FATAL_ERROR "Opening a worksheet ran code hidden in it: ${injected}")
endif()
if(NOT run_rc EQUAL 0)
  message(FATAL_ERROR "wxmaxima --batch returned ${run_rc}.")
endif()
message(STATUS "Nothing in the worksheet was run.")
