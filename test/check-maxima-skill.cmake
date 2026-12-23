# Runs the Maxima examples of the skill wxMaxima prints with --print-skill
# (data/MaximaSkill.md) in a real Maxima, so that advice we hand to AIs
# can't quietly stop working, or never have worked.
#
# Every fenced block that starts with ```maxima is run, all in one Maxima
# session and in the order they appear, as a reader following the text would
# run them. Blocks marked otherwise (```text) are not run. The test fails if
# Maxima reports an error or a syntax error, and unless every line of
# EXPECTED_FILE (CMake regular expressions, matched against the output with
# its line breaks replaced by spaces; lines starting with # are comments) is
# found: the text makes claims about
# what the examples print, and those are what is worth checking.
#
# Expected -D arguments:
#   MAXIMA         the maxima executable (maxima.bat on Windows)
#   SKILL_FILE     data/MaximaSkill.md
#   EXPECTED_FILE  one regular expression per line
#   WORK_DIR       where to write the extracted Maxima code
# Optional:
#   MAXIMA_TIMEOUT seconds after which Maxima is killed (default 300)

cmake_minimum_required(VERSION 3.16)

foreach(var MAXIMA SKILL_FILE EXPECTED_FILE WORK_DIR)
  if(NOT ${var})
    message(FATAL_ERROR "${var} isn't set. Is Maxima installed?")
  endif()
endforeach()
if(NOT MAXIMA_TIMEOUT)
  set(MAXIMA_TIMEOUT 300)
endif()

# Extract the blocks with string(FIND) rather than a list: Maxima code is
# full of semicolons, which CMake would take for list separators.
file(READ "${SKILL_FILE}" text)
string(REPLACE "\r\n" "\n" text "${text}")
set(opener "\n```maxima\n")
set(closer "\n```")
# One line per result, so that the expected results can be matched easily
set(code "display2d: false$\n")
set(blocks 0)
while(TRUE)
  string(FIND "${text}" "${opener}" start)
  if(start EQUAL -1)
    break()
  endif()
  string(LENGTH "${opener}" len)
  math(EXPR start "${start} + ${len}")
  string(SUBSTRING "${text}" ${start} -1 text)
  string(FIND "${text}" "${closer}" end)
  if(end EQUAL -1)
    message(FATAL_ERROR "A ```maxima block in ${SKILL_FILE} is never closed")
  endif()
  string(SUBSTRING "${text}" 0 ${end} block)
  string(APPEND code "${block}\n")
  string(SUBSTRING "${text}" ${end} -1 text)
  math(EXPR blocks "${blocks} + 1")
endwhile()
if(blocks EQUAL 0)
  message(FATAL_ERROR "No ```maxima block found in ${SKILL_FILE}")
endif()

file(MAKE_DIRECTORY "${WORK_DIR}")
set(mac "${WORK_DIR}/maxima_skill_examples.mac")
file(WRITE "${mac}" "${code}")

execute_process(
  COMMAND "${MAXIMA}" --very-quiet "--batch=${mac}"
  TIMEOUT ${MAXIMA_TIMEOUT}
  OUTPUT_VARIABLE output
  ERROR_VARIABLE output
  RESULT_VARIABLE result)
string(REPLACE "\r\n" " " output "${output}")
string(REPLACE "\n" " " output "${output}")
message("${output}")

if(output MATCHES "-- an error|incorrect syntax|Lisp error|is not a valid|undefined variable")
  message(FATAL_ERROR "An example in ${SKILL_FILE} fails in Maxima (exit code ${result}).")
endif()

# Line by line with string(FIND), not as a list: a CMake list doesn't split
# inside square brackets, which these regular expressions are full of.
file(READ "${EXPECTED_FILE}" expectations)
string(REPLACE "\r\n" "\n" expectations "${expectations}")
while(NOT expectations STREQUAL "")
  string(FIND "${expectations}" "\n" eol)
  if(eol EQUAL -1)
    set(regex "${expectations}")
    set(expectations "")
  else()
    string(SUBSTRING "${expectations}" 0 ${eol} regex)
    math(EXPR eol "${eol} + 1")
    string(SUBSTRING "${expectations}" ${eol} -1 expectations)
  endif()
  if(NOT regex STREQUAL "" AND NOT regex MATCHES "^#" AND NOT output MATCHES "${regex}")
    message(FATAL_ERROR "The examples' output doesn't contain what the text claims: ${regex}")
  endif()
endwhile()
message("${blocks} example blocks ran as described.")
