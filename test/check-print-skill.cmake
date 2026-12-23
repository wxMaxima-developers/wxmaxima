# Checks that "wxmaxima --print-skill" prints data/MaximaSkill.md unchanged,
# exits with status 0, and needs no display for it: the option is handled
# before wxWidgets initialises the GUI (src/MaximaSkill.h).
#
# Expected -D arguments:
#   WXMAXIMA    the wxmaxima executable
#   SKILL_FILE  data/MaximaSkill.md
#   OUTPUT_FILE where to write what wxmaxima printed

foreach(var WXMAXIMA SKILL_FILE OUTPUT_FILE)
  if(NOT ${var})
    message(FATAL_ERROR "${var} isn't set")
  endif()
endforeach()

# No display: a GUI start would fail with "Unable to initialize GTK+"
unset(ENV{DISPLAY})
unset(ENV{WAYLAND_DISPLAY})

execute_process(
  COMMAND "${WXMAXIMA}" --print-skill
  OUTPUT_FILE "${OUTPUT_FILE}"
  ERROR_VARIABLE errors
  RESULT_VARIABLE result
  TIMEOUT 60)
if(NOT result EQUAL 0)
  message(FATAL_ERROR "wxmaxima --print-skill exited with ${result}: ${errors}")
endif()

file(READ "${SKILL_FILE}" expected)
file(READ "${OUTPUT_FILE}" printed)
if(NOT printed STREQUAL expected)
  message(FATAL_ERROR "wxmaxima --print-skill didn't print ${SKILL_FILE} unchanged")
endif()
message("--print-skill printed the skill unchanged, without a display.")
