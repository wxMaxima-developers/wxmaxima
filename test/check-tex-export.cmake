# Exports a worksheet to LaTeX and compiles the result with a real TeX engine.
#
# pdfTeX, LuaTeX, XeTeX and the LaTeX packages the export loads keep changing,
# and an export that compiled last year can stop compiling without a line of
# wxMaxima changing (or the other way round: box() was exported as \fbox{},
# which no engine accepted in maths mode, GH #2709). test_WorksheetExport
# compiles a hand-built document; these tests compile what a real Maxima
# session produces. See .github/workflows/tex_export.yml, which runs them
# against several TeX Live versions.
#
# A CMake script rather than a shell script so that it runs on Windows, too
# (MiKTeX), without needing a POSIX shell.
#
# Two modes, selected by MODE:
#
#   MODE=export   WXMAXIMA=<binary> WORKSHEET=<file> OUTDIR=<dir>
#       [IMAGEDIR=<dir>] Copies the worksheet (and the images beside it or in
#       IMAGEDIR) into OUTDIR (a --batch run saves the file it ran),
#       evaluates it and exports it to OUTDIR/<name>.tex with --export.
#
#   MODE=compile  ENGINE=<pdflatex|lualatex|xelatex|latex> TEX=<file>
#       Compiles TEX with ENGINE in a directory of its own next to it. If the
#       engine isn't installed this prints "TeX engine ... is not installed",
#       which the test's SKIP_REGULAR_EXPRESSION turns into a skip. On a
#       failure it prints TeX's error messages, so the CI log says what broke
#       without anyone having to download the log file.
cmake_minimum_required(VERSION 3.16)

if(MODE STREQUAL "export")
  foreach(var WXMAXIMA WORKSHEET OUTDIR)
    if(NOT ${var})
      message(FATAL_ERROR "check-tex-export.cmake: ${var} is not set")
    endif()
  endforeach()
  get_filename_component(name "${WORKSHEET}" NAME_WE)
  get_filename_component(sheetName "${WORKSHEET}" NAME)
  file(REMOVE_RECURSE "${OUTDIR}")
  file(MAKE_DIRECTORY "${OUTDIR}")
  file(COPY "${WORKSHEET}" DESTINATION "${OUTDIR}")
  # The images some worksheets load lie next to them, or in IMAGEDIR (the
  # testbench in test/ loads those in test/automatic_test_files).
  get_filename_component(sheetDir "${WORKSHEET}" DIRECTORY)
  file(GLOB images "${sheetDir}/*.png" "${sheetDir}/*.gif")
  if(IMAGEDIR)
    file(GLOB moreImages "${IMAGEDIR}/*.png" "${IMAGEDIR}/*.gif")
    list(APPEND images ${moreImages})
  endif()
  if(images)
    file(COPY ${images} DESTINATION "${OUTDIR}")
  endif()
  execute_process(
    COMMAND "${WXMAXIMA}" --batch "--export=${OUTDIR}/${name}.tex"
            "${OUTDIR}/${sheetName}"
    WORKING_DIRECTORY "${OUTDIR}"
    RESULT_VARIABLE result
    OUTPUT_VARIABLE output
    ERROR_VARIABLE output)
  if(NOT result EQUAL 0)
    message("${output}")
    message(FATAL_ERROR "wxMaxima exited with ${result} exporting ${sheetName}")
  endif()
  if(NOT EXISTS "${OUTDIR}/${name}.tex")
    message("${output}")
    message(FATAL_ERROR "wxMaxima exited normally but wrote no ${name}.tex")
  endif()
  message(STATUS "Exported ${sheetName} to ${OUTDIR}/${name}.tex")

elseif(MODE STREQUAL "compile")
  foreach(var ENGINE TEX)
    if(NOT ${var})
      message(FATAL_ERROR "check-tex-export.cmake: ${var} is not set")
    endif()
  endforeach()
  find_program(engineBinary "${ENGINE}")
  if(NOT engineBinary)
    message("TeX engine ${ENGINE} is not installed")
    return()
  endif()
  if(NOT EXISTS "${TEX}")
    message(FATAL_ERROR "${TEX} doesn't exist: did its export test fail?")
  endif()
  get_filename_component(texDir "${TEX}" DIRECTORY)
  get_filename_component(texName "${TEX}" NAME)
  get_filename_component(jobName "${TEX}" NAME_WE)
  set(outDir "${texDir}/${ENGINE}")
  file(REMOVE_RECURSE "${outDir}")
  file(MAKE_DIRECTORY "${outDir}")
  # Run in the .tex file's directory: the export refers to its images
  # relative to it. -halt-on-error: the first error is the one worth seeing;
  # nonstopmode alone would carry on and report errors that follow from it.
  execute_process(
    COMMAND "${engineBinary}" -interaction=nonstopmode -halt-on-error
            "-output-directory=${outDir}" "${texName}"
    WORKING_DIRECTORY "${texDir}"
    RESULT_VARIABLE result
    OUTPUT_VARIABLE output
    ERROR_VARIABLE output
    TIMEOUT 300)
  set(logFile "${outDir}/${jobName}.log")
  set(log "")
  if(EXISTS "${logFile}")
    file(READ "${logFile}" log)
  endif()

  # TeX's error messages start with "! " and are followed by the line that
  # caused them ("l.<n> ..."); show each with a few lines of context.
  set(errors "")
  if(log)
    string(REPLACE "\r" "" log "${log}")
    string(REPLACE ";" "\\;" log "${log}")
    string(REPLACE "\n" ";" logLines "${log}")
    list(LENGTH logLines lineCount)
    set(index 0)
    foreach(line IN LISTS logLines)
      if(line MATCHES "^! ")
        math(EXPR last "${index} + 6")
        if(last GREATER_EQUAL lineCount)
          math(EXPR last "${lineCount} - 1")
        endif()
        foreach(i RANGE ${index} ${last})
          list(GET logLines ${i} contextLine)
          string(APPEND errors "${contextLine}\n")
        endforeach()
        string(APPEND errors "\n")
      endif()
      math(EXPR index "${index} + 1")
    endforeach()
  endif()

  if(NOT result EQUAL 0 OR errors)
    if(errors)
      message("${ENGINE} reported for ${texName}:\n\n${errors}")
    endif()
    # Also show the end of what the engine printed: an error from a Lua
    # module (luaotfload's font database, say) reaches the log only as "!  ==>
    # Fatal error occurred", which on its own says nothing (GH #2806).
    string(LENGTH "${output}" outputLength)
    if(outputLength GREATER 3000)
      math(EXPR start "${outputLength} - 3000")
      string(SUBSTRING "${output}" ${start} -1 output)
    endif()
    message("${ENGINE}'s output ends with:\n${output}")
    message(FATAL_ERROR
      "${ENGINE} could not compile ${TEX} (exit status ${result}); "
      "the whole log is ${logFile}")
  endif()

  # A glyph the font doesn't have is only a warning to TeX, but the reader
  # sees nothing where the character should be, which is as broken as an
  # error. LuaTeX and XeTeX write it to the log as "Missing character: There
  # is no <c> in font <f>!" (pdfTeX only with \tracinglostchars).
  string(REGEX MATCHALL "Missing character: [^\n;]*" missing "${log}")
  if(missing)
    list(REMOVE_DUPLICATES missing)
    string(REPLACE ";" "\n" missing "${missing}")
    message("${missing}")
    message(FATAL_ERROR
      "${ENGINE} compiled ${texName}, but the PDF lacks characters its fonts "
      "don't have (see above)")
  endif()
  message(STATUS "${ENGINE} compiled ${texName}")

else()
  message(FATAL_ERROR "check-tex-export.cmake: MODE must be export or compile")
endif()
