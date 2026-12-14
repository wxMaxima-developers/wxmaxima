# Checks that no text produced at run time is used as a format string.
#
# wxLogMessage() and its siblings, wxString::Format(), wxString::Printf() and
# wxMessageOutput::Printf() all take a printf-style format as their first
# argument -- even when it is their only argument. wxLogMessage(msg) with a
# msg that happens to contain a "%" (a file name, a line of Maxima output, a
# translation) makes wxWidgets read arguments that were never passed: at best
# garbage in the log, at worst a crash. The safe forms are
# wxLogMessage(wxS("%s"), msg) and a literal format with the text as an
# argument.
#
# Neither GCC's nor clang's -Wformat-security can see this, since wxWidgets
# declares these functions as variadic templates without a format attribute.
# Hence this textual check: the first argument of every such call has to
# start with a string literal -- "...", wxS("..."), wxT("..."), _("..."),
# TR_("..."), wxPLURAL("...", ...) or wxGetTranslation(wxS("...")) -- and must
# not be glued to anything with "+". A call whose format genuinely has to be
# built at run time can say so with a "wx-format-ok" comment, and the reason,
# on the line the call starts on.
# A CMake script so it runs on every platform without a build.
cmake_minimum_required(VERSION 3.16)

set(ws "[ \t\r\n]*")
set(functions
  "wxLog(Message|Warning|Error|Status|Debug|Verbose|Trace|SysError|FatalError|Info|Generic)"
  "wxString::Format(V)?"
  "wxPrintf|wxFprintf|wxSnprintf|wxSprintf")
list(JOIN functions "|" functions)
# Members are found by the "." or "->" in front: wxString::Printf() and
# wxMessageOutput::Printf().
set(functions "(^|[^A-Za-z0-9_:])(${functions})|(\\.|->)Printf(V)?")
set(callRegex "(${functions})${ws}\\(${ws}[^\n]*")

# CMake's regular expressions allow at most 9 groups, so the argument is
# checked in steps: every string literal becomes "@S", then every literal
# wrapped in a translation or wide-string macro, adjacent literals and
# format-specifier macros (wxLongLongFmtSpec) are folded into one "@S".
set(literal "(L|u8)?\"([^\"\\\\]|\\\\.)*\"")
set(wrapper "(wxS|wxT|_|TR_|wxGetTranslation)${ws}\\(${ws}@S${ws}(\\)|$)")

file(GLOB_RECURSE sources
  "${SOURCE_DIR}/src/*.cpp" "${SOURCE_DIR}/src/*.h"
  "${SOURCE_DIR}/test/*.cpp" "${SOURCE_DIR}/test/*.h")
set(failures "")
set(calls 0)
foreach(f IN LISTS sources)
  file(READ "${f}" text)
  if(NOT text MATCHES "(wxLog|Format|Printf)")
    continue()
  endif()
  # CMake lists split at ";" and treat brackets specially: keep both out.
  string(REPLACE ";" "<semicolon>" text "${text}")
  string(REPLACE "[" "<lbracket>" text "${text}")
  string(REPLACE "]" "<rbracket>" text "${text}")
  # Drop line comments and the lines of block comments. Text that merely
  # looks like a comment inside a string literal only loses the rest of its
  # line, which can hide a call but never invents one.
  string(REGEX REPLACE "//[^\n]*" "" text "${text}")
  string(REGEX REPLACE "/\\*[^\n]*" "" text "${text}")
  string(REGEX REPLACE "\n[ \t]*\\*[^\n]*" "\n" text "${text}")

  # Lines carrying the opt-out marker.
  file(STRINGS "${f}" optOuts REGEX "wx-format-ok")

  string(REGEX MATCHALL "${callRegex}" matches "${text}")
  foreach(match IN LISTS matches)
    math(EXPR calls "${calls} + 1")
    # Drop the character in front of the name (no "^" in a REGEX REPLACE that
    # could match more than once: CMake applies it again after each match).
    string(REGEX REPLACE "^[^A-Za-z.-]" "" call "${match}")
    string(STRIP "${call}" call)
    string(REPLACE "<semicolon>" ";" call "${call}")
    string(REPLACE "<lbracket>" "[" call "${call}")
    string(REPLACE "<rbracket>" "]" call "${call}")
    string(FIND "${call}" "(" paren)
    math(EXPR paren "${paren} + 1")
    string(SUBSTRING "${call}" ${paren} -1 arg)
    string(STRIP "${arg}" arg)
    if(arg STREQUAL "" OR arg MATCHES "^\\)")
      continue()  # wxLogMessage() mentioned in prose, or no argument
    endif()
    string(REGEX REPLACE "${literal}" "@S" arg "${arg}")
    foreach(pass 1 2)  # wxGetTranslation(wxS("...")) needs two
      string(REGEX REPLACE "@S${ws}(@S|wx[A-Za-z]*FmtSpec)" "@S" arg "${arg}")
      string(REGEX REPLACE "${wrapper}" "@S" arg "${arg}")
    endforeach()
    # (A wrapper whose literal only starts on the next line passes, too.)
    if(arg MATCHES "^@S${ws}([,)]|$)" OR
       arg MATCHES "^(wxS|wxT|_|TR_|wxPLURAL)${ws}\\(${ws}$" OR
       arg MATCHES "^wxPLURAL${ws}\\(${ws}@S${ws},${ws}@S${ws},")
      continue()
    endif()
    set(optedOut FALSE)
    foreach(optOut IN LISTS optOuts)
      string(FIND "${optOut}" "${call}" pos)
      if(NOT pos EQUAL -1)
        set(optedOut TRUE)
      endif()
    endforeach()
    if(optedOut)
      continue()
    endif()
    file(RELATIVE_PATH rel "${SOURCE_DIR}" "${f}")
    string(APPEND failures "  ${rel}: ${call}\n")
  endforeach()
endforeach()

if(calls LESS 100)
  message(FATAL_ERROR
    "Found only ${calls} calls of wxLog*()/Format()/Printf(): the search "
    "pattern in this script must be broken.")
endif()
if(failures)
  message(FATAL_ERROR
    "These calls pass text that isn't a string literal as a printf-style "
    "format. A \"%\" in it would make wxWidgets read arguments that were "
    "never passed. Write e.g. wxLogMessage(wxS(\"%s\"), text) instead:\n"
    "${failures}")
endif()
message(STATUS "All ${calls} format strings are literals.")
