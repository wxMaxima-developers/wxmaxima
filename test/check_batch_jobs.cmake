# -*- mode: cmake -*-
#
# A --batch run over several files evaluates only a few of them at a time.
#
# Every file of a batch run gets a window and a Maxima of its own. They used
# to be started all at once, so a run over a directory of worksheets started a
# Maxima for every file, and they all fought for the processor and the memory.
# Now at most --jobs of them run at a time (wxm::BatchQueue), and the next one
# starts when one of them is done.
#
# How this is seen from outside: each worksheet's only cell writes a marker
# file <name>.done, and the run's --maxima points at a wrapper (a shell
# script, or a .cmd file on Windows) that appends to a log how many marker
# files exist at the moment it starts, before it hands over to the real
# Maxima. A file's window closes, and lets the next file start, only after
# its cell has written the marker. So when the k-th Maxima starts, at least
# k - JOBS markers have to exist: more Maximas than that would mean more than
# JOBS files running at once. Started all at once, as before, every Maxima
# saw none.
#
# The wrapper doesn't count from wxMaxima's own log on purpose: on Windows
# what wxmaxima.exe writes to its stdout or stderr doesn't reliably reach
# whoever captures it (see check_maxima_spawn_count.cmake).
#
# Parameters (all passed as -D on the cmake -P command line):
#   WXMAXIMA  - path to the wxmaxima executable
#   MAXIMA    - path to the real Maxima the wrapper hands over to
#   WORKDIR   - a directory this script may fill
#   SHEETS    - how many worksheets to run (default 4)
#   JOBS      - the --jobs value (default 2)

cmake_minimum_required(VERSION 3.16)

if(NOT DEFINED SHEETS)
  set(SHEETS 4)
endif()
if(NOT DEFINED JOBS)
  set(JOBS 2)
endif()
if(NOT MAXIMA)
  message(FATAL_ERROR "MAXIMA must name the real Maxima the wrapper runs.")
endif()

set(dir "${WORKDIR}/batch_jobs")
set(logfile "${dir}/starts.txt")
file(REMOVE_RECURSE "${dir}")
file(MAKE_DIRECTORY "${dir}")

set(worksheets)
foreach(i RANGE 1 ${SHEETS})
  set(sheet "${dir}/sheet${i}.wxm")
  # Forward slashes, which Maxima accepts on Windows, too, need no escaping
  # inside a Maxima string.
  file(WRITE "${sheet}"
    "/* [wxMaxima batch file version 1] [ DO NOT EDIT BY HAND! ]*/\n"
    "/* [wxMaxima: input   start ] */\n"
    "with_stdout(\"${dir}/sheet${i}.done\", print(\"done\"))$\n"
    "/* [wxMaxima: input   end   ] */\n")
  list(APPEND worksheets "${sheet}")
endforeach()

file(TO_NATIVE_PATH "${logfile}" logfile_native)
file(TO_NATIVE_PATH "${dir}" dir_native)
file(TO_NATIVE_PATH "${MAXIMA}" maxima_native)
if(WIN32)
  # Maxima on Windows is itself maxima.bat. Starting a batch file from a batch
  # file without "call" hands control over to it for good, which is the
  # closest cmd.exe has to exec.
  set(wrapper "${dir}/maxima-wrapper.cmd")
  file(WRITE "${wrapper}"
    "@echo off\r\n"
    "set finished=0\r\n"
    "for %%f in (\"${dir_native}\\*.done\") do set /a finished+=1\r\n"
    # Not "echo started 0>>file": cmd.exe reads a digit in front of >> as the
    # number of the handle to redirect.
    ">>\"${logfile_native}\" echo started %finished%\r\n"
    "\"${maxima_native}\" %*\r\n")
else()
  # Written elsewhere first, since file(WRITE) can't set the executable bit
  # and file(CHMOD) needs a newer CMake than this project requires.
  set(wrapper "${dir}/maxima-wrapper.sh")
  set(staging "${dir}/staging/maxima-wrapper.sh")
  file(WRITE "${staging}"
    "#!/bin/sh\n"
    "finished=0\n"
    "for f in '${dir}'/*.done; do\n"
    "  [ -e \"$f\" ] && finished=$((finished + 1))\n"
    "done\n"
    "echo \"started $finished\" >> '${logfile}'\n"
    "exec '${MAXIMA}' \"$@\"\n")
  file(COPY "${staging}" DESTINATION "${dir}"
       FILE_PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE
                        GROUP_READ GROUP_EXECUTE WORLD_READ WORLD_EXECUTE)
endif()

# In backslash form on Windows, where cmd.exe ends up running it.
file(TO_NATIVE_PATH "${wrapper}" wrapper_native)
execute_process(
  COMMAND "${WXMAXIMA}" --debug --logtostderr --pipe --batch --exit-on-error
          "--jobs=${JOBS}" "--maxima=${wrapper_native}" ${worksheets}
  WORKING_DIRECTORY "${dir}"
  OUTPUT_FILE "${dir}/run.out"
  ERROR_FILE  "${dir}/run.err"
  RESULT_VARIABLE run_rc)

if(NOT run_rc EQUAL 0)
  # On Windows the log may well be empty, for the reason given above.
  file(READ "${dir}/run.err" log_tail)
  message(FATAL_ERROR
    "The batch run failed (exit code ${run_rc}), so when its files ran says "
    "nothing. Log:\n${log_tail}")
endif()

foreach(i RANGE 1 ${SHEETS})
  if(NOT EXISTS "${dir}/sheet${i}.done")
    message(FATAL_ERROR
      "sheet${i}.wxm was never evaluated: the run ended with files waiting.")
  endif()
endforeach()

set(starts)
if(EXISTS "${logfile}")
  file(STRINGS "${logfile}" starts REGEX "started")
endif()
list(LENGTH starts start_count)
if(NOT start_count EQUAL SHEETS)
  message(FATAL_ERROR
    "The run started ${start_count} Maxima process(es) for ${SHEETS} files. "
    "0 means the wrapper (${wrapper}) was never used.")
endif()

set(k 0)
foreach(line IN LISTS starts)
  math(EXPR k "${k} + 1")
  string(REGEX REPLACE "^started *([0-9]+).*$" "\\1" done_before "${line}")
  math(EXPR needed "${k} - ${JOBS}")
  if(done_before LESS needed)
    message(FATAL_ERROR
      "Maxima number ${k} started while only ${done_before} file(s) were "
      "done: more than ${JOBS} files ran at the same time, although --jobs "
      "was ${JOBS}. What each Maxima saw when it started:\n${starts}")
  endif()
endforeach()

message(STATUS
  "OK: ${SHEETS} files, at most ${JOBS} at a time. Done when each Maxima "
  "started: ${starts}")
