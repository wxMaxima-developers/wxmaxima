# -*- mode: CMake; cmake-tab-width: 4; -*-
#
# Packs the HTML manual into one zip archive, which src/CMakeLists.txt
# compiles into wxmaxima (WXM_EMBED_HELP, see src/EmbeddedHelp.h). Run at
# build time, in script mode, once the manual has been made:
#
#   cmake -DSOURCE_DIR=<info/ in the sources> -DBINARY_DIR=<info/ in the build>
#         -DLANGUAGES=<lang>,<lang>,... -DOUTPUT=<zip file> -P PackManual.cmake
#
# It holds what "make install" puts into share/doc/wxmaxima, laid out the
# same way: the manuals (wxmaxima.html, wxmaxima.<lang>.html), their style
# sheet and pictures, and <lang>/*.png for each language in LANGUAGES that
# has screenshots of its own. A manual this build made from the Markdown
# wins over the committed copy of it, which a build without pandoc or po4a
# ships instead.

foreach(var SOURCE_DIR BINARY_DIR OUTPUT)
    if(NOT DEFINED ${var})
        message(FATAL_ERROR "PackManual.cmake needs -D${var}=...")
    endif()
endforeach()
string(REPLACE "," ";" LANGUAGES "${LANGUAGES}")

get_filename_component(stage "${OUTPUT}" DIRECTORY)
set(stage "${stage}/manual_staging")
# Emptied each time, so that nothing from an earlier build lingers.
file(REMOVE_RECURSE "${stage}")
file(MAKE_DIRECTORY "${stage}")

file(GLOB committed_html "${SOURCE_DIR}/wxmaxima*.html")
file(GLOB built_html "${BINARY_DIR}/wxmaxima*.html")
file(GLOB pictures "${SOURCE_DIR}/*.png")
set(files ${committed_html} ${built_html} ${pictures}
    "${SOURCE_DIR}/wxmaxima.svg" "${BINARY_DIR}/wxmaxima.css")
foreach(file ${files})
    if(EXISTS "${file}")
        file(COPY "${file}" DESTINATION "${stage}")
    endif()
endforeach()
foreach(lang ${LANGUAGES})
    file(GLOB localised "${SOURCE_DIR}/${lang}/*.png")
    if(localised)
        file(COPY ${localised} DESTINATION "${stage}/${lang}")
    endif()
endforeach()

# A sorted list and a fixed time stamp: the same manual gives the same
# archive, and thereby the same binary.
file(GLOB_RECURSE members RELATIVE "${stage}" "${stage}/*")
list(SORT members)
if(NOT members)
    message(FATAL_ERROR "PackManual.cmake: found no manual to pack in ${SOURCE_DIR} or ${BINARY_DIR}")
endif()
execute_process(
    COMMAND ${CMAKE_COMMAND} -E tar cf "${OUTPUT}" --format=zip
        "--mtime=2000-01-01 00:00:00 UTC" -- ${members}
    WORKING_DIRECTORY "${stage}"
    RESULT_VARIABLE result)
if(NOT result EQUAL 0)
    message(FATAL_ERROR "PackManual.cmake: packing the manual failed (${result})")
endif()
