# Installs the build into an empty DESTDIR and fails
#  - on any symlink there whose target was not installed, and
#  - on anything installed outside the prefix given to "cmake --install
#    --prefix": an install(CODE ...) that pastes ${CMAKE_INSTALL_PREFIX} in
#    at configure time instead of reading it at install time writes into the
#    configured prefix, which a packager overriding it never notices, and
#  - if the English manual's wxmaxima-en.<format> name is missing.
#
# Arguments: -DBUILD_DIR=<top build directory> -DSTAGING_DIR=<scratch directory>

# A prefix no build is configured with, so that files written into the
# configured one stand out.
set(prefix "/wxm-install-prefix-check")

file(REMOVE_RECURSE "${STAGING_DIR}")
execute_process(
    COMMAND "${CMAKE_COMMAND}" -E env "DESTDIR=${STAGING_DIR}"
            "${CMAKE_COMMAND}" --install "${BUILD_DIR}" --prefix "${prefix}"
    RESULT_VARIABLE install_result
    OUTPUT_QUIET)
if(NOT install_result EQUAL 0)
    message(FATAL_ERROR "Installing ${BUILD_DIR} into ${STAGING_DIR} failed: ${install_result}")
endif()

file(GLOB_RECURSE installed LIST_DIRECTORIES true "${STAGING_DIR}/*")
set(dangling "")
set(outside "")
foreach(path IN LISTS installed)
    if(IS_SYMLINK "${path}" AND NOT EXISTS "${path}")
        file(READ_SYMLINK "${path}" target)
        list(APPEND dangling "${path} -> ${target}")
    endif()
    # Directories leading down to the prefix are fine, so only files and
    # links count.
    string(FIND "${path}" "${STAGING_DIR}${prefix}/" where)
    if(NOT where EQUAL 0
       AND (IS_SYMLINK "${path}" OR NOT IS_DIRECTORY "${path}"))
        list(APPEND outside "${path}")
    endif()
endforeach()
# Every format of the English manual that was installed is also installed
# as wxmaxima-en.<format> (GH #2275). Checked by name because an
# install(CODE ...) creating it in the configured prefix rather than the
# given one fails silently when that directory doesn't exist, and so leaves
# nothing behind for the check above to find.
set(missing "")
set(docdir "${STAGING_DIR}${prefix}/share/doc/wxmaxima")
foreach(format html pdf epub)
    if(EXISTS "${docdir}/wxmaxima.${format}" AND NOT EXISTS "${docdir}/wxmaxima-en.${format}")
        list(APPEND missing "wxmaxima-en.${format}")
    endif()
endforeach()
file(REMOVE_RECURSE "${STAGING_DIR}")

set(errors "")
if(dangling)
    list(JOIN dangling "\n  " dangling_text)
    string(APPEND errors "Installed symlinks whose target was not installed:\n  ${dangling_text}\n")
endif()
if(outside)
    list(JOIN outside "\n  " outside_text)
    string(APPEND errors "Installed outside the prefix given to cmake --install --prefix:\n  ${outside_text}\n")
endif()
if(missing)
    list(JOIN missing ", " missing_text)
    string(APPEND errors "Installed next to the English manual without its other name: ${missing_text}\n")
endif()
if(errors)
    message(FATAL_ERROR "${errors}")
endif()
