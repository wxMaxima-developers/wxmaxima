# Installs the build into an empty DESTDIR and fails on any symlink there
# whose target was not installed.
#
# Arguments: -DBUILD_DIR=<top build directory> -DSTAGING_DIR=<scratch directory>

file(REMOVE_RECURSE "${STAGING_DIR}")
execute_process(
    COMMAND "${CMAKE_COMMAND}" -E env "DESTDIR=${STAGING_DIR}"
            "${CMAKE_COMMAND}" --install "${BUILD_DIR}"
    RESULT_VARIABLE install_result
    OUTPUT_QUIET)
if(NOT install_result EQUAL 0)
    message(FATAL_ERROR "Installing ${BUILD_DIR} into ${STAGING_DIR} failed: ${install_result}")
endif()

file(GLOB_RECURSE installed LIST_DIRECTORIES true "${STAGING_DIR}/*")
set(dangling "")
foreach(path IN LISTS installed)
    if(IS_SYMLINK "${path}" AND NOT EXISTS "${path}")
        file(READ_SYMLINK "${path}" target)
        list(APPEND dangling "${path} -> ${target}")
    endif()
endforeach()
file(REMOVE_RECURSE "${STAGING_DIR}")

if(dangling)
    list(JOIN dangling "\n  " dangling_text)
    message(FATAL_ERROR "Installed symlinks whose target was not installed:\n  ${dangling_text}")
endif()
