# -*- mode: CMake; cmake-tab-width: 4; -*-

cmake_minimum_required(VERSION 3.16)

if (POLICY CMP0048)
    cmake_policy(SET CMP0048 NEW)
endif (POLICY CMP0048)

# Note: The VERSION in the project command should only contain digits and periods.
# I it used for Mac Info.plist and there this is a requirement.
project(wxMaxima
        DESCRIPTION "wxMaxima is a document based interface for the computer algebra system Maxima."
        HOMEPAGE_URL "https://wxmaxima-developers.github.io/wxmaxima/"
        VERSION 26.12.2
        LANGUAGES C CXX
       )

# Set default directory permissions to 0755 instead of inheriting a loose umask like 0775
set(CMAKE_INSTALL_DEFAULT_DIRECTORY_PERMISSIONS
    OWNER_READ OWNER_WRITE OWNER_EXECUTE
    GROUP_READ GROUP_EXECUTE
    WORLD_READ WORLD_EXECUTE
)


add_compile_options("$<$<C_COMPILER_ID:MSVC>:/utf-8>")
add_compile_options("$<$<CXX_COMPILER_ID:MSVC>:/utf-8>")

# define C++ macro DEBUG=1 if CMAKE_BUILD_TYPE=Debug
add_compile_definitions("DEBUG=$<CONFIG:Debug>")

# Set the locale to default C to prevent issues due to localization of commands.
# This is necessary as we call commands like "po4a --version"
set(ENV{LANG} C)

if(WIN32)
    enable_language(RC)
endif()

# if we build a "Release", do not add "-dev", otherwise do that.
if(CMAKE_BUILD_TYPE STREQUAL "Release")
        set(WXMAXIMA_VERSION ${PROJECT_VERSION})
else()
        set(WXMAXIMA_VERSION "${PROJECT_VERSION}-dev")
endif()

# Set a CACHE variable - make it overridable via command line.
set(CMAKE_CXX_STANDARD 20 CACHE STRING "The target C++ standard. wxMaxima requires C++20 or higher.")
if(CMAKE_CXX_STANDARD LESS 20)
    message(FATAL_ERROR "At least C++20 is required to build wxMaxima.")
endif()
set(MACOSX_BUNDLE_COPYRIGHT "GPL2+")
set(MACOSX_BUNDLE_BUNDLE_VERSION ${PROJECT_VERSION})
set(MACOSX_BUNDLE_BUNDLE_NAME "wxMaxima")
# set(MACOSX_BUNDLE_GUI_IDENTIFIER "wxMaxima")
##
# Options
#

option(WXM_DISABLE_WEBVIEW
    "Disable webview for https://trac.macports.org/ticket/62904" OFF)
option(WXM_DISABLE_QA
    "Disable wxWidgets qa for https://github.com/wxMaxima-developers/wxmaxima/issues/2064" OFF)
option(WXM_ENABLE_PRECOMPILED_HEADERS
    "Enable precompiled headers, which speeds compilation up by about a third." ON)
option(WXM_USE_CPPCHECK
    "Perform CPPCHECK during compilation." OFF)
option(WXM_UNIT_TESTS
    "Compile unit tests and enable the tests." OFF)
option(WXM_INTERPROCEDURAL_OPTIMIZATION
    "Enable interprocedural optimization (IPO/LTO)." OFF)
option(WXM_MAXIMA_DEMO_TESTS
    "Run Maxima demo files as test." OFF)
set(WXM_SANITIZE "" CACHE STRING
    "Comma-separated list of sanitizers to compile with, e.g. \"address,undefined\" (GCC/Clang only).")
option(WXM_FUZZ
    "Build the coverage-guided libFuzzer parser fuzz targets (requires a Clang compiler). See test/fuzz/." OFF)
option(WXM_BUNDLES_GNUPLOT
    "This build bundles its own gnuplot binary instead of relying on a separately installed one (e.g. the snap, which stages gnuplot via the maxima snap so it works under strict confinement). Appends gnuplot's own license notice to THIRD-PARTY-NOTICES.txt, since it is then being distributed, not merely recommended." OFF)
option(WXM_USE_AI_TOOLS
    "Allows to disable the AI integration sidebar." ON)
# Windows and macOS have always shipped the translations inside the program's
# own folder or app bundle, so for them compiling them in only changes where
# the same files sit. Linux distributions often handle translations as files
# of their own (Ubuntu moves them into language packs, for example), so there
# it is left to the packager; an AppImage or another self-contained build
# should turn it on. See src/EmbeddedTranslations.h.
if(WIN32 OR APPLE)
    set(WXM_EMBED_TRANSLATIONS_DEFAULT ON)
else()
    set(WXM_EMBED_TRANSLATIONS_DEFAULT OFF)
endif()
option(WXM_EMBED_TRANSLATIONS
    "Compile the translations into the binary instead of installing .mo files (needs gettext's msgfmt)."
    ${WXM_EMBED_TRANSLATIONS_DEFAULT})
# The same reasoning for the HTML manual. Its files are still installed to
# share/doc/wxmaxima, as documentation; wxMaxima itself then shows the
# compiled-in copy. See src/EmbeddedHelp.h.
option(WXM_EMBED_HELP
    "Compile the HTML manual into the binary; wxMaxima then shows that copy instead of searching for the installed one."
    ${WXM_EMBED_TRANSLATIONS_DEFAULT})

if(DEFINED MACOSX_VERSION_MIN)
    set(CMAKE_OSX_DEPLOYMENT_TARGET ${MACOSX_VERSION_MIN} CACHE STRING FORCE)
    unset(MACOSX_VERSION_MIN)
    unset(MACOSX_VERSION_MIN CACHE)
    message(WARNING "MACOSX_VERSION_MIN is deprecated. Use CMAKE_OSX_DEPLOYMENT_TARGET instead")
endif()
if(DEFINED USE_CPPCHECK)
    set(WXM_USE_CPPCHECK ${USE_CPPCHECK} FORCE)
    unset(USE_CPPCHECK)
    unset(USE_CPPCHECK CACHE)
    message(WARNING "USE_CPPCHECK is deprecated. Use WXM_USE_CPPCHECK instead")
endif()


##
# CMake Policies
#

# Better clang support
if(POLICY CMP0025)
cmake_policy(SET CMP0025 NEW)
endif()
# Avoid a warning by deciding which version of this policy we prefer.
if(POLICY CMP0066)
    cmake_policy(SET CMP0066 NEW)
endif()

##
# Compiler-Specific Tweaks
#

if(MSVC)
    # Turn off many warnings wxWidgets triggers on MSVC
    add_definitions(-D_CRT_SECURE_NO_WARNINGS)
    # Safely handle exceptions everywhere
    add_compile_options(/EHsc)
endif()

if(MSYS OR MINGW)
    add_compile_options(-Wa,-mbig-obj)
endif()

if(WXM_SANITIZE)
    if(MSVC)
        message(FATAL_ERROR "WXM_SANITIZE requires GCC or Clang.")
    endif()
    # Allow both "address,undefined" and the CMake list form "address;undefined"
    string(REPLACE ";" "," WXM_SANITIZE_FLAGS "${WXM_SANITIZE}")
    message(STATUS "Building with -fsanitize=${WXM_SANITIZE_FLAGS}")
    # -fno-omit-frame-pointer makes the sanitizer stack traces reliable
    add_compile_options(-fsanitize=${WXM_SANITIZE_FLAGS} -fno-omit-frame-pointer)
    add_link_options(-fsanitize=${WXM_SANITIZE_FLAGS})
endif()

# Exploit mitigations (stack protector, _FORTIFY_SOURCE, PIE, full RELRO)
include(${CMAKE_SOURCE_DIR}/cmake/WxmHardening.cmake)

##
# Environment Check
#

# Set a default build type if none was specified
if(NOT CMAKE_BUILD_TYPE AND NOT CMAKE_CONFIGURATION_TYPES)
    message(STATUS "Setting build type to 'Debug' as none was specified.")
    set(CMAKE_BUILD_TYPE Debug CACHE STRING "Choose the type of build." FORCE)
    set(CMAKE_INSTALL_DEBUG_LIBRARIES 1)
    # Set the possible values of build type for cmake-gui
    set_property(CACHE CMAKE_BUILD_TYPE PROPERTY STRINGS "Debug" "Release" "MinSizeRel" "RelWithDebInfo")
endif()

# Set the install configuration the same as the build type (for cpack)
if(NOT DEFINED CMAKE_INSTALL_CONFIG_NAME)
    set(CMAKE_INSTALL_CONFIG_NAME "${CMAKE_BUILD_TYPE}")
endif()

get_filename_component(srcdir "${CMAKE_SOURCE_DIR}" REALPATH)
get_filename_component(bindir "${CMAKE_BINARY_DIR}" REALPATH)
if("${srcdir}" STREQUAL "${bindir}")
    message(WARNING
        "In-source builds are strongly deprecated. "
        "Instead, build the project out-of source: Create a "
        "separate directory for the build *outside of the source folder*, and run "
        "cmake <path to the source dir> and build from there.")
endif()

##
# Dependencies/Packages
#

include(GNUInstallDirs)

message(STATUS "CMake version:                      ${CMAKE_VERSION}")
message(STATUS "CMake build type:                   ${CMAKE_BUILD_TYPE}")
message(STATUS "wxWidgets config:                   ${wxWidgets_CONFIGURATION}")
message(STATUS "Looking for wxWidgets in:           ${wxWidgets_ROOT_DIR}")
message(STATUS "Looking for wxWidgets libraries in: ${wxWidgets_LIB_DIR}")

# Autodetect optional wxWidgets components: some installations advertise
# webview or qa through wx-config although the library itself was never built
# (e.g. wxWidgets was compiled while webkit2gtk was missing), which would make
# the REQUIRED find_package below fail. Probe for each component quietly and
# fall back to building without it. An explicit -DWXM_DISABLE_WEBVIEW=ON /
# -DWXM_DISABLE_QA=ON skips the respective probe as before.
if(NOT WXM_DISABLE_WEBVIEW)
  find_package(wxWidgets 3 QUIET COMPONENTS webview)
  if(NOT wxWidgets_FOUND)
    message(STATUS "wxWidgets webview component is unusable on this system - "
        "building without it (as if WXM_DISABLE_WEBVIEW=ON)")
    set(WXM_DISABLE_WEBVIEW ON)
    # For the feature summary: not the packager's choice, so it can tell them
    # what to install instead of which option to drop.
    set(WXM_WEBVIEW_AUTODISABLED ON)
  endif()
  unset(wxWidgets_FOUND)
endif()
if(NOT WXM_DISABLE_QA)
  find_package(wxWidgets 3 QUIET COMPONENTS qa)
  if(NOT wxWidgets_FOUND)
    message(STATUS "wxWidgets qa component is unusable on this system - "
        "building without it (as if WXM_DISABLE_QA=ON)")
    set(WXM_DISABLE_QA ON)
  endif()
  unset(wxWidgets_FOUND)
endif()

# wxWidgets 3.2 is the oldest version wxMaxima supports: the last 3.0
# release (3.0.5) has a bug that leaves wxMaxima unable to get a working
# connection to Maxima (GH #2301), and no 3.0 bugfix release is in sight.
set(WXM_MIN_WXWIDGETS_VERSION 3.2)

# The package order below matters.
###
###  Incorrect order WILL BREAK Unix and MinGW STATIC BUILDS.
###
# The correct order is a topological sort based on the dependency graph
# here: https://docs.wxwidgets.org/3.2/page_libs.html
# The root dependency (base) must come last.
#
if(WXM_DISABLE_WEBVIEW)
  if(WXM_DISABLE_QA)
    find_package(wxWidgets ${WXM_MIN_WXWIDGETS_VERSION} REQUIRED richtext aui adv net html xml core base)
  else()
    find_package(wxWidgets ${WXM_MIN_WXWIDGETS_VERSION} REQUIRED richtext aui adv net qa html xml core base)
  endif()
else()
  if(WXM_DISABLE_QA)
    find_package(wxWidgets ${WXM_MIN_WXWIDGETS_VERSION} REQUIRED richtext aui adv webview net html xml core base)
  else()
    find_package(wxWidgets ${WXM_MIN_WXWIDGETS_VERSION} REQUIRED richtext aui adv webview net qa html xml core base)
  endif()
endif()
message(STATUS "Found wxWidgets: (found version \"${wxWidgets_VERSION_STRING}\")")
include(${wxWidgets_USE_FILE})
include(${CMAKE_SOURCE_DIR}/cmake/WxmFeatureSummary.cmake)

# A static Windows wxWidgets built with LunaSVG (USE_LUNASVG=1, which makes
# SVG plots possible, see SvgBitmap::RendersText()) needs its libwxlunasvg.a
# linked after wxcore. FindwxWidgets only knows the built-in libraries it
# always knew (png, tiff, jpeg, zlib, regex, expat), so add it ourselves.
if(WIN32 AND wxWidgets_USE_STATIC AND wxWidgets_LIB_DIR)
  find_library(WXM_WX_LUNASVG_LIBRARY NAMES wxlunasvg wxlunasvgd
    PATHS "${wxWidgets_LIB_DIR}" NO_DEFAULT_PATH)
  if(WXM_WX_LUNASVG_LIBRARY)
    message(STATUS "wxWidgets was built with LunaSVG: ${WXM_WX_LUNASVG_LIBRARY}")
    list(APPEND wxWidgets_LIBRARIES "${WXM_WX_LUNASVG_LIBRARY}")
  endif()
endif()

# Cygwin's GTK build of wxWidgets defines __GNUWIN32__ in its setup.h, so
# wx/platform.h includes wx/msw/gccpriv.h -- a header wxWidgets installs only
# for native Windows builds, and Cygwin's wx 3.2 packages don't contain. Every
# file including a wx header then fails with "wx/msw/gccpriv.h: No such file
# or directory" (the Cygwin CI job was red from the switch to wx 3.2 on).
# Supply a stand-in, after wx's own include directories, so a wxWidgets that
# does ship the header still uses its own.
if(CYGWIN)
  set(WXM_WX_HAS_GCCPRIV OFF)
  foreach(dir ${wxWidgets_INCLUDE_DIRS})
    if(EXISTS "${dir}/wx/msw/gccpriv.h")
      set(WXM_WX_HAS_GCCPRIV ON)
    endif()
  endforeach()
  if(NOT WXM_WX_HAS_GCCPRIV)
    message(STATUS "wxWidgets lacks wx/msw/gccpriv.h - using wxMaxima's stand-in")
    include_directories(AFTER SYSTEM "${CMAKE_SOURCE_DIR}/cmake/cygwin-wx-compat")
  endif()
endif()

# Only now: WxmPdfDoc.cmake adds thirdparty/ as a subdirectory, and a
# subdirectory takes the include directories and wxWidgets_LIBRARIES as they
# are when it is added. Included any earlier, wxPdfDocument missed the
# Cygwin stand-in above and every file of it failed to compile there.
include(${CMAKE_SOURCE_DIR}/cmake/WxmPdfDoc.cmake)
include(${CMAKE_SOURCE_DIR}/cmake/WxmEmbed.cmake)

# Compiling the translations in needs them compiled from the .po files first.
if(WXM_EMBED_TRANSLATIONS)
    find_package(Gettext)
    # The same condition locales/wxMaxima/CMakeLists.txt compiles them under.
    if(NOT (GETTEXT_FOUND AND GETTEXT_MSGFMT_EXECUTABLE AND GETTEXT_MSGMERGE_EXECUTABLE))
        message(WARNING "WXM_EMBED_TRANSLATIONS needs gettext (msgfmt and msgmerge), which was not found: this wxMaxima will have no translations.")
        set(WXM_EMBED_TRANSLATIONS OFF)
    endif()
endif()

# The AI tools (the AI chat sidebar, the AI connection monitor and their
# options tab) only work reliably from wxWidgets 3.3.4 on, so older versions
# build without them. This is done here rather than with wxCHECK_VERSION()
# in the sources because WXM_USE_AI_TOOLS decides three things at once: the
# #define in BuildConfig.h, which source files are compiled (src/) and which
# unit tests exist (test/unit_tests/). A plain variable, not the cache entry,
# is overridden, so the user's setting comes back into effect as soon as a
# new enough wxWidgets is found. An empty version string (a FindwxWidgets
# that could not tell) leaves the setting alone rather than guessing.
# WXM_AI_TOOLS_REQUESTED keeps what was asked for: the AiProvider unit test
# is plain JSON in and out, works with any wxWidgets, and would otherwise not
# be compiled by any CI job until one of them uses wxWidgets 3.3.4.
set(WXM_AI_TOOLS_MIN_WXWIDGETS_VERSION 3.3.4)
set(WXM_AI_TOOLS_REQUESTED ${WXM_USE_AI_TOOLS})
if(WXM_USE_AI_TOOLS AND wxWidgets_VERSION_STRING AND
    wxWidgets_VERSION_STRING VERSION_LESS WXM_AI_TOOLS_MIN_WXWIDGETS_VERSION)
  message(STATUS "wxWidgets ${wxWidgets_VERSION_STRING} is older than ${WXM_AI_TOOLS_MIN_WXWIDGETS_VERSION}: building without the AI tools.")
  set(WXM_USE_AI_TOOLS OFF)
endif()


# Get the git version, if available.
find_package(Git)
if(Git_FOUND)
    if(EXISTS "${CMAKE_SOURCE_DIR}/.git")
        execute_process(COMMAND ${GIT_EXECUTABLE} rev-parse --short HEAD
                        WORKING_DIRECTORY "${CMAKE_SOURCE_DIR}"
                        OUTPUT_VARIABLE WXMAXIMA_GIT_SHORT_HASH
                        OUTPUT_STRIP_TRAILING_WHITESPACE)
        message(STATUS "Building from git development tree, revision: ${WXMAXIMA_GIT_SHORT_HASH}")
    endif()
endif()



##
# Utility Functions
#


##
# Build Items
#

# Convert AUTHORS.md to a C++ include, which can be included in wxMaxima.cpp
file(WRITE "${CMAKE_BINARY_DIR}/contributors.h.tmp" "") # create an empty file
file(STRINGS AUTHORS.md AUTHORSLINES ENCODING UTF-8)
list(REMOVE_AT AUTHORSLINES 0 1) # remove main heading line.
    foreach(l ${AUTHORSLINES})
      if("${l}" STREQUAL "## Developers")
        set(AUTHORTYPE "AddDeveloper")
      elseif("${l}" STREQUAL "## Translators")
        set(AUTHORTYPE "AddTranslator")
      elseif("${l}" STREQUAL "## Artwork")
        set(AUTHORTYPE "AddArtist")
      elseif("${l}" STREQUAL "## The Manual")
        set(AUTHORTYPE "AddDocWriter")
      else()
        string(REPLACE "- " "" l2 "${l}")
        file(APPEND "${CMAKE_BINARY_DIR}/contributors.h.tmp" "info.${AUTHORTYPE}(wxT(\"${l2}\"));\n")
      endif()
    endforeach()
# write to a *.tmp file first and then 'copy_if_different' prevents rebuilding source files, if nothing (but a timestamp) changed.
execute_process(COMMAND ${CMAKE_COMMAND} -E copy_if_different "${CMAKE_BINARY_DIR}/contributors.h.tmp" "${CMAKE_BINARY_DIR}/contributors.h")

add_definitions(-DwxNO_UNSAFE_WXSTRING_CONV)

# WXM_PO4A_UPDATE_MANUAL_PO_POT_FILES used to make every configure rewrite the
# manual's .po/.pot files in the source tree. It is gone: a build never writes
# to the source tree now (see info/CMakeLists.txt), and the in-source update is
# the update-locale-manual-in-source target, run weekly by CI.
if(WXM_PO4A_UPDATE_MANUAL_PO_POT_FILES)
    message(WARNING "WXM_PO4A_UPDATE_MANUAL_PO_POT_FILES no longer exists. "
        "Build the update-locale-manual-in-source target to update the manual's translation files.")
endif()

add_subdirectory(src)
if(MSVC)
    # Tell MSVC not to generate its own manifest file.
    # Must be done after the target was created.
    set_property(TARGET wxmaxima APPEND PROPERTY LINK_FLAGS /MANIFEST:NO)
endif()

if(NOT CYGWIN)
    add_subdirectory(Doxygen)
endif()
add_subdirectory(data)
add_subdirectory(info)
add_subdirectory(locales)
add_subdirectory(art)
add_subdirectory(examples)

enable_testing()
add_subdirectory(test)

add_custom_target(dist COMMAND ${CMAKE_MAKE_PROGRAM} package_source)

install(FILES AUTHORS.md COPYING GPL.txt NEWS.md README README.md DESTINATION share/doc/wxmaxima)

# The fuzz object library (test/fuzz, built with -DWXM_FUZZ=ON) compiles the same
# sources as wxmaxima, so it needs the same bin2h-generated headers (icons,
# embedded examples, builtin_commands.h, ...). Those dependencies are added to
# wxmaxima across many CMakeLists; copy the full set here, after every
# subdirectory has been processed.
if(WXM_FUZZ AND TARGET wxmFuzzApp)
    get_target_property(wxm_gen_deps wxmaxima MANUALLY_ADDED_DEPENDENCIES)
    if(wxm_gen_deps)
        add_dependencies(wxmFuzzApp ${wxm_gen_deps})
    endif()
endif()

# wxm_app (src/CMakeLists.txt), the program's objects that wxmaxima and the
# unit tests link, compiles the same sources and needs the same bin2h-generated
# headers -- and so does the separate unit-test copy an IPO build makes.
# wxmTestApp is otherwise only another name for wxm_app, and an alias can't be
# given dependencies. The archives wxm_embed_file() compiles into wxmaxima
# alone are left out, so that compiling the sources doesn't wait for them.
get_target_property(wxm_gen_deps wxmaxima MANUALLY_ADDED_DEPENDENCIES)
if(wxm_gen_deps)
    list(REMOVE_ITEM wxm_gen_deps wxm_translations_zip wxm_manual_zip)
endif()
if(wxm_gen_deps)
    add_dependencies(wxm_app ${wxm_gen_deps})
    if(WXM_UNIT_TESTS AND TARGET wxmTestApp)
        get_target_property(wxm_testapp_aliased wxmTestApp ALIASED_TARGET)
        if(NOT wxm_testapp_aliased)
            add_dependencies(wxmTestApp ${wxm_gen_deps})
        endif()
    endif()
endif()

# Last, so that it is what the packager sees: which optional features this
# build has, and why the missing ones are missing.
wxm_feature_summary()
