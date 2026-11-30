# -*- mode: CMake; cmake-tab-width: 4; -*-
#
# wxPdfDocument (https://github.com/wxMaxima-developers/wxpdfdoc, a fork of
# utelle/wxpdfdoc) is what the "Export to PDF" feature draws the worksheet
# with. The fork adds what a worksheet needs and upstream doesn't have yet:
# font fallback (Greek letters and maths symbols that the worksheet's text
# font lacks are taken from another installed font, as on screen), embedding
# every font, and tagged (accessible) PDF with MathML attached to formulas.
#
# It is a git submodule in thirdparty/wxpdfdoc, compiled into a static
# library here: wxpdfdoc's own build systems (autotools, premake, Visual
# Studio projects) can't be driven from a CMake build, and a system-wide
# wxPdfDocument would lack the fork's features.
#
# Sets WXM_USE_WXPDFDOC (ON if the library is built) and defines the target
# wxm_wxpdfdoc.

option(WXM_USE_WXPDFDOC "Build the PDF export (needs the thirdparty/wxpdfdoc git submodule)" ON)

set(WXM_WXPDFDOC_DIR "${CMAKE_SOURCE_DIR}/thirdparty/wxpdfdoc")
# Why there is no PDF export, if there is none: for the feature summary and,
# through BuildConfig.h, for Help > Troubleshooting.
set(WXM_WXPDFDOC_MISSING_REASON "")

if(WXM_USE_WXPDFDOC AND NOT EXISTS "${WXM_WXPDFDOC_DIR}/include/wx/pdfstructure.h")
    if(EXISTS "${WXM_WXPDFDOC_DIR}/include/wx/pdfdocument.h")
        set(WXM_WXPDFDOC_MISSING_REASON "thirdparty/wxpdfdoc is a wxPdfDocument without tagged PDF support, older than the version this wxMaxima expects. Run git submodule update in the source tree, or build from the wxmaxima-<version>.tar.xz attached to the release, which contains it.")
    else()
        set(WXM_WXPDFDOC_MISSING_REASON "The git submodule thirdparty/wxpdfdoc is not checked out (GitHub's own Source code archives never contain it). Run git submodule update --init in the source tree, or build from the wxmaxima-<version>.tar.xz attached to the release, which contains it.")
    endif()
    message(STATUS "PDF export disabled: ${WXM_WXPDFDOC_MISSING_REASON}")
    set(WXM_USE_WXPDFDOC OFF)
endif()

# wxGTK's wxPdfDocument (Linux, the BSDs, Cygwin) finds installed fonts (and
# fallback fonts) through fontconfig, the library Pango uses for the same
# purpose on screen. Other ports (MSW, macOS, Qt) don't use it.
if(WXM_USE_WXPDFDOC AND wxWidgets_DEFINITIONS MATCHES "__WXGTK__")
    find_package(PkgConfig QUIET)
    if(PKG_CONFIG_FOUND)
        pkg_check_modules(WXM_FONTCONFIG fontconfig)
    endif()
    if(NOT WXM_FONTCONFIG_FOUND)
        set(WXM_WXPDFDOC_MISSING_REASON "fontconfig was not found. Install libfontconfig-dev (or your distribution's equivalent).")
        message(STATUS "PDF export disabled: ${WXM_WXPDFDOC_MISSING_REASON}")
        set(WXM_USE_WXPDFDOC OFF)
    endif()
endif()

# Switched off by hand: say so too, so that the feature summary and Help >
# Troubleshooting (via BuildConfig.h) always have a reason to show.
if(NOT WXM_USE_WXPDFDOC AND NOT WXM_WXPDFDOC_MISSING_REASON)
    set(WXM_WXPDFDOC_MISSING_REASON "Disabled with WXM_USE_WXPDFDOC=OFF. Set it to ON to enable it.")
endif()

if(WXM_USE_WXPDFDOC)
    # The bundled brotli decompressor is written in C.
    enable_language(C)
    # The library target itself is defined in thirdparty/CMakeLists.txt, not
    # here: a target belongs to the directory whose CMakeLists.txt defines
    # it, and the PREfast job (msvc.yml) skips targets by that directory
    # (ignoredTargetPaths). Defined from this file, which the top-level
    # CMakeLists.txt includes, it counted as a top-level target, so PREfast
    # analysed all of wxPdfDocument and reported ~140 findings in it.
    add_subdirectory("${CMAKE_SOURCE_DIR}/thirdparty" "${CMAKE_BINARY_DIR}/thirdparty")
    message(STATUS "PDF export: using wxPdfDocument from ${WXM_WXPDFDOC_DIR}")
endif()
