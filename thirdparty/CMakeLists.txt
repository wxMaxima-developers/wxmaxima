# -*- mode: CMake; cmake-tab-width: 4; -*-
#
# Third-party code compiled into wxMaxima. Added by cmake/WxmPdfDoc.cmake
# (only when the PDF export is built), which decides whether it is and sets
# WXM_WXPDFDOC_DIR and the fontconfig variables used here.
#
# The targets are defined here rather than in cmake/WxmPdfDoc.cmake so that
# their source directory is thirdparty/: the PREfast job (msvc.yml) leaves
# out the targets below that directory, and so must every analyser told to
# skip thirdparty.

set(WXM_WXPDFDOC_SOURCES
    pdfannotation.cpp pdfcffdecoder.cpp pdfcffindex.cpp pdfcolour.cpp
    pdfdc.cpp pdfdecode.cpp pdfdocument.cpp pdfencoding.cpp pdfencrypt.cpp
    pdffont.cpp pdffontdata.cpp pdffontdatacore.cpp
    pdffontdataopentype.cpp pdffontdatatruetype.cpp pdffontdatatype0.cpp
    pdffontdatatype1.cpp pdffontdescription.cpp pdffontdetails.cpp
    pdffontextended.cpp pdffontmanager.cpp pdffontparser.cpp
    pdffontparsertruetype.cpp pdffontparsertype1.cpp pdffontsubsetcff.cpp
    pdffontsubsettruetype.cpp pdffontvolt.cpp pdfform.cpp pdfgc.cpp
    pdfgradient.cpp pdfgraphics.cpp pdfgridctrl.cpp pdfimage.cpp
    pdfkernel.cpp pdflayer.cpp pdflistctrl.cpp pdfobjects.cpp pdfocg.cpp
    pdfparser.cpp pdfpattern.cpp pdfprint.cpp pdfrijndael.cpp
    pdfstructure.cpp pdftemplate.cpp pdfutility.cpp pdfxml.cpp
    crypto/random.cpp crypto/saslprep.cpp crypto/sha256.cpp
    crypto/sha384.cpp crypto/sha512.cpp crypto/unicode_norm.cpp
    woff/woff2converter.cpp woff/woffconverter.cpp)
# Left out (and not vendored): pdfbarcode.cpp and pdfbarcodezint.cpp,
# which need the zint barcode library and nothing else uses. A file
# added here has to be copied by thirdparty/update-wxpdfdoc.sh, too.
list(TRANSFORM WXM_WXPDFDOC_SOURCES PREPEND "${WXM_WXPDFDOC_DIR}/src/")
# The WOFF2 decoder (and the brotli decompressor it needs) is bundled
# with wxpdfdoc.
set(WXM_WOFF2_SOURCES
    src/woff2_dec.cc src/woff2_common.cc src/woff2_out.cc
    src/table_tags.cc src/variable_length.cc
    brotli/dec/bit_reader.c brotli/dec/decode.c brotli/dec/huffman.c
    brotli/dec/state.c brotli/common/constants.c brotli/common/context.c
    brotli/common/dictionary.c brotli/common/platform.c
    brotli/common/shared_dictionary.c brotli/common/transform.c)
list(TRANSFORM WXM_WOFF2_SOURCES PREPEND "${WXM_WXPDFDOC_DIR}/thirdparty/woff2/")

add_library(wxm_wxpdfdoc STATIC ${WXM_WXPDFDOC_SOURCES} ${WXM_WOFF2_SOURCES})
target_include_directories(wxm_wxpdfdoc SYSTEM PUBLIC "${WXM_WXPDFDOC_DIR}/include")
target_include_directories(wxm_wxpdfdoc PRIVATE
    "${WXM_WXPDFDOC_DIR}/src"
    "${WXM_WXPDFDOC_DIR}/thirdparty/woff2/include"
    "${WXM_WXPDFDOC_DIR}/thirdparty/woff2/src"
    "${WXM_WXPDFDOC_DIR}/thirdparty/woff2/brotli/include")
# A static library: WXMAKINGLIB/WXUSINGLIB keep pdfdocdef.h from adding
# dllimport/dllexport on Windows.
target_compile_definitions(wxm_wxpdfdoc PRIVATE WXMAKINGLIB_PDFDOC)
target_compile_definitions(wxm_wxpdfdoc INTERFACE WXUSINGLIB_PDFDOC)
# Third-party code: build it as its authors do. Our CI compiles with
# -Werror -Wpedantic, which is for our own code, and the library's
# warnings are not ours to fix here.
target_compile_options(wxm_wxpdfdoc PRIVATE
    $<$<OR:$<CXX_COMPILER_ID:GNU>,$<CXX_COMPILER_ID:Clang>,$<CXX_COMPILER_ID:AppleClang>>:-w -Wno-error>
    $<$<CXX_COMPILER_ID:MSVC>:/W0>)
# Neither a unity build nor our precompiled header fits code that
# wasn't written for them (anonymous namespaces and static helpers of
# the same name in different files).
set_target_properties(wxm_wxpdfdoc PROPERTIES
    UNITY_BUILD OFF
    POSITION_INDEPENDENT_CODE ON)
target_link_libraries(wxm_wxpdfdoc PUBLIC ${wxWidgets_LIBRARIES})
if(WXM_FONTCONFIG_FOUND)
    # Not the imported PkgConfig:: target: where pkg-config reports
    # /usr/include as fontconfig's include directory (Cygwin), the target
    # passes it as -isystem, which breaks the C++ library's
    # #include_next <stdlib.h>.
    set(WXM_FONTCONFIG_INCLUDES ${WXM_FONTCONFIG_INCLUDE_DIRS})
    list(REMOVE_ITEM WXM_FONTCONFIG_INCLUDES /usr/include /usr/local/include)
    if(WXM_FONTCONFIG_INCLUDES)
        target_include_directories(wxm_wxpdfdoc PRIVATE ${WXM_FONTCONFIG_INCLUDES})
    endif()
    target_link_libraries(wxm_wxpdfdoc PUBLIC ${WXM_FONTCONFIG_LINK_LIBRARIES})
endif()
if(APPLE)
    # Random numbers for the encryption code
    target_link_libraries(wxm_wxpdfdoc PUBLIC "-framework Security")
endif()
if(WIN32)
    target_link_libraries(wxm_wxpdfdoc PUBLIC gdi32)
endif()
