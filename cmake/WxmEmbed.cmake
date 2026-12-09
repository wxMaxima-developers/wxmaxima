# -*- mode: CMake; cmake-tab-width: 4; -*-
#
# Compiles a file into the wxMaxima binary.
#
# Data that is compiled in can't be swapped for something else by whoever can
# write to some directory wxMaxima searches, can't go missing because a
# packager put it somewhere unexpected, and is only paged in from the binary
# when it is read.
#
# The older way of doing this is cmake-bin2h, which turns a file into a C
# array in a header. That is fine for a few kilobytes, but the CMake script
# that writes the array and the compiler that parses it both get slow for
# megabytes. So this picks the cheapest of three ways the compiler offers:
#
#  - #embed (C23; GCC >= 15 and Clang >= 19 accept it in C++20 mode as an
#    extension). The compiler copies the file in itself. Used whenever
#    __has_embed says it works, so nothing here has to know which compiler
#    versions have it.
#  - The assembler's .incbin, with any GCC or Clang that lacks #embed: the
#    assembler copies the file straight into the object file.
#  - A generated array, for MSVC, which has neither (and no inline assembler
#    on 64-bit). Written by WxmEmbedGenerate.cmake.
#
# WXM_EMBED_METHOD overrides the choice ("auto" = the first two, chosen by the
# preprocessor; "array" = always the array), and so does wxm_embed_file()'s
# METHOD argument for one file: the unit test test_EmbeddedResource embeds its
# fixture both ways, so that every compiler checks the array path, too.
#
# A file embedded under the symbol <name> is available as
#
#   extern "C" const unsigned char wxm_embedded_<name>[];   // + a NUL byte
#   extern "C" const std::size_t wxm_embedded_<name>_size;  // without it
#
# which WXM_DECLARE_EMBEDDED(<name>) in src/EmbeddedData.h declares.

set(WXM_EMBED_METHOD "array" CACHE STRING
    "How to compile data files into the binary: auto (#embed or .incbin, whichever the compiler has) or array (a generated C array)")
set_property(CACHE WXM_EMBED_METHOD PROPERTY STRINGS auto array)

if(MSVC)
    set(WXM_EMBED_EFFECTIVE_METHOD array)
else()
    set(WXM_EMBED_EFFECTIVE_METHOD ${WXM_EMBED_METHOD})
endif()

set(WXM_EMBED_GENERATOR "${CMAKE_CURRENT_LIST_DIR}/WxmEmbedGenerate.cmake")

# wxm_embed_file(<target> <name> <file> [METHOD auto|array] [AFTER <target>...])
#
# Call it in the directory that defines <target>, and give each call a name
# of its own: the generated source is build/embedded/wxm_embedded_<name>.cpp.
#
# Adds a source file to <target> that holds the contents of <file> under the
# symbol wxm_embedded_<name>. <file> may be something the build produces;
# name the target that produces it with AFTER, so that it is made first. The
# target may be one that is only defined later, in another directory.
function(wxm_embed_file target name file)
    cmake_parse_arguments(EMBED "" "METHOD" "AFTER" ${ARGN})
    set(method ${WXM_EMBED_EFFECTIVE_METHOD})
    if(EMBED_METHOD)
        set(method ${EMBED_METHOD})
    endif()
    if(NOT name MATCHES "^[A-Za-z_][A-Za-z0-9_]*$")
        message(FATAL_ERROR "wxm_embed_file: ${name} is not a valid C identifier")
    endif()
    # The file name ends up between quotes in the generated source (#embed,
    # .incbin): keep characters out that would need escaping there.
    if(file MATCHES "[\"\\\\]")
        message(FATAL_ERROR "wxm_embed_file: the path ${file} contains a quote or a backslash")
    endif()
    set(outdir "${CMAKE_BINARY_DIR}/embedded")
    set(source "${outdir}/wxm_embedded_${name}.cpp")
    add_custom_command(
        OUTPUT "${source}" "${outdir}/wxm_embedded_${name}.h"
        COMMAND ${CMAKE_COMMAND}
            "-DINPUT=${file}"
            "-DNAME=${name}"
            "-DOUTDIR=${outdir}"
            "-DMETHOD=${method}"
            -P "${WXM_EMBED_GENERATOR}"
        DEPENDS "${file}" "${WXM_EMBED_GENERATOR}"
        COMMENT "Embedding ${file}"
        VERBATIM)
    # The rule above is part of <target>, since the generated source is one
    # of its sources. A file made in another directory can't be named as a
    # dependency of it there, though: <target> has to wait for the target
    # that makes it.
    if(EMBED_AFTER)
        add_dependencies(${target} ${EMBED_AFTER})
    endif()
    # Megabytes of data: keep them out of the unity batches and out of the
    # precompiled header, which they don't need.
    set_source_files_properties("${source}" PROPERTIES
        GENERATED TRUE
        SKIP_UNITY_BUILD_INCLUSION ON
        SKIP_PRECOMPILE_HEADERS ON)
    target_sources(${target} PRIVATE "${source}")
endfunction()
