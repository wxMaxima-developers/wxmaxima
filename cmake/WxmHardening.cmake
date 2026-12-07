# Exploit mitigations for the wxMaxima binaries (WXM_HARDENING).
#
# wxMaxima parses files and clipboard data other people wrote, so a memory
# error in it, or in a library it uses, may be reachable by an attacker. These
# flags don't fix such a bug; they make it much harder to turn one into code
# execution: stack canaries, checked libc calls (_FORTIFY_SOURCE), stack-clash
# probes, control-flow protection on x86, a position-independent executable
# and a read-only relocation table.
#
# Only for ELF platforms (Linux, the BSDs). The others already have what
# matters by default: MSVC builds with /GS, /DYNAMICBASE and /NXCOMPAT, Apple's
# clang makes stack-protected PIE binaries, and MinGW's stack protector and
# _FORTIFY_SOURCE need libssp, which not every MinGW toolchain links by itself.
#
# Most Linux distributions add the same flags through their own packaging
# (dpkg-buildflags, rpm's %optflags); this gives a self-built wxMaxima and the
# AppImage/tarball builds the same protection. A flag the compiler doesn't
# know is left out rather than failing the configure.
#
# Not combined with WXM_SANITIZE or WXM_FUZZ: the sanitizers bring their own,
# stricter checks, and _FORTIFY_SOURCE's checked libc wrappers hide calls from
# ASan's interceptors.

option(WXM_HARDENING
    "Compile with exploit mitigations (stack protector, _FORTIFY_SOURCE, full RELRO, PIE) on ELF platforms." ON)

set(WXM_HARDENING_FLAGS "")
if(WXM_HARDENING AND UNIX AND NOT APPLE AND NOT CYGWIN AND NOT WXM_SANITIZE AND NOT WXM_FUZZ
        AND (CMAKE_CXX_COMPILER_ID STREQUAL "GNU" OR CMAKE_CXX_COMPILER_ID MATCHES "Clang"))
    include(CheckCXXCompilerFlag)
    include(CheckCXXSourceCompiles)
    include(CheckPIESupported)

    foreach(flag -fstack-protector-strong -fstack-clash-protection)
        string(MAKE_C_IDENTIFIER "WXM_HAVE${flag}" var)
        check_cxx_compiler_flag(${flag} ${var})
        if(${var})
            add_compile_options(${flag})
            list(APPEND WXM_HARDENING_FLAGS ${flag})
        endif()
    endforeach()

    # Control-flow enforcement (Intel CET / AMD shadow stacks) exists on x86 only.
    if(CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|AMD64|amd64|i[3-6]86)$")
        check_cxx_compiler_flag(-fcf-protection=full WXM_HAVE_fcf_protection)
        if(WXM_HAVE_fcf_protection)
            add_compile_options(-fcf-protection=full)
            list(APPEND WXM_HARDENING_FLAGS -fcf-protection=full)
        endif()
    endif()

    # _FORTIFY_SOURCE does nothing without optimisation, and glibc warns about
    # that (an error under -Werror), so a Debug build goes without. Level 3
    # (glibc 2.34+, GCC 12+) also checks sizes known only at run time; older
    # glibc treats it as level 2. -U first: a distribution's own flags may
    # already define a lower level, and redefining a macro is a warning.
    add_compile_options(
        "$<$<OR:$<CONFIG:Release>,$<CONFIG:RelWithDebInfo>,$<CONFIG:MinSizeRel>>:-U_FORTIFY_SOURCE;-D_FORTIFY_SOURCE=3>")
    list(APPEND WXM_HARDENING_FLAGS "-D_FORTIFY_SOURCE=3 (optimised builds)")

    # A position-independent executable lets ASLR move the program itself,
    # not only its libraries. CMP0083 (NEW since cmake_minimum_required 3.14)
    # makes CMake pass -pie when linking.
    check_pie_supported(OUTPUT_VARIABLE WXM_PIE_MESSAGE LANGUAGES CXX)
    if(CMAKE_CXX_LINK_PIE_SUPPORTED)
        set(CMAKE_POSITION_INDEPENDENT_CODE ON)
        list(APPEND WXM_HARDENING_FLAGS -pie)
    endif()

    # Full RELRO: resolve every symbol at startup and make the GOT read-only,
    # so a write through a bad pointer can't redirect a library call.
    set(CMAKE_REQUIRED_LINK_OPTIONS "-Wl,-z,relro;-Wl,-z,now;-Wl,-z,noexecstack")
    check_cxx_source_compiles("int main() { return 0; }" WXM_HAVE_LINKER_RELRO_NOW)
    unset(CMAKE_REQUIRED_LINK_OPTIONS)
    if(WXM_HAVE_LINKER_RELRO_NOW)
        add_link_options(-Wl,-z,relro -Wl,-z,now -Wl,-z,noexecstack)
        list(APPEND WXM_HARDENING_FLAGS "-z relro -z now -z noexecstack")
    endif()

    list(JOIN WXM_HARDENING_FLAGS ", " _wxm_hardening_list)
    message(STATUS "Hardening: ${_wxm_hardening_list}")
    unset(_wxm_hardening_list)
endif()
