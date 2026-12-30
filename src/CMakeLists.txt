# -*- mode: CMake; cmake-tab-width: 4; -*-

configure_file(${CMAKE_CURRENT_SOURCE_DIR}/Info.plist.in ${CMAKE_CURRENT_BINARY_DIR}/Info.plist)


find_package(Threads REQUIRED)

set(CELL_SOURCE_FILES
    AbsCell.cpp
    AtCell.cpp
    BoxCell.cpp
    NamedBoxCell.cpp
    Cell.cpp
    CellList.cpp
    CellPtr.cpp
    ConjugateCell.cpp
    DiffCell.cpp
    DigitCell.cpp
    EditorCell.cpp
    ExptCell.cpp
    FracCell.cpp
    FunCell.cpp
    GroupCell.cpp
    ImgCell.cpp
    ImgCellBase.cpp
    IntCell.cpp
    IntervalCell.cpp
    LabelCell.cpp
    LimitCell.cpp
    ListCell.cpp
    LongNumberCell.cpp
    MatrCell.cpp
    DrawListLines.cpp
    ParenCell.cpp
    SetCell.cpp
    AnimationCell.cpp
    SqrtCell.cpp
    SubCell.cpp
    SubSupCell.cpp
    SumCell.cpp
    TextCell.cpp
    ProductCell.cpp
    VisiblyInvalidCell.cpp
    AttachmentCell.cpp
    FontAttribs.cpp
    TextStyle.cpp
    TextFormat.cpp
    FontVariantCache.cpp
)
list(TRANSFORM CELL_SOURCE_FILES PREPEND cells/)

set(WIZARD_SOURCE_FILES
    ActualValuesStorageWiz.cpp
    BC2Wiz.cpp
    CsvWiz.cpp
    DrawWiz.cpp
    Gen1Wiz.cpp
    Gen2Wiz.cpp
    Gen3Wiz.cpp
    Gen4Wiz.cpp
    Gen5Wiz.cpp
    GenWizPanel.cpp
    ScrollingGenWizPanel.cpp
    GenWiz.cpp
    IntegrateWiz.cpp
    LimitWiz.cpp
    ListSortWiz.cpp
    MatWiz.cpp
    MaximaArguments.cpp
    Plot2dWiz.cpp
    Plot3dWiz.cpp
    PlotFormatWiz.cpp
    SeriesWiz.cpp
    SubstituteWiz.cpp
    SumWiz.cpp
    SystemWiz.cpp
    WizardCatalog.cpp
    WizardHelp.cpp
    WizardHelpKeywords.cpp
)
list(TRANSFORM WIZARD_SOURCE_FILES PREPEND wizards/)

set(SIDEBAR_SOURCE_FILES
    GreekSidebar.cpp
    CharButton.cpp
    UnicodeSidebar.cpp
    SymbolsSidebar.cpp
    History.cpp
    TableOfContents.cpp
    VariablesPane.cpp
    XmlInspector.cpp
    ButtonWrapSizer.cpp
    StatSidebar.cpp
    DrawSidebar.cpp
    MathSidebar.cpp
    FormatSidebar.cpp
    RegexCtrl.cpp
    HelpBrowser.cpp
    PerformanceSidebar.cpp
    AttachmentsSidebar.cpp
)
list(TRANSFORM SIDEBAR_SOURCE_FILES PREPEND sidebars/)

set(GRAPHICAL_IO_SOURCE_FILES
    BitmapOut.cpp
    EMFout.cpp
    OutCommon.cpp
    PageBreaks.cpp
    PageSettings.cpp
    PDFout.cpp
    PdfExport.cpp
    Printout.cpp
    SVGout.cpp
)
list(TRANSFORM GRAPHICAL_IO_SOURCE_FILES PREPEND graphical_io/)

set(MCP_SOURCE_FILES
    McpRequestGuard.cpp
    McpServer.cpp
    McpTools.cpp
)
list(TRANSFORM MCP_SOURCE_FILES PREPEND mcp/)

set(AI_SOURCE_FILES
    sidebars/AiChatSidebar.cpp
    sidebars/AiConnectionMonitor.cpp
    ai/AiProvider.cpp
)

set(DIALOG_SOURCE_FILES
    AboutDialog.cpp
    AdaptiveSplitter.cpp
    ChangeLogDialog.cpp
    FindReplaceDialog.cpp
    FindReplacePane.cpp
    LicenseDialog.cpp
    LoggingMessageDialog.cpp
    MaxSizeChooser.cpp
    PageSettingsPanel.cpp
    ResolutionChooser.cpp
    TipOfTheDay.cpp
    ConfigDialogue.cpp
    ToolBarSectionsPanel.cpp
    MaximaNotStartingDialog.cpp
    BinaryNameCtrl.cpp
    DiffFrame.cpp
    DiffScrollSync.cpp
    MatrixViewer.cpp
    PlotViewer.cpp
    TroubleshootingDialog.cpp
    SymbolShortcutDialog.cpp
    SymbolShortcutsPanel.cpp
    MenuShortcutsPanel.cpp
    WorksheetPreview.cpp
)
list(TRANSFORM DIALOG_SOURCE_FILES PREPEND dialogs/)

set(SOURCE_FILES
    ArtProvider.cpp
    Autocomplete.cpp
    AutocompletePopup.cpp
    BTextCtrl.cpp
    CellPointers.cpp
    CommandLinePrescan.cpp
    CompositeDataObject.cpp
    Configuration.cpp
    Styles.cpp
    DiffAlgorithm.cpp
    Dirstructure.cpp
    EmbeddedArchive.cpp
    EmbeddedHelp.cpp
    EmbeddedTranslations.cpp
    BackgroundQueue.cpp
    Bidi.cpp
    EvaluationQueue.cpp
    EventIDs.cpp
    MaximaSkill.cpp
    CommandLine.cpp
    FileOpenKind.cpp
    GnuplotProgram.cpp
    FontRenderabilityCache.cpp
    TextExtentCache.cpp
    AttachmentSource.cpp
    Image.cpp
    MainMenuBar.cpp
    MarkDown.cpp
    MathParser.cpp
    Maxima.cpp
    MaximaIPC.cpp
    MaximaCommandMenus.cpp
    MaximaResponseReader.cpp
    MaximaItemQueue.cpp
    MaximaProcessManager.cpp
    MaximaEvaluator.cpp
    MaximaFileIO.cpp
    MaximaOutputAppender.cpp
    WorksheetSession.cpp
    SessionWindowProxy.cpp
    LdbSupport.cpp
    WxMaximaManualAnchors.cpp
    MaximaProtocol.cpp
    MaximaMenuSync.cpp
    MaximaTokenizer.cpp
    UnicodeOperators.cpp
    MaximaManual.cpp
    MaximaVariableUpdates.cpp
    Notification.cpp
    RecentDocuments.cpp
    RegexSearch.cpp
    Screenshot.cpp
    Apng.cpp
    ApngReader.cpp
    ScreenshotRecorder.cpp
    StatusBar.cpp
    StartupTimes.cpp
    SocketLatency.cpp
    StringUtils.cpp
    SvgBitmap.cpp
    SvgSize.cpp
    SymbolShortcuts.cpp
    MenuShortcuts.cpp
    UiLanguages.cpp
    UnicodeNames.cpp
    SvgPanel.cpp
    SyntaxErrorLocation.cpp
    MaximaToFriCAS.cpp
    MathImport.cpp
    TextBreaks.cpp
    TypstMarkup.cpp
    GnuplotPdf.cpp
    ToolBar.cpp
    ToolBarSections.cpp
    TrayIcon.cpp
    UrlDetection.cpp
    CodeIndentation.cpp
    worksheet/MatrixScrollbars.cpp
    worksheet/OutputNavigation.cpp
    worksheet/OutputTextSelection.cpp
    ClipboardText.cpp
    worksheet/ClipboardContents.cpp
    worksheet/Worksheet.cpp
    worksheet/WorksheetContextMenu.cpp
    worksheet/WorksheetDocument.cpp
    worksheet/WorksheetEvalQueue.cpp
    worksheet/WorksheetExport.cpp
    worksheet/WorksheetLayout.cpp
    worksheet/WorksheetSearch.cpp
    WrappingStaticText.cpp
    WXMformat.cpp
    WorksheetText.cpp
    WXMXformat.cpp
    levenshtein/levenshtein.cpp
    main.cpp
    AuiPerspectiveRepair.cpp
    DigitGrouping.cpp
    SaveAsDefaults.cpp
    PackagePrefixes.cpp
    ToolbarPane.cpp
    ProcessTree.cpp
    ChildProcess.cpp
    InterruptChannelHandshake.cpp
    MaximaAuthLine.cpp
    MaximaInterruptChannel.cpp
    MenuHelpString.cpp
    FloatingPaneHeight.cpp
    LastWindowExit.cpp
    BatchQueue.cpp
    wxMathml.cpp
    wxMaxima.cpp
    wxMaximaFrame.cpp
    wxMaximaIcon.cpp
    wxMaximaArtProvider.cpp
    wxMaximaOSDescription.cpp
    HelpBrowserDiagnosis.cpp
    TroubleshootingChecks.cpp
    TroubleshootingRunner.cpp
)

if(NOT CYGWIN)
    list(APPEND SOURCE_FILES ${CMAKE_CURRENT_SOURCE_DIR}/wxmaxima.rc)
endif()

list(APPEND SOURCE_FILES
  ${CELL_SOURCE_FILES}
  ${GRAPHICAL_IO_SOURCE_FILES}
  ${WIZARD_SOURCE_FILES}
  ${SIDEBAR_SOURCE_FILES}
  ${DIALOG_SOURCE_FILES}
  ${MCP_SOURCE_FILES}
)
if(WXM_USE_AI_TOOLS)
    list(APPEND SOURCE_FILES ${AI_SOURCE_FILES})
endif()

# The git hash lives in its own tiny generated TU (see GitHash.h): keeping the
# per-commit-volatile value out of Version.h (which is in the precompiled header)
# means a new commit only recompiles this one file instead of the whole tree.
configure_file(${CMAKE_CURRENT_SOURCE_DIR}/GitHash.cpp.cin ${CMAKE_BINARY_DIR}/GitHash.cpp)
list(APPEND SOURCE_FILES ${CMAKE_BINARY_DIR}/GitHash.cpp)

# SocketLatency.cpp needs winsock2.h, which can't come after the windows.h
# that the precompiled header (or a unity batch's earlier files) pulls in
# through wxWidgets. It includes no wxWidgets header, so it can stand alone.
set_source_files_properties(SocketLatency.cpp PROPERTIES
  SKIP_PRECOMPILE_HEADERS ON
  SKIP_UNITY_BUILD_INCLUSION ON)

include_directories(
  "${CMAKE_SOURCE_DIR}/src"
  "${CMAKE_BINARY_DIR}"
)

# Vendored third-party headers (currently just nlohmann/json.hpp for the MCP
# server's JSON-RPC handling, src/mcp/). SYSTEM so their own warnings -- a
# 24000-line single header from a project with different style conventions --
# don't show up under wxMaxima's -Wall -Wextra -Werror builds.
include_directories(SYSTEM "${CMAKE_SOURCE_DIR}/src/vendor")



if(WXM_USE_CPPCHECK)
    # Not find_program(CMAKE_CXX_CPPCHECK ...): that caches the variable, so
    # where cppcheck is missing every other directory (data/ builds
    # wxmaxima-genopts) saw CMAKE_CXX_CPPCHECK-NOTFOUND and tried to run it.
    find_program(WXM_CPPCHECK_EXECUTABLE NAMES cppcheck)
    if(WXM_CPPCHECK_EXECUTABLE)
        message(STATUS "cppcheck found at ${WXM_CPPCHECK_EXECUTABLE}. Enable cppcheck tests.")
	set(CMAKE_CXX_CPPCHECK ${WXM_CPPCHECK_EXECUTABLE}
	    "--enable=warning,style,performance,portability"
	    "--quiet"
	    "--std=c++20"
	    "--force"
	    #"--inconclusive"
	    "--inline-suppr"
	    "--language=c++"
	    "--template=gcc"
	    "--suppressions-list=${CMAKE_CURRENT_SOURCE_DIR}/CppCheckSuppressions.txt")
    else()
	message(STATUS "cppcheck not found.")
        set(CMAKE_CXX_CPPCHECK "")
    endif()
endif()

include_directories(${CMAKE_SOURCE_DIR}/data/winrc)

# GH #1711: translation .mo files are deliberately NOT part of this glob,
# even though they're a bundle resource conceptually. RESOURCE (the
# mechanism the rest of this file's resources go through, below) copies
# every file it's given flat into Contents/Resources, with no way to
# reproduce the <lang>/LC_MESSAGES/ nesting gettext/wxFileTranslationsLoader
# require -- and file(GLOB) freezes its result at configure time anyway,
# before these files exist (they're generated by the ALL-tagged targets in
# locales/wxMaxima/CMakeLists.txt during the *build*). Both problems are
# avoided by copying the whole already-correctly-nested
# ${CMAKE_BINARY_DIR}/share/locale directory into the bundle in a plain
# file(COPY) at install time instead -- see the install(CODE ...) below.
if(APPLE)
  file(GLOB RESOURCE_FILES
      ${CMAKE_SOURCE_DIR}/data/io.github.wxmaxima_developers.wxMaxima.png
      ${CMAKE_SOURCE_DIR}/data/io.github.wxmaxima_developers.wxMaxima.svg
      ${CMAKE_SOURCE_DIR}/art/wxmac.icns
      ${CMAKE_SOURCE_DIR}/art/wxmac-doc.icns
      ${CMAKE_SOURCE_DIR}/art/wxmac-doc-wxm.icns
      ${CMAKE_SOURCE_DIR}/art/wxmac-doc-wxmx.icns
      ${CMAKE_SOURCE_DIR}/info/*.html
      ${CMAKE_SOURCE_DIR}/info/*.png
      ${CMAKE_SOURCE_DIR}/data/PkgInfo
      ${CMAKE_SOURCE_DIR}/locales/wxwin/*.mo
      )
endif()

# ---------------------------------------------------------------------------
# Everything of the program but main.cpp, compiled once (GH #2884, step one).
# The wxmaxima executable links these objects, and so do the unit tests
# (test/unit_tests, through the name wxmTestApp further down), which until
# 2026-12 compiled their own copy of every source file.
#
# An OBJECT library rather than a STATIC one on purpose: an executable gets
# all of its objects, exactly as when it compiled them itself, so wxmaxima
# stays the same program. A static library would only hand the linker the
# objects something refers to -- dropping wxmaxima.rc's resources (nothing
# refers to a resource by symbol) and any file whose only job is a static
# initializer. Splitting it into smaller libraries is what the later steps of
# GH #2884 are about.
#
# main.cpp stays in the executable: it holds main(), MyApp and the
# declarations of the files compiled into the binary (WXM_DECLARE_EMBEDDED),
# which the tests and fuzzers must not get.
# ---------------------------------------------------------------------------
set(WXM_APP_SOURCES ${SOURCE_FILES})
list(REMOVE_ITEM WXM_APP_SOURCES main.cpp)
add_library(wxm_app OBJECT ${WXM_APP_SOURCES})
target_compile_features(wxm_app PUBLIC cxx_std_20)

if(WIN32)
  add_executable(wxmaxima WIN32 main.cpp)
  set_target_properties(wxmaxima PROPERTIES VS_DPI_AWARE "PerMonitor")
elseif(APPLE)
    set(MACOSX_BUNDLE_NAME wxmaxima)
    set(MACOSX_BUNDLE_ICON_FILE wxmac.icns)
    set(MACOSX_BUNDLE TRUE)
    add_executable(wxmaxima main.cpp ${RESOURCE_FILES})
    set_target_properties(wxmaxima PROPERTIES
        MACOSX_BUNDLE TRUE
	MACOSX_BUNDLE_INFO_PLIST ${CMAKE_CURRENT_BINARY_DIR}/Info.plist
        RESOURCE "${RESOURCE_FILES}"
    )

    install(
        # The bundle utilities need to be run in a
        # separate step, meaning from within a string.
        # they provide the fixup command that makes the
        # .dylibs run from within the app bundle.
        #
        # GH #1711: the same "has to be a separate step" reasoning applies to
        # copying the translations into the bundle. ${CMAKE_BINARY_DIR}/share/locale
        # (populated by the ALL-tagged copy_mo_file_${LANG}_for_wxmaxima_local
        # targets in locales/wxMaxima/CMakeLists.txt, already correctly nested
        # as <lang>/LC_MESSAGES/wxMaxima.mo) and the wxmaxima.app bundle itself
        # are both only guaranteed to exist once the whole build has finished --
        # exactly like fixup_bundle below, this can't run any earlier.
        # Dirstructure::LocaleDir()/wxFileTranslationsLoader (main.cpp) look
        # specifically under Contents/Resources/locale/<lang>/LC_MESSAGES/, so
        # the directory is renamed share/locale -> Resources/locale on the way
        # in, with the per-language nesting itself untouched. Not needed if
        # the translations are compiled into the binary (WXM_EMBED_TRANSLATIONS).
        CODE "include(BundleUtilities)
        # the separate step doesn't know about
        # the values our variables had in the
        # cmakefile so we need to set them again.
        set(BU_CHMOD_BUNDLE_ITEMS TRUE)
        if(NOT ${WXM_EMBED_TRANSLATIONS} AND EXISTS \"${CMAKE_BINARY_DIR}/share/locale\")
          file(COPY \"${CMAKE_BINARY_DIR}/share/locale/\"
               DESTINATION \"${CMAKE_BINARY_DIR}/src/wxmaxima.app/Contents/Resources/locale\")
        endif()
        fixup_bundle(\"${CMAKE_BINARY_DIR}/src/wxmaxima.app\"   \"\"   \"\")"
        COMPONENT Runtime)
else()
    add_executable(wxmaxima main.cpp)
endif()
target_compile_features(wxmaxima PUBLIC cxx_std_20)
target_link_libraries(wxmaxima wxm_app)

# The translation catalogues, packed by locales/wxMaxima/CMakeLists.txt.
# Only wxmaxima itself gets them; main.cpp hands them to wxTranslations.
if(WXM_EMBED_TRANSLATIONS)
    wxm_embed_file(wxmaxima translations "${CMAKE_BINARY_DIR}/embedded/translations.zip"
        AFTER wxm_translations_zip)
endif()
# The HTML manual, packed by info/CMakeLists.txt (EmbeddedHelp.h)
if(WXM_EMBED_HELP)
    wxm_embed_file(wxmaxima manual "${CMAKE_BINARY_DIR}/embedded/manual.zip"
        AFTER wxm_manual_zip)
endif()

if(WXM_INTERPROCEDURAL_OPTIMIZATION)
    # Enable interprocedural optimization (IPO/LTO), if supported.
    cmake_policy(SET CMP0069 NEW)
    include(CheckIPOSupported)
    # Optional IPO. Do not use IPO if it's not supported by compiler.
    check_ipo_supported(RESULT IPOresult OUTPUT IPOoutput)
    if(IPOresult)
        # Both: the objects are compiled for link-time optimisation in
        # wxm_app, and optimised together when wxmaxima is linked.
        set_property(TARGET wxm_app wxmaxima PROPERTY INTERPROCEDURAL_OPTIMIZATION TRUE)
        set(WXM_APP_IPO TRUE)
    else()
        message(WARNING "IPO is not supported: ${IPOoutput}")
    endif()
endif()

if(WXM_DISABLE_WEBVIEW)
  set(USE_WEBVIEW "0")
else()
  set(USE_WEBVIEW "1")
endif()
if(WXM_DISABLE_QA)
  set(USE_QA "0")
else()
  set(USE_QA "1")
endif()

# libfribidi gives EditorCell the real Unicode Bidi Algorithm (UAX #9), so
# caret placement, selection and click-to-position are correct on lines that
# mix left-to-right and right-to-left text - something no wxWidgets backend
# exposes itself (Pango/CoreText/Uniscribe do it internally for rendering,
# but never hand the reordering back to the application). It is optional:
# without it, mixed-direction lines fall back to EditorCell's older,
# single-direction-only heuristic, unchanged from before this existed.
option(WXM_USE_FRIBIDI "Use libfribidi for correct bidirectional (RTL) text editing, if it is found" ON)
if(WXM_USE_FRIBIDI)
  list(APPEND CMAKE_MODULE_PATH "${CMAKE_SOURCE_DIR}/cmake")
  find_package(Fribidi)
endif()
if(FRIBIDI_FOUND)
  set(USE_FRIBIDI "1")
  if(Fribidi_VERSION)
    set_property(GLOBAL PROPERTY WXM_FRIBIDI_VERSION "${Fribidi_VERSION}")
  else()
    set_property(GLOBAL PROPERTY WXM_FRIBIDI_VERSION "of unknown version")
  endif()
  message(STATUS "Found libfribidi ${Fribidi_VERSION}: bidirectional text editing will be accurate.")
  include_directories(${Fribidi_INCLUDE_DIRS})
else()
  set(USE_FRIBIDI "0")
  if(WXM_USE_FRIBIDI)
    message(STATUS "libfribidi not found: mixed-direction (bidirectional) text editing "
                    "will fall back to the older, single-direction-only heuristic. "
                    "Install libfribidi-dev (or your distribution's equivalent) for "
                    "correct behaviour.")
  endif()
endif()

if(WXM_ENABLE_PRECOMPILED_HEADERS)
  # On the objects only: main.cpp, the one file the executable compiles
  # itself, isn't worth a precompiled header of its own. PRIVATE, so that
  # whatever links wxm_app (the unit tests) doesn't get precomp.h forced on it.
  target_precompile_headers(wxm_app PRIVATE "precomp.h")
  # precomp.h's entire body sits behind "#ifdef USE_PRECOMP_HEADER", and
  # BuildConfig.h defines that through a #cmakedefine further down this file.
  # Without this set() the option precompiled a header that included nothing
  # and saved nothing: turning it on changed a full build's time by 0%.
  set(USE_PRECOMP_HEADER "1")
  # clang stamps the modification time of the header into the .pch, so a
  # PCH rebuilt from identical sources still differs, and ccache (which hashes
  # the .pch into the key of everything that uses it) never gets a hit on any
  # of wxmaxima's own sources in CI, where the PCH is rebuilt every run. The
  # build system already rebuilds the PCH whenever a header in it changes,
  # so the timestamp check this switches off adds nothing.
  if(CMAKE_CXX_COMPILER_ID MATCHES "Clang")
    target_compile_options(wxm_app PRIVATE
      "$<$<COMPILE_LANGUAGE:CXX>:SHELL:-Xclang -fno-pch-timestamp>")
  endif()
else()
  set(USE_PRECOMP_HEADER "0")
endif()

file(RELATIVE_PATH TRANSLATIONS_DIR ${CMAKE_CURRENT_BINARY_DIR} ${CMAKE_SOURCE_DIR}/locales/wxMaxima/)

# allow local execution (./wxmaxima-local) from the build directory without installation
configure_file("${CMAKE_CURRENT_SOURCE_DIR}/wxmaxima-local.bat.in" ../wxmaxima-local.bat)
configure_file("${CMAKE_CURRENT_SOURCE_DIR}/wxmaxima-local.in" ../wxmaxima-local)

target_link_libraries(wxmaxima ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT})

if(FRIBIDI_FOUND)
    target_link_libraries(wxmaxima ${Fribidi_LIBRARIES} ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT})
else()
    target_link_libraries(wxmaxima ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT})
endif()

# The PDF export, see cmake/WxmPdfDoc.cmake
if(WXM_USE_WXPDFDOC)
    target_link_libraries(wxmaxima wxm_wxpdfdoc)
endif()

# wxm_app compiles Bidi.cpp and PdfExport.cpp, so it needs these headers. Its
# objects get linked into wxmaxima, which links the libraries themselves above;
# the unit tests link them through WXM_TESTAPP_EXTRA_LIBS
# (test/unit_tests/CMakeLists.txt), as $<TARGET_OBJECTS:> passes on no
# libraries.
if(FRIBIDI_FOUND)
    target_link_libraries(wxm_app Fribidi::Fribidi)
endif()
if(WXM_USE_WXPDFDOC)
    target_link_libraries(wxm_app wxm_wxpdfdoc)
endif()

if(COMPILE_SUCCEEDED)
  message("Success!")
endif()

if(WIN32)
    target_link_libraries(wxmaxima ws2_32)

    # A console-subsystem companion to the GUI-subsystem wxmaxima.exe. An
    # executable's subsystem is a PE header bit fixed at link time, so one
    # binary cannot be both -- and cmd.exe does not wait for a GUI-subsystem
    # process, which is why --version/--help/--batch could never behave like
    # a normal command-line tool no matter what wxmaxima.exe itself does.
    # See src/wxmaxima-cli.cpp's own comment for the full reasoning, including
    # why this deliberately links none of wxMaxima's own code (and what to do
    # instead should it ever grow into a real headless CLI).
    add_executable(wxmaxima-cli wxmaxima-cli.cpp)
    target_compile_features(wxmaxima-cli PUBLIC cxx_std_20)
    if(NOT MSVC)
        # Dependency-free on purpose: it has to run from an unpacked ZIP with
        # nothing but wxmaxima.exe beside it, so it must not need the MinGW
        # runtime DLLs (libstdc++-6 / libgcc_s_seh-1 / libwinpthread-1) that
        # the main executable still has bundled alongside it. It links no
        # wxWidgets at all, so this costs a few tens of kilobytes, not a
        # second copy of a statically linked wx.
        target_link_options(wxmaxima-cli PRIVATE -static)
    endif()
endif()

# ---------------------------------------------------------------------------
# Coverage-guided libFuzzer fuzz targets for the parsers (see test/fuzz/).
# Built only with -DWXM_FUZZ=ON and a Clang compiler. They reuse the whole app
# (minus main.cpp, which holds libFuzzer's rival main()) so the parser runs with
# its real cell/Configuration/Worksheet dependencies.
# ---------------------------------------------------------------------------
if(WXM_FUZZ)
    if(NOT CMAKE_CXX_COMPILER_ID MATCHES "Clang")
        message(FATAL_ERROR "WXM_FUZZ requires Clang (libFuzzer). Re-run cmake with -DCMAKE_CXX_COMPILER=clang++.")
    endif()
    # Two build modes:
    #  - OSS-Fuzz drives the build via the environment: the coverage
    #    instrumentation and the sanitizer are already in $CXXFLAGS (picked up by
    #    CMAKE_CXX_FLAGS), and the fuzzing engine to link is in $LIB_FUZZING_ENGINE.
    #  - Standalone (developer / our own CI): we add the instrumentation
    #    (-fsanitize=fuzzer-no-link,address) and link libFuzzer ourselves.
    if(DEFINED ENV{LIB_FUZZING_ENGINE})
        set(WXM_FUZZ_INSTRUMENT "")
        separate_arguments(WXM_FUZZ_ENGINE NATIVE_COMMAND "$ENV{LIB_FUZZING_ENGINE}")
    else()
        set(WXM_FUZZ_INSTRUMENT -fsanitize=fuzzer-no-link,address -fno-omit-frame-pointer)
        set(WXM_FUZZ_ENGINE -fsanitize=fuzzer,address)
    endif()
    set(FUZZ_APP_SOURCES ${SOURCE_FILES})
    list(REMOVE_ITEM FUZZ_APP_SOURCES main.cpp)
    add_library(wxmFuzzApp OBJECT ${FUZZ_APP_SOURCES})
    # For the include paths; the fuzzers below link the libraries themselves,
    # as $<TARGET_OBJECTS:> passes on no libraries.
    if(FRIBIDI_FOUND)
        target_link_libraries(wxmFuzzApp Fribidi::Fribidi)
    endif()
    if(WXM_USE_WXPDFDOC)
        target_link_libraries(wxmFuzzApp wxm_wxpdfdoc)
    endif()
    target_compile_features(wxmFuzzApp PUBLIC cxx_std_20)
    target_compile_options(wxmFuzzApp PRIVATE ${WXM_FUZZ_INSTRUMENT})
    set(FUZZ_DIR ${CMAKE_SOURCE_DIR}/test/fuzz)
    foreach(FT wxm mathparser)
        add_executable(fuzz_${FT}
            ${FUZZ_DIR}/fuzz_${FT}.cpp ${FUZZ_DIR}/fuzz_stubs.cpp
            $<TARGET_OBJECTS:wxmFuzzApp>)
        target_compile_features(fuzz_${FT} PUBLIC cxx_std_20)
        target_compile_options(fuzz_${FT} PRIVATE ${WXM_FUZZ_INSTRUMENT})
        target_link_options(fuzz_${FT} PRIVATE ${WXM_FUZZ_ENGINE})
        target_link_libraries(fuzz_${FT} ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT})
        # Bidi.cpp calls libfribidi wherever it was found: without it here a
        # fuzz build failed to link on every machine that has libfribidi-dev
        # (the fuzz workflow doesn't install it, so CI never saw that).
        if(FRIBIDI_FOUND)
            target_link_libraries(fuzz_${FT} Fribidi::Fribidi)
        endif()
        if(WXM_USE_WXPDFDOC)
            target_link_libraries(fuzz_${FT} wxm_wxpdfdoc)
        endif()
    endforeach()
    # The command line needs nothing but wxBase, so its fuzzer is built from
    # the few files involved instead of the whole application: it compiles in
    # seconds and needs no display.
    add_executable(fuzz_cmdline
        ${FUZZ_DIR}/fuzz_cmdline.cpp CommandLine.cpp FileOpenKind.cpp)
    target_compile_features(fuzz_cmdline PUBLIC cxx_std_20)
    target_include_directories(fuzz_cmdline PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_options(fuzz_cmdline PRIVATE ${WXM_FUZZ_INSTRUMENT})
    target_link_options(fuzz_cmdline PRIVATE ${WXM_FUZZ_ENGINE})
    target_link_libraries(fuzz_cmdline ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT})

    # The animated-PNG reader needs only wxCore's image code: no display
    add_executable(fuzz_apng ${FUZZ_DIR}/fuzz_apng.cpp ApngReader.cpp Apng.cpp)
    target_compile_features(fuzz_apng PUBLIC cxx_std_20)
    target_include_directories(fuzz_apng PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_options(fuzz_apng PRIVATE ${WXM_FUZZ_INSTRUMENT})
    # The reader skips its CRC check then (OSS-Fuzz defines this, too)
    target_compile_definitions(fuzz_apng PRIVATE FUZZING_BUILD_MODE_UNSAFE_FOR_PRODUCTION)
    target_link_options(fuzz_apng PRIVATE ${WXM_FUZZ_ENGINE})
    target_link_libraries(fuzz_apng ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT})

    # So does pasting LaTeX/MathML as Maxima code (plus wxXML)
    add_executable(fuzz_mathimport ${FUZZ_DIR}/fuzz_mathimport.cpp MathImport.cpp)
    target_compile_features(fuzz_mathimport PUBLIC cxx_std_20)
    target_include_directories(fuzz_mathimport PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_options(fuzz_mathimport PRIVATE ${WXM_FUZZ_INSTRUMENT})
    target_link_options(fuzz_mathimport PRIVATE ${WXM_FUZZ_ENGINE})
    target_link_libraries(fuzz_mathimport ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT})
endif()

# ---------------------------------------------------------------------------
# wxmTestApp: the program's objects for unit tests (test/unit_tests, built with
# -DWXM_UNIT_TESTS=ON) that exercise the *real* application code -- GroupCell,
# EditorCell, Worksheet, Configuration, ... -- instead of the lightweight stubs
# in TestStubs.cpp. Normally just another name for wxm_app, so a test build
# compiles the program once.
#
# Except with link-time optimisation: wxm_app's objects then hold compiler IR
# that only an optimising link can turn into code (GCC's default slim LTO
# objects), and doing that whole-program optimisation once per unit test, for
# ~100 tests, would cost far more than compiling the sources a second time
# without it. So an IPO build with unit tests keeps the separate copy it
# always had (the compile_with_non_default_options CI job is one).
# ---------------------------------------------------------------------------
if(WXM_UNIT_TESTS)
    if(WXM_APP_IPO)
        add_library(wxmTestApp OBJECT ${WXM_APP_SOURCES})
        target_compile_features(wxmTestApp PUBLIC cxx_std_20)
        if(FRIBIDI_FOUND)
            target_link_libraries(wxmTestApp Fribidi::Fribidi)
        endif()
        if(WXM_USE_WXPDFDOC)
            target_link_libraries(wxmTestApp wxm_wxpdfdoc)
        endif()
    else()
        add_library(wxmTestApp ALIAS wxm_app)
    endif()
endif()

configure_file(${CMAKE_CURRENT_SOURCE_DIR}/Version.h.cin ${CMAKE_BINARY_DIR}/Version.h)
configure_file(${CMAKE_CURRENT_SOURCE_DIR}/BuildConfig.h.cin ${CMAKE_BINARY_DIR}/BuildConfig.h)

if(APPLE)
    install(TARGETS wxmaxima
	     BUNDLE  DESTINATION .
	     RUNTIME DESTINATION bin
	     COMPONENT Runtime
	     RESOURCE DESTINATION resource)
else()
    install(TARGETS wxmaxima RUNTIME DESTINATION bin)
endif()

if(WIN32)
    # Next to wxmaxima.exe, never anywhere else: the launcher finds the GUI
    # executable purely by looking in its own directory.
    install(TARGETS wxmaxima-cli RUNTIME DESTINATION bin)
endif()

# wxWidgets' Edge (WebView2) backend loads WebView2Loader.dll at run time,
# unless wxWidgets was built with wxUSE_WEBVIEW_EDGE_STATIC (MSVC only). If
# Windows can't find that DLL -- in practice: next to wxmaxima.exe -- the
# backend quietly reports itself unavailable and wxMaxima offers no
# integrated help browser, even with the WebView2 runtime installed (GH #2481;
# Help/About says what is missing). So put it there: next to the built exe
# for wxmaxima-local and the tests, and into bin/ on install, from where the
# NSIS installer and the combined Maxima installer pick it up.
# wxWidgets' own CMake build puts the DLL next to its libraries; the NuGet
# package Microsoft.Web.WebView2 has it in build/native/<arch>/.
if(WIN32 AND USE_WEBVIEW)
    set(WXM_WEBVIEW2_LOADER "" CACHE FILEPATH
        "WebView2Loader.dll to ship next to wxmaxima.exe (empty: search next to wxWidgets)")
    if(NOT WXM_WEBVIEW2_LOADER)
        if(CMAKE_SYSTEM_PROCESSOR MATCHES "^(ARM64|arm64|aarch64)$")
            set(WXM_WEBVIEW2_ARCH arm64)
        elseif(CMAKE_SIZEOF_VOID_P EQUAL 8)
            set(WXM_WEBVIEW2_ARCH x64)
        else()
            set(WXM_WEBVIEW2_ARCH x86)
        endif()
        set(WXM_WEBVIEW2_HINTS ${wxWidgets_LIB_DIR} ${wxWidgets_LIBRARY_DIRS} ${wxWidgets_ROOT_DIR})
        foreach(dir ${wxWidgets_INCLUDE_DIRS})
            list(APPEND WXM_WEBVIEW2_HINTS "${dir}/../..")
        endforeach()
        find_file(WXM_WEBVIEW2_LOADER_FOUND WebView2Loader.dll
            HINTS ${WXM_WEBVIEW2_HINTS}
            PATH_SUFFIXES . bin lib
                build/native/${WXM_WEBVIEW2_ARCH}
                3rdparty/webview2/build/native/${WXM_WEBVIEW2_ARCH})
        set(WXM_WEBVIEW2_LOADER_TO_SHIP "${WXM_WEBVIEW2_LOADER_FOUND}")
    else()
        set(WXM_WEBVIEW2_LOADER_TO_SHIP "${WXM_WEBVIEW2_LOADER}")
    endif()
    if(WXM_WEBVIEW2_LOADER_TO_SHIP AND EXISTS "${WXM_WEBVIEW2_LOADER_TO_SHIP}")
        message(STATUS "Shipping the WebView2 loader: ${WXM_WEBVIEW2_LOADER_TO_SHIP}")
        add_custom_command(TARGET wxmaxima POST_BUILD
            COMMAND ${CMAKE_COMMAND} -E copy_if_different
                "${WXM_WEBVIEW2_LOADER_TO_SHIP}" "$<TARGET_FILE_DIR:wxmaxima>"
            VERBATIM)
        install(FILES "${WXM_WEBVIEW2_LOADER_TO_SHIP}" DESTINATION bin)
        set_property(GLOBAL PROPERTY WXM_WEBVIEW2_LOADER "${WXM_WEBVIEW2_LOADER_TO_SHIP}")
    else()
        message(STATUS "WebView2Loader.dll not found: unless wxWidgets links the "
            "WebView2 loader statically, the integrated help browser will only work "
            "if WebView2Loader.dll is put next to wxmaxima.exe. "
            "Set WXM_WEBVIEW2_LOADER to ship it.")
    endif()
endif()

if(NOT WIN32)
    # Create symlink wxmxdiff -> wxmaxima in bin/
    install(CODE "
        macro(create_install_symlink TARGET_PATH LINK_PATH)
            get_filename_component(link_dir \"\${LINK_PATH}\" DIRECTORY)
            set(dest_dir \"\$ENV{DESTDIR}\${CMAKE_INSTALL_PREFIX}/\${link_dir}\")
            set(dest_link \"\$ENV{DESTDIR}\${CMAKE_INSTALL_PREFIX}/\${LINK_PATH}\")
            execute_process(COMMAND \${CMAKE_COMMAND} -E make_directory \${dest_dir})
            execute_process(COMMAND chmod 755 \${dest_dir})
            message(STATUS \"Creating symlink: \${dest_link} -> \${TARGET_PATH}\")
            execute_process(COMMAND \${CMAKE_COMMAND} -E create_symlink \${TARGET_PATH} \${dest_link})
        endmacro()
        
        create_install_symlink(wxmaxima bin/wxmxdiff)
    ")
endif()
# wxmaxima.exe already carries an embedded application manifest: wxmaxima.rc
# (with wxUSE_DPI_AWARE_MANIFEST) pulls in wxWidgets' wx_dpi_aware_pmv2.manifest,
# which declares Common-Controls v6, per-monitor-v2 DPI awareness and the
# supportedOS entries up to Windows 11. Windows uses that embedded manifest and
# ignores any external <exe>.manifest sitting next to it, so we deliberately do
# NOT ship a separate one (an external file that never takes effect only invites
# people to "fix" theming/DPI by editing a manifest Windows never reads).

# Build Packages
if(WIN32)
    set(CPACK_GENERATOR "ZIP;NSIS")
    # PerUserInstall.nsh lets a user without administrator rights install
    # wxMaxima for themselves instead of being refused (GH #2298); see the
    # file for how. It is included with single quotes because CPack writes
    # this value into CPackConfig.cmake without escaping double quotes.
    # The last path separator has to be a backslash: with forward slashes
    # throughout makensis failed with "!include: could not find", although
    # the file was there. That is the NSIS bug with Unix-style paths that
    # CMake's documentation of CPACK_PACKAGE_ICON describes. CMake's "\\\\" becomes
    # "\\" here, which CPackConfig.cmake reads back as a single backslash.
    set(CPACK_NSIS_DEFINES "ManifestDPIAware true\n!include '${CMAKE_CURRENT_SOURCE_DIR}/nsis\\\\PerUserInstall.nsh'")
    include(InstallRequiredSystemLibraries)
    install(FILES ${CMAKE_INSTALL_SYSTEM_RUNTIME_LIBS} DESTINATION bin)

    # The release wxmaxima.exe is linked against the MinGW C++ runtime
    # dynamically, so it needs libstdc++-6.dll, libgcc_s_seh-1.dll and
    # libwinpthread-1.dll at launch -- otherwise it fails to start on a clean
    # Windows machine with a "missing DLL" error. InstallRequiredSystemLibraries
    # is unreliable for MinGW (it frequently omits libwinpthread-1.dll, and
    # sometimes the whole set), so bundle these explicitly, taken from the exact
    # toolchain that built the exe. This is the packaging counterpart of the
    # "Stage runtime DLLs next to wxmaxima.exe" step the test job already does.
    #
    # This is most likely NOT necessary here, but a task for the 'packaging team'.
    # We don't have code to bundle libraries for OSX, Windows with the Microsoft
    # compiler, Solaris, Irix, ChromeOS or other systems here.
    #
    # (And is already done in the Crosscompiled-Windows-installer repository and
    # the Maxima source code, when wxMaxima is bundled in the combined installer.)
    # That code only covers 64bit builds, on a 32 bit system the libs have other names.
    if(MINGW)
        if( CMAKE_SIZEOF_VOID_P EQUAL 8 )
            # we are compiling 64 bit
            execute_process(COMMAND "${CMAKE_CXX_COMPILER}" -print-file-name=libgcc_s_seh-1.dll  OUTPUT_VARIABLE MINGW_LIBGCC    OUTPUT_STRIP_TRAILING_WHITESPACE)
        else()
            execute_process(COMMAND "${CMAKE_CXX_COMPILER}" -print-file-name=libgcc_s_dw2-1.dll  OUTPUT_VARIABLE MINGW_LIBGCC    OUTPUT_STRIP_TRAILING_WHITESPACE)
        endif()
        execute_process(COMMAND "${CMAKE_CXX_COMPILER}" -print-file-name=libstdc++-6.dll     OUTPUT_VARIABLE MINGW_LIBSTDCPP OUTPUT_STRIP_TRAILING_WHITESPACE)
        execute_process(COMMAND "${CMAKE_CXX_COMPILER}" -print-file-name=libwinpthread-1.dll OUTPUT_VARIABLE MINGW_LIBWINPTHREAD OUTPUT_STRIP_TRAILING_WHITESPACE)
        message(STATUS "Found libwinpthread at ${MINGW_LIBWINPTHREAD}")
        message(STATUS "Found libstdc++ at ${MINGW_LIBSTDCPP}")
        message(STATUS "Found libgcc at ${MINGW_LIBGCC}")
        install(FILES "${MINGW_LIBWINPTHREAD}" "${MINGW_LIBSTDCPP}" "${MINGW_LIBGCC}" DESTINATION bin)
    endif()
elseif(APPLE)
    # If we have generated an .apk bundle we can package this in a DMG image
    set(CPACK_GENERATOR "DragNDrop")
    set(CPACK_BINARY_DragNDrop "ON")
else()
    set(CPACK_GENERATOR "DEB;TGZ;TBZ2")
    # build RPMs only if rpmbuild is installed
    find_program(RPMBUILD_EXECUTABLE rpmbuild)
    if(NOT RPMBUILD_EXECUTABLE)
	message(STATUS "rpmbuild not found - no RPM package will be build with: cmake --build . -- package")
    else()
	message(STATUS "rpmbuild found - RPM package can be build with: cmake --build . -- package")
	list(APPEND CPACK_GENERATOR "RPM")
	list(APPEND CPACK_SOURCE_GENERATOR "RPM")
    endif()
endif()

set(CPACK_PACKAGE_VENDOR "The wxMaxima Team")
set(CPACK_PACKAGE_DESCRIPTION_SUMMARY "Document-based interface for the computer algebra system Maxima")
set(CPACK_PACKAGE_DESCRIPTION_FILE "${CMAKE_SOURCE_DIR}/data/description.txt")
set(CPACK_RESOURCE_FILE_LICENSE "${CMAKE_SOURCE_DIR}/COPYING")
set(CPACK_PACKAGE_CONTACT "The wxMaxima Team <wxmaxima-devel@lists.sourceforge.net>")
set(CPACK_DEBIAN_PACKAGE_SECTION "math")

set(CPACK_RPM_PACKAGE_LICENSE "GPL-2.0-or-later")
set(CPACK_RPM_PACKAGE_GROUP "Productivity/Scientific/Math")
list(APPEND CPACK_RPM_EXCLUDE_FROM_AUTO_FILELIST_ADDITION
  "/usr/share/icons"
  "/usr/share/man"
  "/usr/share/man/man1"
  "/usr/share/bash-completion"
  "/usr/share/bash-completion/completions"
  "/usr/share/zsh"
  "/usr/share/zsh/site-functions"
  "/usr/share/fish"
  "/usr/share/fish/vendor_completions.d"
)
# We now install man pages UNCOMPRESSED (so the Debian maintainer's dh_compress
# can handle them; see data/CMakeLists.txt). rpmbuild's brp-compress would then
# re-compress them to .1.gz, but CPack's generated %files still lists the
# uncompressed names (and the install-time wxmxdiff.1 symlinks), so the build
# fails with "File not found: wxmxdiff.1". Disable brp-compress for our package so
# the file names match %files. Uncompressed manpages in the RPM are at most an
# rpmlint warning (check-rpmlint only fails on errors).
set(CPACK_RPM_SPEC_MORE_DEFINE "%define __brp_compress %{nil}")
if(WIN32)
    set(CPACK_PACKAGE_ICON "${CMAKE_SOURCE_DIR}/data\\\\wxmaxima.bmp")
else()
    set(CPACK_PACKAGE_ICON "${CMAKE_SOURCE_DIR}/data/io.github.wxmaxima_developers.wxMaxima.png")
endif()
set(CPACK_PACKAGE_VERSION "${PROJECT_VERSION}")
set(CPACK_DEBIAN_PACKAGE_SHLIBDEPS ON)
set(CPACK_DEBIAN_PACKAGE_DEPENDS "maxima, maxima-doc")

# Build a tarball
set(CPACK_SOURCE_IGNORE_FILES
  "build/"
  ".git/"
  ".gitignore"
  ".gitattributes"
  "Doxygen/html/"
  "\\\\.gmo$"
  "\\\\.mo$"
  "~$"
  "CPackConfig.cmake"
  "CPackSourceConfig.cmake"
  "CMakeCache.txt"
  "CMakeFiles"
  "_CPack_Packages"
  "wxmaxima-.*\\\\.tgz$"
  "wxmaxima-.*\\\\.deb$"
  "wxmaxima-.*\\\\.rpm$"
  "wxmaxima-.*\\\\.bz2$"
  "wxmaxima-.*\\\\.xz$"
  "wxmaxima-.*\\\\.Z$"
  "wxmaxima-.*\\\\.gz$"
  "${CPACK_SOURCE_IGNORE_FILES}")



add_custom_command(
        OUTPUT ${CMAKE_BINARY_DIR}/sampleWorksheet.h
        COMMAND ${CMAKE_COMMAND} ARGS
        -DBIN2H_SOURCE_FILE="${CMAKE_SOURCE_DIR}/data/sampleWorksheet.wxmx"
        -DBIN2H_VARIABLE_NAME=sampleWorksheet_wxmx
        -DBIN2H_HEADER_FILE="${CMAKE_BINARY_DIR}/sampleWorksheet.h"
        -DBIN2H="${CMAKE_SOURCE_DIR}/cmake-bin2h/bin2h.cmake"
        -P "${CMAKE_CURRENT_SOURCE_DIR}/bin2h.cmake"
        COMMENT "Embedding the example worksheet for the config dialogue"
        DEPENDS ${CMAKE_SOURCE_DIR}/data/sampleWorksheet.wxmx ${CMAKE_CURRENT_SOURCE_DIR}/bin2h.cmake
)
add_custom_target(build_sampleWorksheet.h DEPENDS ${CMAKE_BINARY_DIR}/sampleWorksheet.h)
add_dependencies(wxmaxima build_sampleWorksheet.h)

add_custom_command(
        OUTPUT ${CMAKE_BINARY_DIR}/wxMathML_lisp.h
        COMMAND ${CMAKE_COMMAND} ARGS
        -DBIN2H_SOURCE_FILE="${CMAKE_CURRENT_SOURCE_DIR}/wxMathML.lisp"
        -DBIN2H_VARIABLE_NAME=wxMathML_lisp
        -DBIN2H_HEADER_FILE="${CMAKE_BINARY_DIR}/wxMathML_lisp.h"
        -DBIN2H="${CMAKE_SOURCE_DIR}/cmake-bin2h/bin2h.cmake"
        -P "${CMAKE_CURRENT_SOURCE_DIR}/bin2h.cmake"
        COMMENT "Embedding wxMathML.lisp"
        DEPENDS ${CMAKE_CURRENT_SOURCE_DIR}/wxMathML.lisp ${CMAKE_CURRENT_SOURCE_DIR}/bin2h.cmake
)
add_custom_target(build_wxMathML.h DEPENDS ${CMAKE_BINARY_DIR}/wxMathML_lisp.h)
add_dependencies(wxmaxima build_wxMathML.h)

add_custom_command(
        OUTPUT ${CMAKE_BINARY_DIR}/news_md.h
        COMMAND ${CMAKE_COMMAND} ARGS
        -DBIN2H_SOURCE_FILE="${CMAKE_SOURCE_DIR}/NEWS.md"
        -DBIN2H_VARIABLE_NAME=news_md
        -DBIN2H_HEADER_FILE="${CMAKE_BINARY_DIR}/news_md.h"
        -DBIN2H="${CMAKE_SOURCE_DIR}/cmake-bin2h/bin2h.cmake"
        -P "${CMAKE_CURRENT_SOURCE_DIR}/bin2h.cmake"
        COMMENT "Embedding NEWS.md"
        DEPENDS ${CMAKE_SOURCE_DIR}/NEWS.md ${CMAKE_CURRENT_SOURCE_DIR}/bin2h.cmake
)
add_custom_target(build_news_md.h DEPENDS ${CMAKE_BINARY_DIR}/news_md.h)
add_dependencies(wxmaxima build_news_md.h)

# What --print-skill prints and the MCP server's maxima_style_guide tool
# returns (src/MaximaSkill.cpp)
add_custom_command(
        OUTPUT ${CMAKE_BINARY_DIR}/maxima_skill_md.h
        COMMAND ${CMAKE_COMMAND} ARGS
        -DBIN2H_SOURCE_FILE="${CMAKE_SOURCE_DIR}/data/MaximaSkill.md"
        -DBIN2H_VARIABLE_NAME=maxima_skill_md
        -DBIN2H_HEADER_FILE="${CMAKE_BINARY_DIR}/maxima_skill_md.h"
        -DBIN2H="${CMAKE_SOURCE_DIR}/cmake-bin2h/bin2h.cmake"
        -P "${CMAKE_CURRENT_SOURCE_DIR}/bin2h.cmake"
        COMMENT "Embedding the Maxima skill"
        DEPENDS ${CMAKE_SOURCE_DIR}/data/MaximaSkill.md ${CMAKE_CURRENT_SOURCE_DIR}/bin2h.cmake
)
add_custom_target(build_maxima_skill_md.h DEPENDS ${CMAKE_BINARY_DIR}/maxima_skill_md.h)
add_dependencies(wxmaxima build_maxima_skill_md.h)

add_custom_command(
        OUTPUT ${CMAKE_BINARY_DIR}/wxm_license.h
        COMMAND ${CMAKE_COMMAND} ARGS
        -DBIN2H_SOURCE_FILE="${CMAKE_SOURCE_DIR}/COPYING"
        -DBIN2H_VARIABLE_NAME=wxm_license
        -DBIN2H_HEADER_FILE="${CMAKE_BINARY_DIR}/wxm_license.h"
        -DBIN2H="${CMAKE_SOURCE_DIR}/cmake-bin2h/bin2h.cmake"
        -P "${CMAKE_CURRENT_SOURCE_DIR}/bin2h.cmake"
        COMMENT "Embedding the license information"
        DEPENDS ${CMAKE_SOURCE_DIR}/COPYING ${CMAKE_CURRENT_SOURCE_DIR}/bin2h.cmake
)
add_custom_target(build_license.h DEPENDS ${CMAKE_BINARY_DIR}/wxm_license.h)
add_dependencies(wxmaxima build_license.h)

file(COPY "${CMAKE_SOURCE_DIR}/THIRD-PARTY-NOTICES.txt" DESTINATION "${CMAKE_BINARY_DIR}")
# The MS Edge WebView2 loader (and thus its license) is only pulled in on
# Windows AND only when wxWidgets is built with webview support, so only append
# its notice in that case - not on Linux/Mac, nor on a Windows build with
# webview disabled.
#
# Remark: (wxWidgets) wxWebView supports two rendering engines on Windows:
# - the old Internet Explorer (IE) backend
# - the modern Edge backend
# The MS Edge WebView2 loader is only needed for the Edge backend, so it
# might be possible to use Webview, but not the Edge backend.

if(WIN32 AND USE_WEBVIEW)
    file(READ "${CMAKE_SOURCE_DIR}/THIRD-PARTY-NOTICES-Webview.txt" webview_license)
    file(APPEND "${CMAKE_BINARY_DIR}/THIRD-PARTY-NOTICES.txt" "${webview_license}")
endif()

# gnuplot is bundled (not just recommended) only by builds that pass
# -DWXM_BUNDLES_GNUPLOT=ON, e.g. the snap (see snap/snapcraft.yaml), which
# stages gnuplot via the maxima snap so it works under strict confinement.
if(WXM_BUNDLES_GNUPLOT)
    file(READ "${CMAKE_SOURCE_DIR}/THIRD-PARTY-NOTICES-Gnuplot.txt" gnuplot_license)
    file(APPEND "${CMAKE_BINARY_DIR}/THIRD-PARTY-NOTICES.txt" "${gnuplot_license}")
endif()
# wxPdfDocument (thirdparty/wxpdfdoc) is compiled into the binary whenever
# the PDF export is built, see cmake/WxmPdfDoc.cmake.
if(WXM_USE_WXPDFDOC)
    file(READ "${CMAKE_SOURCE_DIR}/THIRD-PARTY-NOTICES-wxPdfDoc.txt" wxpdfdoc_license)
    file(APPEND "${CMAKE_BINARY_DIR}/THIRD-PARTY-NOTICES.txt" "${wxpdfdoc_license}")
    # Read at configure time: re-configure when it changes.
    set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS
        "${CMAKE_SOURCE_DIR}/THIRD-PARTY-NOTICES-wxPdfDoc.txt")
endif()
add_custom_command(
        OUTPUT ${CMAKE_BINARY_DIR}/wxm_thirdparty_notices.h
        COMMAND ${CMAKE_COMMAND} ARGS
        -DBIN2H_SOURCE_FILE="${CMAKE_BINARY_DIR}/THIRD-PARTY-NOTICES.txt"
        -DBIN2H_VARIABLE_NAME=wxm_thirdparty_notices
        -DBIN2H_HEADER_FILE="${CMAKE_BINARY_DIR}/wxm_thirdparty_notices.h"
        -DBIN2H="${CMAKE_SOURCE_DIR}/cmake-bin2h/bin2h.cmake"
        -P "${CMAKE_CURRENT_SOURCE_DIR}/bin2h.cmake"
        COMMENT "Embedding the third-party notices"
        DEPENDS ${CMAKE_SOURCE_DIR}/THIRD-PARTY-NOTICES.txt ${CMAKE_CURRENT_SOURCE_DIR}/bin2h.cmake
)
add_custom_target(build_thirdparty_notices.h DEPENDS ${CMAKE_BINARY_DIR}/wxm_thirdparty_notices.h)
add_dependencies(wxmaxima build_thirdparty_notices.h)




add_custom_command(
        OUTPUT ${CMAKE_BINARY_DIR}/wxm_manual_anchors_xml.h
        COMMAND ${CMAKE_COMMAND} ARGS
        -DBIN2H_SOURCE_FILE="${CMAKE_SOURCE_DIR}/data/manual_anchors.xml"
        -DBIN2H_VARIABLE_NAME=manual_anchors_xml
        -DBIN2H_HEADER_FILE="${CMAKE_BINARY_DIR}/wxm_manual_anchors_xml.h"
        -DBIN2H="${CMAKE_SOURCE_DIR}/cmake-bin2h/bin2h.cmake"
        -P "${CMAKE_CURRENT_SOURCE_DIR}/bin2h.cmake"
        COMMENT "Embedding the anchors of the maxima manual"
        DEPENDS ${CMAKE_SOURCE_DIR}/data/manual_anchors.xml ${CMAKE_CURRENT_SOURCE_DIR}/bin2h.cmake
)
add_custom_target(build_manualanchors.h DEPENDS ${CMAKE_BINARY_DIR}/wxm_manual_anchors_xml.h)
add_dependencies(wxmaxima build_manualanchors.h)


# Debian wants to be able to download a signature of the source package from the
# project's download directory. If it cannot find it it will still work, but will
# issue a warning. For details see
# https://lintian.debian.org/tags/debian-watch-may-check-gpg-signature.html
find_program(gpg NAMES gpg pgp)
add_custom_target(gpg DEPENDS dist
  COMMAND ${gpg} --armor --detach-sign ${CPACK_SOURCE_PACKAGE_FILE_NAME}.tar.bz2
  COMMAND ${gpg} --armor --detach-sign ${CPACK_SOURCE_PACKAGE_FILE_NAME}.tar.gz
  COMMAND ${gpg} --armor --detach-sign ${CPACK_SOURCE_PACKAGE_FILE_NAME}.tar.xz
  COMMAND ${gpg} --armor --detach-sign ${CPACK_SOURCE_PACKAGE_FILE_NAME}.tar.Z)

if(NOT WIN32)
    # NOTE: we deliberately do NOT generate/install a Debian changelog here.
    # dh_installchangelogs creates the package changelog from the maintainer's
    # debian/ tree; an upstream-installed changelog.gz collides with that and
    # breaks downstream packaging.

    # NOTE: we deliberately do NOT install a copyright file to share/doc/wxmaxima.
    # /usr/share/doc/<pkg>/copyright is Debian's reserved path, written by
    # dh_installdocs from the maintainer's debian/copyright; ours would collide.

    # 3. Strip binaries
    set(CPACK_STRIP_FILES ON)

    # 4. Standard directory permissions to prevent 0775 permissions warnings
    set(CPACK_INSTALL_DEFAULT_DIRECTORY_PERMISSIONS
        OWNER_READ OWNER_WRITE OWNER_EXECUTE
        GROUP_READ GROUP_EXECUTE
        WORLD_READ WORLD_EXECUTE
    )

    # NOTE: we deliberately do NOT install a lintian-overrides file. It belongs to
    # the package the Debian maintainer builds, not to a generic upstream install;
    # shipping ours leaks into the maintainer's package.
endif()

include(CPack)
