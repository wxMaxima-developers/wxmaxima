# -*- mode: CMake; cmake-tab-width: 4; -*-

add_compile_options("$<$<CXX_COMPILER_ID:MSVC>:/utf-8>")
set(CMAKE_CXX_CPPCHECK "")
set(CMAKE_CXX_STANDARD 20)
set(CMAKE_CXX_STANDARD_REQUIRED ON)

include_directories(
    ${CMAKE_SOURCE_DIR}/src
    ${CMAKE_SOURCE_DIR}/src/cells
    ${CMAKE_SOURCE_DIR}/test
    ${CMAKE_SOURCE_DIR}/test/unit_tests
    ${CMAKE_BINARY_DIR})

# src/CMakeLists.txt's own `include_directories(SYSTEM ...)` for the vendored
# nlohmann/json.hpp (McpTools.h/McpServer.h) is directory-scoped and doesn't
# reach here -- test/ is a sibling of src/, not a descendant (same reason
# fribidi's include path needs its own separate wiring below).
include_directories(SYSTEM ${CMAKE_SOURCE_DIR}/src/vendor)

# Linked into every test executable: a static initializer that, on Windows,
# disables the modal crash/assert dialogs which would otherwise hang a failing
# test until ctest's watchdog kills it. Compiles to nothing off Windows.
set(WXM_TEST_SETUP "${CMAKE_CURRENT_SOURCE_DIR}/wxm_test_setup.cpp")

# groupcell_test_stubs.cpp must stay a translation unit of its own, so keep a
# unity build from merging it into one with the test that links it. It exists
# to supply the main.cpp symbols the app references but the tests exclude --
# among them wxGetApp(), which it defines as returning MyApp&. Nearly every
# test file here declares its own via wxDECLARE_APP(TestApp), i.e. the same
# function returning TestApp&, and two return types for one symbol in a single
# translation unit is an outright error ("ambiguating new declaration"). The
# two only coexist because they are compiled apart and never linked into the
# same definition, which is precisely what this property preserves.
set_source_files_properties(
  "${CMAKE_CURRENT_SOURCE_DIR}/groupcell_test_stubs.cpp"
  PROPERTIES SKIP_UNITY_BUILD_INCLUSION ON)

# On Windows a test executable needs an application manifest, or the loader
# binds COMCTL32 to the legacy 5.82 assembly, which lacks the window-subclassing
# entry points wx's GUI code imports, and refuses to start it at all. See
# wxm_test_manifest.rc for the full story.
#
# Only for the tests that are built standalone, though. The ones that link the
# wxmTestApp object library already get wx's resources from src/wxmaxima.rc,
# which is part of that library; adding a second copy makes the linker fail with
# "duplicate resource" for every bitmap and icon in it. Cygwin builds no PE
# resources at all.
if(WIN32 AND NOT CYGWIN)
    set(WXM_TEST_MANIFEST "${CMAKE_CURRENT_SOURCE_DIR}/wxm_test_manifest.rc")
else()
    set(WXM_TEST_MANIFEST "")
endif()

# GUI tests are started through the headless wrapper, which supplies an isolated
# display and refuses to fall back to the developer's desktop. It is a POSIX
# shell script, though, and Windows cannot execute one: ctest reports
# BAD_COMMAND and the test never runs. Windows runners have a real desktop
# session anyway - which is exactly what the EnsureDisplay() helpers this
# replaced said in their own "#ifndef _WIN32" - so there the executable is
# started directly. An empty launcher expands to nothing in the COMMAND below.
if(WIN32)
    set(WXM_TEST_LAUNCHER "")
else()
    set(WXM_TEST_LAUNCHER "${WXM_TEST_WRAPPER}")
endif()

if(MINGW)
    # Statically link the GCC/C++/winpthread runtimes into the test executables.
    # Otherwise each exe depends on libstdc++-6.dll, libgcc_s_seh-1.dll and
    # libwinpthread-1.dll being found at launch; if the loader cannot find one it
    # pops a modal "the code execution cannot proceed" dialog *before main()*,
    # which under ctest just hangs the test until the watchdog kills it -- the
    # "every unit test times out with no output" symptom seen on the Windows CI.
    # An in-process SetErrorMode() cannot help: the loader runs before our code.
    # Static linking makes the test exes self-contained and removes the failure
    # mode. add_link_options() applies to every target defined below it here.
    add_link_options(-static)
endif()

add_executable(test_CellPtr test_CellPtr.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_link_libraries(test_CellPtr PRIVATE ${wxWidgets_LIBRARIES})
add_test(CellPtr test_CellPtr)

add_executable(test_SqrtCell test_SqrtCell.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_link_libraries(test_SqrtCell PRIVATE ${wxWidgets_LIBRARIES})
add_test(SqrtCell test_SqrtCell)

add_executable(test_ImgCell test_ImgCell.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_link_libraries(test_ImgCell PRIVATE ${wxWidgets_LIBRARIES})
add_test(ImgCell test_ImgCell)

if(WXM_SANITIZE)
    # These three tests build a deliberately partial class universe: they
    # #include a hand-picked set of src/ files (via TestStubs.cpp) and leave
    # e.g. EditorCell.cpp out. UBSan's vptr check emits a reference to the
    # std::type_info of every polymorphic class accessed through a pointer -
    # a symbol that is only defined next to the class's vtable in the .cpp
    # that was left out, so the sanitized link fails with "undefined
    # reference to typeinfo for EditorCell" (whether it does depends on the
    # GCC version's codegen; GCC 14 emits it, 15 doesn't). The vptr check is
    # meaningless for these stubbed builds anyway, so switch it off for them.
    target_compile_options(test_CellPtr PRIVATE -fno-sanitize=vptr)
    target_compile_options(test_SqrtCell PRIVATE -fno-sanitize=vptr)
    target_compile_options(test_ImgCell PRIVATE -fno-sanitize=vptr)
endif()

add_executable(test_AFontSize test_AFontSize.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_link_libraries(test_AFontSize PRIVATE ${wxWidgets_LIBRARIES})
#target_compile_features(test_ImgCell PUBLIC cxx_std_14)
add_test(AFontSize test_AFontSize)

add_executable(test_DiffAlgorithm test_DiffAlgorithm.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_link_libraries(test_DiffAlgorithm PRIVATE ${wxWidgets_LIBRARIES})
add_test(DiffAlgorithm test_DiffAlgorithm)

# The MCP server's Origin/Host checks are plain C++ (see mcp/McpRequestGuard.h),
# and tested whether or not the AI tools are built.
add_executable(test_McpRequestGuard test_McpRequestGuard.cpp
    ${CMAKE_SOURCE_DIR}/src/mcp/McpRequestGuard.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_McpRequestGuard PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_McpRequestGuard PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME McpRequestGuard
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_McpRequestGuard>")

# The diff viewer's scroll-sync geometry is GUI-free (see dialogs/DiffScrollSync),
# so it is tested directly, without the heavy wxmTestApp object library.
add_executable(test_DiffScrollSync test_DiffScrollSync.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_link_libraries(test_DiffScrollSync PRIVATE ${wxWidgets_LIBRARIES})
add_test(DiffScrollSync test_DiffScrollSync)

# The worksheet's virtual-size arithmetic (extracted from Worksheet::AdjustSize)
# is GUI-free (see WorksheetSizeMath.h), so it is tested directly.
add_executable(test_WorksheetSizeMath test_WorksheetSizeMath.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_link_libraries(test_WorksheetSizeMath PRIVATE ${wxWidgets_LIBRARIES})
add_test(WorksheetSizeMath test_WorksheetSizeMath)

# The parser for the <variables> XML Maxima sends (extracted from
# wxMaxima::ReadVariables) is GUI-free, so it is tested directly too.
add_executable(test_MaximaVariableUpdates
    test_MaximaVariableUpdates.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_link_libraries(test_MaximaVariableUpdates PRIVATE ${wxWidgets_LIBRARIES})
add_test(MaximaVariableUpdates test_MaximaVariableUpdates)

# The sbcl-LDB recognition helpers (LdbSupport) are GUI-free, so they are tested
# directly against captured stdout/stderr text.
add_executable(test_LdbSupport test_LdbSupport.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_LdbSupport PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_LdbSupport PRIVATE ${wxWidgets_LIBRARIES})
add_test(LdbSupport test_LdbSupport)

# The keywords context-sensitive help finds in wxMaxima's own manual: checked
# against the manuals in info/, whose hand-written anchors have to match them.
add_executable(test_WxMaximaManualAnchors test_WxMaximaManualAnchors.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_WxMaximaManualAnchors PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_compile_definitions(test_WxMaximaManualAnchors PRIVATE WXM_SOURCE_DIR="${CMAKE_SOURCE_DIR}")
target_link_libraries(test_WxMaximaManualAnchors PRIVATE ${wxWidgets_LIBRARIES})
add_test(WxMaximaManualAnchors test_WxMaximaManualAnchors)

# Why the integrated help browser is or isn't available (GH #2481). Prints
# the diagnosis, so the Windows CI log shows what the shipped build has.
add_executable(test_HelpBrowserDiagnosis test_HelpBrowserDiagnosis.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_link_libraries(test_HelpBrowserDiagnosis PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME HelpBrowserDiagnosis COMMAND test_HelpBrowserDiagnosis -s)

# The Maxima-protocol helpers (MaximaProtocol) - prompt classification and the
# blank-command predicate - are GUI-free, so they are tested directly against
# captured prompt/command strings.
add_executable(test_MaximaProtocol test_MaximaProtocol.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_MaximaProtocol PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_MaximaProtocol PRIVATE ${wxWidgets_LIBRARIES})
add_test(MaximaProtocol test_MaximaProtocol)

# Which words of a wizard's command get a "Help on" button: pure text
# analysis, so it needs neither a GUI nor a manual.
add_executable(test_WizardHelpKeywords test_WizardHelpKeywords.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_WizardHelpKeywords PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_WizardHelpKeywords PRIVATE ${wxWidgets_LIBRARIES})
add_test(WizardHelpKeywords test_WizardHelpKeywords)

# Every standard wizard's command rule uses exactly the fields it has, and
# every menu entry it lists finds it (wxm::WizardCatalog). No GUI needed.
add_executable(test_WizardCatalog test_WizardCatalog.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_WizardCatalog PRIVATE ${CMAKE_SOURCE_DIR}/src ${CMAKE_BINARY_DIR}/src)
target_link_libraries(test_WizardCatalog PRIVATE ${wxWidgets_LIBRARIES})
# The wizards that aren't in the catalog are checked in the source itself.
target_compile_definitions(test_WizardCatalog PRIVATE
    WXM_SOURCE_DIR="${CMAKE_SOURCE_DIR}/src")
add_test(WizardCatalog test_WizardCatalog)

# Every id of EventIDs' id ranges stays reserved after the menu using it is
# gone, so the next window's or popup's menu can use it again (GH #2660).
# Needs no GUI: it uses the ids the way a menu item does, via wxWindowIDRef.
add_executable(test_EventIdRanges test_EventIdRanges.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_EventIdRanges PRIVATE ${CMAKE_SOURCE_DIR}/src ${CMAKE_BINARY_DIR}/src)
target_link_libraries(test_EventIdRanges PRIVATE ${wxWidgets_LIBRARIES})
add_test(EventIdRanges test_EventIdRanges)

# The Matrix menu's wizards put each field where its label says (GH #647).
add_executable(test_MatrixWizardRules test_MatrixWizardRules.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_MatrixWizardRules PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_MatrixWizardRules PRIVATE ${wxWidgets_LIBRARIES})
add_test(MatrixWizardRules test_MatrixWizardRules)

# Keyed on WXM_AI_TOOLS_REQUESTED, not WXM_USE_AI_TOOLS: this test needs
# nothing from wxWidgets 3.3.4, which the AI tools themselves require (see
# the top-level CMakeLists.txt).
if(WXM_AI_TOOLS_REQUESTED)
# AiProvider's request-building/response-parsing (the AI chat sidebar's
# per-provider HTTP shapes) is pure JSON in and out, so it is tested
# directly, the same way as MaximaProtocol above -- the actual network call
# (wxWebRequest-based) needs a live Xvfb session instead -- see the
# wxmaxima-ai-tools skill.
add_executable(test_AiProvider test_AiProvider.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_AiProvider PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_AiProvider PRIVATE ${wxWidgets_LIBRARIES})
add_test(AiProvider test_AiProvider)
endif()

# Guards the wxWidgets 3.3 "item" assert that wxMenu::GetHelpString() trips when
# a highlighted menu id is not an item of that menu (seen mainly via the Windows
# native menu code). MenuHelpString() is a tiny GUI-object helper, so it is
# tested directly -- and, crucially, the Windows CI's `ctest -L unittest` step
# runs this even though it drives no GUI, giving Gunter (who has no Windows box)
# a check for a Windows-surfacing bug.
# A perspective saved by an older wxMaxima records the worksheet (centre) pane
# at a dock row wxAUI rejects, which makes LoadPerspective() silently discard
# that pane's stored geometry -- and abort outright in a debug build. The
# repair is a pure string transform over wxAUI's own saved format, so it is
# tested directly, with no AUI and no GUI involved.
add_executable(test_AuiPerspectiveRepair
    test_AuiPerspectiveRepair.cpp ${CMAKE_SOURCE_DIR}/src/AuiPerspectiveRepair.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_AuiPerspectiveRepair PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_AuiPerspectiveRepair PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME AuiPerspectiveRepair
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_AuiPerspectiveRepair>")

# Where a number gets the gaps between its digit groups (GH #192) is decided by
# a pure function over the number's text, tested directly with no GUI.
add_executable(test_DigitGrouping
    test_DigitGrouping.cpp ${CMAKE_SOURCE_DIR}/src/DigitGrouping.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_DigitGrouping PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_DigitGrouping PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME DigitGrouping
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_DigitGrouping>")

# Where macOS looks for Maxima and gnuplot: the prefix wxMaxima was configured
# with (a package manager's own), then Homebrew's and MacPorts' (GH #1347).
add_executable(test_PackagePrefixes
    test_PackagePrefixes.cpp ${CMAKE_SOURCE_DIR}/src/PackagePrefixes.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_PackagePrefixes PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_PackagePrefixes PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME PackagePrefixes
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_PackagePrefixes>")

# Touchpads and high-resolution wheels (wxGTK on Wayland) send many small
# wheel events; WheelSteps adds them up to whole steps so scrolling over a
# selected animation doesn't advance a frame per event.
add_executable(test_WheelSteps
    test_WheelSteps.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_WheelSteps PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_WheelSteps PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME WheelSteps
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_WheelSteps>")

# What a worksheet tab carries while dragged to another window (GH #2883)
add_executable(test_TabDragPayload
    test_TabDragPayload.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_TabDragPayload PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_TabDragPayload PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME TabDragPayload
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_TabDragPayload>")

# Which Maxima statuses put an icon on a worksheet's tab (GH #2883)
add_executable(test_TabStatusMarker
    test_TabStatusMarker.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_TabStatusMarker PRIVATE ${CMAKE_SOURCE_DIR}/src ${CMAKE_BINARY_DIR}/src)
target_link_libraries(test_TabStatusMarker PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME TabStatusMarker
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_TabStatusMarker>")

# A tab's close button and a middle click on a tab ask wxMaxima to close the
# tab instead of letting wxAuiNotebook delete the worksheet (GH #2883)
add_executable(test_TabCloseRequest
    test_TabCloseRequest.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_TabCloseRequest PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_TabCloseRequest PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME TabCloseRequest
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_TabCloseRequest>")

# The CPU time of the Maxima process, from the text in /proc/<pid>/stat
add_executable(test_ProcStat
    test_ProcStat.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_ProcStat PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_ProcStat PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME ProcStat
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_ProcStat>")

# What Maxima's process writes to its stdout and stderr
add_executable(test_MaximaConsole
    test_MaximaConsole.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_MaximaConsole PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_MaximaConsole PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME MaximaConsole
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_MaximaConsole>")

# What wxMaxima logs before its log window exists is held by wxm::EarlyLog
# instead of wxWidgets' default wxLogGui, which showed it in a modal message
# box when the log window was created and hung the first --batch run of every
# Windows CI job.
add_executable(test_EarlyLog
    test_EarlyLog.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_EarlyLog PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_EarlyLog PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME EarlyLog
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_EarlyLog>")

# Closing the last wxMaxima window ends the program even if hidden top-level
# windows remain: on Windows a desktop notification's hidden window kept
# --batch runs alive until ctest's timeout.
add_executable(test_LastWindowExit
    test_LastWindowExit.cpp ${CMAKE_SOURCE_DIR}/src/LastWindowExit.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_LastWindowExit PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_LastWindowExit PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME LastWindowExit
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_LastWindowExit>")

# A --batch run over several files evaluates only a few of them at a time;
# they used to be started all at once, each with a Maxima of its own.
add_executable(test_BatchQueue
    test_BatchQueue.cpp ${CMAKE_SOURCE_DIR}/src/BatchQueue.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_BatchQueue PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_BatchQueue PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME BatchQueue
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_BatchQueue>")

# The "Save As" dialog has to propose a file name whose extension agrees with
# the file type it shows: wxGTK appends the first type's extension to a name
# that has none, and a .wxm document got saved as .wxmx (GH #2440).
add_executable(test_SaveAsDefaults
    test_SaveAsDefaults.cpp ${CMAKE_SOURCE_DIR}/src/SaveAsDefaults.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_SaveAsDefaults PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_SaveAsDefaults PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME SaveAsDefaults
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_SaveAsDefaults>")

# The main toolbar's height follows from its contents, but wxAUI restores the
# one the previous session stored over it -- and on MS Windows rescales that
# stored value on every DPI change, so it can drift a pixel per session.
# SetToolbarPaneProperties() takes it from the toolbar again after loading.
add_executable(test_ToolbarPane
    test_ToolbarPane.cpp ${CMAKE_SOURCE_DIR}/src/ToolbarPane.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_ToolbarPane PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_ToolbarPane PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME ToolbarPane
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_ToolbarPane>")

# Character formatting in text cells (GH #492): how formats follow an edit and
# how they are saved to and read from .wxmx is pure string/XML code, so it is
# tested directly.
add_executable(test_TextFormat
    test_TextFormat.cpp ${CMAKE_SOURCE_DIR}/src/cells/TextFormat.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_TextFormat PRIVATE ${CMAKE_SOURCE_DIR}/src/cells)
target_link_libraries(test_TextFormat PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME TextFormat
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_TextFormat>")

# Where in a code cell Maxima's "incorrect syntax" message points (GH #289)
# is read from Maxima's output text by a pure string function, so it is
# tested directly.
add_executable(test_SyntaxErrorLocation
    test_SyntaxErrorLocation.cpp ${CMAKE_SOURCE_DIR}/src/SyntaxErrorLocation.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_SyntaxErrorLocation PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_SyntaxErrorLocation PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME SyntaxErrorLocation
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_SyntaxErrorLocation>")

# Translating Maxima code for "Copy for FriCAS"; GUI-free
add_executable(test_MaximaToFriCAS
    test_MaximaToFriCAS.cpp ${CMAKE_SOURCE_DIR}/src/MaximaToFriCAS.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_MaximaToFriCAS PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_MaximaToFriCAS PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME MaximaToFriCAS
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_MaximaToFriCAS>")

# Turning a plot's gnuplot script into one that writes a PDF, for the LaTeX
# export's vector plots; GUI-free and needs no gnuplot
add_executable(test_GnuplotPdf
    test_GnuplotPdf.cpp ${CMAKE_SOURCE_DIR}/src/GnuplotPdf.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_GnuplotPdf PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_GnuplotPdf PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME GnuplotPdf
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_GnuplotPdf>")

# The Typst export's escaping and grouping rules (GH #2687), GUI-free
add_executable(test_TypstMarkup
    test_TypstMarkup.cpp ${CMAKE_SOURCE_DIR}/src/TypstMarkup.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_TypstMarkup PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_TypstMarkup PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME TypstMarkup
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_TypstMarkup>")

# Converting LaTeX and MathML maths to Maxima commands (GH #932, GH #760)
# needs neither a GUI nor Maxima, so it is tested directly.
add_executable(test_MathImport
    test_MathImport.cpp ${CMAKE_SOURCE_DIR}/src/MathImport.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_MathImport PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_MathImport PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME MathImport
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_MathImport>")

# How Maxima's output gets from the socket thread to the GUI without keeping
# the GUI from handling input (GH #2594) is GUI-free, so tested directly.
add_executable(test_MaximaItemQueue
    test_MaximaItemQueue.cpp ${CMAKE_SOURCE_DIR}/src/MaximaItemQueue.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_MaximaItemQueue PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_MaximaItemQueue PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME MaximaItemQueue
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_MaximaItemQueue>")

# What a sidebar symbol is (a letter with its combining accents) and the
# keyboard shortcuts that type symbols (GH #2578) are GUI-free, so tested
# directly.
add_executable(test_SymbolShortcuts
    test_SymbolShortcuts.cpp ${CMAKE_SOURCE_DIR}/src/SymbolShortcuts.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_SymbolShortcuts PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_SymbolShortcuts PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME SymbolShortcuts
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_SymbolShortcuts>")

# The UI language list (GH #849): each language under its own name, so it
# can be found whatever the UI language is. GUI-free.
add_executable(test_UiLanguages
    test_UiLanguages.cpp ${CMAKE_SOURCE_DIR}/src/UiLanguages.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_UiLanguages PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_UiLanguages PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME UiLanguages
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_UiLanguages>")

# What --screenshot-of may name is a pure string function. GUI-free.
add_executable(test_ScreenshotTarget
    test_ScreenshotTarget.cpp ${CMAKE_SOURCE_DIR}/src/Screenshot.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_ScreenshotTarget PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_ScreenshotTarget PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME ScreenshotTarget
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_ScreenshotTarget>")

# The animated-PNG writer the animated screenshots use: chunk layout, CRCs,
# sequence numbers, and that a plain PNG reader sees the still. GUI-free.
add_executable(test_Apng
    test_Apng.cpp ${CMAKE_SOURCE_DIR}/src/Apng.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_Apng PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_Apng PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME Apng
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_Apng>")

# The animated-PNG reader: round trip through the writer, and hand-made files
# for blending, disposal and the size limits. GUI-free.
add_executable(test_ApngReader
    test_ApngReader.cpp ${CMAKE_SOURCE_DIR}/src/ApngReader.cpp
    ${CMAKE_SOURCE_DIR}/src/Apng.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_ApngReader PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_ApngReader PRIVATE ${wxWidgets_LIBRARIES})
target_compile_definitions(test_ApngReader PRIVATE
    WXM_APNG_FIXTURE="${CMAKE_CURRENT_SOURCE_DIR}/fixtures/apng_palette_pillow.png")
add_test(NAME ApngReader
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_ApngReader>")

# --language has to be found before the command line is parsed, since the
# parser's own messages need the language; that look at the arguments is a
# pure string function. GUI-free.
add_executable(test_CommandLinePrescan
    test_CommandLinePrescan.cpp ${CMAKE_SOURCE_DIR}/src/CommandLinePrescan.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_CommandLinePrescan PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_CommandLinePrescan PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME CommandLinePrescan
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_CommandLinePrescan>")

# Which files wxMaxima agrees to open from the command line, the desktop or
# the Finder (opening wxmaxima.exe and its DLLs used to start a window and a
# Maxima per file) is decided GUI-free, so it is tested directly.
# Which programs wxMaxima runs as gnuplot without asking (GnuplotProgram.h).
add_executable(test_GnuplotProgram
    test_GnuplotProgram.cpp ${CMAKE_SOURCE_DIR}/src/GnuplotProgram.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_GnuplotProgram PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_GnuplotProgram PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME GnuplotProgram
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_GnuplotProgram>")

add_executable(test_FileOpenKind
    test_FileOpenKind.cpp ${CMAKE_SOURCE_DIR}/src/FileOpenKind.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_FileOpenKind PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_FileOpenKind PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME FileOpenKind
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_FileOpenKind>")

# cmake/WxmEmbed.cmake: a fixture compiled in both ways a compiler can get
# (its own, and the generated array that MSVC needs), compared byte for byte.
add_executable(test_EmbeddedResource test_EmbeddedResource.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_EmbeddedResource PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_compile_definitions(test_EmbeddedResource PRIVATE
    "WXM_EMBED_FIXTURE_DIR=\"${CMAKE_CURRENT_SOURCE_DIR}/embed_fixtures\"")
target_link_libraries(test_EmbeddedResource PRIVATE ${wxWidgets_LIBRARIES})
foreach(fixture sample empty)
    wxm_embed_file(test_EmbeddedResource test_${fixture}_default
        "${CMAKE_CURRENT_SOURCE_DIR}/embed_fixtures/${fixture}.bin")
    wxm_embed_file(test_EmbeddedResource test_${fixture}_array
        "${CMAKE_CURRENT_SOURCE_DIR}/embed_fixtures/${fixture}.bin" METHOD array)
endforeach()
add_test(NAME EmbeddedResource
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_EmbeddedResource>")

# The translations compiled into the binary (src/EmbeddedTranslations.h).
# With WXM_EMBED_TRANSLATIONS the real archive is linked in, too.
add_executable(test_EmbeddedTranslations test_EmbeddedTranslations.cpp
    ${CMAKE_SOURCE_DIR}/src/EmbeddedArchive.cpp
    ${CMAKE_SOURCE_DIR}/src/EmbeddedTranslations.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_EmbeddedTranslations PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_EmbeddedTranslations PRIVATE ${wxWidgets_LIBRARIES})
if(WXM_EMBED_TRANSLATIONS)
    target_compile_definitions(test_EmbeddedTranslations PRIVATE WXM_TEST_REAL_TRANSLATIONS)
    wxm_embed_file(test_EmbeddedTranslations test_translations
        "${CMAKE_BINARY_DIR}/embedded/translations.zip" AFTER wxm_translations_zip)
endif()
add_test(NAME EmbeddedTranslations
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_EmbeddedTranslations>")

# The HTML manual compiled into the binary (src/EmbeddedHelp.h). With
# WXM_EMBED_HELP the real archive is linked in and checked, too.
add_executable(test_EmbeddedHelp test_EmbeddedHelp.cpp
    ${CMAKE_SOURCE_DIR}/src/EmbeddedArchive.cpp
    ${CMAKE_SOURCE_DIR}/src/EmbeddedHelp.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_EmbeddedHelp PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_EmbeddedHelp PRIVATE ${wxWidgets_LIBRARIES})
if(WXM_EMBED_HELP)
    target_compile_definitions(test_EmbeddedHelp PRIVATE WXM_TEST_REAL_MANUAL)
    wxm_embed_file(test_EmbeddedHelp test_manual
        "${CMAKE_BINARY_DIR}/embedded/manual.zip" AFTER wxm_manual_zip)
endif()
add_test(NAME EmbeddedHelp
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_EmbeddedHelp>")

# How the command line becomes settings needs nothing but wxBase. Some of its
# scenarios are what fuzz_cmdline (test/fuzz/) found.
add_executable(test_CommandLine
    test_CommandLine.cpp ${CMAKE_SOURCE_DIR}/src/CommandLine.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_CommandLine PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_CommandLine PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME CommandLine
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_CommandLine>")

# Where a line of plain text Maxima sends may be broken into lines is a pure
# string function, so it is tested directly.
add_executable(test_TextBreaks
    test_TextBreaks.cpp ${CMAKE_SOURCE_DIR}/src/TextBreaks.cpp
    ${CMAKE_SOURCE_DIR}/src/UrlDetection.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_TextBreaks PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_TextBreaks PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME TextBreaks
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_TextBreaks>")

# wxWidgets can't tell an SVG's own size, so we read it from the root
# element ourselves; a pure string function, tested directly.
add_executable(test_SvgSize
    test_SvgSize.cpp ${CMAKE_SOURCE_DIR}/src/SvgSize.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_SvgSize PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_SvgSize PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME SvgSize
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_SvgSize>")

# Which characters a font shows decides which buttons the Greek and symbols
# sidebars offer; the probe for it was a large part of the start-up time.
add_executable(test_FontRenderabilityCache
    test_FontRenderabilityCache.cpp ${CMAKE_SOURCE_DIR}/src/FontRenderabilityCache.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_FontRenderabilityCache PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_FontRenderabilityCache PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME FontRenderabilityCache
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_FontRenderabilityCache>")

# The time stamps wxMaxima logs while it starts (View > Toggle log window)
add_executable(test_StartupTimes
    test_StartupTimes.cpp ${CMAKE_SOURCE_DIR}/src/StartupTimes.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_StartupTimes PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_StartupTimes PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME StartupTimes
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_StartupTimes>")
# The test checks that the marks are copied to this file, too
set_tests_properties(StartupTimes PROPERTIES ENVIRONMENT
  "WXM_STARTUP_TIMES_FILE=${CMAKE_CURRENT_BINARY_DIR}/startup_times_test.txt")

# Plots are only made as SVG if wxWidgets' SVG renderer draws text, which
# only LunaSVG does; checked against what wx/setup.h says the renderer is,
# and so is the run-time probe telling NanoSVG and LunaSVG apart.
add_executable(test_SvgTextProbe
    test_SvgTextProbe.cpp ${CMAKE_SOURCE_DIR}/src/SvgBitmap.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_SvgTextProbe PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_SvgTextProbe PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME SvgTextProbe
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_SvgTextProbe>")

# wxMathML.lisp reaches Maxima squeezed into one line, comments stripped;
# checks that squeezing it loses no form.
add_executable(test_wxMathMLCmd
    test_wxMathMLCmd.cpp ${CMAKE_SOURCE_DIR}/src/wxMathml.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
add_dependencies(test_wxMathMLCmd build_wxMathML.h)
target_include_directories(test_wxMathMLCmd PRIVATE
    ${CMAKE_SOURCE_DIR}/src ${CMAKE_BINARY_DIR} ${CMAKE_BINARY_DIR}/src)
target_link_libraries(test_wxMathMLCmd PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME wxMathMLCmd
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_wxMathMLCmd>")

# The indentation of wrapped code, which is asked for line by line
add_executable(test_CodeIndentation
    test_CodeIndentation.cpp ${CMAKE_SOURCE_DIR}/src/CodeIndentation.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_CodeIndentation PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_CodeIndentation PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME CodeIndentation
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_CodeIndentation>")

# Link detection in text cells (GH #2396) is a pure string function shared by
# the display and the HTML/LaTeX exporters, so it is tested directly.
add_executable(test_UrlDetection
    test_UrlDetection.cpp ${CMAKE_SOURCE_DIR}/src/UrlDetection.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_UrlDetection PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_UrlDetection PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME UrlDetection
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_UrlDetection>")

# On MS Windows an interrupt has to find the shared-memory segment of the Lisp
# maxima.bat started, whose name contains the Lisp's pid (GH #2289). Finding
# the candidates is a pure walk over a process list, so it is tested directly.
add_executable(test_ProcessTree
    test_ProcessTree.cpp ${CMAKE_SOURCE_DIR}/src/ProcessTree.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_ProcessTree PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_ProcessTree PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME ProcessTree
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_ProcessTree>")

# How KillMaxima() waits for Maxima to end: a child that has ended, but whose
# exit status nobody collected yet, still "exists" for wxProcess::Exists().
add_executable(test_ChildProcess
    test_ChildProcess.cpp ${CMAKE_SOURCE_DIR}/src/ChildProcess.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_ChildProcess PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_ChildProcess PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME ChildProcess
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_ChildProcess>")

# The channel wxMaxima interrupts Maxima through (GH #2289): its handshake,
# and the channel over a real local socket with the test playing the Lisp.
# Also the auth= line Maxima's own connection may start with, which is checked
# with the same handshake.
add_executable(test_InterruptChannel
    test_InterruptChannel.cpp
    ${CMAKE_SOURCE_DIR}/src/InterruptChannelHandshake.cpp
    ${CMAKE_SOURCE_DIR}/src/MaximaAuthLine.cpp
    ${CMAKE_SOURCE_DIR}/src/MaximaInterruptChannel.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_InterruptChannel PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_InterruptChannel PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME InterruptChannel
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_InterruptChannel>")

# The troubleshooting dialog's checks (GH #2559): the helpers that read what
# a check found are pure functions, and the runner that starts Maxima is
# tested against this executable playing a broken or a working Maxima, so
# no Maxima is needed. Its [.maxima] scenarios, which use a real one, are
# registered in test/CMakeLists.txt.
add_executable(test_Troubleshooting
    test_Troubleshooting.cpp
    ${CMAKE_SOURCE_DIR}/src/TroubleshootingChecks.cpp
    ${CMAKE_SOURCE_DIR}/src/TroubleshootingRunner.cpp
    ${CMAKE_SOURCE_DIR}/src/GnuplotProgram.cpp
    ${CMAKE_SOURCE_DIR}/src/MaximaAuthLine.cpp
    ${CMAKE_SOURCE_DIR}/src/InterruptChannelHandshake.cpp
    ${CMAKE_SOURCE_DIR}/src/wxMathml.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
add_dependencies(test_Troubleshooting build_wxMathML.h)
target_include_directories(test_Troubleshooting PRIVATE
    ${CMAKE_SOURCE_DIR}/src ${CMAKE_BINARY_DIR} ${CMAKE_BINARY_DIR}/src)
target_link_libraries(test_Troubleshooting PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME Troubleshooting
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_Troubleshooting>")

add_executable(test_MenuHelpString
    test_MenuHelpString.cpp ${CMAKE_SOURCE_DIR}/src/MenuHelpString.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_link_libraries(test_MenuHelpString PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME MenuHelpString
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_MenuHelpString>")

# A floating find/replace sidebar or wizard can be widened, but not made
# higher than its contents (LimitFloatingPaneHeight()).
add_executable(test_FloatingPaneHeight
    test_FloatingPaneHeight.cpp ${CMAKE_SOURCE_DIR}/src/FloatingPaneHeight.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_FloatingPaneHeight PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_FloatingPaneHeight PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME FloatingPaneHeight
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_FloatingPaneHeight>")

# Guards the Greek/symbol sidebars' Buttonwrapsizer (a wxWrapSizer subclass that
# uses the protected m_availSize -- fragile across wx versions, broke wrapping on
# wx 3.0 and again on wx 3.3). Small, standalone: compiles the class directly.
add_executable(test_ButtonWrapSizer
    test_ButtonWrapSizer.cpp ${CMAKE_SOURCE_DIR}/src/sidebars/ButtonWrapSizer.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_link_libraries(test_ButtonWrapSizer PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME ButtonWrapSizer
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_ButtonWrapSizer>")

# The configuration dialog's style settings/sample worksheet splitter: which
# direction it splits in, and that it keeps (and remembers) a moved sash.
# wxm::RegisterAndRestore(): remembering a window's geometry without
# wxWidgets handing wxConfig an uninitialised int, which asserted at random.
add_executable(test_PersistentTLW
    test_PersistentTLW.cpp ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_PersistentTLW PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_PersistentTLW PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME PersistentTLW
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_PersistentTLW>")

add_executable(test_AdaptiveSplitter
    test_AdaptiveSplitter.cpp ${CMAKE_SOURCE_DIR}/src/dialogs/AdaptiveSplitter.cpp
    ${WXM_TEST_SETUP} ${WXM_TEST_MANIFEST})
target_include_directories(test_AdaptiveSplitter PRIVATE ${CMAKE_SOURCE_DIR}/src)
target_link_libraries(test_AdaptiveSplitter PRIVATE ${wxWidgets_LIBRARIES})
add_test(NAME AdaptiveSplitter
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_AdaptiveSplitter>")

# Layout/recalculation regression test. Unlike the tests above (which stub out
# GroupCell via TestStubs.cpp), this links the real application code through the
# wxmTestApp object library so it can exercise the genuine GroupCell/EditorCell
# recalculation pipeline.
if(TARGET wxmTestApp)
    # wxmTestApp is an OBJECT library (normally the very wxm_app the wxmaxima
    # executable links, see src/CMakeLists.txt, so its sources are compiled
    # once for both): linking it via $<TARGET_OBJECTS:...> (below) pulls in
    # its object files but not its own target_link_libraries() requirements,
    # so anything one of those objects needs - libfribidi for Bidi.cpp,
    # wxPdfDocument for PdfExport.cpp - has to be linked into each executable
    # below directly too.
    set(WXM_TESTAPP_EXTRA_LIBS "")
    if(TARGET Fribidi::Fribidi)
        list(APPEND WXM_TESTAPP_EXTRA_LIBS Fribidi::Fribidi)
    endif()
    if(WXM_USE_WXPDFDOC)
        list(APPEND WXM_TESTAPP_EXTRA_LIBS wxm_wxpdfdoc)
    endif()

    add_executable(test_GroupCellLayout
        test_GroupCellLayout.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_GroupCellLayout PUBLIC cxx_std_20)
    target_link_libraries(test_GroupCellLayout PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME GroupCellLayout
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_GroupCellLayout>")

    # Drives the full layout pipeline (RequestRecalculation ->
    # RecalculateIfNeeded -> virtual size pushed to a mock view) with real
    # GroupCells and a memory-DC Configuration but NO Worksheet window - the
    # payoff of the WorksheetLayout split.
    add_executable(test_WorksheetLayout
        test_WorksheetLayout.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_WorksheetLayout PUBLIC cxx_std_20)
    target_link_libraries(test_WorksheetLayout PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME WorksheetLayout
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_WorksheetLayout>")

    # Line-wrapping inside EditorCells: soft breaks must be derived layout
    # state that never alters or leaks out of the cell's content, for the
    # prose path and (once enabled) the code path.
    add_executable(test_EditorCellWrapping
        test_EditorCellWrapping.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_EditorCellWrapping PUBLIC cxx_std_20)
    target_link_libraries(test_EditorCellWrapping PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME EditorCellWrapping
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_EditorCellWrapping>")

    # Configuration::GetAsciiArtColumns() tells Maxima's own ASCII-art 2D/1D
    # printer ($linel) how many columns of the worksheet's monospace
    # ASCII-math font currently fit into the window (#1608).
    add_executable(test_AsciiArtLinel
        test_AsciiArtLinel.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_AsciiArtLinel PUBLIC cxx_std_20)
    target_link_libraries(test_AsciiArtLinel PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME AsciiArtLinel
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_AsciiArtLinel>")

    # Each worksheet session owns its settings (GH #2883, step 6): one
    # document's page settings stay its own, the user's reach every session.
    add_executable(test_WorksheetSessionConfig
        test_WorksheetSessionConfig.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_WorksheetSessionConfig PUBLIC cxx_std_20)
    target_link_libraries(test_WorksheetSessionConfig PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME WorksheetSessionConfig
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_WorksheetSessionConfig>")

    # What the caret does inside bidirectional text: a position in a Hebrew word
    # has to map to a point in the word's *drawn* order, which is the reverse of
    # the order it is stored in.
    add_executable(test_EditorCellBidi
        test_EditorCellBidi.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_EditorCellBidi PUBLIC cxx_std_20)
    target_link_libraries(test_EditorCellBidi PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    # Started through the headless wrapper rather than spawning an Xvfb of its
    # own, as the other GUI tests still do. The wrapper picks a free display
    # instead of a fixed :99 two tests can collide on, kills the server it
    # started, waits for it to be ready rather than sleeping, and refuses to
    # fall back to the developer's own desktop. It also keeps a system() call
    # out of the test, which is what flawfinder rightly objects to.
    add_test(NAME EditorCellBidi
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_EditorCellBidi>")

    # The toolbar's bold/italic/underline/strikethrough buttons on a text cell
    # (GH #492): formatting a selection, the format for what is typed next,
    # undo, and that bold text is laid out wider.
    add_executable(test_EditorCellFormat
        test_EditorCellFormat.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_EditorCellFormat PUBLIC cxx_std_20)
    target_link_libraries(test_EditorCellFormat PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME EditorCellFormat
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_EditorCellFormat>")

    # Real tab-character support: a '\t' is a single character in m_text,
    # expanded to the next 4-column stop only at draw/measure time
    # (NextTabStop()/GetLineWidth()), plus the Tab-key and Backspace behavior
    # that changed once a tab stopped being 1-4 literal spaces.
    add_executable(test_EditorCellTabs
        test_EditorCellTabs.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_EditorCellTabs PUBLIC cxx_std_20)
    target_link_libraries(test_EditorCellTabs PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME EditorCellTabs
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_EditorCellTabs>")

    # Characters wxString holds as two code units on MS Windows (an emoji):
    # the cursor keys, Backspace and Delete must not split them, and Alt+X
    # must not make half of one.
    add_executable(test_EditorCellSurrogates
        test_EditorCellSurrogates.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_EditorCellSurrogates PUBLIC cxx_std_20)
    target_link_libraries(test_EditorCellSurrogates PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME EditorCellSurrogates
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_EditorCellSurrogates>")

    # The gaps between digit groups of numbers in code cells (GH #192): the
    # caret, clicks and the selection have to allow for gaps the text itself
    # doesn't contain.
    add_executable(test_EditorCellDigitGroups
        test_EditorCellDigitGroups.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_EditorCellDigitGroups PUBLIC cxx_std_20)
    target_link_libraries(test_EditorCellDigitGroups PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME EditorCellDigitGroups
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_EditorCellDigitGroups>")

    # The marks a code cell shows where Maxima reported an error (GH #289):
    # painted where they were set, and only while the text is unchanged.
    add_executable(test_EditorCellErrorMarks
        test_EditorCellErrorMarks.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_EditorCellErrorMarks PUBLIC cxx_std_20)
    target_link_libraries(test_EditorCellErrorMarks PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME EditorCellErrorMarks
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_EditorCellErrorMarks>")

    # Escaped brackets and quotes in code cells (GH #528): typing "a\(3"
    # adds no closing bracket, "\)" doesn't jump over a real ")", and the
    # bracket highlight ignores escaped ones.
    add_executable(test_EditorCellEscapedParens
        test_EditorCellEscapedParens.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_EditorCellEscapedParens PUBLIC cxx_std_20)
    target_link_libraries(test_EditorCellEscapedParens PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME EditorCellEscapedParens
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_EditorCellEscapedParens>")

    # Comments in code cells get their closer auto-inserted like brackets
    # do (GH #1641), but not inside strings or text cells.
    add_executable(test_EditorCellAutoCloseComments
        test_EditorCellAutoCloseComments.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_EditorCellAutoCloseComments PUBLIC cxx_std_20)
    target_link_libraries(test_EditorCellAutoCloseComments PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME EditorCellAutoCloseComments
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_EditorCellAutoCloseComments>")

    # Links in text cells (GH #2396): that they become snippets of their own,
    # that a point over one finds it and one beside it doesn't, and that the
    # LaTeX export writes them as \url{}.
    add_executable(test_EditorCellLinks
        test_EditorCellLinks.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_EditorCellLinks PUBLIC cxx_std_20)
    target_link_libraries(test_EditorCellLinks PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME EditorCellLinks
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_EditorCellLinks>")

    # How text cells and headings are escaped for the LaTeX export.
    add_executable(test_EditorCellToTeX
        test_EditorCellToTeX.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_EditorCellToTeX PUBLIC cxx_std_20)
    target_link_libraries(test_EditorCellToTeX PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME EditorCellToTeX
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_EditorCellToTeX>")

    # Which toolbar buttons are active: Redo used to switch the Undo button,
    # and re-created tools could stay active with nothing to act on.
    add_executable(test_ToolBarUndoRedo
        test_ToolBarUndoRedo.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_ToolBarUndoRedo PUBLIC cxx_std_20)
    target_link_libraries(test_ToolBarUndoRedo PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME ToolBarUndoRedo
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_ToolBarUndoRedo>")

    # The toolbar's sections in a stored order, every one of them hideable,
    # and the configuration dialogue's "Toolbar" tab that reorders them.
    add_executable(test_ToolBarSections
        test_ToolBarSections.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_ToolBarSections PUBLIC cxx_std_20)
    target_link_libraries(test_ToolBarSections PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME ToolBarSections
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_ToolBarSections>")

    # Logic-level regression tests for the custom wxAccessible classes (worksheet
    # and toolbar). They only assert where wxUSE_ACCESSIBILITY is set (the Windows
    # CI); elsewhere they compile out to a harness sanity check. This catches the
    # accessibility-logic bugs (orphaned accessible, wrong role, invisible tools)
    # in CI instead of via the multi-day screen-reader feedback loop.
    add_executable(test_Accessibility
        test_Accessibility.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_Accessibility PUBLIC cxx_std_20)
    target_link_libraries(test_Accessibility PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME Accessibility
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_Accessibility>")

    # wxAuiToolBar doesn't repaint when a tool is enabled or its icon changes;
    # ToolBar has to, or the "follow" button looks disabled until hovered.
    add_executable(test_ToolBarRefresh
        test_ToolBarRefresh.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_ToolBarRefresh PUBLIC cxx_std_20)
    target_link_libraries(test_ToolBarRefresh PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME ToolBarRefresh
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_ToolBarRefresh>")

    # wxQt 3.2 knows no toolbar icon size; our SVG icons must still get
    # pixels, or a disabled tool fails an assertion on every repaint (GH #2483).
    add_executable(test_ArtProviderSizeHint
        test_ArtProviderSizeHint.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_ArtProviderSizeHint PUBLIC cxx_std_20)
    target_link_libraries(test_ArtProviderSizeHint PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME ArtProviderSizeHint
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_ArtProviderSizeHint>")

    # Guards everything a .wxm file (= the copy-to-clipboard path) can hold --
    # images in several formats, every text cell type, code cell answers and the
    # send-known-answers flag -- surviving the TreeToWXM/TreeFromWXM round-trip.
    add_executable(test_WXMRoundtrip
        test_WXMRoundtrip.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_WXMRoundtrip PUBLIC cxx_std_20)
    target_link_libraries(test_WXMRoundtrip PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    # The .wxm the wxm_loads_in_maxima test loads into Maxima (GH #1907)
    target_compile_definitions(test_WXMRoundtrip PRIVATE
        WXM_INJECTION_SAMPLE="${CMAKE_SOURCE_DIR}/test/wxm_comment_injection.wxm"
        WXM_APNG_FIXTURE="${CMAKE_CURRENT_SOURCE_DIR}/fixtures/apng_palette_pillow.png")
    add_test(NAME WXMRoundtrip
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_WXMRoundtrip>")

    # --print-wxm/--textdiff (WorksheetText.cpp): its cell-free .wxmx reader
    # must print exactly what saving each test worksheet as .wxm writes.
    add_executable(test_WorksheetText
        test_WorksheetText.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_WorksheetText PUBLIC cxx_std_20)
    target_link_libraries(test_WorksheetText PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    target_compile_definitions(test_WorksheetText PRIVATE
        WXM_TEST_DIR="${CMAKE_SOURCE_DIR}/test")
    add_test(NAME WorksheetText
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_WorksheetText>")

    # Guards a plain .mac file (Format::TreeToWXM(cell, wxm=false) /
    # Format::ParseMACContents(), the code ExportToMAC()/OpenMACFile() use)
    # surviving wxMaxima's open/save round-trip byte-for-byte, focused on tab
    # characters -- the concrete case that used to get silently rewritten to
    # spaces.
    add_executable(test_MACRoundtrip
        test_MACRoundtrip.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_MACRoundtrip PUBLIC cxx_std_20)
    target_link_libraries(test_MACRoundtrip PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME MACRoundtrip
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_MACRoundtrip>")

    # Round-trip guard for the .wxmx content.xml (the MathML-like math format):
    # parsing a content.xml into a cell tree and serialising it back must be a
    # fixed point, over the real corpus plus a crafted all-math-classes fragment.
    add_executable(test_WXMXRoundtrip
        test_WXMXRoundtrip.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_WXMXRoundtrip PUBLIC cxx_std_20)
    target_compile_definitions(test_WXMXRoundtrip PRIVATE
        WXM_CORPUS_DIR="${CMAKE_SOURCE_DIR}/test/fuzz/corpus_mathparser")
    target_link_libraries(test_WXMXRoundtrip PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME WXMXRoundtrip
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_WXMXRoundtrip>")

    # Safety net for extracting the export/serialization cluster out of
    # Worksheet: loads the real math corpus plus sentinel cells into a live
    # Worksheet, runs ExportToHTML/TeX/MAC and the selection-to-string
    # converters twice each, and requires byte-identical, content-complete
    # output. WXM_EXPORT_DUMP_DIR=<dir> keeps the files for a before/after
    # `diff -r` around the refactor.
    add_executable(test_WorksheetExport
        test_WorksheetExport.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_WorksheetExport PUBLIC cxx_std_20)
    target_compile_definitions(test_WorksheetExport PRIVATE
        WXM_CORPUS_DIR="${CMAKE_SOURCE_DIR}/test/fuzz/corpus_mathparser"
        WXM_TESTFILES_DIR="${CMAKE_SOURCE_DIR}/test/automatic_test_files")
    target_link_libraries(test_WorksheetExport PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME WorksheetExport
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_WorksheetExport>")

    # The PDF export: Greek/maths glyphs via font fallback, embedded fonts,
    # tagged PDF (see src/graphical_io/PdfExport.h).
    add_executable(test_PdfExport
        test_PdfExport.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_PdfExport PUBLIC cxx_std_20)
    target_link_libraries(test_PdfExport PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME PdfExport
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_PdfExport>")

    # The page breaking printing and the PDF export share
    # (src/graphical_io/PageBreaks.h), and printing with it.
    add_executable(test_PageBreaks
        test_PageBreaks.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_PageBreaks PUBLIC cxx_std_20)
    target_link_libraries(test_PageBreaks PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME PageBreaks
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_PageBreaks>")

    # Safety net for the multi-format clipboard / drag-export payload: builds
    # the real Copy()/CopyCells() data objects over a live document and pins
    # that their advertised formats are distinct (no wxDataFormat collision -
    # the class of bug that trips the clipboard assertion) and each round-trips.
    add_executable(test_WorksheetClipboard
        test_WorksheetClipboard.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_WorksheetClipboard PUBLIC cxx_std_20)
    target_compile_definitions(test_WorksheetClipboard PRIVATE
        WXM_CORPUS_DIR="${CMAKE_SOURCE_DIR}/test/fuzz/corpus_mathparser")
    target_link_libraries(test_WorksheetClipboard PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME WorksheetClipboard
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_WorksheetClipboard>")

    # Files attached to a worksheet, and what older versions see of them
    add_executable(test_Attachments
        test_Attachments.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_Attachments PUBLIC cxx_std_20)
    target_link_libraries(test_Attachments PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME Attachments
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_Attachments>")

    # Damaged or hostile images, animations and labels in a worksheet
    add_executable(test_WorksheetImages
        test_WorksheetImages.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_WorksheetImages PUBLIC cxx_std_20)
    target_link_libraries(test_WorksheetImages PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME WorksheetImages
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_WorksheetImages>")

    # The copy of a plot's gnuplot source and data an Image keeps: the size
    # limit, the round trip and stopping the compression half-way
    add_executable(test_ImageGnuplotSource
        test_ImageGnuplotSource.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_ImageGnuplotSource PUBLIC cxx_std_20)
    target_link_libraries(test_ImageGnuplotSource PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME ImageGnuplotSource
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_ImageGnuplotSource>")

    # The completion popup destroys itself only at the top of the handler
    # that ended the completion, never nested inside it (a use after free when
    # a chosen directory held a single file), and PageDown moves 8 entries.
    add_executable(test_AutocompletePopup
        test_AutocompletePopup.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_AutocompletePopup PUBLIC cxx_std_20)
    target_link_libraries(test_AutocompletePopup PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME AutocompletePopup
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_AutocompletePopup>")

    # GH #794: a middle-click pastes the primary selection, not the Ctrl+C
    # clipboard. Uses the real clipboard, so it needs a display.
    add_executable(test_PrimarySelectionPaste
        test_PrimarySelectionPaste.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_PrimarySelectionPaste PUBLIC cxx_std_20)
    target_link_libraries(test_PrimarySelectionPaste PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME PrimarySelectionPaste
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_PrimarySelectionPaste>")

    # Pins the right-click context menu (WorksheetContextMenu, extracted from
    # Worksheet::OnMouseRightDown): drives the main right-click states on a
    # real Worksheet and checks the expected menu entries appear.
    add_executable(test_WorksheetContextMenu
        test_WorksheetContextMenu.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_WorksheetContextMenu PUBLIC cxx_std_20)
    target_link_libraries(test_WorksheetContextMenu PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME WorksheetContextMenu
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_WorksheetContextMenu>")

    # Events that reach a Worksheet while its wxWindow base is being
    # destroyed (wxGTK4 sends a leave event then) must not reach handlers
    # that use the already-released configuration.
    add_executable(test_WorksheetTeardown
        test_WorksheetTeardown.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_WorksheetTeardown PUBLIC cxx_std_20)
    target_link_libraries(test_WorksheetTeardown PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME WorksheetTeardown
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_WorksheetTeardown>")

    # Pins MaximaTokenizer's handling of an identifier split by an escaped
    # newline (GH #898): both halves must stay one logical name for
    # function/variable/operator/keyword classification, even though a
    # newline still has to render as its own isolated token.
    add_executable(test_MaximaTokenizer
        test_MaximaTokenizer.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_MaximaTokenizer PUBLIC cxx_std_20)
    target_link_libraries(test_MaximaTokenizer PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME MaximaTokenizer
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_MaximaTokenizer>")

    # Pins the worksheet's two-cursor model (h-caret between cells XOR editor
    # cursor inside a cell; neither while cells are selected) ahead of the
    # WorksheetCursor extraction.
    add_executable(test_WorksheetCursor
        test_WorksheetCursor.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_WorksheetCursor PUBLIC cxx_std_20)
    target_link_libraries(test_WorksheetCursor PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME WorksheetCursor
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_WorksheetCursor>")

    # Pins the worksheet's find/replace behavior (wrap-around group loop,
    # prompt/editor/output order, start-from-cursor skip rules) ahead of the
    # WorksheetSearch extraction.
    add_executable(test_WorksheetFind
        test_WorksheetFind.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_WorksheetFind PUBLIC cxx_std_20)
    target_link_libraries(test_WorksheetFind PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME WorksheetFind
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_WorksheetFind>")

    # The find pane's settings: what is changed in the dialog survives the
    # dockable pane going away after it.
    add_executable(test_FindReplacePane
        test_FindReplacePane.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_FindReplacePane PUBLIC cxx_std_20)
    target_link_libraries(test_FindReplacePane PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME FindReplacePane
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_FindReplacePane>")

    # Pins Worksheet::TOCdnd() (the table of contents sidebar's drag-and-drop
    # reorder, GH #1524) and TableOfContents::ClampDropIndex(): a chapter
    # moves as a whole (taking its own content and nested sub-headings with
    # it), with no pre-existing worksheet selection required, and dropping
    # near the end of the list lands at the end rather than snapping back
    # near the drag's own start.
    add_executable(test_TableOfContentsDnD
        test_TableOfContentsDnD.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_TableOfContentsDnD PUBLIC cxx_std_20)
    target_link_libraries(test_TableOfContentsDnD PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME TableOfContentsDnD
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_TableOfContentsDnD>")

    # Pins Worksheet::AnonymizeCodeCells() (GH #1339): non-builtin
    # variable/function names in the selected code cells get replaced with a
    # random, collision-free, reproducible-within-the-run name, while Maxima
    # builtins, the tokenizer's hardcoded keywords, non-code cells and cells
    # outside the selection are left alone, all as a single undo step.
    add_executable(test_AnonymizeCodeCells
        test_AnonymizeCodeCells.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_AnonymizeCodeCells PUBLIC cxx_std_20)
    target_link_libraries(test_AnonymizeCodeCells PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME AnonymizeCodeCells
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_AnonymizeCodeCells>")

    # Pins "Forget known answers" (GH #1018): the answers remembered for
    # Maxima's questions are dropped for the cell under the cursor or the
    # selected cells, and for no other cell.
    add_executable(test_ForgetKnownAnswers
        test_ForgetKnownAnswers.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_ForgetKnownAnswers PUBLIC cxx_std_20)
    target_link_libraries(test_ForgetKnownAnswers PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME ForgetKnownAnswers
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_ForgetKnownAnswers>")

    # The tray icon's menu items must reach their handlers with an
    # AppIndicator tray, which redirects the menu's events to the icon.
    add_executable(test_TrayIcon
        test_TrayIcon.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_TrayIcon PUBLIC cxx_std_20)
    target_link_libraries(test_TrayIcon PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME TrayIcon
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_TrayIcon>")

    # The help sidebar knows whether anything has been loaded into it, so
    # that it can stay hidden until it has (see wxMaximaFrame's constructor).
    add_executable(test_HelpBrowserContent
        test_HelpBrowserContent.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_HelpBrowserContent PUBLIC cxx_std_20)
    target_link_libraries(test_HelpBrowserContent PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME HelpBrowserContent
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_HelpBrowserContent>")

    # The Unicode and the draw sidebar
    add_executable(test_InputSidebars
        test_InputSidebars.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_InputSidebars PUBLIC cxx_std_20)
    target_link_libraries(test_InputSidebars PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME InputSidebars
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_InputSidebars>")

    # Pins McpTools (src/mcp/McpTools.h), the MCP server's read-only
    # "worksheet context" tools: listing/reading cells, the table of
    # contents, whole sections, and the Variables sidebar's watchlist,
    # against a real headless Worksheet/Variablespane. See test_McpServer for the
    # transport.
    add_executable(test_McpTools
        test_McpTools.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_McpTools PUBLIC cxx_std_20)
    target_link_libraries(test_McpTools PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME McpTools
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_McpTools>")

    # The MCP server's transport: malformed requests, long answers
    add_executable(test_McpServer
        test_McpServer.cpp NativeRecv.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    set_source_files_properties(NativeRecv.cpp
        PROPERTIES SKIP_UNITY_BUILD_INCLUSION ON SKIP_PRECOMPILE_HEADERS ON)
    target_compile_features(test_McpServer PUBLIC cxx_std_20)
    target_link_libraries(test_McpServer PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    if(WIN32)
        target_link_libraries(test_McpServer PRIVATE ws2_32)
    endif()
    add_test(NAME McpServer
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_McpServer>")
    # The files wxMaxima autosaves unsaved worksheets to
    add_executable(test_PrivateTempFile
        test_PrivateTempFile.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_PrivateTempFile PUBLIC cxx_std_20)
    target_link_libraries(test_PrivateTempFile PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME PrivateTempFile
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_PrivateTempFile>")

    # Pins the "add cells to the evaluation queue" behavior (which visible code
    # cells each Add*ToEvaluationQueue enqueues, and where the h-caret lands)
    # ahead of the WorksheetEvalQueue extraction.
    add_executable(test_WorksheetEvalQueue
        test_WorksheetEvalQueue.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_WorksheetEvalQueue PUBLIC cxx_std_20)
    target_link_libraries(test_WorksheetEvalQueue PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME WorksheetEvalQueue
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_WorksheetEvalQueue>")

    # Command-level behavior of the EvaluationQueue: how a cell's input is split
    # into the commands sent to maxima one at a time, and how lisp/maxima mode
    # affects that. The GUI-free safety net for the planned prompt-driven queue
    # rewrite (drives GetCommand/RemoveFirst with a scriptable InLispMode).
    add_executable(test_EvalQueueCommands
        test_EvalQueueCommands.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_EvalQueueCommands PUBLIC cxx_std_20)
    target_link_libraries(test_EvalQueueCommands PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME EvalQueueCommands
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_EvalQueueCommands>")

    # Hardening/fuzz test for EditorCell's text-editing core: drives the real
    # key-event paths and checks the cursor/selection invariants after every op.
    add_executable(test_EditorCellInvariants
        test_EditorCellInvariants.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_EditorCellInvariants PUBLIC cxx_std_20)
    target_link_libraries(test_EditorCellInvariants PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME EditorCellInvariants
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_EditorCellInvariants>")

    # The directory-scanning half of the bash-like file-name completion:
    # openr()/load()/demo() file arguments complete against the directory the
    # partial currently points into, descending level by level.
    add_executable(test_Autocomplete
        test_Autocomplete.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_Autocomplete PUBLIC cxx_std_20)
    target_link_libraries(test_Autocomplete PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME Autocomplete
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_Autocomplete>")

    # Layout idempotency invariants: after zoom / canvas-size changes, the
    # converged layout must equal a fresh layout of the same content - catches
    # any cell that stays marked "recalculated" while holding stale geometry
    # (the MatrCell-after-deadline / ParenCell-spacing bug family).
    add_executable(test_LayoutInvariants
        test_LayoutInvariants.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_LayoutInvariants PUBLIC cxx_std_20)
    target_link_libraries(test_LayoutInvariants PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME LayoutInvariants
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_LayoutInvariants>")

    # The matrix viewer a double-click on an elided matrix opens (GH #2344).
    add_executable(test_MatrixViewer
        test_MatrixViewer.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_MatrixViewer PUBLIC cxx_std_20)
    target_link_libraries(test_MatrixViewer PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME MatrixViewer
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_MatrixViewer>")

    # Real main windows with several tabs, without a Maxima (GH #2883).
    add_executable(test_WindowTabs
        test_WindowTabs.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_WindowTabs PUBLIC cxx_std_20)
    target_link_libraries(test_WindowTabs PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME WindowTabs
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_WindowTabs>")

    # The floating Find and Replace dialog: one per window, and it never
    # writes to its owner once destroyed (GH #2883).
    add_executable(test_FindReplaceDialog
        test_FindReplaceDialog.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_FindReplaceDialog PUBLIC cxx_std_20)
    target_link_libraries(test_FindReplaceDialog PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME FindReplaceDialog
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_FindReplaceDialog>")

    # The "Attachments and Plots" sidebar, and that it idles while hidden.
    add_executable(test_AttachmentsSidebar
        test_AttachmentsSidebar.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_AttachmentsSidebar PUBLIC cxx_std_20)
    target_link_libraries(test_AttachmentsSidebar PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME AttachmentsSidebar
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_AttachmentsSidebar>")

    # The viewer a double-click on a plot or image opens.
    add_executable(test_PlotViewer
        test_PlotViewer.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_PlotViewer PUBLIC cxx_std_20)
    target_link_libraries(test_PlotViewer PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME PlotViewer
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_PlotViewer>")

    # Output changing outside the window shows no wrong frame and, below the
    # window, causes no repaint.
    add_executable(test_OffscreenRedraw
        test_OffscreenRedraw.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_OffscreenRedraw PUBLIC cxx_std_20)
    target_link_libraries(test_OffscreenRedraw PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME OffscreenRedraw
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_OffscreenRedraw>")

    # Pasted cells aren't scrolled out of sight.
    add_executable(test_PasteScroll
        test_PasteScroll.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_PasteScroll PUBLIC cxx_std_20)
    target_link_libraries(test_PasteScroll PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME PasteScroll
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_PasteScroll>")
    # A selection in the output is visible on screen (was not on Windows).
    add_executable(test_OutputSelectionPaint
        test_OutputSelectionPaint.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_OutputSelectionPaint PUBLIC cxx_std_20)
    target_link_libraries(test_OutputSelectionPaint PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME OutputSelectionPaint
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_OutputSelectionPaint>")

    # The sample worksheet in the configuration dialog's Worksheet tab.
    add_executable(test_WorksheetPreview
        test_WorksheetPreview.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_WorksheetPreview PUBLIC cxx_std_20)
    target_link_libraries(test_WorksheetPreview PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME WorksheetPreview
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_WorksheetPreview>")

    # Selecting and copying a sub-matrix (GH #2345).
    add_executable(test_MatrixBlockSelection
        test_MatrixBlockSelection.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_MatrixBlockSelection PUBLIC cxx_std_20)
    target_link_libraries(test_MatrixBlockSelection PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME MatrixBlockSelection
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_MatrixBlockSelection>")

    # Reaching a cell's output with the keyboard (GH #2382).
    add_executable(test_OutputKeyboardNavigation
        test_OutputKeyboardNavigation.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_OutputKeyboardNavigation PUBLIC cxx_std_20)
    target_link_libraries(test_OutputKeyboardNavigation PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME OutputKeyboardNavigation
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_OutputKeyboardNavigation>")

    # Selecting some of the characters of a text output (GH #825).
    add_executable(test_OutputTextSelection
        test_OutputTextSelection.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_OutputTextSelection PUBLIC cxx_std_20)
    target_link_libraries(test_OutputTextSelection PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME OutputTextSelection
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_OutputTextSelection>")

    # Closing the diff viewer must not write its panes' configurations back
    # to the config file (GH #2356).
    add_executable(test_DiffFrameConfig
        test_DiffFrameConfig.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_DiffFrameConfig PUBLIC cxx_std_20)
    target_link_libraries(test_DiffFrameConfig PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME DiffFrameConfig
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_DiffFrameConfig>")

    # Copy (Ctrl+C, context menu) and find next/previous in the diff viewer.
    # Uses the real clipboard, so it needs a display.
    add_executable(test_DiffFrameEditing
        test_DiffFrameEditing.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_DiffFrameEditing PUBLIC cxx_std_20)
    target_link_libraries(test_DiffFrameEditing PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME DiffFrameEditing
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_DiffFrameEditing>")

    # The tint behind cells with a tooltip keeps text readable in dark mode.
    add_executable(test_TooltipMarkerColour
        test_TooltipMarkerColour.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_TooltipMarkerColour PUBLIC cxx_std_20)
    target_link_libraries(test_TooltipMarkerColour PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME TooltipMarkerColour
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_TooltipMarkerColour>")

    # The page view shades what lies right of the page, light or dark gray.
    add_executable(test_OutsidePageColour
        test_OutsidePageColour.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_OutsidePageColour PUBLIC cxx_std_20)
    target_link_libraries(test_OutsidePageColour PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME OutsidePageColour
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_OutsidePageColour>")

    # An integral's "d" (dx/dtheta/...) must render upright in LaTeX export,
    # not in math mode's default italic (GH #972).
    add_executable(test_IntegralToTeX
        test_IntegralToTeX.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_IntegralToTeX PUBLIC cxx_std_20)
    target_link_libraries(test_IntegralToTeX PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME IntegralToTeX
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_IntegralToTeX>")

    # LaTeX export emits no redundant markup: doubled braces, \left/\right
    # around things that don't grow, \left. \right. pairs and the like.
    add_executable(test_TeXRedundancy
        test_TeXRedundancy.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_TeXRedundancy PUBLIC cxx_std_20)
    target_link_libraries(test_TeXRedundancy PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME TeXRedundancy
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_TeXRedundancy>")
    # What the cells make of Maxima's output in the Typst export (GH #2687).
    add_executable(test_TypstExport
        test_TypstExport.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_TypstExport PUBLIC cxx_std_20)
    target_link_libraries(test_TypstExport PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME TypstExport
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_TypstExport>")
    # A matrix power A^^n is shown, exported and saved as one (GH #1005).
    add_executable(test_MatrixPower
        test_MatrixPower.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_MatrixPower PUBLIC cxx_std_20)
    target_link_libraries(test_MatrixPower PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME MatrixPower
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_MatrixPower>")
    # Greek constants export as commands LaTeX knows, or as Latin letters.
    add_executable(test_GreekToTeX
        test_GreekToTeX.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_GreekToTeX PUBLIC cxx_std_20)
    target_link_libraries(test_GreekToTeX PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME GreekToTeX
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_GreekToTeX>")

    # LaTeX export ignores how the window broke wide cells into lines: a
    # broken power exported only its parenthesis as superscript (GH #408).
    add_executable(test_BrokenCellsToTeX
        test_BrokenCellsToTeX.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_BrokenCellsToTeX PUBLIC cxx_std_20)
    target_link_libraries(test_BrokenCellsToTeX PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME BrokenCellsToTeX
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_BrokenCellsToTeX>")

    # A long line of plain text Maxima sends is split into cells the worksheet
    # can break between; as long as it fits it has to look, copy, save and
    # export as one line.
    add_executable(test_TextContinuation
        test_TextContinuation.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_TextContinuation PUBLIC cxx_std_20)
    target_link_libraries(test_TextContinuation PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME TextContinuation
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_TextContinuation>")

    # A LabelCell shows what the label settings ask for as soon as it exists,
    # not only after its first layout under a changed configuration.
    add_executable(test_LabelCellDisplay
        test_LabelCellDisplay.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_LabelCellDisplay PUBLIC cxx_std_20)
    target_link_libraries(test_LabelCellDisplay PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME LabelCellDisplay
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_LabelCellDisplay>")

    # Per-cell memory footprint (GH #804): rarely used data stays out of Cell.
    add_executable(test_CellSize
        test_CellSize.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_CellSize PUBLIC cxx_std_20)
    target_link_libraries(test_CellSize PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME CellSize
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_CellSize>")

    # The text size cache shared by all cells (wxm::TextExtentCache):
    # never answers with a size measured for another font, DC or medium.
    add_executable(test_TextExtentCache
        test_TextExtentCache.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_TextExtentCache PUBLIC cxx_std_20)
    target_link_libraries(test_TextExtentCache PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME TextExtentCache
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_TextExtentCache>")

    # The cells of a linear form ("sqrt(", ",", ")") are made when a cell is
    # first broken into lines: none before, a complete line after, copies too.
    add_executable(test_BreakUpCells
        test_BreakUpCells.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_BreakUpCells PUBLIC cxx_std_20)
    target_link_libraries(test_BreakUpCells PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME BreakUpCells
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_BreakUpCells>")

    add_executable(test_CellExports
        test_CellExports.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_CellExports PUBLIC cxx_std_20)
    target_link_libraries(test_CellExports PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME CellExports
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_CellExports>")

    # Building cells from Maxima's XML: attributes read in one pass, and the
    # automatic tooltips still found after their checks were narrowed.
    add_executable(test_CellBuilding
        test_CellBuilding.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_CellBuilding PUBLIC cxx_std_20)
    target_link_libraries(test_CellBuilding PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME CellBuilding
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_CellBuilding>")

    # RTF/OMML export (GH #1456, GH #1457): previously untested entirely.
    add_executable(test_RTFExport
        test_RTFExport.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_RTFExport PUBLIC cxx_std_20)
    target_link_libraries(test_RTFExport PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME RTFExport
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_RTFExport>")

    # wxcolor(expr, color): per-cell highlight colours, through parsing,
    # drawing, copying and the XML/MathML export.
    add_executable(test_HighlightColor
        test_HighlightColor.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_HighlightColor PUBLIC cxx_std_20)
    target_link_libraries(test_HighlightColor PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME HighlightColor
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_HighlightColor>")

    # wxtooltip(expr, text): a tooltip on a plain <mrow> reaches every cell
    # of the row and survives ToXML().
    add_executable(test_OutputToolTip
        test_OutputToolTip.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_OutputToolTip PUBLIC cxx_std_20)
    target_link_libraries(test_OutputToolTip PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME OutputToolTip
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_OutputToolTip>")

    # Round-trip test for the mechanical scalar settings: guards that
    # ReadConfig() and the settings-write side share one key<->member table
    # (Configuration::ScalarConfigSettings) so a setting can never be written
    # and read under mismatched keys or types.
    add_executable(test_ConfigRoundtrip
        test_ConfigRoundtrip.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_ConfigRoundtrip PUBLIC cxx_std_20)
    target_link_libraries(test_ConfigRoundtrip PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME ConfigRoundtrip
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_ConfigRoundtrip>")

    # Configuration::FindProgram() never runs a program from the current
    # directory by its bare name.
    add_executable(test_FindProgram
        test_FindProgram.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_FindProgram PUBLIC cxx_std_20)
    target_link_libraries(test_FindProgram PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME FindProgram
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_FindProgram>")

    # Round-trip test for the worksheet styles: guards that ReadStyles() and
    # WriteStyles() share one TextStyle -> config-key mapping so styles can never
    # be written and read under mismatched keys.
    add_executable(test_StyleConfigRoundtrip
        test_StyleConfigRoundtrip.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_StyleConfigRoundtrip PUBLIC cxx_std_20)
    target_link_libraries(test_StyleConfigRoundtrip PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME StyleConfigRoundtrip
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_StyleConfigRoundtrip>")

    # Direct parser test for MaximaManual's help anchors: batch mode no longer
    # compiles anchors (interactive-only), so they need their own regression net.
    add_executable(test_ManualAnchors
        test_ManualAnchors.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_ManualAnchors PUBLIC cxx_std_20)
    target_link_libraries(test_ManualAnchors PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME ManualAnchors
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_ManualAnchors>")

    # Regression test for the cell-tree undo/redo (TreeUndo_*); the safety net for
    # extracting that subsystem out of the Worksheet god class.
    add_executable(test_TreeUndo
        test_TreeUndo.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_TreeUndo PUBLIC cxx_std_20)
    target_link_libraries(test_TreeUndo PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME TreeUndo
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_TreeUndo>")

    # The worksheet reports when a notification needs the user's attention and
    # when it is cleared; the tray icon is shown only in between.
    add_executable(test_WorksheetAttention
        test_WorksheetAttention.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_WorksheetAttention PUBLIC cxx_std_20)
    target_link_libraries(test_WorksheetAttention PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME WorksheetAttention
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_WorksheetAttention>")

    # Drives a real GreekSidebar to guard its line wrapping: when too small to show
    # every letter it must grow its virtual height so the wrapped rows stay
    # reachable by the vertical scrollbar (broke on wx 3.3 -- OnSize clamped it).
    add_executable(test_GreekSidebar
        test_GreekSidebar.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_GreekSidebar PUBLIC cxx_std_20)
    target_link_libraries(test_GreekSidebar PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME GreekSidebar
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_GreekSidebar>")

    # What the history and the variables sidebar and their filter field do
    add_executable(test_Sidebars
        test_Sidebars.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_Sidebars PUBLIC cxx_std_20)
    target_link_libraries(test_Sidebars PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME Sidebars
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_Sidebars>")

    # Keyboard shortcuts for sidebar symbols (GH #2578): the configuration
    # dialogue's table, the shortcut dialog and the worksheet typing a
    # symbol when its shortcut is pressed.
    add_executable(test_SymbolShortcutsPanel
        test_SymbolShortcutsPanel.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_SymbolShortcutsPanel PUBLIC cxx_std_20)
    target_link_libraries(test_SymbolShortcutsPanel PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME SymbolShortcutsPanel
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_SymbolShortcutsPanel>")

    # Keyboard shortcuts the user gives menu entries (GH #490): the stored
    # list, the stable names of the menu ids, a real menu bar and the
    # configuration dialogue's "Keyboard shortcuts" tab.
    add_executable(test_MenuShortcuts
        test_MenuShortcuts.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_MenuShortcuts PUBLIC cxx_std_20)
    target_link_libraries(test_MenuShortcuts PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME MenuShortcuts
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_MenuShortcuts>")

    # Drives a real BTextCtrl to guard the last-active-text-control tracking
    # (which text control the sidebars' symbol buttons type into). It was a raw
    # pointer in Configuration that a destroyed control could not unregister
    # (issue #2027) -- a use-after-free once its wizard was closed; now a
    # wxWeakRef-backed static on BTextCtrl that must null itself on destruction.
    add_executable(test_LastActiveTextCtrl
        test_LastActiveTextCtrl.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_LastActiveTextCtrl PUBLIC cxx_std_20)
    target_link_libraries(test_LastActiveTextCtrl PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME LastActiveTextCtrl
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_LastActiveTextCtrl>")

    # The CSV wizards must come up with the separator saved last time; a
    # wxConfig::Read() overload mix-up threw the saved value away.
    add_executable(test_CsvWiz
        test_CsvWiz.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_CsvWiz PUBLIC cxx_std_20)
    target_link_libraries(test_CsvWiz PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME CsvWiz
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_CsvWiz>")

    # Quotes in the strings of a plot command survive the plot wizards.
    add_executable(test_PlotWiz
        test_PlotWiz.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_PlotWiz PUBLIC cxx_std_20)
    target_link_libraries(test_PlotWiz PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME PlotWiz
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_PlotWiz>")

    # Guards the declarative variable-to-menu-items table (MaximaMenuSync) that
    # keeps menu check marks in sync with the option variables Maxima reports -
    # it replaced a dozen hand-written VariableAction* handlers in wxMaxima.
    # Builds real menus from the table's own ids and asserts on the check marks.
    add_executable(test_MaximaMenuSync
        test_MaximaMenuSync.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_MaximaMenuSync PUBLIC cxx_std_20)
    # Checked against the table: Maxima only reports the variables
    # wxMathML.lisp prints.
    target_compile_definitions(test_MaximaMenuSync PRIVATE
        WXM_MATHML_LISP="${CMAKE_SOURCE_DIR}/src/wxMathML.lisp")
    target_link_libraries(test_MaximaMenuSync PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME MaximaMenuSync
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_MaximaMenuSync>")

    # The configuration dialog's style editor edits the style that was clicked,
    # even where the list reports a click before moving its selection (wxQt,
    # GH #2527).
    add_executable(test_ConfigDialogueStyles
        test_ConfigDialogueStyles.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_ConfigDialogueStyles PUBLIC cxx_std_20)
    target_link_libraries(test_ConfigDialogueStyles PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME ConfigDialogueStyles
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_ConfigDialogueStyles>")

    # The configuration dialog's AI tab exists in every build and holds the
    # MCP server settings, secret store or not.
    add_executable(test_ConfigDialogueAiTab
        test_ConfigDialogueAiTab.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_ConfigDialogueAiTab PUBLIC cxx_std_20)
    target_link_libraries(test_ConfigDialogueAiTab PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME ConfigDialogueAiTab
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_ConfigDialogueAiTab>")

    # The configuration dialog shows stored and imported settings.
    add_executable(test_ConfigDialogueSettings
        test_ConfigDialogueSettings.cpp groupcell_test_stubs.cpp ${WXM_TEST_SETUP}
        $<TARGET_OBJECTS:wxmTestApp>)
    target_compile_features(test_ConfigDialogueSettings PUBLIC cxx_std_20)
    target_link_libraries(test_ConfigDialogueSettings PRIVATE
        ${wxWidgets_LIBRARIES} ${CMAKE_THREAD_LIBS_INIT} ${WXM_TESTAPP_EXTRA_LIBS})
    add_test(NAME ConfigDialogueSettings
        COMMAND ${WXM_TEST_LAUNCHER} "$<TARGET_FILE:test_ConfigDialogueSettings>")
endif()

# Same watchdog timeout the parent directory applies to its tests: keep a hung
# unit test (e.g. one that trips an assert and would otherwise wait forever on a
# modal assert dialog) from blocking the whole suite. WXM_TEST_TIMEOUT is set in
# the parent test/CMakeLists.txt before this subdirectory is added.
#
# Also tag every test in this directory with the "unittest" label. These tests
# are self-contained C++ executables that need neither Maxima nor a headless
# display, so platforms that cannot run the full integration suite (e.g. the
# Windows CI build) can still run them via `ctest -L unittest`.
get_property(wxm_unit_tests DIRECTORY PROPERTY TESTS)
foreach(wxm_t IN LISTS wxm_unit_tests)
  get_test_property("${wxm_t}" TIMEOUT wxm_existing_timeout)
  if(NOT wxm_existing_timeout)
    set_property(TEST "${wxm_t}" PROPERTY TIMEOUT ${WXM_TEST_TIMEOUT})
  endif()
  set_property(TEST "${wxm_t}" APPEND PROPERTY LABELS unittest)
endforeach()

# The TCP settings that keep each statement's round trip to Maxima from
# waiting for a delayed-ACK timer (GH #2828). Plain sockets, no wxWidgets;
# kept out of unity batches because winsock2.h has to come before windows.h.
add_executable(test_SocketLatency
    test_SocketLatency.cpp ${CMAKE_SOURCE_DIR}/src/SocketLatency.cpp)
set_source_files_properties(test_SocketLatency.cpp
    ${CMAKE_SOURCE_DIR}/src/SocketLatency.cpp
    PROPERTIES SKIP_UNITY_BUILD_INCLUSION ON SKIP_PRECOMPILE_HEADERS ON)
target_include_directories(test_SocketLatency PRIVATE ${CMAKE_SOURCE_DIR}/src)
find_package(Threads REQUIRED)
target_link_libraries(test_SocketLatency PRIVATE Threads::Threads)
if(WIN32)
    target_link_libraries(test_SocketLatency PRIVATE ws2_32)
endif()
add_test(NAME SocketLatency COMMAND test_SocketLatency)
