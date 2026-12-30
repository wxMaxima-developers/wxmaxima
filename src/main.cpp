// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2015-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
//
//  This program is free software; you can redistribute it and/or modify
//  it under the terms of the GNU General Public License as published by
//  the Free Software Foundation; either version 2 of the License, or
//  (at your option) any later version.
//
//  This program is distributed in the hope that it will be useful,
//  but WITHOUT ANY WARRANTY; without even the implied warranty of
//  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
//  GNU General Public License for more details.
//
//
//  You should have received a copy of the GNU General Public License
//  along with this program; if not, write to the Free Software
//  Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA
//
//  SPDX-License-Identifier: GPL-2.0+

/*!\file
  The file that defines the starting point of the program
*/

#include "main.h"
#include "EarlyLog.h"
#include "StartupTimes.h"
#include "BuildConfig.h"
#include "Maxima.h"
#include "ExportFormat.h"
#include "Dirstructure.h"
#include "CommandLine.h"
#include "MaximaSkill.h"
#include "FileOpenKind.h"
#include "dialogs/DiffFrame.h"
#include "wxMathml.h"
#include <algorithm>
#include <iostream>
#include <string>
#include <wx/cmdline.h>
#include <wx/config.h>
#include <wx/fileconf.h>
#include <wx/fs_zip.h>
#include <wx/image.h>
#include <wx/intl.h>
#include <wx/msgout.h>
#include <wx/translation.h>
#ifdef USE_QA
#include <wx/debugrpt.h>
#include "dialogs/LoggingMessageDialog.h"
#ifndef __WXMSW__
#include <unistd.h>   // write(), STDERR_FILENO (async-signal-safe output in crash handler)
#endif
#endif
#include <wx/uilocale.h>
#include <wx/sysopt.h>
#include <wx/tipdlg.h>
#include <wx/utils.h>
#include <wx/wx.h>
// The CMake build already refuses anything older, but a build that bypasses
// its find_package() check should fail here too instead of producing a
// wxMaxima that never connects to Maxima (GH #2301).
#if !wxCHECK_VERSION(3, 2, 0)
#error "wxMaxima needs wxWidgets 3.2 or newer"
#endif
#include <utility>
#include <vector>
#ifdef __WXMSW__
#include <windows.h>
#include <shellapi.h> // CommandLineToArgvW()
#include <io.h>      // _open_osfhandle(), _get_osfhandle()
#include <fcntl.h>   // _O_TEXT
#include <cstdio>    // freopen(), _fdopen(), stdout/stderr/stdin
#include <cstdint>   // intptr_t
#include <string>    // std::string, used by the diagnostic StdioDebugLog() only
#endif

#include "dialogs/ConfigDialogue.h"
#include "Version.h"
#include "CommandLinePrescan.h"
#include "UiLanguages.h"
#include "examples/CASvsProgrammingLanguage.h"
#include "examples/diffEquations.h"
#include "WorksheetText.h"
#include "examples/draw2d.h"
#include "examples/displaying3DCurves.h"
#include "examples/fastListAccess.h"
#include "examples/fittingEquations.h"
#include "examples/memoizing.h"
#include "examples/numberFormats.h"
#include "examples/solvingEquations.h"
#include "examples/toleranceCalculations.h"
#include "examples/variableNames.h"

#include "wxMaxima.h"
#include "wxMaximaArtProvider.h"
#include "EmbeddedHelp.h"
#include "EmbeddedTranslations.h"

// On wxGTK2 we support printing only if wxWidgets is compiled with gnome_print.
// We have to force gnome_print support to be linked in static builds of
// wxMaxima.


// We require Unicode support now.
// It is always on by default and builds without unicode support are strongly
// discouraged by the wxWidgets team
#if wxUSE_UNICODE == 0
#error "wxWidgets builds without Unicode support are strongly discouraged and not supported"
#endif

#if defined wxUSE_LIBGNOMEPRINT
#if wxUSE_LIBGNOMEPRINT
#include <wx/html/forcelnk.h>

FORCE_LINK(gnome_print)
#endif
#endif

#ifdef WXM_EMBED_TRANSLATIONS
// The translation catalogues, compiled in by src/CMakeLists.txt
WXM_DECLARE_EMBEDDED(translations);
#endif
#ifdef WXM_EMBED_HELP
// The HTML manual, compiled in by src/CMakeLists.txt
WXM_DECLARE_EMBEDDED(manual);
#endif

IMPLEMENT_APP_NO_MAIN(MyApp);
IMPLEMENT_WX_THEME_SUPPORT;

wxDECLARE_APP(MyApp);

int CommonMain() {
  // Only enter the main event loop if OnInit() actually succeeded. Otherwise a
  // startup that bails out (e.g. "wxmaxima --diff" with the wrong number of
  // files) would open no window yet keep running forever, because we disable
  // wxWidgets' exit-on-last-frame and rely on our own window bookkeeping.
  if (wxTheApp->CallOnInit())
    wxTheApp->OnRun();
  // Neither main() nor WinMain() calls wxEntryCleanup(), so wxWidgets never
  // deletes -- and thereby never flushes -- the configuration object. The
  // last window's ~wxMaximaFrame() flushes it, but only *before* its members
  // are destroyed, and ~Configuration() writes the settings after that: when
  // the last window closed, what it wrote was lost. Among it the cache of
  // which characters each font can show (FontRenderabilityCache), so the
  // Greek and symbols sidebars probed hundreds of glyphs at every start.
  if (wxConfigBase *config = wxConfigBase::Get(false))
    config->Flush();
  if(Configuration::GetDebugmode())
    {
     if (CellPtrBase::GetLiveInstanceCount() != 0)
       wxLogDebug("CellPtr: %zu live instances leaked",
                  CellPtrBase::GetLiveInstanceCount());
     if (Observed::GetLiveInstanceCount() != 0)
       wxLogDebug("Cell:    %zu live instances leaked",
                  Observed::GetLiveInstanceCount());
     if (Observed::GetLiveControlBlockInstanceCount() != 0)
       wxLogDebug("ControlBlock: %zu live instances leaked",
                  Observed::GetLiveControlBlockInstanceCount());
     }
  Configuration::g_stats.Report();
  return wxMaxima::GetExitCode();
}

#ifndef __WXMSW__
int main(int argc, char *argv[]) {
#ifdef __WXGTK__
#if !wxCHECK_VERSION(3, 3, 0)
  // Workaround for https://github.com/wxWidgets/wxWidgets/issues/18815
  // and general KDE Plasma Global Menu issues where the menu disappears
  // when clicked or when the layout is updated.
  // This is only needed for wxWidgets <= 3.2.x.
  bool isAffected = false;
  wxString desktop;
  if (wxGetEnv(wxS("XDG_CURRENT_DESKTOP"), &desktop)) {
    desktop.MakeLower();
    if (desktop.Contains(wxS("kde")) || desktop.Contains(wxS("unity")) ||
        desktop.Contains(wxS("ubuntu"))) {
      isAffected = true;
    }
  }
  wxString modules;
  if (!isAffected && wxGetEnv(wxS("GTK_MODULES"), &modules)) {
    if (modules.Contains(wxS("appmenu-gtk-module"))) {
      isAffected = true;
    }
  }
  if (isAffected) {
    wxSetEnv(wxS("UBUNTU_MENUPROXY"), wxS("0"));
  }
#endif
#endif
  // --print-skill needs no GUI, so it is handled before wxWidgets is
  // initialised: it works without a display, e.g. in a CI job or over ssh.
  {
    std::vector<std::string> args(argv + 1, argv + argc);
    const int skillExit = wxm::RunPrintSkillIfRequested(args);
    if (skillExit >= 0)
      return skillExit;
  }
  // --print-wxm and --textdiff run before anything is initialised, so that
  // they work without a display (see WorksheetText.h).
  {
    std::vector<wxString> args;
    for (int i = 0; i < argc; i++)
      args.emplace_back(argv[i]);
    if (const auto exitCode = wxm::worksheettext::RunIfRequested(args))
      return *exitCode;
  }
  // Fails if the GUI can't be initialized, e.g. without a display. wxWidgets
  // has said why by then; there is no wxTheApp to run.
  if (!wxEntryStart(argc, argv))
    return 1;
  return CommonMain();
}
#else
// Defined further down; binds stdout to the console or pipe of the parent
static void RedirectStdioToParent();

int WINAPI WinMain(_In_ HINSTANCE hI, _In_opt_ HINSTANCE hPrevI, _In_ LPSTR lpCmdLine,
                   _In_ int nCmdShow) {
  // Take the current directory out of the DLL search path and of SearchPath()
  // (used to find programs). The current directory is wherever the file the
  // user double-clicked lies, e.g. a download folder or an unpacked zip; a
  // DLL planted there under the name of one Windows loads on demand would
  // otherwise run inside wxMaxima. The DLLs wxMaxima ships next to its .exe
  // are still found: the application's own directory stays first. Maxima and
  // gnuplot inherit the setting.
  SetDllDirectoryW(L"");
  SetSearchPathMode(BASE_SEARCH_PATH_ENABLE_SAFE_SEARCHMODE |
                    BASE_SEARCH_PATH_PERMANENT);
  // // Only needed if we don't manage to ship the right manifest
  // #ifdef DPI_AWARENESS_CONTEXT_PER_MONITOR_AWARE
  // SetProcessDpiAwarenessContext(DPI_AWARENESS_CONTEXT_PER_MONITOR_AWARE);
  // #else
  //   #ifdef DPI_AWARENESS_CONTEXT_SYSTEM_AWARE
  //   SetProcessDpiAwarenessContext(DPI_AWARENESS_CONTEXT_SYSTEM_AWARE);
  //   #endif
  // #endif
  // --print-skill needs no GUI (see main()). Its argument is plain ASCII, so
  // a byte-wise narrowing of the wide arguments is enough to recognise it.
  {
    int wargc = 0;
    LPWSTR *wargv = CommandLineToArgvW(GetCommandLineW(), &wargc);
    std::vector<std::string> args;
    for (int i = 1; wargv && (i < wargc); i++) {
      std::string arg;
      for (const wchar_t *c = wargv[i]; *c; c++)
        arg += (*c < 0x80) ? static_cast<char>(*c) : '?';
      args.push_back(std::move(arg));
    }
    if (wargv)
      LocalFree(wargv);
    if (std::find(args.begin(), args.end(), "--print-skill") != args.end()) {
      // A GUI-subsystem program has no stdout of its own
      RedirectStdioToParent();
      return wxm::RunPrintSkillIfRequested(args);
    }
  }
  // --print-wxm and --textdiff run before anything is initialised (see
  // WorksheetText.h). Their output goes to --output, a file: whether a
  // GUI-subsystem program's standard output reaches whoever reads it is
  // anything but certain (see the wxmaxima-packaging skill), which is why
  // wxmaxima-cli.exe passes one and copies it to its own standard output.
  {
    int argc = 0;
    std::vector<wxString> args;
    if (LPWSTR *argvW = CommandLineToArgvW(GetCommandLineW(), &argc)) {
      for (int i = 0; i < argc; i++)
        args.emplace_back(argvW[i]);
      LocalFree(argvW);
    }
    if (wxm::worksheettext::IsRequested(args)) {
      RedirectStdioToParent();
      if (const auto exitCode = wxm::worksheettext::RunIfRequested(args))
        return *exitCode;
    }
  }
  // Fails if the GUI can't be initialized, e.g. without a display. wxWidgets
  // has said why by then; there is no wxTheApp to run.
  if (!wxEntryStart(hI, hPrevI, lpCmdLine, nCmdShow))
    return 1;
  return CommonMain();
}
#endif


#ifdef __WXMSW__
namespace {
// Diagnostic tracing for the still-unexplained wxmaxima_version_string CI
// flake (see AGENTS.md's long investigation -- struct-copy-vs-_dup2(),
// several Wine-simulated mechanisms, and ctest-level self-concurrency via
// RUN_SERIAL have all been individually ruled out, but the real trigger was
// never actually observed on the one environment that reproduces it). Every
// Wine repro built so far wrote via a bare fprintf(stdout, ...); the real
// --version path instead goes through wxMessageOutputStderr (see its
// wxMessageOutput::Set() call below), a code path none of those repros ever
// exercised -- this traces the real path itself instead of a stand-in for it.
//
// Entirely inert unless WXM_STDIO_DEBUG_LOG names a real, writable file path
// (set by the CI workflow only around the one ctest step that reproduces
// this; never set in a normal build or a normal user's run). Deliberately
// written via the raw Win32 API (CreateFileW/WriteFile), never the CRT
// stdio, so tracing the exact stdio-redirection bug this investigates can
// never itself be perturbed by that same bug -- if the CRT's own stdout is
// somehow broken, this logging path must not depend on it being intact.
wxString StdioDebugLogPath() {
  static wxString path;
  static bool checked = false;
  if (!checked) {
    checked = true;
    wxGetEnv(wxS("WXM_STDIO_DEBUG_LOG"), &path);
  }
  return path;
}

void StdioDebugLog(const wxString &msg) {
  wxString path = StdioDebugLogPath();
  if (path.IsEmpty())
    return;
  // Opened with FILE_APPEND_DATA and nothing else (no GENERIC_WRITE) -- per
  // MSDN this makes Windows position each WriteFile atomically at the
  // then-current end of file itself, which is what actually keeps concurrent
  // writers (this ctest step runs with -j 2, and every spawned wxmaxima
  // process opens/writes/closes this same path independently) from
  // clobbering each other's lines. Do NOT add an explicit SetFilePointer(...,
  // FILE_END) call here -- that would reintroduce exactly the race (seek,
  // then write, as two separate non-atomic steps) this flag exists to avoid.
  HANDLE file = CreateFileW(path.wc_str(), FILE_APPEND_DATA,
                            FILE_SHARE_READ | FILE_SHARE_WRITE, nullptr,
                            OPEN_ALWAYS, FILE_ATTRIBUTE_NORMAL, nullptr);
  if (file == INVALID_HANDLE_VALUE)
    return;
  // Every wxmaxima process this ctest step spawns (there are many, run with
  // -j 2) shares this one log file -- prefix the PID so lines from different,
  // interleaved processes can be told apart after the fact; without it the
  // log would be an unattributable shuffle once more than one process is
  // alive at a time.
  wxString prefixed = wxString::Format(wxS("[pid %lu] %s"),
                                       GetCurrentProcessId(), msg);
  std::string line = std::string(prefixed.ToUTF8().data()) + "\r\n";
  DWORD written;
  WriteFile(file, line.data(), static_cast<DWORD>(line.size()), &written, nullptr);
  CloseHandle(file);
}

// Describes a std handle's current identity: whether it exists at all, its
// raw value (to check whether it ever silently changes across the checkpoints
// below), and what kind of object it actually is (pipe/disk/char/unknown) --
// ctest's own redirection should always show "pipe" here.
wxString DescribeStdHandle(DWORD stdHandleId) {
  HANDLE h = GetStdHandle(stdHandleId);
  if ((h == nullptr) || (h == INVALID_HANDLE_VALUE))
    return wxS("none");
  // Built from wxS() literals rather than plain char* ones deliberately --
  // wxString::Format's %s is type-checked against the build's native wxChar
  // width (see AGENTS.md's note on wxLogMessage/%zu asserting from a mismatched
  // narrow argument), so a raw "pipe"/"disk"/... here could assert instead of
  // just printing on a Unicode build.
  const wxStringCharType *typeName = wxS("unknown");
  switch (GetFileType(h)) {
  case FILE_TYPE_PIPE: typeName = wxS("pipe"); break;
  case FILE_TYPE_DISK: typeName = wxS("disk"); break;
  case FILE_TYPE_CHAR: typeName = wxS("char"); break;
  default: break;
  }
  return wxString::Format(wxS("handle=%p type=%s"), h, typeName);
}

// Describes a CRT stream's current fd and the raw OS handle that fd actually
// resolves to right now -- the key question this whole investigation still
// has no direct answer for: does this handle value ever change, unexpectedly,
// between RedirectStdioToParent() succeeding and the --version Printf() call?
wxString DescribeStream(FILE *stream) {
  int fd = _fileno(stream);
  if (fd < 0)
    return wxS("fd=<invalid>");
  intptr_t osHandle = _get_osfhandle(fd);
  return wxString::Format(wxS("fd=%d osHandle=%p"), fd,
                          reinterpret_cast<void *>(osHandle));
}
} // namespace

// wxMaxima is built as a GUI-subsystem binary (add_executable(wxmaxima WIN32 ...)),
// so Windows does not wire up stdin/stdout/stderr for it. Anything that would
// normally go to a console -- the --version / --help text, and the
// wxMessageOutput fallback used for early diagnostics -- therefore ends up in a
// *modal* wxMessageBox. That hangs any non-interactive run: e.g. `wxmaxima
// --version` launched from a pipe (as ctest does) waits forever for a click that
// never comes.
//
// Bind the CRT standard streams to whatever the parent actually gave us: the
// inherited handle when stdout/stderr were redirected to a pipe or file, or the
// launching terminal's console (via AttachConsole) when we were started from
// one. When wxMaxima is started from the GUI (double-click) there is neither, so
// every binding below is a no-op and behaviour is unchanged.
//
// This is Windows-only by construction; macOS and Linux never compile it.
static void BindStdStreamToParent(DWORD stdHandleId, FILE *stream,
                                  bool &consoleAttached) {
  StdioDebugLog(wxString::Format(wxS("BindStdStreamToParent(%lu) start: %s"),
                                 stdHandleId, DescribeStdHandle(stdHandleId)));
  HANDLE handle = GetStdHandle(stdHandleId);
  if ((handle == nullptr) || (handle == INVALID_HANDLE_VALUE)) {
    // No inherited handle -- hook up to the launching console, at most once.
    if (!consoleAttached)
      consoleAttached = (AttachConsole(ATTACH_PARENT_PROCESS) != 0);
    handle = GetStdHandle(stdHandleId);
  }
  if ((handle == nullptr) || (handle == INVALID_HANDLE_VALUE))
    return;
  // Work on a duplicate, because _open_osfhandle() makes the descriptor the
  // *owner* of the handle it is given: the _close() below would then close the
  // very handle GetStdHandle() still hands out, leaving this process with a
  // dangling STD_*_HANDLE whose numeric value Windows is free to hand to the
  // next object anybody opens. That is not hypothetical -- it is visible in the
  // CI traces this function's WXM_STDIO_DEBUG_LOG output produces, where
  // stderr's descriptor ends up on exactly the value that stdout's inherited
  // handle had a moment earlier. Everything downstream that asks Windows
  // rather than the CRT for a standard handle (the SetHandleInformation() calls
  // in MyApp::OnInit(), HaveStdErrHandle(), and every child process that
  // inherits our standard handles) was reading a recycled or closed handle.
  HANDLE ownedCopy = INVALID_HANDLE_VALUE;
  if (!DuplicateHandle(GetCurrentProcess(), handle, GetCurrentProcess(),
                       &ownedCopy, 0, FALSE, DUPLICATE_SAME_ACCESS))
    return;
  int fd = _open_osfhandle(reinterpret_cast<intptr_t>(ownedCopy), _O_TEXT);
  if (fd == -1) {
    CloseHandle(ownedCopy);
    return;
  }
  // Redirect the CRT's own stdout/stderr/stdin (still fully valid FILE
  // objects in a WIN32-subsystem process, just not attached to anything) to
  // this handle via _dup2(), the documented way to repoint an existing
  // stream's underlying descriptor. The previous approach opened a second,
  // throwaway FILE via _fdopen() and did *stream = *opened -- a shallow
  // struct copy that only reproduces whatever public fields _fdopen()
  // happened to populate for an object at a *different* address, and can
  // leave CRT-internal-only bookkeeping (buffering state, the per-stream
  // lock) inconsistent. _dup2() is still the right call, but note for anyone
  // arriving here from the wxmaxima_version_string failure: that struct copy
  // was NOT what kept `wxmaxima --version`'s output from reaching ctest's
  // pipe on the minGW runner. This change was made for that reason and the
  // failure survived it, twice -- once on the real runner and once under a
  // controlled Wine reproduction built specifically to check it. Do not
  // spend a third round on it; AGENTS.md records what else has been ruled
  // out.
  if (_dup2(fd, _fileno(stream)) != 0) {
    _close(fd);
    return;
  }
  _close(fd); // _dup2 duplicated the descriptor; the original is no longer needed.
  setvbuf(stream, nullptr, _IONBF, 0);
  StdioDebugLog(wxString::Format(wxS("BindStdStreamToParent(%lu) done: %s"),
                                 stdHandleId, DescribeStream(stream)));
}

static void RedirectStdioToParent() {
  bool consoleAttached = false;
  BindStdStreamToParent(STD_OUTPUT_HANDLE, stdout, consoleAttached);
  BindStdStreamToParent(STD_ERROR_HANDLE, stderr, consoleAttached);
  BindStdStreamToParent(STD_INPUT_HANDLE, stdin, consoleAttached);
  StdioDebugLog(wxString::Format(
      wxS("RedirectStdioToParent() done: stdout %s, stderr %s"),
      DescribeStream(stdout), DescribeStream(stderr)));
}

// True once we have a usable stderr handle (inherited pipe/file or an attached
// console), i.e. once RedirectStdioToParent() found something to bind to.
static bool HaveStdErrHandle() {
  HANDLE handle = GetStdHandle(STD_ERROR_HANDLE);
  return (handle != nullptr) && (handle != INVALID_HANDLE_VALUE);
}

// Old SDKs may lack these; the flag values are fixed by the Console API.
#ifndef ENABLE_QUICK_EDIT_MODE
#define ENABLE_QUICK_EDIT_MODE 0x0040
#endif
#ifndef ENABLE_EXTENDED_FLAGS
#define ENABLE_EXTENDED_FLAGS 0x0080
#endif

void MyApp::DisableConsoleQuickEdit() {
  // CONIN$ addresses the console we are attached to even if our own stdin was
  // redirected to a pipe; if there is no console at all, opening it fails and
  // there is nothing whose QuickEdit mode could block us.
  HANDLE conIn = CreateFileW(L"CONIN$", GENERIC_READ | GENERIC_WRITE,
                             FILE_SHARE_READ | FILE_SHARE_WRITE, nullptr,
                             OPEN_EXISTING, 0, nullptr);
  if (conIn == INVALID_HANDLE_VALUE)
    return;
  DWORD mode = 0;
  if (GetConsoleMode(conIn, &mode) && (mode & ENABLE_QUICK_EDIT_MODE)) {
    // ENABLE_EXTENDED_FLAGS must be set for the QuickEdit bit to be honored.
    if (SetConsoleMode(conIn,
                       (mode | ENABLE_EXTENDED_FLAGS) & ~ENABLE_QUICK_EDIT_MODE)) {
      m_consoleModeToRestore = mode;
      m_consoleModeChanged = true;
      wxLogMessage(_("Disabled the console's QuickEdit mode for this batch run "
                     "so a click into the console cannot suspend wxMaxima."));
    }
  }
  CloseHandle(conIn);
}

void MyApp::RestoreConsoleMode() {
  if (!m_consoleModeChanged)
    return;
  m_consoleModeChanged = false;
  HANDLE conIn = CreateFileW(L"CONIN$", GENERIC_READ | GENERIC_WRITE,
                             FILE_SHARE_READ | FILE_SHARE_WRITE, nullptr,
                             OPEN_EXISTING, 0, nullptr);
  if (conIn == INVALID_HANDLE_VALUE)
    return;
  SetConsoleMode(conIn, m_consoleModeToRestore);
  CloseHandle(conIn);
}

#endif

namespace {
/*! Handles --screenshot: makes the window capture itself into file

  What to show is read from the configuration's [Screenshot] group, which
  --ini has already made the active one; exits if that names no target.
  A function of its own because OnInit() is too long for clang-tidy's
  optional-access check, which then reports every optional in it.
*/
void RequestScreenshot(const wxString &file) {
  wxString error;
  const auto scene = wxm::ReadScreenshotScene(*wxConfig::Get(), &error);
  if (!scene && !error.IsEmpty()) {
    wxMessageOutput::Get()->Printf(wxS("%s\n"), std::move(error));
    exit(1);
  }
  if (!scene) {
    wxMessageOutput::Get()->Printf(
        _("Screenshot/show: \"%s\" is neither window, worksheet, "
          "cells, pane:<name> nor config:<page>.\n"),
        wxConfig::Get()->Read(wxS("Screenshot/show"), wxEmptyString));
    exit(1);
  }
  wxMaxima::RequestScreenshot(file, *scene);
}
} // namespace

bool MyApp::OnInit() {
  // Collect whatever is logged before the log window exists, instead of
  // letting wxWidgets create its default wxLogGui for it: that one shows its
  // messages in a modal message box the moment the log window is created,
  // which hangs a --batch run nobody watches. See EarlyLog.h.
  auto *earlyLog = new wxm::EarlyLog;
  delete wxLog::SetActiveTarget(earlyLog);
  wxm::startup::Mark(wxS("OnInit() entered (process creation, DLL loading, static initialisation)"));
#ifdef __WXMSW__
  // Suppress the OS hard-error / "this application could not be started" message
  // boxes for us AND for the child processes we spawn (Maxima, gnuplot). Child
  // processes inherit this error mode because wxExecute() does not pass
  // CREATE_DEFAULT_ERROR_MODE. This matters on a head-less --batch run: when we
  // exit we kill Maxima/gnuplot (see KillMaxima / KillAndDetachProcess), and a
  // fast exit (e.g. an empty worksheet) can land that kill while the child is
  // still starting up. Windows then pops a modal "cannot start" box for it; on a
  // CI runner nobody dismisses it, so the killed child blocks on the box instead
  // of terminating and keeps our inherited stdout/stderr pipe open, hanging the
  // ctest that is waiting for EOF. Suppressing the box lets the kill terminate
  // the child cleanly.
  SetErrorMode(SEM_FAILCRITICALERRORS | SEM_NOGPFAULTERRORBOX |
               SEM_NOOPENFILEERRORBOX);
  // Must run before any console output or wxMessageOutput use (see above).
  RedirectStdioToParent();
  // Belt and suspenders for the same head-less-hang: mark our own stdout/stderr
  // (the ctest/parent pipe RedirectStdioToParent() just bound to) NON-inheritable
  // so no child - and no WerFault.exe spawned for a dying child - can ever hold
  // that pipe open past our exit. We still write to the streams ourselves; the
  // flag only controls what children inherit. Neither Maxima (talks over a TCP
  // socket) nor the gnuplot terminal probe (uses its own Redirect() pipes) needs
  // these handles.
  {
    HANDLE outHandle = GetStdHandle(STD_OUTPUT_HANDLE);
    HANDLE errHandle = GetStdHandle(STD_ERROR_HANDLE);
    if ((outHandle != nullptr) && (outHandle != INVALID_HANDLE_VALUE))
      SetHandleInformation(outHandle, HANDLE_FLAG_INHERIT, 0);
    if ((errHandle != nullptr) && (errHandle != INVALID_HANDLE_VALUE))
      SetHandleInformation(errHandle, HANDLE_FLAG_INHERIT, 0);
  }
  StdioDebugLog(wxString::Format(
      wxS("after SetHandleInformation: stdout %s, stderr %s"),
      DescribeStream(stdout), DescribeStream(stderr)));
  // For a GUI-subsystem binary the default wxMessageOutput is a *modal* message
  // box. That is what hangs every head-less wxmaxima launch (--version, --help /
  // wxCmdLineParser::Usage(), and early diagnostics all go through it). Now that
  // stdio is bound to the parent (pipe/console), route those to stdout instead,
  // so they are printed and the process can exit. Windows-only by construction:
  // macOS/Linux never compile this, so the macOS message-output behaviour that
  // is sensitive around menu setup is left exactly as it was.
  wxMessageOutput::Set(new wxMessageOutputStderr(stdout));
  StdioDebugLog(wxString::Format(
      wxS("after wxMessageOutput::Set: stdout %s"), DescribeStream(stdout)));
#endif
  // Needed for making wxSocket work for multiple threads. We currently don't
  // use this feature. But it doesn't harm to be prepared
  wxSocketBase::Initialize();

  wxArtProvider::Push(new wxMaximaArtProvider);
  // The value of a --language option that names no language we know of
  wxString unknownLanguageOption;
  // A --language option asked for a translation that couldn't be loaded
  // (no catalogue found, or the system lacks that language's locale)
  bool requestedTranslationMissing = false;
  // Said only once the log window exists (see appearanceLogMsg below for why)
  wxString translationsLogMsg;
#ifdef WXM_EMBED_HELP
  wxm::EmbeddedHelp::SetArchive(WXM_EMBEDDED(manual));
#endif
  m_translations = std::make_unique<wxTranslations>();
#ifdef WXM_EMBED_TRANSLATIONS
  // wxTranslations owns the loader; this pointer is only for the log below.
  auto *const embeddedTranslations =
    new EmbeddedTranslationsLoader(WXM_EMBEDDED(translations));
  m_translations->SetLoader(embeddedTranslations);
#endif
  wxTranslations::Set(m_translations.get());
  {
    // If supported: Generate symbolic backtraces on crashes.
#if wxUSE_ON_FATAL_EXCEPTION && wxUSE_DEBUGREPORT
    wxHandleFatalExceptions(true);
#endif
    // Make sure child Maxima processes are killed if we are terminated by a
    // signal instead of shutting down cleanly (no-op on Windows).
    MaximaProcessManager::SetupTerminationHandlers();
#ifdef __WXMSW__
    // After an update the .wxmx/.wxm/.mac association often still points at the
    // previous install path; re-point it at the wxMaxima that is running now.
    wxMaxima::RepairFileAssociations();
#endif
    int major;
    int minor;
    wxGetOsVersion(&major, &minor);

    // Directdraw should be faster, but crashes on closing on Win7.
    if ((major > 6) || ((major == 6) && (minor > 1)))
      wxSystemOptions::SetOption("msw.display.directdraw", "1");
    else
      wxSystemOptions::SetOption("msw.display.directdraw", "0");
    // No spell checking in our dialog's input portions on the mac.
    wxSystemOptions::SetOption("mac.textcontrol-use-spell-checker", "0");

    // Migrate an eventual old config file to the location XDG wants it to be.
#ifndef __WXMSW__
    wxStandardPaths::Get().SetFileLayout(wxStandardPaths::FileLayout_Classic);
    wxString configFileOld =
      wxStandardPaths::Get().GetUserConfigDir() + wxS("/") +
      wxStandardPaths::Get().MakeConfigFileName(
                                                wxString(wxS("wxMaxima")), wxStandardPaths::ConfigFileConv_Dot);
    wxStandardPaths::Get().SetFileLayout(wxStandardPaths::FileLayout_XDG);
    wxString configFileXDG =
      wxStandardPaths::Get().GetUserConfigDir() + wxS("/") +
      wxStandardPaths::Get().MakeConfigFileName(
                                                wxString(wxS("wxMaxima")), wxStandardPaths::ConfigFileConv_Ext);

    if (!wxFileExists(configFileXDG)) {
      wxFileName xdgDir(configFileXDG);
      wxString dirName(xdgDir.GetPath());
      if (!wxDirExists(dirName))
        wxMkdir(dirName, 0700);
      if (wxFileExists(configFileOld))
        wxCopyFile(configFileOld, configFileXDG);
    }
#endif

    wxLanguage lang;
    {
      long lng = wxLocale::GetSystemLanguage();
      wxConfig(wxS("wxMaxima"), wxEmptyString, m_configFileName)
        .Read(wxS("language"), &lng);
      if (lng == wxLANGUAGE_UNKNOWN)
        lng = wxLANGUAGE_DEFAULT;
      lang = static_cast<wxLanguage>(lng);
    }
    // --language overrides the configured language for this session. It has
    // to be looked for here, before the command line is parsed further down,
    // since the parser's own messages are translated into this language.
    const wxArrayString &arguments = argv.GetArguments();
    if (const auto languageOption = wxm::cmdline::PrescanLongOption(
            std::vector<wxString>(arguments.begin(), arguments.end()),
            wxS("language"))) {
      const int requested = wxm::UiLanguageFromCode(*languageOption);
      if (requested == wxLANGUAGE_UNKNOWN)
        unknownLanguageOption = *languageOption;
      else {
        lang = static_cast<wxLanguage>(requested);
        Configuration::SetLanguageOverride(requested);
        // English is what the program is written in: it has no catalogue.
        requestedTranslationMissing =
          !wxLocale::GetLanguageCanonicalName(lang).StartsWith(wxS("en"));
      }
    }

    {
      // UseDefault() alone would apply the *system's* default locale
      // unconditionally, silently ignoring a language the user explicitly
      // picked in our own configuration (as opposed to "follow the system
      // default", which is what wxLANGUAGE_DEFAULT means here).
      bool localeSet = false;
      if (lang != wxLANGUAGE_DEFAULT) {
        const wxLanguageInfo *langInfo = wxLocale::GetLanguageInfo(lang);
        if (langInfo)
          localeSet = wxUILocale::UseLocaleName(langInfo->CanonicalName);
      }
      if (!localeSet)
        wxUILocale::UseDefault();
    }

    // Create the temporary directory if it doesn't exist
    // On some platforms, the temporary directory has an application-specific
    // path element prepended doesn't exist by default in the temporary
    // directory. We must create it, otherwise all uses  of the temporary
    // directory will fail. This happens e.g. on Windows 10.
    auto const tempDir = wxStandardPaths::Get().GetTempDir();
    if (!wxDirExists(tempDir))
      wxMkdir(tempDir, 0700);

    wxFileTranslationsLoader::AddCatalogLookupPathPrefix(m_dirstruct.LocaleDir());
    wxFileTranslationsLoader::AddCatalogLookupPathPrefix(m_dirstruct.LocaleDir() +
                                                         wxS("/wxwin"));
    wxFileTranslationsLoader::AddCatalogLookupPathPrefix(wxS("/usr/share/locale"));
    wxFileTranslationsLoader::AddCatalogLookupPathPrefix(wxS("/usr/local/share/locale"));

    if (wxLocale::IsAvailable(lang))
      wxTranslations::Get()->SetLanguage(lang);

    /* Maxima depending on the lisp it was compiled by and the lisp's version
       might only support Unicode if LANG tells it so.

       Do we reckon we improve something if we set maxima's language, as well?
    */
    if ((wxLocale::IsAvailable(lang)) && (lang != wxLANGUAGE_DEFAULT)) {
      // Set maxima's language, as well.
      //
      // wxLocale().GetCanonicalName() (a fresh, un-Init()ed instance) always
      // returns an empty string once wxUILocale -- rather than wxLocale::Init()
      // -- is what actually set the active locale above: GetCanonicalName()
      // reads back this *instance's own* m_strShort, which only wxLocale::Init()
      // ever populates. Query wxUILocale's actual current locale instead in
      // that case (confirmed live: it correctly reports e.g. "de_DE.UTF-8"
      // after UseLocaleName("de") above, while wxLocale().GetCanonicalName()
      // stays empty).
      wxString localeName;
      localeName = wxUILocale::GetCurrent().GetName();
      if(localeName.IsEmpty())
        localeName = wxS("C");
      if ((!localeName.Upper().EndsWith(wxS("UTF-8"))) &&
          (!localeName.Upper().EndsWith(wxS("UTF8"))) &&
          (!localeName.Upper().EndsWith(wxS("UTF-16"))) &&
          (!localeName.Upper().EndsWith(wxS("UTF16"))) &&
          (!localeName.Upper().EndsWith(wxS("UTF-32"))) &&
          (!localeName.Upper().EndsWith(wxS("UTF32"))))
        {
        if (wxLocale().GetSystemEncoding() == wxFONTENCODING_UTF16)
          localeName += wxS(".UTF-16");
        else {
          if (wxLocale().GetSystemEncoding() == wxFONTENCODING_UTF32)
            localeName += wxS(".UTF-32");
          else {
            localeName += wxS(".UTF-8");
          }
        }
        Configuration::SetMaximaLang(localeName);
        wxSetEnv(wxS("LANG"), localeName);
      }
    }
    wxTranslations::Get()->AddCatalog(wxS("wxMaxima"));
    if (requestedTranslationMissing)
      requestedTranslationMissing =
        !wxLocale::IsAvailable(lang) ||
        !wxTranslations::Get()->IsLoaded(wxS("wxMaxima"));
#ifdef WXM_EMBED_TRANSLATIONS
    if (!embeddedTranslations->LoadedEmbedded().IsEmpty())
      translationsLogMsg = wxS("Translations: using the catalogue for ") +
        wxJoin(embeddedTranslations->LoadedEmbedded(), wxS(',')) +
        wxS(" that is compiled into wxMaxima");
#endif
    /* Add standard wxWidgets catalogs ("wxstd" and possible port-specific catalogs). */
    /* returns false, if no suitable catalog was found, in this case log that.
       Not with wxLogMessage() here: no log target exists yet, so wx's
       wxLogGui fallback would stop the start-up with a modal dialog for a
       mere debug message (seen with a UI language whose wxstd catalogue
       isn't installed). */
    if (wxTranslations::Get()->AddStdCatalog() == false) {
      if (!translationsLogMsg.empty())
        translationsLogMsg += wxS("\n");
      translationsLogMsg +=
        wxS("Translations: no standard wxWidgets catalogs were found");
    }
  }

  wxm::startup::Mark(wxS("locale and translations set up"));
  bool exitAfterEval = false;
  bool evalOnStartup = false;

  // The arguments as wxWidgets split them (on Windows from the one string
  // WinMain() gets). Started as wxmxdiff, a --diff is added.
  const wxArrayString &originalArgs = argv.GetArguments();
  const std::vector<wxString> args = wxm::cmdline::DiffAliasArguments(
    std::vector<wxString>(originalArgs.begin(), originalArgs.end()));


#ifdef __WXMSW__
  StdioDebugLog(wxString::Format(wxS("before cmdLineParser.Parse(): stdout %s"),
                                 DescribeStream(stdout)));
#endif
  wxCmdLineParser cmdLineParser;
  int cmdLineError = wxm::cmdline::Parse(cmdLineParser, args);
#ifdef __WXMSW__
  StdioDebugLog(wxString::Format(
      wxS("after cmdLineParser.Parse() (result=%d): stdout %s"), cmdLineError,
      DescribeStream(stdout)));
#endif
  const wxm::cmdline::Settings cmdLine = wxm::cmdline::Interpret(cmdLineParser);

  if (cmdLine.singleProcess)
    m_allWindowsInOneProcess = true;

  if (cmdLine.singleThread)
    Configuration::UseThreads(false);

  if (cmdLineError != 0)
    exit(1);

  if (cmdLine.jobs && (*cmdLine.jobs < 1)) {
    wxMessageOutput::Get()->Printf(_("--jobs needs a whole number above 0.\n"));
    exit(1);
  }

  // Reported only now that the log and the translations are set up; the
  // configured language was used meanwhile.
  if (!unknownLanguageOption.IsEmpty()) {
    wxMessageOutput::Get()->Printf(
        _("Unknown language \"%s\". Use a code like de, pt_BR or zh_CN.\n"),
        unknownLanguageOption);
    exit(1);
  }
  // Attention: The config file is changed by
  // wxMaximaFrame::wxMaximaFrame::ReReadConfig
  if (cmdLine.ini) {
    Configuration::m_configfileLocation_override = *cmdLine.ini;
    wxConfig::Set(
                  new wxFileConfig(wxS("wxMaxima"), wxEmptyString,
                                   Configuration::m_configfileLocation_override));
  } else
    wxConfig::Set(new wxConfig(wxS("wxMaxima")));

  // Pull the light/dark appearance lever now -- before the first top-level
  // window is created further down -- so the native chrome (menus, toolbars,
  // sidebars, dialogs) follows it on Windows, where wxApp::SetAppearance()
  // only affects the chrome when called during startup: on MSW it bails out
  // with AppearanceResult::CannotChange (see src/msw/darkmode.cpp) the moment
  // wxTopLevelWindows is non-empty, i.e. as soon as ANY top-level window --
  // shown or not -- has been constructed (GH #2274). This block has to run
  // before that happens, which is why m_logWindow -- itself a real wxFrame
  // under the hood via wxLogFrame, constructed unconditionally by
  // wxLogWindow's own constructor regardless of its "show" argument -- is
  // created further down, AFTER this block, rather than right at the top of
  // OnInit() as it used to be. The runtime call in wxMaxima::ConfigChanged()
  // stays for macOS/GTK, which can switch live. Read the saved setting
  // straight from the just-installed config (mirrors Configuration's own
  // read: default followSystem, clamp to the valid range).
  // Only the actual SetAppearance() call needs to happen this early (before
  // the log window below creates the first top-level window); logging its
  // result does not, and doing so here would hit wx's default wxLogGui
  // fallback (no custom log target exists yet) -- which pops up a modal
  // dialog for the message instead of writing it to the log window like
  // every other wxLogMessage() call in this app. logImmediately=false
  // defers that logging; the message itself is logged below, once
  // m_logWindow exists.
  wxString appearanceLogMsg;
  {
    long appearance = static_cast<long>(Configuration::Appearance::followSystem);
    wxConfig::Get()->Read(wxS("appearance"), &appearance);
    if (appearance < 0 ||
        appearance > static_cast<long>(Configuration::Appearance::followSystem))
      appearance = static_cast<long>(Configuration::Appearance::followSystem);
    appearanceLogMsg = ApplyAppearanceToApp(
        static_cast<Configuration::Appearance>(appearance),
        /*logImmediately=*/false);
  }

  // if DEBUG=1 show the logwindow at start, else hide it.
  // in wxMaxima.cpp we later read a configuration variable (LogWindow) and show/hide it, according to the previous state (issue #2033).
  // Created hidden and shown by ShowLogWindow(), which in a --batch or
  // --export run doesn't activate it.
  m_unattended = cmdLine.batch || !cmdLine.exports.empty();
  m_logWindow = new wxLogWindow(nullptr, wxS("wxMaxima log window"), false, false);
#if (DEBUG==1)
  ShowLogWindow(true);
#endif
  if (!appearanceLogMsg.empty())
    wxLogMessage("%s", appearanceLogMsg);
  if (!translationsLogMsg.empty())
    wxLogMessage("%s", translationsLogMsg);

  if (cmdLine.logToStderr) {
#ifdef __WXMSW__
    // Windows *GUI applications* do not have stderr (and stdout/stdin) assigned.
    // If RedirectStdioToParent() already bound them to the parent's console or to
    // a redirected pipe/file (e.g. when run from a terminal or under ctest), keep
    // those -- creating a separate console here would detach us from the pipe the
    // caller is capturing. Only when we have no usable stderr (interactive
    // double-click launch) do we open a separate text window for the log.
    if (!HaveStdErrHandle()) {
      FreeConsole(); // it does not seem to work without the FreeConsole() / AllocConsole() calls.
      // create a separate new console window
      AllocConsole();
      // attach the new console to this application's process
      AttachConsole(GetCurrentProcessId());
      // reopen the std I/O streams to redirect I/O to the new console
      if (!freopen("CON", "w", stdout)) wxLogMessage(_("Re-opening STDOUT failed."));
      if (!freopen("CON", "w", stderr)) wxLogMessage(_("Re-opening STDERR failed."));
      if (!freopen("CON", "r", stdin)) wxLogMessage(_("Re-opening STDIN failed."));
    }
#endif
    m_logChain = std::make_unique<wxLogChain>(new wxLogStderr);
  }
  // The log window (and with --logtostderr, stderr) is the log target now:
  // hand it what was logged before it existed. earlyLog itself stays
  // installed underneath them, and becomes the active target again (and is
  // deleted by wxWidgets on exit) once the log window is gone.
  earlyLog->Replay();
  wxm::startup::Mark(wxS("command line parsed, appearance set, log window created"));

  if (cmdLine.debug)
    Configuration::SetDebugmode();

  if (cmdLine.pipe)
    Maxima::SetPipeToStdErr(true);

  if (cmdLine.exitOnError) {
    wxMaxima::ExitOnError();
    LoggingMessageDialog::SetNonInteractive();
  }

  if (cmdLine.enableIpc)
    wxMaxima::EnableIPC();

  wxMaxima::ExtraMaximaArgs(cmdLine.extraMaximaArgs);

  if (cmdLine.wxMathMLLisp)
    wxMathML::Set_MathML_Filename(*cmdLine.wxMathMLLisp);

  if (cmdLine.maxima)
    wxMaxima::Set_Maxima_Commandline_Filename(*cmdLine.maxima);

  if (cmdLine.screenshot) {
    // A screenshot for a translated manual that shows the English user
    // interface is worse than none: the manual falls back to the English
    // image anyway, and a copy of it ships twice. That is what the
    // screenshots workflow produced for weeks while its build lacked the
    // catalogues.
    if (requestedTranslationMissing) {
      wxMessageOutput::Get()->Printf(
          wxS("The translation --language asked for couldn't be loaded "
              "(no wxMaxima.mo found, or no system locale for it); "
              "not making an untranslated screenshot.\n"));
      exit(1);
    }
    RequestScreenshot(cmdLine.screenshot.value_or(wxString()));
    // The scene is evaluated, and nothing may wait for a click.
    evalOnStartup = true;
    LoggingMessageDialog::SetNonInteractive();
  }

  if (!cmdLine.exports.empty()) {
    // One worksheet is exported per run: with several files every window
    // would write the same export files.
    if (cmdLine.filesToOpen.size() != 1) {
      wxMessageOutput::Get()->Printf(
        _("--export needs exactly one file to export.\n"));
      exit(wxMaxima::EXIT_EXPORT_FAILED);
    }
    for (const auto &file : cmdLine.exports)
      if (!wxm::ExportFormatFromFileName(file)) {
        wxMessageOutput::Get()->Printf(
          _("--export: the name of %s has to end in .html, .tex, .typ, .pdf, "
            ".mac, .wxm or .wxmx.\n"),
          file);
        exit(wxMaxima::EXIT_EXPORT_FAILED);
      }
    wxMaxima::RequestExports(cmdLine.exports);
    // Nothing may wait for a click on the way.
    LoggingMessageDialog::SetNonInteractive();
  }

  wxInitAllImageHandlers();

  wxFileSystem::AddHandler(new wxZipFSHandler);

#ifdef __WXMSW__
  wxString oldWorkingDir = wxGetCwd();
  if (!wxGetEnv(wxS("BUILD_DIR"), nullptr)) {
    wxString dir = wxPathOnly(wxStandardPaths::Get().GetExecutablePath());
    if (dir != wxEmptyString)
      wxSetWorkingDirectory(
                            wxPathOnly(wxStandardPaths::Get().GetExecutablePath()));
  }
  wxSetWorkingDirectory(oldWorkingDir);
#endif

  Bind(wxEVT_MENU, &MyApp::OnFileMenu, this);

#if defined __WXOSX__
  wxString path;
  wxGetEnv(wxS("PATH"), &path);
  wxSetEnv(wxS("PATH"), path << wxS(":/usr/local/bin"));

  //! The macintosh global menu
  wxMenuBar *menubar = new wxMenuBar;
  wxMenu *menu = new wxMenu;
  menu->Append(wxID_NEW, _("&New\tCtrl+N"));
  menu->Append(wxID_OPEN, _("&Open\tCtrl+O"));
  menu->Append(wxID_PREFERENCES, _("Preferences"));
  menu->Append(wxID_EXIT, _("Exit"));
  menubar->Append(menu, _("File"));
  // add open, new, etc options to your menubar.
  wxMenuBar::MacSetCommonMenuBar(menubar);

  menubar->Bind(wxEVT_COMMAND_MENU_SELECTED, &MyApp::OnFileMenu, this);
  Bind(wxEVT_COMMAND_MENU_SELECTED, &MyApp::OnFileMenu, this);
  wxApp::SetExitOnFrameDelete(false);
#endif

  if (cmdLine.version) {
#ifdef __WXMSW__
    StdioDebugLog(wxString::Format(
        wxS("entering -v branch: stdout %s, wxMessageOutput::Get()=%p"),
        DescribeStream(stdout), static_cast<void *>(wxMessageOutput::Get())));
#endif
    if (WxMaximaGitShortHash())
      printf("wxMaxima %s (Git version: %s)\n", WXMAXIMA_VERSION, WxMaximaGitShortHash()); // flawfinder: ignore -- constant format string
    else
      printf("wxMaxima %s\n", WXMAXIMA_VERSION); // flawfinder: ignore -- constant format string
#ifdef __WXMSW__
    StdioDebugLog(wxS("after Printf, before exit(0)"));
#endif
    exit(0);
  }

  if (cmdLine.batch) {
    evalOnStartup = true;
    exitAfterEval = true;
    LoggingMessageDialog::SetNonInteractive();
#ifdef __WXMSW__
    DisableConsoleQuickEdit();
#endif
  }

  m_configuration = std::make_unique<Configuration>();
  wxm::startup::Mark(wxS("image handlers and application-wide configuration ready"));

  if (cmdLine.eval)
    evalOnStartup = true;

  bool windowOpened = false;
  //! The files from the command line, each to be opened in a window of its own
  const std::vector<wxString> &filesToOpen = cmdLine.filesToOpen;

  if (cmdLine.diff) {
    wxArrayString diffFiles;
    for (const auto &param : cmdLine.params)
      diffFiles.push_back(param);
    if (diffFiles.size() >= 2 && diffFiles.size() <= 3) {
      DiffFrame *diffFrame = new DiffFrame(nullptr, diffFiles, this->m_configuration.get());
      diffFrame->Show();
      windowOpened = true;
    } else {
      // A modal box (rather than wxLogError) so it is shown reliably even
      // though we are about to return false and never start the event loop.
      wxMessageBox(_("Comparing worksheets (the --diff option or the wxmxdiff "
                     "command) needs 2 or 3 files to compare."),
                   _("Error"), wxOK | wxICON_ERROR);
      return false;
    }
  }

  // Every file gets a tab (or a window) and a Maxima of its own, so a file that would
  // only produce an error message is dropped before that is started.
  if (!filesToOpen.empty()) {
    const std::vector<wxString> openable = OpenableFiles(filesToOpen);
    // Several files the user is going to work with: one window, a tab each
    // (GH #2883). A batch or export run still processes each file in a window
    // of its own, as each has a Maxima and an exit status of its own.
    // With tabs switched off, a window each, as before tabs.
    if ((openable.size() > 1) && !evalOnStartup && !exitAfterEval &&
        cmdLine.exports.empty() &&
        wxConfig::Get()->ReadBool(wxS("tabbedWorksheets"), true))
      NewWindowWithTabs(openable);
    else if (cmdLine.batch) {
      // Not all at once: a Maxima for every file of a big batch run would
      // fight for the processor and the memory (wxm::BatchQueue).
      m_batchQueue = std::make_unique<wxm::BatchQueue>(
        openable, cmdLine.jobs ? static_cast<std::size_t>(*cmdLine.jobs)
                               : wxm::DefaultBatchJobs());
      StartQueuedBatchFiles();
    }
    else
      for (const auto &fileToOpen : openable)
        NewWindow(fileToOpen, evalOnStartup, exitAfterEval);
    // Nothing the user asked for can be opened: they have been told, and an
    // empty window isn't what they wanted. A batch or export run reports it
    // the way it reports a file that doesn't exist.
    if (openable.empty()) {
      if (exitAfterEval || !cmdLine.exports.empty())
        exit(wxMaxima::EXIT_FILE_OPEN_FAILED);
      return false;
    }
    windowOpened = true;
  }

  if (!windowOpened)
    NewWindow();

  return true;
}

int MyApp::OnExit() {
  Configuration::g_stats.Report();
  for(auto i:m_wxMaximaProcesses)
    i->Detach();
#ifdef __WXMSW__
  RestoreConsoleMode();
#endif
  return wxMaxima::GetExitCode();
}

int MyApp::OnRun() {
  wxApp::OnRun();
  return 0;
}

wxMaxima *MyApp::NewWindow(const wxString &file, bool evalOnStartup,
                           bool exitAfterEval, unsigned char *wxmData,
                           std::size_t wxmLen) {

  wxString realFile = file;
  if (file.Contains(wxS("#"))) {
    realFile = file.BeforeFirst(wxS('#'));
  }

  wxString title = _("wxMaxima");
  if (realFile.Length() > 0)
    title = std::move(realFile);

  // CountWindows() counts the wxMaxima windows that already exist; +1 for the
  // one we are about to create, which is the number we put into its title.
  size_t numberOfWindows = wxMaximaFrame::CountWindows() + 1;

  if (numberOfWindows > 1)
    title = wxString::Format(_("wxMaxima %ld"), static_cast<long>(numberOfWindows));

  wxString initialContents;
  if (wxmData) {
    // Unzip the .wxm file
    wxMemoryInputStream istream(wxmData, wxmLen);
    wxTextInputStream textIn(istream, "\t", wxConvAuto(wxFONTENCODING_UTF8));
    wxString line;
    wxString block;
    while (!istream.Eof()) {
      line = textIn.ReadLine();
      if ((line.StartsWith("/*")) || (line.EndsWith("*/"))) {
        initialContents += block;
        initialContents += line + "\n";
        block.Clear();
      } else
        block += line + "\n";
    }
    initialContents += block;
  }
  wxMaxima *frame = new wxMaxima(nullptr, wxID_ANY, title, file, initialContents);
  wxm::startup::Mark(wxS("main window constructed"));
  frame->EvalOnStartup(evalOnStartup);
  frame->ExitAfterEval(exitAfterEval);
  // A --batch or --export run is often started from a script or a terminal
  // while the user goes on typing elsewhere; activating its window would take
  // the keyboard away from them.
  if (frame->RunsUnattended())
    frame->ShowWithoutActivating();
  else
    frame->Show(true);
  wxm::startup::Mark(wxS("main window shown"));
  frame->ShowTip(false);
  return frame;
}

void MyApp::NewWindowWithTabs(const std::vector<wxString> &files) {
  wxMaxima *frame = new wxMaxima(nullptr, wxID_ANY, _("wxMaxima"), wxEmptyString,
                                 wxEmptyString, wxDefaultPosition, wxDefaultSize,
                                 false);
  wxm::startup::Mark(wxS("main window constructed"));
  frame->Show(true);
  wxm::startup::Mark(wxS("main window shown"));
  // Once the event loop runs, as a single file is opened from the idle loop.
  frame->CallAfter([frame, files] {frame->OpenFilesInTabs(files);});
  frame->ShowTip(false);
}

void MyApp::OnFileMenu(wxCommandEvent &ev) {
  if(ev.GetId() == EventIDs::menu_help_numberformats)
    {
      NewWindow(wxEmptyString, false, false, NUMBERFORMATS_WXM,
                NUMBERFORMATS_WXM_SIZE);
    }
  else if(ev.GetId() == EventIDs::menu_help_2d)
    {
      NewWindow(wxEmptyString, false, false, DRAW2D_WXM,
                DRAW2D_WXM_SIZE);
    }
  else if(ev.GetId() == EventIDs::menu_help_3d)
    {
      NewWindow(wxEmptyString, false, false, DISPLAYING3DCURVES_WXM,
                DISPLAYING3DCURVES_WXM_SIZE);
    }
  else if(ev.GetId() == EventIDs::menu_help_varnames) {
    NewWindow(wxEmptyString, false, false, VARIABLENAMES_WXM,
              VARIABLENAMES_WXM_SIZE);
  }
  else if(ev.GetId() == EventIDs::menu_help_listaccess) {
    NewWindow(wxEmptyString, false, false, FASTLISTACCESS_WXM,
              FASTLISTACCESS_WXM_SIZE);
  }
  else if(ev.GetId() == EventIDs::menu_help_fittingData) {
    NewWindow(wxEmptyString, false, false, FITTINGEQUATIONS_WXM,
              FITTINGEQUATIONS_WXM_SIZE);
  }
  else if(ev.GetId() == EventIDs::menu_help_solving) {
    NewWindow(wxEmptyString, false, false, SOLVINGEQUATIONS_WXM,
              SOLVINGEQUATIONS_WXM_SIZE);
  }
  else if(ev.GetId() == EventIDs::menu_help_diffequations) {
    NewWindow(wxEmptyString, false, false, DIFFEQUATIONS_WXM,
              DIFFEQUATIONS_WXM_SIZE);
  }
  else if(ev.GetId() == EventIDs::menu_help_tolerances) {
    NewWindow(wxEmptyString, false, false, TOLERANCECALCULATIONS_WXM,
              TOLERANCECALCULATIONS_WXM_SIZE);
  }
  else if(ev.GetId() == EventIDs::menu_help_memoizing) {
    NewWindow(wxEmptyString, false, false, MEMOIZING_WXM, MEMOIZING_WXM_SIZE);
  }
  else if(ev.GetId() == EventIDs::menu_help_casvsprogramming) {
    NewWindow(wxEmptyString, false, false, CASVSPROGRAMMINGLANGUAGE_WXM, CASVSPROGRAMMINGLANGUAGE_WXM_SIZE);
  }
  else if(ev.GetId() == wxID_OPEN) {
    wxString lastPath;
    wxConfig::Get()->Read(wxS("lastPath"), &lastPath);
    wxString file =
      wxFileSelector(_("Open"), wxEmptyString, wxEmptyString, wxEmptyString,
                     _("All openable types (*.wxm, *.wxmx, *.mac, *.out, "
                       "*.xml)|*.wxm;*.wxmx;*.mac;*.out;*.xml|"
                       "wxMaxima document (*.wxm, *.wxmx)|*.wxm;*.wxmx|"
                       "Maxima session (*.mac)|*.mac|"
                       "Xmaxima session (*.out)|*.out|"
                       "xml from broken .wxmx (*.xml)|*.xml"),
                     wxFD_OPEN);
    if (!file.empty()) {
      // On the mac the "File/New" menu item by default opens a new window
      // instead of reusing the old one.
      NewWindow(file);
    }
  }
  else if(ev.GetId() == wxID_NEW) {
    // Mac computers insist that all instances of a new application need to
    // share the same process. On all other OSes we create a separate process
    // for each window: This way if one instance of wxMaxima crashes all the
    // other instances are still alive.
    if (m_allWindowsInOneProcess)
      NewWindow();
    else {
      // Compile a list of arguments we want to pass to the new process
      std::vector<wxString> args;
      args.emplace_back(wxStandardPaths::Get().GetExecutablePath().mb_str());

      if (Configuration::m_configfileLocation_override != wxEmptyString)
        {
          args.emplace_back("-f");
          args.push_back(Configuration::m_configfileLocation_override);
        }
      if (wxMaxima::Get_Maxima_Commandline_Filename() != wxEmptyString)
        {
          args.emplace_back("-m");
          args.push_back(wxMaxima::Get_Maxima_Commandline_Filename());
        }
      if (Configuration::GetDebugmode())
        args.emplace_back("--debug");
      if (Maxima::GetPipeToStdErr())
        args.emplace_back("--pipe");
      if (wxMaxima::GetExitOnError())
        args.emplace_back("--exit-on-error");
      if (wxMaxima::GetEnableIPC())
        args.emplace_back("--enableipc");
      if (!wxMaxima::ExtraMaximaArgs().IsEmpty())
        {
          args.emplace_back("-u");
          args.push_back(wxMaxima::ExtraMaximaArgs());
        }

      // wxExecute wants the arguments as C strings, not as wxStrings =>
      // generate those C strings
      std::vector<wxCharBuffer> args_c_strings;
      for(const auto &i : args)
        {
          wxCharBuffer buf = i.utf8_str();
          args_c_strings.push_back(buf);
        }

      // Additionally wxExecute expects these C strings in a C array.
      std::vector<char *> argslist;
      for(auto &i : args_c_strings)
        argslist.push_back(static_cast<char *>(i.data()));
      // Add an "end of arguments list" marker to the list of arguments
      argslist.push_back(nullptr);
      wxProcess *prcss = new wxProcess;
      // Let's generate an unique pointer to that one so C++ automatically destroys it
      // once it is no more needed.
      wxExecute(argslist.data(),
                wxEXEC_HIDE_CONSOLE | wxEXEC_ASYNC | wxEXEC_MAKE_GROUP_LEADER,
                prcss);
      m_wxMaximaProcesses.push_back(prcss);
      // Tell wxWidgets that we don't want any signals from this process
      prcss->Detach();
      wxLogMessage(_("Starting a new wxMaxima process for a new window"));
    }
  }
  else if(ev.GetId() == wxID_PREFERENCES) {
    Configuration config;
    ConfigDialogue *configW = new ConfigDialogue(nullptr);
    configW->Centre(wxBOTH);
    if (configW->ShowModal() == wxID_OK)
      configW->WriteSettings();

    configW->Destroy();
    wxConfig::Get()->Flush();
  }
}

#ifdef __WXMAC__
void MyApp::MacNewFile() {
  const wxWindow *frame = GetTopWindow();
  if (frame == nullptr)
    NewWindow();
}

void MyApp::MacOpenFile(const wxString &file) {
  for (const auto &openable : OpenableFiles({file}))
    NewWindow(openable);
}

#endif // __WXMAC__

std::vector<wxString> MyApp::OpenableFiles(const std::vector<wxString> &files) {
  std::vector<wxString> openable;
  wxString refused;
  std::size_t refusedCount = 0;
  // Enough to recognise what happened, without a message box taller than
  // the screen when somebody opens a whole directory.
  constexpr std::size_t maxListed = 10;
  for (const auto &file : files) {
    wxString realFile = file;
    if (realFile.Contains(wxS("#")))
      realFile = realFile.BeforeFirst(wxS('#'));
    // A file that doesn't exist is left to MaximaFileIO::OpenFile() to report,
    // as before: a batch run then fails with EXIT_FILE_OPEN_FAILED.
    const wxString whyNot =
      wxFileExists(realFile) ? wxm::WhyFileCannotBeOpened(realFile) : wxString();
    if (whyNot.IsEmpty()) {
      openable.push_back(file);
      continue;
    }
    if (refusedCount < maxListed)
      refused += wxS("\n") + wxFileName(realFile).GetFullName() + wxS(": ") + whyNot;
    refusedCount++;
  }
  if (refusedCount > maxListed)
    refused += wxS("\n") +
      wxString::Format(_("...and %lu more."),
                       static_cast<unsigned long>(refusedCount - maxListed));
  if (refusedCount > 0)
    LoggingMessageBox(_("wxMaxima did not open these files:") + refused,
                      _("Error"), wxOK | wxICON_EXCLAMATION);
  return openable;
}

void MyApp::OnAssertFailure(const wxChar *file, int line, const wxChar *func,
                            const wxChar *cond, const wxChar *msg) {
  if (!LoggingMessageDialog::IsNonInteractive()) {
    // Interactive use: keep wxWidgets' default behaviour (the assert dialog).
    wxApp::OnAssertFailure(file, line, func, cond, msg);
    return;
  }

  // Non-interactive (batch/test) mode: the default modal assert dialog would
  // pop up on a headless CI runner with nobody to dismiss it and wedge the
  // process until the job's wall-clock limit. Print the assertion so the CI
  // log shows exactly which one fired, then abort - turning an undiagnosable
  // hang into a fast test failure with a usable backtrace/core.
  wxString report =
    wxString::Format(wxS("wxMaxima assertion failed: %s:%d"),
                     (file && *file) ? wxString(file) : wxString(wxS("?")), line);
  if (func && *func)
    report += wxString::Format(wxS(" in %s"), func);
  if (cond && *cond)
    report += wxString::Format(wxS(": \"%s\""), cond);
  if (msg && *msg)
    report += wxString::Format(wxS(": %s"), msg);
  report += wxS("\n");

  fputs(report.utf8_str().data(), stderr);
  fflush(stderr);
  abort();
}

#ifdef USE_QA
#if wxUSE_ON_FATAL_EXCEPTION && wxUSE_DEBUGREPORT
void MyApp::OnFatalException()
{
    // Kill child Maxima processes first (async-signal-safe), so a crash can't
    // leave a busy Maxima orphaned while we generate the debug report.
    MaximaProcessManager::KillAllChildMaximas();
    GenerateDebugReport(wxDebugReport::Context_Exception);
}

// Adapted from wxWidget's report sample
void MyApp::GenerateDebugReport(wxDebugReport::Context ctx)
{
    {
      wxDebugReportCompress *report = new wxDebugReportCompress;

      // add all standard files: currently this means just a minidump and an
      // XML file with system info and stack trace
      report->AddAll(ctx);

      // you can also call report->AddFile(...) with your own log files, files
      // created using wxRegKey::Export() and so on, here we just add a test
      // file containing the date of the crash
      wxFileName fn(report->GetDirectory(), "timestamp.my");
      wxFFile file(fn.GetFullPath(), "w");
      if ( file.IsOpened() )
        {
          wxDateTime dt = wxDateTime::Now();
          file.Write(dt.FormatISODate() + ' ' + dt.FormatISOTime());
          file.Close();
        }

      // No translation after a crash, as the internationalization stuff might have been
      // broken by the crash.
      report->AddText("README.txt",
                      "On crashes, if the compiler has provided enough information\n"
                      "and wxWidgets knows how to interpret it we might get a stack\n"
                      "backtrace, that contains the exact line of program code the\n"
                      "crash happened in, what parameters the function that crashed\n"
                      "was called with and, if that does still not explain the crash\n"
                      "how we ended up in that situation.\n"
                      "With all that information fixing a crash usually only takes\n"
                      "minutes. The rest of the crash report\n"
                      "might be there, if needed, but usually doesn't help too much.\n\n"
                      "be aware, though, that the stack backtrace contains the\n"
                      "parameters of the chain of function calls that ended up in\n"
                      "a crash, and therefore in rare cases might contain personal\n"
                      "information.",
                      "What is this report all about?");
      report->AddFile(fn.GetFullName(), "timestamp of this report");

      // can also add an existing file directly, it will be copied
      // automatically
#ifdef __WXMSW__
      wxString windir;
      if ( !wxGetEnv("WINDIR", &windir) )
        windir = "C:\\Windows";
      fn.AssignDir(windir);
      fn.AppendDir("system32");
      fn.AppendDir("drivers");
      fn.AppendDir("etc");
#else // !__WXMSW__
      fn.AssignDir("/etc");
#endif // __WXMSW__/!__WXMSW__
      fn.SetFullName("hosts");

      if ( fn.FileExists() )
        report->AddFile(fn.GetFullPath(), "Local hosts file");

      // In non-interactive (batch/test) mode, skip the modal dialog so that
      // ctest can kill the process normally after a timeout. Just compress and
      // save the report so developers still get the backtrace on stderr.
      if (LoggingMessageDialog::IsNonInteractive()) {
        if (report->Process()) {
#ifndef __WXMSW__
          // write() is async-signal-safe; the whole crash handler isn't, but
          // this is at least safer than printf for stderr output from a handler.
          const std::string msg =
            std::string("wxMaxima crash report saved to: ") +
            report->GetCompressedFileName().ToStdString() + "\n";
          // Nothing useful to do if even this fails. The if() satisfies glibc's
          // warn_unused_result, which _FORTIFY_SOURCE turns on.
          if (write(STDERR_FILENO, msg.c_str(), msg.size()) < 0) {}
#else
          fputs(("wxMaxima crash report saved to: " +
                 report->GetCompressedFileName().ToStdString() + "\n").c_str(),
                stderr);
#endif
          report->Reset();
        }
      } else {
        // calling Show() is not mandatory, but is more polite
        if ( wxDebugReportPreviewStd().Show(*report) )
          {
            if ( report->Process() )
              {
                wxLogMessage("Report generated in \"%s\".",
                             report->GetCompressedFileName());
                report->Reset();
              }
          }
        //else: user cancelled the report
      }

      delete report;
    }
}
#endif
#endif

#if defined __WXOSX__
  bool MyApp::m_allWindowsInOneProcess = true;
#else
  bool MyApp::m_allWindowsInOneProcess = false;
#endif
std::vector<wxProcess *> MyApp::m_wxMaximaProcesses;
