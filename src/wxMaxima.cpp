// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2008-2009 Ziga Lenarcic <zigalenarcic@users.sourceforge.net>
//            (C) 2011-2011 cw.ahbong <cw.ahbong@gmail.com>
//            (C) 2012-2013 Doug Ilijev <doug.ilijev@gmail.com>
//            (C) 2014-2022 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file defines the contents of the class wxMaxima that contains most of the
  program's logic.

  The worksheet is defined in the class Worksheet instead and
  everything surrounding it in wxMaximaFrame.
*/

#include "MaximaTokenizer.h"
#include "StartupTimes.h"
#include "PersistentTLW.h"
#include "FileOpenKind.h"
#include "ExportFormat.h"
#include "MaximaMenuSync.h"
#include "BTextCtrl.h"
#include <wx/notifmsg.h>
#if defined __WXMSW__
//#include <wchar.h>
#include <wx/msw/wrapwin.h>
#endif
#include <functional>
#include <chrono>
#include <unordered_map>
#include <utility>
#include <vector>
#include <ctime>
#include <algorithm>
#include <wx/zipstrm.h>
#include "wizards/ActualValuesStorageWiz.h"
#include "cells/AnimationCell.h"
#include "wizards/BC2Wiz.h"
#include "cells/CellList.h"
#include "dialogs/ConfigDialogue.h"
#include "dialogs/MaximaNotStartingDialog.h"
#include "dialogs/AboutDialog.h"
#include "wizards/CsvWiz.h"
#include <array>
#include "wizards/WizardCatalog.h"
#include "wizards/DrawWiz.h"
#include "cells/EditorCell.h"
#include "wizards/Gen1Wiz.h"
#include "wizards/Gen2Wiz.h"
#include "wizards/Gen3Wiz.h"
#include "wizards/Gen4Wiz.h"
#include "wizards/Gen5Wiz.h"
#include "wizards/GenWiz.h"
#include "cells/ImgCell.h"
#include "wizards/IntegrateWiz.h"
#include "cells/LabelCell.h"
#include "dialogs/LicenseDialog.h"
#include "dialogs/ChangeLogDialog.h"
#include "wizards/LimitWiz.h"
#include "wizards/ListSortWiz.h"
#include "wizards/MatWiz.h"
#include "dialogs/MaxSizeChooser.h"
#include "Maxima.h"
#include "MaximaVariableUpdates.h"
#include "wizards/Plot2dWiz.h"
#include "wizards/Plot3dWiz.h"
#include "wizards/PlotFormatWiz.h"
#include "graphical_io/Printout.h"
#include "dialogs/ResolutionChooser.h"
#include "wizards/SeriesWiz.h"
#include "StringUtils.h"
#include "WxMaximaManualAnchors.h"
#include "wizards/SubstituteWiz.h"
#include "wizards/SumWiz.h"
#include "wizards/SystemWiz.h"
#include "dialogs/TipOfTheDay.h"
#include "dialogs/TroubleshootingDialog.h"
#include "dialogs/DiffFrame.h"
#include "wxMaximaOSDescription.h"
#include "Version.h"
#include "BuildConfig.h"
#include "WXMformat.h"
#include "WXMXformat.h"
#include "wxMathml.h"
#include "wxMaxima.h"
#include "TabDragPayload.h"
#include "StderrReport.h"
#include "LastWindowExit.h"
#include "ProcStat.h"
#include "SvgBitmap.h"
#include "TabCloseRequest.h"
#include <wx/app.h>
#include <wx/apptrait.h>
#include <wx/stdpaths.h>
#ifdef __WXMSW__
#include <wx/msw/registry.h> // wxRegKey, for RegisterWxmxDiffTool()
#endif
#include <wx/base64.h>
#include <wx/buffer.h>
#include <wx/artprov.h>
#include <wx/clipbrd.h>
#include <wx/colordlg.h>
#include <wx/dir.h>
#include <wx/dynlib.h>
#include <wx/filedlg.h>
#include <wx/filefn.h>
#include <wx/filename.h>
#include <wx/file.h>
#include <wx/log.h>
#include <wx/mimetype.h>
#include <wx/msgdlg.h>
#include <wx/mstream.h>
#include <wx/textfile.h>
#include <wx/thread.h>
#include <wx/tokenzr.h>
#include <wx/uri.h>
#include <wx/utils.h>
#include <wx/wupdlock.h>
#include <wx/windowptr.h>
#include <wx/uiaction.h>
#include <wx/wfstream.h>
#include <wx/zstream.h>
#include <wx/persist/toplevel.h>
#include <wx/sckstrm.h>
#include <wx/txtstrm.h>
#if wxUSE_WEBREQUEST
#include <wx/webrequest.h>
#endif
#include "main.h"
#include <list>
#include <functional>
#include <memory>
#include <wx/sstream.h>
#include <wx/url.h>
#include "Configuration.h"

#ifndef __WXMSW__
#include <csignal>
#include <cstring>
#include <sys/types.h>
#include <unistd.h>
#endif

wxDECLARE_APP(MyApp);


#if defined __WXOSX__
#define MACPREFIX "wxMaxima.app/Contents/Resources/"
#endif

// Make the native chrome (menus, toolbars, sidebars, dialogs) follow the
// worksheet's light/dark appearance. Only wxWidgets 3.3+ can drive the OS
// appearance from inside the app; on older wx this is a no-op (the worksheet is
// themed via its style set, the chrome stays whatever the OS gives us).
//
// On Windows wxWidgets before 3.3.4 only honours this during startup, before
// the first top-level window exists: a later SetAppearance() returns
// AppearanceResult::CannotChange and leaves the chrome untouched (which is why
// only the worksheet used to switch). It is therefore also called early from
// MyApp::OnInit(), not just from ConfigChanged() at runtime. Declared in
// wxMaxima.h so OnInit() can reach it.
//
// wxWidgets 3.3.4 can switch at runtime, but only tells one window about it:
// wxApp::MSWEnableDarkMode() sends WM_SYSCOLORCHANGE to GetTopWindow(), and
// that is how every window re-themes itself. wxMaxima never calls
// SetTopWindow(), so GetTopWindow() is the first top-level window ever
// created -- the hidden log window -- and the worksheet's frame, its floating
// sidebars and an open configuration dialog kept the old appearance: a light
// worksheet in dark chrome. So every top-level window gets the message here.
wxString ApplyAppearanceToApp(Configuration::Appearance appearance,
                              bool logImmediately) {
#if wxCHECK_VERSION(3, 3, 0)
  if (!wxTheApp)
    return wxEmptyString;
  wxApp::Appearance a = wxApp::Appearance::System;
  switch (appearance) {
  case Configuration::Appearance::light:
    a = wxApp::Appearance::Light;
    break;
  case Configuration::Appearance::dark:
    a = wxApp::Appearance::Dark;
    break;
  case Configuration::Appearance::followSystem:
    a = wxApp::Appearance::System;
    break;
  }
  wxApp::AppearanceResult app_res = wxTheApp->SetAppearance(a);
#ifdef __WXMSW__
  if (app_res == wxApp::AppearanceResult::Ok) {
    // Each window passes the message on to its non-top-level children.
    // Empty during the startup call, when there is nothing to re-theme yet.
    for (auto node = wxTopLevelWindows.GetFirst(); node; node = node->GetNext()) {
      wxWindow *win = node->GetData();
      if (!win->IsBeingDeleted())
        ::SendMessage(static_cast<HWND>(win->GetHWND()), WM_SYSCOLORCHANGE, 0, 0);
    }
  }
#endif
  wxString msg;
  if (app_res == wxApp::AppearanceResult::Failure) {
    msg = "Changing the appearance failed.";
  } else if (app_res == wxApp::AppearanceResult::Ok) {
    msg = "Appearance was successfully changed.";
  } else if (app_res == wxApp::AppearanceResult::CannotChange) {
    msg = "Appearance can't be changed any more (currently not used).";
  }
  // logImmediately=false lets a caller that runs before any custom log
  // target exists yet (MyApp::OnInit(), before m_logWindow is constructed
  // -- see the GH #2274 note on why that construction had to move later)
  // defer the actual wxLogMessage() call until one does: without a custom
  // wxLogWindow installed, wxLogMessage() falls back to wx's own default
  // wxLogGui target, which pops up a modal dialog for every message, not
  // just errors -- exactly the "modal dialogue with that debug message"
  // this parameter exists to avoid.
  if (logImmediately && !msg.empty())
    wxLogMessage("%s", msg);
  return msg;
#else
  (void)appearance;
  (void)logImmediately;
  return wxEmptyString;
#endif
}

void wxMaxima::ReloadSettingsIfChanged() {
  if (!GetConfiguration().UpdateNeeded())
    return;
  wxLogMessage(_("The settings were changed in another window: applying them here, too."));
  const wxm::PageSettings pageSettingsBefore = GetConfiguration().PageSettingsInUse();
  GetConfiguration().ReadConfig();
  ApplyReadSettings(pageSettingsBefore);
  GetWorksheet()->UpdateControlsNeeded(true);
}

void wxMaxima::ApplyReadSettings(const wxm::PageSettings &pageSettingsBefore) {
  if (GetConfiguration().PageSettingsInUse() != pageSettingsBefore)
    GetWorksheet()->PageSettingsChanged();
  GetConfiguration().FontChanged();
  if (GetWorksheet()->GetTree())
    GetWorksheet()->GetTree()->FontsChangedList();
  ConfigChanged();
  // The order of the toolbar's sections, or which are shown, may have
  // changed in the "Toolbar" tab.
  if (GetWorksheet()->m_mainToolBar)
    GetWorksheet()->m_mainToolBar->AddTools();
  GetWorksheet()->RequestRecalculation();
  GetWorksheet()->RequestRedraw();
}

void wxMaxima::ConfigChanged() {

  ApplyAppearanceToApp(GetConfiguration().GetAppearance());
  ReconcileMcpServer();
  // The keyboard shortcuts the user gave menu entries (GH #490)
  ApplyMenuShortcuts();
#ifdef WXM_USE_AI_TOOLS
  ReloadAiChatProvider();
#endif

  if (GetWorksheet())
    GetWorksheet()->ApplyOverlayScrollbarsSetting();

  if (GetWorksheet() && (GetWorksheet()->GetTree()))
    GetWorksheet()->GetTree()->FontsChangedList();

  switch (GetConfiguration().ShowLength()) {
  case 0:
    m_session->m_maxOutputCellsPerCommand = 600;
    break;
  case 1:
    m_session->m_maxOutputCellsPerCommand = 1200;
    break;
  case 2:
    m_session->m_maxOutputCellsPerCommand = 5000;
    break;
  case 3:
    m_session->m_maxOutputCellsPerCommand = -1;
    break;
  }
  if(GetWorksheet())
    {
      GetWorksheet()->RequestRecalculation();
      GetWorksheet()->RequestRedraw();
    }
  wxLogMessage(_("Sending configuration data to maxima."));
  // A renderer that can't draw text would show SVG plots without labels.
  // Asked first so that the log always says why plots are or aren't SVG.
  const bool svgRendersText = SvgBitmap::RendersText();
  // The first call renders text, which makes LunaSVG read the name of every
  // font installed on the system.
  wxm::startup::Mark(wxS("checked whether SVG plots can show text"));
  if (m_MenuBar)
    m_MenuBar->Enable(EventIDs::menu_scalablePlots, svgRendersText);
  if (svgRendersText && GetConfiguration().UseSVG())
    m_session->m_configCommands += wxS(":lisp-quiet (setq $wxplot_usesvg t)\n");
  else
    m_session->m_configCommands += wxS(":lisp-quiet (setq $wxplot_usesvg nil)\n");
  if (GetConfiguration().UsePngCairo())
    m_session->m_configCommands += wxS(":lisp-quiet (setq $wxplot_pngcairo t)\n");
  else
    m_session->m_configCommands += wxS(":lisp-quiet (setq $wxplot_pngcairo nil)\n");

  m_session->m_configCommands += wxS(":lisp-quiet (setq $wxsubscripts ") +
    GetConfiguration().GetAutosubscript_string() + wxS(")\n");

  // The options dialog may have changed where Maxima shows its help.
  m_session->m_configCommands += GetConfiguration().MaximaHelpFormatCommand();
  UpdateHelpMenuChecks();

  // A few variables for additional debug info in wxbuild_info();
  m_session->m_configCommands += wxString::Format(wxS(":lisp-quiet (setq wxUserConfDir %s)\n"),
                                       wxm::LispStringExpression(Dirstructure::Get()->UserConfDir()));
  m_session->m_configCommands += wxString::Format(wxS(":lisp-quiet (setq wxHelpDir %s)\n"),
                                       wxm::LispStringExpression(Dirstructure::Get()->HelpDir()));

  // The same paths, but as an actual Maxima struct (wxdirs@userconfdir, ...)
  // instead of a Lisp variable only wxbuild_info() above can see: wxMaxima
  // finds its data in different places on different systems (see
  // Dirstructure's own doc comment), so a .mac file that wants e.g. the
  // user's config directory needs a way to ask for it instead of guessing.
  // Built as several small statements rather than one with named-field
  // initializers (new(wxdirs(userconfdir="...", ...))) because Maxima's
  // defstruct does not actually evaluate those to the field's value - it
  // silently stores the unevaluated "field = value" equation instead.
  //
  // The whole thing is Maxima syntax (needed for "@" struct-field assignment
  // and defstruct), but it must not itself trigger a fresh "(%iN)" prompt:
  // m_configCommands is sent bundled ahead of the next real evaluation-queue
  // command (see MaximaEvaluator::TriggerEvaluation()), and
  // EvaluationQueue::RemoveFirst() advances the queue by exactly one cell for
  // every main prompt it sees, with no way to tell a config-command prompt
  // from a real one. A plain "$"-terminated top-level statement here - even
  // a single block(...)$ combining all the field assignments - makes Maxima
  // answer with its own extra prompt, and that prompt silently consumes one
  // more (real, still unsent) queued cell, desyncing the queue from what was
  // actually sent - confirmed live by tcpdump on the
  // automatic_test_files/lisp_mode.wxm hang. So the statement is instead
  // read and evaluated from Lisp via mread/meval inside a :lisp-quiet form,
  // exactly like every other m_configCommands entry: :lisp-quiet forms are
  // answered inline, with no separate prompt of their own. The whole
  // statement text is run through LispStringExpression() (each
  // individual value was already escaped once, for the Maxima string literal
  // it sits in) since it is itself now the content of a Lisp string literal.
  wxString wxdirsStatement =
    wxS("block(defstruct(wxdirs(userconfdir, datadir, helpdir, "
        "localedir, maximalocation)), wxdirs: new(wxdirs)");
  wxdirsStatement += wxString::Format(wxS(", wxdirs@userconfdir: %s"),
                                      wxm::MaximaStringLiteral(Dirstructure::Get()->UserConfDir()));
  wxdirsStatement += wxString::Format(wxS(", wxdirs@datadir: %s"),
                                      wxm::MaximaStringLiteral(Dirstructure::Get()->DataDir()));
  wxdirsStatement += wxString::Format(wxS(", wxdirs@helpdir: %s"),
                                      wxm::MaximaStringLiteral(Dirstructure::Get()->HelpDir()));
  wxdirsStatement += wxString::Format(wxS(", wxdirs@localedir: %s"),
                                      wxm::MaximaStringLiteral(Dirstructure::Get()->LocaleDir()));
  wxdirsStatement += wxString::Format(wxS(", wxdirs@maximalocation: %s"),
                                      wxm::MaximaStringLiteral(Dirstructure::Get()->MaximaDefaultLocation()));
  wxdirsStatement += wxS(")$");
  m_session->m_configCommands += wxString::Format(
    wxS(":lisp-quiet (with-input-from-string (wxst %s) ")
    wxS("(meval (caddr (mread wxst 0))))\n"),
    wxm::LispStringExpression(wxdirsStatement));

  m_session->m_configCommands += wxString::Format(wxS(":lisp-quiet (setq $wxplot_size '((mlist simp) %i %i))\n"),
                                       GetConfiguration().DefaultPlotWidth(),
                                       GetConfiguration().DefaultPlotHeight());

  if (GetWorksheet() && (GetWorksheet()->GetCurrentFile() != wxEmptyString)) {
    SetCWD(GetWorksheet()->GetCurrentFile());
  }
  CallAfter([this]{if(m_symbolsSidebar != nullptr) m_symbolsSidebar->UpdateUserSymbols();});
}

void wxMaxima::InitSession() {
  WorksheetSession &session = Session();
  session.CreateHelpers(*this, &GetConfiguration());
  session.m_processManager->GnuplotCommandName(wxS("gnuplot"));
  session.m_CWD.Clear();
  session.m_lastPrompt.Clear();

  // The timers have no owner, so each sends its wxEVT_TIMER to itself: no
  // timer ids that would have to be unique in this window, which holds a
  // session per tab. Each handler works on its own session, whether that
  // tab is in front or not (GH #2883).
  // The handler asks the session for its window each time, as the session
  // can move to another window (a tab dragged out).
  auto onTimer = [&session](void (wxMaxima::*handler)()) {
    return [&session, handler](wxTimerEvent &) {
      auto *frame = dynamic_cast<wxMaxima *>(session.Window().AsWindow());
      if (!frame)
        return;
      SessionScope scope(*frame, session);
      (frame->*handler)();
    };
  };
  if (Worksheet *worksheet = session.GetWorksheet())
    worksheet->KeyboardInactiveTimer().Bind(wxEVT_TIMER, onTimer(&wxMaxima::OnAutoSaveTimer));
  session.m_maximaStdoutPollTimer.Bind(wxEVT_TIMER, onTimer(&wxMaxima::OnMaximaStdoutPoll));
  session.m_maximaConnectWatchdogTimer.Bind(wxEVT_TIMER, onTimer(&wxMaxima::OnMaximaConnectWatchdog));
  session.m_autoSaveTimer.Bind(wxEVT_TIMER, onTimer(&wxMaxima::OnAutoSaveTimer));

  // The session's server socket and processes report to the session's own
  // event handler (WorksheetSession::Events()), not to this window.
  AttachSession(session);

  if (Worksheet *worksheet = session.GetWorksheet()) {
    // View > Page view stays on for new windows once it has been switched on.
    bool pageView = false;
    wxConfig::Get()->Read(wxS("pageView"), &pageView);
    worksheet->SetPageView(pageView);
  }
}

void wxMaxima::AttachSession(WorksheetSession &session) {
  if (session.m_ipc)
    session.m_ipc->SetWindow(this);
  if (Worksheet *worksheet = session.GetWorksheet()) {
    worksheet->GetAutocomplete().Bind(NEW_DEMO_FILES_EVENT, &wxMaxima::OnNewDemoFiles, this);
#if wxUSE_DRAG_AND_DROP
    worksheet->SetDropTarget(new MyDropTarget(this));
#endif
  }
}

void wxMaxima::UnbindSession(WorksheetSession &session) {
  if (Worksheet *worksheet = session.GetWorksheet()) {
    worksheet->GetAutocomplete().Unbind(NEW_DEMO_FILES_EVENT, &wxMaxima::OnNewDemoFiles, this);
#if wxUSE_DRAG_AND_DROP
    worksheet->SetDropTarget(nullptr);
#endif
  }
}

wxMaxima::wxMaxima(wxWindow *parent, int id,
                   const wxString &title, const wxString &filename,
                   const wxString &initialWorksheetContents,
                   const wxPoint pos, const wxSize size,
                   bool startMaxima)
  : wxMaximaFrame(parent, id, title, pos, size,
                  wxDEFAULT_FRAME_STYLE),
    m_menuCommands(*this),
    m_fileIO(*this) {
  // Before anything else: from here on everything may use them.
  InitSession();
#if wxUSE_ON_FATAL_EXCEPTION && wxUSE_CRASHREPORT
  wxHandleFatalExceptions();
  wxLogMessage(_("Will try to generate a stack backtrace, if the program ever crashes"));
#endif




  wxString lang;
  if (wxGetEnv("LANG", &lang))
    wxLogMessage("LANG=%s", lang);
  // Suppress window updates until this window has fully been created.
  // Not redrawing the window whilst constructing it hopefully speeds up
  // everything.
  //  wxWindowUpdateLocker noUpdates(this);

  wxConfigBase *config = wxConfig::Get();
  // If maxima fails to come up directly on startup of wxMaxima there is no need
  // to retry.

  config->Read(wxS("lastPath"), &m_lastPath);
  UpdateRecentDocuments();
  bool logwindow_shown;
  // Read the last state (shown/not shown) of the log window from the configuration. If it was hidden before, hide it, else show it.
  // This is for issue #2033.
  if (config->Read(wxS("LogWindow"), &logwindow_shown)) {
    MyApp::ShowLogWindow(logwindow_shown);
  }

  m_oldFindString.Clear();
  m_findData.LoadFromConfig();
  // Window size/position persistence is handled by wxPersistenceManager
  // (RegisterAndRestore in the constructor); the old EVT_SIZE/EVT_MOVE/
  // EVT_MAXIMIZE handlers only wrote "MainWindowPos/*" config keys nothing
  // ever read - on every resize/move event.

  if(m_wizard)
    {
      m_wizard->GetOKButton()->Bind(wxEVT_BUTTON, &wxMaxima::OnWizardOK, this);
      m_wizard->GetAbortButton()->Bind(wxEVT_BUTTON, &wxMaxima::OnWizardAbort, this);
      m_wizard->GetInsertButton()->Bind(wxEVT_BUTTON, &wxMaxima::OnWizardInsert, this);
      m_wizard->Bind(wxEVT_BUTTON, &wxMaxima::OnWizardHelpButton, this);
    }
#ifdef wxHAS_POWER_EVENTS
  Bind(wxEVT_POWER_SUSPENDED, &wxMaxima::OnPowerEvent, this);
#endif
  Bind(wxEVT_SYS_COLOUR_CHANGED, &wxMaxima::OnSysColourChanged, this);


  StatusMaximaBusy(StatusBar::MaximaStatus::disconnected);

  // Lets the MCP server's evaluation_status/read_variables/watch_variable
  // tools tell "Maxima isn't running at all" apart from "genuinely idle" --
  // see McpTools::SetConnectionCheck()'s own comment for why McpTools can't
  // answer this on its own (the connection, m_client, lives in the session,
  // not on Worksheet/Variablespane, which are all McpTools/McpServer ever hold).
  // Safe to wire up now even though m_client is still null at this point in
  // the constructor: the lambda captures `this` and reads m_client fresh on
  // every call, not at bind time -- it will report whatever m_client
  // actually is whenever an MCP request later asks.
  if (m_mcpServer)
    m_mcpServer->SetConnectionCheck(
      [this] { return FrontSession().m_client && FrontSession().m_client->IsConnected(); });

  m_statusBar->GetNetworkStatusElement()->Bind(wxEVT_LEFT_DCLICK, &wxMaxima::NetworkDClick, this);
  m_statusBar->GetMaximaStatusElement()->Bind(wxEVT_LEFT_DCLICK, &wxMaxima::MaximaDClick, this);

  m_statusBar->GetStatusTextElement()->Bind(wxEVT_LEFT_DCLICK, &wxMaxima::StatusMsgDClick, this);

#ifdef WXM_USE_AI_TOOLS
  if (m_statusBar->GetAiStatusElement()) {
    m_statusBar->GetAiStatusElement()->Bind(wxEVT_LEFT_UP, &wxMaxima::AiStatusClick, this);
    m_statusBar->GetAiStatusElement()->Bind(wxEVT_LEFT_DCLICK, &wxMaxima::AiStatusDClick, this);
    m_statusBar->GetAiStatusElement()->Bind(wxEVT_RIGHT_UP, &wxMaxima::AiStatusRightClick, this);
  }
#endif

  m_session->m_fileToOpen = filename;
  if (!initialWorksheetContents.IsEmpty()) {
    //  Convert the comment block to an array of lines
    // Blank lines count: they separate the paragraphs of a text cell.
    wxStringTokenizer tokenizer(initialWorksheetContents, "\n", wxTOKEN_RET_EMPTY);
    std::vector<wxString> lines;
    while (tokenizer.HasMoreTokens())
      lines.push_back(tokenizer.GetNextToken());
    if(GetWorksheet())
      {
        GetWorksheet()->InsertGroupCells(Format::TreeFromWXM(lines, &GetConfiguration()));
        GetWorksheet()->SetSaved(true);
      }
  }

  wxm::startup::Mark(wxS("wxMaxima's own window set up"));
  // Without a Maxima of its own yet if the window is to open several files
  // (GH #2883): then only the last one's starts right away.
  m_session->m_startMaximaOnFirstEvaluation = !startMaxima;
  if (!m_session->m_processManager->StartMaxima())
    StatusText(_("Starting Maxima process failed"));
  wxm::startup::Mark(wxS("Maxima process started"));

  // Asked only once the event loop runs: by then main.cpp has told us
  // whether this is a --batch run.
  CallAfter([this] {FocusWorksheet();});

  Bind(wxEVT_SCROLL_CHANGED, &wxMaxima::SliderEvent, this);
  Bind(wxEVT_MENU, &MaximaCommandMenus::FileMenu, &m_menuCommands, wxID_CLOSE);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_check_updates);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_copy_image);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_copy_animation);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_copy_svg);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_export_output_svg);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_export_output_png);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_copy_emf);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_copy_rtf);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_copy_html);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::popid_insert_text);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::popid_insert_title);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::popid_insert_section);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::popid_insert_subsection);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::popid_insert_subsubsection);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::popid_insert_heading5);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::popid_insert_heading6);
  // The Ctrl+Shift+Esc and Ctrl+Shift+1...6 shortcuts (wxMaximaFrame's
  // accelerator table) that convert the current cell to another type.
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_convert_to_code);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_convert_to_comment);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_convert_to_title);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_convert_to_section);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_convert_to_subsection);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_convert_to_subsubsection);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_convert_to_heading5);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_convert_to_heading6);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::popid_popup_gnuplot);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_show_cellbrackets);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_print_cellbrackets);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::popid_delete);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_simplify);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_expand);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_factor);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::enable_unicodePane);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_plot2d);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_plot3d);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_integrate);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_float);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_copy_matlab);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_copy_fricas);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_copy_csv);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_copy_tex);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_copy_typst);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_copy_text);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_image);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_image_viewer);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_animation_save);
  Bind(wxEVT_MENU, &MaximaCommandMenus::FileMenu, &m_menuCommands, EventIDs::popid_animation_start);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::CalculusMenu, &m_menuCommands, EventIDs::button_integrate);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::CalculusMenu, &m_menuCommands, EventIDs::button_sum);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::button_expand);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::button_factor);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::CalculusMenu, &m_menuCommands, EventIDs::button_taylor);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::CalculusMenu, &m_menuCommands, EventIDs::button_limit);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::button_ratsimp);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::button_trigexpand);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::button_trigreduce);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::button_trigsimp);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::button_subst);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::PlotMenu, &m_menuCommands, EventIDs::button_plot2);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::PlotMenu, &m_menuCommands, EventIDs::button_plot3);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MatrixMenu, &m_menuCommands, EventIDs::menu_csv2mat);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MatrixMenu, &m_menuCommands, EventIDs::menu_mat2csv);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MatrixMenu, &m_menuCommands, EventIDs::menu_matrix_loadLapack);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MatrixMenu, &m_menuCommands, EventIDs::menu_matrix_zheev);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::button_rectform);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::button_trigrat);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_polarform);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, ToolBar::menu_restart_id);
  Bind(wxEVT_MENU, &MaximaCommandMenus::FileMenu, &m_menuCommands, wxID_EXIT);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, wxID_ABOUT);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_license);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_changelog);
  Bind(wxEVT_MENU, &MaximaCommandMenus::FileMenu, &m_menuCommands, wxID_SAVE);
  Bind(wxEVT_MENU, &MaximaCommandMenus::FileMenu, &m_menuCommands, wxID_SAVEAS);
  Bind(wxEVT_MENU, &MaximaCommandMenus::FileMenu, &m_menuCommands, EventIDs::menu_load_id);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_functions);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_variables);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_arrays);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_macros);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_labels);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_myoptions);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_rules);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_aliases);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_structs);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_dependencies);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_gradefs);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_let_rule_packages);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, wxID_PREFERENCES);
  Bind(wxEVT_MENU, &MaximaCommandMenus::FileMenu, &m_menuCommands, EventIDs::menu_sconsole_id);
  Bind(wxEVT_MENU, &MaximaCommandMenus::FileMenu, &m_menuCommands, EventIDs::menu_export_html);
  Bind(TOC_UPDATE_NEEDED_EVENT, &wxMaxima::OnUpdateTOCEvent, this);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, wxID_HELP);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_help_demo_for_command);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_help_maxima_homepage);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_help_tutorials);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_goto_url);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_bug_report);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_troubleshooting);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_anonymize);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_build_info);
#ifdef __WXMSW__
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_register_wxmx_difftool);
#endif
  // Interrupt and Evaluate act on the worksheet the user is looking at.
  // They look the session up when the command arrives instead of being
  // bound to one session's helper, so that they follow once a window can
  // hold several worksheets (GH #2883).
  Bind(wxEVT_MENU, &wxMaxima::OnInterruptCurrentSession, this, EventIDs::menu_interrupt_id);
  Bind(wxEVT_MENU, &MaximaCommandMenus::FileMenu, &m_menuCommands, wxID_OPEN);
  // A new worksheet opens in a tab of this window (GH #2883).
  // A new tab, or with tabs switched off a new window: MyApp::OnFileMenu()
  // gets the event then, as it did before wxMaxima had tabs.
  Bind(wxEVT_MENU, [this](wxCommandEvent &event) {
    if (GetConfiguration().TabbedWorksheets())
      NewTab();
    else
      event.Skip();
  }, wxID_NEW);
  Bind(wxEVT_MENU, &MaximaCommandMenus::FileMenu, &m_menuCommands, EventIDs::menu_batch_id);
  Bind(wxEVT_MENU, &MaximaCommandMenus::FileMenu, &m_menuCommands, EventIDs::menu_compare_files);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_ratsimp);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_expand);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_scsimp);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_xthru);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_factor);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_horner);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_collapse);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_optimize);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_scanmapfactor);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_gfactor);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_trigsimp);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_trigexpand);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_trigreduce);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_rectform);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_demoivre);
  Bind(wxEVT_MENU, &MaximaCommandMenus::NumericalMenu, &m_menuCommands, EventIDs::menu_num_out);
  Bind(wxEVT_MENU, &MaximaCommandMenus::NumericalMenu, &m_menuCommands, EventIDs::menu_stringdisp);
  Bind(wxEVT_MENU, &MaximaCommandMenus::NumericalMenu, &m_menuCommands, EventIDs::menu_num_domain);
  Bind(wxEVT_MENU, &MaximaCommandMenus::NumericalMenu, &m_menuCommands, EventIDs::menu_to_float);
  Bind(wxEVT_MENU, &MaximaCommandMenus::NumericalMenu, &m_menuCommands, EventIDs::menu_rat);
  Bind(wxEVT_MENU, &MaximaCommandMenus::NumericalMenu, &m_menuCommands, EventIDs::menu_rationalize);
  Bind(wxEVT_MENU, &MaximaCommandMenus::NumericalMenu, &m_menuCommands, EventIDs::menu_guess_exact_value);
  Bind(wxEVT_MENU, &MaximaCommandMenus::NumericalMenu, &m_menuCommands, EventIDs::menu_to_bfloat);
  Bind(wxEVT_MENU, &MaximaCommandMenus::NumericalMenu, &m_menuCommands, EventIDs::menu_to_numer);
  Bind(wxEVT_MENU, &MaximaCommandMenus::NumericalMenu, &m_menuCommands, EventIDs::popid_special_constant_percent);
  Bind(wxEVT_MENU, &MaximaCommandMenus::NumericalMenu, &m_menuCommands, EventIDs::popid_changeasterisk);
  Bind(wxEVT_MENU, &MaximaCommandMenus::NumericalMenu, &m_menuCommands, EventIDs::popid_hideasterisk);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_exponentialize);
  Bind(wxEVT_MENU, &MaximaCommandMenus::NumericalMenu, &m_menuCommands, EventIDs::menu_engineeringFormat);

  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_talg);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EquationsMenu, &m_menuCommands, EventIDs::menu_solve_num);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MatrixMenu, &m_menuCommands, EventIDs::menu_map_mat);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MatrixMenu, &m_menuCommands, EventIDs::menu_enter_mat);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EquationsMenu, &m_menuCommands, EventIDs::menu_solve_lin);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EquationsMenu, &m_menuCommands, EventIDs::menu_solve_algsys);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_clear_var);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_kill);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_clear_fun);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_fun_def);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_gensym);
  // Every menu entry and sidebar button that opens a standard wizard: one
  // handler for all of them, and none can be forgotten.
  for (const auto &spec : wxm::WizardCatalog())
    for (const wxWindowID wizardId : spec.ids) {
      Bind(wxEVT_MENU, &MaximaCommandMenus::CatalogWizard, &m_menuCommands, wizardId);
      Bind(wxEVT_BUTTON, &MaximaCommandMenus::CatalogWizard, &m_menuCommands, wizardId);
    }
  Bind(wxEVT_MENU, &MaximaCommandMenus::CalculusMenu, &m_menuCommands, EventIDs::menu_continued_fraction);
  Bind(wxEVT_MENU, &MaximaCommandMenus::CalculusMenu, &m_menuCommands, EventIDs::menu_integrate);
  Bind(wxEVT_MENU, &MaximaCommandMenus::CalculusMenu, &m_menuCommands, EventIDs::menu_limit);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MatrixMenu, &m_menuCommands, EventIDs::menu_gen_mat);
  Bind(wxEVT_MENU, &MaximaCommandMenus::CalculusMenu, &m_menuCommands, EventIDs::menu_sum);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_maximahelp);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_wxmaximahelp);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_example);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_apropos);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_wxmaxima_uses_help_sidebar);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_wxmaxima_uses_help_browser);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_maxima_help_in_console);
  Bind(wxEVT_MENU, &MaximaCommandMenus::HelpMenu, &m_menuCommands, EventIDs::menu_show_tip);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_trigrat);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EquationsMenu, &m_menuCommands, EventIDs::menu_lhs);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EquationsMenu, &m_menuCommands, EventIDs::menu_rhs);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EquationsMenu, &m_menuCommands, EventIDs::menu_construct_fraction);
  Bind(wxEVT_MENU, &MaximaCommandMenus::CalculusMenu, &m_menuCommands, EventIDs::menu_sum);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_time);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_factsimp);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_factcomb);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_realpart);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_imagpart);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_opsubst);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_logcontract);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_logexpand);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_logexpand);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_logexpand_false);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_logexpand_true);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_logexpand_all);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_logexpand_super);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PlotMenu, &m_menuCommands, EventIDs::gp_plot2);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PlotMenu, &m_menuCommands, EventIDs::gp_plot3);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PlotMenu, &m_menuCommands, EventIDs::menu_animationautostart);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PlotMenu, &m_menuCommands, EventIDs::menu_animationframerate);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PlotMenu, &m_menuCommands, EventIDs::menu_scalablePlots);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PlotMenu, &m_menuCommands, EventIDs::menu_plot_format);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_soft_restart);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_kill_dependencies);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_kill_values);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_kill_functions);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_kill_arrays);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_kill_myoptions);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_kill_rules);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_kill_aliases);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_kill_structures);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_kill_labels);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_kill_gradefs);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_kill_props);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_kill_macros);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_kill_let_rule_packages);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_garbage_collect);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_room);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_jumptoerror);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_display);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_add_path);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_copy_uuid);
  Bind(wxEVT_MENU, &MaximaCommandMenus::FileMenu, &m_menuCommands, EventIDs::menu_jump_to_uuid);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, wxID_COPY);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_copy_text_from_worksheet);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_copy_tex_from_worksheet);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_copy_typst_from_worksheet);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_copy_matlab_from_worksheet);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_copy_fricas_from_worksheet);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::popid_copy_mathml);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, wxID_UNDO);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::EditMenu, &m_menuCommands, wxID_UNDO);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, wxID_REDO);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::EditMenu, &m_menuCommands, wxID_REDO);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_texform);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_grind);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_debugmode_lisp);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_debugmode_all);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_debugmode_off);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_for);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_while);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_block);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_block_noLocal);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_local);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_return);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_trace);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_lambda);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_quotequote);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_quote);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_quoteblock);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_def_fun);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_def_macro);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_def_variable);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_compile);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_paramType);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_structdef);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_structnew);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_structuse);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_saveLisp);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_loadLisp);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_maximatostring);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringtomaxima);

  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_setposition);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_getposition);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_flush_output);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_flength);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_close);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_opena);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_openr);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_openw);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_printf);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_readline);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_readchar);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_readbyte);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_writebyte);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_charp);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_alphacharp);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_alphanumericp);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_digitcharp);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_constituent);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_uppercasep);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_lowercasep);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_create_ascii);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_cequal);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_cequalignore);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_clessp);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_clesspignore);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_cgreaterp);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_cgreaterpignore);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_sequal);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_sequalignore);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_ascii);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_cint);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_unicode);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_unicode_to_utf8);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_utf8_to_unicode);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_charat);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_charlist);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_simplode);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_sinsert);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_eval_string);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_parse_string);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_scopy);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_sdowncase);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_slength);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_smake);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_smismatch);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_split);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_sposition);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_sremove);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_sremovefirst);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_tokens);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_ssearch);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_ssort);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_ssubstfirst);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_strim);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_striml);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_strimr);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_number_to_octets);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_octets_to_number);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_octets_to_string);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_stringproc_string_to_octets);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_sregex_load);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_sregex_regex_compile);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_sregex_regex_match_pos);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_sregex_regex_match);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_sregex_regex_split);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_sregex_subst_first);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_sregex_regex_subst);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_sregex_string_to_regex);

  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_opsyst_load);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_opsyst_chdir);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_opsyst_mkdir);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_opsyst_rmdir);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_opsyst_getcurrentdirectory);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_opsyst_copy_file);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_opsyst_rename_file);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_opsyst_delete_file);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_opsyst_getenv);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_opsyst_directory);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_opsyst_pathname_directory);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_opsyst_pathname_name);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_opsyst_pathname_type);

  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::gentran_load);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::gentran_lang_c);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::gentran_lang_fortran);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::gentran_lang_ratfor);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::gentran_to_stdout);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::gentran_to_file);

  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_to_fact);
  Bind(wxEVT_MENU, &MaximaCommandMenus::SimplifyMenu, &m_menuCommands, EventIDs::menu_to_gamma);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PrintMenu, &m_menuCommands, wxID_PRINT);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, wxID_ZOOM_IN);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, wxID_ZOOM_OUT);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_zoom_80);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, wxID_ZOOM_100);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_zoom_120);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_zoom_150);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_zoom_200);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_zoom_300);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::popid_labelwidth1, EventIDs::popid_labelwidth1 + LABELWIDTH_MAX - LABELWIDTH_MIN);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::popid_digits_all);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::popid_digits_all_linebreak);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::popid_digits_20);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::popid_digits_50);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::popid_digits_100);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::popid_labels_autogenerated);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::popid_inputlabels_hide);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::popid_labels_user);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::popid_labels_useronly);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::popid_labels_disable);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_math_as_1D_ASCII);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_math_as_2D_ASCII);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_math_as_2D_UNICODE);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_math_as_graphics);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::internalRepresentation);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::wxMathML);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_noAutosubscript);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_defaultAutosubscript);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_alwaysAutosubscript);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_declareAutosubscript);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_autosubscriptIndividual);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_noAutosubscriptIndividual);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_roundedMatrixParens);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_straightMatrixParens);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_angledMatrixParens);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_squareMatrixParens);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_noMatrixParens);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_fullscreen);
  // A tab's close button and a middle click on a tab close it the way
  // File > Close does: asking whether to save it, and ending its Maxima.
  wxm::RouteTabCloseRequests(*m_notebook, [this](wxWindow &page) {
    for (auto *session : Sessions())
      if (session->GetWorksheet() == &page) {
        CloseTab(*session);
        return;
      }
  });
  Bind(wxEVT_MENU, [this](wxCommandEvent &) {SelectNeighbourTab(1);},
       EventIDs::menu_next_tab);
  Bind(wxEVT_MENU, [this](wxCommandEvent &) {SelectNeighbourTab(-1);},
       EventIDs::menu_previous_tab);
  Bind(wxEVT_MENU, [this](wxCommandEvent &) {
    WorksheetSession *session = &FrontSession();
    // Not while the menu's own event is being handled: the new window
    // takes the focus, and the worksheet changes its parent.
    CallAfter([this, session] {
      for (auto *s : Sessions())
        if (s == session)
          MoveTabToNewWindow(*session);
    });
  }, EventIDs::menu_tab_to_window);
  // A tab dragged out of the window continues as a real drag and drop
  // (DragTabOut()): another window of this process takes it, and anywhere
  // else it gets a window of its own. wxAuiNotebook without
  // wxAUI_NB_TAB_EXTERNAL_MOVE can't move a tab out of its window itself.
  // The mouse is compared in this window's own coordinates, which also
  // works on Wayland, where a window doesn't know where on screen it is.
  m_notebook->Bind(wxEVT_AUINOTEBOOK_DRAG_MOTION, [this](wxAuiNotebookEvent &event) {
    event.Skip();
    if (GetClientRect().Contains(ScreenToClient(wxGetMousePosition())))
      return;
    WorksheetSession *session = SessionOnPage(m_notebook->GetSelection());
    if (!session)
      return;
    event.Skip(false);
    DragTabOut(*session, dynamic_cast<wxWindow *>(event.GetEventObject()));
  });
#if wxUSE_DRAG_AND_DROP
  m_notebook->SetDropTarget(new MyDropTarget(this));
#endif
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_page_view);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_page_settings);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_show_logwindow);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, ToolBar::tb_hideCode);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_copy_as_bitmap);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_copy_as_svg);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_copy_as_emf);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_copy_as_rtf);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_copy_to_file);
  Bind(wxEVT_TOOL, &wxMaxima::OnInterruptCurrentSession, this, ToolBar::tb_interrupt);
  Bind(wxEVT_TOOL, &wxMaxima::OnTextFormat, this, ToolBar::tb_bold, ToolBar::tb_textcolor);
  Bind(wxEVT_TOOL, &MaximaCommandMenus::FileMenu, &m_menuCommands, ToolBar::tb_animation_startStop);
  Bind(wxEVT_TOOL, &MaximaCommandMenus::FileMenu, &m_menuCommands, ToolBar::tb_animation_start);
  Bind(wxEVT_TOOL, &MaximaCommandMenus::FileMenu, &m_menuCommands, ToolBar::tb_animation_stop);
  Bind(wxEVT_TOOL, &wxMaxima::OnFollow, this, ToolBar::tb_follow);
  Bind(wxEVT_CLOSE_WINDOW, &wxMaxima::OnClose, this);
  Bind(wxEVT_QUERY_END_SESSION, &wxMaxima::OnClose, this);
  Bind(wxEVT_END_SESSION, &wxMaxima::OnClose, this);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditInputMenu, &m_menuCommands, EventIDs::popid_edit);
  Bind(wxEVT_MENU, &wxMaxima::OnEvaluateCurrentSession, this, EventIDs::menu_evaluate);
  Bind(wxEVT_MENU, &wxMaxima::VarReadEvent, this, EventIDs::popid_var_newVar);
  Bind(wxEVT_MENU, &wxMaxima::VarAddAllEvent, this, EventIDs::popid_var_addAll);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_add_comment);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_add_section);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_add_subsection);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_add_subsubsection);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_add_heading5);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_add_heading6);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_add_title);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_add_pagebreak);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_fold_all_cells);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_unfold_all_cells);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::popid_add_comment);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::popid_add_watch);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::popid_add_watch_label);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_insert_previous_input);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_insert_previous_output);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_autocomplete);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_autocomplete_templates);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_insert_input);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::popid_insert_input);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_history_previous);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_history_next);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, wxID_PASTE);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands,
       EventIDs::menu_paste_math_as_maxima);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_paste_input);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, wxID_CUT);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, wxID_SELECTALL);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_comment_selection);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_divide_cell);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_open_link);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_copy_link);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_evaluate);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_evaluate_section);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, ToolBar::tb_eval);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, ToolBar::tb_eval_all);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, ToolBar::tb_evaluate_rest);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, ToolBar::tb_evaltillhere);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_merge_cells);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_maxsizechooser);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_resolutionchooser);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_reloadimage);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_attachment_open);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_attachment_save);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_change_image);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_Fold);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_Unfold);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_SelectTocChapter);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_EvalTocChapter);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_evaluate_section);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_ToggleTOCshowsSectionNumbers);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_TOCindentation);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_tocLevel1, EventIDs::popid_tocLevel1 + EventIDs::NumberOfTocLevels);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_tocMoveIn);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_tocMoveOut);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_tocdnd);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_fold);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PopupMenu, &m_menuCommands, EventIDs::popid_unfold);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_evaluate_all_visible);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, EventIDs::menu_evaluate_all);
  Bind(wxEVT_MENU, &MaximaCommandMenus::MaximaMenu, &m_menuCommands, ToolBar::tb_evaltillhere);
  Bind(wxEVT_MENU, &MaximaCommandMenus::ListMenu, &m_menuCommands, EventIDs::menu_list_actual_values_storage);
  Bind(wxEVT_MENU, &MaximaCommandMenus::ListMenu, &m_menuCommands, EventIDs::menu_list_sort);
  Bind(wxEVT_MENU, &MaximaCommandMenus::ListMenu, &m_menuCommands, EventIDs::menu_csv2list);
  Bind(wxEVT_MENU, &MaximaCommandMenus::ListMenu, &m_menuCommands, EventIDs::menu_list2csv);
  Bind(wxEVT_MENU, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_2d);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_2d);
  Bind(wxEVT_MENU, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_3d);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_3d);
  Bind(wxEVT_MENU, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_fgcolor);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_fgcolor);
  Bind(wxEVT_MENU, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_fillcolor);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_fillcolor);
  Bind(wxEVT_MENU, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_title);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_title);
  Bind(wxEVT_MENU, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_key);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_key);
  Bind(wxEVT_MENU, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_explicit);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_explicit);
  Bind(wxEVT_MENU, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_implicit);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_implicit);
  Bind(wxEVT_MENU, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_parametric);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_parametric);
  Bind(wxEVT_MENU, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_points);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_points);
  Bind(wxEVT_MENU, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_axis);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_axis);
  Bind(wxEVT_MENU, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_contour);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_contour);
  Bind(wxEVT_MENU, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_accuracy);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_accuracy);
  Bind(wxEVT_MENU, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_grid);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::DrawMenu, &m_menuCommands, EventIDs::menu_draw_grid);
  Bind(wxEVT_IDLE, &wxMaxima::OnIdle, this);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_remove_output);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::popid_hide_tooltipMarker);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::popid_hide_tooltipMarkerForThisMessage);
  Bind(wxEVT_MENU, &wxMaxima::OnRecentDocument, this, EventIDs::menu_recent_document_0, EventIDs::menu_recent_document_0 + EventIDs::NumberOfRecentFiles - 1);
  Bind(wxEVT_MENU, &wxMaxima::OnRecentPackage, this, EventIDs::menu_recent_package_0, EventIDs::menu_recent_package_0 + EventIDs::NumberOfRecentFiles - 1);
  Bind(wxEVT_MENU, &wxMaxima::OnUnsavedDocument, this, EventIDs::menu_unsaved_document_0, EventIDs::menu_unsaved_document_0 + EventIDs::NumberOfRecentFiles - 1);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_insert_image);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_insert_attachment);
  for(const auto &[paneId, name]: GetSidebarNames())
    Bind(wxEVT_MENU, &wxMaxima::ShowPane, this, paneId);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, EventIDs::menu_pane_toolbar);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::popid_auto_answer);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::popid_never_autoanswer);
  Bind(wxEVT_MENU, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::popid_forget_answers);
  Bind(wxEVT_LISTBOX_DCLICK, &wxMaxima::HistoryDClick, this, history_ctrl_id);
  Bind(wxEVT_LIST_ITEM_ACTIVATED, &wxMaxima::TableOfContentsSelection, this, structure_ctrl_id);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::StatsMenu, &m_menuCommands, EventIDs::menu_stats_readm);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::MatrixMenu, &m_menuCommands, EventIDs::menu_stats_enterm);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::StatsMenu, &m_menuCommands, EventIDs::menu_stats_subsample);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_format_title);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_format_text);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_format_heading6);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_format_heading5);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_format_subsubsection);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_format_subsection);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_format_section);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_format_pagebreak);
  Bind(wxEVT_BUTTON, &MaximaCommandMenus::OnInsertMenu, &m_menuCommands, EventIDs::menu_format_image);
  Bind(wxEVT_CHAR, &wxMaxima::OnChar, this);
  Bind(wxEVT_KEY_DOWN, &wxMaxima::OnKeyDown, this);
  Bind(wxEVT_CHOICE, &wxMaxima::ChangeCellStyle, this, ToolBar::tb_changeStyle);
  Bind(wxEVT_MENU, &MaximaCommandMenus::EditMenu, &m_menuCommands, wxID_FIND);
  Bind(wxEVT_FIND, &wxMaxima::OnFind, this);
  Bind(wxEVT_FIND_NEXT, &wxMaxima::OnFind, this);
  Bind(wxEVT_FIND_REPLACE, &wxMaxima::OnReplace, this);
  Bind(wxEVT_FIND_REPLACE_ALL, &wxMaxima::OnReplaceAll, this);
  Bind(wxEVT_SET_FOCUS, &wxMaxima::OnFocus, this);
  Bind(wxEVT_ICONIZE, &wxMaxima::OnMinimize, this);
  Bind(wxEVT_ACTIVATE, &wxMaxima::OnActivate, this);
  Bind(SYMBOLADDEVENT, &wxMaxima::OnSymbolAdd, this);
  Bind(wxEVT_MENU, &wxMaxima::ReplaceSuggestion, this, EventIDs::popid_suggestion1, EventIDs::popid_suggestion1 + EventIDs::NumberOfSuggestions - 1);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_real);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_imaginary);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_complex);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_additive);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_alphabetic);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_bindtest);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_antisymmetric);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_commutative);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_symmetric);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_constant);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_even);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_odd);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_evenfun);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_oddfun);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_increasing);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_decreasing);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_integer);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_noninteger);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_integervalued);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_lassociative);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_rassociative);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_linear);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_mainvar);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_multiplicative);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_nary);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_nonarray);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_nonscalar);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_scalar);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_noun);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_outative);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_posfun);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_rational);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_irrational);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_greaterThan);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_evfun);
  Bind(wxEVT_MENU, &MaximaCommandMenus::PropertiesMenu, &m_menuCommands, EventIDs::popid_property_evflag);
  // Make wxWidgets remember the size and position of the wxMaxima window
  SetName(wxS("wxMaxima"));
  if (!wxm::RegisterAndRestore(this)) {
    // We don't remember the window size from a previous wxMaxima run
    // => Make sure the window is at least half-way big enough to make sense.
    wxSize winSize = wxSize(wxSystemSettings::GetMetric(wxSYS_SCREEN_X) * .75,
                            wxSystemSettings::GetMetric(wxSYS_SCREEN_Y) * .75);
    if (winSize.x < 800)
      winSize.x = 800;
    if (winSize.y < 600)
      winSize.y = 600;
    SetSize(winSize);
  }

  CallAfter([this]{FocusWorksheet();});
  StartAutoSaveTimer();
  AuiManagerUpdate();
}

void wxMaxima::OnSysColourChanged(wxSysColourChangedEvent &event) {
  // wxWidgets re-themes the native controls itself.
  event.Skip();
  // The worksheet is ours to redraw: it uses the colours of wxMaxima's own
  // light or dark style set, which was chosen when the configuration was
  // read. On MSW the OS's light/dark switch arrives here (wxWidgets turns
  // WM_SETTINGCHANGE "ImmersiveColorSet" into this event), and so does the
  // WM_SYSCOLORCHANGE ApplyAppearanceToApp() sends; that one changes nothing
  // here, as the configuration dialog has already chosen the style set.
  if (!GetConfiguration().FollowSystemAppearance(Configuration::SystemIsDark()))
    return;
  wxLogMessage(wxS("The system's appearance changed: using the %s style set."),
               GetConfiguration().UseDarkMode() ? wxS("dark") : wxS("light"));
  if (GetWorksheet()) {
    if (GetWorksheet()->GetTree())
      GetWorksheet()->GetTree()->FontsChangedList();
    GetWorksheet()->RequestRecalculation();
    GetWorksheet()->RequestRedraw();
  }
}

#ifdef wxHAS_POWER_EVENTS
void wxMaxima::OnPowerEvent(wxPowerEvent &event) {
  m_fileIO.AutoSave();
  event.Skip();
}
#endif

void wxMaxima::OnNewDemoFiles(wxCommandEvent &WXUNUSED(event))
{
  if(!GetWorksheet())
    return;

  while(m_demo_sub->GetMenuItemCount() > 0)
      m_demo_sub->Delete(m_demo_sub->FindItemByPosition(0));
  m_demoFilesIDs.clear();

  std::vector<wxString> subMenuContents;
  const auto addSubMenu = [&]() {
    if(subMenuContents.empty())
      return;
    wxMenu *subMenu = new wxMenu();
    for(const auto &demoFile : subMenuContents)
      {
        const wxWindowID id = wxWindow::NewControlId();
        m_demoFilesIDs[id] = demoFile;
        subMenu->Append(id, demoFile);
      }
    m_demo_sub->Append(wxWindow::NewControlId(),
                       subMenuContents.front() + wxS(" - ") + subMenuContents.back(),
                       subMenu);
    subMenu->Bind(wxEVT_MENU, &MaximaCommandMenus::OnDemoFileMenu, &m_menuCommands);
    subMenuContents.clear();
  };

  for(const auto &i : GetWorksheet()->GetAutocomplete().GetDemoFilesList())
    {
      wxString name = i.SubString(1,i.Length() - 2);
      if(name.IsEmpty())
        continue;
      subMenuContents.push_back(std::move(name));
      if(subMenuContents.size() > 11)
        addSubMenu();
    }
  // What didn't fill a whole submenu
  addSubMenu();
}


void wxMaxima::StartAutoSaveTimer() {
  m_session->m_autoSaveTimer.StartOnce(60000 * GetConfiguration().AutosaveMinutes());
}

// Kill a child process wxMaxima launched (a gnuplot process) if it is still
// running, then sever the wxProcess<->wxMaxima bond so a late termination event
// is not delivered to the destroyed wxMaxima.
//
// Plain Detach() (what this used to do) leaves the OS process running. That is a
// leak in its own right, and it bites hard in --batch/--pipe runs: the gnuplot
// terminal-capability query is launched asynchronously at startup, so on a fast
// batch shutdown it is often still alive - and, having inherited wxMaxima's
// stdout/stderr, a surviving gnuplot keeps that pipe open, so the parent reading
// it (e.g. the CI's ctest) never sees EOF and hangs until its timeout. So kill
// it first, the same way KillMaxima kills Maxima.
static void KillAndDetachProcess(wxProcess *&process) {
  if (!process)
    return;
  long pid = process->GetPid();
  // Detach FIRST, then kill by pid. Detach() severs the wxProcess<->wxMaxima
  // bond and hands the wxProcess its own lifetime (it self-deletes when the OS
  // process ends). Killing first and detaching afterwards races that
  // termination handling: the wxProcess may already have self-destructed by the
  // time we call Detach() on it -> use-after-free (this crashed batch/multiwindow
  // teardown). After Detach() we must not touch `process` again, so drop our
  // reference before issuing the kill.
  process->Detach();
  process = nullptr;
  if ((pid > 0) && wxProcess::Exists(pid)) {
#ifdef __WINDOWS__
    // As in KillMaxima: taskkill /T for the whole tree, and wxEXEC_NOEVENTS so
    // the synchronous wait does not re-enter the event loop during teardown.
    wxArrayString out, err;
    wxExecute(wxString::Format("taskkill /PID %ld /F /T", pid), out, err,
              wxEXEC_SYNC | wxEXEC_NOEVENTS);
#else
    wxProcess::Kill(pid, wxSIGTERM, wxKILL_CHILDREN);
    if (wxProcess::Exists(pid))
      wxProcess::Kill(pid, wxSIGKILL, wxKILL_CHILDREN);
#endif
  }
}

void wxMaxima::StopSessionProcesses() {
  // The gnuplot processes wxMaxima started must not outlive it: kill any that
  // are still running (and sever the bond so a late event is not delivered to
  // the destroyed wxMaxima). See KillAndDetachProcess above.
  KillAndDetachProcess(m_session->m_gnuplotTerminalQueryProcess);
  KillAndDetachProcess(m_session->m_gnuplotPopoutCheckProcess);
  KillAndDetachProcess(m_session->m_gnuplotProcess);

  // Kill maxima
  if (m_session->m_processManager)
    m_session->m_processManager->KillMaxima(false);
}

wxMaxima::~wxMaxima() {
  // Normally OnClose() has done this already, and has opened the next file's
  // window while this one still existed. A window deleted without being
  // closed only gives its slot back: opening windows from a destructor isn't
  // anything to rely on.
  EndBatchJob(false);
  for (auto *session : Sessions()) {
    SessionScope scope(*this, *session);
    StopSessionProcesses();
  }


  // In debug mode: Create a file describing what we know about maxima commands
  if(GetConfiguration().GetDebugmode() && (!Dirstructure::Get()->UserConfDir().IsEmpty()))
    {
      std::unordered_map<wxString, std::int_fast8_t, wxStringHash> knownWords;
      for(const auto &i : GetWorksheet()->GetAutocomplete().GetSymbolList())
          knownWords[i] |= 1;
      for(const auto &i : GetWorksheet()->m_maximaManual.GetHelpfileAnchors())
        knownWords[i.first] |= 2;

      wxString maxima_share_dir = GetConfiguration().MaximaShareDir();

      if (maxima_share_dir.length () > 0)
        {
          wxFileInputStream builtintxt(maxima_share_dir + "/builtins-list.txt");
          if(builtintxt.IsOk())
            {
              wxTextInputStream txt(builtintxt);
              // The IsOk() term ends the loop on a read ERROR, too: Eof()
              // only reports wxSTREAM_EOF, so on an error state the loop
              // would spin forever.
              while(builtintxt.IsOk() && !builtintxt.Eof())
                {
                  wxString line;
                  line = txt.ReadLine();
                  knownWords[line] |= 4;
                }
            }
        }

      std::vector<wxString> knownwords_sorted;
      for(const auto &i : knownWords)
        knownwords_sorted.push_back(i.first);
      std::ranges::sort(knownwords_sorted);

      wxString knownSymbolsFile =
        Dirstructure::Get()->UserConfDir() + "knownSymbols.txt";
      wxFile fil(knownSymbolsFile, wxFile::write);
      // The known-symbols list is only an autocomplete convenience. If the config
      // dir isn't writable (e.g. a custom MAXIMA_USERDIR that doesn't exist) just
      // skip caching it -- writing to an unopened file would assert.
      if (!fil.IsOpened())
        wxLogMessage(_("Cannot cache the list of known symbols to %s"),
                     knownSymbolsFile);
      else {
        wxFileOutputStream fstrm(fil);
        wxTextOutputStream txtstrm(fstrm);
        txtstrm.WriteString("Autodetection\tdescribe()\tbuiltins-list.txt\tsymbol\n");
        for(const auto &i : knownwords_sorted)
          {
            wxString line;
            std::int_fast8_t flags = knownWords[i];
            if(flags & 1)
              line = wxS("\u2717");
            line += wxS("\t");
            if(flags & 2)
              line += wxS("\u2717");
            line += wxS("\t");
            if(flags & 4)
              line += wxS("\u2717");
            line += wxS("\t");
            line += i + wxS("\n");
            txtstrm.WriteString(line);
          }
        fil.Close();
      }
    }

  // Allow the operating system to keep the clipboard's contents even after we
  // exit - if that option is supported by the OS.
  if (wxTheClipboard->Open()) {
    wxTheClipboard->Flush();
    wxTheClipboard->Close();
  }
  // The autosave copy of a saved document isn't needed any more; that of one
  // whose changes the user chose not to save stays, for File > Recover
  // unsaved. Every tab has its own.
  for (auto *session : Sessions()) {
    SessionScope scope(*this, *session);
    if (m_session->m_fileSaved)
      RemoveTempAutosavefile();
  }

  // If the floating Find and Replace dialog is still open, the pane in it uses
  // m_findData -- a member of this class, about to be destroyed along with the
  // rest of wxMaxima's members right after this destructor body finishes. Left
  // to the wxWindow base class, the dialog (a child window) wouldn't be
  // destroyed until far later, after m_findData is already gone (see
  // wxMaximaFrame::~wxMaximaFrame()'s identical reasoning for the dockable
  // find pane, GH #2249). Delete it here, while m_findData is still alive:
  // Destroy() would only schedule that, for a time when the worksheets are
  // gone, too. Its destructor clears m_findDialog.
  delete m_findDialog;

  // This window is still counted among the top-level windows while its close
  // event is being handled, so CountWindows() == 1 means it is the last
  // wxMaxima window.
  wxLogMessage("Window count (before closing the current window): %zu",
               wxMaximaFrame::CountWindows());
  if (wxMaximaFrame::CountWindows() == 1) {
    // Save the current state of the log window (shown/hidden) and, since the
    // last wxMaxima window is going away, dispose of the log window itself.
    wxConfig::Get()->Write("LogWindow", MyApp::m_logWindow->GetFrame()->IsShown());
    // With --logtostderr a wxLogChain is the active log target and forwards
    // every message to the log window as its "old" logger. Deleting the
    // window first would leave the chain holding a dangling pointer, so the
    // chain goes first: its destructor restores the log window as the active
    // target, and the window's destructor in turn restores whatever target
    // was active before it.
    MyApp::m_logChain.reset();
    wxDELETE(MyApp::m_logWindow);
    /* On the mac wxMaxima might still run if the last window has closed.
       This means we have no log window and therefore cannot log anything without
       creating pop-ups. */
    wxLog::EnableLogging(false);

    // wxWidgets ends the main loop only once every top-level window is gone,
    // hidden ones included -- and a hidden helper window can outlive this
    // one: on Windows that of a desktop notification, which stays until the
    // notification times out, which on an unattended machine is never. That
    // kept --batch runs alive after their work was done. If nothing the user
    // could still see is left, end the program here. Not where closing the
    // last window isn't meant to end it (macOS: GetExitOnFrameDelete() is
    // false there).
    if (wxTheApp && wxTheApp->GetExitOnFrameDelete() &&
        wxm::OnlyHiddenWindowsRemain(this))
      wxTheApp->ExitMainLoop();
  }

  // Last, as they went when they were wxMaxima's last members: they refer
  // to this window, so they must not outlive it.
  for (auto *session : Sessions()) {
    UnbindSession(*session);
    session->DestroyHelpers();
  }
}

#if wxUSE_DRAG_AND_DROP

MyDropTarget::MyDropTarget(wxMaxima *wxmax)
  : m_wxmax(wxmax), m_files(new wxFileDataObject),
    m_tab(new wxCustomDataObject(wxDataFormat(wxm::TabDragFormatName()))) {
  auto *data = new wxDataObjectComposite;
  data->Add(m_files, true);
  data->Add(m_tab);
  SetDataObject(data);
}

wxDragResult MyDropTarget::OnData(wxCoord x, wxCoord y, wxDragResult def) {
  if (!GetData())
    return wxDragNone;
  const auto *data = static_cast<wxDataObjectComposite *>(GetDataObject());
  if (data->GetReceivedFormat() == m_tab->GetFormat()) {
    const wxString payload =
      wxString::FromUTF8(static_cast<const char *>(m_tab->GetData()), m_tab->GetSize());
    return m_wxmax->TabDropped(payload) ? wxDragMove : wxDragNone;
  }
  return OnDropFiles(x, y, m_files->GetFilenames()) ? def : wxDragNone;
}

wxDragResult MyDropTarget::OnEnter(wxCoord x, wxCoord y, wxDragResult def) {
  m_rightButtonDrag = false;
  return wxDropTarget::OnEnter(x, y, def);
}

wxDragResult MyDropTarget::OnDragOver(wxCoord x, wxCoord y, wxDragResult def) {
  // Asked on every move: the drag may have entered the window before the
  // state of the buttons reached us. Where the system doesn't tell the
  // mouse's state during another program's drag (Wayland, for example)
  // this stays false, and the drop does what a left-button drop does.
  if (wxGetMouseState().RightIsDown())
    m_rightButtonDrag = true;
  return wxDropTarget::OnDragOver(x, y, def);
}

bool MyDropTarget::OnDropFiles(wxCoord x, wxCoord y,
                               const wxArrayString &files) {
  if(!m_wxmax->GetWorksheet())
    return false;

  if (m_rightButtonDrag) {
    m_rightButtonDrag = false;
    wxMaxima *wxmax = m_wxmax;
    m_wxmax->CallAfter([wxmax, files, x, y]() {
      AskWhatToDoWithDroppedFiles(wxmax, files, wxPoint(x, y));
    });
    return true;
  }

  // Read once: the user may let go of the key while a long list of files is
  // handled. WXK_CONTROL is the Cmd key on macOS.
  const bool insertName = wxGetKeyState(WXK_SHIFT);
  const bool attach = wxGetKeyState(WXK_CONTROL);
  return HandleDroppedFiles(m_wxmax, files, wxPoint(x, y),
                            [insertName, attach](const wxString &file) {
                              return wxm::ClassifyDroppedFile(file, insertName, attach);
                            });
}

void MyDropTarget::AskWhatToDoWithDroppedFiles(wxMaxima *wxmax,
                                               const wxArrayString &files,
                                               wxPoint point) {
  Worksheet *worksheet = wxmax->GetWorksheet();
  if (!worksheet)
    return;
  const std::vector<wxm::FileDropAction> actions = wxm::PossibleDropActions(files);
  // The ids are only needed while the menu is shown; each wxWindowIDRef
  // keeps its id reserved until then.
  std::vector<wxWindowIDRef> ids;
  wxMenu menu;
  for (const auto action : actions) {
    ids.emplace_back(wxWindow::NewControlId());
    wxString label;
    switch (action) {
    case wxm::FileDropAction::OpenWorksheet:
      label = _("Open");
      break;
    case wxm::FileDropAction::InsertImage:
      label = _("Insert as Image");
      break;
    case wxm::FileDropAction::Attach:
      label = _("Attach to the Worksheet");
      break;
    case wxm::FileDropAction::InsertFileName:
      label = _("Insert File Name");
      break;
    }
    menu.Append(ids.back(), label);
  }
  menu.AppendSeparator();
  menu.Append(wxID_CANCEL, _("Cancel"));

  const int chosen = worksheet->GetPopupMenuSelectionFromUser(menu, point);
  for (std::size_t i = 0; i < actions.size(); i++)
    if (ids[i].GetValue() == chosen) {
      const wxm::FileDropAction action = actions[i];
      HandleDroppedFiles(wxmax, files, point,
                         [action](const wxString &) { return action; });
      return;
    }
}

bool MyDropTarget::HandleDroppedFiles(
  wxMaxima *wxmax, const wxArrayString &files, wxPoint point,
  const std::function<wxm::FileDropAction(const wxString &)> &action) {
  Worksheet *worksheet = wxmax->GetWorksheet();
  if (!worksheet)
    return false;
  // Images and attachments go where they were dropped. Only the first file
  // moves the cursor: each insertion leaves it behind the new cell, so the
  // others follow in the order they were dropped in.
  bool cursorMoved = false;
  auto moveCursor = [&]() {
    if (!cursorMoved)
      worksheet->MoveHCaretToDropPoint(point);
    cursorMoved = true;
  };

  bool success = true;
  for(const auto &file:files)
    {
      switch (action(file)) {
      case wxm::FileDropAction::InsertFileName:
        worksheet->InsertText(file);
        break;
      case wxm::FileDropAction::OpenWorksheet:
        wxmax->OpenDocument(file);
        break;
      case wxm::FileDropAction::InsertImage:
        moveCursor();
        wxmax->LoadImage(file);
        break;
      case wxm::FileDropAction::Attach:
        moveCursor();
        if (!worksheet->InsertAttachment(file))
          success = false;
        break;
      }
    }
  return success;
}

#endif


// The console output appenders (ConsoleAppend / DoConsoleAppend /
// DoRawConsoleAppend) were moved into MaximaOutputAppender (m_outputAppender).

///--------------------------------------------------------------------------------
///  Socket stuff
///--------------------------------------------------------------------------------


/*!
 * ServerEvent is triggered when maxima connects to the socket server.
 */



///--------------------------------------------------------------------------------
///  Maxima process stuff
///--------------------------------------------------------------------------------







///--------------------------------------------------------------------------------
///  Dealing with stuff read from the socket
///--------------------------------------------------------------------------------







/***
 * Checks if maxima displayed a new prompt.
 */

void wxMaxima::SetCWD(wxString file) {
  // If maxima isn't connected we cannot do anything
  if (!m_session->m_client || (!m_session->m_client->IsConnected()))
    return;

  // Tell the math parser where to search for local files.
  GetConfiguration().SetWorkingDirectory(wxFileName(file).GetPath());

#if defined __WXMSW__
  file.Replace(wxS("\\"), wxS("/"));
#endif

  wxFileName filename(file);

  if (filename.GetPath().IsEmpty())
    filename.AssignDir(wxGetCwd());

  wxString filenamestring = filename.GetFullPath();
  wxString dirname = filename.GetPath();

#if defined(__WXMSW__)
  // On MSW filenames with a "\" are widely used - but only partially supported.
  filenamestring.Replace(wxS("\\"), wxS("/"));
  dirname.Replace(wxS("\\"), wxS("/"));
#endif

  wxString workingDirectory = filename.GetPath();

  if (workingDirectory != GetCWD()) {
    wxLogMessage(_("Telling maxima about the new working directory."));
    m_session->m_configCommands +=
      wxS(":lisp-quiet (setf $wxfilename ") + wxm::LispStringExpression(filenamestring) + wxS(")\n");
    m_session->m_configCommands +=
      wxS(":lisp-quiet (setf $wxdirname ") + wxm::LispStringExpression(dirname) + wxS(")\n");

    m_session->m_configCommands +=
      wxS(":lisp-quiet (wx-cd ") + wxm::LispStringExpression(filenamestring) + wxS(")\n");
    if (m_session->m_ready) {
      if (GetWorksheet() && (GetWorksheet()->GetEvaluationQueue().Empty()))
        StatusMaximaBusy(StatusBar::MaximaStatus::waiting);
    }
    m_session->m_CWD = std::move(workingDirectory);
  }
}


// OpenWXMFile
// Clear document (if clearDocument == true), then insert file


wxRegEx wxMaxima::m_xmlOpeningTagName(wxS(".*<([a-zA-Z0-9_]*)[ >].*"));
wxRegEx wxMaxima::m_xmlOpeningTag(wxS("<[^/].*>"));




std::unique_ptr<GroupCell>
wxMaxima::CreateTreeFromXMLNode(wxXmlNode *xmlcells,
                                const wxString &wxmxfilename) {
  // Show a busy cursor as long as we export a .gif file (which might be a
  // lengthy action).
  wxBusyCursor crs;

  MathParser mp(&GetConfiguration(), wxmxfilename);
  return mp.CreateTreeFromXMLNode(xmlcells);
}

void wxMaxima::ExitAfterEval(bool exitaftereval) {
  // We just left batch mode (an error dropped us into interactive use), so now
  // it's worth fetching the autocompletion symbols / variable list and compiling
  // the manual anchors -- interactive-only conveniences we skipped while batching.
  // (m_session->m_evaluator->AbortOnError() only calls this when we are NOT going to --exit-on-error, so
  // we really are becoming interactive here.)
  if (m_session->m_exitAfterEval && !exitaftereval) {
    // If we leave batch mode we want to have the autocompletion symbols
    // and the variable list.
    m_session->m_evaluator->SendMaxima(wxS(":lisp-quiet (setf *wx-defer-queries* nil) ")
               wxS("(wxPrint_autocompletesymbols) ")
               wxS("(wx-print-variables) ")
               wxS("(wx-print-gui-variables)\n"));
    // We are becoming interactive, so now the manual anchors (for help /
    // autocomplete) are worth compiling -- we skipped this in batch mode.
    if (GetWorksheet() && !GetWorksheet()->GetMaximaDocDir().IsEmpty())
      GetWorksheet()->LoadHelpFileAnchors(GetWorksheet()->GetMaximaDocDir(),
                                          GetConfiguration().GetMaximaVersion());
  }
  // A batch run that stopped on an error waits for the user now, which costs
  // no processor time: the next file of the run may start. Not from inside
  // the handling of the error that brought us here.
  if (m_session->m_exitAfterEval && !exitaftereval && m_holdsBatchSlot)
    CallAfter([this] {EndBatchJob(true);});
  const bool wasUnattended = RunsUnattended();
  m_session->m_exitAfterEval = exitaftereval;
  // A batch run that stopped on an error now waits for the user: the window
  // was shown without being activated (see RunsUnattended()), so bring it to
  // the front now.
  if (wasUnattended && !RunsUnattended())
    CallAfter([this] {
      Raise();
      FocusWorksheet();
    });
}

void wxMaxima::FocusWorksheet() {
  if (GetWorksheet() && !RunsUnattended())
    GetWorksheet()->SetFocus();
}


///--------------------------------------------------------------------------------
///  Getting configuration
///--------------------------------------------------------------------------------

wxString wxMaxima::MaximaExecutable() const {
  wxString command;
  if (Get_Maxima_Commandline_Filename().IsEmpty())
    command = Configuration::FindProgram(GetConfiguration().MaximaLocation());
  else
    command = Get_Maxima_Commandline_Filename();

#if defined(__WXOSX__)
  if (command.EndsWith(wxS(".app"))) // if pointing to a Maxima.app
    command.Append(wxS("/Contents/Resources/maxima.sh"));
#endif
  return command;
}

wxString wxMaxima::MaximaCommandArguments(bool params) const {
  wxString arguments;
  if (params && !GetConfiguration().MaximaParameters().IsEmpty())
    arguments = wxS(" ") + GetConfiguration().MaximaParameters();
  wxString extraMaximaArgs = ExtraMaximaArgs();
  if (!extraMaximaArgs.IsEmpty() && !extraMaximaArgs.StartsWith(" "))
    extraMaximaArgs = " " + extraMaximaArgs;
  return arguments + extraMaximaArgs;
}

wxString wxMaxima::GetCommand(bool params) {
  if (Get_Maxima_Commandline_Filename().IsEmpty())
    wxLogMessage(_("Using configured Maxima path."));
  else
    wxLogMessage(_("Using Maxima path from command line."));
  wxString command = MaximaExecutable();
  // if 'maxima' is not searched in the path, check, if the file exists.
  if (command.Cmp("maxima") != 0) {
    if (!wxFileExists(command)) {
      // Deferred: GetCommand runs inside StartMaxima, which can itself run
      // under a wxProcess-termination event (restart after a crash); no
      // modal dialogs inside event handlers.
      CallAfter([]{
        LoggingMessageBox(
                          _("Can not start Maxima. The most probable cause is that Maxima "
                            "isn't installed (it can be downloaded from "
                            "https://maxima.sourceforge.io) or in wxMaxima's config dialogue "
                            "the setting for Maxima's location is wrong."),
                          _("Warning"), wxOK | wxICON_EXCLAMATION);
      });
      StatusText(_("Please configure wxMaxima with 'Edit->Configure'."));
    }
  }
  if (params)
    // escape quotes
    command.Replace(wxS("\""), wxS("\\\""));
  // surround with quotes
  return wxS("\"") + command + wxS("\"") + MaximaCommandArguments(params);
}

void wxMaxima::ShowTroubleshootingDialog() {
  TroubleshootingDialog::Inputs inputs;
  // Maxima is started the way MaximaProcessManager::StartMaxima() does it,
  // so the checks run into the problems the worksheet's Maxima would.
  inputs.runner.maximaConfigured = Get_Maxima_Commandline_Filename().IsEmpty() ?
    GetConfiguration().MaximaLocation() : Get_Maxima_Commandline_Filename();
  inputs.runner.maximaExecutable = MaximaExecutable();
  wxString executable = inputs.runner.maximaExecutable;
  executable.Replace(wxS("\""), wxS("\\\""));
  inputs.runner.maximaCommand = wxS("\"") + executable + wxS("\"") + MaximaCommandArguments();
  inputs.runner.environment = GetConfiguration().MaximaEnvironment();
#if defined __WXOSX__
  inputs.runner.environment["DISPLAY"] = ":0.0";
#endif
  wxMathML wxmathml(&GetConfiguration());
  inputs.runner.setupCommand = wxmathml.GetCmd();
  inputs.runner.gnuplotCommand = m_session->m_gnuplotcommand;
#ifdef __WINDOWS__
  // wgnuplot opens a window of its own; the command-line gnuplot doesn't.
  if (!m_session->m_gnuplotcommand_commandline.IsEmpty())
    inputs.runner.gnuplotCommand = m_session->m_gnuplotcommand_commandline;
#endif
  // Maxima names the gnuplot; a program that isn't one runs only if allowed.
  // Without a gnuplot the dialog reports the plot checks as failed.
  if (!inputs.runner.gnuplotCommand.IsEmpty() &&
      !m_session->m_processManager->MayRunGnuplot(inputs.runner.gnuplotCommand))
    inputs.runner.gnuplotCommand.Clear();
  inputs.wxMaximaManual = wxMaximaManualLocation();
  if (GetWorksheet())
    inputs.helpUrlForIntegrate = GetWorksheet()->GetHelpfileURL(wxS("integrate"));
  inputs.offerHelpSidebar = GetConfiguration().OfferInternalHelpBrowser();
  inputs.language = GetConfiguration().GetLanguage();

  TroubleshootingDialog dialog(this, inputs);
  dialog.ShowModal();
}

///--------------------------------------------------------------------------------
///  Tips and help
///--------------------------------------------------------------------------------

void wxMaxima::ShowTip(bool force) {
  bool ShowTips = true;

  // A block with a local config variable:
  // The config can change between before showing the tooltip and afterwards.
  {
    wxConfigBase *config = wxConfig::Get();
    config->Read(wxS("ShowTips"), &ShowTips);
    if ((!ShowTips && !force) || m_session->m_evalOnStartup)
      return;
  }

  TipOfTheDay *tip = new TipOfTheDay(this);
  tip->Show();
}

void wxMaxima::LaunchHelpBrowser(const wxString& uri) {
#ifdef USE_WEBVIEW
  // A file:// URI (the local manual) inside a confined snap is a special
  // case: even once the portal successfully reaches the host's default
  // browser (see the SNAP branch below), that browser still has to read the
  // file itself off its own filesystem view. If it is ALSO a strictly
  // confined snap -- Firefox and Chromium are commonly installed as snaps by
  // default -- it cannot see another snap's private files at all, with no
  // interface connecting them, so the manual fails to load with no clear
  // reason why. The internal help pane reads the file in-process instead, so
  // it isn't affected: use it unconditionally for a local file under
  // confinement, regardless of the "use external browser" preference.
  // Remote (http/https) links are unaffected either way -- the browser just
  // fetches those over the network -- so this only narrows the local-manual
  // case, not "visit website"-style external links.
  // wxURI::BuildURI() (used to construct the manual's URI) normalizes an
  // empty-authority "file://" + absolute path down to "file:/path" (one
  // slash, not two) -- confirmed live: a plain uri.StartsWith("file://")
  // check silently never matched. Parse the scheme properly instead of
  // string-matching the serialized form.
  bool forceInternal = wxGetEnv(wxS("SNAP"), nullptr) &&
    (wxURI(uri).GetScheme() == wxS("file"));
  if (GetConfiguration().InternalHelpBrowser() || forceInternal) {
    m_helpPane->SetURL(uri);
    wxMaximaFrame::ShowPane(EventIDs::menu_pane_help);
  } else
#endif
    {
      if (wxGetEnv(wxS("SNAP"), nullptr)) {
        // Inside a confined snap the system browser lives on the host, outside
        // the sandbox: exec-ing a mime-resolved (or hard-coded) browser command
        // fails because that binary is hidden by the confinement. Route the URL
        // through wxLaunchDefaultBrowser() instead -- it uses gtk_show_uri()
        // and, with GTK_USE_PORTAL=1 set by the snap, reaches the host's default
        // browser via the XDG Desktop Portal. No browser has to be bundled and
        // confinement stays strict.
        if (!wxLaunchDefaultBrowser(uri))
          wxLogMessage(_("Launching the system's default help browser failed."));
      } else if (GetConfiguration().AutodetectHelpBrowser()) {
        // see https://docs.wxwidgets.org/3.0/classwx_mime_types_manager.html
        auto *manager = wxTheMimeTypesManager;
        // nullptr where no program is registered for .html (minimal
        // desktops, some containers); it used to be dereferenced right away,
        // so the first help request crashed wxMaxima there.
        const std::unique_ptr<wxFileType> filetype(
          manager->GetFileTypeFromExtension("html"));

        wxString command;
        if (filetype)
          command = filetype->GetOpenCommand(uri);
        if(!command.IsEmpty())
          {
            wxLogMessage(_("Launching the system's default help browser as %s."),
                         command);
            wxExecute(
                command,
                wxEXEC_ASYNC | wxEXEC_HIDE_CONSOLE | wxEXEC_MAKE_GROUP_LEADER);
          }
        else
          {
            // wxLaunchDefaultBrowser() is wx core, not part of the webview:
            // a build without the help sidebar needs this fallback the most.
            if(wxLaunchDefaultBrowser(uri))
              wxLogMessage(_("Didn't get a help browser launch program command line, but can request the system's default help browser."));
            else
              wxLogMessage(_("Launching the system's default help browser failed."));
          }
      } else {
        std::vector<char *>argv;
        wxCharBuffer commandnamebuffer = Configuration::FindProgram(GetConfiguration().HelpBrowserUserLocation()).mb_str();
        wxCharBuffer urlbuffer = uri.mb_str();
        argv.push_back(commandnamebuffer.data());
        argv.push_back(urlbuffer.data());
        argv.push_back(nullptr);
        wxExecute(argv.data(),
                  wxEXEC_ASYNC | wxEXEC_HIDE_CONSOLE | wxEXEC_MAKE_GROUP_LEADER);
      }
    }
}

// Reads a manual in order to find out if it contains an anchor
static bool ManualHasAnchor(const wxString &file, const wxString &anchor) {
  wxFile manual;
  wxString contents;
  if (!wxFileExists(file) || !manual.Open(file) ||
      !manual.ReadAll(&contents, wxConvUTF8))
    return false;
  return WxMaximaManualAnchors::HtmlHasAnchor(contents, anchor);
}

void wxMaxima::ShowWxMaximaHelp(const wxString &anchor) {
  wxString helpfile = wxMaximaManualLocation();

  // The translated manuals that are shipped as HTML may be older than the
  // anchor. Then the English manual, which is in the same directory, is
  // more helpful than the start of the translated one.
  if (!anchor.IsEmpty() && wxFileExists(helpfile) &&
      !ManualHasAnchor(helpfile, anchor)) {
    wxString english = wxFileName(helpfile).GetPathWithSep() + wxS("wxmaxima.html");
    if (ManualHasAnchor(english, anchor))
      helpfile = std::move(english);
  }

  if (!wxFileExists(helpfile)) {
    if (!HelpBrowser::AllowOnlineManualP(&GetConfiguration(), this))
      return;

    wxLogMessage(_("No offline manual found => Redirecting to the wxMaxima homepage"));
    helpfile =
      wxString("https://htmlpreview.github.io/?https://github.com/"
               "wxMaxima-developers/wxmaxima/blob/main/info/wxmaxima.html");
  } else {
#ifdef __WINDOWS__
    // Replace \ with / in the path as directory separator.
    helpfile.Replace("\\", "/", true);
#endif // __WINDOWS__

#ifdef __CYGWIN__
    // Cygwin uses /c/something instead of c:/something and passes this path to
    // the web browser - which doesn't support cygwin paths => convert the path
    // to a native windows pathname if needed.
    if (helpfile.Length() > 1 && helpfile.at(0) == wxS('/')) {
      helpfile.at(0) = helpfile.at(1);
      helpfile.at(1) = wxS(':');
    }
#endif // __CYGWIN__

    helpfile = wxURI(wxString("file://") +
#ifdef __WINDOWS__
                     wxString("/") +
#endif
                     helpfile)
      .BuildURI();
  }
  if (!anchor.IsEmpty())
    helpfile += wxS("#") + anchor;
  LaunchHelpBrowser(helpfile);
}

// Show's the complete Maxima help (offline if available, or offline)
// No handling of anchors for contextsensitive help here
void wxMaxima::ShowManualTopics(const std::vector<wxString> &topics) {
  if (topics.empty())
    return;
  // Maxima's ? goes where all other help goes: the sidebar, or
  // else a browser (which can only show one of the topics).
#ifdef USE_WEBVIEW
  if (GetConfiguration().InternalHelpBrowser()) {
    m_helpPane->SelectKeywords(topics);
    // wxMaxima hides the base wxMaximaFrame::ShowPane(int, bool) overload
    // with its own ShowPane(wxCommandEvent&); qualify to reach the base one.
    wxMaximaFrame::ShowPane(EventIDs::menu_pane_help);
  } else
#endif
    ShowMaximaHelp(topics.front());
}

void wxMaxima::ShowMaximaHelpWithoutAnchor() {
  wxString helpfile;
  // That may allow access to translated manuals, similar to
  // wxMaxima::ShowWxMaximaHelp But the translated Maxima manuals are not really
  // good maintained, so leave that for now... wxString lang_long =
  // m_locale->GetCanonicalName(); /* two- or five-letter string in xx or xx_YY
  // format. Examples: "en", "en_GB", "en_US" or "fr_FR" */ wxString lang_short
  // = lang_long.Left(lang_long.Find('_'));
  helpfile = m_session->m_maximaHtmlDir + wxString("/maxima_singlepage.html");
  if (!wxFileExists(helpfile)) {
    if (!HelpBrowser::AllowOnlineManualP(&GetConfiguration(), this))
      return;

    wxLogMessage(_("No offline manual found => Redirecting to the Maxima homepage"));
    helpfile = wxString(
                        "https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html");
  } else {
#ifdef __WINDOWS__
    // Replace \ with / in the path as directory separator.
    helpfile.Replace("\\", "/", true);
#endif // __WINDOWS__

#ifdef __CYGWIN__
    // Cygwin uses /c/something instead of c:/something and passes this path to
    // the web browser - which doesn't support cygwin paths => convert the path
    // to a native windows pathname if needed.
    if (helpfile.Length() > 1 && helpfile.at(0) == wxS('/')) {
      helpfile.at(0) = helpfile.at(1);
      helpfile.at(1) = wxS(':');
    }
#endif // __CYGWIN__

    helpfile = wxURI(wxString("file://") +
#ifdef __WINDOWS__
                     wxString("/") +
#endif
                     helpfile)
      .BuildURI();
  }
  LaunchHelpBrowser(helpfile);
}

void wxMaxima::ShowHelp(const wxString &keyword) {
  if ((keyword.IsEmpty()) || (keyword == "%"))
    ShowWxMaximaHelp();
  else {
    // The commands wxMaxima adds to Maxima are documented in wxMaxima's
    // manual, not in Maxima's. Maxima's manual still wins if it documents a
    // keyword, too.
    const wxString wxMaximaAnchor = WxMaximaManualAnchors::AnchorFor(keyword);
    if (!wxMaximaAnchor.IsEmpty() &&
        (!GetWorksheet() || GetWorksheet()->GetHelpfileAnchorName(keyword).IsEmpty()))
      ShowWxMaximaHelp(wxMaximaAnchor);
    else
      ShowMaximaHelp(keyword);
  }
}

void wxMaxima::ShowMaximaHelp(wxString keyword) {
  if (keyword.StartsWith("(%i"))
    keyword = "inchar";
  if (keyword.StartsWith("(%o"))
    keyword = "outchar";
  wxString tmp;
  if(GetWorksheet())
    tmp = GetWorksheet()->GetHelpfileAnchorName(keyword);
  if (tmp.IsEmpty())
    keyword = "Function-and-Variable-Index";

  wxString maximaHelpURL;
  if(GetWorksheet())
    maximaHelpURL = GetWorksheet()->GetHelpfileURL(keyword);

  wxBusyCursor crs;
  if (!maximaHelpURL.IsEmpty()) {
    wxLogMessage(_("Opening help file %s"), maximaHelpURL);
    LaunchHelpBrowser(maximaHelpURL);
  } else {
    if (HelpBrowser::AllowOnlineManualP(&GetConfiguration(), this)) {
      wxLogMessage(_("No offline manual found => Redirecting to the Maxima homepage"));
      LaunchHelpBrowser(
                        "https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#" +
                        keyword);
    }
  }
}

///--------------------------------------------------------------------------------
///  Idle event
///--------------------------------------------------------------------------------

void wxMaxima::OnIdle(wxIdleEvent &event) {
  if (!m_startupIdleSeen) {
    m_startupIdleSeen = true;
    wxm::startup::Mark(wxS("event loop idle for the first time: the window reacts to input"));
  }
  // Update the info what maxima is currently doing
  UpdateStatusMaximaBusy();

  // Update the info how long the evaluation queue is
  if (m_updateEvaluationQueueLengthDisplay) {
    if ((m_EvaluationQueueLength > 0) || (m_commandsLeftInCurrentCell >= 1)) {
      wxString statusLine = wxString::Format(_("%i cells in evaluation queue"),
                                             m_EvaluationQueueLength);
      if (m_commandsLeftInCurrentCell > 1)
        statusLine +=
          wxString::Format(_("; %i commands left in the current cell"),
                           m_commandsLeftInCurrentCell - 1);
      StatusText(statusLine, false);
    } else {
      if (!m_session->m_fileToOpen.IsEmpty()) {
        // Clear the pending filename *before* opening it. m_fileIO.OpenFile() can pump
        // the event loop (Maxima startup, recalculation, …); if m_fileToOpen
        // were still set then, a re-entrant OnIdle would open the same file a
        // second time and the worksheet would show its contents twice. This was
        // visible on Windows when opening a .wxmx by double-clicking it.
        const wxString fileToOpen = m_session->m_fileToOpen;
        m_session->m_fileToOpen = wxEmptyString;
        m_session->m_openInitialFileError = !m_fileIO.OpenFile(fileToOpen);
        // A batch run whose input file won't open has nothing to do and should
        // report failure. (m_openInitialFileError is cleared again a few idle
        // cycles later, so the exit code has to be latched here.)
        //
        // Close right away rather than waiting for the "evaluation done"
        // point further down: that one only fires while m_exitAfterEval is
        // still set, and anything Maxima writes to stderr while it starts up
        // (a help-system warning, an SBCL style warning, ...) counts as an
        // error, and an error drops a batch run without --exit-on-error into
        // interactive use (MaximaEvaluator::AbortOnError()). With no
        // document to inspect that only left an idle window nobody would
        // ever close (GH #2727: the corrupt_wxmx_smoke test hung on Debian
        // Sid, whose Maxima prints such a warning).
        if (m_session->m_openInitialFileError && (m_session->m_exitAfterEval || !m_exportFiles.empty()))
          wxm::ReportOnStderr(wxString::Format(_("Could not open %s (exit status %d)."),
                                               fileToOpen, static_cast<int>(EXIT_FILE_OPEN_FAILED)));
        if (m_session->m_openInitialFileError && m_session->m_exitAfterEval) {
          m_exitCode = EXIT_FILE_OPEN_FAILED;
          GetWorksheet()->SetSaved(true);
          m_session->m_fileSaved = true;
          CallAfter([this]{Close(true);});
        }
        // Nor has an --export run: there is no document to export.
        if (m_session->m_openInitialFileError && !m_exportFiles.empty() && !m_session->m_exitAfterEval) {
          m_exitCode = EXIT_FILE_OPEN_FAILED;
          m_exportsDone = true;
          GetWorksheet()->SetSaved(true);
          m_session->m_fileSaved = true;
          CallAfter([this]{Close(true);});
        }
        event.RequestMore();
        return;
      }
      else {
        if (m_session->m_evalOnStartup && m_session->m_first) {
          // The Maxima we would hand the document to hasn't sent its first
          // prompt yet: it is either still starting up, or it is the
          // replacement for the one OpenFile() just killed. Sending the
          // document's first command into a connection that is still being
          // set up loses it, which shows up as a desynchronised REPL later
          // on (see the lisp_mode entry in AGENTS.md).
          //
          // Wait for that prompt -- but do *not* simply decline here and
          // leave it at that: this whole block only runs while
          // m_updateEvaluationQueueLengthDisplay is set, and nothing
          // re-arms that flag if the evaluation queue length doesn't
          // change. Declining without arranging to be called again
          // therefore misses the one chance to start the document at all,
          // and the batch run hangs until it times out.
          // ReadFirstPrompt() re-arms the flag for us instead.
          event.RequestMore();
          m_updateEvaluationQueueLengthDisplay = false;
          return;
        }
        if (m_session->m_evalOnStartup) {
          wxLogMessage(_("Starting evaluation of the document"));
          m_session->m_evalOnStartup = false;
          GetWorksheet()->AddDocumentToEvaluationQueue();
          EvaluationQueueLength(
                                GetWorksheet()->GetEvaluationQueue().Size(),
                                GetWorksheet()->GetEvaluationQueue().CommandsLeftInCell());
          m_session->m_evaluator->TriggerEvaluation();
          event.RequestMore();
          return;
        } else {
          
          if (m_session->m_first) {
            if (!m_session->m_openInitialFileError)
              StatusText(_("Welcome to wxMaxima"));
          } else {
            if (GetConfiguration().InLispMode())
              StatusText(_("Lisp mode."));
            else
              StatusText(_("Maxima is ready for input."));
          }
        }
        m_session->m_openInitialFileError = false;
      }
    }
    
    if (m_session->m_evalOnStartup && m_session->m_ready && (m_session->m_fileToOpen.IsEmpty())) {
      wxLogMessage(_("Starting evaluation of the document"));
      m_session->m_evalOnStartup = false;
      EvaluationQueueLength(
                            GetWorksheet()->GetEvaluationQueue().Size(),
                            GetWorksheet()->GetEvaluationQueue().CommandsLeftInCell());
      m_session->m_evaluator->TriggerEvaluation();
      event.RequestMore();
      return;    
    }
    
    event.RequestMore();
    m_updateEvaluationQueueLengthDisplay = false;
    return;
  }

  if (GetWorksheet() == nullptr)
    return;

  GetWorksheet()->UpdateScrollPos();

  // Incremental search is done from the idle task. This means that we don't
  // forcefully need to do a new search on every character that is entered into
  // the search box.
  if (FindReplacePane *findPane = GetWorksheet()->GetActiveFindPane()) {
    wxFindReplaceData *findData = findPane->GetData();
    if ((m_oldFindString != findData->GetFindString()) ||
        (m_oldFindFlags != findData->GetFlags()) ||
        (m_oldFindRegex != findPane->GetRegexSearch())) {

      if (GetConfiguration().IncrementalSearch()) {
        if(!findPane->GetRegexSearch())
          GetWorksheet()->FindIncremental(findData->GetFindString(),
                                       findData->GetFlags() & wxFR_DOWN,
                                       !(findData->GetFlags() & wxFR_MATCHCASE),
                                       !!(findData->GetFlags() & FindReplacePane::wxFR_SEARCH_IN_INPUT),
                                       !!(findData->GetFlags() & FindReplacePane::wxFR_SEARCH_IN_OUTPUT));
        else
          GetWorksheet()->FindIncremental_RegEx(findData->GetFindString(),
                                             findData->GetFlags() & wxFR_DOWN,
                                             !!(findData->GetFlags() & FindReplacePane::wxFR_SEARCH_IN_INPUT),
                                             !!(findData->GetFlags() & FindReplacePane::wxFR_SEARCH_IN_OUTPUT));
        GetWorksheet()->RequestRedraw();
        m_oldFindFlags = findData->GetFlags();
        m_oldFindString = findData->GetFindString();
        m_oldFindRegex = findPane->GetRegexSearch();
        event.RequestMore();
        return;
      }

    }
  }

  GetWorksheet()->AdjustSize();
    
  if (!m_session->m_fastResponseTimer.IsRunning()) {
    bool requestMore = GetWorksheet()->RecalculateIfNeeded(true);
    GetWorksheet()->ScrollToCellIfNeeded();
    GetWorksheet()->ScrollToCaretIfNeeded();
    if (requestMore) {
      event.RequestMore();
      return;
    }
    
    if (GetWorksheet()->RedrawIfRequested())
      {
        event.RequestMore();
        return;
      }
  }

  // If nothing which is visible has changed nothing that would cause us to need
  // update the menus and toolbars has.
  if (GetWorksheet()->UpdateControlsNeeded()) {
    UpdateMenus();
    UpdateToolBar();
    ResetTitle(GetWorksheet()->IsSaved());
    GetWorksheet()->UpdateControlsNeeded(false);
    event.RequestMore();
    return;
  }

  if (GetWorksheet()->StatusTextChangedHas()) {
    if (GetWorksheet()->StatusTextHas()) {
      m_statusBar->SetStatusText(GetWorksheet()->GetStatusText());
    }
    else
      m_statusBar->SetStatusText(GetLeftStatusText());
  }

  if (HasPendingStatusText() && (!GetWorksheet()->StatusTextHas())) {
    m_statusBar->SetStatusText(GetLeftStatusText());

    ClearPendingStatusText();

    wxString toolTip;
    for( auto const &i: m_statusTextHistory)
      if(!i.IsEmpty()) toolTip += i + "\n";

    toolTip += _("\nUse the menu \"View->Toggle log window\" to show/hide a log window with all debug messages.");

    m_statusBar->GetStatusTextElement()->SetToolTip(toolTip);

    event.RequestMore();
    return;
  }

  // If we have set the flag that tells us we should update the table of
  // contents sooner or later we should do so now that wxMaxima is idle.
  if (m_scheduleUpdateToc && m_tableOfContents) {
    m_scheduleUpdateToc = false;
    GroupCell *cursorPos;
    if (GetWorksheet()->GetActiveCell())
      cursorPos = GetWorksheet()->GetActiveCell()->GetGroup();
    else {
      if (GetWorksheet()->HCaretActive())
        cursorPos = GetWorksheet()->GetHCaret();
      else
        cursorPos = GetWorksheet()->FirstVisibleGC();
    }
    m_tableOfContents->UpdateTableOfContents(cursorPos);
    event.RequestMore();
    return;
  }

  if ((m_xmlInspector != nullptr) && (m_xmlInspector->UpdateNeeded())) {
    m_xmlInspector->UpdateContents();
    event.RequestMore();
    return;
  }

  if (UpdateDrawPane()) {
    event.RequestMore();
    return;
  }

  UpdateSlider();

  // Update the history sidebar in case it is visible
  if (IsPaneDisplayed(EventIDs::menu_pane_history) && m_history->UpdateDeferred()) {
    event.RequestMore();
    return;
  }

  if (m_session->m_ipc->DrainQueue()) {
    event.RequestMore();
    return;
  }
  ReloadSettingsIfChanged();
  // The tabs in the background: what Maxima sent them over IPC, and the
  // settings changed in another window or tab (GH #2883).
  for (auto *session : Sessions()) {
    if (IsFrontSession(*session))
      continue;
    SessionScope scope(*this, *session);
    if (session->m_ipc && session->m_ipc->DrainQueue())
      event.RequestMore();
    ReloadSettingsIfChanged();
  }

  // Tell our maxima interface if it needs to send events to the XML inspector
  if(m_session->m_client)
    m_session->m_client->XmlInspectorActive(IsXMLInspectorShown());

  if (IsPerformanceMonitorShown())
    m_performanceSidebar->UpdateContents();

  if (m_session->m_exitAfterEval && GetWorksheet()->GetEvaluationQueue().Empty() &&
      m_session->m_fileToOpen.IsEmpty() && (!m_session->m_evalOnStartup))
    {
      // This -- not a merely transient evaluation-queue-empty moment, which
      // can recur mid-run (e.g. between an auto-answered question and the
      // next cell it queues) -- is the actual "clean batch run is done"
      // point: disarm exit-on-error for THIS worksheet only now, so a
      // subsequent unrelated error (e.g. from a background task) can't force
      // -close a window whose real work already finished normally.
      // m_exitOnError itself is process-wide and shared, so clearing that
      // instead would disable exit-on-error in every other window of a
      // --single_process run (the multithreadtest hang).
      m_session->m_exitOnErrorArmed = false;

      // GH #2178: tally each image's CURRENT, final state -- not "did a
      // failure ever happen this session", which would also catch a stale
      // embedded copy that was already superseded by a fresh, successful
      // evaluation (e.g. show_image() re-loading over an old wxmx's broken
      // copy of the same file). Also blocks until every image in the
      // document has resolved, since one produced by the very last evaluated
      // cell (e.g. a plot) can still be decoding on a background thread at
      // this exact instant.
      int imagesDataUnavailable = 0;
      int imagesDecodeFailed = 0;
      if (GetWorksheet()->GetTree())
        GetWorksheet()->GetTree()->TallyImageLoadFailures_RecursivelyList(
          imagesDataUnavailable, imagesDecodeFailed);

      // An image whose raw data we never even got is always a real failure.
      // A registered decoder failing on bytes it did receive only fails the
      // batch run under --debug, since plain --batch's contract is "evaluate
      // correctly", not "render correctly" -- and a wxWidgets build simply
      // missing a codec for one format is never counted here at all (see
      // Image::RecordDecodeFailure()), regardless of --debug.
      if (imagesDataUnavailable > 0) {
        wxLogMessage(_("Batch mode: %d image(s) could not be loaded at all "
                       "(exit code %d)."),
                     imagesDataUnavailable, static_cast<int>(EXIT_IMAGE_LOAD_FAILED));
        m_exitCode = EXIT_IMAGE_LOAD_FAILED;
      }
      if (GetConfiguration().GetDebugmode() && (imagesDecodeFailed > 0)) {
        wxLogMessage(_("Batch mode: %d image(s) failed to decode/render "
                       "(--debug, exit code %d)."),
                     imagesDecodeFailed, static_cast<int>(EXIT_IMAGE_DECODE_FAILED));
        m_exitCode = EXIT_IMAGE_DECODE_FAILED;
      }

      // SaveFile is now a no-op when the session has no file name and we are
      // non-interactive (a failed initial load leaves exactly that state); the
      // error exit code for that case is set where the load fails.
      // --export: the evaluated worksheet, before the batch run's own save
      // (which may move the document to another file name).
      if (!m_exportFiles.empty() && !m_exportsDone)
        RunCommandLineExports();

      m_fileIO.SaveFile(false);
      CallAfter([this]{Close();});
    }
  // --export without --batch: once the document is loaded (and, with --eval,
  // evaluated), export it and close without asking whether to save -- the
  // run changed nothing the user asked to keep. Waiting for Maxima's first
  // prompt as --screenshot does keeps --eval's start from being missed:
  // m_evalOnStartup only goes false once evaluation has been queued.
  if (!m_exportFiles.empty() && !m_exportsDone && !m_session->m_exitAfterEval &&
      m_session->m_client && !m_session->m_maximaBusy && !m_session->m_evalOnStartup &&
      m_session->m_fileToOpen.IsEmpty() && GetWorksheet()->GetEvaluationQueue().Empty()) {
    RunCommandLineExports();
    GetWorksheet()->SetSaved(true);
    m_session->m_fileSaved = true;
    CallAfter([this]{Close(true);});
  }
  if (!m_screenshotFile.IsEmpty() && !m_screenshotStarted && m_session->m_client &&
      !m_session->m_evalOnStartup && m_session->m_fileToOpen.IsEmpty() && ScreenshotSceneIdle())
    StartScreenshot();

  // If we reach this point wxMaxima truly is idle
  // => Tell wxWidgets it can process its own idle commands, as well.
  event.Skip();
}

bool wxMaxima::ScreenshotSceneIdle() {
  return !m_session->m_maximaBusy && GetWorksheet() &&
         GetWorksheet()->GetEvaluationQueue().Empty();
}

bool wxMaxima::RunCommandLineExports() {
  m_exportsDone = true;
  // Blocks until every image (a plot from the last cell, say) is decoded, so
  // the export gets the plot rather than a placeholder.
  int imagesDataUnavailable = 0;
  int imagesDecodeFailed = 0;
  if (GetWorksheet()->GetTree())
    GetWorksheet()->GetTree()->TallyImageLoadFailures_RecursivelyList(
      imagesDataUnavailable, imagesDecodeFailed);
  bool allOk = true;
  for (const auto &file : m_exportFiles) {
    if (ExportWorksheet(file))
      wxLogMessage(_("Exported the worksheet to %s"), file);
    else {
      wxLogMessage(_("Could not export the worksheet to %s"), file);
      wxm::ReportOnStderr(wxString::Format(_("Could not export the worksheet to %s"), file));
      allOk = false;
    }
  }
  if (!allOk)
    m_exitCode = EXIT_EXPORT_FAILED;
  return allOk;
}

bool wxMaxima::ExportWorksheet(const wxString &file) {
  const auto format = wxm::ExportFormatFromFileName(file);
  if (!format) {
    wxLogMessage(_("Don't know how to export to %s: the file name has to end "
                   "in .html, .tex, .typ, .pdf, .mac, .wxm or .wxmx."),
                 file);
    return false;
  }
  wxBusyCursor crs;
  switch (*format) {
  case wxm::ExportFormat::HTML:
    return GetWorksheet()->ExportToHTML(file);
  case wxm::ExportFormat::TeX:
    return GetWorksheet()->ExportToTeX(file);
  case wxm::ExportFormat::Typst:
    return GetWorksheet()->ExportToTypst(file);
  case wxm::ExportFormat::MAC:
  case wxm::ExportFormat::WXM:
    // ExportToMAC() writes a .wxm if the file name asks for one
    return GetWorksheet()->ExportToMAC(file);
  case wxm::ExportFormat::WXMX:
    // A copy: the worksheet keeps its own file name, unlike "Save as".
    return Format::ExportToWXMX(GetWorksheet()->GetTree(), file, &GetConfiguration(),
                                &GetWorksheet()->GetViewCellPointers(),
                                m_variablesPane->GetVarnames(),
                                GetWorksheet()->GetHCaret());
  case wxm::ExportFormat::PDF:
    if (!PdfExport::Available()) {
      wxLogMessage(_("This wxMaxima was built without the PDF export."));
      return false;
    }
    return GetWorksheet()->ExportToPDF(file);
  }
  return false;
}

void wxMaxima::StartScreenshot() {
  m_screenshotStarted = true;
  wxLogMessage(_("Making the screenshot %s"), m_screenshotFile);
  // Blocks until every image (a plot from the last cell, say) is decoded:
  // a screenshot of a plot that is still loading would show nothing.
  int imagesDataUnavailable = 0;
  int imagesDecodeFailed = 0;
  if (GetWorksheet()->GetTree())
    GetWorksheet()->GetTree()->TallyImageLoadFailures_RecursivelyList(
      imagesDataUnavailable, imagesDecodeFailed);

  if (m_screenshotScene.setSidebars) {
    // Every pane but the worksheet and the toolbar is a sidebar.
    wxAuiPaneInfoArray &panes = m_manager.GetAllPanes();
    for (std::size_t i = 0; i < panes.GetCount(); ++i) {
      const wxString &name = panes[i].name;
      if ((name == wxS("console")) || (name == wxS("toolbar")))
        continue;
      const bool shown =
        (m_screenshotScene.sidebars.Index(name) != wxNOT_FOUND);
      panes[i].Show(shown);
      // A sidebar's width is remembered per dock; a fresh configuration's
      // is too narrow for most of them to show what they are about.
      if (shown && (m_screenshotScene.sidebarWidth > 0))
        panes[i].MinSize(m_screenshotScene.sidebarWidth, -1);
    }
    m_manager.Update();
  }
  if ((m_screenshotScene.size != wxDefaultSize) &&
      (m_screenshotScene.target.kind !=
       wxm::ScreenshotTarget::Kind::Config)) {
    Maximize(false);
    SetSize(m_screenshotScene.size);
  }

  wxWindow *window = this;
  wxDialog *dialog = nullptr;
  switch (m_screenshotScene.target.kind) {
  case wxm::ScreenshotTarget::Kind::Window:
    break;
  case wxm::ScreenshotTarget::Kind::Worksheet:
    window = GetWorksheet();
    break;
  case wxm::ScreenshotTarget::Kind::Cells:
    // Cropped to the cells after capturing; the cursor would be cropped in.
    // An animation needs it, though: typing goes where the cursor is.
    if (!m_screenshotScene.animation)
      GetWorksheet()->DeactivateHCaret();
    window = GetWorksheet();
    break;
  case wxm::ScreenshotTarget::Kind::Pane: {
    wxAuiPaneInfo &pane = m_manager.GetPane(m_screenshotScene.target.pane);
    window = pane.IsOk() ? pane.window : nullptr;
    if (window) {
      pane.Show();
      m_manager.Update();
    }
    break;
  }
  case wxm::ScreenshotTarget::Kind::Config: {
    auto *config = new ConfigDialogue(this, &GetConfiguration());
    if (static_cast<std::size_t>(m_screenshotScene.target.page) <
        config->GetBookCtrl()->GetPageCount())
      config->GetBookCtrl()->SetSelection(
        static_cast<std::size_t>(m_screenshotScene.target.page));
    if (m_screenshotScene.size != wxDefaultSize)
      config->SetSize(m_screenshotScene.size);
    config->Centre(wxBOTH);
    config->Show();
    window = dialog = config;
    break;
  }
  }
  if (!window) {
    wxLogMessage(_("Screenshot: there is nothing called \"%s\" to show."),
                 m_screenshotScene.target.pane);
    m_exitCode = EXIT_SCREENSHOT_FAILED;
    TakeScreenshot(nullptr, dialog);
    return;
  }
  window->Raise();
  window->Refresh();
  // Evaluating scrolled to the last output; a scene starts at its top.
  GetWorksheet()->Scroll(0, 0);
  GetWorksheet()->RequestRedraw();
  // Drawing happens in paint events that are still to come, and a freshly
  // shown dialog or sidebar is laid out in several steps: wait a moment
  // rather than guess which event is the last one.
  m_screenshotTimer = std::make_unique<wxTimer>();
  m_screenshotTimer->Bind(wxEVT_TIMER, [this, window, dialog](wxTimerEvent &) {
    if (m_screenshotScene.animation)
      RecordAnimation(window);
    else
      TakeScreenshot(window, dialog);
  });
  m_screenshotTimer->StartOnce(1500);
}

wxImage wxMaxima::CaptureScreenshot(wxWindow *window) {
  // Resizing the window and laying it out may have scrolled the worksheet
  // to the cursor again; a scene starts at its top. An animation scrolls
  // where its steps take it.
  if (!m_screenshotScene.animation)
    GetWorksheet()->Scroll(0, 0);
  GetWorksheet()->Update();
  window->Update();
  const auto kind = m_screenshotScene.target.kind;
  // The worksheet without its scroll bars; everything else with its frame.
  const bool worksheet = (kind == wxm::ScreenshotTarget::Kind::Worksheet) ||
                         (kind == wxm::ScreenshotTarget::Kind::Cells);
  // The frames of an animation can't come from the screen, which a screen
  // DC reads only once per process (see Screenshot.h). Animations are
  // limited to the worksheet for that reason.
  if (m_screenshotScene.animation)
    return wxm::ClientAreaImage(window);
  const wxRect rect =
    worksheet ? wxRect(window->ClientToScreen(wxPoint(0, 0)),
                       window->GetClientSize())
              : window->GetScreenRect();
  return wxm::ScreenRect(rect);
}

void wxMaxima::TakeScreenshot(wxWindow *window, wxDialog *dialog) {
  if (window) {
    wxImage image = CaptureScreenshot(window);
    if (image.IsOk() &&
        (m_screenshotScene.target.kind == wxm::ScreenshotTarget::Kind::Cells))
      image = wxm::TrimToContent(image, 8);
    if (image.IsOk() && image.SaveFile(m_screenshotFile, wxBITMAP_TYPE_PNG))
      wxLogMessage(_("Saved the screenshot %s"), m_screenshotFile);
    else {
      wxLogMessage(_("Could not save the screenshot %s"), m_screenshotFile);
      m_exitCode = EXIT_SCREENSHOT_FAILED;
    }
  }
  if (dialog)
    dialog->Destroy();
  // A screenshot changes nothing the user would want saved: close without
  // asking whether to save the evaluated scene.
  GetWorksheet()->SetSaved(true);
  m_session->m_fileSaved = true;
  CallAfter([this]{Close(true);});
}

void wxMaxima::RecordAnimation(wxWindow *window) {
  // Only called for a scene that has an [Animation] group.
  if (!m_screenshotScene.animation)
    return;
  // The keystrokes go to whatever has the keyboard focus; a scene types
  // into the worksheet. A blinking cursor would make every frame differ
  // from the one before at random.
  Raise();
  // Without a window manager (Xvfb) the X server sends keystrokes to the
  // window under the mouse pointer; a corner of the worksheet hovers over
  // nothing that would react to it.
  const wxSize client = GetWorksheet()->GetClientSize();
  wxUIActionSimulator().MouseMove(GetWorksheet()->ClientToScreen(
    wxPoint(client.GetWidth() - 5, client.GetHeight() - 5)));
  GetWorksheet()->SetFocus();
  GetWorksheet()->SetSteadyCaret(true);
  m_screenshotRecorder = std::make_unique<wxm::ScreenshotRecorder>(
    m_screenshotScene.animation.value(),
    [this, window] { return CaptureScreenshot(window); },
    [this] { return ScreenshotSceneIdle(); },
    [this](bool hold) { m_session->m_processManager->HoldItems(hold); },
    [this](std::vector<wxm::ApngFrame> frames) {
      // Not from inside the recorder's own timer event: it is destroyed here.
      CallAfter([this, frames = std::move(frames)]() mutable {
        SaveAnimation(std::move(frames));
      });
    });
  m_screenshotRecorder->Start();
}

void wxMaxima::SaveAnimation(std::vector<wxm::ApngFrame> frames) {
  m_screenshotRecorder.reset();
  bool saved = false;
  if (!frames.empty()) {
    if (m_screenshotScene.target.kind == wxm::ScreenshotTarget::Kind::Cells) {
      // Every frame cropped alike, to what any of them shows.
      wxRect content;
      for (const auto &frame : frames) {
        const wxRect rect = wxm::ContentRect(frame.image);
        if (!rect.IsEmpty())
          content = content.IsEmpty() ? rect : content.Union(rect);
      }
      if (!content.IsEmpty()) {
        content.Inflate(8);
        content.Intersect(wxRect(frames.front().image.GetSize()));
        for (auto &frame : frames)
          frame.image = frame.image.GetSubImage(content);
      }
    }
    wxFileOutputStream file(m_screenshotFile);
    saved = file.IsOk() &&
            wxm::WriteApng(frames, frames.back().image, file) && file.Close();
  }
  if (saved)
    wxLogMessage(_("Saved the screenshot %s"), m_screenshotFile);
  else {
    wxLogMessage(_("Could not save the screenshot %s"), m_screenshotFile);
    m_exitCode = EXIT_SCREENSHOT_FAILED;
  }
  GetWorksheet()->SetSaved(true);
  m_session->m_fileSaved = true;
  CallAfter([this]{Close(true);});
}

bool wxMaxima::UpdateDrawPane() {
  if(!GetWorksheet())
    return false;
  if (m_drawPane) {
    int dimensions = 0;
    EditorCell *editor = GetWorksheet()->GetActiveCell();
    if (editor) {
      wxString command =
        GetWorksheet()->GetActiveCell()->GetFullCommandUnderCursor();
      if (command.Contains(wxS("gr2d")))
        dimensions = 2;
      if (command.Contains(wxS("with_slider_draw")))
        dimensions = 2;
      if (command.Contains(wxS("gr3d")))
        dimensions = 3;
      if (command.Contains(wxS("draw2d")))
        dimensions = 2;
      if (command.Contains(wxS("draw3d")))
        dimensions = 3;
    } else
      dimensions = 0;

    if (m_drawDimensions_last != dimensions) {
      m_drawPane->SetDimensions(dimensions);
      m_drawDimensions_last = dimensions;
      return true;
    }
  }
  return false;
}

///--------------------------------------------------------------------------------
///  Menu and button events
///--------------------------------------------------------------------------------

void wxMaxima::MenuCommand(const wxString &cmd) {
  if(!GetWorksheet())
    return;

  CallAfter([this]{GetWorksheet()->SetFocus();});
  GetWorksheet()->OpenHCaret(cmd);
  GetWorksheet()->AddCellToEvaluationQueue(
                                        GetWorksheet()->GetActiveCell()->GetGroup());
  m_session->m_evaluator->TriggerEvaluation();
  GetWorksheet()->RequestRedraw();
}

//! Map a wxworksheettohtml flavor string to a Configuration::htmlExportFormat.
static Configuration::htmlExportFormat
HtmlFlavorFromString(const wxString &flavor, bool *known) {
  *known = true;
  if (flavor == wxS("mathml"))
    return Configuration::mathML;
  if ((flavor == wxS("mathjax")) || (flavor == wxS("mathml+mathjax")))
    return Configuration::mathML_mathJaX;
  if (flavor == wxS("svg"))
    return Configuration::svg;
  if ((flavor == wxS("bitmap")) || (flavor == wxS("png")))
    return Configuration::bitmap;
  *known = false;
  return Configuration::mathML;
}

void wxMaxima::ExportWorksheetToHtml(const wxString &filename,
                                     const wxString &flavor, bool embedWxmx) {
  if (!GetWorksheet())
    return;

  // Drive the export off the very Configuration the exporter reads, so the
  // requested flavor actually takes effect; restore it afterwards so the
  // command has no lasting side effect on the session.
  Configuration *const cfg = GetWorksheet()->GetConfig();
  bool known = true;
  const Configuration::htmlExportFormat fmt =
    HtmlFlavorFromString(flavor, &known);
  if (!known)
    m_session->m_outputAppender->DoRawConsoleAppend(
      wxString::Format(
        _("wxworksheettohtml: unknown flavor \"%s\"; using native MathML. "
          "Known flavors: mathml, mathjax, svg, bitmap."),
        flavor),
      MC_TYPE_WARNING);

  const Configuration::htmlExportFormat oldFmt = cfg->HTMLequationFormat();
  const bool oldWxmx = cfg->ExportContainsWXMX();
  cfg->HTMLequationFormat(fmt);
  cfg->ExportContainsWXMX(embedWxmx);

  StatusExportStart();
  bool ok;
  {
    wxBusyCursor crs;
    ok = GetWorksheet()->ExportToHTML(filename);
  }

  cfg->HTMLequationFormat(oldFmt);
  cfg->ExportContainsWXMX(oldWxmx);

  if (ok) {
    StatusExportFinished();
    StatusText(wxString::Format(_("Exported the worksheet to %s"), filename));
  } else {
    StatusExportFailed();
    m_session->m_outputAppender->DoRawConsoleAppend(
      wxString::Format(_("wxworksheettohtml: could not write \"%s\"."),
                       filename),
      MC_TYPE_ERROR);
  }
}

void wxMaxima::ExportWorksheetToPdf(const wxString &filename,
                                    const PdfExport::Options &options) {
  if (!GetWorksheet())
    return;
  if (!PdfExport::Available()) {
    m_session->m_outputAppender->DoRawConsoleAppend(
      _("wxworksheettopdf: this wxMaxima was built without the PDF export."),
      MC_TYPE_ERROR);
    return;
  }
  StatusExportStart();
  const bool ok = GetWorksheet()->ExportToPDF(filename, options);
  if (ok) {
    StatusExportFinished();
    StatusText(wxString::Format(_("Exported the worksheet to %s"), filename));
  } else {
    StatusExportFailed();
    m_session->m_outputAppender->DoRawConsoleAppend(
      wxString::Format(_("wxworksheettopdf: could not write \"%s\"."), filename),
      MC_TYPE_ERROR);
  }
}

void wxMaxima::ExportCellOutputToFile(const wxString &filename,
                                      double scale, bool labels, int width) {
  Worksheet *const worksheet = GetWorksheet();
  if (!worksheet)
    return;
  // The cell whose command asked for it: Maxima sends the request after
  // the output of everything that ran before it, and items are handled in
  // the order they arrive, so that output is in the cell by now.
  GroupCell *const group = worksheet->GetInsertGroup();
  StatusExportStart();
  const auto result = worksheet->ExportOutputToFile(group, filename, scale,
                                                      labels, width);
  switch (result) {
  case WorksheetExport::OutputFileResult::ok:
    StatusExportFinished();
    StatusText(wxString::Format(_("Wrote the output to %s"), filename));
    return;
  case WorksheetExport::OutputFileResult::noOutput:
    StatusExportFailed();
    m_session->m_outputAppender->DoRawConsoleAppend(
      _("wxoutputtofile: this cell has no output yet. Its output so far is "
        "what is written: put wxoutputtofile() after the commands whose "
        "results it should contain, and end those with \";\", not \"$\"."),
      MC_TYPE_WARNING);
    return;
  case WorksheetExport::OutputFileResult::unknownFormat:
    StatusExportFailed();
    m_session->m_outputAppender->DoRawConsoleAppend(
      wxString::Format(
        _("wxoutputtofile: can't tell the format of \"%s\" from its "
          "extension. Known extensions: %s."),
        filename, WorksheetExport::OutputFileExtensions()),
      MC_TYPE_ERROR);
    break;
  case WorksheetExport::OutputFileResult::failed:
    StatusExportFailed();
    m_session->m_outputAppender->DoRawConsoleAppend(
      wxString::Format(_("wxoutputtofile: could not write \"%s\"."),
                       filename),
      MC_TYPE_ERROR);
    break;  case WorksheetExport::OutputFileResult::notAMatrix:
    StatusExportFailed();
    m_session->m_outputAppender->DoRawConsoleAppend(
      _("wxoutputtofile: a CSV file holds one matrix, and this cell's "
        "output doesn't contain exactly one."),
      MC_TYPE_ERROR);
    break;
  case WorksheetExport::OutputFileResult::notAnAnimation:
    StatusExportFailed();
    m_session->m_outputAppender->DoRawConsoleAppend(
      _("wxoutputtofile: a GIF file holds one animation, and this cell's "
        "output doesn't contain exactly one."),
      MC_TYPE_ERROR);
    break;
  }
  m_session->m_evaluator->AbortOnError();
}

void wxMaxima::ExportWorksheetToTex(const wxString &filename,
                                    const wxString &documentclass,
                                    const wxString &documentclassOptions,
                                    bool embedWorksheet) {
  if (!GetWorksheet())
    return;

  // Apply the requested document-class overrides to the very Configuration the
  // exporter reads, then restore them so the command has no lasting effect.
  Configuration *const cfg = GetWorksheet()->GetConfig();
  const wxString oldClass = cfg->Documentclass();
  const wxString oldOptions = cfg->DocumentclassOptions();
  const bool oldEmbed = cfg->ExportContainsWXMX();
  cfg->ExportContainsWXMX(embedWorksheet);
  if (!documentclass.IsEmpty())
    cfg->Documentclass(documentclass);
  if (!documentclassOptions.IsEmpty())
    cfg->DocumentclassOptions(documentclassOptions);

  StatusExportStart();
  bool ok;
  {
    wxBusyCursor crs;
    ok = GetWorksheet()->ExportToTeX(filename);
  }

  cfg->Documentclass(oldClass);
  cfg->DocumentclassOptions(oldOptions);
  cfg->ExportContainsWXMX(oldEmbed);

  if (ok) {
    StatusExportFinished();
    StatusText(wxString::Format(_("Exported the worksheet to %s"), filename));
  } else {
    StatusExportFailed();
    m_session->m_outputAppender->DoRawConsoleAppend(
      wxString::Format(_("wxworksheettotex: could not write \"%s\"."), filename),
      MC_TYPE_ERROR);
  }
}

///--------------------------------------------------------------------------------
///  Menu and button events
///--------------------------------------------------------------------------------


void wxMaxima::SetDocumentPageSettings(const std::optional<wxm::PageSettings> &settings) {
  if (GetConfiguration().DocumentPageSettings() == settings)
    return;
  const wxm::PageSettings before = GetConfiguration().PageSettingsInUse();
  GetConfiguration().DocumentPageSettings(settings);
  if (!GetWorksheet())
    return;
  // They are saved in the document.
  GetWorksheet()->SetSaved(false);
  ResetTitle(false);
  if (GetConfiguration().PageSettingsInUse() != before)
    GetWorksheet()->PageSettingsChanged();
}

void wxMaxima::UpdateMenus() {
  if (!GetWorksheet())
    return;
  wxASSERT_MSG(
               (!GetWorksheet()->HCaretActive()) || (GetWorksheet()->GetActiveCell() == nullptr),
               _("Both horizontal and vertical cursor active at the same time"));
  m_MenuBar->EnableItem(wxID_COPY, GetWorksheet()->CanCopy());
  m_MenuBar->EnableItem(wxID_CUT, GetWorksheet()->CanCut());
  m_MenuBar->EnableItem(EventIDs::menu_copy_tex_from_worksheet, GetWorksheet()->CanCopy());
  m_MenuBar->EnableItem(EventIDs::menu_copy_typst_from_worksheet, GetWorksheet()->CanCopy());
  m_MenuBar->EnableItem(EventIDs::menu_copy_matlab_from_worksheet,
                        GetWorksheet()->CanCopy());
  m_MenuBar->EnableItem(EventIDs::menu_copy_fricas_from_worksheet,
                        GetWorksheet()->CanCopy());
  m_MenuBar->EnableItem(EventIDs::popid_copy_mathml,
                        GetWorksheet()->CanCopyAsMathML());
  m_MenuBar->EnableItem(EventIDs::menu_copy_as_bitmap, GetWorksheet()->CanCopy());
  m_MenuBar->EnableItem(EventIDs::menu_copy_as_svg, GetWorksheet()->CanCopy());
#if wxUSE_ENH_METAFILE
  m_MenuBar->EnableItem(EventIDs::menu_copy_as_emf, GetWorksheet()->CanCopy());
#endif
  m_MenuBar->EnableItem(EventIDs::menu_copy_as_rtf, GetWorksheet()->CanCopy());
  m_MenuBar->EnableItem(EventIDs::menu_copy_to_file, GetWorksheet()->CanCopy());
  m_MenuBar->EnableItem(EventIDs::menu_copy_text_from_worksheet,
                        GetWorksheet()->CanCopy());
  m_MenuBar->EnableItem(wxID_SELECTALL, GetWorksheet()->GetTree() != nullptr);
  m_MenuBar->Check(EventIDs::menu_page_view, GetWorksheet()->PageView());
  m_MenuBar->EnableItem(wxID_UNDO, GetWorksheet()->CanUndo());
  m_MenuBar->EnableItem(wxID_REDO, GetWorksheet()->CanRedo());
  m_MenuBar->EnableItem(EventIDs::menu_interrupt_id, CurrentSession().m_pid > 0);
  m_MenuBar->EnableItem(EventIDs::popid_comment_selection,
                        GetWorksheet()->GetActiveCell() &&
                        GetWorksheet()->GetActiveCell()->SelectionActive());
  m_MenuBar->EnableItem(EventIDs::menu_evaluate, GetWorksheet()->GetActiveCell() ||
                        GetWorksheet()->HasCellsSelected());

  m_MenuBar->EnableItem(EventIDs::menu_evaluate_all_visible, GetWorksheet()->GetTree());
  m_MenuBar->EnableItem(ToolBar::tb_evaltillhere, GetWorksheet()->GetTree() &&
                        GetWorksheet()->CanPaste() &&
                        GetWorksheet()->GetHCaret());

  m_MenuBar->EnableItem(EventIDs::menu_jumptoerror, !GetWorksheet()->GetErrorList().Empty());
  m_MenuBar->EnableItem(wxID_SAVE, (!m_session->m_fileSaved));

  for(const auto &pane: GetSidebarNames())
    if(m_MenuBar->FindItem(pane.first) != nullptr)
      m_MenuBar->CheckItem(pane.first, IsPaneDisplayed(pane.first));

  bool hidecode = !(GetConfiguration().ShowCodeCells());
  m_MenuBar->CheckItem(ToolBar::tb_hideCode, hidecode);

  if (GetWorksheet()->GetTree()) {
    m_MenuBar->EnableItem(EventIDs::popid_divide_cell,
                          GetWorksheet()->GetActiveCell());
    m_MenuBar->EnableItem(EventIDs::popid_merge_cells,
                          GetWorksheet()->CanMergeSelection());
    m_MenuBar->EnableItem(wxID_PRINT, true);
  } else {
    m_MenuBar->EnableItem(EventIDs::popid_divide_cell, false);
    m_MenuBar->EnableItem(EventIDs::popid_merge_cells, false);
    m_MenuBar->EnableItem(wxID_PRINT, false);
  }
  double zf = GetConfiguration().GetZoomFactor();
  if (zf < Configuration::GetMaxZoomFactor())
    m_MenuBar->EnableItem(wxID_ZOOM_IN, true);
  else
    m_MenuBar->EnableItem(wxID_ZOOM_IN, false);
  if (zf > Configuration::GetMinZoomFactor())
    m_MenuBar->EnableItem(wxID_ZOOM_OUT, true);
  else
    m_MenuBar->EnableItem(wxID_ZOOM_OUT, false);
}

void wxMaxima::UpdateToolBar() {
  if((!GetWorksheet()) || (!GetWorksheet()->m_mainToolBar))
    return;

  GetWorksheet()->m_mainToolBar->CanUndo(GetWorksheet()->CanUndo());
  GetWorksheet()->m_mainToolBar->CanRedo(GetWorksheet()->CanRedo());
  GetWorksheet()->m_mainToolBar->CanCopy(GetWorksheet()->CanCopy());
  GetWorksheet()->m_mainToolBar->CanCut(GetWorksheet()->CanCut());
  GetWorksheet()->m_mainToolBar->CanSave((!m_session->m_fileSaved));
  GetWorksheet()->m_mainToolBar->CanPrint(GetWorksheet()->GetTree() != nullptr);
  GetWorksheet()->m_mainToolBar->CanEvalTillHere(
                                              (GetWorksheet()->GetTree() != nullptr) && (GetWorksheet()->CanPaste()) &&
                                              (GetWorksheet()->GetHCaret() != nullptr) &&
                                              ((m_session->m_client && m_session->m_client->IsConnected())));

  // On MSW it seems we cannot change an icon without side-effects that somehow
  // stop the animation => on this OS we have separate icons for the
  // animation start and stop. On the rest of the OSes we use one combined
  // start/stop button instead.
  if (GetWorksheet()->CanAnimate()) {
    const AnimationCell *animation =
      dynamic_cast<AnimationCell *>(GetWorksheet()->GetSelectionStart());
    if (animation->AnimationRunning())
      GetWorksheet()->m_mainToolBar->AnimationButtonState(ToolBar::Running);
    else
      GetWorksheet()->m_mainToolBar->AnimationButtonState(ToolBar::Stopped);
  } else
    GetWorksheet()->m_mainToolBar->AnimationButtonState(ToolBar::Inactive);

  bool follow = GetWorksheet()->ScrolledAwayFromEvaluation();
  switch (StatusMaximaBusy()) {
  case StatusBar::MaximaStatus::userinput:
    GetWorksheet()->m_mainToolBar->ShowUserInputBitmap();
    GetWorksheet()->m_mainToolBar->EnableTool(ToolBar::tb_interrupt, true);
    GetWorksheet()->m_mainToolBar->EnableTool(ToolBar::tb_follow, true);
    break;
  case StatusBar::MaximaStatus::waitingForAuth:
  case StatusBar::MaximaStatus::waitingForPrompt:
  case StatusBar::MaximaStatus::waiting:
  case StatusBar::MaximaStatus::maximaerror:
  case StatusBar::MaximaStatus::sending:
    GetWorksheet()->m_mainToolBar->ShowFollowBitmap();
    if (GetWorksheet()->GetWorkingGroup() == nullptr) {
      GetWorksheet()->m_mainToolBar->EnableTool(ToolBar::tb_interrupt, false);
      GetWorksheet()->m_mainToolBar->EnableTool(ToolBar::tb_follow, false);
    }
    break;
  case StatusBar::MaximaStatus::calculating:
  case StatusBar::MaximaStatus::transferring:
  case StatusBar::MaximaStatus::parsing:
    GetWorksheet()->m_mainToolBar->ShowFollowBitmap();
    GetWorksheet()->m_mainToolBar->EnableTool(ToolBar::tb_interrupt, true);
    GetWorksheet()->m_mainToolBar->EnableTool(ToolBar::tb_follow, follow);
    break;
  case StatusBar::MaximaStatus::wait_for_start:
  case StatusBar::MaximaStatus::disconnected:
  case StatusBar::MaximaStatus::debugging:
  case StatusBar::MaximaStatus::lispmode:
  case StatusBar::MaximaStatus::process_wont_start:
    GetWorksheet()->m_mainToolBar->ShowFollowBitmap();
    GetWorksheet()->m_mainToolBar->EnableTool(ToolBar::tb_interrupt, false);
    GetWorksheet()->m_mainToolBar->EnableTool(ToolBar::tb_follow, false);
    break;
  }
  const EditorCell *editor = GetWorksheet()->GetActiveCell();

  if (editor == nullptr) {
    const GroupCell *group = nullptr;
    if (GetWorksheet()->GetSelectionStart())
      group = GetWorksheet()->GetSelectionStart()->GetGroup();

    if (group != nullptr)
      editor = group->GetEditable();
  }

  bool canEvaluateNext = ((editor != nullptr) && (editor->GetTextStyle() == TS_CODE_DEFAULT));

  if (!canEvaluateNext) {
    if (GetWorksheet()->HCaretActive()) {
      const GroupCell *group = GetWorksheet()->GetHCaret();
      if (group == nullptr)
        group = GetWorksheet()->GetTree();
      else
        group = group->GetNext();
      while ((group != nullptr) &&
             (!((group->GetEditable() != nullptr) &&
                (group->GetEditable()->GetType() == MC_TYPE_INPUT)) &&
              (!GetWorksheet()->GetEvaluationQueue().IsLastInQueue(group))))
        group = group->GetNext();

      if (group != nullptr)
        canEvaluateNext = true;
    }
  }
  if (canEvaluateNext)
    GetWorksheet()->m_mainToolBar->CanEvalThisCell(true);
  else
    GetWorksheet()->m_mainToolBar->CanEvalThisCell(false);
  GetWorksheet()->m_mainToolBar->WorksheetEmpty(GetWorksheet()->GetTree() == nullptr);
  {
    TextFormat::Format activeFormats = TextFormat::None;
    for (const TextFormat::Format flag :
           {TextFormat::Bold, TextFormat::Italic, TextFormat::Underline,
            TextFormat::Strikethrough, TextFormat::Superscript, TextFormat::Subscript})
      if (GetWorksheet()->HasTextFormat(flag))
        activeFormats |= flag;
    GetWorksheet()->m_mainToolBar->TextFormatState(GetWorksheet()->CanFormatText(),
                                                   activeFormats);
  }

  //  GetWorksheet()->m_mainToolBar->EnableTool(ToolBar::tb_interrupt, false);
}

wxString wxMaxima::GetDefaultEntry() {
  if(!GetWorksheet())
    return wxEmptyString;
  if (GetWorksheet()->CanCopy()) {
    // A selected code cell stands for its input. Its text as a whole would
    // also contain its prompt and its output.
    const Cell *selectionStart = GetWorksheet()->GetSelectionStart();
    if (selectionStart && (selectionStart->GetType() == MC_TYPE_GROUP)) {
      const auto *group = static_cast<const GroupCell *>(selectionStart);
      if ((group->GetGroupType() == GC_TYPE_CODE) && group->GetEditable())
        return MaximaTokenizer::FirstStatement(group->GetEditable()->GetValue(),
                                               &GetConfiguration());
    }
    // Prose isn't code: a ";" in a text cell ends nothing.
    const EditorCell *activeCell = GetWorksheet()->GetActiveCell();
    if (activeCell && (activeCell->GetType() != MC_TYPE_INPUT))
      return GetWorksheet()->GetString().Trim().Trim(false);
    // The menu commands wrap this into a function call, which a statement's
    // ";" or "$" would end too early (GH #244).
    return MaximaTokenizer::FirstStatement(GetWorksheet()->GetString(),
                                           &GetConfiguration());
  }
  wxString retval;
  if (GetWorksheet()->GetActiveCell() != nullptr)
    return retval = GetWorksheet()->GetActiveCell()->GetWordUnderCaret();
  if (GetWorksheet()->IsSelected(MC_TYPE_DEFAULT))
    return GetWorksheet()->GetSelectionStart()->ToString();
  if (retval.IsEmpty())
    retval = "%";
  return retval;
}


void wxMaxima::OnUpdateTOCEvent(wxCommandEvent &WXUNUSED(event))
{
  m_scheduleUpdateToc = true;
}





long long wxMaxima::GetTotalCpuTime() {
#ifdef __WXMSW__
  FILETIME systemtime;
  GetSystemTimeAsFileTime(&systemtime);
  return (long long)systemtime.dwLowDateTime +
    ((long long)systemtime.dwHighDateTime << 32);
#else
  // As on MS Windows: the time that has passed
  const long ticksPerSecond = sysconf(_SC_CLK_TCK);
  if (ticksPerSecond <= 0)
    return -1;
  const std::chrono::duration<double> now =
    std::chrono::steady_clock::now().time_since_epoch();
  return static_cast<long long>(now.count() * ticksPerSecond);
#endif
}

long long wxMaxima::GetMaximaCpuTime() {
#ifdef __WXMSW__
  HANDLE maximaHandle =
    OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, false, m_session->m_pid);
  if (maximaHandle != nullptr) {
    FILETIME creationTime, exitTime, kernelTime, userTime;
    const bool gotTimes = GetProcessTimes(maximaHandle, &creationTime, &exitTime,
                                          &kernelTime, &userTime);
    // Closed on both paths: a failing GetProcessTimes() used to leak it.
    CloseHandle(maximaHandle);
    if (gotTimes)
      return (long long)kernelTime.dwLowDateTime + userTime.dwLowDateTime +
        (1LL << 32) *
        ((long long)kernelTime.dwHighDateTime + userTime.dwHighDateTime);
  }
#endif
  long long maximaJiffies = 0;
  bool foundAny = false;

  wxDir dir(wxS("/proc"));
  if (dir.IsOpened()) {
    wxString filename;
    bool cont = dir.GetFirst(&filename, wxEmptyString, wxDIR_DIRS);
    while (cont) {
      long pid;
      if (filename.ToLong(&pid)) {
        wxString statFileName = wxString::Format(wxS("/proc/%li/stat"), pid);
        wxFileInputStream input(statFileName);
        if (input.IsOk()) {
          wxTextInputStream text(input, wxS('\t'), wxConvAuto(wxFONTENCODING_UTF8));
          wxString line = text.ReadLine();
          // A line we can't parse belongs to no process we know of.
          const auto stat = wxm::ParseProcStat(line);
          if (stat && ((pid == m_session->m_pid) || (stat->processGroup == m_session->m_pid) ||
                       (stat->parentPid == m_session->m_pid))) {
            foundAny = true;
            maximaJiffies += stat->cpuTicks;
          }
        }
      }
      cont = dir.GetNext(&filename);
    }
  }

  return foundAny ? maximaJiffies : -1;
}

double wxMaxima::GetMaximaCPUPercentage() {
  const long long CpuJiffies = GetTotalCpuTime();
  if (CpuJiffies < 0)
    return -1;

  // If no time has passed since the last call to this function the number of
  // CPU cycles per timespan is infinite - and this function will cause an error
  // if we don't abort it now.
  if (CpuJiffies == m_session->m_cpuTotalJiffies_old)
    return -1;

  if (CpuJiffies <= m_session->m_cpuTotalJiffies_old) {
    m_session->m_cpuTotalJiffies_old = CpuJiffies;
    return -1;
  }

  const long long maximaJiffies = GetMaximaCpuTime();
  if (maximaJiffies < 0)
    return -1;

  // Nothing to compare with yet, or Maxima has been restarted since then
  const bool comparable =
    (m_session->m_cpuTotalJiffies_old > 0) && (maximaJiffies >= m_session->m_maximaJiffies_old);
  const double retval = comparable
    ? static_cast<double>(maximaJiffies - m_session->m_maximaJiffies_old) /
        static_cast<double>(CpuJiffies - m_session->m_cpuTotalJiffies_old) * 100 /
        // The status bar calls it a share of all CPUs
        std::max(wxThread::GetCPUCount(), 1)
    : -1;

  m_session->m_maximaJiffies_old = maximaJiffies;
  m_session->m_cpuTotalJiffies_old = CpuJiffies;
  return retval;
}

void wxMaxima::OnMaximaStdoutPoll() {
  m_session->m_responseReader->ReadStdErr();

  if (m_session->m_maximaProcess != nullptr) {
    // The atexit() of maxima informs us if the process dies. But it sometimes
    // doesn't do so if it dies due to an out of memory => Periodically check
    // if it really lives.
    if (!wxProcess::Exists(m_session->m_maximaProcess->GetPid())) {
//        OnMaximaClose();
    }

    double cpuPercentage = GetMaximaCPUPercentage();
    m_statusBar->SetMaximaCPUPercentage(cpuPercentage);

    // Keep polling while sbcl is stopped in LDB: it uses ~0 CPU waiting on
    // stdin, so without m_inLDB the poll would stop and we would miss LDB's
    // prompt and command output.
    if ((m_session->m_maximaProcess != nullptr) && (m_session->m_pid > 0) &&
        ((cpuPercentage > 0) || (m_session->m_maximaBusy) || (m_session->m_inLDB)))
      m_session->m_maximaStdoutPollTimer.StartOnce(MAXIMAPOLLMSECS);
  }
}

void wxMaxima::OnMaximaConnectWatchdog() {
  bool connected = m_session->m_client && m_session->m_client->IsConnected();
  bool processAlive =
    (m_session->m_maximaProcess != nullptr) && (m_session->m_pid > 0) && wxProcess::Exists(m_session->m_pid);
  if ((!connected) && processAlive && (!m_session->m_maximaConnectWatchdogWarningShown)) {
    m_session->m_maximaConnectWatchdogWarningShown = true;
    wxLogMessage(_("Maxima's process is running, but hasn't connected "
                   "back to wxMaxima within 5 seconds."));
    wxString command = GetCommand(false);
    // Deferred: this timer can fire while a restart triggered from within
    // another event handler is still in flight; no modal dialogs directly
    // inside event handlers (see the similar CallAfter()s in
    // MaximaProcessManager.cpp/StartMaxima()).
    CallAfter([command = std::move(command)] {
#if defined(__WXOSX__)
      LoggingMessageBox(
        wxString::Format(
          _("Maxima has started, but hasn't connected to wxMaxima yet.\n"
            "\n"
            "On macOS this can happen if Gatekeeper has quarantined the "
            "Maxima binary -- common if it wasn't installed via a signed "
            "installer (e.g. via Homebrew): the process starts, but "
            "macOS silently prevents it from actually running instead "
            "of showing a security prompt, since a background process "
            "spawned by wxMaxima can never answer one.\n"
            "\n"
            "Try running Maxima once directly from a Terminal:\n"
            "\n"
            "%s\n"
            "\n"
            "If macOS shows a security prompt there, allow it. "
            "Otherwise you can remove the quarantine flag directly "
            "with:\n"
            "\n"
            "xattr -d com.apple.quarantine %s\n"
            "\n"
            "Then restart wxMaxima. wxMaxima will keep waiting and "
            "periodically retry in the meantime."),
          command, command),
        _("Maxima isn't connecting"), wxOK | wxICON_INFORMATION);
#else
      LoggingMessageBox(
        wxString::Format(
          _("Maxima has started, but hasn't connected to wxMaxima "
            "within 5 seconds.\n"
            "\n"
            "wxMaxima will keep waiting and periodically retry. If this "
            "doesn't resolve itself, check the debug messages sidebar "
            "(View > Show Debug Messages) for more detail, or check "
            "whether an antivirus or firewall program is blocking the "
            "connection -- wxMaxima and Maxima talk to each other over a "
            "local (loopback) network socket on this same machine, but "
            "some overeager security software blocks that kind of "
            "inter-process communication too, not just traffic that "
            "actually leaves the computer.\n"
            "\n"
            "Command: %s"),
          command),
        _("Maxima isn't connecting"), wxOK | wxICON_INFORMATION);
#endif
    });
  }
}

void wxMaxima::OnAutoSaveTimer() {
  if ((!GetWorksheet()->KeyboardInactiveTimer().IsRunning()) &&
      (!m_session->m_autoSaveTimer.IsRunning())) {
    m_fileIO.AutoSave();
    StartAutoSaveTimer();
  }
}




void wxMaxima::OnFind(wxFindDialogEvent &event) {
  if(!GetWorksheet())
    return;
  wxLogMessage(_("A find event, %s"), event.GetFindString());
  if(FindReplacePane *findPane = GetWorksheet()->GetActiveFindPane())
    {
      if(!findPane->GetRegexSearch())
        {
          if (!GetWorksheet()->FindNext(event.GetFindString(),
                                     event.GetFlags() & wxFR_DOWN,
                                     !(event.GetFlags() & wxFR_MATCHCASE),
                                     !!(event.GetFlags() & FindReplacePane::wxFR_SEARCH_IN_INPUT),
                                     !!(event.GetFlags() & FindReplacePane::wxFR_SEARCH_IN_OUTPUT)
                                     ))
            LoggingMessageBox(_("No matches found!"));
        }
      else
        {
          if (!GetWorksheet()->FindNext_Regex(event.GetFindString(),
                                           !!(event.GetFlags() & wxFR_DOWN),
                                           !!(event.GetFlags() & FindReplacePane::wxFR_SEARCH_IN_INPUT),
                                           !!(event.GetFlags() & FindReplacePane::wxFR_SEARCH_IN_OUTPUT)))
            LoggingMessageBox(_("No matches found!"));
        }
      CallAfter([this]{GetWorksheet()->FocusFindDialogue();});
    }
  event.Skip();
}

void wxMaxima::OnReplace(wxFindDialogEvent &event) {
  event.Skip();
  if(!GetWorksheet())
    return;
  // Nothing to replace with if the find dialog or pane is gone in the
  // meantime: the event is queued.
  FindReplacePane *findPane = GetWorksheet()->GetActiveFindPane();
  if (!findPane)
    return;
  if(!findPane->GetRegexSearch())
    {
      GetWorksheet()->Replace(event.GetFindString(), event.GetReplaceString(),
                           !(event.GetFlags() & wxFR_MATCHCASE));

      if (!GetWorksheet()->FindNext(event.GetFindString(),
                                 event.GetFlags() & wxFR_DOWN,
                                 !(event.GetFlags() & wxFR_MATCHCASE),
                                 !!(event.GetFlags() & FindReplacePane::wxFR_SEARCH_IN_INPUT),
                                 !!(event.GetFlags() & FindReplacePane::wxFR_SEARCH_IN_OUTPUT)))
        LoggingMessageBox(_("No matches found!"));
      else
        GetWorksheet()->UpdateTableOfContents();
    }
  else
    {
      GetWorksheet()->Replace_RegEx(event.GetFindString(), event.GetReplaceString());

      if (!GetWorksheet()->FindNext_Regex(event.GetFindString(),
                                       event.GetFlags() & wxFR_DOWN,
                                       !!(event.GetFlags() & FindReplacePane::wxFR_SEARCH_IN_INPUT),
                                       !!(event.GetFlags() & FindReplacePane::wxFR_SEARCH_IN_OUTPUT)))
        LoggingMessageBox(_("No matches found!"));
      else
        GetWorksheet()->UpdateTableOfContents();
    }
    CallAfter([this]{GetWorksheet()->FocusFindDialogue();});
}

void wxMaxima::OnReplaceAll(wxFindDialogEvent &event) {
  event.Skip();
  if(!GetWorksheet())
    return;
  FindReplacePane *findPane = GetWorksheet()->GetActiveFindPane();
  if (!findPane)
    return;
  long count;

  if(!findPane->GetRegexSearch())
    {
      count =
        GetWorksheet()->ReplaceAll(event.GetFindString(), event.GetReplaceString(),
                                !(event.GetFlags() & wxFR_MATCHCASE),
                                !!(event.GetFlags() & FindReplacePane::wxFR_SEARCH_IN_INPUT),
                                !!(event.GetFlags() & FindReplacePane::wxFR_SEARCH_IN_OUTPUT));
    }
  else
    count =
      GetWorksheet()->ReplaceAll_RegEx(event.GetFindString(), event.GetReplaceString(),
                                   !!(event.GetFlags() & FindReplacePane::wxFR_SEARCH_IN_INPUT),
                                   !!(event.GetFlags() & FindReplacePane::wxFR_SEARCH_IN_OUTPUT));
  LoggingMessageBox(wxString::Format(_("Replaced %li occurrences."), count));
  if (count > 0)
    GetWorksheet()->UpdateTableOfContents();
}

void wxMaxima::OnSymbolAdd(wxCommandEvent &event) {
  if(m_symbolsSidebar == nullptr)
    return;
  event.Skip();
  auto symbols = wxm::SplitIntoSymbols(GetConfiguration().SymbolPaneAdditionalChars());
  symbols.emplace_back(wxUniChar(event.GetId()));
  GetConfiguration().SymbolPaneAdditionalChars(wxm::JoinSymbols(symbols));
  m_symbolsSidebar->UpdateUserSymbols();
}






void wxMaxima::AddDrawParameter(wxString cmd, int dimensionsOfNewDrawCommand) {
  if (!m_drawPane)
    return;
  if(!GetWorksheet())
    return;

  int dimensions = 0;
  dimensions = m_drawPane->GetDimensions();

  if (dimensions < 2) {
    if (dimensionsOfNewDrawCommand < 3)
      cmd = wxS("wxdraw2d(\n    ") + cmd + wxS("\n)$");
    else
      cmd = wxS("wxdraw3d(\n    ") + cmd + wxS("\n)$");
    GetWorksheet()->OpenHCaret(cmd);
    GetWorksheet()->GetActiveCell()->SetCaretPosition(
                                                   GetWorksheet()->GetActiveCell()->GetCaretPosition() - 3);
  } else {
    if (GetWorksheet()->GetActiveCell()) {
      GetWorksheet()->GetActiveCell()->AddDrawParameter(std::move(cmd));
      GetWorksheet()->RequestRecalculation(GetWorksheet()->GetActiveCell()->GetGroup());
      GetWorksheet()->RequestRedraw();
    }
  }
  CallAfter([this]{GetWorksheet()->SetFocus();});
}








void wxMaxima::CommandWiz(
                          const wxString &title, const wxString &description,
                          const wxString &description_tooltip, const wxString &commandRule,
                          const wxString& label1, const wxString& defaultval1, const wxString& tooltip1, const wxString& label2,
                          const wxString& defaultval2, const wxString& tooltip2, const wxString& label3,
                          const wxString& defaultval3, const wxString& tooltip3, const wxString& label4,
                          const wxString& defaultval4, const wxString& tooltip4, const wxString& label5,
                          const wxString& defaultval5, const wxString& tooltip5, const wxString& label6,
                          const wxString& defaultval6, const wxString& tooltip6, const wxString& label7,
                          const wxString& defaultval7, const wxString& tooltip7, const wxString& label8,
                          const wxString& defaultval8, const wxString& tooltip8, const wxString& label9,
                          const wxString& defaultval9, const wxString& tooltip9, const wxString& label10,
                          const wxString& defaultval10, const wxString& tooltip10) {
  m_wizard->NewWizard(
                      description, description_tooltip,
                      commandRule, label1, defaultval1,
                      tooltip1, label2, defaultval2,
                      tooltip2, label3, defaultval3,
                      tooltip3, label4, defaultval4,
                      tooltip4, label5, defaultval5,
                      tooltip5, label6, defaultval6,
                      tooltip6, label7, defaultval7,
                      tooltip7, label8, defaultval8,
                      tooltip8, label9, defaultval9,
                      tooltip9, label10, defaultval10,
                      tooltip10);
  ShowWizardPane(title);
}

void wxMaxima::CommandWiz(const wxm::WizardSpec &spec,
                          const wxString &selection) {
  // GenWizPanel has exactly 10 fields; test_WizardCatalog makes sure no
  // wizard asks for more.
  std::array<wxString, 10> label, value, tooltip;
  const auto fields = wxm::FieldsWithSelection(spec, selection);
  for (std::size_t i = 0; (i < fields.size()) && (i < label.size()); i++) {
    label[i] = fields[i].label;
    value[i] = fields[i].defaultValue;
    tooltip[i] = fields[i].tooltip;
  }
  CommandWiz(spec.title, spec.description, spec.descriptionTooltip, spec.rule,
             label[0], value[0], tooltip[0], label[1], value[1], tooltip[1],
             label[2], value[2], tooltip[2], label[3], value[3], tooltip[3],
             label[4], value[4], tooltip[4], label[5], value[5], tooltip[5],
             label[6], value[6], tooltip[6], label[7], value[7], tooltip[7],
             label[8], value[8], tooltip[8], label[9], value[9], tooltip[9]);
}

void wxMaxima::OnWizardAbort(wxCommandEvent &WXUNUSED(event)) {
  HideWizardPane();
  BTextCtrl::ForgetLastActive();
}

void wxMaxima::OnWizardOK(wxCommandEvent &event) {
  OnWizardInsert(event);
  OnWizardAbort(event);
  BTextCtrl::ForgetLastActive();
}

void wxMaxima::OnWizardHelpButton(wxCommandEvent &event) {
  ShowHelp(m_wizard->GetHelpKeyword(event.GetId()));
}

void wxMaxima::OnWizardInsert(wxCommandEvent &WXUNUSED(event)) {
  MenuCommand(m_wizard->GetOutput());
  BTextCtrl::ForgetLastActive();
}


#ifdef __WXMSW__
void wxMaxima::RegisterWxmxDiffTool() {
  // The one program that reliably knows where wxMaxima.exe is -- no matter where
  // the user installed it, and Windows has no package manager to ask -- is
  // wxMaxima itself. So register our own path with the Tortoise clients rather
  // than making them discover it.
  const wxString exe = wxStandardPaths::Get().GetExecutablePath();
  // TortoiseSVN/TortoiseGit substitute %base and %mine with the two revisions of
  // the file (and %bname/%yname with the tab captions); --diff is wxMaxima's
  // side-by-side comparison mode.
  const wxString command =
    wxS("\"") + exe + wxS("\" --diff \"%base\" \"%mine\"");

  // Both clients keep their per-extension external diff tools as string VALUES
  // (named by the extension) under a "DiffTools" key in HKEY_CURRENT_USER, so no
  // administrator rights are needed.
  const wxString products[] = {wxS("TortoiseSVN"), wxS("TortoiseGit")};
  wxString done, failed;
  for (const wxString &product : products) {
    wxRegKey key(wxRegKey::HKCU,
                 wxS("Software\\") + product + wxS("\\DiffTools"));
    if (key.Create(/*bOkIfExists=*/true) && key.SetValue(wxS(".wxmx"), command))
      done += wxS("\n    • ") + product;
    else
      failed += wxS("\n    • ") + product;
  }

  wxString message;
  if (!done.IsEmpty())
    message += wxString::Format(
      _("wxMaxima is now the .wxmx diff tool for:%s\n\nOpen a .wxmx file's "
        "\"Diff\" in TortoiseSVN/TortoiseGit to compare it side by side."),
      done);
  if (!failed.IsEmpty())
    message += wxString::Format(
      _("%sCould not write the setting for:%s\n(Is the client installed?)"),
      done.IsEmpty() ? wxString() : wxString(wxS("\n\n")), failed);

  LoggingMessageBox(message, _("Tortoise diff tool"),
                    wxOK | (failed.IsEmpty() ? wxICON_INFORMATION : wxICON_WARNING));
}

void wxMaxima::RepairFileAssociations() {
  // After a wxMaxima update the file association frequently still points at the
  // *old* install: ".wxmx"/".wxm"/".mac" map to a stable ProgID ("wxmaxima.exe")
  // whose shell\open\command holds an absolute path the update did not refresh,
  // so Windows "forgets" the program. The running wxMaxima is the authority on
  // its own location, so it re-points that command at itself -- per-user
  // (HKCU\Software\Classes, no admin), which shadows the stale machine entry.
  const wxString exe = wxStandardPaths::Get().GetExecutablePath();
  if (exe.IsEmpty())
    return;
  const wxString progId = wxS("wxmaxima.exe"); // the long-standing wxMaxima ProgID
  const wxString wantCommand = wxS("\"") + exe + wxS("\" \"%1\"");

  // 1. Re-point our ProgID's open command at the running executable -- but only
  //    write when it is actually stale, to avoid needless registry churn.
  {
    wxRegKey cmd(wxRegKey::HKCU,
                 wxS("Software\\Classes\\") + progId + wxS("\\shell\\open\\command"));
    wxString current;
    const bool haveCurrent =
      cmd.Exists() && cmd.QueryValue(wxEmptyString, current);
    if ((!haveCurrent || (current != wantCommand)) && cmd.Create(true)) {
      cmd.SetValue(wxEmptyString, wantCommand);
      wxLogMessage(_("Re-pointed the .wxmx file association at %s"), exe);
    }
  }

  // 2. Make each extension resolve to our ProgID -- but never hijack one the
  //    user deliberately gave to another program: only claim it when it is unset
  //    or already ours. (A per-user "UserChoice" default, which we must not
  //    touch, still wins over this, so this is a safe fallback.)
  const wxString exts[] = {wxS(".wxmx"), wxS(".wxm"), wxS(".mac")};
  for (const wxString &ext : exts) {
    wxRegKey extKey(wxRegKey::HKCU, wxS("Software\\Classes\\") + ext);
    wxString current;
    const bool claimedByOther =
      extKey.Exists() && extKey.QueryValue(wxEmptyString, current) &&
      !current.IsEmpty() && (current != progId);
    if (!claimedByOther && extKey.Create(true))
      extKey.SetValue(wxEmptyString, progId);

    // Always offer wxMaxima in the "Open with" list, even when we did not claim
    // the default (value name = ProgID, empty data, as Windows expects here).
    wxRegKey openWith(wxRegKey::HKCU,
                      wxS("Software\\Classes\\") + ext + wxS("\\OpenWithProgids"));
    if (openWith.Create(true))
      openWith.SetValue(progId, wxEmptyString);
  }
}
#endif



bool wxMaxima::SaveOnClose() {
  if (!SaveNecessary()) {
    return true;
  }

  // If the document is kept saved (autosave writes the file itself, not a
  // temp file) and it already has a name we just save it, silently, as an
  // autosave would. An untitled document must not get here, though: for it
  // SaveFile() opens a "Save As" dialog, which would pop up before the
  // question whether to save at all - and cancelling it then led to that
  // question being asked anyway (#1737).
  if ((!GetConfiguration().AutoSaveAsTempFile()) &&
      (!GetWorksheet()->GetCurrentFile().IsEmpty()) &&
      m_fileIO.SaveFile())
    return true;

  int close = SaveDocumentP();

  if (close == wxID_CANCEL)
    return false;
  if (close != wxID_YES)
    return true;

  // The user wants the changes saved. For an untitled document this is where
  // the "Save As" dialog comes up; cancelling it cancels closing the window.
  const bool untitled = GetWorksheet()->GetCurrentFile().IsEmpty();
  if (m_fileIO.SaveFile())
    return true;
  // A named file that could not be written: offer to save it elsewhere.
  if (!untitled && m_fileIO.SaveFile(true))
    return true;
  return false;
}

void wxMaxima::OnClose(wxCloseEvent &event) {
  // Every tab may hold changes: ask about each, showing it while asking.
  for (auto *session : Sessions()) {
    {
      SessionScope scope(*this, *session);
      if (!SaveNecessary())
        continue;
    }
    if (SessionCount() > 1)
      SelectSession(*session);
    SessionScope scope(*this, *session);
    if (!SaveOnClose() && event.CanVeto()) {
      event.Veto();
      return;
    }
  }
  wxConfig::Get()->Write(wxS("lastPath"), m_lastPath);
  // The next file of a batch run gets its window now, while this one still
  // exists: once the last window is deleted, the program ends. Not if the
  // system is ending the session: this handler gets those events, too.
  EndBatchJob(event.GetEventType() == wxEVT_CLOSE_WINDOW);
  Destroy();
}



WorksheetSession &wxMaxima::NewTab(bool startMaxima) {
  WorksheetSession &session = AddSession();
  {
    SessionScope scope(*this, session);
    InitSession();
    // Nothing in it yet that would need saving.
    GetWorksheet()->SetSaved(true);
    session.m_startMaximaOnFirstEvaluation = !startMaxima;
    if (!session.m_processManager->StartMaxima())
      StatusText(_("Starting Maxima process failed"));
  }
  SelectSession(session);
  FocusWorksheet();
  return session;
}

bool wxMaxima::CurrentTabIsUnused() {
  return GetWorksheet() && GetWorksheet()->GetCurrentFile().IsEmpty() &&
    !SaveNecessary() && GetWorksheet()->GetEvaluationQueue().Empty() &&
    !m_session->m_hasEvaluatedCells;
}

bool wxMaxima::OpenInTab(const wxString &file, bool startMaxima) {
  // A new tab's Maxima waits for the file: started before it, it would run
  // in the wrong directory, and opening the file would replace it.
  if (!CurrentTabIsUnused())
    NewTab(false);
  m_session->m_startMaximaOnFirstEvaluation = !startMaxima;
  const bool opened = m_fileIO.OpenFile(file);
  // Opening a worksheet starts Maxima in the file's directory; a package
  // only sends a command, which needs one running.
  if (startMaxima && !m_session->m_maximaProcess &&
      !m_session->m_processManager->StartMaxima())
    StatusText(_("Starting Maxima process failed"));
  return opened;
}

bool wxMaxima::OpenDocument(const wxString &file) {
  if (GetConfiguration().TabbedWorksheets() || CurrentTabIsUnused())
    return OpenInTab(file);
  MyApp::NewWindow(file);
  return true;
}

void wxMaxima::OpenFilesInTabs(const std::vector<wxString> &files) {
  for (std::size_t i = 0; i < files.size(); ++i) {
    // Only the last file opened, the tab that ends up in front, gets its
    // Maxima right away; the others wait until they evaluate something
    // (GH #2883).
    const bool last = (i + 1 == files.size());
    OpenInTab(files[i], last);
  }
}

bool wxMaxima::CloseTab(WorksheetSession &session) {
  if (SessionCount() <= 1)
    return Close();
  if (!IsFrontSession(session))
    SelectSession(session);
  {
    SessionScope scope(*this, session);
    if (!SaveOnClose())
      return false;
    if (Worksheet *worksheet = GetWorksheet())
      worksheet->CloseAutoCompletePopup();
    // As when a window closes: the autosave copy of a saved document isn't
    // needed any more, but that of one whose changes the user chose not to
    // save stays, for File > Recover unsaved.
    if (m_session->m_fileSaved)
      RemoveTempAutosavefile();
    StopSessionProcesses();
    UnbindSession(session);
  }
  RemoveSession(session);
  return true;
}

void wxMaxima::MoveTabToNewWindow(WorksheetSession &session, const wxPoint &position) {
  if (SessionCount() < 2)
    return;
  if (Worksheet *worksheet = session.GetWorksheet())
    worksheet->CloseAutoCompletePopup();
  UnbindSession(session);
  // The proxy the session has used so far lives until the new window has
  // given the session its own (wxMaximaFrame::AdoptSession()), which takes
  // over what the old one remembers of the tab.
  SessionTab tab = ReleaseSession(session);
  if (!tab.session)
    return;
  // Like a window for several files: its own empty first tab, no Maxima for
  // that (the moved session keeps the one it has), replaced right away.
  auto *frame = new wxMaxima(nullptr, wxID_ANY, _("wxMaxima"), wxEmptyString,
                             wxEmptyString, position, GetSize(), false);
  frame->Show(true);
  frame->AdoptMovedSession(std::move(tab));
}

void wxMaxima::AdoptMovedSession(SessionTab released, bool replaceBlank) {
  WorksheetSession &blank = FrontSession();
  WorksheetSession &moved = AdoptSession(std::move(released));
  AttachSession(moved);
  SelectSession(moved);
  if (replaceBlank)
    CloseTab(blank);
  {
    SessionScope scope(*this, moved);
    if (GetWorksheet())
      ResetTitle(GetWorksheet()->IsSaved(), true);
  }
  FrontSessionChanged();
}

bool wxMaxima::m_tabDropHandled = false;

void wxMaxima::TakeTabFrom(wxMaxima &source, WorksheetSession &session) {
  if (&source == this)
    return;
  // A window always has a worksheet: the source gets an empty one first if
  // this is its last, and then closes.
  const bool lastTab = (source.SessionCount() < 2);
  if (lastTab)
    source.NewTab(false);
  if (Worksheet *worksheet = session.GetWorksheet())
    worksheet->CloseAutoCompletePopup();
  source.UnbindSession(session);
  SessionTab tab = source.ReleaseSession(session);
  if (!tab.session)
    return;
  AdoptMovedSession(std::move(tab), false);
  Raise();
  if (lastTab)
    source.CallAfter([&source] {source.Close();});
}

bool wxMaxima::TabDropped(const wxString &payload) {
  const auto named = wxm::SessionFromTabDragPayload(payload, wxGetProcessId());
  if (!named)
    return false;
  // The address is only a name: the session is looked up among the tabs.
  for (auto *frame : m_frames) {
    auto *window = dynamic_cast<wxMaxima *>(frame);
    if (!window)
      continue;
    for (auto *session : window->Sessions())
      if (reinterpret_cast<std::uintptr_t>(session) == *named) {
        m_tabDropHandled = true;
        if (window != this)
          // After the drag has ended: the source is still in DoDragDrop().
          CallAfter([this, window, session] {
            for (auto *frame2 : m_frames)
              if (frame2 == window)
                for (auto *s : window->Sessions())
                  if (s == session) {
                    TakeTabFrom(*window, *session);
                    return;
                  }
          });
        return true;
      }
  }
  return false;
}

void wxMaxima::DragTabOut(WorksheetSession &session, wxWindow *tabCtrl) {
  // End wxAuiNotebook's own drag first: it holds the mouse, and it would
  // otherwise still think the tab is being dragged once ours is over.
  // Its tab bar cancels the drag on losing the mouse (CANCEL_DRAG).
  if (tabCtrl) {
    if (tabCtrl->HasCapture())
      tabCtrl->ReleaseMouse();
    wxMouseCaptureLostEvent lost(tabCtrl->GetId());
    lost.SetEventObject(tabCtrl);
    tabCtrl->GetEventHandler()->ProcessEvent(lost);
  }
  // The string has to outlive the buffer: utf8_str() of a temporary can
  // point into it (it did here: the payload arrived as freed memory).
  const wxString payloadText = wxm::TabDragPayload(wxGetProcessId(), &session);
  const wxScopedCharBuffer payload = payloadText.utf8_str();
  wxCustomDataObject data{wxDataFormat(wxm::TabDragFormatName())};
  data.SetData(payload.length(), payload.data());
  wxDropSource source(data, this);
  m_tabDropHandled = false;
  const wxDragResult result = source.DoDragDrop(wxDrag_DefaultMove);
  // wxGTK reports a drop where nothing takes it as wxDragCancel, like an
  // Escape (the "drag-failed" reason isn't passed on), so Escape is told
  // apart by the key still being down: GTK ends the drag on its press.
  if (m_tabDropHandled || (result == wxDragError) ||
      ((result == wxDragCancel) && wxGetKeyState(WXK_ESCAPE)))
    return;
  // Dropped where nothing takes a tab: a window of its own, as in browsers.
  WorksheetSession *dragged = &session;
  const wxPoint dropped = wxGetMousePosition();
  CallAfter([this, dragged, dropped] {
    for (auto *s : Sessions())
      if (s == dragged)
        MoveTabToNewWindow(*dragged, dropped);
  });
}

void wxMaxima::FrontSessionChanged() {
  wxMaximaFrame::FrontSessionChanged();
  if (!GetWorksheet())
    return;
  ResetTitle(GetWorksheet()->IsSaved(), true);
  UpdateMenus();
  UpdateToolBar();
  m_scheduleUpdateToc = true;
  m_oldFindString.Clear();
  GetWorksheet()->RequestRedraw();
  FocusWorksheet();
}

void wxMaxima::OnRecentDocument(wxCommandEvent &event) {
  GetWorksheet()->CloseAutoCompletePopup();

  wxString file = m_recentDocuments.Get(event.GetId() - EventIDs::menu_recent_document_0);

  // Into a tab (or window) of its own unless the worksheet in front is
  // still empty.
  if (wxFileExists(file))
    OpenDocument(file);
  else {
    LoggingMessageBox(_("File you tried to open does not exist."),
                      _("File not found"), wxOK);
  }
}

void wxMaxima::OnRecentPackage(wxCommandEvent &event) {
  GetWorksheet()->CloseAutoCompletePopup();

  wxString file = m_recentPackages.Get(event.GetId() - EventIDs::menu_recent_package_0);
#ifdef __WXMSW__
  file.Replace(wxS("\\"), wxS("/"));
#endif
  MenuCommand(wxS("load(") + wxm::MaximaStringLiteral(file) + wxS(")$"));
}

void wxMaxima::OnUnsavedDocument(wxCommandEvent &event) {
  GetWorksheet()->CloseAutoCompletePopup();

  wxString file =
    GetWorksheet()->UnsavedDocuments().Get(event.GetId() - EventIDs::menu_unsaved_document_0);

  if (file.IsEmpty())
    return;

  if (SaveNecessary() && ((file.Lower().EndsWith(wxS(".wxmx"))) ||
                          (file.Lower().EndsWith(wxS(".wxm"))))) {
    int close = SaveDocumentP();

    if (close == wxID_CANCEL)
      return;

    if (close == wxID_YES) {
      if (!m_fileIO.SaveFile())
        return;
    }
  }

  if (wxFileExists(file)) {
    m_fileIO.OpenWXMXFile(file, GetWorksheet(), true);
    m_session->m_tempfileName = std::move(file);
    GetWorksheet()->SetCurrentFile(wxEmptyString);
    GetWorksheet()->SetSaved(false);
  } else
    LoggingMessageBox(_("File you tried to open does not exist."),
                      _("File not found"), wxOK);
}

bool wxMaxima::SaveNecessary() {
  // No need to save an empty document
  if ((!GetWorksheet()) || (GetWorksheet()->GetTree() == nullptr))
    return false;

  // No need to save a document only consisting of a prompt
  if (GetWorksheet()->GetTree()->Empty())
    return false;

  if (GetWorksheet()->GetCurrentFile().IsEmpty())
    return true;

  return !m_session->m_fileSaved;
}


void wxMaxima::VarAddAllEvent(wxCommandEvent &WXUNUSED(event)) {
  wxString command = "\n:lisp-quiet (wx-add-all-variables)\n";
  if ((!GetWorksheet()->GetEvaluationQueue().Empty()) || (m_session->m_maximaBusy) ||
      (GetWorksheet()->QuestionPending()))
    m_session->m_configCommands += command;
  else
    m_session->m_evaluator->SendMaxima(std::move(command));
}

void wxMaxima::VarReadEvent(wxCommandEvent &WXUNUSED(event)) {
  if(m_variablesPane)
    m_session->m_varNamesToQuery = m_variablesPane->GetEscapedVarnames();
  m_session->m_evaluator->QueryVariableValue();
}

//! Handle the evaluation event
//
// User tried to evaluate, find out what is the case
// Normally just add the respective groupcells to evaluationqueue
// If there is a special case - eg sending from output section
// of the working group, handle it carefully.

wxString wxMaxima::GetUnmatchedParenthesisState(wxString text, std::size_t &index) {
  text.Trim(false);
  if (text.EndsWith(wxS("\\")))
    return (_("Cell ends in a backslash"));
  text.Trim(true);
  if (text.IsEmpty())
    return (wxEmptyString);
  if (text.EndsWith(wxS("?")))
    return (_("Last non-whitespace is a question mark"));

  index = 0;
  bool endingNeeded = true;
  wxChar lastnonWhitespace;
  wxChar lastnonWhitespace_Next = wxS(' ');
  std::list<wxChar> delimiters;

  for (auto const &tok : MaximaTokenizer(text, &GetConfiguration()).PopTokens()) {
    auto &itemText = tok.GetText();
    const TextStyle itemStyle = tok.GetTextStyle();
    index += itemText.Length();

    lastnonWhitespace = lastnonWhitespace_Next;

    // Handle comments
    if (itemStyle == TS_CODE_COMMENT) {
      if (!itemText.EndsWith("*/"))
        return (_("Unterminated comment."));
      continue;
    }

    wxChar firstC = itemText.at(0);
    wxChar lastC = itemText.Last();

    // Remember the last non-whitespace character that isn't part
    // of a comment.
    if ((firstC != ' ') && (firstC != '\t') && (firstC != '\r') &&
        (firstC != '\n'))
      lastnonWhitespace_Next = lastC;

    // Handle opening parenthesis
    if (itemText == "(") {
      delimiters.push_back(wxS(')'));
      continue;
    }
    if (itemText == "[") {
      delimiters.push_back(wxS(']'));
      continue;
    }
    if (itemText == "{") {
      delimiters.push_back(wxS('}'));
      continue;
    }

    // Handle closing parenthesis
    if ((itemText == ')') || (itemText == ']') || (itemText == '}')) {
      endingNeeded = true;
      if (delimiters.empty())
        return (_("Mismatched parenthesis"));
      if (firstC != delimiters.back())
        return (_("Mismatched parenthesis"));
      delimiters.pop_back();
      if (lastnonWhitespace == wxS(','))
        return (_("Comma directly followed by a closing parenthesis"));
      continue;
    }

    if (itemStyle == TS_CODE_STRING) {
      endingNeeded = true;
      if (!itemText.EndsWith("\""))
        return (_("Unterminated string."));
      continue;
    }

    if (itemStyle == TS_CODE_ENDOFLINE) {
      if (!delimiters.empty())
        return _("Un-closed parenthesis on encountering ; or $");
      endingNeeded = false;
      continue;
    }

    if (itemStyle == TS_CODE_LISP) {
      endingNeeded = false;
      continue;
    }
  }

  if (!delimiters.empty())
    return _("Un-closed parenthesis");

  if ((endingNeeded) && (!GetConfiguration().InLispMode()))
    return _("No dollar ($) or semicolon (;) at the end of command");
  else
    return wxEmptyString;
}

//! Tries to evaluate next group cell in queue
//
// Calling this function should not do anything dangerous

void wxMaxima::ReplaceSuggestion(wxCommandEvent &event) {
  int index = event.GetId() - EventIDs::popid_suggestion1;

  EditorCell *editor = GetWorksheet()->GetActiveCell();
  if (editor == nullptr)
    return;
  editor->SelectWordUnderCaret(false);
  editor->ReplaceSelection(editor->GetWordUnderCaret(),
                           GetWorksheet()->m_replacementsForCurrentWord.at(index));
}


void wxMaxima::ResetTitle(bool saved, bool force) {
  if (!GetWorksheet())
    return;
  // The tab's label: shown once the window holds more than one worksheet.
  {
    wxString label = _("untitled");
    if (!GetWorksheet()->GetCurrentFile().IsEmpty())
      label = wxFileName(GetWorksheet()->GetCurrentFile()).GetFullName();
    if (!saved)
      label += wxS("*");
    SetTabLabel(label);
  }
  // The window's title names the worksheet in front.
  if (!IsFrontSession(Session())) {
    m_session->m_fileSaved = saved;
    return;
  }
#ifndef __WXOSX__
  static wxString TitlePreambleSep = wxString::Format(
                    _("wxMaxima %s (%s) "), WXMAXIMA_VERSION,
                    wxMaximaOperatingSystemDescription());
#endif
  SetRepresentedFilename(GetWorksheet()->GetCurrentFile());
  OSXSetModified((saved != m_session->m_fileSaved) || (force));

  if ((saved != m_session->m_fileSaved) || (force)) {
    m_session->m_fileSaved = saved;
    if (GetWorksheet()->GetCurrentFile().Length() == 0) {
#ifndef __WXOSX__
      if (saved)
        SetTitle(TitlePreambleSep + _("[ unsaved ]"));
      else
        SetTitle(TitlePreambleSep + _("[ unsaved* ]"));
#endif
    } else {
      wxString name, ext;
      wxFileName::SplitPath(GetWorksheet()->GetCurrentFile(), nullptr, nullptr, &name,
                            &ext);
#ifndef __WXOSX__
      if (m_session->m_fileSaved)
        SetTitle(TitlePreambleSep +
                 wxS(" [ ") + name + wxS(".") + ext + wxS(" ]"));
      else
        SetTitle(TitlePreambleSep +
                 wxS(" [ ") + name + wxS(".") + ext + wxS("* ]"));
#else
      SetTitle(name + wxS(".") + ext);
#endif
    }
#if defined __WXOSX__
#if defined __WXOSX_COCOA__
    OSXSetModified(!saved);
    if (GetWorksheet()->GetCurrentFile() != wxEmptyString)
      SetRepresentedFilename(GetWorksheet()->GetCurrentFile());
#else
    WindowRef win = (WindowRef)MacGetTopLevelWindowRef();
    SetWindowModified(win, !saved);
    if (GetWorksheet()->GetCurrentFile() != wxEmptyString) {
      FSRef fsref;
      wxMacPathToFSRef(GetWorksheet()->GetCurrentFile(), &fsref);
      HIWindowSetProxyFSRef(win, &fsref);
    }
#endif
#endif
  }
}

///--------------------------------------------------------------------------------
///  Plot Slider
///--------------------------------------------------------------------------------

void wxMaxima::UpdateSlider() {
  if (GetWorksheet()->m_mainToolBar) {
    if (GetWorksheet()->m_mainToolBar->m_plotSlider) {
      if (GetWorksheet()->IsSelected(MC_TYPE_SLIDE)) {
        AnimationCell *cell =
          dynamic_cast<AnimationCell *>(GetWorksheet()->GetSelectionStart());

        GetWorksheet()->m_mainToolBar->UpdateSlider(cell);
      }
    }
  }
}

void wxMaxima::SliderEvent(wxScrollEvent &event) {
  AnimationCell *animation =
    dynamic_cast<AnimationCell *>(GetWorksheet()->GetSelectionStart());

  if (animation != nullptr) {
    animation->AnimationRunning(false);
    animation->SetDisplayedIndex(event.GetPosition());

    wxRect rect = animation->GetRect();
    GetWorksheet()->RequestRedraw(rect);
    if (GetWorksheet()->m_mainToolBar)
      GetWorksheet()->m_mainToolBar->UpdateSlider(animation);
  }
}

void wxMaxima::ShowPane(wxCommandEvent &event) {
  GetWorksheet()->CloseAutoCompletePopup();

  int id = event.GetId();

  if (id == EventIDs::menu_pane_hideall)
    wxMaximaFrame::ShowPane(id, true);
  else {
    TogglePaneVisibility(id);

    if ((id == EventIDs::menu_pane_structure) &&
        (IsPaneDisplayed(id)))
      GetWorksheet()->UpdateTableOfContents();
  }
}

void wxMaxima::OnChar(wxKeyEvent &event) {
  GetWorksheet()->OnChar(event);
  event.Skip();
}

void wxMaxima::OnKeyDown(wxKeyEvent &event) {
  GetWorksheet()->OnKeyDown(event);
  event.Skip();
}

void wxMaxima::NetworkDClick(wxMouseEvent &WXUNUSED(event)) {
  ToggleXMLInspector();
}

void wxMaxima::MaximaDClick(wxMouseEvent &WXUNUSED(event)) {
  GetWorksheet()->ScrollToCaret();
}

void wxMaxima::StatusMsgDClick(wxMouseEvent &WXUNUSED(event)) {
  ToggleLogPane();
}

#ifdef WXM_USE_AI_TOOLS
void wxMaxima::AiStatusClick(wxMouseEvent &WXUNUSED(event)) {
  // Guarded on the pointer this dereferences, not on
  // AiProvider::SecretStoreAvailable(): the two say the same thing today
  // (the sidebar is only constructed when a secret store exists), but only
  // one of them is what a null dereference here depends on. Getting this
  // backwards -- returning when the store *is* available -- is what made a
  // click on the AI status icon do nothing at all.
  if (!m_aiChatSidebar)
    return;
  wxMaximaFrame::ShowPane(EventIDs::menu_pane_aichat, true);
  m_aiChatSidebar->FocusInput();
}

void wxMaxima::AiStatusDClick(wxMouseEvent &WXUNUSED(event)) {
  if (!m_aiConnectionMonitor)
    return;
  TogglePaneVisibility(EventIDs::menu_pane_aiMonitor);
}

void wxMaxima::AiStatusRightClick(wxMouseEvent &WXUNUSED(event)) {
  // See AiStatusClick() on why this guards on the pointer, not on
  // AiProvider::SecretStoreAvailable().
  if (!m_aiChatSidebar)
    return;
  // Only ever appended to and read from this one popup menu -- a plain
  // wxWindow::NewControlId() is enough, same reasoning as TrayIcon's own
  // popup menu (TrayIcon.cpp), since nothing outside this function needs to
  // recognize these ids.
  const wxWindowIDRef openChatId(wxWindow::NewControlId());
  const wxWindowIDRef clearId(wxWindow::NewControlId());
  wxMenu menu;
  menu.Append(openChatId, _("Open AI Chat"));
  menu.Append(wxID_PREFERENCES, _("Open Options..."));
  menu.AppendSeparator();
  menu.Append(clearId, _("Clear conversation"));
  menu.Bind(
    wxEVT_MENU,
    [this](wxCommandEvent &) {
      wxMaximaFrame::ShowPane(EventIDs::menu_pane_aichat, true);
      m_aiChatSidebar->FocusInput();
    },
    openChatId);
  menu.Bind(
    wxEVT_MENU,
    [this](wxCommandEvent &) {
      // Re-posts wxID_PREFERENCES to our own event handler rather than
      // constructing ConfigDialogue directly, reusing the exact same
      // handling (MaximaCommandMenus.cpp) the Edit -> Configure menu item
      // already does -- same reasoning as AiChatSidebar::OnOpenOptions().
      wxCommandEvent openPreferences(wxEVT_MENU, wxID_PREFERENCES);
      GetEventHandler()->AddPendingEvent(openPreferences);
    },
    wxID_PREFERENCES);
  menu.Bind(
    wxEVT_MENU,
    [this](wxCommandEvent &) { m_aiChatSidebar->ClearConversation(); },
    clearId);
  PopupMenu(&menu);
}
#endif

void wxMaxima::HistoryDClick(wxCommandEvent &event) {
  GetWorksheet()->CloseAutoCompletePopup();
  GetWorksheet()->OpenHCaret(event.GetString(), GC_TYPE_CODE);
  CallAfter([this]{GetWorksheet()->SetFocus();});
}

void wxMaxima::TableOfContentsSelection(wxListEvent &event) {
  GroupCell *selection_base = m_tableOfContents->GetCell(event.GetIndex());
  if (!selection_base)
    return;
  GroupCell *selection = selection_base->GetGroup();

  // We only update the table of contents when there is time => no guarantee
  // that the cell that was clicked at actually still is part of the tree.
  if ((GetWorksheet()->GetTree()) &&
      (GetWorksheet()->GetTree()->Contains(selection))) {
    GetWorksheet()->ScrolledAwayFromEvaluation(true);
    GetWorksheet()->SetHCaret(selection);
    GetWorksheet()->ScrollToCaret();
    CallAfter([this]{GetWorksheet()->SetFocus();});
  }
}

void wxMaxima::OnFollow(wxCommandEvent &WXUNUSED(event)) {
  GetWorksheet()->CloseAutoCompletePopup();
  GetWorksheet()->OnFollow();
}

wxMaxima::VersionNumber::VersionNumber(const wxString &version)
  : m_major(0), m_minor(0), m_patchlevel(0) {
  wxStringTokenizer tokens(version, wxS("._-~$"));

  if (tokens.HasMoreTokens())
    {
      wxString token = tokens.GetNextToken();
      if(!token.ToLong(&m_major))
        wxLogMessage(_("Cannot interpret version number component %s"),
                     token);
    }
  if (tokens.HasMoreTokens()) //-V581
    {
      wxString token = tokens.GetNextToken();
      if(!token.ToLong(&m_minor))
        wxLogMessage(_("Cannot interpret version number component %s"),
                     token);
    }
  if (tokens.HasMoreTokens()) //-V581
    {
      wxString token = tokens.GetNextToken();
      if(!token.ToLong(&m_patchlevel))
        wxLogMessage(_("Cannot interpret version number component %s"),
                     token);
    }
}

/***
 * Checks the file http://wxMaxima-developers.github.io/wxmaxima/version.txt to
 * see if there is a newer version available.
 *
 * Remark/TODO: Instead of our self created/updated version.txt file, it might
 * be possible to get the version info using the Github API as machine readable json file:
 * https://api.github.com/repos/wxMaxima-developers/wxmaxima/releases/latest
 * (only as HTTPS). There we could even parse more info about the latest release,
 * e.g. release date, changelog, available downloads, etc.
 */
void wxMaxima::CheckForUpdates(bool reportUpToDate) {
#if wxUSE_WEBREQUEST
  // wxWebRequest can handle https, not only http.
  // Create the request object

  wxWebRequest request = wxWebSession::GetDefault().CreateRequest(this, "https://wxMaxima-developers.github.io/wxmaxima/version.txt");

  if ( !request.IsOk() ) {
    LoggingMessageBox(_("Can not download version info."), _("Error"), wxOK | wxICON_ERROR);
    return;
  }

  // Bind state event. The handler of an earlier check is still bound, and must
  // not answer to this one, too: every message would be shown twice.
  Bind(wxEVT_WEBREQUEST_STATE,
       [reportUpToDate, requestId = request.GetId()](wxWebRequestEvent& evt) {
    if (evt.GetId() != requestId)
      return;
    switch (evt.GetState()) {
      // Request completed
      case wxWebRequest::State_Completed:
        {
          wxString version = evt.GetResponse().AsString();
          if (version.StartsWith(wxS("wxmaxima ="))) {
            version = version.Mid(wxString("wmmaxima =").Length(), version.Length());
            version.Trim(true);
            version.Trim(false);
            VersionNumber myVersion(wxS(WXMAXIMA_VERSION));
            VersionNumber currVersion(version);

            if (myVersion < currVersion) {
              bool visit =
                LoggingMessageBox(wxString::Format(_("You have version %s. The newest wxMaxima release is %s.\n\n"
                                                  "Select OK to visit the wxMaxima webpage."),
                                                  WXMAXIMA_VERSION, version),
                                                  _("Upgrade"), wxOK | wxCANCEL | wxICON_INFORMATION) == wxOK;

              if (visit)
                wxLaunchDefaultBrowser(wxS("https://wxMaxima-developers.github.io/wxmaxima/"));
            } else if (reportUpToDate)
              LoggingMessageBox(_("Your version of wxMaxima is up to date."), _("Upgrade"), wxOK | wxICON_INFORMATION);
          } else {
            LoggingMessageBox(wxString::Format(_("Unable to interpret the version info I got: %s"), version), _("Upgrade"), wxOK | wxICON_ERROR);
          }
          break;
        }
        // Request failed
        case wxWebRequest::State_Failed:
            LoggingMessageBox(_("Can not download version info."), _("Error"), wxOK | wxICON_ERROR);
            break;
        default:
            break;
    }
  });

  // Start the request
  request.Start();
#else
  // Attention: wxHTTP does only http connections, not https!!
  wxURL version_url("http://wxMaxima-developers.github.io/wxmaxima/version.txt");
  wxASSERT(version_url.GetError() == wxURL_NOERR);
  wxHTTP connection;
  connection.SetHeader(wxS("Content-type"), wxS("text/html; charset=utf-8"));
  connection.SetTimeout(2);

  if (!connection.Connect(version_url.GetServer())) {
    LoggingMessageBox(_("Can not connect to the web server."), _("Error"), wxOK | wxICON_ERROR);
    return;
  }

  std::unique_ptr<wxInputStream> inputStream = std::unique_ptr<wxInputStream>(connection.GetInputStream(version_url.GetPath()));

  if (connection.GetError() == wxPROTO_NOERR) {
    wxString version;
    wxStringOutputStream outputStream(&version);
    inputStream->Read(outputStream);

    if (version.StartsWith(wxS("wxmaxima ="))) {
      version = version.Mid(wxString("wxmaxima =").Length(), version.Length());
      version.Trim(true);
      version.Trim(false);
      VersionNumber myVersion(wxS(WXMAXIMA_VERSION));
      VersionNumber currVersion(version);

      if (myVersion < currVersion) {
        bool visit =
          LoggingMessageBox(wxString::Format(_("You have version %s. The newest wxMaxima release is %s.\n\n"
                                               "Select OK to visit the wxMaxima webpage."),
                                             WXMAXIMA_VERSION, version),
                            _("Upgrade"), wxOK | wxCANCEL | wxICON_INFORMATION) == wxOK;

        if (visit)
          wxLaunchDefaultBrowser(wxS("https://wxMaxima-developers.github.io/wxmaxima/"));
      } else if (reportUpToDate)
        LoggingMessageBox(_("Your version of wxMaxima is up to date."), _("Upgrade"), wxOK | wxICON_INFORMATION);
    } else {
      LoggingMessageBox(wxString::Format(_("Unable to interpret the version info I got from %s: %s"), version_url.BuildURI(), version),
                        _("Upgrade"), wxOK | wxICON_INFORMATION);
    }
  } else {
    LoggingMessageBox(_("Can not download version info."), _("Error"), wxOK | wxICON_ERROR);
  }
  connection.Close();
#endif
}

int wxMaxima::SaveDocumentP() {
  wxString file, ext;
  if (GetWorksheet()->GetCurrentFile().IsEmpty()) {
    // Check if we want to save modified untitled documents on exit
    if (!GetConfiguration().SaveUntitled())
      return wxID_NO;
  }
  else {
    if (!GetConfiguration().AutoSaveAsTempFile())
      {
        if (m_fileIO.SaveFile())
          return wxID_NO;
      }
  }

#if defined __WXOSX__
  file = GetTitle();
#else
  file = _("unsaved");
#endif
  // An untitled document has no file name to split - which used to leave
  // the question asking about the document ".".
  if (!GetWorksheet()->GetCurrentFile().IsEmpty()) {
    wxFileName::SplitPath(GetWorksheet()->GetCurrentFile(), nullptr, nullptr, &file, &ext);
    file += wxS(".") + ext;
  }
  LoggingMessageDialog dialog(
                              this,
                              wxString::Format(
                                               _("Do you want to save the changes you made in the document \"%s\"?"),
                                               file),
                              "wxMaxima", wxCENTER | wxYES_NO | wxCANCEL);

  dialog.SetExtendedMessage(
                            _("Your changes will be lost if you don't save them."));
  dialog.SetYesNoCancelLabels(_("Save"), _("Don't save"), _("Cancel"));

  return dialog.ShowModal();
}

void wxMaxima::OnFocus(wxFocusEvent &event) {
  // We cannot change the focus during an focus event, but can tell the
  // event loop to do so.
  CallAfter(&wxMaxima::PassKeyboardFocus);
  event.Skip();
}
void wxMaxima::PassKeyboardFocus() {
  if (GetWorksheet()) {
    if (BTextCtrl::LastActive()) {
      wxLogMessage(_("Forwarding the keyboard focus to a text control"));
      BTextCtrl::LastActive()->SetFocus();
    } else {
      wxLogMessage(_("Forwarding the keyboard focus to the worksheet"));
      CallAfter([this]{GetWorksheet()->SetFocus();});
    }
  }
}

void wxMaxima::OnActivate(wxActivateEvent &event) {
  // The worksheet only raises a notification (and shows the tray icon) for
  // something that happened while the window wasn't active. Activating the
  // window means the user can now see what it was about, so it is cleared.
  if (GetWorksheet()) {
    GetWorksheet()->WindowActive(event.GetActive());
    if (event.GetActive())
      GetWorksheet()->ClearNotification();
  }
  event.Skip();
}

void wxMaxima::OnMinimize(wxIconizeEvent &event) {
  GetWorksheet()->WindowActive(!event.IsIconized());
  if (!event.IsIconized())
    CallAfter([this]{GetWorksheet()->SetFocus();});
  event.Skip();
}

void wxMaxima::OnTextFormat(wxCommandEvent &event) {
  if (!GetWorksheet())
    return;
  switch (event.GetId()) {
  case ToolBar::tb_bold:
    GetWorksheet()->ToggleTextFormat(TextFormat::Bold);
    break;
  case ToolBar::tb_italic:
    GetWorksheet()->ToggleTextFormat(TextFormat::Italic);
    break;
  case ToolBar::tb_underline:
    GetWorksheet()->ToggleTextFormat(TextFormat::Underline);
    break;
  case ToolBar::tb_strikethrough:
    GetWorksheet()->ToggleTextFormat(TextFormat::Strikethrough);
    break;
  case ToolBar::tb_superscript:
    GetWorksheet()->ToggleTextFormat(TextFormat::Superscript);
    break;
  case ToolBar::tb_subscript:
    GetWorksheet()->ToggleTextFormat(TextFormat::Subscript);
    break;
  case ToolBar::tb_textcolor:
    if (GetWorksheet()->m_mainToolBar)
      GetWorksheet()->SetTextColor(GetWorksheet()->m_mainToolBar->TextColor());
    break;
  default:
    break;
  }
  // Clicking the button toggled it, which may not be what the text says now:
  // let UpdateToolBar() show the real state. And give the keyboard back to
  // the text, so that typing simply continues.
  GetWorksheet()->UpdateControlsNeeded(true);
  CallAfter([this]{GetWorksheet()->SetFocus();});
}

void wxMaxima::ChangeCellStyle(wxCommandEvent &WXUNUSED(event)) {
  if ((GetWorksheet() == nullptr) || (GetWorksheet()->m_mainToolBar == nullptr))
    return;
  GetWorksheet()->CloseAutoCompletePopup();

  if (GetWorksheet()->GetActiveCell()) {
    GroupCell *group = GetWorksheet()->GetActiveCell()->GetGroup();
    switch (group->GetGroupType()) {
    case GC_TYPE_CODE:
    case GC_TYPE_TEXT:
    case GC_TYPE_TITLE:
    case GC_TYPE_SECTION:
    case GC_TYPE_SUBSECTION:
    case GC_TYPE_SUBSUBSECTION:
    case GC_TYPE_HEADING5:
    case GC_TYPE_HEADING6:
      GetWorksheet()->SetCellStyle(group,
                                GetWorksheet()->m_mainToolBar->GetCellType());
      break;
    default:
      break;
    }
    GetWorksheet()->NumberSections();
  } else
    GetWorksheet()->m_mainToolBar->SetDefaultCellStyle();
  CallAfter([this]{GetWorksheet()->SetFocus();});
}

wxString wxMaxima::EscapeFilenameForShell(wxString name)
{
#ifdef __WXMSW__
  name.Replace("\\", "/");
#endif
  name.Replace("\\", "\\\\");
  name.Replace("\"", "\\\"");
  return "\"" + name + "\"";
}

bool wxMaxima::m_exitOnError = false;
wxString wxMaxima::m_extraMaximaArgs;
int wxMaxima::m_exitCode = 0;
wxString wxMaxima::m_screenshotFile;
std::vector<wxString> wxMaxima::m_exportFiles;
wxm::ScreenshotScene wxMaxima::m_screenshotScene;
wxString wxMaxima::maxima_command_line_filename;
wxLogWindow *MyApp::m_logWindow;
bool MyApp::m_unattended = false;

void MyApp::ShowLogWindow(bool show) {
  if (!m_logWindow)
    return;
  if (show && m_unattended && m_logWindow->GetFrame())
    m_logWindow->GetFrame()->ShowWithoutActivating();
  else
    m_logWindow->Show(show);
}
std::unique_ptr<wxLogChain> MyApp::m_logChain;
std::unique_ptr<wxm::BatchQueue> MyApp::m_batchQueue;

void MyApp::StartQueuedBatchFiles() {
  if (!m_batchQueue)
    return;
  for (const auto &file : m_batchQueue->TakeStartable()) {
    wxLogMessage(_("Batch run: starting %s (%zu more file(s) waiting)"), file,
                 m_batchQueue->Waiting());
    // In a --batch run the file is evaluated, saved and closed.
    if (wxMaxima *frame = NewWindow(file, true, true))
      frame->HoldBatchSlot();
  }
}

void MyApp::BatchJobEnded(bool startNext) {
  if (!m_batchQueue)
    return;
  m_batchQueue->JobEnded();
  if (startNext)
    StartQueuedBatchFiles();
}

void wxMaxima::EndBatchJob(bool startNext) {
  if (!m_holdsBatchSlot)
    return;
  m_holdsBatchSlot = false;
  MyApp::BatchJobEnded(startNext);
}

void wxMaxima::OnInterruptCurrentSession(wxCommandEvent &event) {
  CurrentSession().m_processManager->Interrupt(event);
}

void wxMaxima::OnEvaluateCurrentSession(wxCommandEvent &event) {
  CurrentSession().m_evaluator->EvaluateEvent(event);
}
