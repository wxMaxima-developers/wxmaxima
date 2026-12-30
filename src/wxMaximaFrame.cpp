// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2011-2011 cw.ahbong <cwahbong@users.sourceforge.net>
//            (C) 2012 Doug Ilijev <doug.ilijev@gmail.com>
//            (C) 2014-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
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

/*! \file
  This file defines the class wxMaximaFrame

  wxMaximaFrame is responsible for everything that is displayed around the
  actual worksheet - which is displayed by Worksheet and whose logic partially
  is defined in wxMaxima.
*/
#include "Version.h"
#include "StringUtils.h"
#include "wxMaximaFrame.h"
#include "MaximaMenuSync.h"
#include "StartupTimes.h"
#include "HelpBrowserDiagnosis.h"
#include "AuiPerspectiveRepair.h"
#include "ToolbarPane.h"
#include "ArtProvider.h"
#include "Dirstructure.h"
#include "EmbeddedHelp.h"
#include "MenuHelpString.h"
#include "MenuShortcuts.h"
#include "SessionWindowProxy.h"
#include <string>
#include <memory>
#include <algorithm>
#include <array>
#include "sidebars/CharButton.h"
#include "sidebars/StatSidebar.h"
#include "sidebars/FormatSidebar.h"
#include "sidebars/MathSidebar.h"
#include "wizards/Gen1Wiz.h"
#include "sidebars/GreekSidebar.h"
#include "sidebars/UnicodeSidebar.h"
#include "wxMaximaOSDescription.h"
#include "wxMaximaIcon.h"
#include "BuildConfig.h"
#include <wx/artprov.h>
#include <wx/config.h>
#include <wx/iconbndl.h>
#include <wx/intl.h>
#include <wx/uilocale.h>
#include <wx/display.h>
#include <wx/fileconf.h>
#include <wx/filename.h>
#include <wx/image.h>
#include <wx/persist/toplevel.h>
#include <wx/stdpaths.h>
#include <wx/sysopt.h>
#include <wx/wupdlock.h>
#include <wx/windowptr.h>
#include <functional>
#include <vector>
#include <unordered_map>
#ifdef __WXMSW__
#include <wx/msw/wrapwin.h>
#endif

wxMaximaFrame::wxMaximaFrame(wxWindow *parent, int id,
                             const wxString &title, const wxPoint &pos,
                             const wxSize &size, long style)
: wxFrame(parent, id, title, pos, size, style),
  m_history(new History(this, -1, CurrentConfigurationTarget())),
  m_recentDocuments(wxS("document")),
  m_recentPackages(wxS("packages")) {
  m_tabs.front().window = std::make_unique<SessionWindowProxy>(*this, *m_session);
  m_session->SetWindow(m_tabs.front().window.get());
  // Each worksheet is a page of this notebook. Its tab bar is hidden while
  // there is only one (UpdateTabBarVisibility()), so a window with a single
  // worksheet looks as it always has. Splitting the notebook (two tabs side
  // by side) is left out: then two worksheets would be "in front" at once.
  m_notebook = new wxAuiNotebook(this, wxID_ANY, wxDefaultPosition, wxDefaultSize,
                                 wxAUI_NB_DEFAULT_STYLE & ~wxAUI_NB_TAB_SPLIT);
  m_notebook->Bind(wxEVT_AUINOTEBOOK_PAGE_CHANGED,
                   &wxMaximaFrame::OnNotebookPageChanged, this);
  AddWorksheetPage(*m_session);
  m_frames.push_back(this);
  UpdateAllTabBars();
  wxm::startup::Mark(wxS("frame, worksheet and history constructed"));
  SetupMenu();
  wxm::startup::Mark(wxS("menus built"));

  m_manager.SetManagedWindow(this);
  m_manager.SetFlags(wxAUI_MGR_ALLOW_FLOATING | wxAUI_MGR_ALLOW_ACTIVE_PANE |
                     wxAUI_MGR_TRANSPARENT_HINT | wxAUI_MGR_HINT_FADE);

  // console
  // Suppress window updates until this window has fully been created.
  // Not redrawing the window whilst constructing it hopefully speeds up
  // everything.
  // wxWindowUpdateLocker noUpdates(this);

  // Add some shortcuts that aren't automatically set by menu entries.
  std::vector<wxAcceleratorEntry> entries;
  entries.emplace_back(wxACCEL_CTRL, wxS('K'), EventIDs::menu_autocomplete);
  entries.emplace_back(wxACCEL_CTRL, WXK_TAB, EventIDs::menu_autocomplete);
  entries.emplace_back(wxACCEL_CTRL | wxACCEL_SHIFT, WXK_TAB,
                                       EventIDs::menu_autocomplete_templates);
  entries.emplace_back(wxACCEL_CTRL, WXK_SPACE, EventIDs::menu_autocomplete);
  entries.emplace_back(wxACCEL_CTRL | wxACCEL_SHIFT, wxS('K'),
                                       EventIDs::menu_autocomplete_templates);
  entries.emplace_back(wxACCEL_CTRL | wxACCEL_SHIFT, WXK_SPACE,
                                       EventIDs::menu_autocomplete_templates);
  entries.emplace_back(wxACCEL_ALT, wxS('I'), wxID_ZOOM_IN);
  entries.emplace_back(wxACCEL_ALT, wxS('O'), wxID_ZOOM_OUT);
  entries.emplace_back(wxACCEL_CTRL | wxACCEL_SHIFT, WXK_ESCAPE,
                                       EventIDs::menu_convert_to_code);
  entries.emplace_back(wxACCEL_CTRL | wxACCEL_SHIFT, wxS('1'),
                                       EventIDs::menu_convert_to_comment);
  entries.emplace_back(wxACCEL_CTRL | wxACCEL_SHIFT, wxS('2'),
                                       EventIDs::menu_convert_to_title);
  entries.emplace_back(wxACCEL_CTRL | wxACCEL_SHIFT, wxS('3'),
                                       EventIDs::menu_convert_to_section);
  entries.emplace_back(wxACCEL_CTRL | wxACCEL_SHIFT, wxS('4'),
                                       EventIDs::menu_convert_to_subsection);
  entries.emplace_back(wxACCEL_CTRL | wxACCEL_SHIFT, wxS('5'),
                                       EventIDs::menu_convert_to_subsubsection);
  entries.emplace_back(wxACCEL_CTRL | wxACCEL_SHIFT, wxS('6'),
                                       EventIDs::menu_convert_to_heading5);
  entries.emplace_back(wxACCEL_CTRL | wxACCEL_SHIFT, wxS('7'),
                                       EventIDs::menu_convert_to_heading6);
  entries.emplace_back(wxACCEL_CTRL, wxS('.'),
                                       EventIDs::menu_interrupt_id); // Standard on the Mac
  entries.emplace_back(wxACCEL_NORMAL, WXK_F1, wxID_HELP);
  entries.emplace_back(wxACCEL_NORMAL, WXK_F11, EventIDs::menu_fullscreen);
  m_extraAccelerators = std::move(entries);
  ApplyMenuShortcuts();
  Bind(wxEVT_CHAR_HOOK, &wxMaximaFrame::OnMenuShortcutKey, this);

  wxLogMessage(_("wxMaxima version %s"), WXMAXIMA_VERSION);
#ifdef __WXMSW__
  if (wxSystemOptions::IsFalse("msw.display.directdraw"))
    wxLogMessage(_("Running on MS Windows"));
  else
    wxLogMessage(_("Running on MS Windows using DirectDraw"));
#endif

  int major = 0;
  int minor = 0;
  wxGetOsVersion(&major, &minor);
  wxLogMessage(_("OS: %s Version %li.%li"),
               wxGetOsDescription(),
               static_cast<long>(major), static_cast<long>(minor));

#ifdef __WXMOTIF__
  wxLogMessage(_("Running on Motif"));
#endif
#ifdef __WXDFB__
  wxLogMessage(_("Running on DirectFB"));
#endif
#ifdef __WXUNIVERSAL__
  wxLogMessage(_("Running on the universal wxWidgets port"));
#endif
#ifdef __WXOSX__
  wxLogMessage(_("Running on Mac OS"));
#endif
  wxLogMessage("%s", wxVERSION_STRING);

#ifdef __WXGTK__
#ifdef __WXGTK3__
  wxLogMessage(_("wxWidgets is using GTK 3"));
#else
  wxLogMessage(_("wxWidgets is using GTK 2"));
#endif
#endif
  if (Configuration::m_configfileLocation_override != wxEmptyString)
    wxLogMessage(_("Reading the config from %s."),
                 Configuration::m_configfileLocation_override);
  else
    wxLogMessage(_("Reading the config from the default location."));

  // Now it is time to construct more of the window contents.
  // The table of contents
  m_tableOfContents = new TableOfContents(
    this, -1, CurrentConfigurationTarget(),
    wxm::CurrentTarget<std::unique_ptr<GroupCell>>(
      [this]() -> std::unique_ptr<GroupCell> * {
        Worksheet *const worksheet = CurrentWorksheet();
        return worksheet ? worksheet->GetTreeAddress() : nullptr;
      }));

  m_xmlInspector = new XmlInspector(this, -1);
  //  wxWindowUpdateLocker xmlInspectorBlocker(m_xmlInspector);
  // The AI status icon is a 4th status bar field, so whether to reserve it
  // has to be decided here, at construction: StatusBar cannot grow one
  // later. It exists exactly when the AI chat sidebar does -- a build with
  // the feature compiled in can still have nowhere safe to keep an API key
  // and therefore no AI Chat at all (AiProvider::SecretStoreAvailable()).
  // Passing a plain bool, rather than letting StatusBar ask AiProvider
  // itself, keeps StatusBar free of any AI-feature dependency -- the same
  // reasoning GetTrayIconBitmap() already follows for TrayIcon.
  bool aiChatAvailable = false;
#ifdef WXM_USE_AI_TOOLS
  aiChatAvailable = AiProvider::SecretStoreAvailable();
#endif
  m_statusBar = new StatusBar(this, -1, aiChatAvailable);
  //  wxWindowUpdateLocker statusbarBlocker(m_statusBar);
  SetStatusBar(m_statusBar);
#if wxUSE_TASKBARICON
  m_trayIcon = std::make_unique<TrayIcon>(this, m_statusBar);
  // The tray icon only appears while a notification the user hasn't seen yet
  // is pending, see TrayIcon's class documentation.
  // (The worksheets' attention callbacks are set in AddWorksheetPage().)
#endif
  m_StatusSaving = false;
  // If we need to set the status manually for the first time using
  // StatusMaximaBusy we first have to manually set the last state to something
  // else.
  m_StatusMaximaBusy = StatusBar::MaximaStatus::calculating;
  StatusMaximaBusy(StatusBar::MaximaStatus::waiting);
  wxm::startup::Mark(wxS("table of contents, XML inspector, status bar, tray icon"));

#if defined(__WXMSW__)
  // Explorer shows the exe file's .ico resource (icon0 -> maximaicon.ico) that
  // the linker embeds. For the *window* icon (the title-bar icon and the running
  // app's taskbar button) we build a bundle from that resource AND the wxMaxima
  // logo that is compiled into the binary (wxMaximaIcon(), the same one GTK
  // uses). Relying on the resource alone let the window fall back to wxWidgets'
  // own generic icon (wxICON_AAA, i.e. the "W") whenever that resource icon was
  // not the one selected; the embedded copy is always valid, so the wxMaxima
  // logo is shown regardless.
  wxIconBundle icons(wxT("icon0"), nullptr);
  icons.AddIcon(wxMaximaIcon());
  SetIcons(icons);
#elif defined(__WXGTK__)
  // This icon we include in the executable [in its compressed form] so we avoid
  // the questions "Was the icon file packaged with wxMaxima?" and "Can we
  // find it?".
  SetIcon(wxMaximaIcon());
#endif
#ifndef __WXOSX__
  SetTitle(
           wxString::Format(_("wxMaxima %s (%s) "), wxS(WXMAXIMA_VERSION),
                            wxMaximaOperatingSystemDescription()) +
           _("[ unsaved ]"));
#else
  SetTitle(_("untitled"));
#endif

  m_sidebarNames[EventIDs::menu_pane_console] = wxS("console");
  m_sidebarCaption[EventIDs::menu_pane_console] = _("The worksheet");
  if(GetWorksheet())
    {
      m_manager.AddPane(m_notebook,
                        wxAuiPaneInfo()
                        .Name(m_sidebarNames[EventIDs::menu_pane_console])
                        .Center()
                        .CloseButton(false)
                        .CaptionVisible(false)
                        .TopDockable(true)
                        .BottomDockable(true)
                        .LeftDockable(true)
                        .RightDockable(true)
                        .MinSize(wxSize(100 * GetContentScaleFactor(),
                                        100 * GetContentScaleFactor()))
                        .PaneBorder(false));


      GetWorksheet()->m_mainToolBar = new ToolBar(this);
      m_sidebarNames[EventIDs::menu_pane_toolbar] = wxS("toolbar");
      m_sidebarCaption[EventIDs::menu_pane_toolbar] = _("The main toolbar");
      AddToolbarPane(m_manager, GetWorksheet()->m_mainToolBar,
                     wxAuiPaneInfo()
                     .Name(m_sidebarNames[EventIDs::menu_pane_toolbar])
                     .Top()
                     // .ToolbarPane().
                     .Row(0));
    }
  wxm::startup::Mark(wxS("toolbar created"));
  m_sidebarNames[EventIDs::menu_pane_history] = wxS("history");
  m_sidebarCaption[EventIDs::menu_pane_history] = _("History");
  m_manager.AddPane(m_history, wxAuiPaneInfo()
                    .Name(m_sidebarNames[EventIDs::menu_pane_history])
                    .Right());

  m_sidebarNames[EventIDs::menu_pane_structure] = wxS("structure");
  m_sidebarCaption[EventIDs::menu_pane_structure] = _("Table of Contents");
  m_manager.AddPane(m_tableOfContents, wxAuiPaneInfo()
                    .Name(m_sidebarNames[EventIDs::menu_pane_structure])
                    .Right());

  if(GetWorksheet())
    {
      m_sidebarNames[EventIDs::menu_pane_xmlInspector] = wxS("XmlInspector");
      m_sidebarCaption[EventIDs::menu_pane_xmlInspector] = _("Raw XML monitor");
      m_manager.AddPane(m_xmlInspector, wxAuiPaneInfo()
                        .Name(m_sidebarNames[EventIDs::menu_pane_xmlInspector])
                        .Right());
    }
  m_sidebarNames[EventIDs::menu_pane_stats] = wxS("stats");
  m_sidebarCaption[EventIDs::menu_pane_stats] = _("Statistics");
  m_manager.AddPane(new StatSidebar(this), wxAuiPaneInfo()
                    .Name(m_sidebarNames[EventIDs::menu_pane_stats])
                    .Left());

  m_sidebarNames[EventIDs::menu_pane_performance] = wxS("performance");
  m_sidebarCaption[EventIDs::menu_pane_performance] = _("Performance Monitor");
  m_performanceSidebar = new PerformanceSidebar(this);
  m_manager.AddPane(m_performanceSidebar, wxAuiPaneInfo()
                    .Name(m_sidebarNames[EventIDs::menu_pane_performance])
                    .Right());

  if(GetWorksheet())
    {
      m_sidebarNames[EventIDs::menu_pane_attachments] = wxS("attachments");
      m_sidebarCaption[EventIDs::menu_pane_attachments] = _("Attachments and Plots");
      m_attachmentsSidebar = new AttachmentsSidebar(this, CurrentWorksheetTarget());
      // Hidden unless the stored perspective says it was open: a new pane
      // that isn't in the user's perspective yet would start out visible.
      m_manager.AddPane(m_attachmentsSidebar, wxAuiPaneInfo()
                        .Name(m_sidebarNames[EventIDs::menu_pane_attachments])
                        .Right()
                        .Hide());
    }

  wxm::startup::Mark(wxS("history, contents, XML, statistics and performance sidebars"));
  if(GetWorksheet())
    {
      m_sidebarNames[EventIDs::menu_pane_greek] = wxS("greek");
      m_sidebarCaption[EventIDs::menu_pane_greek] = _("Greek Letters");
      m_manager.AddPane(new GreekSidebar(this, CurrentConfigurationTarget(), CurrentWindowTarget()), wxAuiPaneInfo()
                        .Name(m_sidebarNames[EventIDs::menu_pane_greek])
                        .Left());

      m_sidebarNames[EventIDs::menu_pane_unicode] = wxS("unicode");
      m_sidebarCaption[EventIDs::menu_pane_unicode] = _("Unicode characters");
      //  wxWindowUpdateLocker unicodeBlocker(unicodePane);
      m_manager.AddPane(new UnicodeSidebar(this, CurrentWindowTarget(), CurrentConfigurationTarget()), wxAuiPaneInfo()
                        .Name(m_sidebarNames[EventIDs::menu_pane_unicode])
                        .Left());
    }


  wxm::startup::Mark(wxS("greek and unicode sidebars"));
  if(GetWorksheet())
    {
      m_sidebarNames[EventIDs::menu_pane_variables] = wxS("variables");
      m_sidebarCaption[EventIDs::menu_pane_variables] = _("Variables");
      m_variablesPane = new Variablespane(this, wxID_ANY);
      m_manager.AddPane(
                        m_variablesPane,
                        wxAuiPaneInfo()
                        .Name(m_sidebarNames[EventIDs::menu_pane_variables])
                        .Bottom());
      // Needs both GetWorksheet() and m_variablesPane, so this has to wait
      // until here rather than running any earlier in the constructor.
      m_mcpServer = std::make_unique<McpServer>(CurrentWorksheetTarget(), m_variablesPane);
      // Safe to wire up here even though several panes (the symbol sidebars,
      // the wizard, find, help, and the AI ones) are only registered further
      // down this same constructor: both lambdas read m_sidebarNames fresh on
      // every call, so they report whatever is registered by the time an MCP
      // request actually arrives -- long after the constructor has finished.
      m_mcpServer->SetSidebarAccess(
                                    [this] { return McpSidebarList(); },
                                    [this](const wxString &name, bool show) {
                                      return McpSetSidebarVisible(name, show);
                                    });
      ReconcileMcpServer();

#ifdef WXM_USE_AI_TOOLS
      // Hidden outright (no menu entry, no pane, sidebar pointer stays
      // nullptr) rather than just disabled when there's nowhere safe to keep
      // an API key -- see AiProvider::SecretStoreAvailable()'s own doc
      // comment for why this doesn't fall back to plain-text storage
      // instead. ShowPane()/IsPaneDisplayed() et al. already null-check
      // m_aiChatSidebar-style members elsewhere in this codebase, but
      // m_Maxima_Panes_Sub's own AppendCheckItem() call below is skipped
      // too, so there is no menu entry to reach this pane through at all.
      if (AiProvider::SecretStoreAvailable()) {
        // Registered before the chat sidebar because the sidebar is handed
        // a pointer to it: without one, every request/response is simply
        // dropped and the monitor stays permanently empty, which is what
        // used to happen -- it was never constructed at all, so the AI
        // status icon's double-click had nothing to show and there was no
        // menu entry to reach it through either.
        m_sidebarNames[EventIDs::menu_pane_aiMonitor] = wxS("aiMonitor");
        m_sidebarCaption[EventIDs::menu_pane_aiMonitor] = _("AI Connection Monitor");
        m_aiConnectionMonitor = new AiConnectionMonitor(this, wxID_ANY);
        m_manager.AddPane(
                          m_aiConnectionMonitor,
                          wxAuiPaneInfo()
                          .Name(m_sidebarNames[EventIDs::menu_pane_aiMonitor])
                          .Right());

        m_sidebarNames[EventIDs::menu_pane_aichat] = wxS("aichat");
        m_sidebarCaption[EventIDs::menu_pane_aichat] = _("AI Chat");
        // Both trailing arguments are what make the AI status icon and the
        // connection monitor work at all -- the sidebar null-checks each of
        // them and silently does nothing when they are absent, so omitting
        // them looks harmless and disables both features outright.
        m_aiChatSidebar = new AiChatSidebar(this, CurrentConfigurationTarget(), CurrentWorksheetTarget(),
                                           m_variablesPane, m_statusBar,
                                           m_aiConnectionMonitor);
        m_manager.AddPane(
                          m_aiChatSidebar,
                          wxAuiPaneInfo()
                          .Name(m_sidebarNames[EventIDs::menu_pane_aichat])
                          .Right());
      }
#endif

      wxm::startup::Mark(wxS("variables sidebar, MCP server, AI sidebars"));
      m_sidebarNames[EventIDs::menu_pane_symbols] = wxS("symbols");
      m_sidebarCaption[EventIDs::menu_pane_symbols] = _("Mathematical Symbols");
      m_symbolsSidebar = new SymbolsSidebar(this, CurrentConfigurationTarget(), CurrentWindowTarget());
      m_manager.AddPane(m_symbolsSidebar,
                        wxAuiPaneInfo()
                        .Name(m_sidebarNames[EventIDs::menu_pane_symbols])
                        .Left());
    }

  wxm::startup::Mark(wxS("symbols sidebar"));
  m_sidebarNames[EventIDs::menu_pane_math] = wxS("math");
  m_sidebarCaption[EventIDs::menu_pane_math] = _("General Math");
  m_manager.AddPane(new MathSidebar(this, wxID_ANY), wxAuiPaneInfo()
                    .Name(m_sidebarNames[EventIDs::menu_pane_math])
                    .Left());

  if(GetWorksheet())
    {
      m_sidebarNames[EventIDs::menu_pane_wizard] = wxS("wizard");
      m_sidebarCaption[EventIDs::menu_pane_wizard] = _("The current Wizard");
      m_manager.AddPane(m_wizard =
                        new ScrollingGenWizPanel(
                                                 this, CurrentConfigurationTarget(),
                                                 CurrentManualTarget()),
                        wxAuiPaneInfo()
                        .Name(m_sidebarNames[EventIDs::menu_pane_wizard])
                        .Caption(wxS("Example Wizard"))
                        // A fresh configuration starts with the wizard in a
                        // window of its own: squeezed between the other
                        // sidebars of a dock it is easily too low to show its
                        // OK button. A layout the user saved replaces this in
                        // LoadPerspective() below.
                        .Float());
      m_wizard->OnNeededSizeChange([this] {
        if (m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_wizard]).IsShown() &&
            FitWizardPane())
          AuiManagerUpdate();
      });
    }

  wxm::startup::Mark(wxS("math and wizard sidebars"));
  m_sidebarNames[EventIDs::menu_pane_format] = wxS("format");
  m_sidebarCaption[EventIDs::menu_pane_format] = _("Insert");
  m_manager.AddPane(new FormatSidebar(this), wxAuiPaneInfo()
                    .Name(m_sidebarNames[EventIDs::menu_pane_format])
                    .Left());

  m_sidebarNames[EventIDs::menu_pane_draw] = wxS("draw");
  m_sidebarCaption[EventIDs::menu_pane_draw] = _("Plot using Draw");
  m_manager.AddPane(m_drawPane = new DrawSidebar(this, -1),
                    wxAuiPaneInfo()
                    .Name(m_sidebarNames[EventIDs::menu_pane_draw])
                    .Left());

  if(GetWorksheet())
    {
      // The dockable find/replace sidebar (GH #2249). Registered eagerly,
      // like every other sidebar, so its docked position/size persists via
      // the AUI perspective -- not created lazily on first use the way the
      // floating FindReplaceDialog is, since that would lose the benefit of
      // LoadPerspective() below ever having a pane to restore. Stays hidden
      // until Configuration::FindDialogDockable() is set and Ctrl+F/Edit->
      // Find is used; the floating dialog remains the default.
      m_sidebarNames[EventIDs::menu_pane_find] = wxS("find");
      m_sidebarCaption[EventIDs::menu_pane_find] = _("Find and Replace");
      m_findPaneData.LoadFromConfig();
      GetWorksheet()->m_findPane = new FindReplacePane(this, &m_findPaneData);
      m_manager.AddPane(GetWorksheet()->m_findPane,
                        wxAuiPaneInfo()
                        .Name(m_sidebarNames[EventIDs::menu_pane_find])
                        .Right());
    }

  wxm::startup::Mark(wxS("insert, draw and find sidebars"));
#ifdef USE_WEBVIEW
  if(GetWorksheet())
    {
      m_sidebarNames[EventIDs::menu_pane_help] = wxS("help");
      m_sidebarCaption[EventIDs::menu_pane_help] = _("Help");
      m_manager.AddPane(m_helpPane = new HelpBrowser(
                                                     this, CurrentConfigurationTarget(), CurrentManualTarget(),
                                                     wxS("file://") + wxMaximaManualLocation()),
                        wxAuiPaneInfo()
                        .Name(m_sidebarNames[EventIDs::menu_pane_help])
                        .Right());
    }
#endif

  for(const auto &[paneId, name]: m_sidebarNames)
    if(m_manager.GetPane(name).IsOk())
      m_manager.GetPane(name).
        Show(
             (paneId == EventIDs::menu_pane_toolbar) ||
             (paneId == EventIDs::menu_pane_console) ||
             (paneId == EventIDs::menu_pane_symbols) ||
             (paneId == EventIDs::menu_pane_draw) ||
             (paneId == EventIDs::menu_pane_greek) ||
             (paneId == EventIDs::menu_pane_structure));

  wxm::startup::Mark(wxS("help sidebar"));
  // Read the perspektive (the sidebar state and positions).
  wxConfigBase *config = wxConfig::Get();
  wxString perspective;
  m_placeFloatingWizard = !config->HasEntry(wxS("AUI/perspective"));
  if(config->Read(wxS("AUI/perspective"), &perspective)) {
    // Repair the stored layout before wxAUI ever sees it. A perspective saved
    // by an older wxMaxima records the worksheet (centre) pane at dock row 2,
    // which wxAUI considers invalid -- and LoadPerspective() does not merely
    // warn about that, it drops the offending pane's stored geometry on the
    // floor (wxAuiPaneInfo::SafeSet() only applies a pane that IsValid()).
    // The defensive block further down cannot help: by the time it runs the
    // geometry is already gone. See RepairAuiPerspective().
    perspective = RepairAuiPerspective(perspective);
    // Loads the window states. We tell wxaui not to recalculate and display the
    // results of this step now as we will do so manually after
    // eventually adding the toolbar.
    m_manager.LoadPerspective(perspective, false);
  }

  wxm::startup::Mark(wxS("stored sidebar layout read"));
  if(GetWorksheet())
    {
      GetWorksheet()->m_mainToolBar->Realize();
      // LoadPerspective() has just replaced the toolbar's size by the one the
      // previous session stored, which wxAUI would then keep forever. Its
      // height follows from its contents, though, so take it from them again.
      SetToolbarPaneProperties(
        m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_toolbar]),
        GetWorksheet()->m_mainToolBar);
    }

  // Loading the perspective rarely fails. But it might - and in this case we want
  // to set the common properties of our sidebars after loading them: This way we
  // overwrite wrong settings.
  //
  // The sidebar captions need to be set after LoadPerspective() since
  // LoadPerspective() loads the translations of the captions that were correct
  // when SavePerspective() was called.
  // The system's language might have changed since then.
  for(const auto &[paneId, name]: m_sidebarNames)
    {
      wxSize minSiz;
      if(m_manager.GetPane(name).IsOk())
        {
          if(m_manager.GetPane(name).window != nullptr)
            minSiz = m_manager.GetPane(name).window->GetMinClientSize();
          else
            minSiz = wxSize(300 * GetContentScaleFactor(), 300 * GetContentScaleFactor());

          if(minSiz.x < 100 * GetContentScaleFactor())
            minSiz.x = 100 * GetContentScaleFactor();

          if(minSiz.y < 100 * GetContentScaleFactor())
            minSiz.y = 100 * GetContentScaleFactor();
          if(
             (paneId != EventIDs::menu_pane_console) &&
             (paneId != EventIDs::menu_pane_toolbar)
             )
            m_manager.GetPane(name)
              .Caption(m_sidebarCaption[paneId])
              .CloseButton(true)
              .Layer(0)
              .Row(1)
              .MinSize(minSiz)
              .BestSize(minSiz)
              .FloatingSize(minSiz)
              .PinButton(false)
              .DockFixed(false)
              .Gripper(false)
              .PinButton(false)
              .TopDockable(true)
              .BottomDockable(true)
              .LeftDockable(true)
              .RightDockable(true)
              .PaneBorder(true);
#if wxCHECK_VERSION(3, 3, 2)
          // A sidebar can be closed, but closing it forgets where it was.
          // wxWidgets 3.3.2 and up can minimize a pane instead: it collapses
          // to a small toolbar-like handle and comes back where it was, which
          // is what you want for a sidebar you only need now and then. Set
          // after the chain above rather than inside it, so the whole common
          // block stays one statement on every wxWidgets version.
          if(
             (paneId != EventIDs::menu_pane_console) &&
             (paneId != EventIDs::menu_pane_toolbar)
             )
            m_manager.GetPane(name).MinimizeButton(true);
#endif
          // Give the pane's window an accessible name: without it a screen
          // reader announces every sidebar as an unnamed "panel". The default
          // wxWindowAccessible reports the window's label as its name.
          if(m_manager.GetPane(name).window != nullptr)
            m_manager.GetPane(name).window->SetLabel(m_sidebarCaption[paneId]);
        }
    }
#ifdef USE_WEBVIEW
  // The loop above makes every sidebar's best and floating size its minimum
  // size. The help sidebar's minimum is kept small so that it can be resized
  // wherever it is docked (GH #2711), which would make it open as a tiny
  // pane, so it starts out at a size a manual page can be read at instead.
  if(m_helpPane != nullptr)
    m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_help])
      .BestSize(m_helpPane->PreferredSize())
      .FloatingSize(m_helpPane->PreferredSize());
#endif
  // Same for the attachments sidebar: its minimum height is small so that it
  // can be docked below the worksheet as a strip of thumbnails.
  if(m_attachmentsSidebar != nullptr)
    m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_attachments])
      .BestSize(m_attachmentsSidebar->PreferredSize())
      .FloatingSize(m_attachmentsSidebar->PreferredSize());

  // We still have no wizard we can show => hide the wizard until it is invoked.
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_wizard]).Show(false);
  // The xml inspector slows down everything => close it at startup
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_xmlInspector]).Show(false);
  // Like the xml inspector, this is a diagnostic view => not in the way
  // until it is actually asked for. A pane AddPane()d with no explicit
  // Show(false) starts out visible, and one that is not in the user's
  // stored perspective yet (every existing config, since this pane is new)
  // does not get hidden by LoadPerspective() either.
#ifdef WXM_USE_AI_TOOLS
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_aiMonitor]).Show(false);
#endif
#ifdef USE_WEBVIEW
  // The help browser is only created once something asks for help, so at
  // startup the help sidebar is an empty panel, even if the stored
  // perspective says it was open when wxMaxima was last closed => keep it
  // hidden until F1, "Help on", Maxima's ? or the like put help into it
  // (they all show the pane themselves).
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_help]).Show(false);
#endif
  // The unicode selector needs loads of time for starting up
  // => close it at startup
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_unicode]).Show(false);

  // It somehow is possible to hide the Maxima worksheet - which renders
  // wxMaxima basically useless => force it to be enabled.
  // A center pane's dock layer, row and position must all be 0 (see
  // wxAuiPaneInfo::IsValid()) -- LoadPerspective() above may have loaded a
  // stale, non-zero value for any of the three from an old saved
  // perspective, so force all three back to 0 explicitly rather than
  // relying on whatever was there before.
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_console]).Show(true)
    .Center()
    .Show(true)
    .CloseButton(false)
    .CaptionVisible(false)
    .TopDockable(true)
    .BottomDockable(true)
    .LeftDockable(true)
    .RightDockable(true)
    .MinSize(wxSize(100, 100))
    .PaneBorder(false)
    .Layer(0)
    .Row(0)
    .Position(0);

  wxm::startup::Mark(wxS("toolbar realised, sidebar properties set"));
  AuiManagerUpdate();
  wxm::startup::Mark(wxS("sidebar layout applied"));

  Bind(wxEVT_MENU_HIGHLIGHT, &wxMaximaFrame::OnMenuStatusText, this);
  Bind(wxEVT_MENU, &wxMaximaFrame::DockAllSidebars, this, EventIDs::menu_pane_dockAll);
  Bind(wxEVT_MENU, &wxMaximaFrame::HideAllSidebars, this, EventIDs::menu_pane_hideall);
  // A pane's close button hides it inside wxAuiManager, bypassing
  // AuiManagerUpdate(); a floating pane doesn't even hide its window (only its
  // frame), so the attachments sidebar wouldn't notice it is gone.
  Bind(wxEVT_AUI_PANE_CLOSE, [this](wxAuiManagerEvent &event) {
    if (m_attachmentsSidebar && event.GetPane() &&
        (event.GetPane()->window == m_attachmentsSidebar))
      m_attachmentsSidebar->SetActive(false);
    event.Skip();
  });
  // The worksheet gets the keyboard focus once the window is shown
  // (wxMaxima::FocusWorksheet()): on MSW focusing it here would activate the
  // window even in a --batch run, which is shown without activating it.
}

std::size_t wxMaximaFrame::CountWindows() {
  size_t numberOfWindows = 0;

  wxWindowList::compatibility_iterator node = wxTopLevelWindows.GetFirst();
  while (node) {
    // Only count windows of the type wxMaxima
    if(dynamic_cast<wxMaximaFrame *>(node->GetData()) != nullptr)
      numberOfWindows++;
    node = node->GetNext();
  }
  return numberOfWindows;
}

wxSize wxMaximaFrame::DoGetBestClientSize() const {
  wxSize size(wxSystemSettings::GetMetric(wxSYS_SCREEN_X) * .6,
              wxSystemSettings::GetMetric(wxSYS_SCREEN_Y) * .6);
  if (size.x < 800)
    size.x = 800;
  if (size.y < 600)
    size.y = 600;
  return size;
}

void wxMaximaFrame::EvaluationQueueLength(int length, int numberOfCommands) {
  if ((length != m_EvaluationQueueLength) ||
      (m_commandsLeftInCurrentCell != numberOfCommands)) {
    m_updateEvaluationQueueLengthDisplay = true;
    m_commandsLeftInCurrentCell = numberOfCommands;
    m_EvaluationQueueLength = length;
  }
}

void wxMaximaFrame::UpdateStatusMaximaBusy() {
  // Do not block the events here, before we even know that the update is
  // needed. It causes a request for an idle event and causes constant idle
  // processing cpu use when wxMaxima is sitting idle.
  if ((m_StatusMaximaBusy != m_StatusMaximaBusy_next) ||
      (m_forceStatusbarUpdate) ||
      (!m_bytesReadDisplayTimer.IsRunning() &&
       (m_session->m_bytesFromMaxima != m_bytesFromMaxima_last) &&
       (m_StatusMaximaBusy_next == StatusBar::MaximaStatus::transferring))) {
    m_StatusMaximaBusy = m_StatusMaximaBusy_next;
    m_statusBar->UpdateStatusMaximaBusy(m_StatusMaximaBusy, m_session->m_bytesFromMaxima);
#if wxUSE_TASKBARICON
    if (m_trayIcon)
      m_trayIcon->UpdateStatus(m_StatusMaximaBusy);
#endif
    if (!m_StatusSaving) {
      switch (m_StatusMaximaBusy) {
      case StatusBar::MaximaStatus::process_wont_start:
      case StatusBar::MaximaStatus::userinput:
      case StatusBar::MaximaStatus::sending:
        m_bytesFromMaxima_last = 0;
        break;
      case StatusBar::MaximaStatus::waiting:
      case StatusBar::MaximaStatus::maximaerror:
        m_bytesFromMaxima_last = 0;
        if(GetWorksheet())
          {
            GetWorksheet()->SetWorkingGroup(nullptr);
            // If we evaluated a cell that produces no output we still want the
            // cell to be unselected after evaluating it.
            if (GetWorksheet()->FollowEvaluation())
              GetWorksheet()->ClearSelection();
          }
        // We don't evaluate any cell right now.
        break;
      case StatusBar::MaximaStatus::calculating:
        m_bytesFromMaxima_last = 0;
        break;
      case StatusBar::MaximaStatus::transferring:
        m_bytesFromMaxima_last = m_session->m_bytesFromMaxima;
        m_bytesReadDisplayTimer.StartOnce(300);
        break;
      case StatusBar::MaximaStatus::parsing:
      case StatusBar::MaximaStatus::debugging:
      case StatusBar::MaximaStatus::lispmode:
      case StatusBar::MaximaStatus::disconnected:
      case StatusBar::MaximaStatus::wait_for_start:
      case StatusBar::MaximaStatus::waitingForAuth:
      case StatusBar::MaximaStatus::waitingForPrompt:
        m_bytesFromMaxima_last = 0;
        break;
      }
    }
  }
  m_forceStatusbarUpdate = false;
}

void wxMaximaFrame::StatusSaveStart() {
  m_forceStatusbarUpdate = true;
  m_StatusSaving = true;
}

void wxMaximaFrame::StatusSaveFinished() {
  m_forceStatusbarUpdate = true;
}

void wxMaximaFrame::StatusExportStart() {
  m_forceStatusbarUpdate = true;
  m_StatusSaving = true;
  StatusText(_("Exporting..."));
}

void wxMaximaFrame::StatusExportFinished() {
  m_forceStatusbarUpdate = true;
  m_StatusSaving = false;
  StatusText(_("Export successful."));
}

void wxMaximaFrame::StatusSaveFailed() {
  m_forceStatusbarUpdate = true;
  m_StatusSaving = false;
  StatusText(_("Saving failed."));
}

void wxMaximaFrame::StatusExportFailed() {
  m_forceStatusbarUpdate = true;
  m_StatusSaving = false;
  StatusText(_("Export failed."));
}

std::vector<wxMaximaFrame *> wxMaximaFrame::m_frames;

void wxMaximaFrame::UpdateAllTabBars() {
  for (auto *frame : m_frames)
    frame->UpdateTabBarVisibility();
}

wxMaximaFrame::~wxMaximaFrame() {
  std::erase(m_frames, this);
  UpdateAllTabBars();
  wxString perspective = m_manager.SavePerspective();
  wxConfig::Get()->Write(wxS("AUI/perspective"), perspective);
  wxConfig::Get()->Flush();

  // Child windows are normally destroyed by the wxWindow base class
  // destructor - i.e. AFTER this class's members, GetConfiguration() included.
  // The worksheet's destructor (and the destructors of the cells it owns)
  // still dereferences that configuration, so it must not outlive it:
  // destroy the worksheet deterministically while the configuration is
  // whole. (Destroy() on a non-top-level child deletes it immediately and
  // unlinks it from the frame, so the base class won't destroy it twice.)
  // The dockable find pane (GH #2249) has the same problem: it uses
  // m_findPaneData, which is a member of this class -- destroyed with the rest of the members, before
  // the base class destructor would otherwise get around to destroying this
  // child window. Destroy it here, deterministically, while m_findPaneData
  // is still alive.
  if (FindReplacePane *findPane = GetWorksheet()->m_findPane) {
    m_manager.DetachPane(findPane);
    findPane->Destroy();
    for (auto *session : Sessions())
      if (session->GetWorksheet())
        session->GetWorksheet()->m_findPane = nullptr;
  }
  m_manager.DetachPane(m_notebook);
  // Removing the page in front makes the notebook bring another one to the
  // front, and tell us. Handling that would show that tab's state in this
  // window, by calls that wxMaxima implements -- and wxMaxima's part of this
  // object is already gone: "pure virtual method called", and wxMaxima
  // aborted on closing a window whose tab in front wasn't the last one.
  m_notebook->Unbind(wxEVT_AUINOTEBOOK_PAGE_CHANGED,
                     &wxMaximaFrame::OnNotebookPageChanged, this);
  for (auto *session : Sessions()) {
    Worksheet *worksheet = session->GetWorksheet();
    if (!worksheet)
      continue;
    const int page = PageOf(*session);
    if (page != wxNOT_FOUND)
      m_notebook->RemovePage(page);
    worksheet->m_windowFindDialog = nullptr;
    session->SetWorksheet(nullptr);
    worksheet->Destroy();
  }
}

std::vector<wxMaximaFrame::SessionTab> wxMaximaFrame::MakeFirstTab() {
  std::vector<SessionTab> tabs;
  tabs.push_back({nullptr, std::make_unique<WorksheetSession>()});
  return tabs;
}

void wxMaximaFrame::SetAttentionCallback([[maybe_unused]] Worksheet &worksheet) {
#if wxUSE_TASKBARICON
  // The tray icon only appears while a notification the user hasn't seen yet
  // is pending, see TrayIcon's class documentation.
  worksheet.SetAttentionCallback([this](bool needed) {
    if (m_trayIcon)
      m_trayIcon->SetAttentionNeeded(needed);
  });
#endif
}

void wxMaximaFrame::AddWorksheetPage(WorksheetSession &session) {
  auto *worksheet = new Worksheet(m_notebook, wxID_ANY, &session.GetConfiguration());
  session.SetWorksheet(worksheet);
  worksheet->m_windowFindDialog = &m_findDialog;
  // The toolbar and the find pane are the window's: every worksheet uses the
  // ones the first was given.
  if (m_frontSession && (m_frontSession != &session) && m_frontSession->GetWorksheet()) {
    worksheet->m_mainToolBar = m_frontSession->GetWorksheet()->m_mainToolBar;
    worksheet->m_findPane = m_frontSession->GetWorksheet()->m_findPane;
  }
  SetAttentionCallback(*worksheet);
  m_notebook->AddPage(worksheet, _("untitled"));
  UpdateTabBarVisibility();
}

void wxMaximaFrame::SelectNeighbourTab(int step) {
  const int pages = static_cast<int>(m_notebook->GetPageCount());
  if (pages < 2)
    return;
  // Go by the order the tabs are shown in, which the user can change by
  // dragging a tab, not by the order the worksheets were opened in.
  int page = m_notebook->GetSelection();
  if (page == wxNOT_FOUND)
    page = 0;
  page = ((page + step) % pages + pages) % pages;
  if (WorksheetSession *session = SessionOnPage(page))
    SelectSession(*session);
}

WorksheetSession &wxMaximaFrame::AddSession() {
  m_tabs.push_back({nullptr, std::make_unique<WorksheetSession>()});
  SessionTab &tab = m_tabs.back();
  tab.window = std::make_unique<SessionWindowProxy>(*this, *tab.session);
  tab.session->SetWindow(tab.window.get());
  AddWorksheetPage(*tab.session);
  return *tab.session;
}

void wxMaximaFrame::RemoveSession(WorksheetSession &session) {
  auto tab = std::ranges::find_if(m_tabs, [&session](const SessionTab &t) {
    return t.session.get() == &session;});
  if (tab == m_tabs.end())
    return;
  if (m_tabs.size() > 1 && IsFrontSession(session)) {
    // Another tab comes to the front first, so that nothing ever has to
    // show a session that is half gone.
    const int page = PageOf(session);
    const int next = (page > 0) ? page - 1 : 1;
    if (WorksheetSession *other = SessionOnPage(next))
      SelectSession(*other);
  }
  if (m_session == &session)
    m_session = m_frontSession;
  if (Worksheet *worksheet = session.GetWorksheet()) {
    const int page = PageOf(session);
    if (page != wxNOT_FOUND)
      m_notebook->RemovePage(page);
    // The toolbar and the find pane and dialog are the window's, not this
    // worksheet's.
    worksheet->m_mainToolBar = nullptr;
    worksheet->m_findPane = nullptr;
    worksheet->m_windowFindDialog = nullptr;
    session.SetWorksheet(nullptr);
    worksheet->Destroy();
  }
  m_tabs.erase(tab);
  UpdateTabBarVisibility();
}

wxMaximaFrame::SessionTab wxMaximaFrame::ReleaseSession(WorksheetSession &session) {
  auto tab = std::ranges::find_if(m_tabs, [&session](const SessionTab &t) {
    return t.session.get() == &session;});
  if ((tab == m_tabs.end()) || (m_tabs.size() < 2))
    return {};
  if (IsFrontSession(session)) {
    const int page = PageOf(session);
    const int next = (page > 0) ? page - 1 : 1;
    if (WorksheetSession *other = SessionOnPage(next))
      SelectSession(*other);
  }
  if (m_session == &session)
    m_session = m_frontSession;
  if (Worksheet *worksheet = session.GetWorksheet()) {
    const int page = PageOf(session);
    if (page != wxNOT_FOUND)
      m_notebook->RemovePage(page);
    // The find dialog stays with this window, for its other worksheets.
    worksheet->m_mainToolBar = nullptr;
    worksheet->m_findPane = nullptr;
    worksheet->m_windowFindDialog = nullptr;
    worksheet->Hide();
  }
  SessionTab released = std::move(*tab);
  m_tabs.erase(tab);
  UpdateTabBarVisibility();
  return released;
}

WorksheetSession &wxMaximaFrame::AdoptSession(SessionTab released) {
  m_tabs.push_back({nullptr, std::move(released.session)});
  SessionTab &tab = m_tabs.back();
  auto proxy = std::make_unique<SessionWindowProxy>(*this, *tab.session);
  // What the old window showed of the tab is what this one has to show now.
  // The old proxy dies at the end of this function, once the session uses
  // the new one.
  if (const auto *previous = dynamic_cast<const SessionWindowProxy *>(released.window.get()))
    proxy->TakeOver(*previous);
  SessionWindowProxy &newProxy = *proxy;
  tab.window = std::move(proxy);
  tab.session->SetWindow(tab.window.get());
  if (Worksheet *worksheet = tab.session->GetWorksheet()) {
    worksheet->Reparent(m_notebook);
    worksheet->m_windowFindDialog = &m_findDialog;
    if (m_frontSession && m_frontSession->GetWorksheet()) {
      worksheet->m_mainToolBar = m_frontSession->GetWorksheet()->m_mainToolBar;
      worksheet->m_findPane = m_frontSession->GetWorksheet()->m_findPane;
    }
    SetAttentionCallback(*worksheet);
    m_notebook->AddPage(worksheet, _("untitled"));
    worksheet->Show();
  }
  // A tab whose Maxima is busy says so in this window's tab bar, too.
  newProxy.MarkTab();
  UpdateTabBarVisibility();
  return *tab.session;
}

void wxMaximaFrame::SelectSession(WorksheetSession &session) {
  const int page = PageOf(session);
  if (page == wxNOT_FOUND)
    return;
  if (m_notebook->GetSelection() != page)
    m_notebook->SetSelection(page); // Sends wxEVT_AUINOTEBOOK_PAGE_CHANGED
  if (!IsFrontSession(session)) {
    // SetSelection() doesn't send the event on every port and version.
    const bool actingWasFront = (m_session == m_frontSession);
    m_frontSession = &session;
    if (actingWasFront)
      m_session = &session;
    FrontSessionChanged();
  }
}

int wxMaximaFrame::PageOf(const WorksheetSession &session) const {
  if (!m_notebook || !session.GetWorksheet())
    return wxNOT_FOUND;
  return m_notebook->GetPageIndex(session.GetWorksheet());
}

WorksheetSession *wxMaximaFrame::SessionOnPage(int page) {
  if (!m_notebook || (page < 0) || (static_cast<std::size_t>(page) >= m_notebook->GetPageCount()))
    return nullptr;
  wxWindow *window = m_notebook->GetPage(page);
  for (auto &tab : m_tabs)
    if (tab.session->GetWorksheet() == window)
      return tab.session.get();
  return nullptr;
}

std::vector<WorksheetSession *> wxMaximaFrame::Sessions() {
  std::vector<WorksheetSession *> sessions;
  sessions.reserve(m_tabs.size());
  for (auto &tab : m_tabs)
    sessions.push_back(tab.session.get());
  return sessions;
}

void wxMaximaFrame::SetTabLabel(const wxString &label) {
  const int page = PageOf(*m_session);
  if (page != wxNOT_FOUND)
    m_notebook->SetPageText(page, label);
}

void wxMaximaFrame::SetTabStatus(const WorksheetSession &session,
                                 StatusBar::MaximaStatus status) {
  const int page = PageOf(session);
  if ((page == wxNOT_FOUND) || !m_statusBar)
    return;
  if (!StatusBar::StatusMarksTab(status)) {
    m_notebook->SetPageBitmap(page, wxBitmapBundle());
    return;
  }
  // The status bar's icons are as tall as the status bar. Shrunk to the
  // height of the tab's text, an icon appearing doesn't make the tab bar
  // grow, which would shift the worksheet down by a few pixels each time.
  const int height = m_notebook->GetCharHeight();
  auto &icon = m_tabStatusIcons[static_cast<int>(status)];
  if (!icon.IsOk() || (icon.GetHeight() != height)) {
    wxImage image = m_statusBar->GetTrayIconBitmap(status).ConvertToImage();
    if (!image.IsOk())
      return;
    if (image.GetHeight() != height)
      image.Rescale(std::max(1, image.GetWidth() * height / std::max(1, image.GetHeight())),
                    height, wxIMAGE_QUALITY_HIGH);
    icon = wxBitmap(image);
  }
  m_notebook->SetPageBitmap(page, wxBitmapBundle(icon));
}

void wxMaximaFrame::OnNotebookPageChanged(wxAuiNotebookEvent &event) {
  event.Skip();
  WorksheetSession *session = SessionOnPage(event.GetSelection());
  if (!session || IsFrontSession(*session))
    return;
  const bool actingWasFront = (m_session == m_frontSession);
  m_frontSession = session;
  if (actingWasFront)
    m_session = session;
  FrontSessionChanged();
}

void wxMaximaFrame::FrontSessionChanged() {
  if (SessionWindowProxy *proxy = m_frontSession ? ProxyOf(*m_frontSession) : nullptr)
    proxy->ShowInFront();
}

void wxMaximaFrame::UpdateTabBarVisibility() {
  if (!m_notebook)
    return;
  // A tab bar for one worksheet would only cost room (Gunter, GH #2883).
  const bool severalTabs = (m_notebook->GetPageCount() > 1);
  // A single tab is shown only while it could be dragged to another window.
  m_notebook->SetTabCtrlHeight((severalTabs || (m_frames.size() > 1)) ? -1 : 0);
  // Called from the constructor before the menus exist, too.
  if (m_MenuBar) {
    m_MenuBar->Enable(EventIDs::menu_next_tab, severalTabs);
    m_MenuBar->Enable(EventIDs::menu_previous_tab, severalTabs);
    m_MenuBar->Enable(EventIDs::menu_tab_to_window, severalTabs);
  }
}

void wxMaximaFrame::CloseWindow() {
  if (SessionCount() <= 1) {
    Close();
    return;
  }
  WorksheetSession *session = m_session;
  CallAfter([this, session] {
    for (auto *s : Sessions())
      if (s == session) {
        CloseTab(*s);
        return;
      }
  });
}
#include <wx/taskbarbutton.h>
void wxMaximaFrame::SetupFileMenu() {
  m_FileMenu = new wxMenu;
  m_FileMenu->Append(wxID_NEW, _("New\tCtrl+N"), _("Open a new worksheet"));
  m_FileMenu->Append(wxID_OPEN, _("&Open...\tCtrl+O"), _("Open a document"));
  m_recentDocumentsMenu = new wxMenu();
  m_FileMenu->Append(EventIDs::menu_recent_documents, _("Open recent"),
                     m_recentDocumentsMenu);
  m_unsavedDocumentsMenu = new wxMenu();
  m_FileMenu->Append(EventIDs::menu_unsaved_documents, _("Recover unsaved"),
                     m_unsavedDocumentsMenu);
  m_FileMenu->AppendSeparator();
  m_FileMenu->Append(wxID_CLOSE, _("Close\tCtrl+W"), _("Close window"),
                     wxITEM_NORMAL);
  m_FileMenu->Append(wxID_SAVE, _("&Save\tCtrl+S"), _("Save document"));
  m_FileMenu->Append(wxID_SAVEAS, _("Save As...\tShift+Ctrl+S"), _("Save document as"));
  m_FileMenu->Append(EventIDs::menu_load_id, _("&Load Package...\tCtrl+L"),
                     _("Load a Maxima package file"), wxITEM_NORMAL);
  m_recentPackagesMenu = new wxMenu();
  m_FileMenu->Append(EventIDs::menu_recent_packages, _("Load Recent Package"),
                     m_recentPackagesMenu);
  m_FileMenu->Append(EventIDs::menu_batch_id, _("&Batch File...\tCtrl+B"),
                     _("Load a Maxima file using the batch command"),
                     wxITEM_NORMAL);
  m_FileMenu->Append(EventIDs::menu_compare_files, _("Compare files..."),
                     _("Show the differences between 2 or 3 files"));
  m_FileMenu->Append(EventIDs::menu_export_html, _("&Export..."),
                     _("Export document to a HTML or LaTeX file"),
                     wxITEM_NORMAL);
  m_FileMenu->AppendSeparator();
  m_FileMenu->Append(wxID_PRINT, _("&Print...\tCtrl+P"), _("Print document"));

  m_FileMenu->AppendSeparator();
  m_FileMenu->Append(wxID_EXIT, _("E&xit\tCtrl+Q"), _("Quit wxMaxima"));

  m_FileMenu->AppendSeparator();
  m_FileMenu->Append(EventIDs::menu_jump_to_uuid, _("Jump to UUID..."),
                     _("Scroll to a cell with a certain UUID"));
  m_MenuBar->Append(m_FileMenu, _("&File"));
}

void wxMaximaFrame::SetupEditMenu() {
  m_EditMenu = new wxMenu;
  m_EditMenu->Append(wxID_UNDO, _("Undo\tCtrl+Z"), _("Undo last change"),
                     wxITEM_NORMAL);
  m_EditMenu->Append(wxID_REDO, _("Redo\tCtrl+Y"), _("Redo last change"),
                     wxITEM_NORMAL);
  m_EditMenu->AppendSeparator();
  m_EditMenu->Append(wxID_CUT, _("Cut\tCtrl+X"), _("Cut selection"),
                     wxITEM_NORMAL);
  m_EditMenu->Append(wxID_COPY, _("&Copy\tCtrl+C"), _("Copy selection"));
  m_EditMenu->Append(EventIDs::menu_copy_text_from_worksheet,
                     _("Copy as Text\tCtrl+Shift+C"),
                     _("Copy selection from document as text"), wxITEM_NORMAL);
  m_EditMenu->Append(
                     EventIDs::menu_copy_matlab_from_worksheet, _("Copy for Octave/Matlab"),
                     _("Copy selection from document in Matlab format"), wxITEM_NORMAL);
  m_EditMenu->Append(
                     EventIDs::menu_copy_fricas_from_worksheet, _("Copy for FriCAS"),
                     _("Copy selection from document as FriCAS code"), wxITEM_NORMAL);
  m_EditMenu->Append(EventIDs::menu_copy_tex_from_worksheet, _("Copy as LaTeX"),
                     _("Copy selection from document in LaTeX format"),
                     wxITEM_NORMAL);
  m_EditMenu->Append(EventIDs::menu_copy_typst_from_worksheet, _("Copy as Typst"),
                     _("Copy selection from document in Typst format"),
                     wxITEM_NORMAL);
  m_EditMenu->Append(EventIDs::popid_copy_mathml, _("Copy as MathML"),
                     _("Copy selection from document in a MathML format many "
                       "word processors can display as 2d equation"),
                     wxITEM_NORMAL);
  m_EditMenu->Append(EventIDs::menu_copy_as_bitmap, _("Copy as Image"),
                     _("Copy selection from document as an image"),
                     wxITEM_NORMAL);
  m_EditMenu->Append(EventIDs::menu_copy_as_svg, _("Copy as SVG"),
                     _("Copy selection from document as an SVG image"),
                     wxITEM_NORMAL);
  m_EditMenu->Append(EventIDs::menu_copy_as_rtf, _("Copy as RTF"),
                     _("Copy selection from document as rtf that a word "
                       "processor might understand"),
                     wxITEM_NORMAL);
#if wxUSE_ENH_METAFILE
  m_EditMenu->Append(EventIDs::menu_copy_as_emf, _("Copy as EMF"),
                     _("Copy selection from document as an Enhanced Metafile"),
                     wxITEM_NORMAL);
#endif
  m_EditMenu->Append(wxID_PASTE, _("Paste\tCtrl+V"),
                     _("Paste text from clipboard"), wxITEM_NORMAL);
  m_EditMenu->Append(EventIDs::menu_paste_math_as_maxima,
                     _("Paste LaTeX/MathML as Maxima Code"),
                     _("Convert a LaTeX or MathML formula from the clipboard "
                       "to a Maxima command"),
                     wxITEM_NORMAL);
  m_EditMenu->AppendSeparator();
  m_EditMenu->Append(wxID_FIND, _("Find\tCtrl+F"), _("Find and replace"),
                     wxITEM_NORMAL);
  m_EditMenu->AppendSeparator();
  m_EditMenu->Append(wxID_SELECTALL, _("Select All\tCtrl+A"), _("Select all"),
                     wxITEM_NORMAL);
  m_EditMenu->Append(EventIDs::menu_copy_to_file, _("Save Selection to Image..."),
                     _("Save selection from document to an image file"),
                     wxITEM_NORMAL);
  m_EditMenu->AppendSeparator();
  m_EditMenu->Append(
                     EventIDs::popid_comment_selection, _("Comment selection\tCtrl+/"),
                     _("Comment out the currently selected text"), wxITEM_NORMAL);
  m_EditMenu->AppendSeparator();
  m_EditMenu->Append(EventIDs::menu_page_settings, _("Page Settings..."),
                     _("The paper this document is printed and exported to PDF on"),
                     wxITEM_NORMAL);
#if defined __WXOSX__
  // is it really necessary to name the menu on OSX other as the default?
  m_EditMenu->Append(wxID_PREFERENCES, _("Preferences...\tCtrl+,"), _("Configure wxMaxima"));
#else
  m_EditMenu->Append(wxID_PREFERENCES, _("C&onfigure"), _("Configure wxMaxima"));
#endif
  m_MenuBar->Append(m_EditMenu, _("&Edit"));
}

void wxMaximaFrame::SetupViewMenu() {
  m_viewMenu = new wxMenu;
  // Sidebars
  m_Maxima_Panes_Sub = new wxMenu;
  m_Maxima_Panes_Sub->AppendCheckItem(EventIDs::menu_pane_math,
                                      _("General Math\tAlt+Shift+M"));
  m_Maxima_Panes_Sub->AppendCheckItem(EventIDs::menu_pane_stats,
                                      _("Statistics\tAlt+Shift+S"));
  m_Maxima_Panes_Sub->AppendCheckItem(EventIDs::menu_pane_greek,
                                      _("Greek Letters\tAlt+Shift+G"));
  m_Maxima_Panes_Sub->AppendCheckItem(EventIDs::menu_pane_symbols,
                                      _("Symbols\tAlt+Shift+Y"));
  m_Maxima_Panes_Sub->AppendCheckItem(EventIDs::menu_pane_unicode,
                                      _("Unicode chars\tAlt+Shift+U"));
  m_Maxima_Panes_Sub->AppendCheckItem(EventIDs::menu_pane_history,
                                      _("History\tAlt+Shift+I"));
  m_Maxima_Panes_Sub->AppendCheckItem(EventIDs::menu_pane_structure,
                                      _("Table of Contents\tAlt+Shift+T"));
  m_Maxima_Panes_Sub->AppendCheckItem(EventIDs::menu_pane_format,
                                      _("Insert Cell\tAlt+Shift+C"));
  m_Maxima_Panes_Sub->AppendCheckItem(EventIDs::menu_pane_draw, _("Plot using Draw"));
  m_Maxima_Panes_Sub->AppendCheckItem(EventIDs::menu_pane_find,
                                      _("Find and Replace (if set to dockable)"));

#ifdef USE_WEBVIEW
  m_Maxima_Panes_Sub->AppendCheckItem(EventIDs::menu_pane_help,
                                      _("The integrated help browser"));
#endif
  m_Maxima_Panes_Sub->AppendCheckItem(EventIDs::menu_pane_variables, _("Variables"));
  // The menu is made before the sidebars; the sidebar exists if the worksheet does.
  if (GetWorksheet())
    m_Maxima_Panes_Sub->AppendCheckItem(EventIDs::menu_pane_attachments,
                                        _("Attachments and Plots"));
#ifdef WXM_USE_AI_TOOLS


  if (AiProvider::SecretStoreAvailable()) {
    m_Maxima_Panes_Sub->AppendCheckItem(EventIDs::menu_pane_aichat, _("AI Chat"));
    m_Maxima_Panes_Sub->AppendCheckItem(EventIDs::menu_pane_aiMonitor,
                                        _("AI Connection Monitor"));
  }
#endif
  m_Maxima_Panes_Sub->AppendCheckItem(EventIDs::menu_pane_xmlInspector,
                                      _("Raw XML monitor"));
  m_Maxima_Panes_Sub->AppendCheckItem(EventIDs::menu_pane_performance,
                                      _("Performance Monitor"));
  m_Maxima_Panes_Sub->AppendSeparator();
  m_Maxima_Panes_Sub->Append(EventIDs::menu_pane_dockAll, _("Dock all Sidebars"));
  m_Maxima_Panes_Sub->AppendSeparator();
  m_Maxima_Panes_Sub->AppendCheckItem(ToolBar::tb_hideCode,
                                      _("Hide Code Cells\tAlt+Ctrl+H"));
  m_Maxima_Panes_Sub->Append(EventIDs::menu_pane_hideall,
                             _("Hide all Sidebars\tAlt+Shift+-"),
                             _("Hide all panes"), wxITEM_NORMAL);

  m_viewMenu->Append(wxWindow::NewControlId(), _("Sidebars"), m_Maxima_Panes_Sub,
                     _("All visible sidebars"));
  m_viewMenu->AppendSeparator();

  // equation display type submenu
  m_equationTypeMenuMenu = new wxMenu;
  m_equationTypeMenuMenu->AppendRadioItem(EventIDs::menu_math_as_1D_ASCII,
                                          _("as 1D ASCII"),
                                          _("Show equations in their linear form"));
  m_equationTypeMenuMenu->AppendRadioItem(EventIDs::menu_math_as_2D_ASCII,
                                          _("as ASCII Art"),
                                          _("2D equations using ASCII Art"));
  m_equationTypeMenuMenu->AppendRadioItem(EventIDs::menu_math_as_2D_UNICODE,
                                          _("as ASCII+Unicode Art"),
                                          _("2D equations using ASCII Art with unicode characters, if available"));
  m_equationTypeMenuMenu->AppendRadioItem(EventIDs::menu_math_as_graphics, _("in 2D"),
                                          _("Nice Graphical Equations"));
  m_equationTypeMenuMenu->AppendSeparator();
  m_equationTypeMenuMenu->Append(EventIDs::internalRepresentation, _("Show lisp representation"),
                                 _("Display an expression as maxima's internal "
                                   "lisp representation"));
  m_equationTypeMenuMenu->Append(EventIDs::wxMathML, _("Show XML representation"),
                                 _("Display an expression as wxMaxima's internal "
                                   "XML representation"));
  m_equationTypeMenuMenu->Check(EventIDs::menu_math_as_graphics, true);

  m_viewMenu->Append(wxWindow::NewControlId(), _("Display equations"), m_equationTypeMenuMenu,
                     _("How to display new equations"));

  m_autoSubscriptMenu = new wxMenu;
  m_autoSubscriptMenu->AppendRadioItem(
                                       EventIDs::menu_alwaysAutosubscript, _("Always after underscores"),
                                       _("Always autosubscript after an underscore"));
  m_autoSubscriptMenu->AppendRadioItem(
                                       EventIDs::menu_defaultAutosubscript, _("Only Integers and single letters"),
                                       _("Autosubscript numbers and text following single letters"));
  m_autoSubscriptMenu->AppendRadioItem(
                                       EventIDs::menu_noAutosubscript, _("Never"),
                                       _("Don't autosubscript after an underscore"));
  m_autoSubscriptMenu->Check(EventIDs::menu_defaultAutosubscript, true);
  m_autoSubscriptMenu->AppendSeparator();
  m_autoSubscriptMenu->Append(EventIDs::menu_autosubscriptIndividual,
                              _("Always display this variable with subscript"));
  m_autoSubscriptMenu->Append(EventIDs::menu_noAutosubscriptIndividual,
                              _("Never display this variable with subscript"));
  m_autoSubscriptMenu->Append(
                              EventIDs::menu_declareAutosubscript,
                              _("Declare Text to always be displayed as subscript"));

  m_viewMenu->Append(wxWindow::NewControlId(), _("Autosubscript"), m_autoSubscriptMenu,
                     _("Autosubscript chars after an underscore"));
  m_roundedMatrixParensMenu = new wxMenu;
  m_roundedMatrixParensMenu->AppendRadioItem(
                                             EventIDs::menu_roundedMatrixParens, _("Rounded"),
                                             _("Use rounded parenthesis for matrices"));
  m_roundedMatrixParensMenu->AppendRadioItem(
                                             EventIDs::menu_squareMatrixParens, _("Square"),
                                             _("Use square parenthesis for matrices"));
  m_roundedMatrixParensMenu->AppendRadioItem(
                                             EventIDs::menu_angledMatrixParens, _("Angles"),
                                             _("Use \"<\" and \">\" as parenthesis for matrices"));
  m_roundedMatrixParensMenu->AppendRadioItem(
                                             EventIDs::menu_straightMatrixParens, _("Straight lines"),
                                             _("Use vertical lines instead of parenthesis for matrices"));
  m_roundedMatrixParensMenu->AppendRadioItem(
                                             EventIDs::menu_noMatrixParens, _("None"), _("Don't use parenthesis for matrices"));
  m_viewMenu->Append(wxWindow::NewControlId(), _("Matrix parenthesis"),
                     m_roundedMatrixParensMenu,
                     _("Choose the parenthesis type for Matrices"));
  m_viewMenu->AppendCheckItem(EventIDs::menu_stringdisp,
                              _("Display string quotation marks"));

  m_viewMenu->AppendSeparator();
  m_viewMenu->AppendCheckItem(EventIDs::menu_page_view, _("Page View"),
                              _("Show the worksheet as wide as the printed page, laid "
                                "out as it will be printed, with the page breaks marked"));
  m_viewMenu->Append(wxID_ZOOM_IN, _("Zoom &In\tCtrl++"), _("Zoom in 10%"));
  m_viewMenu->Append(wxID_ZOOM_OUT, _("Zoom Ou&t\tCtrl+-"), _("Zoom out 10%"));
  // zoom submenu
  m_Edit_Zoom_Sub = new wxMenu;
  m_Edit_Zoom_Sub->Append(EventIDs::menu_zoom_80, wxS("80%"), _("Set zoom to 80%"),
                          wxITEM_NORMAL);
  m_Edit_Zoom_Sub->Append(wxID_ZOOM_100, wxS("100%"), _("Set zoom to 100%"),
                          wxITEM_NORMAL);
  m_Edit_Zoom_Sub->Append(EventIDs::menu_zoom_120, wxS("120%"), _("Set zoom to 120%"),
                          wxITEM_NORMAL);
  m_Edit_Zoom_Sub->Append(EventIDs::menu_zoom_150, wxS("150%"), _("Set zoom to 150%"),
                          wxITEM_NORMAL);
  m_Edit_Zoom_Sub->Append(EventIDs::menu_zoom_200, wxS("200%"), _("Set zoom to 200%"),
                          wxITEM_NORMAL);
  m_Edit_Zoom_Sub->Append(EventIDs::menu_zoom_300, wxS("300%"), _("Set zoom to 300%"),
                          wxITEM_NORMAL);

  m_viewMenu->Append(wxWindow::NewControlId(), _("Set Zoom"), m_Edit_Zoom_Sub, _("Set Zoom"));
#ifdef __UNIX__
  m_viewMenu->Append(EventIDs::menu_fullscreen, _("Full Screen\tF11"),
                     _("Toggle full screen editing"), wxITEM_NORMAL);
#else
  m_viewMenu->Append(EventIDs::menu_fullscreen, _("Full Screen\tAlt+Enter"),
                     _("Toggle full screen editing"), wxITEM_NORMAL);
#endif
  m_viewMenu->AppendSeparator();
  // Ctrl+PageUp/PageDown switch tabs in browsers, terminals and editors.
  // Both entries are greyed out while there is only one worksheet, which
  // leaves those keys to the worksheet then (UpdateTabBarVisibility()).
  m_viewMenu->Append(EventIDs::menu_next_tab, _("Next Tab\tCtrl+PgDn"),
                     _("Bring the worksheet in the next tab to the front"));
  m_viewMenu->Append(EventIDs::menu_previous_tab, _("Previous Tab\tCtrl+PgUp"),
                     _("Bring the worksheet in the previous tab to the front"));
  m_viewMenu->Append(EventIDs::menu_tab_to_window, _("Move Tab to New Window"),
                     _("Give the worksheet in front a window of its own; "
                       "dragging its tab out of the window does the same"));
  m_viewMenu->Enable(EventIDs::menu_next_tab, SessionCount() > 1);
  m_viewMenu->Enable(EventIDs::menu_previous_tab, SessionCount() > 1);
  m_viewMenu->Enable(EventIDs::menu_tab_to_window, SessionCount() > 1);
  m_viewMenu->AppendSeparator();
  m_viewMenu->Append(EventIDs::menu_show_logwindow, wxS("Toggle log window"), _("Show or hide the wxMaxima logging window"), wxITEM_NORMAL);
  m_viewMenu->AppendCheckItem(EventIDs::menu_pane_toolbar, _("Main Toolbar\tShift+Alt+B"));
  m_MenuBar->Append(m_viewMenu, _("View"));
}
void wxMaximaFrame::SetupCellMenu() {
  // Cell menu
  m_CellMenu = new wxMenu;
  if(GetWorksheet())
    {
      wxMenuItem *it =
        new wxMenuItem(m_CellMenu, EventIDs::menu_evaluate, _("Evaluate Cell(s)"),
                       _("Evaluate active or selected cell(s)"), wxITEM_NORMAL);
      // it->SetBitmap(GetWorksheet()->m_mainToolBar->GetEvalBitmap(
      //                                                            wxRendererNative::Get().GetCheckBoxSize(this)));
      m_CellMenu->Append(it);
    }
  m_CellMenu->Append(
                     EventIDs::EventIDs::menu_evaluate_all_visible, _("Evaluate All Visible Cells\tCtrl+R"),
                     _("Evaluate all visible cells in the document"), wxITEM_NORMAL);
  if(GetWorksheet())
    {
      wxMenuItem *it = new wxMenuItem(
                                      m_CellMenu, EventIDs::menu_evaluate_all, _("Evaluate All Cells\tCtrl+Shift+R"),
                                      _("Evaluate all cells in the document"), wxITEM_NORMAL);
      // it->SetBitmap(GetWorksheet()->m_mainToolBar->GetEvalAllBitmap(
      //                                                               wxRendererNative::Get().GetCheckBoxSize(this)));
      m_CellMenu->Append(it);
    }
  if(GetWorksheet())
    {
      wxMenuItem *it = new wxMenuItem(
                                      m_CellMenu, ToolBar::tb_evaltillhere,
                                      _("Evaluate Cells Above\tCtrl+Shift+P"),
                                      _("Re-evaluate all cells above the one the cursor is in"),
                                      wxITEM_NORMAL);
      // it->SetBitmap(GetWorksheet()->m_mainToolBar->GetEvalTillHereBitmap(
      //                                                                    wxRendererNative::Get().GetCheckBoxSize(this)));
      m_CellMenu->Append(it);
    }
  if(GetWorksheet())
    {
      wxMenuItem *it = new wxMenuItem(
                                      m_CellMenu, ToolBar::tb_evaluate_rest, _("Evaluate Cells Below"),
                                      _("Re-evaluate all cells below the one the cursor is in"),
                                      wxITEM_NORMAL);/*
      it->SetBitmap(GetWorksheet()->m_mainToolBar->GetEvalRestBitmap(
                                                                     wxRendererNative::Get().GetCheckBoxSize(this)));*/
      m_CellMenu->Append(it);
    }
  m_CellMenu->Append(EventIDs::menu_remove_output, _("Remove All Output"),
                     _("Remove output from input cells"), wxITEM_NORMAL);
  m_CellMenu->AppendSeparator();
  m_CellMenu->Append(EventIDs::menu_insert_previous_input,
                     _("Copy Previous Input\tCtrl+I"),
                     _("Create a new cell with previous input"), wxITEM_NORMAL);
  m_CellMenu->Append(
                     EventIDs::menu_insert_previous_output, _("Copy Previous Output\tCtrl+U"),
                     _("Create a new cell with previous output"), wxITEM_NORMAL);
  m_CellMenu->Append(EventIDs::menu_autocomplete, _("Complete Word\tCtrl+Space"),
                     _("Complete word"), wxITEM_NORMAL);
  m_CellMenu->Append(EventIDs::menu_autocomplete_templates,
                     _("Show Template\tCtrl+Shift+Space"),
                     _("Show function template"), wxITEM_NORMAL);
  m_CellMenu->AppendSeparator();
  wxMenu *insert_sub = new wxMenu;
  insert_sub->Append(EventIDs::menu_insert_input, _("Insert Input &Cell\tCtrl+0"),
                     _("Insert a new input cell"));
  insert_sub->Append(EventIDs::menu_add_comment, _("Insert &Text Cell\tCtrl+1"),
                     _("Insert a new text cell"));
  insert_sub->Append(EventIDs::menu_add_title, _("Insert T&itle Cell\tCtrl+2"),
                     _("Insert a new title cell"));
  insert_sub->Append(EventIDs::menu_add_section, _("Insert &Section Cell\tCtrl+3"),
                     _("Insert a new section cell"));
  insert_sub->Append(EventIDs::menu_add_subsection, _("Insert S&ubsection Cell\tCtrl+4"),
                     _("Insert a new subsection cell"));
  insert_sub->Append(EventIDs::menu_add_subsubsection,
                     _("Insert S&ubsubsection Cell\tCtrl+5"),
                     _("Insert a new subsubsection cell"));
  insert_sub->Append(EventIDs::menu_add_heading5, _("Insert heading5 Cell\tCtrl+6"),
                     _("Insert a new heading5 cell"));
  insert_sub->Append(EventIDs::menu_add_heading6, _("Insert heading6 Cell\tCtrl+7"),
                     _("Insert a new heading6 cell"));
  m_CellMenu->Append(wxWindow::NewControlId(), _("Insert textbased cell"), insert_sub);
  m_CellMenu->Append(EventIDs::menu_insert_image, _("Insert Image..."), _("Insert image"),
                     wxITEM_NORMAL);
  m_CellMenu->Append(EventIDs::menu_insert_attachment, _("Attach File..."),
                     _("Attach a file of any kind to the worksheet. It is saved "
                       "inside the .wxmx file."),
                     wxITEM_NORMAL);
  m_CellMenu->Append(EventIDs::menu_add_pagebreak, _("Insert Page Break"),
                     _("Insert a page break"));
  m_CellMenu->AppendSeparator();
  m_CellMenu->Append(EventIDs::menu_fold_all_cells, _("Fold All\tCtrl+Alt+["),
                     _("Fold all sections"), wxITEM_NORMAL);
  m_CellMenu->Append(EventIDs::menu_unfold_all_cells, _("Unfold All\tCtrl+Alt+]"),
                     _("Unfold all folded sections"), wxITEM_NORMAL);
  m_CellMenu->AppendSeparator();
  m_CellMenu->Append(EventIDs::menu_history_previous, _("Previous Command\tAlt+Up"),
                     _("Recall previous command from history"), wxITEM_NORMAL);
  m_CellMenu->Append(EventIDs::menu_history_next, _("Next Command\tAlt+Down"),
                     _("Recall next command from history"), wxITEM_NORMAL);
  m_CellMenu->AppendSeparator();
  {
    wxMenuItem *item = new wxMenuItem(m_CellMenu,
                                      EventIDs::popid_merge_cells,
                                      _("Merge Cells"));
    item->SetBitmap(ArtProvider::GetCellMergeBundle());
    m_CellMenu->Append(item);
  }
  {
        wxMenuItem *item = new wxMenuItem(m_CellMenu,
                                          EventIDs::popid_divide_cell,
                                          _("Divide Cell"));
        item->SetBitmap(ArtProvider::GetDivideCellBundle());
        m_CellMenu->Append(item);
  }
  m_CellMenu->AppendSeparator();
  m_CellMenu->AppendCheckItem(
                              EventIDs::popid_auto_answer, _("Automatically answer questions"),
                              _("Automatically fill in answers known from the last run"));
  m_CellMenu->Append(EventIDs::popid_forget_answers, _("Forget known answers"),
                     _("Forget the answers wxMaxima remembers from earlier runs"));

  m_MenuBar->Append(m_CellMenu, _("Ce&ll"));
}

void wxMaximaFrame::SetupMaximaMenu() {
  m_MaximaMenu = new wxMenu;

  if(GetWorksheet())
    {
      wxMenuItem *it =
        new wxMenuItem(m_MaximaMenu, EventIDs::menu_interrupt_id, _("&Interrupt\tCtrl+G"),
                       _("Interrupt current computation"), wxITEM_NORMAL);
      // it->SetBitmap(GetWorksheet()->m_mainToolBar->GetInterruptBitmap(
      //                                                                 wxRendererNative::Get().GetCheckBoxSize(this)));
      m_MaximaMenu->Append(it);
    }

  if(GetWorksheet())
    {
      wxMenuItem *it = new wxMenuItem(m_MaximaMenu, ToolBar::menu_restart_id,
                                      _("&Restart Maxima\tCtrl+Alt+R"), _("Restart Maxima"),
                                      wxITEM_NORMAL);
      // it->SetBitmap(GetWorksheet()->m_mainToolBar->GetRestartBitmap(
      //                                                               wxRendererNative::Get().GetCheckBoxSize(this)));
      m_MaximaMenu->Append(it);
    }
  wxMenu *m_undefSub = new wxMenu;
  m_undefSub->Append(EventIDs::menu_kill, _("Delete named object..."),
                      _("Delete all objects with a given name"),
                      wxITEM_NORMAL);
  m_undefSub->AppendSeparator();
  m_undefSub->Append(EventIDs::menu_clear_fun, _("Delete F&unction..."),
                      _("Delete a function"), wxITEM_NORMAL);
  m_undefSub->Append(EventIDs::menu_clear_var, _("Delete V&ariable..."),
                      _("Delete a variable"), wxITEM_NORMAL);
  m_undefSub->AppendSeparator();
  m_undefSub->Append(EventIDs::menu_soft_restart, _("&Clear Memory"),
                      _("Delete all values from memory"), wxITEM_NORMAL);
  m_undefSub->Append(EventIDs::menu_kill_dependencies, _("Clear all dependencies"));
  m_undefSub->Append(EventIDs::menu_kill_values, _("Clear all variables"));
  m_undefSub->Append(EventIDs::menu_kill_functions, _("Clear all functions"));
  m_undefSub->Append(EventIDs::menu_kill_arrays, _("Clear all arrays"));
  m_undefSub->Append(EventIDs::menu_kill_myoptions, _("Reset option variables"));
  m_undefSub->Append(EventIDs::menu_kill_rules, _("Clear all rules"));
  m_undefSub->Append(EventIDs::menu_kill_aliases, _("Clear all aliases"));
  m_undefSub->Append(EventIDs::menu_kill_structures, _("Clear all structures"));
  m_undefSub->Append(EventIDs::menu_kill_labels, _("Clear all labels"));
  m_undefSub->Append(EventIDs::menu_kill_gradefs, _("Clear all gradefs"));
  m_undefSub->Append(EventIDs::menu_kill_props, _("Clear all props"));
  m_undefSub->Append(EventIDs::menu_kill_macros, _("Clear all macros"));
  m_undefSub->Append(EventIDs::menu_kill_let_rule_packages, _("Clear all let rule packages"));
  m_undefSub->Append(EventIDs::menu_garbage_collect, _("Free all unused items now"));
  m_undefSub->Append(EventIDs::menu_room, _("Show used + to-be-freed memory"));
  m_MaximaMenu->Append(wxWindow::NewControlId(), _("Undefine"), m_undefSub);
  wxMenu *m_memorySub = new wxMenu;
  m_memorySub->Append(EventIDs::menu_garbage_collect, _("Free all unused items now"),
                      _("Lisp normally frees memory only when it has time or runs out of space"));
  m_memorySub->Append(EventIDs::menu_room, _("Show used + to-be-freed memory"),
                      _("Lisp normally frees memory only when it has time or runs out of space"));
  m_MaximaMenu->Append(wxWindow::NewControlId(), _("Memory"), m_memorySub);

  m_MaximaMenu->Append(EventIDs::menu_add_path, _("Add to &Path..."), _("Add a directory to search path"));

  m_MaximaMenu->AppendSeparator();
  wxMenu *infolists_sub = new wxMenu;
  infolists_sub->Append(EventIDs::menu_functions, _("&Functions"),
                        _("Show defined functions"), wxITEM_NORMAL);
  infolists_sub->Append(EventIDs::menu_variables, _("&Variables"),
                        _("Show defined variables"), wxITEM_NORMAL);
  infolists_sub->Append(EventIDs::menu_arrays, _("Arrays"));
  infolists_sub->Append(EventIDs::menu_macros, _("Macros"));
  infolists_sub->Append(EventIDs::menu_labels, _("Labels"));
  infolists_sub->Append(EventIDs::menu_myoptions, _("Changed option variables"));
  infolists_sub->Append(EventIDs::menu_rules, _("Rules"));
  infolists_sub->Append(EventIDs::menu_aliases, _("Aliases"));
  infolists_sub->Append(EventIDs::menu_structs, _("Structs"));
  infolists_sub->Append(EventIDs::menu_dependencies, _("Dependencies"));
  infolists_sub->Append(EventIDs::menu_gradefs, _("Gradefs"));
  infolists_sub->Append(EventIDs::menu_let_rule_packages, _("Letrules"));
  m_MaximaMenu->Append(wxWindow::NewControlId(), _("Show user definitions"), infolists_sub);
  m_MaximaMenu->AppendSeparator();
  m_MaximaMenu->AppendCheckItem(EventIDs::menu_time, _("&Time Display"),
                                _("Display time used for evaluation"));
  m_MaximaMenu->Append(
                       EventIDs::menu_display, _("Change &2d Display"),
                       _("Change the 2d display algorithm used to display math output"),
                       wxITEM_NORMAL);
  m_MaximaMenu->Append(EventIDs::menu_texform, _("Display Te&X Form"),
                       _("Display last result in TeX form"), wxITEM_NORMAL);
  m_MaximaMenu->Append(EventIDs::menu_grind, _("Maxima input"),
                       _("Convert a command to maxima code"), wxITEM_NORMAL);

  m_MaximaMenu->AppendSeparator();
  m_MaximaMenu->Append(
                       EventIDs::menu_jumptoerror, _("Jump to last error"),
                       _("Jump to the last cell Maxima has reported an error in."),
                       wxITEM_NORMAL);
  // debugger type submenu
  m_debugTypeMenu = new wxMenu;
  m_debugTypeMenu->AppendRadioItem(EventIDs::menu_debugmode_off, _("Never"));
  m_debugTypeMenu->AppendRadioItem(EventIDs::menu_debugmode_lisp, _("On lisp errors"));
  m_debugTypeMenu->AppendRadioItem(EventIDs::menu_debugmode_all, _("On all errors"));
  m_debugTypeMenu->Check(EventIDs::menu_debugmode_off, true);
  m_MaximaMenu->Append(EventIDs::menu_debugmode, _("Debugger trigger"), m_debugTypeMenu,
                       _("When to invoke the lisp compiler's debugger"));
  m_MaximaMenu->Enable(EventIDs::menu_debugmode, false);

  wxMenu *programMenu = new wxMenu;
  programMenu->Append(EventIDs::menu_for, _("For loop..."));
  programMenu->Append(EventIDs::menu_while, _("While loop..."));
  programMenu->Append(EventIDs::menu_list_do_for_each_element, _("do for each element"));
  programMenu->AppendSeparator();
  programMenu->Append(EventIDs::menu_block, _("Program block with local variables..."));
  programMenu->Append(EventIDs::menu_block_noLocal,
                      _("Program block, no local variables..."));
  programMenu->Append(EventIDs::menu_return, _("Return from current block/loop..."));
  programMenu->Append(EventIDs::menu_local, _("Make function local..."));
  programMenu->AppendSeparator();
  programMenu->Append(EventIDs::menu_def_fun, _("Define function..."));
  m_MaximaMenu->Append(EventIDs::menu_fun_def, _("Show function &Definition..."),
                       _("Show definition of a function"), wxITEM_NORMAL);
  programMenu->Append(EventIDs::menu_lambda, _("unnamed function (lambda)..."));
  programMenu->Append(EventIDs::menu_compile, _("Compile function..."));
  programMenu->Append(EventIDs::menu_paramType, _("Define parameter type..."));
  programMenu->Append(EventIDs::menu_trace, _("Trace a function..."));
  programMenu->Append(EventIDs::menu_def_macro, _("Define macro..."));
  programMenu->Append(EventIDs::menu_def_variable, _("Define variable..."));
  programMenu->Append(EventIDs::menu_structdef, _("Define struct..."));
  programMenu->Append(EventIDs::menu_structnew, _("Create struct..."));
  programMenu->Append(EventIDs::menu_structuse, _("Use struct field..."));
  programMenu->AppendSeparator();
  programMenu->Append(EventIDs::menu_quote, _("Variable name, not contents..."));
  programMenu->Append(EventIDs::menu_quoteblock, _("Don't evaluate Expression..."));
  programMenu->Append(EventIDs::menu_quotequote, _("Interpret like input..."));
  programMenu->Append(EventIDs::menu_maximatostring, _("Expression to string..."));
  programMenu->Append(EventIDs::menu_stringtomaxima, _("Interpret string..."));
  programMenu->AppendSeparator();
  programMenu->Append(EventIDs::menu_saveLisp, _("Save as lisp..."));
  programMenu->Append(EventIDs::menu_loadLisp, _("Load lisp..."));
  programMenu->AppendSeparator();
  programMenu->Append(EventIDs::menu_gensym, _("Generate unused symbol name"));
  m_MaximaMenu->Append(wxWindow::NewControlId(), _("Program"), programMenu);
  wxMenu *stringMenu = new wxMenu;
  wxMenu *streamMenu = new wxMenu;
  streamMenu->Append(EventIDs::menu_stringproc_openr, _("Open for reading..."));
  streamMenu->Append(EventIDs::menu_stringproc_opena, _("Open for appending..."));
  streamMenu->Append(EventIDs::menu_stringproc_openw, _("Open for writing..."));
  streamMenu->Append(EventIDs::menu_stringproc_setposition, _("Set position..."));
  streamMenu->Append(EventIDs::menu_stringproc_getposition, _("Get position..."));
  streamMenu->Append(EventIDs::menu_stringproc_flush_output, _("Flush..."));
  streamMenu->Append(EventIDs::menu_stringproc_flength, _("Length..."));
  streamMenu->Append(EventIDs::menu_stringproc_close, _("Close..."));
  stringMenu->Append(wxWindow::NewControlId(), _("Stream"), streamMenu);
  wxMenu *ioMenu = new wxMenu;
  ioMenu->Append(EventIDs::menu_stringproc_printf, _("printf..."));
  ioMenu->Append(EventIDs::menu_stringproc_readline, _("readline..."));
  ioMenu->Append(EventIDs::menu_stringproc_readchar, _("readchar..."));
  ioMenu->Append(EventIDs::menu_stringproc_readbyte, _("readbyte..."));
  ioMenu->Append(EventIDs::menu_stringproc_writebyte, _("writebyte..."));
  stringMenu->Append(wxWindow::NewControlId(), _("I/O"), ioMenu);
  wxMenu *charTestMenu = new wxMenu;
  charTestMenu->Append(EventIDs::menu_stringproc_charp, _("Is a char?..."));
  charTestMenu->Append(EventIDs::menu_stringproc_alphacharp, _("Is alphabetic?..."));
  charTestMenu->Append(EventIDs::menu_stringproc_alphanumericp, _("Is alphanumeric?..."));
  charTestMenu->Append(EventIDs::menu_stringproc_digitcharp, _("Is a digit?..."));
  charTestMenu->Append(EventIDs::menu_stringproc_constituent, _("Is printable?..."));
  charTestMenu->Append(EventIDs::menu_stringproc_uppercasep, _("Is uppercase?..."));
  charTestMenu->Append(EventIDs::menu_stringproc_lowercasep, _("Is lowercase?..."));
  charTestMenu->Append(EventIDs::menu_stringproc_cequal, _("Is equal?..."));
  charTestMenu->Append(EventIDs::menu_stringproc_cequalignore,
                       _("Equal, ignoring case?..."));
  charTestMenu->Append(EventIDs::menu_stringproc_clessp, _("Is lower?..."));
  charTestMenu->Append(EventIDs::menu_stringproc_clesspignore,
                       _("Lower, ignoring case?..."));
  charTestMenu->Append(EventIDs::menu_stringproc_cgreaterp, _("Is greater?..."));
  charTestMenu->Append(EventIDs::menu_stringproc_cgreaterpignore,
                       _("Greater, ignoring case?..."));
  stringMenu->Append(wxWindow::NewControlId(), _("Character Tests"), charTestMenu);
  wxMenu *stringtestMenu = new wxMenu;
  stringtestMenu->Append(EventIDs::menu_stringproc_sequal, _("Equal?..."));
  stringtestMenu->Append(EventIDs::menu_stringproc_sequalignore,
                         _("Equal, ignoring case?..."));
  stringMenu->Append(wxWindow::NewControlId(), _("String Tests"), stringtestMenu);
  wxMenu *convertMenu = new wxMenu;
  convertMenu->Append(EventIDs::menu_stringproc_create_ascii, _("Ascii code to char..."));
  convertMenu->Append(EventIDs::menu_stringproc_ascii, _("char to Ascii code..."));
  convertMenu->Append(EventIDs::menu_stringproc_cint, _("Char to Unicode code point..."));
  convertMenu->Append(EventIDs::menu_stringproc_unicode,
                      _("Unicode code point to char..."));
  convertMenu->Append(EventIDs::menu_stringproc_unicode_to_utf8,
                      _("Unicode code point to UTF8..."));
  convertMenu->Append(EventIDs::menu_stringproc_utf8_to_unicode,
                      _("UTF8 to Unicode code point..."));
  convertMenu->Append(EventIDs::menu_stringproc_charlist,
                      _("String to list of chars..."));
  convertMenu->Append(EventIDs::menu_stringproc_simplode,
                      _("List of chars to string..."));
  convertMenu->Append(EventIDs::menu_stringproc_eval_string, _("Evaluate string..."));
  convertMenu->Append(EventIDs::menu_stringproc_parse_string, _("Parse string only..."));
  convertMenu->Append(EventIDs::menu_stringproc_number_to_octets,
                      _("Number to octets..."));
  convertMenu->Append(EventIDs::menu_stringproc_octets_to_number,
                      _("Octets to number..."));
  convertMenu->Append(EventIDs::menu_stringproc_octets_to_string,
                      _("Octets to string..."));
  convertMenu->Append(EventIDs::menu_stringproc_string_to_octets,
                      _("String to octets..."));
  stringMenu->Append(wxWindow::NewControlId(), _("Conversions"), convertMenu);
  wxMenu *transformMenu = new wxMenu;
  transformMenu->Append(EventIDs::menu_stringproc_charat, _("Extract char..."));
  transformMenu->Append(EventIDs::menu_stringproc_sinsert, _("Insert char..."));
  transformMenu->Append(EventIDs::menu_stringproc_scopy, _("Copy string..."));
  transformMenu->Append(EventIDs::menu_stringproc_sdowncase, _("Convert to downcase..."));
  transformMenu->Append(EventIDs::menu_stringproc_slength, _("Length..."));
  transformMenu->Append(EventIDs::menu_stringproc_smake, _("Create empty string..."));
  transformMenu->Append(EventIDs::menu_stringproc_smismatch,
                        _("Find first difference..."));
  transformMenu->Append(EventIDs::menu_stringproc_split, _("Split..."));
  transformMenu->Append(EventIDs::menu_stringproc_sposition, _("Find char in string..."));
  transformMenu->Append(EventIDs::menu_stringproc_sremove,
                        _("Remove all occurrences of a word..."));
  transformMenu->Append(EventIDs::menu_stringproc_sremovefirst,
                        _("Remove first occurrence of a word..."));
  transformMenu->Append(EventIDs::menu_stringproc_tokens, _("Tokenize..."));
  transformMenu->Append(EventIDs::menu_stringproc_ssearch, _("Search..."));
  transformMenu->Append(EventIDs::menu_stringproc_ssort, _("Sort the characters..."));
  transformMenu->Append(EventIDs::menu_stringproc_ssubstfirst, _("Replace..."));
  transformMenu->Append(EventIDs::menu_stringproc_strim, _("Trim both ends..."));
  transformMenu->Append(EventIDs::menu_stringproc_striml, _("Trim left..."));
  transformMenu->Append(EventIDs::menu_stringproc_strimr, _("Trim right..."));
  stringMenu->Append(wxWindow::NewControlId(), _("Transformations"), transformMenu);
  m_MaximaMenu->Append(wxWindow::NewControlId(), _("String"), stringMenu);
  wxMenu *regexMenu = new wxMenu;
  regexMenu->Append(EventIDs::menu_sregex_load, _("Load the regular expression package (sregex)"));
  regexMenu->Append(EventIDs::menu_sregex_regex_compile, _("Compile a regular expression"));
  regexMenu->Append(EventIDs::menu_sregex_regex_match_pos, _("Position of a match"));
  regexMenu->Append(EventIDs::menu_sregex_regex_match, _("Return a match"));
  regexMenu->Append(EventIDs::menu_sregex_regex_split, _("Split on match"));
  regexMenu->Append(EventIDs::menu_sregex_subst_first, _("Substitute first match"));
  regexMenu->Append(EventIDs::menu_sregex_regex_subst, _("Substitute all matches"));
  regexMenu->Append(EventIDs::menu_sregex_string_to_regex,
                    _("Regular expression that matches a string"));
  stringMenu->Append(wxWindow::NewControlId(), _("Regular expressions"), regexMenu);
  wxMenu *operatingSystemMenu = new wxMenu;
  operatingSystemMenu->Append(EventIDs::menu_opsyst_load, _("Load the file/dir operations (operatingsystem)"));
  wxMenu *dirMenu = new wxMenu;
  dirMenu->Append(EventIDs::menu_opsyst_directory, _("List directory"));
  dirMenu->Append(EventIDs::menu_opsyst_getcurrentdirectory, _("Get current directory"));
  dirMenu->Append(EventIDs::menu_opsyst_chdir, _("Change directory..."));
  dirMenu->Append(EventIDs::menu_opsyst_mkdir, _("Create directory..."));
  dirMenu->Append(EventIDs::menu_opsyst_rmdir, _("Remove directory..."));
  dirMenu->Append(EventIDs::menu_opsyst_directory, _("List directory..."));
  dirMenu->Append(EventIDs::menu_opsyst_pathname_directory,
                  _("Extract dir from path..."));
  dirMenu->Append(EventIDs::menu_opsyst_pathname_name,
                  _("Extract filename from path..."));
  dirMenu->Append(EventIDs::menu_opsyst_pathname_type,
                  _("Extract filetype from path..."));
  operatingSystemMenu->Append(wxWindow::NewControlId(), _("Directory operations"), dirMenu);
  wxMenu *fileMenu = new wxMenu;
  fileMenu->Append(EventIDs::menu_opsyst_copy_file, _("Copy file..."));
  fileMenu->Append(EventIDs::menu_opsyst_rename_file, _("Rename file..."));
  fileMenu->Append(EventIDs::menu_opsyst_delete_file, _("Delete file..."));
  operatingSystemMenu->Append(wxWindow::NewControlId(), _("File operations"), fileMenu);
  wxMenu *envMenu = new wxMenu;
  envMenu->Append(EventIDs::menu_opsyst_getenv, _("Read environment variable..."));
  operatingSystemMenu->Append(wxWindow::NewControlId(), _("Environment variables"), envMenu);
  m_MaximaMenu->Append(wxWindow::NewControlId(), _("File/directory functions"), operatingSystemMenu);

  m_gentranMenu = new wxMenu;
  m_gentranMenu->Append(EventIDs::gentran_load, _("Load the translation generator (gentran)"));
  m_gentranMenu->AppendRadioItem(EventIDs::gentran_lang_c, _("Output C"));
  m_gentranMenu->AppendRadioItem(EventIDs::gentran_lang_fortran, _("Output Fortran"));
  m_gentranMenu->AppendRadioItem(EventIDs::gentran_lang_ratfor,
                                 _("Output Rational Fortran"));
  m_gentranMenu->Append(EventIDs::gentran_to_stdout, _("Convert"));
  m_gentranMenu->Append(EventIDs::gentran_to_file, _("Convert + Write to file"));
  m_MaximaMenu->Append(wxWindow::NewControlId(), _("Maxima to other language"), m_gentranMenu);
  m_MenuBar->Append(m_MaximaMenu, _("&Maxima"));
}

void wxMaximaFrame::SetupEquationsMenu() {
  m_EquationsMenu = new wxMenu;
  wxMenu *solve_sub = new wxMenu;
  solve_sub->Append(EventIDs::menu_solve, _("&Solve..."), _("Solve equation(s)"),
                    wxITEM_NORMAL);
  solve_sub->Append(EventIDs::menu_solve_to_poly, _("Solve (to_poly)..."),
                    _("Solve equation(s) with to_poly_solve"), wxITEM_NORMAL);
  solve_sub->Append(EventIDs::menu_solve_lin, _("Solve &Linear System..."),
                    _("Solve linear system of equations"), wxITEM_NORMAL);
  solve_sub->Append(EventIDs::menu_solve_algsys, _("Solve &Algebraic System..."),
                    _("Solve algebraic system of equations"), wxITEM_NORMAL);
  solve_sub->Append(EventIDs::menu_eliminate, _("&Eliminate Variable..."),
                    _("Eliminate a variable from a system "
                      "of equations"));
  m_EquationsMenu->Append(wxWindow::NewControlId(), _("Solve symbolically"), solve_sub);
  wxMenu *solveNum1_sub = new wxMenu;
  solveNum1_sub->Append(EventIDs::menu_solve_num, _("Find numerical solution..."),
                        _("Find a root of an equation on an interval"),
                        wxITEM_NORMAL);
  solveNum1_sub->Append(
                        EventIDs::menu_realroots, _("Dito, but as fraction (real only)..."),
                        _("Find fractions that real roots of a polynomial and "), wxITEM_NORMAL);
  solveNum1_sub->Append(EventIDs::menu_allroots,
                        _("Numerical solutions of polynomial..."),
                        _("Find all roots of a polynomial"), wxITEM_NORMAL);
  solveNum1_sub->Append(
                        EventIDs::menu_bfallroots, _("Numerical solutions of polynomial (bfloat)..."),
                        _("Find all roots of a polynomial (bfloat)"), wxITEM_NORMAL);
  m_EquationsMenu->Append(wxWindow::NewControlId(), _("Solve numerical, 1 Variable"),
                          solveNum1_sub);
  m_EquationsMenu->AppendSeparator();
  m_EquationsMenu->Append(EventIDs::menu_solve_ode, _("Solve &ODE..."),
                          _("Solve ordinary differential equation "
                            "of maximum degree 2"),
                          wxITEM_NORMAL);
  m_EquationsMenu->Append(EventIDs::menu_ivp_1, _("Initial Value Problem (&1)..."),
                          _("Solve initial value problem for first"
                            " degree ODE"),
                          wxITEM_NORMAL);
  m_EquationsMenu->Append(EventIDs::menu_ivp_2, _("Initial Value Problem (&2)..."),
                          _("Solve initial value problem for second "
                            "degree ODE"),
                          wxITEM_NORMAL);
  m_EquationsMenu->Append(EventIDs::menu_bvp, _("&Boundary Value Problem..."),
                          _("Solve boundary value problem for second "
                            "degree ODE"),
                          wxITEM_NORMAL);
  m_EquationsMenu->Append(EventIDs::menu_rk, _("Numerical solution..."),
                          _("Find a numerical solution for a first "
                            "degree ODE"),
                          wxITEM_NORMAL);
  m_EquationsMenu->AppendSeparator();
  m_EquationsMenu->Append(EventIDs::menu_solve_de, _("Solve ODE with Lapla&ce..."),
                          _("Solve ordinary differential equations "
                            "with Laplace transformation"),
                          wxITEM_NORMAL);
  m_EquationsMenu->Append(EventIDs::menu_atvalue, _("A&t Value..."),
                          _("Setup atvalues for solving ODE with "
                            "Laplace transformation"),
                          wxITEM_NORMAL);
  m_EquationsMenu->AppendSeparator();
  m_EquationsMenu->Append(
                          EventIDs::menu_lhs, _("Left side to the \"=\""),
                          _("The half of the equation that is to the left of the \"=\""),
                          wxITEM_NORMAL);
  m_EquationsMenu->Append(
                          EventIDs::menu_rhs, _("Right side to the \"=\""),
                          _("The half of the equation that is to the right of the \"=\""),
                          wxITEM_NORMAL);
  m_EquationsMenu->AppendSeparator();
  m_EquationsMenu->Append(EventIDs::menu_construct_fraction, _("Construct fraction..."));
  m_MenuBar->Append(m_EquationsMenu, _("E&quations"));
}

void wxMaximaFrame::SetupMatrixMenu() {
  m_matrix_menu = new wxMenu;
  wxMenu *gen_matrix_menu = new wxMenu;
  gen_matrix_menu->Append(EventIDs::menu_genmatrix, _("2D Array to Matrix..."),
                          _("Extract a matrix from a 2-dimensional array"),
                          wxITEM_NORMAL);
  gen_matrix_menu->Append(
                          EventIDs::menu_gen_mat_lambda, _("Generate Matrix from Expression..."),
                          _("Generate a matrix from a lambda expression"), wxITEM_NORMAL);
  gen_matrix_menu->Append(EventIDs::menu_enter_mat, _("&Enter Matrix..."),
                          _("Enter a matrix"), wxITEM_NORMAL);
  gen_matrix_menu->Append(EventIDs::menu_list_list2matrix, _("Nested list to Matrix"),
                          _("Convert a list of lists to a matrix"),
                          wxITEM_NORMAL);
  gen_matrix_menu->Append(EventIDs::menu_csv2mat, _("Matrix from csv file..."),
                          _("Load a matrix from a csv file"), wxITEM_NORMAL);
  m_matrix_menu->Append(wxWindow::NewControlId(), _("Create Matrix"), gen_matrix_menu,
                        _("Methods of generating a matrix"));

  wxMenu *fileio_menu = new wxMenu;
  fileio_menu->Append(EventIDs::menu_csv2mat, _("Matrix from csv file"),
                      _("Load a matrix from a csv file"), wxITEM_NORMAL);
  fileio_menu->Append(EventIDs::menu_mat2csv, _("Matrix to csv file"),
                      _("Export a matrix to a csv file"), wxITEM_NORMAL);
  m_matrix_menu->Append(wxWindow::NewControlId(), _("File I/O"), fileio_menu,
                        _("Matrix to file or Matrix from file"));
  m_matrix_menu->AppendSeparator();

  wxMenu *matrix_basic_sub = new wxMenu;
  matrix_basic_sub->Append(EventIDs::menu_matrix_multiply, _("Multiply matrices..."));
  matrix_basic_sub->Append(EventIDs::menu_matrix_exponent, _("Matrix exponent..."));
  matrix_basic_sub->Append(EventIDs::menu_matrix_hadamard_product,
                           _("Hadamard (element-by-element) product..."),
                           _("Element-by-element multiplication"),
                           wxITEM_NORMAL);
  matrix_basic_sub->Append(
                           EventIDs::menu_matrix_hadamard_exponent, _("Hadamard exponent..."),
                           _("Repetitive element-by-element multiplication"), wxITEM_NORMAL);
  matrix_basic_sub->Append(
                           EventIDs::menu_copymatrix, _("Create copy, not clone..."),
                           _("Creates an independent matrix with the same contents"), wxITEM_NORMAL);
  m_matrix_menu->Append(wxWindow::NewControlId(), _("Basic matrix operations"),
                        matrix_basic_sub,
                        _("Multiplication, exponent and similar"));

  wxMenu *matrix_classicOP_menu = new wxMenu;
  matrix_classicOP_menu->Append(EventIDs::menu_invert_mat, _("&Invert Matrix"),
                                _("Compute the inverse of a matrix"),
                                wxITEM_NORMAL);
  matrix_classicOP_menu->Append(EventIDs::menu_cpoly, _("&Characteristic Polynomial..."),
                                _("Compute the characteristic polynomial "
                                  "of a matrix"),
                                wxITEM_NORMAL);
  matrix_classicOP_menu->Append(EventIDs::menu_determinant, _("&Determinant"),
                                _("Compute the determinant of a matrix"),
                                wxITEM_NORMAL);
  matrix_classicOP_menu->Append(EventIDs::menu_eigen, _("Eigen&values"),
                                _("Find eigenvalues of a matrix"),
                                wxITEM_NORMAL);
  matrix_classicOP_menu->Append(EventIDs::menu_eigvect, _("Eige&nvectors"),
                                _("Find eigenvectors of a matrix"),
                                wxITEM_NORMAL);
  matrix_classicOP_menu->Append(EventIDs::menu_adjoint_mat, _("Ad&joint Matrix"),
                                _("Compute the adjoint matrix"), wxITEM_NORMAL);
  matrix_classicOP_menu->Append(
                                EventIDs::menu_rank, _("Rank"), _("Compute the rank of a matrix"), wxITEM_NORMAL);
  matrix_classicOP_menu->Append(EventIDs::menu_transpose, _("&Transpose Matrix"),
                                _("Transpose a matrix"), wxITEM_NORMAL);
  m_matrix_menu->Append(
                        wxWindow::NewControlId(), _("Classic matrix operations"), matrix_classicOP_menu,
                        _("The classic operations one typically uses matrices for"));
  wxMenu *lapack_menu = new wxMenu;
  lapack_menu->Append(EventIDs::menu_matrix_loadLapack, _("Load lapack"),
                      _("Load lapack"), wxITEM_NORMAL);
  lapack_menu->Append(EventIDs::menu_matrix_dgeev_eigenvaluesOnly,
                      _("Eigenvalues (real)"),
                      _("Compile eigenvalues using dgeev"), wxITEM_NORMAL);
  lapack_menu->Append(EventIDs::menu_matrix_zgeev_eigenvaluesOnly,
                      _("Eigenvalues (complex)"),
                      _("Compile eigenvalues using zgeev"), wxITEM_NORMAL);
  lapack_menu->Append(
                      EventIDs::menu_matrix_dgeev, _("Eigenvalues, left+right eigenvectors (real)"),
                      _("Compile eigenvalues+eigenvectors using dgeev"), wxITEM_NORMAL);
  lapack_menu->Append(EventIDs::menu_matrix_zgeev,
                      _("Eigenvalues, left+right eigenvectors (complex)"),
                      _("Compile eigenvalues+eigenvectors using zgeev"));
  lapack_menu->Append(EventIDs::menu_matrix_dgeqrf, _("QR decomposition"),
                      _("Compile a QR decomposition using dgeqrf"));
  lapack_menu->Append(EventIDs::menu_matrix_dgesv, _("Solve Ax=b"),
                      _("Solve a linear equation system using dgesv"));
  lapack_menu->Append(EventIDs::EventIDs::menu_matrix_dgesvd_valuesOnly, _("Singular Values"),
                      _("Singular values using dgesvd"));
  lapack_menu->Append(EventIDs::menu_matrix_dgesvd,
                      _("Singular values, left + right vectors"),
                      _("Singular values using dgesvd"));
  lapack_menu->Append(EventIDs::menu_matrix_dlange_max, _("max(abs(A(i,j))) (real)"));
  lapack_menu->Append(EventIDs::menu_matrix_zlange_max, _("max(abs(A(i,j))) (complex)"));
  lapack_menu->Append(EventIDs::menu_matrix_dlange_one, _("L[1] Norm (real)"));
  lapack_menu->Append(EventIDs::menu_matrix_zlange_one, _("L[1] Norm (complex)"));
  lapack_menu->Append(EventIDs::menu_matrix_dlange_inf, _("L[inf] Norm (real)"));
  lapack_menu->Append(EventIDs::menu_matrix_zlange_inf, _("L[inf] Norm (complex)"));
  lapack_menu->Append(EventIDs::menu_matrix_dlange_frobenius,
                      _("Frobenius Norm sqrt(sum((A(i,j))^2)) (real)"));
  lapack_menu->Append(EventIDs::menu_matrix_zlange_frobenius,
                      _("Frobenius Norm sqrt(sum((A(i,j))^2)) (complex)"));
  // TODO: What is EventIDs::menu_matrix_zheev (means: lapack's function zheev) for?

  m_matrix_menu->Append(
                        wxWindow::NewControlId(), _("Numerical operations (lapack)"), lapack_menu,
                        _("Fast fortran routines that perform numerical tasks"));
  m_matrix_menu->AppendSeparator();
  wxMenu *matrix_rowOp_sub = new wxMenu;
  matrix_rowOp_sub->Append(EventIDs::menu_matrix_row, _("Extract Row..."),
                           _("Extract a row from the matrix"), wxITEM_NORMAL);
  matrix_rowOp_sub->Append(EventIDs::menu_matrix_col, _("Extract Column..."),
                           _("Extract a column from the matrix"),
                           wxITEM_NORMAL);
  matrix_rowOp_sub->Append(EventIDs::menu_submatrix_rows, _("Remove Rows..."),
                           _("Remove rows from the a matrix"),
                           wxITEM_NORMAL);
  matrix_rowOp_sub->Append(EventIDs::menu_submatrix_columns, _("Remove Columns..."),
                           _("Remove columns from a matrix"),
                           wxITEM_NORMAL);
  matrix_rowOp_sub->Append(
                           EventIDs::menu_matrix_row_list, _("Convert Row to list..."),
                           _("Extract a row from the matrix and convert it to a list"),
                           wxITEM_NORMAL);
  matrix_rowOp_sub->Append(
                           EventIDs::menu_matrix_col_list, _("Convert Column to list..."),
                           _("Extract a column from the matrix and convert it to a list"),
                           wxITEM_NORMAL);
  m_matrix_menu->Append(wxWindow::NewControlId(), _("Row and column operations"),
                        matrix_rowOp_sub,
                        _("Extract, append or delete rows or columns"));
  m_matrix_menu->AppendSeparator();
  m_matrix_menu->Append(EventIDs::menu_map_mat,
                        _("A&pply function to each Matrix element..."),
                        _("Map function to a matrix"), wxITEM_NORMAL);
  m_matrix_menu->Append(
                        EventIDs::menu_map, _("Dito, but affect all clones of the Matrix..."),
                        _("Map function to a matrix, affecting all of its clones"),
                        wxITEM_NORMAL);
  m_MenuBar->Append(m_matrix_menu, _("M&atrix"));
}

void wxMaximaFrame::SetupCalculusMenu() {
  m_CalculusMenu = new wxMenu;
  m_CalculusMenu->Append(EventIDs::menu_integrate, _("&Integrate..."),
                         _("Integrate expression"), wxITEM_NORMAL);
  m_CalculusMenu->Append(EventIDs::menu_risch, _("Risch Integration..."),
                         _("Integrate expression with Risch algorithm"),
                         wxITEM_NORMAL);
  m_CalculusMenu->Append(EventIDs::menu_change_var, _("C&hange Variable in Integrate..."),
                         _("Change variable in integral or sum"),
                         wxITEM_NORMAL);
  m_CalculusMenu->Append(
                         EventIDs::menu_change_var_evaluate, _("Dito, and evaluate the result..."),
                         _("Change variable in integral or sum and evaluate the result"),
                         wxITEM_NORMAL);
  m_CalculusMenu->AppendSeparator();
  m_CalculusMenu->Append(EventIDs::menu_diff, _("&Differentiate..."),
                         _("Differentiate expression"), wxITEM_NORMAL);
  m_CalculusMenu->Append(EventIDs::menu_limit, _("Find &Limit..."),
                         _("Find a limit of an expression"), wxITEM_NORMAL);
  m_CalculusMenu->Append(EventIDs::menu_lbfgs, _("Find Minimum..."),
                         _("Find a (unconstrained) minimum of an expression"),
                         wxITEM_NORMAL);
  wxMenu *series_sub = new wxMenu;
  series_sub->Append(EventIDs::menu_taylor, _("Taylor series..."));
  series_sub->Append(EventIDs::menu_powerseries, _("Power series..."));
  series_sub->Append(EventIDs::menu_fourier, _("Fourier coefficients..."));
  series_sub->Append(EventIDs::menu_pade, TR_("P&ad\u00E9 Approximation..."),
                     _("Pade approximation of a Taylor series"));
  m_CalculusMenu->Append(wxWindow::NewControlId(), _("Series approximation"), series_sub);
  m_CalculusMenu->Append(EventIDs::menu_sum, _("Calculate Su&m..."), _("Calculate sums"),
                         wxITEM_NORMAL);
  m_CalculusMenu->Append(EventIDs::menu_product, _("Calculate &Product..."),
                         _("Calculate products"), wxITEM_NORMAL);
  m_CalculusMenu->Append(EventIDs::menu_laplace, _("Laplace &Transform..."),
                         _("Get Laplace transformation of an expression"),
                         wxITEM_NORMAL);
  m_CalculusMenu->Append(
                         EventIDs::menu_ilt, _("Inverse Laplace T&ransform..."),
                         _("Get inverse Laplace transformation of an expression"), wxITEM_NORMAL);
  m_CalculusMenu->Append(EventIDs::menu_gcd, _("&Greatest Common Divisor..."),
                         _("Compute the greatest common divisor"),
                         wxITEM_NORMAL);
  m_CalculusMenu->Append(EventIDs::menu_lcm, _("Least Common Multiple..."),
                         _("Compute the least common multiple "
                           "(do load(functs) before using)"),
                         wxITEM_NORMAL);
  m_CalculusMenu->Append(EventIDs::menu_divide, _("Di&vide Polynomials..."),
                         _("Divide numbers or polynomials"), wxITEM_NORMAL);
  m_CalculusMenu->Append(EventIDs::menu_partfrac, _("Partial &Fractions..."),
                         _("Decompose rational function to partial fractions"),
                         wxITEM_NORMAL);
  m_CalculusMenu->Append(EventIDs::menu_continued_fraction, _("&Continued Fraction"),
                         _("Compute continued fraction of a value"),
                         wxITEM_NORMAL);
  m_MenuBar->Append(m_CalculusMenu, _("&Calculus"));
}
void wxMaximaFrame::SetupSimplifyMenu() {
  m_SimplifyMenu = new wxMenu;
  wxMenu *simplify_sub = new wxMenu;
  simplify_sub->Append(EventIDs::menu_mainvar, _("Set main variable..."));
  simplify_sub->Append(EventIDs::menu_ratsimp, _("Try to guess which form is &simple"),
                       _("Simplify rational expression"), wxITEM_NORMAL);
  simplify_sub->Append(EventIDs::menu_radsimp, _("Simplify &Radicals..."),
                       _("Simplify expression containing radicals"),
                       wxITEM_NORMAL);
  simplify_sub->Append(EventIDs::menu_factor, _("&Factor Expression"),
                       _("Factor an expression"), wxITEM_NORMAL);
  simplify_sub->Append(EventIDs::menu_scanmapfactor,
                       _("Factor Expression including subexpressions"),
                       _("Factor an expression"), wxITEM_NORMAL);
  simplify_sub->Append(EventIDs::menu_gfactor, _("Factor Complex"),
                       _("Factor an expression in Gaussian numbers"),
                       wxITEM_NORMAL);
  simplify_sub->Append(EventIDs::menu_expand, _("&Expand Expression"),
                       _("Expand an expression"), wxITEM_NORMAL);
  simplify_sub->Append(EventIDs::menu_horner, _("Horner's rule"),
                       _("Reorganize an expression using horner's rule"),
                       wxITEM_NORMAL);
  simplify_sub->Append(EventIDs::menu_collapse, _("Optimize for memory"));
  simplify_sub->Append(EventIDs::menu_optimize, _("Optimize for CPU time"));
  simplify_sub->Append(EventIDs::menu_expandwrt, _("Expand for given variables"));
  simplify_sub->Append(EventIDs::EventIDs::menu_expandwrt_denom, _("Dito, including denominator"));
  simplify_sub->Append(EventIDs::menu_scsimp, _("Sequential Comparative Simplification"));
  simplify_sub->Append(EventIDs::menu_xthru, _("Find common denominator"));
  simplify_sub->Append(EventIDs::menu_partfrac, _("Partial &Fractions..."),
                       _("Decompose rational function to partial fractions"),
                       wxITEM_NORMAL);
  simplify_sub->Append(EventIDs::menu_simpsum, _("Simplify sum() commands..."));
  m_SimplifyMenu->Append(wxWindow::NewControlId(), _("Simplify equations"), simplify_sub);
  m_logexpand_Sub = new wxMenu;
  m_logexpand_Sub->Append(
                          EventIDs::menu_logcontract, _("Contract Logarithms"),
                          _("Convert sum of logarithms to logarithm of product"), wxITEM_NORMAL);
  m_logexpand_Sub->Append(EventIDs::menu_logexpand,
                          _("Expand log in previous expression"),
                          _("Warning: No test if the argument of the log is "
                            "complex, positive or negative"),
                          wxITEM_NORMAL);
  m_logexpand_Sub->AppendSeparator();
  m_logexpand_Sub->AppendRadioItem(EventIDs::menu_logexpand_false, _("No"),
                                   _("Switch off simplifications of log(). Set "
                                     "Maxima option variable logexpand:false"));

  wxString warningSign = wxT("\u26A0");
  if (!GetConfiguration().FontRendersChar(L'\u26A0', *wxNORMAL_FONT))
    warningSign = _("Warning:");
  m_logexpand_Sub->AppendRadioItem(
                                   EventIDs::menu_logexpand_true,
                                   wxS("log(a^b)=b*log(a) ") + warningSign + _(" Wrong, if a is complex"),
                                   _("Set Maxima option variable logexpand:true"));
  m_logexpand_Sub->AppendRadioItem(
                                   EventIDs::menu_logexpand_all, _("Additionally: log(a*b)=log(a)+log(b)"),
                                   _("Set Maxima option variable logexpand:all"));
  m_logexpand_Sub->AppendRadioItem(
                                   EventIDs::menu_logexpand_super,
                                   _("Additionally: log(a/b)=log(a)-log(b), a and b positive integers"),
                                   _("Set Maxima option variable logexpand:super"));
  m_SimplifyMenu->Append(wxWindow::NewControlId(), _("Simplify Logarithms"), m_logexpand_Sub);
  m_SimplifyMenu->AppendSeparator();
  // Factorials and gamma
  m_Simplify_Gamma_Sub = new wxMenu;
  m_Simplify_Gamma_Sub->Append(
                               EventIDs::menu_to_fact, _("Convert to &Factorials"),
                               _("Convert binomials, beta and gamma function to factorials"),
                               wxITEM_NORMAL);
  m_Simplify_Gamma_Sub->Append(
                               EventIDs::menu_to_gamma, _("Convert to &Gamma"),
                               _("Convert binomials, factorials and beta function to gamma function"),
                               wxITEM_NORMAL);
  m_Simplify_Gamma_Sub->Append(
                               EventIDs::menu_factsimp, _("&Simplify Factorials"),
                               _("Simplify an expression containing factorials"), wxITEM_NORMAL);
  m_Simplify_Gamma_Sub->Append(EventIDs::menu_factcomb, _("&Combine Factorials"),
                               _("Combine factorials in an expression"),
                               wxITEM_NORMAL);
  m_SimplifyMenu->Append(
                         wxWindow::NewControlId(), _("Factorials and &Gamma"), m_Simplify_Gamma_Sub,
                         _("Functions for simplifying factorials and gamma function"));
  // Trigonometric submenu
  m_Simplify_Trig_Sub = new wxMenu;
  m_Simplify_Trig_Sub->Append(EventIDs::menu_trigsimp, _("&Simplify Trigonometric"),
                              _("Simplify trigonometric expression"),
                              wxITEM_NORMAL);
  m_Simplify_Trig_Sub->Append(EventIDs::menu_trigreduce, _("&Reduce Trigonometric"),
                              _("Reduce trigonometric expression"),
                              wxITEM_NORMAL);
  m_Simplify_Trig_Sub->Append(EventIDs::menu_trigexpand, _("&Expand Trigonometric"),
                              _("Expand trigonometric expression"),
                              wxITEM_NORMAL);
  m_Simplify_Trig_Sub->Append(
                              EventIDs::menu_trigrat, _("&Canonical Form"),
                              _("Convert trigonometric expression to canonical quasilinear form"),
                              wxITEM_NORMAL);
  m_SimplifyMenu->Append(
                         wxWindow::NewControlId(), _("&Trigonometric Simplification"), m_Simplify_Trig_Sub,
                         _("Functions for simplifying trigonometric expressions"));
  // Complex submenu
  m_Simplify_Complex_Sub = new wxMenu;
  m_Simplify_Complex_Sub->Append(EventIDs::menu_rectform, _("Convert to &Rectform"),
                                 _("Convert complex expression to rect form"),
                                 wxITEM_NORMAL);
  m_Simplify_Complex_Sub->Append(EventIDs::menu_polarform, _("Convert to &Polarform"),
                                 _("Convert complex expression to polar form"),
                                 wxITEM_NORMAL);
  m_Simplify_Complex_Sub->Append(EventIDs::menu_realpart, _("Get Real P&art"),
                                 _("Get the real part of complex expression"),
                                 wxITEM_NORMAL);
  m_Simplify_Complex_Sub->Append(
                                 EventIDs::menu_imagpart, _("Get &Imaginary Part"),
                                 _("Get the imaginary part of complex expression"), wxITEM_NORMAL);
  m_Simplify_Complex_Sub->Append(EventIDs::menu_demoivre, _("&Demoivre"),
                                 _("Convert exponential function of imaginary "
                                   "argument to trigonometric form"),
                                 wxITEM_NORMAL);
  m_Simplify_Complex_Sub->Append(
                                 EventIDs::menu_exponentialize, _("&Exponentialize"),
                                 _("Convert trigonometric functions to exponential form"), wxITEM_NORMAL);
  m_SimplifyMenu->Append(wxWindow::NewControlId(), _("&Complex Simplification"),
                         m_Simplify_Complex_Sub,
                         _("Functions for complex simplification"));
  m_SimplifyMenu->AppendSeparator();
  m_subst_Sub = new wxMenu;
  m_subst_Sub->Append(EventIDs::menu_subst, _("Substitute..."),
                      _("A search-and-replace for equations"), wxITEM_NORMAL);
  m_subst_Sub->Append(EventIDs::menu_ratsubst, _("Smart Substitute..."),
                      _("A subst with basic maths knowledge"), wxITEM_NORMAL);
  m_subst_Sub->Append(EventIDs::menu_psubst, _("Parallel Substitute..."),
                      _("Substitutes, but not in the other substituents"),
                      wxITEM_NORMAL);
  m_subst_Sub->Append(EventIDs::menu_fullratsubst, _("Recursive Substitute..."),
                      _("Substitutes until the equation no more changes"),
                      wxITEM_NORMAL);
  m_subst_Sub->Append(EventIDs::menu_at, _("Subst constant t into eq with diff(x,t)..."),
                      _("Substitutes until the equation no more changes"),
                      wxITEM_NORMAL);
  m_subst_Sub->Append(EventIDs::menu_substinpart, _("Substitute only in parts..."),
                      _("Substitute only in the elements n_1, n_2,..."),
                      wxITEM_NORMAL);
  m_subst_Sub->AppendCheckItem(EventIDs::menu_opsubst,
                               _("Allow substituting operators"));
  m_SimplifyMenu->Append(wxWindow::NewControlId(), _("Substitute"), m_subst_Sub);
  m_SimplifyMenu->Append(EventIDs::menu_nouns, _("Evaluate &Noun Forms..."),
                         _("Evaluate all noun forms in expression"),
                         wxITEM_NORMAL);
  m_SimplifyMenu->AppendCheckItem(EventIDs::menu_talg, _("&Algebraic Mode"),
                                  _("Set the \"algebraic\" flag"));
  m_SimplifyMenu->Append(EventIDs::menu_tellrat, _("Add Algebraic E&quality..."),
                         _("Add equality to the rational simplifier"),
                         wxITEM_NORMAL);
  m_SimplifyMenu->Append(EventIDs::menu_modulus, _("&Modulus Computation..."),
                         _("Setup modulus computation"), wxITEM_NORMAL);
  m_MenuBar->Append(m_SimplifyMenu, _("&Simplify"));
}

void wxMaximaFrame::SetupListMenu() {
  m_listMenu = new wxMenu;
  wxMenu *listcreateSub = new wxMenu;
  listcreateSub->Append(
                        EventIDs::menu_list_create_from_elements, _("from individual elements"),
                        _("Create a list from comma-separated elements"), wxITEM_NORMAL);
  listcreateSub->Append(EventIDs::menu_list_create_from_rule, _("from a rule"),
                        _("Generate list elements using a rule"),
                        wxITEM_NORMAL);
  listcreateSub->Append(EventIDs::menu_list_create_from_list, _("from a list"),
                        _("Generate a new list using a lists' elements"),
                        wxITEM_NORMAL);
  listcreateSub->Append(EventIDs::menu_csv2list, _("Read nested list from csv file..."),
                        _("Load a nested list from a csv file"), wxITEM_NORMAL);
  listcreateSub->Append(EventIDs::menu_list_actual_values_storage,
                        _("as storage for actual values for variables"),
                        _("Generate a storage for variable values that can be "
                          "introduced into equations at any time"),
                        wxITEM_NORMAL);
  listcreateSub->Append(
                        EventIDs::menu_list_create_from_args, _("from function arguments"),
                        _("Extract the argument list from a function call"), wxITEM_NORMAL);
  m_listMenu->Append(wxWindow::NewControlId(), _("Create list"), listcreateSub,
                     _("Create a list"));
  wxMenu *listuseSub = new wxMenu;
  listuseSub->Append(EventIDs::menu_list_map, _("apply function to each element"),
                     _("Runs each element through a function"), wxITEM_NORMAL);
  listuseSub->Append(
                     EventIDs::menu_map_lambda, _("Run each element through an expression"),
                     _("Runs each element through an expression"), wxITEM_NORMAL);
  listuseSub->Append(
                     EventIDs::menu_list_use_actual_values, _("use the actual values stored"),
                     _("Introduce the actual values for variables stored in the list"),
                     wxITEM_NORMAL);
  listuseSub->Append(
                     EventIDs::menu_list_as_function_arguments, _("use as function arguments"),
                     _("Use list as the arguments of a function"), wxITEM_NORMAL);
  listuseSub->Append(EventIDs::menu_list_do_for_each_element, _("do for each element"),
                     _("Execute a command for each element of the list"),
                     wxITEM_NORMAL);
  listuseSub->Append(EventIDs::menu_list2csv, _("Export List to csv file..."),
                     _("Export a list to a csv file"), wxITEM_NORMAL);

  m_listMenu->Append(wxWindow::NewControlId(), _("Use list"), listuseSub, _("Use a list"));
  wxMenu *listextractmenu = new wxMenu;
  listextractmenu->Append(EventIDs::menu_list_nth, _("nth"),
                          _("Returns an arbitrary list item"));
  listextractmenu->Append(EventIDs::menu_list_first, _("First"),
                          _("Returns the first item of the list"));
  listextractmenu->Append(EventIDs::menu_list_rest, _("All but the 1st n elements"),
                          _("Returns the list without its first n elements"));
  listextractmenu->Append(EventIDs::menu_list_restN, _("All but the last n elements"),
                          _("Returns the list without its last n elements"));
  listextractmenu->Append(EventIDs::menu_list_last, _("Last"),
                          _("Returns the last item of the list"));
  listextractmenu->Append(EventIDs::menu_list_lastn, _("Last n"),
                          _("Returns the last n items of the list"));
  listextractmenu->Append(
                          EventIDs::menu_list_extract_value, _("Extract an actual value for a variable"),
                          _("Extract the value for one variable assigned in a list"),
                          wxITEM_NORMAL);
  m_listMenu->Append(wxWindow::NewControlId(), _("Extract Elements"), listextractmenu,
                     _("Extract list Elements"));
  wxMenu *listappendSub = new wxMenu;
  listappendSub->Append(EventIDs::menu_list_append_item_end, _("Append an element"),
                        _("Append an element to the end of an existing list"),
                        wxITEM_NORMAL);
  listappendSub->Append(
                        EventIDs::menu_list_append_item_start, _("Prepend an element"),
                        _("Append an element to the beginning an existing list"), wxITEM_NORMAL);
  listappendSub->Append(EventIDs::menu_list_append_list, _("Append a list"),
                        _("Append a list to an existing list"), wxITEM_NORMAL);
  listappendSub->Append(EventIDs::menu_list_interleave, _("Interleave"),
                        _("Interleave the values of two lists"), wxITEM_NORMAL);
  m_listMenu->Append(wxWindow::NewControlId(), _("Append"), listappendSub, _("Use a list"));

  m_listMenu->Append(EventIDs::menu_list_length, _("Length"),
                     _("Returns the length of the list"));
  m_listMenu->Append(EventIDs::menu_list_reverse, _("Reverse"),
                     _("Reverse the order of the list items"));
  m_listMenu->AppendSeparator();
  m_listMenu->Append(EventIDs::menu_list_sort, _("Sort"));
  m_listMenu->Append(EventIDs::menu_list_remove_duplicates, _("Remove duplicates"),
                     _("Remove all list elements that appear twice in a row. "
                       "Normally used in conjunction with sort."));
  m_listMenu->AppendSeparator();
  m_listMenu->Append(EventIDs::menu_list_push, _("Push"),
                     _("Add a new item to the beginning of the list. Useful "
                       "for creating stacks."));
  m_listMenu->Append(EventIDs::menu_list_pop, _("Pop"),
                     _("Return the first item of the list and remove it from "
                       "the list. Useful for creating stacks."));
  m_listMenu->AppendSeparator();
  m_listMenu->Append(
                     EventIDs::menu_list_list2matrix, _("Nested list to Matrix"),
                     _("Converts a nested list like [[1,2],[3,4]] to a matrix"));
  m_listMenu->Append(EventIDs::menu_list_matrix2list, _("Matrix to nested List"),
                     _("Converts a matrix to a list of lists"));
  m_MenuBar->Append(m_listMenu, _("&List"));
}

void wxMaximaFrame::SetupPlotMenu() {
  m_PlotMenu = new wxMenu;
  m_PlotMenu->Append(EventIDs::gp_plot2, _("Plot &2d..."), _("Plot in 2 dimensions"),
                     wxITEM_NORMAL);
  m_PlotMenu->Append(EventIDs::gp_plot3, _("Plot &3d..."), _("Plot in 3 dimensions"),
                     wxITEM_NORMAL);
  m_PlotMenu->Append(EventIDs::menu_plot_format, _("Plot &Format..."),
                     _("Set plot format"), wxITEM_NORMAL);
  m_PlotMenu->AppendSeparator();
  m_PlotMenu->AppendCheckItem(EventIDs::menu_animationautostart, _("Animation autoplay"),
                              _("Defines if an animation is automatically "
                                "started or only by clicking on it."));
  m_PlotMenu->Append(EventIDs::menu_animationframerate, _("Animation framerate..."),
                     _("Set the frame rate for animations."));
  // Sets wxplot_usesvg; the check mark follows that variable
  // (MaximaMenuSync). wxMaxima::ConfigChanged() disables it where the SVG
  // renderer can't draw text, as a plot would lose its labels there.
  m_PlotMenu->AppendCheckItem(EventIDs::menu_scalablePlots, _("Scalable plots"),
                              _("Create new plots as SVG, which stays sharp "
                                "at any size. Some plots the SVG renderer "
                                "cannot draw at all."));
  m_MenuBar->Append(m_PlotMenu, _("&Plot"));
}

void wxMaximaFrame::SetupNumericMenu() {
  m_NumericMenu = new wxMenu;
  m_NumericMenu->AppendCheckItem(EventIDs::menu_num_out, _("&Numeric Output"),
                                 _("Numeric output"));
  m_NumericMenu->AppendCheckItem(EventIDs::menu_num_domain,
                                 _("Expect numbers harder to be complex"),
                                 _("Expect variables to contain complex numbers"));
  m_NumericMenu->Check(EventIDs::menu_num_domain, false);
  m_NumericMenu->Append(EventIDs::menu_to_float, _("To &Float"),
                        _("Calculate float value of the last result"),
                        wxITEM_NORMAL);
  m_NumericMenu->Append(EventIDs::menu_to_bfloat, _("To &Bigfloat"),
                        _("Calculate bigfloat value of the last result"),
                        wxITEM_NORMAL);
  m_NumericMenu->Append(EventIDs::menu_to_numer, _("To Numeri&c\tCtrl+Shift+N"),
                        _("Calculate numeric value of the last result"),
                        wxITEM_NORMAL);

  wxMenu *floatToExactSub = new wxMenu;
  floatToExactSub->Append(
                          EventIDs::menu_rationalize, _("To exact fraction"),
                          _("Find a fraction that represents this float exactly"), wxITEM_NORMAL);
  floatToExactSub->Append(
                          EventIDs::menu_rat, _("Approximate by nice fraction"),
                          _("Find a nice fraction that is similar to this float"), wxITEM_NORMAL);
  floatToExactSub->Append(
                          EventIDs::menu_guess_exact_value, _("Advanced guess (PSLQ algorithm)"),
                          _("Approximate by a fraction using log(), sqrt() and %pi, when needed. "
                            "Only available in maxima > 5.46.0"),
                          wxITEM_NORMAL);
  m_NumericMenu->Append(
                        wxWindow::NewControlId(), _("To exact number"), floatToExactSub,
                        _("Guess an exact number that could be meant by this float"));

  m_NumericMenu->AppendSeparator();
  m_NumericMenu->Append(
                        EventIDs::menu_set_precision, _("Set bigfloat &Precision..."),
                        _("Set the precision for numbers that are defined as bigfloat. Such "
                          "numbers can be generated by entering 1.5b12 or as bfloat(1.234)"),
                        wxITEM_NORMAL);
  m_NumericMenu->Append(
                        EventIDs::menu_set_displayprecision, _("Set &displayed Precision..."),
                        _("Shows how many digits of a numbers are displayed"), wxITEM_NORMAL);
  m_NumericMenu->AppendSeparator();
  m_NumericMenu->AppendCheckItem(EventIDs::menu_engineeringFormat,
                                 _("Engineering format (12.1e6 etc.)"),
                                 _("Print floating-point numbers with exponents dividable by 3"));
  m_NumericMenu->Append(EventIDs::menu_engineeringFormatSetup,
                        _("Setup the engineering format..."),
                        _("Fine-tune the display of engineering-format numbers"), wxITEM_NORMAL);

  wxMenu *quadpack_sub = new wxMenu;
  wxString integralSign = wxS("\u222B");
  if (!GetConfiguration().FontRendersChar(L'\u222B', *wxNORMAL_FONT))
    integralSign = wxS("integrate");
  quadpack_sub->Append(EventIDs::menu_quad_qag,
                       integralSign + _("(f(x),x,a,b), strategy of Aind"));
  quadpack_sub->Append(EventIDs::menu_quad_qags,
                       integralSign + _("(f(x),x,a,b), Epsilon algorithm"));
  quadpack_sub->Append(EventIDs::menu_quad_qagi,
                       integralSign + _("(f(x),x,a,b), infinite interval"));
  quadpack_sub->Append(EventIDs::menu_quad_qawc,
                       _("Cauchy principal value, finite interval"));
  quadpack_sub->Append(EventIDs::menu_quad_qawf_sin,
                       integralSign + wxS("(f(x)*sin(ω·x),x,a,∞)"));
  quadpack_sub->Append(EventIDs::menu_quad_qawf_cos,
                       integralSign + wxS("(f(x)*cos(ω·x),x,a,∞)"));
  quadpack_sub->Append(EventIDs::menu_quad_qawo_sin,
                       integralSign + wxS("(f(x)*sin(ω·x),x,a,b)"));
  quadpack_sub->Append(EventIDs::menu_quad_qawo_cos,
                       integralSign + wxS("(f(x)*cos(ω·x),x,a,b)"));
  quadpack_sub->Append(EventIDs::menu_quad_qaws1,
                       integralSign + wxS("(f(x)*(x-a)^α(b-x)^β,x,a,b)"));
  quadpack_sub->Append(EventIDs::menu_quad_qaws2,
                       integralSign +
                       wxS("(f(x)*(x-a)^α(b-x)^β·log(x-a),x,a,b)"));
  quadpack_sub->Append(EventIDs::menu_quad_qaws3,
                       integralSign +
                       wxS("(f(x)*(x-a)^α(b-x)^β·log(b-x),x,a,b)"));
  quadpack_sub->Append(
                       EventIDs::menu_quad_qaws4,
                       integralSign + wxS("(f(x)*(x-a)^α(b-x)^β·log(x-a)·log(b-x),x,a,b)"));
  quadpack_sub->Append(EventIDs::menu_quad_qagp,
                       integralSign +
                       _("(f(x),x,y) with singularities+discontinuities"));

  m_NumericMenu->Append(wxWindow::NewControlId(), _("Integrate numerically (QUADPACK)"), quadpack_sub);
  m_MenuBar->Append(m_NumericMenu, _("&Numeric"));
}

void wxMaximaFrame::SetupHelpMenu() {
  m_HelpMenu = new wxMenu;
#if defined __WXOSX__
  // Is it really necessary to use another shortcut than the default on OSX?
  m_HelpMenu->Append(wxID_HELP, _("Context-sensitive &Help\tCtrl+?"), _("Show wxMaxima help"));
#else
  m_HelpMenu->Append(wxID_HELP, _("Context-sensitive &Help\tF1"), _("Show wxMaxima help"));
#endif
  m_HelpMenu->Append(EventIDs::menu_wxmaximahelp, _("wxMaxima help"), _("The manual of wxMaxima"));
  m_HelpMenu->Append(EventIDs::menu_maximahelp, _("&Maxima help"), _("The manual of Maxima"));
  m_HelpMenu->Append(EventIDs::menu_example, _("&Example..."), _("Show an example of usage"));
  m_HelpMenu->Append(EventIDs::menu_apropos, _("&Apropos..."), _("Show commands similar to"));
#ifdef USE_WEBVIEW
  if(GetConfiguration().GetDebugmode())
    m_HelpMenu->Append(EventIDs::menu_goto_url, _("Go to URL"));
#endif
  m_HelpMenu->Append(EventIDs::menu_show_tip, _("Show &Tips..."), _("Show a tip"));
  // Whether the radio items below appear depends on things that fail
  // silently (GH #2481); the log window, and the About dialog, say which.
  wxLogMessage(wxS("%s"), wxm::HelpBrowserDiagnosis());
  const bool offerSidebar = GetConfiguration().OfferInternalHelpBrowser();
  wxLogMessage(wxS("Help menu: offering the help sidebar: %s"),
               offerSidebar ? wxS("yes") : wxS("no"));
  if(offerSidebar)
    {
      m_HelpMenu->AppendSeparator();
      m_HelpMenu->AppendRadioItem(EventIDs::menu_wxmaxima_uses_help_sidebar,
                                  _("Show help in the sidebar"));
      m_HelpMenu->AppendRadioItem(EventIDs::menu_wxmaxima_uses_help_browser,
                                  _("Show help in a browser"));
    }
  // Next to the choice it is an exception to (see ConfigDialogue).
  m_HelpMenu->AppendSeparator();
  m_HelpMenu->AppendCheckItem(EventIDs::menu_maxima_help_in_console,
                              _("Print ?, ?? and describe() into the worksheet"),
                              _("Maxima answers ?, ?? and describe() with plain "
                                "text in the worksheet instead of where all "
                                "other help is shown"));
  m_HelpMenu->AppendSeparator();
  wxMenu *tutorials_sub = new wxMenu;
  tutorials_sub->Append(EventIDs::menu_help_solving, _("Solving equations with Maxima"),
                        "", wxITEM_NORMAL);
  tutorials_sub->Append(EventIDs::menu_help_numberformats, _("Number types"), "",
                        wxITEM_NORMAL);
  tutorials_sub->Append(EventIDs::menu_help_tolerances,
                        _("Tolerance calculations with Maxima"), "",
                        wxITEM_NORMAL);
  tutorials_sub->Append(EventIDs::menu_help_2d, _("Advanced 2d plotting"), "",
                        wxITEM_NORMAL);
  tutorials_sub->Append(EventIDs::menu_help_3d, _("Displaying 3d curves"), "",
                        wxITEM_NORMAL);
  tutorials_sub->Append(EventIDs::menu_help_diffequations,
                        _("Solving differential equations"), "", wxITEM_NORMAL);
  tutorials_sub->Append(EventIDs::menu_help_fittingData,
                        _("Fitting curves to measurement data"), "",
                        wxITEM_NORMAL);
  tutorials_sub->Append(EventIDs::menu_help_varnames, _("Advanced variable names"), "",
                        wxITEM_NORMAL);
  tutorials_sub->Append(EventIDs::menu_help_listaccess, _("Fast list access"), "",
                        wxITEM_NORMAL);
  tutorials_sub->Append(EventIDs::menu_help_memoizing, _("Memoizing"), "", wxITEM_NORMAL);
  tutorials_sub->Append(EventIDs::menu_help_casvsprogramming, _("Maxima vs. Programming languages"), "", wxITEM_NORMAL);
  tutorials_sub->Append(EventIDs::menu_help_tutorials, TR_("↗Tutorials on the web"),
                        _("Online tutorials"), wxITEM_NORMAL);
  m_HelpMenu->Append(wxWindow::NewControlId(), _("Tutorials"), tutorials_sub);
  m_demo_sub = new wxMenu;
  m_HelpMenu->Append(wxWindow::NewControlId(), _("Demos"), m_demo_sub);
  m_HelpMenu->Append(EventIDs::menu_help_maxima_homepage,
                     TR_("↗Documentation on maxima's homepage"));
  UpdateHelpMenuChecks();
  // Once the menu bar is attached and the frame is up.
  CallAfter([this]{LogHelpMenuContents();});
  m_HelpMenu->AppendSeparator();
  m_HelpMenu->Append(EventIDs::menu_build_info, _("Build &Info"),
                     _("Info about Maxima build"), wxITEM_NORMAL);
  m_HelpMenu->Append(EventIDs::menu_troubleshooting, _("T&roubleshooting..."),
                     _("Check what commonly keeps Maxima, plots or the help from "
                       "working"),
                     wxITEM_NORMAL);
  m_HelpMenu->Append(EventIDs::menu_bug_report, _("&Bug Report"), _("Report bug"),
                     wxITEM_NORMAL);
  m_HelpMenu->Append(EventIDs::menu_anonymize, _("Anonymize Code for Bug Report"),
                     _("Replace non-builtin variable and function names in the "
                       "selected code cells (or the whole document) with random "
                       "names, so a worksheet can be shared without revealing "
                       "its original names"),
                     wxITEM_NORMAL);
  m_HelpMenu->Append(EventIDs::menu_license, _("&License"), _("wxMaxima's license"),
                     wxITEM_NORMAL);
  m_HelpMenu->Append(EventIDs::menu_changelog, _("Change Log"), _("wxMaxima's ChangeLog"),
                     wxITEM_NORMAL);
  m_HelpMenu->AppendSeparator();
  m_HelpMenu->Append(EventIDs::menu_check_updates, _("Check for Updates"),
                     _("Check if a newer version of wxMaxima is available."),
                     wxITEM_NORMAL);
#ifdef __WXMSW__
  // TortoiseSVN and TortoiseGit can hand .wxmx files to an external diff tool,
  // but only if they know where wxMaxima was installed. Let wxMaxima register
  // itself (it always knows its own path) as that tool.
  m_HelpMenu->Append(EventIDs::menu_register_wxmx_difftool,
                     _("Use as TortoiseSVN/Git diff tool"),
                     _("Register wxMaxima as the tool that compares .wxmx files "
                       "in TortoiseSVN and TortoiseGit"),
                     wxITEM_NORMAL);
#endif
#ifndef __WXOSX__
  // Is the separator and slightly other text on OSX necessary?
  m_HelpMenu->AppendSeparator();
  m_HelpMenu->Append(wxID_ABOUT, _("About"), _("About wxMaxima"));
#else
  m_HelpMenu->Append(wxID_ABOUT, _("About wxMaxima"), _("About wxMaxima"));
#endif

  m_MenuBar->Append(m_HelpMenu, _("&Help"));
}

void wxMaximaFrame::SetupMenu() {
  m_MenuBar = new MainMenuBar();
  // Enables the window list on MacOs.
#ifdef __WXMAC__
  m_MenuBar->SetAutoWindowMenu(true);
#endif
  SetupFileMenu();
  SetupEditMenu();
  SetupViewMenu();
  SetupCellMenu();
  SetupMaximaMenu();
  SetupEquationsMenu();
  SetupMatrixMenu();
  SetupCalculusMenu();
  SetupSimplifyMenu();
  SetupListMenu();
  SetupPlotMenu();
  SetupNumericMenu();
  SetupHelpMenu();
}

wxString wxMaximaFrame::GetDemoFile(wxWindowID id) const
{
  for(const auto &[demoId, file]: m_demoFilesIDs)
    if(demoId == id)
      return file;
  return wxEmptyString;
}

wxString wxMaximaFrame::wxMaximaManualLocation() {
  wxString helpfile;
  /* two- or five-letter string in xx or xx_YY format. Examples: "en",
     "en_GB", "en_US" or "fr_FR".

     Derived from the configured language ID itself, not from a fresh,
     un-Init()ed wxLocale()/the active wxUILocale: on wxWidgets >= 3.1.6,
     where the active locale is set via wxUILocale rather than
     wxLocale::Init(), wxLocale().GetCanonicalName() always returns an empty
     string (confirmed live -- it reads back this instance's own, never-
     populated m_strShort), which used to make this function always fall
     back to the plain, English wxmaxima.html regardless of the language the
     user actually configured. wxLocale::GetLanguageCanonicalName() is a
     plain lookup table indexed by language ID -- it needs no locale to be
     initialized or even supported by the OS, and works identically whether
     wxLocale or wxUILocale ends up being what actually applies it. */
  wxString lang_long;
  const long language = GetConfiguration().GetLanguage();
  if (language != wxLANGUAGE_DEFAULT)
    lang_long = wxLocale::GetLanguageCanonicalName(language);
  if (lang_long.IsEmpty()) {
    // wxLANGUAGE_DEFAULT (or an unrecognized language ID): fall back to
    // whatever the OS/active locale actually resolved to.
    lang_long = wxUILocale::GetCurrent().GetName();
  }
  wxString lang_short = lang_long.Left(lang_long.Find('_'));

  // A manual compiled into wxMaxima (WXM_EMBED_HELP) wins over an installed
  // one; Directory() is empty if there is none.
  wxString helpDir = wxm::EmbeddedHelp::Directory(Dirstructure::UserConfDir());
  if (helpDir.IsEmpty())
    helpDir = Dirstructure::Get()->HelpDir();
  helpfile = helpDir + wxS("/wxmaxima.") + lang_long + ".html";
  if (!wxFileExists(helpfile))
    helpfile = helpDir + wxS("/wxmaxima.") + lang_short + ".html";
  if (!wxFileExists(helpfile))
    helpfile = helpDir + wxS("/wxmaxima.html");

  /* If wxMaxima is called via ./wxmaxima-local directly from the build
   * directory and *not* installed */
  /* the help files are in the "info/" subdirectory of the current (build)
   * directory */
  if (!wxFileExists(helpfile))
    helpfile = wxGetCwd() + wxS("/info/wxmaxima.") + lang_long + ".html";
  if (!wxFileExists(helpfile))
    helpfile = wxGetCwd() + wxS("/info/wxmaxima.") + lang_short + ".html";
  if (!wxFileExists(helpfile))
    helpfile = wxGetCwd() + wxS("/info/wxmaxima.html");
  return helpfile;
}

bool wxMaximaFrame::ToolbarIsShown() {
  return IsPaneDisplayed(EventIDs::menu_pane_toolbar);
}

void wxMaximaFrame::PopulateRecentDocumentsMenu(wxMenu *menu, int firstEntry,
                                                const std::list<wxString> &items)
{
  if(!menu)
    return;
  int id = firstEntry;
  for(const auto &name:items)
    {
      wxFileName filename(name);
      wxString path(filename.GetPath()), fullname(filename.GetFullName());
      wxString label(fullname + wxS("   [ ") + path + wxS(" ]"));
      if(menu->FindItem(id))
        menu->SetLabel(id, label);
      else
        menu->Append(id, label);
      menu->Enable(id, wxFileExists(name));

      id++;
      if(id >= firstEntry + EventIDs::NumberOfRecentFiles)
        return;
    }
}

void wxMaximaFrame::PopulateRecentPackagesMenu(wxMenu *menu, int firstEntry,
                                               const std::list<wxString> &items)
{
  int id = firstEntry;
  for(const auto &name:items)
    {
      if(menu->FindItem(id))
        menu->SetLabel(id, name);
      else
        menu->Append(id, name);
      id++;
      if(id >= firstEntry + EventIDs::NumberOfRecentFiles)
        return;
    }
}

void wxMaximaFrame::UpdateRecentDocuments() {
  long recentItems = 10;
  wxConfig::Get()->Read(wxS("recentItems"), &recentItems);

  if (recentItems < 5)
    recentItems = 5;
  if (recentItems > EventIDs::NumberOfRecentFiles)
    recentItems = 30;

  PopulateRecentDocumentsMenu(m_recentDocumentsMenu, EventIDs::menu_recent_document_0,
                              m_recentDocuments.Get());

  if(GetWorksheet())
    PopulateRecentDocumentsMenu(m_unsavedDocumentsMenu, EventIDs::menu_unsaved_document_0,
                                GetWorksheet()->UnsavedDocuments().Get());

  PopulateRecentPackagesMenu(m_recentPackagesMenu, EventIDs::menu_recent_package_0,
                             m_recentPackages.Get());
}

void wxMaximaFrame::ReadConfig() {
  if(GetWorksheet())
    GetWorksheet()->UpdateConfig();
}

void wxMaximaFrame::ReReadConfig() {
  // On wxMac re-reading the config isn't necessary as all windows share the
  // same process and the same configuration.
#ifndef __WXMAC__
  // On MSW re-reading the config is only necessary if the config is read from
  // the registry
#ifdef __WXMSW__
  if (Configuration::m_configfileLocation_override != wxEmptyString)
#endif
    {
      // Delete the old config
      wxConfigBase *config = wxConfig::Get();
      config->Flush(true);

      if (Configuration::m_configfileLocation_override == wxEmptyString) {
        wxLogMessage(_("Re-Reading the config from the default location."));
        wxConfig::Set(new wxConfig(wxS("wxMaxima")));
      } else {
        wxLogMessage(_("Re-Reading the config from %s."),
                     Configuration::m_configfileLocation_override);
        wxConfig::Set(
                      new wxFileConfig(wxS("wxMaxima"), wxEmptyString,
                                       Configuration::m_configfileLocation_override));
      }
      wxDELETE(config);
      config = nullptr;
    }
#endif
}

void wxMaximaFrame::RegisterAutoSaveFile() {
  ReReadConfig();
  if(GetWorksheet())
    GetWorksheet()->UnsavedDocuments().AddDocument(m_session->m_tempfileName);
  ReReadConfig();
}

void wxMaximaFrame::RemoveTempAutosavefile() {
  if (m_session->m_tempfileName != wxEmptyString) {
    // Don't delete the file if we have opened it and haven't saved it under a
    // different name yet.
    if ((!!GetWorksheet()) && wxFileExists(m_session->m_tempfileName) &&
        (m_session->m_tempfileName != GetWorksheet()->GetCurrentFile())) {
      wxRemoveFile(m_session->m_tempfileName);
    }
  }
  m_session->m_tempfileName.Clear();
}

bool wxMaximaFrame::IsPaneDisplayed(int id) {
  auto item = m_sidebarNames.find(id);
  //  wxASSERT(item != m_sidebarNames.end());
  if(item != m_sidebarNames.end())
    return m_manager.GetPane(item->second).IsShown();
  else
    return false;
}

void wxMaximaFrame::OnMenuStatusText(wxMenuEvent &event)
{
  // MenuHelpString() avoids the wxWidgets 3.3 "item" assert that
  // wxMenu::GetHelpString() trips when a highlighted id is not an item of the
  // menu; see MenuHelpString.h. It is a free function so it can be unit-tested
  // (test/unit_tests/test_MenuHelpString.cpp) without a whole frame.
  // Only a remark about the menu, so no tab remembers it as its status.
  ShowStatusText(MenuHelpString(event.GetMenu(), event.GetId()), false);
}
void wxMaximaFrame::ShowWizardPane(const wxString &title) {
  wxAuiPaneInfo &pane = m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_wizard]);
  if (!pane.IsOk())
    return;
  pane.Show(true).Caption(title);
  FitWizardPane();
  AuiManagerUpdate();
  // A floating wizard that has never been placed would end up wherever the
  // window manager puts new windows, often enough the screen's top left
  // corner, far from the worksheet. Put it near the worksheet's right edge
  // instead. Only once, and only when there was no saved layout: where the
  // user has moved it to is theirs.
  //
  // Moved directly rather than via FloatingPosition(): wxAUI creates the
  // floating frame the first time the pane is shown and doesn't move an
  // existing one to a changed floating position.
  if (pane.IsFloating() && (pane.frame != nullptr) && m_placeFloatingWizard) {
    m_placeFloatingWizard = false;
    const wxRect frameRect = GetScreenRect();
    const int margin = static_cast<int>(20 * GetContentScaleFactor());
    pane.frame->Move(
      wxPoint(std::max(frameRect.GetRight() - pane.frame->GetSize().x - margin,
                       frameRect.GetLeft()),
              frameRect.GetTop() + 4 * margin));
  }
}

bool wxMaximaFrame::FitWizardPane() {
  wxAuiPaneInfo &pane = m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_wizard]);
  if ((!pane.IsOk()) || (m_wizard == nullptr))
    return false;
  wxSize needed = m_wizard->GetNeededSize();
  // A wizard with all ten fields in use may be higher than fits next to
  // the worksheet. Then it scrolls rather than pushing everything else off
  // the frame.
  int limit = GetClientSize().GetHeight() * 2 / 3;
  // The same goes for a wizard docked at the left or right among other
  // sidebars: they keep their own minimum heights. wxAUI cannot make them
  // all fit if it can't and then draws them on top of each other.
  if (pane.IsDocked() && ((pane.dock_direction == wxAUI_DOCK_LEFT) ||
                          (pane.dock_direction == wxAUI_DOCK_RIGHT))) {
    const int caption =
      m_manager.GetArtProvider()->GetMetric(wxAUI_DOCKART_CAPTION_SIZE) +
      m_manager.GetArtProvider()->GetMetric(wxAUI_DOCKART_SASH_SIZE);
    int available = GetClientSize().GetHeight() - caption;
    wxAuiPaneInfoArray &panes = m_manager.GetAllPanes();
    for (size_t i = 0; i < panes.GetCount(); i++) {
      const wxAuiPaneInfo &other = panes.Item(i);
      if ((other.window == m_wizard) || (!other.IsShown()) || (!other.IsDocked()))
        continue;
      if ((other.dock_direction == wxAUI_DOCK_TOP) ||
          (other.dock_direction == wxAUI_DOCK_BOTTOM))
        // The toolbar, or a sidebar docked above or below: takes away the
        // height of its whole row.
        available -= (other.window != nullptr) ? other.window->GetSize().y : 0;
      else if ((other.dock_direction == pane.dock_direction) &&
               (other.dock_layer == pane.dock_layer) &&
               (other.dock_row == pane.dock_row))
        available -= std::max(other.min_size.y, 0) + caption;
    }
    limit = std::min(limit, available);
  }
  needed.y = std::max(std::min(needed.y, limit),
                      static_cast<int>(100 * GetContentScaleFactor()));
  bool changed = false;
  if (pane.min_size.y != needed.y) {
    pane.MinSize(wxSize(std::max(pane.min_size.x,
                                 static_cast<int>(100 * GetContentScaleFactor())),
                        needed.y));
    changed = true;
  }
  if (pane.IsFloating()) {
    wxSize floating = pane.floating_size;
    if (pane.frame != nullptr)
      floating = pane.frame->GetSize();
    // The floating frame's decorations (its caption) come on top.
    const int decoration = (pane.frame != nullptr)
      ? pane.frame->GetSize().y - pane.frame->GetClientSize().y : 0;
    if ((floating.x < needed.x) || (floating.y < needed.y + decoration)) {
      floating.x = std::max(floating.x, needed.x);
      floating.y = std::max(floating.y, needed.y + decoration);
      pane.FloatingSize(floating);
      if (pane.frame != nullptr)
        pane.frame->SetSize(floating);
      changed = true;
    }
  }
  return changed;
}

void wxMaximaFrame::DockAllSidebars(wxCommandEvent &WXUNUSED(ev)) {
  for(const auto &[paneId, name]: m_sidebarNames)
    m_manager.GetPane(name).Dock();
  // The wizard's minimum height depends on what it now shares a dock with
  AuiManagerUpdate();
  if (FitWizardPane())
    AuiManagerUpdate();
}

void wxMaximaFrame::HideAllSidebars(wxCommandEvent &WXUNUSED(ev)) {
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_math]).Hide();
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_stats]).Hide();
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_greek]).Hide();
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_symbols]).Hide();
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_unicode]).Hide();
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_history]).Hide();
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_structure]).Hide();
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_format]).Hide();
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_draw]).Hide();
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_help]).Hide();
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_variables]).Hide();;
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_aichat]).Hide();
#ifdef WXM_USE_AI_TOOLS
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_aiMonitor]).Hide();
#endif
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_xmlInspector]).Hide();
  m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_find]).Hide();
  if (m_attachmentsSidebar)
    m_manager.GetPane(m_sidebarNames[EventIDs::menu_pane_attachments]).Hide();
  AuiManagerUpdate();
}
void wxMaximaFrame::ApplyMenuShortcuts() {
  m_menuShortcuts = GetConfiguration().MenuShortcuts();
  const auto &shortcuts = m_menuShortcuts;
  wxm::ApplyMenuShortcuts(m_MenuBar, shortcuts, m_defaultMenuShortcuts);
  const auto accelerators = wxm::WithoutUserShortcuts(m_extraAccelerators, shortcuts);
  SetAcceleratorTable(wxAcceleratorTable(static_cast<int>(accelerators.size()),
                                         accelerators.data()));
}

void wxMaximaFrame::OnMenuShortcutKey(wxKeyEvent &event) {
  event.Skip();
  if (m_menuShortcuts.empty() || !m_MenuBar)
    return;
  const wxm::KeyAction action =
    wxm::ActionForKey(m_menuShortcuts, m_defaultMenuShortcuts,
                      wxm::ShortcutFromKeyEvent(event));
  if (action.kind == wxm::KeyAction::pass)
    return;
  event.Skip(false);
  if (action.kind == wxm::KeyAction::swallow)
    return;
  wxMenuItem *item = m_MenuBar->FindItem(action.id);
  // A greyed-out entry doesn't run from its accelerator either
  if (!item || !item->IsEnabled())
    return;
  wxCommandEvent menuEvent(wxEVT_MENU, action.id);
  menuEvent.SetEventObject(this);
  if (item->IsCheckable()) {
    item->Check(!item->IsChecked());
    menuEvent.SetInt(item->IsChecked() ? 1 : 0);
  }
  ProcessWindowEvent(menuEvent);
}

void wxMaximaFrame::AuiManagerUpdate() {
  m_manager.Update();
  // The attachments sidebar does no work at all while it is hidden; every
  // change to which sidebars are shown passes through here.
  if (m_attachmentsSidebar)
    m_attachmentsSidebar->SetActive(IsPaneDisplayed(EventIDs::menu_pane_attachments));
  if (m_MenuBar) {
    if (GetMenuBar() != m_MenuBar)
      SetMenuBar(m_MenuBar);
  }
}

void wxMaximaFrame::StatusText(const wxString &text, bool saveInLog)
{
  // "Maxima is ready for input." and the like are the window's own texts
  // about the tab: until 2026-12-30 only what a session said through its
  // proxy was remembered, so a tab coming back to the front showed a stale
  // "Server started" instead.
  if (m_session)
    if (SessionWindowProxy *proxy = ProxyOf(*m_session))
      proxy->RememberStatusText(text);
  if (m_session != m_frontSession) {
    if (saveInLog)
      wxLogMessage("%s", text);
    return;
  }
  ShowStatusText(text, saveInLog);
}

void wxMaximaFrame::ShowStatusText(const wxString &text, bool saveInLog)
{
  m_newStatusText = true;
  m_leftStatusText = text;
  if(saveInLog)
    {
      wxLogMessage("%s", text);
      for(auto i = m_statusTextHistory.size() - 1; i > 0; i--)
        m_statusTextHistory.at(i) = m_statusTextHistory.at(i-1);
      m_statusTextHistory[0] = text;
    }
}

SessionWindowProxy *wxMaximaFrame::ProxyOf(const WorksheetSession &session) {
  for (auto &tab : m_tabs)
    if (tab.session.get() == &session)
      return static_cast<SessionWindowProxy *>(tab.window.get());
  return nullptr;
}

void wxMaximaFrame::TogglePaneVisibility(int id)
{
  wxASSERT(id != EventIDs::menu_pane_hideall);
  if(id == EventIDs::menu_pane_hideall)
    return;

  ShowPane(id, !IsPaneDisplayed(id));
}

void wxMaximaFrame::LogHelpMenuContents() const {
  if (!m_HelpMenu)
    return;
  wxString text = wxS("Help menu entries as wxWidgets knows them:\n");
  for (const wxMenuItem *item : m_HelpMenu->GetMenuItems()) {
    if (item->IsSeparator())
      text += wxS("  ---\n");
    else
      text += wxString::Format(wxS("  %s%s\n"), item->GetItemLabelText(),
                               item->IsRadio() ? wxS(" (radio)") : wxS(""));
  }
#ifdef __WXMSW__
  HMENU hmenu = static_cast<HMENU>(m_HelpMenu->GetHMenu());
  const int count = ::GetMenuItemCount(hmenu);
  text += wxString::Format(wxS("Help menu entries as Windows knows them (%d):\n"),
                           count);
  for (int pos = 0; pos < count; pos++) {
    std::array<wchar_t, 256> label{};
    ::GetMenuStringW(hmenu, pos, label.data(), static_cast<int>(label.size() - 1),
                     MF_BYPOSITION);
    text += wxS("  ") + wxString(label.data()) + wxS("\n");
  }
#endif
  wxLogMessage(wxS("%s"), text);
}

void wxMaximaFrame::UpdateHelpMenuChecks() {
  if (!m_HelpMenu)
    return;
  if (GetConfiguration().OfferInternalHelpBrowser()) {
    if (GetConfiguration().InternalHelpBrowser())
      m_HelpMenu->Check(EventIDs::menu_wxmaxima_uses_help_sidebar, true);
    else
      m_HelpMenu->Check(EventIDs::menu_wxmaxima_uses_help_browser, true);
  }
  m_HelpMenu->Check(EventIDs::menu_maxima_help_in_console,
                    GetConfiguration().MaximaHelpInConsole());
}

void wxMaximaFrame::ShowPane(int id, bool show) {
  if(id == EventIDs::menu_pane_hideall)
    {
      for(const auto &[paneId, name]: m_sidebarNames)
        {
          if(
             (paneId != EventIDs::menu_pane_console)
             )
            m_manager.GetPane(name).Show(false);
        }
    }
  else
    {
      wxASSERT((id != EventIDs::menu_pane_console) || (show));
      if((id != EventIDs::menu_pane_console) || (show)) {
        auto item = m_sidebarNames.find(id);
        //  wxASSERT(item != m_sidebarNames.end());
        if(item != m_sidebarNames.end())
          m_manager.GetPane(item->second).Show(show);
#ifdef USE_WEBVIEW
        // Opened by hand (View -> Sidebars) before any help was asked for:
        // show the manual rather than an empty panel. Everything that shows
        // help loads it before calling us, so this changes nothing for them.
        if (show && (id == EventIDs::menu_pane_help) && m_helpPane)
          m_helpPane->ShowStartPageIfEmpty();
#endif
      }
    }
  AuiManagerUpdate();
}

std::vector<McpSidebarInfo> wxMaximaFrame::McpSidebarList() const {
  std::vector<McpSidebarInfo> sidebars;
  for (const auto &[paneId, name] : m_sidebarNames) {
    // GetPane() hands back a shared "not a pane" object for a name it
    // doesn't know. Every name in m_sidebarNames is registered with
    // AddPane() right where it is assigned, so this should never trigger --
    // but reporting a pane we can't actually read the state of would be
    // worse than leaving it out.
    const wxAuiPaneInfo &pane =
      const_cast<wxAuiManager &>(m_manager).GetPane(name);
    if (!pane.IsOk())
      continue;
    McpSidebarInfo info;
    info.name = name;
    auto caption = m_sidebarCaption.find(paneId);
    info.caption =
      (caption != m_sidebarCaption.end()) ? caption->second : name;
    info.visible = pane.IsShown();
    // ShowPane() refuses to hide the worksheet and asserts if asked to, so
    // say up front that this one is not hideable rather than letting a tool
    // call walk into that assert.
    info.canHide = (paneId != EventIDs::menu_pane_console);
    sidebars.push_back(std::move(info));
  }
  // m_sidebarNames is an unordered_map, so without this the same wxMaxima
  // would list its sidebars in a different order from one run to the next.
  std::ranges::sort(sidebars,
                    [](const McpSidebarInfo &a, const McpSidebarInfo &b) {
                      return a.name < b.name;
                    });
  return sidebars;
}

bool wxMaximaFrame::McpSetSidebarVisible(const wxString &name, bool show) {
  for (const auto &[paneId, paneName] : m_sidebarNames) {
    if (paneName != name)
      continue;
    if (!show && (paneId == EventIDs::menu_pane_console))
      return false;
    // Deliberately routed through ShowPane() rather than poking
    // m_manager.GetPane(...).Show() directly: that is the same path the
    // View -> Sidebars menu entries take, so it picks up the
    // AuiManagerUpdate() (and anything else that grows here later) for free,
    // and un-minimizes a minimized pane as a side effect -- see the AUI
    // RestorePane() note in AGENTS.md.
    ShowPane(paneId, show);
    return true;
  }
  return false;
}

void wxMaximaFrame::ShowToolBar(bool show) {
  m_manager.GetPane(wxS("toolbar")).Show(show);
  AuiManagerUpdate();
}

std::vector<wxString> wxMaximaFrame::WatchedVariableNames() {
  if (!m_variablesPane)
    return {};
  return m_variablesPane->GetEscapedVarnames();
}

void wxMaximaFrame::ResetWatchedVariableValues() {
  if (m_variablesPane)
    m_variablesPane->ResetValues();
}

void wxMaximaFrame::WatchedVariableValue(const wxString &name,
                                         const wxString &value) {
  if (m_variablesPane)
    m_variablesPane->VariableValue(name, value);
}

void wxMaximaFrame::WatchedVariableUndefined(const wxString &name) {
  if (m_variablesPane)
    m_variablesPane->VariableUndefined(name);
}

void wxMaximaFrame::AddWatchedVariable(const wxString &name) {
  if (m_variablesPane)
    m_variablesPane->AddWatch(name);
}

void wxMaximaFrame::UpdateWatchedVariablesSize() {
  if (m_variablesPane && !m_variablesPane->GetEscapedVarnames().empty())
    m_variablesPane->UpdateSize();
}

void wxMaximaFrame::XmlInspectorToMaxima(const wxString &text) {
  if (m_xmlInspector && IsPaneDisplayed(EventIDs::menu_pane_xmlInspector))
    m_xmlInspector->Add_ToMaxima(text);
}

void wxMaximaFrame::XmlInspectorFromMaxima(const wxString &text) {
  if (m_xmlInspector)
    m_xmlInspector->Add_FromMaxima(text);
}

void wxMaximaFrame::XmlInspectorClear() {
  if (m_xmlInspector && IsPaneDisplayed(EventIDs::menu_pane_xmlInspector))
    m_xmlInspector->Clear();
}

void wxMaximaFrame::EnableInterrupt(bool enable) {
  m_MenuBar->EnableItem(EventIDs::menu_interrupt_id, enable);
}

void wxMaximaFrame::MaximaVariableChanged(const wxString &name,
                                          const wxString &value) {
  SyncMenusToMaximaVariable(GetMenuBar(), name, value);
}

void wxMaximaFrame::DisplayModeChanged(Configuration::mathDisplayMode mode) {
  switch (mode) {
  case Configuration::display_1dASCII:
    m_equationTypeMenuMenu->Check(EventIDs::menu_math_as_1D_ASCII, true);
    break;
  case Configuration::display_2dUNICODE:
    m_equationTypeMenuMenu->Check(EventIDs::menu_math_as_2D_UNICODE, true);
    break;
  case Configuration::display_2dASCII:
    m_equationTypeMenuMenu->Check(EventIDs::menu_math_as_2D_ASCII, true);
    break;
  case Configuration::display_2d:
    m_equationTypeMenuMenu->Check(EventIDs::menu_math_as_graphics, true);
    break;
  }
}

void wxMaximaFrame::PackageLoaded(const wxString &file) {
  m_recentPackages.AddDocument(file);
  UpdateRecentDocuments();
}
