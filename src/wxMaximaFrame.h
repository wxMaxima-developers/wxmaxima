// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2012 Doug Ilijev <doug.ilijev@gmail.com>
//            (C) 2014-2015 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file declares the class wxMaximaFrame

  wxMaximaFrame draws everything which can be seen
  surrounding the worksheet.
*/
#ifndef WXMAXIMAFRAME_H
#define WXMAXIMAFRAME_H

#include "precomp.h"
#include <array>
#include <memory>
#include <wx/wx.h>
#include "EventIDs.h"
#include "CurrentTarget.h"
#include "MenuShortcuts.h"
#include <wx/dirctrl.h>
#include <wx/filehistory.h>
#include <wx/listbox.h>
#include <wx/bmpbuttn.h>
#include <wx/arrstr.h>
#include <wx/aui/aui.h>
#include <wx/aui/auibook.h>
#include <wx/notifmsg.h>
#include <wx/wrapsizer.h>
#include "sidebars/TableOfContents.h"
#include "sidebars/DrawSidebar.h"

#include "wizards/ScrollingGenWizPanel.h"
#include "worksheet/Worksheet.h"
#include "sidebars/SymbolsSidebar.h"
#include "sidebars/HelpBrowser.h"
#include "RecentDocuments.h"
#include "BuildConfig.h"
#include "MainMenuBar.h"
#include "sidebars/History.h"
#include "sidebars/XmlInspector.h"
#include "sidebars/PerformanceSidebar.h"
#include "sidebars/AttachmentsSidebar.h"
#include "StatusBar.h"
#include "SessionWindow.h"
#include "TrayIcon.h"
#include "WorksheetSession.h"
#include "sidebars/ButtonWrapSizer.h"
#include "mcp/McpServer.h"
#include "BuildConfig.h"
#ifdef WXM_USE_AI_TOOLS
#include "sidebars/AiChatSidebar.h"
#include "sidebars/AiConnectionMonitor.h"
#endif
#include <list>
#include <memory>
#include <map>
#include <vector>

class SessionWindowProxy;

/*! The frame containing the menu and the sidebars
 */
class wxMaximaFrame : public wxFrame, public SessionWindow
{
public:
  wxMaximaFrame(wxWindow *parent, int id, const wxString &title,
                const wxPoint &pos = wxDefaultPosition,
                const wxSize &size = wxDefaultSize,
                long style = wxDEFAULT_FRAME_STYLE | wxSYSTEM_MENU | wxCAPTION);

  /*! The destructor
   */
  ~wxMaximaFrame() override;

  /*! Shows or hides the toolbar
    \param show
    - true:  Show the toolbar
    - false: Hide the toolbar
  */
  void ShowToolBar(bool show);
  static std::size_t CountWindows();

  /*! Update the recent documents list

    Copies the string array containing the list of recent documents to the
    recent documents menu.
  */
  void UpdateRecentDocuments();

  //! Used by UpdateRecentDocuments for populating a menu
  void PopulateRecentDocumentsMenu(wxMenu *menu, int firstEntry, const std::list<wxString> &items);
  //! Used by UpdateRecentPackages for populating a menu
  void PopulateRecentPackagesMenu(wxMenu *menu, int firstEntry, const std::list<wxString> &items);

  /*! true, if a Pane is currently enabled

    \param id The event that toggles the visibility of the pane that is
    to be queried
  */
  bool IsPaneDisplayed(int id);

  /*! Show or hide a sidebar

    \param id The type of the sidebar to show/hide
    \param show
    - true: show the sidebar
    - false: hide it
  */
  void ShowPane(int id, bool show = true);
  /*! Check the Help menu's radio items that match the configuration

    Covers where help is shown and whether Maxima answers ?, ?? and
    describe() on the console. Called when the menu is built, after the options
    dialog was closed and when Maxima reports a new output_format_for_help.
  */
  void UpdateHelpMenuChecks();
  /*! Logs every entry of the Help menu, as wx and (on Windows) the OS see it

    On a Windows nightly the "Show help in the sidebar" entry was missing
    although the Edge backend was reported usable at the very moment the
    entry is added. This shows whether wx never got the entry or Windows lost
    it.
  */
  void LogHelpMenuContents() const;
  //! Is the XML inspector shown?
  bool IsXMLInspectorShown(){return m_manager.GetPane(wxS("XmlInspector")).IsShown();}
  //! Is the performance monitor shown?
  bool IsPerformanceMonitorShown(){return m_manager.GetPane(wxS("performance")).IsShown();}
  //! Hide or unhide the XML inspector
  void ToggleXMLInspector()
    {
      m_manager.GetPane(wxS("XmlInspector")).Show(!IsXMLInspectorShown());
      AuiManagerUpdate();
    }
  //! Toggle the visibility of the log pane
  void ToggleLogPane()
    {
      m_manager.GetPane(wxS("log"))
        .Show(!m_manager.GetPane(wxS("log")).IsShown());
      AuiManagerUpdate();
    }
  //! Show the pane the wizards are in
  void ShowWizardPane(const wxString &title);
  /*! Make the wizard pane at least as large as the wizard it shows

    Its minimum height is what keeps a docked wizard's OK button visible; a
    floating wizard window is enlarged instead if it is too small.
    Doesn't call AuiManagerUpdate() itself.
    \return true, if anything had to be changed.
  */
  bool FitWizardPane();
  void HideWizardPane()
    {
        m_manager.GetPane("wizard").Show(false);
        AuiManagerUpdate();
    }
  //! Hides or unhides the pane with the given ID.
  void TogglePaneVisibility(int id);

  //! Adds a command to the list  of recently used maxima commands
  void AddToHistory(const wxString &cmd) override
    { m_history->AddToHistory(cmd); }
  //! SessionWindow: the frame itself
  wxWindow *AsWindow() override {return this;}
  /*! SessionWindow: closes the worksheet, or the window if it is the only one

    Deferred to the event loop: it is asked from inside the session's own
    handling of what Maxima sent, which must not be destroyed under it.
  */
  void CloseWindow() override;
  //! SessionWindow: Maxima > Interrupt
  void EnableInterrupt(bool enable) override;
  //! SessionWindow: menu items that mirror a Maxima variable
  void MaximaVariableChanged(const wxString &name, const wxString &value) override;
  //! SessionWindow: View > Display equations
  void DisplayModeChanged(Configuration::mathDisplayMode mode) override;
  //! SessionWindow: the Help menu's check marks
  void HelpSettingsChanged() override {UpdateHelpMenuChecks();}
  //! SessionWindow: the recently loaded packages
  void PackageLoaded(const wxString &file) override;
  //! SessionWindow: a new Maxima process started
  void HistoryMaximaSessionStart() override
    { if (m_history) m_history->MaximaSessionStart(); }
  //! SessionWindow: where the history is saved
  void HistorySavePlace(const wxString &directory) override
    { m_history->SetSavePlace(directory); }

  /*! Inform the user about the length of the evaluation queue.

   */
  void EvaluationQueueLength(int length, int numberOfCommands = -1) override;
  //! SessionWindow: re-arms the queue-length display (m_updateEvaluationQueueLengthDisplay)
  void RequestEvaluationQueueLengthDisplay() override
    {m_updateEvaluationQueueLengthDisplay = true;}
  //! SessionWindow: the status bar's network icon
  void NetworkStatus(StatusBar::networkState state) override
    {m_statusBar->NetworkStatus(state);}
  //! SessionWindow: the status bar's CPU percentage
  void MaximaCPUPercentage(float percentage) override
    {m_statusBar->SetMaximaCPUPercentage(percentage);}
  //! SessionWindow: the variables the Variables sidebar watches
  std::vector<wxString> WatchedVariableNames() override;
  //! SessionWindow: forgets the values the Variables sidebar shows
  void ResetWatchedVariableValues() override;
  //! SessionWindow: a value for the Variables sidebar
  void WatchedVariableValue(const wxString &name, const wxString &value) override;
  //! SessionWindow: a watched variable has no value
  void WatchedVariableUndefined(const wxString &name) override;
  //! SessionWindow: adds a variable to the Variables sidebar
  void AddWatchedVariable(const wxString &name) override;
  //! SessionWindow: lays out the Variables sidebar again, if it watches anything
  void UpdateWatchedVariablesSize() override;
  //! SessionWindow: a command for the XML inspector, if it is displayed
  void XmlInspectorToMaxima(const wxString &text) override;
  //! SessionWindow: something from Maxima for the XML inspector
  void XmlInspectorFromMaxima(const wxString &text) override;
  //! SessionWindow: clears the XML inspector, if it is displayed
  void XmlInspectorClear() override;

  //! Updates the AUI manager and re-asserts the menu bar on GTK to prevent it from disappearing.
  void AuiManagerUpdate();

  /*! Set the status according to if maxima is calculating

    \param status
    - true:  Maxima is calculating
    - false: Maxima is waiting for input
  */
  void StatusMaximaBusy(StatusBar::MaximaStatus status) override
    {m_StatusMaximaBusy_next = status;}
  //! The status Maxima is currently displayed as being in.
  StatusBar::MaximaStatus StatusMaximaBusy() const {return m_StatusMaximaBusy;}
  void UpdateStatusMaximaBusy();

  //! True if StatusText() recorded a left-half status text not yet shown.
  bool HasPendingStatusText() const {return m_newStatusText;}
  //! Mark the pending left-half status text as having been displayed.
  void ClearPendingStatusText() {m_newStatusText = false;}
  //! The pending text for the left half of the status bar.
  const wxString &GetLeftStatusText() const {return m_leftStatusText;}

  //! Set the status to "Maxima is saving"
  void StatusSaveStart();

  //! Set the status to "Maxima has finished saving"
  void StatusSaveFinished();

  //! Set the status to "Saving has failed"
  void StatusSaveFailed();

  //! Set the status to "Maxima is exporting"
  void StatusExportStart();

  //! Set the status to "Maxima has finished exporting"
  void StatusExportFinished();

  //! Set the status to "Exporting has failed"
  void StatusExportFailed();

  //! The settings of the session acting now (WorksheetSession::GetConfiguration())
  Configuration &GetConfiguration() {return m_session->GetConfiguration();}
  //! The settings of the session acting now (WorksheetSession::GetConfiguration())
  const Configuration &GetConfiguration() const {return m_session->GetConfiguration();}

  //! Starts/stops the MCP server (src/mcp/McpServer.h) to match the current
  //! configuration. Call after the Options dialog closes, in case
  //! McpServerEnabled()/McpServerPort() changed.
  void ReconcileMcpServer() {
    if (m_mcpServer)
      m_mcpServer->ReconcileWithConfig(GetConfiguration());
  }

  /*! Gives the menu entries the keyboard shortcuts the user chose (GH #490).

    Also rebuilds the frame's accelerator table without the key combinations
    the user gave a menu entry, so a user's shortcut always wins. Call again
    after the configuration has changed.
  */
  void ApplyMenuShortcuts();
  /*! The shortcut each menu entry had before the user's ones were applied

    Command name (see wxm::CommandName()) -> raw shortcut, "" for none. What
    the configuration dialog shows as the default.
  */
  const std::map<wxString, wxString> &DefaultMenuShortcuts() const
    {return m_defaultMenuShortcuts;}

#ifdef WXM_USE_AI_TOOLS
  //! Re-reads the configured AI provider/API key/model for the AI chat
  //! sidebar. Call after the Options dialog closes, in case they changed.
  void ReloadAiChatProvider() {
    if (m_aiChatSidebar)
      m_aiChatSidebar->ReloadProviderFromConfig();
  }
#endif

protected:
  //! The panel the user can display variable contents in
  Variablespane *m_variablesPane = nullptr;
#ifdef WXM_USE_AI_TOOLS
  //! The AI chat sidebar -- see src/sidebars/AiChatSidebar.h.
  AiChatSidebar *m_aiChatSidebar = nullptr;
  //! The AI connection monitor sidebar (double-click on the AI status icon)
  //! -- see src/sidebars/AiConnectionMonitor.h.
  AiConnectionMonitor *m_aiConnectionMonitor = nullptr;
#endif
  //! The table of contents pane
  TableOfContents *m_tableOfContents = nullptr;
  //! See DefaultMenuShortcuts()
  std::map<wxString, wxString> m_defaultMenuShortcuts;
  //! The user's menu shortcuts, as ApplyMenuShortcuts() last applied them
  std::vector<wxm::MenuShortcut> m_menuShortcuts;
  //! Runs the user's menu shortcuts before anything else sees the key, see wxm::KeyAction
  void OnMenuShortcutKey(wxKeyEvent &event);
  //! The shortcuts no menu entry shows (Ctrl+K, F11, ...), see ApplyMenuShortcuts()
  std::vector<wxAcceleratorEntry> m_extraAccelerators;
  //! The (opt-in, off by default) MCP server -- see ReconcileMcpServer().
  std::unique_ptr<McpServer> m_mcpServer;
  //! Issued if a notification is closed.
  void OnNotificationClose(wxCommandEvent WXUNUSED(&event));
  //! The status bar
  StatusBar *m_statusBar = nullptr;
#if wxUSE_TASKBARICON
  //! The system tray/notification-area icon (GH #2286): mirrors the status
  //! bar's busy indicator and offers a small quick-access menu. A
  //! std::unique_ptr, not a raw pointer: unlike m_statusBar (a child window
  //! the wxWindow destructor tree already owns once SetStatusBar() hands it
  //! off), a wxTaskBarIcon isn't a window and needs its own owner.
  std::unique_ptr<TrayIcon> m_trayIcon;
#endif
  //! The menu bar
  MainMenuBar *m_MenuBar = nullptr;
  //! The "demo" sub-menu
  wxMenu *m_demo_sub = nullptr;
  //! The "view" menu
  wxMenu *m_viewMenu = nullptr;
  //! The gentran menu
  wxMenu *m_gentranMenu = nullptr;
  //! The subst submenu
  wxMenu *m_subst_Sub = nullptr;
  //! The logexpand submenu
  wxMenu * m_logexpand_Sub = nullptr;
  //! The file menu.
  wxMenu *m_FileMenu = nullptr;
  //! The edit menu.
  wxMenu *m_EditMenu = nullptr;
  //! The cell menu.
  wxMenu *m_CellMenu = nullptr;
  //! The zoom submenu
  wxMenu *m_Edit_Zoom_Sub = nullptr;
  //! The panes submenu
  wxMenu *m_Maxima_Panes_Sub = nullptr;
  //! The equations menu.
  wxMenu *m_EquationsMenu = nullptr;
  //! The maxima menu.
  wxMenu *m_MaximaMenu = nullptr;
  //! The matrix menu.
  wxMenu *m_matrix_menu = nullptr;
  //! The simplify menu
  wxMenu *m_SimplifyMenu = nullptr;
  //! The factorials and gamma submenu
  wxMenu *m_Simplify_Gamma_Sub = nullptr;
  //! Contains the menu for the debugger trigger settingxc
  wxMenu *m_debugTypeMenu = nullptr;
  //! The trigonometric submenu
  wxMenu *m_Simplify_Trig_Sub = nullptr;
  //! The complex submenu
  wxMenu *m_Simplify_Complex_Sub = nullptr;
  //! The calculus menu
  wxMenu *m_CalculusMenu = nullptr;

  //! The plot menu
  wxMenu *m_PlotMenu = nullptr;
  //! The list menu
  wxMenu *m_listMenu = nullptr;
  //! The numeric menu
  wxMenu *m_NumericMenu = nullptr;
  //! The help menu
  wxMenu *m_HelpMenu = nullptr;
  //! Remove an eventual temporary autosave file.
  void RemoveTempAutosavefile();
  //! Re-read the configuration.
  void ReReadConfig();
  //! Read the configuration from the OS's configuration storage.
  void ReadConfig();
  //! Remember a temporary autosave file name.
  void RegisterAutoSaveFile();
  /*! An instant single-window mode

    A last resort if https://github.com/wxWidgets/wxWidgets/issues/18815 hinders one from
    re-docking windows.
  */
  void DockAllSidebars(wxCommandEvent &ev);
  void HideAllSidebars(wxCommandEvent &ev);

  wxString wxMaximaManualLocation();
public:
  //! Get the list of human-readable sidebarnames and IDs
  const std::unordered_map<int, wxString>  &GetSidebarNames() const {return m_sidebarNames;}

  /*! Every dockable sidebar, with its current visibility -- what the MCP
    server's list_sidebars tool reports.

    Lives here rather than in McpTools because m_sidebarNames/m_sidebarCaption
    (and the wxAuiManager that knows what is currently shown) are ours, and
    McpTools only ever holds a Worksheet and a Variablespane. See
    McpTools::SetSidebarAccess().
  */
  std::vector<McpSidebarInfo> McpSidebarList() const;
  /*! Show or hide one sidebar by the untranslated name McpSidebarList()
    reports, for the MCP server's show_sidebar/hide_sidebar tools. Returns
    false for a name no pane is registered under.
  */
  bool McpSetSidebarVisible(const wxString &name, bool show);
public:
  /*! Makes another session act for as long as it exists (GH #2883)

    A window holds a session per worksheet (one tab each). Most of the
    window's code works on "the session" (Session(), GetWorksheet(),
    GetConfiguration()), which is the one in front -- except while the
    window handles something a session in the background asked for: then
    that session acts. Everything a session reaches the window through
    (its SessionWindow, its timers) opens one of these first.

    Scopes nest; each restores what acted before it.
  */
  class SessionScope
  {
  public:
    SessionScope(wxMaximaFrame &frame, WorksheetSession &session)
      : m_frame(frame), m_previous(frame.m_session)
      { frame.m_session = &session; }
    ~SessionScope() { m_frame.m_session = m_previous; }
    SessionScope(const SessionScope &) = delete;
    SessionScope &operator=(const SessionScope &) = delete;
  private:
    wxMaximaFrame &m_frame;
    WorksheetSession *m_previous;
  };
  //! The number of worksheets (tabs) this window holds
  std::size_t SessionCount() const {return m_tabs.size();}
  /*! Marks a session's tab with its Maxima's status icon, or unmarks it

    Called for every tab, the one in front included, whenever its Maxima's
    status changes; StatusBar::StatusMarksTab() decides which statuses
    show. The status bar only shows the tab in front, so this is what tells
    that a background tab is calculating or waits for an answer.
  */
  void SetTabStatus(const WorksheetSession &session, StatusBar::MaximaStatus status);
  //! Is this the session of the worksheet the user is looking at?
  bool IsFrontSession(const WorksheetSession &session) const
    {return &session == m_frontSession;}
  //! The session of the worksheet the user is looking at
  WorksheetSession &FrontSession() {return *m_frontSession;}
protected:
  //! The worksheet of the session acting now, see SessionScope
  Worksheet *GetWorksheet() const {return m_session ? m_session->GetWorksheet() : nullptr;}
  //! The session acting now: the one in front, or the one a SessionScope names
  WorksheetSession &Session() {return *m_session;}
  //! The session acting now: the one in front, or the one a SessionScope names
  const WorksheetSession &Session() const {return *m_session;}
  /*! The session a command meant for "this worksheet" acts on

    Outside a SessionScope that is the worksheet in front, which is what a
    menu command (Interrupt, Evaluate, ...) means. Look it up when the
    command arrives, never keep the result.
  */
  WorksheetSession &CurrentSession() {return *m_session;}
  /*! The worksheet in front, or nullptr.

    What the sidebars act on: each gets a wxm::CurrentTarget built from
    this, so that it follows the worksheet in front instead of keeping the
    one it was built with (GH #2883, step 5). nullptr once the window is
    being destroyed, as children can outlive the session by a little.
  */
  Worksheet *CurrentWorksheet() {return m_frontSession ? m_frontSession->GetWorksheet() : nullptr;}
  //! The settings of the worksheet in front, for the sidebars
  Configuration *CurrentConfiguration()
    {return m_frontSession ? &m_frontSession->GetConfiguration() : nullptr;}
  //! CurrentWorksheet() as a target for a sidebar
  wxm::CurrentTarget<Worksheet> CurrentWorksheetTarget()
    {return wxm::CurrentTarget<Worksheet>([this] {return CurrentWorksheet();});}
  //! CurrentConfiguration() as a target for a sidebar
  wxm::CurrentTarget<Configuration> CurrentConfigurationTarget()
    {return wxm::CurrentTarget<Configuration>([this] {return CurrentConfiguration();});}
  //! The Maxima manual of the worksheet in front, as a target for a sidebar
  wxm::CurrentTarget<MaximaManual> CurrentManualTarget()
    {return wxm::CurrentTarget<MaximaManual>([this]() -> MaximaManual * {
        Worksheet *worksheet = CurrentWorksheet();
        return worksheet ? worksheet->GetMaximaManual() : nullptr;});}
  //! CurrentWorksheet() as a target for the sidebars that only send it events
  wxm::CurrentTarget<wxWindow> CurrentWindowTarget()
    {return wxm::CurrentTarget<wxWindow>([this]() -> wxWindow * {return CurrentWorksheet();});}
  /*! Adds a worksheet, with a session of its own, as a new tab

    The new session is not in front yet and has no helpers: see
    wxMaxima::NewTab(), which does the rest.
  */
  WorksheetSession &AddSession();
  /*! Removes a session's tab and destroys its worksheet and the session

    Its Maxima and gnuplot must already be gone. Never call it from inside
    that session's own call stack.
  */
  void RemoveSession(WorksheetSession &session);
  //! Brings a session's tab to the front
  void SelectSession(WorksheetSession &session);
  /*! One tab: a worksheet's session and what it reaches the window through

    The proxy is declared first, so that it outlives the session using it.
  */
  struct SessionTab
  {
    std::unique_ptr<SessionWindow> window;
    std::unique_ptr<WorksheetSession> session;
  };
  /*! Takes a session's tab out of this window without ending it, to move it

    Like RemoveSession(), but the worksheet survives (no longer a page of the
    notebook) and the session is handed back, with the SessionWindow it has
    used so far: that has to stay alive until AdoptSession() has given the
    session a new one.
  */
  SessionTab ReleaseSession(WorksheetSession &session);
  /*! Makes a session released from another window a tab of this one

    Gives it a SessionWindow of this window, which takes over what the one
    of its old window (\p released's) remembered of the tab's state, and
    moves its worksheet into this window's notebook.
    wxMaxima::AdoptMovedSession() does the rest.
  */
  WorksheetSession &AdoptSession(SessionTab released);
  /*! Brings the tab \p step places to the right (left, if negative) to the front

    Wraps around at either end and goes by the order the tabs are shown in.
    Does nothing while there is only one tab.
  */
  void SelectNeighbourTab(int step);
  //! The notebook page index of a session's worksheet, or wxNOT_FOUND
  int PageOf(const WorksheetSession &session) const;
  //! The session whose worksheet is on a notebook page
  WorksheetSession *SessionOnPage(int page);
  //! Every session, in tab order
  std::vector<WorksheetSession *> Sessions();
  //! Sets the label of the acting session's tab
  void SetTabLabel(const wxString &label);
  /*! Called after another tab came to the front

    Makes the window (status bar, menus, title, sidebars) show the new
    front session's state. wxMaxima adds what only it knows.
  */
  virtual void FrontSessionChanged();
  //! Shows the tab bar only while there is more than one tab
  void UpdateTabBarVisibility();
  /*! Closes a tab, after asking whether to save its worksheet

    \return false if the user cancelled. Closing the last tab closes the
    window. wxMaxima adds the asking and stopping the tab's Maxima.
  */
  virtual bool CloseTab(WorksheetSession &session) {RemoveSession(session); return true;}
private:
  //! The names our dockable sidebars are identified with in the config
  std::unordered_map<int, wxString> m_sidebarNames;
  //! The names our dockable sidebars are shown with
  std::unordered_map<int, wxString> m_sidebarCaption;
  //! How many bytes did maxima send us when we updated the statusbar?
  std::size_t m_bytesFromMaxima_last = 0;
  wxTimer m_bytesReadDisplayTimer;
  //! True=We are currently saving.
  bool m_StatusSaving = false;
  //! The status Maxima is currently displayed as being in, and the one it will be
  //! shown as next (UpdateStatusMaximaBusy() applies _next when it differs).
  StatusBar::MaximaStatus m_StatusMaximaBusy = StatusBar::wait_for_start;
  StatusBar::MaximaStatus m_StatusMaximaBusy_next = StatusBar::wait_for_start;
  //! Set by StatusText() when a new left-half status text needs to be shown,
  //! cleared by ClearPendingStatusText() once UpdateStatusMaximaBusy() has shown it.
  bool m_newStatusText = false;
  //! The text for the left half of the Status Bar.
  wxString m_leftStatusText;
  //! true=force an update of the status bar at the next call of StatusMaximaBusy()
  bool m_forceStatusbarUpdate = false;

  void SetupToolBar();

/*!
  Create the menus.
*/
  void SetupMenu();
  void SetupFileMenu();
  void SetupEditMenu();
  void SetupViewMenu();
  void SetupCellMenu();
  void SetupMaximaMenu();
  void SetupEquationsMenu();
  void SetupMatrixMenu();
  void SetupCalculusMenu();
  void SetupSimplifyMenu();
  void SetupListMenu();
  void SetupPlotMenu();
  void SetupNumericMenu();
  void SetupHelpMenu();

public:
  /*! Shows a status text about the tab acting now

    The status bar shows the tab in front, so a text about a tab in the
    background (one acting in a SessionScope) is not shown, only logged. Its
    SessionWindowProxy remembers the last text either way, and shows it
    again when the tab comes (back) to the front.
  */
  void StatusText(const wxString &text, bool saveInLog = true) override;
protected:
  //! Shows a text in the status bar now, without remembering it for any tab
  void ShowStatusText(const wxString &text, bool saveInLog);
  //! The SessionWindowProxy of a session's tab in this window, or nullptr
  SessionWindowProxy *ProxyOf(const WorksheetSession &session);
  ScrollingGenWizPanel *m_wizard = nullptr;
  //! Whether the floating wizard still needs a position: see ShowWizardPane()
  bool m_placeFloatingWizard = false;
  //! Are we inside a 2d or 3d draw command?
  long m_drawDimensions_last = -1;
  //! The default size for the window.
  wxSize DoGetBestClientSize() const override;
  //! The sidebar with the draw commands
  DrawSidebar *m_drawPane = nullptr;
#ifdef USE_WEBVIEW
  HelpBrowser *m_helpPane = nullptr;
#endif
  //! The data backing the dockable find/replace sidebar (GH #2249) -- kept
  //! separate from wxMaxima::m_findData (the floating dialog's own data)
  //! since the two presentations are never both live at once, and each
  //! only needs to be seeded from wxConfig once, at construction.
  FindReplacePane::FindReplaceData m_findPaneData;

  //! Looks up which demo file belongs to a wxWindowID
  wxString GetDemoFile(wxWindowID id) const;
protected:
  std::array<wxString, 10> m_statusTextHistory;
  void OnMenuStatusText(wxMenuEvent &event);
  std::unordered_map<wxWindowID, wxString> m_demoFilesIDs;

  SymbolsSidebar *m_symbolsSidebar = nullptr;
  //! The current length of the evaluation queue of commands we still need to send to maxima
  int m_EvaluationQueueLength = 0;
  //! Do we need to update the display showing the evaluation queue length?
  bool m_updateEvaluationQueueLengthDisplay = true;
  //! The number of commands left in the current of the evaluation queue item
  int m_commandsLeftInCurrentCell = 0;


  bool ToolbarIsShown();
protected:
  //! The manager for dynamic screen layouts
  wxAuiManager m_manager;
  /*! The state that belongs to each worksheet, not to the window (GH #2883)

    One per tab, see WorksheetSession. The first exists before anything
    else, so that the window's constructor has a session to work on.
  */
  std::vector<SessionTab> m_tabs = MakeFirstTab();
  //! The session acting now, see SessionScope
  WorksheetSession *m_session = m_tabs.front().session.get();
  //! The session of the tab in front
  WorksheetSession *m_frontSession = m_session;
  //! The notebook holding the worksheets, one per tab
  wxAuiNotebook *m_notebook = nullptr;
  /*! The floating Find and Replace dialog, if open

    One for the whole window: it acts on the worksheet in front, whichever
    tab that is. Every worksheet of the window points to this pointer
    (Worksheet::m_windowFindDialog), which the dialog clears when it goes
    away. It uses wxMaxima::m_findData, so ~wxMaxima() deletes it.
  */
  FindReplaceDialog *m_findDialog = nullptr;
  /*! Every main window of this process, for the tab bars (GH #2883)

    A tab can be dragged to another window of the same process, so while
    there is one, even a single worksheet shows its tab: there has to be
    something to grab (Gunter's call). See UpdateTabBarVisibility().
  */
  static std::vector<wxMaximaFrame *> m_frames;
  //! Shows or hides every window's tab bar after a window came or went
  static void UpdateAllTabBars();
  //! SetTabStatus()'s icons, shrunk to the tab's text height, by status
  std::map<int, wxBitmap> m_tabStatusIcons;
  //! The history pane
  History * const m_history = nullptr;
private:
  //! The first tab's session; its window proxy is made by the constructor
  static std::vector<SessionTab> MakeFirstTab();
  //! Builds a worksheet for a session, on a new notebook page
  void AddWorksheetPage(WorksheetSession &session);
  //! Lets a worksheet's notifications show the tray icon of this window
  void SetAttentionCallback(Worksheet &worksheet);
  //! The notebook's tab came to the front
  void OnNotebookPageChanged(wxAuiNotebookEvent &event);
protected:
  //! A XmlInspector-like xml monitor
  XmlInspector *m_xmlInspector = nullptr;
  //! The panel showing performance statistics
  PerformanceSidebar *m_performanceSidebar = nullptr;
  //! The attachments and plots sidebar; only does work while it is shown
  AttachmentsSidebar *m_attachmentsSidebar = nullptr;
  //! The panel the log and debug messages will appear on
  RecentDocuments m_recentDocuments;
  RecentDocuments m_recentPackages;
  wxMenu *m_recentDocumentsMenu = nullptr;
  wxMenu *m_unsavedDocumentsMenu = nullptr;
  wxMenu *m_recentPackagesMenu = nullptr;
  wxMenu *m_autoSubscriptMenu = nullptr;
  wxMenu *m_equationTypeMenuMenu = nullptr;
  wxMenu *m_roundedMatrixParensMenu = nullptr;
};

#endif // WXMAXIMAFRAME_H
