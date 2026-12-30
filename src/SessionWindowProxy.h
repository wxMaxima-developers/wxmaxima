// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2026 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  The SessionWindow each tab's session reaches its window through.

  See SessionWindowProxy and Doxygen/WorksheetSession.md (GH #2883).
*/

#ifndef SESSIONWINDOWPROXY_H
#define SESSIONWINDOWPROXY_H

#include "SessionWindow.h"
#include <map>

class wxMaximaFrame;
class WorksheetSession;

/*! What one tab's session sees of the window

  A window holds a worksheet per tab, each with a session of its own, and
  every session talks to the window through SessionWindow. The window's
  implementation of it works on "the session acting now"
  (wxMaximaFrame::Session()); this proxy makes every call it forwards act on
  its own session (wxMaximaFrame::SessionScope), so that a reply from the
  Maxima of a tab in the background lands in that tab and not in the one in
  front.

  What only shows the state of the worksheet in front -- the status bar, the
  Variables sidebar, the XML inspector, the menus that mirror Maxima's
  state -- is not forwarded while the tab is in the background. The proxy
  remembers what the window would need to show the tab's state and hands it
  over in ShowInFront() when the tab comes to the front.
*/
class SessionWindowProxy final : public SessionWindow
{
public:
  SessionWindowProxy(wxMaximaFrame &frame, WorksheetSession &session)
    : m_frame(frame), m_session(session) {}

  //! Shows what the window would have shown had this tab been in front all along
  void ShowInFront();
  /*! Remembers a status text the window showed for this tab

    For what the window says about the tab itself (wxMaximaFrame::StatusText()
    while our session acts), as opposed to what the session says through us:
    "Maxima is ready for input." is the window's. ShowInFront() shows the
    last of either again.
  */
  void RememberStatusText(const wxString &text) {m_shown.statusText = text;}
  /*! Takes over what the proxy of the tab's previous window remembers

    For a tab moved to another window: the new window would otherwise show
    the state of the tab it had before until the moved tab's Maxima
    reported something new -- the wrong busy status, no busy marker on the
    tab, menus not matching Maxima's variables.
  */
  void TakeOver(const SessionWindowProxy &previous) {m_shown = previous.m_shown;}
  //! Marks our tab with its Maxima's status, if we know it (wxMaximaFrame::SetTabStatus())
  void MarkTab();

  void StatusMaximaBusy(StatusBar::MaximaStatus status) override;
  void StatusText(const wxString &text, bool saveInLog = true) override;
  void EvaluationQueueLength(int length, int numberOfCommands = -1) override;
  void RequestEvaluationQueueLengthDisplay() override;
  void NetworkStatus(StatusBar::networkState state) override;
  void MaximaCPUPercentage(float percentage) override;
  void ResetMaximaCPUMeasurement() override;
  std::vector<wxString> WatchedVariableNames() override;
  void ResetWatchedVariableValues() override;
  void WatchedVariableValue(const wxString &name, const wxString &value) override;
  void WatchedVariableUndefined(const wxString &name) override;
  void AddWatchedVariable(const wxString &name) override;
  void UpdateWatchedVariablesSize() override;
  void XmlInspectorToMaxima(const wxString &text) override;
  void XmlInspectorFromMaxima(const wxString &text) override;
  void XmlInspectorClear() override;
  void AddToHistory(const wxString &cmd) override;
  void HistoryMaximaSessionStart() override;
  void HistorySavePlace(const wxString &directory) override;
  void EnableInterrupt(bool enable) override;
  void UpdateMenusAndToolBar() override;
  void MaximaVariableChanged(const wxString &name, const wxString &value) override;
  void DisplayModeChanged(Configuration::mathDisplayMode mode) override;
  void HelpSettingsChanged() override;
  void PackageLoaded(const wxString &file) override;
  void ShowManualTopics(const std::vector<wxString> &topics) override;
  void ExportWorksheetToHtml(const wxString &filename, const wxString &flavor,
                             bool embedWxmx) override;
  void ExportWorksheetToTex(const wxString &filename,
                            const wxString &documentclass,
                            const wxString &documentclassOptions,
                            bool embedWorksheet) override;
  void ExportWorksheetToPdf(const wxString &filename,
                            const PdfExport::Options &options) override;
  void ExportCellOutputToFile(const wxString &filename, double scale,
                              bool labels = true, int width = 0) override;
  wxWindow *AsWindow() override;
  wxString GetCommand(bool params = true) override;
  wxString GetUnmatchedParenthesisState(wxString text, std::size_t &index) override;
  void FocusWorksheet() override;
  void ConfigChanged() override;
  void ExitAfterEval(bool exitaftereval) override;
  bool ExitOnErrorArmed() const override;
  void CloseWindow() override;

private:
  //! Is our tab the one in front?
  bool InFront() const;
  //! The window, as the SessionWindow every call is forwarded to
  SessionWindow &Window() const;
  //! Runs a forwarded call with our session acting (wxMaximaFrame::SessionScope)
  template <class Call> decltype(auto) Act(Call call) const;

  wxMaximaFrame &m_frame;
  WorksheetSession &m_session;

  //! What ShowInFront() replays, and TakeOver() hands to the next window
  struct Shown
  {
    bool statusKnown = false;
    StatusBar::MaximaStatus status = StatusBar::MaximaStatus::disconnected;
    wxString statusText;
    //! The connection's lasting state: idle, offline or error
    bool networkStateKnown = false;
    StatusBar::networkState networkState = StatusBar::offline;
    int queueLength = 0;
    int commandsInCell = -1;
    /*! Whether the window is to work out the status text anew

      Requested while the tab was in the background, by the tab's Maxima
      becoming ready or its queue length changing.
    */
    bool queueDisplayRequested = false;
    bool interruptEnabled = false;
    bool displayModeKnown = false;
    Configuration::mathDisplayMode displayMode = Configuration::display_2d;
    std::map<wxString, wxString> maximaVariables;
  };
  //! See Shown
  Shown m_shown;
};

#endif // SESSIONWINDOWPROXY_H
