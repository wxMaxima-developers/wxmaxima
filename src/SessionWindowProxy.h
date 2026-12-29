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

  //! What ShowInFront() replays
  //! \{
  bool m_statusKnown = false;
  StatusBar::MaximaStatus m_status = StatusBar::MaximaStatus::disconnected;
  wxString m_statusText;
  int m_queueLength = 0;
  int m_commandsInCell = -1;
  bool m_interruptEnabled = false;
  bool m_displayModeKnown = false;
  Configuration::mathDisplayMode m_displayMode = Configuration::display_2d;
  std::map<wxString, wxString> m_maximaVariables;
  //! \}
};

#endif // SESSIONWINDOWPROXY_H
