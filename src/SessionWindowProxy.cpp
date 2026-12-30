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
*/

#include "SessionWindowProxy.h"
#include "wxMaximaFrame.h"

bool SessionWindowProxy::InFront() const {
  return m_frame.IsFrontSession(m_session);
}

SessionWindow &SessionWindowProxy::Window() const {
  return static_cast<SessionWindow &>(m_frame);
}

template <class Call> decltype(auto) SessionWindowProxy::Act(Call call) const {
  wxMaximaFrame::SessionScope scope(m_frame, m_session);
  return call();
}

void SessionWindowProxy::ShowInFront() {
  wxMaximaFrame::SessionScope scope(m_frame, m_session);
  if (m_shown.statusKnown)
    Window().StatusMaximaBusy(m_shown.status);
  if (m_shown.networkStateKnown)
    Window().NetworkStatus(m_shown.networkState);
  Window().EvaluationQueueLength(m_shown.queueLength, m_shown.commandsInCell);
  Window().EnableInterrupt(m_shown.interruptEnabled);
  if (m_shown.displayModeKnown)
    Window().DisplayModeChanged(m_shown.displayMode);
  for (const auto &[name, value] : m_shown.maximaVariables)
    Window().MaximaVariableChanged(name, value);
  Window().ResetWatchedVariableValues();
  Window().XmlInspectorClear();
  // Even an empty one: the text of the tab that was in front before says
  // nothing about this one.
  Window().StatusText(m_shown.statusText, false);
  // Had this tab been in front, the window would have worked out its status
  // text anew ("Maxima is ready for input.") since that text was shown.
  if (m_shown.queueDisplayRequested) {
    m_shown.queueDisplayRequested = false;
    Window().RequestEvaluationQueueLengthDisplay();
  }
  Window().UpdateMenusAndToolBar();
}

void SessionWindowProxy::MarkTab() {
  if (m_shown.statusKnown)
    m_frame.SetTabStatus(m_session, m_shown.status);
}

void SessionWindowProxy::StatusMaximaBusy(StatusBar::MaximaStatus status) {
  // Every tab shows whether its Maxima is busy, not only the one in front
  if (!m_shown.statusKnown || (status != m_shown.status))
    m_frame.SetTabStatus(m_session, status);
  m_shown.statusKnown = true;
  m_shown.status = status;
  if (InFront()) {Act([&] {Window().StatusMaximaBusy(status);});}
}

void SessionWindowProxy::StatusText(const wxString &text, bool saveInLog) {
  m_shown.statusText = text;
  if (InFront()) {Act([&] {Window().StatusText(text, saveInLog);});}
}

void SessionWindowProxy::EvaluationQueueLength(int length, int numberOfCommands) {
  // The window works out its status text anew when the queue length it
  // stores changes -- the front tab's length, which is not ours while we
  // are in the background.
  if (!InFront() &&
      ((length != m_shown.queueLength) || (numberOfCommands != m_shown.commandsInCell)))
    m_shown.queueDisplayRequested = true;
  m_shown.queueLength = length;
  m_shown.commandsInCell = numberOfCommands;
  if (InFront()) {Act([&] {Window().EvaluationQueueLength(length, numberOfCommands);});}
}

void SessionWindowProxy::RequestEvaluationQueueLengthDisplay() {
  if (InFront()) {Act([&] {Window().RequestEvaluationQueueLengthDisplay();});}
  else
    m_shown.queueDisplayRequested = true;
}

void SessionWindowProxy::NetworkStatus(StatusBar::networkState state) {
  // Sending and receiving only flash the icon for a moment; what lasts is
  // whether there is a working connection at all.
  m_shown.networkStateKnown = true;
  m_shown.networkState =
    ((state == StatusBar::receive) || (state == StatusBar::transmit)) ? StatusBar::idle : state;
  if (InFront()) {Act([&] {Window().NetworkStatus(state);});}
}

void SessionWindowProxy::MaximaCPUPercentage(float percentage) {
  if (InFront()) {Act([&] {Window().MaximaCPUPercentage(percentage);});}
}

void SessionWindowProxy::ResetMaximaCPUMeasurement() {
  if (InFront()) {Act([&] {Window().ResetMaximaCPUMeasurement();});}
}

std::vector<wxString> SessionWindowProxy::WatchedVariableNames() {
  // The Variables sidebar is the window's: every tab watches the same names.
  return Act([&] {return Window().WatchedVariableNames();});
}

void SessionWindowProxy::ResetWatchedVariableValues() {
  if (InFront()) {Act([&] {Window().ResetWatchedVariableValues();});}
}

void SessionWindowProxy::WatchedVariableValue(const wxString &name, const wxString &value) {
  if (InFront()) {Act([&] {Window().WatchedVariableValue(name, value);});}
}

void SessionWindowProxy::WatchedVariableUndefined(const wxString &name) {
  if (InFront()) {Act([&] {Window().WatchedVariableUndefined(name);});}
}

void SessionWindowProxy::AddWatchedVariable(const wxString &name) {
  if (InFront()) {Act([&] {Window().AddWatchedVariable(name);});}
}

void SessionWindowProxy::UpdateWatchedVariablesSize() {
  if (InFront()) {Act([&] {Window().UpdateWatchedVariablesSize();});}
}

void SessionWindowProxy::XmlInspectorToMaxima(const wxString &text) {
  if (InFront()) {Act([&] {Window().XmlInspectorToMaxima(text);});}
}

void SessionWindowProxy::XmlInspectorFromMaxima(const wxString &text) {
  if (InFront()) {Act([&] {Window().XmlInspectorFromMaxima(text);});}
}

void SessionWindowProxy::XmlInspectorClear() {
  if (InFront()) {Act([&] {Window().XmlInspectorClear();});}
}

// The command history is the window's, shared by its tabs.
void SessionWindowProxy::AddToHistory(const wxString &cmd) {
  Act([&] {Window().AddToHistory(cmd);});
}

void SessionWindowProxy::HistoryMaximaSessionStart() {
  Act([&] {Window().HistoryMaximaSessionStart();});
}

void SessionWindowProxy::HistorySavePlace(const wxString &directory) {
  Act([&] {Window().HistorySavePlace(directory);});
}

void SessionWindowProxy::EnableInterrupt(bool enable) {
  m_shown.interruptEnabled = enable;
  if (InFront()) {Act([&] {Window().EnableInterrupt(enable);});}
}

void SessionWindowProxy::UpdateMenusAndToolBar() {
  if (InFront()) {Act([&] {Window().UpdateMenusAndToolBar();});}
}

void SessionWindowProxy::MaximaVariableChanged(const wxString &name, const wxString &value) {
  m_shown.maximaVariables[name] = value;
  if (InFront()) {Act([&] {Window().MaximaVariableChanged(name, value);});}
}

void SessionWindowProxy::DisplayModeChanged(Configuration::mathDisplayMode mode) {
  m_shown.displayModeKnown = true;
  m_shown.displayMode = mode;
  if (InFront()) {Act([&] {Window().DisplayModeChanged(mode);});}
}

void SessionWindowProxy::HelpSettingsChanged() {
  if (InFront()) {Act([&] {Window().HelpSettingsChanged();});}
}

void SessionWindowProxy::PackageLoaded(const wxString &file) {
  Act([&] {Window().PackageLoaded(file);});
}

void SessionWindowProxy::ShowManualTopics(const std::vector<wxString> &topics) {
  Act([&] {Window().ShowManualTopics(topics);});
}

void SessionWindowProxy::ExportWorksheetToHtml(const wxString &filename,
                                               const wxString &flavor,
                                               bool embedWxmx) {
  Act([&] {Window().ExportWorksheetToHtml(filename, flavor, embedWxmx);});
}

void SessionWindowProxy::ExportWorksheetToTex(const wxString &filename,
                                              const wxString &documentclass,
                                              const wxString &documentclassOptions,
                                              bool embedWorksheet) {
  Act([&] {Window().ExportWorksheetToTex(filename, documentclass,
                                        documentclassOptions, embedWorksheet);});
}

void SessionWindowProxy::ExportWorksheetToPdf(const wxString &filename,
                                              const PdfExport::Options &options) {
  Act([&] {Window().ExportWorksheetToPdf(filename, options);});
}

void SessionWindowProxy::ExportCellOutputToFile(const wxString &filename, double scale,
                                                bool labels, int width) {
  Act([&] {Window().ExportCellOutputToFile(filename, scale, labels, width);});
}

wxWindow *SessionWindowProxy::AsWindow() {
  return Window().AsWindow();
}

wxString SessionWindowProxy::GetCommand(bool params) {
  return Act([&] {return Window().GetCommand(params);});
}

wxString SessionWindowProxy::GetUnmatchedParenthesisState(wxString text, std::size_t &index) {
  return Act([&] {return Window().GetUnmatchedParenthesisState(std::move(text), index);});
}

void SessionWindowProxy::FocusWorksheet() {
  if (InFront()) {Act([&] {Window().FocusWorksheet();});}
}

void SessionWindowProxy::ConfigChanged() {
  Act([&] {Window().ConfigChanged();});
}

void SessionWindowProxy::ExitAfterEval(bool exitaftereval) {
  Act([&] {Window().ExitAfterEval(exitaftereval);});
}

bool SessionWindowProxy::ExitOnErrorArmed() const {
  return Act([&] {return Window().ExitOnErrorArmed();});
}

void SessionWindowProxy::CloseWindow() {
  Act([&] {Window().CloseWindow();});
}
