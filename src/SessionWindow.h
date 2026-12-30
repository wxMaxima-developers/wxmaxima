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
  What a worksheet session may ask of the window it is shown in.

  See SessionWindow and Doxygen/WorksheetSession.md (GH #2883).
*/

#ifndef SESSIONWINDOW_H
#define SESSIONWINDOW_H

#include "StatusBar.h"
#include "Configuration.h"
#include "graphical_io/PdfExport.h"
#include <wx/string.h>
#include <cstddef>
#include <vector>
#include <wx/window.h>

/*! The window a WorksheetSession is shown in, as the session sees it

  A session (its Maxima process, evaluation queue and the parsing of what
  Maxima sends) used to reach into the window it ran in for everything, as a
  friend. This interface is the part it actually needs, so that it is written
  down in one place, so that a window holding several worksheets can decide
  what a session in the background gets to show, and so that a test can run a
  session against a fake window.

  So far it covers what the session reports: Maxima's state, the evaluation
  queue, the network activity and messages for the status bar; the
  variables the user watches in the Variables sidebar; the traffic the
  XML inspector shows; the command history; the menus and toolbar that
  reflect Maxima's state; help; the worksheet exports Maxima asks for;
  and batch mode, closing and the few window services left (the window
  that receives the session's events and parents its dialogs).

  wxMaximaFrame implements it; wxMaxima, its subclass, the parts that need
  its own state (menus, toolbar, exports).
*/
class SessionWindow
{
public:
  virtual ~SessionWindow() = default;

  //! Shows what Maxima is doing (waiting, calculating, asking, ...)
  virtual void StatusMaximaBusy(StatusBar::MaximaStatus status) = 0;
  /*! Shows a message in the status bar

    \param text The message
    \param saveInLog Also keep it in the log of status messages
  */
  virtual void StatusText(const wxString &text, bool saveInLog = true) = 0;
  /*! Shows how many cells, and commands, are waiting to be evaluated

    \param length The number of cells; 0 means "nothing queued"
    \param numberOfCommands The number of commands in the current cell, or -1
  */
  virtual void EvaluationQueueLength(int length, int numberOfCommands = -1) = 0;
  /*! Asks for the queue length to be shown again at the next idle time

    Showing it there is also what starts a batch run's document once Maxima
    has prompted (see wxMaxima::OnIdle()), which is why the session can ask
    for it even when the length hasn't changed.
  */
  virtual void RequestEvaluationQueueLengthDisplay() = 0;
  //! Shows whether data is being sent to or received from Maxima
  virtual void NetworkStatus(StatusBar::networkState state) = 0;
  /*! Shows how busy Maxima keeps the CPU

    \param percentage The percentage; negative if it is unknown
  */
  virtual void MaximaCPUPercentage(float percentage) = 0;
  /*! Starts measuring Maxima's CPU use anew

    Called once Maxima runs, so that the first percentage shown counts only
    from there.
  */
  virtual void ResetMaximaCPUMeasurement() = 0;

  /*! \name The variables the user watches (the Variables sidebar)

    The session asks Maxima for their values after each command and hands
    the answers over here. A window without a Variables sidebar watches
    nothing.
  */
  //! @{
  //! The watched variables, escaped as Maxima needs them, to ask for their values
  virtual std::vector<wxString> WatchedVariableNames() = 0;
  //! Forgets the values shown, e.g. because Maxima was restarted
  virtual void ResetWatchedVariableValues() = 0;
  //! Maxima answered that a watched variable has this value
  virtual void WatchedVariableValue(const wxString &name, const wxString &value) = 0;
  //! Maxima answered that a watched variable has no value
  virtual void WatchedVariableUndefined(const wxString &name) = 0;
  //! Adds a variable to the watched ones, e.g. on Maxima's request
  virtual void AddWatchedVariable(const wxString &name) = 0;
  //! Lays out the watched variables again once new values arrived
  virtual void UpdateWatchedVariablesSize() = 0;
  //! @}

  /*! \name What the XML inspector shows

    The XML inspector shows what was sent to Maxima and what came back.
    It only collects what is sent while it is displayed, but always what
    arrives, as before (the inspector itself decides what to keep).
  */
  //! @{
  //! A command was sent to Maxima
  virtual void XmlInspectorToMaxima(const wxString &text) = 0;
  //! Something arrived from Maxima
  virtual void XmlInspectorFromMaxima(const wxString &text) = 0;
  //! A new evaluation started: clears what the inspector shows, if it is displayed
  virtual void XmlInspectorClear() = 0;
  //! @}

  /*! \name The history of commands sent to Maxima (the History sidebar)
  */
  //! @{
  //! A command was sent to Maxima
  virtual void AddToHistory(const wxString &cmd) = 0;
  //! A new Maxima process started, so that the history can mark where
  virtual void HistoryMaximaSessionStart() = 0;
  //! Where the history is saved: Maxima's user directory
  virtual void HistorySavePlace(const wxString &directory) = 0;
  //! @}

  /*! \name Menus and toolbar that reflect Maxima's state
  */
  //! @{
  //! Enables or disables Maxima > Interrupt
  virtual void EnableInterrupt(bool enable) = 0;
  //! Maxima's state changed: enable and disable menu items and tools to match
  virtual void UpdateMenusAndToolBar() = 0;
  //! Maxima reported a variable's value: check menu items that mirror it
  virtual void MaximaVariableChanged(const wxString &name, const wxString &value) = 0;
  //! Shows which way Maxima now displays maths, in View > Display equations
  virtual void DisplayModeChanged(Configuration::mathDisplayMode mode) = 0;
  //! Where help goes changed: update the Help menu's check marks
  virtual void HelpSettingsChanged() = 0;
  //! Maxima loaded a package: add it to the recently loaded packages
  virtual void PackageLoaded(const wxString &file) = 0;
  //! @}

  //! Maxima's ? or describe() asks for these topics of the manual
  virtual void ShowManualTopics(const std::vector<wxString> &topics) = 0;

  /*! \name Exports Maxima asks for (wxworksheettohtml() and friends)

    See wxMaxima::ExportWorksheetToHtml() and the others for the parameters.
  */
  //! @{
  virtual void ExportWorksheetToHtml(const wxString &filename, const wxString &flavor,
                                     bool embedWxmx) = 0;
  virtual void ExportWorksheetToTex(const wxString &filename,
                                    const wxString &documentclass,
                                    const wxString &documentclassOptions,
                                    bool embedWorksheet) = 0;
  virtual void ExportWorksheetToPdf(const wxString &filename,
                                    const PdfExport::Options &options) = 0;
  virtual void ExportCellOutputToFile(const wxString &filename, double scale,
                                      bool labels = true, int width = 0) = 0;
  //! @}

  /*! The window as a wxWidgets window

    It parents the session's dialogs. The session's socket and process
    events go to the session's own handler instead, and so does what the
    session defers (WorksheetSession::CallAfter()): a session can outlive
    the window it started in, and a window can outlive a session.
  */
  virtual wxWindow *AsWindow() = 0;
  //! The command line that starts Maxima (params: with its arguments)
  virtual wxString GetCommand(bool params = true) = 0;
  /*! Whether a command's parentheses, brackets and quotes match

    \param text The command
    \param index Set to where the problem is
    \return An empty string, or what is wrong
  */
  virtual wxString GetUnmatchedParenthesisState(wxString text, std::size_t &index) = 0;
  //! Gives the worksheet the keyboard focus, unless this is a batch run
  virtual void FocusWorksheet() = 0;
  //! Sends the settings to Maxima again and applies them to the window
  virtual void ConfigChanged() = 0;

  /*! \name Batch mode
  */
  //! @{
  //! Whether to close once the worksheet is evaluated (false: become interactive)
  virtual void ExitAfterEval(bool exitaftereval) = 0;
  //! Whether an error still ends the run (--exit-on-error)
  virtual bool ExitOnErrorArmed() const = 0;
  //! A batch run has ended or failed: close the window
  virtual void CloseWindow() = 0;
  //! @}
};

#endif // SESSIONWINDOW_H
