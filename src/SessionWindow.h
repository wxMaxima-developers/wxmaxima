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
#include <wx/string.h>
#include <vector>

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
  XML inspector shows; and the command history. More is to follow (step 4 of GH #2883); until then
  the helpers still reach the window directly for the rest.

  wxMaximaFrame implements it.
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
};

#endif // SESSIONWINDOW_H
