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
  The wxMaxima-side owner of the Maxima process and its control socket.

  Starting, stopping, connecting to and interrupting the Maxima process (and
  the gnuplot subprocess it drives) used to be spread across the wxMaxima god
  class. That lifecycle is being peeled off into this class to shrink
  wxMaxima.cpp. Its WorksheetSession owns it.
  It reaches the worksheet, the settings and the window only through its
  WorksheetSession (and the window through SessionWindow), so that each
  worksheet can have one of its own (GH #2883).

  The first piece to move is the async-signal-safe safety net that kills any
  still-running child Maxima if wxMaxima is terminated by a signal or crashes
  before its destructor runs. That net is entirely static (a fixed array of PIDs
  plus signal handlers) and needs no wxMaxima instance.
*/

#ifndef MAXIMAPROCESSMANAGER_H
#define MAXIMAPROCESSMANAGER_H

#include <wx/string.h>
#include <wx/timer.h>

class wxMaxima;
class WorksheetSession;
class wxSocketEvent;
class wxProcessEvent;
class wxThreadEvent;
class wxCommandEvent;

/*! The Maxima process/socket lifecycle extracted from the wxMaxima god class.

  Owned by value by the wxMaxima frame. Holds a reference back to that frame for
  the services the lifecycle handlers need.
*/
class MaximaProcessManager
{
public:
  explicit MaximaProcessManager(WorksheetSession &session)
    : m_session(session) {
    m_itemTimer.Bind(wxEVT_TIMER, &MaximaProcessManager::OnItemTimer, this);
  }

  /*! Holds back what Maxima sends, or lets it through again

    While held, everything Maxima sends waits in the queue; releasing it
    handles the queue as soon as the event loop gets to it. Only used to
    record an animated screenshot (ScreenshotRecorder): a frame taken a
    fixed time after a key that started a calculation would otherwise show
    the result on a fast machine and the cell still being evaluated on a
    slow one, so the same scene gave a different picture from run to run.
  */
  void HoldItems(bool hold);

  //! Remember a running child Maxima's (group-leader) PID so a
  //! signal/crash handler can kill it. Async-signal-safe; no-op on Windows.
  static void RegisterChildMaxima(long pid);

  //! Forget a child Maxima's PID once we have taken it down ourselves.
  //! Async-signal-safe; no-op on Windows.
  static void UnregisterChildMaxima(long pid);

  /*! SIGKILL every child Maxima we still have registered.

    Async-signal-safe (only kill() and reads of an array of sig_atomic_t) so it
    is safe to call from a signal handler or from wxWidgets' fatal-exception
    handler. No-op on Windows, where Maxima runs under maxima.bat and the
    taskkill-based cleanup applies instead.
  */
  static void KillAllChildMaximas();

  /*! Install the SIGTERM/SIGINT/SIGHUP handlers that run KillAllChildMaximas()
    so a child Maxima is not orphaned and left eating CPU/RAM if we are
    terminated by a signal instead of shutting down cleanly. No-op on Windows.
  */
  static void SetupTerminationHandlers();

  //! Opens the local socket server Maxima connects back to. Returns false if no
  //! server could be created.
  bool StartServer();

  //! Handles a socket event on the server: on a connection, accepts it.
  void ServerEvent(wxSocketEvent &event);

  //! Accepts Maxima's connection to our server socket, wires up the data
  //! stream and kicks off the initial variable/setup queries.
  void OnMaximaConnect();

  /*! (Re)starts the Maxima process (and its server socket) if needed.

    \param force true means restart Maxima unconditionally.
  */
  bool StartMaxima(bool force = false);

  //! Kills the Maxima process (and cleans up its temp files / registered PID).
  void KillMaxima(bool logMessage = true);

  //! Reacts to the Maxima process having exited (reports it and, unless we
  //! closed it on purpose, tries to restart it).
  void OnMaximaClose();
  //! wxEVT_END_PROCESS handler for the Maxima process; forwards to
  //! OnMaximaClose() if the PID matches.
  void OnMaximaClose(wxProcessEvent &event);

  //! The EVT_MAXIMA handler: classifies each chunk Maxima sent over the socket
  //! and hands it to the matching reader / updates the status bar.
  void MaximaEvent(wxThreadEvent &event);

  /*! Writes one line of input to the Maxima process's stdin.

    Used to talk to sbcl's low-level debugger (LDB), which reads its commands
    from stdin - not the control socket (LDB runs below the Lisp image and has
    no access to Maxima's socket stream). A trailing newline is appended if
    \p line does not already end in one. Returns false if there is no stdin
    stream (no process) or the write failed.
  */
  bool WriteToMaximaStdin(const wxString &line);

  //! Sends the running Maxima an interrupt (Ctrl+G / the interrupt button).
  void Interrupt(wxCommandEvent &event);

  //! Resolves the gnuplot executable path and (re)starts a background query of
  //! the graphics terminals it supports.
  void GnuplotCommandName(const wxString &gnuplot);

  /*! May wxMaxima run this program as gnuplot?

    Yes for gnuplot's own program names (wxm::IsKnownGnuplotProgram()) and
    for programs the user allowed before. For any other program, an
    interactive session asks once and remembers a yes; a batch run says no.
    Maxima reports which gnuplot to use, and whatever sets gnuplot_command
    (an init file, a package, a worksheet) must not get wxMaxima to start an
    arbitrary program behind the user's back.
  */
  bool MayRunGnuplot(const wxString &command);

  //! wxEVT_END_PROCESS handler for the gnuplot terminal-query subprocess:
  //! reads which terminals gnuplot supports and picks the plot driver.
  void OnGnuplotQueryTerminals(wxProcessEvent &event);

  //! wxEVT_END_PROCESS handler for the gnuplot subprocess: notes it has closed.
  void OnGnuplotClose(wxProcessEvent &event);

  /*! wxEVT_END_PROCESS handler for the hidden, headless gnuplot check that
    runs alongside "Pop out interactively".

    Reads back whatever gnuplot wrote to stdout/stderr while preparing the
    plot and, if it looks like it contains a warning or an error, shows it
    to the user - instead of leaving them looking at an unexplained empty
    plot window (GH #1973).
  */
  void OnGnuplotPopoutCheckClose(wxProcessEvent &event);

private:
  /*! The part of KillMaxima() that needs Maxima's process id

    Kills the process with its children, waits a moment for it to end and
    removes the temporary files named after its id. Only to be called while
    the session's m_pid is positive: kill() doesn't read 0 or -1 as one
    process, but as wxMaxima's own process group and as every process.
  */
  void StopMaximaProcess();

  //! The state of the worksheet the frame shows (GH #2883, see WorksheetSession)
  WorksheetSession &m_session;
  /*! Reentrancy tripwire for MaximaEvent().

    True while MaximaEvent() is on the stack. MaximaEvent() must never nest:
    nesting means something below it pumped the event queue (a modal dialog,
    wxYield, ...) while a chunk from Maxima was still being interpreted, so a
    second chunk would be interpreted against half-updated state. All dialogs
    reachable from Maxima event handlers are therefore CallAfter-deferred;
    the flag catches (via wxASSERT) any future violation of that rule.
  */
  bool m_inMaximaEvent = false;

  /*! Handles the items Maxima sent, for at most ItemBudget per call (GH #2594).

    If items are left it comes back via m_itemTimer instead of handling them
    straight away: a timer only fires once the event loop has dealt with the
    keyboard, the mouse and pending repaints, which is what keeps wxMaxima
    usable -- and Ctrl+G working -- while Maxima prints faster than the
    output can be displayed. Runs of output are laid out once per run
    (Worksheet::OutputBatch).
  */
  void ProcessItems();
  //! Calls ProcessItems()
  void OnItemTimer(wxTimerEvent &event);
  //! Brings ProcessItems() back after the event loop had its turn
  wxTimer m_itemTimer;
  /*! How long ProcessItems() may run in one go

    Matches the time slice the worksheet's layout engine uses: short enough
    for typing and scrolling to feel immediate, long enough not to waste time
    on the round trips through the event loop. */
  static constexpr int ItemBudgetMs = 50;

  /*! Set once the user interrupted a command: until Maxima's next prompt
    ProcessItems() drops maths output instead of displaying it.

    See Interrupt() for why. Plain text (error messages, the interrupt's own
    message, Maxima's questions) is still shown. */
  bool m_skipOutputUntilPrompt = false;
  //! Set by HoldItems(): ProcessItems() leaves the queue alone
  bool m_holdItems = false;
  //! How many items m_skipOutputUntilPrompt dropped so far
  long m_skippedOutputItems = 0;
  //! Ends m_skipOutputUntilPrompt, and tells the user what was dropped
  void ReportSkippedOutput();
};

#endif // MAXIMAPROCESSMANAGER_H
