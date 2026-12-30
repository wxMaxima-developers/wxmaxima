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
  The state of one worksheet's session: its Maxima, its evaluation, its file.

  See WorksheetSession and Doxygen/WorksheetSession.md (GH #2883).
*/

#ifndef WORKSHEETSESSION_H
#define WORKSHEETSESSION_H

#include <cstddef>
#include <memory>
#include <optional>
#include <vector>
#include <wx/string.h>
#include <wx/regex.h>
#include <wx/timer.h>
#include <wx/windowid.h>

class Maxima;
class Worksheet;
class Configuration;
class SessionWindow;
class MaximaInterruptChannel;
class MaximaProcessManager;
class MaximaEvaluator;
class MaximaResponseReader;
class MaximaOutputAppender;
class MaximaIPC;
class MathParser;
class Configuration;
class wxMaxima;
class wxSocketServer;
class wxProcess;
class wxInputStream;
class wxOutputStream;

/*! Everything a window holds once per worksheet

  Today a wxMaxima window holds exactly one worksheet, and the state that
  belongs to it -- the Maxima process and its sockets, the evaluation queue,
  what Maxima told us about itself, the file and its autosave -- lived in
  wxMaxima and wxMaximaFrame, mixed with what belongs to the window (menus,
  status bar, sidebars). This class is where the per-worksheet part is being
  moved, one cluster at a time and without changing behaviour, so that a
  window can later hold more than one worksheet (tabs) and a session can be
  tested without a frame.

  Doxygen/WorksheetSession.md lists every member of wxMaxima and
  wxMaximaFrame and says which of them end up here, and which already have.
  The frame owns exactly one session (wxMaximaFrame::Session()).

  For now the members are reached the way they were before they moved: by the
  frame and the classes peeled off it as friends, which is why they are listed
  below. That is a step on the way, not the goal: once the state is here the
  session gets a narrow interface back to its window (title, status bar,
  notifications, questions), which is what lets it run without one in a test.
*/
class WorksheetSession
{
public:
  //! Creates the session and its configuration (which the worksheet reads in)
  WorksheetSession();
  WorksheetSession(const WorksheetSession &) = delete;
  WorksheetSession &operator=(const WorksheetSession &) = delete;
  ~WorksheetSession();

  /*! Creates the objects that run this session (see "Helpers" below).

    They need the window this session is shown in, which only exists once
    wxMaxima's own constructor runs -- after wxMaximaFrame's, which creates
    the session -- so they can't be made in the session's constructor.
  */
  void CreateHelpers(wxMaxima &window, Configuration *configuration);
  /*! Destroys the helpers again, in the reverse order they were made in.

    Called from ~wxMaxima, so that they go while the window they refer to
    is still whole, as they did when they were members of wxMaxima.
  */
  void DestroyHelpers();

  /*! The worksheet this session runs

    The window creates and lays out the worksheet (it is one of its child
    windows); the session only uses it. The helpers reach it here, rather
    than through the window, so that each finds its own worksheet once a
    window holds several (GH #2883). nullptr once the window has destroyed it.
  */
  Worksheet *GetWorksheet() const {return m_worksheet;}
  //! Tells the session which worksheet it runs. Called by the window.
  void SetWorksheet(Worksheet *worksheet) {m_worksheet = worksheet;}

  /*! The settings this session works with: its own (GH #2883, step 6)

    Each session owns a Configuration, and the window uses that of the
    worksheet it shows, for two reasons:
    - Much of a Configuration belongs to one worksheet, not to the user: the
      canvas and cell registry the cells draw with, the render context, the
      zoom, the page view, the document's own page settings
      (DocumentPageSettings(), saved in its .wxmx), the files it saves with
      it, what is known about the Maxima it talks to. Every cell holds a
      pointer to the configuration it is laid out with, so sharing one
      between worksheets would mean taking all of that out of it first.
    - The user's settings, the default page settings among them, are
      already kept in step between configurations: each reads them from the
      config storage and notices there when another has written them
      (Configuration::UpdateNeeded()). That is how two windows agree today,
      and it is how two worksheets in one window will.
  */
  Configuration &GetConfiguration() const {return *m_configuration;}
  /*! Is this an interactive session (as opposed to a batch run that will exit)?

    See wxMaxima::IsInteractive().
  */
  bool IsInteractive() const {return !m_exitAfterEval;}
  //! Tells the worksheet that the question Maxima asked has been answered
  void QuestionAnswered();

  /*! The window this session is shown in, as far as the session may use it

    See SessionWindow. Set by the window when it creates the session.
  */
  SessionWindow &Window() const {return *m_window;}
  //! Tells the session which window shows it. Called by the window.
  void SetWindow(SessionWindow *window) {m_window = window;}
  /*! Where this session's server socket and processes send their events

    The session's own handler, not the window's: a session can move to
    another window (a tab dragged out, GH #2883) while its Maxima runs, and
    a wxProcess can't be told about a new parent. Bound to the process
    manager by CreateHelpers(). A process that outlives the session must be
    Detach()ed first, as wxMaxima::StopSessionProcesses() does. Also runs
    what the session defers, see CallAfter().
  */
  wxEvtHandler &Events() {return m_events;}
  /*! Runs a function once control is back in the event loop, unless the session is gone by then

    Everything the session or its helpers defer goes through here, never
    through the CallAfter() of Window().AsWindow() (the ctest
    check-session-callafter fails on that): the call waits in the session's
    own handler, Events(), whose destructor drops it. Queued on the window,
    a call could outlive its session -- the tab closed before the call ran,
    which then used the deleted helper it had captured -- or be dropped
    with the window a moved tab came from.
  */
  template <typename Function> void CallAfter(const Function &function) {
    m_events.CallAfter(function);
  }

private:
  friend class wxMaxima;
  friend class wxMaximaFrame;
  friend class MaximaProcessManager;
  friend class MaximaEvaluator;
  friend class MaximaResponseReader;
  friend class MaximaCommandMenus;
  friend class MaximaOutputAppender;
  friend class MaximaFileIO;

  //! See GetWorksheet()
  Worksheet *m_worksheet = nullptr;
  //! See Window()
  SessionWindow *m_window = nullptr;
  //! See Events(). Declared before m_server, which sends to it, so that it
  //! is destroyed after it.
  wxEvtHandler m_events;
  //! See GetConfiguration()
  std::unique_ptr<Configuration> m_configuration;

  /*! \name The Maxima process and its connection

    Started, connected, authenticated and stopped by MaximaProcessManager.
  */
  ///@{
  //! The socket Maxima talks to us over, once it has connected
  std::unique_ptr<Maxima> m_client;
  /*! The second connection Maxima's Lisp opens so we can interrupt it.

    Only a Lisp with threads opens one, and only once it has connected;
    MaximaProcessManager::Interrupt() falls back to SIGINT, or on MS Windows
    to GCL's shared memory, while there is none.
  */
  std::unique_ptr<MaximaInterruptChannel> m_interruptChannel;
  /*! The Right Way to delete a wxSocketServer

    The destructor might delete the server before all pending server events have been
    processed which leads to a crash.
  */
  struct ServerDeleter {
    void operator()(wxSocketServer* server) const;
  };
  /*! The server maxima connects to as client

    The destructor of the server causes
    crashes if there are still pending events.
    Instead we need to call destroy.
  */
  std::unique_ptr<wxSocketServer, ServerDeleter> m_server;
  //! The Maxima process (or the script that starts it)
  wxProcess *m_maximaProcess = nullptr;
  //! The stdout of the maxima process
  wxInputStream *m_maximaStdout = nullptr;
  //! The stderr of the maxima process
  wxInputStream *m_maximaStderr = nullptr;
  //! The stdin of the maxima process. Normally unused (commands go over the
  //! socket), but sbcl's low-level debugger (LDB) reads from here, so we keep
  //! the stream to talk to LDB. See MaximaProcessManager::WriteToMaximaStdin.
  wxOutputStream *m_maximaStdin = nullptr;
  //! True while sbcl is stopped in its low-level debugger (LDB). Set from the
  //! LDB banner on the process's stdout, cleared when the process ends. While
  //! set, user input is sent to Maxima's stdin (LDB) instead of the socket.
  bool m_inLDB = false;
  //! The process id of maxima. Is determined by ReadFirstPrompt.
  long m_pid = -1;
  //! The real process id of maxima (might be a child of m_pid).
  long m_maximaPid = -1;
  //! The port the actual maxima process (not its wrapper script) runs at
  int m_port = -1;
  //! True if maxima has sent us the correct Auth string
  bool m_maximaAuthenticated = false;
  //! True if maxima has failed to authenticate and we therefore distrust its data.
  bool m_discardAllData = false;
  //! The string Maxima needs to know in order to prove to be the correct process
  wxString m_maximaAuthString;
  /*! Double the number of consecutive unsuccessful attempts to connect to the maxima server

    Each prompt is deemed as but one hint for a working maxima while each crash counts twice
    which hinders us from endlessly restarting in case maxima crashes, outputs something
    seemingly sensible and crashes again.
  */
  int m_unsuccessfulConnectionAttempts = 11;
  /*! Did we tell maxima to close?

    If we didn't we respan an unexpectedly-closing maxima.
  */
  bool m_closing = false;
  //! Do we expect the 1st prompt from maxima to appear?
  bool m_first = true;
  //! What Maxima has sent before its first prompt
  wxString m_firstPromptBuffer;

  /*! \name What Maxima's output looks like

    The same for every session: wxMathML.lisp marks prompts and maths this
    way. They used to be members of wxMaxima.
  */
  //! @{
  //! A marker for the start of maths
  static const wxString m_mathPrefix1;
  //! Another marker for the start of maths
  static const wxString m_mathPrefix2;
  //! The marker for the start of an input prompt
  static const wxString m_promptPrefix;
  //! The marker for the end of an input prompt
  static const wxString m_promptSuffix;
  //! The first prompt Maxima will output
  static const wxString m_firstPrompt;
  //! A command that defines a function, for autocompletion
  static wxRegEx m_funRegEx;
  //! A command that assigns a variable, for autocompletion
  static wxRegEx m_varRegEx;
  //! SBCL saying it compiles a file
  static wxRegEx m_sbclCompilationRegEx;
  //! A gnuplot error message
  static wxRegEx m_gnuplotErrorRegex;
  //! @}
  //! On opening a new file we only need a new maxima process if the old one ever evaluated cells.
  bool m_hasEvaluatedCells = false;
  /*! The directory the running Maxima was started in (MAXIMA_INITIAL_FOLDER)

    Unset before the first start. Kept here rather than read back from the
    environment, which every tab's Maxima start rewrites.
  */
  std::optional<wxString> m_maximaInitialFolder;
  /*! Don't start Maxima before something in this worksheet is evaluated

    Set for a tab opened in the background, several files at once: each
    Maxima can take a lot of memory (GCL reserves a share of the RAM, SBCL a
    gigabyte), so only the worksheet in front gets one right away
    (GH #2883). MaximaProcessManager::StartMaxima() then does nothing, and
    MaximaEvaluator::TriggerEvaluation() starts it once there is something
    to evaluate.
  */
  bool m_startMaximaOnFirstEvaluation = false;
  //! Have we already shown the "Maxima hasn't connected" warning this run?
  bool m_maximaConnectWatchdogWarningShown = false;
  //! The directory with maxima's temp files
  wxString m_maximaTempDir;
  //! The directory Maxima's HTML manual is in, as Maxima told us
  wxString m_maximaHtmlDir;
  //! The current working directory maxima's file I/O is relative to.
  wxString m_CWD;
  //! The number of Jiffies Maxima had used the last time we asked
  long long m_maximaJiffies_old = 0;
  //! The number of Jiffies the CPU had made the last time
  long long m_cpuTotalJiffies_old = 0;
  //! How many bytes did maxima send us until now?
  std::size_t m_bytesFromMaxima = 0;
  ///@}

  /*! \name Timers

    None of these timers has an owner: a wxTimer without one sends its
    wxEVT_TIMER to itself, and wxMaxima binds a handler to each timer object
    (see wxMaxima's constructor). So no timer needs an id that is unique in
    its window, which several sessions in one window could not have
    guaranteed.
  */
  ///@{
  //! A timer that polls for output from the maxima process.
  wxTimer m_maximaStdoutPollTimer;
  /*! Fires once, a few seconds after Maxima's process is started.

    If by then the process is still running but has never connected back to
    us (GH #1182 -- reproducibly hangs at "Maxima started. Waiting for
    connection..." forever on macOS when the Maxima binary is quarantined by
    Gatekeeper, since a spawned, non-interactive child process can never
    answer a security prompt macOS may be silently blocking it on) this
    warns the user instead of leaving them looking at an unexplained,
    permanently stuck status message.
  */
  wxTimer m_maximaConnectWatchdogTimer;
  /*! A timer that determines when to do the next autosave;

    The actual autosave is triggered if both this timer is expired and the keyboard
    has been inactive for >10s so the autosave won't cause the application to shortly
    stop responding due to saving the file while the user is typing a word.

    This timer is used in one-shot mode so in the unlikely case that saving needs more
    time than this timer to expire the user still got a chance to do something against
    it between two expirys.
  */
  wxTimer m_autoSaveTimer;
  /* A timer that delays redraws while maxima evaluates

     If we always start a redraw when maxima has nearly finished a command that slows
     down evaluating many simple commands in a row.
  */
  wxTimer m_fastResponseTimer;
  ///@}

  /*! \name Event ids

    The ids of the events this session's sockets and processes send to
    Events(). Each session reserves its own, so that the frame can tell whose
    event it got once it shows several worksheets; until step 4 of GH #2883
    the frame and EventIDs held one set for the whole window.
  */
  ///@{
  //! wxEVT_SOCKET from m_server: Maxima connects
  wxWindowIDRef m_serverSocketId;
  //! wxEVT_END_PROCESS of m_maximaProcess
  wxWindowIDRef m_maximaProcessId;
  //! wxEVT_END_PROCESS of m_gnuplotProcess
  wxWindowIDRef m_gnuplotProcessId;
  //! wxEVT_END_PROCESS of m_gnuplotTerminalQueryProcess
  wxWindowIDRef m_gnuplotQueryTerminalsId;
  //! wxEVT_END_PROCESS of m_gnuplotPopoutCheckProcess
  wxWindowIDRef m_gnuplotPopoutCheckId;
  ///@}

  /*! \name Helpers

    The objects that run this session: they start and talk to its Maxima,
    drive its evaluation queue and turn what Maxima says into cells. They
    were members of wxMaxima until step 4 of GH #2883; a window showing
    several worksheets needs one set per worksheet. Each still holds a
    reference to the window, for the status bar, the sidebars and the
    menus. Created by CreateHelpers(), so they are null before wxMaxima's
    constructor and after its destructor.
  */
  ///@{
  //! Turns the XML Maxima sends into cells
  std::unique_ptr<MathParser> m_parser;
  //! Executes the wxMaxima IPC commands Maxima sends
  std::unique_ptr<MaximaIPC> m_ipc;
  //! The handlers for the different kinds of output Maxima sends
  std::unique_ptr<MaximaResponseReader> m_responseReader;
  //! Starts, connects to and stops Maxima and gnuplot
  std::unique_ptr<MaximaProcessManager> m_processManager;
  //! Sends the evaluation queue to Maxima, one statement at a time
  std::unique_ptr<MaximaEvaluator> m_evaluator;
  //! Appends Maxima's console output to the worksheet
  std::unique_ptr<MaximaOutputAppender> m_outputAppender;
  ///@}

  /*! \name Evaluation

    Driven by MaximaEvaluator: what is still to be sent, where the queue
    stands, and how this worksheet behaves in a batch run.
  */
  ///@{
  //! All configuration commands we still have to send to maxima
  wxString m_configCommands;
  //! Do we want to evaluate the file after startup?
  bool m_evalOnStartup = false;
  //! Do we want to exit the program after the evaluation was successful?
  bool m_exitAfterEval = false;
  //! Still honour --exit-on-error? Cleared once this worksheet has drained its
  //! own evaluation queue, so a clean batch run can exit normally without a
  //! later stray error turning into an exit-on-error.
  bool m_exitOnErrorArmed = true;
  //! Can we display the "ready" prompt right now?
  bool m_ready = false;
  //! Is Maxima busy evaluating something?
  bool m_maximaBusy = true;
  //! Did the current command run into an error?
  bool m_maximaError = false;
  //! The last input prompt Maxima sent
  wxString m_lastPrompt;
  //! Where in the cell the command that is being evaluated ends
  long m_commandIndex = -1;
  //! The number of output cells the current command has produced so far.
  long m_outputCellsFromCurrentCommand = 0;
  //! The maximum number of lines per command we will display
  long m_maxOutputCellsPerCommand = 0;
  //! Is the status bar showing "reading Maxima's output"?
  bool m_dispReadOut = false;
  //! The variable names to query for the variables pane and for internal reasons
  std::vector<wxString> m_varNamesToQuery;
  //! Do we still have to ask Maxima for the variables in m_varNamesToQuery?
  bool m_readMaximaVariables = false;
  //! Do we have to ask Maxima for new autocompletion symbols?
  bool m_updateAutocompletion = true;
  ///@}

  /*! \name What Maxima told us about itself

    Read by MaximaResponseReader from Maxima's answers.
  */
  ///@{
  //! Maxima's display2d, as it last told us
  wxString m_maximaVariable_display2d;
  //! Maxima's *alt-display2d*, as it last told us
  wxString m_maximaVariable_altdisplay2d;
  //! Maxima's engineering_format_floats, as it last told us
  wxString m_maximaVariable_engineeringFormat;
  //! Is sinnpiflag defined (it is once Maxima has loaded the fourier package)?
  bool m_fourierLoaded = false;
  //! Maxima's idea about gnuplot's location
  wxString m_gnuplotcommand = wxS("gnuplot");
#ifdef __WINDOWS__
  // For Windows, store "gnuplot.exe", even if wgnuplot.exe is preferred.
  // We query the terminals using: gnuplot -e "print GPVAL_TERMINALS"
  // and that does only work with gnuplot, not wgnuplot.
  wxString m_gnuplotcommand_commandline;
#endif
  ///@}

  /*! \name Gnuplot processes started for this worksheet

    Plots popped out of it and the probe of its gnuplot's terminals.
    ~wxMaxima() kills and detaches the processes.
  */
  ///@{
  //! The gnuplot process info
  wxProcess *m_gnuplotProcess = nullptr;
  //! Info about the gnuplot process we start for querying the terminals it supports
  wxProcess *m_gnuplotTerminalQueryProcess = nullptr;
  /*! A second, hidden, headless gnuplot invocation of the same "Pop out
    interactively" script, started alongside m_gnuplotProcess purely to
    capture warnings/errors gnuplot prints while preparing the plot.

    m_gnuplotProcess itself is never redirected: doing so would replace its
    console's real stdin/stdout with pipes we own, silently breaking the
    "type further gnuplot commands into the popped-out console" feature the
    manual documents. This second process runs with `set term unknown` (no
    display needed) and Redirect()ed streams instead, so it never shows a
    window of its own - see OnGnuplotPopoutCheckClose().
  */
  wxProcess *m_gnuplotPopoutCheckProcess = nullptr;
  //! The temp file m_gnuplotPopoutCheckProcess reads its script from; removed
  //! once OnGnuplotPopoutCheckClose() has read back its output.
  wxString m_gnuplotPopoutCheckFile;
  /*! The gnuplot command whose terminal support we already probed.

    Set when a terminal query completes. A Maxima restart re-sends
    gnuplot_command; if it resolves to the same gnuplot as before, its
    capabilities haven't changed and no new probe process is spawned - the
    cached UsePngCairo() answer is pushed to the new Maxima by ConfigChanged()
    anyway.
  */
  wxString m_gnuplotProbedCommand;
  ///@}

  /*! \name The file and its autosave

    Opened and saved by MaximaFileIO.
  */
  ///@{
  //! Has the worksheet been saved since it last changed?
  bool m_fileSaved = true;
  /*! The file to open once the frame is idle

    Set between wxMaxima's constructor and the idle event that opens it, which
    clears it before opening (see wxMaxima::OnIdle()).
  */
  wxString m_fileToOpen;
  //! Is true if opening the file from the command line failed before updating the statusbar.
  bool m_openInitialFileError = false;
  //! The last name GetTempAutosavefileName() has returned.
  wxString m_tempfileName;
  ///@}
};

#endif // WORKSHEETSESSION_H
