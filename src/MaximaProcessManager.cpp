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
  Implements the Maxima process/socket lifecycle extracted from the wxMaxima
  god class.
*/

#include "MaximaProcessManager.h"
#include "StartupTimes.h"
#include "wxMaxima.h"
#include "Maxima.h"
#include "EventIDs.h"
#include "dialogs/MaximaNotStartingDialog.h"
#include "dialogs/LoggingMessageDialog.h"
#include <wx/sstream.h>
#include <wx/tokenzr.h>

#include "ChildProcess.h"
#include "ProcessTree.h"
#include "PackagePrefixes.h"
#include "BuildConfig.h"
#include "MaximaItemQueue.h"
#include "GnuplotProgram.h"
#include <wx/config.h>
#include <chrono>
#include <memory>
#include <vector>

#ifdef __WXMSW__
#include <windows.h>
#include <tlhelp32.h>
#endif

#ifndef __WXMSW__
#include <csignal>
#include <cstring>
#include <sys/types.h>
#endif

// ---------------------------------------------------------------------------
// If wxMaxima is terminated by a signal (or crashes) our destructor (and hence
// KillMaxima()) does not run, so a child Maxima would be orphaned. Worse, a
// Maxima busy in a computation only notices its closed control socket the next
// time it reads from it, so it keeps running and eats CPU/RAM. To avoid that we
// keep an async-signal-safe registry of running child Maxima group-leader PIDs
// and SIGKILL them from a SIGTERM/SIGINT/SIGHUP handler (and from
// OnFatalException()). On Windows Maxima runs under maxima.bat and the existing
// taskkill-based cleanup is used instead; everything here compiles to no-ops.
// ---------------------------------------------------------------------------
#ifndef __WXMSW__
namespace {
// One slot per wxMaxima window. We only register/unregister from the main (GUI)
// thread and each slot is a sig_atomic_t (atomic single writes), so the handler
// never sees a torn value and no locking is needed.
constexpr int kMaxChildMaximas = 256;
volatile sig_atomic_t s_childMaximaPids[kMaxChildMaximas] = {};

void wxmTerminationSignalHandler(int sig) {
  MaximaProcessManager::KillAllChildMaximas();
  // The disposition was reset to default by SA_RESETHAND before we were called,
  // so re-raising now performs the default action (terminate) with the right
  // status. raise() and the work above are all async-signal-safe.
  raise(sig);
}
} // namespace
#endif

void MaximaProcessManager::RegisterChildMaxima(long pid) {
#ifndef __WXMSW__
  if (pid <= 0)
    return;
  for (auto &slot : s_childMaximaPids) {
    if (slot == 0) {
      slot = static_cast<sig_atomic_t>(pid);
      return;
    }
  }
#else
  (void)pid;
#endif
}

void MaximaProcessManager::UnregisterChildMaxima(long pid) {
#ifndef __WXMSW__
  if (pid <= 0)
    return;
  for (auto &slot : s_childMaximaPids) {
    if (slot == static_cast<sig_atomic_t>(pid)) {
      slot = 0;
      return;
    }
  }
#else
  (void)pid;
#endif
}

void MaximaProcessManager::KillAllChildMaximas() {
#ifndef __WXMSW__
  for (sig_atomic_t pid : s_childMaximaPids) {
    if (pid > 0) {
      // Interactive Maxima is a process-group leader, so the negative pid kills
      // the whole group (the maxima wrapper and the Lisp it forks). In batch
      // mode it is not a group leader: the group kill is then a harmless ESRCH
      // no-op and the direct kill takes down the wrapper.
      kill(static_cast<pid_t>(-pid), SIGKILL);
      kill(static_cast<pid_t>(pid), SIGKILL);
    }
  }
#endif
}

void MaximaProcessManager::SetupTerminationHandlers() {
#ifndef __WXMSW__
  struct sigaction sa;
  memset(&sa, 0, sizeof(sa));
  sa.sa_handler = wxmTerminationSignalHandler;
  sigemptyset(&sa.sa_mask);
  // SA_RESETHAND: after we kill Maxima and re-raise, the default action runs and
  // a repeated signal is handled normally (no risk of looping in the handler).
  sa.sa_flags = SA_RESETHAND;
  sigaction(SIGTERM, &sa, nullptr);
  sigaction(SIGINT, &sa, nullptr);
  sigaction(SIGHUP, &sa, nullptr);
#endif
}

void MaximaProcessManager::ServerEvent(wxSocketEvent &event) {
  switch (event.GetSocketEvent()) {
  case wxSOCKET_CONNECTION:
    OnMaximaConnect();
    break;

  default:
    wxLogMessage(_("Encountered an unknown socket event."));
    break;
  }
}

void MaximaProcessManager::OnMaximaConnect() {
  if (m_session.m_client && (m_session.m_client->IsConnected())) {
    // Once Maxima is connected, it opens a second connection to interrupt
    // it through (see MaximaInterruptChannel) -- or somebody else on this
    // machine connects, which the channel's handshake rejects.
    if (m_session.m_server == nullptr)
      return;
    wxSocketBase *socket = m_session.m_server->Accept(false);
    if (m_session.m_interruptChannel && !m_session.m_interruptChannel->IsDead()) {
      // Keep the channel we have: a newcomer mustn't be able to replace it.
      wxLogMessage(_("New connection attempt whilst already connected."));
      if (socket)
        socket->Destroy();
      return;
    }
    m_session.m_interruptChannel =
      std::make_unique<MaximaInterruptChannel>(socket, m_session.m_maximaAuthString);
    return;
  }
  if (m_session.m_maximaProcess == nullptr) {
    wxLogMessage(_("New connection attempt, but no currently running maxima process."));
    return;
  }
  if (m_session.m_server == nullptr) {
    wxLogMessage(_("New connection attempt, but no currently no socket maxima could connect to."));
    return;
  }

  m_session.Window().NetworkStatus(StatusBar::idle);
  if(m_session.GetWorksheet())
    m_session.GetWorksheet()->QuestionAnswered();

  m_session.m_client = std::make_unique<Maxima>(m_session.m_server->Accept(false), &m_session.GetConfiguration());
  if (m_session.m_client->IsConnected()) {
    m_session.m_maximaConnectWatchdogTimer.Stop();
    wxm::startup::Mark(wxS("Maxima connected"));
    m_session.m_client->Bind(EVT_MAXIMA, &MaximaProcessManager::MaximaEvent, this);
    m_session.m_evaluator->SetupVariables();
  } else {
    wxLogMessage(_("Connection attempt, but connection failed."));
    m_session.m_unsuccessfulConnectionAttempts++;
    if (m_session.m_unsuccessfulConnectionAttempts < 12) {
      wxLogMessage(_("Trying to restart maxima."));
      StartMaxima(true);
      return;
    }
  }
}

bool MaximaProcessManager::StartServer() {
  if (m_session.m_server) {
    if(m_session.m_server->IsOk())
      m_session.m_server->Close();
    m_session.m_server.reset();
  }
  m_session.m_port = m_session.GetConfiguration().DefaultPort() + m_session.m_unsuccessfulConnectionAttempts;

  do {
    wxLogMessage(_("Trying to start the socket a Maxima on the local "
                   "machine can connect to on port %i"), m_session.m_port);

    // Currently, only wxIPV4address is implemented (current wxWidgets 3.2.6)
    // https://docs.wxwidgets.org/3.2.6/classwx_i_paddress.html
    wxIPV4address addr;
    if (!addr.LocalHost())
      wxLogMessage(_("Cannot set the communication address to localhost."));
    if (!addr.Service(m_session.m_port))
      wxLogMessage(_("Cannot set the communication port to %i."), m_session.m_port);
    m_session.m_server = std::unique_ptr<wxSocketServer,
                               WorksheetSession::ServerDeleter>(
                                              new wxSocketServer(addr, wxSOCKET_WAITALL_WRITE));
    if (!m_session.m_server->IsOk()) {
      m_session.m_port++;
      m_session.m_server.reset();
    }
  } while (((m_session.m_port < m_session.GetConfiguration().DefaultPort() + 15000) &&
            (m_session.m_port < 65535) && (!m_session.m_server)));

  if (!m_session.m_server) {
    m_session.Window().StatusText(_("Starting server failed"));
    m_session.Window().NetworkStatus(StatusBar::error);
    // Deferred: StartServer runs inside StartMaxima, which can itself run
    // under a wxProcess-termination event (restart after a crash); no modal
    // dialogs inside event handlers.
    m_session.Window().AsWindow()->CallAfter([]{
      LoggingMessageBox(_("wxMaxima could not start a server.\n\n"
                          "Please check you have network support\n"
                          "enabled, that no internet safety appliance is configured "
                          "to intercept creation of servers even if said server only accepts "
                          "connections from local application (maxima insists on the graphical "
                          "frontend acting as a server it can connect on over a local socket) "
                          "and try again!"),
                        _("Fatal error"), wxOK | wxICON_ERROR);
    });

    return false;
  } else {
    m_session.m_server->SetEventHandler(m_session.Events(), m_session.m_serverSocketId);
    m_session.m_server->Notify(true);
    m_session.m_server->SetNotify(wxSOCKET_CONNECTION_FLAG);
    m_session.m_server->SetTimeout(30);
    m_session.Window().StatusText(_("Server started"));
    return true;
  }
}

bool MaximaProcessManager::StartMaxima(bool force) {
  if (force)
    m_session.m_startMaximaOnFirstEvaluation = false;
  if (m_session.m_startMaximaOnFirstEvaluation) {
    m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::disconnected);
    m_session.Window().StatusText(
      _("Maxima will start once something in this worksheet is evaluated."), false);
    return true;
  }
  wxString dirname;
  {
    wxString filename;
    if(m_session.GetWorksheet())
      filename = m_session.GetWorksheet()->GetCurrentFile();
    // At startup the worksheet doesn't have a file yet -- but if wxMaxima was
    // asked to open one we already know which directory Maxima will have to
    // run in, and starting it there right away is what makes opening that
    // file reuse this process instead of killing it and spawning a second
    // one. Maxima reads MAXIMA_INITIAL_FOLDER once, at startup, so a process
    // started in the wrong directory cannot be moved to the right one later:
    // guessing the directory here is the only way to get one process per
    // file opened rather than two.
    if (filename.IsEmpty())
      filename = m_session.m_fileToOpen;
    if (!filename.IsEmpty()) {
      wxFileName dir(filename);
      dir.MakeAbsolute();
      dirname = dir.GetPath();
    }
  }
  // We only need to start or restart maxima if we aren't connected to a maxima
  // that till now never has done anything and therefore is in perfect working
  // order.
  // Unset until the first Maxima was started: then no directory is current.
  const wxString dirname_Old = m_session.m_maximaInitialFolder.value_or(wxString());

  if ((m_session.m_maximaProcess == nullptr) || (m_session.m_hasEvaluatedCells) || force ||
      (dirname != dirname_Old)) {
    if (!StartServer())
      return false;

    if ((m_session.m_maximaProcess != nullptr) || (m_session.m_pid >= 0) || (m_session.m_client))
      {
        m_session.m_unsuccessfulConnectionAttempts = 0;
        KillMaxima();
      }

    m_session.Window().XmlInspectorClear();

    // Maxima isn't in lisp mode
    m_session.GetConfiguration().InLispMode(false);

    // Maxima isn't asking questions
    m_session.QuestionAnswered();

    // If we have an open file tell Maxima to start in the directory the file is
    // in
    wxUnsetEnv("MAXIMA_INITIAL_FOLDER");
    m_session.m_maximaInitialFolder = wxString();
    if (!dirname.IsEmpty()) {
      if (wxDirExists(dirname)) {
        // Tell Maxima to start in the directory the file is in
        wxSetEnv(wxS("MAXIMA_INITIAL_FOLDER"), dirname);
        m_session.m_maximaInitialFolder = dirname;
      } else {
        wxLogWarning(wxS("Directory %s doesn't exist. Maxima "
                         "might complain about that."),
                     dirname);
      }
    }

    m_session.m_maximaStdoutPollTimer.StartOnce(MAXIMAPOLLMSECS);

    wxString command = m_session.Window().GetCommand();
    if (!command.IsEmpty()) {
      command.Append(wxString::Format(wxS(" -s %d "), (int)m_session.m_port));

      m_session.m_maximaProcess = new wxProcess(&m_session.Events(), m_session.m_maximaProcessId);
      m_session.m_maximaProcess->Redirect();
      //      m_session.m_maximaProcess->SetPriority(wxPRIORITY_MAX);
      m_session.m_first = true;
      m_session.m_firstPromptBuffer.Clear();
      m_session.m_pid = -1;
      m_session.m_maximaPid = -1;
      wxLogMessage(_("Running maxima as: %s"), command);

      wxEnvVariableHashMap environment =
        m_session.GetConfiguration().MaximaEnvironment();
      // MAXIMA_SIGNALS_THREAD is deliberately not set any more: it made an
      // SBCL or CCL Maxima on MS Windows start a thread that polls a
      // shared-memory segment for Ctrl+G. Both Lisps have threads, so they
      // open wxMaxima's own interrupt channel instead (MaximaInterruptChannel),
      // which needs neither the pid nor Maxima's winkill_lib.dll.
      // TODO: Is this still necessary for gnuplot on MacOs?
#if defined __WXOSX__
      environment["DISPLAY"] = ":0.0";
#endif
      m_session.m_maximaAuthenticated = false;
      m_session.m_discardAllData = false;
      // XOR OS entropy (RandomEntropy()) with PRNG output so the token is strong
      // when either source is good — entropy of the XOR is >= max(both sources).
      static constexpr size_t TOKEN_BYTES = 512;
      static_assert(TOKEN_BYTES % sizeof(uint32_t) == 0, "TOKEN_BYTES must be a multiple of 4");
      std::unique_ptr<wxExecuteEnv> env = std::make_unique<wxExecuteEnv>();
      wxMemoryBuffer membuf(TOKEN_BYTES);
      std::uniform_int_distribution<unsigned int> byteUD(0, 255);
      for (size_t i = 0; i < TOKEN_BYTES / sizeof(uint32_t); i++) {
        auto rdVal = static_cast<uint32_t>(m_session.GetConfiguration().RandomEntropy());
        for (size_t j = 0; j < sizeof(uint32_t); j++) {
          membuf.AppendByte(static_cast<char>(
            static_cast<unsigned char>(rdVal & 0xFFu) ^
            static_cast<unsigned char>(byteUD(m_session.GetConfiguration().RandomEngine()))));
          rdVal >>= 8;
        }
      }
      m_session.m_maximaAuthString = wxBase64Encode(membuf);
      environment["MAXIMA_AUTH_CODE"] = m_session.m_maximaAuthString;

      env->env = std::move(environment);
      Configuration::g_stats.maximaProcessesSpawned++;
      m_session.m_pid = wxExecute(
          command,
          wxEXEC_ASYNC | wxEXEC_HIDE_CONSOLE | wxEXEC_MAKE_GROUP_LEADER,
          m_session.m_maximaProcess, env.get());
      if (m_session.m_pid <= 0) {
        // wxExecute() returns 0 for "failed", which kill() would read as
        // "wxMaxima's own process group": an interrupt or a restart would
        // then have signalled wxMaxima itself.
        m_session.m_pid = -1;
        m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::process_wont_start);
        m_session.Window().StatusText(_("Cannot start the maxima binary"));
        m_session.m_maximaProcess = nullptr;
        m_session.m_maximaStdout = nullptr;
        m_session.m_maximaStderr = nullptr;
        m_session.Window().NetworkStatus(StatusBar::offline);
        // Deferred: StartMaxima can run under a wxProcess-termination event
        // (restart after a crash), and a modal dialog inside an event handler
        // pumps the event queue reentrantly. The stack-allocated dialog also
        // fixes a leak (the old new'd dialog was never destroyed).
        m_session.Window().AsWindow()->CallAfter([this]{
          MaximaNotStartingDialog dlg(m_session.Window().AsWindow(), -1, &m_session.GetConfiguration(),
                                      _("Failed to start Maxima"));
          dlg.ShowModal();
        });
        return false;
      }
      // Track this Maxima so a termination signal / crash can kill it even if
      // our destructor never runs (see the registry above the class methods).
      MaximaProcessManager::RegisterChildMaxima(m_session.m_pid);
      m_session.m_maximaStdout = m_session.m_maximaProcess->GetInputStream();
      m_session.m_maximaStderr = m_session.m_maximaProcess->GetErrorStream();
      // Maxima's stdin: normally unused (commands go over the socket), but
      // sbcl's low-level debugger reads its input from here.
      m_session.m_maximaStdin = m_session.m_maximaProcess->GetOutputStream();
      m_session.m_inLDB = false;
      m_session.m_lastPrompt = wxS("(%i1) ");
      m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::wait_for_start);
      // Warn the user (GH #1182) if the process we just spawned is still
      // alive but never connects back to us within a few seconds.
      //
      // Deferred via CallAfter(): a caller of StartMaxima() (e.g.
      // MaximaFileIO::OpenWXMXFile(), right after this call returns) often
      // does substantial synchronous work next -- inserting and laying out
      // a freshly parsed worksheet, which for a large document can itself
      // take several seconds on the very same (main, GUI) thread that also
      // needs to be free to notice Maxima's incoming connection. Arming
      // the timer here, before that work runs, would spend the watchdog's
      // whole 5-second budget on our own busy-ness -- and then misreport
      // it as Maxima having failed to connect. Arming it only once we're
      // actually back at the event loop (hence genuinely idle and able to
      // process an incoming connection) measures the 5 seconds fairly.
      WorksheetSession *session = &m_session;
      m_session.Window().AsWindow()->CallAfter([session] { session->m_maximaConnectWatchdogTimer.StartOnce(5000); });
    } else {
      m_session.Window().NetworkStatus(StatusBar::offline);
      wxLogMessage(_("Cannot find a maxima binary and no binary chosen in the "
                     "config dialogue."));
      return false;
    }
    if(m_session.GetWorksheet())
      m_session.GetWorksheet()->GetErrorList().Clear();

    // Initialize the performance counter.
    m_session.Window().ResetMaximaCPUMeasurement();
  }
  return true;
}

void MaximaProcessManager::KillMaxima(bool logMessage) {
  m_session.m_maximaConnectWatchdogTimer.Stop();
  m_skipOutputUntilPrompt = false;
  m_skippedOutputItems = 0;
  if (logMessage && (m_session.m_closing || (m_session.m_maximaProcess == nullptr) || (m_session.m_pid > 0))) {
    if (m_session.m_maximaPid > 0)
      wxLogMessage("Killing Maxima. Wrapper PID=%ld, Maxima PID=%ld", m_session.m_pid,
                   m_session.m_maximaPid);
    else
      wxLogMessage("Killing Maxima. PID=%ld", m_session.m_pid);
    m_session.Window().HistoryMaximaSessionStart();
  }
  m_session.m_discardAllData = true;
  m_session.m_closing = true;
  if(m_session.GetWorksheet())
    {
      m_session.Window().ResetWatchedVariableValues();
      m_session.m_varNamesToQuery = m_session.Window().WatchedVariableNames();
    }
  m_session.m_configCommands.Clear();
  // The new maxima process will be in its initial condition => mark it as such.
  m_session.m_hasEvaluatedCells = false;
  m_session.m_maximaError = false;

  if(m_session.GetWorksheet())
    {
      m_session.GetWorksheet()->SetWorkingGroup(nullptr);
      m_session.GetWorksheet()->GetEvaluationQueue().Clear();
    }
  m_session.Window().EvaluationQueueLength(0);

  // We start checking for Maximas output again as soon as we send some data to
  // the program.
  m_session.Window().MaximaCPUPercentage(0);
  m_session.m_CWD.Clear();
  m_session.QuestionAnswered();

  if(m_session.m_maximaProcess) {
    // If Maxima no more has a stdout it should automatically close
    m_session.m_maximaProcess->CloseOutput();
  }
  m_session.m_maximaStdout = nullptr;
  m_session.m_maximaStderr = nullptr;
  m_session.m_maximaStdin = nullptr;
  m_session.m_inLDB = false;
  // This closes Maxima's network connection.
  m_session.m_client.reset();
  m_session.m_interruptChannel.reset();

  // Without a Maxima process (none was started yet, as in a tab that starts
  // Maxima on its first evaluation, or it has ended already) m_pid is -1,
  // which names no process -- and kill() reads -1 as "every process I may
  // signal": wxProcess::Exists(-1) is always true, and with wxKILL_CHILDREN
  // the SIGTERM and SIGKILL below went to process 1. So everything that
  // needs Maxima's process id happens only if there is one.
  if (m_session.m_pid > 0)
    StopMaximaProcess();

  // Set m_session.m_pid to -1.The process really shouldn't exist any more.
  MaximaProcessManager::UnregisterChildMaxima(m_session.m_pid);
  m_session.m_pid = -1;
  m_session.m_maximaPid = -1;

  // We don't need to be informed any more if the maxima process we just tried to
  // kill actually exits.
  if(m_session.m_maximaProcess) {
    m_session.m_maximaProcess->Detach();
    m_session.m_maximaProcess = nullptr;
  }
}

void MaximaProcessManager::StopMaximaProcess() {
  // Finally found a long outstanding problem with leftover Lisp processes
  // (using debugging with command line Maxima and netcat):
  //
  // On Windows just closing the network (kill the netcat server) does NOT
  // terminate the Lisp, which is running in the background.
  // Don't know why. But do not try to do that, just kill the Maxima process (using "taskkill")!
#ifndef __WINDOWS__
  // If the process really exists after that, kill it with Signals. An ended
  // process "exists" until wxWidgets has collected its exit status, but its
  // process group may still have members (the Lisp, if the maxima script
  // didn't exec() it), which wxKILL_CHILDREN reaches.
  wxKillError killresult;
  if (wxProcess::Exists(m_session.m_pid)) {
    killresult = wxProcess::Kill(m_session.m_pid, wxSIGTERM, wxKILL_CHILDREN);
    wxLogMessage("Kill Maxima (SIGTERM). killresult=%d  [0=wxKILL_OK]", killresult);
  }
  if (wxProcess::Exists(m_session.m_pid)) {
    killresult = wxProcess::Kill(m_session.m_pid, wxSIGKILL, wxKILL_CHILDREN);
    wxLogMessage("Kill Maxima (SIGKILL). killresult=%d  [0=wxKILL_OK]", killresult);
  }
#else
  // Windows: it is complicated
  // wxSIGTERM seems not be enough, we need wxSIGKILL. See:
  // https://github.com/wxWidgets/wxWidgets/issues/15356
  //
  // However - I identified a wxWidgets issue, that only the direct children are killed
  // with wxKill(..., wxKILL_CHILDREN):
  // https://github.com/wxWidgets/wxWidgets/issues/25069
  // Since it will take some time until wxWidgets distributions with this fix are released and in use,
  // use the "taskkill" solution now.
  wxArrayString taskkill_out, taskkill_err;
  // wxEXEC_NOEVENTS: wait for taskkill *without* dispatching events. The plain
  // wxEXEC_SYNC default spins a nested event loop here, which re-enters
  // ProcessPendingEvents() on the Maxima wxEvtHandler we are in the middle of
  // tearing down (m_session.m_client was just reset above) -- tripping
  // "should have pending events if called" (event.cpp) and, with asserts
  // enabled, aborting; in release it could wedge. We do not need the event loop
  // while killing Maxima (the wxMilliSleep wait loop just below is already a
  // blocking, event-free wait), so suppress event dispatch for the kill.
  wxExecute(wxString::Format("taskkill /PID %ld /F /T", m_session.m_pid), taskkill_out, taskkill_err, wxEXEC_SYNC | wxEXEC_NOEVENTS);
  for (size_t i=0; i<taskkill_out.GetCount(); ++i)
    wxLogMessage("taskkill_out: %s", taskkill_out.Item(i));
  for (size_t i=0; i<taskkill_err.GetCount(); ++i)
    wxLogMessage("taskkill_err: %s", taskkill_err.Item(i));
#endif
  // Wait for Maxima to actually exit before we clean up its temporary files.
  // Not by asking wxProcess::Exists(), which kept answering yes: Maxima is our
  // child, and it stays in the process table until wxWidgets has collected
  // its exit status -- in the event loop, not while we wait here. So every
  // stop of Maxima took the whole two seconds.
  wxm::WaitForChildToEnd(m_session.m_pid, std::chrono::seconds(2));

  // As we might have killed maxima before it was able to clean up its
  // temp files we try to do so manually now:
  if (m_session.m_maximaTempDir != wxEmptyString) {
    if (wxFileExists(m_session.m_maximaTempDir + wxS("/maxout") +
                     wxString::Format("%li.gnuplot", m_session.m_pid)))
      wxRemoveFile(m_session.m_maximaTempDir + wxS("/maxout") +
                   wxString::Format("%li.gnuplot", m_session.m_pid));
    if (wxFileExists(m_session.m_maximaTempDir + wxS("/data") +
                     wxString::Format("%li.gnuplot", m_session.m_pid)))
      wxRemoveFile(m_session.m_maximaTempDir + wxS("/data") +
                   wxString::Format("%li.gnuplot", m_session.m_pid));
    if (wxFileExists(m_session.m_maximaTempDir + wxS("/maxout") +
                     wxString::Format("%li.xmaxima", m_session.m_pid)))
      wxRemoveFile(m_session.m_maximaTempDir + wxS("/maxout") +
                   wxString::Format("%li.xmaxima", m_session.m_pid));
    if (wxFileExists(m_session.m_maximaTempDir + wxS("/maxout_") +
                     wxString::Format("%li.gnuplot", m_session.m_pid)))
      wxRemoveFile(m_session.m_maximaTempDir + wxS("/maxout_") +
                   wxString::Format("%li.gnuplot", m_session.m_pid));
    if (wxFileExists(m_session.m_maximaTempDir + wxS("/data_") +
                     wxString::Format("%li.gnuplot", m_session.m_pid)))
      wxRemoveFile(m_session.m_maximaTempDir + wxS("/data_") +
                   wxString::Format("%li.gnuplot", m_session.m_pid));
    if (wxFileExists(m_session.m_maximaTempDir + wxS("/maxout_") +
                     wxString::Format("%li.xmaxima", m_session.m_pid)))
      wxRemoveFile(m_session.m_maximaTempDir + wxS("/maxout_") +
                   wxString::Format("%li.xmaxima", m_session.m_pid));

    // Remove leftover png images from with_slider_draw, etc. (issue #2081).
    wxDir dir(m_session.m_maximaTempDir);
    wxString file;
    bool cont = dir.GetFirst(&file, wxString::Format("maxout_%li_*.png", m_session.m_pid), wxDIR_FILES);
    while (cont) {
      wxRemoveFile(m_session.m_maximaTempDir + wxS("/") + file);
      cont = dir.GetNext(&file);
    }
  }
}

void MaximaProcessManager::OnMaximaClose(){
  if ((m_session.m_pid > 0) && wxProcess::Exists(m_session.m_pid)) KillMaxima();
  m_session.m_maximaProcess = nullptr;
  MaximaProcessManager::UnregisterChildMaxima(m_session.m_pid);
  m_session.m_pid = -1;
  if (m_session.m_maximaStdout) {
    wxTextInputStream istrm(*m_session.m_maximaStdout, wxS('\t'),
                            wxConvAuto(wxFONTENCODING_UTF8));
    wxString o;
    wxChar ch;
    while (((ch = istrm.GetChar()) != wxS('\0')) && (m_session.m_maximaStdout->CanRead()))
      o += ch;

    wxString o_trimmed = o;
    o_trimmed.Trim();
    if (!o.IsEmpty())
      wxLogMessage(_("Last message from maxima's stdout: %s"), o);
  }
  if (m_session.m_maximaStderr) {
    wxTextInputStream istrm(*m_session.m_maximaStderr, wxS('\t'),
                            wxConvAuto(wxFONTENCODING_UTF8));
    wxString o;
    wxChar ch;
    while (((ch = istrm.GetChar()) != wxS('\0')) && (m_session.m_maximaStderr->CanRead()))
      o += ch;

    wxString o_trimmed = o;
    o_trimmed.Trim();
    if (!o.IsEmpty())
      wxLogMessage(_("Last message from maxima's stderr: %s"), o);
  }
  m_session.m_maximaStdout = nullptr;
  m_session.m_maximaStderr = nullptr;
  m_session.m_maximaStdin = nullptr;
  // An LDB session ends with its process: retire the pending prompt's answer
  // cell (and the question-pending state that made it clickable).
  if (m_session.m_inLDB)
    m_session.QuestionAnswered();
  m_session.m_inLDB = false;
  m_session.Window().NetworkStatus(StatusBar::offline);
  if (!m_session.m_closing) {
    m_session.Window().StatusText(_("Maxima process terminated unexpectedly."));

    if (m_session.m_first) {
      // Deferred: we are inside a wxProcess-termination event handler; a
      // modal box here would pump the event queue reentrantly and would also
      // hold up the restart attempt below until the user dismisses it.
      m_session.Window().AsWindow()->CallAfter([]{
        LoggingMessageBox(
                          _("Can not start Maxima. The most probable cause is that Maxima "
                            "isn't installed (it can be downloaded from "
                            "https://maxima.sourceforge.io) or in wxMaxima's config dialogue "
                            "the setting for Maxima's location is wrong."),
                          _("Error"), wxOK | wxICON_ERROR);
      });
    }

    // Let's see if maxima has told us why this did happen.
    m_session.m_responseReader->ReadStdErr();
    m_session.m_outputAppender->ConsoleAppend(wxS("\nMaxima exited...\n"), MC_TYPE_ERROR);

    if (m_session.m_unsuccessfulConnectionAttempts > 10)
      m_session.m_outputAppender->ConsoleAppend(wxS("Restart Maxima with 'Maxima->Restart Maxima'.\n"),
                    MC_TYPE_ERROR);
    else {
      m_session.m_outputAppender->ConsoleAppend(wxS("Trying to restart Maxima.\n"), MC_TYPE_ERROR);
      // Perhaps we shouldn't restart maxima again if it outputs a prompt and
      // crashes immediately after => Each prompt is deemed as but one hint
      // for a working maxima while each crash counts twice.
      m_session.m_unsuccessfulConnectionAttempts += 2;
      StartMaxima(true);
    }
    // No prompt will ever end the command the dead Maxima was working on.
    // KillMaxima() resets the working group, but it only runs above if the
    // process still exists, and in StartMaxima() only if Maxima is restarted:
    // otherwise the cell went on looking as if Maxima were evaluating it.
    if(m_session.GetWorksheet()) {
      m_session.GetWorksheet()->GetEvaluationQueue().Clear();
      m_session.GetWorksheet()->SetWorkingGroup(nullptr);
    }
  }
  // We did close Maxima on purpose (m_session.m_closing==true) - do not restart it.
  //else
  //  StartMaxima(true);

  m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::disconnected);
  m_session.Window().UpdateMenusAndToolBar();
}

bool MaximaProcessManager::WriteToMaximaStdin(const wxString &line) {
  if (!m_session.m_maximaStdin)
    return false;

  wxString toSend = line;
  if (!toSend.EndsWith(wxS("\n")))
    toSend += wxS("\n");

  // LDB is a plain-ASCII line protocol; UTF-8 is a safe superset for it.
  // The write goes straight to the pipe fd (wxPipeOutputStream is unbuffered),
  // so LDB - waiting synchronously on stdin - sees it immediately. We must NOT
  // CloseOutput() here: that would send EOF and end the LDB session after a
  // single command.
  const wxScopedCharBuffer utf8 = toSend.utf8_str();
  m_session.m_maximaStdin->Write(utf8.data(), utf8.length());
  if (m_session.m_maximaStdin->GetLastError() != wxSTREAM_NO_ERROR) {
    wxLogMessage(_("Failed to write to Maxima's stdin (LDB)."));
    return false;
  }
  return true;
}

void MaximaProcessManager::OnMaximaClose(wxProcessEvent &event) {
  // Skip() on every path: it leaves the event unprocessed, which tells
  // wxProcess::OnTerminate to delete the wxProcess object itself (see
  // OnGnuplotQueryTerminals). Without it the object of every ended Maxima
  // process leaked - and a "delete it ourselves instead" would double-free.
  event.Skip();
  if(event.GetPid() != m_session.m_pid)
    return;
  OnMaximaClose();
}


void MaximaProcessManager::OnItemTimer(wxTimerEvent &WXUNUSED(event)) {
  ProcessItems();
}

void MaximaProcessManager::ReportSkippedOutput() {
  m_skipOutputUntilPrompt = false;
  if (m_skippedOutputItems > 0)
    m_session.m_outputAppender->DoRawConsoleAppend(
      wxString::Format(_("(%li lines of output Maxima had already sent when "
                         "it was interrupted were not displayed.)"),
                       m_skippedOutputItems),
      MC_TYPE_WARNING);
  m_skippedOutputItems = 0;
}

void MaximaProcessManager::HoldItems(bool hold) {
  m_holdItems = hold;
  if (!hold && !m_itemTimer.IsRunning())
    m_itemTimer.StartOnce(1);
}

void MaximaProcessManager::ProcessItems() {
  if (m_holdItems)
    return;
  // Output Maxima sends in a row is laid out once, when the row ends (or the
  // time is up), instead of once per line.
  std::unique_ptr<Worksheet::OutputBatch> outputBatch;
  const auto result = DrainForAtMost(
    std::chrono::milliseconds(ItemBudgetMs),
    [this](MaximaItemQueue::Item &item) {
      // Fetched anew for every item: handling one can replace or delete the
      // connection.
      return m_session.m_client && m_session.m_client->TakeItem(item);
    },
    [this, &outputBatch](const MaximaItemQueue::Item &item) {
      if (m_skipOutputUntilPrompt) {
        switch (item.cause) {
        case Maxima::XML_MATHS:
        case Maxima::XML_TOOLONGMATHS:
        case Maxima::XML_ASCIIMATH:
          m_skippedOutputItems++;
          return true;
        case Maxima::XML_PROMPT:
          outputBatch.reset();
          ReportSkippedOutput();
          break;
        default:
          break;
        }
      }
      switch (item.cause) {
      case Maxima::READ_MISC_TEXT:
      case Maxima::XML_MATHS:
      case Maxima::XML_TOOLONGMATHS:
      case Maxima::XML_ASCIIMATH:
      case Maxima::STRING_FOR_XMLINSPECTOR:
        if (!outputBatch)
          outputBatch = std::make_unique<Worksheet::OutputBatch>(m_session.GetWorksheet());
        break;
      default:
        // A prompt, a question, a variable update, ...: whatever handling
        // it does finds the output that came before it laid out, as it
        // always did.
        outputBatch.reset();
      }
      wxThreadEvent event(EVT_MAXIMA);
      event.SetInt(item.cause);
      event.SetString(item.data);
      MaximaEvent(event);
      return true;
    });
  outputBatch.reset();
  if (result == DrainResult::TimeUp)
    m_itemTimer.StartOnce(1);
}

void MaximaProcessManager::MaximaEvent(wxThreadEvent &event) {
  using std::swap;
  // Reentrancy tripwire: see m_inMaximaEvent's documentation. If this assert
  // fires, some code reachable from a Read* handler below pumped the event
  // queue (typically a modal dialog) - defer that dialog with CallAfter
  // instead.
  wxASSERT_MSG(!m_inMaximaEvent,
               wxS("MaximaEvent() re-entered: a nested event loop ran inside "
                   "a Maxima data handler"));
  struct FlagHolder {
    explicit FlagHolder(bool &flag) : m_flag(flag) { m_flag = true; }
    ~FlagHolder() { m_flag = false; }
    bool &m_flag;
  } inEventFlag(m_inMaximaEvent);
  // Don't interpret data from a Maxima process we don't trust: either its
  // authentication against MAXIMA_AUTH_CODE failed (so whatever connected to
  // our socket might not be the Maxima we started), or we are in the process
  // of killing it. This gate is what makes m_discardAllData actually discard;
  // it got lost when the chunk interpreter moved to the worker-thread
  // architecture. Lifecycle events stay live so shutdown still works.
  if (m_session.m_discardAllData) {
    switch (event.GetInt()) {
    // Lets the waiting items be taken from the queue: each of them then
    // passes this gate as an event of its own, and is dropped.
    case Maxima::DATA_AVAILABLE:
    case Maxima::WRITE_ERROR:
    case Maxima::DISCONNECTED:
      break;
    default:
      return;
    }
  }
  // Before authentication only what it takes to authenticate gets through:
  // the text up to the first prompt (which may hold Maxima's auth= line) and
  // the suppressOutput block wxMathML.lisp prints its key in. Anything else
  // could come from somebody on this machine who connected to our server
  // before Maxima did, and some of it acts on the system -- a
  // <worksheetexport> request, for example, writes to a file it names.
  if (!m_session.m_maximaAuthenticated) {
    switch (event.GetInt()) {
    case Maxima::READ_MISC_TEXT:
    case Maxima::XML_SUPPRESSOUTPUT:
    case Maxima::XML_WXXML_KEY:
    case Maxima::STRING_FOR_XMLINSPECTOR:
    case Maxima::READ_PENDING:
    case Maxima::DATA_AVAILABLE:
    case Maxima::WRITE_PENDING:
    case Maxima::WRITE_ERROR:
    case Maxima::DISCONNECTED:
      break;
    default:
      wxLogMessage(_("Ignoring data from Maxima, as it hasn't authenticated yet."));
      return;
    }
  }
  switch (event.GetInt()) {
  case Maxima::READ_MISC_TEXT:
    // Read out stderr: We will do that in the background on a regular basis,
    // anyway. But if we do it manually now, too, the probability that things
    // are presented to the user in chronological order increases a bit.
    m_session.m_responseReader->ReadStdErr();
    m_session.Window().NetworkStatus(StatusBar::receive);
    if(m_session.m_first)
      m_session.m_responseReader->ReadFirstPrompt(event.GetString());
    else
      m_session.m_responseReader->ReadMiscText(event.GetString());
    break;
  case Maxima::STRING_FOR_XMLINSPECTOR:
    m_session.Window().XmlInspectorFromMaxima(event.GetString());
    if (Maxima::GetPipeToStdErr())
      {
        std::cerr << event.GetString();
        std::cerr.flush();
      }
    break;
  case Maxima::XML_PROMPT:
    m_session.m_responseReader->ReadStdErr();
    m_session.Window().NetworkStatus(StatusBar::receive);
    m_session.m_responseReader->ReadPrompt(event.GetString());
    break;
  case Maxima::XML_SUPPRESSOUTPUT:
    m_session.m_responseReader->ReadStdErr();
    m_session.Window().NetworkStatus(StatusBar::receive);
    m_session.m_responseReader->ReadSuppressedOutput(event.GetString());
    break;
  case Maxima::XML_WXXMLSYMBOLS:
    {
      wxXmlDocument xmldoc;
      wxStringInputStream xmlStream(event.GetString());
      xmldoc.Load(xmlStream);
      m_session.Window().NetworkStatus(StatusBar::receive);
      m_session.m_responseReader->ReadLoadSymbols(xmldoc);
    }
    break;
  case Maxima::XML_VARIABLES:
    {
      wxXmlDocument xmldoc;
      wxStringInputStream xmlStream(event.GetString());
      xmldoc.Load(xmlStream);
      m_session.Window().NetworkStatus(StatusBar::receive);
      m_session.m_responseReader->ReadVariables(xmldoc);
    }
    break;
  case Maxima::XML_WATCH_VARIABLES_ADD:
    {
      wxXmlDocument xmldoc;
      wxStringInputStream xmlStream(event.GetString());
      xmldoc.Load(xmlStream);
      m_session.Window().NetworkStatus(StatusBar::receive);
      m_session.m_responseReader->ReadAddVariables(xmldoc);
    }
    break;
  case Maxima::XML_STATUSBAR:
    {
      wxXmlDocument xmldoc;
      wxStringInputStream xmlStream(event.GetString());
      xmldoc.Load(xmlStream);
      m_session.Window().NetworkStatus(StatusBar::receive);
      m_session.m_responseReader->ReadStatusBar(xmldoc);
    }
    break;
  case Maxima::XML_WORKSHEET_EXPORT:
    {
      wxXmlDocument xmldoc;
      wxStringInputStream xmlStream(event.GetString());
      xmldoc.Load(xmlStream);
      m_session.Window().NetworkStatus(StatusBar::receive);
      m_session.m_responseReader->ReadWorksheetExport(xmldoc);
    }
    break;
  case Maxima::XML_HTML_MANUAL_KEYWORDS:
    {
      wxXmlDocument xmldoc;
      wxStringInputStream xmlStream(event.GetString());
      xmldoc.Load(xmlStream);
      m_session.Window().NetworkStatus(StatusBar::receive);
      m_session.m_responseReader->ReadManualTopicNames(xmldoc);
    }
    break;
  case Maxima::XML_MATHS:
    {
      wxXmlDocument xmldoc;
      wxStringInputStream xmlStream(event.GetString());
      xmldoc.Load(xmlStream);
      m_session.Window().NetworkStatus(StatusBar::receive);
      m_session.m_responseReader->ReadMath(xmldoc);
    }
    break;
  case Maxima::XML_TOOLONGMATHS:
    m_session.Window().NetworkStatus(StatusBar::receive);
    m_session.m_outputAppender->DoRawConsoleAppend(_("(Config tells to suppress the output of long cells)"),
                       MC_TYPE_WARNING);
    break;
  case Maxima::XML_WXXML_KEY: // TODO: Should the key be outside the SuppressOutput?
    break;
  case Maxima::XML_ASCIIMATH:
    m_session.m_responseReader->ReadStdErr();
    m_session.Window().NetworkStatus(StatusBar::receive);
    m_session.m_responseReader->ReadAsciiMath(event.GetString());
    break;
  case Maxima::XML_ASYNC_OUTPUT:
    m_session.Window().NetworkStatus(StatusBar::receive);
    m_session.m_responseReader->ReadAsyncOutput(event.GetString());
    break;
  case Maxima::DATA_AVAILABLE:
    // Not handled right here: this event is processed together with all
    // other pending events, before the event loop gets back to the keyboard,
    // so handling a flood of output from in here is exactly what froze
    // wxMaxima in GH #2594. The timer fires once the event loop had its turn.
    if (!m_itemTimer.IsRunning())
      m_itemTimer.StartOnce(1);
    break;
  case Maxima::READ_PENDING:
    m_session.m_responseReader->ReadStdErr();
    m_session.Window().NetworkStatus(StatusBar::receive);
    break;
  case Maxima::WRITE_PENDING:
    m_session.Window().NetworkStatus(StatusBar::transmit);
    break;
  case Maxima::WRITE_ERROR:
    m_session.m_outputAppender->DoRawConsoleAppend(_("Error writing to Maxima"), MC_TYPE_ERROR);
    break;
  case Maxima::DISCONNECTED: {
    wxLogMessage(_("Connection to Maxima lost."));
    //  KillMaxima();
    break;
  }
  }
}

#ifdef __WXMSW__
namespace {
//! The last Windows error as a human-readable text.
wxString LastWindowsError() {
  const DWORD error = GetLastError();
  LPTSTR errorText = nullptr;
  // With FORMAT_MESSAGE_ALLOCATE_BUFFER the buffer argument is the *address*
  // of a pointer that FormatMessage() sets to a buffer it allocates. Passing
  // the pointer itself (as a previous version did) makes FormatMessage() fail
  // and loses the actual reason every time.
  FormatMessage(FORMAT_MESSAGE_FROM_SYSTEM | FORMAT_MESSAGE_ALLOCATE_BUFFER |
                FORMAT_MESSAGE_IGNORE_INSERTS,
                nullptr, error, MAKELANGID(LANG_NEUTRAL, SUBLANG_DEFAULT),
                reinterpret_cast<LPTSTR>(&errorText), 0, nullptr);
  wxString result;
  if (errorText) {
    result = wxString(errorText).Trim();
    LocalFree(errorText);
  }
  return wxString::Format("%s (error %lu)", result, static_cast<unsigned long>(error));
}

//! All processes currently running, with their parents.
std::vector<ProcessEntry> SnapshotProcesses() {
  std::vector<ProcessEntry> processes;
  HANDLE snapshot = CreateToolhelp32Snapshot(TH32CS_SNAPPROCESS, 0);
  if (snapshot == INVALID_HANDLE_VALUE) {
    wxLogMessage("Cannot list the running processes: %s", LastWindowsError());
    return processes;
  }
  PROCESSENTRY32 entry;
  entry.dwSize = sizeof(entry);
  if (Process32First(snapshot, &entry)) {
    do {
      processes.push_back({static_cast<long>(entry.th32ProcessID),
                           static_cast<long>(entry.th32ParentProcessID)});
    } while (Process32Next(snapshot, &entry));
  }
  CloseHandle(snapshot);
  return processes;
}

/*! Sets the SIGINT bit in the shared memory Maxima's Lisp process \p pid watches.

  Adapted from maxima's winkill which William Schelter has written and which
  has been improved by David Billinghurst and Andrej Vodopivec. For Maxima's
  end of this means of communication see
  interfaces/xmaxima/win32/win_signals.lisp and
  interfaces/xmaxima/win32/winkill_lib.c in maxima's tree.

  GCL creates gcl-<pid> itself. maxima-<pid> is created by Maxima's signal
  thread (SBCL, CCL), which only runs if MAXIMA_SIGNALS_THREAD is set -- which
  wxMaxima no longer does, since those Lisps have the interrupt channel.

  \param name Is set to the name of the segment that was found.
  \return true, if the bit could be set.
*/
bool SetInterruptBitInSharedMemory(long pid, wxString &name) {
  for (const auto &prefix : {wxS("gcl-"), wxS("maxima-")}) {
    name = prefix + wxString::Format("%li", pid);
    HANDLE sharedMemoryHandle =
      OpenFileMapping(FILE_MAP_WRITE, FALSE, name.wc_str());
    if (sharedMemoryHandle == nullptr)
      continue;
    LPVOID sharedMemoryAddress =
      MapViewOfFile(sharedMemoryHandle, FILE_MAP_WRITE, 0, 0, 0);
    if (sharedMemoryAddress == nullptr) {
      wxLogMessage(_("Could not map view of the file needed in order to "
                     "send an interrupt signal to maxima."));
      wxLogMessage("%s: %s", name, LastWindowsError());
      CloseHandle(sharedMemoryHandle);
      continue;
    }
    volatile int *sharedMemoryContents = reinterpret_cast<int *>(sharedMemoryAddress);
    *sharedMemoryContents = *sharedMemoryContents | (1 << (wxSIGINT));
    UnmapViewOfFile(sharedMemoryAddress);
    CloseHandle(sharedMemoryHandle);
    return true;
  }
  return false;
}

} // namespace
#endif

void MaximaProcessManager::Interrupt(wxCommandEvent &WXUNUSED(event)) {
  if(m_session.GetWorksheet())
    m_session.GetWorksheet()->CloseAutoCompletePopup();

  // 0 would be wxMaxima's own process group to kill().
  if (m_session.m_pid <= 0) {
    m_session.Window().EnableInterrupt(false);
    return;
  }

  // Maxima will stop -- but the output it printed until then is still on its
  // way, and a command that printed fast may have several megabytes of it
  // waiting in the socket (GH #2594). Displaying all of that would make the
  // interrupt seem to take minutes. So that output is skipped, up to
  // Maxima's next prompt, and the user told how much was.
  const bool evaluating = m_session.GetWorksheet() &&
    !m_session.GetWorksheet()->GetEvaluationQueue().Empty();
  const auto interruptSent = [this, evaluating]() {
    if (evaluating)
      m_skipOutputUntilPrompt = true;
  };

  // The interrupt channel works the same on every operating system and needs
  // no process id, so it is preferred whenever the Lisp has opened one.
  if (m_session.m_interruptChannel && m_session.m_interruptChannel->SendInterrupt()) {
    interruptSent();
    wxLogMessage(_("Sending an interrupt signal to Maxima."));
    wxLogMessage("Sent the request through Maxima's interrupt channel.");
    return;
  }

#if defined(__WXMSW__)
  // MS Windows has no kill(). Maxima's Lisp therefore watches a named
  // shared-memory segment, and we set the SIGINT bit in it. Its name contains
  // the Lisp's pid, which we only know if Maxima's first prompt told us: we
  // started maxima.bat, not the Lisp. So every process below the one we
  // started is a candidate, too.
  //
  // The pid= line arrives before Maxima has authenticated, so whoever sent
  // it might not be our Maxima at all, and might name any process of ours
  // that watches such a segment -- another Maxima, for example. Once the
  // connection has authenticated, everything it sent, pid= included, came
  // from the Maxima we started.
  std::vector<long> candidates;
  if ((m_session.m_maximaPid > 0) && m_session.m_maximaAuthenticated)
    candidates.push_back(m_session.m_maximaPid);
  for (auto pid : DescendantPids(m_session.m_pid, SnapshotProcesses()))
    if (candidates.empty() || (pid != candidates.front()))
      candidates.push_back(pid);

  wxString triedNames;
  for (auto pid : candidates) {
    wxString name;
    if (SetInterruptBitInSharedMemory(pid, name)) {
      interruptSent();
      wxLogMessage(_("Sending an interrupt signal to Maxima."));
      wxLogMessage("Set the interrupt bit in shared memory segment %s", name);
      return;
    }
    triedNames += wxS(" gcl-") + wxString::Format("%li", pid) +
      wxS(" maxima-") + wxString::Format("%li", pid);
  }
  wxLogMessage(_("The Maxima process doesn't offer a shared memory segment "
                 "we can send an interrupt signal to."));
  wxLogMessage("Tried the shared memory segments:%s (Maxima's PID: %li, "
               "PID of the process we started: %li)",
               triedNames, m_session.m_maximaPid, m_session.m_pid);

  // There used to be a last resort here: a Ctrl+C to Maxima's console. It
  // was dropped because it never worked: wxmaxima.exe has no console to send
  // one from, and Maxima runs as the leader of a new process group, which
  // Windows makes ignore Ctrl+C.
  const wxString errorMessage = _("Could not send an interrupt signal to maxima.");
  m_session.Window().StatusText(errorMessage);
  wxLogMessage("%s", errorMessage);
  return;
#else
  wxLogMessage(_("Sending Maxima a SIGINT signal."));
  if (wxProcess::Kill(m_session.m_pid, wxSIGINT) == wxKILL_OK)
    interruptSent();
#endif
  if (m_session.m_maximaProcess) {
    wxProcess::Kill(m_session.m_maximaProcess->GetPid(), wxSIGINT);
  }
}


void MaximaProcessManager::OnGnuplotQueryTerminals(wxProcessEvent &event) {
  // Lifetime contract, easy to get wrong (a "fix" for the seeming leak here
  // caused a double free): wxProcess::OnTerminate deletes the wxProcess
  // itself when the event ends up NOT processed - and event.Skip() marks it
  // exactly that. So this handler must Skip() on every path and must never
  // delete the process; nulling our pointer is all the cleanup we own.
  event.Skip();
  if (!m_session.m_gnuplotTerminalQueryProcess)
    return;
  // Only handle the termination of the query we currently track: a stale
  // event from an older, superseded query (Maxima restart) must not make us
  // read the still-running current process's streams.
  if (event.GetPid() != m_session.m_gnuplotTerminalQueryProcess->GetPid())
    return;
  wxString gnuplotMessage;
  // Both streams exist because the query process was created with Redirect(),
  // but guard anyway. The IsOk() term in the loops matters: Eof() only
  // reports wxSTREAM_EOF, so a pipe stuck in a read-ERROR state would
  // otherwise keep the loop spinning (and the string growing) forever.
  {
    wxInputStream *istream = m_session.m_gnuplotTerminalQueryProcess->GetInputStream();
    wxASSERT(istream);
    if (istream) {
      wxTextInputStream textin(*istream);
      while (istream->IsOk() && !istream->Eof())
        gnuplotMessage += textin.ReadLine() + "\n";
    }
  }
  {
    wxInputStream *istream = m_session.m_gnuplotTerminalQueryProcess->GetErrorStream();
    wxASSERT(istream);
    if (istream) {
      wxTextInputStream textin(*istream);
      while (istream->IsOk() && !istream->Eof())
        gnuplotMessage += textin.ReadLine() + "\n";
    }
  }
  gnuplotMessage.Trim(true);
  gnuplotMessage.Trim(false);
  wxLogMessage("Terminals supported by gnuplot: %s", gnuplotMessage);
  if (gnuplotMessage.Contains(wxS("pngcairo"))) {
    wxLogMessage(_("Using gnuplot's pngcairo driver for embedded plots"));
    if (!m_session.GetConfiguration().UsePngCairo())
      m_session.m_configCommands += wxS(":lisp-quiet (setq $wxplot_pngcairo t)\n");
    m_session.GetConfiguration().UsePngCairo(true);
  } else {
    wxLogMessage(_("Using gnuplot's antialiassing-less png driver for embedded "
                   "plots as pngcairo could not be found"));
    if (m_session.GetConfiguration().UsePngCairo())
      m_session.m_configCommands += wxS(":lisp-quiet (setq $wxplot_pngcairo nil)\n");
    m_session.GetConfiguration().UsePngCairo(false);
  }
  m_session.m_gnuplotTerminalQueryProcess->CloseOutput();
  // Drop our reference only - the Skip() above leaves the event unprocessed,
  // which makes wxProcess::OnTerminate delete the object itself.
  m_session.m_gnuplotTerminalQueryProcess = nullptr;
  // Remember which gnuplot we just probed so a Maxima restart with an
  // unchanged gnuplot doesn't probe again. The PID guard above ensures this
  // event belongs to the latest query, i.e. to the current m_gnuplotcommand.
  m_session.m_gnuplotProbedCommand = m_session.m_gnuplotcommand;
}

void MaximaProcessManager::OnGnuplotClose(wxProcessEvent &event) {
  m_session.m_gnuplotProcess = nullptr;
  wxLogMessage(_("Gnuplot has closed."));
  event.Skip();
}

void MaximaProcessManager::OnGnuplotPopoutCheckClose(wxProcessEvent &event) {
  // Same lifetime contract as OnGnuplotQueryTerminals above: always Skip(),
  // never delete the process ourselves - wxProcess::OnTerminate does that
  // for us as long as the event is left unprocessed.
  event.Skip();
  if (!m_session.m_gnuplotPopoutCheckProcess)
    return;
  // A new "Pop out interactively" click while an older check is still
  // running detaches the old one (see MaximaCommandMenus.cpp) rather than
  // overwriting the pointer, so a stale event here never reads the wrong
  // process's streams.
  if (event.GetPid() != m_session.m_gnuplotPopoutCheckProcess->GetPid())
    return;

  wxString gnuplotMessage;
  // Both streams exist because the check process was created with
  // Redirect(), but guard anyway. The IsOk() term matters: Eof() only
  // reports wxSTREAM_EOF, so a pipe stuck in a read-ERROR state would
  // otherwise keep the loop spinning (and the string growing) forever.
  {
    wxInputStream *istream = m_session.m_gnuplotPopoutCheckProcess->GetInputStream();
    wxASSERT(istream);
    if (istream) {
      wxTextInputStream textin(*istream);
      while (istream->IsOk() && !istream->Eof())
        gnuplotMessage += textin.ReadLine() + "\n";
    }
  }
  {
    wxInputStream *istream = m_session.m_gnuplotPopoutCheckProcess->GetErrorStream();
    wxASSERT(istream);
    if (istream) {
      wxTextInputStream textin(*istream);
      while (istream->IsOk() && !istream->Eof())
        gnuplotMessage += textin.ReadLine() + "\n";
    }
  }
  // `set term unknown` is what makes this check headless in the first
  // place, but it also makes gnuplot print this exact two-line notice on
  // stderr for every single plot/replot statement in the script - that is
  // a side effect of our own diagnostic setup, not gnuplot finding
  // anything wrong with the user's script, so it must never count towards
  // "there is something to tell the user about" (confirmed against a real
  // gnuplot 6.0: a script with nothing else wrong with it still prints this
  // on every `plot`).
  wxString filtered;
  wxStringTokenizer lines(gnuplotMessage, wxS("\n"), wxTOKEN_RET_EMPTY_ALL);
  while (lines.HasMoreTokens()) {
    wxString line = lines.GetNextToken();
    wxString trimmed = line;
    trimmed.Trim(true);
    trimmed.Trim(false);
    if (trimmed.IsEmpty())
      continue;
    if (trimmed.Contains(wxS("Plotting with 'unknown' terminal")) ||
        trimmed.Contains(wxS("No output will be generated")))
      continue;
    filtered += line + wxS("\n");
  }
  gnuplotMessage = std::move(filtered);
  gnuplotMessage.Trim(true);
  gnuplotMessage.Trim(false);

  if (!m_session.m_gnuplotPopoutCheckFile.IsEmpty() &&
      wxFileExists(m_session.m_gnuplotPopoutCheckFile))
    wxRemoveFile(m_session.m_gnuplotPopoutCheckFile);
  m_session.m_gnuplotPopoutCheckFile.Clear();
  m_session.m_gnuplotPopoutCheckProcess = nullptr;

  // A script that prepares a plot without errors normally produces no
  // (remaining, after the filtering above) output at all in gnuplot's
  // non-interactive, `set term unknown` batch mode, so any output at all
  // here is worth showing (GH #1973: users were otherwise left staring at
  // an unexplained empty plot window with no clue that e.g. an
  // "unrecognized option" in their own preamble had aborted the script
  // partway through).
  //
  // A LoggingMessageBox, not wxLogWarning: this app's own wxLogWindow is
  // constructed with passToOld=false (see main.cpp) and stays hidden by
  // default outside debug builds, so a plain wxLogWarning here would be
  // exactly as invisible to a normal user as the empty plot window this is
  // meant to explain - confirmed live, not assumed (a real run showed the
  // warning reaching the log window's backing store but the window itself
  // never mapped on screen). LoggingMessageBox both logs the message *and*
  // reliably shows it - the same mechanism this codebase already uses for
  // every other "make sure the user actually sees this" case - and honors
  // LoggingMessageDialog's non-interactive flag, so batch/test runs are not
  // blocked by it. Deferred via CallAfter with the same coalescing-flag
  // pattern MathParser.cpp uses for its own async warning box: this handler
  // runs off a wxEVT_END_PROCESS, and a burst of popouts (or one popout
  // whose check happens to race the interactive window's own close) must
  // not stack multiple modal boxes on top of each other.
  if (!gnuplotMessage.IsEmpty()) {
    static bool warningPending = false;
    if (wxTheApp && !warningPending) {
      warningPending = true;
      wxTheApp->CallAfter([gnuplotMessage = std::move(gnuplotMessage)] {
        LoggingMessageBox(
          wxString::Format(
            _("Gnuplot reported the following while preparing the "
              "popped-out plot:\n%s"),
            gnuplotMessage),
          _("Warning"), wxOK | wxICON_WARNING);
        warningPending = false;
      });
    }
  }
}

bool MaximaProcessManager::MayRunGnuplot(const wxString &command) {
  if (wxm::IsKnownGnuplotProgram(command) ||
      wxm::GnuplotProgramApproved(wxConfig::Get(), command))
    return true;
  if (!m_session.IsInteractive() || LoggingMessageDialog::IsNonInteractive()) {
    wxLogMessage(_("Not running %s: it isn't gnuplot, and a batch run can't "
                   "ask whether to run it."), command);
    return false;
  }
  const int answer = LoggingMessageBox(
    wxString::Format(
      _("Maxima asks wxMaxima to run the following program as gnuplot:\n\n%s\n\n"
        "Its name isn't one of gnuplot's. Whatever sets Maxima's variable "
        "gnuplot_command (for example a package or a worksheet) decides which "
        "program this is. Run it?"),
      command),
    _("Run an unknown program?"), wxYES_NO | wxNO_DEFAULT | wxICON_WARNING);
  if (answer != wxYES) {
    wxLogMessage(_("Not running %s as gnuplot: the user said no."), command);
    return false;
  }
  wxm::ApproveGnuplotProgram(wxConfig::Get(), command);
  return true;
}

void MaximaProcessManager::GnuplotCommandName(const wxString &gnuplot) {
  m_session.m_gnuplotcommand = gnuplot;
  if (!wxFileName(m_session.m_gnuplotcommand).IsAbsolute()) {
    wxPathList pathlist;

    // Add paths relative to the path of the wxMaxima executable
    pathlist.Add(
                 wxFileName(wxStandardPaths::Get().GetExecutablePath()).GetPath());
    pathlist.Add(
                 wxFileName(wxStandardPaths::Get().GetExecutablePath()).GetPath() +
                 "/../");
    pathlist.Add(
                 wxFileName(wxStandardPaths::Get().GetExecutablePath()).GetPath() +
                 "/../gnuplot");
    pathlist.Add(
                 wxFileName(wxStandardPaths::Get().GetExecutablePath()).GetPath() +
                 "/../gnuplot/bin");
#ifdef __WXMSW__
    // Windows: Gnuplot is stored in the directory ../gnuplot/bin relative to *maxima.bat*
    // If wxMaxima is packaged separate (we provide Windows installers with wxMaxima only now),
    // add that path too:
    // One must specify the path to Maxima in that case, so use MaximaUserLocation().
    wxString maximapath = wxFileName(m_session.GetConfiguration().MaximaUserLocation()).GetPath();
    if (!maximapath.IsEmpty()) {
      pathlist.Add(maximapath + "/../gnuplot/bin");
    }
#endif
    // Add paths from the PATH environment variable
    pathlist.AddEnvList(wxS("PATH"));

    // Add OSX specific paths
#ifdef __WXOSX__
    // A program started from the Finder gets a PATH that contains none of
    // the directories package managers install to (it is set in .profile,
    // which only shells read). So add them: first the prefix wxMaxima was
    // configured with, which is where a package manager that built wxMaxima
    // (MacPorts) also put gnuplot, then Homebrew's and MacPorts' defaults
    // (GH #1347). A gnuplot that is in none of them, or in an application
    // bundle, can be named in ~/.maxima/wxmaxima-init.mac:
    //   gnuplot_command:"/path/to/gnuplot"$
    for (const auto &prefix : wxm::PackagePrefixes(wxString::FromUTF8(CMAKE_INSTALL_PREFIX)))
      pathlist.Add(prefix + wxS("/bin"));
#endif

#ifdef __WXMSW__
    wxString wgnuplot = gnuplot;
    if(m_session.GetConfiguration().UseWGnuplot())
      {
        wxLogMessage(_("Instructed to prefer wgnuplot over gnuplot"));
        long pos = gnuplot.rfind(wxS("gnuplot"));
        // if pos is not wxNOT_FOUND it is 6 or higher.
        if(pos != wxNOT_FOUND)
          {
            wgnuplot = gnuplot.Left(pos) + wxS("w") + gnuplot.Right(gnuplot.Length() - pos);
            if (!m_session.m_gnuplotcommand.IsEmpty())
              m_session.m_gnuplotcommand = pathlist.FindAbsoluteValidPath(wgnuplot);
          }
      }
    else
      {
        wxLogMessage(_("Instructed to prefer gnuplot over wgnuplot"));
      }
    if (m_session.m_gnuplotcommand.IsEmpty())
      m_session.m_gnuplotcommand = pathlist.FindAbsoluteValidPath(gnuplot);
    m_session.m_gnuplotcommand_commandline = pathlist.FindAbsoluteValidPath(wxS("gnuplot.exe"));

    if(m_session.GetConfiguration().UseWGnuplot())
      {
        // If not successful, Find executable "wgnuplot.exe" in our list of paths
        if (m_session.m_gnuplotcommand.IsEmpty()) {
          m_session.m_gnuplotcommand = pathlist.FindAbsoluteValidPath(wxS("wgnuplot.exe"));
          m_session.m_gnuplotcommand_commandline = pathlist.FindAbsoluteValidPath(wxS("gnuplot.exe"));
        }
      }
    // If not successful, Find executable "gnuplot.exe" in our list of paths
    if (m_session.m_gnuplotcommand.IsEmpty())
      m_session.m_gnuplotcommand = pathlist.FindAbsoluteValidPath(wxS("gnuplot.exe"));
    // If not successful, Find executable "gnuplot.bat" in our list of paths
    if (m_session.m_gnuplotcommand.IsEmpty())
      m_session.m_gnuplotcommand = pathlist.FindAbsoluteValidPath(wxS("gnuplot.bat"));
#endif
#ifdef __WXOSX__
    if (m_session.m_gnuplotcommand.IsEmpty())
      m_session.m_gnuplotcommand = pathlist.FindAbsoluteValidPath(gnuplot + wxS(".app"));
#endif
    // If not successful, use the original command (better than empty for error
    // messages)
    if (m_session.m_gnuplotcommand.IsEmpty()) {
#ifdef __WXMSW__
      if(m_session.GetConfiguration().UseWGnuplot())
        {
          m_session.m_gnuplotcommand = wgnuplot;
          wxLogMessage(_("Gnuplot not found, using the default: %s"), wgnuplot);
        }
      else
        {
          m_session.m_gnuplotcommand = gnuplot;
          wxLogMessage(_("Gnuplot not found, using the default: %s"), gnuplot);
        }
#endif
    } else {
      wxLogMessage(_("Gnuplot found at: %s"), m_session.m_gnuplotcommand);
#ifdef __WINDOWS__
      wxLogMessage(_("Gnuplot (command line) found at: %s"), m_session.m_gnuplotcommand_commandline);
#endif
    }
  }
  if (m_session.m_gnuplotcommand.Contains(" ") && (!m_session.m_gnuplotcommand.StartsWith("\"")) &&
      (!m_session.m_gnuplotcommand.StartsWith("\'")))
    m_session.m_gnuplotcommand = "\"" + m_session.m_gnuplotcommand + "\"";
  // Rendering a plot for the LaTeX export needs no window.
#ifdef __WINDOWS__
  if (!m_session.m_gnuplotcommand_commandline.IsEmpty())
    m_session.GetConfiguration().GnuplotCommand(m_session.m_gnuplotcommand_commandline);
  else
#endif
    m_session.GetConfiguration().GnuplotCommand(m_session.m_gnuplotcommand);
}

