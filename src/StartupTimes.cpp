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
  Where the time goes while wxMaxima starts up. See StartupTimes.h.
*/

#include "StartupTimes.h"

#include <wx/ffile.h>
#include <wx/log.h>
#include <wx/utils.h>
#include <atomic>
#include <chrono>
#include <mutex>

#ifdef __WXMSW__
#include <wx/msw/wrapwin.h>
#elif defined(__linux__)
#include <fstream>
#include <iterator>
#include <sstream>
#include <unistd.h>
#endif

namespace wxm::startup {
namespace {
using StartupClock = std::chrono::steady_clock;

//! How long the process has existed, as the operating system sees it; -1 if unknown.
long QueryProcessAgeMs() {
#ifdef __WXMSW__
  FILETIME creation, exitTime, kernel, user;
  if (!GetProcessTimes(GetCurrentProcess(), &creation, &exitTime, &kernel, &user))
    return -1;
  FILETIME now;
  GetSystemTimeAsFileTime(&now);
  ULARGE_INTEGER c, n;
  c.LowPart = creation.dwLowDateTime;
  c.HighPart = creation.dwHighDateTime;
  n.LowPart = now.dwLowDateTime;
  n.HighPart = now.dwHighDateTime;
  if (n.QuadPart < c.QuadPart)
    return -1;
  // FILETIME counts 100 ns intervals.
  return static_cast<long>((n.QuadPart - c.QuadPart) / 10000);
#elif defined(__linux__)
  // Field 22 of /proc/self/stat is the start time in clock ticks after boot,
  // the first field of /proc/uptime the seconds since boot. The command name
  // (field 2) is in parentheses and may contain blanks, so count from the
  // last ')'.
  std::ifstream statFile("/proc/self/stat");
  std::string stat((std::istreambuf_iterator<char>(statFile)),
                   std::istreambuf_iterator<char>());
  const auto paren = stat.rfind(')');
  if (paren == std::string::npos)
    return -1;
  std::istringstream fields(stat.substr(paren + 1));
  std::string field;
  // After the ')' comes field 3; field 22 is the 20th from there.
  for (int i = 3; i < 22; ++i)
    fields >> field;
  unsigned long long startTicks = 0;
  if (!(fields >> startTicks))
    return -1;
  std::ifstream uptimeFile("/proc/uptime");
  double uptime = 0;
  if (!(uptimeFile >> uptime))
    return -1;
  const long ticksPerSecond = sysconf(_SC_CLK_TCK);
  if (ticksPerSecond <= 0)
    return -1;
  const double age = uptime - static_cast<double>(startTicks) / ticksPerSecond;
  // Both clocks have a resolution of 10 ms; a just-started process may
  // come out slightly negative.
  return (age < 0) ? 0 : static_cast<long>(age * 1000);
#else
  return -1;
#endif
}

wxString StartupTimesFileFromEnvironment() {
  wxString path;
  if (!wxGetEnv(wxS("WXM_STARTUP_TIMES_FILE"), &path))
    path.Clear();
  return path;
}

struct StartupState {
  StartupState() : processAgeMs(QueryProcessAgeMs()) {}
  //! When this file was initialised
  const StartupClock::time_point origin = StartupClock::now();
  //! How old the process was at origin, -1 if unknown
  const long processAgeMs;
  StartupClock::time_point previous = origin;
  bool firstMark = true;
  /*! Where WXM_STARTUP_TIMES_FILE says the marks should be copied to, if anywhere

    Read once, at static initialisation, so a mark costs no environment lookup.
  */
  const wxString copyToFile = StartupTimesFileFromEnvironment();
  std::mutex mutex;
};

StartupState &GetStartupState() {
  static StartupState state;
  return state;
}

// Initialise the clock as early as static initialisation allows, not only at
// the first Mark().
[[maybe_unused]] const StartupState &g_startupClockStarted = GetStartupState();

std::atomic<bool> g_startupFinished{false};

long ElapsedMs(StartupClock::duration d) {
  return static_cast<long>(
    std::chrono::duration_cast<std::chrono::milliseconds>(d).count());
}

void LogStartupMark(const wxString &what) {
  StartupState &state = GetStartupState();
  long sinceStart;
  long sincePrevious;
  {
    std::lock_guard<std::mutex> lock(state.mutex);
    const auto now = StartupClock::now();
    const long age = (state.processAgeMs > 0) ? state.processAgeMs : 0;
    sinceStart = ElapsedMs(now - state.origin) + age;
    // The first step includes the time before static initialisation.
    sincePrevious = ElapsedMs(now - state.previous) + (state.firstMark ? age : 0);
    state.previous = now;
    state.firstMark = false;
  }
  const wxString line = FormatMark(sinceStart, sincePrevious, what);
  wxLogMessage("%s", line);
  // The log window is hidden, and on MS Windows a GUI program's stdout doesn't
  // reliably reach whoever started it (see the wxmaxima-packaging skill), so a
  // file is the one channel CI can read the marks from on every platform.
  if (!state.copyToFile.IsEmpty()) {
    std::lock_guard<std::mutex> lock(state.mutex);
    wxLogNull suppressFileErrors;
    wxFFile file(state.copyToFile, wxS("a"));
    if (file.IsOpened())
      file.Write(line + wxS("\n"));
  }
}
} // namespace

void Mark(const wxString &what) {
  if (!g_startupFinished)
    LogStartupMark(what);
}

void Finish(const wxString &what) {
  if (!g_startupFinished.exchange(true))
    LogStartupMark(what);
}

bool Finished() { return g_startupFinished; }

long ProcessAgeAtStaticInitMs() { return GetStartupState().processAgeMs; }

wxString FormatMark(long sinceStartMs, long sincePreviousMs, const wxString &what) {
  return wxString::Format(wxS("Startup: %6ld ms (+%5ld ms) %s"), sinceStartMs,
                          sincePreviousMs, what);
}

} // namespace wxm::startup
