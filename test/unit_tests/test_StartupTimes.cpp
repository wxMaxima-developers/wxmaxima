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
  Tests wxm::startup, the time stamps wxMaxima logs while it starts.
*/

#include <wx/app.h>
#include <wx/filefn.h>
#include <wx/textfile.h>
#include <wx/utils.h>
#include <wx/log.h>
#include <wx/sysopt.h>
#include "StartupTimes.h"
#include <vector>

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
//! Collects what is logged
class CollectingLog : public wxLog
{
public:
  std::vector<wxString> messages;
protected:
  void DoLogTextAtLevel(wxLogLevel, const wxString &msg) override {
    messages.push_back(msg);
  }
};
} // namespace

SCENARIO("A mark line names the step and both times") {
  const wxString line = wxm::startup::FormatMark(1234, 56, wxS("menus built"));
  REQUIRE(line.StartsWith(wxS("Startup:")));
  REQUIRE(line.Contains(wxS("1234 ms")));
  REQUIRE(line.Contains(wxS("+   56 ms")));
  REQUIRE(line.EndsWith(wxS("menus built")));
}

SCENARIO("Marks are logged until start-up is finished, then never again") {
  // ctest sets WXM_STARTUP_TIMES_FILE, which makes the marks go to a file, too.
  wxString copyFile;
  wxGetEnv(wxS("WXM_STARTUP_TIMES_FILE"), &copyFile);
  if (!copyFile.IsEmpty() && wxFileExists(copyFile))
    REQUIRE(wxRemoveFile(copyFile));
  auto *log = new CollectingLog;
  wxLog *old = wxLog::SetActiveTarget(log);
  wxLog::SetTimestamp(wxEmptyString);
  REQUIRE(!wxm::startup::Finished());
  wxm::startup::Mark(wxS("first"));
  wxm::startup::Mark(wxS("second"));
  wxm::startup::Finish(wxS("done"));
  REQUIRE(wxm::startup::Finished());
  wxm::startup::Mark(wxS("after the start"));
  wxm::startup::Finish(wxS("finished twice"));
  wxLog::FlushActive();
  wxLog::SetActiveTarget(old);
  REQUIRE(log->messages.size() == 3);
  REQUIRE(log->messages[0].EndsWith(wxS("first")));
  REQUIRE(log->messages[1].EndsWith(wxS("second")));
  REQUIRE(log->messages[2].EndsWith(wxS("done")));
  // The time since the start never goes backwards
  long previous = -1;
  for (const auto &message : log->messages) {
    long sinceStart = 0;
    REQUIRE(message.AfterFirst(':').Trim(false).BeforeFirst(' ').ToLong(&sinceStart));
    REQUIRE(sinceStart >= previous);
    previous = sinceStart;
  }
  if (!copyFile.IsEmpty()) {
    wxTextFile copy;
    REQUIRE(copy.Open(copyFile));
    REQUIRE(copy.GetLineCount() == log->messages.size());
    for (size_t i = 0; i < log->messages.size(); i++)
      REQUIRE(copy.GetLine(i) == log->messages[i]);
  }
  delete log;
}

SCENARIO("The process age is known where the operating system tells it") {
#if defined(__WXMSW__) || defined(__linux__)
  REQUIRE(wxm::startup::ProcessAgeAtStaticInitMs() >= 0);
#else
  REQUIRE(wxm::startup::ProcessAgeAtStaticInitMs() == -1);
#endif
}

class MyApp : public wxApp
{
public:
  MyApp() {
    // See test_ImgCell.cpp: suppresses wx 3.3's modal manifest warning
    wxSystemOptions::SetOption(wxS("msw.no-manifest-check"), 1);
  }
  bool OnInit() override {
    int rc = Catch::Session().run();
    std::exit(rc);
    return false;
  }
};

IMPLEMENT_APP(MyApp);
