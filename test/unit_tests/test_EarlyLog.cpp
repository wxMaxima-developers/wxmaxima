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
  Tests wxm::EarlyLog, the log target that holds what wxMaxima logs before its
  log window exists.

  Before it, those messages went to wxWidgets' on-demand wxLogGui, which showed
  them in a modal message box when the log window was created. On the Windows
  CI that box hung the first --batch run of every job until ctest's timeout.
  The scenario below replays main.cpp's order of events: log something, then
  create a log window -- whose wxLogInterposer is a wxLogChain -- on top.
*/

#include "EarlyLog.h"

#include <wx/init.h>
#include <wx/log.h>
#include <cstdio>
#include <cstdlib>
#include <utility>
#include <vector>

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
//! Stands in for the log window: remembers what reaches it.
class CapturingLog : public wxLog {
public:
  std::vector<std::pair<wxLogLevel, wxString>> received;
  int flushes = 0;
  void Flush() override { flushes++; }

protected:
  void DoLogRecord(wxLogLevel level, const wxString &msg,
                   const wxLogRecordInfo &) override {
    received.emplace_back(level, msg);
  }
};
} // namespace

SCENARIO("Messages logged before the log window exists reach it once it does") {
  GIVEN("An EarlyLog installed as the first log target, as OnInit() does") {
    auto *early = new wxm::EarlyLog;
    delete wxLog::SetActiveTarget(early);

    wxLogMessage("Re-pointed the .wxmx file association at %s", "wxmaxima.exe");
    wxLogWarning("A warning");
    REQUIRE(early->Pending() == 2);

    WHEN("a log window is created on top of it") {
      // wxLogWindow installs itself through a wxLogChain (wxLogInterposer),
      // which takes the active target as the one it chains to -- creating
      // wxLogGui on demand if there is none. That wxLogGui, flushed by
      // SetActiveTarget(), was the modal dialog.
      auto *window = new CapturingLog;
      auto *chain = new wxLogChain(window);
      chain->PassMessages(false);

      THEN("it chains to the EarlyLog, so no wxLogGui was ever created") {
        CHECK(chain->GetOldLog() == early);
      }
      THEN("creating it showed nothing: the EarlyLog still holds the messages") {
        CHECK(early->Pending() == 2);
        CHECK(window->received.empty());
      }
      AND_WHEN("the EarlyLog is replayed") {
        early->Replay();
        THEN("the log window gets every message, in order, with its level") {
          REQUIRE(window->received.size() == 2);
          CHECK(window->received[0].first == wxLOG_Message);
          CHECK(window->received[0].second ==
                "Re-pointed the .wxmx file association at wxmaxima.exe");
          CHECK(window->received[1].first == wxLOG_Warning);
          CHECK(window->received[1].second == "A warning");
          CHECK(early->Pending() == 0);
        }
        AND_THEN("a second replay sends nothing twice") {
          early->Replay();
          CHECK(window->received.size() == 2);
        }
      }
      // Closing the log window makes the EarlyLog the active target again,
      // as at the end of a wxMaxima session.
      delete chain;
      CHECK(wxLog::GetActiveTarget() == early);
    }
    delete wxLog::SetActiveTarget(nullptr);
  }
}

SCENARIO("Replaying while the EarlyLog still is the active target keeps the messages") {
  auto *early = new wxm::EarlyLog;
  delete wxLog::SetActiveTarget(early);
  wxLogMessage("kept");
  early->Replay();
  CHECK(early->Pending() == 1);
  // Flushing (which every SetActiveTarget() does) shows and drops nothing.
  early->Flush();
  CHECK(early->Pending() == 1);
  delete wxLog::SetActiveTarget(nullptr);
}

int main(int argc, char *argv[]) {
  wxInitializer init;
  wxSetAssertHandler([](const wxString &file, int line, const wxString &,
                        const wxString &cond, const wxString &msg) {
    fprintf(stderr, "wxWidgets assertion failed: %s:%d %s %s\n", // flawfinder: ignore -- constant format string
            static_cast<const char *>(file.utf8_str()), line,
            static_cast<const char *>(cond.utf8_str()),
            static_cast<const char *>(msg.utf8_str()));
    abort();
  });
  return Catch::Session().run(argc, argv);
}
