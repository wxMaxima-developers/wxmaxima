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
  Tests wxm::ChildHasEnded() and wxm::WaitForChildToEnd(), with which
  MaximaProcessManager::KillMaxima() waits for Maxima to end.

  Stopping Maxima used to take two seconds every time, as the wait asked
  wxProcess::Exists(), which on Unix keeps answering yes for a child that has
  ended until its exit status is collected -- and that happens in the event
  loop, which doesn't run during the wait. And without a Maxima process the
  wait asked about pid -1, which kill() reads as "every process": that one
  always exists. Each of the waits below would therefore last its whole
  timeout, and fail, if the helpers asked the same.
*/

#include "ChildProcess.h"

#include <wx/init.h>
#include <wx/process.h>

#include <chrono>

#ifndef __WXMSW__
#include <csignal>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>
#endif

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
//! Long enough not to end before any child here does, even on a busy machine
constexpr std::chrono::milliseconds longWait = std::chrono::seconds(30);
}

SCENARIO("A process id that isn't positive needs no waiting") {
  GIVEN("the id wxMaxima keeps while no Maxima process runs") {
    THEN("there is nothing to wait for") {
      CHECK(wxm::ChildHasEnded(-1));
      CHECK(wxm::WaitForChildToEnd(-1, longWait));
    }
  }
  GIVEN("the id a failed wxExecute() returns") {
    THEN("there is nothing to wait for either") {
      CHECK(wxm::ChildHasEnded(0));
      CHECK(wxm::WaitForChildToEnd(0, longWait));
    }
  }
}

#ifndef __WXMSW__
namespace {
/*! A child process of this test, killed and collected when it goes out of scope

  A REQUIRE that fails throws past the code that would otherwise do so, and a
  child left running keeps this test's output pipe open: ctest would wait for
  it.
*/
class Child {
public:
  //! Starts a child that ends at once with \p exitStatus, or waits for a signal
  explicit Child(int exitStatus = -1) : m_pid(fork()) {
    if (m_pid != 0)
      return;
    if (exitStatus >= 0)
      _exit(exitStatus);
    // Ends by itself should this test die without killing it.
    alarm(60);
    pause();
    _exit(0);
  }
  ~Child() {
    if (m_pid <= 0 || m_collected)
      return;
    kill(m_pid, SIGKILL);
    int status = 0;
    waitpid(m_pid, &status, 0);
  }
  Child(const Child &) = delete;
  Child &operator=(const Child &) = delete;

  pid_t Pid() const { return m_pid; }
  //! Collects the child's exit status, as wxWidgets would
  int Collect() {
    int status = 0;
    if (waitpid(m_pid, &status, 0) == m_pid)
      m_collected = true;
    return status;
  }
  bool Collected() const { return m_collected; }

private:
  const pid_t m_pid;
  bool m_collected = false;
};
} // namespace

SCENARIO("A child that has ended is seen as ended before anybody collects it") {
  GIVEN("a child that ends at once, with exit status 7") {
    Child child(7);
    REQUIRE(child.Pid() > 0);
    WHEN("waiting for it to end") {
      const bool ended = wxm::WaitForChildToEnd(child.Pid(), longWait);
      THEN("the wait ends, and leaves the child for wxWidgets to collect") {
        REQUIRE(ended);
        CHECK(wxm::ChildHasEnded(child.Pid()));
        // Still in the process table: all that wxProcess::Exists() looks at.
        CHECK(wxProcess::Exists(child.Pid()));
        const int status = child.Collect();
        REQUIRE(child.Collected());
        CHECK(WIFEXITED(status));
        CHECK(WEXITSTATUS(status) == 7);
      }
    }
  }
}

SCENARIO("A child that still runs is not seen as ended") {
  GIVEN("a child that waits for a signal") {
    Child child;
    REQUIRE(child.Pid() > 0);
    THEN("it hasn't ended, and a short wait for it gives up") {
      CHECK(!wxm::ChildHasEnded(child.Pid()));
      CHECK(!wxm::WaitForChildToEnd(child.Pid(), std::chrono::milliseconds(120)));
    }
  }
}

SCENARIO("A process that isn't a child of ours is asked about by its id") {
  GIVEN("the process that started this test") {
    THEN("it hasn't ended") {
      CHECK(!wxm::ChildHasEnded(getppid()));
    }
  }
}
#endif

int main(int argc, char *argv[]) {
  wxInitializer init;
  return Catch::Session().run(argc, argv);
}
