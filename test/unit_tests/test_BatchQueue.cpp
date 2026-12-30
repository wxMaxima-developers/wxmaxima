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
  Tests wxm::BatchQueue, which decides which files of a --batch run may be
  evaluated now. They used to be started all at once, each with a Maxima of
  its own. The ctest batch_runs_jobs_at_a_time checks the same with real
  windows and a real Maxima.
*/

#include "BatchQueue.h"

#include <wx/init.h>
#include <initializer_list>
#include <vector>

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

using wxm::BatchQueue;

namespace {
std::vector<wxString> Files(std::initializer_list<wxString> names) {
  return names;
}
} // namespace

SCENARIO("A batch run starts no more files than may run at a time") {
  BatchQueue queue(Files({wxS("a"), wxS("b"), wxS("c"), wxS("d"), wxS("e")}), 2);
  CHECK(queue.MaxRunning() == 2);
  CHECK(queue.TakeStartable() == Files({wxS("a"), wxS("b")}));
  CHECK(queue.Running() == 2);
  CHECK(queue.Waiting() == 3);
  // Nothing has ended, so nothing more may start
  CHECK(queue.TakeStartable().empty());

  WHEN("one of them is done") {
    queue.JobEnded();
    THEN("the next file starts, and only that one") {
      CHECK(queue.TakeStartable() == Files({wxS("c")}));
      CHECK(queue.Running() == 2);
      CHECK(queue.TakeStartable().empty());
    }
  }
  WHEN("both are done") {
    queue.JobEnded();
    queue.JobEnded();
    THEN("the next two start, in the order they were given") {
      CHECK(queue.TakeStartable() == Files({wxS("c"), wxS("d")}));
      AND_THEN("the last one starts when another one is done") {
        queue.JobEnded();
        CHECK(queue.TakeStartable() == Files({wxS("e")}));
        CHECK(queue.Waiting() == 0);
        queue.JobEnded();
        queue.JobEnded();
        CHECK(queue.Running() == 0);
        CHECK(queue.TakeStartable().empty());
      }
    }
  }
}

SCENARIO("A batch run with fewer files than may run starts them all") {
  BatchQueue queue(Files({wxS("a"), wxS("b")}), 8);
  CHECK(queue.TakeStartable() == Files({wxS("a"), wxS("b")}));
  CHECK(queue.Waiting() == 0);
}

SCENARIO("A batch queue that may run nothing still runs one file") {
  // A queue that started nothing would never end.
  BatchQueue queue(Files({wxS("a"), wxS("b")}), 0);
  CHECK(queue.MaxRunning() == 1);
  CHECK(queue.TakeStartable() == Files({wxS("a")}));
  queue.JobEnded();
  CHECK(queue.TakeStartable() == Files({wxS("b")}));
}

SCENARIO("A job that ends twice doesn't let an extra file start") {
  BatchQueue queue(Files({wxS("a"), wxS("b"), wxS("c"), wxS("d")}), 2);
  CHECK(queue.TakeStartable().size() == 2);
  queue.JobEnded();
  queue.JobEnded();
  // More often than files were handed out: nothing to count down
  queue.JobEnded();
  CHECK(queue.Running() == 0);
  CHECK(queue.TakeStartable().size() == 2);
  CHECK(queue.Running() == 2);
}

SCENARIO("By default as many files run at a time as there are processor cores") {
  // At least one, even where the number of cores can't be found out
  CHECK(wxm::DefaultBatchJobs() >= 1);
}

int main(int argc, char *argv[]) {
  wxInitializer init;
  return Catch::Session().run(argc, argv);
}
