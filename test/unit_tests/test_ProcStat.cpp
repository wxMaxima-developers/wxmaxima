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
  Reading Maxima's CPU time from /proc/<pid>/stat (ProcStat.h)
*/

#include "ProcStat.h"

// Not CATCH_CONFIG_MAIN: see test_SyntaxErrorLocation.cpp for why.
#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

SCENARIO("A line of /proc/<pid>/stat is split into its fields") {
  const auto stat = wxm::ParseProcStat(
    wxS("4242 (maxima) R 17 4240 4240 0 -1 4194304 11 12 13 14 250 50 7 8 20 0"));
  REQUIRE(stat.has_value());
  CHECK(stat->parentPid == 17);
  CHECK(stat->processGroup == 4240);
  CHECK(stat->cpuTicks == 300);
}

SCENARIO("The name of the program can contain blanks and parentheses") {
  const auto stat = wxm::ParseProcStat(
    wxS("1 (a ) R 5 (b) S 2 3 4 0 -1 0 0 0 0 0 1 2 0 0"));
  REQUIRE(stat.has_value());
  CHECK(stat->parentPid == 2);
  CHECK(stat->processGroup == 3);
  CHECK(stat->cpuTicks == 3);
}

SCENARIO("Text that isn't such a line is refused") {
  CHECK(!wxm::ParseProcStat(wxString()));
  CHECK(!wxm::ParseProcStat(wxS("nonsense")));
  CHECK(!wxm::ParseProcStat(wxS("1 (a) R")));
  CHECK(!wxm::ParseProcStat(wxS("1 (a) R 1 2 3 4")));
}

int main(int argc, char *argv[]) { return Catch::Session().run(argc, argv); }
