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
  Tests StatusBar::StatusMarksTab(), which decides which of a Maxima's
  statuses put an icon on its worksheet's tab (GH #2883): a busy tab or one
  waiting for the user is marked, an idle one isn't.
*/

#include "StatusBar.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

TEST_CASE("An idle or not yet running Maxima leaves its tab unmarked") {
  CHECK_FALSE(StatusBar::StatusMarksTab(StatusBar::waiting));
  CHECK_FALSE(StatusBar::StatusMarksTab(StatusBar::wait_for_start));
  CHECK_FALSE(StatusBar::StatusMarksTab(StatusBar::waitingForAuth));
  CHECK_FALSE(StatusBar::StatusMarksTab(StatusBar::disconnected));
}

TEST_CASE("A busy Maxima marks its tab") {
  CHECK(StatusBar::StatusMarksTab(StatusBar::calculating));
  CHECK(StatusBar::StatusMarksTab(StatusBar::sending));
  CHECK(StatusBar::StatusMarksTab(StatusBar::waitingForPrompt));
  CHECK(StatusBar::StatusMarksTab(StatusBar::parsing));
  CHECK(StatusBar::StatusMarksTab(StatusBar::transferring));
}

TEST_CASE("A Maxima that needs the user marks its tab") {
  CHECK(StatusBar::StatusMarksTab(StatusBar::userinput));
  CHECK(StatusBar::StatusMarksTab(StatusBar::maximaerror));
  CHECK(StatusBar::StatusMarksTab(StatusBar::debugging));
  CHECK(StatusBar::StatusMarksTab(StatusBar::lispmode));
  CHECK(StatusBar::StatusMarksTab(StatusBar::process_wont_start));
}

int main(int argc, char *argv[]) {
  return Catch::Session().run(argc, argv);
}
