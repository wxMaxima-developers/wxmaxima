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
  Tests what a worksheet tab carries while it is dragged between windows
  (GH #2883): only a tab of the same process names a session.
*/

#include "TabDragPayload.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

TEST_CASE("A tab of this process names its session") {
  int session = 0;
  const auto found =
    wxm::SessionFromTabDragPayload(wxm::TabDragPayload(4242, &session), 4242);
  REQUIRE(found.has_value());
  CHECK(*found == reinterpret_cast<std::uintptr_t>(&session));
}

TEST_CASE("A tab of another process is refused") {
  int session = 0;
  CHECK_FALSE(wxm::SessionFromTabDragPayload(wxm::TabDragPayload(4242, &session), 4243)
              .has_value());
}

TEST_CASE("Text that isn't a tab is refused") {
  CHECK_FALSE(wxm::SessionFromTabDragPayload(wxS(""), 1).has_value());
  CHECK_FALSE(wxm::SessionFromTabDragPayload(wxS("hello"), 1).has_value());
  CHECK_FALSE(wxm::SessionFromTabDragPayload(wxS("wxmaxima-tab 1"), 1).has_value());
  CHECK_FALSE(wxm::SessionFromTabDragPayload(wxS("wxmaxima-tab 1 zz"), 1).has_value());
  CHECK_FALSE(wxm::SessionFromTabDragPayload(wxS("wxmaxima-tab x 10"), 1).has_value());
  CHECK_FALSE(wxm::SessionFromTabDragPayload(wxS("wxmaxima-tab 1 0"), 1).has_value());
}

int main(int argc, char *argv[]) {
  return Catch::Session().run(argc, argv);
}
