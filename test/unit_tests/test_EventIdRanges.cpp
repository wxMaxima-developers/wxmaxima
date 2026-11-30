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
  Checks that every id of EventIDs' id ranges can be used more than once.

  A menu item, a tool and a window each hold their id in a wxWindowIDRef, and
  wxWidgets frees an auto-generated id once its last wxWindowIDRef is gone.
  The recent-documents menus and some right-click menus use ranges of ids
  (menu_recent_document_0 + n, ...), and only the first id of each range used
  to be held for good: after a window was closed its recent-documents menu
  had returned the other ids to the pool, and the next window's menu asserted
  "id should first be reserved" (GH #2660). This test does what such a menu
  does -- take a reference on each id, drop it, take it again -- and fails on
  any wxWidgets assertion. No GUI needed.

  Only builds of wxWidgets with wxUSE_AUTOID_MANAGEMENT count references to
  ids at all (the macOS builds do; Debian's and Ubuntu's wxGTK don't, which is
  why the bug never showed there). Without it wxWindowIDRef is a plain int,
  nothing can go wrong, and this test has nothing to check.
*/

#define CATCH_CONFIG_RUNNER
#include "EventIDs.cpp"
#include <catch2/catch.hpp>
#include <wx/init.h>
#include <clocale>

namespace {
//! The wxWidgets assertions that failed since the counter was last reset
int g_failedAsserts = 0;
wxString g_lastAssert;

void CountAssert(const wxString &file, int line, const wxString &func,
                 const wxString &cond, const wxString &msg) {
  g_failedAsserts++;
  g_lastAssert = wxString::Format(wxS("%s:%d %s: %s %s"), file, line, func,
                                  cond, msg);
}

/*! Uses every id of a range twice, the way two successive menus do

  The first menu's items take the ids, then the menu is destroyed; the second
  menu's items take them again.
*/
void UseRangeTwice(wxWindowID first, int count) {
  for (int pass = 0; pass < 2; pass++) {
    std::vector<wxWindowIDRef> menuItems;
    for (int i = 0; i < count; i++)
      menuItems.emplace_back(first + i);
  }
}
} // namespace

SCENARIO("Every id of an id range survives the menu that used it (GH #2660)") {
  struct Range {
    const char *name;
    wxWindowID first;
    int count;
  };
  const Range ranges[] = {
    {"menu_recent_document_0", EventIDs::menu_recent_document_0,
     EventIDs::NumberOfRecentFiles},
    {"menu_recent_package_0", EventIDs::menu_recent_package_0,
     EventIDs::NumberOfRecentFiles},
    {"menu_unsaved_document_0", EventIDs::menu_unsaved_document_0,
     EventIDs::NumberOfRecentFiles},
    {"popid_labelwidth1", EventIDs::popid_labelwidth1,
     LABELWIDTH_MAX - LABELWIDTH_MIN},
    {"popid_autocomplete_keyword1", EventIDs::popid_autocomplete_keyword1,
     EventIDs::NumberOfAutocompleteKeywords},
    {"popid_tocLevel1", EventIDs::popid_tocLevel1, EventIDs::NumberOfTocLevels},
  };
#if !wxUSE_AUTOID_MANAGEMENT
  WARN("This wxWidgets doesn't count references to ids "
       "(wxUSE_AUTOID_MANAGEMENT is 0): nothing to check here.");
#endif
  for (const auto &range : ranges) {
    GIVEN(range.name) {
      g_failedAsserts = 0;
      g_lastAssert.Clear();
      WHEN("its ids are used by one menu, which is destroyed, and then by the next") {
        UseRangeTwice(range.first, range.count);
        THEN("wxWidgets doesn't assert") {
          INFO(g_lastAssert.utf8_string());
          CHECK(g_failedAsserts == 0);
        }
      }
    }
  }
}

int main(int argc, char *argv[]) {
  std::setlocale(LC_ALL, "C");
  wxInitializer init;
  wxSetAssertHandler(CountAssert);
  return Catch::Session().run(argc, argv);
}
