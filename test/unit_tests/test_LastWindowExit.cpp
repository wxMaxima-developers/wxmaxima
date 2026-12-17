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
  Tests wxm::OnlyHiddenWindowsRemain(), which decides whether closing the last
  wxMaxima window ends the program even though hidden top-level windows (a
  desktop notification's, on Windows) are still there.
*/

#include <wx/app.h>
#include <wx/frame.h>
#include <wx/log.h>

#include "LastWindowExit.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

class TestApp : public wxApp {
public:
  bool OnInit() override { return true; }
};
wxDECLARE_APP(TestApp);

namespace {
//! A top-level window with no parent, like wxTaskBarIcon's hidden helper.
wxFrame *NewFrame(bool show) {
  auto *frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  if (show)
    frame->Show();
  return frame;
}
} // namespace

SCENARIO("Hidden windows don't keep wxMaxima running after its last window closed") {
  GIVEN("The window being closed, shown") {
    wxFrame *closing = NewFrame(true);
    THEN("it doesn't count itself") {
      CHECK(wxm::OnlyHiddenWindowsRemain(closing));
    }
    AND_GIVEN("a hidden top-level window without a parent") {
      wxFrame *helper = NewFrame(false);
      THEN("only hidden windows remain") {
        CHECK(wxm::OnlyHiddenWindowsRemain(closing));
      }
      delete helper;
    }
    AND_GIVEN("another window the user can see, such as a diff viewer") {
      wxFrame *other = NewFrame(true);
      THEN("the program keeps running") {
        CHECK_FALSE(wxm::OnlyHiddenWindowsRemain(closing));
      }
      delete other;
    }
    delete closing;
  }
}

int main(int argc, char **argv) {
  wxLog::EnableLogging(false);
  wxApp::SetInstance(new TestApp());
  wxEntryStart(argc, argv);
  wxTheApp->CallOnInit();

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
