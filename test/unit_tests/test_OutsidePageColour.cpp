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
  In the page view the area right of the page is filled with
  Configuration::OutsidePageColour(), so it is visible where the page ends: a
  light gray on a light background, a dark gray on a dark one.
*/

#include <wx/app.h>
#include <wx/fileconf.h>
#include <wx/log.h>

#include "Configuration.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
//! Rec. 601 luma, 0 ... 255
double Luma(const wxColour &c) {
  return 0.299 * c.Red() + 0.587 * c.Green() + 0.114 * c.Blue();
}
} // namespace

SCENARIO("The area beyond the page is light gray on a light background") {
  const wxColour shade = Configuration::OutsidePageColour(*wxWHITE);
  THEN("it is a gray") {
    CHECK(shade.Red() == shade.Green());
    CHECK(shade.Green() == shade.Blue());
  }
  THEN("it is darker than the page, but still light") {
    CHECK(Luma(shade) < 240);
    CHECK(Luma(shade) > 192);
  }
}

SCENARIO("The area beyond the page is dark gray on a dark background") {
  for (const wxColour &background : {*wxBLACK, wxColour(30, 30, 30)}) {
    const wxColour shade = Configuration::OutsidePageColour(background);
    THEN("it is lighter than the page, but still dark") {
      CHECK(Luma(shade) > Luma(background) + 15);
      CHECK(Luma(shade) < 80);
    }
  }
}

SCENARIO("The shade keeps a coloured background's hue") {
  const wxColour cream(255, 250, 220);
  const wxColour shade = Configuration::OutsidePageColour(cream);
  CHECK(Luma(shade) < Luma(cream));
  CHECK(shade.Red() > shade.Blue());
}

SCENARIO("An invalid background gives the light-mode shade") {
  CHECK(Configuration::OutsidePageColour(wxColour()) ==
        Configuration::OutsidePageColour(*wxWHITE));
}

class TestApp : public wxApp {
public:
  bool OnInit() override { return true; }
};
wxDECLARE_APP(TestApp);

int main(int argc, char **argv) {
  wxLog::EnableLogging(false);
  wxApp::SetInstance(new TestApp());
  wxEntryStart(argc, argv);
  wxTheApp->CallOnInit();
  delete wxConfig::Set(new wxFileConfig(wxEmptyString, wxEmptyString,
                                        wxEmptyString, wxEmptyString, 0));
  const int result = Catch::Session().run(argc, argv);
  wxEntryCleanup();
  return result;
}
