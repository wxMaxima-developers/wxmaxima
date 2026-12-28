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
  wxtooltip(expr, text): Maxima sends the output as
  <mrow tooltip="text">...</mrow> (wxxml-mlable in wxMathML.lisp). A plain
  <mrow> makes no cell of its own, so the tooltip has to reach every cell of
  the row, not just the last one, and come back out of ToXML() so that a
  saved worksheet keeps it. No Maxima needed.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/log.h>

#include "Configuration.h"
#include "MathParser.h"
#include "cells/Cell.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;

std::unique_ptr<Cell> Parse(const wxString &xml) {
  MathParser parser(g_cfg);
  return parser.ParseLine(xml);
}

//! How many cells of list there are, and how many carry tooltip
std::pair<int, int> CountToolTips(const Cell *list, const wxString &tooltip) {
  int cells = 0;
  int withToolTip = 0;
  for (const Cell &cell : OnList(list)) {
    ++cells;
    if (cell.GetLocalToolTip() == tooltip)
      ++withToolTip;
  }
  return {cells, withToolTip};
}
} // namespace

SCENARIO("wxtooltip() gives every cell of the output its tooltip") {
  GIVEN("an expression of several cells with a tooltip") {
    auto output = Parse(wxS("<mth><mrow tooltip=\"a&lt;b&#10;c\"><v>x</v>"
                            "<mo>+</mo><n>1</n></mrow></mth>"));
    REQUIRE(output);
    const wxString tooltip = wxS("a<b\nc");
    THEN("each cell has it, not only the last one") {
      auto [cells, withToolTip] = CountToolTips(output.get(), tooltip);
      CHECK(cells == 3);
      CHECK(withToolTip == cells);
    }
    THEN("it survives ToXML() and parsing again, line break included") {
      auto again = Parse(wxS("<mth>") + output->ListToXML() + wxS("</mth>"));
      REQUIRE(again);
      auto [cells, withToolTip] = CountToolTips(again.get(), tooltip);
      CHECK(cells == 3);
      CHECK(withToolTip == cells);
    }
  }
  GIVEN("a function call with a tooltip") {
    auto output = Parse(wxS("<mth><mrow tooltip=\"t\"><fn><r><fnm>f</fnm></r>"
                            "<r><p><v>x</v></p></r></fn></mrow></mth>"));
    REQUIRE(output);
    THEN("the function cell has it") {
      CHECK(output->GetLocalToolTip() == wxS("t"));
    }
  }
  GIVEN("an expression without a tooltip") {
    auto output =
      Parse(wxS("<mth><mrow><v>x</v><mo>+</mo><n>1</n></mrow></mth>"));
    REQUIRE(output);
    THEN("no cell gets one") {
      for (const Cell &cell : OnList(output.get()))
        CHECK(cell.GetLocalToolTip().empty());
    }
  }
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

  g_bmp = new wxBitmap(800, 600);
  g_dc = new wxMemoryDC();
  g_dc->SelectObject(*g_bmp);
  g_cfg = new Configuration(g_dc);
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(800, 600));

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
