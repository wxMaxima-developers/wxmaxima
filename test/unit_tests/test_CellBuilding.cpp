// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2026 wxMaxima Team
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
//  You should have received a copy of the GNU General Public License
//  along with this program; if not, write to the Free Software
//  Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA  02111-1307  USA
//
//  SPDX-License-Identifier: GPL-2.0+

/*! \file
  What building cells from Maxima's XML has to keep doing after it was made
  faster: MathParser::ParseCommonAttrs() reads all attributes in one pass, and
  TextCell::UpdateToolTip() skips the checks that can't match a cell (the
  rounding-error regexes for integers, the explanations of Maxima's messages
  for texts without a space).
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/frame.h>
#include <wx/log.h>

#include "Configuration.h"
#include "MathParser.h"
#include "cells/Cell.h"
#include "cells/GroupCell.h"
#include "cells/TextCell.h"
#include "worksheet/Worksheet.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
Configuration *g_cfg = nullptr;

std::unique_ptr<Cell> Parse(const wxString &xml) {
  MathParser parser(g_cfg);
  return parser.ParseLine(wxS("<mth>") + xml + wxS("</mth>"));
}

//! The first cell of the parsed output that holds the given text
const Cell *FindText(const Cell *list, const wxString &text) {
  for (const Cell *cell = list; cell; cell = cell->GetNext())
    if (cell->ToString() == text)
      return cell;
  return nullptr;
}

wxString ToolTipOf(const wxString &text, TextStyle style) {
  GroupCell group(g_cfg, GC_TYPE_CODE, wxS("x;"));
  TextCell cell(&group, g_cfg, text, style);
  return cell.GetLocalToolTip();
}
} // namespace

SCENARIO("A cell's attributes are all read in one pass") {
  GIVEN("A variable with every kind of attribute MathParser knows about") {
    auto output = Parse(
      wxS("<mi breakline=\"true\" tooltip=\"Hello\" "
          "uuid=\"12345678-1234-1234-1234-123456789abc\" "
          "futureAttribute=\"kept\" question1=\"dropped\">x</mi>"));
    const Cell *x = FindText(output.get(), wxS("x"));
    REQUIRE(x != nullptr);
    THEN("each one ends up where it did before") {
      CHECK(x->HasHardLineBreak());
      CHECK(x->GetLocalToolTip() == wxS("Hello"));
      CHECK(x->GetUUID() == wxS("12345678-1234-1234-1234-123456789abc"));
      CHECK(x->GetExtraXMLAttributes().Contains(wxS("futureAttribute=\"kept\"")));
      CHECK(!x->GetExtraXMLAttributes().Contains(wxS("question1")));
      // the uuid is written once, as the uuid, not again as an extra attribute
      CHECK(x->GetExtraXMLAttributes().Freq(wxS('=')) == 2);
      CHECK(!x->GetExtraXMLAttributes().Contains(wxS("tooltip")));
    }
  }
  GIVEN("A line break that is switched off and an empty tooltip") {
    auto output = Parse(wxS("<mi breakline=\"false\" tooltip=\"\">y</mi>"));
    const Cell *y = FindText(output.get(), wxS("y"));
    REQUIRE(y != nullptr);
    THEN("neither has an effect") {
      CHECK(!y->HasHardLineBreak());
      CHECK(y->GetLocalToolTip().empty());
    }
  }
}

SCENARIO("Automatic tooltips still find what they explain") {
  THEN("A float showing a rounding error gets the explanation") {
    CHECK(!ToolTipOf(wxS("1.0000000000000002"), TS_NUMBER).empty());
    CHECK(!ToolTipOf(wxS("0.9999999999999998"), TS_NUMBER).empty());
    CHECK(!ToolTipOf(wxS("1.0000000000000002e5"), TS_NUMBER).empty());
  }
  THEN("Integers and ordinary floats get none") {
    CHECK(ToolTipOf(wxS("15"), TS_NUMBER).empty());
    CHECK(ToolTipOf(wxS("1000000000000002"), TS_NUMBER).empty());
    CHECK(ToolTipOf(wxS("2.5"), TS_NUMBER).empty());
    CHECK(ToolTipOf(wxS("0.30000000000000004"), TS_NUMBER).empty());
  }
  THEN("Maxima's messages are explained") {
    CHECK(!ToolTipOf(wxS("part: fell off the end."), TS_ERROR).empty());
    CHECK(!ToolTipOf(wxS("rat: replaced 0.1 by 1/10 = 0.1"), TS_TEXT).empty());
    CHECK(!ToolTipOf(wxS("expt: undefined: 0 to a negative exponent."),
                     TS_ERROR).empty());
    CHECK(!ToolTipOf(wxS("Control stack exhausted (no more space for function "
                         "call frames)."), TS_ERROR).empty());
  }
  THEN("Operators and words aren't mistaken for messages") {
    CHECK(ToolTipOf(wxS("+"), TS_MATH).empty());
    CHECK(ToolTipOf(wxS("("), TS_FUNCTION).empty());
    CHECK(ToolTipOf(wxS("hello"), TS_TEXT).empty());
  }
  THEN("The variables with a meaning of their own keep their tooltips") {
    CHECK(!ToolTipOf(wxS("pnz"), TS_VARIABLE).empty());
    CHECK(!ToolTipOf(wxS("%r1"), TS_VARIABLE).empty());
    CHECK(ToolTipOf(wxS("x"), TS_VARIABLE).empty());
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

  auto *bmp = new wxBitmap(400, 300);
  auto *dc = new wxMemoryDC();
  dc->SelectObject(*bmp);
  g_cfg = new Configuration(dc);
  auto *frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  auto *worksheet = new Worksheet(frame, wxID_ANY, g_cfg, wxDefaultPosition,
                                  wxDefaultSize, /*reactToEvents=*/false);
  g_cfg->SetWorkSheet(worksheet);

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
