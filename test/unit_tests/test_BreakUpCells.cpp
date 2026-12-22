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
  The cells only the linear form of a cell shows ("sqrt(", ",", ")", ...) are
  made by Cell::MakeBreakUpCells() the first time the cell is broken into
  lines, not in its constructor. These tests pin that they don't exist before,
  that the linear form is complete once they do, and that a copy of a broken
  cell gets them, too.

  Each sample is the XML Maxima sends, parsed by the real MathParser -- no live
  Maxima needed.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/frame.h>
#include <wx/log.h>

#include "Configuration.h"
#include "MathParser.h"
#include "cells/Cell.h"
#include "cells/CellIterators.h"
#include "cells/ExptCell.h"
#include "cells/GroupCell.h"
#include "worksheet/Worksheet.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
Configuration *g_cfg = nullptr;

std::unique_ptr<GroupCell> MakeOutput(const wxString &xml) {
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("x;"));
  MathParser parser(g_cfg);
  // As in the application: the output's cells know their group.
  parser.SetGroup(group.get());
  auto output = parser.ParseLine(wxS("<mth><lbl>(%o1) </lbl>") + xml + wxS("</mth>"));
  REQUIRE(output != nullptr);
  group->AppendOutput(std::move(output));
  group->Recalculate();
  return group;
}

//! How many inner cells exist right now
int InnerCellCount(const Cell &cell) {
  int count = 0;
  for (const Cell &inner : OnInner(&cell)) {
    (void)inner;
    ++count;
  }
  return count;
}

//! What the line shows: the text of every piece of the draw list
wxString DrawnText(const Cell *list) {
  wxString text;
  for (const Cell &cell : OnDrawList(list))
    if (!cell.IsBrokenIntoLines() && !cell.IsHidden())
      text += cell.ToString();
  return text;
}

struct Sample {
  const wchar_t *xml;
  //! What the line shows once the cell is broken up, as ToString() reports
  //! each piece -- the same as before the pieces were made late. ToString()
  //! writes the "(" of "integrate(", "limit(" and "diff(" as "\\(", since
  //! those pieces don't call DontEscapeOpeningParenthesis(); the screen shows
  //! a plain "(".
  const wchar_t *drawn;
};

// Every kind of cell with a linear form that needs cells of its own
const Sample samples[] = {
  {L"<e><r><v>x</v></r><r><v>a</v><mo>+</mo><v>b</v></r></e>", L"x^(a+b)"},
  {L"<q><v>a</v><mo>+</mo><v>b</v></q>", L"sqrt(a+b)"},
  {L"<a><v>a</v><mo>+</mo><v>b</v></a>", L"abs(a+b)"},
  {L"<cj><r><v>z</v></r></cj>", L"conjugate(z)"},
  {L"<hl><r><v>a</v><mo>+</mo><v>b</v></r></hl>", L"box(a+b)"},
  {L"<hl boxname=\"name\"><r><v>a</v><mo>+</mo><v>b</v></r></hl>",
   L"box(a+b,\"name\")"},
  {L"<sm><r><v>k</v><mo>=</mo><n>1</n></r><r><v>n</v></r><r><v>k</v></r></sm>",
   L"sum(k,k,1,n)"},
  {L"<sm type=\"prod\"><r><v>k</v><mo>=</mo><n>1</n></r><r><v>n</v></r>"
   L"<r><v>k</v></r></sm>",
   L"product(k,k,1,n)"},
  {L"<in><r><n>0</n></r><r><n>1</n></r><r><v>x</v></r><r><s>d</s><v>x</v></r></in>",
   L"integrate\\(x,x)"},
  {L"<lm><fnm>lim</fnm><r><v>x</v><mo>&#x2192;</mo><n>0</n></r><r><v>f</v></r></lm>",
   L"limit\\(f,x->0)"},
  {L"<d><f diffstyle=\"yes\"><r><s>d</s></r><r><s>d</s><v>x</v></r></f><v>f</v></d>",
   L"diff\\(f,)"},
};
} // namespace

SCENARIO("A cell makes its linear-form cells only when it is broken into lines") {
  const Sample sample =
    GENERATE(from_range(std::begin(samples), std::end(samples)));
  const wxString xml(sample.xml);
  const wxString drawn(sample.drawn);
  INFO("xml: " << xml);
  auto group = MakeOutput(xml);
  Cell *const cell = group->GetOutput();
  REQUIRE(cell != nullptr);
  REQUIRE(!cell->IsBrokenIntoLines());
  const int innerBefore = InnerCellCount(*cell);

  WHEN("it is broken into lines") {
    REQUIRE(cell->BreakUp());
    // Only the cell is laid out: the group would break its output into lines
    // afresh, which unbreaks a cell that fits.
    cell->RecalculateList(g_cfg->GetMathFontSize());
    THEN("the cells of the linear form exist now") {
      CHECK(InnerCellCount(*cell) > innerBefore);
    }
    THEN("the line shows the whole command") {
      CHECK(DrawnText(cell) == drawn);
    }
    THEN("every piece of it has been laid out") {
      for (const Cell &piece : OnDrawList(cell))
        if (!piece.IsBrokenIntoLines() && !piece.IsHidden())
          CHECK(piece.GetWidth() > 0);
    }
    THEN("breaking it up again doesn't make them twice") {
      const int innerAfter = InnerCellCount(*cell);
      cell->Unbreak();
      REQUIRE(cell->BreakUp());
      CHECK(InnerCellCount(*cell) == innerAfter);
    }
    THEN("a copy is broken into lines and shows the same line") {
      auto copy = cell->Copy(group.get());
      REQUIRE(copy->IsBrokenIntoLines());
      CHECK(DrawnText(copy.get()) == drawn);
    }
  }
  WHEN("it is only copied") {
    auto copy = cell->Copy(group.get());
    THEN("the copy doesn't make them either") {
      CHECK(InnerCellCount(*copy) == innerBefore);
    }
  }
}

SCENARIO("A matrix power keeps its ^^ and brackets with the cells made late") {
  auto group = MakeOutput(
    wxS("<e mat=\"true\"><r><v>A</v></r><r><v>n</v><mo>+</mo><n>1</n></r></e>"));
  auto *power = dynamic_cast<ExptCell *>(group->GetOutput());
  REQUIRE(power != nullptr);
  THEN("unbroken, it draws its angle brackets") {
    CHECK(power->GetWidth() > 0);
    CHECK(InnerCellCount(*power) == 4); // base, exponent, two brackets
  }
  THEN("broken into lines, it reads A^^(n+1)") {
    REQUIRE(power->BreakUp());
    power->RecalculateList(g_cfg->GetMathFontSize());
    CHECK(DrawnText(power) == wxS("A^^(n+1)"));
  }
  THEN("marked as a matrix power after the break, it says ^^ too") {
    auto plain = MakeOutput(
      wxS("<e><r><v>A</v></r><r><v>n</v><mo>+</mo><n>1</n></r></e>"));
    auto *expt = dynamic_cast<ExptCell *>(plain->GetOutput());
    REQUIRE(expt != nullptr);
    REQUIRE(expt->BreakUp());
    expt->IsMatrix(true);
    expt->RecalculateList(g_cfg->GetMathFontSize());
    CHECK(DrawnText(expt) == wxS("A^^(n+1)"));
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
  g_cfg->SetZoomFactor(1.0);
  auto *frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  auto *worksheet = new Worksheet(frame, wxID_ANY, g_cfg, wxDefaultPosition,
                                  wxDefaultSize, /*reactToEvents=*/false);
  g_cfg->SetWorkSheet(worksheet);
  g_cfg->SetCanvasSize(wxSize(400, 300));

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
