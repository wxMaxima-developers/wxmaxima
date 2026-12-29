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
  wxcolor(expr, color): Maxima sends <hl boxname="highlight" color="...">,
  the tag box(expr, highlight) uses plus a colour. These tests pin what the
  C++ side does with it: every cell inside gets the colour (an inner colour
  wins), it is drawn in that colour, survives copying, and comes back out
  of ToXML() and ToMathML(). Without a colour, or with one wxWidgets can't
  parse, the cells use the "Highlight" style as before.

  The XML is what wxxml-wxcolor in wxMathML.lisp emits; no Maxima needed.
*/

#include <string>
#include <typeinfo>
#include <vector>

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/log.h>

#include "Configuration.h"
#include "MathParser.h"
#include "cells/Cell.h"
#include "cells/ParenCell.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;

std::unique_ptr<Cell> Parse(const char *xml) {
  MathParser parser(g_cfg);
  return parser.ParseLine(wxString::FromUTF8(xml));
}

//! The first cell, in list order, whose text is text
const Cell *Find(const Cell *list, const wxString &text) {
  for (const Cell &cell : OnList(list)) {
    if (cell.ToString() == text)
      return &cell;
    for (const Cell &inner : OnInner(&cell))
      if (const Cell *found = Find(&inner, text))
        return found;
  }
  return nullptr;
}

//! Every cell of list that wouldn't be drawn in colour, its brackets included
void CollectUncoloured(const Cell *list, const wxColour &colour,
                       std::vector<std::string> &found) {
  for (const Cell &cell : OnList(list)) {
    if (cell.GetForegroundColor() != colour)
      found.push_back(cell.ToString().ToStdString() + " (" + typeid(cell).name() + ")");
    for (const Cell &inner : OnInner(&cell))
      CollectUncoloured(&inner, colour, found);
  }
}
} // namespace

SCENARIO("wxcolor() colours the cells it surrounds") {
  // 2*wxcolor(x, "blue") + y
  auto output = Parse(
    R"(<mth><n>2</n><h>*</h><mrow><hl boxname="highlight" color="blue">)"
    R"(<v>x</v></hl></mrow><mo>+</mo><v>y</v></mth>)");
  REQUIRE(output);
  const Cell *x = Find(output.get(), wxS("x"));
  const Cell *y = Find(output.get(), wxS("y"));
  REQUIRE(x);
  REQUIRE(y);

  THEN("the coloured cell is drawn in that colour") {
    CHECK(x->GetHighlight());
    CHECK(x->GetForegroundColor() == wxColour(wxS("blue")));
  }
  THEN("cells outside it are not coloured") {
    CHECK_FALSE(y->GetHighlight());
    CHECK(y->GetForegroundColor() != wxColour(wxS("blue")));
  }
  THEN("ToXML() writes the colour back out") {
    const wxString xml = output->ListToXML();
    CAPTURE(xml.ToStdString());
    CHECK(xml.Contains(wxS("<hl boxname=\"highlight\" color=\"#0000FF\">")));
  }
  THEN("the written XML reads back to the same colour") {
    MathParser parser(g_cfg);
    auto again = parser.ParseLine(wxS("<mth>") + output->ListToXML() + wxS("</mth>"));
    REQUIRE(again);
    const Cell *x2 = Find(again.get(), wxS("x"));
    REQUIRE(x2);
    CHECK(x2->GetForegroundColor() == wxColour(wxS("blue")));
  }
  THEN("MathML gets the colour as mathcolor") {
    CHECK(output->ListToMathML().Contains(wxS("mathcolor=\"#0000FF\"")));
  }
  THEN("a copy keeps the colour") {
    auto copy = output->CopyList(nullptr);
    const Cell *xc = Find(copy.get(), wxS("x"));
    REQUIRE(xc);
    CHECK(xc->GetForegroundColor() == wxColour(wxS("blue")));
  }
}

SCENARIO("A compound cell inside wxcolor() is coloured as a whole") {
  // wxcolor(a/b, "#00ff00"): the fraction line is drawn with the cell's
  // pen, so the FracCell itself needs the colour, not only its contents.
  auto output = Parse(
    R"(<mth><mrow><hl boxname="highlight" color="#00ff00">)"
    R"(<f><r><v>a</v></r><r><v>b</v></r></f></hl></mrow></mth>)");
  REQUIRE(output);
  CHECK(output->GetForegroundColor() == wxColour(0, 255, 0));
  const Cell *a = Find(output.get(), wxS("a"));
  REQUIRE(a);
  CHECK(a->GetForegroundColor() == wxColour(0, 255, 0));
  THEN("so does a copy of it") {
    auto copy = output->Copy(nullptr);
    CHECK(copy->GetForegroundColor() == wxColour(0, 255, 0));
  }
}

SCENARIO("An inner wxcolor() wins over an outer one") {
  // wxcolor(a + wxcolor(b, "blue"), "red")
  auto output = Parse(
    R"(<mth><mrow><hl boxname="highlight" color="red"><v>a</v><mo>+</mo>)"
    R"(<mrow><hl boxname="highlight" color="blue"><v>b</v></hl></mrow>)"
    R"(<v>c</v></hl></mrow></mth>)");
  REQUIRE(output);
  CHECK(Find(output.get(), wxS("a"))->GetForegroundColor() == wxColour(wxS("red")));
  CHECK(Find(output.get(), wxS("b"))->GetForegroundColor() == wxColour(wxS("blue")));
  THEN("the outer colour resumes after the inner one ends") {
    CHECK(Find(output.get(), wxS("c"))->GetForegroundColor() == wxColour(wxS("red")));
  }
  THEN("ToXML() splits the run where the colour changes") {
    const wxString xml = output->ListToXML();
    CAPTURE(xml.ToStdString());
    CHECK(xml.Contains(wxS("color=\"#FF0000\"")));
    CHECK(xml.Contains(wxS("color=\"#0000FF\"")));
  }
}

SCENARIO("A wxcolor() inside a compound cell doesn't colour the cell itself") {
  // The frac, at, sum and int tags read the highlight state only after
  // parsing their contents; this pins that a wxcolor() among the contents
  // has given the outer state back by then.
  WHEN("the fraction is outside any wxcolor()") {
    // wxcolor(a, "blue")/b
    auto output = Parse(
      R"(<mth><f><r><mrow><hl boxname="highlight" color="blue"><v>a</v></hl>)"
      R"(</mrow></r><r><v>b</v></r></f></mth>)");
    REQUIRE(output);
    CHECK(Find(output.get(), wxS("a"))->GetForegroundColor() == wxColour(wxS("blue")));
    CHECK_FALSE(output->GetHighlight());
  }
  WHEN("the fraction is inside another wxcolor()") {
    // wxcolor(wxcolor(a, "blue")/b, "red")
    auto output = Parse(
      R"(<mth><mrow><hl boxname="highlight" color="red"><f><r><mrow>)"
      R"(<hl boxname="highlight" color="blue"><v>a</v></hl></mrow></r>)"
      R"(<r><v>b</v></r></f></hl></mrow></mth>)");
    REQUIRE(output);
    CHECK(output->GetForegroundColor() == wxColour(wxS("red")));
    CHECK(Find(output.get(), wxS("b"))->GetForegroundColor() == wxColour(wxS("red")));
  }
  WHEN("it is a sum") {
    // sum(wxcolor(k, "blue"), k, 1, n)
    auto output = Parse(
      R"(<mth><sm type="sum"><r><v>k</v><mo>=</mo><n>1</n></r><r><v>n</v></r>)"
      R"(<r><mrow><hl boxname="highlight" color="blue"><v>k</v></hl></mrow></r>)"
      R"(</sm></mth>)");
    REQUIRE(output);
    CHECK_FALSE(output->GetHighlight());
  }
  WHEN("it is an integral") {
    // integrate(wxcolor(f, "blue"), x)
    auto output = Parse(
      R"(<mth><in def="false"><r><mrow><hl boxname="highlight" color="blue">)"
      R"(<v>f</v></hl></mrow></r><r><s>d</s><v>x</v></r></in></mth>)");
    REQUIRE(output);
    CHECK_FALSE(output->GetHighlight());
  }
}

SCENARIO("Parentheses around a coloured expression are not coloured") {
  // a*wxcolor(b + wxcolor(c, "orange") + d, "red"): Maxima puts the
  // parentheses outside the colour, so they are drawn like the "a".
  auto output = Parse(
    R"(<mth><v>a</v><h>*</h><mrow lisp="wxxml-paren"><p lisp="wxxml-paren">)"
    R"(<mrow><hl boxname="highlight" color="red"><v>b</v><mo>+</mo>)"
    R"(<mrow><hl boxname="highlight" color="orange"><v>c</v></hl></mrow>)"
    R"(<mo>+</mo><v>d</v></hl></mrow></p></mrow></mth>)");
  REQUIRE(output);
  const Cell *paren = nullptr;
  for (const Cell &cell : OnList(output.get()))
    if (dynamic_cast<const ParenCell *>(&cell))
      paren = &cell;
  REQUIRE(paren);
  CHECK_FALSE(paren->GetHighlight());
  CHECK(Find(output.get(), wxS("d"))->GetForegroundColor() == wxColour(wxS("red")));
}

SCENARIO("Brackets that belong to the coloured expression are coloured") {
  // What wxxml sends for wxcolor(<expr>, "red"), the expression varying.
  // Each container draws its brackets either as a glyph (a cell of its own,
  // m_open/m_close) or, when they are tall, as lines with its own pen: both
  // have to be red. The parser marks the cells it creates; the bracket cells
  // the containers make themselves have to follow their container.
  const char *const cases[] = {
    // t + sin(X+1): the function's parentheses
    R"(<v>t</v><mo>+</mo><fn><r><fnm>sin</fnm></r><r><p><v>X</v><mo>+</mo>)"
    R"(<n>1</n></p></r></fn>)",
    // a*(b+c)
    R"(<v>a</v><h>*</h><p><v>b</v><mo>+</mo><v>c</v></p>)",
    // sin(1/(x^2+1)): tall parentheses
    R"(<fn><r><fnm>sin</fnm></r><r><p><f><r><n>1</n></r><r><e><r><v>x</v>)"
    R"(</r><r><n>2</n></r></e><mo>+</mo><n>1</n></r></f></p></r></fn>)",
    // [x, y]
    R"(<mrow list="true"><t listdelim="true">[</t><v>x</v><mo>,</mo>)"
    R"(<v>y</v><t listdelim="true">]</t></mrow>)",
    // {x, y}
    R"(<mrow set="true"><t listdelim="true">{</t><v>x</v><mo>,</mo>)"
    R"(<v>y</v><t listdelim="true">}</t></mrow>)",
    // abs(x+1)
    R"(<a><v>x</v><mo>+</mo><n>1</n></a>)",
    // matrix([1,2],[3,4])
    R"(<tb><mtr><mtd><n>1</n></mtd><mtd><n>2</n></mtd></mtr><mtr><mtd>)"
    R"(<n>3</n></mtd><mtd><n>4</n></mtd></mtr></tb>)",
    // sqrt(x+1)
    R"(<q><v>x</v><mo>+</mo><n>1</n></q>)",
  };
  const wxColour red(wxS("red"));
  for (const char *expr : cases) {
    CAPTURE(expr);
    const std::string xml =
      std::string(R"(<mth><mrow><hl boxname="highlight" color="red">)") +
      expr + "</hl></mrow></mth>";
    auto output = Parse(xml.c_str());
    REQUIRE(output);
    std::vector<std::string> uncoloured;
    CollectUncoloured(output.get(), red, uncoloured);
    CAPTURE(uncoloured);
    CHECK(uncoloured.empty());
    THEN("a copy keeps it") {
      auto copy = output->CopyList(nullptr);
      uncoloured.clear();
      CollectUncoloured(copy.get(), red, uncoloured);
      CAPTURE(uncoloured);
      CHECK(uncoloured.empty());
    }
    THEN("so does the linear form a cell is broken into") {
      // "sin(", "sqrt(", "abs(", ... only exist once the cell is broken up.
      bool brokeOne = false;
      for (Cell &cell : OnList(output.get()))
        if (cell.BreakUp())
          brokeOne = true;
      if (brokeOne) {
        uncoloured.clear();
        CollectUncoloured(output.get(), red, uncoloured);
        CAPTURE(uncoloured);
        CHECK(uncoloured.empty());
      }
    }
  }
}

SCENARIO("wxcolor() without a usable colour uses the highlight style") {
  const wxColour highlight = g_cfg->GetColor(TS_HIGHLIGHT);
  GIVEN("no colour at all (wxcolor(x) or box(x, highlight))") {
    auto output = Parse(
      R"(<mth><mrow><hl boxname="highlight"><v>x</v></hl></mrow></mth>)");
    REQUIRE(output);
    CHECK(output->GetForegroundColor() == highlight);
    CHECK_FALSE(output->GetHighlightColor().IsOk());
    THEN("ToXML() writes no colour attribute") {
      const wxString xml = output->ListToXML();
      CHECK(xml.Contains(wxS("<hl boxname=\"highlight\">")));
      CHECK_FALSE(xml.Contains(wxS("color=")));
    }
  }
  GIVEN("a colour wxWidgets doesn't know") {
    auto output = Parse(
      R"(<mth><mrow><hl boxname="highlight" color="no such colour">)"
      R"(<v>x</v></hl></mrow></mth>)");
    REQUIRE(output);
    CHECK(output->GetHighlight());
    CHECK(output->GetForegroundColor() == highlight);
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
