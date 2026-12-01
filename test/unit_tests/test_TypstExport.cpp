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
  Pins what the cells' ToTypst() make of Maxima's output (GH #2687).

  Each scenario is a place where Typst reads maths differently from LaTeX and
  a literal translation of the LaTeX export would go wrong: names of several
  letters, scripts and fraction operands whose parentheses vanish, commas
  inside function arguments, a "(" after a name making a function call.

  The maths is hand-written XML of the shape wxMathML.lisp emits, parsed by
  the real MathParser, so no Maxima is needed.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/log.h>

#include "CellPointers.h"
#include "Configuration.h"
#include "MathParser.h"
#include "cells/Cell.h"
#include "cells/GroupCell.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;

//! The Typst of a piece of maths, as Copy as Typst puts it between $ $
wxString Typst(const wxString &xml) {
  MathParser parser(g_cfg);
  auto output = parser.ParseLine(wxS("<mth>") + xml + wxS("</mth>"));
  REQUIRE(output != nullptr);
  return output->ListToTypst();
}
} // namespace

SCENARIO("Names of several letters are strings, single letters stay bare") {
  CHECK(Typst(wxS("<mi>x</mi>")) == wxS("x"));
  CHECK(Typst(wxS("<mi>abc</mi>")) == wxS("\"abc\""));
  CHECK(Typst(wxS("<mi>x1</mi>")) == wxS("\"x1\""));
  CHECK(Typst(wxS("<mn>12.5</mn>")) == wxS("12.5"));
  THEN("a number with an exponent isn't read as a name") {
    CHECK(Typst(wxS("<mn>1.0e10</mn>")) == wxS("\"1.0e10\""));
  }
  THEN("Greek letters and constants get Typst's names") {
    CHECK(Typst(wxS("<g>%alpha</g>")) == wxS("alpha"));
    CHECK(Typst(wxS("<g>%Omega</g>")) == wxS("Omega"));
    CHECK(Typst(wxS("<s>%pi</s>")) == wxS("pi"));
    CHECK(Typst(wxS("<s>%e</s>")) == wxS("e"));
    CHECK(Typst(wxS("<s>inf</s>")) == wxS("infinity"));
  }
}

SCENARIO("Operators are joined with spaces and keep Typst's shorthands") {
  CHECK(Typst(wxS("<mi>x</mi><mo>=</mo><mn>2</mn><mo>*</mo><mi>y</mi>"
                  "<mo>+</mo><mn>1</mn>")) == wxS("x = 2 dot y + 1"));
  THEN("characters Typst gives a meaning of their own are escaped") {
    CHECK(Typst(wxS("<mi>a</mi><mo>/</mo><mi>b</mi>")) == wxS("a \\/ b"));
    CHECK(Typst(wxS("<mi>a</mi><mo>#</mo><mi>b</mi>")) == wxS("a != b"));
    CHECK(Typst(wxS("<mi>a</mi><mo>&lt;</mo><mi>b</mi>")) == wxS("a \\< b"));
  }
  THEN("a definition keeps its :=") {
    CHECK(Typst(wxS("<mi>f</mi><mo>:=</mo><mi>x</mi>")) == wxS("f := x"));
  }
  THEN("the arrow of a limit is Typst's ->") {
    CHECK(Typst(wxS("<lm><fnm>lim</fnm><mrow><mi>x</mi><mo>&#x2192;</mo><mn>0</mn></mrow>"
                    "<mrow><mi>x</mi></mrow></lm>")) == wxS("lim_(x -> 0) x"));
  }
}

SCENARIO("Scripts are grouped only where Typst needs it") {
  CHECK(Typst(wxS("<msup><mi>x</mi><mn>2</mn></msup>")) == wxS("x^2"));
  CHECK(Typst(wxS("<msup><mi>x</mi><mrow><mi>y</mi><mo>+</mo><mn>1</mn></mrow></msup>")) ==
        wxS("x^(y + 1)"));
  CHECK(Typst(wxS("<munder><mi>x</mi><mn>12</mn></munder>")) == wxS("x_12"));
  THEN("a parenthesized base keeps its parentheses") {
    CHECK(Typst(wxS("<msup><mrow><p><mi>x</mi><mo>+</mo><mn>1</mn></p></mrow><mn>2</mn></msup>")) ==
          wxS("(x + 1)^2"));
  }
  THEN("a parenthesized exponent gets a second pair, as Typst removes one") {
    CHECK(Typst(wxS("<msup><mi>x</mi><mrow><p><mi>a</mi><mo>+</mo><mi>b</mi></p></mrow></msup>")) ==
          wxS("x^((a + b))"));
  }
  THEN("a base of several tokens is attached to as a whole") {
    CHECK(Typst(wxS("<msup><munder><mi>x</mi><mn>1</mn></munder><mn>2</mn></msup>")) ==
          wxS("attach(x_1, tr: 2)"));
  }
  THEN("scripts in front of the base use attach()") {
    CHECK(Typst(wxS("<mmultiscripts><mi>x</mi><none/><none/><mprescripts/>"
                    "<mi>a</mi><mi>b</mi></mmultiscripts>")) ==
          wxS("attach(x, tl: b, bl: a)"));
  }
}

SCENARIO("Fractions, roots and the like are function calls") {
  CHECK(Typst(wxS("<f><r><mi>x</mi><mo>+</mo><mn>1</mn></r><r><mn>2</mn></r></f>")) ==
        wxS("frac(x + 1, 2)"));
  CHECK(Typst(wxS("<q><mi>x</mi></q>")) == wxS("sqrt(x)"));
  CHECK(Typst(wxS("<a><mi>x</mi></a>")) == wxS("abs(x)"));
  CHECK(Typst(wxS("<cj><mi>z</mi></cj>")) == wxS("overline(z)"));
  THEN("a comma in an argument is escaped, not a second argument") {
    CHECK(Typst(wxS("<q><mi>a</mi><mo>,</mo><mi>b</mi></q>")) == wxS("sqrt(a \\, b)"));
    THEN("but not inside a bracket of its own") {
      CHECK(Typst(wxS("<q><fn><fnm>f</fnm><mrow><p><mi>a</mi><mo>,</mo><mi>b</mi></p></mrow></fn></q>")) ==
            wxS("sqrt(f(a , b))"));
    }
  }
}

SCENARIO("Function names: Typst's own operators bare, others op()") {
  CHECK(Typst(wxS("<fn><fnm>sin</fnm><mrow><p><mi>x</mi></p></mrow></fn>")) ==
        wxS("sin(x)"));
  CHECK(Typst(wxS("<fn><fnm>asinh</fnm><mrow><p><mi>x</mi></p></mrow></fn>")) ==
        wxS("op(\"asinh\")(x)"));
  CHECK(Typst(wxS("<fn><fnm>f</fnm><mrow><p><mi>x</mi></p></mrow></fn>")) ==
        wxS("f(x)"));
  THEN("a name and an argument without parentheses stay apart") {
    const wxString typst = Typst(wxS("<fn><fnm>sin</fnm><mrow><mi>x</mi></mrow></fn>"));
    CHECK(typst == wxS("sin x"));
  }
}

SCENARIO("Sums, products, integrals and limits") {
  CHECK(Typst(wxS("<sm type=\"sum\" needsparen=\"false\"><mrow><mi>k</mi><mo>=</mo><mn>1</mn></mrow>"
                  "<mrow><mi>n</mi></mrow><mrow><mi>k</mi></mrow></sm>")) ==
        wxS("sum_(k = 1)^n k"));
  CHECK(Typst(wxS("<sm type=\"prod\" needsparen=\"false\"><mrow><mi>k</mi><mo>=</mo><mn>1</mn></mrow>"
                  "<mrow><mi>n</mi></mrow><mrow><mi>k</mi></mrow></sm>")) ==
        wxS("product_(k = 1)^n k"));
  CHECK(Typst(wxS("<sm type=\"sum\" needsparen=\"true\"><mrow><mi>k</mi><mo>=</mo><mn>1</mn></mrow>"
                  "<mrow><mi>n</mi></mrow><mrow><mi>k</mi><mo>+</mo><mn>1</mn></mrow></sm>")) ==
        wxS("sum_(k = 1)^n (k + 1)"));
  CHECK(Typst(wxS("<in def=\"false\"><mrow><mi>x</mi></mrow><mrow><s>d</s><mi>x</mi></mrow></in>")) ==
        wxS("integral x thin upright(d) x"));
  CHECK(Typst(wxS("<in><mrow><mn>0</mn></mrow><mrow><mn>1</mn></mrow><mrow><mi>x</mi></mrow>"
                  "<mrow><s>d</s><mi>x</mi></mrow></in>")) ==
        wxS("integral_0^1 x thin upright(d) x"));
}

SCENARIO("Lists, sets and matrices") {
  CHECK(Typst(wxS("<mrow list=\"true\"><t listdelim=\"true\">[</t><mn>1</mn><mo>,</mo>"
                  "<mn>2</mn><t listdelim=\"true\">]</t></mrow>")) ==
        wxS("[1 , 2]"));
  CHECK(Typst(wxS("<mrow set=\"true\"><t listdelim=\"true\">{</t><mn>1</mn>"
                  "<t listdelim=\"true\">}</t></mrow>")) == wxS("{1}"));
  CHECK(Typst(wxS("<tb roundedParens=\"true\"><mtr><mtd><mn>1</mn></mtd><mtd><mn>2</mn></mtd></mtr>"
                  "<mtr><mtd><mi>a</mi></mtd><mtd><mi>b</mi></mtd></mtr></tb>")) ==
        wxS("mat(delim: \"(\", 1, 2; a, b)"));
  CHECK(Typst(wxS("<tb bracketParens=\"true\"><mtr><mtd><mn>1</mn></mtd></mtr></tb>")) ==
        wxS("mat(delim: \"[\", 1)"));
  CHECK(Typst(wxS("<tb straightParens=\"true\"><mtr><mtd><mn>1</mn></mtd></mtr></tb>")) ==
        wxS("mat(delim: \"|\", 1)"));
  CHECK(Typst(wxS("<tb noneParens=\"true\"><mtr><mtd><mn>1</mn></mtd></mtr></tb>")) ==
        wxS("mat(delim: #none, 1)"));
  CHECK(Typst(wxS("<tb special=\"true\"><mtr><mtd><mn>1</mn></mtd></mtr></tb>")) ==
        wxS("mat(delim: #none, 1)"));
}

SCENARIO("A matrix power is written in angle brackets") {
  CHECK(Typst(wxS("<msup mat=\"true\"><mi>A</mi><mn>2</mn></msup>")) ==
        wxS("A^(⟨ 2 ⟩)"));
}

SCENARIO("A code cell's output: label beside the maths, strings as text") {
  GroupCell group(g_cfg, GC_TYPE_CODE, wxS("x;\"s*x\";"));
  MathParser parser(g_cfg);
  group.AppendOutput(parser.ParseLine(
                       wxS("<mth><lbl>(%o1) </lbl><mi>x</mi></mth>")));
  group.AppendOutput(parser.ParseLine(
                       wxS("<mth><lbl>(%o2) </lbl><st>s*x</st></mth>")));
  group.Recalculate();

  THEN("a document uses the preamble's helpers") {
    std::size_t counter = 0;
    const wxString typst =
      group.ToTypst(wxS("/nonexistent"), wxS("doc"), &counter);
    INFO("Typst: " << typst);
    // The prompt of a cell that wasn't evaluated yet, escaped for markup
    CHECK(typst.Contains(wxS("#wxinput[\\--\\>][```maxima\nx;\"s*x\";\n```]")));
    CHECK(typst.Contains(wxS("#wxoutput[(%o1)][$ x $]")));
    // A string is markup, where "*" would start bold text
    CHECK(typst.Contains(wxS("#wxoutput[(%o2)][\"s\\*x\"]")));
    THEN("the helpers are defined") {
      const wxString preamble = GroupCell::TypstPreamble(g_cfg);
      CHECK(preamble.Contains(wxS("#let wxinput(label, body)")));
      CHECK(preamble.Contains(wxS("#let wxoutput(label, body)")));
    }
  }
  THEN("Copy as Typst needs no helpers and drops the input prompt") {
    const wxString typst = group.ToTypst();
    INFO("Typst: " << typst);
    CHECK(!typst.Contains(wxS("#wx")));
    CHECK(typst.StartsWith(wxS("```maxima\n")));
    CHECK(typst.Contains(wxS("(%o1) $ x $")));
  }
}

SCENARIO("A label inside copied maths starts a new line of the equation") {
  CHECK(Typst(wxS("<lbl>(%o1) </lbl><mi>x</mi><lbl>(%o2) </lbl><mi>y</mi>")) ==
        wxS("\"(%o1)\" quad x \\ \"(%o2)\" quad y"));
}

SCENARIO("Text cells become Typst markup") {
  GroupCell text(g_cfg, GC_TYPE_TEXT,
                 wxS("Price: $5 * 2 #1 <b> @x [a] ~ a_b // no comment\n"
                     "= no heading\n"
                     "- no list\n"
                     "* item 1\n"
                     "* item 2"));
  const wxString typst = text.ToTypst();
  INFO("Typst: " << typst);
  CHECK(typst.Contains(wxS("Price: \\$5 \\* 2 \\#1 \\<b\\> \\@x \\[a\\] \\~ a\\_b \\// no comment")));
  CHECK(typst.Contains(wxS("\\= no heading")));
  CHECK(typst.Contains(wxS("\\- no list")));
  CHECK(typst.Contains(wxS("#list([item 1 ], [item 2 ], )")));

  THEN("headings are headings") {
    GroupCell section(g_cfg, GC_TYPE_SECTION, wxS("Results *now*"));
    CHECK(section.ToTypst() == wxS("= Results \\*now\\*\n"));
    GroupCell subsection(g_cfg, GC_TYPE_SUBSECTION, wxS("Details"));
    CHECK(subsection.ToTypst() == wxS("== Details\n"));
  }
  THEN("a link becomes a #link()") {
    GroupCell link(g_cfg, GC_TYPE_TEXT, wxS("See https://example.org/a_b for more"));
    CHECK(link.ToTypst() ==
          wxS("See #link(\"https://example.org/a_b\") for more\n"));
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
  static DocumentCellPointers documentPointers;
  static ViewCellPointers viewPointers(nullptr);
  g_cfg->SetDocumentCellPointers(&documentPointers);
  g_cfg->SetViewCellPointers(&viewPointers);

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
