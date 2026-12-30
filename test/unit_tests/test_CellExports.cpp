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
  What the maths cells copy and export as text, LaTeX, MathML and Office maths
  (OMML), and that a copy of a cell exports the same as the original.

  Each sample is the XML Maxima sends, parsed by the real MathParser -- no live
  Maxima needed.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/frame.h>
#include <wx/log.h>
#include <wx/sstream.h>
#include <wx/xml/xml.h>

#include "Configuration.h"
#include "MathParser.h"
#include "cells/Cell.h"
#include "cells/CellIterators.h"
#include "cells/CellList.h"
#include "cells/EditorCell.h"
#include "cells/GroupCell.h"
#include "worksheet/Worksheet.h"
#include "worksheet/WorksheetExport.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
Configuration *g_cfg = nullptr;

std::unique_ptr<GroupCell> MakeOutput(const wxString &xml) {
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("x;"));
  MathParser parser(g_cfg);
  parser.SetGroup(group.get());
  auto output = parser.ParseLine(wxS("<mth><lbl>(%o1) </lbl>") + xml + wxS("</mth>"));
  REQUIRE(output != nullptr);
  group->AppendOutput(std::move(output));
  group->Recalculate();
  return group;
}

bool IsWellFormed(const wxString &xml) {
  wxStringInputStream in(wxS("<x xmlns:m=\"m\">") + xml + wxS("</x>"));
  wxXmlDocument doc;
  return doc.Load(in);
}

const wxString limitXML(wxS("<lm><r><fnm>lim</fnm></r><r><v>x</v><fnm>-></fnm>"
                            "<n>0</n></r><r><f><r><n>1</n></r><r><v>x</v></r></f>"
                            "</r></lm>"));
const wxString sumXML(wxS("<sm type=\"sum\" needsparen=\"true\"><r><v>k</v>"
                          "<fnm>=</fnm><n>1</n></r><r><v>n</v></r><r><v>k</v>"
                          "<fnm>+</fnm><n>1</n></r></sm>"));
const wxString plainSumXML(wxS("<sm type=\"sum\" needsparen=\"false\"><r><v>k</v>"
                               "<fnm>=</fnm><n>1</n></r><r><v>n</v></r>"
                               "<r><v>k</v></r></sm>"));
const wxString diffXML(wxS("<d><f diffstyle=\"yes\"><r><s>d</s></r><r><s>d</s>"
                           "<h>*</h><v>x</v></r></f><h>*</h><v>f</v></d>"));
const wxString intXML(wxS("<in><r><n>0</n></r><r><n>1</n></r><r><v>f</v></r>"
                          "<r><s>d</s><v>x</v></r></in>"));
const wxString chooseXML(wxS("<p print=\"no\"><f line=\"no\"><r><v>n</v></r>"
                             "<r><v>k</v></r></f></p>"));
} // namespace

SCENARIO("Copying output as text gives its command once") {
  struct Sample { wxString xml; wxString whole; wxString broken; };
  const Sample sample = GENERATE(
    Sample{limitXML, wxS("limit(1/x,x,0)"), wxS("limit(1/x,x,0)")},
    // As wxMathML.lisp sends a limit from above to -a+1, and one from below to 0
    Sample{wxS("<lm><fnm>lim</fnm><mrow><mi>x</mi><mo>-></mo><mo>-</mo><mi>a</mi>"
               "<mo>+</mo><mn>1</mn><mo>+</mo></mrow><mrow><mi>f</mi></mrow></lm>"),
           wxS("limit(f,x,-a+1,plus)"), wxS("limit(f,x,-a+1,plus)")},
    Sample{wxS("<lm><fnm>lim</fnm><mrow><mi>x</mi><mo>-></mo><mn>0</mn>"
               "<mo>-</mo></mrow><mrow><mi>f</mi></mrow></lm>"),
           wxS("limit(f,x,0,minus)"), wxS("limit(f,x,0,minus)")},
    Sample{sumXML, wxS("sum(k+1,k,1,n)"), wxS("sum(k+1,k,1,n)")},
    Sample{intXML, wxS("integrate(f,x,0,1)"), wxS("integrate(f,x,0,1)")},
    Sample{diffXML, wxS("'diff(f,x)"), wxS("diff(f,x,1)")});
  auto group = MakeOutput(sample.xml);
  Cell *cell = group->GetOutput();
  REQUIRE(cell != nullptr);
  THEN("in 2D") {
    CHECK(cell->ListToString() == sample.whole);
  }
  THEN("broken into lines, for ListToString() and for the draw list alike") {
    REQUIRE(cell->BreakUp());
    CHECK(cell->ListToString() == sample.broken);
    wxString drawn, matlab;
    for (const Cell &piece : OnDrawList(cell)) {
      drawn += piece.ToString();
      matlab += piece.ToMatlab();
    }
    CHECK(drawn == sample.broken);
    CHECK(matlab == sample.broken);
  }
}

SCENARIO("Sums and products without upper limit are called lsum and lproduct") {
  auto sum = MakeOutput(wxS("<sm type=\"lsum\"><r><v>k</v><fnm>in</fnm><v>L</v></r>"
                            "<r><mn></mn></r><r><v>k</v></r></sm>"));
  const wxString text = sum->GetOutput()->ListToString();
  INFO(text);
  CHECK(text.StartsWith(wxS("lsum(")));
  auto prod = MakeOutput(wxS("<sm type=\"lprod\"><r><v>k</v><fnm>in</fnm><v>L</v></r>"
                             "<r><mn></mn></r><r><v>k</v></r></sm>"));
  const wxString prodText = prod->GetOutput()->ListToString();
  INFO(prodText);
  CHECK(prodText.StartsWith(wxS("lproduct(")));
}

namespace {
//! Lays output out for a window of this width while it exists
class CanvasWidth {
public:
  explicit CanvasWidth(int width) { g_cfg->SetCanvasSize(wxSize(width, 300)); }
  ~CanvasWidth() { g_cfg->SetCanvasSize(wxSize(400, 300)); }
  CanvasWidth(const CanvasWidth &) = delete;
  CanvasWidth &operator=(const CanvasWidth &) = delete;
};

//! Whether the window breaks the line right after a hidden multiplication sign
bool BreaksAfterHiddenSign(const Cell *output) {
  for (const Cell &cell : OnList(output))
    if (cell.IsHiddenMultSign() && cell.GetNext() && cell.GetNext()->BreakLineHere())
      return true;
  return false;
}

/*! The narrowest window that breaks this output's line right after a hidden
  multiplication sign, or 0 if no window does

  Where a line is broken depends on how wide the font's letters are, which
  differs between platforms: a test can't name such a width, only find it.
*/
int WidthBreakingAfterHiddenSign(const wxString &xml) {
  for (int width = 10; width <= 2000; width++) {
    const CanvasWidth canvas(width);
    auto output = MakeOutput(xml);
    if (BreaksAfterHiddenSign(output->GetOutput()))
      return width;
  }
  return 0;
}

//! a*b*c*... with n names of one letter each
wxString SingleLetterProduct(int n) {
  wxString xml;
  for (int i = 0; i < n; i++) {
    if (i > 0)
      xml += wxS("<h>*</h>");
    xml += wxS("<v>") + wxString(wxUniChar('a' + i % 26)) + wxS("</v>");
  }
  return xml;
}
} // namespace

SCENARIO("LaTeX separates names that a hidden multiplication sign separates") {
  // TeX sets a name of several letters as \mathrm{aa}, and puts no space
  // between it and the next name: "aa b" became "aab", which reads as a name
  // of its own. A thin space separates them; names of one letter each are a
  // product as they are. Until 2026-12 the check asked the length of the
  // multiplication sign's own text instead of the name before it, which ends
  // with a newline where the window breaks the line after it: the export got
  // the thin space only where the window was too narrow.
  REQUIRE(g_cfg->HidemultiplicationSign());
  // A line is at least 150 pixels wide, however narrow the window: aa*b
  // always fits, but a name this long gets broken after.
  const wxString name(wxS('a'), 24);
  const wxString longNameXML = wxS("<v>") + name + wxS("</v><h>*</h><v>b</v>");
  const wxString shortNamesXML = SingleLetterProduct(40);
  const int longNameBreaks = WidthBreakingAfterHiddenSign(longNameXML);
  const int shortNamesBreak = WidthBreakingAfterHiddenSign(shortNamesXML);
  // The case this is about: a line break after the sign
  REQUIRE(longNameBreaks > 0);
  REQUIRE(shortNamesBreak > 0);
  for (const int width : {3000, longNameBreaks, shortNamesBreak}) {
    const CanvasWidth canvas(width);
    INFO("window width " << width);
    auto longName = MakeOutput(longNameXML);
    auto shortNames = MakeOutput(shortNamesXML);
    if (width == 3000) {
      // And the one the bug hid in: no line break at all
      REQUIRE(!BreaksAfterHiddenSign(longName->GetOutput()));
      REQUIRE(!BreaksAfterHiddenSign(shortNames->GetOutput()));
    }
    const wxString longTeX = longName->GetOutput()->ListToTeX();
    INFO(longTeX.utf8_string());
    CHECK(longTeX.Contains(wxS("\\mathrm{") + name + wxS("}\\, b")));
    CHECK(!shortNames->GetOutput()->ListToTeX().Contains(wxS("\\,")));
  }
}

SCENARIO("A copied cell exports the same as the original") {
  const wxString xml = GENERATE(values<wxString>({
    limitXML, sumXML, plainSumXML, diffXML, intXML, chooseXML,
    wxString(wxS("<sm type=\"prod\" needsparen=\"false\"><r><v>k</v><fnm>=</fnm>"
                 "<n>1</n></r><r><v>n</v></r><r><v>k</v></r></sm>")),
    wxString(wxS("<mmultiscripts><r><v>a</v></r><r><v>i</v></r><none/>"
                 "<mprescripts/><r><v>j</v></r><none/></mmultiscripts>")),
    wxString(wxS("<i altCopy=\"a[1]\"><r><v>a</v></r><r><n>1</n></r></i>"))}));
  INFO(xml);
  auto group = MakeOutput(xml);
  const Cell *cell = group->GetOutput();
  auto copy = cell->CopyList(group.get(), cell);
  CHECK(copy->ListToXML() == cell->ListToXML());
  CHECK(copy->ListToString() == cell->ListToString());
  CHECK(copy->ListToMathML() == cell->ListToMathML());
  CHECK(copy->ListToOMML() == cell->ListToOMML());
  CHECK(copy->ListToTeX() == cell->ListToTeX());
}

SCENARIO("A copy keeps the cell's UUID and the attributes it doesn't know") {
  // A newer wxMaxima's attribute, and a UUID a link may name the cell by: the
  // table of contents moves cells by copying them, and cut and paste goes
  // through a copy, too.
  auto group = MakeOutput(wxS("<v uuid=\"0123-abcd\" fromTheFuture=\"yes\">x</v>"));
  group->SetUUID(wxS("4567-ef01"));
  const Cell *cell = group->GetOutput();
  REQUIRE(cell->GetUUID() == wxS("0123-abcd"));
  REQUIRE(cell->ToXML().Contains(wxS("fromTheFuture=\"yes\"")));

  auto copy = cell->CopyList(group.get(), cell);
  CHECK(copy->GetUUID() == wxS("0123-abcd"));
  CHECK(copy->ToXML() == cell->ToXML());

  auto groupCopy = group->CopyList();
  CHECK(groupCopy->GetUUID() == wxS("4567-ef01"));
  REQUIRE(groupCopy->GetOutput());
  CHECK(groupCopy->GetOutput()->GetUUID() == wxS("0123-abcd"));
  CHECK(groupCopy->ToXML() == group->ToXML());

  // The right-click menu's choice to hide a cell's tooltip markers, which
  // until 2026-12 a copy dropped
  group->SetSuppressTooltipMarker(true);
  REQUIRE(group->ToXML().Contains(wxS("hideToolTip=\"true\"")));
  CHECK(group->CopyList()->ToXML() == group->ToXML());
}

namespace {
//! The last cell the draw list of \p cell visits
Cell *LastDrawn(Cell *cell) {
  Cell *last = nullptr;
  for (Cell &tmp : OnDrawList(cell))
    last = &tmp;
  return last;
}
} // namespace

SCENARIO("Output that is broken into lines is copied once, as it is shown") {
  // (a+b)/c, which in its linear form needs parentheses around a+b. The
  // fraction starts a new line, as the second result of a cell would.
  auto group = MakeOutput(wxS("<v>x</v><f breakline=\"true\"><r><v>a</v>"
                              "<fnm>+</fnm><v>b</v></r><r><v>c</v></r></f>"));
  Cell *label = group->GetLabel();
  Cell *frac = group->GetOutput()->GetNext();
  REQUIRE(frac != nullptr);
  REQUIRE(frac->BreakUp());
  const wxString shown = label->ListToString();
  INFO(shown.utf8_string());
  REQUIRE(shown.EndsWith(wxS("x\n(a+b)/c")));

  THEN("a copy of the fraction keeps the parentheses") {
    CHECK(frac->CopyList(group.get(), frac)->ListToString() == wxS("(a+b)/c"));
  }
  THEN("all of it, copied as it is drawn, is copied once") {
    CHECK(WorksheetExport::CopySelection(label, LastDrawn(label), false)
          ->ListToString() == shown);
  }
  THEN("a selection that ends with the fraction includes all of it") {
    CHECK(WorksheetExport::CopySelection(label, frac, false)->ListToString() ==
          shown);
  }
  THEN("a selection that starts inside the fraction goes on after it") {
    Cell *numerator = frac->GetBrokenCell(0);
    REQUIRE(numerator != nullptr);
    CHECK(WorksheetExport::CopySelection(numerator, LastDrawn(label), false)
          ->ListToString() == wxS("(a+b)/c"));
  }
  THEN("without its label it is copied once and still starts a line") {
    CHECK(WorksheetExport::CopyOutput(label, false, false)->ListToString() ==
          wxS("x\n(a+b)/c"));
  }
}

SCENARIO("Every cell's Office maths and MathML is well-formed and complete") {
  WHEN("it is a limit") {
    auto group = MakeOutput(limitXML);
    const wxString omml = group->GetOutput()->ListToOMML();
    INFO(omml);
    CHECK(IsWellFormed(omml));
    CHECK(omml.Contains(wxS("lim</m:r>")));
  }
  WHEN("it is a sum whose summand needs parentheses") {
    auto group = MakeOutput(sumXML);
    const wxString omml = group->GetOutput()->ListToOMML();
    INFO(omml);
    CHECK(IsWellFormed(omml));
    CHECK(omml.Contains(wxS("<m:d>")));
    CHECK(group->GetOutput()->ListToMathML().Contains(wxS("<mo>(</mo>")));
  }
  WHEN("it is a sum whose summand needs none") {
    auto group = MakeOutput(plainSumXML);
    CHECK(!group->GetOutput()->ListToOMML().Contains(wxS("<m:d>")));
    CHECK(!group->GetOutput()->ListToMathML().Contains(wxS("<mo>(</mo>")));
  }
  WHEN("it is a binomial") {
    auto group = MakeOutput(chooseXML);
    const wxString omml = group->GetOutput()->ListToOMML();
    INFO(omml);
    CHECK(IsWellFormed(omml));
    CHECK(omml.Contains(wxS("noBar")));
    CHECK(group->GetOutput()->ListToMathML().Contains(wxS("<mo>(</mo>")));
  }
  WHEN("it is an operator XML has a meaning for") {
    auto group = MakeOutput(wxS("<v>a</v><fnm>&lt;</fnm><v>b</v>"));
    CHECK(IsWellFormed(group->GetOutput()->ListToOMML()));
  }
  WHEN("it is a box whose name contains two dashes") {
    auto group = MakeOutput(wxS("<hl boxname=\"a--b\"><r><v>x</v></r></hl>"));
    CHECK(IsWellFormed(group->GetOutput()->ListToMathML()));
  }
}

namespace {
//! Is there an <m:r> that contains another element? A run may only hold text.
bool HasElementInRun(const wxXmlNode *node) {
  for (; node; node = node->GetNext()) {
    if (node->GetType() != wxXML_ELEMENT_NODE)
      continue;
    if (node->GetName() == wxS("m:r"))
      for (const wxXmlNode *child = node->GetChildren(); child; child = child->GetNext())
        if (child->GetType() == wxXML_ELEMENT_NODE)
          return true;
    if (HasElementInRun(node->GetChildren()))
      return true;
  }
  return false;
}
} // namespace

SCENARIO("Office maths puts nothing but text into a run") {
  const wxString xml = GENERATE(values<wxString>({
    limitXML, sumXML, diffXML, intXML, chooseXML,
    wxString(wxS("<v>x</v><fnm>+</fnm><f><r><v>a</v><fnm>+</fnm><n>1</n></r>"
                 "<r><v>b</v></r></f>"))}));
  INFO(xml);
  auto group = MakeOutput(xml);
  const wxString omml = group->GetOutput()->ListToOMML();
  INFO(omml);
  wxStringInputStream in(wxS("<x xmlns:m=\"m\">") + omml + wxS("</x>"));
  wxXmlDocument doc;
  REQUIRE(doc.Load(in));
  CHECK(!HasElementInRun(doc.GetRoot()));
  // Nor does the RTF that is made from it
  const wxString rtf = group->GetOutput()->ListToRTF();
  INFO(rtf);
  CHECK(!rtf.Contains(wxS("{\\mr{")));
}

SCENARIO("A matrix is exported with the brackets it is shown with") {
  auto xml = [](const wxString &attributes) {
    return wxS("<tb") + attributes +
      wxS("><mtr><mtd><n>1</n></mtd><mtd><n>2</n></mtd></mtr></tb>");
  };
  auto tex = [&xml](const wxString &attributes) {
    return MakeOutput(xml(attributes))->GetOutput()->ListToTeX();
  };
  CHECK(tex(wxS(" roundedParens=\"true\"")).Contains(wxS("\\begin{pmatrix}")));
  CHECK(tex(wxS(" bracketParens=\"true\"")).Contains(wxS("\\begin{bmatrix}")));
  CHECK(tex(wxS(" straightParens=\"true\"")).Contains(wxS("\\begin{vmatrix}")));
  CHECK(tex(wxS(" angledParens=\"true\"")).Contains(wxS("\\left\\langle")));
  CHECK(tex(wxS(" noneParens=\"true\"")).Contains(wxS("\\begin{matrix}")));
  const wxString table =
    MakeOutput(xml(wxS(" special=\"true\"")))->GetOutput()->ListToOMML();
  INFO(table);
  CHECK(IsWellFormed(table));
  CHECK(!table.Contains(wxS("<m:d>")));
}

SCENARIO("d/dx is exported with a partial d if the user prefers that") {
  auto group = MakeOutput(diffXML);
  CHECK(group->GetOutput()->ListToTeX().Contains(wxS("\\mathrm{d}")));
  const bool partial = g_cfg->UsePartialForDiff();
  g_cfg->UsePartialForDiff(true);
  const wxString tex = group->GetOutput()->ListToTeX();
  g_cfg->UsePartialForDiff(partial);
  INFO(tex);
  CHECK(tex.Contains(wxS("\\partial")));
  CHECK(!tex.Contains(wxS("\\mathrm{d}")));
}

SCENARIO("Copying a function with a text of its own for Octave ends") {
  auto group = MakeOutput(wxS("<fn altCopy=\"foo(x)\"><r><fnm>foo</fnm></r>"
                              "<r><p><v>x</v></p></r></fn>"));
  CHECK(group->GetOutput()->ListToMatlab() == wxS("foo(x)"));
}

SCENARIO("Whole cells copied for Octave give their output and text as comments") {
  auto text = std::make_unique<GroupCell>(g_cfg, GC_TYPE_TEXT, wxS("The integral:"));
  auto code = MakeOutput(intXML);
  const GroupCell *last = code.get();
  CellList::SetNext(text.get(), std::move(code));
  const wxString matlab = WorksheetExport::CellsToMatlab(text.get(), last);
  INFO(matlab);
  // It used to be empty: GroupCell has no ToMatlab()
  CHECK(matlab.StartsWith(wxS("% The integral:\n(%o1)\t")));
  CHECK(matlab.Contains(wxS("integrate(")));
}

SCENARIO("A limit copied for Octave is the command it is broken into lines as") {
  // It used to be limit(1/x,x->0), which neither Octave nor Maxima reads
  auto group = MakeOutput(limitXML);
  Cell *cell = group->GetOutput();
  REQUIRE(cell != nullptr);
  CHECK(cell->ListToMatlab() == wxS("limit(1/x,x,0)"));
  auto inf = MakeOutput(wxS("<lm><fnm>lim</fnm><mrow><mi>x</mi><mo>-></mo>"
                            "<mi>inf</mi></mrow><mrow><mi>f</mi></mrow></lm>"));
  CHECK(inf->GetOutput()->ListToMatlab() == wxS("limit(f,x,Inf)"));
}

namespace {
//! The XML of a sum of \p terms terms a1+a2+...
wxString LongSum(int terms) {
  wxString sum;
  for (int i = 1; i <= terms; i++) {
    if (i > 1)
      sum += wxS("<mo>+</mo>");
    sum += wxString::Format(wxS("<v>a%i</v>"), i);
  }
  return sum;
}

//! The text a sum of \p terms terms a1+a2+... is
wxString LongSumText(int terms) {
  wxString sum;
  for (int i = 1; i <= terms; i++) {
    if (i > 1)
      sum += wxS("+");
    sum += wxString::Format(wxS("a%i"), i);
  }
  return sum;
}

/*! An output of two lines: a sum too long for the window, and b

  The window is 400 pixels wide, so the sum is wrapped into several lines.
*/
std::unique_ptr<GroupCell> TwoOutputLines() {
  auto group = MakeOutput(LongSum(40));
  MathParser parser(g_cfg);
  parser.SetGroup(group.get());
  group->AppendOutput(parser.ParseLine(wxS("<mth><lbl>(%o2) </lbl><v>b</v></mth>")));
  group->Recalculate();
  int softBreaks = 0;
  for (const Cell &cell : OnDrawList(group->GetLabel()))
    if (cell.BreakLineHere() && !cell.HasHardLineBreak())
      softBreaks++;
  REQUIRE(softBreaks > 1);
  return group;
}
} // namespace

SCENARIO("Output copied for Octave wraps a long line with ...") {
  // A newline the window put in ended the Octave/Matlab statement there,
  // and the next line, "+a26+...", was then computed on its own. Between
  // two lines of output there was an empty line.
  auto group = TwoOutputLines();
  const wxString expected = wxS("(%o1)\t") + LongSumText(40) + wxS("\n(%o2)\tb");
  const auto check = [&expected](wxString matlab) {
    INFO(matlab);
    CHECK(!matlab.Contains(wxS("\n\n")));
    // Every newline but the one before (%o2) continues a line
    CHECK(matlab.Replace(wxS(" ...\n"), wxEmptyString) > 1);
    CHECK(matlab == expected);
  };
  WHEN("the output is copied") {
    check(WorksheetExport::CellsToMatlab(group->GetLabel(), nullptr));
  }
  WHEN("the list is converted") {
    check(group->GetLabel()->ListToMatlab());
  }
  WHEN("the output is written to a file, from a copy that isn't laid out") {
    auto copy = WorksheetExport::CopyOutput(group->GetLabel(), true, true);
    const wxString matlab = WorksheetExport::CellsToMatlab(copy.get(), nullptr);
    INFO(matlab);
    CHECK(matlab == expected);
  }
}

SCENARIO("Output copied as text has all of what is broken into lines") {
  WHEN("a fraction is broken into lines") {
    // Copy as plain text copied "(%o1) +d": a fraction that is shown as the
    // cells it is broken into has no text of its own.
    auto group = MakeOutput(wxS("<f><r>") + LongSum(30) +
                            wxS("</r><r><v>c</v></r></f><mo>+</mo><v>d</v>"));
    bool broken = false;
    for (const Cell &cell : OnDrawList(group->GetLabel()))
      broken = broken || cell.IsBrokenIntoLines();
    REQUIRE(broken);
    const wxString expected =
      wxS("(%o1)\t(") + LongSumText(30) + wxS(")/c+d");
    THEN("the text is all of it") {
      wxString text = WorksheetExport::CellsToText(group->GetLabel(), nullptr);
      INFO(text);
      text.Replace(wxS("\n"), wxEmptyString);
      CHECK(text == expected);
    }
    THEN("the text written to a file is all of it, too") {
      auto copy = WorksheetExport::CopyOutput(group->GetLabel(), true, true);
      wxString text = WorksheetExport::CellsToText(copy.get(), nullptr);
      INFO(text);
      text.Replace(wxS("\n"), wxEmptyString);
      CHECK(text == expected);
    }
    THEN("a selection that ends inside the fraction ends there") {
      const Cell *a9 = nullptr;
      for (const Cell &cell : OnDrawList(group->GetLabel()))
        if (cell.ToString().Trim() == wxS("a9"))
          a9 = &cell;
      REQUIRE(a9 != nullptr);
      wxString text = WorksheetExport::CellsToText(group->GetLabel(), a9);
      text.Replace(wxS("\n"), wxEmptyString);
      CHECK(text == wxS("(%o1)\t(") + LongSumText(9));
    }
  }
  WHEN("an output has two lines") {
    auto group = TwoOutputLines();
    const wxString text = WorksheetExport::CellsToText(group->GetLabel(), nullptr);
    INFO(text);
    THEN("no empty line separates them") {
      CHECK(!text.Contains(wxS("\n\n")));
      CHECK(text.Contains(wxS("\n(%o2)\tb")));
    }
  }
}

SCENARIO("Output copied for FriCAS leaves out the label and is FriCAS code") {
  struct Sample { wxString xml; wxString fricas; };
  const Sample sample = GENERATE(
    Sample{intXML, wxS("integrate(f, x = 0..1)")},
    Sample{sumXML, wxS("sum(k+1, k = 1..n)")},
    Sample{limitXML, wxS("limit(1/x, x = 0)")},
    Sample{diffXML, wxS("D(f, x)")},
    Sample{wxS("<v>inf</v>"), wxS("%plusInfinity")},
    Sample{wxS("<tb><mtr><mtd><n>1</n></mtd><mtd><n>2</n></mtd></mtr>"
               "<mtr><mtd><n>3</n></mtd><mtd><n>4</n></mtd></mtr></tb>"),
           wxS("matrix([[1, 2], [3, 4]])")});
  auto group = MakeOutput(sample.xml);
  // From the label on, as a selection of the whole output would be
  const wxString fricas = WorksheetExport::CellsToFriCAS(group->GetLabel(), nullptr);
  INFO(fricas);
  CHECK(fricas == sample.fricas);
}

SCENARIO("Whole cells copied for FriCAS: input, output and text as comments") {
  auto text = std::make_unique<GroupCell>(g_cfg, GC_TYPE_TEXT, wxS("The area:\nof a circle"));
  auto code = MakeOutput(intXML);
  code->GetEditable()->SetValue(wxS("a:integrate(f,x,0,1)$"));
  const GroupCell *last = code.get();
  CellList::SetNext(text.get(), std::move(code));
  const wxString fricas = WorksheetExport::CellsToFriCAS(text.get(), last);
  INFO(fricas);
  CHECK(fricas == wxS("-- The area:\n-- of a circle\na := integrate(f, x = 0..1);\n"
                      "integrate(f, x = 0..1)"));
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
