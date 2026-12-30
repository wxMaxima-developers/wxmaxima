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
  Checks the page breaking printing and the PDF export share
  (wxm::BreakIntoPages()), and that printing (Printout) uses it: pages
  start only between lines, a page break cell starts a new page, a heading
  stays with what follows it, and what follows a page break cell is printed
  at all. And how a matrix shown in full that doesn't fit the page is laid
  out for paper (MatrCell, "On paper"): shrunk, split into blocks of
  columns, or continued on the next page between two rows.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/dcsvg.h>
#include <wx/file.h>
#include <wx/fileconf.h>
#include <wx/frame.h>
#include <wx/filename.h>
#include <wx/image.h>
#include <wx/log.h>
#include <wx/mstream.h>
#include <wx/regex.h>
#include <wx/xml/xml.h>

#include "Configuration.h"
#include "MathParser.h"
#include "cells/CellList.h"
#include "cells/GroupCell.h"
#include "cells/MatrCell.h"
#include "cells/ImgCell.h"
#include "graphical_io/PageBreaks.h"
#include "graphical_io/PageSettings.h"
#include "graphical_io/Printout.h"
#include "worksheet/Worksheet.h"

#include <algorithm>
#include <cmath>
#include <optional>
#include <vector>

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;
//! The cells need a worksheet to exist in (for their cell pointers)
Worksheet *g_ws = nullptr;
wxFrame *g_frame = nullptr;

//! A worksheet made from the cells' XML
std::unique_ptr<GroupCell> ParseCells(const wxString &cells) {
  const wxString xml = wxS("<wxMaximaDocument version=\"1.5\" zoom=\"100\">\n") +
    cells + wxS("</wxMaximaDocument>\n");
  const wxScopedCharBuffer utf8 = xml.utf8_str();
  wxMemoryInputStream in(utf8.data(), utf8.length());
  wxXmlDocument doc;
  REQUIRE(doc.Load(in));
  MathParser mp(g_cfg);
  std::unique_ptr<GroupCell> tree = mp.CreateTreeFromXMLNode(doc.GetRoot());
  REQUIRE(tree != nullptr);
  return tree;
}

wxString TextGroup(const wxString &type, const wxString &text) {
  return wxS("<cell type=\"") + type + wxS("\"><editor type=\"") + type +
    wxS("\"><line>") + text + wxS("</line></editor></cell>\n");
}

wxString PageBreak() { return wxS("<cell type=\"pagebreak\"></cell>\n"); }

//! Lays a worksheet out as one endless scroll, the way printing does
void Layout(GroupCell *tree) {
  g_cfg->SetRecalcContext(*g_dc);
  g_cfg->LineWidth_em(10000);
  tree->ResetSize();
  for (int pass = 0; pass < 2; pass++) {
    g_cfg->RecalculateForce();
    for (GroupCell &group : OnList(tree))
      group.Recalculate();
  }
  tree->UpdateYPositionList();
}

std::vector<const GroupCell *> Groups(const GroupCell *tree) {
  std::vector<const GroupCell *> groups;
  for (const GroupCell &group : OnList(tree))
    groups.push_back(&group);
  return groups;
}

//! Does the image have anything but white on it?
bool HasInk(const wxImage &image) {
  const unsigned char *data = image.GetData();
  const std::size_t size = static_cast<std::size_t>(image.GetWidth()) *
    static_cast<std::size_t>(image.GetHeight()) * 3;
  return std::any_of(data, data + size, [](unsigned char c) { return c < 200; });
}

//! A rows x cols matrix shown in full, as wx_matrix(..., oversized=full) sends it
wxString FullMatrixXml(std::size_t rows, std::size_t cols) {
  wxString xml = wxS("<mth><lbl altCopy=\"%o1\">(%o1) </lbl>"
                     "<tb roundedParens=\"true\" oversized=\"full\">");
  for (std::size_t r = 0; r < rows; r++) {
    xml += wxS("<mtr>");
    for (std::size_t c = 0; c < cols; c++)
      xml += wxString::Format(wxS("<mtd><mn>%lu</mn></mtd>"),
                              static_cast<unsigned long>(r * 100 + c));
    xml += wxS("</mtr>");
  }
  return xml + wxS("</tb></mth>");
}

//! A code cell whose output is this XML
std::unique_ptr<GroupCell> GroupWithOutput(const wxString &xml) {
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("m;"));
  MathParser parser(g_cfg);
  auto output = parser.ParseLine(xml);
  REQUIRE(output != nullptr);
  group->AppendOutput(std::move(output));
  return group;
}

MatrCell *TheMatrix(GroupCell *group) {
  for (Cell &cell : OnDrawList(group->GetOutput()))
    if (auto *matr = dynamic_cast<MatrCell *>(&cell))
      return matr;
  FAIL("The output holds no matrix");
  return nullptr;
}

/*! Lays the worksheet out as Printout does, for a page of this size

  The shared configuration is back to the screen's afterwards.
*/
class OnPaper {
public:
  explicit OnPaper(wxSize page) : m_printing(g_cfg), m_oldCanvas(g_cfg->GetCanvasSize()) {
    g_cfg->SetCanvasSize(page);
  }
  ~OnPaper() { g_cfg->SetCanvasSize(m_oldCanvas); }
private:
  Printing m_printing;
  wxSize m_oldCanvas;
};
} // namespace

SCENARIO("A worksheet that fits onto one page is one page") {
  auto tree = ParseCells(TextGroup(wxS("text"), wxS("One")) +
                         TextGroup(wxS("text"), wxS("Two")));
  Layout(tree.get());
  const auto pages = wxm::BreakIntoPages(tree.get(), 100000);
  REQUIRE(pages.size() == 1);
  CHECK(pages.front() <= tree->GetRect().GetTop());
}

SCENARIO("An empty worksheet has no pages") {
  CHECK(wxm::BreakIntoPages(nullptr, 1000).empty());
}

SCENARIO("A page break cell starts a new page") {
  auto tree = ParseCells(TextGroup(wxS("text"), wxS("Before")) + PageBreak() +
                         TextGroup(wxS("text"), wxS("After")));
  Layout(tree.get());
  const auto groups = Groups(tree.get());
  REQUIRE(groups.size() == 3);
  const auto pages = wxm::BreakIntoPages(tree.get(), 100000);
  REQUIRE(pages.size() == 2);
  CHECK(pages.at(1) == groups.at(2)->GetRect().GetTop());
}

SCENARIO("A page break marked as hidden doesn't crash wxMaxima") {
  // A page break has no editor, and hiding a group touched its editor: a
  // file in which a page break said hide="true" crashed wxMaxima as soon as
  // it was opened.
  GIVEN("a worksheet file with a page break marked as hidden") {
    auto tree = ParseCells(TextGroup(wxS("text"), wxS("Before")) +
                           wxS("<cell type=\"pagebreak\" hide=\"true\"></cell>\n") +
                           TextGroup(wxS("text"), wxS("After")));
    THEN("it is opened, with its page break shown") {
      const auto groups = Groups(tree.get());
      REQUIRE(groups.size() == 3);
      CHECK(groups.at(1)->GetGroupType() == GC_TYPE_PAGEBREAK);
      CHECK(!groups.at(1)->IsHidden());
    }
  }
  GIVEN("a page break") {
    GroupCell pageBreak(g_cfg, GC_TYPE_PAGEBREAK);
    WHEN("it is told to hide, as a click on a cell's bracket does") {
      pageBreak.SwitchHide();
      THEN("it stays shown: it has nothing to hide") {
        CHECK(!pageBreak.IsHidden());
      }
    }
  }
}

SCENARIO("Pages start between groups and are no taller than the paper") {
  wxString cells;
  for (int i = 0; i < 40; i++)
    cells += TextGroup(wxS("text"), wxString::Format(wxS("Paragraph %i"), i));
  auto tree = ParseCells(cells);
  Layout(tree.get());
  const auto groups = Groups(tree.get());
  const wxCoord pageHeight = 5 * (groups.at(1)->GetRect().GetTop() -
                                  groups.at(0)->GetRect().GetTop());
  const auto pages = wxm::BreakIntoPages(tree.get(), pageHeight);
  CHECK(pages.size() > 5);
  for (std::size_t i = 1; i < pages.size(); i++) {
    // Each page starts at the top of a group, so no line is cut in two ...
    CHECK(std::any_of(groups.begin(), groups.end(), [&](const GroupCell *g) {
      return g->GetRect().GetTop() == pages.at(i);
    }));
    // ... and every group on it ends on it.
    for (const GroupCell *group : groups) {
      const wxRect rect = group->GetRect();
      if ((rect.GetTop() >= pages.at(i - 1)) && (rect.GetTop() < pages.at(i)))
        CHECK(rect.GetBottom() - pages.at(i - 1) <= pageHeight);
    }
  }
}

SCENARIO("A heading is not left alone at the bottom of a page") {
  auto tree = ParseCells(TextGroup(wxS("text"), wxS("First")) +
                         TextGroup(wxS("section"), wxS("Heading")) +
                         TextGroup(wxS("text"), wxS("Below the heading")));
  Layout(tree.get());
  const auto groups = Groups(tree.get());
  REQUIRE(groups.size() == 3);
  // Room for the first paragraph and the heading, but not for what follows.
  const auto first = wxm::BreakIntoPages(tree.get(), 100000);
  const wxCoord pageHeight = groups.at(1)->GetRect().GetBottom() - first.front() + 1;
  REQUIRE(groups.at(2)->GetRect().GetBottom() - first.front() > pageHeight);
  const auto pages = wxm::BreakIntoPages(tree.get(), pageHeight);
  REQUIRE(pages.size() == 2);
  CHECK(pages.at(1) == groups.at(1)->GetRect().GetTop());
}

SCENARIO("Printing prints what follows a page break") {
  // Printing used to stop drawing a page at a page break cell without
  // starting a new page there, unless the page was full anyway: what
  // followed the page break was never printed.
  auto tree = ParseCells(TextGroup(wxS("text"), wxS("Before")) + PageBreak() +
                         TextGroup(wxS("text"), wxS("After")));
  Printout printout(wxS("test"), tree.get(), 1.0);
  wxBitmap paper(600, 800);
  wxMemoryDC dc(paper);
  printout.SetDC(&dc);
  printout.SetPageSizePixels(600, 800);
  printout.OnPreparePrinting();
  int minPage = 0, maxPage = 0, fromPage = 0, toPage = 0;
  printout.GetPageInfo(&minPage, &maxPage, &fromPage, &toPage);
  REQUIRE(maxPage == 2);
  CHECK(printout.HasPage(2));
  CHECK(!printout.HasPage(3));
  for (int page = 1; page <= maxPage; page++) {
    CHECK(printout.OnPrintPage(page));
    dc.SelectObject(wxNullBitmap);
    CHECK(HasInk(paper.ConvertToImage()));
    dc.SelectObject(paper);
  }
}

SCENARIO("A matrix taller than a page is continued between its rows") {
  const wxSize page(800, 300);
  OnPaper paper(page);
  auto group = GroupWithOutput(FullMatrixXml(40, 3));
  Layout(group.get());
  MatrCell *matr = TheMatrix(group.get());
  REQUIRE(matr->GetHeight() > page.y);

  THEN("it is laid out for paper, but not shrunk or split") {
    CHECK(matr->GetPaperColumnBlocks() == 1);
    CHECK(matr->GetPaperScale() == 1);
    CHECK(matr->GetPaperBlockCaption(0).IsEmpty());
  }
  THEN("it lines up with its label by its first row, not by its middle") {
    CHECK(matr->GetCenter() < matr->GetHeight() / 10);
    REQUIRE(group->GetLabel() != nullptr);
    CHECK(!matr->BreakLineHere());
    CHECK(group->GetLabel()->GetCurrentPoint().y ==
          matr->GetInnerCell(0, 0)->GetCurrentPoint().y);
  }
  THEN("a page may start between any two of its rows") {
    const auto candidates = matr->PageBreakCandidates();
    CHECK(candidates.size() == 39);
    CHECK(std::is_sorted(candidates.begin(), candidates.end()));
  }
  THEN("its pages start between rows, and none is taller than the paper") {
    const auto candidates = matr->PageBreakCandidates();
    const auto pages = wxm::BreakIntoPages(group.get(), page.y);
    REQUIRE(pages.size() > 2);
    for (std::size_t i = 1; i < pages.size(); i++) {
      CHECK(std::find(candidates.begin(), candidates.end(), pages.at(i)) !=
            candidates.end());
      CHECK(pages.at(i) - pages.at(i - 1) <= page.y);
    }
    CHECK(matr->GetRect().GetBottom() - pages.back() <= page.y);
    // The matrix starts on the page its group starts on: the page is
    // filled rather than left empty below the input.
    CHECK(pages.at(1) > matr->GetRect().GetTop());
  }
}

SCENARIO("A matrix that fits a fresh page is moved there whole") {
  // Only a matrix that can't fit any page is cut.
  const wxSize page(800, 600);
  OnPaper paper(page);
  wxString cells;
  for (int i = 0; i < 15; i++)
    cells += TextGroup(wxS("text"), wxString::Format(wxS("Paragraph %i"), i));
  auto tree = ParseCells(cells);
  auto matrixGroup = GroupWithOutput(FullMatrixXml(8, 3));
  MatrCell *matr = TheMatrix(matrixGroup.get());
  CellList::AppendCell(tree.get(), std::move(matrixGroup));
  Layout(tree.get());
  CHECK(matr->GetPaperColumnBlocks() == 0);
  CHECK(matr->PageBreakCandidates().empty());
  const auto pages = wxm::BreakIntoPages(tree.get(), page.y);
  for (const wxCoord start : pages)
    CHECK(!((start > matr->GetRect().GetTop()) && (start <= matr->GetRect().GetBottom())));
}

SCENARIO("A matrix a bit too wide for the page is shrunk to fit it") {
  // First find out how wide the matrix is at full size.
  wxCoord fullWidth = 0;
  {
    OnPaper paper(wxSize(100000, 100000));
    auto group = GroupWithOutput(FullMatrixXml(3, 12));
    Layout(group.get());
    fullWidth = TheMatrix(group.get())->GetWidth();
  }
  // A page on which it needs to shrink to about 3/4 of its size.
  // (The indentation, the label column and the margins take about 130 of
  // the page.)
  const wxSize page(fullWidth * 3 / 4 + 125, 600);
  OnPaper paper(page);
  auto group = GroupWithOutput(FullMatrixXml(3, 12));
  Layout(group.get());
  MatrCell *matr = TheMatrix(group.get());
  INFO("scale " << matr->GetPaperScale() << ", page width " << page.x);
  CHECK(matr->GetPaperScale() < 0.95);
  CHECK(matr->GetPaperScale() >= MatrCell::MinPaperScale);
  CHECK(matr->GetWidth() < fullWidth);
  CHECK(group->GetOutputRect().GetRight() <= page.x);
  // It stays on its label's line.
  CHECK(!matr->BreakLineHere());
  // It isn't split, and it is short enough not to need pages of its own.
  CHECK(matr->GetPaperColumnBlocks() == 0);
  CHECK(matr->ElidedColumns() == 0);
}

SCENARIO("A table with long strings is wrapped to the page, not shrunk or split") {
  const wxSize page(600, 100000);
  OnPaper paper(page);
  const wxString comment =
    wxS("A long comment that is much wider than the page it is printed on, "
        "so it has to be wrapped onto several lines to fit");
  wxString xml = wxS("<mth><lbl altCopy=\"%o1\">(%o1) </lbl>"
                     "<tb roundedParens=\"true\" oversized=\"full\">");
  for (int row = 0; row < 3; row++)
    xml += wxString::Format(wxS("<mtr><mtd><mn>%i</mn></mtd><mtd><st>"), row) +
      comment + wxS("</st></mtd></mtr>");
  xml += wxS("</tb></mth>");
  auto group = GroupWithOutput(xml);
  Layout(group.get());
  MatrCell *matr = TheMatrix(group.get());
  CHECK(matr->WrappedLineCount(0, 1) > 1);
  CHECK(matr->GetPaperScale() == 1);
  CHECK(matr->GetPaperColumnBlocks() <= 1);
  CHECK(group->GetOutputRect().GetRight() <= page.x);
}

SCENARIO("A matrix far too wide for the page is split into blocks of columns") {
  const wxSize page(600, 100000);
  OnPaper paper(page);
  const std::size_t cols = 60;
  auto group = GroupWithOutput(FullMatrixXml(3, cols));
  Layout(group.get());
  MatrCell *matr = TheMatrix(group.get());
  const std::size_t blocks = matr->GetPaperColumnBlocks();

  THEN("it is split, at full size, and fits the page") {
    CHECK(blocks > 2);
    CHECK(matr->GetPaperScale() == 1);
    CHECK(group->GetOutputRect().GetRight() <= page.x);
    CHECK(matr->ElidedColumns() == 0);
  }
  THEN("each block is headed by its columns, and together they are all of them") {
    unsigned long next = 1;
    for (std::size_t k = 0; k < blocks; k++) {
      unsigned long first = 0, last = 0;
      const wxString caption = matr->GetPaperBlockCaption(k);
      REQUIRE(caption.StartsWith(wxS("Columns ")));
      CHECK(caption.AfterFirst(wxS(' ')).BeforeFirst(wxS(' ')).ToULong(&first));
      CHECK(caption.AfterLast(wxS(' ')).ToULong(&last));
      CHECK(first == next);
      CHECK(last >= first);
      next = last + 1;
    }
    CHECK(next == cols + 1);
  }
  THEN("a page may start before each block but the first, and between rows") {
    CHECK(matr->PageBreakCandidates().size() == blocks - 1 + blocks * 2);
  }
  THEN("it lines up with its label by its first row") {
    REQUIRE(group->GetLabel() != nullptr);
    CHECK(!matr->BreakLineHere());
    CHECK(group->GetLabel()->GetCurrentPoint().y ==
          matr->GetInnerCell(0, 0)->GetCurrentPoint().y);
  }
  THEN("the matrix still exports whole") {
    for (const wxString entry : {wxS("0"), wxS("59"), wxS("259")})
      CHECK(matr->ToString().Contains(entry));
  }
}

SCENARIO("A block of columns is printed on one page with its heading") {
  // A page that holds about one block: each block starts a page, heading
  // and all.
  OnPaper probe(wxSize(600, 100000));
  auto group = GroupWithOutput(FullMatrixXml(3, 60));
  Layout(group.get());
  MatrCell *matr = TheMatrix(group.get());
  const std::size_t blocks = matr->GetPaperColumnBlocks();
  REQUIRE(blocks > 2);
  const wxCoord blockHeight = matr->GetHeight() / static_cast<wxCoord>(blocks);
  const auto candidates = matr->PageBreakCandidates();
  const auto pages = wxm::BreakIntoPages(group.get(), blockHeight + blockHeight / 4);
  CHECK(pages.size() >= blocks);
  for (std::size_t i = 1; i < pages.size(); i++)
    CHECK(std::find(candidates.begin(), candidates.end(), pages.at(i)) !=
          candidates.end());
}

SCENARIO("Paper doesn't change how a matrix is shown on screen or elided") {
  GIVEN("the screen") {
    g_cfg->SetCanvasSize(wxSize(600, 300));
    auto group = GroupWithOutput(FullMatrixXml(40, 60));
    Layout(group.get());
    MatrCell *matr = TheMatrix(group.get());
    THEN("a matrix shown in full is shown whole, as before") {
      CHECK(matr->GetPaperColumnBlocks() == 0);
      CHECK(matr->GetPaperScale() == 1);
      CHECK(matr->GetWidth() > 600);
      CHECK(matr->PageBreakCandidates().empty());
    }
    g_cfg->SetCanvasSize(wxSize(800, 600));
  }
  GIVEN("paper and a matrix that asked to be elided") {
    OnPaper paper(wxSize(600, 300));
    wxString xml = FullMatrixXml(40, 60);
    xml.Replace(wxS("oversized=\"full\""), wxS("oversized=\"elide\""));
    auto group = GroupWithOutput(xml);
    Layout(group.get());
    MatrCell *matr = TheMatrix(group.get());
    THEN("it is elided, as before") {
      CHECK(matr->ElidedColumns() > 0);
      CHECK(matr->ElidedRows() > 0);
      CHECK(matr->GetPaperColumnBlocks() == 0);
      CHECK(matr->PageBreakCandidates().empty());
    }
  }
}

SCENARIO("Printing a matrix taller than a page prints every page of it") {
  auto group = GroupWithOutput(FullMatrixXml(80, 3));
  Printout printout(wxS("test"), group.get(), 1.0);
  wxBitmap paper(600, 400);
  wxMemoryDC dc(paper);
  printout.SetDC(&dc);
  printout.SetPageSizePixels(600, 400);
  printout.OnPreparePrinting();
  int minPage = 0, maxPage = 0, fromPage = 0, toPage = 0;
  printout.GetPageInfo(&minPage, &maxPage, &fromPage, &toPage);
  CHECK(maxPage > 2);
  for (int pageNum = 1; pageNum <= maxPage; pageNum++) {
    CHECK(printout.OnPrintPage(pageNum));
    dc.SelectObject(wxNullBitmap);
    CHECK(HasInk(paper.ConvertToImage()));
    dc.SelectObject(paper);
  }
}

SCENARIO("Page settings know their paper's size") {
  wxm::PageSettings page;
  page.paper = wxPAPER_A4;
  page.marginLeft = page.marginRight = 10;
  page.marginTop = page.marginBottom = 20;
  THEN("A4 portrait is 210 x 297 mm, landscape the other way round") {
    CHECK(page.PaperSizeMm().x == Approx(210));
    CHECK(page.PaperSizeMm().y == Approx(297));
    page.orientation = wxLANDSCAPE;
    CHECK(page.PaperSizeMm().x == Approx(297));
    CHECK(page.PaperSizeMm().y == Approx(210));
  }
  THEN("The printable part is what the margins leave") {
    CHECK(page.PrintableSizeMm().x == Approx(190));
    CHECK(page.PrintableSizeMm().y == Approx(257));
  }
  THEN("In the worksheet's 96 dpi pixels a bigger scale leaves less room") {
    CHECK(page.PrintableSizeAt96Dpi().x == Approx(190 / 25.4 * 96));
    page.scale = 2;
    CHECK(page.PrintableSizeAt96Dpi().x == Approx(190 / 25.4 * 96 / 2));
  }
  THEN("Margins wider than the paper still leave something to print on") {
    page.marginLeft = page.marginRight = 200;
    CHECK(page.PrintableSizeMm().x >= 10);
  }
}

SCENARIO("A document's page settings survive being saved in a .wxmx") {
  // What WXMXformat.cpp writes into the root element and MaximaFileIO reads
  const auto root = [](const wxString &attributes) {
    const wxString xml = wxS("<wxMaximaDocument version=\"1.5\" zoom=\"100\"") +
      attributes + wxS("></wxMaximaDocument>");
    const wxScopedCharBuffer utf8 = xml.utf8_str();
    wxMemoryInputStream in(utf8.data(), utf8.length());
    auto doc = std::make_unique<wxXmlDocument>();
    REQUIRE(doc->Load(in));
    return doc;
  };
  GIVEN("Settings that differ from the default in every value") {
    wxm::PageSettings page;
    page.paper = wxPAPER_LETTER;
    page.orientation = wxLANDSCAPE;
    page.marginTop = 12.5;
    page.marginBottom = 13;
    page.marginLeft = 14;
    page.marginRight = 15;
    page.scale = 0.8;
    page.layoutDpi = 1200;
    const auto doc = root(page.ToXMLAttributes());
    const std::optional<wxm::PageSettings> loaded = wxm::PageSettings::FromXML(doc->GetRoot());
    THEN("They are read back unchanged") {
      REQUIRE(loaded);
      CHECK(*loaded == page);
    }
  }
  GIVEN("A document saved without page settings of its own") {
    const auto doc = root(wxEmptyString);
    THEN("It uses the default ones") {
      CHECK(!wxm::PageSettings::FromXML(doc->GetRoot()));
    }
  }
  GIVEN("Page settings nothing could be printed with") {
    const auto doc = root(wxS(" page_paper=\"99999\" page_orientation=\"sideways\""
                              " page_margin_top=\"-5\" page_margin_left=\"1e9\""
                              " page_margin_right=\"nan\" page_scale=\"0\""
                              " page_layout_dpi=\"3\""));
    const std::optional<wxm::PageSettings> loaded = wxm::PageSettings::FromXML(doc->GetRoot());
    THEN("They are made sensible") {
      REQUIRE(loaded);
      CHECK(loaded->paper == wxPAPER_A4);
      CHECK(loaded->orientation == wxPORTRAIT);
      CHECK(loaded->marginTop == 0);
      CHECK(loaded->marginLeft == 100);
      CHECK(loaded->marginRight == 0);
      CHECK(loaded->scale == Approx(0.1));
      CHECK(loaded->layoutDpi == 72);
    }
  }
  GIVEN("Paper numbers and orientations no wxWidgets paper has") {
    THEN("They become no paper, which Sanitize() makes A4, and portrait") {
      // Not cast to the enum: it can't hold these numbers.
      CHECK(wxm::PageSettings::PaperFromNumber(99999) == wxPAPER_NONE);
      CHECK(wxm::PageSettings::PaperFromNumber(-1) == wxPAPER_NONE);
      CHECK(wxm::PageSettings::PaperFromNumber(wxPAPER_A5) == wxPAPER_A5);
      CHECK(wxm::PageSettings::PaperFromNumber(wxPAPER_A1) == wxPAPER_A1);
      CHECK(wxm::PageSettings::OrientationFromNumber(wxLANDSCAPE) == wxLANDSCAPE);
      CHECK(wxm::PageSettings::OrientationFromNumber(7) == wxPORTRAIT);
    }
  }
  GIVEN("A document saved before the layout resolution was a page setting") {
    const auto doc = root(wxS(" page_paper=\"9\""));
    THEN("Its text is measured for 600 dpi") {
      const std::optional<wxm::PageSettings> loaded = wxm::PageSettings::FromXML(doc->GetRoot());
      REQUIRE(loaded);
      CHECK(loaded->layoutDpi == 600);
    }
  }
}

SCENARIO("A document's own page settings win over the default ones") {
  const wxm::PageSettings defaults = g_cfg->DefaultPageSettings();
  wxm::PageSettings own;
  own.paper = wxPAPER_A5;
  WHEN("the document has none") {
    g_cfg->DocumentPageSettings(std::nullopt);
    THEN("the default ones are used") { CHECK(g_cfg->PageSettingsInUse() == defaults); }
  }
  WHEN("the document has some") {
    g_cfg->DocumentPageSettings(own);
    THEN("they are used") { CHECK(g_cfg->PageSettingsInUse() == own); }
    g_cfg->DocumentPageSettings(std::nullopt);
  }
  WHEN("the default ones are changed") {
    wxm::PageSettings changed = defaults;
    changed.paper = wxPAPER_LETTER;
    changed.marginLeft = 25;
    changed.scale = 1.5;
    g_cfg->DefaultPageSettings(changed);
    THEN("they are the ones the print margins and scale used to be") {
      CHECK(g_cfg->DefaultPageSettings() == changed);
      CHECK(g_cfg->PrintMargin_Left() == 25);
      CHECK(g_cfg->PrintScale() == 1.5);
    }
    g_cfg->DefaultPageSettings(defaults);
  }
}

SCENARIO("Printing takes the margins as millimetres") {
  // They used to be subtracted as device pixels: on a 600 dpi printer a
  // "10 mm" margin was less than half a millimetre.
  auto tree = ParseCells(TextGroup(wxS("text"), wxS("Text")));
  wxm::PageSettings page;
  page.marginLeft = 25.4;
  page.marginTop = 2 * 25.4;
  page.marginRight = 0;
  page.marginBottom = 25.4;
  g_cfg->DocumentPageSettings(page);
  Printout printout(wxS("test"), tree.get(), 1.0);
  g_cfg->DocumentPageSettings(std::nullopt);
  wxBitmap paper(600, 800);
  wxMemoryDC dc(paper);
  printout.SetDC(&dc);
  const wxSize ppi = dc.GetPPI();
  const wxRect printable = printout.PrintableArea();
  CHECK(printout.GetPageSettings() == page);
  CHECK(printable.GetLeft() == ppi.x);
  CHECK(printable.GetTop() == 2 * ppi.y);
  CHECK(printable.GetWidth() == 600 - ppi.x);
  CHECK(printable.GetHeight() == 800 - 3 * ppi.y);
}

SCENARIO("The page view lays the worksheet out as on paper") {
  wxm::PageSettings page;
  page.marginLeft = page.marginRight = page.marginTop = page.marginBottom = 10;
  g_cfg->DocumentPageSettings(page);
  GIVEN("the screen") {
    THEN("nothing is laid out for paper, and the window decides the width") {
      CHECK(!g_cfg->PaperLayout());
      CHECK(g_cfg->WorksheetCanvasSize(wxSize(1234, 567)) == wxSize(1234, 567));
    }
  }
  GIVEN("the page view") {
    g_cfg->PageView(true);
    const wxSize pageSize = g_cfg->PageSizeInWorksheet();
    THEN("the worksheet is as wide as the printable part of a page") {
      CHECK(g_cfg->PaperLayout());
      CHECK(pageSize.x == std::lround(190 / 25.4 * 96 * g_cfg->GetZoomFactor()));
      CHECK(pageSize.y == std::lround(277 / 25.4 * 96 * g_cfg->GetZoomFactor()));
      CHECK(g_cfg->WorksheetCanvasSize(wxSize(1234, 567)) ==
            wxSize(g_cfg->PageViewLeftEdge() + pageSize.x, 567));
    }
    THEN("an image is as big as it will be on paper") {
      // At 96 dpi and a zoom factor of 1 that is its own size
      if (g_cfg->GetPPI().x == 96)
        CHECK(g_cfg->PaperImageScale() == Approx(g_cfg->GetZoomFactor()));
    }
    WHEN("a matrix shown in full is far too wide for the page") {
      const wxSize oldCanvas = g_cfg->GetCanvasSize();
      g_cfg->SetCanvasSize(g_cfg->WorksheetCanvasSize(oldCanvas));
      auto group = GroupWithOutput(FullMatrixXml(10, 80));
      Layout(group.get());
      MatrCell *matr = TheMatrix(group.get());
      THEN("it is split into blocks of columns, as it will be printed") {
        CHECK(matr->GetPaperColumnBlocks() > 1);
      }
      g_cfg->SetCanvasSize(oldCanvas);
    }
    g_cfg->PageView(false);
  }
  g_cfg->DocumentPageSettings(std::nullopt);
}

SCENARIO("The page view measures text as a printer does") {
  // A screen's text engine rounds every character's width to whole pixels,
  // a 600 dpi printer to 1/600 inch. With DejaVu Sans that made this text
  // about 2% shorter on screen than on paper, so the page view broke lines
  // (and pages) where the printout didn't.
  const wxString text = wxS("integrate(sin(x)^2*exp(-a*x), x, 0, inf) + "
                            "The quick brown fox jumps over the lazy dog");
  const wxFont font(wxFontInfo(10).FaceName(wxS("DejaVu Sans")));
  g_dc->SetFont(font);
  // What a 600 dpi printer measures, in 96 dpi pixels
  const double printerScale = 600.0 / 96.0;
  wxFont printerFont(font);
  printerFont.SetFractionalPointSize(font.GetFractionalPointSize() * printerScale);
  g_dc->SetFont(printerFont);
  const double onPaper = g_dc->GetTextExtent(text).x / printerScale;
  g_dc->SetFont(font);
  const wxSize onScreen = g_dc->GetTextExtent(text);

  GIVEN("the screen") {
    THEN("text is measured as the screen measures it") {
      CHECK(g_cfg->TextExtent(g_dc, text) == onScreen);
    }
  }
  GIVEN("the page view") {
    g_cfg->PageView(true);
    const wxSize extent = g_cfg->TextExtent(g_dc, text);
    THEN("text is as wide as on paper") {
      INFO("screen: " << onScreen.x << " px, paper: " << onPaper << " px");
      CHECK(std::abs(extent.x - onPaper) <= 1.5);
    }
    THEN("the measurement leaves the DC's font alone") {
      CHECK(g_dc->GetFont().IsSameAs(font));
    }
    THEN("the overload with wxDC's signature measures the same") {
      wxCoord width = 0, height = 0, descent = 0, descent2 = 0;
      g_cfg->TextExtent(g_dc, text, &width, &height, &descent);
      CHECK(wxSize(width, height) == g_cfg->TextExtent(g_dc, text, &descent2));
      CHECK(descent == descent2);
    }
    g_cfg->PageView(false);
  }
}

SCENARIO("Every printer, the PDF and the page view measure text alike") {
  // Each measuring at its own resolution would make a line 0.3% longer at
  // 1200 dpi than at 600 dpi -- enough to move a page break between the
  // print preview and the printout.
  const wxString text = wxS("integrate(sin(x)^2*exp(-a*x), x, 0, inf) + "
                            "The quick brown fox jumps over the lazy dog");
  const double oldZoom = g_cfg->GetZoomFactor();
  const auto widthAtZoom = [&text](double zoom) {
    g_cfg->SetZoomFactor_temporarily(zoom);
    // A cell's font is its style's size times the zoom factor
    g_dc->SetFont(wxFont(wxFontInfo(10).FaceName(wxS("DejaVu Sans")))
                    .Scaled(static_cast<float>(zoom)));
    return g_cfg->TextExtent(g_dc, text).x;
  };
  {
    Printing printing(g_cfg);
    // A 600 dpi printer: one layout unit per dot
    const double dots = widthAtZoom(600.0 / 96.0);
    // The screen (page view), the PDF export, 300 and 1200 dpi printers
    for (const double ppi : {96.0, 300.0, 720.0, 1200.0}) {
      const double zoom = ppi / 96.0;
      const double width = widthAtZoom(zoom);
      INFO(ppi << " dpi: " << width << " units, " << dots << " dots at 600 dpi");
      CHECK(std::abs(width - dots * ppi / 600.0) <= 0.5 + 1e-9);
    }
  }
  {
    // Measured for a 1200 dpi printer, text is as wide as it is printed there
    wxm::PageSettings page = g_cfg->PageSettingsInUse();
    page.layoutDpi = 1200;
    g_cfg->DocumentPageSettings(page);
    Printing printing(g_cfg);
    const double zoom = 1200.0 / 96.0 * page.scale;
    const double width = widthAtZoom(zoom);
    wxFont printerFont = wxFont(wxFontInfo(10).FaceName(wxS("DejaVu Sans")))
      .Scaled(static_cast<float>(1200.0 / 96.0 * page.scale));
    g_dc->SetFont(printerFont);
    const double onPrinter = g_dc->GetTextExtent(text).x;
    INFO("measured " << width << ", a 1200 dpi printer: " << onPrinter);
    CHECK(std::abs(width - onPrinter) <= 1.5);
    g_cfg->DocumentPageSettings(std::nullopt);
  }
  g_cfg->SetZoomFactor_temporarily(oldZoom);
}

namespace {
//! The texts an SVG file draws, with the x coordinate each starts at
std::vector<std::pair<wxString, double>> SvgTexts(const wxString &svgFile) {
  std::vector<std::pair<wxString, double>> texts;
  wxFile file(svgFile);
  wxString svg;
  file.ReadAll(&svg);
  wxRegEx text(wxS("<text x=\"([-0-9.]+)\"[^>]*>([^<]*)</text>"), wxRE_ADVANCED);
  REQUIRE(text.IsValid());
  while (text.Matches(svg)) {
    double x = 0;
    text.GetMatch(svg, 1).ToCDouble(&x);
    texts.emplace_back(text.GetMatch(svg, 2), x);
    size_t start = 0, length = 0;
    text.GetMatch(&start, &length, 0);
    svg = svg.Mid(start + length);
  }
  return texts;
}
} // namespace

SCENARIO("In the page view each word is drawn where the paper layout put it") {
  // A screen rounds every character's advance to a whole pixel: drawn in one
  // piece, "        respect " in DejaVu Sans 11pt came out 4 pixels wider
  // than the page view had measured it, which swallowed most of the space in
  // front of the next word ("? describe;").
  const wxString text = wxS("        respect to <x>");
  const wxFont font(wxFontInfo(11).FaceName(wxS("DejaVu Sans")));
  const auto drawn = [&text, &font]() {
    const wxString svgFile = wxFileName::CreateTempFileName(wxS("wxmdrawtext"));
    {
      wxSVGFileDC svg(svgFile, 1000, 100, 96);
      svg.SetFont(font);
      g_cfg->DrawText(&svg, text, 10, 20);
    }
    auto texts = SvgTexts(svgFile);
    wxRemoveFile(svgFile);
    return texts;
  };
  GIVEN("the screen") {
    THEN("the text is drawn in one piece") {
      const auto texts = drawn();
      REQUIRE(texts.size() == 1);
      CHECK(texts[0].second == Approx(10));
    }
  }
  GIVEN("the page view") {
    g_cfg->PageView(true);
    const auto texts = drawn();
    g_dc->SetFont(font);
    THEN("every word starts where the paper measurement of the text in front of it ends") {
      REQUIRE(texts.size() == 3);
      CHECK(texts[0].first == wxS("respect"));
      CHECK(texts[1].first == wxS("to"));
      CHECK(texts[2].first.Contains(wxS("x")));
      CHECK(texts[0].second == Approx(10 + g_cfg->TextExtent(g_dc, wxS("        ")).x));
      CHECK(texts[1].second ==
            Approx(10 + g_cfg->TextExtent(g_dc, wxS("        respect ")).x));
      CHECK(texts[2].second ==
            Approx(10 + g_cfg->TextExtent(g_dc, wxS("        respect to ")).x));
    }
    THEN("there is room between the words") {
      REQUIRE(texts.size() >= 2);
      const double respectEnd = texts[0].second + g_dc->GetTextExtent(wxS("respect")).x;
      CHECK(texts[1].second > respectEnd);
    }
    g_cfg->PageView(false);
  }
}

SCENARIO("On paper an image keeps its size compared to the text") {
  // Printing used to scale images by the zoom factor (which on paper holds
  // the printer's resolution) and then by the printer's resolution again:
  // every plot came out wider than the page and was shrunk to its width,
  // whatever its size on screen.
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("m;"));
  ImgCell image(group.get(), g_cfg, wxBitmap(200, 100));
  if (g_cfg->GetPPI().x != 96)
    return; // The screen size compared with is the one on a 96 dpi screen
  const double oldZoom = g_cfg->GetZoomFactor();
  image.ResetSize();
  image.Recalculate(AFontSize(10));
  const wxCoord onScreen = image.GetWidth();
  // A 600 dpi printer, and the zoom factor Printout uses for it
  const wxString svgFile = wxFileName::CreateTempFileName(wxS("wxmprinter"));
  wxSVGFileDC printer(svgFile, 1000, 1000, 600);
  REQUIRE(printer.GetPPI().x == 600);
  const double zoom = 600.0 / 96;
  {
    OnPaper paper(wxSize(100000, 100000));
    g_cfg->SetRecalcContext(printer);
    g_cfg->SetZoomFactor_temporarily(zoom);
    image.ResetSize();
    image.Recalculate(AFontSize(10));
    // As much bigger as everything else on paper is. The 2 are the
    // borders, a pixel each on screen and Scale_Px(1) on paper; the screen
    // size is rounded to whole pixels, which the zoom multiplies.
    CHECK(image.GetWidth() - 2 * g_cfg->Scale_Px(1) == Approx(zoom * (onScreen - 2)).margin(zoom));
  }
  g_cfg->SetRecalcContext(*g_dc);
  g_cfg->SetZoomFactor_temporarily(oldZoom);
  wxRemoveFile(svgFile);
}

SCENARIO("Switching the worksheet to the page view makes it as wide as a page") {
  const wxSize oldCanvas = g_cfg->GetCanvasSize();
  g_ws->SetPageView(true);
  THEN("the layout gets a page's width") {
    CHECK(g_ws->PageView());
    CHECK(g_cfg->GetCanvasSize().x ==
          g_cfg->PageViewLeftEdge() + g_cfg->PageSizeInWorksheet().x);
  }
  g_ws->SetPageView(false);
  THEN("and the window's width again when switched off") {
    CHECK(!g_ws->PageView());
    CHECK(g_cfg->GetCanvasSize().x == g_ws->GetClientSize().x);
  }
  g_cfg->SetCanvasSize(oldCanvas);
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
  wxInitAllImageHandlers();

  // Hermetic settings: the styles come from the global wxConfig.
  const wxString cfgFile = wxFileName::CreateTempFileName(wxS("wxmpagecfg"));
  wxConfig::Set(new wxFileConfig(wxS("wxMaxima"), wxEmptyString, cfgFile));

  g_bmp = new wxBitmap(1000, 1000);
  g_dc = new wxMemoryDC();
  g_dc->SelectObject(*g_bmp);
  g_cfg = new Configuration(g_dc);
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(800, 600));
  g_frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  g_ws = new Worksheet(g_frame, wxID_ANY, g_cfg, wxDefaultPosition, wxDefaultSize,
                       /*reactToEvents=*/false);
  g_cfg->SetWorkSheet(g_ws);

  const int result = Catch::Session().run(argc, argv);

  wxRemoveFile(cfgFile);
  wxEntryCleanup();
  return result;
}
