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
  A selection in a cell's output is visible on screen.

  On Windows, selecting output showed no highlight, though copying the
  selection worked. test_OutputTextSelection checks which characters a drag
  selects; this one paints a real, shown worksheet and reads the pixels back
  from the window, so it sees what the user sees.

  Needs a real, shown window (run under xvfb on Linux); no Maxima.
*/

#include <wx/app.h>
#include <wx/dcclient.h>
#include <wx/dcmemory.h>
#include <wx/frame.h>
#include <wx/image.h>
#include <wx/log.h>
#include <wx/sizer.h>
#include <wx/utils.h>

#include "Configuration.h"
#include "MathParser.h"
#include "cells/EditorCell.h"
#include "cells/FracCell.h"
#include "cells/GroupCell.h"
#include "cells/TextCell.h"
#include "worksheet/Worksheet.h"

#ifdef __WXMSW__
#include <windows.h>
#endif

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
Configuration *g_cfg = nullptr;
Worksheet *g_ws = nullptr;
wxFrame *g_frame = nullptr;

void ProcessEvents() {
  for (int i = 0; i < 20; i++) {
    wxTheApp->ProcessPendingEvents();
    wxYield();
    wxMilliSleep(5);
  }
}

// Puts a code cell with this output into the otherwise empty worksheet.
GroupCell *ShowOutput(const wxString &output) {
  g_ws->ClearDocument();
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("a;"));
  MathParser parser(g_cfg);
  parser.SetGroup(group.get());
  group->AppendOutput(parser.ParseLine(wxS("<mth>") + output + wxS("</mth>")));
  g_ws->InsertGroupCells(std::move(group), nullptr, nullptr);
  g_ws->RequestRecalculation();
  g_ws->RecalculateIfNeeded();
  ProcessEvents();
  REQUIRE(g_ws->GetTree() != nullptr);
  REQUIRE(g_ws->GetTree()->GetLabel() != nullptr);
  return g_ws->GetTree();
}

// The n-th cell of the output, in the order the cells are drawn
Cell *OutputCell(GroupCell *group, int n) {
  for (Cell &cell : OnDrawList(group->GetLabel()))
    if (n-- == 0)
      return &cell;
  return nullptr;
}

// Repaints the whole worksheet and returns what the window now shows.
wxImage PaintedWorksheet() {
  g_ws->RequestRedraw();
  g_ws->RedrawIfRequested();
  g_ws->Refresh();
  g_ws->Update();
  ProcessEvents();
  const wxSize size = g_ws->GetClientSize();
  wxBitmap bitmap(size);
#ifdef __WXGTK__
  // Under Wayland a window's contents can't be read back (the Blit() below
  // copies nothing), so there the worksheet draws into the bitmap itself.
  // Elsewhere the test keeps reading what the real paint put on the screen,
  // which is where the MSW bugs these scenarios pin down showed.
  if (wxGetDisplayInfo().type == wxDisplayWayland) {
    wxMemoryDC memory(bitmap);
    g_ws->PaintVisiblePartInto(memory);
    memory.SelectObject(wxNullBitmap);
    return bitmap.ConvertToImage();
  }
#endif
  {
    wxClientDC source(g_ws);
    wxMemoryDC memory(bitmap);
    memory.Blit(0, 0, size.GetWidth(), size.GetHeight(), &source, 0, 0);
  }
  return bitmap.ConvertToImage();
}

/* The share of the pixels in this rectangle (worksheet coordinates) that have
   the selection's colour. Text is drawn on top of the highlight, so even a
   fully highlighted rectangle doesn't reach 1. */
double SelectionColouredShare(const wxImage &image, wxRect rect) {
  const wxColour selection = g_cfg->GetColor(TS_SELECTION);
  wxPoint topLeft = g_ws->CalcScrolledPosition(rect.GetTopLeft());
  rect.SetPosition(topLeft);
  rect.Intersect(wxRect(0, 0, image.GetWidth(), image.GetHeight()));
  if (rect.IsEmpty())
    return 0;
  long matches = 0;
  for (int y = rect.GetTop(); y <= rect.GetBottom(); ++y)
    for (int x = rect.GetLeft(); x <= rect.GetRight(); ++x)
      if ((std::abs(image.GetRed(x, y) - selection.Red()) <= 8) &&
          (std::abs(image.GetGreen(x, y) - selection.Green()) <= 8) &&
          (std::abs(image.GetBlue(x, y) - selection.Blue()) <= 8))
        ++matches;
  return static_cast<double>(matches) /
    (static_cast<double>(rect.GetWidth()) * rect.GetHeight());
}

/* How many GDI and USER objects (bitmaps, DCs, fonts, ... and windows, menus,
   cursors, ...) the process holds. Windows allows each process 10000 of
   either; once one is used up nothing can be drawn any more, menus included.
   Elsewhere there is no such limit, and this returns zeros. */
std::pair<long, long> GuiResources() {
#ifdef __WXMSW__
  return {static_cast<long>(GetGuiResources(GetCurrentProcess(), GR_GDIOBJECTS)),
          static_cast<long>(GetGuiResources(GetCurrentProcess(), GR_USEROBJECTS))};
#else
  return {0, 0};
#endif
}
} // namespace

SCENARIO("Selected characters of a text output are highlighted") {
  GroupCell *group = ShowOutput(wxS("<t type=\"error\">division by zero</t>"));
  auto *text = dynamic_cast<TextCell *>(OutputCell(group, 0));
  REQUIRE(text != nullptr);
  REQUIRE(text->AllowsCharacterSelection());
  const wxRect selected = text->CharacterRect(0, 8);
  REQUIRE(selected.GetWidth() > 0);
  const wxCoord middle = selected.GetTop() + selected.GetHeight() / 2;

  GIVEN("nothing is selected") {
    THEN("the text isn't highlighted") {
      CHECK(SelectionColouredShare(PaintedWorksheet(), selected) < 0.05);
    }
  }
  WHEN("the first word is selected with the mouse") {
    g_ws->SelectOutputRect(group, wxPoint(text->CharacterX(0) + 1, middle),
                           wxPoint(text->CharacterX(8) + 1, middle));
    REQUIRE(g_ws->GetDocumentCellPointers().GetSelectedText().has_value());
    THEN("the word is drawn on the selection colour") {
      CHECK(SelectionColouredShare(PaintedWorksheet(), selected) > 0.3);
    }
  }
  g_ws->ClearDocument();
}

// Text printed by printf() or format() arrives outside Maxima's XML and is
// shown in the monospace ASCII maths style. On Windows, at 150 % display
// scaling, a selection in it wasn't visible, while one in warnings, errors or
// maths was.
SCENARIO("Selected characters of printed text are highlighted") {
  for (const double zoom : {1.0, 1.5}) {
    g_cfg->SetZoomFactor(zoom);
    GroupCell *group = ShowOutput(
      wxS("<t type=\"ASCII-Art\">hello world, this is printed text</t>"));
    auto *text = dynamic_cast<TextCell *>(OutputCell(group, 0));
    REQUIRE(text != nullptr);
    REQUIRE(text->GetTextStyle() == TS_ASCIIMATHS);
    REQUIRE(text->AllowsCharacterSelection());
    const wxRect selected = text->CharacterRect(0, 11);
    REQUIRE(selected.GetWidth() > 0);
    const wxCoord middle = selected.GetTop() + selected.GetHeight() / 2;
    INFO("zoom " << zoom << ", selected " << selected.GetX() << ","
         << selected.GetY() << " " << selected.GetWidth() << "x"
         << selected.GetHeight());
    g_ws->SelectOutputRect(group, wxPoint(text->CharacterX(0) + 1, middle),
                           wxPoint(text->CharacterX(11) + 1, middle));
    REQUIRE(g_ws->GetDocumentCellPointers().GetSelectedText().has_value());
    CHECK(SelectionColouredShare(PaintedWorksheet(), selected) > 0.3);
    g_ws->ClearDocument();
  }
  g_cfg->SetZoomFactor(1.0);
}

// Maxima's printed text used to be made into cells that named the worksheet's
// first cell as their group, whichever cell they were output of. The
// selection's highlight is drawn while the selection's group is drawn -- so
// once the worksheet's first cell was scrolled out of view, a selection in
// such text showed no highlight, though copying it worked (the "fitting
// equations" tutorial showed it on every platform).
SCENARIO("Output appended to a cell belongs to that cell") {
  g_ws->ClearDocument();
  // A first cell that is taller than the window, so it can be scrolled away.
  wxString tall;
  for (int i = 0; i < 60; i++)
    tall += wxString::Format(wxS("<t type=\"ASCII-Art\">line %i</t>"), i);
  GroupCell *first = ShowOutput(tall);
  auto second = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("b;"));
  GroupCell *group = second.get();
  // Made for the wrong group, as the printed text used to be.
  auto printed = std::make_unique<TextCell>(first, g_cfg,
                                            wxS("THE MINIMIZATION TERMINATED"));
  printed->SetType(MC_TYPE_ASCIIMATHS);
  auto *text = printed.get();
  group->AppendOutput(std::move(printed));
  THEN("the output knows which cell it belongs to") {
    CHECK(text->GetGroup() == group);
  }
  g_ws->InsertGroupCells(std::move(second), first, nullptr);
  // ...and room below it, so it can be scrolled to the top of the window.
  auto below = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("c;"));
  MathParser parser(g_cfg);
  parser.SetGroup(below.get());
  below->AppendOutput(parser.ParseLine(wxS("<mth>") + tall + wxS("</mth>")));
  g_ws->InsertGroupCells(std::move(below), group, nullptr);
  g_ws->RequestRecalculation();
  g_ws->RecalculateIfNeeded();
  ProcessEvents();

  WHEN("its text is selected while the first cell is scrolled out of view") {
    int unit = 1;
    g_ws->GetScrollPixelsPerUnit(nullptr, &unit);
    g_ws->Scroll(0, (text->GetRect().GetTop() - 10) / std::max(unit, 1));
    PaintedWorksheet();
    REQUIRE(!first->GetRect().Intersects(g_cfg->GetVisibleRegion()));
    const wxRect selected = text->CharacterRect(0, 3);
    const wxCoord middle = selected.GetTop() + selected.GetHeight() / 2;
    g_ws->SelectOutputRect(group, wxPoint(text->CharacterX(0) + 1, middle),
                           wxPoint(text->CharacterX(3) + 1, middle));
    REQUIRE(g_ws->GetDocumentCellPointers().GetSelectedText().has_value());
    THEN("the selection is highlighted") {
      CHECK(SelectionColouredShare(PaintedWorksheet(), selected) > 0.3);
    }
  }
  g_ws->ClearDocument();
}

// Gunter, on MS Windows: after selecting part of two warnings, copying it and
// clicking elsewhere the selection stayed drawn, the scrollbars and menus were
// dead and white: the process's GDI objects had reached Windows' limit of
// 10000. They climbed by a few for every click, quickly while dragging a
// selection and when a matrix with scrollbars came into view, but not while
// merely scrolling, and dropped to about 500 at once now and then. The cause
// was the text size cache keeping a font -- on MS Windows, a GDI font handle --
// in each of its up to 20000 entries (see wxm::TextExtentCache). Each step
// below is repeated, and how many GDI objects it left behind is reported.
SCENARIO("Repainting, clicking, dragging and resizing don't pile up GDI objects") {
  g_ws->ClearDocument();
  wxString xml;
  for (int i = 0; i < 30; i++)
    xml += wxString::Format(
      wxS("<t type=\"warning\">warning: </t>"
          "<t type=\"warning\" continuation=\"true\">encountered </t>"
          "<t type=\"warning\" continuation=\"true\">undefined </t>"
          "<t type=\"warning\" continuation=\"true\">variable </t>"
          "<t type=\"warning\" continuation=\"true\">x%i </t>"
          "<t type=\"warning\" continuation=\"true\">in </t>"
          "<t type=\"warning\" continuation=\"true\">translation.</t>"), i);
  GroupCell *group = ShowOutput(xml);
  // A matrix too wide for the window, with scrollbars of its own
  const auto oldMode = g_cfg->GetOversizedMatrices();
  g_cfg->SetOversizedMatrices(Configuration::OversizedMatrices::scroll);
  wxString matrix = wxS("<mth><tb roundedParens=\"true\">");
  for (int r = 0; r < 40; r++) {
    matrix += wxS("<mtr>");
    for (int c = 0; c < 40; c++)
      matrix += wxString::Format(wxS("<mtd><mn>%i</mn></mtd>"), 100000 + r * 1000 + c);
    matrix += wxS("</mtr>");
  }
  matrix += wxS("</tb></mth>");
  auto matrixGroup = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("m;"));
  GroupCell *matrixCell = matrixGroup.get();
  {
    MathParser parser(g_cfg);
    parser.SetGroup(matrixCell);
    matrixCell->AppendOutput(parser.ParseLine(matrix));
  }
  g_ws->InsertGroupCells(std::move(matrixGroup), group, nullptr);
  g_ws->RequestRecalculation();
  g_ws->RecalculateIfNeeded();
  PaintedWorksheet();

  std::vector<TextCell *> pieces;
  for (Cell &cell : OnDrawList(group->GetLabel()))
    if (auto *text = dynamic_cast<TextCell *>(&cell))
      if (text->GetTextStyle() == TS_WARNING)
        pieces.push_back(text);
  REQUIRE(pieces.size() > 20);

  int unit = 1;
  g_ws->GetScrollPixelsPerUnit(nullptr, &unit);
  unit = std::max(unit, 1);
  const auto scrollTo = [unit](wxCoord y) { g_ws->Scroll(0, std::max(y, 0) / unit); };

  // Runs one step a number of times, after a few rounds that may fill caches
  // meant to stay, and returns how many GDI objects the rounds left behind.
  const auto leftBehind = [](const char *what, auto step) {
    for (int i = 0; i < 5; i++)
      step(i);
    const auto before = GuiResources();
    for (int i = 5; i < 45; i++)
      step(i);
    const auto after = GuiResources();
    WARN(what << ": GDI objects " << before.first << " -> " << after.first
         << ", USER objects " << before.second << " -> " << after.second);
    return std::make_pair(after.first - before.first, after.second - before.second);
  };

  const auto repaint = leftBehind("repainting", [](int) { PaintedWorksheet(); });
  const auto scrolling = leftBehind("scrolling over text", [&](int i) {
    scrollTo((i % 2) ? pieces[10]->GetRect().GetTop() : 0);
    PaintedWorksheet();
  });
  const auto dragging = leftBehind("selecting part of the warnings and copying it", [&](int i) {
    scrollTo(0);
    TextCell *from = pieces[1];
    TextCell *to = pieces[2 + i % 8];
    const wxRect fromRect = from->GetRect();
    const wxRect toRect = to->GetRect();
    g_ws->SelectOutputRect(group,
                           wxPoint(from->CharacterX(2), fromRect.GetTop() + fromRect.GetHeight() / 2),
                           wxPoint(to->CharacterX(1 + i % 3), toRect.GetTop() + toRect.GetHeight() / 2));
    REQUIRE(g_ws->GetDocumentCellPointers().GetSelectedText().has_value());
    PaintedWorksheet();
    REQUIRE(g_ws->Copy());
    // ...and clicking elsewhere removes the selection, and its highlight
    g_ws->ClearSelection();
    g_ws->RequestRedraw();
    CHECK(SelectionColouredShare(PaintedWorksheet(), fromRect) < 0.05);
  });
  const auto clicking = leftBehind("clicking into the input", [&](int i) {
    scrollTo(0);
    EditorCell *input = group->GetEditable();
    g_ws->SetActiveCell(input);
    const wxRect rect = input->GetRect();
    input->SelectPointText(wxPoint(rect.GetLeft() + 2 + i % 5, rect.GetTop() + rect.GetHeight() / 2));
    PaintedWorksheet();
    g_ws->SetActiveCell(nullptr);
    PaintedWorksheet();
  });
  const auto matrixInView = leftBehind("scrolling a scrolled matrix into view", [&](int i) {
    scrollTo((i % 2) ? matrixCell->GetRect().GetTop() : 0);
    PaintedWorksheet();
  });
  const auto resizing = leftBehind("resizing the window", [&](int i) {
    g_frame->SetSize(wxSize(500 + 20 * (i % 5), 350 + 20 * (i % 3)));
    g_ws->UpdateConfigurationClientSize();
    g_ws->RequestRecalculation();
    PaintedWorksheet();
  });
  g_frame->SetSize(wxSize(600, 400));
  g_ws->UpdateConfigurationClientSize();
  g_cfg->SetOversizedMatrices(oldMode);

  // 40 rounds each: an object left behind every round shows.
  for (const auto &[gdi, user] : {repaint, scrolling, dragging, clicking, matrixInView, resizing}) {
    CHECK(gdi < 20);
    CHECK(user < 20);
  }
  g_ws->ClearDocument();
}

SCENARIO("A selected maths output cell is highlighted") {
  GroupCell *group = ShowOutput(wxS("<mi>xyzzy</mi>"));
  Cell *cell = OutputCell(group, 1);
  if (!cell || (cell->ToString() != wxS("xyzzy")))
    cell = OutputCell(group, 0);
  REQUIRE(cell != nullptr);
  REQUIRE(cell->ToString() == wxS("xyzzy"));
  WHEN("the cell is selected") {
    g_ws->SetSelection(cell);
    THEN("it is drawn on the selection colour") {
      CHECK(SelectionColouredShare(PaintedWorksheet(), cell->GetRect()) > 0.3);
    }
  }
  g_ws->ClearDocument();
}

// The keyboard selects a fraction as a whole. Too wide for the window, the
// fraction is shown in its linear form, broken into lines: it draws nothing
// itself then, its pieces after it in the draw list do. They are what is
// highlighted.
SCENARIO("A selected fraction that is broken into lines is highlighted") {
  wxString numerator;
  for (int i = 1; i <= 60; ++i) {
    if (i > 1)
      numerator += wxS("<mo>+</mo>");
    numerator += wxString::Format(wxS("<mi>a%i</mi>"), i);
  }
  GroupCell *group = ShowOutput(wxS("<mi>x</mi><mo>+</mo><f><r>") + numerator +
                                wxS("</r><r><mi>xyzzy</mi></r></f>"));
  FracCell *fraction = nullptr;
  for (Cell &cell : OnDrawList(group->GetLabel()))
    if (!fraction)
      fraction = dynamic_cast<FracCell *>(&cell);
  REQUIRE(fraction != nullptr);
  REQUIRE(fraction->IsBrokenIntoLines());
  // The denominator is the last piece
  Cell *denominator = fraction->GetBrokenCell(2);
  REQUIRE(denominator != nullptr);
  REQUIRE(denominator->ToString() == wxS("xyzzy"));
  WHEN("the fraction is selected") {
    g_ws->SetSelection(fraction);
    THEN("its pieces are drawn on the selection colour") {
      CHECK(SelectionColouredShare(PaintedWorksheet(), denominator->GetRect()) > 0.3);
    }
  }
  g_ws->ClearDocument();
}

// Not about output, but drawn in a different place: if this one shows on a
// platform where the output's selection doesn't, the difference between the
// two is where to look.
SCENARIO("Selected text in an input cell is highlighted") {
  GroupCell *group = ShowOutput(wxS("<mi>x</mi>"));
  EditorCell *input = group->GetEditable();
  REQUIRE(input != nullptr);
  WHEN("the input's text is selected") {
    g_ws->SetActiveCell(input);
    input->SetValue(wxS("xyzzy+xyzzy+xyzzy;"));
    g_ws->RequestRecalculation();
    g_ws->RecalculateIfNeeded();
    g_ws->SetActiveCell(input);
    input->SelectAll();
    REQUIRE(input->IsActive());
    THEN("it is drawn on the selection colour") {
      CHECK(SelectionColouredShare(PaintedWorksheet(), input->GetRect()) > 0.2);
    }
  }
  g_ws->SetActiveCell(nullptr);
  g_ws->ClearDocument();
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

  g_frame = new wxFrame(nullptr, wxID_ANY, wxS("test"), wxDefaultPosition,
                        wxSize(600, 400));
  // Not a wxClientDC: wxEntryCleanup() deletes the frame, and on MS Windows a
  // window's DC reads the window when it is destroyed, here at the end of main().
  // Never deleted, as the worksheet may use it until the cleanup.
  auto *dc = new wxMemoryDC(*new wxBitmap(800, 600));
  g_cfg = new Configuration(dc);
  g_cfg->SetZoomFactor(1.0);
  g_ws = new Worksheet(g_frame, wxID_ANY, g_cfg, wxDefaultPosition,
                       wxDefaultSize, /*reactToEvents=*/false);
  g_cfg->SetWorkSheet(g_ws);
  g_cfg->ShowCodeCells(true);
  auto *sizer = new wxBoxSizer(wxVERTICAL);
  sizer->Add(g_ws, 1, wxEXPAND);
  g_frame->SetSizer(sizer);
  g_frame->Show();
  g_frame->Raise();
  g_frame->Layout();
  ProcessEvents();
  g_ws->UpdateConfigurationClientSize();

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
