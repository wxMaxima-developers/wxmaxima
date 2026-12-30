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
  Pasting cells doesn't scroll what was pasted out of sight.

  Cells pasted while the cursor is in a code cell go below that cell's
  output, and the horizontal cursor ends up below them. Bringing that cursor
  into view used to scroll it to the window's top edge, which left only the
  end of the output above the pasted cells on screen, and the pasted cells
  scrolled away.

  Needs a real, shown window (run under xvfb); no Maxima.
*/

#include <wx/app.h>
#include <wx/clipbrd.h>
#include <wx/dcmemory.h>
#include <wx/frame.h>
#include <wx/image.h>
#include <wx/log.h>
#include <wx/sizer.h>
#include <wx/utils.h>

#include "Configuration.h"
#include "MathParser.h"
#include "cells/CellList.h"
#include "cells/EditorCell.h"
#include "cells/GroupCell.h"
#include "worksheet/Worksheet.h"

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

std::unique_ptr<Cell> OutputLine(int n) {
  MathParser parser(g_cfg);
  return parser.ParseLine(
    wxString::Format(wxS("<mth><lbl altCopy=\"%%o%i\">(%%o%i) </lbl><mn>%i</mn></mth>"),
                     n, n, n));
}

int ScrollUnit() {
  int x, y;
  g_ws->GetScrollPixelsPerUnit(&x, &y);
  return y;
}

int ViewTopPx() {
  int x, y;
  g_ws->GetViewStart(&x, &y);
  return y * ScrollUnit();
}

int ViewHeight() {
  int width, height;
  g_ws->GetClientSize(&width, &height);
  return height;
}

// What the idle handler does once a paste is over.
void Settle() {
  ProcessEvents();
  g_ws->RecalculateIfNeeded();
  g_ws->ScrollToCellIfNeeded();
  g_ws->ScrollToCaretIfNeeded();
  g_ws->RedrawIfRequested();
  ProcessEvents();
}

/* 41 code cells with one line of output each, except for the one in the
   middle, whose output is a screenful. Returns that one. */
GroupCell *FillWorksheet() {
  g_ws->ClearDocument();
  std::unique_ptr<GroupCell> tree;
  GroupCell *last = nullptr;
  GroupCell *tall = nullptr;
  for (int i = 0; i < 41; i++) {
    auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("x;"));
    const int lines = (i == 20) ? 40 : 1;
    for (int k = 0; k < lines; k++)
      group->AppendOutput(OutputLine(1000 * i + k));
    GroupCell *raw = group.get();
    if (i == 20)
      tall = raw;
    if (!tree)
      tree = std::move(group);
    else
      CellList::AppendCell(last, std::move(group));
    last = raw;
  }
  g_ws->InsertGroupCells(std::move(tree));
  g_ws->RequestRecalculation();
  g_ws->RecalculateIfNeeded();
  g_ws->RedrawIfRequested();
  ProcessEvents();
  return tall;
}
} // namespace

SCENARIO("Cells pasted into a code cell stay in view") {
  GroupCell *tall = FillWorksheet();
  REQUIRE(tall->GetRect().GetHeight() > ViewHeight());
  GIVEN("a cell copied to the clipboard and the cursor in the tall cell's input") {
    GroupCell *source = tall->GetNext()->GetNext();
    g_ws->SetSelection(source, source);
    REQUIRE(g_ws->Copy());
    g_ws->ClearSelection();
    g_ws->Scroll(-1, std::max(tall->GetRect().GetTop() / ScrollUnit() - 2, 0));
    g_ws->SetActiveCell(tall->GetEditable());
    tall->GetEditable()->CaretToEnd();
    Settle();
    REQUIRE(ViewTopPx() <= tall->GetRect().GetTop());
    WHEN("the clipboard is pasted") {
      g_ws->PasteFromClipboard();
      Settle();
      GroupCell *pasted = tall->GetNext();
      REQUIRE(pasted != nullptr);
      THEN("the pasted cell is on screen, not scrolled away above the view") {
        CHECK(pasted->GetRect().GetTop() >= ViewTopPx());
        CHECK(pasted->GetRect().GetBottom() <= ViewTopPx() + ViewHeight());
      }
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
  // As wxMaxima's own main() does: wxGTK hands a copied bitmap out as PNG.
  wxInitAllImageHandlers();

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
  auto *sizer = new wxBoxSizer(wxVERTICAL);
  sizer->Add(g_ws, 1, wxEXPAND);
  g_frame->SetSizer(sizer);
  g_frame->Show();
  g_frame->Layout();
  ProcessEvents();
  g_ws->UpdateConfigurationClientSize();

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
