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
  Regression tests for the worksheet's right-click context menu.

  PopulateWorksheetContextMenu builds the menu as a function of the
  worksheet's state without showing it, so we can drive the main states a
  right click can hit (cursor between cells, a selected group cell, a selected
  image cell, an active editor cell) on a real Worksheet and check that the
  expected entries appear. This pins the menu across refactorings of the
  builder - it was extracted verbatim out of a 868-line
  Worksheet::OnMouseRightDown.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/frame.h>
#include <wx/log.h>
#include <wx/menu.h>
#include <wx/mstream.h>

#include "Configuration.h"
#include "worksheet/Worksheet.h"
#include "worksheet/WorksheetContextMenu.h"
#include "cells/EditorCell.h"
#include "cells/GroupCell.h"
#include "cells/ImgCell.h"
#include "cells/LabelCell.h"

#include <cstdlib>
#ifndef _WIN32
#include <unistd.h>
#endif

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;
Worksheet *g_ws = nullptr;
wxFrame *g_frame = nullptr;
} // namespace

//! Does the menu (including submenus) contain an item whose label starts so?
static bool HasItem(const wxMenu &menu, const wxString &labelStart) {
  for (size_t i = 0; i < menu.GetMenuItemCount(); ++i) {
    wxMenuItem *item = menu.FindItemByPosition(i);
    if (item->IsSeparator())
      continue;
    if (wxMenuItem::GetLabelText(item->GetItemLabel()).StartsWith(labelStart))
      return true;
    if (item->GetSubMenu() && HasItem(*item->GetSubMenu(), labelStart))
      return true;
  }
  return false;
}

//! A fresh two-cell document: a code cell and a text cell.
static void BuildDocument() {
  g_ws->ClearDocument();
  auto code = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("1+1;"));
  GroupCell *first = g_ws->InsertGroupCells(std::move(code), nullptr);
  g_ws->InsertGroupCells(
    std::make_unique<GroupCell>(g_cfg, GC_TYPE_TEXT, wxS("some text")), first);
  g_ws->SetActiveCell(nullptr);
  g_ws->ClearSelection();
  g_ws->RecalculateIfNeeded();
}

SCENARIO("The between-cells (hCaret) menu offers paste, select-all and cell insertion") {
  BuildDocument();
  g_ws->SetHCaret(g_ws->GetLastCellInWorksheet()); // activates the hCaret

  wxMenu menu;
  PopulateWorksheetContextMenu(*g_ws, menu, 0, 0, false);

  THEN("the structural entries are there") {
    REQUIRE(HasItem(menu, wxS("Paste")));
    REQUIRE(HasItem(menu, wxS("Select All")));
    REQUIRE(HasItem(menu, wxS("Insert Text Cell")));
    REQUIRE(HasItem(menu, wxS("Insert Section Cell")));
    REQUIRE(HasItem(menu, wxS("Evaluate Cells Above")));
    REQUIRE(HasItem(menu, wxS("Evaluate Cells Below")));
    REQUIRE_FALSE(HasItem(menu, wxS("Cut"))); // no active cell
  }
}

SCENARIO("The selected-group-cell menu offers copy, delete and evaluation") {
  BuildDocument();
  GroupCell *group = g_ws->GetTree();
  g_ws->SetSelection(group, group);

  wxMenu menu;
  PopulateWorksheetContextMenu(*g_ws, menu, 0, 0, true);

  THEN("copy/delete/evaluate entries are there") {
    REQUIRE(HasItem(menu, wxS("Copy")));
    REQUIRE(HasItem(menu, wxS("Copy as LaTeX")));
    REQUIRE(HasItem(menu, wxS("Copy as Image")));
    REQUIRE(HasItem(menu, wxS("Delete Selection")));
    REQUIRE(HasItem(menu, wxS("Evaluate Cell")));
    REQUIRE(HasItem(menu, wxS("Evaluate Cells Above")));
    REQUIRE_FALSE(HasItem(menu, wxS("Save Image")));   // not an image
    REQUIRE_FALSE(HasItem(menu, wxS("Insert Text Cell"))); // not the hCaret menu
  }
}

//! The top-level item whose label starts with \p labelStart, or nullptr.
static wxMenuItem *TopLevelItem(const wxMenu &menu, const wxString &labelStart) {
  for (size_t i = 0; i < menu.GetMenuItemCount(); ++i) {
    wxMenuItem *item = menu.FindItemByPosition(i);
    if (!item->IsSeparator() &&
        wxMenuItem::GetLabelText(item->GetItemLabel()).StartsWith(labelStart))
      return item;
  }
  return nullptr;
}

SCENARIO("The group-cell menu keeps the special copy formats in a submenu") {
  BuildDocument();
  GroupCell *first = g_ws->GetTree();
  GroupCell *second = first->GetNext();
  REQUIRE(second != nullptr);

  GIVEN("one selected group cell") {
    g_ws->SetSelection(first, first);
    wxMenu menu;
    PopulateWorksheetContextMenu(*g_ws, menu, 0, 0, true);

    THEN("plain Copy stays at the top level") {
      REQUIRE(TopLevelItem(menu, wxS("Copy")) != nullptr);
      REQUIRE(TopLevelItem(menu, wxS("Copy position (UUID)")) != nullptr);
    }
    THEN("the \"Copy as\" and \"Copy for\" items are only in the submenu") {
      wxMenuItem *sub = TopLevelItem(menu, wxS("Copy in Another Format"));
      REQUIRE(sub != nullptr);
      REQUIRE(sub->GetSubMenu() != nullptr);
      for (const wxString label : {wxS("Copy as LaTeX"), wxS("Copy as plain text"),
                                    wxS("Copy as Image"), wxS("Copy as SVG"),
                                    wxS("Copy as RTF"), wxS("Copy as HTML"),
                                    wxS("Copy for Octave/Matlab")}) {
        INFO(label);
        REQUIRE(HasItem(*sub->GetSubMenu(), label));
        REQUIRE(TopLevelItem(menu, label) == nullptr);
      }
    }
    THEN("exporting outputs to a folder is not offered") {
      REQUIRE_FALSE(HasItem(menu, wxS("Export output as SVG")));
      REQUIRE_FALSE(HasItem(menu, wxS("Export output as PNG")));
    }
  }

  GIVEN("two selected group cells") {
    g_ws->SetSelection(first, second);
    wxMenu menu;
    PopulateWorksheetContextMenu(*g_ws, menu, 0, 0, true);

    THEN("exporting their outputs to a folder is offered") {
      REQUIRE(TopLevelItem(menu, wxS("Export output as SVG")) != nullptr);
      REQUIRE(TopLevelItem(menu, wxS("Export output as PNG")) != nullptr);
    }
    THEN("the copy formats are still in the submenu") {
      wxMenuItem *sub = TopLevelItem(menu, wxS("Copy in Another Format"));
      REQUIRE(sub != nullptr);
      REQUIRE(sub->GetSubMenu() != nullptr);
      REQUIRE(HasItem(*sub->GetSubMenu(), wxS("Copy as LaTeX")));
    }
  }
}

SCENARIO("The selected-image menu offers saving and image manipulation") {
  BuildDocument();
  // Build an image group cell holding a small generated PNG.
  wxImage img(12, 8);
  img.SetRGB(wxRect(0, 0, 12, 8), 128, 64, 32);
  wxMemoryOutputStream stream;
  REQUIRE(img.SaveFile(stream, wxBITMAP_TYPE_PNG));
  wxMemoryBuffer buf;
  buf.AppendData(stream.GetOutputStreamBuffer()->GetBufferStart(),
                 stream.GetOutputStreamBuffer()->GetBufferSize());
  auto imgGroup = std::make_unique<GroupCell>(g_cfg, GC_TYPE_IMAGE);
  // The group must be set at construction: m_group is only ever assigned in
  // the Cell constructor; AppendOutput does not re-parent cells.
  imgGroup->SetOutput(
    std::make_unique<ImgCell>(imgGroup.get(), g_cfg, buf, wxS("png")));
  GroupCell *group =
    g_ws->InsertGroupCells(std::move(imgGroup), g_ws->GetLastCellInWorksheet());
  g_ws->RecalculateIfNeeded();
  Cell *imgCell = group->GetLabel();
  REQUIRE(imgCell != nullptr);
  g_ws->SetSelection(imgCell, imgCell);

  wxMenu menu;
  PopulateWorksheetContextMenu(*g_ws, menu, 0, 0, true);

  THEN("the image entries are there") {
    REQUIRE(HasItem(menu, wxS("Copy")));
    REQUIRE(HasItem(menu, wxS("Save Image")));
    REQUIRE(HasItem(menu, wxS("Restrict Maximum size")));
    REQUIRE(HasItem(menu, wxS("Set image resolution")));
    REQUIRE_FALSE(HasItem(menu, wxS("Evaluate Cell")));
  }
}

//! A small PNG image, as a plot or Cell > Insert Image... would give one
static wxMemoryBuffer SmallPng() {
  wxImage img(12, 8);
  img.SetRGB(wxRect(0, 0, 12, 8), 128, 64, 32);
  wxMemoryOutputStream stream;
  img.SaveFile(stream, wxBITMAP_TYPE_PNG);
  wxMemoryBuffer buf;
  buf.AppendData(stream.GetOutputStreamBuffer()->GetBufferStart(),
                 stream.GetOutputStreamBuffer()->GetBufferSize());
  return buf;
}

SCENARIO("The image entries act on the image that was right-clicked") {
  BuildDocument();
  GIVEN("a plot in a code cell's output, after its (%t1) label") {
    auto code = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE,
                                            wxS("show_image(\"x.png\");"));
    code->AppendOutput(std::make_unique<LabelCell>(code.get(), g_cfg, wxS("(%t1) "),
                                                   TS_LABEL));
    code->AppendOutput(
      std::make_unique<ImgCell>(code.get(), g_cfg, SmallPng(), wxS("png")));
    GroupCell *group =
      g_ws->InsertGroupCells(std::move(code), g_ws->GetLastCellInWorksheet());
    g_ws->RecalculateIfNeeded();
    Cell *label = group->GetLabel();
    REQUIRE(dynamic_cast<LabelCell *>(label) != nullptr);
    Cell *plot = label->GetNext();
    REQUIRE(dynamic_cast<ImgCell *>(plot) != nullptr);
    WHEN("the plot is right-clicked") {
      g_ws->SetSelection(plot, plot);
      wxMenu menu;
      PopulateWorksheetContextMenu(*g_ws, menu, 0, 0, true);
      THEN("the menu offers the image entries, and they act on the plot") {
        REQUIRE(HasItem(menu, wxS("Restrict Maximum size")));
        REQUIRE(HasItem(menu, wxS("Set image resolution")));
        REQUIRE(HasItem(menu, wxS("Change Image")));
        // Not the group's first output cell, which is the label: the
        // entries did nothing for a plot as long as they took that.
        REQUIRE(ImageForImageMenu(*g_ws) == plot);
      }
    }
    WHEN("its label is right-clicked") {
      g_ws->SetSelection(label, label);
      THEN("there is no image to act on") {
        REQUIRE(ImageForImageMenu(*g_ws) == nullptr);
      }
    }
    WHEN("the whole code cell is selected") {
      g_ws->SetSelection(group, group);
      THEN("there is no image to act on") {
        REQUIRE(ImageForImageMenu(*g_ws) == nullptr);
      }
    }
  }
  GIVEN("an image cell") {
    auto imgGroup = std::make_unique<GroupCell>(g_cfg, GC_TYPE_IMAGE);
    imgGroup->SetOutput(
      std::make_unique<ImgCell>(imgGroup.get(), g_cfg, SmallPng(), wxS("png")));
    GroupCell *group =
      g_ws->InsertGroupCells(std::move(imgGroup), g_ws->GetLastCellInWorksheet());
    g_ws->RecalculateIfNeeded();
    Cell *image = group->GetLabel();
    REQUIRE(dynamic_cast<ImgCell *>(image) != nullptr);
    WHEN("its image is right-clicked") {
      g_ws->SetSelection(image, image);
      THEN("the entries act on it") { REQUIRE(ImageForImageMenu(*g_ws) == image); }
    }
    WHEN("the cell is selected by its bracket") {
      g_ws->SetSelection(group, group);
      wxMenu menu;
      PopulateWorksheetContextMenu(*g_ws, menu, 0, 0, true);
      THEN("the menu offers the size entries, and they act on its image") {
        REQUIRE(HasItem(menu, wxS("Restrict Maximum size")));
        REQUIRE(ImageForImageMenu(*g_ws) == image);
      }
    }
  }
}

SCENARIO("The active-cell menu offers editing operations") {
  BuildDocument();
  GroupCell *group = g_ws->GetTree();
  REQUIRE(group->GetEditable() != nullptr);
  g_ws->SetActiveCell(group->GetEditable());

  wxMenu menu;
  PopulateWorksheetContextMenu(*g_ws, menu, 0, 0, false);

  THEN("the editing entries are there") {
    REQUIRE(HasItem(menu, wxS("Cut")));
    REQUIRE(HasItem(menu, wxS("Copy")));
    REQUIRE(HasItem(menu, wxS("Paste")));
    REQUIRE(HasItem(menu, wxS("Select All")));
    REQUIRE(HasItem(menu, wxS("Divide Cell"))); // click outside the selection
    REQUIRE_FALSE(HasItem(menu, wxS("Insert Text Cell")));
  }

  THEN("clicking inside the selection of a code cell offers commenting instead of dividing") {
    wxMenu menu2;
    PopulateWorksheetContextMenu(*g_ws, menu2, 0, 0, true);
    REQUIRE(HasItem(menu2, wxS("Comment Selection")));
    REQUIRE_FALSE(HasItem(menu2, wxS("Divide Cell")));
  }
}

SCENARIO("A right click on a text cell's link offers to open it (GH #2396)") {
  g_ws->ClearDocument();
  const wxString text = wxS("Docs: https://example.org/manual here");
  GroupCell *group = g_ws->InsertGroupCells(
    std::make_unique<GroupCell>(g_cfg, GC_TYPE_TEXT, text), nullptr);
  g_ws->RecalculateIfNeeded();
  EditorCell *editor = group->GetEditable();
  REQUIRE(editor != nullptr);
  g_ws->SetActiveCell(editor);

  const wxPoint onLink = editor->PositionToPoint(text.Find(wxS("example")));
  const wxPoint offLink = editor->PositionToPoint(1);

  THEN("on the link, the menu offers opening and copying it") {
    wxMenu menu;
    PopulateWorksheetContextMenu(*g_ws, menu, onLink.x + 2, onLink.y, false);
    REQUIRE(HasItem(menu, wxS("Open Link")));
    REQUIRE(HasItem(menu, wxS("Copy Link Address")));
    REQUIRE(HasItem(menu, wxS("Cut"))); // the editing entries stay
    REQUIRE(g_ws->GetContextMenuLink() == wxS("https://example.org/manual"));
  }
  THEN("beside it, it doesn't") {
    wxMenu menu;
    PopulateWorksheetContextMenu(*g_ws, menu, offLink.x + 2, offLink.y, false);
    REQUIRE_FALSE(HasItem(menu, wxS("Open Link")));
    REQUIRE(g_ws->GetContextMenuLink().empty());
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
  wxInitAllImageHandlers();

  g_bmp = new wxBitmap(800, 600);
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

  wxEntryCleanup();
  return result;
}
