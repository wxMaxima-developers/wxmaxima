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
  The "Attachments and Plots" sidebar.

  Checks what it finds in a worksheet (attachments, plots, folded-away
  ones), how it labels them, that it notices changes -- and, the point of
  the design, that it does no work at all while it is hidden. Also prints
  how long one rescan of a large worksheet takes, which is the only work it
  does every second while it is shown.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/evtloop.h>
#include <wx/frame.h>
#include <wx/log.h>
#include <wx/mstream.h>
#include <wx/stopwatch.h>

#include "Configuration.h"
#include "cells/AttachmentCell.h"
#include "cells/CellList.h"
#include "cells/GroupCell.h"
#include "cells/ImgCell.h"
#include "cells/ImgCellBase.h"
#include "cells/LabelCell.h"
#include "cells/TextCell.h"
#include "sidebars/AttachmentsSidebar.h"
#include "worksheet/Worksheet.h"

#include <algorithm>
#include <iostream>

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
Configuration *g_cfg = nullptr;
Worksheet *g_ws = nullptr;
wxFrame *g_frame = nullptr;
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;

//! A 30x10 PNG, red
wxMemoryBuffer RedPng() {
  wxImage img(30, 10);
  img.SetRGB(wxRect(0, 0, 30, 10), 255, 0, 0);
  wxMemoryOutputStream mstream;
  img.SaveFile(mstream, wxBITMAP_TYPE_PNG);
  wxMemoryBuffer png;
  png.AppendData(mstream.GetOutputStreamBuffer()->GetBufferStart(),
                 mstream.GetSize());
  return png;
}

wxMemoryBuffer Bytes(std::size_t n) {
  wxMemoryBuffer data;
  data.SetDataLen(0);
  for (std::size_t i = 0; i < n; i++)
    data.AppendByte('x');
  return data;
}

//! A code cell whose output is a label and a plot
std::unique_ptr<GroupCell> PlotGroup(const wxString &input, const wxString &label) {
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, input);
  if (!label.IsEmpty())
    group->AppendOutput(std::make_unique<LabelCell>(group.get(), g_cfg, label));
  group->AppendOutput(std::make_unique<ImgCell>(group.get(), g_cfg, RedPng(),
                                                wxS("png")));
  return group;
}

//! An attachment cell
std::unique_ptr<GroupCell> AttachmentGroup(const wxString &name, std::size_t size) {
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_ATTACHMENT);
  group->AppendOutput(std::make_unique<AttachmentCell>(group.get(), g_cfg, name,
                                                       Bytes(size)));
  return group;
}

//! A code cell with some plain text output
std::unique_ptr<GroupCell> TextGroup(const wxString &input, int lines) {
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, input);
  group->AppendOutput(std::make_unique<LabelCell>(group.get(), g_cfg, wxS("(%o1)")));
  for (int i = 0; i < lines; i++)
    group->AppendOutput(std::make_unique<TextCell>(group.get(), g_cfg, wxS("x+1")));
  return group;
}

//! Runs the event loop, timers included, for this long
void RunEventLoopFor(long ms) {
  wxGUIEventLoop loop;
  wxEventLoopActivator activator(&loop);
  wxStopWatch watch;
  while (watch.Time() < ms) {
    while (loop.Pending())
      loop.Dispatch();
    wxTheApp->ProcessPendingEvents();
    wxMilliSleep(5);
  }
}

/*! A worksheet: text, an attachment, a plot with a label, a section with a
    plot without a label and a second attachment
*/
void BuildDocument() {
  g_ws->ClearDocument();
  GroupCell *pos = g_ws->GetTree();
  pos = g_ws->InsertGroupCells(TextGroup(wxS("x+1;"), 1), pos);
  pos = g_ws->InsertGroupCells(AttachmentGroup(wxS("data.csv"), 2048), pos);
  pos = g_ws->InsertGroupCells(PlotGroup(wxS("wxplot2d(sin(x),[x,0,5]);"),
                                         wxS("(%t3)")), pos);
  pos = g_ws->InsertGroupCells(
    std::make_unique<GroupCell>(g_cfg, GC_TYPE_SECTION, wxS("More")), pos);
  pos = g_ws->InsertGroupCells(PlotGroup(wxS("wxdraw2d(explicit(x^2,x,0,1))$"),
                                         wxEmptyString), pos);
  g_ws->InsertGroupCells(AttachmentGroup(wxS("notes.pdf"), 10), pos);
}

GroupCell *FindSection() {
  for (GroupCell &group : OnList(g_ws->GetTree()))
    if (group.GetGroupType() == GC_TYPE_SECTION)
      return &group;
  return nullptr;
}
} // namespace

SCENARIO("Collect() finds attachments and images in document order") {
  BuildDocument();
  const auto items = AttachmentsSidebar::Collect(g_ws->GetTree());
  REQUIRE(items.size() == 4);
  CHECK(items[0].kind == AttachmentsSidebar::Kind::Attachment);
  CHECK(items[1].kind == AttachmentsSidebar::Kind::Image);
  CHECK(items[2].kind == AttachmentsSidebar::Kind::Image);
  CHECK(items[3].kind == AttachmentsSidebar::Kind::Attachment);
  THEN("a plot without a label, which sits in the label slot, is found too") {
    CHECK(items[2].cell == items[2].group->GetLabel());
  }
  WHEN("the section is folded") {
    GroupCell *section = FindSection();
    REQUIRE(section);
    REQUIRE(section->Fold() == section);
    REQUIRE(section->GetHiddenTree());
    THEN("what it hides is still listed") {
      CHECK(AttachmentsSidebar::Collect(g_ws->GetTree()).size() == 4);
    }
    section->Unfold();
  }
  THEN("an empty worksheet has nothing") {
    CHECK(AttachmentsSidebar::Collect(nullptr).empty());
  }
}

SCENARIO("Entries are labelled") {
  BuildDocument();
  const auto items = AttachmentsSidebar::Collect(g_ws->GetTree());
  REQUIRE(items.size() == 4);
  THEN("an attachment shows its name and size") {
    CHECK(AttachmentsSidebar::AttachmentText(items[0].cell) == wxS("data.csv (2.0 KB)"));
  }
  THEN("a plot shows its output label, without the parentheses") {
    CHECK(AttachmentsSidebar::ImageLabel(items[1].group, items[1].cell) == wxS("%t3"));
  }
  THEN("a plot without a label shows the start of its input") {
    CHECK(AttachmentsSidebar::ImageLabel(items[2].group, items[2].cell) ==
          wxS("wxdraw2d(explicit(x^2,x") + wxString(wxUniChar(0x2026)));
  }
}

SCENARIO("A plot made into a file the user named is labelled with that file's name") {
  auto group = PlotGroup(wxS("wxdraw2d(file_name=\"parabola\", explicit(x^2,x,0,1))$"),
                         wxS("(%t7)"));
  const auto items = AttachmentsSidebar::Collect(group.get());
  REQUIRE(items.size() == 1);
  auto *image = dynamic_cast<ImgCell *>(items[0].cell);
  REQUIRE(image);
  THEN("without a file name it is the output label") {
    CHECK(AttachmentsSidebar::ImageLabel(items[0].group, image) == wxS("%t7"));
  }
  WHEN("the file it was loaded from is known") {
    image->SetOrigImageFile(wxS("/home/someone/plots/parabola.png"));
    THEN("the label is its name, without the directory") {
      CHECK(image->GetFileName() == wxS("parabola.png"));
      CHECK(AttachmentsSidebar::ImageLabel(items[0].group, image) == wxS("parabola.png"));
    }
    THEN("a copy keeps it") {
      const auto copy = image->Copy(items[0].group);
      CHECK(dynamic_cast<const ImgCellBase &>(*copy).GetFileName() == wxS("parabola.png"));
    }
    THEN("a .wxmx keeps the name, but the directory only if asked to") {
      g_cfg->SaveImgFileName(false);
      const wxString xml = image->ToXML();
      CHECK(xml.Contains(wxS("fileName=\"parabola.png\"")));
      CHECK(!xml.Contains(wxS("/home/someone")));
    }
  }
}

SCENARIO("Thumbnails fill the space they get") {
  constexpr int label = 15;
  constexpr int margin = 4;
  constexpr int maxWidth = 256;
  constexpr int minWidth = 96;
  WHEN("the sidebar is narrow") {
    const auto layout = AttachmentsSidebar::FitThumbnails(wxSize(200, 800), label,
                                                          margin, maxWidth, minWidth);
    THEN("there is one column, as wide as the sidebar") {
      CHECK(layout.columns == 1);
      CHECK(layout.thumbnail.x == 192);
      CHECK(layout.thumbnail.y == 144);
    }
  }
  WHEN("the sidebar is wide") {
    const auto layout = AttachmentsSidebar::FitThumbnails(wxSize(600, 800), label,
                                                          margin, maxWidth, minWidth);
    THEN("the thumbnails share it in columns no wider than the maximum") {
      CHECK(layout.columns == 3);
      CHECK(layout.thumbnail.x <= maxWidth);
      CHECK(layout.columns * (layout.thumbnail.x + 2 * margin) <= 600);
    }
  }
  WHEN("the sidebar is a strip below the worksheet") {
    const auto layout = AttachmentsSidebar::FitThumbnails(wxSize(1000, 160), label,
                                                          margin, maxWidth, minWidth);
    THEN("a row of thumbnails fits its height, and as many as fit are shown") {
      CHECK(layout.thumbnail.y + label + 3 * margin <= 160);
      CHECK(layout.columns * (layout.thumbnail.x + 2 * margin) <= 1000);
      CHECK(layout.columns >= 5);
    }
  }
  WHEN("the strip is too low for a useful thumbnail") {
    const auto layout = AttachmentsSidebar::FitThumbnails(wxSize(1000, 60), label,
                                                          margin, maxWidth, minWidth);
    THEN("they keep a usable size, and the list scrolls") {
      CHECK(layout.thumbnail.x >= minWidth);
    }
  }
}

SCENARIO("Resizing the sidebar resizes its thumbnails and can put the sections side by side") {
  BuildDocument();
  auto *sidebar = new AttachmentsSidebar(g_frame, g_ws);
  g_frame->Show();
  sidebar->SetSize(wxSize(250, 700));
  sidebar->Layout();
  sidebar->SetActive(true);
  REQUIRE(sidebar->GetImageCount() == 2);
  CHECK(!sidebar->IsHorizontal());
  CHECK(sidebar->GetColumns() == 1);
  CHECK(!sidebar->RenderPendingThumbnails(10000));
  REQUIRE(sidebar->HasThumbnail(0));
  const wxSize narrow = sidebar->ThumbnailSize();
  WHEN("it is made wider") {
    // Inactive while the size event arrives: an active sidebar starts
    // rendering the new thumbnails resizeDelayMs after the resize, and on a
    // slow or loaded machine (seen on the Windows ARM CI job) the event loop
    // below can take that long, so the check that the old thumbnail no
    // longer counts would race the renderer. The layout follows the size
    // either way; RenderPendingThumbnails() below does the rendering.
    sidebar->SetActive(false);
    sidebar->SetSize(wxSize(500, 700));
    sidebar->Layout();
    RunEventLoopFor(100);
    THEN("the thumbnails grow or get more columns, and are rendered again") {
      CHECK(((sidebar->ThumbnailSize().x > narrow.x) || (sidebar->GetColumns() > 1)));
      CHECK(!sidebar->HasThumbnail(0));
      CHECK(!sidebar->RenderPendingThumbnails(10000));
      CHECK(sidebar->HasThumbnail(0));
      CHECK(sidebar->HasThumbnail(1));
    }
  }
  WHEN("it is docked below the worksheet") {
    sidebar->SetSize(wxSize(1000, 200));
    sidebar->Layout();
    RunEventLoopFor(100);
    THEN("attachments and plots are side by side, the thumbnails in a row") {
      CHECK(sidebar->IsHorizontal());
      CHECK(sidebar->GetColumns() > 1);
    }
  }
  sidebar->SetActive(false);
  sidebar->Destroy();
}

SCENARIO("A hidden sidebar does no work at all") {
  BuildDocument();
  auto *sidebar = new AttachmentsSidebar(g_frame, g_ws);
  sidebar->Hide();
  WHEN("the worksheet has attachments and plots and time passes") {
    RunEventLoopFor(2500);
    THEN("it never looked at the worksheet, and lists nothing") {
      CHECK(!sidebar->IsActive());
      CHECK(sidebar->GetScanCount() == 0);
      CHECK(sidebar->GetImageCount() == 0);
    }
  }
  WHEN("it is shown, and hidden again") {
    sidebar->Show();
    sidebar->SetActive(true);
    REQUIRE(sidebar->GetScanCount() == 1);
    sidebar->Hide();
    THEN("hiding it deactivates it (wxEVT_SHOW)") {
      CHECK(!sidebar->IsActive());
    }
    const std::size_t scans = sidebar->GetScanCount();
    RunEventLoopFor(2500);
    THEN("it stops scanning") {
      CHECK(sidebar->GetScanCount() == scans);
    }
  }
  sidebar->Destroy();
}

SCENARIO("A shown sidebar lists the worksheet and follows its changes") {
  BuildDocument();
  auto *sidebar = new AttachmentsSidebar(g_frame, g_ws);
  g_frame->Show();
  sidebar->SetSize(wxSize(300, 600));
  sidebar->SetActive(true);
  REQUIRE(sidebar->GetAttachmentCount() == 2);
  REQUIRE(sidebar->GetImageCount() == 2);
  CHECK(sidebar->GetAttachmentText(1) == wxS("notes.pdf (10 B)"));
  CHECK(sidebar->GetImageLabel(0) == wxS("%t3"));

  THEN("thumbnails are rendered afterwards, at the thumbnail size") {
    CHECK(!sidebar->HasThumbnail(0));
    CHECK(!sidebar->RenderPendingThumbnails(10000));
    CHECK(sidebar->HasThumbnail(0));
    CHECK(sidebar->HasThumbnail(1));
  }
  THEN("an unchanged worksheet doesn't rebuild the lists") {
    CHECK(!sidebar->UpdateIfChanged());
  }
  WHEN("a plot is deleted") {
    GroupCell *plot = AttachmentsSidebar::Collect(g_ws->GetTree())[1].group;
    g_ws->DeleteRegion(plot, plot);
    THEN("the next scan notices") {
      CHECK(sidebar->UpdateIfChanged());
      CHECK(sidebar->GetImageCount() == 1);
      CHECK(sidebar->GetAttachmentCount() == 2);
    }
  }
  WHEN("a plot is replaced by a new one, as re-evaluating does") {
    GroupCell *group = AttachmentsSidebar::Collect(g_ws->GetTree())[1].group;
    group->RemoveOutput();
    group->AppendOutput(std::make_unique<ImgCell>(group, g_cfg, RedPng(), wxS("png")));
    THEN("the next scan notices") {
      CHECK(sidebar->UpdateIfChanged());
      CHECK(sidebar->GetImageCount() == 2);
    }
  }
  WHEN("a cell gets another image, as \"Change Image\" does") {
    CHECK(!sidebar->RenderPendingThumbnails(10000));
    const std::vector<AttachmentsSidebar::Item> items =
      AttachmentsSidebar::Collect(g_ws->GetTree());
    for (const auto &item : items)
      if (item.cell->GetType() == MC_TYPE_IMAGE) {
        dynamic_cast<ImgCell &>(*item.cell).SetBitmap(wxBitmap(20, 10));
        break;
      }
    THEN("its old thumbnail isn't shown any more") {
      CHECK(sidebar->UpdateIfChanged());
      CHECK(!(sidebar->HasThumbnail(0) && sidebar->HasThumbnail(1)));
    }
  }
  WHEN("the timer runs") {
    const std::size_t scans = sidebar->GetScanCount();
    RunEventLoopFor(2500);
    THEN("it rescans about once a second and renders the thumbnails") {
      CHECK(sidebar->GetScanCount() > scans);
      CHECK(sidebar->HasThumbnail(1));
    }
  }
  sidebar->SetActive(false);
  sidebar->Destroy();
}

SCENARIO("Empty sections are hidden") {
  auto *sidebar = new AttachmentsSidebar(g_frame, g_ws);
  WHEN("the worksheet has neither attachments nor plots") {
    g_ws->ClearDocument();
    g_ws->InsertGroupCells(TextGroup(wxS("x+1;"), 1), g_ws->GetTree());
    sidebar->SetActive(true);
    THEN("only the hint is shown") {
      CHECK(sidebar->EmptyHintShown());
      CHECK(!sidebar->AttachmentSectionShown());
      CHECK(!sidebar->ImageSectionShown());
    }
    AND_WHEN("a plot is added") {
      g_ws->InsertGroupCells(PlotGroup(wxS("plot;"), wxS("(%t2)")),
                             g_ws->GetLastCellInWorksheet());
      REQUIRE(sidebar->UpdateIfChanged());
      THEN("the plots section appears, the attachments section stays hidden") {
        CHECK(!sidebar->EmptyHintShown());
        CHECK(!sidebar->AttachmentSectionShown());
        CHECK(sidebar->ImageSectionShown());
      }
    }
  }
  WHEN("the worksheet has both") {
    BuildDocument();
    sidebar->SetActive(true);
    sidebar->UpdateIfChanged();
    THEN("both sections are shown") {
      CHECK(!sidebar->EmptyHintShown());
      CHECK(sidebar->AttachmentSectionShown());
      CHECK(sidebar->ImageSectionShown());
    }
  }
  sidebar->SetActive(false);
  sidebar->Destroy();
}

SCENARIO("A click selects the cell in the worksheet") {
  BuildDocument();
  auto *sidebar = new AttachmentsSidebar(g_frame, g_ws);
  sidebar->SetActive(true);
  const auto items = AttachmentsSidebar::Collect(g_ws->GetTree());
  WHEN("the plot inside a folded section is chosen") {
    GroupCell *section = FindSection();
    REQUIRE(section->Fold() == section);
    sidebar->GoTo(AttachmentsSidebar::Kind::Image, 1);
    THEN("the section is unfolded and the plot selected") {
      CHECK(!section->GetHiddenTree());
      CHECK(g_ws->GetSelectionStart() == items[2].cell);
    }
  }
  WHEN("an attachment is chosen") {
    sidebar->GoTo(AttachmentsSidebar::Kind::Attachment, 0);
    THEN("it is selected, so the worksheet's attachment commands apply to it") {
      CHECK(g_ws->GetSelectedAttachment() == items[0].cell);
    }
  }
  sidebar->SetActive(false);
  sidebar->Destroy();
}

SCENARIO("The context menu offers what is known about an entry") {
  using Action = AttachmentsSidebar::Action;
  using Kind = AttachmentsSidebar::Kind;
  const auto has = [](const std::vector<Action> &actions, Action action) {
    return std::find(actions.begin(), actions.end(), action) != actions.end();
  };
  BuildDocument();
  auto *sidebar = new AttachmentsSidebar(g_frame, g_ws);
  sidebar->SetActive(true);
  const auto items = AttachmentsSidebar::Collect(g_ws->GetTree());
  REQUIRE(items.size() == 4);
  auto *image = dynamic_cast<ImgCell *>(items[1].cell);
  REQUIRE(image);

  THEN("an attachment can be opened, saved, and its name copied") {
    const auto actions = sidebar->ContextMenuActions(Kind::Attachment, 0);
    CHECK(actions == std::vector<Action>{Action::Open, Action::SaveAs,
                                         Action::CopyFileName, Action::CopyUuid});
    CHECK(sidebar->TextToCopy(Kind::Attachment, 0, Action::CopyFileName) ==
          wxS("data.csv"));
  }
  THEN("a plot made into a temporary file offers no file name or path") {
    const auto actions = sidebar->ContextMenuActions(Kind::Image, 0);
    CHECK(actions == std::vector<Action>{Action::CopyImage, Action::SaveImage,
                                         Action::ShowEnlarged, Action::CopyUuid});
  }
  WHEN("the image was loaded from a file") {
    image->SetOrigImageFile(wxS("/home/someone/plots/parabola.png"));
    AND_WHEN("the worksheet saves image file names") {
      g_cfg->SaveImgFileName(true);
      THEN("its name and path can be copied") {
        const auto actions = sidebar->ContextMenuActions(Kind::Image, 0);
        CHECK(has(actions, Action::CopyFileName));
        CHECK(has(actions, Action::CopyPath));
        CHECK(sidebar->TextToCopy(Kind::Image, 0, Action::CopyFileName) ==
              wxS("parabola.png"));
        CHECK(sidebar->TextToCopy(Kind::Image, 0, Action::CopyPath) ==
              wxS("/home/someone/plots/parabola.png"));
      }
    }
    AND_WHEN("the worksheet doesn't save where images came from") {
      g_cfg->SaveImgFileName(false);
      THEN("its name can be copied, but not its path") {
        const auto actions = sidebar->ContextMenuActions(Kind::Image, 0);
        CHECK(has(actions, Action::CopyFileName));
        CHECK(!has(actions, Action::CopyPath));
        CHECK(sidebar->TextToCopy(Kind::Image, 0, Action::CopyPath).IsEmpty());
      }
    }
  }
  WHEN("the UUID of an image is asked for") {
    g_ws->SetSaved(true);
    const wxString uuid = sidebar->TextToCopy(Kind::Image, 0, Action::CopyUuid);
    THEN("the image gets one that finds it again, and the worksheet must be saved") {
      CHECK(!uuid.IsEmpty());
      CHECK(g_ws->FindCellByUUID(uuid) == items[1].cell);
      CHECK(!g_ws->IsSaved());
      CHECK(sidebar->TextToCopy(Kind::Image, 0, Action::CopyUuid) == uuid);
    }
  }
  WHEN("the UUID of an attachment is asked for") {
    const wxString uuid = sidebar->TextToCopy(Kind::Attachment, 0, Action::CopyUuid);
    THEN("it is the one of its group, which is what a .wxmx saves") {
      CHECK(!uuid.IsEmpty());
      CHECK(uuid == items[0].group->GetUUID());
    }
  }
  WHEN("an entry's cell is deleted") {
    // No undo buffer: the cells are destroyed, not kept for undo
    g_ws->DeleteRegion(items[0].group, items[0].group, nullptr);
    THEN("its menu is empty and its actions do nothing") {
      CHECK(sidebar->ContextMenuActions(Kind::Attachment, 0).empty());
      CHECK(!sidebar->DoAction(Kind::Attachment, 0, Action::CopyFileName));
      CHECK(sidebar->TextToCopy(Kind::Attachment, 0, Action::CopyUuid).IsEmpty());
    }
  }
  WHEN("a number is out of range") {
    THEN("there is no menu") {
      CHECK(sidebar->ContextMenuActions(Kind::Image, 99).empty());
      CHECK(sidebar->ContextMenuActions(Kind::Attachment, -1).empty());
    }
  }
  sidebar->SetActive(false);
  sidebar->Destroy();
}

SCENARIO("How long a rescan of a large worksheet takes") {
  // 3000 code cells with 20 output cells each, and 100 plots: the work a
  // shown sidebar does once a second when nothing changed.
  g_ws->ClearDocument();
  GroupCell *pos = g_ws->GetTree();
  for (int i = 0; i < 3000; i++) {
    pos = g_ws->InsertGroupCells(TextGroup(wxS("f(x);"), 20), pos);
    if (i % 30 == 0)
      pos = g_ws->InsertGroupCells(PlotGroup(wxS("plot;"), wxS("(%t1)")), pos);
  }
  auto *sidebar = new AttachmentsSidebar(g_frame, g_ws);
  sidebar->SetActive(true);
  REQUIRE(sidebar->GetImageCount() == 100);
  constexpr int runs = 20;
  wxStopWatch watch;
  for (int i = 0; i < runs; i++)
    CHECK(!sidebar->UpdateIfChanged());
  const double ms = static_cast<double>(watch.TimeInMicro().ToDouble()) / 1000.0 / runs;
  std::cout << "Rescanning 3100 cells (63000 output cells, 100 plots) took "
            << ms << " ms\n";
  // A generous bound, so a slow CI runner doesn't fail: it is ~1 ms here.
  CHECK(ms < 250);
  sidebar->SetActive(false);
  sidebar->Destroy();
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
  wxInitAllImageHandlers();

  g_bmp = new wxBitmap(400, 400);
  g_dc = new wxMemoryDC();
  g_dc->SelectObject(*g_bmp);
  g_cfg = new Configuration(g_dc);
  g_cfg->SetZoomFactor(1.0);
  g_frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  g_ws = new Worksheet(g_frame, wxID_ANY, g_cfg, wxDefaultPosition,
                       wxDefaultSize, /*reactToEvents=*/false);
  g_cfg->SetWorkSheet(g_ws);

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
