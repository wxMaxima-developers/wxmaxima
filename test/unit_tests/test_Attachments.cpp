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
  Files attached to a worksheet (AttachmentCell, GC_TYPE_ATTACHMENT).

  The point of the format is that older wxMaxima versions still open such a
  worksheet and show a note in place of the attachment: so besides the round
  trips through a .wxmx, the clipboard's XML document and a .wxm, this pins
  what an old version gets to see -- a plain text cell whose text starts with
  that note -- and that the cell degrades to exactly that text cell when an
  old version has kept the attribute but dropped the file.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/ffile.h>
#include <wx/filename.h>
#include <wx/frame.h>
#include <wx/log.h>
#include <wx/mstream.h>
#include <wx/sstream.h>
#include <wx/wfstream.h>
#include <wx/xml/xml.h>
#include <wx/zipstrm.h>

#include "AttachmentSource.h"
#include "Configuration.h"
#include "MathParser.h"
#include "WXMXformat.h"
#include "WXMformat.h"
#include "cells/AttachmentCell.h"
#include "cells/CellList.h"
#include "cells/GroupCell.h"
#include "dialogs/LoggingMessageDialog.h"
#include "worksheet/Worksheet.h"

#include <memory>
#include <string>

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;
Worksheet *g_ws = nullptr;
wxFrame *g_frame = nullptr;

//! Some bytes no text conversion would leave alone: NULs, high bytes, CR LF
wxMemoryBuffer BinaryData() {
  wxMemoryBuffer data;
  for (int i = 0; i < 1000; i++)
    data.AppendByte(static_cast<char>((i * 37) & 0xFF));
  data.AppendByte('\r');
  data.AppendByte('\n');
  data.AppendByte('\0');
  return data;
}

bool SameData(const wxMemoryBuffer &a, const wxMemoryBuffer &b) {
  return (a.GetDataLen() == b.GetDataLen()) &&
    (memcmp(a.GetData(), b.GetData(), a.GetDataLen()) == 0);
}

//! An attachment cell, as Worksheet::InsertAttachment() makes it
std::unique_ptr<GroupCell> MakeAttachment(const wxString &name,
                                          const wxMemoryBuffer &data,
                                          const wxString &caption = {}) {
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_ATTACHMENT);
  group->AppendOutput(std::make_unique<AttachmentCell>(group.get(), g_cfg, name, data));
  if (!caption.IsEmpty())
    group->GetEditable()->SetValue(caption);
  return group;
}

//! The <cell> element of a document's first cell
const wxXmlNode *FirstCell(const wxXmlDocument &doc) {
  for (const wxXmlNode *node = doc.GetRoot()->GetChildren(); node; node = node->GetNext())
    if ((node->GetType() == wxXML_ELEMENT_NODE) && (node->GetName() == wxS("cell")))
      return node;
  return nullptr;
}

wxXmlDocument LoadXml(const wxString &xml) {
  const wxScopedCharBuffer utf8 = xml.utf8_str();
  wxMemoryInputStream in(utf8.data(), utf8.length());
  wxXmlDocument doc;
  REQUIRE(doc.Load(in));
  return doc;
}

//! The text of a .wxmx's content.xml
wxString ReadContentXml(const wxString &wxmx) {
  wxFileInputStream file(wxmx);
  wxZipInputStream zip(file);
  std::unique_ptr<wxZipEntry> entry;
  while ((entry.reset(zip.GetNextEntry()), entry))
    if (entry->GetName() == wxS("content.xml")) {
      wxStringOutputStream out(nullptr, wxConvUTF8);
      zip.Read(out);
      return out.GetString();
    }
  return {};
}
} // namespace

SCENARIO("An attachment survives a .wxmx") {
  const wxMemoryBuffer data = BinaryData();
  auto cells = MakeAttachment(wxS("measurements.csv"), data, wxS("Taken on Monday"));
  const wxString file = wxFileName::CreateTempFileName(wxS("wxm_attachment")) + wxS(".wxmx");

  REQUIRE(Format::ExportToWXMX(cells.get(), file, g_cfg, &g_ws->GetViewCellPointers(),
                               {}));
  const wxString content = ReadContentXml(file);
  REQUIRE(!content.IsEmpty());

  THEN("it is a text cell to older versions, starting with a note saying what is missing") {
    const wxXmlDocument doc = LoadXml(content);
    const wxXmlNode *cell = FirstCell(doc);
    REQUIRE(cell);
    CHECK(cell->GetAttribute(wxS("type")) == wxS("text"));
    CHECK(cell->GetAttribute(wxS("attachment")) == wxS("attachments/1/measurements.csv"));
    // What an old version reads: the <line> of the cell's <editor>
    wxString text;
    for (const wxXmlNode *editor = cell->GetChildren(); editor; editor = editor->GetNext())
      if (editor->GetName() == wxS("editor"))
        for (const wxXmlNode *line = editor->GetChildren(); line; line = line->GetNext())
          if (line->GetName() == wxS("line"))
            text = line->GetNodeContent();
    CHECK(text.StartsWith(wxS("[Attached file: measurements.csv")));
    CHECK(text.Contains(wxS("26.12")));
    CHECK(text.EndsWith(wxS("\nTaken on Monday")));
  }
  THEN("the document says it is version 1.6, so older versions warn") {
    CHECK(content.Contains(wxS("<wxMaximaDocument version=\"1.6\"")));
  }
  THEN("reading it back gives the same file and caption") {
    const wxXmlDocument doc = LoadXml(content);
    MathParser parser(g_cfg, AttachmentSource::FromWxmx(file));
    auto tree = parser.CreateTreeFromXMLNode(doc.GetRoot());
    REQUIRE(tree);
    REQUIRE(tree->GetGroupType() == GC_TYPE_ATTACHMENT);
    const AttachmentCell *attachment = tree->GetAttachment();
    REQUIRE(attachment);
    CHECK(attachment->GetFileName() == wxS("measurements.csv"));
    CHECK(SameData(attachment->GetData(), data));
    CHECK(tree->GetEditable()->GetValue() == wxS("Taken on Monday"));
    AND_THEN("saving it again writes the same XML") {
      CHECK(Format::CellsToXMLDocument(tree.get(), g_cfg) ==
            Format::CellsToXMLDocument(cells.get(), g_cfg));
    }
  }
  wxRemoveFile(file);
}

SCENARIO("A worksheet without attachments still says version 1.5") {
  // Older versions open it without a warning, as they did before.
  auto cell = std::make_unique<GroupCell>(g_cfg, GC_TYPE_TEXT, wxS("just text"));
  CHECK(Format::CellsToXMLDocument(cell.get(), g_cfg)
        .Contains(wxS("<wxMaximaDocument version=\"1.5\"")));
}

SCENARIO("Attachments travel inside the clipboard's XML document") {
  const wxMemoryBuffer data = BinaryData();
  CellListBuilder<GroupCell> tree;
  tree.Append(MakeAttachment(wxS("a.pdf"), data));
  tree.Append(MakeAttachment(wxS("a.pdf"), data, wxS("the same name again")));
  auto cells = tree.TakeHead();

  const wxString xml = Format::CellsToXMLDocument(cells.get(), g_cfg);
  THEN("two attachments of the same name get different places") {
    CHECK(xml.Contains(wxS("attachment=\"attachments/1/a.pdf\"")));
    CHECK(xml.Contains(wxS("attachment=\"attachments/2/a.pdf\"")));
  }
  THEN("both come back with their bytes") {
    auto copy = Format::TreeFromXMLDocument(xml, g_cfg);
    REQUIRE(copy);
    REQUIRE(copy->GetNext());
    for (const GroupCell &group : OnList(copy.get())) {
      REQUIRE(group.GetAttachment());
      CHECK(SameData(group.GetAttachment()->GetData(), data));
    }
    CHECK(copy->GetEditable()->GetValue().IsEmpty());
    CHECK(copy->GetNext()->GetEditable()->GetValue() == wxS("the same name again"));
  }
}

SCENARIO("An attachment whose file was lost becomes the text cell older versions show") {
  // wxMaxima 26.07 to 26.12 keep unknown attributes when saving, but write
  // only the files their cells ask for: such a file still names the
  // attachment, but doesn't contain it any more.
  const wxString xml =
    wxS("<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
        "<wxMaximaDocument version=\"1.5\" zoom=\"100\">\n"
        "<cell type=\"text\" attachment=\"attachments/1/lost.pdf\">\n"
        "<editor type=\"text\">\n<line>[Attached file: lost.pdf (1 KB). "
        "wxMaxima 26.12 and older cannot open attached files.]&#x0A;caption</line>\n"
        "</editor>\n</cell>\n"
        "<attachments>\n</attachments>\n"
        "</wxMaximaDocument>\n");
  auto tree = Format::TreeFromXMLDocument(xml, g_cfg);
  REQUIRE(tree);
  CHECK(tree->GetGroupType() == GC_TYPE_TEXT);
  CHECK(tree->GetEditable()->GetValue().StartsWith(wxS("[Attached file: lost.pdf")));
  CHECK(tree->GetEditable()->GetValue().EndsWith(wxS("\ncaption")));
  THEN("saving it doesn't keep naming a file that isn't there") {
    CHECK(!tree->ToXML().Contains(wxS("attachment=")));
  }
}

SCENARIO("A .wxm can't carry the file, but says what was attached") {
  auto cell = MakeAttachment(wxS("data.xlsx"), BinaryData(), wxS("Raw data"));
  const wxString wxm = Format::TreeToWXM(cell.get());
  CHECK(wxm.Contains(wxS("[wxMaxima: comment start ]")));
  CHECK(wxm.Contains(wxS("[Attached file: data.xlsx")));
  CHECK(wxm.Contains(wxS("Raw data")));
}

SCENARIO("Attachment names from a file can't escape the directory they are saved to") {
  CHECK(AttachmentCell::SanitizeName(wxS("attachments/3/report.pdf")) == wxS("report.pdf"));
  CHECK(AttachmentCell::SanitizeName(wxS("../../.bashrc")) == wxS("bashrc"));
  CHECK(AttachmentCell::SanitizeName(wxS("..\\..\\evil.exe.")) == wxS("evil.exe"));
  // MSW drops trailing dots and blanks in any order: "evil.exe ." is saved,
  // and run, as "evil.exe". Removing the blanks before the dots left
  // "evil.exe ", with the unknown extension "exe ".
  CHECK(AttachmentCell::SanitizeName(wxS("evil.exe .")) == wxS("evil.exe"));
  CHECK(AttachmentCell::SanitizeName(wxS("evil.exe. . ")) == wxS("evil.exe"));
  CHECK(AttachmentCell::SanitizeName(wxS(" . .bashrc")) == wxS("bashrc"));
  CHECK(AttachmentCell::SanitizeName(wxS(". .")) == wxS("attachment"));
  CHECK(AttachmentCell::SanitizeName(wxS("a:b*c?.txt")) == wxS("a_b_c_.txt"));
  CHECK(AttachmentCell::SanitizeName(wxS("..")) == wxS("attachment"));
  CHECK(AttachmentCell::SanitizeName(wxS("")) == wxS("attachment"));
  // A right-to-left override would display "evil\u202Efdp.exe" as "evilexe.pdf"
  CHECK(AttachmentCell::SanitizeName(wxString::FromUTF8("evil\xE2\x80\xAE" "fdp.exe")) ==
        wxS("evil_fdp.exe"));
  CHECK(AttachmentCell::SanitizeName(wxString::FromUTF8("a\xE2\x80\x8B" "b.pdf")) ==
        wxS("a_b.pdf"));
  CHECK(AttachmentCell::SanitizeName(wxString::FromUTF8("R\xC3\xA9sum\xC3\xA9.pdf")) ==
        wxString::FromUTF8("R\xC3\xA9sum\xC3\xA9.pdf"));
}

SCENARIO("Programs and scripts are only offered for saving, not opened") {
  CHECK(AttachmentCell::IsRiskyToOpen(wxS("setup.exe")));
  CHECK(AttachmentCell::IsRiskyToOpen(wxS("run.SH")));
  CHECK(AttachmentCell::IsRiskyToOpen(wxS("a.js")));
  CHECK(AttachmentCell::IsRiskyToOpen(wxS("no_extension")));
  CHECK(AttachmentCell::IsRiskyToOpen(wxS("macro.xlsm")));
  CHECK(AttachmentCell::IsRiskyToOpen(wxS("help.chm")));
  CHECK(AttachmentCell::IsRiskyToOpen(wxS("disk.iso")));
  CHECK(AttachmentCell::IsRiskyToOpen(wxS("x.settingcontent-ms")));
  // What MSW would save and run as "setup.exe"
  CHECK(AttachmentCell::IsRiskyToOpen(wxS("setup.exe ")));
  CHECK(AttachmentCell::IsRiskyToOpen(wxS("setup.exe .")));
  CHECK(AttachmentCell::IsRiskyToOpen(wxS("setup.exe. . ")));
  CHECK(!AttachmentCell::IsRiskyToOpen(wxS("report.pdf")));
  CHECK(!AttachmentCell::IsRiskyToOpen(wxS("data.csv")));
}

SCENARIO("Copying an attachment cell shares the file's bytes") {
  const wxMemoryBuffer data = BinaryData();
  auto cell = MakeAttachment(wxS("x.bin"), data);
  auto copy = cell->CopyList();
  REQUIRE(copy->GetAttachment());
  CHECK(copy->GetAttachment()->GetData().GetData() == data.GetData());
}

SCENARIO("A file dropped onto the worksheet is attached where it was dropped") {
  g_ws->ClearDocument();
  // Three cells, inserted in this order at the top: so first, second, third.
  GroupCell *third = g_ws->InsertGroupCells(
    std::make_unique<GroupCell>(g_cfg, GC_TYPE_TEXT, wxS("third")), nullptr);
  GroupCell *second = g_ws->InsertGroupCells(
    std::make_unique<GroupCell>(g_cfg, GC_TYPE_TEXT, wxS("second")), nullptr);
  GroupCell *first = g_ws->InsertGroupCells(
    std::make_unique<GroupCell>(g_cfg, GC_TYPE_TEXT, wxS("first")), nullptr);
  g_ws->RecalculateIfNeeded();
  REQUIRE(first->GetNext() == second);
  REQUIRE(second->GetNext() == third);
  REQUIRE(first->GetRect().GetHeight() > 2);
  REQUIRE(second->GetRect().GetTop() > first->GetRect().GetBottom());

  auto upperHalf = [](const GroupCell *cell) {
    return wxPoint(cell->GetRect().GetLeft() + 5, cell->GetRect().GetTop() + 1);
  };
  auto lowerHalf = [](const GroupCell *cell) {
    return wxPoint(cell->GetRect().GetLeft() + 5, cell->GetRect().GetBottom() - 1);
  };

  THEN("the upper half of a cell means: before it") {
    CHECK(g_ws->GroupBeforePoint(upperHalf(first)) == nullptr);
    CHECK(g_ws->GroupBeforePoint(upperHalf(second)) == first);
  }
  THEN("the lower half of a cell means: after it") {
    CHECK(g_ws->GroupBeforePoint(lowerHalf(first)) == first);
    CHECK(g_ws->GroupBeforePoint(lowerHalf(third)) == third);
  }
  THEN("the gap between two cells means: between them") {
    CHECK(g_ws->GroupBeforePoint(
            wxPoint(5, (first->GetRect().GetBottom() + second->GetRect().GetTop()) / 2))
          == first);
  }
  THEN("below the last cell means: at the end") {
    CHECK(g_ws->GroupBeforePoint(wxPoint(5, third->GetRect().GetBottom() + 1000)) == third);
  }
  THEN("an attachment dropped on the lower half of the second cell follows it") {
    const wxString file = wxFileName::CreateTempFileName(wxS("wxm_drop"));
    {
      wxFFile out(file, wxS("wb"));
      REQUIRE(out.IsOpened());
      const wxMemoryBuffer data = BinaryData();
      REQUIRE(out.Write(data.GetData(), data.GetDataLen()) == data.GetDataLen());
    }
    // Not scrolled, so window and document coordinates are the same.
    g_ws->MoveHCaretToDropPoint(lowerHalf(second));
    REQUIRE(g_ws->InsertAttachment(file));
    wxRemoveFile(file);
    GroupCell *attached = second->GetNext();
    REQUIRE(attached);
    CHECK(attached->GetGroupType() == GC_TYPE_ATTACHMENT);
    CHECK(attached->GetNext() == third);
    REQUIRE(attached->GetAttachment());
    CHECK(SameData(attached->GetAttachment()->GetData(), BinaryData()));
  }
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
  LoggingMessageDialog::SetNonInteractive(true);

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
