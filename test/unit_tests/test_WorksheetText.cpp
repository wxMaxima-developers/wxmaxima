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
//  You should have received a copy of the GNU General Public License
//  along with this program; if not, write to the Free Software
//  Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA
//
//  SPDX-License-Identifier: GPL-2.0+

/*! \file
  Tests for --print-wxm and --textdiff (src/WorksheetText.cpp).

  --print-wxm reads a .wxmx's XML without making any cells, so that it works
  without a display. That is a second reader beside MathParser, and the one
  thing it must never do is disagree with the first: the main test here
  opens every worksheet among the tests both ways and checks that the text
  is exactly what saving the worksheet as .wxm writes.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/dir.h>
#include <wx/ffile.h>
#include <wx/filename.h>
#include <wx/frame.h>
#include <wx/image.h>
#include <wx/log.h>
#include <wx/regex.h>
#include <wx/sstream.h>
#include <wx/tokenzr.h>
#include <wx/wfstream.h>
#include <wx/xml/xml.h>
#include <wx/zipstrm.h>

#include "Configuration.h"
#include "MathParser.h"
#include "WXMformat.h"
#include "WorksheetText.h"
#include "cells/CellList.h"
#include "cells/GroupCell.h"
#include "worksheet/Worksheet.h"

#include <memory>
#include <vector>

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

using namespace wxm::worksheettext;

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;
Worksheet *g_ws = nullptr;
wxFrame *g_frame = nullptr;

//! Every .wxmx among the tests, except those that are broken on purpose
std::vector<wxString> TestWorksheets() {
  std::vector<wxString> result;
  wxArrayString files;
  wxDir::GetAllFiles(wxS(WXM_TEST_DIR), &files, wxS("*.wxmx"));
  for (const auto &file : files)
    if (!wxFileName(file).GetName().StartsWith(wxS("corrupt_")))
      result.push_back(file);
  return result;
}

//! A .wxmx opened the way wxMaxima opens it: through MathParser, into cells
std::unique_ptr<GroupCell> LoadWithCells(const wxString &file) {
  wxFFileInputStream in(file);
  wxZipInputStream zip(in);
  std::unique_ptr<wxZipEntry> entry;
  while ((entry.reset(zip.GetNextEntry()), entry) &&
         (entry->GetName(wxPATH_UNIX) != wxS("content.xml"))) {
  }
  REQUIRE(entry);
  wxXmlDocument doc;
#if wxCHECK_VERSION(3, 3, 0)
  REQUIRE(doc.Load(zip, wxXMLDOC_KEEP_WHITESPACE_NODES));
#else
  REQUIRE(doc.Load(zip, wxS("UTF-8"), wxXMLDOC_KEEP_WHITESPACE_NODES));
#endif
  MathParser parser(g_cfg, AttachmentSource::FromWxmx(file));
  return parser.CreateTreeFromXMLNode(doc.GetRoot());
}

wxString ReadFile(const wxString &file) {
  wxFFile in(file, wxS("rb"));
  wxString text;
  in.ReadAll(&text, wxConvUTF8);
  return text;
}
} // namespace

SCENARIO("--print-wxm prints exactly what saving as .wxm writes") {
  const auto worksheets = TestWorksheets();
  REQUIRE(worksheets.size() >= 5);
  for (const auto &file : worksheets) {
    GIVEN(file) {
      wxString error;
      const auto text = FileToWXM(file, &error);
      INFO(error);
      REQUIRE(text);

      // What File > Save As .wxm writes: the worksheet's own exporter
      g_ws->ClearDocument();
      g_ws->InsertGroupCells(LoadWithCells(file));
      const wxString saved = wxFileName::CreateTempFileName(wxS("wxmtext")) + wxS(".wxm");
      REQUIRE(g_ws->ExportToMAC(saved));
      wxString expected = ReadFile(saved);
      wxRemoveFile(saved);
      // wxTextFile writes the platform's line endings
      expected.Replace(wxS("\r\n"), wxS("\n"));
      CHECK(*text == expected);
    }
  }
}

SCENARIO("Saving as .wxm keeps a line that holds half a surrogate pair") {
  // wxTextFile::Write() leaves out a line it can't convert: half a surrogate
  // pair (where wxString is UTF-16, MS Windows) or a number beyond U+10FFFF.
  // Where wxString is UTF-32 half a pair was written as bytes that are no
  // UTF-8, so the whole file could no longer be read as such.
  const wxString half(wxUniChar(0xD800));
  const wxString line = wxS("a: 1$ /* ") + half + wxS(" */");
  g_ws->ClearDocument();
  g_ws->InsertGroupCells(std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, line));
  const wxString base = wxFileName::CreateTempFileName(wxS("wxmtext"));
  const wxString saved = base + wxS(".wxm");
  REQUIRE(g_ws->ExportToMAC(saved));
  const wxString contents = ReadFile(saved);
  wxRemoveFile(saved);
  wxRemoveFile(base);
  CHECK(contents.Contains(wxS("a: 1$ /* ") + wxString(wxUniChar(0xFFFD)) + wxS(" */")));
}

SCENARIO("A text file is printed as it is") {
  const wxString file = wxFileName::CreateTempFileName(wxS("wxmtext"));
  {
    wxFFile out(file, wxS("wb"));
    out.Write(wxString(wxS("a;\r\nb; /* \u00e4 */\n")), wxConvUTF8);
  }
  const auto text = FileToWXM(file);
  wxRemoveFile(file);
  REQUIRE(text);
  CHECK(*text == wxS("a;\nb; /* \u00e4 */\n"));
}

SCENARIO("A file that can't be read is reported") {
  wxString error;
  CHECK_FALSE(FileToWXM(wxS("/this/file/does/not/exist.wxmx"), &error));
  CHECK_FALSE(error.IsEmpty());
}

SCENARIO("Old soft line breaks and folded cells come out as a .wxm has them") {
  // A '\r' in a line is an old version's soft line break: a space.
  const wxString xml = wxS(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
    "<wxMaximaDocument version=\"1.5\" zoom=\"100\">\n"
    "<cell type=\"section\" sectioning_level=\"2\">\n"
    "<editor type=\"section\">\n<line>Head</line>\n</editor>\n"
    "<fold>\n"
    "<cell type=\"text\">\n<editor type=\"text\">\n"
    "<line>one&#013;two</line>\n<line><b>bold</b> */ x:2$</line>\n"
    "</editor>\n</cell>\n"
    "<cell type=\"code\" hide=\"true\" question1=\"q?\" answer1=\"yes;\" auto_answer=\"yes\">\n"
    "<input>\n<editor type=\"input\">\n<line>a:1;</line>\n</editor>\n</input>\n"
    "<output>\n<mth><lbl>(%o1) </lbl><n>1</n></mth></output>\n"
    "</cell>\n"
    "</fold>\n"
    "</cell>\n"
    "<cell type=\"unknowntype\"><editor type=\"text\"><line>dropped</line></editor></cell>\n"
    "</wxMaximaDocument>\n");
  const auto text = ContentXMLToWXM(xml, wxEmptyString);
  REQUIRE(text);

  // The same through MathParser and the cells
  wxXmlDocument doc;
  wxStringInputStream in(xml);
#if wxCHECK_VERSION(3, 3, 0)
  REQUIRE(doc.Load(in, wxXMLDOC_KEEP_WHITESPACE_NODES));
#else
  REQUIRE(doc.Load(in, wxS("UTF-8"), wxXMLDOC_KEEP_WHITESPACE_NODES));
#endif
  MathParser parser(g_cfg);
  auto tree = parser.CreateTreeFromXMLNode(doc.GetRoot());
  REQUIRE(tree);
  std::vector<Format::WXMCell> cells;
  for (auto &cell : OnList(tree.get()))
    cells.push_back(Format::ToWXMCell(&cell));
  CHECK(*text == Format::DocumentToWXM(cells));

  CHECK(text->Contains(wxS("one two\n")));
  CHECK_FALSE(text->Contains(wxS("dropped")));
  CHECK(text->Contains(wxS("/* [wxMaxima: fold    start ] */")));
  CHECK(text->Contains(wxS("/* [wxMaxima: autoanswer    ] */")));
}

SCENARIO("Content that isn't a wxMaxima document is refused") {
  wxString error;
  CHECK_FALSE(ContentXMLToWXM(wxS("<html/>"), wxEmptyString, &error));
  CHECK_FALSE(error.IsEmpty());
  CHECK_FALSE(ContentXMLToWXM(wxS("not xml at all <"), wxEmptyString));
}

SCENARIO("A unified diff looks as diff -u prints it") {
  GIVEN("two equal texts") {
    THEN("there is no diff") {
      CHECK(UnifiedDiff(wxS("a\nb\n"), wxS("a\nb\n"), wxS("x"), wxS("y")).IsEmpty());
      CHECK(UnifiedDiff(wxEmptyString, wxEmptyString, wxS("x"), wxS("y")).IsEmpty());
    }
  }
  GIVEN("a changed line among others") {
    const wxString from = wxS("1\n2\n3\n4\n5\n6\n7\n8\n9\n");
    const wxString to = wxS("1\n2\n3\n4\nfive\n6\n7\n8\n9\n");
    THEN("it is shown with three lines of context") {
      CHECK(UnifiedDiff(from, to, wxS("a"), wxS("b")) ==
            wxS("--- a\n+++ b\n@@ -2,7 +2,7 @@\n 2\n 3\n 4\n-5\n+five\n 6\n 7\n 8\n"));
    }
    THEN("the context can be changed") {
      CHECK(UnifiedDiff(from, to, wxS("a"), wxS("b"), 0) ==
            wxS("--- a\n+++ b\n@@ -5 +5 @@\n-5\n+five\n"));
    }
  }
  GIVEN("changes far apart") {
    wxString from;
    for (int i = 1; i <= 20; i++)
      from << i << wxS("\n");
    wxString to = from;
    to.Replace(wxS("\n2\n"), wxS("\n2b\n"));
    to.Replace(wxS("\n19\n"), wxS("\n19b\n"));
    THEN("they are two hunks") {
      const wxString diff = UnifiedDiff(from, to, wxS("a"), wxS("b"));
      CHECK(diff.Contains(wxS("@@ -1,5 +1,5 @@\n")));
      CHECK(diff.Contains(wxS("@@ -16,5 +16,5 @@\n")));
    }
  }
  GIVEN("lines only added, or only removed") {
    THEN("the empty side's range names the line before it") {
      CHECK(UnifiedDiff(wxEmptyString, wxS("a\n"), wxS("x"), wxS("y")) ==
            wxS("--- x\n+++ y\n@@ -0,0 +1 @@\n+a\n"));
      CHECK(UnifiedDiff(wxS("a\nb\n"), wxS("a\n"), wxS("x"), wxS("y"), 0) ==
            wxS("--- x\n+++ y\n@@ -2 +1,0 @@\n-b\n"));
    }
  }
  GIVEN("a block of changed lines") {
    THEN("its old lines come before its new ones") {
      CHECK(UnifiedDiff(wxS("a\nb\nc\n"), wxS("x\nb\ny\n"), wxS("1"), wxS("2"), 0) ==
            wxS("--- 1\n+++ 2\n@@ -1 +1 @@\n-a\n+x\n@@ -3 +3 @@\n-c\n+y\n"));
      CHECK(UnifiedDiff(wxS("a\nb\n"), wxS("x\ny\n"), wxS("1"), wxS("2")) ==
            wxS("--- 1\n+++ 2\n@@ -1,2 +1,2 @@\n-a\n-b\n+x\n+y\n"));
    }
  }
  GIVEN("a newline added at the end") {
    THEN("that is a change, and the line without one is marked") {
      CHECK(UnifiedDiff(wxS("a\nb"), wxS("a\nb\n"), wxS("1"), wxS("2")) ==
            wxS("--- 1\n+++ 2\n@@ -1,2 +1,2 @@\n a\n-b\n"
                "\\ No newline at end of file\n+b\n"));
    }
  }
  GIVEN("two unrelated texts of some thousand lines") {
    wxString from, to;
    for (int i = 0; i < 3000; i++) {
      from << wxS("a") << i << wxS("\n");
      to << wxS("b") << i << wxS("\n");
    }
    THEN("all of the one is replaced by all of the other") {
      const wxString diff = UnifiedDiff(from, to, wxS("1"), wxS("2"));
      CHECK(diff.StartsWith(wxS("--- 1\n+++ 2\n@@ -1,3000 +1,3000 @@\n-a0\n")));
      CHECK(diff.EndsWith(wxS("+b2999\n")));
    }
  }
}

SCENARIO("The command line runs only what it was asked for") {
  CHECK_FALSE(IsRequested({wxS("wxmaxima"), wxS("a.wxmx")}));
  CHECK_FALSE(IsRequested({wxS("wxmaxima"), wxS("--"), wxS("--print-wxm")}));
  CHECK(IsRequested({wxS("wxmaxima"), wxS("--print-wxm"), wxS("a.wxmx")}));
  CHECK(IsRequested({wxS("wxmaxima"), wxS("a.wxmx"), wxS("--textdiff"), wxS("b.wxmx")}));
  CHECK_FALSE(RunIfRequested({wxS("wxmaxima"), wxS("a.wxmx")}));

  const wxString out = wxFileName::CreateTempFileName(wxS("wxmtext"));
  const auto worksheets = TestWorksheets();
  REQUIRE(worksheets.size() >= 2);
  WHEN("a worksheet is compared with itself") {
    CHECK(RunIfRequested({wxS("wxmaxima"), wxS("--textdiff"), wxS("--output"), out,
                          worksheets[0], worksheets[0]}) == Same);
    THEN("there is no output") {
      CHECK(ReadFile(out).IsEmpty());
    }
  }
  WHEN("two worksheets are compared") {
    CHECK(RunIfRequested({wxS("wxmaxima"), wxS("--textdiff"), wxS("--output"), out,
                          worksheets[0], worksheets[1]}) == Different);
    THEN("the diff names them") {
      CHECK(ReadFile(out).StartsWith(wxS("--- ") + worksheets[0] + wxS("\n+++ ") +
                                     worksheets[1] + wxS("\n@@ ")));
    }
  }
  WHEN("a worksheet is printed") {
    CHECK(RunIfRequested({wxS("wxmaxima"), wxS("--print-wxm"), wxS("--output"), out,
                          worksheets[0]}) == 0);
    THEN("the output is its .wxm text") {
      CHECK(ReadFile(out) == *FileToWXM(worksheets[0]));
    }
  }
  WHEN("the command line is wrong") {
    THEN("that is trouble") {
      CHECK(RunIfRequested({wxS("wxmaxima"), wxS("--textdiff"), worksheets[0]}) == Trouble);
      CHECK(RunIfRequested({wxS("wxmaxima"), wxS("--print-wxm")}) == Trouble);
      CHECK(RunIfRequested({wxS("wxmaxima"), wxS("--print-wxm"), wxS("--textdiff"),
                            worksheets[0], worksheets[1]}) == Trouble);
      // Not "/does/not/exist.wxmx": on Windows that reads as an option,
      // which is trouble, too, but not the trouble meant here
      const wxString missing = wxFileName(out).GetPath() +
        wxFileName::GetPathSeparator() + wxS("does_not_exist.wxmx");
      REQUIRE_FALSE(wxFileExists(missing));
      CHECK(RunIfRequested({wxS("wxmaxima"), wxS("--print-wxm"), missing}) == Trouble);
    }
  }
  wxRemoveFile(out);
}

namespace {
//! XML without the cells' random ids
wxString WithoutUUIDs(wxString xml) {
  static const wxRegEx uuid(wxS(" uuid=\"[^\"]*\""));
  uuid.ReplaceAll(&xml, wxEmptyString);
  return xml;
}

//! The XML saving these cells would write, once they are in the worksheet
wxString SavedXML(std::unique_ptr<GroupCell> tree) {
  g_ws->ClearDocument();
  g_ws->InsertGroupCells(std::move(tree));
  g_ws->GetViewCellPointers().WXMXResetCounter();
  g_cfg->ClearFilesToSave();
  return g_ws->GetTree() ? WithoutUUIDs(g_ws->GetTree()->ListToXML()) : wxString();
}

//! Writes a text to a temporary file with this extension
wxString TemporaryFile(const wxString &text, const wxString &extension) {
  const wxString file = wxFileName::CreateTempFileName(wxS("wxmtext")) + extension;
  wxFFile out(file, wxS("wb"));
  out.Write(text, wxConvUTF8);
  return file;
}
} // namespace

SCENARIO("A .wxm becomes the .wxmx wxMaxima would save for it") {
  // Images read their resolution from the file while they load; loading
  // them right away makes that happen before their XML is compared.
  const bool useThreads = Configuration::UseThreads();
  Configuration::UseThreads(false);
  const auto worksheets = TestWorksheets();
  REQUIRE(worksheets.size() >= 5);
  for (const auto &worksheet : worksheets) {
    GIVEN(worksheet) {
      // A .wxm with every kind of cell the test worksheets contain
      const auto text = FileToWXM(worksheet);
      REQUIRE(text);
      const wxString wxm = TemporaryFile(*text, wxS(".wxm"));
      const wxString wxmx = wxFileName::CreateTempFileName(wxS("wxmtext")) + wxS(".wxmx");

      WHEN("it is exported as .wxmx without a worksheet window") {
        REQUIRE(IsRequested({wxS("wxmaxima"), wxS("--export"), wxmx, wxm}));
        REQUIRE(RunIfRequested({wxS("wxmaxima"), wxS("--export"), wxmx, wxm}) == 0);

        THEN("opening it gives the cells opening the .wxm gives") {
          // What File > Open does with the .wxm: Format::TreeFromWXM()
          wxFFile in(wxm, wxS("rb"));
          wxString wxmText;
          in.ReadAll(&wxmText, wxConvUTF8);
          std::vector<wxString> lines;
          wxStringTokenizer tokens(wxmText, wxS("\n"), wxTOKEN_RET_EMPTY_ALL);
          while (tokens.HasMoreTokens())
            lines.push_back(tokens.GetNextToken());
          const wxString expected = SavedXML(Format::TreeFromWXM(lines, g_cfg));
          const wxString actual = SavedXML(LoadWithCells(wxmx));
          CHECK(actual == expected);
        }
        AND_THEN("its .wxm text is the .wxm's") {
          CHECK(FileToWXM(wxmx) == text);
        }
      }
      wxRemoveFile(wxm);
      wxRemoveFile(wxmx);
    }
  }
  Configuration::UseThreads(useThreads);
}

SCENARIO("--export works without a window only where nothing is lost") {
  const wxString wxm = TemporaryFile(wxS("/* [wxMaxima: input   start ] */\n"
                                         "x: 1$\n"
                                         "/* [wxMaxima: input   end   ] */\n"),
                                     wxS(".wxm"));
  const wxString wxmx = wxFileName::CreateTempFileName(wxS("wxmtext")) + wxS(".wxmx");
  const wxString wxm2 = wxFileName::CreateTempFileName(wxS("wxmtext")) + wxS(".wxm");
  const auto worksheets = TestWorksheets();
  REQUIRE(!worksheets.empty());

  CHECK(IsRequested({wxS("wxmaxima"), wxS("--export"), wxmx, wxm}));
  CHECK(IsRequested({wxS("wxmaxima"), wxS("--export"), wxmx, wxS("--export"), wxm2, wxm}));
  CHECK(IsRequested({wxS("wxmaxima"), wxS("--export=") + wxm2, worksheets[0]}));
  // Evaluating needs Maxima
  CHECK_FALSE(IsRequested({wxS("wxmaxima"), wxS("--batch"), wxS("--export"), wxmx, wxm}));
  CHECK_FALSE(IsRequested({wxS("wxmaxima"), wxS("--eval"), wxS("--export"), wxmx, wxm}));
  // A .wxmx from a .wxmx would lose the output
  CHECK_FALSE(IsRequested({wxS("wxmaxima"), wxS("--export"), wxmx, worksheets[0]}));
  // Other formats need the cells
  CHECK_FALSE(IsRequested({wxS("wxmaxima"), wxS("--export"), wxS("a.html"), wxm}));
  CHECK_FALSE(IsRequested({wxS("wxmaxima"), wxS("--export"), wxmx, wxS("--export"),
                           wxS("a.tex"), wxm}));
  CHECK_FALSE(RunIfRequested({wxS("wxmaxima"), wxS("--export"), wxS("a.html"), wxm}));

  WHEN("a .wxm is exported as .wxmx and .wxm at once") {
    CHECK(RunIfRequested({wxS("wxmaxima"), wxS("--export"), wxmx, wxS("--export"), wxm2,
                          wxm}) == 0);
    THEN("both are written") {
      CHECK(FileToWXM(wxmx) == FileToWXM(wxm2));
      CHECK(FileToWXM(wxm2)->Contains(wxS("\nx: 1$\n")));
    }
  }
  WHEN("the file to export doesn't exist") {
    THEN("that is reported as wxMaxima reports a file it can't open") {
      // Not "/does/not/exist.wxm": on Windows that reads as an option
      const wxString missing = wxFileName(wxm).GetPath() +
        wxFileName::GetPathSeparator() + wxS("does_not_exist.wxm");
      REQUIRE_FALSE(wxFileExists(missing));
      CHECK(RunIfRequested({wxS("wxmaxima"), wxS("--export"), wxmx, missing}) == 92);
    }
  }
  wxRemoveFile(wxm);
  wxRemoveFile(wxmx);
  wxRemoveFile(wxm2);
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

  g_bmp = new wxBitmap(64, 64);
  g_dc = new wxMemoryDC();
  g_dc->SelectObject(*g_bmp);
  g_cfg = new Configuration(g_dc);
  g_cfg->SetZoomFactor(1.0);
  g_frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  g_ws = new Worksheet(g_frame, wxID_ANY, g_cfg, wxDefaultPosition, wxDefaultSize,
                       /*reactToEvents=*/false);
  g_cfg->SetWorkSheet(g_ws);

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
