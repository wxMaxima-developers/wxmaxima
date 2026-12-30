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
  Round-trip tests for the .wxmx content.xml (the MathML-like math format).

  The math cell classes each have a ToXML() and a matching MathParser handler,
  with various parameters and special cases. This checks that parsing a
  content.xml into a cell tree and serialising it back is a fixed point: the
  serialisation of the reparsed tree must equal the first serialisation. If any
  cell class loses or changes information on parse or serialise, the two differ.

  Inputs: the real content.xml corpus (in test/fuzz/corpus_mathparser, exported by
  actual wxMaxima) for realistic coverage, plus a crafted fragment that exercises
  the math constructs the corpus happens not to contain (sqrt, integral, sum,
  matrix, abs, conjugate, sub/superscript) so every ToXML class is covered.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/ffile.h>
#include <wx/filename.h>
#include <wx/frame.h>
#include <wx/log.h>
#include <wx/mstream.h>
#include <wx/xml/xml.h>

#include "Configuration.h"
#include "MathParser.h"
#include "StringUtils.h"
#include "worksheet/Worksheet.h"
#include "cells/CellList.h"
#include "cells/GroupCell.h"

#include <cstdlib>
#include <vector>
#ifndef _WIN32
#include <unistd.h>
#endif

#ifndef WXM_CORPUS_DIR
#define WXM_CORPUS_DIR "."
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

// Parses a whole content.xml document into a cell tree and serialises the tree
// back to the content.xml cell markup (without the <wxMaximaDocument> wrapper).
static wxString ParseSerialize(const wxString &documentXml) {
  const wxScopedCharBuffer utf8 = documentXml.utf8_str();
  wxMemoryInputStream in(utf8.data(), utf8.length());
  wxXmlDocument doc;
  REQUIRE(doc.Load(in));
  REQUIRE(doc.GetRoot() != nullptr);

  MathParser mp(g_cfg);
  std::unique_ptr<GroupCell> tree = mp.CreateTreeFromXMLNode(doc.GetRoot());
  REQUIRE(tree != nullptr);
  return tree->ListToXML();
}

static wxString WrapDocument(const wxString &cells) {
  return wxS("<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
             "<wxMaximaDocument version=\"1.5\" zoom=\"100\">\n") +
         cells + wxS("\n</wxMaximaDocument>\n");
}

// The round-trip fixed-point check: serialising the reparsed tree must equal the
// first serialisation.
static void RequireIdempotent(const wxString &documentXml) {
  const wxString cells1 = ParseSerialize(documentXml);
  const wxString cells2 = ParseSerialize(WrapDocument(cells1));
  REQUIRE(cells1 == cells2);
}

static wxString ReadFile(const wxString &path) {
  wxFFile f(path, wxS("rb"));
  REQUIRE(f.IsOpened());
  wxString contents;
  REQUIRE(f.ReadAll(&contents, wxConvUTF8));
  return contents;
}

SCENARIO("Real content.xml corpus files round-trip to a stable serialization") {
  // Image cells reference bytes stored in the .wxmx zip, which this XML-only test
  // does not provide, so image-free corpus files are used here (image data is
  // covered byte-for-byte by test_WXMRoundtrip).
  const wxStringCharType *files[] = {
    wxS("sampleWorksheet.xml"),
    wxS("intervals.xml"),
    // A rich seed exercising every math cell class plus nesting and the
    // frac-in-exponent context flag (also a fuzzer seed).
    wxS("math-constructs.xml"),
  };
  for (const wxStringCharType *name : files) {
    const wxString path =
      wxFileName(wxString(wxS(WXM_CORPUS_DIR)), name).GetFullPath();
    THEN(wxString::Format(wxS("%s is idempotent"), name).ToStdString()) {
      RequireIdempotent(ReadFile(path));
    }
  }
}

SCENARIO("A folded section's hidden children survive the content.xml round-trip") {
  auto section = std::make_unique<GroupCell>(g_cfg, GC_TYPE_SECTION, wxS("A section"));
  auto child1 = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("1+1;"));
  auto child2 = std::make_unique<GroupCell>(g_cfg, GC_TYPE_TEXT, wxS("child text"));

  CellListBuilder<GroupCell> children;
  children.DynamicAppend(child1.release());
  children.DynamicAppend(child2.release());
  REQUIRE(section->HideTree(std::move(children)));

  const wxString xml = section->ToXML();
  THEN("the <fold> survives a parse/reserialize cycle unchanged") {
    RequireIdempotent(WrapDocument(xml));
  }
  THEN("re-parsing it directly recovers the hidden tree structurally") {
    const wxString wrapped = WrapDocument(xml);
    const wxScopedCharBuffer utf8 = wrapped.utf8_str();
    wxMemoryInputStream in(utf8.data(), utf8.length());
    wxXmlDocument doc;
    REQUIRE(doc.Load(in));
    MathParser mp(g_cfg);
    std::unique_ptr<GroupCell> tree = mp.CreateTreeFromXMLNode(doc.GetRoot());
    REQUIRE(tree != nullptr);
    REQUIRE(tree->GetGroupType() == GC_TYPE_SECTION);
    REQUIRE(tree->GetNext() == nullptr); // hidden children are NOT in the main list
    GroupCell *hidden = tree->GetHiddenTree();
    REQUIRE(hidden != nullptr);
    std::vector<GroupCell *> hiddenCells;
    for (auto &h : OnList(hidden))
      hiddenCells.push_back(&h);
    REQUIRE(hiddenCells.size() == 2);
    REQUIRE(hiddenCells[0]->GetGroupType() == GC_TYPE_CODE);
    REQUIRE(hiddenCells[0]->GetEditable()->GetValue() == wxS("1+1;"));
    REQUIRE(hiddenCells[1]->GetGroupType() == GC_TYPE_TEXT);
    REQUIRE(hiddenCells[1]->GetEditable()->GetValue() == wxS("child text"));
  }
}

SCENARIO("A folded code cell keeps its computed output across the content.xml round-trip") {
  // .wxm stores input only, so evaluation output inside a hidden tree is a
  // .wxmx-only concern. This folds a code cell that has an <output> block and
  // checks the output survives both the idempotency check and a structural
  // reparse of the hidden tree.
  const wxString folded =
    wxS("<cell type=\"section\" sectioning_level=\"2\">\n")
    wxS("<editor type=\"section\" sectioning_level=\"2\">\n")
    wxS("<line>A section</line>\n")
    wxS("</editor>\n")
    wxS("<fold>\n")
    wxS("<cell type=\"code\">\n")
    wxS("<input>\n")
    wxS("<editor type=\"input\">\n")
    wxS("<line>1+1;</line>\n")
    wxS("</editor>\n")
    wxS("</input>\n")
    wxS("<output>\n")
    wxS("<mth><lbl altCopy=\"(%o1)&#009;\">(%o1) </lbl><n>2</n>\n")
    wxS("</mth></output>\n")
    wxS("</cell>\n")
    wxS("</fold>\n")
    wxS("</cell>");

  THEN("the folded cell with output round-trips to a stable serialization") {
    RequireIdempotent(WrapDocument(folded));
  }
  THEN("re-parsing recovers the hidden code cell together with its output") {
    const wxString wrapped = WrapDocument(folded);
    const wxScopedCharBuffer utf8 = wrapped.utf8_str();
    wxMemoryInputStream in(utf8.data(), utf8.length());
    wxXmlDocument doc;
    REQUIRE(doc.Load(in));
    MathParser mp(g_cfg);
    std::unique_ptr<GroupCell> tree = mp.CreateTreeFromXMLNode(doc.GetRoot());
    REQUIRE(tree != nullptr);
    REQUIRE(tree->GetGroupType() == GC_TYPE_SECTION);
    REQUIRE(tree->GetNext() == nullptr); // the code cell is hidden, not visible

    GroupCell *hidden = tree->GetHiddenTree();
    REQUIRE(hidden != nullptr);
    REQUIRE(hidden->GetGroupType() == GC_TYPE_CODE);
    REQUIRE(hidden->GetEditable()->GetValue() == wxS("1+1;"));
    // The computed result must have travelled into the hidden tree too.
    REQUIRE(hidden->GetOutput() != nullptr);
  }
}

//! Parse a document and return its first cell.
static std::unique_ptr<GroupCell> ParseDocument(const wxString &documentXml) {
  const wxScopedCharBuffer utf8 = documentXml.utf8_str();
  wxMemoryInputStream in(utf8.data(), utf8.length());
  wxXmlDocument doc;
  REQUIRE(doc.Load(in));
  MathParser mp(g_cfg);
  std::unique_ptr<GroupCell> tree = mp.CreateTreeFromXMLNode(doc.GetRoot());
  REQUIRE(tree != nullptr);
  return tree;
}

SCENARIO("Control characters in a cell don't make the worksheet unsaveable") {
  // Colour codes as copied from a terminal, the last C0 control character
  // (which used to pass unescaped), and what XML allows and has to be kept.
  const wxString bad = wxString(wxUniChar(0x1B)) + wxS("[31mred") +
                       wxString(wxUniChar(0x1F)) + wxString(wxUniChar(0x01));
  const wxString kept = wxS("\ttab\nline ") + wxString(wxUniChar(0x7F)) +
                        wxString(wxUniChar(0x85));
  for (const GroupType type : {GC_TYPE_CODE, GC_TYPE_TEXT}) {
    const auto cell = std::make_unique<GroupCell>(g_cfg, type, wxS("x"));
    cell->GetEditable()->SetValue(bad + kept);
    // ParseDocument() fails if the XML can't be read.
    const auto parsed = ParseDocument(WrapDocument(cell->ToXML()));
    const wxString replacement(wxUniChar(0xFFFD));
    CHECK(parsed->GetEditable()->GetValue() ==
          replacement + wxS("[31mred") + replacement + replacement + kept);
  }
}

namespace {
//! The wxWidgets assertions that failed while one of these exists
class AssertionCounter {
public:
  AssertionCounter() : m_previous(wxSetAssertHandler(Count)) { m_count = 0; }
  ~AssertionCounter() { wxSetAssertHandler(m_previous); }
  AssertionCounter(const AssertionCounter &) = delete;
  AssertionCounter &operator=(const AssertionCounter &) = delete;
  static int Failed() { return m_count; }

private:
  static void Count(const wxString &, int, const wxString &, const wxString &,
                    const wxString &) {
    ++m_count;
  }
  wxAssertHandler_t m_previous;
  static inline int m_count = 0;
};
} // namespace

SCENARIO("Half a surrogate pair in a cell doesn't make the worksheet unsaveable") {
  // Where wxString is UTF-16 (MS Windows), the editor used to split a
  // character outside the Basic Multilingual Plane into its two halves, and
  // Alt+X could make one half, or a number beyond U+10FFFF where wxString is
  // UTF-32. Neither can be converted to UTF-8, which made saving fail with
  // "Produced invalid XML".
  const wxString highHalf(wxUniChar(0xD83D));
  const wxString lowHalf(wxUniChar(0xDE00));
  const wxString replacement(wxUniChar(0xFFFD));
  const wxString emoji(wxUniChar(0x1F600));
  constexpr bool stringIsUtf16 = (sizeof(wxStringCharType) == 2);

  const wxString value = wxS("a") + highHalf + wxS("b") + lowHalf + wxS("c") +
                        emoji + wxS("d") + highHalf + lowHalf;
  // Where wxString is UTF-16 the two halves are the emoji, elsewhere they
  // are two halves.
  const wxString expected = wxS("a") + replacement + wxS("b") + replacement +
                            wxS("c") + emoji + wxS("d") +
                            (stringIsUtf16 ? emoji : replacement + replacement);

  THEN("ReplaceNonXmlCharacters() keeps only whole characters") {
    wxString replaced = value;
    wxm::ReplaceNonXmlCharacters(replaced);
    CHECK(replaced == expected);
  }
  if constexpr (sizeof(wxStringCharType) == 4) {
    THEN("a number beyond U+10FFFF is replaced, too") {
      // Not put into a cell: drawing it fails a wxWidgets assertion.
      const wxString beyond = wxS("x") + wxString(wxUniChar(0x110000));
      wxString replaced = beyond;
      wxm::ReplaceNonXmlCharacters(replaced);
      CHECK(replaced == wxS("x") + replacement);
      CHECK(Cell::XMLescape(beyond) == wxS("x") + replacement);
    }
  }
  for (const GroupType type : {GC_TYPE_CODE, GC_TYPE_TEXT}) {
    DYNAMIC_SECTION("in a cell of type " << static_cast<int>(type)) {
      const auto cell = std::make_unique<GroupCell>(g_cfg, type, wxS("x"));
      cell->GetEditable()->SetValue(value);
      // ParseDocument() fails if the XML can't be read.
      const auto parsed = ParseDocument(WrapDocument(cell->ToXML()));
      CHECK(parsed->GetEditable()->GetValue() == expected);
    }
  }
}

SCENARIO("A worksheet whose cell tag is damaged opens without an assertion") {
  // Found by fuzz_mathparser: with its <cell> tag broken, an <editor> is a
  // cell of the document of its own. Its text is styled as it is read,
  // before it has a group, which asked GetGroup(), which asserts on a
  // missing group: wxWidgets' assertion dialog, on opening a file.
  GIVEN("a worksheet with an editor outside any cell") {
    const wxString xml =
      WrapDocument(wxS("<cell type=\"text\"><editor type=\"text\">"
                       "<line>Before</line></editor></cell>\n"
                       "<editor type=\"text\"><line>Text</line></editor>\n"
                       "<cell type=\"text\"><editor type=\"text\">"
                       "<line>After</line></editor></cell>"));
    WHEN("it is opened") {
      const AssertionCounter assertions;
      const auto tree = ParseDocument(xml);
      THEN("no assertion fails") { CHECK(AssertionCounter::Failed() == 0); }
      THEN("the cells around it are there") {
        std::vector<wxString> texts;
        for (const GroupCell &group : OnList(tree.get()))
          texts.push_back(group.GetEditable()->GetValue());
        CHECK(texts == std::vector<wxString>{wxS("Before"), wxS("After")});
      }
    }
  }
}

SCENARIO("A cell id with characters that are special in XML survives") {
  const wxString id = wxS("a\"b<c>&d");
  const auto cell = std::make_unique<GroupCell>(g_cfg, GC_TYPE_TEXT, wxS("x"));
  cell->SetUUID(id);
  CHECK(ParseDocument(WrapDocument(cell->ToXML()))->GetUUID() == id);
}

SCENARIO("Only the characters XML can't express are replaced") {
  wxString text = wxS("a\tb\n") + wxString(wxUniChar(0x20AC));
  const wxString before = text;
  wxm::ReplaceNonXmlCharacters(text);
  CHECK(text == before);
  for (const unsigned int code : {0x01U, 0x08U, 0x0BU, 0x0CU, 0x1FU, 0xFFFEU, 0xFFFFU})
    CHECK(wxm::XmlCharacter(wxUniChar(code)) == wxUniChar(0xFFFD));
}

SCENARIO("The character formatting of a text cell survives the content.xml round-trip (GH #492)") {
  const wxString cell =
    wxS("<cell type=\"text\">\n")
    wxS("<editor type=\"text\">\n")
    wxS("<line bold=\"0-4\" italic=\"6-12\" underline=\"14-18\" strikethrough=\"14-15\">")
    wxS("Bold, italic, under&#010;line</line>\n")
    wxS("</editor>\n")
    wxS("</cell>");
  GIVEN("a text cell with formatted characters") {
    std::unique_ptr<GroupCell> tree = ParseDocument(WrapDocument(cell));
    const EditorCell *editor = tree->GetEditable();
    REQUIRE(editor != nullptr);
    THEN("the text arrives unformatted, exactly as older versions read it") {
      REQUIRE(editor->GetValue() == wxS("Bold, italic, under\nline"));
    }
    THEN("the formats arrive on the right characters") {
      const TextFormat::Formats &formats = editor->GetFormats();
      REQUIRE(formats.size() == editor->GetValue().Length());
      REQUIRE(formats[0] == TextFormat::Bold);
      REQUIRE(formats[3] == TextFormat::Bold);
      REQUIRE(formats[4] == TextFormat::None);
      REQUIRE(formats[6] == TextFormat::Italic);
      REQUIRE(formats[14] == (TextFormat::Underline | TextFormat::Strikethrough));
      REQUIRE(formats[15] == TextFormat::Underline);
      REQUIRE(formats[18] == TextFormat::None);
    }
    THEN("saving it again writes the same attributes") {
      REQUIRE(tree->ToXML().Contains(
        wxS("<line bold=\"0-4\" italic=\"6-12\" underline=\"14-18\" strikethrough=\"14-15\">")));
    }
    THEN("the round-trip is a fixed point") {
      RequireIdempotent(WrapDocument(cell));
    }
  }
  GIVEN("a text cell with attributes of a newer version") {
    const wxString newer =
      wxS("<cell type=\"text\">\n<editor type=\"text\">\n")
      wxS("<line bold=\"0-1\" overline=\"1-2\">x2</line>\n")
      wxS("</editor>\n</cell>");
    std::unique_ptr<GroupCell> tree = ParseDocument(WrapDocument(newer));
    THEN("saving it unchanged keeps them") {
      REQUIRE(tree->ToXML().Contains(wxS("<line bold=\"0-1\" overline=\"1-2\">x2</line>")));
    }
    THEN("once the text is changed they are dropped, as they no longer fit it") {
      tree->GetEditable()->SetValue(wxS("x2 changed"));
      REQUIRE(!tree->ToXML().Contains(wxS("overline")));
    }
  }
  GIVEN("a text cell with coloured text") {
    const wxString colored =
      wxS("<cell type=\"text\">\n<editor type=\"text\">\n")
      wxS("<line bold=\"4-8\" color=\"0-3:#d00000,4-8:#0060e0\">red blue</line>\n")
      wxS("</editor>\n</cell>");
    std::unique_ptr<GroupCell> tree = ParseDocument(WrapDocument(colored));
    THEN("the colours arrive on the right characters") {
      const TextFormat::Formats &formats = tree->GetEditable()->GetFormats();
      REQUIRE(formats.size() == 8);
      REQUIRE(formats[0] == TextFormat::WithColor(TextFormat::None, 0xd00000));
      REQUIRE(formats[3] == TextFormat::None);
      REQUIRE(formats[4] == TextFormat::WithColor(TextFormat::Bold, 0x0060e0));
    }
    THEN("saving it again writes the same attributes") {
      REQUIRE(tree->ToXML().Contains(
        wxS("<line bold=\"4-8\" color=\"0-3:#d00000,4-8:#0060e0\">red blue</line>")));
    }
    THEN("the round-trip is a fixed point") {
      RequireIdempotent(WrapDocument(colored));
    }
  }
  GIVEN("a text cell with a superscript and a subscript") {
    const wxString formatted =
      wxS("<cell type=\"text\">\n<editor type=\"text\">\n")
      wxS("<line superscript=\"1-2\" subscript=\"4-5\">x2 ai</line>\n")
      wxS("</editor>\n</cell>");
    std::unique_ptr<GroupCell> tree = ParseDocument(WrapDocument(formatted));
    THEN("they arrive on the right characters") {
      const TextFormat::Formats &formats = tree->GetEditable()->GetFormats();
      REQUIRE(formats.size() == 5);
      REQUIRE(formats[1] == TextFormat::Superscript);
      REQUIRE(formats[4] == TextFormat::Subscript);
      REQUIRE(formats[0] == TextFormat::None);
    }
    THEN("saving it again writes the same attributes") {
      REQUIRE(tree->ToXML().Contains(
        wxS("<line superscript=\"1-2\" subscript=\"4-5\">x2 ai</line>")));
    }
    THEN("the round-trip is a fixed point") {
      RequireIdempotent(WrapDocument(formatted));
    }
  }
  GIVEN("a plain text cell") {
    std::unique_ptr<GroupCell> tree = ParseDocument(WrapDocument(
      wxS("<cell type=\"text\">\n<editor type=\"text\">\n<line>plain</line>\n</editor>\n</cell>")));
    THEN("it is saved exactly as before: no attributes, no formats kept") {
      REQUIRE(tree->ToXML().Contains(wxS("<line>plain</line>")));
      REQUIRE(tree->GetEditable()->GetFormats().empty());
    }
  }
  GIVEN("a code cell whose line carries formatting attributes") {
    std::unique_ptr<GroupCell> tree = ParseDocument(WrapDocument(
      wxS("<cell type=\"code\">\n<input>\n<editor type=\"input\">\n")
      wxS("<line bold=\"0-3\">a*b;</line>\n</editor>\n</input>\n</cell>")));
    THEN("they are ignored: code has syntax highlighting instead") {
      REQUIRE(tree->GetEditable()->GetFormats().empty());
      REQUIRE(tree->ToXML().Contains(wxS("<line>a*b;</line>")));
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

  g_bmp = new wxBitmap(400, 400);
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
