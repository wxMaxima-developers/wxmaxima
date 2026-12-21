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
  Pins how text cells and headings are escaped for the LaTeX export
  (EditorCell::ToTeX()).

  Found by compiling the export with real TeX engines (ctest -L tex_export):
  "{" and "}" weren't escaped, "#" became a "not equal" sign, "^" became a
  circumflex accent on the next letter, a non-breaking space ended up as
  \sim, and two lines of a text cell ran together without a space.

  Windowless: real GroupCell/EditorCell against a memory-DC Configuration.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/log.h>

#include "CellPointers.h"
#include "Configuration.h"
#include "cells/EditorCell.h"
#include "cells/GroupCell.h"

#include <memory>

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;

//! The LaTeX a cell of the given type holding text exports to.
wxString TeX(GroupType type, const wxString &text) {
  auto group = std::make_unique<GroupCell>(g_cfg, type, text);
  group->Recalculate();
  return group->GetEditable()->ToTeX();
}

/*! Whether the braces in tex are balanced, not counting escaped ones.

  An unbalanced brace is what made TeX stop with "Missing } inserted" or
  "Extra }".
*/
bool BracesBalance(const wxString &tex) {
  int depth = 0;
  for (size_t i = 0; i < tex.Length(); ++i) {
    if (tex[i] == wxS('\\')) {
      ++i;
      continue;
    }
    if (tex[i] == wxS('{'))
      ++depth;
    else if ((tex[i] == wxS('}')) && (--depth < 0))
      return false;
  }
  return depth == 0;
}
} // namespace

SCENARIO("LaTeX's special characters in a text cell are escaped") {
  const wxString tex =
    TeX(GC_TYPE_TEXT, wxS("a {b} c # d ^ e ~ f \\ g $ h % i & j _ k"));
  INFO(tex.ToStdString());
  THEN("each of them stands for itself") {
    REQUIRE(tex.Contains(wxS("\\{b\\}")));
    REQUIRE(tex.Contains(wxS("\\#")));
    REQUIRE(tex.Contains(wxS("\\textasciicircum{}")));
    REQUIRE(tex.Contains(wxS("\\textasciitilde{}")));
    REQUIRE(tex.Contains(wxS("\\textbackslash{}")));
    REQUIRE(tex.Contains(wxS("\\$")));
    REQUIRE(tex.Contains(wxS("\\%")));
    REQUIRE(tex.Contains(wxS("\\&")));
    REQUIRE(tex.Contains(wxS("\\_")));
  }
  THEN("\"#\" isn't Maxima's \"not equal\" in prose") {
    REQUIRE(!tex.Contains(wxS("\\neq")));
  }
  THEN("\"^\" isn't an accent on the next letter") {
    REQUIRE(!tex.Contains(wxS("\\^")));
  }
  THEN("the braces balance") { REQUIRE(BracesBalance(tex)); }
}

SCENARIO("An escaped character isn't escaped a second time") {
  // The backslash of an inserted command, or the braces of \textbackslash{},
  // must not be escaped by a replacement that runs after it.
  const wxString tex = TeX(GC_TYPE_TEXT, wxS("\\{\u03B1}"));
  INFO(tex.ToStdString());
  REQUIRE(tex.Contains(wxS("\\textbackslash{}\\{\\ensuremath{\\alpha}\\}")));
  REQUIRE(BracesBalance(tex));
}

SCENARIO("A non-breaking space stays a space") {
  const wxString tex = TeX(GC_TYPE_TEXT, wxS("10\u00a0kg"));
  INFO(tex.ToStdString());
  REQUIRE(tex.Contains(wxS("10~kg")));
  REQUIRE(!tex.Contains(wxS("\\sim")));
}

SCENARIO("Symbols a text cell offers export to commands TeX knows") {
  const wxString tex = TeX(GC_TYPE_TEXT, wxS("\u2148 \u2147 \u0126 \u00AC"));
  INFO(tex.ToStdString());
  // \mathbbm needs the bbm package, which the export doesn't load, and
  // \Hbar doesn't exist.
  REQUIRE(!tex.Contains(wxS("\\mathbbm")));
  REQUIRE(!tex.Contains(wxS("\\Hbar")));
  // A logical "not" isn't a set difference.
  REQUIRE(tex.Contains(wxS("\\neg")));
  REQUIRE(!tex.Contains(wxS("\\setminus")));
}

SCENARIO("Every symbol of the symbols sidebar's logic group has a TeX command") {
  // pdfTeX stops at a Unicode character it doesn't know, and unicode-math
  // doesn't know \leadsto. U+22BD (nor) used to be left alone, as its
  // replacement was written for U+22BB (xor) by mistake.
  const wxString tex =
    TeX(GC_TYPE_TEXT, wxS("\u22BB \u22BC \u22BD \u21D4 \u2284 \u219D \u25B6"));
  INFO(tex.ToStdString());
  for (const wxUniChar c : tex)
    REQUIRE(c < 128);
  REQUIRE(!tex.Contains(wxS("\\leadsto")));
}

SCENARIO("The lines of a text cell don't run together") {
  const wxString tex = TeX(GC_TYPE_TEXT, wxS("the\nresult"));
  INFO(tex.ToStdString());
  REQUIRE(!tex.Contains(wxS("theresult")));
}

SCENARIO("A code line starting with \"[\" isn't the argument of a line break") {
  // "\\" skips the line break looking for an optional "[<length>]", so a
  // parallel assignment on the second line of a code cell made LaTeX stop
  // with "Missing number, treated as zero" (GH #2785).
  const wxString tex = TeX(GC_TYPE_CODE, wxS("a:1$\n[x,y]:[0,2.7182818];"));
  INFO(tex.ToStdString());
  REQUIRE(tex.Contains(wxS("[x,y]")));
  // Every "\\" must be followed by something that isn't a space or a "[".
  for (size_t pos = tex.find(wxS("\\\\")); pos != wxString::npos;
       pos = tex.find(wxS("\\\\"), pos + 2)) {
    size_t next = pos + 2;
    while ((next < tex.Length()) && wxIsspace(tex[next]))
      ++next;
    REQUIRE(next < tex.Length());
    REQUIRE(tex[next] != wxS('['));
  }
}

SCENARIO("A code cell's indentation survives the line breaks") {
  // TeX discards the glue at the start of a line that follows a line break,
  // so the "\\ "s that indented every line but the first vanished from the
  // export (GH #2817). Each line has to start with a box the spaces follow.
  const wxString tex =
    TeX(GC_TYPE_CODE, wxS("f(x):=block(\n    [a],\n        a:x)$"));
  INFO(tex.ToStdString());
  REQUIRE(tex.Contains(wxS("\\\\\n\\mbox{}\\ \\ \\ \\ [a],")));
  REQUIRE(tex.Contains(wxS("\\mbox{}\\ \\ \\ \\ \\ \\ \\ \\ a:x")));
  THEN("no line ends in a \"}\" that would turn its newline into a space") {
    REQUIRE(!tex.Contains(wxS("}\n")));
  }
}

SCENARIO("Tabs in a code cell indent to the next tab stop") {
  // TeX reads a tab as one ordinary space, and drops it at the start of a
  // line. On screen it reaches the next stop, 4 spaces apart.
  const wxString tex = TeX(GC_TYPE_CODE, wxS("a:1$\n\tb:2$\nab\tc:3$"));
  INFO(tex.ToStdString());
  REQUIRE(!tex.Contains(wxS("\t")));
  REQUIRE(tex.Contains(wxS("\\mbox{}\\ \\ \\ \\ b:2")));
  // "ab" takes two of the four columns.
  REQUIRE(tex.Contains(wxS("\\mbox{}ab\\ \\ c:3")));
}

SCENARIO("A heading of more than one line stays one argument") {
  // An empty line inside \section{} is an error.
  const wxString tex = TeX(GC_TYPE_SECTION, wxS("first\nsecond"));
  INFO(tex.ToStdString());
  REQUIRE(!tex.Contains(wxS("\n\n")));
  REQUIRE(tex.Contains(wxS("first second")));
}

SCENARIO("Markdown arrows in a text cell become arrows") {
  const wxString tex = TeX(GC_TYPE_TEXT, wxS("a => b -> c <= d"));
  INFO(tex.ToStdString());
  REQUIRE(tex.Contains(wxS("\\Longrightarrow")));
  REQUIRE(tex.Contains(wxS("\\longrightarrow")));
  REQUIRE(tex.Contains(wxS("\\leq")));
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
  g_cfg->SetCanvasSize(wxSize(1200, 800));
  static DocumentCellPointers documentPointers;
  static ViewCellPointers viewPointers(nullptr);
  g_cfg->SetDocumentCellPointers(&documentPointers);
  g_cfg->SetViewCellPointers(&viewPointers);

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
