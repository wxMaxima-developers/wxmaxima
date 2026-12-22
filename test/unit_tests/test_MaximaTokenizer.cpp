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
  Regression tests for GH #898: an identifier split by an escaped newline
  ("\<newline>") used to be tokenized (and therefore syntax-highlighted) as
  two unrelated halves -- the first not even classified at all (it fell
  through the function/variable/operator/keyword lookups entirely), the
  second starting over as if it were a brand new, independent identifier.

  Confirmed against a real Maxima that an escaped newline contributes
  nothing to the resolved symbol name at all (fo\<newline>obar resolves to
  the plain identifier foobar), unlike an ordinary escaped character
  (a\,b resolves to the symbol a,b -- the backslash drops but the escaped
  character stays part of the name). The fix keeps collecting one logical
  name across any number of escaped newlines for classification, while
  still emitting a newline as its own isolated token when rendering (the
  editor's line splitting depends on that -- see "Tab Characters in
  EditorCell" in AGENTS.md).
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/log.h>

#include "Configuration.h"
#include "MaximaTokenizer.h"
#include "worksheet/Worksheet.h"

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
} // namespace

static MaximaTokenizer::TokenList Tokenize(const wxString &commands) {
  return MaximaTokenizer(commands, g_cfg).PopTokens();
}

SCENARIO("A plain identifier (no escapes) tokenizes as a single styled token") {
  auto tokens = Tokenize(wxS("foobar:"));
  REQUIRE(tokens.size() >= 1);
  REQUIRE(tokens[0].GetText() == wxS("foobar"));
  REQUIRE(tokens[0].GetTextStyle() == TS_CODE_VARIABLE);
}

SCENARIO("An identifier split by an escaped newline stays one logical, consistently-styled name") {
  // "fo\<newline>obar: 42;" -- confirmed against a real Maxima to resolve to
  // the plain identifier foobar.
  auto tokens = Tokenize(wxS("fo\\\nobar:"));

  THEN("it is rendered as two segments joined by an isolated newline token") {
    REQUIRE(tokens.size() >= 3);
    REQUIRE(tokens[0].GetText() == wxS("fo\\"));
    REQUIRE(tokens[1].GetText() == wxS("\n"));
    REQUIRE(tokens[2].GetText() == wxS("obar"));
  }
  THEN("both halves share the same style, resolved from the whole name") {
    // Before the fix, the first half fell through every classification
    // lookup untouched (default style) while the second half was
    // classified independently -- here both must agree, and match what a
    // plain "foobar:" would get (TS_CODE_VARIABLE, see the scenario above).
    REQUIRE(tokens[0].GetTextStyle() == TS_CODE_VARIABLE);
    REQUIRE(tokens[2].GetTextStyle() == TS_CODE_VARIABLE);
  }
}

SCENARIO("A hardcoded keyword split by an escaped newline is still recognized as one") {
  // "th\<newline>en" resolves to the plain keyword "then".
  auto tokens = Tokenize(wxS("th\\\nen"));
  REQUIRE(tokens.size() >= 3);
  REQUIRE(tokens[0].GetText() == wxS("th\\"));
  REQUIRE(tokens[1].GetText() == wxS("\n"));
  REQUIRE(tokens[2].GetText() == wxS("en"));
  REQUIRE(tokens[0].GetTextStyle() == TS_CODE_FUNCTION);
  REQUIRE(tokens[2].GetTextStyle() == TS_CODE_FUNCTION);
}

SCENARIO("A function name split by an escaped newline is still recognized as a function call") {
  // Classification peeks at the character right after the whole name ends;
  // an escaped newline must not confuse that either.
  auto tokens = Tokenize(wxS("fo\\\nobar(x)"));
  REQUIRE(tokens.size() >= 3);
  REQUIRE(tokens[0].GetText() == wxS("fo\\"));
  REQUIRE(tokens[1].GetText() == wxS("\n"));
  REQUIRE(tokens[2].GetText() == wxS("obar"));
  REQUIRE(tokens[0].GetTextStyle() == TS_CODE_FUNCTION);
  REQUIRE(tokens[2].GetTextStyle() == TS_CODE_FUNCTION);
}

SCENARIO("Every character is tokenized, and ends up in exactly one token") {
  Configuration cfg;
  for (unsigned int c = 0x20; c < 0xFFFE; c++) {
    if ((c >= 0xD800) && (c < 0xE000)) // surrogates
      continue;
    const wxString text = wxS("a ") + wxString(wxUniChar(c)) + wxS(" b");
    std::size_t length = 0;
    for (const auto &tok : MaximaTokenizer(text, &cfg).PopTokens())
      length += tok.GetText().Length();
    if (length != text.Length()) {
      INFO("U+" << std::hex << c);
      CHECK(length == text.Length());
    }
  }
}

SCENARIO("A backslash doesn't keep a comment from ending") {
  // As in Maxima, which reads the 1; as a statement here.
  Configuration cfg;
  const auto tokens =
    MaximaTokenizer(wxS("/* a \\*/1;"), &cfg).PopTokens();
  REQUIRE(tokens.size() == 3);
  CHECK(tokens[0].GetText() == wxS("/* a \\*/"));
  CHECK(tokens[1].GetText() == wxS("1"));
}

SCENARIO("An ordinary escaped character in an identifier is unaffected by the fix") {
  // a\,b resolves to the symbol a,b (confirmed against a real Maxima) and
  // has always rendered with the backslash still visible, as a single,
  // unsplit token -- this scenario pins that this still works exactly as
  // before the GH #898 fix.
  auto tokens = Tokenize(wxS("a\\,b:"));
  REQUIRE(tokens.size() >= 1);
  REQUIRE(tokens[0].GetText() == wxS("a\\,b"));
  REQUIRE(tokens[0].GetTextStyle() == TS_CODE_VARIABLE);
}

// Worksheet::UnicodeToMaxima() is what turns the unicode symbols the editor
// offers into something Maxima can read, right before a command is sent.
// Most of them are Maxima aliases (defined by wxMathML.lisp) now, so they are
// passed on unchanged -- but surrounded by spaces, since Maxima reads them as
// letters.
static wxString ToMaxima(const wxString &commands) {
  wxString result = Worksheet::UnicodeToMaxima(commands, g_cfg);
  // Collapse the runs of spaces, which only are there to separate names.
  while (result.Replace(wxS("  "), wxS(" ")) > 0) {}
  return result.Trim(true).Trim(false);
}

SCENARIO("Symbols Maxima knows as aliases are passed on, separated from their neighbours") {
  REQUIRE(ToMaxima(wxS("sin(\u03C0);")) == wxS("sin( \u03C0 );"));
  REQUIRE(ToMaxima(wxS("a\u22C0b;")) == wxS("a \u22C0 b;"));
  REQUIRE(ToMaxima(wxS("\u00ACa;")) == wxS("\u00AC a;"));
  REQUIRE(ToMaxima(wxS("limit(1/x,x,\u221E);")) == wxS("limit(1/x,x, \u221E );"));
  REQUIRE(ToMaxima(wxS("\u2211(k,k,1,n);")) == wxS("\u2211 (k,k,1,n);"));
  REQUIRE(ToMaxima(wxS("\u220F(k,k,1,n);")) == wxS("\u220F (k,k,1,n);"));
  REQUIRE(ToMaxima(wxS("\u222B(x,x);")) == wxS("\u222B (x,x);"));
}

SCENARIO("Symbols inside strings are left alone") {
  REQUIRE(ToMaxima(wxS("\"\u03C0\u22C0\u221E\";")) == wxS("\"\u03C0\u22C0\u221E\";"));
}

SCENARIO("What an alias can't express is still translated by wxMaxima") {
  REQUIRE(ToMaxima(wxS("x\u00B2;")) == wxS("x^2;"));
  REQUIRE(ToMaxima(wxS("\u00BD*x;")) == wxS("(1/2)*x;"));
  REQUIRE(ToMaxima(wxS("a\u2260b;")) == wxS("a#b;"));
  REQUIRE(ToMaxima(wxS("a\u2264b;")) == wxS("a<=b;"));
}

SCENARIO("A square root's simple argument gets parenthesis") {
  WHEN("the argument is a number") {
    REQUIRE(ToMaxima(wxS("\u221A2;")) == wxS("\u221A(2) ;"));
    REQUIRE(ToMaxima(wxS("\u221A 2;")) == wxS("\u221A(2) ;"));
  }
  WHEN("the argument is a decimal number") {
    REQUIRE(ToMaxima(wxS("\u221A2.5+1;")) == wxS("\u221A(2.5) +1;"));
  }
  WHEN("the argument is a variable") {
    REQUIRE(ToMaxima(wxS("\u221Ax+1;")) == wxS("\u221A(x) +1;"));
    REQUIRE(ToMaxima(wxS("\u221A\u03C0;")) == wxS("\u221A(\u03C0) ;"));
  }
  WHEN("the argument is a fraction symbol") {
    REQUIRE(ToMaxima(wxS("\u221A\u00BD;")) == wxS("\u221A((1/2)) ;"));
  }
  WHEN("the argument already has parenthesis") {
    REQUIRE(ToMaxima(wxS("\u221A(x+1);")) == wxS("\u221A (x+1);"));
  }
  WHEN("the argument is a function call or a subscripted variable") {
    REQUIRE(ToMaxima(wxS("\u221Af(x);")) == wxS("\u221A f(x);"));
    REQUIRE(ToMaxima(wxS("\u221Aa[1];")) == wxS("\u221A a[1];"));
  }
}

class TestApp : public wxApp {
public:
  bool OnInit() override { return true; }
};
wxDECLARE_APP(TestApp);

SCENARIO("FirstStatement drops the terminator a menu command can't wrap (GH #244)") {
  // "Simplify" on a selected "x+1;" used to send "ratsimp(x+1;);".
  REQUIRE(MaximaTokenizer::FirstStatement(wxS("x+1;"), g_cfg) == wxS("x+1"));
  REQUIRE(MaximaTokenizer::FirstStatement(wxS("  x+1$  "), g_cfg) == wxS("x+1"));
  REQUIRE(MaximaTokenizer::FirstStatement(wxS("x+1"), g_cfg) == wxS("x+1"));
  REQUIRE(MaximaTokenizer::FirstStatement(wxEmptyString, g_cfg).IsEmpty());

  WHEN("there are several statements") {
    THEN("only the first one is kept") {
      REQUIRE(MaximaTokenizer::FirstStatement(wxS("a:2$\nb^2;"), g_cfg) == wxS("a:2"));
    }
  }
  WHEN("a ; or $ doesn't end a statement") {
    THEN("it stays") {
      REQUIRE(MaximaTokenizer::FirstStatement(wxS("concat(\"a;b\", c);"), g_cfg) ==
              wxS("concat(\"a;b\", c)"));
      REQUIRE(MaximaTokenizer::FirstStatement(wxS("x /* a; b$ */ + 1;"), g_cfg) ==
              wxS("x /* a; b$ */ + 1"));
    }
  }
}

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

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
