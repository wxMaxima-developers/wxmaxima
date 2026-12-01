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
  Pins the escaping and grouping rules of the Typst export (GH #2687).

  Each rule is one way Typst would read a literal translation of Maxima's
  output differently from what it means; TypstMarkup.h explains them.
*/

#include "TypstMarkup.h"

// Not CATCH_CONFIG_MAIN: see test_SyntaxErrorLocation.cpp
#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

using namespace wxm::typst;

SCENARIO("Strings escape what would end them") {
  CHECK(String(wxS("ab")) == wxS("\"ab\""));
  CHECK(String(wxS("a\"b\\c")) == wxS("\"a\\\"b\\\\c\""));
  CHECK(String(wxS("a\nb")) == wxS("\"a\\nb\""));
}

SCENARIO("Text in maths is a string when it contains a word") {
  CHECK(MathText(wxS("x")) == wxS("x"));
  CHECK(MathText(wxS("ab")) == wxS("\"ab\""));
  CHECK(MathText(wxS("αβ")) == wxS("\"αβ\""));
  CHECK(MathText(wxS("2x")) == wxS("2x"));
  THEN("characters with a meaning in Typst maths are escaped") {
    CHECK(MathText(wxS("/")) == wxS("\\/"));
    CHECK(MathText(wxS("a_b")) == wxS("a\\_b"));
    CHECK(MathText(wxS("$#&@")) == wxS("\\$\\#\\&\\@"));
    CHECK(MathText(wxS("(")) == wxS("\\("));
    CHECK(MathText(wxS("'")) == wxS("\\'"));
  }
}

SCENARIO("Atoms are what Typst reads as one unit") {
  CHECK(IsAtom(wxS("x")));
  CHECK(IsAtom(wxS("\\/")));
  CHECK(IsAtom(wxS("12.5")));
  CHECK(IsAtom(wxS("pi")));
  CHECK(IsAtom(wxS("dots.h")));
  CHECK(IsAtom(wxS("\"a b\"")));
  CHECK(IsAtom(wxS("(a + b)")));
  CHECK(IsAtom(wxS("[1, 2]")));
  CHECK(IsAtom(wxS("sqrt(x + 1)")));
  CHECK(IsAtom(wxS("op(\"asin\")")));
  CHECK_FALSE(IsAtom(wxS("")));
  CHECK_FALSE(IsAtom(wxS("a + b")));
  CHECK_FALSE(IsAtom(wxS("(a)(b)")));
  CHECK_FALSE(IsAtom(wxS("\"a\" \"b\"")));
  CHECK_FALSE(IsAtom(wxS("x_1")));
  CHECK_FALSE(IsAtom(wxS("12.")));
  THEN("a parenthesis in a string or escaped doesn't count") {
    CHECK(IsAtom(wxS("(\")\")")));
    CHECK(IsAtom(wxS("(\\))")));
  }
}

SCENARIO("Scripts get parentheses where Typst would otherwise lose them") {
  CHECK(Script(wxS("2")) == wxS("2"));
  CHECK(Script(wxS("a + b")) == wxS("(a + b)"));
  CHECK(Script(wxS("(a + b)")) == wxS("((a + b))"));
  CHECK(Script(wxS("[1, 2]")) == wxS("[1, 2]"));
  CHECK(Script(wxS("")) == wxS("\"\""));
}

SCENARIO("Arguments escape their own commas and semicolons only") {
  CHECK(Arg(wxS("a, b")) == wxS("a\\, b"));
  CHECK(Arg(wxS("a; b")) == wxS("a\\; b"));
  CHECK(Arg(wxS("f(a, b)")) == wxS("f(a, b)"));
  CHECK(Arg(wxS("[a, b]")) == wxS("[a, b]"));
  CHECK(Arg(wxS("\"a, b\"")) == wxS("\"a, b\""));
  CHECK(Arg(wxS("")) == wxS("\"\""));
}

SCENARIO("Scripts are attached directly where the base is one unit") {
  CHECK(Attach(wxS("x"), wxS("2")) == wxS("x^2"));
  CHECK(Attach(wxS("x"), wxS("2"), wxS("i")) == wxS("x_i^2"));
  CHECK(Attach(wxS("(x + 1)"), wxS("2")) == wxS("(x + 1)^2"));
  CHECK(Attach(wxS("x_1"), wxS("2")) == wxS("attach(x_1, tr: 2)"));
  CHECK(Attach(wxS("x"), {}, {}, wxS("a"), wxS("b")) ==
        wxS("attach(x, tl: a, bl: b)"));
}

SCENARIO("Pieces are joined by one space") {
  CHECK(Join(wxS("a"), wxS("b")) == wxS("a b"));
  CHECK(Join(wxS(""), wxS("b")) == wxS("b"));
  CHECK(Join(wxS("a"), wxS("")) == wxS("a"));
  CHECK(Join(wxS("a \\ "), wxS("b")) == wxS("a \\ b"));
}

SCENARIO("Markup escapes what would become formatting") {
  CHECK(Markup(wxS("a*b_c")) == wxS("a\\*b\\_c"));
  CHECK(Markup(wxS("$x$ #f @r <l> [c] ~ `r`")) ==
        wxS("\\$x\\$ \\#f \\@r \\<l\\> \\[c\\] \\~ \\`r\\`"));
  CHECK(Markup(wxS("a // b /* c")) == wxS("a \\// b \\/\\* c"));
  CHECK(Markup(wxS("a/b")) == wxS("a/b"));
  THEN("line starts that would make a heading or a list are escaped") {
    CHECK(Markup(wxS("= h\n- l\n+ n\n12. x\n  / t")) ==
          wxS("\\= h\n\\- l\n\\+ n\n12\\. x\n  \\/ t"));
    CHECK(Markup(wxS("a = b - c")) == wxS("a = b - c"));
  }
  THEN("a bullet can be kept for the markdown pass") {
    CHECK(Markup(wxS("* a*b\n  * - c"), true) == wxS("* a\\*b\n  * \\- c"));
    CHECK(Markup(wxS("* a"), false) == wxS("\\* a"));
  }
}

SCENARIO("Raw blocks are fenced with more backticks than they contain") {
  CHECK(RawBlock(wxS("x;"), wxS("maxima")) == wxS("```maxima\nx;\n```"));
  CHECK(RawBlock(wxS("a ``` b")) == wxS("````\na ``` b\n````"));
}

int main(int argc, char *argv[]) { return Catch::Session().run(argc, argv); }
