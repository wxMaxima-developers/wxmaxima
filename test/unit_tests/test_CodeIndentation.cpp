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
  Tests for wxm::CodeIndentation. The expected values are what the function it
  replaced (EditorCell::GetIndentDepth()) returned.
*/

#include "CodeIndentation.h"

// Not CATCH_CONFIG_MAIN: see test_UrlDetection.cpp
#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

using wxm::CodeIndentation;

//! The indentation at the first occurrence of what
static std::size_t DepthOf(const wxString &code, const wxString &what) {
  const auto position = code.find(what);
  REQUIRE(position != wxString::npos);
  return CodeIndentation(code).DepthAt(position);
}

SCENARIO("Each open parenthesis indents by four characters") {
  CHECK(DepthOf(wxS("x"), wxS("x")) == 0);
  CHECK(DepthOf(wxS("f(x"), wxS("x")) == 4);
  CHECK(DepthOf(wxS("f([{x"), wxS("x")) == 12);
  CHECK(DepthOf(wxS("f(a)+x"), wxS("x")) == 0);
  CHECK(DepthOf(wxS("f([a],x"), wxS("x")) == 4);
  // More are closed than were opened
  CHECK(DepthOf(wxS("a))x"), wxS("x")) == 0);
  // The closing parenthesis goes below the line that opened it.
  CHECK(DepthOf(wxS("f(\n)"), wxS(")")) == 0);
}

SCENARIO("The end of a statement ends all indentation") {
  CHECK(DepthOf(wxS("f([a;x"), wxS("x")) == 0);
  CHECK(DepthOf(wxS("f([a$x"), wxS("x")) == 0);
}

SCENARIO("Parentheses inside strings don't count") {
  CHECK(DepthOf(wxS("f(\"((;\",x"), wxS("x")) == 4);
}

SCENARIO("An if at the start of the code indents its branches") {
  CHECK(DepthOf(wxS("if a x"), wxS("x")) == 4);
  CHECK(DepthOf(wxS("iffy x"), wxS("x")) == 0);
  CHECK(DepthOf(wxS("if a then(b)"), wxS("then")) == 0);
  CHECK(DepthOf(wxS("if a thenx"), wxS("thenx")) == 4);
}

SCENARIO("Asking for one position after the other gives the same as starting anew") {
  const wxString code =
    wxS("if a(b,[c, \"d(e;\"]) then {f, g} else (h; [i, (j)], k)$ m(n,\no)");
  CodeIndentation resumed(code);
  for (std::size_t position = 0; position <= code.length(); ++position) {
    CAPTURE(position);
    CHECK(resumed.DepthAt(position) == CodeIndentation(code).DepthAt(position));
  }
}

int main(int argc, char *argv[]) { return Catch::Session().run(argc, argv); }
