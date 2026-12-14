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

/*! \file
  Tests FontRenderabilityCache and its GlyphProbe, which decide which buttons
  the Greek and symbols sidebars show.

  Those sidebars ask about hundreds of characters while wxMaxima starts up,
  which made the probe a large part of the start-up time (2026-12): it used to
  rasterise 200x200 pixel bitmaps, render the reference characters again for
  every character asked about, and compare the pixels one accessor call at a
  time. These tests pin down that the cheaper probe still tells the cases
  apart.
*/

#include <wx/app.h>
#include <wx/fileconf.h>
#include <wx/font.h>
#include <wx/image.h>
#include <wx/settings.h>
#include <wx/sstream.h>
#include <wx/sysopt.h>
#include "FontRenderabilityCache.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxFont TestFont() {
  return wxSystemSettings::GetFont(wxSYS_DEFAULT_GUI_FONT);
}
} // namespace

SCENARIO("The glyph probe tells renderings apart") {
  const wxFont font = TestFont();
  REQUIRE(font.IsOk());
  const auto a = GlyphProbe::Render(wxS("A"), font);
  REQUIRE(!a.empty());
  THEN("the same text renders the same") {
    REQUIRE(a == GlyphProbe::Render(wxS("A"), font));
  }
  THEN("another letter renders differently") {
    REQUIRE(a != GlyphProbe::Render(wxS("B"), font));
  }
  THEN("a letter differs from nothing") {
    REQUIRE(a != GlyphProbe::Render(wxEmptyString, font));
  }
  THEN("a blank draws nothing") {
    REQUIRE(GlyphProbe::Render(wxS(" "), font) ==
            GlyphProbe::Render(wxEmptyString, font));
  }
}

SCENARIO("Reference renderings are made once per font and text") {
  GlyphProbe probe;
  const wxFont font = TestFont();
  const auto &first = probe.Reference(wxS("A"), font);
  const auto &second = probe.Reference(wxS("A"), font);
  REQUIRE(&first == &second);
  REQUIRE(first == GlyphProbe::Render(wxS("A"), font));
  REQUIRE(&probe.Reference(wxS("B"), font) != &first);
}

SCENARIO("Letters are renderable, a blank is not") {
  FontRenderabilityCache cache;
  const wxFont font = TestFont();
  REQUIRE(cache.FontRendersChar(wxUniChar('A'), font));
  REQUIRE(cache.FontRendersChar(wxUniChar('x'), font));
  // Draws nothing at all, exactly like a glyph that is missing that way.
  REQUIRE(!cache.FontRendersChar(wxUniChar(' '), font));
  // A character from the private use area no font has a glyph for looks
  // like the reference , which is how a missing-glyph box is detected.
  REQUIRE(!cache.FontRendersChar(wxUniChar(0xF299), font));
}

SCENARIO("The verdicts survive a round trip through the configuration") {
  FontRenderabilityCache cache;
  const wxFont font = TestFont();
  REQUIRE(cache.FontRendersChar(wxUniChar('A'), font));
  REQUIRE(!cache.FontRendersChar(wxUniChar(' '), font));
  // In memory only: style 0 never touches a file
  wxStringInputStream empty(wxEmptyString);
  wxFileConfig config(empty);
  cache.WriteTo(&config);
  FontRenderabilityCache restored;
  restored.ReadFrom(&config);
  // The verdicts are keyed by the font's description, so asking about the
  // same font finds them.
  REQUIRE(restored.FontRendersChar(wxUniChar('A'), font));
  REQUIRE(!restored.FontRendersChar(wxUniChar(' '), font));
}

class MyApp : public wxApp
{
public:
  MyApp() {
    // See test_ImgCell.cpp: suppresses wx 3.3's modal manifest warning
    wxSystemOptions::SetOption(wxS("msw.no-manifest-check"), 1);
  }
  bool OnInit() override {
    int rc = Catch::Session().run();
    std::exit(rc);
    return false;
  }
};

IMPLEMENT_APP(MyApp);
