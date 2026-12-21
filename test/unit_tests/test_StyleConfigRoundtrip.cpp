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
  Round-trip regression test for the worksheet text styles.

  ReadStyles() and WriteStyles() used to carry two independent, hand-synced lists
  of TextStyle -> config-key-prefix mappings. If the two lists ever drifted (a
  typo, or a key renamed on only one side) the affected style silently stopped
  round-tripping through the configuration storage -- a recurring source of
  "my style settings don't stick" bugs.

  Both functions now iterate a single source of truth,
  Configuration::StyleConfigKeys(). This test guards that: it gives every
  persisted style a distinct, prefix-derived color, writes the styles to a
  temporary config file, reads them back into a fresh Configuration, and checks
  that each style comes back with the color stored under its own key. A future
  read/write key mismatch makes a style read back the wrong color (or a default)
  and fails the test instead of shipping as a silent settings bug.

  Also guards a second, previously-undiscovered bug in the same area: TS_
  ASCIIMATHS is supposed to default to a genuinely monospace font (Maxima's
  own ASCII-art 2D printer pads output with literal spaces on the assumption
  every character is the same width -- see AGENTS.md's "ASCII-art 2D
  display" notes), and Styles::SetDefaults() does pick one. But
  Style::Read() used to have an "else SetFontName(wxNORMAL_FONT->
  GetFaceName())" branch that fired whenever a style's fontname key was
  missing from the persisted config -- which is the *common* case, true for
  every user who never explicitly changed a font in Options. Since
  ReadConfig() always calls ReadStyles() (reading the live config) right
  after SetDefaults() runs, this silently clobbered every style's
  carefully-chosen default font (ASCII maths' monospace font included) with
  one generic UI font, on every fresh install. Every other field in
  Style::Read() already followed the documented contract ("Only touches the
  attributes that were successfully read. Remaining attributes are
  unchanged.") -- only fontname didn't.
*/

#include <wx/app.h>
#include <wx/colour.h>
#include <wx/fileconf.h>
#include <wx/filefn.h>
#include <wx/filename.h>
#include <wx/font.h>
#include <wx/log.h>

#include "Configuration.h"
#include "cells/TextStyle.h"

#include <cstdint>
#include <cstdlib>
#ifndef _WIN32
#endif

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
// A deterministic, distinct color per config-key prefix (an FNV-1a hash of the
// prefix). Keying off the prefix (not the style) keeps the two styles that
// deliberately share a key -- TS_CURSOR and TS_ACTIVE_CELL_BRACKET both use
// "Style/ActiveCellBracket/" -- consistent instead of clashing.
wxColour ColorForPrefix(const wxString &prefix) {
  std::uint32_t h = 2166136261u;
  for (const auto ch : prefix)
    h = (h ^ static_cast<std::uint32_t>(static_cast<wxUChar>(ch))) * 16777619u;
  return wxColour(static_cast<unsigned char>(h & 0xFF),
                  static_cast<unsigned char>((h >> 8) & 0xFF),
                  static_cast<unsigned char>((h >> 16) & 0xFF));
}
} // namespace

namespace {
// The light and dark sets get distinct colors so a key/namespace mix-up between
// them is caught. "salt" picks the set's color family; selecting the appearance
// makes GetWritableStyle()/GetStyle() target that set.
void SeedSet(Configuration &cfg, Configuration::Appearance which, const wxString &salt) {
  cfg.SetAppearance(which);
  for (const auto &keyEntry : Configuration::StyleConfigKeys())
    cfg.GetWritableStyle(keyEntry.first)
      ->SetColor(ColorForPrefix(keyEntry.second + salt));
}
} // namespace

SCENARIO("Both the light and dark style sets round-trip through Write/ReadStyles") {
  GIVEN("a configuration with distinct, key-derived colors in each style set") {
    const wxString file = wxFileName::CreateTempFileName(wxS("wxm_styletest"));
    REQUIRE(!file.IsEmpty());

    Configuration cfgWrite;
    SeedSet(cfgWrite, Configuration::Appearance::light, wxEmptyString);
    SeedSet(cfgWrite, Configuration::Appearance::dark, wxS("#dark"));

    WHEN("the styles are written to a file and read into a fresh configuration") {
      cfgWrite.WriteStyles(file);
      Configuration cfgRead;
      // Pre-seed BOTH sets with different colors than were written, so the only
      // way a style can end up with its written color is for ReadStyles() to read
      // it back under the matching key. Otherwise the shared global wxConfig (one
      // Configuration writing it for the next) could mask a key mismatch.
      SeedSet(cfgRead, Configuration::Appearance::light, wxS("#sentinelL"));
      SeedSet(cfgRead, Configuration::Appearance::dark, wxS("#sentinelD"));
      cfgRead.ReadStyles(file);

      THEN("the light set reads back its colors, and switching to dark shows the "
           "dark set's colors") {
        cfgRead.SetAppearance(Configuration::Appearance::light);
        for (const auto &keyEntry : Configuration::StyleConfigKeys()) {
          INFO("LIGHT style " << static_cast<int>(keyEntry.first) << ", key "
                              << keyEntry.second.ToStdString());
          CHECK(cfgRead.GetStyle(keyEntry.first)->GetColor().GetRGB() ==
                ColorForPrefix(keyEntry.second).GetRGB());
        }
        cfgRead.SetAppearance(Configuration::Appearance::dark);
        for (const auto &keyEntry : Configuration::StyleConfigKeys()) {
          INFO("DARK style " << static_cast<int>(keyEntry.first) << ", key "
                             << keyEntry.second.ToStdString());
          CHECK(cfgRead.GetStyle(keyEntry.first)->GetColor().GetRGB() ==
                ColorForPrefix(keyEntry.second + wxS("#dark")).GetRGB());
        }
      }
    }
    wxRemoveFile(file);
  }
}

// The style editor edits the active set, and only Code default and Math
// default carry a font of their own there: the styles that share theirs have
// it copied over by MakeStylesConsistent(). That used to happen in the light
// set only, so in dark appearance a font chosen for Code default never reached
// the code highlighting styles (GH #2527).
SCENARIO("Both style sets keep the shared fonts consistent") {
  for (const auto appearance :
       {Configuration::Appearance::light, Configuration::Appearance::dark}) {
    GIVEN(std::string("the ") +
          (appearance == Configuration::Appearance::dark ? "dark" : "light") +
          " set with new sizes for Code default and Math default") {
      Configuration cfg;
      cfg.SetAppearance(appearance);
      cfg.GetWritableStyle(TS_CODE_DEFAULT)->SetFontSize(AFontSize(23.0));
      cfg.GetWritableStyle(TS_CODE_DEFAULT)->SetBold(false);
      cfg.GetWritableStyle(TS_MATH)->SetFontSize(AFontSize(19.0));

      WHEN("the styles are made consistent") {
        cfg.MakeStylesConsistent();
        THEN("the styles sharing their fonts follow them") {
          CHECK(cfg.GetStyle(TS_CODE_VARIABLE)->GetFontSize().Get() == Approx(23.0));
          CHECK(!cfg.GetStyle(TS_CODE_COMMENT)->IsBold());
          CHECK(cfg.GetStyle(TS_VARIABLE)->GetFontSize().Get() == Approx(19.0));
        }
      }
    }
  }
}

SCENARIO("A worksheet following the system follows a change of the system's "
         "appearance (GH #2826)") {
  GIVEN("the appearance \"follow system\" and a light system") {
    Configuration cfg;
    cfg.SetAppearance(Configuration::Appearance::followSystem);
    // Whatever the test machine's desktop says: start from the light set.
    cfg.FollowSystemAppearance(false);
    const wxColour lightBackground =
      cfg.GetStyle(TS_DOCUMENT_BACKGROUND)->GetColor();

    WHEN("the system turns dark") {
      const bool switched = cfg.FollowSystemAppearance(true);
      THEN("the dark style set is active and the background follows it") {
        CHECK(switched);
        CHECK(cfg.GetStyle(TS_DOCUMENT_BACKGROUND)->GetColor() !=
              lightBackground);
        CHECK(cfg.GetBackgroundBrush().GetColour() ==
              cfg.GetStyle(TS_DOCUMENT_BACKGROUND)->GetColor());
      }
      AND_WHEN("it reports dark again") {
        THEN("nothing needs redrawing") {
          CHECK(!cfg.FollowSystemAppearance(true));
        }
      }
      AND_WHEN("it turns light again") {
        THEN("the light set is back") {
          CHECK(cfg.FollowSystemAppearance(false));
          CHECK(cfg.GetStyle(TS_DOCUMENT_BACKGROUND)->GetColor() ==
                lightBackground);
          CHECK(cfg.GetBackgroundBrush().GetColour() == lightBackground);
        }
      }
    }
  }
  for (const auto appearance :
       {Configuration::Appearance::light, Configuration::Appearance::dark}) {
    GIVEN(std::string("the appearance fixed to ") +
          (appearance == Configuration::Appearance::dark ? "dark" : "light")) {
      Configuration cfg;
      cfg.SetAppearance(appearance);
      const bool dark = cfg.UseDarkMode();
      THEN("a change of the system's appearance changes nothing") {
        CHECK(!cfg.FollowSystemAppearance(!dark));
        CHECK(!cfg.FollowSystemAppearance(dark));
        CHECK(cfg.UseDarkMode() == dark);
      }
    }
  }
}

SCENARIO("TS_ASCIIMATHS defaults to a genuinely fixed-pitch font") {
  GIVEN("a fresh Configuration with nothing persisted for it") {
    // Configuration's constructor reads the live wxConfig::Get() -- wipe it
    // first so this scenario's precondition ("nothing persisted") holds
    // regardless of what an earlier test run (in this process or a previous
    // one; wxConfig persists to a real file in $HOME) left behind. This is
    // exactly the contamination that made this bug hard to pin down while
    // fixing it: a stale persisted fontname from a run predating the fix
    // shadows Styles::SetDefaults()'s new default indefinitely otherwise.
    wxConfig::Get()->DeleteAll();
    Configuration cfg;

    THEN("its font is one wx itself reports as fixed-width") {
      const wxString faceName = cfg.GetStyle(TS_ASCIIMATHS)->GetFontName();
      INFO("resolved face name: " << faceName.ToStdString());
      wxFont font(12, wxFONTFAMILY_DEFAULT, wxFONTSTYLE_NORMAL,
                 wxFONTWEIGHT_NORMAL, false, faceName);
      REQUIRE(font.IsOk());
      REQUIRE(font.IsFixedWidth());
    }
  }
}

SCENARIO("Style::Read() leaves the font name alone when nothing is persisted "
        "for it (GH: ASCII maths font default)") {
  GIVEN("a Style whose font name was already set to something specific, e.g. "
       "by Styles::SetDefaults()") {
    Style style;
    style.SetFontName(wxS("__SentinelFontName__"));

    WHEN("it is Read() from a config source with no fontname key under its "
        "prefix") {
      // style=0 disables both the local and global file, so this never
      // touches disk -- a purely in-memory, always-empty config source.
      wxFileConfig config(wxS("test"), wxS("test"), wxEmptyString,
                         wxEmptyString, 0);
      style.Read(&config, wxS("Style/DoesNotExist/"));

      THEN("the font name is untouched, not reset to some generic fallback -- "
          "matching every other field in Style::Read(), which is documented "
          "to only touch attributes that were successfully read") {
        REQUIRE(style.GetFontName() == wxS("__SentinelFontName__"));
      }
    }
  }
}

class TestApp : public wxApp {
public:
  bool OnInit() override { return true; }
};
wxDECLARE_APP(TestApp);

// wxGTK routes color/font work through GTK, which needs an X display. When run
// via ctest the headless wrapper provides one; when run directly we start ours.
int main(int argc, char **argv) {
  wxLog::EnableLogging(false);
  wxApp::SetInstance(new TestApp());
  wxEntryStart(argc, argv);
  wxTheApp->CallOnInit();

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
