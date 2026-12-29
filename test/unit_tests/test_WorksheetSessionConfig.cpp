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
  Each worksheet session owns its settings (GH #2883, step 6).

  Once a window holds several worksheets, each keeps its own Configuration:
  the page settings of one document must not leak into another, while the
  user's settings -- the default page settings among them -- reach every
  session through the config storage, as they reach every window today.
*/

#include <wx/app.h>
#include <wx/config.h>
#include <wx/fileconf.h>
#include <wx/filefn.h>
#include <wx/filename.h>
#include <wx/log.h>

#include "Configuration.h"
#include "WorksheetSession.h"
#include "graphical_io/PageSettings.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

SCENARIO("Two worksheet sessions keep their documents' page settings apart") {
  WorksheetSession first;
  WorksheetSession second;
  Configuration &a = first.GetConfiguration();
  Configuration &b = second.GetConfiguration();
  a.ReadConfig();
  b.ReadConfig();

  THEN("each has a configuration of its own") { REQUIRE(&a != &b); }

  WHEN("one document gets page settings of its own") {
    wxm::PageSettings letter = a.DefaultPageSettings();
    letter.paper = wxPAPER_LETTER;
    letter.orientation = wxLANDSCAPE;
    a.DocumentPageSettings(letter);
    THEN("that document is printed on them") {
      REQUIRE(a.PageSettingsInUse() == letter);
    }
    THEN("the other document still has none and uses the defaults") {
      REQUIRE_FALSE(b.DocumentPageSettings());
      REQUIRE(b.PageSettingsInUse() == b.DefaultPageSettings());
    }
  }

  WHEN("the default page settings are changed and saved through one session") {
    wxm::PageSettings defaults = a.DefaultPageSettings();
    defaults.paper = (defaults.paper == wxPAPER_A5) ? wxPAPER_A4 : wxPAPER_A5;
    defaults.marginLeft += 7;
    a.DefaultPageSettings(defaults);
    a.WriteSettings();
    THEN("the other one notices, and reading the settings again gives it the new defaults") {
      REQUIRE(b.UpdateNeeded());
      b.ReadConfig();
      REQUIRE(b.DefaultPageSettings() == defaults);
      REQUIRE(b.PageSettingsInUse() == defaults);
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

  // A session's configuration writes the user's settings back when it goes:
  // keep that in a scratch file rather than in the developer's own settings.
  const wxString file = wxFileName::CreateTempFileName(wxS("wxm_sessioncfg"));
  wxConfigBase *const old = wxConfig::Set(new wxFileConfig(wxS("wxMaxima"), wxEmptyString, file));

  const int result = Catch::Session().run(argc, argv);

  delete wxConfig::Set(old);
  wxRemoveFile(file);
  wxEntryCleanup();
  return result;
}
