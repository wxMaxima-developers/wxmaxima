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
  Round-trip regression test for the mechanical scalar configuration settings.

  ReadConfig() and the settings-writing side used to carry independent,
  hand-synced config->Read()/config->Write() call pairs; if the two ever
  drifted (a typo, or a key renamed on only one side) the affected setting
  silently stopped round-tripping - the same recurring bug class the styles
  had before Configuration::StyleConfigKeys().

  Both sides now iterate Configuration::ScalarConfigSettings(). This test
  guards that table: it perturbs every listed member away from its default,
  writes the settings to a temporary config file, reads them back into a
  fresh Configuration, and checks every member arrives unchanged. A future
  key or type mismatch leaves the fresh instance at the default value for
  that key and fails the test naming it.
*/

#include <wx/app.h>
#include <wx/fileconf.h>
#include <wx/filefn.h>
#include <wx/filename.h>
#include <wx/log.h>

#include "Configuration.h"

#include <algorithm>
#include <climits>
#include <cstdlib>
#include <new>
#include <type_traits>
#include <variant>
#include <vector>
#include <utility>
#ifndef _WIN32
#endif

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
/*! Moves every setting listed in ScalarConfigSettings() away from its default.

  Bools are flipped, strings gain a suffix and numbers are incremented by one.
  The perturbation must stay within the legal range of every clamped setting
  (showLength <= 3 has default 2, tocDepth >= 1, displayedDigits >= 20 has a
  three-digit default); if a table entry's default sits at the top of its
  range, list it below so it is perturbed downwards instead. autoWrapMode
  needs that: its range is 0..2 and its default became 2 when code line
  wrapping was enabled by default, so +1 would get clamped on read.
*/
void Perturb(Configuration &cfg) {
  for (const auto &setting : Configuration::ScalarConfigSettings()) {
    const long numberDelta =
      (wxString(setting.key) == wxS("autoWrapMode")) ? -1 : +1;
    std::visit(
      [&](auto member) {
        using Member = std::remove_reference_t<decltype(cfg.*member)>;
        if constexpr (std::is_same_v<Member, bool>)
          cfg.*member = !(cfg.*member);
        else if constexpr (std::is_same_v<Member, wxString>)
          (cfg.*member) += wxS("X");
        else
          cfg.*member = (cfg.*member) + numberDelta;
      },
      setting.member);
  }
}
} // namespace

SCENARIO("Every scalar setting in the table round-trips through write and read") {
  GIVEN("a configuration whose scalar settings all differ from the defaults") {
    const wxString file = wxFileName::CreateTempFileName(wxS("wxm_configtest"));
    REQUIRE(!file.IsEmpty());

    Configuration cfgWrite(nullptr, Configuration::temporary);
    Perturb(cfgWrite);

    WHEN("the settings are written to a file and read into a fresh configuration") {
      cfgWrite.WriteStyles(file);

      // ReadConfig() reads from the global wxConfig, so point it at our file
      // for the duration of the read (restoring the old one afterwards).
      wxConfigBase *oldConfig = wxConfig::Get(false);
      wxConfigBase *fileConfig =
        new wxFileConfig(wxS("wxMaxima"), wxEmptyString, file);
      wxConfig::Set(fileConfig);
      Configuration cfgRead(nullptr, Configuration::temporary);
      cfgRead.ReadConfig();
      wxConfig::Set(oldConfig);
      delete fileConfig;

      THEN("every member of the settings table arrives unchanged") {
        for (const auto &setting : Configuration::ScalarConfigSettings()) {
          INFO("config key: " << wxString(setting.key).ToStdString());
          std::visit(
            [&](auto member) {
              CHECK(cfgRead.*member == cfgWrite.*member);
            },
            setting.member);
        }
      }
    }
    wxRemoveFile(file);
  }
}

namespace {
//! How many wxWidgets assertions have failed since the counter was reset
int g_failedAsserts = 0;

/*! Constructs a Configuration in memory that is first filled with fillValue.

  Whatever the constructor leaves uninitialised keeps that value, so two
  Configurations built over different fill patterns differ exactly in the
  members nobody initialised.
*/
Configuration *ConfigurationOverPattern(int fillValue) {
  void *memory = ::operator new(sizeof(Configuration),
                                std::align_val_t(alignof(Configuration)));
  std::fill_n(static_cast<int *>(memory), sizeof(Configuration) / sizeof(int),
              fillValue);
  return new (memory) Configuration(nullptr, Configuration::temporary);
}

void DestroyConfiguration(Configuration *cfg) {
  cfg->~Configuration();
  ::operator delete(cfg, std::align_val_t(alignof(Configuration)));
}
} // namespace

SCENARIO("Every scalar setting is initialised before it is read") {
  // wxConfigBase::Read(key, int *) starts with `long l = *pi;` and, if the
  // key isn't stored, keeps that value and asserts `l < INT_MAX`. A table
  // member nobody initialised therefore made startup abort with "int overflow
  // in wxConfig::Read" whenever its memory happened to hold 0x7fffffff --
  // m_aiChatProvider, in every build without the AI tools, did exactly that
  // and failed random batch tests on CI in 2026-11.
  GIVEN("an empty configuration file") {
    const wxString file = wxFileName::CreateTempFileName(wxS("wxm_configtest"));
    REQUIRE(!file.IsEmpty());
    wxConfigBase *oldConfig = wxConfig::Get(false);
    wxConfigBase *fileConfig =
      new wxFileConfig(wxS("wxMaxima"), wxEmptyString, file);
    wxConfig::Set(fileConfig);

    WHEN("configurations are built in memory holding INT_MAX and holding 0") {
      g_failedAsserts = 0;
      wxAssertHandler_t oldHandler =
        wxSetAssertHandler([](const wxString &, int, const wxString &,
                              const wxString &, const wxString &) {
          g_failedAsserts++;
        });
      Configuration *overMaxInt = ConfigurationOverPattern(INT_MAX);
      Configuration *overZero = ConfigurationOverPattern(0);
      wxSetAssertHandler(oldHandler);

      THEN("no wxWidgets assertion fails") {
        CHECK(g_failedAsserts == 0);
      }
      THEN("every member of the settings table has the same value in both") {
        for (const auto &setting : Configuration::ScalarConfigSettings()) {
          INFO("config key: " << wxString(setting.key).ToStdString());
          std::visit(
            [&](auto member) {
              CHECK(overMaxInt->*member == overZero->*member);
            },
            setting.member);
        }
      }
      DestroyConfiguration(overMaxInt);
      DestroyConfiguration(overZero);
    }
    wxConfig::Set(oldConfig);
    delete fileConfig;
    wxRemoveFile(file);
  }
}

SCENARIO("An out-of-range label choice in the configuration file is corrected") {
  wxConfigBase *oldConfig = wxConfig::Get(false);
  // style = 0: in memory only, no file is read or written.
  wxFileConfig fileConfig(wxEmptyString, wxEmptyString, wxEmptyString,
                          wxEmptyString, 0);
  wxConfig::Set(&fileConfig);
  for (const auto &[stored, expected] :
       {std::pair<long, Configuration::showLabels>{42, Configuration::labels_none},
        {-3, Configuration::labels_automatic},
        {2, Configuration::labels_useronly}}) {
    fileConfig.Write(wxS("showLabelChoice"), stored);
    Configuration cfg(nullptr, Configuration::temporary);
    cfg.ReadConfig();
    CHECK(cfg.GetLabelChoice() == expected);
  }
  wxConfig::Set(oldConfig);
}

SCENARIO("Settings written only by WriteSettings() survive an OK-path round-trip") {
  // These two are stored as an XML blob (a hash map, not a plain scalar) and
  // so can't move into ScalarConfigSettings(); they are written only by
  // Configuration::WriteSettings() -- NOT by WriteStyles(), which persists
  // just the styles plus the scalar table. The preferences dialog must
  // therefore save through WriteSettings(): persisting through WriteStyles()
  // (as ConfigDialogue::WriteSettings() once did) silently dropped every
  // WriteSettings()-only setting on OK, and the OK path's following
  // ReadConfig() then reset the live value to the old stored one.
  GIVEN("a configuration whose WriteSettings()-only members differ from the "
        "defaults") {
    const wxString file = wxFileName::CreateTempFileName(wxS("wxm_configtest"));
    REQUIRE(!file.IsEmpty());

    Configuration cfgWrite(nullptr, Configuration::temporary);
    cfgWrite.SetMaximaEnvVar(wxS("SOME_VAR"), wxS("some value"));
    cfgWrite.HideMarkerForThisMessage(wxS("a message"), true);

    WHEN("they are written with WriteSettings() and read into a fresh "
         "configuration") {
      cfgWrite.WriteSettings(file);

      wxConfigBase *oldConfig = wxConfig::Get(false);
      wxConfigBase *fileConfig =
        new wxFileConfig(wxS("wxMaxima"), wxEmptyString, file);
      wxConfig::Set(fileConfig);
      Configuration cfgRead(nullptr, Configuration::temporary);
      cfgRead.ReadConfig();
      wxConfig::Set(oldConfig);
      delete fileConfig;

      THEN("both arrive unchanged") {
        const auto &envVars = cfgRead.MaximaEnvVars();
        const auto it = envVars.find(wxS("SOME_VAR"));
        CHECK(it != envVars.end());
        if (it != envVars.end())
          CHECK(it->second == wxS("some value"));
        CHECK(cfgRead.HideMarkerForThisMessage(wxS("a message")));
      }
    }
    wxRemoveFile(file);
  }
}

// Reads a fresh configuration from a config file, the way the dialog's OK
// path does after writing it.
static Configuration::OversizedMatrices ReadOversizedMatrices(const wxString &file) {
  wxConfigBase *oldConfig = wxConfig::Get(false);
  wxConfigBase *fileConfig = new wxFileConfig(wxS("wxMaxima"), wxEmptyString, file);
  wxConfig::Set(fileConfig);
  Configuration cfgRead(nullptr, Configuration::temporary);
  cfgRead.ReadConfig();
  wxConfig::Set(oldConfig);
  delete fileConfig;
  return cfgRead.GetOversizedMatrices();
}

SCENARIO("How oversized matrices are shown survives a round-trip") {
  // An enum, so it can't live in ScalarConfigSettings() and its read and
  // write are a hand-synced pair -- exactly what that table's own test
  // exists to catch drifting, so it needs a test of its own.
  GIVEN("a configuration set to show oversized matrices in full") {
    // Deliberately not the default (eliding): a setting that fails to
    // round-trip reads back as the default, so testing with the default
    // would pass whether the round trip works or not.
    const wxString file = wxFileName::CreateTempFileName(wxS("wxm_configtest"));
    REQUIRE(!file.IsEmpty());
    Configuration cfgWrite(nullptr, Configuration::temporary);
    REQUIRE(cfgWrite.GetOversizedMatrices() ==
            Configuration::OversizedMatrices::elide);
    cfgWrite.SetOversizedMatrices(Configuration::OversizedMatrices::showInFull);

    WHEN("it is written and read into a fresh configuration") {
      cfgWrite.WriteSettings(file);
      THEN("the fresh configuration shows them in full too") {
        CHECK(ReadOversizedMatrices(file) ==
              Configuration::OversizedMatrices::showInFull);
      }
    }
    wxRemoveFile(file);
  }

  GIVEN("a config file holding a value this version doesn't know") {
    const wxString file = wxFileName::CreateTempFileName(wxS("wxm_configtest"));
    REQUIRE(!file.IsEmpty());
    {
      wxFileConfig fileConfig(wxS("wxMaxima"), wxEmptyString, file);
      fileConfig.Write(wxS("oversizedMatrices"), 7);
      fileConfig.Flush();
    }
    THEN("reading it falls back to the default, eliding") {
      CHECK(ReadOversizedMatrices(file) ==
            Configuration::OversizedMatrices::elide);
    }
    wxRemoveFile(file);
  }
}

static Configuration::ImageBackdrop ReadImageBackdrop(const wxString &file) {
  wxConfigBase *oldConfig = wxConfig::Get(false);
  wxConfigBase *fileConfig = new wxFileConfig(wxS("wxMaxima"), wxEmptyString, file);
  wxConfig::Set(fileConfig);
  Configuration cfgRead(nullptr, Configuration::temporary);
  cfgRead.ReadConfig();
  wxConfig::Set(oldConfig);
  delete fileConfig;
  return cfgRead.GetImageBackdrop();
}

SCENARIO("What is drawn behind transparent images survives a round-trip") {
  GIVEN("a configuration that always draws the backdrop") {
    // Not the default, for the same reason as above.
    const wxString file = wxFileName::CreateTempFileName(wxS("wxm_configtest"));
    REQUIRE(!file.IsEmpty());
    Configuration cfgWrite(nullptr, Configuration::temporary);
    REQUIRE(cfgWrite.GetImageBackdrop() ==
            Configuration::ImageBackdrop::onDarkBackground);
    cfgWrite.SetImageBackdrop(Configuration::ImageBackdrop::always);
    WHEN("it is written and read into a fresh configuration") {
      cfgWrite.WriteSettings(file);
      THEN("the fresh configuration always draws it, too") {
        CHECK(ReadImageBackdrop(file) == Configuration::ImageBackdrop::always);
      }
    }
    wxRemoveFile(file);
  }

  GIVEN("a config file holding a value this version doesn't know") {
    const wxString file = wxFileName::CreateTempFileName(wxS("wxm_configtest"));
    REQUIRE(!file.IsEmpty());
    {
      wxFileConfig fileConfig(wxS("wxMaxima"), wxEmptyString, file);
      fileConfig.Write(wxS("imageBackdrop"), 7);
      fileConfig.Flush();
    }
    THEN("reading it falls back to the default") {
      CHECK(ReadImageBackdrop(file) ==
            Configuration::ImageBackdrop::onDarkBackground);
    }
    wxRemoveFile(file);
  }
}

//! Reads a configuration from a config file holding exactly the given entries
static bool ReadMaximaHelpInConsole(const std::vector<std::pair<wxString, long>> &entries) {
  const wxString file = wxFileName::CreateTempFileName(wxS("wxm_configtest"));
  REQUIRE(!file.IsEmpty());
  {
    wxFileConfig fileConfig(wxS("wxMaxima"), wxEmptyString, file);
    for (const auto &entry : entries)
      fileConfig.Write(entry.first, entry.second);
    fileConfig.Flush();
  }
  wxConfigBase *oldConfig = wxConfig::Get(false);
  wxConfigBase *fileConfig = new wxFileConfig(wxS("wxMaxima"), wxEmptyString, file);
  wxConfig::Set(fileConfig);
  Configuration cfgRead(nullptr, Configuration::temporary);
  cfgRead.ReadConfig();
  wxConfig::Set(oldConfig);
  delete fileConfig;
  wxRemoveFile(file);
  return cfgRead.MaximaHelpInConsole();
}

//! Whether scalable plots are on after reading a config holding these entries
static bool ReadUseSVG(const std::vector<std::pair<wxString, long>> &entries) {
  const wxString file = wxFileName::CreateTempFileName(wxS("wxm_configtest"));
  REQUIRE(!file.IsEmpty());
  {
    wxFileConfig fileConfig(wxS("wxMaxima"), wxEmptyString, file);
    for (const auto &entry : entries)
      fileConfig.Write(entry.first, entry.second);
    fileConfig.Flush();
  }
  wxConfigBase *oldConfig = wxConfig::Get(false);
  wxConfigBase *fileConfig = new wxFileConfig(wxS("wxMaxima"), wxEmptyString, file);
  wxConfig::Set(fileConfig);
  Configuration cfgRead(nullptr, Configuration::temporary);
  cfgRead.ReadConfig();
  wxConfig::Set(oldConfig);
  delete fileConfig;
  wxRemoveFile(file);
  return cfgRead.UseSVG();
}

SCENARIO("Scalable plots are opt-in") {
  // The SVG renderer refuses to draw some plots at all.
  GIVEN("a fresh config") {
    THEN("plots are bitmaps") {
      CHECK(!ReadUseSVG({}));
    }
  }
  GIVEN("a config written while SVG plots were the default (26.10-26.12)") {
    THEN("its useSVGPlots=1 is that default, not a choice, and is ignored") {
      CHECK(!ReadUseSVG({{wxS("useSVGPlots"), 1}}));
    }
  }
  GIVEN("a config in which scalable plots were switched on") {
    THEN("they stay on") {
      CHECK(ReadUseSVG({{wxS("scalablePlots"), 1}}));
    }
  }
}

SCENARIO("Old configs keep Maxima's help on the console if they had it there") {
  // Before there was one setting for where help is shown, maximaHelpFormat
  // said where Maxima showed its own help: 0 = console, 1 = sidebar,
  // 2 = browser. Sidebar and browser are now the general "show help in"
  // setting's business; only the console has an equivalent.
  GIVEN("a config from before the merge that showed Maxima's help on the console") {
    THEN("Maxima's help stays on the console") {
      CHECK(ReadMaximaHelpInConsole({{wxS("maximaHelpFormat"), 0}}));
    }
  }
  GIVEN("a config from before the merge that showed it in the sidebar or a browser") {
    THEN("Maxima's help goes where all other help goes") {
      CHECK(!ReadMaximaHelpInConsole({{wxS("maximaHelpFormat"), 1}}));
      CHECK(!ReadMaximaHelpInConsole({{wxS("maximaHelpFormat"), 2}}));
    }
  }
  GIVEN("a config that has both the old and the new key") {
    THEN("the new key wins") {
      CHECK(!ReadMaximaHelpInConsole({{wxS("maximaHelpFormat"), 0},
                                      {wxS("maximaHelpInConsole"), 0}}));
    }
  }
  GIVEN("a fresh config") {
    THEN("Maxima's help goes where all other help goes") {
      CHECK(!ReadMaximaHelpInConsole({}));
    }
  }
}

SCENARIO("Maxima is told where to show its help") {
  Configuration cfg(nullptr, Configuration::temporary);
  GIVEN("Maxima's help on the console") {
    cfg.MaximaHelpInConsole(true);
    THEN("output_format_for_help is set to text, quietly") {
      CHECK(cfg.MaximaHelpFormatCommand() ==
            wxS(":lisp-quiet (msetq $output_format_for_help '$text)\n"));
    }
  }
  GIVEN("Maxima's help where all other help goes") {
    cfg.MaximaHelpInConsole(false);
    THEN("Maxima hands the topics to wxMaxima") {
      CHECK(cfg.MaximaHelpFormatCommand() ==
            wxS(":lisp-quiet (msetq $output_format_for_help '$frontend)\n"));
    }
  }
}

SCENARIO("Transparent images get a backdrop exactly where the setting says (GH #2227)") {
  Configuration cfg(nullptr, Configuration::temporary);
  const auto setBackground = [&cfg](const wxColour &color) {
    cfg.GetWritableStyle(TS_DOCUMENT_BACKGROUND)->SetColor(color);
  };
  GIVEN("the default setting") {
    REQUIRE(cfg.GetImageBackdrop() == Configuration::ImageBackdrop::onDarkBackground);
    THEN("a white worksheet gets no backdrop") {
      setBackground(*wxWHITE);
      CHECK(!cfg.DrawImageBackdrop());
    }
    THEN("a dark worksheet gets one") {
      setBackground(wxColour(30, 30, 30));
      CHECK(cfg.DrawImageBackdrop());
    }
    THEN("printing a dark worksheet doesn't, since paper is white") {
      setBackground(wxColour(30, 30, 30));
      cfg.SetPrinting(true);
      CHECK(!cfg.DrawImageBackdrop());
      cfg.SetPrinting(false);
    }
  }
  GIVEN("the backdrop switched off") {
    cfg.SetImageBackdrop(Configuration::ImageBackdrop::none);
    THEN("not even a dark worksheet gets one") {
      setBackground(wxColour(30, 30, 30));
      CHECK(!cfg.DrawImageBackdrop());
    }
  }
  GIVEN("the backdrop switched on for good") {
    cfg.SetImageBackdrop(Configuration::ImageBackdrop::always);
    THEN("a white worksheet gets one, too") {
      setBackground(*wxWHITE);
      CHECK(cfg.DrawImageBackdrop());
    }
  }
}

//! Reads where help is shown from a config file holding exactly these entries
static bool ReadShowHelpInSidebar(const std::vector<std::pair<wxString, long>> &entries) {
  const wxString file = wxFileName::CreateTempFileName(wxS("wxm_configtest"));
  REQUIRE(!file.IsEmpty());
  {
    wxFileConfig fileConfig(wxS("wxMaxima"), wxEmptyString, file);
    for (const auto &entry : entries)
      fileConfig.Write(entry.first, entry.second);
    fileConfig.Flush();
  }
  wxConfigBase *oldConfig = wxConfig::Get(false);
  wxConfigBase *fileConfig = new wxFileConfig(wxS("wxMaxima"), wxEmptyString, file);
  wxConfig::Set(fileConfig);
  Configuration cfgRead(nullptr, Configuration::temporary);
  cfgRead.ReadConfig();
  wxConfig::Set(oldConfig);
  delete fileConfig;
  wxRemoveFile(file);
  return cfgRead.InternalHelpBrowser();
}

SCENARIO("A stored \"no\" from a build that couldn't offer the help sidebar doesn't hide it") {
  // On Windows the sidebar wasn't offered until WebView2Loader.dll was
  // shipped, and every config there stored useInternalHelpBrowser=false.
  GIVEN("an old key saying \"no\" that was written on Windows") {
    THEN("it is read as the default") {
      CHECK(Configuration::ShowHelpInSidebarFromOldKey(false, true, true));
      CHECK(!Configuration::ShowHelpInSidebarFromOldKey(false, true, false));
    }
  }
  GIVEN("an old key saying \"yes\" that was written on Windows") {
    THEN("that choice is kept") {
      CHECK(Configuration::ShowHelpInSidebarFromOldKey(true, true, false));
    }
  }
  GIVEN("an old key written elsewhere, where the sidebar was offered") {
    THEN("it is the user's choice either way") {
      CHECK(!Configuration::ShowHelpInSidebarFromOldKey(false, false, true));
      CHECK(Configuration::ShowHelpInSidebarFromOldKey(true, false, false));
    }
  }
}

SCENARIO("Where help is shown survives a round-trip where the sidebar is offered") {
  Configuration cfg(nullptr, Configuration::temporary);
  if (!cfg.OfferInternalHelpBrowser())
    return; // Built without wxWebView: there is no choice to store.
  GIVEN("help shown in a browser") {
    const wxString file = wxFileName::CreateTempFileName(wxS("wxm_configtest"));
    REQUIRE(!file.IsEmpty());
    cfg.InternalHelpBrowser(false);
    cfg.WriteStyles(file);
    THEN("it is read back as the browser, under the new key") {
      wxFileConfig fileConfig(wxS("wxMaxima"), wxEmptyString, file);
      CHECK(fileConfig.HasEntry(wxS("showHelpInSidebar")));
      CHECK(!fileConfig.HasEntry(wxS("useInternalHelpBrowser")));
      CHECK(!ReadShowHelpInSidebar({{wxS("showHelpInSidebar"), 0}}));
    }
    wxRemoveFile(file);
  }
  GIVEN("a config with both keys") {
    THEN("the new key wins") {
      CHECK(ReadShowHelpInSidebar({{wxS("useInternalHelpBrowser"), 0},
                                   {wxS("showHelpInSidebar"), 1}}));
    }
  }
  GIVEN("a fresh config") {
    THEN("help is shown in the sidebar") {
      CHECK(ReadShowHelpInSidebar({}));
    }
  }
}

SCENARIO("The user's environment variables win over wxMaxima's own ones") {
  Configuration cfg(nullptr, Configuration::temporary);
  wxSetEnv(wxS("WXM_TEST_VARIABLE"), wxS("inherited"));
  wxSetEnv(wxS("WXM_TEST_OTHER"), wxS("kept"));
  cfg.SetMaximaEnvVar(wxS("WXM_TEST_VARIABLE"), wxS("configured"));
  wxEnvVariableHashMap environment = cfg.MaximaEnvironment();
  CHECK(environment[wxS("WXM_TEST_VARIABLE")] == wxS("configured"));
  CHECK(environment[wxS("WXM_TEST_OTHER")] == wxS("kept"));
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

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
