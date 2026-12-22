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
  Tests what the history and the variables sidebar and their filter field do.

  The sidebars are driven the way the program does it: through their public
  functions and by sending their controls the events the user causes.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/config.h>
#include <wx/dcmemory.h>
#include <wx/fileconf.h>
#include <wx/frame.h>
#include <wx/grid.h>
#include <wx/listbox.h>
#include <wx/log.h>
#include <wx/settings.h>

#include "Configuration.h"
#include "EventIDs.h"
#include "sidebars/History.h"
#include "sidebars/RegexCtrl.h"
#include "sidebars/VariablesPane.h"

#include <memory>
#include <vector>

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
Configuration *g_cfg = nullptr;
wxFrame *g_frame = nullptr;

//! The first child (or grandchild) of parent that is of the type T
template <class T> T *FindChild(const wxWindow *parent) {
  for (wxWindow *child : parent->GetChildren()) {
    if (auto *found = dynamic_cast<T *>(child))
      return found;
    if (auto *found = FindChild<T>(child))
      return found;
  }
  return nullptr;
}

//! What a list box shows, from top to bottom
std::vector<wxString> Shown(const wxListBox *list) {
  std::vector<wxString> result;
  for (unsigned int i = 0; i < list->GetCount(); i++)
    result.push_back(list->GetString(i));
  return result;
}

//! Sends window the event choosing a menu item causes
void ChooseMenuItem(wxWindow *window, int id) {
  wxCommandEvent event(wxEVT_MENU, id);
  window->GetEventHandler()->ProcessEvent(event);
}
} // namespace

class TestApp : public wxApp {
public:
  bool OnInit() override { return true; }
};
wxDECLARE_APP(TestApp);

SCENARIO("\"Previous command\" and \"Next command\" walk through the history") {
  auto *history = new History(g_frame, wxID_ANY, g_cfg);
  GIVEN("no commands") {
    THEN("there is nothing to recall") {
      CHECK(history->GetCommand(false).IsEmpty());
      CHECK(history->GetCommand(true).IsEmpty());
    }
  }
  GIVEN("three commands") {
    history->AddToHistory(wxS("a;"));
    history->AddToHistory(wxS("b;"));
    history->UpdateDeferred();
    history->AddToHistory(wxS("c;"));
    history->UpdateDeferred();
    THEN("there is no command after the newest one") {
      CHECK(history->GetCommand(true).IsEmpty());
    }
    THEN("previous means older and next means newer") {
      CHECK(history->GetCommand(false) == wxS("c;"));
      CHECK(history->GetCommand(false) == wxS("b;"));
      CHECK(history->GetCommand(false) == wxS("a;"));
      CHECK(history->GetCommand(false) == wxS("a;"));
      CHECK(history->GetCommand(true) == wxS("b;"));
      CHECK(history->GetCommand(true) == wxS("c;"));
      CHECK(history->GetCommand(true) == wxS("c;"));
    }
    THEN("a new command is the first one to be recalled") {
      history->GetCommand(false);
      history->GetCommand(false);
      history->AddToHistory(wxS("d;"));
      history->UpdateDeferred();
      CHECK(history->GetCommand(false) == wxS("d;"));
    }
    WHEN("the filter matches none of them") {
      FindChild<RegexCtrl>(history)->ChangeValue(wxS("nothing like this"));
      history->RebuildDisplay();
      THEN("there is nothing to recall") {
        CHECK(history->GetCommand(false).IsEmpty());
        CHECK(history->GetCommand(true).IsEmpty());
      }
    }
  }
  history->Destroy();
}

SCENARIO("The history shows every command once") {
  auto *history = new History(g_frame, wxID_ANY, g_cfg);
  const auto *list = FindChild<wxListBox>(history);
  REQUIRE(list != nullptr);
  history->AddToHistory(wxS("a;"));
  history->UpdateDeferred();
  // This one is still waiting for the program to be idle.
  history->AddToHistory(wxS("b;"));

  WHEN("the list is made anew") {
    history->RebuildDisplay();
    history->UpdateDeferred();
    THEN("the waiting command isn't added a second time") {
      CHECK(Shown(list) == std::vector<wxString>{wxS("b;"), wxS("a;")});
    }
  }
  WHEN("it is cleared") {
    ChooseMenuItem(history, clear_history);
    history->UpdateDeferred();
    THEN("the waiting command doesn't come back") { CHECK(Shown(list).empty()); }
  }
  history->Destroy();
}

SCENARIO("The filter field marks an invalid regex and reacts to its mode") {
  auto *filter = new RegexCtrl(g_frame, wxID_ANY, g_cfg, wxS("test"));
  const wxColour normal = wxSystemSettings::GetColour(wxSYS_COLOUR_WINDOWTEXT);
  ChooseMenuItem(filter, EventIDs::menu_regex_isRegex);

  filter->SetValue(wxS("a+b"));
  const wxColour valid = filter->GetForegroundColour();
  const wxString validTip = filter->GetToolTipText();
  CHECK(filter->Matches(wxS("xaab")));
  CHECK(!filter->Matches(wxS("a+b")));

  THEN("an invalid regex looks different from a valid one") {
    filter->SetValue(wxS("a(b"));
    CHECK(filter->GetForegroundColour() != valid);
    CHECK(filter->GetToolTipText() != validTip);
    AND_THEN("the mark disappears with the text") {
      filter->SetValue(wxEmptyString);
      CHECK(filter->GetForegroundColour() == normal);
      CHECK(filter->GetToolTipText() == validTip);
    }
  }
  THEN("switching to a text search changes what the same text matches") {
    wxTheApp->ProcessPendingEvents();
    int events = 0;
    filter->Bind(REGEX_EVENT, [&events](wxCommandEvent &) { events++; });
    ChooseMenuItem(filter, EventIDs::menu_regex_isTextSearch);
    wxTheApp->ProcessPendingEvents();
    CHECK(events == 1);
    CHECK(filter->Matches(wxS("a+b")));
    CHECK(filter->GetForegroundColour() == normal);
    AND_THEN("switching back uses the text typed meanwhile") {
      filter->SetValue(wxS("c+d"));
      ChooseMenuItem(filter, EventIDs::menu_regex_isRegex);
      CHECK(filter->Matches(wxS("ccd")));
    }
  }
  filter->Destroy();
}

SCENARIO("The variables sidebar always has an empty row for a new name") {
  auto *pane = new Variablespane(g_frame);
  auto *grid = FindChild<wxGrid>(pane);
  REQUIRE(grid != nullptr);
  pane->AddWatch(wxS("a"));
  const int rows = grid->GetNumberRows();
  REQUIRE(rows >= 2);
  REQUIRE(grid->GetCellValue(rows - 1, 0).IsEmpty());

  THEN("also after deleting the row that was empty") {
    // What "Remove" in the context menu does, minus the menu
    grid->DeleteRows(rows - 1);
    wxGridEvent event(wxID_ANY, wxEVT_GRID_CELL_CHANGED, pane, rows - 1, 0);
    pane->OnTextChange(event);
    REQUIRE(grid->GetNumberRows() >= 2);
    CHECK(grid->GetCellValue(grid->GetNumberRows() - 1, 0).IsEmpty());
    CHECK(pane->GetVarnames() == std::vector<wxString>{wxS("a"), wxString()});
  }
  THEN("values are readable whatever the theme's colors are") {
    grid->SetDefaultCellTextColour(wxColour(250, 240, 230));
    pane->VariableValue(wxS("a"), wxS("1"));
    CHECK(grid->GetCellTextColour(0, 1) == wxColour(250, 240, 230));
  }
  THEN("a name ending in a backslash doesn't read past its end") {
    pane->AddWatchCode(wxS("b\\"));
    pane->AddWatchCode(wxS("\\%c"));
    CHECK(pane->GetVarnames() ==
          std::vector<wxString>{wxS("a"), wxS("b"), wxS("%c"), wxString()});
  }
  pane->Destroy();
}

int main(int argc, char **argv) {
  wxLog::EnableLogging(false);
  wxApp::SetInstance(new TestApp());
  wxEntryStart(argc, argv);
  wxTheApp->CallOnInit();
  // In memory only: neither the user's settings nor those of an earlier run
  wxConfigBase::Set(new wxFileConfig(wxS("test"), wxEmptyString, wxEmptyString,
                                     wxEmptyString, 0));

  wxBitmap bmp(400, 400);
  wxMemoryDC dc(bmp);
  auto cfg = std::make_unique<Configuration>(&dc);
  g_cfg = cfg.get();
  g_frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));

  const int result = Catch::Session().run(argc, argv);
  cfg.reset();
  dc.SelectObject(wxNullBitmap);
  wxEntryCleanup();
  return result;
}
