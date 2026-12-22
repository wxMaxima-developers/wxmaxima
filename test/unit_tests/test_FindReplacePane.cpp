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
  Tests for the settings of the find and replace pane.

  Two of these panes exist in every wxMaxima window as soon as the find dialog
  was opened: the one in the dialog and the dockable one, each with settings of
  its own that are loaded from the configuration at startup. Each used to write
  its settings back when it was destroyed. The dockable pane goes last, so what
  the user had changed in the dialog was replaced by what was stored before.
*/

#include <wx/app.h>
#include <wx/checkbox.h>
#include <wx/combobox.h>
#include <wx/fileconf.h>
#include <wx/frame.h>
#include <wx/log.h>
#include <wx/radiobut.h>

#include "dialogs/FindReplacePane.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

class TestApp : public wxApp {
public:
  bool OnInit() override { return true; }
};
wxDECLARE_APP(TestApp);

namespace {
//! The pane's control of the given type that carries this label
template <typename Control>
Control *FindControl(const FindReplacePane *pane, const wxString &label) {
  for (wxWindow *child : pane->GetChildren()) {
    auto *control = dynamic_cast<Control *>(child);
    if (control && (control->GetLabel() == label))
      return control;
  }
  return nullptr;
}

//! Selects a radio button and tells the pane, as a click does
void Click(wxRadioButton *button) {
  button->SetValue(true);
  wxCommandEvent event(wxEVT_RADIOBUTTON, button->GetId());
  event.SetEventObject(button);
  event.SetInt(1);
  button->ProcessWindowEvent(event);
}

//! Sets a check box and tells the pane, as a click does
void Click(wxCheckBox *box, bool value) {
  box->SetValue(value);
  wxCommandEvent event(wxEVT_CHECKBOX, box->GetId());
  event.SetEventObject(box);
  event.SetInt(value);
  box->ProcessWindowEvent(event);
}

/*! Gives each scenario an empty configuration that never touches the disk

  Set for the scenario's lifetime only; the previous one is restored after it.
*/
class EmptyConfig {
public:
  EmptyConfig()
    : m_config(wxEmptyString, wxEmptyString, wxEmptyString, wxEmptyString, 0),
      m_old(wxConfig::Set(&m_config)) {}
  ~EmptyConfig() { wxConfig::Set(m_old); }
  EmptyConfig(const EmptyConfig &) = delete;
  EmptyConfig &operator=(const EmptyConfig &) = delete;

private:
  wxFileConfig m_config;
  wxConfigBase *m_old;
};
} // namespace

SCENARIO("What is changed in one find pane isn't undone by the other one") {
  const EmptyConfig config;
  GIVEN("a dialog's pane and a dockable pane that is never used") {
    auto *frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
    FindReplacePane::FindReplaceData dialogData;
    FindReplacePane::FindReplaceData dockableData;
    dialogData.LoadFromConfig();
    dockableData.LoadFromConfig();
    REQUIRE(!dialogData.GetRegexSearch());
    REQUIRE((dialogData.GetFlags() & wxFR_DOWN));
    auto *dialogPane = new FindReplacePane(frame, &dialogData);
    auto *dockablePane = new FindReplacePane(frame, &dockableData);

    WHEN("settings are changed in the dialog and both panes are closed") {
      Click(FindControl<wxRadioButton>(dialogPane, _("Regex")));
      Click(FindControl<wxRadioButton>(dialogPane, _("Up")));
      Click(FindControl<wxCheckBox>(dialogPane, _("Output")), false);
      dialogPane->Destroy();
      dockablePane->Destroy();

      THEN("the next session starts with the changed settings") {
        FindReplacePane::FindReplaceData next;
        next.LoadFromConfig();
        CHECK(next.GetRegexSearch());
        CHECK(!(next.GetFlags() & wxFR_DOWN));
        CHECK((next.GetFlags() & FindReplacePane::wxFR_SEARCH_IN_INPUT));
        CHECK(!(next.GetFlags() & FindReplacePane::wxFR_SEARCH_IN_OUTPUT));
      }
    }
    frame->Destroy();
  }
}

SCENARIO("An invalid regex is marked as soon as regex search is selected") {
  const EmptyConfig config;
  GIVEN("a pane searching for plain text that isn't a valid regex") {
    auto *frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
    FindReplacePane::FindReplaceData data;
    data.LoadFromConfig();
    auto *pane = new FindReplacePane(frame, &data);
    wxComboBox *searchText = nullptr;
    // The first combo box is the search text, the second the replacement.
    for (wxWindow *child : pane->GetChildren())
      if (!searchText)
        searchText = dynamic_cast<wxComboBox *>(child);
    REQUIRE(searchText);
    searchText->SetValue(wxS("f(x"));
    REQUIRE(data.GetFindString() == wxS("f(x"));
    const wxColour normal = searchText->GetForegroundColour();

    WHEN("the search is switched to regex and back") {
      Click(FindControl<wxRadioButton>(pane, _("Regex")));
      const wxColour asRegex = searchText->GetForegroundColour();
      Click(FindControl<wxRadioButton>(pane, _("Simple")));
      const wxColour asText = searchText->GetForegroundColour();
      THEN("it is only marked while it is a regex") {
        CHECK(asRegex != normal);
        CHECK(asText == normal);
      }
    }
    frame->Destroy();
  }
}

int main(int argc, char **argv) {
  wxLog::EnableLogging(false);
  wxApp::SetInstance(new TestApp());
  wxEntryStart(argc, argv);
  wxTheApp->CallOnInit();
  const int result = Catch::Session().run(argc, argv);
  wxEntryCleanup();
  return result;
}
