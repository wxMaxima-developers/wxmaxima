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
  Tests for HelpBrowser::HasContent(), ShowStartPageIfEmpty() and the help
  sidebar's minimum size.

  The help sidebar creates its browser only when something asks for help, so
  until then it is an empty panel. wxMaximaFrame therefore hides it at
  startup, and if the user opens it by hand before asking for help it shows
  the manual (ShowStartPageIfEmpty()) instead of staying empty.
*/

#include <wx/app.h>
#include <wx/frame.h>
#include <wx/log.h>

#include <wx/button.h>
#include <wx/grid.h>
#include <wx/textctrl.h>

#include "Configuration.h"
#include "MaximaManual.h"
#include "dialogs/LoggingMessageDialog.h"
#include "sidebars/DrawSidebar.h"
#include "sidebars/HelpBrowser.h"
#include "sidebars/UnicodeSidebar.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

#ifdef USE_WEBVIEW
namespace {
//! A help sidebar in a frame of its own, with nothing loaded yet
struct HelpSetup {
  HelpSetup() {
    frame = new wxFrame(nullptr, wxID_ANY, wxS("help browser test"));
    help = new HelpBrowser(frame, nullptr, nullptr,
                           wxS("data:text/html,<p>start page</p>"));
  }
  ~HelpSetup() { frame->Destroy(); }
  wxFrame *frame;
  HelpBrowser *help;
};
} // namespace

SCENARIO("The help sidebar is empty until help is put into it") {
  GIVEN("a freshly created help sidebar") {
    HelpSetup s;
    THEN("it has no content") { CHECK_FALSE(s.help->HasContent()); }
    WHEN("Maxima's ? offers several topics") {
      s.help->SelectKeywords({wxS("integrate"), wxS("integrate_use_rootsof")});
      THEN("the topic list counts as content") { CHECK(s.help->HasContent()); }
    }
    WHEN("it is opened by hand before any help was asked for") {
      s.help->ShowStartPageIfEmpty();
      THEN("it shows the start page") { CHECK(s.help->HasContent()); }
    }
  }
}

SCENARIO("A topic can be chosen before the browser exists") {
  LoggingMessageDialog::SetNonInteractive(true);
  Configuration configuration;
  MaximaManual manual(&configuration);
  wxFrame *frame = new wxFrame(nullptr, wxID_ANY, wxS("help browser test"));
  auto *help = new HelpBrowser(frame, &configuration, &manual,
                               wxS("data:text/html,<p>start page</p>"));
  help->SelectKeywords({wxS("first_topic"), wxS("second_topic")});
  auto *button = dynamic_cast<wxButton *>(
    wxWindow::FindWindowByLabel(wxS("second_topic"), help));
  REQUIRE(button != nullptr);
  CHECK(help->GetKeyword(button->GetId()) == wxS("second_topic"));
  // One past the last topic
  CHECK(help->GetKeyword(button->GetId() + 1).IsEmpty());

  wxWindow *topics = button->GetParent();
  REQUIRE(topics->IsShown());
  wxCommandEvent click(wxEVT_BUTTON, button->GetId());
  click.SetEventObject(button);
  button->GetEventHandler()->ProcessEvent(click);
  CHECK_FALSE(topics->IsShown());
  frame->Destroy();
}

SCENARIO("The help sidebar can be shrunk wherever it is docked (GH #2711)") {
  // wxMaximaFrame passes the panel's minimum size to wxAUI as the pane's
  // minimum, and wxAUI never makes a dock smaller than that. It used to be
  // 300x400, so docked at the bottom the sidebar filled half the window and
  // its sash could only be dragged away from the edge.
  GIVEN("a help sidebar") {
    HelpSetup s;
    const wxSize small = s.help->FromDIP(wxSize(150, 150));
    THEN("its minimum size is small in both directions") {
      CHECK(s.help->GetMinClientSize().x <= small.x);
      CHECK(s.help->GetMinClientSize().y <= small.y);
    }
    THEN("it still prefers a size a manual page can be read at") {
      CHECK(s.help->PreferredSize().x > s.help->GetMinClientSize().x);
      CHECK(s.help->PreferredSize().y > s.help->GetMinClientSize().y);
    }
    WHEN("the browser has been created") {
      s.help->ShowStartPageIfEmpty();
      THEN("the minimum size stays small") {
        CHECK(s.help->GetMinClientSize().x <= small.x);
        CHECK(s.help->GetMinClientSize().y <= small.y);
      }
    }
  }
}
#endif // USE_WEBVIEW

SCENARIO("The contour button is usable again outside of a 2D plot") {
  wxFrame *frame = new wxFrame(nullptr, wxID_ANY, wxS("draw sidebar test"));
  auto *draw = new DrawSidebar(frame);
  wxWindow *contour = wxWindow::FindWindowByLabel(wxS("Contour"), draw);
  REQUIRE(contour != nullptr);
  draw->SetDimensions(2);
  CHECK_FALSE(contour->IsEnabled());
  draw->SetDimensions(0);
  CHECK(contour->IsEnabled());
  frame->Destroy();
}

SCENARIO("The Unicode sidebar finds names in any letter case") {
  Configuration configuration;
  wxFrame *frame = new wxFrame(nullptr, wxID_ANY, wxS("unicode sidebar test"));
  auto *sidebar = new UnicodeSidebar(frame, frame, &configuration);
  wxGrid *grid = nullptr;
  wxTextCtrl *search = nullptr;
  for (wxWindow *child : sidebar->GetChildren()) {
    if (grid == nullptr)
      grid = dynamic_cast<wxGrid *>(child);
    if (search == nullptr)
      search = dynamic_cast<wxTextCtrl *>(child);
  }
  REQUIRE(grid != nullptr);
  REQUIRE(search != nullptr);
  // The list is filled when the sidebar is painted for the first time
  frame->Show();
  for (int i = 0; (i < 200) && (grid->GetNumberRows() == 0); ++i) {
    sidebar->Refresh();
    sidebar->Update();
    wxYield();
    wxMilliSleep(20);
  }
  int alpha = -1;
  for (int row = 0; (row < grid->GetNumberRows()) && (alpha < 0); ++row)
    if (grid->GetCellValue(row, 2) == wxS("GREEK SMALL LETTER ALPHA"))
      alpha = row;
  REQUIRE(alpha >= 0);
  for (const wxString &text : {wxString(wxS("small letter alpha")),
                               wxString(wxS("Small Letter Alpha")),
                               wxString(wxS("SMALL LETTER ALPHA"))}) {
    CAPTURE(text.ToStdString());
    search->ChangeValue(text);
    sidebar->UpdateDisplay();
    CHECK(grid->IsRowShown(alpha));
    CHECK_FALSE(grid->IsRowShown(0)); // SPACE
  }
  frame->Destroy();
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
