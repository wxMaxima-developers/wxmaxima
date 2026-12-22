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
  Tests for the sidebars that help entering things: the Unicode characters and
  the "Plot using draw" sidebar.

  Not part of test_HelpBrowserContent, as the Unicode sidebar needs an event
  loop, which a test that creates WebKit views shouldn't run; see there.
*/

#include <wx/app.h>
#include <wx/frame.h>
#include <wx/grid.h>
#include <wx/log.h>
#include <wx/textctrl.h>

#include "Configuration.h"
#include "sidebars/DrawSidebar.h"
#include "sidebars/UnicodeSidebar.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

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
