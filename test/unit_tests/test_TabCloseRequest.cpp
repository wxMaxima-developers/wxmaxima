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
  Tests wxm::RouteTabCloseRequests(): a tab's close button and a middle
  click on a tab must leave the page alone and ask wxMaxima to close the tab
  (GH #2883). wxAuiNotebook used to delete the worksheet itself, under the
  session still using it.

  The clicks are the events wxAuiTabCtrl sends for them, sent from the tab
  bar the way it sends them.
*/

#include "TabCloseRequest.h"

#include <vector>
#include <wx/app.h>
#include <wx/evtloop.h>
#include <wx/frame.h>
#include <wx/panel.h>

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {

/*! A notebook whose tab bar handlers the test can call

  How a click on a tab reaches the notebook depends on the wxWidgets
  version: up to 3.3.1 the tab bar sends the notebook an event, from 3.3.2
  on it calls one of the notebook's (protected) handlers directly. Either
  way the notebook then sends wxEVT_AUINOTEBOOK_PAGE_CLOSE, and deletes the
  page if nobody vetoed that -- which is what these tests are about.
*/
class TestNotebook : public wxAuiNotebook {
public:
  using wxAuiNotebook::wxAuiNotebook;
#if wxCHECK_VERSION(3, 3, 2)
  using wxAuiNotebook::OnTabButton;
  using wxAuiNotebook::OnTabMiddleUp;
#endif
};

//! A notebook styled like wxMaximaFrame's, with two pages
struct TabsFrame {
  TabsFrame() {
    frame = new wxFrame(nullptr, wxID_ANY, wxS("test"), wxDefaultPosition,
                        wxSize(600, 400));
    notebook = new TestNotebook(frame, wxID_ANY, wxDefaultPosition, wxDefaultSize,
                                wxAUI_NB_DEFAULT_STYLE & ~wxAUI_NB_TAB_SPLIT);
    first = new wxPanel(notebook);
    second = new wxPanel(notebook);
    notebook->AddPage(first, wxS("first"));
    notebook->AddPage(second, wxS("second"), true);
    wxm::RouteTabCloseRequests(*notebook, [this](wxWindow &page) {
      closeRequests.push_back(&page);
    });
    frame->Show();
  }
  ~TabsFrame() {
    // Nothing deferred may run once this object is gone, as the callback
    // points at it: deleting the notebook deletes what it has queued.
    // Destroy() would only delete it later, and DeletePendingEvents() leaves
    // it in wxWidgets' list of handlers with pending events (wx 3.2), where
    // the next ProcessPendingEvents() then asserts forever.
    delete frame;
  }

  //! The tab bar that shows \p page
  wxAuiTabCtrl *TabBarOf(wxWindow *page) {
    wxAuiTabCtrl *tabs = nullptr;
    int index = -1;
    REQUIRE(notebook->FindTab(page, &tabs, &index));
    return tabs;
  }

  //! What wxAuiTabCtrl does when the close button of \p page's tab is clicked
  void ClickCloseButton(wxWindow *page) {
    wxAuiTabCtrl *tabs = TabBarOf(page);
#if wxCHECK_VERSION(3, 3, 2)
    notebook->OnTabButton(tabs, tabs->GetIdxFromWindow(page), wxAUI_BUTTON_CLOSE);
#else
    wxAuiNotebookEvent event(wxEVT_AUINOTEBOOK_BUTTON, tabs->GetId());
    event.SetSelection(tabs->GetIdxFromWindow(page));
    event.SetInt(wxAUI_BUTTON_CLOSE);
    event.SetEventObject(tabs);
    tabs->GetEventHandler()->ProcessEvent(event);
#endif
  }

  //! What wxAuiTabCtrl does when the middle button is let go over \p page's tab
  void MiddleClick(wxWindow *page) {
    wxAuiTabCtrl *tabs = TabBarOf(page);
#if wxCHECK_VERSION(3, 3, 2)
    notebook->OnTabMiddleUp(tabs, tabs->GetIdxFromWindow(page));
#else
    wxAuiNotebookEvent event(wxEVT_AUINOTEBOOK_TAB_MIDDLE_UP, tabs->GetId());
    event.SetSelection(tabs->GetIdxFromWindow(page));
    event.SetEventObject(tabs);
    tabs->GetEventHandler()->ProcessEvent(event);
#endif
  }

  //! Runs what was deferred with CallAfter()
  static void RunDeferredCalls() {
    wxGUIEventLoop loop;
    wxEventLoopActivator activator(&loop);
    for (int i = 0; i < 5; i++) {
      while (loop.Pending())
        loop.Dispatch();
      wxTheApp->ProcessPendingEvents();
    }
  }

  wxFrame *frame = nullptr;
  TestNotebook *notebook = nullptr;
  wxPanel *first = nullptr;
  wxPanel *second = nullptr;
  std::vector<wxWindow *> closeRequests;
};

} // namespace

SCENARIO("A tab's close button asks to close the tab instead of deleting the page") {
  GIVEN("Two tabs") {
    TabsFrame f;
    WHEN("the close button of the tab in front is clicked") {
      f.ClickCloseButton(f.second);
      THEN("the notebook keeps the page") {
        CHECK(f.notebook->GetPageCount() == 2);
        CHECK(f.notebook->GetPageIndex(f.second) != wxNOT_FOUND);
      }
      THEN("closing it is asked for once the click is handled, not during it") {
        CHECK(f.closeRequests.empty());
        TabsFrame::RunDeferredCalls();
        REQUIRE(f.closeRequests.size() == 1);
        CHECK(f.closeRequests.front() == f.second);
      }
    }
  }
}

SCENARIO("A middle click on a tab asks to close that tab") {
  GIVEN("Two tabs") {
    TabsFrame f;
    WHEN("the tab that isn't in front is middle-clicked") {
      f.MiddleClick(f.first);
      TabsFrame::RunDeferredCalls();
      THEN("that one is asked to close, and still is a page") {
        REQUIRE(f.closeRequests.size() == 1);
        CHECK(f.closeRequests.front() == f.first);
        CHECK(f.notebook->GetPageCount() == 2);
      }
    }
  }
}

SCENARIO("A tab that is gone before its close request runs isn't asked about") {
  GIVEN("Two tabs, one of whose close button was clicked") {
    TabsFrame f;
    f.ClickCloseButton(f.second);
    WHEN("that page is removed in the meantime") {
      f.notebook->DeletePage(f.notebook->GetPageIndex(f.second));
      TabsFrame::RunDeferredCalls();
      THEN("nothing is asked to close") {
        CHECK(f.closeRequests.empty());
      }
    }
  }
}

class TestApp : public wxApp {
public:
  bool OnInit() override { return true; }
};
wxDECLARE_APP(TestApp);

// wxGTK needs a display for the frame and the notebook.
int main(int argc, char **argv) {
  wxLog::EnableLogging(false);
  wxApp::SetInstance(new TestApp());
  wxEntryStart(argc, argv);
  wxTheApp->CallOnInit();

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
