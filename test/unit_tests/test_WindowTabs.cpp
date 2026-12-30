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
  Main windows with several tabs (GH #2883), as real wxMaxima windows.

  No Maxima is started: each tab's Maxima waits for an evaluation, which
  never comes. Everything else is the real thing -- menus, sidebars,
  notebook, sessions -- so this is where what a window does with its tabs
  can be tested.
*/

#include <wx/app.h>
#include <wx/artprov.h>
#include <wx/config.h>
#include <wx/fileconf.h>
#include <wx/image.h>
#include <wx/log.h>

#include "Dirstructure.h"
#include "wxMaxima.h"
#include "wxMaximaArtProvider.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
//! A main window whose tab bookkeeping the test may use
class TabWindow : public wxMaxima
{
public:
  TabWindow()
    : wxMaxima(nullptr, wxID_ANY, wxS("tabs"), wxEmptyString, wxEmptyString,
               wxDefaultPosition, wxSize(900, 700), false) {}
  using wxMaximaFrame::SelectSession;
};

//! Lets queued calls and idle handlers run, as the event loop would
void Idle() {
  for (int i = 0; i < 5; i++) {
    wxTheApp->ProcessPendingEvents();
    wxTheApp->ProcessIdle();
  }
}

//! The main window other than this one, if there is one
wxMaxima *OtherWindow(const wxWindow *window) {
  for (wxWindow *topLevel : wxTopLevelWindows)
    if (auto *other = dynamic_cast<wxMaxima *>(topLevel))
      if ((other != window) && !wxPendingDelete.Member(other))
        return other;
  return nullptr;
}

/*! Destroys a main window, and lets it go

  The last main window to go deletes the log window, which main.cpp makes
  once, before the first one: so it is made again for the next.
*/
void DestroyWindow(wxWindow *window) {
  window->Destroy();
  Idle();
  if (!MyApp::m_logWindow)
    MyApp::m_logWindow = new wxLogWindow(nullptr, wxS("log"), false, false);
}
} // namespace

SCENARIO("A window with several tabs closes") {
  GIVEN("a window with two tabs") {
    auto *window = new TabWindow();
    window->Show();
    Idle();
    WorksheetSession &first = window->FrontSession();
    WorksheetSession &second = window->NewTab(false);
    REQUIRE(window->IsFrontSession(second));
    WHEN("it closes with the first tab in front") {
      window->SelectSession(first);
      REQUIRE(window->IsFrontSession(first));
      // Until 2026-12-30 removing that tab's page brought the other one to
      // the front while the window was half destroyed: wxMaxima aborted
      // with "pure virtual method called".
      THEN("it is gone without bringing the other tab to the front") {
        DestroyWindow(window);
        CHECK(wxMaximaFrame::CountWindows() == 0);
      }
    }
    WHEN("it closes with the last tab in front") {
      THEN("it is gone") {
        DestroyWindow(window);
        CHECK(wxMaximaFrame::CountWindows() == 0);
      }
    }
  }
}

SCENARIO("What a tab's session defers ends with the session and follows the tab") {
  GIVEN("a window with two tabs") {
    auto *window = new TabWindow();
    window->Show();
    Idle();
    WorksheetSession &second = window->NewTab(false);
    bool ran = false;
    WHEN("a tab closes while a call it deferred waits") {
      second.CallAfter([&ran] {ran = true;});
      REQUIRE(window->CloseTab(second));
      Idle();
      // Until 2026-12-30 such calls waited in the window, and so ran after
      // the tab had deleted the helper they had captured.
      THEN("the call never runs") {
        CHECK(!ran);
      }
      DestroyWindow(window);
    }
    WHEN("the tab moves to a window of its own and the old window is gone "
         "before the call runs") {
      second.CallAfter([&ran] {ran = true;});
      window->MoveTabToNewWindow(second);
      wxMaxima *target = OtherWindow(window);
      REQUIRE(target != nullptr);
      // Deleted before any queued call runs (ProcessIdle() deletes the
      // windows waiting to be, ProcessPendingEvents() runs the calls).
      window->Destroy();
      wxTheApp->ProcessIdle();
      REQUIRE(OtherWindow(target) == nullptr);
      Idle();
      THEN("the call runs all the same") {
        CHECK(ran);
      }
      DestroyWindow(target);
    }
  }
}

class TestApp : public wxApp
{
public:
  bool OnInit() override { return true; }
};
wxDECLARE_APP(TestApp);

// wxGTK needs a display for the windows.
int main(int argc, char **argv) {
  wxApp::SetInstance(new TestApp());
  wxEntryStart(argc, argv);
  wxTheApp->CallOnInit();
  // Settings in memory only (style 0: no file is read or written)
  wxConfig::Set(new wxFileConfig(wxEmptyString, wxEmptyString, wxEmptyString,
                                 wxEmptyString, 0));
  wxConfig::Get()->Write(wxS("ShowTips"), false);
  wxInitAllImageHandlers();
  wxArtProvider::Push(new wxMaximaArtProvider);
  // What MyApp sets up before the first window: where wxMaxima's files are,
  // and the log window, whose state the last window to close records.
  Dirstructure dirstructure;
  MyApp::m_logWindow = new wxLogWindow(nullptr, wxS("log"), false, false);

  const int result = Catch::Session().run(argc, argv);

  Idle();
  wxEntryCleanup();
  return result;
}
