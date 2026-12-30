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

  The status bar shows the tab in front. Each tab's SessionWindowProxy
  remembers what the window would show of it and shows that again when the
  tab comes (back) to the front -- also in another window, if the tab is
  moved there.
*/

#include <wx/app.h>
#include <wx/artprov.h>
#include <wx/aui/auibook.h>
#include <wx/config.h>
#include <wx/fileconf.h>
#include <wx/image.h>
#include <wx/log.h>

#include "Dirstructure.h"
#include "cells/GroupCell.h"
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
  using wxMaximaFrame::GetWorksheet;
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
//! The notebook holding a window's worksheets
wxAuiNotebook *NotebookOf(wxWindow *window) {
  for (auto *child : window->GetChildren())
    if (auto *notebook = dynamic_cast<wxAuiNotebook *>(child))
      return notebook;
  return nullptr;
}

//! The status text a window shows next
wxString ShownText(const wxMaximaFrame &window) {
  return window.GetLeftStatusText();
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

SCENARIO("A tab coming back to the front shows its own status text") {
  GIVEN("a window whose first tab's Maxima is ready, and a second tab") {
    auto *window = new TabWindow();
    window->Show();
    Idle();
    WorksheetSession &first = window->FrontSession();
    // What a session says through its SessionWindow...
    first.Window().StatusText(wxS("Server started"));
    // ...and what the window says about it, as wxMaxima::OnIdle() does
    window->StatusText(wxS("Maxima is ready for input."));
    WorksheetSession &second = window->NewTab(false);
    REQUIRE(window->IsFrontSession(second));
    const wxString secondText = ShownText(*window);
    REQUIRE(secondText != wxS("Maxima is ready for input."));

    WHEN("the first tab comes back to the front") {
      window->SelectSession(first);
      THEN("it shows the last text shown for it, not an older one") {
        CHECK(ShownText(*window) == wxS("Maxima is ready for input."));
      }
      AND_WHEN("the second one comes back") {
        window->SelectSession(second);
        THEN("that one shows its own text again") {
          CHECK(ShownText(*window) == secondText);
        }
      }
    }
    WHEN("the window says something about the tab in the background") {
      {
        wxMaximaFrame::SessionScope scope(*window, first);
        window->StatusText(wxS("Export successful."));
      }
      THEN("the tab in front keeps its text") {
        CHECK(ShownText(*window) == secondText);
      }
      AND_WHEN("the tab it was about comes to the front") {
        window->SelectSession(first);
        THEN("that tab shows it") {
          CHECK(ShownText(*window) == wxS("Export successful."));
        }
      }
    }
    WHEN("a menu entry is highlighted") {
      wxMenuBar *menuBar = window->GetMenuBar();
      REQUIRE(menuBar != nullptr);
      wxMenu *fileMenu = menuBar->GetMenu(0);
      wxMenuEvent highlight(wxEVT_MENU_HIGHLIGHT, wxID_NEW, fileMenu);
      highlight.SetEventObject(window);
      window->ProcessWindowEvent(highlight);
      const wxString helpText = ShownText(*window);
      THEN("its help text is shown") {
        CHECK(helpText != secondText);
      }
      AND_WHEN("the tab goes to the background and comes back") {
        window->SelectSession(first);
        window->SelectSession(second);
        THEN("it shows its own text, not the menu's help") {
          CHECK(ShownText(*window) == secondText);
        }
      }
    }
    DestroyWindow(window);
  }
}

SCENARIO("A tab whose Maxima reported in the background works its status text out anew") {
  GIVEN("a window with two tabs, the second one in front") {
    auto *window = new TabWindow();
    window->Show();
    Idle();
    WorksheetSession &first = window->FrontSession();
    WorksheetSession &second = window->NewTab(false);
    REQUIRE(window->IsFrontSession(second));
    Idle();
    // Neither tab has a Maxima, so the status text the window works out
    // for either of them in wxMaxima::OnIdle() is this one.
    const wxString resting = wxS("Welcome to wxMaxima");

    WHEN("the second tab's Maxima gets ready while the first is in front") {
      second.Window().StatusText(wxS("Server started"));
      window->SelectSession(first);
      Idle();
      // What MaximaResponseReader::ReadFirstPrompt() tells the window
      second.Window().RequestEvaluationQueueLengthDisplay();
      AND_WHEN("the second tab comes back to the front") {
        window->SelectSession(second);
        Idle();
        THEN("it no longer says \"Server started\"") {
          CHECK(ShownText(*window) == resting);
        }
      }
    }
    WHEN("the second tab's evaluation ends while the first is in front") {
      second.Window().EvaluationQueueLength(2, 1);
      Idle();
      REQUIRE(ShownText(*window) == wxS("2 cells in evaluation queue"));
      window->SelectSession(first);
      Idle();
      second.Window().EvaluationQueueLength(0, -1);
      AND_WHEN("the second tab comes back to the front") {
        window->SelectSession(second);
        Idle();
        THEN("it no longer shows the queue it had") {
          CHECK(ShownText(*window) == resting);
        }
      }
    }
    DestroyWindow(window);
  }
}

SCENARIO("A tab moved to a new window keeps what its window showed of it") {
  GIVEN("a window with two tabs, the second one's Maxima calculating") {
    auto *window = new TabWindow();
    window->Show();
    Idle();
    WorksheetSession &moved = window->NewTab(false);
    // What the evaluation queue tells the window when it sends a cell
    moved.Window().StatusMaximaBusy(StatusBar::MaximaStatus::calculating);
    moved.Window().EvaluationQueueLength(1, 1);
    Idle();
    REQUIRE(ShownText(*window) == wxS("1 cells in evaluation queue"));
    WHEN("it is moved to a window of its own") {
      window->MoveTabToNewWindow(moved);
      auto *newWindow = dynamic_cast<wxMaxima *>(moved.Window().AsWindow());
      REQUIRE(newWindow != nullptr);
      REQUIRE(newWindow != window);
      Idle();
      THEN("the new window shows that its Maxima is calculating") {
        newWindow->UpdateStatusMaximaBusy();
        CHECK(newWindow->StatusMaximaBusy() == StatusBar::MaximaStatus::calculating);
      }
      THEN("the new window shows the tab's evaluation queue") {
        CHECK(ShownText(*newWindow) == wxS("1 cells in evaluation queue"));
      }
      THEN("its tab is marked as busy") {
        wxAuiNotebook *notebook = NotebookOf(newWindow);
        REQUIRE(notebook != nullptr);
        REQUIRE(notebook->GetPageCount() == 1);
        CHECK(notebook->GetPageBitmap(0).IsOk());
      }
      DestroyWindow(newWindow);
    }
    DestroyWindow(window);
  }
}

namespace {
/*! Gives \p session's worksheet a cell and autosaves it

  An untitled document is autosaved to a file of its own, which File >
  Recover unsaved offers. \p saved: whether the document counts as saved,
  as it does once nothing has changed since it was last saved.

  \return The autosave copy's name
*/
wxString AutosaveUntitled(TabWindow &window, WorksheetSession &session, bool saved) {
  wxMaximaFrame::SessionScope scope(window, session);
  Worksheet *worksheet = window.GetWorksheet();
  REQUIRE(worksheet != nullptr);
  worksheet->InsertGroupCells(std::make_unique<GroupCell>(
                                &window.GetConfiguration(), GC_TYPE_CODE, wxS("1+1;")));
  worksheet->SetSaved(saved);
  // Close without asking whether to save the untitled document
  window.GetConfiguration().SaveUntitled(false);
  window.OnAutoSaveTimer();
  REQUIRE(window.DocumentSaved() == saved);
  REQUIRE(!worksheet->UnsavedDocuments().Get().empty());
  const wxString autosaved = worksheet->UnsavedDocuments().Get().front();
  REQUIRE(wxFileExists(autosaved));
  return autosaved;
}
} // namespace

SCENARIO("A tab's autosave copy is removed with its tab or window if it is saved") {
  GIVEN("a window with two tabs, the one in the background autosaved and saved") {
    auto *window = new TabWindow();
    window->Show();
    Idle();
    WorksheetSession &first = window->FrontSession();
    WorksheetSession &second = window->NewTab(false);
    const wxString autosaved = AutosaveUntitled(*window, second, true);
    window->SelectSession(first);
    WHEN("the window is closed") {
      DestroyWindow(window);
      THEN("the autosave copy is gone") {
        CHECK(!wxFileExists(autosaved));
      }
    }
    WHEN("the tab is closed") {
      window->CloseTab(second);
      THEN("the autosave copy is gone") {
        CHECK(!wxFileExists(autosaved));
      }
      DestroyWindow(window);
    }
  }
}

SCENARIO("An autosave copy of changes that weren't saved stays for File > Recover unsaved") {
  GIVEN("a window with two tabs, the one in the background autosaved, with unsaved changes") {
    auto *window = new TabWindow();
    window->Show();
    Idle();
    WorksheetSession &first = window->FrontSession();
    WorksheetSession &second = window->NewTab(false);
    const wxString autosaved = AutosaveUntitled(*window, second, false);
    window->SelectSession(first);
    WHEN("the tab is closed without saving it") {
      window->CloseTab(second);
      THEN("the autosave copy stays, as when the window is closed") {
        CHECK(wxFileExists(autosaved));
      }
      DestroyWindow(window);
    }
    WHEN("the window is closed without saving it") {
      DestroyWindow(window);
      THEN("the autosave copy stays") {
        CHECK(wxFileExists(autosaved));
      }
    }
    wxRemoveFile(autosaved);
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
