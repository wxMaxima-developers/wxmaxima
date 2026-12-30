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
  The floating Find and Replace dialog's lifetime, and which worksheets use it.

  The dialog keeps a pointer to the pointer its owner holds to it, and clears
  it when it goes away. wxWidgets deletes a dialog only some time after
  Destroy(), so clearing it only then wrote into whatever held that pointer
  -- a worksheet that had been deleted meanwhile, when a tab or the window
  was closed with the dialog open. Now Destroy() clears it at once, and a
  dialog never clears a pointer that points to another dialog by then.

  One dialog serves all worksheets (tabs) of a window: each worksheet points
  to the window's pointer to it (Worksheet::m_windowFindDialog, GH #2883).
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/frame.h>
#include <wx/log.h>

#include "Configuration.h"
#include "dialogs/FindReplaceDialog.h"
#include "worksheet/Worksheet.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
Configuration *g_cfg = nullptr;
wxFrame *g_frame = nullptr;
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;

//! Deletes what Destroy() only scheduled for deletion
void DeletePendingWindows() {
  for (int i = 0; i < 3; i++)
    wxTheApp->ProcessIdle();
}
} // namespace

SCENARIO("A destroyed find dialog makes its owner forget it at once") {
  GIVEN("A dialog whose owner points to it") {
    FindReplacePane::FindReplaceData data;
    FindReplaceDialog *owner = nullptr;
    auto *dialog = new FindReplaceDialog(g_frame, &data, wxS("Find"), &owner);
    REQUIRE(owner == dialog);
    WHEN("it is destroyed") {
      dialog->Destroy();
      THEN("the owner's pointer is cleared before the dialog is deleted") {
        CHECK(owner == nullptr);
      }
      AND_WHEN("a new dialog takes its place before the old one is deleted") {
        auto *next = new FindReplaceDialog(g_frame, &data, wxS("Find"), &owner);
        DeletePendingWindows();
        THEN("deleting the old one leaves the new one alone") {
          CHECK(owner == next);
        }
        next->Destroy();
        DeletePendingWindows();
      }
    }
  }
}

SCENARIO("A deleted find dialog never writes to where its owner kept it") {
  GIVEN("A dialog whose owner was destroyed after Destroy()") {
    FindReplacePane::FindReplaceData data;
    // What held the pointer: gone before wxWidgets deletes the dialog.
    auto owner = std::make_unique<FindReplaceDialog *>(nullptr);
    auto *dialog = new FindReplaceDialog(g_frame, &data, wxS("Find"), owner.get());
    REQUIRE(*owner == dialog);
    dialog->Destroy();
    owner.reset();
    WHEN("wxWidgets deletes the dialog") {
      // Under AddressSanitizer, a write to the freed pointer fails the test.
      DeletePendingWindows();
      THEN("nothing happens") {
        SUCCEED();
      }
    }
  }
  GIVEN("A dialog deleted after its owner points to another one") {
    FindReplacePane::FindReplaceData data;
    FindReplaceDialog *owner = nullptr;
    auto *first = new FindReplaceDialog(g_frame, &data, wxS("Find"), &owner);
    auto *second = new FindReplaceDialog(g_frame, &data, wxS("Find"), &owner);
    REQUIRE(owner == second);
    WHEN("the first is deleted") {
      delete first;
      THEN("the owner still knows the second one") {
        CHECK(owner == second);
      }
    }
    delete second;
    CHECK(owner == nullptr);
  }
}

SCENARIO("All worksheets of a window use the window's find dialog") {
  GIVEN("Two worksheets of a window that has no find dialog open") {
    g_cfg->FindDialogDockable(false);
    FindReplaceDialog *windowDialog = nullptr;
    auto *first = new Worksheet(g_frame, wxID_ANY, g_cfg, wxDefaultPosition,
                                wxDefaultSize, /*reactToEvents=*/false);
    auto *second = new Worksheet(g_frame, wxID_ANY, g_cfg, wxDefaultPosition,
                                 wxDefaultSize, /*reactToEvents=*/false);
    first->m_windowFindDialog = &windowDialog;
    second->m_windowFindDialog = &windowDialog;
    THEN("neither has a find pane") {
      CHECK(first->GetActiveFindPane() == nullptr);
      CHECK(second->GetActiveFindPane() == nullptr);
    }
    WHEN("the window opens its find dialog") {
      FindReplacePane::FindReplaceData data;
      auto *dialog = new FindReplaceDialog(g_frame, &data, wxS("Find"), &windowDialog);
      THEN("both search with it") {
        CHECK(first->GetActiveFindPane() == dialog->GetPane());
        CHECK(second->GetActiveFindPane() == dialog->GetPane());
      }
      AND_WHEN("the dialog is destroyed") {
        dialog->Destroy();
        THEN("neither uses it any more, even before it is deleted") {
          CHECK(first->GetActiveFindPane() == nullptr);
          CHECK(second->GetActiveFindPane() == nullptr);
        }
        DeletePendingWindows();
      }
      if (windowDialog)
        windowDialog->Destroy();
      DeletePendingWindows();
    }
    AND_GIVEN("a worksheet that is in no window") {
      second->m_windowFindDialog = nullptr;
      THEN("it has no find dialog") {
        CHECK(second->GetFindDialog() == nullptr);
        CHECK(second->GetActiveFindPane() == nullptr);
      }
    }
    first->Destroy();
    second->Destroy();
  }
}

class TestApp : public wxApp {
public:
  bool OnInit() override { return true; }
};
wxDECLARE_APP(TestApp);

// wxGTK needs a display for the dialogs and worksheets.
int main(int argc, char **argv) {
  wxLog::EnableLogging(false);
  wxApp::SetInstance(new TestApp());
  wxEntryStart(argc, argv);
  wxTheApp->CallOnInit();

  g_bmp = new wxBitmap(400, 400);
  g_dc = new wxMemoryDC();
  g_dc->SelectObject(*g_bmp);
  g_cfg = new Configuration(g_dc);
  g_frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
