// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2026 wxMaxima Team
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
//  You should have received a copy of the GNU General Public License
//  along with this program; if not, write to the Free Software
//  Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA  02111-1307  USA
//
//  SPDX-License-Identifier: GPL-2.0+

/*! \file
  Characters that wxString holds as two code units, and Alt+X.

  Where wxString is UTF-16 -- on MS Windows -- a character outside the Basic
  Multilingual Plane (an emoji, a mathematical letter like U+1D465) is a
  surrogate pair: two code units, neither of which is a character. The editor
  used to step, delete and place the cursor by code units, which split such a
  pair. Half a pair can't be converted to UTF-8, so the worksheet could no
  longer be saved as .wxmx, and a .wxm lost the line holding it.

  Alt+X, which turns the hex number in front of the cursor into its
  character, accepted half a pair or a number beyond Unicode's last character
  (with the same result), cut the number to 16 bits on MS Windows, and left
  the cell unmarked as changed and without an undo step.

  The pairs are built from their two code units here, so the tests mean the
  same where wxString is UTF-32.

  Windowless: real GroupCell/EditorCell against a memory-DC Configuration, the
  test_EditorCellTabs pattern.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/event.h>
#include <wx/log.h>

#include "CellPointers.h"
#include "Configuration.h"
#include "StringUtils.h"
#include "cells/EditorCell.h"
#include "cells/GroupCell.h"

#include <memory>

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;

//! U+1F600 as the two code units UTF-16 makes of it
const wxString pair = wxString(wxUniChar(0xD83D)) + wxString(wxUniChar(0xDE00));
//! "a", the pair, "b": code units a, D83D, DE00, b
const wxString text = wxS("a") + pair + wxS("b");
const wxString textWithoutPair = wxS("ab");

std::unique_ptr<GroupCell> MakeCodeCell(const wxString &value) {
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, value);
  group->Recalculate();
  return group;
}

size_t PressKey(EditorCell *editor, int keyCode, bool shift = false,
                bool control = false) {
  wxKeyEvent event(wxEVT_KEY_DOWN);
  event.m_keyCode = keyCode;
  event.m_shiftDown = shift;
  event.m_controlDown = control;
  // What MS Windows reports for the Delete key, where Ctrl+Backspace comes
  // with the code of WXK_DELETE, too
  if (keyCode == WXK_DELETE)
    event.m_rawCode = 0x2E;
  editor->ProcessEvent(event);
  return editor->CursorPosition();
}

void PressAltX(EditorCell *editor) {
  wxKeyEvent event(wxEVT_CHAR);
  event.m_keyCode = 'x';
  event.m_uniChar = 'x';
  event.m_altDown = true;
  editor->ProcessEvent(event);
}
} // namespace

SCENARIO("The position helpers step over a whole surrogate pair") {
  THEN("a position between its halves is recognised") {
    CHECK(!wxm::SplitsSurrogatePair(text, 0));
    CHECK(!wxm::SplitsSurrogatePair(text, 1));
    CHECK(wxm::SplitsSurrogatePair(text, 2));
    CHECK(!wxm::SplitsSurrogatePair(text, 3));
    CHECK(!wxm::SplitsSurrogatePair(text, 4));
  }
  THEN("stepping forward skips both halves") {
    CHECK(wxm::NextCharacter(text, 0) == 1);
    CHECK(wxm::NextCharacter(text, 1) == 3);
    CHECK(wxm::NextCharacter(text, 3) == 4);
    CHECK(wxm::NextCharacter(text, 4) == 4);
    CHECK(wxm::NextCharacter(text, 99) == 4);
  }
  THEN("stepping back skips both halves") {
    CHECK(wxm::PreviousCharacter(text, 4) == 3);
    CHECK(wxm::PreviousCharacter(text, 3) == 1);
    CHECK(wxm::PreviousCharacter(text, 1) == 0);
    CHECK(wxm::PreviousCharacter(text, 0) == 0);
    CHECK(wxm::PreviousCharacter(text, 99) == 3);
  }
  THEN("half a pair on its own is one step") {
    const wxString loneHigh = wxS("a") + wxString(wxUniChar(0xD83D)) + wxS("b");
    CHECK(wxm::NextCharacter(loneHigh, 1) == 2);
    CHECK(wxm::PreviousCharacter(loneHigh, 2) == 1);
    const wxString loneLow = wxS("a") + wxString(wxUniChar(0xDE00)) + wxS("b");
    CHECK(wxm::NextCharacter(loneLow, 1) == 2);
    CHECK(wxm::PreviousCharacter(loneLow, 2) == 1);
    // Low before high is no pair
    const wxString reversed = wxString(wxUniChar(0xDE00)) + wxString(wxUniChar(0xD83D));
    CHECK(!wxm::SplitsSurrogatePair(reversed, 1));
  }
}

SCENARIO("The arrow keys step over a whole surrogate pair") {
  auto group = MakeCodeCell(text);
  EditorCell *editor = group->GetEditable();
  REQUIRE(editor != nullptr);
  REQUIRE(editor->GetValue() == text);

  WHEN("the cursor is in front of the pair") {
    editor->CursorPosition(1);
    THEN("Right moves it behind the pair") {
      CHECK(PressKey(editor, WXK_RIGHT) == 3);
    }
    THEN("Ctrl+Right does so, too") {
      CHECK(PressKey(editor, WXK_RIGHT, false, true) == 3);
    }
    THEN("Shift+Right selects the whole pair") {
      PressKey(editor, WXK_RIGHT, true);
      CHECK(editor->SelectionLeft() == 1);
      CHECK(editor->SelectionRight() == 3);
    }
  }
  WHEN("the cursor is behind the pair") {
    editor->CursorPosition(3);
    THEN("Left moves it in front of the pair") {
      CHECK(PressKey(editor, WXK_LEFT) == 1);
    }
    THEN("Ctrl+Left does so, too") {
      CHECK(PressKey(editor, WXK_LEFT, false, true) == 1);
    }
  }
}

SCENARIO("The cursor can't be put between the halves of a surrogate pair") {
  auto group = MakeCodeCell(text);
  EditorCell *editor = group->GetEditable();
  REQUIRE(editor != nullptr);

  THEN("a position between them becomes the start of the pair") {
    editor->CursorPosition(2);
    CHECK(editor->CursorPosition() == 1);
    editor->SetSelection(2, 4);
    CHECK(editor->SelectionStart() == 1);
    editor->SetSelection(0, 2);
    CHECK(editor->SelectionEnd() == 1);
  }
  THEN("moving the cursor by one code unit moves it over the pair") {
    editor->CursorPosition(1);
    editor->CursorMove(1);
    CHECK(editor->CursorPosition() == 3);
    editor->CursorMove(-1);
    CHECK(editor->CursorPosition() == 1);
  }
}

SCENARIO("Backspace and Delete remove both halves of a surrogate pair") {
  auto group = MakeCodeCell(text);
  EditorCell *editor = group->GetEditable();
  REQUIRE(editor != nullptr);

  WHEN("Backspace is pressed behind the pair") {
    editor->CursorPosition(3);
    const size_t pos = PressKey(editor, WXK_BACK);
    THEN("the whole pair is gone") {
      CHECK(editor->GetValue() == textWithoutPair);
      CHECK(pos == 1);
    }
  }
  WHEN("Delete is pressed in front of the pair") {
    editor->CursorPosition(1);
    const size_t pos = PressKey(editor, WXK_DELETE);
    THEN("the whole pair is gone") {
      CHECK(editor->GetValue() == textWithoutPair);
      CHECK(pos == 1);
    }
  }
  WHEN("Ctrl+Backspace is pressed behind the pair") {
    editor->CursorPosition(3);
    const size_t pos = PressKey(editor, WXK_BACK, false, true);
    THEN("the whole pair is gone") {
      CHECK(editor->GetValue() == textWithoutPair);
      CHECK(pos == 1);
    }
  }
  WHEN("Ctrl+Delete is pressed in front of the pair") {
    editor->CursorPosition(1);
    const size_t pos = PressKey(editor, WXK_DELETE, false, true);
    THEN("the whole pair is gone") {
      CHECK(editor->GetValue() == textWithoutPair);
      CHECK(pos == 1);
    }
  }
}

SCENARIO("Alt+X turns the hex number in front of the cursor into its character") {
  GIVEN("the number of a character outside the Basic Multilingual Plane") {
    auto group = MakeCodeCell(wxS("x 1f600"));
    EditorCell *editor = group->GetEditable();
    REQUIRE(editor != nullptr);
    editor->CursorPosition(7);
    REQUIRE(!editor->ContainsChanges());
    REQUIRE(!editor->CanUndo());

    WHEN("Alt+X is pressed") {
      PressAltX(editor);
      THEN("the number became the character, all of it") {
        // Two code units where wxString is UTF-16: there the old code made
        // U+F600 of it.
        CHECK(editor->GetValue() == wxS("x ") + wxString(wxUniChar(0x1F600)));
      }
      THEN("the cursor is behind the character") {
        CHECK(editor->CursorPosition() == editor->GetValue().Length());
      }
      THEN("the cell is marked as changed and gets laid out again") {
        CHECK(editor->ContainsChanges());
        CHECK(editor->IsDirty());
      }
      THEN("Undo brings the number back") {
        REQUIRE(editor->CanUndo());
        editor->Undo();
        CHECK(editor->GetValue() == wxS("x 1f600"));
      }
    }
  }

  GIVEN("a number in the middle of a line") {
    auto group = MakeCodeCell(wxS("x3b1y"));
    EditorCell *editor = group->GetEditable();
    REQUIRE(editor != nullptr);
    // Only the hex digits right in front of the cursor count: "3b1"
    editor->CursorPosition(4);
    PressAltX(editor);
    CHECK(editor->GetValue() == wxS("x") + wxString(wxUniChar(0x3B1)) + wxS("y"));
    CHECK(editor->CursorPosition() == 2);
  }

  GIVEN("numbers that name no character a worksheet can hold") {
    // Half a surrogate pair; beyond U+10FFFF; more digits than any code point
    // has (which used to be cut to the size of a wxChar); characters XML
    // can't express, starting with NUL.
    for (const wxString &number :
           {wxString(wxS("d800")), wxString(wxS("DFFF")), wxString(wxS("110000")),
            wxString(wxS("abc123")), wxString(wxS("1000000041")),
            wxString(wxS("0")), wxString(wxS("1b")), wxString(wxS("fffe"))}) {
      DYNAMIC_SECTION("the number " << number.ToStdString()) {
        const wxString value = wxS("x ") + number;
        auto group = MakeCodeCell(value);
        EditorCell *editor = group->GetEditable();
        REQUIRE(editor != nullptr);
        editor->CursorPosition(value.Length());
        PressAltX(editor);
        THEN("the text stays as it is, and so does the cursor") {
          CHECK(editor->GetValue() == value);
          CHECK(editor->CursorPosition() == value.Length());
          CHECK(!editor->ContainsChanges());
        }
      }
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

  g_bmp = new wxBitmap(400, 400);
  g_dc = new wxMemoryDC();
  g_dc->SelectObject(*g_bmp);
  g_cfg = new Configuration(g_dc);
  g_cfg->SetZoomFactor(1.0);
  static DocumentCellPointers documentPointers;
  static ViewCellPointers viewPointers(nullptr);
  g_cfg->SetDocumentCellPointers(&documentPointers);
  g_cfg->SetViewCellPointers(&viewPointers);

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
