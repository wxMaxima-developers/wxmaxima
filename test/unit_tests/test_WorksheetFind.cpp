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
  Pins the worksheet's find/replace behavior before the search engine is
  extracted into WorksheetSearch.

  Worksheet::FindNext walks the group cells in a wrap-around loop, checking
  each group's prompt, editor and output (in reverse order when searching
  upwards), with skip rules in the start group so a search continues from
  the cursor or the previous match. These scenarios pin that behavior -
  including its quirks - so the extraction cannot change it.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/frame.h>
#include <wx/log.h>

#include "Configuration.h"
#include "RegexSearch.h"
#include "worksheet/Worksheet.h"
#include "cells/EditorCell.h"
#include "cells/GroupCell.h"
#include "cells/TextCell.h"

#include <cstdlib>
#include <memory>
#include <vector>
#ifndef _WIN32
#include <unistd.h>
#endif

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;
Worksheet *g_ws = nullptr;
wxFrame *g_frame = nullptr;
} // namespace

//! A code group with the given input and a one-cell text output.
static GroupCell *AppendCodeGroup(const wxString &code,
                                  const wxString &outputText,
                                  GroupCell *after) {
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, code);
  // The group must be set at construction: m_group is only ever assigned in
  // the Cell constructor; SetOutput does not re-parent cells.
  group->SetOutput(
    std::make_unique<TextCell>(group.get(), g_cfg, outputText));
  return g_ws->InsertGroupCells(std::move(group), after);
}

/*! A fresh three-cell document; returns the first cell.

  The first editor holds two occurrences of "alpha_" for the
  repeated-search-within-one-editor scenarios.
*/
static GroupCell *BuildDocument() {
  g_ws->ClearDocument();
  GroupCell *first = AppendCodeGroup(wxS("alpha_variable : alpha_value;"),
                                     wxS("output_alpha"), nullptr);
  GroupCell *second = AppendCodeGroup(wxS("beta_variable : 2;"),
                                      wxS("output_beta"), first);
  AppendCodeGroup(wxS("gamma_variable : 3;"), wxS("output_gamma"), second);
  g_ws->SetActiveCell(nullptr);
  g_ws->ClearSelection();
  g_ws->RecalculateIfNeeded();
  return first;
}

SCENARIO("Searching down finds a match in an editor cell and selects it") {
  GroupCell *first = BuildDocument();
  GroupCell *second = first->GetNext();

  REQUIRE(g_ws->FindNext(wxS("beta_variable"), true, true, true, true, false));

  THEN("the match's editor is active and holds the match as its selection") {
    REQUIRE(g_ws->GetActiveCell() == second->GetEditable());
    REQUIRE(g_ws->GetActiveCell()->GetSelectionString() == wxS("beta_variable"));
  }
}

SCENARIO("Searching finds a match in an output cell and selects the cell") {
  GroupCell *first = BuildDocument();
  GroupCell *second = first->GetNext();

  REQUIRE(g_ws->FindNext(wxS("output_beta"), true, true, true, true, false));

  THEN("the output cell is selected; no editor is active") {
    REQUIRE(g_ws->GetSelectionStart() == second->GetLabel());
    REQUIRE(g_ws->GetActiveCell() == nullptr);
  }
}

SCENARIO("Searching finds a match in a prompt") {
  GroupCell *first = BuildDocument();
  REQUIRE(first->GetPrompt() != nullptr);
  REQUIRE(first->GetPrompt()->ToString().Contains(wxS("-->")));

  REQUIRE(g_ws->FindNext(wxS("-->"), true, true, true, true, false));

  THEN("the first group's prompt is selected") {
    REQUIRE(g_ws->GetSelectionStart() == first->GetPrompt());
    REQUIRE(g_ws->GetActiveCell() == nullptr);
  }
}

SCENARIO("A repeated search advances past a prompt match") {
  GroupCell *first = BuildDocument();
  GroupCell *second = first->GetNext();
  REQUIRE(g_ws->FindNext(wxS("-->"), true, true, true, true, false));
  REQUIRE(g_ws->GetSelectionStart() == first->GetPrompt());

  REQUIRE(g_ws->FindNext(wxS("-->"), true, true, true, true, false));

  THEN("the second search moves on to the second group's prompt") {
    REQUIRE(g_ws->GetSelectionStart() == second->GetPrompt());
  }
}

SCENARIO("A search continues in the current group after the active cursor") {
  GroupCell *first = BuildDocument();
  GroupCell *second = first->GetNext();
  GroupCell *third = second->GetNext();
  g_ws->SetActiveCell(second->GetEditable());

  // "output_" exists in every group's output; the cursor sits in the second
  // group's editor, and going down the output comes after the editor.
  REQUIRE(g_ws->FindNext(wxS("output_"), true, true, true, true, false));

  THEN("the match is the second group's own output, not the first group's") {
    REQUIRE(g_ws->GetSelectionStart() == second->GetLabel());
  }

  THEN("searching again moves on to the third group's output") {
    REQUIRE(g_ws->FindNext(wxS("output_"), true, true, true, true, false));
    REQUIRE(g_ws->GetSelectionStart() == third->GetLabel());
  }
}

SCENARIO("A search down from the h-caret starts at the group below it") {
  GroupCell *first = BuildDocument();
  GroupCell *second = first->GetNext();
  g_ws->SetHCaret(first);

  // "variable" exists in every editor; the caret below the first group makes
  // the second group's match the first one found.
  REQUIRE(g_ws->FindNext(wxS("variable"), true, true, true, true, false));

  THEN("the match is in the second group's editor") {
    REQUIRE(g_ws->GetActiveCell() == second->GetEditable());
  }
}

SCENARIO("A selected cell is the search start and is itself skipped") {
  GroupCell *first = BuildDocument();
  GroupCell *second = first->GetNext();
  GroupCell *third = second->GetNext();
  g_ws->SetSelection(second->GetLabel(), second->GetLabel());

  REQUIRE(g_ws->FindNext(wxS("output_"), true, true, true, true, false));

  THEN("the match is in the group after the selected output cell") {
    REQUIRE(g_ws->GetSelectionStart() == third->GetLabel());
  }
}

SCENARIO("A search wraps around the end of the document") {
  GroupCell *first = BuildDocument();
  GroupCell *last = g_ws->GetLastCellInWorksheet();
  g_ws->SetHCaret(last);

  REQUIRE(g_ws->FindNext(wxS("alpha_variable"), true, true, true, true, false));

  THEN("the match in the first group is found") {
    REQUIRE(g_ws->GetActiveCell() == first->GetEditable());
  }
}

SCENARIO("Searching up checks the output before the editor") {
  GroupCell *first = BuildDocument();
  GroupCell *third = first->GetNext()->GetNext();
  g_ws->SetHCaret(third);

  // "gamma" occurs in the third group's editor AND its output; going up the
  // output is checked first.
  REQUIRE(g_ws->FindNext(wxS("gamma"), false, true, true, true, false));

  THEN("the output match wins") {
    REQUIRE(g_ws->GetSelectionStart() == third->GetLabel());
    REQUIRE(g_ws->GetActiveCell() == nullptr);
  }
}

SCENARIO("Searching up finds editor matches in reverse document order") {
  GroupCell *first = BuildDocument();
  GroupCell *second = first->GetNext();
  GroupCell *third = second->GetNext();
  g_ws->SetHCaret(third);

  REQUIRE(g_ws->FindNext(wxS("variable"), false, true, true, true, false));

  THEN("the third group's editor matches first") {
    REQUIRE(g_ws->GetActiveCell() == third->GetEditable());
  }
}

SCENARIO("Case sensitivity is honored") {
  BuildDocument();

  THEN("a case-sensitive search does not cross case") {
    REQUIRE_FALSE(
      g_ws->FindNext(wxS("BETA_VARIABLE"), true, false, true, true, false));
  }
  THEN("a case-insensitive search does") {
    REQUIRE(
      g_ws->FindNext(wxS("BETA_VARIABLE"), true, true, true, true, false));
  }
}

SCENARIO("The input/output filters restrict where matches are found") {
  BuildDocument();

  THEN("with searchInInput=false an editor match is not found") {
    REQUIRE_FALSE(
      g_ws->FindNext(wxS("beta_variable"), true, true, false, true, false));
  }
  THEN("with searchInOutput=false an output match is not found") {
    REQUIRE_FALSE(
      g_ws->FindNext(wxS("output_beta"), true, true, true, false, false));
  }
}

SCENARIO("Repeated searches cycle through the matches inside one editor") {
  GroupCell *first = BuildDocument();

  // Two occurrences of "alpha_" in the first editor.
  REQUIRE(g_ws->FindNext(wxS("alpha_"), true, true, true, true, false));
  REQUIRE(g_ws->GetActiveCell() == first->GetEditable());
  const size_t firstMatchPos = g_ws->GetActiveCell()->GetCaretPosition();

  THEN("the second search selects the later occurrence in the same editor") {
    REQUIRE(g_ws->FindNext(wxS("alpha_"), true, true, true, true, false));
    REQUIRE(g_ws->GetActiveCell() == first->GetEditable());
    REQUIRE(g_ws->GetActiveCell()->GetCaretPosition() > firstMatchPos);

    // This used to be reported as "No matches found!": the search stopped
    // when it came round to the group it had started in, without looking at
    // the part of it that lies before the cursor.
    THEN("past the last occurrence the search wraps to the first one") {
      REQUIRE(g_ws->FindNext(wxS("alpha_"), true, true, true, true, false));
      REQUIRE(g_ws->GetActiveCell() == first->GetEditable());
      REQUIRE(g_ws->GetActiveCell()->GetCaretPosition() == firstMatchPos);
    }
  }
  THEN("searching up from the first occurrence wraps to the last one") {
    REQUIRE(g_ws->FindNext(wxS("alpha_"), false, true, true, true, false));
    REQUIRE(g_ws->GetActiveCell() == first->GetEditable());
    REQUIRE(g_ws->GetActiveCell()->SelectionLeft() > firstMatchPos);
  }
  THEN("text that isn't there still isn't found") {
    REQUIRE_FALSE(g_ws->FindNext(wxS("nowhere"), true, true, true, true, false));
    REQUIRE_FALSE(g_ws->FindNext(wxS("nowhere"), false, true, true, true, false));
  }
}

SCENARIO("Repeated regex searches visit every match once") {
  g_ws->ClearDocument();
  GroupCell *group = AppendCodeGroup(wxS("aaa b aa c"), wxS("output"), nullptr);
  EditorCell *editor = group->GetEditable();
  g_ws->SetActiveCell(editor);

  // The part of a match behind its first letter used to be found as the next
  // match, and a cursor behind the first character lost the match right at it.
  THEN("they do so downwards") {
    editor->CursorPosition(0);
    REQUIRE(g_ws->FindNext_Regex(wxS("a+"), true, true, false, false));
    CHECK(editor->GetSelectionString() == wxS("aaa"));
    REQUIRE(g_ws->FindNext_Regex(wxS("a+"), true, true, false, false));
    CHECK(editor->GetSelectionString() == wxS("aa"));
    CHECK(editor->SelectionLeft() == 6);
  }
  THEN("a match right at the cursor is found") {
    editor->CursorPosition(4);
    REQUIRE(g_ws->FindNext_Regex(wxS("[bc]"), true, true, false, false));
    CHECK(editor->SelectionLeft() == 4);
  }
  THEN("they do so upwards") {
    editor->CaretToEnd();
    REQUIRE(g_ws->FindNext_Regex(wxS("a+"), false, true, false, false));
    CHECK(editor->SelectionLeft() == 6);
    REQUIRE(g_ws->FindNext_Regex(wxS("a+"), false, true, false, false));
    CHECK(editor->SelectionLeft() == 0);
    CHECK(editor->SelectionRight() == 3);
  }
}

SCENARIO("A repeated regex search for an empty match moves on from a cell's start") {
  // "^" matches the empty string at the start of a cell. Searching again
  // from there found it there again, and so never got anywhere else.
  g_ws->ClearDocument();
  GroupCell *first = AppendCodeGroup(wxS("abc"), wxS("output"), nullptr);
  GroupCell *second = AppendCodeGroup(wxS("def"), wxS("output"), first);
  g_ws->RecalculateIfNeeded();
  EditorCell *editor = first->GetEditable();
  g_ws->SetActiveCell(editor);
  editor->CursorPosition(0);

  THEN("a search for the start of a cell goes on to the next one") {
    REQUIRE(g_ws->FindNext_Regex(wxS("^"), true, true, false, false));
    // Its prompt, "-->", has a start, too.
    CHECK(g_ws->GetActiveCell() == nullptr);
    CHECK(g_ws->GetSelectionStart() == second->GetPrompt());
  }
  THEN("an expression that matches the empty string everywhere steps along") {
    REQUIRE(g_ws->FindNext_Regex(wxS("x*"), true, true, false, false));
    CHECK(g_ws->GetActiveCell() == editor);
    CHECK(editor->CursorPosition() == 1);
    REQUIRE(g_ws->FindNext_Regex(wxS("x*"), true, true, false, false));
    CHECK(editor->CursorPosition() == 2);
  }
}

SCENARIO("RegexSearch copes with anchors and with matches of length 0") {
  const wxString text = wxS("ab ab");
  THEN("^ and $ mean the ends of the text, not of the part searched") {
    RegexSearch start(wxS("^ab"));
    CHECK(start.FindNext(text, 0).Found());
    CHECK_FALSE(start.FindNext(text, 3).Found());
    CHECK(start.FindNext_Reverse(text, 5).GetStart() == 0);
    RegexSearch end(wxS("ab$"));
    CHECK(end.FindNext_Reverse(text, 5).GetStart() == 3);
    CHECK_FALSE(end.FindNext_Reverse(text, 2).Found());
  }
  THEN("searching backwards for something that can be empty ends") {
    // This never returned.
    RegexSearch maybeEmpty(wxS("x*"));
    CHECK(maybeEmpty.FindNext_Reverse(text, 5).Found());
  }
  THEN("Replace() returns where the replacement is, and only replaces there") {
    RegexSearch letters(wxS("[a-z]+"));
    wxString changed = text;
    const RegexSearch::Match match = letters.Replace(&changed, 0, wxS("longer"));
    CHECK(changed == wxS("longer ab"));
    CHECK(match.GetEnd() == 6);
    CHECK_FALSE(letters.Replace(&changed, 6, wxS("x")).Found());
    CHECK(changed == wxS("longer ab"));
  }
}

SCENARIO("Replacing without a match selected changes nothing") {
  // "Replace" searches for the next match afterwards. Pressing it once more
  // after the last one had been replaced inserted the new text at the cursor.
  GroupCell *first = BuildDocument();
  const wxString before = first->GetEditable()->GetValue();
  g_ws->SetActiveCell(first->GetEditable());
  first->GetEditable()->CursorPosition(3);
  g_ws->Replace(wxS("alpha"), wxS("delta"), true);
  CHECK(first->GetEditable()->GetValue() == before);
}

SCENARIO("Replacing a regex match marks the cell as changed") {
  GroupCell *first = BuildDocument();
  REQUIRE(g_ws->FindNext_Regex(wxS("alpha_[a-z]+"), true, true, false, false));
  first->GetEditable()->ContainsChanges(false);
  g_ws->Replace_RegEx(wxS("alpha_[a-z]+"), wxS("x"));
  CHECK(first->GetEditable()->GetValue().StartsWith(wxS("x")));
  CHECK(first->GetEditable()->ContainsChanges());
}

SCENARIO("A regex search finds matches in editors and outputs") {
  GroupCell *first = BuildDocument();
  GroupCell *second = first->GetNext();
  GroupCell *third = second->GetNext();

  THEN("a regex matches in an editor") {
    REQUIRE(g_ws->FindNext_Regex(wxS("gamma_[a-z]+"), true, true, true, false));
    REQUIRE(g_ws->GetActiveCell() == third->GetEditable());
  }
  THEN("a regex matches in an output cell") {
    REQUIRE(g_ws->FindNext_Regex(wxS("output_b.ta"), true, true, true, false));
    REQUIRE(g_ws->GetSelectionStart() == second->GetLabel());
  }
  THEN("an invalid regex finds nothing") {
    REQUIRE_FALSE(g_ws->FindNext_Regex(wxS("output_["), true, true, true, false));
  }
}

SCENARIO("Replace replaces the current match in the active editor") {
  GroupCell *first = BuildDocument();
  GroupCell *second = first->GetNext();
  REQUIRE(g_ws->FindNext(wxS("beta_variable"), true, true, true, true, false));

  g_ws->Replace(wxS("beta_variable"), wxS("delta_thing"), true);

  THEN("the editor's text is changed") {
    REQUIRE(second->GetEditable()->GetValue().Contains(wxS("delta_thing")));
    REQUIRE_FALSE(second->GetEditable()->GetValue().Contains(wxS("beta")));
  }
}

SCENARIO("ReplaceAll replaces every occurrence in all inputs") {
  GroupCell *first = BuildDocument();
  GroupCell *second = first->GetNext();
  GroupCell *third = second->GetNext();

  const int count = g_ws->ReplaceAll(wxS("variable"), wxS("thing"), true, true, true);

  THEN("one replacement per editor is reported and applied") {
    REQUIRE(count == 3);
    REQUIRE(first->GetEditable()->GetValue().Contains(wxS("alpha_thing")));
    REQUIRE(second->GetEditable()->GetValue().Contains(wxS("beta_thing")));
    REQUIRE(third->GetEditable()->GetValue().Contains(wxS("gamma_thing")));
  }
}

SCENARIO("Replace All only changes the text") {
  // It used to put the cursor into every cell of the worksheet in turn to
  // replace there, which unhid every hidden cell, showed hidden code cells,
  // left the cursor in the last cell of the worksheet and made undoing it
  // take one Ctrl+Z per cell, the first one inside that last cell.
  GroupCell *first = BuildDocument();
  GroupCell *second = first->GetNext();
  GroupCell *third = second->GetNext();
  const std::vector<wxString> before = {first->GetEditable()->GetValue(),
                                        second->GetEditable()->GetValue(),
                                        third->GetEditable()->GetValue()};
  auto texts = [&]() {
    return std::vector<wxString>{first->GetEditable()->GetValue(),
                                 second->GetEditable()->GetValue(),
                                 third->GetEditable()->GetValue()};
  };

  WHEN("the cursor is in the second cell") {
    EditorCell *editor = second->GetEditable();
    g_ws->SetActiveCell(editor);
    editor->CursorPosition(2);
    REQUIRE(g_ws->ReplaceAll(wxS("variable"), wxS("thing"), true, true, true) == 3);
    const std::vector<wxString> after = texts();

    THEN("the cursor isn't in the last cell, but where it was") {
      CHECK(g_ws->GetActiveCell() == nullptr);
      CHECK(g_ws->GetHCaret() == second);
    }
    THEN("one undo brings back the text of every cell, and one redo replaces it again") {
      REQUIRE(g_ws->CanUndo());
      g_ws->Undo();
      CHECK(texts() == before);
      REQUIRE(g_ws->CanRedo());
      g_ws->Redo();
      CHECK(texts() == after);
    }
  }
  WHEN("nothing is replaced") {
    EditorCell *editor = second->GetEditable();
    g_ws->SetActiveCell(editor);
    editor->SetSelection(1, 3);
    REQUIRE(g_ws->ReplaceAll(wxS("nowhere"), wxS("x"), true, true, true) == 0);
    THEN("the cursor and the selection stay where they were") {
      CHECK(g_ws->GetActiveCell() == editor);
      CHECK(editor->SelectionStart() == 1);
      CHECK(editor->SelectionEnd() == 3);
    }
  }
  WHEN("a cell is hidden") {
    second->Hide(true);
    REQUIRE(second->IsHidden());
    g_ws->ReplaceAll(wxS("variable"), wxS("thing"), true, true, true);
    THEN("it stays hidden") { CHECK(second->IsHidden()); }
  }
  WHEN("code cells are hidden") {
    g_cfg->ShowCodeCells(false);
    g_ws->ReplaceAll(wxS("variable"), wxS("thing"), true, true, true);
    const bool shown = g_cfg->ShowCodeCells();
    g_cfg->ShowCodeCells(true);
    THEN("they stay hidden") { CHECK(!shown); }
  }
  WHEN("the regex variant replaces") {
    REQUIRE(g_ws->ReplaceAll_RegEx(wxS("[a-z]+_variable"), wxS("x"), true, true) == 3);
    THEN("one undo brings back every cell, too") {
      g_ws->Undo();
      CHECK(texts() == before);
    }
  }
}

SCENARIO("Searching an empty worksheet finds nothing") {
  g_ws->ClearDocument();
  REQUIRE(g_ws->GetTree() == nullptr);

  REQUIRE_FALSE(g_ws->FindNext(wxS("anything"), true, true, true, true, false));
  REQUIRE_FALSE(g_ws->FindNext_Regex(wxS("anything"), true, true, true, false));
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

  g_bmp = new wxBitmap(800, 600);
  g_dc = new wxMemoryDC();
  g_dc->SelectObject(*g_bmp);
  g_cfg = new Configuration(g_dc);
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(800, 600));
  g_frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  g_ws = new Worksheet(g_frame, wxID_ANY, g_cfg, wxDefaultPosition, wxDefaultSize,
                       /*reactToEvents=*/false);
  g_cfg->SetWorkSheet(g_ws);

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
