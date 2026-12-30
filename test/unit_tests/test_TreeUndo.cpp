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
  Regression tests for the worksheet's cell-tree undo/redo (the TreeUndo_*
  subsystem of Worksheet).

  The tree-level undo (adding, deleting and changing whole GroupCells, as opposed
  to editing text inside one cell) had no automated coverage. These tests drive
  the real undoable edit paths (InsertGroupCells / DeleteRegion / an active-cell
  text change) on a real Worksheet and check that TreeUndo() restores the tree and
  TreeRedo() re-applies the edit -- a safety net for refactoring TreeUndo into its
  own class.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/frame.h>
#include <wx/log.h>

#include "Configuration.h"
#include "worksheet/Worksheet.h"
#include "cells/CellList.h"
#include "cells/GroupCell.h"
#include "cells/EditorCell.h"

#include <algorithm>
#include <cstdlib>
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

int CellCount() {
  int n = 0;
  for (GroupCell *g = g_ws->GetTree(); g; g = g->GetNext())
    ++n;
  return n;
}

std::vector<wxString> CellTexts() {
  std::vector<wxString> v;
  for (GroupCell *g = g_ws->GetTree(); g; g = g->GetNext())
    v.push_back(g->GetEditable() ? g->GetEditable()->GetValue() : wxString());
  return v;
}

GroupCell *NthCell(int idx) {
  GroupCell *g = g_ws->GetTree();
  for (int i = 0; i < idx && g; ++i)
    g = g->GetNext();
  return g;
}

//! Reset the worksheet to a tree of code cells holding the given texts, with an
//! empty undo/redo history.
void BuildTree(const std::vector<wxString> &texts) {
  g_ws->ClearDocument();
  GroupCell *where = NthCell(CellCount() - 1); // append after whatever is left
  for (const auto &t : texts)
    where = g_ws->InsertGroupCells(
      std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, t), where);
  g_ws->TreeUndo_ClearBuffers();
}

//! Append a fresh GroupCell of the given type/text after the last cell, without
//! recording an undo action (buffers are cleared afterwards by the caller).
GroupCell *AppendCell(GroupType type, const wxString &text) {
  return g_ws->InsertGroupCells(std::make_unique<GroupCell>(g_cfg, type, text),
                                NthCell(CellCount() - 1));
}
} // namespace

SCENARIO("Adding a cell is undoable and redoable") {
  GIVEN("a worksheet and its captured state") {
    BuildTree({wxS("a:1$"), wxS("b:2$")});
    const auto before = CellTexts();
    const int countBefore = CellCount();

    WHEN("a cell is appended") {
      g_ws->InsertGroupCells(
        std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("c:3$")),
        NthCell(countBefore - 1));
      THEN("undo removes it and restores the tree; redo brings it back") {
        REQUIRE(CellCount() == countBefore + 1);
        REQUIRE(g_ws->CanUndo());

        REQUIRE(g_ws->TreeUndo());
        CHECK(CellCount() == countBefore);
        CHECK(CellTexts() == before);

        REQUIRE(g_ws->TreeRedo());
        CHECK(CellCount() == countBefore + 1);
      }
    }
  }
}

SCENARIO("Deleting a cell is undoable and redoable") {
  GIVEN("a three-cell worksheet") {
    BuildTree({wxS("a:1$"), wxS("b:2$"), wxS("c:3$")});
    const auto before = CellTexts();
    const int countBefore = CellCount();

    WHEN("the middle cell is deleted") {
      GroupCell *mid = NthCell(countBefore - 2);
      g_ws->DeleteRegion(mid, mid);
      THEN("undo restores the deleted cell with its text; redo deletes it again") {
        REQUIRE(CellCount() == countBefore - 1);

        REQUIRE(g_ws->TreeUndo());
        CHECK(CellCount() == countBefore);
        CHECK(CellTexts() == before); // text content restored too

        REQUIRE(g_ws->TreeRedo());
        CHECK(CellCount() == countBefore - 1);
      }
    }
  }
}

SCENARIO("An undo action that does nothing doesn't cost another one") {
  BuildTree({wxS("a:1$"), wxS("b:2$"), wxS("c:3$")});
  UndoActions undo, redo;
  // Oldest first: a real change, a cell added, and two that change nothing
  undo.emplace_front(NthCell(0), wxS("old"));
  undo.emplace_front(NthCell(2), NthCell(2));
  undo.emplace_front(NthCell(1), wxS("b:2$"));
  undo.emplace_front(NthCell(1), wxS("b:2$"));

  REQUIRE(g_ws->TreeUndo(&undo, &redo));
  CHECK(CellTexts() == std::vector<wxString>{wxS("a:1$"), wxS("b:2$")});
  REQUIRE(undo.size() == 1);
  REQUIRE(g_ws->TreeUndo(&undo, &redo));
  CHECK(CellTexts() == std::vector<wxString>{wxS("old"), wxS("b:2$")});

  WHEN("nothing but such an action is left") {
    undo.emplace_front(NthCell(1), wxS("b:2$"));
    THEN("undoing it is harmless") {
      g_ws->TreeUndo(&undo, &redo);
      CHECK(undo.empty());
      CHECK(CellCount() == 2);
    }
  }
}

SCENARIO("A step after one that does nothing waits if it can't be undone") {
  // After a step that changes nothing the next one is undone, too. If that
  // deletes the cell Maxima works on, it can't be undone now, and was lost.
  BuildTree({wxS("a:1$"), wxS("b:2$"), wxS("c:3$")});
  UndoActions undo, redo;
  // Oldest first: the last cell added, and a change that does nothing
  undo.emplace_front(NthCell(2), NthCell(2));
  undo.emplace_front(NthCell(1), wxS("b:2$"));
  g_ws->SetWorkingGroup(NthCell(2));
  g_ws->TreeUndo(&undo, &redo);
  CHECK(CellCount() == 3);
  THEN("the cell's addition is undone once Maxima is done with it") {
    REQUIRE(undo.size() == 1);
    g_ws->SetWorkingGroup(nullptr);
    REQUIRE(g_ws->TreeUndo(&undo, &redo));
    CHECK(CellCount() == 2);
  }
  g_ws->SetWorkingGroup(nullptr);
}

SCENARIO("A change to the worksheet ends what can be redone") {
  BuildTree({wxS("a:1$"), wxS("b:2$")});
  GroupCell *b = NthCell(1);
  g_ws->DeleteRegion(b, b);
  REQUIRE(g_ws->TreeUndo());
  REQUIRE(g_ws->CanTreeRedo());

  WHEN("a cell is deleted") {
    g_ws->DeleteRegion(NthCell(0), NthCell(0));
    CHECK_FALSE(g_ws->CanTreeRedo());
  }
  WHEN("a cell is inserted") {
    g_ws->InsertGroupCells(
      std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("c:3$")), nullptr);
    CHECK_FALSE(g_ws->CanTreeRedo());
  }
  WHEN("text is changed without leaving the cell") {
    g_ws->SetActiveCell(NthCell(0)->GetEditable());
    NthCell(0)->GetEditable()->SetValue(wxS("changed"));
    THEN("a redo leaves the worksheet alone") {
      CHECK_FALSE(g_ws->TreeRedo());
      CHECK(CellTexts() == std::vector<wxString>{wxS("changed"), wxS("b:2$")});
    }
    g_ws->SetActiveCell(nullptr);
  }
}

SCENARIO("Merging cells is one step that can be undone and redone") {
  const std::vector<wxString> before =
    {wxS("a:1$"), wxS("b:2$"), wxS("c:3$"), wxS("d:4$")};
  BuildTree(before);
  g_ws->SetSelection(NthCell(1), NthCell(2));
  g_ws->MergeCells();
  const std::vector<wxString> merged =
    {wxS("a:1$"), wxS("b:2$\nc:3$"), wxS("d:4$")};
  REQUIRE(CellTexts() == merged);
  g_ws->SetActiveCell(nullptr);
  REQUIRE(g_ws->TreeUndo());
  CHECK(CellTexts() == before);
  REQUIRE(g_ws->TreeRedo());
  CHECK(CellTexts() == merged);
}

SCENARIO("A merge isn't redone while Maxima works on a cell it removes") {
  // Redoing a merge changes the first cell's text and then deletes the other
  // cells. Only the text change was checked, so the first cell got the merged
  // text and the cell Maxima worked on stayed below it.
  const std::vector<wxString> before = {wxS("a:1$"), wxS("b:2$"), wxS("c:3$")};
  BuildTree(before);
  g_ws->SetSelection(NthCell(0), NthCell(1));
  g_ws->MergeCells();
  g_ws->SetActiveCell(nullptr);
  REQUIRE(g_ws->TreeUndo());
  REQUIRE(CellTexts() == before);
  g_ws->SetWorkingGroup(NthCell(1));
  THEN("Redo isn't offered, and does nothing") {
    CHECK(!g_ws->CanTreeRedo());
    CHECK(!g_ws->TreeRedo());
    g_ws->Redo();
    CHECK(CellTexts() == before);
  }
  g_ws->SetWorkingGroup(nullptr);
  THEN("it is redone once Maxima is done with the cell") {
    REQUIRE(g_ws->CanTreeRedo());
    REQUIRE(g_ws->TreeRedo());
    CHECK(CellTexts() ==
          std::vector<wxString>{wxS("a:1$\nb:2$"), wxS("c:3$")});
  }
}

SCENARIO("Merging leaves alone what it can't merge") {
  const std::vector<wxString> before = {wxS("a:1$"), wxS("b:2$"), wxS("c:3$")};
  BuildTree(before);
  WHEN("only one cell is selected") {
    g_ws->SetSelection(NthCell(0), NthCell(0));
    g_ws->MergeCells();
    CHECK(CellTexts() == before);
  }
  WHEN("Maxima works on one of the cells") {
    g_ws->SetWorkingGroup(NthCell(1));
    g_ws->SetSelection(NthCell(0), NthCell(1));
    g_ws->MergeCells();
    CHECK(CellTexts() == before);
    g_ws->SetWorkingGroup(nullptr);
  }
}

SCENARIO("Pasting cells replaces the selected ones and can be undone") {
  auto copyLast = [] {
    g_ws->SetSelection(NthCell(CellCount() - 1), NthCell(CellCount() - 1));
    REQUIRE(g_ws->CopyCells());
  };
  const std::vector<wxString> before =
    {wxS("a:1$"), wxS("b:2$"), wxS("c:3$"), wxS("new")};
  BuildTree(before);
  copyLast();

  WHEN("cells in the middle are selected") {
    g_ws->SetSelection(NthCell(1), NthCell(2));
    g_ws->PasteFromClipboard();
    CHECK(CellTexts() ==
          std::vector<wxString>{wxS("a:1$"), wxS("new"), wxS("new")});
    REQUIRE(g_ws->TreeUndo());
    CHECK(CellTexts() == before);
  }
  WHEN("the first cell is selected") {
    g_ws->SetSelection(NthCell(0), NthCell(0));
    g_ws->PasteFromClipboard();
    CHECK(CellTexts() == std::vector<wxString>{wxS("new"), wxS("b:2$"),
                                               wxS("c:3$"), wxS("new")});
  }
  WHEN("everything is selected") {
    g_ws->SetSelection(NthCell(0), NthCell(3));
    g_ws->PasteFromClipboard();
    CHECK(CellTexts() == std::vector<wxString>{wxS("new")});
    REQUIRE(g_ws->TreeUndo());
    CHECK(CellTexts() == before);
  }
  WHEN("the worksheet is empty") {
    g_ws->DeleteRegion(NthCell(0), NthCell(3));
    g_ws->TreeUndo_ClearBuffers();
    g_ws->SetSaved(true);
    REQUIRE(CellCount() == 0);
    g_ws->PasteFromClipboard();
    CHECK(CellTexts() == std::vector<wxString>{wxS("new")});
    CHECK_FALSE(g_ws->IsSaved());
    REQUIRE(g_ws->TreeUndo());
    CHECK(CellCount() == 0);
  }
}

SCENARIO("A section can't be moved while that isn't possible") {
  BuildTree({});
  AppendCell(GC_TYPE_SECTION, wxS("section"));
  AppendCell(GC_TYPE_CODE, wxS("a:1$"));
  AppendCell(GC_TYPE_SECTION, wxS("section 2"));
  const auto before = CellTexts();
  WHEN("it would be moved into itself") {
    g_ws->TOCdnd(NthCell(0), NthCell(1));
    CHECK(CellTexts() == before);
  }
  WHEN("Maxima works on a cell in it") {
    g_ws->SetWorkingGroup(NthCell(1));
    g_ws->TOCdnd(NthCell(0), NthCell(2));
    g_ws->SetWorkingGroup(nullptr);
    CHECK(CellTexts() == before);
  }
}

SCENARIO("Changing a cell's text is undoable") {
  GIVEN("a worksheet with one cell") {
    BuildTree({wxS("orig$")});
    GroupCell *cell = NthCell(CellCount() - 1);
    REQUIRE(cell);
    REQUIRE(cell->GetEditable());

    WHEN("the active cell's text is changed") {
      g_ws->SetActiveCell(cell->GetEditable());
      g_ws->TreeUndo_CellEntered();
      cell->GetEditable()->SetValue(wxS("changed$"));
      g_ws->TreeUndo_CellLeft();
      THEN("undo reverts the text") {
        CHECK(cell->GetEditable()->GetValue() == wxS("changed$"));
        REQUIRE(g_ws->TreeUndo());
        CHECK(NthCell(CellCount() - 1)->GetEditable()->GetValue() == wxS("orig$"));
      }
    }
  }
}

SCENARIO("Changing a cell that held one character or none is undoable") {
  // Changes of such cells were never recorded, so Ctrl+Z skipped them and
  // undid something older instead. That was meant for a cell just made by
  // typing its first character only.
  GIVEN("a cell holding one character") {
    BuildTree({wxS("x")});
    GroupCell *cell = NthCell(0);
    g_ws->SetActiveCell(cell->GetEditable());
    g_ws->TreeUndo_CellEntered();
    cell->GetEditable()->SetValue(wxS("x^2+1;"));
    g_ws->TreeUndo_CellLeft();
    g_ws->SetActiveCell(nullptr);
    THEN("undo brings the character back") {
      REQUIRE(g_ws->TreeUndo());
      CHECK(CellTexts() == std::vector<wxString>{wxS("x")});
    }
  }
  GIVEN("an empty cell") {
    BuildTree({wxS("a:1$"), wxString()});
    GroupCell *cell = NthCell(1);
    g_ws->SetActiveCell(cell->GetEditable());
    g_ws->TreeUndo_CellEntered();
    cell->GetEditable()->SetValue(wxS("b:2$"));
    g_ws->TreeUndo_CellLeft();
    g_ws->SetActiveCell(nullptr);
    THEN("undo empties it again") {
      REQUIRE(g_ws->TreeUndo());
      CHECK(CellTexts() == std::vector<wxString>{wxS("a:1$"), wxString()});
    }
  }
  GIVEN("a cell just made by typing its first character") {
    BuildTree({wxS("a:1$")});
    GroupCell *cell = AppendCell(GC_TYPE_CODE, wxS("x"));
    g_ws->SetActiveCell(cell->GetEditable());
    g_ws->TreeUndo_CellEntered();
    cell->GetEditable()->SetValue(wxS("x^2+1;"));
    g_ws->TreeUndo_CellLeft();
    g_ws->SetActiveCell(nullptr);
    THEN("one undo removes it") {
      REQUIRE(g_ws->TreeUndo());
      CHECK(CellTexts() == std::vector<wxString>{wxS("a:1$")});
    }
  }
}

SCENARIO("Converting a cell's type via SetCellStyle rebuilds it and is undoable") {
  GIVEN("a one-cell worksheet holding a code cell") {
    BuildTree({wxS("f(x):=x^2$")});
    GroupCell *cell = NthCell(CellCount() - 1);
    REQUIRE(cell);
    REQUIRE(cell->GetGroupType() == GC_TYPE_CODE);
    REQUIRE(cell->GetEditable());
    REQUIRE(cell->GetEditable()->IsCodeEditor());
    const int countBefore = CellCount();

    WHEN("it is converted to a text cell") {
      g_ws->SetCellStyle(cell, GC_TYPE_TEXT);
      GroupCell *converted = NthCell(CellCount() - 1);

      THEN("it becomes a prose cell of the right subclass, keeps its text, and "
           "undo restores the code cell") {
        REQUIRE(CellCount() == countBefore); // rebuilt in place, not appended
        REQUIRE(converted->GetGroupType() == GC_TYPE_TEXT);
        REQUIRE(converted->GetEditable() != nullptr);
        REQUIRE_FALSE(converted->GetEditable()->IsCodeEditor()); // TextEditorCell
        REQUIRE(converted->GetEditable()->GetValue() == wxS("f(x):=x^2$"));

        REQUIRE(g_ws->CanUndo());
        REQUIRE(g_ws->TreeUndo());
        GroupCell *restored = NthCell(CellCount() - 1);
        CHECK(restored->GetGroupType() == GC_TYPE_CODE);
        CHECK(restored->GetEditable()->IsCodeEditor()); // code editor again
        CHECK(restored->GetEditable()->GetValue() == wxS("f(x):=x^2$"));
      }
    }
  }
}

SCENARIO("Ctrl+Z after converting the active cell's type restores it") {
  GIVEN("a code cell the cursor is in") {
    BuildTree({wxS("f(x):=x^2$")});
    GroupCell *cell = NthCell(CellCount() - 1);
    REQUIRE(cell);
    g_ws->SetActiveCell(cell->GetEditable());

    WHEN("it is converted to a title, as Ctrl+Shift+2 does, and undone the "
         "way Ctrl+Z does it") {
      g_ws->SetCellStyle(cell, GC_TYPE_TITLE);
      REQUIRE(NthCell(CellCount() - 1)->GetGroupType() == GC_TYPE_TITLE);
      REQUIRE(g_ws->CanUndo());
      g_ws->Undo();

      THEN("the code cell is back with its text") {
        GroupCell *restored = NthCell(CellCount() - 1);
        CHECK(restored->GetGroupType() == GC_TYPE_CODE);
        CHECK(restored->GetEditable()->GetValue() == wxS("f(x):=x^2$"));
      }
    }
  }
}

namespace {
//! Two sections with a subsection and a code cell each, the first one folded
GroupCell *BuildFoldedSection() {
  g_ws->ClearDocument();
  GroupCell *section = AppendCell(GC_TYPE_SECTION, wxS("One"));
  AppendCell(GC_TYPE_SUBSECTION, wxS("Sub"));
  AppendCell(GC_TYPE_CODE, wxS("a:1$"));
  AppendCell(GC_TYPE_SECTION, wxS("Two"));
  AppendCell(GC_TYPE_CODE, wxS("b:2$"));
  section->Fold();
  g_ws->TreeUndo_ClearBuffers();
  return section;
}
} // namespace

SCENARIO("Converting a folded heading keeps the cells folded away below it") {
  GroupCell *section = BuildFoldedSection();
  const int folded = CellCount();
  g_ws->SetCellStyle(section, GC_TYPE_TITLE);
  CHECK(CellCount() == folded + 2);
  const auto texts = CellTexts();
  CHECK(std::count(texts.begin(), texts.end(), wxString(wxS("Sub"))) == 1);
  CHECK(std::count(texts.begin(), texts.end(), wxString(wxS("a:1$"))) == 1);
}

SCENARIO("Moving a folded section in moves the headings folded away in it, too") {
  GroupCell *section = BuildFoldedSection();
  REQUIRE(g_ws->SectioningMoveIn(section));
  std::vector<GroupType> headings;
  for (GroupCell *g = g_ws->GetTree(); g; g = g->GetNext())
    if (g->IsHeading())
      headings.push_back(g->GetGroupType());
  CHECK(headings == std::vector<GroupType>{GC_TYPE_SUBSECTION, GC_TYPE_SUBSUBSECTION,
                                           GC_TYPE_SECTION});
}

SCENARIO("Merging cells doesn't delete what is folded away below them") {
  GroupCell *first = BuildFoldedSection();
  GroupCell *second = first->GetNext();
  WHEN("the first of the cells is a folded heading") {
    const auto before = CellTexts();
    g_ws->SetSelection(first, second);
    g_ws->MergeCells();
    THEN("they aren't merged") {
      CHECK(CellTexts() == before);
      CHECK(first->GetHiddenTree());
    }
  }
  WHEN("the last of the cells is a folded heading") {
    first->Unfold();
    second = g_ws->GetTree();
    while (second->GetEditable()->GetValue() != wxS("Two"))
      second = second->GetNext();
    second->Fold();
    g_ws->SetSelection(second->GetPrevious(), second);
    g_ws->MergeCells();
    THEN("its cells follow the merged cell") {
      const auto texts = CellTexts();
      REQUIRE(!texts.empty());
      CHECK(texts.back() == wxS("b:2$"));
    }
  }
}

SCENARIO("Dividing a folded heading keeps its cells below the second half") {
  GroupCell *section = BuildFoldedSection();
  g_ws->SetActiveCell(section->GetEditable());
  section->GetEditable()->SetCaretPosition(2);
  g_ws->DivideCell();
  CHECK(CellTexts() == std::vector<wxString>{wxS("On"), wxS("e"), wxS("Sub"),
                                             wxS("a:1$"), wxS("Two"), wxS("b:2$")});
}

SCENARIO("Dividing a cell is undone in one step") {
  // Until 2026-12 the first Ctrl+Z only removed the second half's cell, so
  // that its text seemed lost until the next one.
  GIVEN("a cell divided in the middle") {
    BuildTree({wxS("abcd")});
    g_ws->SetActiveCell(NthCell(0)->GetEditable());
    NthCell(0)->GetEditable()->SetCaretPosition(2);
    g_ws->DivideCell();
    REQUIRE(CellTexts() == std::vector<wxString>{wxS("ab"), wxS("cd")});
    WHEN("that is undone") {
      g_ws->Undo();
      THEN("the cell is whole again") {
        CHECK(CellTexts() == std::vector<wxString>{wxS("abcd")});
      }
      AND_WHEN("redone") {
        g_ws->Redo();
        THEN("it is divided again") {
          CHECK(CellTexts() == std::vector<wxString>{wxS("ab"), wxS("cd")});
        }
      }
    }
  }
  GIVEN("a cell edited and then divided") {
    BuildTree({wxS("abcd")});
    EditorCell *editor = NthCell(0)->GetEditable();
    g_ws->SetActiveCell(editor);
    editor->SetValue(wxS("abcdef"));
    editor->SetCaretPosition(2);
    g_ws->DivideCell();
    REQUIRE(CellTexts() == std::vector<wxString>{wxS("ab"), wxS("cdef")});
    WHEN("that is undone twice") {
      g_ws->Undo();
      THEN("the first undoes the division, and the second the edit") {
        CHECK(CellTexts() == std::vector<wxString>{wxS("abcdef")});
        g_ws->Undo();
        CHECK(CellTexts() == std::vector<wxString>{wxS("abcd")});
      }
    }
  }
}

SCENARIO("Dividing the cell below a pending question makes a cell, not an answer") {
  GIVEN("Maxima asking a question in the first of two cells") {
    BuildTree({wxS("asksign(x);"), wxS("abcd")});
    g_ws->SetWorkingGroup(NthCell(0));
    g_ws->QuestionPending(true);
    g_ws->OpenQuestionCaret();
    EditorCell *answer = g_ws->GetDocumentCellPointers().GetAnswerCell();
    REQUIRE(answer != nullptr);
    WHEN("the second cell is divided") {
      g_ws->SetActiveCell(NthCell(1)->GetEditable());
      NthCell(1)->GetEditable()->SetCaretPosition(2);
      g_ws->DivideCell();
      THEN("its second half is a cell of its own, with the cursor") {
        REQUIRE(CellTexts() ==
                std::vector<wxString>{wxS("asksign(x);"), wxS("ab"), wxS("cd")});
        CHECK(g_ws->GetActiveCell() == NthCell(2)->GetEditable());
      }
      THEN("the answer stays empty") {
        CHECK(answer->GetValue().IsEmpty());
      }
    }
    g_ws->QuestionPending(false);
    g_ws->SetWorkingGroup(nullptr);
  }
}

SCENARIO("Converting a cell Maxima is working on doesn't duplicate it") {
  BuildTree({wxS("a:1$"), wxS("b:2$")});
  const auto before = CellTexts();
  g_ws->SetWorkingGroup(NthCell(CellCount() - 1));
  g_ws->SetCellStyle(NthCell(CellCount() - 1), GC_TYPE_TEXT);
  g_ws->SetWorkingGroup(nullptr);
  CHECK(CellTexts() == before);
}

SCENARIO("SetCellStyle refuses to convert an image cell") {
  GIVEN("a worksheet whose last cell is an image cell") {
    BuildTree({wxS("a:1$")});
    g_ws->InsertGroupCells(std::make_unique<GroupCell>(g_cfg, GC_TYPE_IMAGE),
                           NthCell(CellCount() - 1));
    GroupCell *img = NthCell(CellCount() - 1);
    REQUIRE(img->GetGroupType() == GC_TYPE_IMAGE);
    const int countBefore = CellCount();

    WHEN("we try to convert it to text (which would discard the image)") {
      g_ws->SetCellStyle(img, GC_TYPE_TEXT);

      THEN("the cell is left untouched as an image cell") {
        REQUIRE(CellCount() == countBefore);
        REQUIRE(NthCell(CellCount() - 1)->GetGroupType() == GC_TYPE_IMAGE);
      }
    }
  }
}

SCENARIO("Folding survives an unrelated deletion and its undo") {
  GIVEN("a worksheet [code, section, code] with the section folded") {
    g_ws->ClearDocument();
    GroupCell *top = AppendCell(GC_TYPE_CODE, wxS("top:1$"));
    GroupCell *section = AppendCell(GC_TYPE_SECTION, wxS("A section"));
    AppendCell(GC_TYPE_CODE, wxS("child:2$")); // becomes the section's child
    g_ws->TreeUndo_ClearBuffers();

    // Fold the section: its following code child moves into the hidden tree.
    REQUIRE(g_ws->ToggleFold(section) == section);
    REQUIRE(section->GetHiddenTree() != nullptr);
    REQUIRE(section->GetHiddenTree()->GetEditable()->GetValue() == wxS("child:2$"));
    REQUIRE(CellCount() == 2); // only [code, section] are visible now
    // Folding is itself undoable (GH #266) and just pushed its own action;
    // discard it so the deletion below is the only action on the stack --
    // this scenario is specifically about the deletion's undo leaving an
    // unrelated, already-settled fold alone, not about the fold's own undo
    // (see "Folding a section is undoable and redoable" for that).
    g_ws->TreeUndo_ClearBuffers();

    WHEN("an unrelated cell above the fold is deleted and the delete is undone") {
      g_ws->DeleteRegion(top, top);
      REQUIRE(CellCount() == 1); // just the section is left visible

      REQUIRE(g_ws->TreeUndo());

      THEN("the deleted cell returns and the section is still folded") {
        REQUIRE(CellCount() == 2);
        GroupCell *restoredSection = NthCell(1);
        REQUIRE(restoredSection->GetGroupType() == GC_TYPE_SECTION);
        REQUIRE(restoredSection->GetHiddenTree() != nullptr);
        CHECK(restoredSection->GetHiddenTree()->GetEditable()->GetValue() ==
              wxS("child:2$"));
      }
    }
  }
}

SCENARIO("Deleting a folded section and undoing it restores the fold") {
  GIVEN("a worksheet [code, section, code] with the section folded") {
    g_ws->ClearDocument();
    AppendCell(GC_TYPE_CODE, wxS("top:1$"));
    GroupCell *section = AppendCell(GC_TYPE_SECTION, wxS("A section"));
    AppendCell(GC_TYPE_CODE, wxS("child:2$"));
    g_ws->TreeUndo_ClearBuffers();

    REQUIRE(g_ws->ToggleFold(section) == section);
    REQUIRE(section->GetHiddenTree() != nullptr);
    REQUIRE(CellCount() == 2);
    g_ws->TreeUndo_ClearBuffers();

    WHEN("the folded section itself is deleted") {
      g_ws->DeleteRegion(section, section);
      REQUIRE(CellCount() == 1); // the hidden child goes with the section

      THEN("undo brings the section back still folded; redo removes it again") {
        REQUIRE(g_ws->TreeUndo());
        REQUIRE(CellCount() == 2);
        GroupCell *restored = NthCell(1);
        REQUIRE(restored->GetGroupType() == GC_TYPE_SECTION);
        REQUIRE(restored->GetHiddenTree() != nullptr);
        CHECK(restored->GetHiddenTree()->GetGroupType() == GC_TYPE_CODE);
        CHECK(restored->GetHiddenTree()->GetEditable()->GetValue() ==
              wxS("child:2$"));
        // The hidden child must not have leaked into the visible list.
        CHECK(restored->GetNext() == nullptr);

        REQUIRE(g_ws->TreeRedo());
        CHECK(CellCount() == 1);
      }
    }
  }
}

SCENARIO("Undoing an insertion whose cell was folded away reveals and removes it") {
  // This drives TreeUndoCellAddition's RevealHidden() branch: the undo range
  // (the inserted cell) has since been folded into a section's hidden tree, so
  // the undo must first unfold it back into the visible list before deleting it.
  GIVEN("a section, a code cell inserted after it, then folded into the section") {
    g_ws->ClearDocument();
    GroupCell *section = AppendCell(GC_TYPE_SECTION, wxS("A section"));
    g_ws->TreeUndo_ClearBuffers();

    // The insertion we will undo: a code cell right after the section.
    GroupCell *child = g_ws->InsertGroupCells(
      std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("child:2$")), section);
    REQUIRE(CellCount() == 2);
    REQUIRE(g_ws->CanUndo());

    // Fold the section: the freshly-inserted child moves into the hidden tree,
    // so the pending undo action now points at a hidden cell. Folding via the
    // raw GroupCell::Fold() (not g_ws->ToggleFold()) is deliberate: since
    // folding became undoable in its own right (GH #266), going through
    // ToggleFold() here would push a second undo action in front of the
    // insertion we actually want to test, so the first TreeUndo() below would
    // undo the fold instead. This scenario is specifically about
    // TreeUndoCellAddition's RevealHidden() branch, not about fold's own
    // undo (see "Folding a section is undoable and redoable" for that).
    REQUIRE(section->Fold() == section);
    REQUIRE(section->GetHiddenTree() == child);
    REQUIRE(CellCount() == 1);

    WHEN("the insertion is undone") {
      REQUIRE(g_ws->TreeUndo());

      THEN("the child is gone and the section is left unfolded and empty") {
        REQUIRE(CellCount() == 1);
        GroupCell *only = NthCell(0);
        REQUIRE(only->GetGroupType() == GC_TYPE_SECTION);
        CHECK(only->GetHiddenTree() == nullptr); // unfolded during the undo
        CHECK(only->GetNext() == nullptr);        // the inserted cell was removed
      }
    }
  }
}

SCENARIO("Folding a section is undoable and redoable (GH #266)") {
  GIVEN("a worksheet [code, section, code] with the section unfolded") {
    g_ws->ClearDocument();
    AppendCell(GC_TYPE_CODE, wxS("top:1$"));
    GroupCell *section = AppendCell(GC_TYPE_SECTION, wxS("A section"));
    AppendCell(GC_TYPE_CODE, wxS("child:2$"));
    g_ws->TreeUndo_ClearBuffers();
    REQUIRE(CellCount() == 3);

    WHEN("the section is folded") {
      REQUIRE(g_ws->ToggleFold(section) == section);
      REQUIRE(section->GetHiddenTree() != nullptr);
      REQUIRE(CellCount() == 2);

      THEN("undo unfolds it again; redo folds it back") {
        REQUIRE(g_ws->CanUndo());
        REQUIRE(g_ws->TreeUndo());
        CHECK(section->GetHiddenTree() == nullptr);
        CHECK(CellCount() == 3);

        REQUIRE(g_ws->TreeRedo());
        CHECK(section->GetHiddenTree() != nullptr);
        CHECK(CellCount() == 2);
      }
    }
  }
}

SCENARIO("The last cell is the last visible one after folding and unfolding") {
  g_ws->ClearDocument();
  AppendCell(GC_TYPE_CODE, wxS("top:1$"));
  GroupCell *section = AppendCell(GC_TYPE_SECTION, wxS("A section"));
  GroupCell *child = AppendCell(GC_TYPE_CODE, wxS("child:2$"));
  REQUIRE(g_ws->GetLastCellInWorksheet() == child);
  g_ws->ToggleFold(section);
  // It used to stay the hidden cell, so cells appended to the worksheet were
  // hidden, too.
  CHECK(g_ws->GetLastCellInWorksheet() == section);
  g_ws->ToggleFold(section);
  CHECK(g_ws->GetLastCellInWorksheet() == child);
}

SCENARIO("Unfolding a section is undoable and redoable (GH #266)") {
  GIVEN("a worksheet [code, section] with the section folded over a child") {
    g_ws->ClearDocument();
    AppendCell(GC_TYPE_CODE, wxS("top:1$"));
    GroupCell *section = AppendCell(GC_TYPE_SECTION, wxS("A section"));
    AppendCell(GC_TYPE_CODE, wxS("child:2$"));
    g_ws->TreeUndo_ClearBuffers();

    REQUIRE(g_ws->ToggleFold(section) == section);
    REQUIRE(section->GetHiddenTree() != nullptr);
    g_ws->TreeUndo_ClearBuffers();

    WHEN("the section is unfolded") {
      REQUIRE(g_ws->ToggleFold(section) != nullptr);
      REQUIRE(section->GetHiddenTree() == nullptr);
      REQUIRE(CellCount() == 3);

      THEN("undo folds it again; redo unfolds it back") {
        REQUIRE(g_ws->TreeUndo());
        CHECK(section->GetHiddenTree() != nullptr);
        CHECK(CellCount() == 2);

        REQUIRE(g_ws->TreeRedo());
        CHECK(section->GetHiddenTree() == nullptr);
        CHECK(CellCount() == 3);
      }
    }
  }
}

SCENARIO("Folding and a later unrelated edit are two separate undo steps") {
  GIVEN("a worksheet [code, section, code] with the section unfolded") {
    g_ws->ClearDocument();
    GroupCell *top = AppendCell(GC_TYPE_CODE, wxS("top:1$"));
    GroupCell *section = AppendCell(GC_TYPE_SECTION, wxS("A section"));
    AppendCell(GC_TYPE_CODE, wxS("child:2$"));
    g_ws->TreeUndo_ClearBuffers();

    WHEN("the section is folded, then an unrelated cell is inserted") {
      REQUIRE(g_ws->ToggleFold(section) == section);
      REQUIRE(CellCount() == 2);
      g_ws->InsertGroupCells(
        std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("extra:3$")), top);
      REQUIRE(CellCount() == 3);

      THEN("the first undo only reverts the insertion; the fold survives") {
        REQUIRE(g_ws->TreeUndo());
        CHECK(CellCount() == 2);
        CHECK(section->GetHiddenTree() != nullptr);

        AND_THEN("a second undo reverts the fold too") {
          REQUIRE(g_ws->TreeUndo());
          CHECK(section->GetHiddenTree() == nullptr);
          CHECK(CellCount() == 3);
        }
      }
    }
  }
}

SCENARIO("Fold All folds every foldable cell as one atomic undo step (GH #266)") {
  GIVEN("a worksheet with two sections, each with a child") {
    g_ws->ClearDocument();
    GroupCell *sec1 = AppendCell(GC_TYPE_SECTION, wxS("Section 1"));
    AppendCell(GC_TYPE_CODE, wxS("a:1$"));
    GroupCell *sec2 = AppendCell(GC_TYPE_SECTION, wxS("Section 2"));
    AppendCell(GC_TYPE_CODE, wxS("b:2$"));
    g_ws->TreeUndo_ClearBuffers();
    REQUIRE(CellCount() == 4);

    WHEN("Fold All is invoked") {
      g_ws->FoldAll();

      THEN("both sections fold, and a single undo reverts both at once") {
        REQUIRE(sec1->GetHiddenTree() != nullptr);
        REQUIRE(sec2->GetHiddenTree() != nullptr);
        REQUIRE(CellCount() == 2);

        REQUIRE(g_ws->TreeUndo());
        CHECK(sec1->GetHiddenTree() == nullptr);
        CHECK(sec2->GetHiddenTree() == nullptr);
        CHECK(CellCount() == 4);

        REQUIRE(g_ws->TreeRedo());
        CHECK(sec1->GetHiddenTree() != nullptr);
        CHECK(sec2->GetHiddenTree() != nullptr);
        CHECK(CellCount() == 2);
      }
    }
  }
}

SCENARIO("An error inside a folded section does not unfold it (GH #1952)") {
  GIVEN("a worksheet [section, code] with the section folded and the code cell "
        "flagged as containing an error") {
    g_ws->ClearDocument();
    GroupCell *section = AppendCell(GC_TYPE_SECTION, wxS("A section"));
    GroupCell *child = AppendCell(GC_TYPE_CODE, wxS("bad_command;"));
    g_ws->TreeUndo_ClearBuffers();

    REQUIRE(g_ws->ToggleFold(section) == section);
    REQUIRE(section->GetHiddenTree() == child);
    // Simulates what MaximaEvaluator does when a cell's evaluation produces
    // an error: register it, then (if AbortOnError, the default) jump to it.
    g_ws->GetErrorList().Add(child);

    WHEN("ScrollToError() runs, as it does when evaluation aborts on an error") {
      g_ws->ScrollToError();

      THEN("the section stays folded - only the visible header is targeted") {
        // Folding a time-consuming calculation down to one line to keep the
        // worksheet readable (the whole point of folding, see GH #1952) is
        // defeated if a single error deep inside unconditionally unfurls it.
        CHECK(section->GetHiddenTree() == child);
        CHECK(child->GetHiddenTreeParent() == section);
        CHECK(g_ws->GetHCaret() == section);
      }
    }
  }
  g_ws->GetErrorList().Clear();
}

SCENARIO("A UUID finds a cell folded away, and showing it unfolds the section") {
  g_ws->ClearDocument();
  GroupCell *section = AppendCell(GC_TYPE_SECTION, wxS("A section"));
  GroupCell *child = AppendCell(GC_TYPE_CODE, wxS("x: 1;"));
  g_ws->TreeUndo_ClearBuffers();
  child->GenerateUUID();
  REQUIRE(g_ws->ToggleFold(section) == section);
  REQUIRE(section->GetHiddenTree() == child);

  // "Jump to UUID", opening file.wxmx#UUID, and a search for the UUID
  CHECK(g_ws->FindCellByUUID(child->GetUUID()) == child);
  // Most cells have no UUID, which must not make them match an empty one.
  CHECK(g_ws->FindCellByUUID(wxEmptyString) == nullptr);

  CHECK(g_ws->RevealCell(child));
  CHECK(section->GetHiddenTree() == nullptr);
  CHECK(section->GetNext() == child);
  CHECK(!g_ws->RevealCell(child));
}

SCENARIO("Cells pasted while their originals are there get no UUIDs of theirs") {
  BuildTree({wxS("a: 1;"), wxS("b: 2;")});
  GroupCell *original = NthCell(0);
  original->GenerateUUID();
  const wxString uuid = original->GetUUID();

  auto copies = NthCell(0)->CopyList();
  REQUIRE(copies->GetUUID() == uuid);
  // A cell that isn't in the worksheet keeps its UUID: that is a cut and
  // paste, or cells from another worksheet.
  copies->GetNext()->SetUUID(wxS("not-in-this-worksheet"));
  // ...but only once.
  auto second = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("c: 3;"));
  second->SetUUID(wxS("not-in-this-worksheet"));
  CellList::AppendCell(copies, std::move(second));

  g_ws->ForgetUUIDsInUse(copies.get());
  CHECK(copies->GetUUID().IsEmpty());
  CHECK(copies->GetNext()->GetUUID() == wxS("not-in-this-worksheet"));
  CHECK(copies->GetNext()->GetNext()->GetUUID().IsEmpty());
  CHECK(original->GetUUID() == uuid);

  g_ws->InsertGroupCells(std::move(copies), NthCell(1));
  CHECK(g_ws->FindCellByUUID(uuid) == original);
}

SCENARIO("Undoing a text change gives the code cell the height of its "
         "restored text") {
  GIVEN("a code cell holding three lines, laid out") {
    BuildTree({wxS("a:1$\nb:2$\nc:3$")});
    GroupCell *cell = NthCell(CellCount() - 1);
    REQUIRE(cell);
    EditorCell *editor = cell->GetEditable();
    REQUIRE(editor);
    g_ws->RecalculateIfNeeded();
    const wxCoord threeLines = editor->GetHeight();
    REQUIRE(threeLines > 0);

    WHEN("the cell is edited down to one line, laid out again, and left") {
      g_ws->SetActiveCell(editor);
      g_ws->TreeUndo_CellEntered();
      editor->SetValue(wxS("a:1$"));
      // What the key handler does after every keystroke.
      editor->ResetSize();
      g_ws->RequestRecalculation(cell);
      g_ws->TreeUndo_CellLeft();
      g_ws->SetActiveCell(nullptr);
      g_ws->RecalculateIfNeeded();
      const wxCoord oneLine = editor->GetHeight();
      REQUIRE(oneLine < threeLines);

      THEN("undo restores the three lines and their height") {
        // The worksheet's undo (not the cell's own, as the cell isn't active
        // any more) puts the old text back with EditorCell::SetValue().
        // That used to leave the editor's cached size alone, so the group was
        // laid out with the one-line height while drawing three lines: the
        // text overlapped whatever followed the cell.
        REQUIRE(g_ws->TreeUndo());
        g_ws->RecalculateIfNeeded();
        CHECK(editor->GetValue() == wxS("a:1$\nb:2$\nc:3$"));
        CHECK(editor->GetHeight() == threeLines);

        AND_THEN("redo shrinks it back to one line") {
          REQUIRE(g_ws->TreeRedo());
          g_ws->RecalculateIfNeeded();
          CHECK(editor->GetValue() == wxS("a:1$"));
          CHECK(editor->GetHeight() == oneLine);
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
  wxInitAllImageHandlers(); // for the PNG on the clipboard
  g_cfg = new Configuration(g_dc);
  g_cfg->SetZoomFactor(1.0);
  auto *frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  g_ws = new Worksheet(frame, wxID_ANY, g_cfg, wxDefaultPosition, wxDefaultSize,
                       /*reactToEvents=*/false);
  g_cfg->SetWorkSheet(g_ws);

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
