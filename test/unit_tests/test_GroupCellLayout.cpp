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
  Regression tests for the GroupCell <-> EditorCell layout coupling.

  Historically the GroupCell repeatedly stopped growing when its input
  EditorCell gained a line (by pressing Enter or by word-wrapping) once the cell
  had been evaluated and thus carried a "(%i1)" prompt label. Two bugs caused
  this:

   1. GroupCell::RecalculateInput() only counted the height of the *first* cell
      on each line, so the taller EditorCell that follows the prompt label was
      ignored (the group kept the label's one-line height).
   2. EditorCell::Recalculate() updated its height without invalidating the
      cached list geometry (GetHeightList()), so an *incremental* recalculation
      (the keypress path, which does not go through ResetSize()) read a stale,
      too-small editor height.

  These tests exercise the real GroupCell/EditorCell/Worksheet/Configuration
  code (linked in via the wxmTestApp object library) so a future regression in
  either path fails the build.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/event.h>
#include <wx/frame.h>
#include <wx/log.h>

#include "Configuration.h"
#include "MathParser.h"
#include "worksheet/Worksheet.h"
#include "cells/CellIterators.h"
#include "cells/CellList.h"
#include "cells/GroupCell.h"
#include "cells/EditorCell.h"
#include "cells/MatrCell.h"
#include "cells/TextCell.h"

#include <cstdlib>
#include <vector>
#ifndef _WIN32
#endif

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
// The real recalculation pipeline needs the view services a Worksheet registers
// on its Configuration (CellPointers registry, recalculation requests), so we
// set up a genuine (off-screen, event-less) one once and let every scenario
// share it. Owned for the process lifetime.
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;
Worksheet *g_ws = nullptr;
} // namespace

// wxGTK routes font/DC work through GTK, which needs an X display. When run via
// ctest the headless wrapper provides one; when run directly we start our own.
// Builds a code GroupCell (prompt label + input EditorCell) holding "text" and
// lays it out, returning its total height.
static int CodeGroupHeight(const wxString &text) {
  GroupCell group(g_cfg, GC_TYPE_CODE, text);
  group.Recalculate();
  return group.GetHeight();
}

SCENARIO("A GroupCell's height tracks the number of lines in its input cell") {
  GIVEN("code GroupCells with one and with three input lines") {
    const int h1 = CodeGroupHeight(wxS("a:1$"));
    const int h3 = CodeGroupHeight(wxS("a:1$\nb:2$\nc:3$"));

    THEN("the three-line cell is clearly taller than the one-line cell") {
      // If RecalculateInput() ignored the editor (counting only the prompt
      // label) both would be one line tall and this would fail.
      REQUIRE(h3 > h1);
      REQUIRE(h3 >= 2 * h1);
    }
  }
}

SCENARIO("Adding a line to an already-laid-out input cell grows its GroupCell") {
  GIVEN("a laid-out one-line code GroupCell") {
    GroupCell group(g_cfg, GC_TYPE_CODE, wxS("a:1$"));
    group.Recalculate();
    const int hBefore = group.GetHeight();
    EditorCell *editor = group.GetEditable();
    REQUIRE(editor != nullptr);

    WHEN("the user presses Enter to add a line to the input") {
      // Reproduce the worksheet keypress path: a real Return key event makes
      // the editor dirty and inserts a newline...
      wxKeyEvent ev(wxEVT_CHAR);
      ev.m_keyCode = WXK_RETURN;
      ev.m_uniChar = WXK_RETURN;
      editor->ProcessEvent(ev);
      // ...then Worksheet::OnCharInActive() recalculates the editor and, on a
      // height change, notifies the group incrementally (no full ResetSize()).
      editor->Recalculate(g_cfg->GetDefaultFontSize());
      group.InputHeightChanged();

      THEN("the GroupCell has grown to contain the new line") {
        REQUIRE(group.GetHeight() > hBefore);
      }
    }
  }
}

SCENARIO("A GroupCell's editable is the EditorCell subclass matching its type") {
  // EditorCell::Create picks CodeEditorCell for code and TextEditorCell for
  // text/sectioning; the GroupCell ctor routes through it. (Type conversion
  // rebuilds the whole GroupCell via Worksheet::SetCellStyle, so it too gets the
  // right subclass; that path is exercised in test_TreeUndo.)
  THEN("code cells edit code and text/section cells edit prose") {
    GroupCell code(g_cfg, GC_TYPE_CODE, wxS("a:1$"));
    REQUIRE(code.GetEditable() != nullptr);
    REQUIRE(code.GetEditable()->IsCodeEditor());

    GroupCell text(g_cfg, GC_TYPE_TEXT, wxS("hi"));
    REQUIRE(text.GetEditable() != nullptr);
    REQUIRE_FALSE(text.GetEditable()->IsCodeEditor());

    GroupCell section(g_cfg, GC_TYPE_SECTION, wxS("hi"));
    REQUIRE(section.GetEditable() != nullptr);
    REQUIRE_FALSE(section.GetEditable()->IsCodeEditor());
  }
}

SCENARIO("Code cells auto-close brackets and %-prefix operators; prose does not") {
  // The input conveniences live in CodeEditorCell::PreprocessNewValue; prose
  // cells store the text verbatim.
  const bool savedMatch = g_cfg->GetMatchParens();
  const bool savedAns = g_cfg->GetInsertAns();
  g_cfg->SetMatchParens(true);
  g_cfg->SetInsertAns(true);

  GroupCell codeGroup(g_cfg, GC_TYPE_CODE, wxS(""));
  GroupCell textGroup(g_cfg, GC_TYPE_TEXT, wxS(""));
  EditorCell *code = codeGroup.GetEditable();
  EditorCell *text = textGroup.GetEditable();
  REQUIRE(code);
  REQUIRE(text);

  WHEN("a lone '(' is entered") {
    code->SetValue(wxS("("));
    text->SetValue(wxS("("));
    THEN("the code cell auto-closes it; the text cell keeps it literal") {
      CHECK(code->GetValue() == wxS("()"));
      // The caret belongs between the parens (a warnings-cleanup refactor once
      // turned this 1 into a 0, leaving the caret before the pair).
      CHECK(code->CursorPosition() == 1);
      CHECK(text->GetValue() == wxS("("));
    }
  }
  WHEN("a lone continuation operator '*' is entered") {
    code->SetValue(wxS("*"));
    text->SetValue(wxS("*"));
    THEN("the code cell %-prefixes it; the text cell keeps it literal") {
      CHECK(code->GetValue() == wxS("%*"));
      CHECK(text->GetValue() == wxS("*"));
    }
  }

  g_cfg->SetMatchParens(savedMatch);
  g_cfg->SetInsertAns(savedAns);
}

SCENARIO("Code and prose cells serialize to RTF via their own override") {
  // ToRTF() used to be one EditorCell::switch(m_type); the split moved the
  // code case into CodeEditorCell::ToRTF() (styled-run dispatch) and left the
  // heading/text styles in the base. Pin that both sides still produce the
  // shapes the RTF exporter/importer expect.
  GroupCell codeGroup(g_cfg, GC_TYPE_CODE, wxS("1+1"));
  GroupCell titleGroup(g_cfg, GC_TYPE_TITLE, wxS("Title"));
  EditorCell *code = codeGroup.GetEditable();
  EditorCell *title = titleGroup.GetEditable();
  REQUIRE(code);
  REQUIRE(title);
  // ToRTF() serializes m_styledText, which StyleText() (normally run as part
  // of layout) derives from the raw text.
  code->StyleText();

  THEN("code goes through the styled-run path (starts with a space, ends "
       "with the default color code)") {
    wxString rtf = code->ToRTF();
    CHECK(rtf.StartsWith(wxS(" ")));
    CHECK(rtf.Contains(wxS("1")));
    CHECK(rtf.Contains(wxS("+")));
  }
  THEN("a title cell uses the heading style keyword, not the code path") {
    wxString rtf = title->ToRTF();
    CHECK(rtf.Contains(wxS("\\s16")));
    CHECK(rtf.Contains(wxS("Title")));
  }
}

SCENARIO("Incremental search extends the current match in place") {
  // When a forward search already highlights a match and the user types another
  // character that the SAME match still satisfies, the highlight must just grow
  // by that character -- it must not skip ahead to the next match. The text has
  // two "foob" occurrences so a regression (advancing past the current match)
  // is observable as a jump to the second one.
  GIVEN("an active editor whose text contains two 'foob' matches") {
    // The first match starts at index 3 (not 0) so the regression -- advancing
    // one char past the current match -- is observable: the buggy code skipped
    // to the second "foob" at index 10.
    GroupCell group(g_cfg, GC_TYPE_CODE, wxS("ab foobar foobat"));
    EditorCell *editor = group.GetEditable();
    REQUIRE(editor != nullptr);
    g_ws->SetActiveCell(editor);
    // Anchor the search at the top of the cell, as Worksheet::FindIncremental
    // does (it moves the caret back to where the search started before each
    // incremental lookup).
    editor->SetSelection(0, 0);

    WHEN("'foo' is searched and then extended to 'foob'") {
      REQUIRE(editor->FindNext(wxS("foo"), /*down=*/true, /*ignoreCase=*/false));
      REQUIRE(editor->SelectionLeft() == 3);
      REQUIRE(editor->GetSelectionString() == wxS("foo"));

      const bool found =
        editor->FindNext(wxS("foob"), /*down=*/true, /*ignoreCase=*/false);

      THEN("the first match is extended, not skipped to the second one") {
        REQUIRE(found);
        REQUIRE(editor->SelectionLeft() == 3);
        REQUIRE(editor->GetSelectionString() == wxS("foob"));
      }
    }
  }
}

SCENARIO("Growing a cell pushes the cell below it further down") {
  // The visible symptom of the GroupCell-grow bug was that, when a cell gained a
  // line, the cells below it did not move down and ended up overlapping. Build
  // two stacked code cells and check that growing the first one repositions the
  // second.
  auto cell1 = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("a:1$"));
  GroupCell *c1 = cell1.get();
  GroupCell *c2 = nullptr;
  {
    auto cell2 = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("b:2$"));
    c2 = cell2.get();
    CellList::AppendCell(c1, std::move(cell2)); // link c1 -> c2 (c1 owns c2)
  }

  GIVEN("two stacked, laid-out code cells") {
    c1->RecalculateList(g_cfg->GetDefaultFontSize());
    c1->UpdateYPositionList();
    const int c2yBefore = c2->GetCurrentPoint().y;
    REQUIRE(c2yBefore > c1->GetCurrentPoint().y); // c2 sits below c1

    WHEN("the first cell's input gains a line") {
      EditorCell *editor = c1->GetEditable();
      REQUIRE(editor != nullptr);
      editor->SetSelection(0, 0);
      wxKeyEvent ev(wxEVT_CHAR);
      ev.m_keyCode = WXK_RETURN;
      ev.m_uniChar = WXK_RETURN;
      editor->ProcessEvent(ev);
      editor->Recalculate(g_cfg->GetDefaultFontSize());
      c1->InputHeightChanged();

      THEN("the second cell has moved further down (no overlap)") {
        REQUIRE(c2->GetCurrentPoint().y > c2yBefore);
      }
    }
  }
}

// Builds a 2x3 matrix whose columns have deliberately different content widths,
// owned by "group", ready to be laid out. The row/column asymmetry means a
// row/column transposition in the width computation would change the result.
static std::unique_ptr<MatrCell> MakeMatrix(GroupCell *group) {
  auto m = std::make_unique<MatrCell>(group, g_cfg);
  const wxString texts[2][3] = {
    { wxS("1"), wxS("wwwwwwwwwwww"), wxS("xx") },
    { wxS("2"), wxS("y"),           wxS("zz") },
  };
  for (int row = 0; row < 2; row++) {
    m->NewRow();
    for (int col = 0; col < 3; col++) {
      m->NewColumn();
      m->AddNewCell(
        std::make_unique<TextCell>(group, g_cfg, texts[row][col], TS_VARIABLE));
    }
  }
  m->SetDimension();
  return m;
}

SCENARIO("A matrix whose layout the deadline cancels is recomputed afterwards") {
  // Regression test for the matrix-column-width bug: when the per-group layout
  // deadline fired in the middle of MatrCell::Recalculate(), the base
  // Cell::Recalculate() had already marked the cell's size valid, so
  // NeedsRecalculation() returned false and the matrix stayed frozen with stale
  // (too-narrow or too-wide) column widths on every later pass. The fix
  // invalidates the width on the cancel early-return so the next, deadline-free
  // pass recomputes it.
  GroupCell owner(g_cfg, GC_TYPE_CODE);
  const AFontSize fs = g_cfg->GetDefaultFontSize();

  // Reference: the correct width from an uninterrupted layout.
  g_cfg->ClearLayoutCancelled();
  auto reference = MakeMatrix(&owner);
  reference->Recalculate(fs);
  const int fullWidth = reference->GetWidth();
  REQUIRE(fullWidth > 0);

  GIVEN("a fresh matrix laid out while the layout deadline has already expired") {
    auto matrix = MakeMatrix(&owner);
    g_cfg->SetLayoutDeadline(0); // deadline == now, so the layout is cancelled
    REQUIRE(g_cfg->IsLayoutCancelled());
    matrix->Recalculate(fs); // enters the body, hits the cancel early-return

    THEN("it is left flagged as still needing a recalculation") {
      REQUIRE(matrix->NeedsRecalculation(fs));
    }

    WHEN("a later, deadline-free pass lays it out again") {
      g_cfg->ClearLayoutCancelled();
      matrix->Recalculate(fs);

      THEN("the column widths are restored to the correct full width") {
        REQUIRE_FALSE(matrix->NeedsRecalculation(fs));
        REQUIRE(matrix->GetWidth() == fullWidth);
      }
    }
  }
  g_cfg->ClearLayoutCancelled(); // don't leak the cancelled state to other tests
}

// Builds a code GroupCell whose OUTPUT is one long horizontal line of many small
// cells -- wide enough to exceed the ~150 px minimum line width that
// Cell::BreakLines_List() never goes below, so narrowing the canvas must wrap it
// onto more display lines.
static std::unique_ptr<GroupCell> MakeGroupWithWideOutput() {
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE);
  for (int i = 0; i < 40; i++)
    group->AppendOutput(
      std::make_unique<TextCell>(group.get(), g_cfg, wxS("wwww"), TS_VARIABLE));
  return group;
}

// Counts output cells that begin a new display line (a forced or a soft break).
static int CountOutputLineBreaks(GroupCell *group) {
  int breaks = 0;
  for (Cell *c = group->GetLabel(); c != nullptr; c = c->GetNext())
    if (c->BreakLineHere())
      breaks++;
  return breaks;
}

SCENARIO("A wide output line wraps onto more display lines when the canvas is narrow") {
  // Regression guard for the line-wrapping pass (Cell::BreakLines_List, driven by
  // GroupCell::RecalculateOutput). Line wrapping keys off m_configuration's canvas
  // width, floored at ~150 px. The head output cell is always force-broken (it
  // starts line 0), so a line that fits shows exactly one break and wrapping adds
  // more. Two fresh, identical groups are laid out at a wide and a narrow canvas
  // so no cached geometry has to be invalidated between them.
  const wxSize savedCanvas = g_cfg->GetCanvasSize();

  GIVEN("the same wide output laid out at a wide and at a narrow canvas") {
    g_cfg->SetCanvasSize(wxSize(6000, 3000));
    auto wide = MakeGroupWithWideOutput();
    wide->Recalculate();
    const int breaksWide = CountOutputLineBreaks(wide.get());
    const int heightWide = wide->GetHeight();

    g_cfg->SetCanvasSize(wxSize(1, 3000)); // floored to ~150 px in BreakLines_List
    auto narrow = MakeGroupWithWideOutput();
    narrow->Recalculate();
    const int breaksNarrow = CountOutputLineBreaks(narrow.get());
    const int heightNarrow = narrow->GetHeight();

    THEN("the narrow canvas produces more line breaks and a taller cell") {
      REQUIRE(breaksWide == 1);            // just the forced first-line start
      REQUIRE(breaksNarrow > breaksWide);  // additional soft wraps
      REQUIRE(heightNarrow > heightWide);
    }
  }
  g_cfg->SetCanvasSize(savedCanvas);
}

SCENARIO("An output line is broken only where its next cell doesn't fit") {
  // A line is as wide as it is drawn: its first cell's indentation plus its
  // cells' widths. Until 2026-12 the line breaker added the indentation of the
  // cell after a line break as well, so every line was broken a label
  // column's width (about 60 pixels) before the window's border.
  const wxSize savedCanvas = g_cfg->GetCanvasSize();
  g_cfg->SetCanvasSize(wxSize(600, 3000));
  auto group = MakeGroupWithWideOutput();
  group->Recalculate();
  // The room Cell::BreakLines_List() gives a line: it leaves 5 pixels between
  // the text and the window's border.
  const wxCoord room = 600 - g_cfg->GetIndent() - g_cfg->Scale_Px(5);
  std::vector<wxCoord> lineWidths;
  std::vector<wxCoord> firstCellWidths;
  for (const Cell &cell : OnDrawList(group->GetLabel())) {
    if (lineWidths.empty() || cell.BreakLineHere()) {
      lineWidths.push_back(cell.GetLineIndent());
      firstCellWidths.push_back(cell.GetWidth());
    }
    lineWidths.back() += cell.GetWidth();
  }
  CHECK(lineWidths.size() > 2);
  for (std::size_t i = 0; i < lineWidths.size(); i++) {
    INFO("line " << i << ": " << lineWidths[i] << " of " << room << " pixels");
    CHECK(lineWidths[i] < room);
    if (i + 1 < lineWidths.size())
      CHECK(lineWidths[i] + firstCellWidths[i + 1] >= room);
  }
  g_cfg->SetCanvasSize(savedCanvas);
}

SCENARIO("A long number broken into lines keeps its group's height") {
  // LongNumberCell::BreakUp() runs while its group is being laid out. It
  // used to link the digit groups it makes with CellList::AppendCell(),
  // which resets the size of the whole group -- and the group then ended its
  // layout with a height of 0 that nothing ever recomputed: the cell vanished
  // from the worksheet.
  const wxSize savedCanvas = g_cfg->GetCanvasSize();
  const bool savedShowAll = g_cfg->ShowAllDigits();
  const bool savedLineBreaks = g_cfg->LineBreaksInLongNums();
  g_cfg->SetCanvasSize(wxSize(300, 3000));
  g_cfg->ShowAllDigits(true);
  g_cfg->LineBreaksInLongNums(true);

  GIVEN("a code cell whose output is a number too long for one line") {
    wxString digits;
    for (int i = 0; i < 40; i++)
      digits += wxS("1234567890");
    auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("n;"));
    MathParser parser(g_cfg);
    parser.SetGroup(group.get());
    group->AppendOutput(parser.ParseLine(
      wxS("<mth><lbl altCopy=\"%o1\">(%o1) </lbl><n>") + digits + wxS("</n></mth>")));
    WHEN("it is laid out") {
      group->Recalculate();
      THEN("the number is broken into lines, and the group is as tall as they are") {
        int lines = 0;
        for (const Cell &cell : OnDrawList(group->GetOutput()))
          if (cell.BreakLineHere())
            lines++;
        CHECK(lines > 3);
        CHECK(group->GetHeight() > group->GetOutputRect().GetHeight());
        CHECK(group->GetOutputRect().GetHeight() > 0);
      }
    }
  }
  g_cfg->SetCanvasSize(savedCanvas);
  g_cfg->ShowAllDigits(savedShowAll);
  g_cfg->LineBreaksInLongNums(savedLineBreaks);
}

SCENARIO("A time-sliced recalculation resumes instead of stalling after a slice") {
  // The idle handler drains the layout in <=50 ms slices, yielding between them.
  // When a slice ran out of time the walk used to break out to a shared tail
  // that cleared the resume marker "because the whole range was walked" - which
  // was false after an early break, so every cell past the first slice was left
  // permanently un-recalculated. Force a yield after *every* cell (a negative
  // time budget) and check the whole worksheet is still recalculated across the
  // resuming calls.
  GIVEN("three code cells all marked as needing recalculation") {
    g_ws->ClearDocument();
    const wxSize savedCanvas = g_cfg->GetCanvasSize();
    g_cfg->SetCanvasSize(wxSize(1000, 800));

    GroupCell *A = g_ws->InsertGroupCells(
      std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("a:1$")), nullptr);
    GroupCell *B = g_ws->InsertGroupCells(
      std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("b:2$")), A);
    GroupCell *C = g_ws->InsertGroupCells(
      std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("c:3$")), B);
    REQUIRE(A);
    REQUIRE(B);
    REQUIRE(C);

    A->MarkNeedsRecalculate();
    B->MarkNeedsRecalculate();
    C->MarkNeedsRecalculate();
    g_ws->RequestRecalculation(A);

    WHEN("the time-sliced pass is driven one cell per slice") {
      int ticks = 0;
      while (g_ws->RecalculateIfNeeded(/*timeout=*/true, /*timeSliceMs=*/-1) &&
             ++ticks < 100)
        ;

      THEN("every cell was reached, not just the one in the first slice") {
        // With the resume-point bug only A would have been recalculated; B and C
        // would still be dirty.
        REQUIRE_FALSE(A->NeedsRecalculation());
        REQUIRE_FALSE(B->NeedsRecalculation());
        REQUIRE_FALSE(C->NeedsRecalculation());
        // And it genuinely took several resuming slices to get there (the bug
        // stalled after the first).
        REQUIRE(ticks >= 3);
      }
    }

    g_cfg->SetCanvasSize(savedCanvas);
    g_ws->ClearDocument();
  }
}

namespace {
//! A list of output lines, each a number, one per line
std::unique_ptr<Cell> OutputLines(GroupCell *group, int first, int count) {
  CellListBuilder<Cell> lines;
  for (int i = first; i < first + count; i++) {
    auto line = std::make_unique<TextCell>(group, g_cfg,
                                           wxString::Format(wxS("%i"), i),
                                           TS_NUMBER);
    line->ForceBreakLine(true);
    lines.Append(std::move(line));
  }
  return lines.TakeHead();
}

//! The height a group gets if all its output is laid out from scratch
int HeightLaidOutAtOnce(int lines) {
  GroupCell group(g_cfg, GC_TYPE_CODE, wxS("disp(i)$"));
  group.AppendOutput(OutputLines(&group, 1, lines));
  group.Recalculate();
  return group.GetHeight();
}
} // namespace

SCENARIO("Output appended line by line is laid out as if it came at once (GH #2594)") {
  // Each of these appends used to lay out, and re-measure, the whole output
  // so far. Now an append only touches the end of the output, and a batch
  // lays out once at its end -- which only works if every shortcut still ends
  // up at the layout a fresh pass computes.
  GIVEN("a code cell in the worksheet that receives output") {
    g_ws->ClearDocument();
    GroupCell *group = g_ws->InsertGroupCells(
      std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("disp(i)$")), nullptr);
    REQUIRE(group);
    group->Recalculate();
    // Routes InsertLine() to this cell, as nothing is being evaluated
    Worksheet::AsyncOutputTarget target(g_ws, group);

    WHEN("200 lines arrive one by one, outside a batch") {
      for (int i = 1; i <= 200; i++)
        g_ws->InsertLine(OutputLines(group, i, 1), true);
      THEN("the cell is as tall as if they had come at once") {
        REQUIRE(group->GetHeight() == HeightLaidOutAtOnce(200));
      }
    }
    WHEN("200 lines arrive within a batch") {
      {
        Worksheet::OutputBatch batch(g_ws);
        for (int i = 1; i <= 200; i++)
          g_ws->InsertLine(OutputLines(group, i, 1), true);
      }
      THEN("the cell is as tall as if they had come at once") {
        REQUIRE(group->GetHeight() == HeightLaidOutAtOnce(200));
      }
      AND_WHEN("another batch appends to the laid-out output") {
        {
          Worksheet::OutputBatch batch(g_ws);
          for (int i = 201; i <= 300; i++)
            g_ws->InsertLine(OutputLines(group, i, 1), true);
        }
        THEN("that is laid out right, too") {
          REQUIRE(group->GetHeight() == HeightLaidOutAtOnce(300));
        }
      }
    }
    WHEN("a batch ends after its cell has been deleted") {
      {
        Worksheet::OutputBatch batch(g_ws);
        g_ws->InsertLine(OutputLines(group, 1, 1), true);
        g_ws->ClearDocument();
      }
      THEN("nothing happens") { SUCCEED(); }
    }
    g_ws->ClearDocument();
  }
}

SCENARIO("A cell that grows updates the width of the line it is on") {
  // The list caches of the cells before a changed one are only invalidated
  // back to the start of its line now (Cell::InvalidateListCache()), as no
  // cached value reaches past the end of a line any more (GH #2594). The
  // cells before it on the same line must still see the change.
  GIVEN("a laid-out output of two lines, the second made of three cells") {
    // Wide enough that no line needs to be broken
    const wxSize savedCanvas = g_cfg->GetCanvasSize();
    g_cfg->SetCanvasSize(wxSize(1000, 800));
    GroupCell group(g_cfg, GC_TYPE_CODE, wxS("disp(i)$"));
    auto output = OutputLines(&group, 1, 2);
    auto *secondLine = output->GetNext();
    CellList::SetNext(secondLine,
                      std::make_unique<TextCell>(&group, g_cfg, wxS("y"), TS_VARIABLE));
    CellList::SetNext(secondLine->GetNext(),
                      std::make_unique<TextCell>(&group, g_cfg, wxS("x"), TS_VARIABLE));
    auto *lastCell = dynamic_cast<TextCell *>(secondLine->GetNext()->GetNext());
    REQUIRE(lastCell);
    group.AppendOutput(std::move(output));
    group.Recalculate();
    const int lineWidthBefore = secondLine->GetLineWidth();
    const int groupWidthBefore = group.GetWidth();
    WHEN("the line's last cell gets longer") {
      // Still short enough not to be moved to a line of its own
      lastCell->SetValue(wxS("xxxxxxxxxxxxxxxxxxxxxxxx"));
      group.Recalculate();
      THEN("the line is wider") {
        REQUIRE(secondLine->GetLineWidth() > lineWidthBefore);
      }
      THEN("so is the cell") { REQUIRE(group.GetWidth() > groupWidthBefore); }
    }
    g_cfg->SetCanvasSize(savedCanvas);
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
  auto *frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  g_ws = new Worksheet(frame, wxID_ANY, g_cfg, wxDefaultPosition,
                       wxDefaultSize, /*reactToEvents=*/false);
  g_cfg->SetWorkSheet(g_ws);

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
