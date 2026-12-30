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
  GH #794: a middle-click pastes the primary selection, not the Ctrl+C clipboard.

  X11 has two clipboards: the ordinary one (Ctrl+C / Ctrl+V) and the primary
  selection, which holds whatever was last selected and is pasted by a
  middle-click. Worksheet::OnMouseMiddleUp() switched wxTheClipboard to the
  primary selection, but Worksheet::PasteFromClipboard() then handed the paste
  to EditorCell::PasteFromClipboard() without saying which clipboard it was
  for - and that function's default switched back to the ordinary clipboard.
  So a middle-click into a cell pasted the Ctrl+C contents, while a
  middle-click between cells (which never reaches the cell) worked. Anyone
  testing with both clipboards holding the same text could not see it.

  GH #2474: copied cells keep their text formatting, which only the XML
  flavour carries, when they are pasted.

  And copying out of a cell without a selection leaves the clipboard alone.

  While Maxima asks a question, what is typed, pasted or dropped where the
  answer goes answers it (Worksheet::OpenHCaret() hands it to
  Worksheet::OpenQuestionCaret()). Until 2026-12 that dropped the text once the
  answer field existed, which it does from the moment Maxima asks; and an image
  pasted there, which is no answer, crashed wxMaxima once a click elsewhere had
  stopped the worksheet from following the evaluation.

  This test uses the real clipboard, so it needs a display (CI runs it under
  xvfb). Windows and macOS have no primary selection, so there only the
  ordinary paste is checked. wxWidgets can't be asked whether there is one:
  on MSW UsePrimarySelection(true) is accepted, IsUsingPrimarySelection()
  answers true, and the clipboard then silently stays empty. An earlier
  version of this test asked it anyway and turned the minGW job red; it now
  goes by Worksheet::HasPrimarySelection().
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/clipbrd.h>
#include <wx/dataobj.h>
#include <wx/dcmemory.h>
#include <wx/frame.h>
#include <wx/image.h>
#include <wx/log.h>

#include "Configuration.h"
#include "worksheet/Worksheet.h"
#include "cells/EditorCell.h"
#include "cells/GroupCell.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;
Worksheet *g_ws = nullptr;
wxFrame *g_frame = nullptr;

const wxString primaryText(wxS("FROM_PRIMARY"));
const wxString clipboardText(wxS("FROM_CLIPBOARD"));

//! Puts text on the primary selection (primary = true) or the ordinary clipboard
void SetClipboardText(bool primary, const wxString &text) {
  wxTheClipboard->UsePrimarySelection(primary);
  REQUIRE(wxTheClipboard->Open());
  wxTheClipboard->SetData(new wxTextDataObject(text));
  wxTheClipboard->Close();
  wxTheClipboard->UsePrimarySelection(false);
}

//! The text on the ordinary clipboard
wxString ClipboardText() {
  wxString text;
  if (wxTheClipboard->Open()) {
    wxTextDataObject data;
    if (wxTheClipboard->GetData(data))
      text = data.GetText();
    wxTheClipboard->Close();
  }
  return text;
}

//! A one-cell document whose editor is active, with the cursor after "abc"
EditorCell *ActiveCodeCell() {
  g_ws->ClearDocument();
  GroupCell *group = g_ws->InsertGroupCells(
    std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("abc")), nullptr);
  g_ws->RecalculateIfNeeded();
  EditorCell *editor = group->GetEditable();
  g_ws->SetActiveCell(editor);
  editor->CaretToEnd();
  return editor;
}

//! Puts different text on the two clipboards (only the ordinary one if that is all there is)
void FillBothClipboards() {
  if (Worksheet::HasPrimarySelection())
    SetClipboardText(true, primaryText);
  SetClipboardText(false, clipboardText);
}

//! Puts an image, and nothing else, on the ordinary clipboard, as a screenshot tool does
void SetClipboardImage() {
  wxImage image(8, 8);
  image.SetRGB(wxRect(0, 0, 8, 8), 200, 30, 30);
  REQUIRE(wxTheClipboard->Open());
  wxTheClipboard->SetData(new wxBitmapDataObject(wxBitmap(image)));
  wxTheClipboard->Close();
}

//! How many cells a group's output holds, its label slot included
int OutputCellCount(const GroupCell *group) {
  int count = 0;
  for (const Cell *cell = group->GetLabel(); cell; cell = cell->GetNext())
    count++;
  return count;
}

/*! Three code cells, Maxima asking a question in the first, and the cursor where typing answers it

  The answer field exists, as it does from the moment Maxima asks. Then the
  user has clicked between the second and the third cell, which -- a click
  elsewhere -- stops the worksheet from following the evaluation, so the
  answer field hasn't the cursor any more. Worksheet::OpenHCaret() still sends
  what is typed there to the question.

  \return the cell that asks.
*/
GroupCell *QuestionAndCursorWhereTypingAnswers() {
  g_ws->ClearDocument();
  GroupCell *asking = g_ws->InsertGroupCells(
    std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("asksign(x);")), nullptr);
  GroupCell *second = g_ws->InsertGroupCells(
    std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("b;")), asking);
  g_ws->InsertGroupCells(
    std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("c;")), second);
  g_ws->RecalculateIfNeeded();
  g_ws->SetWorkingGroup(asking);
  g_ws->QuestionPending(true);
  // What the question's arrival does
  g_ws->OpenQuestionCaret();
  REQUIRE(g_ws->GetDocumentCellPointers().GetAnswerCell() != nullptr);
  // The click
  g_ws->SetHCaret(second);
  g_ws->ScrolledAwayFromEvaluation(true);
  REQUIRE_FALSE(g_ws->FollowEvaluation());
  REQUIRE(g_ws->GetActiveCell() == nullptr);
  return asking;
}

//! Maxima got its answer: nothing of the question may leak into the next scenario
void EndQuestion() {
  g_ws->QuestionPending(false);
  g_ws->SetWorkingGroup(nullptr);
  g_ws->FollowEvaluation(true);
  g_ws->ClearDocument();
}
} // namespace

// The same condition as Worksheet::HasPrimarySelection()
#if defined(__UNIX__) && !defined(__APPLE__)
SCENARIO("Pasting the primary selection into a cell inserts the primary selection") {
  GIVEN("an active cell and different text on the two clipboards") {
    EditorCell *editor = ActiveCodeCell();
    FillBothClipboards();
    WHEN("the primary selection is pasted, as on a middle-click") {
      g_ws->PasteFromClipboard(true);
      THEN("the cell got the primary selection, not the Ctrl+C clipboard") {
        REQUIRE(editor->GetValue() == wxS("abc") + primaryText);
      }
      THEN("the clipboard is switched back to the ordinary one") {
        REQUIRE_FALSE(wxTheClipboard->IsUsingPrimarySelection());
      }
    }
  }
}
#endif

SCENARIO("An ordinary paste into a cell still inserts the Ctrl+C clipboard") {
  GIVEN("an active cell and different text on the two clipboards") {
    EditorCell *editor = ActiveCodeCell();
    FillBothClipboards();
    WHEN("the ordinary clipboard is pasted, as on Ctrl+V") {
      g_ws->PasteFromClipboard();
      THEN("the cell got the Ctrl+C clipboard") {
        REQUIRE(editor->GetValue() == wxS("abc") + clipboardText);
      }
    }
  }
}

#if defined(__UNIX__) && !defined(__APPLE__)
SCENARIO("Pasting the primary selection at the h-caret opens a cell with it") {
  GIVEN("a document with the h-caret below its only cell") {
    g_ws->ClearDocument();
    GroupCell *group = g_ws->InsertGroupCells(
      std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("abc")), nullptr);
    g_ws->RecalculateIfNeeded();
    g_ws->SetHCaret(group);
    FillBothClipboards();
    WHEN("the primary selection is pasted") {
      g_ws->PasteFromClipboard(true);
      THEN("a new cell holds the primary selection") {
        REQUIRE(group->GetNext() != nullptr);
        REQUIRE(group->GetNext()->GetEditable()->GetValue() == primaryText);
      }
    }
  }
}
#endif

SCENARIO("A paste into a cell scrolled out of view brings it back into view") {
  // GH #2478: in a long document the cell with the cursor may be scrolled
  // away. Typing scrolls back to it; a paste didn't, so the text landed out
  // of sight and the user pasted again where they wanted it.
  GIVEN("a long document, scrolled to its top, with the cursor in its last cell") {
    g_ws->ClearDocument();
    GroupCell *last = nullptr;
    for (int i = 0; i < 80; i++)
      last = g_ws->InsertGroupCells(
        std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE,
                                    wxString::Format(wxS("a%i: %i;"), i, i)),
        last);
    g_ws->RecalculateIfNeeded();
    g_ws->AdjustSize();
    EditorCell *editor = last->GetEditable();
    g_ws->SetActiveCell(editor);
    editor->CaretToEnd();
    // Whatever the activation itself asked for is done before the document
    // is scrolled away from the cursor, as with the mouse wheel.
    g_ws->ScrollToCaretIfNeeded();
    g_ws->Scroll(0, 0);
    REQUIRE(g_ws->GetViewStart().y == 0);
    SetClipboardText(false, clipboardText);
    WHEN("the clipboard is pasted") {
      g_ws->PasteFromClipboard();
      THEN("the text went into the cell with the cursor") {
        REQUIRE(editor->GetValue().EndsWith(clipboardText));
      }
      THEN("the worksheet scrolls to the cursor") {
        REQUIRE(g_ws->ScrollToCaretIfNeeded());
        REQUIRE(g_ws->GetViewStart().y > 0);
      }
    }
  }
}

SCENARIO("Copying out of a cell copies its selection, and nothing without one") {
  // Ctrl+Insert copies without asking whether there is anything to copy. With
  // the cursor at the start of a cell and nothing selected, that replaced
  // what the clipboard held with the cell's first character.
  GIVEN("an active cell holding \"abc\", and text on the clipboard") {
    EditorCell *editor = ActiveCodeCell();
    SetClipboardText(false, clipboardText);
    WHEN("nothing is selected and the cursor is at the cell's start") {
      editor->CaretToStart();
      REQUIRE_FALSE(editor->SelectionActive());
      THEN("nothing is copied, and the clipboard keeps its text") {
        CHECK_FALSE(g_ws->Copy());
        CHECK(ClipboardText() == clipboardText);
      }
    }
    WHEN("nothing is selected and the cursor is at the cell's end") {
      THEN("nothing is copied, and the clipboard keeps its text") {
        CHECK_FALSE(g_ws->Copy());
        CHECK(ClipboardText() == clipboardText);
      }
    }
    WHEN("the first two characters are selected") {
      editor->SetSelection(0, 2);
      THEN("exactly they are copied") {
        CHECK(g_ws->Copy());
        CHECK(ClipboardText() == wxS("ab"));
      }
    }
    WHEN("the last character is selected backwards") {
      editor->SetSelection(3, 2);
      THEN("exactly it is copied") {
        CHECK(g_ws->Copy());
        CHECK(ClipboardText() == wxS("c"));
      }
    }
  }
}

SCENARIO("Typing or pasting where the answer to a question goes answers it") {
  GIVEN("the cursor where typing answers a pending question") {
    QuestionAndCursorWhereTypingAnswers();
    EditorCell *answer = g_ws->GetDocumentCellPointers().GetAnswerCell();
    WHEN("a key is typed there") {
      // What a key does while no cell has the cursor
      g_ws->OpenHCaret(wxS("x"));
      THEN("the answer field holds it, and has the cursor for the next key") {
        CHECK(answer->GetValue() == wxS("x"));
        CHECK(g_ws->GetActiveCell() == answer);
      }
    }
    WHEN("text is pasted there") {
      SetClipboardText(false, clipboardText);
      g_ws->PasteFromClipboard();
      THEN("the answer field holds it, and has the cursor") {
        CHECK(answer->GetValue() == clipboardText);
        CHECK(g_ws->GetActiveCell() == answer);
      }
    }
    WHEN("a sidebar's symbol button is clicked") {
      g_ws->InsertSymbol(wxS("\u03B1"));
      THEN("the answer field holds the symbol, and has the cursor") {
        CHECK(answer->GetValue() == wxS("\u03B1"));
        CHECK(g_ws->GetActiveCell() == answer);
      }
    }
    EndQuestion();
  }
}

SCENARIO("A file name dropped onto the answer to a question goes into it") {
  GIVEN("Maxima asking a question, and part of an answer typed") {
    QuestionAndCursorWhereTypingAnswers();
    EditorCell *answer = g_ws->GetDocumentCellPointers().GetAnswerCell();
    g_ws->FollowEvaluation(true);
    g_ws->OpenQuestionCaret();
    REQUIRE(g_ws->GetActiveCell() == answer);
    answer->InsertText(wxS("\"p"));
    WHEN("a file name is dropped onto it") {
      g_ws->InsertText(wxS("os.txt\""));
      THEN("the answer holds both") {
        CHECK(answer->GetValue() == wxS("\"pos.txt\""));
      }
    }
    EndQuestion();
  }
}

SCENARIO("An image pasted while Maxima asks a question gets a cell of its own") {
  // An image is no answer.
  GIVEN("the cursor where typing answers a pending question") {
    GroupCell *asking = QuestionAndCursorWhereTypingAnswers();
    GroupCell *second = asking->GetNext();
    const int outputCells = OutputCellCount(asking);
    SetClipboardImage();
    WHEN("an image is pasted there") {
      g_ws->PasteFromClipboard();
      THEN("it is in a new image cell below the cursor") {
        GroupCell *pasted = second->GetNext();
        REQUIRE(pasted != nullptr);
        CHECK(pasted->GetGroupType() == GC_TYPE_IMAGE);
        // A group's first output cell is in its label slot.
        REQUIRE(pasted->GetLabel() != nullptr);
        CHECK(pasted->GetLabel()->GetType() == MC_TYPE_IMAGE);
      }
      THEN("the asking cell's output didn't grow") {
        CHECK(OutputCellCount(asking) == outputCells);
      }
    }
    EndQuestion();
  }
  GIVEN("a pending question whose answer field has the cursor") {
    GroupCell *asking = QuestionAndCursorWhereTypingAnswers();
    g_ws->FollowEvaluation(true);
    g_ws->OpenQuestionCaret();
    REQUIRE(g_ws->GetActiveCell() == g_ws->GetDocumentCellPointers().GetAnswerCell());
    const int outputCells = OutputCellCount(asking);
    SetClipboardImage();
    WHEN("an image is pasted") {
      g_ws->PasteFromClipboard();
      THEN("it is in a new image cell below the asking cell") {
        GroupCell *pasted = asking->GetNext();
        REQUIRE(pasted != nullptr);
        CHECK(pasted->GetGroupType() == GC_TYPE_IMAGE);
      }
      THEN("the asking cell's output didn't grow") {
        CHECK(OutputCellCount(asking) == outputCells);
      }
    }
    EndQuestion();
  }
}

SCENARIO("An empty worksheet without a cursor still gets a cell for what is pasted") {
  GIVEN("an empty worksheet whose between-cells cursor is off") {
    g_ws->ClearDocument();
    g_ws->DeactivateHCaret();
    WHEN("an image is pasted") {
      SetClipboardImage();
      g_ws->PasteFromClipboard();
      THEN("it is in the worksheet's only cell") {
        GroupCell *pasted = g_ws->GetTree();
        REQUIRE(pasted != nullptr);
        CHECK(pasted->GetGroupType() == GC_TYPE_IMAGE);
        CHECK(pasted->GetNext() == nullptr);
      }
    }
    WHEN("a key is typed") {
      g_ws->OpenHCaret(wxS("x"));
      THEN("a cell holds it") {
        GroupCell *typed = g_ws->GetTree();
        REQUIRE(typed != nullptr);
        CHECK(typed->GetEditable()->GetValue() == wxS("x"));
      }
    }
    g_ws->ClearDocument();
  }
}

SCENARIO("Copied cells keep their text formatting when pasted (GH #2474)") {
  // The .wxm on the clipboard has no notion of bold or italic; the XML
  // flavour next to it does, and a paste prefers it.
  GIVEN("a text cell with a bold word, copied as a whole cell") {
    g_ws->ClearDocument();
    const wxString text = wxS("bold and plain");
    auto cell = std::make_unique<GroupCell>(g_cfg, GC_TYPE_TEXT, text);
    TextFormat::Formats formats(text.length(), TextFormat::None);
    for (size_t i = 0; i < 4; i++)
      formats[i] = TextFormat::Bold;
    cell->GetEditable()->SetFormats(formats);
    GroupCell *group = g_ws->InsertGroupCells(std::move(cell), nullptr);
    g_ws->RecalculateIfNeeded();
    g_ws->SetSelection(group, group);
    REQUIRE(g_ws->CopyCells());
    g_ws->ClearSelection();
    WHEN("it is pasted below itself") {
      g_ws->SetHCaret(group);
      g_ws->PasteFromClipboard();
      THEN("the pasted cell is bold where the original was") {
        GroupCell *pasted = group->GetNext();
        REQUIRE(pasted != nullptr);
        REQUIRE(pasted->GetEditable()->GetValue() == text);
        REQUIRE(pasted->GetEditable()->GetFormats() == formats);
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
  // Copied cells offer a bitmap, which GTK converts to PNG when it hands the
  // clipboard over on exit.
  wxInitAllImageHandlers();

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
