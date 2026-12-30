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
  The completion popup (AutocompletePopup) ends itself from inside the key or
  click handler that finished the completion.

  Until 2026-12 it destroyed itself in UpdateResults(), which runs nested
  inside those handlers: choosing a directory (Enter or a click) descends into
  it, and if the directory held a single file, or nothing, that finished the
  completion right there - after which the handler that had descended went on
  using the deleted popup. AddressSanitizer reports that use after free; a
  build without it passes this test on that code, too. Creating the popup could
  end it the same way, and the worksheet then used the null pointer it had
  been left with. Now UpdateResults() only says that the completion has ended,
  and the outermost handler destroys the popup as the last thing it does.

  PageDown moved the selection 7 entries from the first one and 8 from every
  other: GetNextItem(0, ...) searches the entries after the first one only.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/file.h>
#include <wx/filename.h>
#include <wx/frame.h>
#include <wx/log.h>

#include <memory>

#include "Autocomplete.h"
#include "AutocompletePopup.h"
#include "Configuration.h"
#include "cells/EditorCell.h"
#include "cells/GroupCell.h"
#include "worksheet/Worksheet.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;
Worksheet *g_ws = nullptr;
wxFrame *g_frame = nullptr;

/*! A directory to complete file names in, removed again at the end

  Holds "other.txt", "sub/" with the one file "only.txt" in it, and the empty
  directory "empty/".
*/
class FileTree {
public:
  FileTree() : m_base(wxFileName::CreateTempFileName(wxS("wxmcompl"))) {
    // CreateTempFileName() made a file of that name to reserve it.
    wxRemoveFile(m_base);
    REQUIRE(wxFileName::Mkdir(m_base + wxS("/sub"), wxS_DIR_DEFAULT,
                              wxPATH_MKDIR_FULL));
    REQUIRE(wxFileName::Mkdir(m_base + wxS("/empty"), wxS_DIR_DEFAULT,
                              wxPATH_MKDIR_FULL));
    REQUIRE(wxFile(m_base + wxS("/other.txt"), wxFile::write).Write(wxS("x")));
    REQUIRE(wxFile(m_base + wxS("/sub/only.txt"), wxFile::write).Write(wxS("x")));
  }
  ~FileTree() { wxFileName::Rmdir(m_base, wxPATH_RMDIR_RECURSIVE); }
  const wxString &Path() const { return m_base; }

private:
  wxString m_base;
};

//! A code cell holding \p text with \p selected selected, its editor active
EditorCell *CodeCellSelecting(const wxString &text, const wxString &selected) {
  g_ws->ClearDocument();
  GroupCell *group = g_ws->InsertGroupCells(
    std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, text), nullptr);
  g_ws->RecalculateIfNeeded();
  EditorCell *editor = group->GetEditable();
  g_ws->SetActiveCell(editor);
  REQUIRE(editor->GetValue() == text);
  const std::size_t start = text.rfind(selected);
  REQUIRE(start != wxString::npos);
  editor->SetSelection(start, start + selected.Length());
  REQUIRE(editor->GetSelectionString() == selected);
  return editor;
}

void PressKey(AutocompletePopup *popup, int keyCode) {
  wxKeyEvent key(wxEVT_KEY_DOWN);
  key.m_keyCode = keyCode;
  popup->OnKeyDown(key);
}
} // namespace

SCENARIO("Choosing a directory that ends the file name completion") {
  FileTree files;
  AutoComplete autocomplete(g_cfg);
  EditorCell *editor = CodeCellSelecting(wxS("f(\""), wxS("\""));
  autocomplete.UpdateGeneralFiles(wxS("\""), files.Path());
  AutocompletePopup *popup = nullptr;
  popup = new AutocompletePopup(g_ws, editor, &autocomplete,
                                AutoComplete::generalfile, &popup,
                                files.Path());
  REQUIRE(popup->Create(g_ws));
  REQUIRE(popup != nullptr);
  REQUIRE(popup->GetItemCount() == 3);
  REQUIRE(popup->GetItemText(0) == wxS("\"empty/\""));
  REQUIRE(popup->GetItemText(2) == wxS("\"sub/\""));

  WHEN("Enter accepts a directory holding a single file") {
    popup->Select(2);
    PressKey(popup, WXK_RETURN);
    THEN("that file completes the name and the popup is gone") {
      CHECK(popup == nullptr);
      CHECK(editor->GetValue() == wxS("f(\"sub/only.txt\""));
    }
  }
  WHEN("Enter accepts an empty directory") {
    popup->Select(0);
    PressKey(popup, WXK_RETURN);
    THEN("the completion ends inside it") {
      CHECK(popup == nullptr);
      CHECK(editor->GetValue() == wxS("f(\"empty/"));
    }
  }
  WHEN("a click chooses a directory holding a single file") {
    popup->Select(2);
    wxMouseEvent click(wxEVT_LEFT_UP);
    popup->ProcessWindowEvent(click);
    THEN("that file completes the name and the popup is gone") {
      CHECK(popup == nullptr);
      CHECK(editor->GetValue() == wxS("f(\"sub/only.txt\""));
    }
  }
  if (popup)
    popup->Destroy();
  CHECK(popup == nullptr);
}

SCENARIO("A popup whose completion ends while it is created") {
  FileTree files;
  AutoComplete autocomplete(g_cfg);
  GIVEN("the only completion left is a directory holding a single file") {
    EditorCell *editor = CodeCellSelecting(wxS("f(\"s"), wxS("\"s"));
    autocomplete.UpdateGeneralFiles(wxS("\"s"), files.Path());
    AutocompletePopup *popup = nullptr;
    popup = new AutocompletePopup(g_ws, editor, &autocomplete,
                                  AutoComplete::generalfile, &popup,
                                  files.Path());
    THEN("creating it completes the name and destroys it") {
      CHECK_FALSE(popup->Create(g_ws));
      CHECK(popup == nullptr);
      CHECK(editor->GetValue() == wxS("f(\"sub/only.txt\""));
    }
  }
}

SCENARIO("PageDown in the completion popup") {
  AutoComplete autocomplete(g_cfg);
  for (int i = 1; i <= 20; i++)
    autocomplete.AddSymbol(wxString::Format(wxS("pdq%02d"), i));
  EditorCell *editor = CodeCellSelecting(wxS("pdq"), wxS("pdq"));
  AutocompletePopup *popup = nullptr;
  popup = new AutocompletePopup(g_ws, editor, &autocomplete,
                                AutoComplete::command, &popup);
  REQUIRE(popup->Create(g_ws));
  REQUIRE(popup->GetItemCount() == 20);
  REQUIRE(popup->GetFirstSelected() == 0);
  WHEN("it is pressed on the first entry") {
    PressKey(popup, WXK_PAGEDOWN);
    THEN("it moves 8 entries, as from any other entry") {
      CHECK(popup->GetFirstSelected() == 8);
      PressKey(popup, WXK_PAGEDOWN);
      CHECK(popup->GetFirstSelected() == 16);
      PressKey(popup, WXK_PAGEDOWN);
      CHECK(popup->GetFirstSelected() == 19);
      PressKey(popup, WXK_PAGEUP);
      CHECK(popup->GetFirstSelected() == 11);
    }
  }
  popup->Destroy();
  CHECK(popup == nullptr);
}

SCENARIO("A key the worksheet hands to the popup goes on only if the popup lets it") {
  // While the worksheet has the keyboard it hands its keys to an open popup.
  // It passed every one of them on afterwards, so Enter completed the word
  // and then, as a key press for the cell, put a new line after it.
  for (int i = 1; i <= 2; i++)
    g_ws->GetAutocomplete().AddSymbol(wxString::Format(wxS("kzq%02d"), i));
  EditorCell *editor = CodeCellSelecting(wxS("kzq"), wxS("kzq"));
  REQUIRE(g_ws->Autocomplete());
  WHEN("Enter completes the word") {
    wxKeyEvent enter(wxEVT_KEY_DOWN);
    enter.m_keyCode = WXK_RETURN;
    g_ws->OnKeyDown(enter);
    THEN("the key was the popup's alone") {
      CHECK(editor->GetValue() == wxS("kzq01"));
      CHECK(!enter.GetSkipped());
    }
  }
  WHEN("a letter is typed") {
    wxKeyEvent letter(wxEVT_KEY_DOWN);
    letter.m_keyCode = 'A';
    g_ws->OnKeyDown(letter);
    THEN("it goes on, to narrow the completion as a character") {
      CHECK(letter.GetSkipped());
    }
  }
  g_ws->CloseAutoCompletePopup();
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
