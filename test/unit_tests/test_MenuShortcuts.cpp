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
  Keyboard shortcuts the user gives menu entries (GH #490): the stored list,
  the stable names of the menu ids, applying them to a real menu bar, and the
  configuration dialogue's "Keyboard shortcuts" tab.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/frame.h>
#include <wx/log.h>
#include <wx/menu.h>
#include <memory>

#include "Configuration.h"
#include "EventIDs.h"
#include "MenuShortcuts.h"
#include "dialogs/MenuShortcutsPanel.h"
#include "dialogs/SymbolShortcutDialog.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;
wxFrame *g_frame = nullptr;

wxString Raw(const wxString &shortcut) { return wxm::NormalizeShortcut(shortcut); }

//! The raw shortcut a menu item's label has now
wxString ShortcutOf(const wxMenuBar *menuBar, int id) {
  const wxMenuItem *item = menuBar->FindItem(id);
  REQUIRE(item);
  const std::unique_ptr<wxAcceleratorEntry> accel(item->GetAccel());
  return accel ? accel->ToRawString() : wxString();
}

/*! A small menu bar shaped like wxMaxima's: stock and own ids, defaults in
  the labels, one entry without a name (a recent file) and a submenu.
*/
wxMenuBar *MakeMenuBar() {
  wxMenuBar *menuBar = new wxMenuBar;
  wxMenu *file = new wxMenu;
  file->Append(wxID_SAVE, wxS("&Save\tCtrl+S"));
  file->Append(EventIDs::menu_recent_document_0, wxS("recent.wxmx"));
  menuBar->Append(file, wxS("&File"));
  wxMenu *cell = new wxMenu;
  cell->Append(EventIDs::popid_merge_cells, wxS("Merge Cells"));
  cell->Append(EventIDs::popid_divide_cell, wxS("Divide Cell"));
  wxMenu *fold = new wxMenu;
  fold->Append(EventIDs::menu_fold_all_cells, wxS("Fold All\tCtrl+Alt+["));
  cell->AppendSubMenu(fold, wxS("Folding"));
  menuBar->Append(cell, wxS("&Cell"));
  return menuBar;
}
} // namespace

class TestApp : public wxApp {
public:
  bool OnInit() override { return true; }
};

SCENARIO("Menu ids have names that survive a restart") {
  THEN("wxMaxima's own ids are named after their EventIDs member") {
    CHECK(wxm::CommandName(EventIDs::popid_merge_cells) == wxS("popid_merge_cells"));
    CHECK(wxm::CommandId(wxS("popid_merge_cells")) == EventIDs::popid_merge_cells);
  }
  THEN("the stock ids the menus use are named after their constant") {
    CHECK(wxm::CommandName(wxID_SAVE) == wxS("wxID_SAVE"));
    CHECK(wxm::CommandId(wxS("wxID_SAVE")) == wxID_SAVE);
  }
  THEN("ranges and unknown names have none") {
    CHECK(wxm::CommandName(EventIDs::menu_recent_document_0).IsEmpty());
    CHECK(wxm::CommandId(wxS("no_such_command")) == wxID_NONE);
  }
}

SCENARIO("The stored list of menu shortcuts") {
  THEN("it round-trips, including a shortcut taken away") {
    const std::vector<wxm::MenuShortcut> shortcuts = {
      {wxS("popid_merge_cells"), Raw(wxS("Ctrl+Alt+M"))},
      {wxS("wxID_SAVE"), wxString()}};
    CHECK(wxm::ParseMenuShortcuts(wxm::SerializeMenuShortcuts(shortcuts)) == shortcuts);
  }
  THEN("broken lines are skipped and the last entry for a command wins") {
    const auto parsed = wxm::ParseMenuShortcuts(
      wxS("no tab here\n\tCtrl+X\npopid_merge_cells\tnot a key\n"
          "popid_merge_cells\tCtrl+1\npopid_merge_cells\tCtrl+2\n"));
    REQUIRE(parsed.size() == 1);
    CHECK(parsed[0].command == wxS("popid_merge_cells"));
    CHECK(wxm::SameShortcut(parsed[0].shortcut, wxS("Ctrl+2")));
  }
  THEN("a key that would be needed for typing is refused") {
    CHECK(wxm::ParseMenuShortcuts(wxS("popid_merge_cells\tM\n")).empty());
  }
}

SCENARIO("The user's shortcuts reach the menu bar") {
  wxMenuBar *menuBar = MakeMenuBar();
  g_frame->SetMenuBar(menuBar);
  std::map<wxString, wxString> defaults;

  WHEN("merge and divide cells get shortcuts of their own") {
    wxm::ApplyMenuShortcuts(menuBar, {{wxS("popid_merge_cells"), Raw(wxS("Ctrl+Alt+M"))},
                                      {wxS("popid_divide_cell"), Raw(wxS("Ctrl+Alt+D"))}},
                            defaults);
    THEN("their labels carry them and the others keep their defaults") {
      CHECK(wxm::SameShortcut(ShortcutOf(menuBar, EventIDs::popid_merge_cells),
                              wxS("Ctrl+Alt+M")));
      CHECK(wxm::SameShortcut(ShortcutOf(menuBar, EventIDs::popid_divide_cell),
                              wxS("Ctrl+Alt+D")));
      CHECK(wxm::SameShortcut(ShortcutOf(menuBar, wxID_SAVE), wxS("Ctrl+S")));
      CHECK(wxm::SameShortcut(ShortcutOf(menuBar, EventIDs::menu_fold_all_cells),
                              wxS("Ctrl+Alt+[")));
      CHECK(menuBar->FindItem(EventIDs::popid_merge_cells)->GetItemLabelText() ==
            wxS("Merge Cells"));
    }
    AND_WHEN("the list is cleared again") {
      wxm::ApplyMenuShortcuts(menuBar, {}, defaults);
      THEN("every entry has its default back") {
        CHECK(ShortcutOf(menuBar, EventIDs::popid_merge_cells).IsEmpty());
        CHECK(wxm::SameShortcut(ShortcutOf(menuBar, wxID_SAVE), wxS("Ctrl+S")));
      }
    }
  }
  WHEN("the user gives another entry's default shortcut away") {
    wxm::ApplyMenuShortcuts(menuBar, {{wxS("popid_merge_cells"), Raw(wxS("Ctrl+S"))}},
                            defaults);
    THEN("the user's shortcut wins and the other entry loses it") {
      CHECK(wxm::SameShortcut(ShortcutOf(menuBar, EventIDs::popid_merge_cells),
                              wxS("Ctrl+S")));
      CHECK(ShortcutOf(menuBar, wxID_SAVE).IsEmpty());
    }
    AND_WHEN("the user takes it back") {
      wxm::ApplyMenuShortcuts(menuBar, {}, defaults);
      THEN("the other entry gets its default back") {
        CHECK(wxm::SameShortcut(ShortcutOf(menuBar, wxID_SAVE), wxS("Ctrl+S")));
      }
    }
  }
  WHEN("the user takes a default shortcut away") {
    wxm::ApplyMenuShortcuts(menuBar, {{wxS("wxID_SAVE"), wxString()}}, defaults);
    THEN("the entry has none") {
      CHECK(ShortcutOf(menuBar, wxID_SAVE).IsEmpty());
    }
  }
  WHEN("the menu entries are listed") {
    wxm::ApplyMenuShortcuts(menuBar, {{wxS("wxID_SAVE"), Raw(wxS("Ctrl+Alt+S"))}},
                            defaults);
    const auto entries = wxm::CollectMenuEntries(menuBar, defaults);
    THEN("they come in menu order, with their paths and their defaults") {
      REQUIRE(entries.size() == 4);
      CHECK(entries[0].command == wxS("wxID_SAVE"));
      CHECK(entries[0].path.EndsWith(wxS("Save")));
      CHECK(entries[0].path.StartsWith(wxS("File")));
      CHECK(wxm::SameShortcut(entries[0].defaultShortcut, wxS("Ctrl+S")));
      CHECK(entries[1].command == wxS("popid_merge_cells"));
      CHECK(entries[3].command == wxS("menu_fold_all_cells"));
      CHECK(entries[3].path.Contains(wxS("Folding")));
    }
  }
  g_frame->SetMenuBar(nullptr);
  delete menuBar;
}

SCENARIO("A context menu shows the user's shortcuts") {
  wxMenu menu;
  menu.Append(wxID_SAVE, wxS("Save\tCtrl+S"));
  menu.Append(EventIDs::popid_merge_cells, wxS("Merge Cells"));
  wxm::ApplyMenuShortcuts(&menu, {{wxS("popid_merge_cells"), Raw(wxS("Ctrl+S"))}});
  const std::unique_ptr<wxAcceleratorEntry> merge(
    menu.FindItem(EventIDs::popid_merge_cells)->GetAccel());
  const std::unique_ptr<wxAcceleratorEntry> save(menu.FindItem(wxID_SAVE)->GetAccel());
  REQUIRE(merge);
  CHECK(wxm::SameShortcut(merge->ToRawString(), wxS("Ctrl+S")));
  CHECK(!save);
}

SCENARIO("The accelerator table no longer catches what the user gave a menu entry") {
  const std::vector<wxAcceleratorEntry> table = {
    wxAcceleratorEntry(wxACCEL_CTRL, 'K', EventIDs::menu_autocomplete),
    wxAcceleratorEntry(wxACCEL_NORMAL, WXK_F11, EventIDs::menu_fullscreen)};
  const auto kept = wxm::WithoutUserShortcuts(
    table, {{wxS("popid_merge_cells"), Raw(wxS("Ctrl+K"))}});
  REQUIRE(kept.size() == 1);
  CHECK(kept[0].GetKeyCode() == WXK_F11);
}

SCENARIO("The main window runs the user's shortcuts itself") {
  const std::map<wxString, wxString> defaults = {
    {wxS("wxID_OPEN"), Raw(wxS("Ctrl+O"))},
    {wxS("popid_merge_cells"), wxString()}};
  THEN("a user's shortcut runs its menu entry, even one a stock item had") {
    const std::vector<wxm::MenuShortcut> user = {
      {wxS("popid_merge_cells"), Raw(wxS("Ctrl+O"))}};
    CHECK(wxm::ActionForKey(user, defaults, Raw(wxS("Ctrl+O"))) ==
          wxm::KeyAction{wxm::KeyAction::run, EventIDs::popid_merge_cells});
  }
  THEN("a stock shortcut the user took away does nothing (wxGTK would run it)") {
    const std::vector<wxm::MenuShortcut> user = {{wxS("wxID_OPEN"), wxString()}};
    CHECK(wxm::ActionForKey(user, defaults, Raw(wxS("Ctrl+O"))).kind ==
          wxm::KeyAction::swallow);
  }
  THEN("everything else goes where it went before") {
    const std::vector<wxm::MenuShortcut> user = {
      {wxS("popid_merge_cells"), Raw(wxS("Ctrl+Alt+M"))}};
    CHECK(wxm::ActionForKey(user, defaults, Raw(wxS("Ctrl+O"))).kind ==
          wxm::KeyAction::pass);
    CHECK(wxm::ActionForKey({}, defaults, Raw(wxS("Ctrl+O"))).kind ==
          wxm::KeyAction::pass);
  }
}

SCENARIO("Shortcuts that AltGr might need are recognised") {
  CHECK(wxm::MightTypeACharacter(Raw(wxS("Ctrl+Alt+Q"))));
  CHECK(wxm::MightTypeACharacter(Raw(wxS("Ctrl+Alt+["))));
  CHECK(!wxm::MightTypeACharacter(Raw(wxS("Ctrl+Q"))));
  CHECK(!wxm::MightTypeACharacter(Raw(wxS("Alt+Q"))));
  CHECK(!wxm::MightTypeACharacter(Raw(wxS("Ctrl+Alt+F5"))));
}

SCENARIO("The configuration dialogue's keyboard shortcuts tab") {
  const std::vector<wxm::MenuEntry> entries = {
    {wxS("wxID_SAVE"), wxS("File > Save"), Raw(wxS("Ctrl+S"))},
    {wxS("popid_merge_cells"), wxS("Cell > Merge Cells"), wxString()},
    {wxS("popid_divide_cell"), wxS("Cell > Divide Cell"), wxString()}};
  g_cfg->MenuShortcuts({{wxS("popid_divide_cell"), Raw(wxS("Ctrl+Alt+D"))},
                        // A command this build's menus don't have
                        {wxS("menu_from_another_build"), Raw(wxS("Ctrl+Alt+X"))}});
  g_cfg->SymbolShortcuts({{wxS("x"), Raw(wxS("Ctrl+Alt+Y"))}});
  MenuShortcutsPanel *panel = new MenuShortcutsPanel(g_frame, entries, g_cfg);

  THEN("it lists the entries with what they have now") {
    REQUIRE(panel->GetRows().size() == 3);
    CHECK(wxm::SameShortcut(panel->GetRows()[0].shortcut, wxS("Ctrl+S")));
    CHECK(panel->GetRows()[1].shortcut.IsEmpty());
    CHECK(wxm::SameShortcut(panel->GetRows()[2].shortcut, wxS("Ctrl+Alt+D")));
    CHECK(panel->GetRows()[2].user);
  }
  WHEN("the user gives merge cells the shortcut save had") {
    CHECK(panel->UsageOf(Raw(wxS("Ctrl+S")), 1).Contains(wxS("File > Save")));
    panel->SetShortcut(1, Raw(wxS("Ctrl+S")));
    THEN("save loses it, and only merge cells is stored") {
      CHECK(panel->GetRows()[0].shortcut.IsEmpty());
      const auto stored = panel->UserShortcuts();
      CHECK(std::ranges::count_if(stored, [](const wxm::MenuShortcut &s) {
        return s.command == wxS("popid_merge_cells");}) == 1);
      CHECK(std::ranges::none_of(stored, [](const wxm::MenuShortcut &s) {
        return s.command == wxS("wxID_SAVE");}));
    }
    THEN("the stored shortcuts of other builds' commands are kept") {
      const auto stored = panel->UserShortcuts();
      CHECK(std::ranges::any_of(stored, [](const wxm::MenuShortcut &s) {
        return s.command == wxS("menu_from_another_build");}));
    }
    AND_WHEN("merge cells is reset to its default") {
      panel->ResetToDefault(1);
      panel->ResetToDefault(0);
      THEN("save has its shortcut back") {
        CHECK(wxm::SameShortcut(panel->GetRows()[0].shortcut, wxS("Ctrl+S")));
        CHECK(panel->GetRows()[1].shortcut.IsEmpty());
      }
    }
  }
  THEN("a symbol's shortcut is reported, too") {
    g_cfg->SymbolShortcuts({{wxS("x"), Raw(wxS("Alt+F7"))}});
    MenuShortcutsPanel *other = new MenuShortcutsPanel(g_frame, entries, g_cfg);
    CHECK(other->UsageOf(Raw(wxS("Alt+F7")), 1).Contains(wxS("x")));
    CHECK(other->UsageOf(Raw(wxS("Alt+F8")), 1).IsEmpty());
    other->Destroy();
  }
  THEN("a Ctrl+Alt shortcut warns about AltGr") {
    CHECK(!panel->UsageOf(Raw(wxS("Ctrl+Alt+Q")), 1).IsEmpty());
  }
  THEN("the search shows only matching entries") {
    panel->SetFilter(wxS("cell"));
    CHECK(panel->VisibleRows().size() == 2);
    panel->SetFilter(wxS("divide"));
    REQUIRE(panel->VisibleRows().size() == 1);
    CHECK(panel->VisibleRows()[0] == 2);
    panel->SetFilter({});
    CHECK(panel->VisibleRows().size() == 3);
  }
  WHEN("everything is reset") {
    panel->ResetAll();
    panel->Write(g_cfg);
    THEN("nothing is stored") {
      CHECK(g_cfg->MenuShortcuts().empty());
    }
  }
  WHEN("the tab is written to the configuration") {
    panel->SetShortcut(1, Raw(wxS("Ctrl+Alt+M")));
    panel->Write(g_cfg);
    THEN("the configuration has the user's shortcuts") {
      const auto stored = g_cfg->MenuShortcuts();
      CHECK(std::ranges::any_of(stored, [](const wxm::MenuShortcut &s) {
        return (s.command == wxS("popid_merge_cells")) &&
          wxm::SameShortcut(s.shortcut, wxS("Ctrl+Alt+M"));}));
    }
  }
  panel->Destroy();
  g_cfg->MenuShortcuts({});
  g_cfg->SymbolShortcuts({});
}

SCENARIO("The shortcut dialog records a shortcut for a menu entry") {
  SymbolShortcutDialog::Texts texts;
  texts.heading = wxS("Cell > Merge Cells");
  texts.headingScale = 1.5;
  texts.prompt = wxS("Press the keys");
  SymbolShortcutDialog dialog(g_frame, texts, {}, {});
  wxKeyEvent event(wxEVT_KEY_DOWN);
  event.m_keyCode = 'M';
  event.SetControlDown(true);
  event.SetAltDown(true);
  CHECK(dialog.RecordKey(event));
  CHECK(wxm::SameShortcut(dialog.GetShortcut(), wxS("Ctrl+Alt+M")));
}

int main(int argc, char **argv) {
  wxLog::EnableLogging(false);
  wxApp::SetInstance(new TestApp());
  wxEntryStart(argc, argv);
  wxTheApp->CallOnInit();

  g_bmp = new wxBitmap(800, 600);
  g_dc = new wxMemoryDC();
  g_dc->SelectObject(*g_bmp);
  g_cfg = new Configuration(g_dc);
  // Nothing here may end up in the user's own config file.
  g_cfg->MakeTemporary();
  g_frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
