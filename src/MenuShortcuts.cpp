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
  Keyboard shortcuts the user gave menu entries (GH #490), see MenuShortcuts.h.
*/

#include "MenuShortcuts.h"
#include "EventIDs.h"
#include "SymbolShortcuts.h"
#include <wx/log.h>
#include <wx/menu.h>
#include <wx/tokenzr.h>
#include <algorithm>
#include <memory>
#include <set>

// A namespace of its own inside the anonymous one: in a unity build this file
// shares its anonymous namespace with others.
namespace {
namespace menuShortcuts {

//! The wxWidgets stock ids wxMaxima's menus use, with the names we store them by
struct StockId
{
  int id;
  const char *name;
};
#define WXM_STOCK_ID(id) {id, #id}
const StockId stockIds[] = {
  WXM_STOCK_ID(wxID_NEW),       WXM_STOCK_ID(wxID_OPEN),
  WXM_STOCK_ID(wxID_SAVE),      WXM_STOCK_ID(wxID_SAVEAS),
  WXM_STOCK_ID(wxID_CLOSE),     WXM_STOCK_ID(wxID_PRINT),
  WXM_STOCK_ID(wxID_EXIT),      WXM_STOCK_ID(wxID_UNDO),
  WXM_STOCK_ID(wxID_REDO),      WXM_STOCK_ID(wxID_CUT),
  WXM_STOCK_ID(wxID_COPY),      WXM_STOCK_ID(wxID_PASTE),
  WXM_STOCK_ID(wxID_SELECTALL), WXM_STOCK_ID(wxID_FIND),
  WXM_STOCK_ID(wxID_REPLACE),   WXM_STOCK_ID(wxID_ZOOM_IN),
  WXM_STOCK_ID(wxID_ZOOM_OUT),  WXM_STOCK_ID(wxID_ZOOM_100),
  WXM_STOCK_ID(wxID_ZOOM_FIT),  WXM_STOCK_ID(wxID_PREFERENCES),
  WXM_STOCK_ID(wxID_HELP),      WXM_STOCK_ID(wxID_ABOUT),
};
#undef WXM_STOCK_ID

//! The shortcut a menu item's label has now, raw, or ""
wxString CurrentShortcut(const wxMenuItem *item) {
  // GetAccel() returns a fresh copy that we own.
  const std::unique_ptr<wxAcceleratorEntry> accel(item->GetAccel());
  return accel ? accel->ToRawString() : wxString();
}

//! Gives a menu item this shortcut (raw), or none if it is empty
void SetShortcut(wxMenuItem *item, const wxString &shortcut) {
  const wxString current = CurrentShortcut(item);
  if (shortcut.IsEmpty()) {
    // Not SetAccel(nullptr): a label without a tab makes wxWidgets add a
    // stock item's default shortcut (Ctrl+S for wxID_SAVE) right back. A
    // tab followed by nothing is an empty shortcut, which it leaves alone.
    if (!current.IsEmpty())
      item->SetItemLabel(item->GetItemLabel().BeforeFirst('\t') + wxS("\t"));
    return;
  }
  if (wxm::SameShortcut(current, shortcut))
    return;
  wxAcceleratorEntry entry;
  wxLogNull suppressor;
  if (entry.FromString(shortcut))
    item->SetAccel(&entry);
}

//! The user's entry for \p command, or nullptr
const wxm::MenuShortcut *Find(const std::vector<wxm::MenuShortcut> &shortcuts,
                              const wxString &command) {
  const auto found = std::ranges::find_if(shortcuts, [&](const wxm::MenuShortcut &s) {
    return s.command == command;
  });
  return (found == shortcuts.end()) ? nullptr : &*found;
}

//! Does the user give \p shortcut to a command other than \p command?
bool TakenByUser(const std::vector<wxm::MenuShortcut> &shortcuts,
                 const wxString &shortcut, const wxString &command) {
  if (shortcut.IsEmpty())
    return false;
  return std::ranges::any_of(shortcuts, [&](const wxm::MenuShortcut &s) {
    return (s.command != command) && wxm::SameShortcut(s.shortcut, shortcut);
  });
}

void CollectFromMenu(const wxMenu *menu, const wxString &path,
                     const std::map<wxString, wxString> &defaults,
                     std::set<wxString> &seen,
                     std::vector<wxm::MenuEntry> &entries) {
  // A single right-pointing angle quotation mark, as wxWidgets' own
  // documentation writes menu paths
  const wxString separator = wxS(" ") + wxString(wxUniChar(0x203A)) + wxS(" ");
  for (const wxMenuItem *item : menu->GetMenuItems()) {
    if (item->IsSeparator())
      continue;
    if (const wxMenu *subMenu = item->GetSubMenu()) {
      CollectFromMenu(subMenu, path + separator + item->GetItemLabelText(),
                      defaults, seen, entries);
      continue;
    }
    const wxString command = wxm::CommandName(item->GetId());
    if (command.IsEmpty() || !seen.insert(command).second)
      continue;
    const auto def = defaults.find(command);
    entries.push_back({command, path + separator + item->GetItemLabelText(),
                       (def != defaults.end()) ? def->second : CurrentShortcut(item)});
  }
}

} // namespace menuShortcuts
} // namespace

namespace wxm {

wxString CommandName(int id) {
  if (const wxString name = EventIDs::NameOf(id); !name.IsEmpty())
    return name;
  for (const auto &stock : menuShortcuts::stockIds)
    if (stock.id == id)
      return wxString::FromAscii(stock.name);
  return {};
}

int CommandId(const wxString &name) {
  if (const int id = EventIDs::IdForName(name); id != wxID_NONE)
    return id;
  for (const auto &stock : menuShortcuts::stockIds)
    if (name == wxString::FromAscii(stock.name))
      return stock.id;
  return wxID_NONE;
}

std::vector<MenuShortcut> ParseMenuShortcuts(const wxString &stored) {
  std::vector<MenuShortcut> shortcuts;
  wxStringTokenizer lines(stored, wxS("\n"), wxTOKEN_STRTOK);
  while (lines.HasMoreTokens()) {
    const wxString line = lines.GetNextToken();
    if (!line.Contains(wxS("\t")))
      continue;
    const wxString command = line.BeforeFirst('\t');
    const wxString typed = line.AfterFirst('\t').Strip(wxString::both);
    const wxString shortcut = NormalizeShortcut(typed);
    if (command.IsEmpty() || (shortcut.IsEmpty() && !typed.IsEmpty()))
      continue;
    std::erase_if(shortcuts, [&](const MenuShortcut &s) {return s.command == command;});
    shortcuts.push_back({command, shortcut});
  }
  return shortcuts;
}

wxString SerializeMenuShortcuts(const std::vector<MenuShortcut> &shortcuts) {
  wxString stored;
  for (const auto &entry : shortcuts)
    if (!entry.command.IsEmpty())
      stored += entry.command + wxS("\t") + entry.shortcut + wxS("\n");
  return stored;
}

void ApplyMenuShortcuts(wxMenu *menu, const std::vector<MenuShortcut> &shortcuts,
                        std::map<wxString, wxString> &defaults) {
  if (!menu)
    return;
  for (wxMenuItem *item : menu->GetMenuItems()) {
    if (item->IsSeparator())
      continue;
    if (wxMenu *subMenu = item->GetSubMenu()) {
      ApplyMenuShortcuts(subMenu, shortcuts, defaults);
      continue;
    }
    const wxString command = CommandName(item->GetId());
    if (command.IsEmpty())
      continue;
    // The first time we see a command its label still has its default.
    const auto def = defaults.try_emplace(command, menuShortcuts::CurrentShortcut(item)).first;
    wxString wanted = def->second;
    if (const MenuShortcut *user = menuShortcuts::Find(shortcuts, command))
      wanted = user->shortcut;
    else if (menuShortcuts::TakenByUser(shortcuts, wanted, command))
      wanted.Clear();
    menuShortcuts::SetShortcut(item, wanted);
  }
}

void ApplyMenuShortcuts(wxMenuBar *menuBar, const std::vector<MenuShortcut> &shortcuts,
                        std::map<wxString, wxString> &defaults) {
  if (!menuBar)
    return;
  for (size_t i = 0; i < menuBar->GetMenuCount(); ++i)
    ApplyMenuShortcuts(menuBar->GetMenu(i), shortcuts, defaults);
}

void ApplyMenuShortcuts(wxMenu *menu, const std::vector<MenuShortcut> &shortcuts) {
  std::map<wxString, wxString> defaults;
  ApplyMenuShortcuts(menu, shortcuts, defaults);
}

std::vector<MenuEntry> CollectMenuEntries(const wxMenuBar *menuBar,
                                          const std::map<wxString, wxString> &defaults) {
  std::vector<MenuEntry> entries;
  if (!menuBar)
    return entries;
  std::set<wxString> seen;
  for (size_t i = 0; i < menuBar->GetMenuCount(); ++i)
    menuShortcuts::CollectFromMenu(menuBar->GetMenu(i), menuBar->GetMenuLabelText(i),
                    defaults, seen, entries);
  return entries;
}

KeyAction ActionForKey(const std::vector<MenuShortcut> &shortcuts,
                       const std::map<wxString, wxString> &defaults,
                       const wxString &pressed) {
  if (shortcuts.empty() || pressed.IsEmpty())
    return {};
  for (const auto &s : shortcuts)
    if (SameShortcut(s.shortcut, pressed))
      if (const int id = CommandId(s.command); id != wxID_NONE)
        return {KeyAction::run, id};
  // A stock item's default shortcut the user took away. Only stock items
  // need this; any other entry without a shortcut in its label has none.
  for (const auto &stock : menuShortcuts::stockIds) {
    const wxString command = wxString::FromAscii(stock.name);
    const auto def = defaults.find(command);
    if ((def == defaults.end()) || !SameShortcut(def->second, pressed))
      continue;
    const MenuShortcut *user = menuShortcuts::Find(shortcuts, command);
    if (user && user->shortcut.IsEmpty())
      return {KeyAction::swallow, stock.id};
  }
  return {};
}

bool MightTypeACharacter(const wxString &rawShortcut) {
  wxAcceleratorEntry entry;
  wxLogNull suppressor;
  if (!entry.FromString(rawShortcut))
    return false;
  const int flags = entry.GetFlags();
  if ((flags & wxACCEL_CTRL) == 0 || (flags & wxACCEL_ALT) == 0)
    return false;
  const int key = entry.GetKeyCode();
  // Only keys that produce a character; not function keys, arrows, ...
  return (key > WXK_SPACE) && (key < WXK_DELETE);
}

std::vector<wxAcceleratorEntry>
WithoutUserShortcuts(const std::vector<wxAcceleratorEntry> &entries,
                     const std::vector<MenuShortcut> &shortcuts) {
  std::vector<wxAcceleratorEntry> kept;
  for (const auto &entry : entries) {
    const wxString raw = entry.ToRawString();
    if (!std::ranges::any_of(shortcuts, [&](const MenuShortcut &s) {
          return SameShortcut(s.shortcut, raw);}))
      kept.push_back(entry);
  }
  return kept;
}

} // namespace wxm
