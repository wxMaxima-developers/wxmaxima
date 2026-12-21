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
  Keyboard shortcuts the user gave menu entries (GH #490).

  A menu entry's default shortcut is part of its label ("&Save\tCtrl+S"),
  which is translated: that is how a translation can already move a shortcut
  to a key its keyboard layout has. On top of that the user can give any menu
  entry a shortcut of their own, or take its shortcut away.

  What the configuration stores is a list of "command, shortcut" pairs. The
  command is the name of the menu entry's id (EventIDs::NameOf(), or the name
  of a wxWidgets stock id such as "wxID_SAVE"), since the ids themselves are
  handed out anew every time wxMaxima starts and the labels depend on the
  language. Applying the list just rewrites the shortcut part of the labels
  (wxMenuItem::SetAccel()), which every port supports and which also shows
  the user's shortcut in the menu.

  A user's shortcut wins: a menu entry whose default shortcut the user gave
  to another entry loses it, as does the frame's accelerator table (see
  WithoutUserShortcuts()) -- otherwise which of the two a key press runs would
  depend on the operating system.
*/
#ifndef MENUSHORTCUTS_H
#define MENUSHORTCUTS_H

#include <wx/accel.h>
#include <wx/string.h>
#include <map>
#include <vector>

class wxMenu;
class wxMenuBar;

namespace wxm {

//! A shortcut the user chose for a menu entry
struct MenuShortcut
{
  //! The menu entry, see CommandName()
  wxString command;
  /*! The shortcut in the raw form wxm::SymbolShortcut uses ("Ctrl+Alt+M").

    Empty means "no shortcut", which is how a user takes a default shortcut
    away from a menu entry.
  */
  wxString shortcut;
  bool operator==(const MenuShortcut &) const = default;
};

/*! The name the configuration knows the menu entry with this id by, or ""

  EventIDs::NameOf() for wxMaxima's own ids, the constant's name for the
  wxWidgets stock ids the menus use. Ids without a name (the recent files,
  for example) can't get a shortcut of their own.
*/
wxString CommandName(int id);
//! The id of the command CommandName() names \p name, or wxID_NONE
int CommandId(const wxString &name);

/*! Reads the list the configuration stores.

  One "command<TAB>shortcut" per line; the shortcut may be empty. Lines
  without a tab, with an empty command or with a shortcut wxWidgets can't
  parse are skipped. A command listed twice keeps its last shortcut.
*/
std::vector<MenuShortcut> ParseMenuShortcuts(const wxString &stored);
//! The inverse of ParseMenuShortcuts()
wxString SerializeMenuShortcuts(const std::vector<MenuShortcut> &shortcuts);

//! One menu entry, as the configuration dialog lists it
struct MenuEntry
{
  //! See CommandName()
  wxString command;
  //! The menus leading to it and its label, "Cell › Merge Cells"
  wxString path;
  //! The shortcut its label had before any user shortcut was applied (raw)
  wxString defaultShortcut;
};

/*! Gives the menu entries of \p menuBar the user's shortcuts.

  Can be called again with a changed list: the defaults are remembered (in
  \p defaults, command -> raw shortcut) the first time a menu entry is seen,
  so an entry whose user shortcut was removed gets its default back.
  Entries without a command name are left alone.
*/
void ApplyMenuShortcuts(wxMenuBar *menuBar,
                        const std::vector<MenuShortcut> &shortcuts,
                        std::map<wxString, wxString> &defaults);
//! The same for a single menu, for example a context menu.
void ApplyMenuShortcuts(wxMenu *menu,
                        const std::vector<MenuShortcut> &shortcuts,
                        std::map<wxString, wxString> &defaults);

/*! Gives a menu that is built anew each time it is shown (a context menu)
  the user's shortcuts. Its labels are its defaults.
*/
void ApplyMenuShortcuts(wxMenu *menu, const std::vector<MenuShortcut> &shortcuts);

/*! Lists the menu entries of \p menuBar that can get a shortcut.

  In menu order. An entry that appears in two menus is listed once, under
  the first. \p defaults is what ApplyMenuShortcuts() remembered; an entry
  not in it gets the shortcut its label has now as its default.
*/
std::vector<MenuEntry> CollectMenuEntries(const wxMenuBar *menuBar,
                                          const std::map<wxString, wxString> &defaults);

/*! The accelerator table \p entries without the key combinations the user gave
  a menu entry.

  The frame's accelerator table holds shortcuts no menu entry shows (Ctrl+K
  for autocompletion, ...). If the user gives one of these combinations to a
  menu entry, the table must no longer catch it.
*/
std::vector<wxAcceleratorEntry>
WithoutUserShortcuts(const std::vector<wxAcceleratorEntry> &entries,
                     const std::vector<MenuShortcut> &shortcuts);

/*! What the main window does with a key press, see ActionForKey()

  Menu accelerators alone can't make a user's shortcut win everywhere: wxGTK
  gives a stock item (wxID_OPEN, ...) GTK's stock shortcut whenever its label
  has none, so a default shortcut the user took away kept working there, and
  which of two accelerators for the same keys runs is up to the toolkit. So
  the main window looks at every key press first (wxEVT_CHAR_HOOK) and runs
  the user's menu entries itself.
*/
struct KeyAction
{
  enum Kind {
    pass,    //!< Not ours: let the key go where it would go anyway
    run,     //!< Run the menu entry with this id
    swallow  //!< A stock shortcut the user took away: nothing happens
  };
  Kind kind = pass;
  int id = wxID_NONE;
  bool operator==(const KeyAction &) const = default;
};

/*! What a key press (\p pressed, raw, see ShortcutFromKeyEvent()) does.

  \param defaults what ApplyMenuShortcuts() remembered
*/
KeyAction ActionForKey(const std::vector<MenuShortcut> &shortcuts,
                       const std::map<wxString, wxString> &defaults,
                       const wxString &pressed);

/*! Might a shortcut be needed for typing a character?

  Ctrl+Alt is AltGr on Windows, which types "@", "{", "[", ... on many
  keyboard layouts (GH #490 started with Ctrl+Alt+[ being "{" in Spanish).
*/
bool MightTypeACharacter(const wxString &rawShortcut);

} // namespace wxm

#endif // MENUSHORTCUTS_H
