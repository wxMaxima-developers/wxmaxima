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
  The configuration dialogue's "Keyboard shortcuts" tab (GH #490).
*/

#ifndef MENUSHORTCUTSPANEL_H
#define MENUSHORTCUTSPANEL_H

#include <vector>
#include <wx/listctrl.h>
#include <wx/panel.h>
#include <wx/srchctrl.h>
#include "MenuShortcuts.h"
#include "SymbolShortcuts.h"

class Configuration;

/*! Lists every menu entry with its keyboard shortcut and lets the user change it.

  Works on a copy: nothing reaches the configuration before Write(). A
  shortcut belongs to one menu entry only, so giving it to one takes it from
  the entry that had it.
*/
class MenuShortcutsPanel : public wxPanel
{
public:
  //! One menu entry, as the list shows it
  struct Row
  {
    wxString command;         //!< see wxm::CommandName()
    wxString path;            //!< "Cell › Merge Cells"
    wxString defaultShortcut; //!< raw; "" for none
    wxString shortcut;        //!< raw; what the entry has now
    /*! Did the user choose this entry's shortcut?

      Only these are stored. An entry that lost its default shortcut to a
      user's one isn't: it gets its default back once that is free again.
    */
    bool user = false;
    bool operator==(const Row &) const = default;
  };

  /*! \param entries the menu entries, see wxm::CollectMenuEntries()
    \param configuration where the stored shortcuts come from
  */
  MenuShortcutsPanel(wxWindow *parent, const std::vector<wxm::MenuEntry> &entries,
                     const Configuration *configuration);

  //! Stores the user's shortcuts in the configuration
  void Write(Configuration *configuration) const;

  //! The rows Write() would store, plus stored ones for entries this menu lacks
  std::vector<wxm::MenuShortcut> UserShortcuts() const;

  //! All rows, in menu order
  const std::vector<Row> &GetRows() const { return m_rows; }
  //! The rows the list shows now, as indices into GetRows()
  const std::vector<size_t> &VisibleRows() const { return m_visible; }

  //! The rows for these menu entries and stored shortcuts
  static std::vector<Row> RowsFor(const std::vector<wxm::MenuEntry> &entries,
                                  const std::vector<wxm::MenuShortcut> &shortcuts);

  /*! Gives a row this shortcut, or none if it is empty.

    The row that had it loses it.
  */
  void SetShortcut(size_t row, const wxString &shortcut);
  //! Gives a row its default shortcut back
  void ResetToDefault(size_t row);
  //! Gives every row its default shortcut back
  void ResetAll();
  //! Only shows the rows whose path or shortcut contains \p text
  void SetFilter(const wxString &text);

  /*! What else uses a shortcut: another menu entry, or a symbol.

    "" if nothing does. \p row is the row the user is choosing it for.
  */
  wxString UsageOf(const wxString &rawShortcut, size_t row) const;

private:
  //! Shows the visible rows in the list
  void Fill();
  //! The row of the list's selected item, or GetRows().size()
  size_t SelectedRow() const;
  //! Asks for the shortcut of the selected row
  void EditSelectedShortcut();
  void OnKey(wxKeyEvent &event);

  std::vector<Row> m_rows;
  std::vector<size_t> m_visible;
  //! Stored shortcuts of entries this menu bar doesn't have; kept as they are
  std::vector<wxm::MenuShortcut> m_unlisted;
  //! For telling the user that a shortcut types a symbol, too
  std::vector<wxm::SymbolShortcut> m_symbolShortcuts;
  wxString m_filter;
  wxSearchCtrl *m_search;
  wxListView *m_list;
};

#endif // MENUSHORTCUTSPANEL_H
