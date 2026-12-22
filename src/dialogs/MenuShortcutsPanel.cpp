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

#include "MenuShortcutsPanel.h"
#include "Configuration.h"
#include "SymbolShortcutDialog.h"
#include <algorithm>
#include <wx/button.h>
#include <wx/sizer.h>
#include <wx/stattext.h>

namespace {
enum MenuColumn { pathColumn = 0, menuShortcutColumn, defaultColumn };

wxString ShortcutText(const wxString &raw) {
  return raw.IsEmpty() ? wxString() : wxm::ShortcutForDisplay(raw);
}
} // namespace

std::vector<MenuShortcutsPanel::Row>
MenuShortcutsPanel::RowsFor(const std::vector<wxm::MenuEntry> &entries,
                            const std::vector<wxm::MenuShortcut> &shortcuts) {
  std::vector<Row> rows;
  for (const auto &entry : entries) {
    Row row{entry.command, entry.path, entry.defaultShortcut, entry.defaultShortcut};
    const auto user = std::ranges::find_if(shortcuts, [&](const wxm::MenuShortcut &s) {
      return s.command == entry.command;});
    if (user != shortcuts.end()) {
      row.shortcut = user->shortcut;
      row.user = true;
    } else if (std::ranges::any_of(shortcuts, [&](const wxm::MenuShortcut &s) {
          return wxm::SameShortcut(s.shortcut, row.defaultShortcut);}))
      // Taken by a user's shortcut, as wxm::ApplyMenuShortcuts() does
      row.shortcut.Clear();
    rows.push_back(std::move(row));
  }
  return rows;
}

MenuShortcutsPanel::MenuShortcutsPanel(wxWindow *parent,
                                       const std::vector<wxm::MenuEntry> &entries,
                                       const Configuration *configuration)
  : wxPanel(parent, wxID_ANY),
    m_symbolShortcuts(configuration->SymbolShortcuts()) {
  const auto stored = configuration->MenuShortcuts();
  m_rows = RowsFor(entries, stored);
  for (const auto &s : stored)
    if (std::ranges::none_of(m_rows, [&](const Row &r) {return r.command == s.command;}))
      m_unlisted.push_back(s);

  const int border = 5 * GetContentScaleFactor();
  wxBoxSizer *vbox = new wxBoxSizer(wxVERTICAL);

  vbox->Add(new wxStaticText(
              this, wxID_ANY,
              _("Double-click a menu entry to give it a keyboard shortcut of "
                "your own.")),
            wxSizerFlags().Border(wxALL, border));

  m_search = new wxSearchCtrl(this, wxID_ANY);
  m_search->ShowCancelButton(true);
  m_search->SetDescriptiveText(_("Search menu entries or shortcuts"));
  m_search->Bind(wxEVT_TEXT, [this](wxCommandEvent &) {SetFilter(m_search->GetValue());});
  m_search->Bind(wxEVT_SEARCHCTRL_CANCEL_BTN, [this](wxCommandEvent &) {
    m_search->Clear();
    SetFilter({});
  });
  vbox->Add(m_search, wxSizerFlags().Expand().Border(wxLEFT | wxRIGHT, border));

  m_list = new wxListView(this, wxID_ANY, wxDefaultPosition, wxDefaultSize,
                          wxLC_REPORT | wxLC_SINGLE_SEL);
  m_list->AppendColumn(_("Menu entry"));
  m_list->AppendColumn(_("Keyboard shortcut"));
  m_list->AppendColumn(_("Default"));
  m_list->SetMinSize(wxSize(-1, 250 * GetContentScaleFactor()));
  m_list->Bind(wxEVT_LIST_ITEM_ACTIVATED, [this](wxListEvent &) {EditSelectedShortcut();});
  m_list->Bind(wxEVT_KEY_DOWN, &MenuShortcutsPanel::OnKey, this);
  vbox->Add(m_list, wxSizerFlags(1).Expand().Border(wxALL, border));

  wxBoxSizer *buttons = new wxBoxSizer(wxHORIZONTAL);
  wxButton *edit = new wxButton(this, wxID_ANY, _("Keyboard shortcut..."));
  edit->Bind(wxEVT_BUTTON, [this](wxCommandEvent &) {EditSelectedShortcut();});
  buttons->Add(edit, wxSizerFlags().Border(wxRIGHT, border));
  wxButton *reset = new wxButton(this, wxID_ANY, _("Default"));
  reset->Bind(wxEVT_BUTTON, [this](wxCommandEvent &) {ResetToDefault(SelectedRow());});
  buttons->Add(reset, wxSizerFlags().Border(wxRIGHT, border));
  wxButton *resetAll = new wxButton(this, wxID_ANY, _("All defaults"));
  resetAll->Bind(wxEVT_BUTTON, [this](wxCommandEvent &) {ResetAll();});
  buttons->Add(resetAll);
  vbox->Add(buttons, wxSizerFlags().Border(wxLEFT | wxRIGHT | wxBOTTOM, border));

  SetSizer(vbox);
  SetFilter({});
  m_list->SetColumnWidth(pathColumn, wxLIST_AUTOSIZE);
  m_list->SetColumnWidth(menuShortcutColumn, 150 * GetContentScaleFactor());
  m_list->SetColumnWidth(defaultColumn, 150 * GetContentScaleFactor());
}

void MenuShortcutsPanel::SetFilter(const wxString &text) {
  m_filter = text.Lower();
  m_visible.clear();
  for (size_t i = 0; i < m_rows.size(); ++i) {
    const Row &row = m_rows[i];
    if (m_filter.IsEmpty() || row.path.Lower().Contains(m_filter) ||
        ShortcutText(row.shortcut).Lower().Contains(m_filter))
      m_visible.push_back(i);
  }
  Fill();
}

void MenuShortcutsPanel::Fill() {
  const size_t selected = SelectedRow();
  m_list->Freeze();
  m_list->DeleteAllItems();
  const wxFont bold = m_list->GetFont().Bold();
  for (size_t i = 0; i < m_visible.size(); ++i) {
    const Row &row = m_rows[m_visible[i]];
    const long item = m_list->InsertItem(static_cast<long>(i), row.path);
    m_list->SetItem(item, menuShortcutColumn, ShortcutText(row.shortcut));
    m_list->SetItem(item, defaultColumn, ShortcutText(row.defaultShortcut));
    // The ones the user changed stand out
    if (!wxm::SameShortcut(row.shortcut, row.defaultShortcut) &&
        !(row.shortcut.IsEmpty() && row.defaultShortcut.IsEmpty()))
      m_list->SetItemFont(item, bold);
    if (m_visible[i] == selected) {
      m_list->Select(item);
      m_list->Focus(item);
    }
  }
  m_list->Thaw();
}

size_t MenuShortcutsPanel::SelectedRow() const {
  const long item = m_list->GetFirstSelected();
  if ((item < 0) || (static_cast<size_t>(item) >= m_visible.size()))
    return m_rows.size();
  return m_visible[static_cast<size_t>(item)];
}

void MenuShortcutsPanel::SetShortcut(size_t row, const wxString &shortcut) {
  if (row >= m_rows.size())
    return;
  if (!shortcut.IsEmpty())
    for (size_t i = 0; i < m_rows.size(); ++i) {
      Row &other = m_rows[i];
      if ((i == row) || !wxm::SameShortcut(other.shortcut, shortcut))
        continue;
      other.shortcut.Clear();
      // Losing its own default needs storing only while it is taken, which
      // RowsFor() works out; any other shortcut is gone for good.
      other.user = !other.defaultShortcut.IsEmpty() &&
        !wxm::SameShortcut(other.defaultShortcut, shortcut);
    }
  m_rows[row].shortcut = shortcut;
  m_rows[row].user = true;
  Fill();
}

void MenuShortcutsPanel::ResetToDefault(size_t row) {
  if (row >= m_rows.size())
    return;
  Row &r = m_rows[row];
  r.user = false;
  r.shortcut = r.defaultShortcut;
  // A user's shortcut elsewhere still wins
  for (size_t i = 0; i < m_rows.size(); ++i)
    if ((i != row) && m_rows[i].user &&
        wxm::SameShortcut(m_rows[i].shortcut, r.shortcut))
      r.shortcut.Clear();
  Fill();
}

void MenuShortcutsPanel::ResetAll() {
  for (auto &row : m_rows) {
    row.user = false;
    row.shortcut = row.defaultShortcut;
  }
  m_unlisted.clear();
  Fill();
}

std::vector<wxm::MenuShortcut> MenuShortcutsPanel::UserShortcuts() const {
  std::vector<wxm::MenuShortcut> shortcuts;
  for (const auto &row : m_rows) {
    if (!row.user)
      continue;
    const bool isDefault = row.shortcut.IsEmpty() ? row.defaultShortcut.IsEmpty() :
      wxm::SameShortcut(row.shortcut, row.defaultShortcut);
    if (!isDefault)
      shortcuts.push_back({row.command, row.shortcut});
  }
  shortcuts.insert(shortcuts.end(), m_unlisted.begin(), m_unlisted.end());
  return shortcuts;
}

void MenuShortcutsPanel::Write(Configuration *configuration) const {
  configuration->MenuShortcuts(UserShortcuts());
}

wxString MenuShortcutsPanel::UsageOf(const wxString &rawShortcut, size_t row) const {
  if (wxm::MightTypeACharacter(rawShortcut))
    return _("On some keyboards Ctrl+Alt is how a character like @ or { is "
             "typed. If that is one on yours, it will run the menu entry "
             "instead.");
  for (size_t i = 0; i < m_rows.size(); ++i)
    if ((i != row) && wxm::SameShortcut(m_rows[i].shortcut, rawShortcut))
      return wxString::Format(
        _("The menu entry \"%s\" has this shortcut now; it will lose it."),
        m_rows[i].path);
  for (const auto &entry : m_symbolShortcuts)
    if (wxm::SameShortcut(entry.shortcut, rawShortcut))
      return wxString::Format(
        _("This shortcut types %s, too. Which of the two it does depends on "
          "the operating system."), entry.symbol);
  return {};
}

void MenuShortcutsPanel::EditSelectedShortcut() {
  const size_t row = SelectedRow();
  if (row >= m_rows.size())
    return;
  SymbolShortcutDialog::Texts texts;
  texts.heading = m_rows[row].path;
  texts.headingScale = 1.5;
  texts.prompt = _("Press the keys that should run this menu entry.\n"
                   "The combination needs Ctrl or Alt, or a function key.");
  SymbolShortcutDialog dialog(this, texts, m_rows[row].shortcut,
                              [this, row](const wxString &raw) {return UsageOf(raw, row);});
  if (dialog.ShowModal() == wxID_OK)
    SetShortcut(row, dialog.GetShortcut());
}

void MenuShortcutsPanel::OnKey(wxKeyEvent &event) {
  if ((event.GetKeyCode() == WXK_DELETE) || (event.GetKeyCode() == WXK_BACK)) {
    if (const size_t row = SelectedRow(); row < m_rows.size())
      SetShortcut(row, {});
    return;
  }
  event.Skip();
}
