// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C) 2018 Gunter Königsmann <wxMaxima@physikbuch.de>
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

#include "VariablesPane.h"
#include "../Maxima.h"
#include <memory>
#include <algorithm>

Variablespane::Variablespane(wxWindow *parent, wxWindowID id)
  : wxPanel(parent, id) {
  wxBoxSizer *vbox = new wxBoxSizer(wxVERTICAL);
  m_grid = new wxGrid(this, -1);
  m_grid->BeginBatch();
  m_grid->CreateGrid(1, 2);
  m_grid->SetUseNativeColLabels();
  m_varID_values = wxWindow::NewControlId();
  m_varID_functions = wxWindow::NewControlId();
  m_varID_arrays = wxWindow::NewControlId();
  m_varID_macros = wxWindow::NewControlId();
  m_varID_labels = wxWindow::NewControlId();
  m_varID_myoptions = wxWindow::NewControlId();
  m_varID_rules = wxWindow::NewControlId();
  m_varID_aliases = wxWindow::NewControlId();
  m_varID_structs = wxWindow::NewControlId();
  m_varID_dependencies = wxWindow::NewControlId();
  m_varID_gradefs = wxWindow::NewControlId();
  m_varID_prop = wxWindow::NewControlId();
  m_varID_let_rule_packages = wxWindow::NewControlId();
  m_varID_delete_row = wxWindow::NewControlId();
  m_varID_clear = wxWindow::NewControlId();

  wxGridCellAttr *attr0, *attr1;
  attr0 = new wxGridCellAttr;
  m_grid->SetColAttr(0, attr0);
  m_grid->SetColLabelValue(0, _("Variable"));
  attr1 = new wxGridCellAttr;
  //  attr1->SetReadOnly();
  m_grid->SetColAttr(1, attr1);
  m_grid->SetColLabelValue(1, _("Contents"));
  m_rightClickRow = -1;
  m_grid->Bind(wxEVT_GRID_CELL_CHANGED, &Variablespane::OnTextChange, this);
  m_grid->Bind(wxEVT_GRID_CELL_CHANGING, &Variablespane::OnTextChanging, this);
  m_grid->Bind(wxEVT_GRID_CELL_RIGHT_CLICK, &Variablespane::OnRightClick, this);
  m_grid->Bind(wxEVT_MENU, &Variablespane::InsertMenu, this);
  m_grid->Bind(wxEVT_KEY_DOWN, &Variablespane::OnKey, this);
  //  Connect(wxEVT_CHAR,
  //          wxKeyEventHandler(Variablespane::OnChar),
  //          nullptr, this);
  m_grid->HideRowLabels();
  m_grid->EnableDragCell();
  m_grid->EndBatch();
  vbox->Add(m_grid, wxSizerFlags(10).Expand());
  SetMinSize(wxSize(wxSystemSettings::GetMetric(wxSYS_SCREEN_X) / 10,
                    wxSystemSettings::GetMetric(wxSYS_SCREEN_Y) / 10));
  SetSizer(vbox);
  FitInside();
}

void Variablespane::OnChar(wxKeyEvent &event) {
  wxChar txt(event.GetUnicodeKey());
  if ((wxIsprint(txt)) && (m_grid->GetGridCursorRow() >= 0)) {
    m_grid->SetCellValue(m_grid->GetGridCursorRow(), 0, wxString(txt));
    m_grid->GoToCell(m_grid->GetGridCursorRow(), 0);
    m_grid->ShowCellEditControl();
    m_grid->EnableCellEditControl();
  }
}

void Variablespane::OnKey(wxKeyEvent &event) {
  switch (event.GetKeyCode()) {
  case WXK_DELETE:
  case WXK_NUMPAD_DELETE: {
    if (m_grid->GetNumberRows() > 1) {
      m_grid->BeginBatch();
      wxArrayInt selectedRows = m_grid->GetSelectedRows();
      selectedRows.Sort(CompareInt);

      if (!selectedRows.IsEmpty()) {
        int offset = 0;
        for (const auto &i: selectedRows) {
          m_grid->DeleteRows(i - offset);
          offset++;
        }
      } else {
        m_grid->DeleteRows(m_grid->GetGridCursorRow());
      }
      wxGridEvent evt(wxID_ANY, wxEVT_GRID_CELL_CHANGED, this,
                      m_grid->GetNumberRows() - 1, 0);
      OnTextChange(evt);
      m_grid->EndBatch();
    }
    break;
  }
  default:
    event.Skip();
  }
}

void Variablespane::InsertMenu(wxCommandEvent &event) {
  wxString varname;
  if(event.GetId() == m_varID_values)
    varname = "values";
  else if(event.GetId() == m_varID_functions)
    varname = "functions";
  else if(event.GetId() == m_varID_arrays)
    varname = "arrays";
  else if(event.GetId() == m_varID_myoptions)
    varname = "myoptions";
  else if(event.GetId() == m_varID_rules)
    varname = "rules";
  else if(event.GetId() == m_varID_aliases)
    varname = "aliases";
  else if(event.GetId() == m_varID_structs)
    varname = "structures";
  else if(event.GetId() == m_varID_labels)
    varname = "labels";
  else if(event.GetId() == m_varID_dependencies)
    varname = "dependencies";
  else if(event.GetId() == m_varID_gradefs)
    varname = "gradefs";
  else if(event.GetId() == m_varID_prop)
    varname = "props";
  else if(event.GetId() == m_varID_macros)
    varname = "macros";
  else if(event.GetId() == m_varID_let_rule_packages)
    varname = "let_rule_packages";
  else if(event.GetId() == m_varID_clear)
    Clear();
  else if(event.GetId() == EventIDs::popid_var_addAll) {
    wxMenuEvent *VarAddEvent = new wxMenuEvent(wxEVT_MENU, EventIDs::popid_var_addAll);
    const wxWindow *top = this;
    while (top->GetParent())
      top = top->GetParent();
    top->GetEventHandler()->QueueEvent(VarAddEvent);
  }
  else if(event.GetId() == m_varID_delete_row) {
    if ((m_rightClickRow >= 0) && (m_rightClickRow < m_grid->GetNumberRows())) {
      m_grid->DeleteRows(m_rightClickRow);
      wxGridEvent evt(wxID_ANY, wxEVT_GRID_CELL_CHANGED, this, m_rightClickRow,
                      0);
      OnTextChange(evt);
    }
  }
  m_grid->SetCellValue(m_grid->GetNumberRows() - 1, 0, varname);
  wxGridEvent evt(wxID_ANY, wxEVT_GRID_CELL_CHANGED, this,
                  m_grid->GetNumberRows() - 1, 0);
  OnTextChange(evt);
  event.Skip();
}

void Variablespane::OnRightClick(wxGridEvent &event) {
  m_rightClickRow = event.GetRow();
  m_vars.clear();
  for (std::size_t i = 0;
       (m_grid->GetNumberRows() > 0) && (i < static_cast<std::size_t>(m_grid->GetNumberRows())); i++)
    m_vars[m_grid->GetCellValue(i, 0)] = 1;

  std::unique_ptr<wxMenu> popupMenu(new wxMenu);
  if (m_vars["dependencies"] != 1)
    popupMenu->Append(m_varID_dependencies, _("List of functional dependencies"),
                      wxEmptyString, wxITEM_NORMAL);
  if (m_vars["values"] != 1)
    popupMenu->Append(m_varID_values, _("List of user variables"), wxEmptyString,
                      wxITEM_NORMAL);
  if (m_vars["functions"] != 1)
    popupMenu->Append(m_varID_functions, _("List of user functions"),
                      wxEmptyString, wxITEM_NORMAL);
  if (m_vars["arrays"] != 1)
    popupMenu->Append(m_varID_arrays, _("List of arrays"), wxEmptyString,
                      wxITEM_NORMAL);
  if (m_vars["myoptions"] != 1)
    popupMenu->Append(m_varID_myoptions, _("List of changed options"),
                      wxEmptyString, wxITEM_NORMAL);
  if (m_vars["rules"] != 1)
    popupMenu->Append(m_varID_rules, _("List of user rules"), wxEmptyString,
                      wxITEM_NORMAL);
  if (m_vars["aliases"] != 1)
    popupMenu->Append(m_varID_aliases, _("List of user aliases"), wxEmptyString,
                      wxITEM_NORMAL);
  if (m_vars["structures"] != 1)
    popupMenu->Append(m_varID_structs, _("List of structs"), wxEmptyString,
                      wxITEM_NORMAL);
  if (m_vars["labels"] != 1)
    popupMenu->Append(m_varID_labels, _("List of labels"), wxEmptyString,
                      wxITEM_NORMAL);
  if (m_vars["gradefs"] != 1)
    popupMenu->Append(m_varID_gradefs, _("List of user-defined derivatives"),
                      wxEmptyString, wxITEM_NORMAL);
  if (m_vars["props"] != 1)
    popupMenu->Append(m_varID_prop, _("List of user-defined properties"),
                      wxEmptyString, wxITEM_NORMAL);
  if (m_vars["macros"] != 1)
    popupMenu->Append(m_varID_macros, _("List of user-defined macros"),
                      wxEmptyString, wxITEM_NORMAL);
  if (m_vars["let_rule_packages"] != 1)
    popupMenu->Append(m_varID_let_rule_packages,
                      _("List of user-defined let rule packages"),
                      wxEmptyString, wxITEM_NORMAL);
  popupMenu->AppendSeparator();
  if (m_grid->GetGridCursorRow() >= 0) {
    popupMenu->Append(m_varID_delete_row, _("Remove"), wxEmptyString,
                      wxITEM_NORMAL);
  }

  if (m_grid->GetNumberRows() > 2) {
    popupMenu->Append(m_varID_clear, _("Remove all"), wxEmptyString,
                      wxITEM_NORMAL);
  }
  popupMenu->Append(EventIDs::popid_var_addAll, _("Add all"), wxEmptyString, wxITEM_NORMAL);

  if (popupMenu->GetMenuItemCount() > 0)
    PopupMenu(popupMenu.get());
}

void Variablespane::OnTextChanging(wxGridEvent &event) {
  // Setting the 2nd column to "Read-only" prevents copy-and-paste.
  // Preventing edits is therefore perhaps better for our purposes.
  if (event.GetCol() == 1) {
    event.Veto();
    return;
  }
}

void Variablespane::OnTextChange(wxGridEvent &event) {
  if (m_grid->GetNumberRows() == 0)
    // Every row was deleted. The empty one new names are entered in is needed.
    m_grid->AppendRows();
  if ((event.GetRow() >= m_grid->GetNumberRows()) || (event.GetRow() < 0)) {
    // The last row was deleted
    if (m_grid->GetCellValue(m_grid->GetNumberRows() - 1, 0) != wxEmptyString)
      m_grid->AppendRows();
    return;
  }
  m_grid->BeginBatch();
  if (IsValidVariable(m_grid->GetCellValue(event.GetRow(), 0))) {
    m_grid->SetCellValue(event.GetRow(), 1, wxS(""));
    m_grid->SetCellTextColour(event.GetRow(), 0, m_grid->GetDefaultCellTextColour());
  } else {
    if (m_grid->GetCellValue(event.GetRow(), 0) != wxEmptyString) {
      m_grid->SetCellTextColour(event.GetRow(), 0, *wxRED);
      m_grid->SetCellTextColour(event.GetRow(), 1, *wxLIGHT_GREY);
      m_grid->SetCellValue(event.GetRow(), 1, _("(Not a valid variable name)"));
      m_grid->RefreshAttr(event.GetRow(), 1);
    }
  }
  m_grid->RefreshAttr(event.GetRow(), 0);

  if (m_grid->GetCellValue(m_grid->GetNumberRows() - 1, 0) != wxEmptyString)
    m_grid->AppendRows();
  else
    for (int i = 0; i < m_grid->GetNumberRows() - 1; i++)
      if (m_grid->GetCellValue(i, 0) == wxEmptyString)
        m_grid->DeleteRows(i);
  wxMenuEvent *VarReadEvent = new wxMenuEvent(wxEVT_MENU, EventIDs::popid_var_newVar);
  const wxWindow *top = this;
  while (top->GetParent())
    top = top->GetParent();
  top->GetEventHandler()->QueueEvent(VarReadEvent);

  // Avoid introducing a cell with the same name twice.
  m_vars.clear();
  for (int i = 0; i < m_grid->GetNumberRows(); i++) {
    if (i != event.GetRow())
      m_vars[m_grid->GetCellValue(i, 0)] = i + 1;
  }
  int identicalVar = m_vars[m_grid->GetCellValue(event.GetRow(), 0)];
  if (identicalVar > 0) {
    wxEventBlocker blocker(this);
    m_grid->DeleteRows(identicalVar - 1);
  }
  m_grid->EndBatch();
}

void Variablespane::VariableValue(const wxString &var, const wxString &val) {
  for (int i = 0; i < m_grid->GetNumberRows(); i++)
    if (m_grid->GetCellValue(i, 0) == UnescapeVarname(var)) {
      m_grid->SetCellTextColour(i, 1, m_grid->GetDefaultCellTextColour());
      if (m_grid->GetCellValue(i, 1) != val) {
        m_updateSizeNeeded = true;
        m_grid->SetCellValue(i, 1, val);
      }
      m_grid->RefreshAttr(i, 1);
    }
}

void Variablespane::VariableUndefined(const wxString &var) {
  for (int i = 0; i < m_grid->GetNumberRows(); i++)
    if (m_grid->GetCellValue(i, 0) == UnescapeVarname(var)) {
      m_grid->SetCellTextColour(i, 1, *wxLIGHT_GREY);
      m_grid->SetCellValue(i, 1, _("Undefined"));
      m_grid->RefreshAttr(i, 1);
    }
}

std::vector<wxString> Variablespane::GetEscapedVarnames() {
  std::vector<wxString> retVal;
  for (int i = 0; i < m_grid->GetNumberRows(); i++) {
    wxString var = m_grid->GetCellValue(i, 0);
    if (IsValidVariable(var))
      retVal.push_back(Maxima::MaximaVarnameToLisp(var));
  }
  return retVal;
}

std::vector<wxString> Variablespane::GetVarnames() {
  std::vector<wxString> retVal;
  for (int i = 0; i < m_grid->GetNumberRows(); i++)
    retVal.push_back(m_grid->GetCellValue(i, 0));
  return retVal;
}


std::vector<std::pair<wxString, wxString>> Variablespane::GetWatchedValues() {
  std::vector<std::pair<wxString, wxString>> retVal;
  for (int i = 0; i < m_grid->GetNumberRows(); i++) {
    wxString var = m_grid->GetCellValue(i, 0);
    if (var != wxEmptyString)
      retVal.emplace_back(var, m_grid->GetCellValue(i, 1));
  }
  return retVal;
}

void Variablespane::RemoveWatch(const wxString &var) {
  for (int i = 0; i < m_grid->GetNumberRows(); i++) {
    if (m_grid->GetCellValue(i, 0) == var) {
      // Mirrors OnRightClick()/InsertMenu()'s m_varID_delete_row handling:
      // delete the row, then replay it as a text-change so the trailing
      // always-one-empty-row invariant AddWatch()/OnTextChange() rely on
      // stays intact.
      m_grid->DeleteRows(i);
      wxGridEvent evt(wxID_ANY, wxEVT_GRID_CELL_CHANGED, this,
                      m_grid->GetNumberRows() - 1, 0);
      OnTextChange(evt);
      return;
    }
  }
}

void Variablespane::AddWatchCode(wxString code) {
  m_updateSizeNeeded = true;
  wxString unescapedCode;
  bool escaped = false;
  for (const auto &ch : code) {
    escaped = !escaped && (ch == '\\');
    if (!escaped)
      unescapedCode += ch;
  }
  AddWatch(unescapedCode);
}

void Variablespane::AddWatch(const wxString& watch) {
  m_updateSizeNeeded = true;
  m_grid->BeginBatch();
  m_grid->SetCellValue(m_grid->GetNumberRows() - 1, 0, watch);
  wxGridEvent evt(wxID_ANY, wxEVT_GRID_CELL_CHANGED, this,
                  m_grid->GetNumberRows() - 1, 0);
  OnTextChange(evt);
  m_grid->EndBatch();
}

wxString Variablespane::UnescapeVarname(wxString var) {
  if (var.StartsWith(wxS("$")))
    var = var.Right(var.Length() - 1);
  else
    var = "?" + var;
  return var;
}

bool Variablespane::IsValidVariable(wxString var) {
  if(!std::all_of(var.begin(), var.end(), wxIsprint))
    return false;

  if (var == wxEmptyString)
    return false;
  if ((var.at(0) >= '0') && (var.at(0) <= '9'))
    return false;
  if (var.Contains(":"))
    return false;
  return true;
}

void Variablespane::UpdateSize() {
  if (m_updateSizeNeeded) {
    m_updateSizeNeeded = false;
    m_grid->AutoSize();
    Layout();
  }
}

void Variablespane::ResetValues() {
  for (int i = 0; i < m_grid->GetNumberRows(); i++) {
    if (m_grid->GetCellValue(i, 0) != wxEmptyString) {
      m_grid->SetCellTextColour(i, 1, *wxLIGHT_GREY);
      m_grid->SetCellValue(i, 1, _("Undefined"));
      m_grid->RefreshAttr(i, 1);
    } else
      m_grid->SetCellValue(i, 1, wxS(""));
  }
}

void Variablespane::Clear() {
  m_updateSizeNeeded = true;
  while (m_grid->GetNumberRows() > 1)
    m_grid->DeleteRows(0);
}

Variablespane::~Variablespane() = default;
