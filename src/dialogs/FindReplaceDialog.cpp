// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C)      2016 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file defines the class FindReplaceDialog

  FindReplaceDialog is the find/replace dialog
*/

#include "FindReplaceDialog.h"
#include "PersistentTLW.h"
#include "cells/EditorCell.h"
#include <wx/persist/toplevel.h>

FindReplaceDialog::FindReplaceDialog(wxWindow *parent,
                                     FindReplacePane::FindReplaceData *data,
                                     const wxString &title,
                                     FindReplaceDialog **pointerToDialogue, int style,
                                     bool searchOnly)
  : wxDialog() {
  SetBackgroundStyle(wxBG_STYLE_PAINT);
  Create(parent, wxID_ANY, title, wxDefaultPosition, wxDefaultSize,
         style);
  m_pointerToDialogue = pointerToDialogue;
  if(m_pointerToDialogue != nullptr)
    *m_pointerToDialogue = this;
  m_contents = new FindReplacePane(this, data, searchOnly);
  wxBoxSizer *vbox = new wxBoxSizer(wxVERTICAL);
  vbox->Add(m_contents, wxSizerFlags().Expand());
  SetSizerAndFit(vbox);
  // Remember how wide the user wanted the dialogue to be the last time it was
  // used.
  if (m_windowPos != wxDefaultPosition)
    SetPosition(m_windowPos);
  if (m_windowSize.x > 0)
    SetSize(wxSize(m_windowSize.x, GetSize().y));
  // The dialog's height is fully determined by its contents, so vertical
  // resizing only adds useless empty space. Pin the height (min == max) while
  // leaving the width free, so the resize border still allows widening.
  SetSizeHints(wxSize(GetSizer()->GetMinSize().GetWidth(), GetSize().GetHeight()),
               wxSize(wxDefaultCoord, GetSize().GetHeight()));
  // A search-only dialog is smaller than the full one: don't let the one
  // restore the other's remembered size.
  SetName(searchOnly ? "SearchOnlyFindDialog" : "FindDialog");
  wxm::RegisterAndRestore(this);

  Bind(wxEVT_ACTIVATE, &FindReplaceDialog::OnActivateEvent, this);
  Bind(wxEVT_CHAR_HOOK, &FindReplaceDialog::OnKeyDown, this);
}

FindReplaceDialog::~FindReplaceDialog()
{
  // The persistence manager saves the dialog's size and position when it
  // gets the destroy event, and treats the dialog as a wxTopLevelWindow
  // then. wxWidgets sends that event from a base class destructor: from
  // ~wxTopLevelWindowGTK/MSW, when this is no whole dialog any more, and on
  // wxQt (3.3) only from ~wxWindow, when it isn't even a wxTopLevelWindow:
  // asking it whether it is maximized then calls whatever the vtable of a
  // plain wxWindow has in that slot, which crashed every dialog on closing.
  // Send the event while this is still a whole dialog. Every dialog that
  // registers with the persistence manager has to do this (checked by the
  // check-persistent-dialogs test).
  SendDestroyEvent();
  ForgetPointerToDialogue();
}

void FindReplaceDialog::ForgetPointerToDialogue() {
  if (m_pointerToDialogue && (*m_pointerToDialogue == this))
    *m_pointerToDialogue = nullptr;
  m_pointerToDialogue = nullptr;
}

bool FindReplaceDialog::Destroy() {
  ForgetPointerToDialogue();
  return wxDialog::Destroy();
}

void FindReplaceDialog::SetFocus() {
  m_contents->SetFocus();
}

void FindReplaceDialog::OnKeyDown(wxKeyEvent &event) {
  if (event.GetKeyCode() == WXK_ESCAPE)
    Close();
  else
    event.Skip();
}

void FindReplaceDialog::OnActivateEvent(wxActivateEvent &event) {
  event.Skip();
  if (!IsShown())
    return;
    
  if (event.GetActive())
    {
      SetTransparent(255);
      CallAfter([this] { m_contents->SetFocus(); });
    }
  else
    SetTransparent(180);
}

wxSize FindReplaceDialog::m_windowSize = wxDefaultSize;
wxPoint FindReplaceDialog::m_windowPos = wxDefaultPosition;
