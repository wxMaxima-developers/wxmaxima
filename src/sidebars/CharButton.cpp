// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C) 2009-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2014-2016 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file defines the class CharacterButton

  This file contains the definition of the class CharacterButton that allows to
  select arbitrary unicode symbols.
*/

#include "CharButton.h"
#if wxUSE_ACCESSIBILITY
#include <wx/access.h>
#endif
#include "UnicodeSidebar.h"
#include "EventIDs.h"
#include "dialogs/SymbolShortcutDialog.h"
#include <wx/menu.h>
#include <wx/sizer.h>
#include <wx/dcbuffer.h>
#include <wx/settings.h>

void CharButton::MouseOverTextIs(bool mouseOver) {
  if (m_mouseOverText != mouseOver) {
    m_mouseOverText = mouseOver;
    m_backgroundColorChangeNeeded = true;
    Bind(wxEVT_IDLE, &CharButton::OnIdleEvent, this);
  }
}

void CharButton::MouseOverPanelIs(bool mouseOver) {
  if (m_mouseOverPanel != mouseOver) {
    m_mouseOverPanel = mouseOver;
    m_backgroundColorChangeNeeded = true;
    Bind(wxEVT_IDLE, &CharButton::OnIdleEvent, this);
  }
}

void CharButton::MouseOverPanel(wxMouseEvent &event) {
  // The shortcut may have changed since the tooltip was made.
  UpdateToolTip();
  MouseOverPanelIs();
  event.Skip();
}
void CharButton::MouseLeftPanel(wxMouseEvent &event) {
  MouseOverPanelIs(false);
  event.Skip();
}
void CharButton::MouseOverText(wxMouseEvent &event) {
  UpdateToolTip();
  MouseOverTextIs();
  event.Skip();
}
void CharButton::MouseLeftText(wxMouseEvent &event) {
  MouseOverTextIs(false);
  event.Skip();
}

void CharButton::OnIdleEvent(wxIdleEvent &event) {
  Unbind(wxEVT_IDLE, &CharButton::OnIdleEvent, this);
  if (!m_backgroundColorChangeNeeded)
    return;
  m_backgroundColorChangeNeeded = false;
  if ((m_mouseOverPanel) || (m_mouseOverText))
    SetBackgroundColour(wxSystemSettings::GetColour(wxSYS_COLOUR_HIGHLIGHT));
  else {
#ifdef __WXQT__
    // wxQt ignores the reset to the default background below: our panel
    // tells Qt it paints its whole area itself (wxBG_STYLE_ERASE, hence
    // Qt::WA_OpaquePaintEvent), but wxQt only clears it while an explicit
    // background colour is set. So the highlight stayed on screen after the
    // mouse had left. Setting the colour the button sits on explicitly makes
    // wxQt paint over it.
    SetBackgroundColour(GetParent()->GetBackgroundColour());
#else
    // An invalid color means "the default background"
    SetBackgroundColour(wxColour());
#endif
  }
  event.Skip();
}

void CharButton::CharButtonPressed(wxMouseEvent &WXUNUSED(event)) {
  ActivateButton();
}

void CharButton::ActivateButton() {
  if (m_symbol.IsEmpty())
    return;
  // The id is the first character, for handlers that predate symbols made of
  // several characters; the whole symbol travels as the event's string.
  wxWindow *const worksheet = m_worksheet;
  if (!worksheet)
    return;
  wxCommandEvent *ev = new wxCommandEvent(
    SIDEBARKEYEVENT, static_cast<wxWindowID>(m_symbol[0].GetValue()));
  ev->SetString(m_symbol);
  worksheet->GetEventHandler()->QueueEvent(ev);
}

CharButton *CharButton::FromEventObject(wxObject *object) {
  wxWindow *window = wxDynamicCast(object, wxWindow);
  while (window) {
    if (CharButton *button = dynamic_cast<CharButton *>(window))
      return button;
    // Only the button's own text counts, not whatever panel it sits on.
    if (!wxDynamicCast(window, wxStaticText))
      return nullptr;
    window = window->GetParent();
  }
  return nullptr;
}

bool CharButton::EditShortcut(wxWindow *parent, Configuration *configuration,
                              const wxString &symbol) {
  const wxString old = configuration->ShortcutForSymbol(symbol);
  SymbolShortcutDialog dialog(
    parent, symbol, old,
    SymbolShortcutDialog::MakeUsageLookup(parent, configuration->SymbolShortcuts(),
                                          symbol));
  if ((dialog.ShowModal() != wxID_OK) || (dialog.GetShortcut() == old))
    return false;
  configuration->SetShortcutForSymbol(symbol, dialog.GetShortcut());
  configuration->WriteSymbolShortcuts();
  return true;
}

wxString CharButton::AppendShortcutMenuItem(wxMenu *menu, const wxMouseEvent &event) {
  const CharButton *button = FromEventObject(event.GetEventObject());
  if (!button)
    return {};
  const wxString shortcut =
    button->m_configuration->ShortcutForSymbol(button->GetSymbol());
  // Not as "\t<shortcut>": that would make it the menu entry's accelerator.
  const wxString label = shortcut.IsEmpty() ?
    wxString::Format(_("Keyboard shortcut for %s..."), button->GetSymbol()) :
    wxString::Format(_("Keyboard shortcut for %s (%s)..."), button->GetSymbol(),
                     wxm::ShortcutForDisplay(shortcut));
  menu->Append(EventIDs::menu_symbolShortcut, label);
  return button->GetSymbol();
}

void CharButton::UpdateToolTip() {
  const wxString shortcut = m_configuration->ShortcutForSymbol(m_symbol);
  wxString toolTip = m_toolTipBase;
  if (!shortcut.IsEmpty()) {
    if (!toolTip.IsEmpty())
      toolTip += wxS("\n");
    toolTip += wxString::Format(_("Keyboard shortcut: %s"),
                                wxm::ShortcutForDisplay(shortcut));
  }
  if (toolTip == m_toolTip)
    return;
  m_toolTip = toolTip;
  SetToolTip(toolTip);
  m_buttonText->SetToolTip(toolTip);
}

#if wxUSE_ACCESSIBILITY
// A CharButton is a wxPanel wrapping a wxStaticText, so screen readers would
// otherwise see it as an unnamed "pane" containing a piece of text rather than a
// button. This accessible presents it as a single push button whose name is the
// symbol's description ("Greek small letter alpha", ...) and which can be
// activated -- exactly what the mouse does.
class CharButtonAccessible : public wxAccessible {
public:
  explicit CharButtonAccessible(CharButton *button)
    : wxAccessible(button), m_button(button) {}

  wxAccStatus GetChildCount(int *childCount) override {
    if (!childCount)
      return wxACC_FAIL;
    *childCount = 0; // a leaf button, not a pane containing a static text
    return wxACC_OK;
  }

  wxAccStatus GetName(int childId, wxString *name) override {
    if (!name || (childId != 0))
      return wxACC_FAIL;
    *name = m_button->GetAccessibleLabel();
    return name->IsEmpty() ? wxACC_NOT_IMPLEMENTED : wxACC_OK;
  }

  wxAccStatus GetRole(int childId, wxAccRole *role) override {
    if (!role || (childId != 0))
      return wxACC_FAIL;
    *role = wxROLE_SYSTEM_PUSHBUTTON;
    return wxACC_OK;
  }

  wxAccStatus GetState(int childId, long *state) override {
    if (!state || (childId != 0))
      return wxACC_FAIL;
    *state = wxACC_STATE_SYSTEM_FOCUSABLE;
    return wxACC_OK;
  }

  wxAccStatus GetDefaultAction(int childId, wxString *actionName) override {
    if (!actionName || (childId != 0))
      return wxACC_FAIL;
    *actionName = _("Press");
    return wxACC_OK;
  }

  wxAccStatus DoDefaultAction(int childId) override {
    if (childId != 0)
      return wxACC_FAIL;
    m_button->ActivateButton();
    return wxACC_OK;
  }

private:
  CharButton *m_button;
};
#endif // wxUSE_ACCESSIBILITY

void CharButton::UpdateMinSize() {
  // GetTextExtent() of the window itself, not of a wxClientDC: this also runs
  // from the constructor, before the window has ever been shown, and a client
  // DC of a not-yet-realized window is not something every port can provide.
  wxSize size = GetTextExtent(m_symbol);
  wxSize minSize = GetTextExtent(wxS("M"));
  minSize.x *= 1.5;
  minSize.y *= 1.5;
  size.x += 2 * GetContentScaleFactor();
  size.y += 2 * GetContentScaleFactor();
  if (minSize.x < minSize.y)
    minSize.x = minSize.y;
  if (minSize.x > size.x)
    size.x = minSize.x;
  if (minSize.y > size.y)
    size.y = minSize.y;
  if (size != GetMinSize())
    SetMinSize(size);
}

void CharButton::OnSize(wxSizeEvent &event) {
  // Kept up to date here, too, as the font or the scale factor can change
  // after construction (moving the window to a screen with a different DPI).
  UpdateMinSize();
  event.Skip();
}

CharButton::CharButton(wxWindow *parent, wxm::CurrentTarget<wxWindow> worksheet,
                       wxm::CurrentTarget<Configuration> config, const Definition &def,
                       bool forceShow)
  : wxPanel(parent, wxID_ANY), m_symbol(def.symbol), m_configuration(std::move(config)),
    m_description(def.description), m_worksheet(std::move(worksheet)) {
  Bind(wxEVT_SIZE, &CharButton::OnSize, this);
  wxBoxSizer *sizer = new wxBoxSizer(wxHORIZONTAL);
  m_buttonText = new wxStaticText(this, -1, m_symbol);
  sizer->AddStretchSpacer(1);
  sizer->Add(m_buttonText, 0, wxALIGN_CENTER_VERTICAL);
  sizer->AddStretchSpacer(1);
  SetSizer(sizer);
  FitInside();
  // Know our size right away rather than only once the first size event
  // arrives: the sidebar computes how many rows its wrapped buttons need from
  // their sizes as soon as it gets its own first size event. wxQt delivers the
  // size events of a hidden window only once it is shown, the parent's before
  // its children's -- so with the min size set only in OnSize() the sidebar
  // laid its rows out for buttons smaller than they turned out to be, and
  // nothing re-laid it out until the user resized it.
  UpdateMinSize();
  Bind(wxEVT_LEFT_UP, &CharButton::CharButtonPressed, this);
  Bind(wxEVT_IDLE, &CharButton::OnIdleEvent, this);
  Bind(wxEVT_ENTER_WINDOW, &CharButton::MouseOverPanel, this);
  Bind(wxEVT_LEAVE_WINDOW, &CharButton::MouseLeftPanel, this);
  m_buttonText->Bind(wxEVT_ENTER_WINDOW, &CharButton::MouseOverText, this);
  m_buttonText->Bind(wxEVT_LEAVE_WINDOW, &CharButton::MouseLeftText, this);
  m_buttonText->Bind(wxEVT_LEFT_UP, &CharButton::CharButtonPressed, this);
  // A combining mark draws on top of the character before it, so whether the
  // symbol can be shown is decided by its first character.
  const wxUniChar firstChar = m_symbol.IsEmpty() ? wxUniChar(' ') : m_symbol[0];
  if (!(forceShow || m_configuration->FontRendersChar(firstChar))) {
    Hide();
  }

  wxFont mathFont =
    m_configuration->GetStyle(TS_MATH)->GetFont();
  wxFont textFont =
    m_configuration->GetStyle(TS_CODE_DEFAULT)->GetFont();
  if (((!mathFont.IsOk()) ||
       m_configuration->FontRendersChar(firstChar, mathFont)) ||
      ((!textFont.IsOk()) ||
       m_configuration->FontRendersChar(firstChar, textFont))) {
    m_toolTipBase = m_description;
  } else {
    m_buttonText->SetForegroundColour(wxColor(128, 128, 128));
    m_toolTipBase = m_description + wxS("\n") +
      _("(Might not be displayed correctly in at least one of the "
        "worksheet fonts)");
  }
  UpdateToolTip();
#if wxUSE_ACCESSIBILITY
  // Present this panel-with-a-static-text as a single named push button to
  // screen readers (the window takes ownership of the accessible).
  SetAccessible(new CharButtonAccessible(this));
#endif
}
