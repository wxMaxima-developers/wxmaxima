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
  Declares PageSettingsPanel, the controls that edit a wxm::PageSettings,
  and PageSettingsDialog, which edits the current document's.
*/

#ifndef PAGESETTINGSPANEL_H
#define PAGESETTINGSPANEL_H

#include "precomp.h"
#include "graphical_io/PageSettings.h"
#include <wx/panel.h>
#include <wx/dialog.h>
#include <optional>
#include <vector>

class wxCheckBox;
class wxChoice;
class wxRadioBox;
class wxSpinCtrlDouble;

/*! The controls that edit page settings: paper, orientation, margins, scale

  Used twice by the configuration dialog's "Page settings" tab (for the
  default settings and for the current document's) and by the Edit menu's
  PageSettingsDialog.

  The variant for a document has a "Use the default page settings" checkbox
  on top: a document can have settings of its own or none (then it is
  printed with the default ones, Configuration::PageSettingsInUse()).
*/
class PageSettingsPanel : public wxPanel
{
public:
  /*!
    \param forDocument Show the "Use the default page settings" checkbox?
    \param defaults    What the controls show while that checkbox is ticked,
                       and what they start from when it is unticked.
  */
  PageSettingsPanel(wxWindow *parent, bool forDocument,
                    const wxm::PageSettings &defaults = wxm::PageSettings());

  //! Shows these settings in the controls (and unticks "Use the default...")
  void SetSettings(const wxm::PageSettings &settings);
  //! The settings the controls show
  wxm::PageSettings GetSettings() const;

  /*! Shows a document's settings: std::nullopt ticks "Use the default
      page settings" (only for a panel made with forDocument) */
  void SetDocumentSettings(const std::optional<wxm::PageSettings> &settings);
  //! A document's settings: std::nullopt if it uses the default ones
  std::optional<wxm::PageSettings> GetDocumentSettings() const;

  //! Changes what "Use the default page settings" shows
  void SetDefaults(const wxm::PageSettings &defaults);

private:
  //! Enables or disables the controls by the checkbox, and shows the defaults if it is ticked
  void UpdateEnabled();
  //! The paper sizes the choice offers, in its order
  std::vector<wxPaperSize> m_papers;
  wxm::PageSettings m_defaults;
  //! Only for a document's settings
  wxCheckBox *m_useDefaults = nullptr;
  wxChoice *m_paper = nullptr;
  wxRadioBox *m_orientation = nullptr;
  wxSpinCtrlDouble *m_marginTop = nullptr;
  wxSpinCtrlDouble *m_marginBottom = nullptr;
  wxSpinCtrlDouble *m_marginLeft = nullptr;
  wxSpinCtrlDouble *m_marginRight = nullptr;
  wxSpinCtrlDouble *m_scale = nullptr;
  wxSpinCtrlDouble *m_layoutDpi = nullptr;
};

/*! Edit > Page Settings: the paper the current document is printed on

  The same as the "This document" part of the configuration dialog's
  "Page settings" tab.
*/
class PageSettingsDialog : public wxDialog
{
public:
  PageSettingsDialog(wxWindow *parent, const std::optional<wxm::PageSettings> &document,
                     const wxm::PageSettings &defaults);
  //! The document's settings: std::nullopt if it uses the default ones
  std::optional<wxm::PageSettings> GetDocumentSettings() const
    { return m_panel->GetDocumentSettings(); }

private:
  PageSettingsPanel *m_panel;
};

#endif // PAGESETTINGSPANEL_H
