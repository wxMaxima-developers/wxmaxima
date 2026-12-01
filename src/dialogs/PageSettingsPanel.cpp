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
  Defines PageSettingsPanel and PageSettingsDialog.
*/

#include "PageSettingsPanel.h"

#include <wx/checkbox.h>
#include <cmath>
#include <wx/choice.h>
#include <wx/intl.h>
#include <wx/paper.h>
#include <wx/radiobox.h>
#include <wx/sizer.h>
#include <wx/spinctrl.h>
#include <wx/statbox.h>
#include <wx/stattext.h>

#include <algorithm>

PageSettingsPanel::PageSettingsPanel(wxWindow *parent, bool forDocument,
                                     const wxm::PageSettings &defaults)
  : wxPanel(parent, wxID_ANY), m_defaults(defaults) {
  wxBoxSizer *vbox = new wxBoxSizer(wxVERTICAL);
  const int border = FromDIP(5);

  if (forDocument) {
    m_useDefaults = new wxCheckBox(this, wxID_ANY, _("Use the default page settings"));
    m_useDefaults->SetToolTip(
      _("Print this document on the paper the configuration dialog's default "
        "page settings describe. Untick to give the document page settings of "
        "its own, which are saved in it."));
    m_useDefaults->Bind(wxEVT_CHECKBOX, [this](wxCommandEvent &) { UpdateEnabled(); });
    vbox->Add(m_useDefaults, wxSizerFlags().Border(wxALL, border));
  }

  wxFlexGridSizer *grid = new wxFlexGridSizer(2, FromDIP(wxSize(5, 5)));
  grid->AddGrowableCol(1);

  grid->Add(new wxStaticText(this, wxID_ANY, _("Paper:")),
            wxSizerFlags().CenterVertical());
  m_paper = new wxChoice(this, wxID_ANY);
  if (wxThePrintPaperDatabase)
    for (size_t i = 0; i < wxThePrintPaperDatabase->GetCount(); i++) {
      const wxPrintPaperType *type = wxThePrintPaperDatabase->Item(i);
      if (!type || (type->GetId() == wxPAPER_NONE))
        continue;
      m_papers.push_back(type->GetId());
      m_paper->Append(wxGetTranslation(type->GetName()));
    }
  if (m_papers.empty()) {
    m_papers.push_back(wxPAPER_A4);
    m_paper->Append(wxm::PageSettings::PaperName(wxPAPER_A4));
  }
  grid->Add(m_paper, wxSizerFlags().Expand());

  grid->AddSpacer(0);
  const wxString orientations[] = {_("Portrait"), _("Landscape")};
  m_orientation = new wxRadioBox(this, wxID_ANY, _("Orientation"), wxDefaultPosition,
                                 wxDefaultSize, 2, orientations, 1, wxRA_SPECIFY_ROWS);
  grid->Add(m_orientation, wxSizerFlags().Expand());

  const auto addNumber = [&](const wxString &label, double min, double max, double increment,
                             int digits, const wxString &tooltip) {
    grid->Add(new wxStaticText(this, wxID_ANY, label), wxSizerFlags().CenterVertical());
    auto *ctrl = new wxSpinCtrlDouble(this, wxID_ANY, wxEmptyString, wxDefaultPosition,
                                      wxDefaultSize, wxSP_ARROW_KEYS, min, max, min,
                                      increment);
    ctrl->SetDigits(digits);
    ctrl->SetToolTip(tooltip);
    grid->Add(ctrl, wxSizerFlags().Expand());
    return ctrl;
  };
  m_marginTop = addNumber(_("Top margin (mm):"), 0, 100, 1, 0, wxEmptyString);
  m_marginBottom = addNumber(_("Bottom margin (mm):"), 0, 100, 1, 0, wxEmptyString);
  m_marginLeft = addNumber(_("Left margin (mm):"), 0, 100, 1, 0, wxEmptyString);
  m_marginRight = addNumber(_("Right margin (mm):"), 0, 100, 1, 0, wxEmptyString);
  m_scale = addNumber(_("Print scale:"), .1, 4, .1, 2,
                      _("A scale factor for the printout. Helpful for "
                        "printing big equations on small pdf pages."));
  m_layoutDpi = addNumber(_("Measure text for (dpi):"), 72, 4800, 1, 0,
                          _("Text is measured as a printer of this resolution "
                            "would print it, so that the page view, the print "
                            "preview, the printout and the PDF break lines and "
                            "pages in the same places. Your printer's own "
                            "resolution makes printed text fit exactly."));

  vbox->Add(grid, wxSizerFlags().Expand().Border(wxALL, border));
  SetSizerAndFit(vbox);
  SetSettings(defaults);
  if (m_useDefaults) {
    m_useDefaults->SetValue(true);
    UpdateEnabled();
  }
}

void PageSettingsPanel::SetSettings(const wxm::PageSettings &settings) {
  if (m_useDefaults)
    m_useDefaults->SetValue(false);
  const auto paper = std::find(m_papers.begin(), m_papers.end(), settings.paper);
  m_paper->SetSelection((paper != m_papers.end()) ?
                        static_cast<int>(paper - m_papers.begin()) : 0);
  m_orientation->SetSelection((settings.orientation == wxLANDSCAPE) ? 1 : 0);
  m_marginTop->SetValue(settings.marginTop);
  m_marginBottom->SetValue(settings.marginBottom);
  m_marginLeft->SetValue(settings.marginLeft);
  m_marginRight->SetValue(settings.marginRight);
  m_scale->SetValue(settings.scale);
  m_layoutDpi->SetValue(static_cast<double>(settings.layoutDpi));
  UpdateEnabled();
}

wxm::PageSettings PageSettingsPanel::GetSettings() const {
  wxm::PageSettings settings;
  const int paper = m_paper->GetSelection();
  if ((paper >= 0) && (static_cast<size_t>(paper) < m_papers.size()))
    settings.paper = m_papers.at(static_cast<size_t>(paper));
  settings.orientation = (m_orientation->GetSelection() == 1) ? wxLANDSCAPE : wxPORTRAIT;
  settings.marginTop = m_marginTop->GetValue();
  settings.marginBottom = m_marginBottom->GetValue();
  settings.marginLeft = m_marginLeft->GetValue();
  settings.marginRight = m_marginRight->GetValue();
  settings.scale = m_scale->GetValue();
  settings.layoutDpi = std::lround(m_layoutDpi->GetValue());
  return settings.Sanitize();
}

void PageSettingsPanel::SetDocumentSettings(const std::optional<wxm::PageSettings> &settings) {
  if (settings)
    SetSettings(*settings);
  else {
    SetSettings(m_defaults);
    if (m_useDefaults)
      m_useDefaults->SetValue(true);
  }
  UpdateEnabled();
}

std::optional<wxm::PageSettings> PageSettingsPanel::GetDocumentSettings() const {
  if (m_useDefaults && m_useDefaults->GetValue())
    return std::nullopt;
  return GetSettings();
}

void PageSettingsPanel::SetDefaults(const wxm::PageSettings &defaults) {
  m_defaults = defaults;
  UpdateEnabled();
}

void PageSettingsPanel::UpdateEnabled() {
  const bool useDefaults = m_useDefaults && m_useDefaults->GetValue();
  // Ticked, the controls show what the document will be printed with: the
  // defaults. Unticked, they start from there, too.
  if (useDefaults) {
    const auto paper = std::find(m_papers.begin(), m_papers.end(), m_defaults.paper);
    m_paper->SetSelection((paper != m_papers.end()) ?
                          static_cast<int>(paper - m_papers.begin()) : 0);
    m_orientation->SetSelection((m_defaults.orientation == wxLANDSCAPE) ? 1 : 0);
    m_marginTop->SetValue(m_defaults.marginTop);
    m_marginBottom->SetValue(m_defaults.marginBottom);
    m_marginLeft->SetValue(m_defaults.marginLeft);
    m_marginRight->SetValue(m_defaults.marginRight);
    m_scale->SetValue(m_defaults.scale);
    m_layoutDpi->SetValue(static_cast<double>(m_defaults.layoutDpi));
  }
  for (wxWindow *ctrl : std::initializer_list<wxWindow *>{
      m_paper, m_orientation, m_marginTop, m_marginBottom, m_marginLeft, m_marginRight,
      m_scale, m_layoutDpi})
    ctrl->Enable(!useDefaults);
}

PageSettingsDialog::PageSettingsDialog(wxWindow *parent,
                                       const std::optional<wxm::PageSettings> &document,
                                       const wxm::PageSettings &defaults)
  : wxDialog(parent, wxID_ANY, _("Page Settings"), wxDefaultPosition, wxDefaultSize,
             wxDEFAULT_DIALOG_STYLE | wxRESIZE_BORDER) {
  wxBoxSizer *vbox = new wxBoxSizer(wxVERTICAL);
  vbox->Add(new wxStaticText(this, wxID_ANY,
                             _("The paper this document is printed and exported to PDF on.")),
            wxSizerFlags().Border(wxALL, FromDIP(5)));
  m_panel = new PageSettingsPanel(this, true, defaults);
  m_panel->SetDocumentSettings(document);
  vbox->Add(m_panel, wxSizerFlags(1).Expand());
  vbox->Add(CreateSeparatedButtonSizer(wxOK | wxCANCEL),
            wxSizerFlags().Expand().Border(wxALL, FromDIP(5)));
  SetSizerAndFit(vbox);
  CentreOnParent();
}
