// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//  Copyright (C) 2017-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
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

#include "MaxSizeChooser.h"

#include <cmath>

double MaxSizeChooser::ToCentimetres(double inches) {
  if (!(inches > 0))
    return -1;
  // To the tenth of a centimetre the fields show
  return std::round(inches * 25.4) / 10;
}

double MaxSizeChooser::ToInches(double centimetres) {
  if (!(centimetres > 0))
    return -1;
  return centimetres / 2.54;
}

double MaxSizeChooser::Chosen(const wxSpinCtrlDouble *field, double givenInches) {
  // Half the step the field shows: what a value that wasn't changed may be
  // off by, after the field has rounded it.
  if (std::abs(field->GetValue() - ToCentimetres(givenInches)) < 0.05)
    return givenInches;
  return ToInches(field->GetValue());
}

MaxSizeChooser::MaxSizeChooser(wxWindow *parent, int id, double widthInches,
                               double heightInches, const wxPoint &pos,
                               const wxSize &size, long style)
  : wxDialog(parent, id, _("Set maximum image size [in cm]"), pos, size,
             style),
    m_widthInches(widthInches),
    m_heightInches(heightInches) {
  wxStaticText *widthText =
    new wxStaticText(this, -1, _("Max width [in cm]:"));
  wxStaticText *heightText =
    new wxStaticText(this, -1, _("Max height [in cm]:"));

  m_imageWidth = new wxSpinCtrlDouble(this, -1, wxEmptyString, wxDefaultPosition,
                                      wxSize(100, -1), wxSP_ARROW_KEYS, -1, 1000,
                                      ToCentimetres(widthInches), 0.5);
  m_imageWidth->SetDigits(1);
  m_imageHeight = new wxSpinCtrlDouble(this, -1, wxEmptyString, wxDefaultPosition,
                                       wxSize(100, -1), wxSP_ARROW_KEYS, -1, 1000,
                                       ToCentimetres(heightInches), 0.5);
  m_imageHeight->SetDigits(1);

#if defined __WXMSW__
  button_1 = new wxButton(this, wxID_OK, _("OK"));
  button_1->SetDefault();
  button_2 = new wxButton(this, wxID_CANCEL, _("Cancel"));
#else
  button_1 = new wxButton(this, wxID_CANCEL, _("Cancel"));
  button_2 = new wxButton(this, wxID_OK, _("OK"));
  button_2->SetDefault();
#endif

  wxBoxSizer *vsizer = new wxBoxSizer(wxVERTICAL);
  wxFlexGridSizer *grid_sizer_1 = new wxFlexGridSizer(4, 2, 0, 0);
  wxBoxSizer *sizer_1 = new wxBoxSizer(wxHORIZONTAL);
  vsizer->Add(
              new wxStaticText(
                               this, -1,
                               _("The maximum size for this image. Values <= 0 mean: Unspecified.")),
              0, static_cast<int>(wxALL) | wxALIGN_CENTER_HORIZONTAL, 5);
  grid_sizer_1->Add(widthText, 0, static_cast<int>(wxALL) | wxEXPAND, 5);
  grid_sizer_1->Add(m_imageWidth, 0, static_cast<int>(wxEXPAND) | wxLEFT | wxRIGHT, 2);
  grid_sizer_1->Add(heightText, 0, static_cast<int>(wxALL) | wxEXPAND, 5);
  grid_sizer_1->Add(m_imageHeight, 0, static_cast<int>(wxEXPAND) | wxLEFT | wxRIGHT, 2);

  sizer_1->Add(button_1, 0, wxALL, 5);
  sizer_1->Add(button_2, 0, wxALL, 5);
  grid_sizer_1->Add(sizer_1, 1, wxALIGN_RIGHT, 0);
  SetAutoLayout(true);
  vsizer->Add(grid_sizer_1, 1, static_cast<int>(wxEXPAND) | wxLEFT, 0);
  SetSizerAndFit(vsizer);
}
