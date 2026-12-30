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
  Defines wxm::PageSettings, the paper a worksheet is printed on.
*/

#include "PageSettings.h"

#include <wx/intl.h>
#include <wx/paper.h>
#include <wx/xml/xml.h>

#include <algorithm>
#include <cmath>

namespace wxm {

namespace {
//! The size of A4 in tenths of a mm, for a paper the database doesn't know
const wxSize a4TenthsMm(2100, 2970);

/*! The size of a paper in tenths of a mm, portrait

  wxThePrintPaperDatabase is made by a wxWidgets module, which only exists
  once the application has been initialised: without it, everything is A4.
*/
wxSize PaperSizeTenthsMm(wxPaperSize paper) {
  if (!wxThePrintPaperDatabase || (paper == wxPAPER_NONE))
    return a4TenthsMm;
  const wxPrintPaperType *type = wxThePrintPaperDatabase->FindPaperType(paper);
  if (!type)
    return a4TenthsMm;
  const wxSize size = type->GetSize();
  if ((size.x <= 0) || (size.y <= 0))
    return a4TenthsMm;
  return size;
}

double Clamp(double value, double lo, double hi) {
  if (!std::isfinite(value))
    return lo;
  return std::clamp(value, lo, hi);
}

//! Reads a number from an attribute, or keeps the default if it isn't one
void ReadDouble(const wxXmlNode *root, const wxString &name, double &value) {
  double number;
  if (root->GetAttribute(name).ToCDouble(&number))
    value = number;
}
} // namespace

wxRealPoint PageSettings::PaperSizeMm() const {
  const wxSize tenths = PaperSizeTenthsMm(paper);
  wxRealPoint mm(tenths.x / 10.0, tenths.y / 10.0);
  if (orientation == wxLANDSCAPE)
    std::swap(mm.x, mm.y);
  return mm;
}

wxRealPoint PageSettings::PrintableSizeMm() const {
  const wxRealPoint paperSize = PaperSizeMm();
  return wxRealPoint(std::max(10.0, paperSize.x - marginLeft - marginRight),
                     std::max(10.0, paperSize.y - marginTop - marginBottom));
}

wxRealPoint PageSettings::PrintableSizeAt96Dpi() const {
  const wxRealPoint mm = PrintableSizeMm();
  const double pixelsPerMm = 96.0 / 25.4 / ((scale > 0) ? scale : 1.0);
  return wxRealPoint(mm.x * pixelsPerMm, mm.y * pixelsPerMm);
}

PageSettings &PageSettings::Sanitize() {
  // A paper wxWidgets doesn't know becomes A4, which is what PaperSizeMm()
  // assumes for it anyway. Without a paper database nothing can be checked.
  if ((paper == wxPAPER_NONE) ||
      (wxThePrintPaperDatabase && !wxThePrintPaperDatabase->FindPaperType(paper)))
    paper = wxPAPER_A4;
  if (orientation != wxLANDSCAPE)
    orientation = wxPORTRAIT;
  marginTop = Clamp(marginTop, 0, 100);
  marginBottom = Clamp(marginBottom, 0, 100);
  marginLeft = Clamp(marginLeft, 0, 100);
  marginRight = Clamp(marginRight, 0, 100);
  scale = Clamp(scale, 0.1, 4);
  // Named bounds, not literals: std::clamp() returns a reference to one of
  // its arguments, and MSVC's analyser (C26815) reports a reference to the
  // temporary a literal argument becomes as dangling.
  constexpr long minLayoutDpi = 72;
  constexpr long maxLayoutDpi = 4800;
  layoutDpi = std::clamp(layoutDpi, minLayoutDpi, maxLayoutDpi);
  return *this;
}

wxString PageSettings::ToXMLAttributes() const {
  // The numbers are written with a '.' whatever the locale says: the file
  // has to be readable everywhere.
  return wxString::Format(wxS(" page_paper=\"%i\" page_orientation=\"%s\""),
                          static_cast<int>(paper),
                          (orientation == wxLANDSCAPE) ? wxS("landscape")
                                                        : wxS("portrait")) +
    wxS(" page_margin_top=\"") + wxString::FromCDouble(marginTop) +
    wxS("\" page_margin_bottom=\"") + wxString::FromCDouble(marginBottom) +
    wxS("\" page_margin_left=\"") + wxString::FromCDouble(marginLeft) +
    wxS("\" page_margin_right=\"") + wxString::FromCDouble(marginRight) +
    wxS("\" page_scale=\"") + wxString::FromCDouble(scale) +
    wxString::Format(wxS("\" page_layout_dpi=\"%li\""), layoutDpi);
}

wxPaperSize PageSettings::PaperFromNumber(long number) {
  // Looked up rather than range-checked where that is possible, so that a
  // paper a newer wxWidgets adds after wxPAPER_A1 is kept as well.
  if (wxThePrintPaperDatabase) {
    for (size_t i = 0; i < wxThePrintPaperDatabase->GetCount(); ++i) {
      const wxPrintPaperType *type = wxThePrintPaperDatabase->Item(i);
      if (type && (type->GetId() == number))
        return type->GetId();
    }
    return wxPAPER_NONE;
  }
  // wxPAPER_A1 is the last paper of wxWidgets 3.2 to 3.4.
  if ((number < wxPAPER_NONE) || (number > wxPAPER_A1))
    return wxPAPER_NONE;
  return static_cast<wxPaperSize>(number);
}

wxPrintOrientation PageSettings::OrientationFromNumber(long number) {
  return (number == wxLANDSCAPE) ? wxLANDSCAPE : wxPORTRAIT;
}

std::optional<PageSettings> PageSettings::FromXML(const wxXmlNode *root) {
  if (!root || !root->HasAttribute(wxS("page_paper")))
    return std::nullopt;
  PageSettings settings;
  long paper;
  if (root->GetAttribute(wxS("page_paper")).ToLong(&paper))
    settings.paper = PaperFromNumber(paper);
  settings.orientation =
    (root->GetAttribute(wxS("page_orientation")) == wxS("landscape")) ? wxLANDSCAPE
                                                                       : wxPORTRAIT;
  ReadDouble(root, wxS("page_margin_top"), settings.marginTop);
  ReadDouble(root, wxS("page_margin_bottom"), settings.marginBottom);
  ReadDouble(root, wxS("page_margin_left"), settings.marginLeft);
  ReadDouble(root, wxS("page_margin_right"), settings.marginRight);
  ReadDouble(root, wxS("page_scale"), settings.scale);
  // Files written before this attribute existed get the default
  long dpi;
  if (root->GetAttribute(wxS("page_layout_dpi")).ToLong(&dpi))
    settings.layoutDpi = dpi;
  return settings.Sanitize();
}

wxString PageSettings::PaperName(wxPaperSize paper) {
  if (wxThePrintPaperDatabase)
    if (const wxPrintPaperType *type = wxThePrintPaperDatabase->FindPaperType(paper))
      return wxGetTranslation(type->GetName());
  return wxString::Format(wxS("%i"), static_cast<int>(paper));
}

} // namespace wxm
