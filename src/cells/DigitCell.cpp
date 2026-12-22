// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2014-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
//            (C) 2020      Kuba Ober <kuba@bertec.com>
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
  This file defines the class DigitCell

  DigitCells display one digit each of a number that is too long to fit into one
  line.
*/

#include "DigitCell.h"
#include "CellImpl.h"
#include "CellList.h"
#include "StringUtils.h"

DigitCell::DigitCell(GroupCell *group, Configuration *config,
                     const wxString &text, TextStyle style)
  : TextCell(group, config, text, style) {m_displayedText = m_text;}

DigitCell::DigitCell(GroupCell *group, const DigitCell &cell)
  : DigitCell(group, cell.m_configuration, cell.m_text, cell.GetTextStyle()) {
  m_displayedText = cell.m_text;
  m_numberDigits = cell.m_numberDigits;
  CopyCommonData(cell);
}

DEFINE_CELL(DigitCell)

void DigitCell::Recalculate(AFontSize fontsize) const {
  if (NeedsRecalculation(fontsize)) {
    Cell::Recalculate(fontsize); // NOLINT(bugprone-parent-virtual-call): measures its text itself
    SetFont(m_configuration->GetRecalcDC(), m_fontSize_Scaled);
    wxSize sz =
      CalculateTextSize(m_configuration->GetRecalcDC(), m_text, cellText);
    m_width = sz.GetWidth();
    if (GapFollows())
      m_width += DigitGroupGapWidth();
    m_height = sz.GetHeight();
    m_center = m_height / 2;
  }
}

bool DigitCell::GapFollows() const {
  // The last group ends the number, and the group that ends at the decimal
  // point is followed directly by the first group of the fraction, just like
  // TextCell draws it unbroken.
  return m_configuration->DigitGrouping() && (m_numberDigits > 0) &&
    (m_numberDigits >=
     static_cast<size_t>(m_configuration->DigitGroupingMinDigits())) &&
    GetNext() && !m_text.EndsWith(wxS("."));
}

void DigitCell::Draw(wxDC *dc, wxDC *antialiassingDC) {
  Cell::Draw(dc, antialiassingDC); // NOLINT(bugprone-parent-virtual-call): draws its text itself
  if (DrawThisCell()) {
    wxPoint point = GetCurrentPoint();
    SetTextColor(dc);
    SetFont(dc, m_fontSize_Scaled);
    dc->DrawText(m_text, point.x,
                 point.y - m_center);
  }
}
