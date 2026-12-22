// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2014-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file defines the class IntervalCell

  IntervalCell is the Cell type that represents a list of math elements.
*/

#include "IntervalCell.h"
#include "TypstMarkup.h"
#include "CellImpl.h"

IntervalCell::IntervalCell(GroupCell *group, Configuration *config,
                           std::unique_ptr<Cell> &&start,
                           std::unique_ptr<Cell> &&end)
  : Cell(group, config),
    m_leftBracketOpensLeft(start->ListToString() == wxS("-inf")),
    m_rightBracketOpensRight(end->ListToString() == wxS("inf")),
    m_open(std::make_unique<TextCell>(group, config, wxS("interval("))),
    m_openBracket(std::make_unique<TextCell>(
                                             group, config, m_leftBracketOpensLeft ? wxS("]") : wxS("["))),
    m_start(std::move(start)),
    m_comma(std::make_unique<TextCell>(group, config, wxS(","))),
    m_ellipsis(std::make_unique<TextCell>(group, config, wxS("\u2026"))),
    m_stop(std::move(end)),
    m_closeBracket(std::make_unique<TextCell>(
                                              group, config, m_rightBracketOpensRight ? wxS("[") : wxS("]"))),
    m_close(std::make_unique<TextCell>(group, config, wxS(")"))) {
  SetStyle(TS_VARIABLE);

  // Tell the first of our inner cells not to begin with a multiplication dot.
  m_start->SetSuppressMultiplicationDot(true);
  m_ellipsis->SetAltCopyText(wxS(","));
  m_open->SetStyle(TS_FUNCTION);
  static_cast<TextCell &>(*m_open).DontEscapeOpeningParenthesis();
  m_close->SetStyle(TS_FUNCTION);
}

IntervalCell::IntervalCell(GroupCell *group, const IntervalCell &cell)
  : IntervalCell(group, cell.m_configuration,
                 CopyList(group, cell.m_start.get()),
                 CopyList(group, cell.m_stop.get())) {
  CopyCommonData(cell);
}

DEFINE_CELL(IntervalCell)

void IntervalCell::Recalculate(AFontSize fontsize) const {
  bool changed = false;
  changed |= m_comma->RecalculateList(fontsize);
  changed |= m_open->RecalculateList(fontsize);
  changed |= m_openBracket->RecalculateList(fontsize);
  changed |= m_closeBracket->RecalculateList(fontsize);
  changed |= m_ellipsis->RecalculateList(fontsize);
  changed |= m_close->RecalculateList(fontsize);
  changed |= m_start->RecalculateList(fontsize);
  changed |= m_stop->RecalculateList(fontsize);

  if (changed || NeedsRecalculation(fontsize)) {
    Cell::Recalculate(fontsize);

    m_signWidth = m_close->GetWidth();

    // If our font provides all the unicode chars we need we don't need
    // to bother which exotic method we need to use for drawing nice parenthesis.
    if (1.2 * m_open->GetHeight() >=
        std::max(m_start->GetHeightList(), m_stop->GetHeightList())) {
      m_drawAsAscii = true;
      m_signHeight = m_open->GetHeight();
    } else {
      m_drawAsAscii = false;
      m_signHeight =
        std::max(std::max(std::max(m_start->GetHeightList(), m_stop->GetHeightList()),
                          m_open->GetHeight()),
                 m_ellipsis->GetHeight());
    }

    if (IsBrokenIntoLines()) {
      m_width = 0;
      m_height = 0;
      m_center = 0;
    } else {
      m_width = m_signWidth + m_start->SumOfWidths() + m_ellipsis->GetWidth() +
        m_stop->SumOfWidths() + m_signWidth;

      m_height = std::max(std::max(m_signHeight.GetOrElse(0), m_start->GetHeightList()),
                          m_stop->GetHeightList()) +
        Scale_Px(4);
      m_center = m_height / 2;
    }
  }
}

void IntervalCell::SetCurrentPoint(wxPoint point) const {
  Cell::SetCurrentPoint(point);
  if (IsBrokenIntoLines())
    return;

  if (m_drawAsAscii) {
    m_openBracket->SetCurrentPointDrawList(point);
    point.x += m_openBracket->GetWidth();
    m_start->SetCurrentPointDrawList(point);
    point.x += m_start->SumOfWidths();
    m_ellipsis->SetCurrentPointDrawList(point);
    point.x += m_ellipsis->GetWidth();
    m_stop->SetCurrentPointDrawList(point);
    point.x += m_stop->SumOfWidths();
    m_closeBracket->SetCurrentPointDrawList(point);
  } else {
    wxPoint innerCellPos(point);
    innerCellPos.x += m_signWidth;

    wxPoint startCellPos(innerCellPos);
    startCellPos.y += (m_start->GetCenterList() - m_start->GetHeightList() / 2);
    m_start->SetCurrentPointList(startCellPos);

    innerCellPos.x += m_start->SumOfWidths();
    m_ellipsis->SetCurrentPointList(innerCellPos);

    innerCellPos.x += m_ellipsis->GetWidth();
    wxPoint stopCellPos(innerCellPos);
    stopCellPos.y += (m_stop->GetCenterList() - m_stop->GetHeightList() / 2);
    m_stop->SetCurrentPointList(stopCellPos);
  }
}

void IntervalCell::Draw(wxDC *dc, wxDC *antialiassingDC) {
  Cell::Draw(dc, antialiassingDC);
  if (DrawThisCell()) {
    if (m_drawAsAscii) {
      m_openBracket->DrawList(dc, antialiassingDC);
      m_start->DrawList(dc, antialiassingDC);
      m_ellipsis->DrawList(dc, antialiassingDC);
      m_stop->DrawList(dc, antialiassingDC);
      m_closeBracket->DrawList(dc, antialiassingDC);
    } else {
      SetPen(dc, 1.5);
      wxPoint point = GetCurrentPoint();

      // Left bracket
      if (m_leftBracketOpensLeft)
        DrawBigRightOpenBracket(antialiassingDC, point);
      else
        DrawBigLeftOpenBracket(antialiassingDC, point);

      wxPoint rightBracketPos(point);
      rightBracketPos.x += m_width - m_signWidth;
      // Right bracket
      if (m_rightBracketOpensRight)
        DrawBigLeftOpenBracket(antialiassingDC, rightBracketPos);
      else
        DrawBigRightOpenBracket(antialiassingDC, rightBracketPos);

      m_start->DrawList(dc, antialiassingDC);
      m_ellipsis->DrawList(dc, antialiassingDC);
      m_stop->DrawList(dc, antialiassingDC);
    }
  }
}

void IntervalCell::DrawBigLeftOpenBracket(wxDC *dc, wxPoint point) const {
  const wxPoint pointsL[4] = {
    {point.x - Scale_Px(1) + m_signWidth, point.y - m_center + Scale_Px(4)},
    {point.x + Scale_Px(1), point.y - m_center + Scale_Px(4)},
    {point.x + Scale_Px(1), point.y + m_center - Scale_Px(4)},
    {point.x - Scale_Px(1) + m_signWidth, point.y + m_center - Scale_Px(4)}};
  dc->DrawLines(4, pointsL);
}
void IntervalCell::DrawBigRightOpenBracket(wxDC *dc, wxPoint point) const {
  const wxPoint pointsR[4] = {
    {point.x + Scale_Px(1), point.y - m_center + Scale_Px(4)},
    {point.x + Scale_Px(1) + m_signWidth, point.y - m_center + Scale_Px(4)},
    {point.x + Scale_Px(1) + m_signWidth, point.y + m_center - Scale_Px(4)},
    {point.x + Scale_Px(1), point.y + m_center - Scale_Px(4)}};
  dc->DrawLines(4, pointsR);
}

wxString IntervalCell::ToString() const {
  wxString s;

  if (!IsBrokenIntoLines())
    s = wxS("interval(") + m_start->ListToString() + wxS(",") +
      m_stop->ListToString() + wxS(")");
  return s;
}

wxString IntervalCell::ToMatlab() const {
  wxString s;
  if (!IsBrokenIntoLines())
    s = wxS("interval(") + m_start->ListToMatlab() + wxS(",") +
      m_stop->ListToMatlab() + wxS(")");
  return s;
}

wxString IntervalCell::ToTeX() const {
  const wxString inner =
    m_start->ListToTeX() + wxS("\\ldots ") + m_stop->ListToTeX();
  // "]" and "[" at an infinite end, as on the screen
  const wxString open = m_openBracket->ToString();
  const wxString close = m_closeBracket->ToString();
  if (TeXNeedsGrowingDelimiters(inner))
    return wxS("\\left") + open + wxS(" ") + inner + wxS("\\right") + close +
      wxS(" ");
  // Braces around a bracket that points the other way: TeX would space it
  // like an operator's.
  return (m_leftBracketOpensLeft ? wxS("\\mathopen{]}") : wxS("[")) + inner +
    (m_rightBracketOpensRight ? wxS("\\mathclose{[}") : wxS("]"));
}

wxString IntervalCell::ToTypst() const {
  return wxS("[") +
    wxm::typst::Join(wxm::typst::Join(m_start->ListToTypst(), wxS("dots.h")),
                     m_stop->ListToTypst()) +
    wxS("]");
}

wxString IntervalCell::ToOMML() const {
  wxString open = m_openBracket->ToString();
  wxString close = m_closeBracket->ToString();
  wxString retval = wxString(wxS("<m:d>")) + wxS("<m:dPr m:begChr=\"") + open +
    wxS("\" m:endChr=\"") + close +
    wxS("\" m:grow=\"1\"></m:dPr>") + wxS("<m:e>") +
    m_start->ListToOMML() + wxS("<m:r>\u2026</m:r>") +
    m_stop->ListToOMML() + wxS("</m:e>") + wxS("</m:d>");
  return retval;
}

wxString IntervalCell::ToMathML() const {
  wxString open = m_openBracket->ToString();
  wxString close = m_closeBracket->ToString();
  wxString retval = wxString(wxS("<mrow>")) + wxS("<mo>") + open +
    wxS("</mo>") + m_start->ListToMathML() + wxS("<mo>,</mo>") +
    m_stop->ListToMathML() + wxS("<mo>") + close +
    wxS("</mo>") + wxS("</mrow>\n");

  return (retval);
}

wxString IntervalCell::ToXML() const {
  wxString flags = wxS(" interval=\"true\"") + GetXMLFlags();
  if (m_leftBracketOpensLeft)
    flags += wxS(" leftBracketOpensLeft=\"true\"");
  else
    flags += wxS(" leftBracketOpensLeft=\"false\"");
  if (m_rightBracketOpensRight)
    flags += wxS(" rightBracketOpensRight=\"true\"");
  else
    flags += wxS(" rightBracketOpensRight=\"false\"");

  return wxS("<fn") + flags + wxS("><fnm>interval</fnm>") + wxS("<r><p><r>") +
    m_start->ListToXML() + wxS("</r><r>,</r><r>") +
    m_stop->ListToXML() + wxS("</r></p></r>") + wxS("</fn>");
}

bool IntervalCell::BreakUp() const {
  if (IsBrokenIntoLines())
    return false;

  Cell::BreakUpAndMark();
  return true;
}
