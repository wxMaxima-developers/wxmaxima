// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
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
  This file defines the class LimitCell
*/

#include "LimitCell.h"
#include "TypstMarkup.h"
#include "CellImpl.h"
#include "CellList.h"
#include "TextCell.h"

LimitCell::LimitCell(GroupCell *group, Configuration *config,
                     std::unique_ptr<Cell> &&base,
                     std::unique_ptr<Cell> &&under,
                     std::unique_ptr<Cell> &&name)
  : Cell(group, config), m_name(std::move(name)), m_base(std::move(base)),
    m_under(std::move(under)) {
  SetStyle(TS_VARIABLE);
}

LimitCell::LimitCell(GroupCell *group, const LimitCell &cell)
  : LimitCell(group, cell.m_configuration, CopyList(group, cell.m_base.get()),
              CopyList(group, cell.m_under.get()),
              CopyList(group, cell.m_name.get())) {
  CopyCommonData(cell);
}

DEFINE_CELL(LimitCell)

void LimitCell::SetCurrentPoint(wxPoint point) const {
  Cell::SetCurrentPoint(point);
  if (IsBrokenIntoLines())
    return;

  // "lim" and what is below it are centered above each other
  const wxCoord nameWidth = m_name->SumOfWidths();
  const wxCoord underWidth = m_under->SumOfWidths();
  const wxCoord leftWidth = std::max(nameWidth, underWidth);
  m_name->SetCurrentPointDrawList(
    wxPoint(point.x + (leftWidth - nameWidth) / 2, point.y));
  m_under->SetCurrentPointDrawList(
    wxPoint(point.x + (leftWidth - underWidth) / 2,
            point.y + m_name->GetMaxDrop() + m_under->GetCenterList()));
  m_base->SetCurrentPointDrawList(wxPoint(point.x + leftWidth, point.y));
}

std::unique_ptr<Cell> LimitCell::MakeLinearUnder() const {
  const auto text = [this](const wxString &contents) {
    return std::make_unique<TextCell>(GetGroup(), m_configuration, contents);
  };
  CellListBuilder<> linear;
  bool arrowSeen = false;
  for (const Cell &cell : OnList(m_under.get())) {
    wxString contents = cell.ToString();
    // TextCells end with a newline if the next cell starts a new line
    contents.Trim();
    if (!arrowSeen && (contents == wxS("->"))) {
      arrowSeen = true;
      linear.Append(text(wxS(",")));
    } else if (arrowSeen && !cell.GetNext() &&
               ((contents == wxS("+")) || (contents == wxS("-")))) {
      // A one-sided limit
      linear.Append(text(wxS(",")));
      linear.Append(text((contents == wxS("+")) ? wxS("plus") : wxS("minus")));
    } else
      linear.Append(cell.Copy(GetGroup()));
  }
  return std::move(linear).TakeHead();
}

void LimitCell::MakeBreakUpCells() const {
  if (m_open)
    return;
  m_open = std::make_unique<TextCell>(GetGroup(), m_configuration, wxS("limit("));
  static_cast<TextCell &>(*m_open).DontEscapeOpeningParenthesis();
  m_comma = std::make_unique<TextCell>(GetGroup(), m_configuration, wxS(","));
  m_linearUnder = MakeLinearUnder();
  m_close = std::make_unique<TextCell>(GetGroup(), m_configuration, wxS(")"));
}

static constexpr int LIMIT_FONT_SIZE_DECREASE = 2;
static constexpr AFontSize MIN_LIMIT_FONT_SIZE = MC_MIN_SIZE;

void LimitCell::Recalculate(AFontSize fontsize) const {
  bool changed = false;
  changed |= m_base->RecalculateList(fontsize);
  changed |= m_name->RecalculateList(fontsize);

  changed |= RecalculateListIfAny(m_open, fontsize);
  changed |= RecalculateListIfAny(m_comma, fontsize);
  changed |= RecalculateListIfAny(m_linearUnder, fontsize);
  changed |= RecalculateListIfAny(m_close, fontsize);

  changed |= m_under->RecalculateList(
      {MIN_LIMIT_FONT_SIZE, fontsize - LIMIT_FONT_SIZE_DECREASE});

  if (changed || NeedsRecalculation(fontsize)) {
    Cell::Recalculate(fontsize);

    if (!IsBrokenIntoLines()) {
      m_width = std::max(m_name->SumOfWidths(), m_under->SumOfWidths()) +
                m_base->SumOfWidths();
      m_center = std::max(m_base->GetCenterList(), m_name->GetCenterList());
      m_height = m_center + std::max(m_name->GetMaxDrop() + m_under->GetHeightList(),
                                     m_base->GetMaxDrop());
    } else {
      m_width = m_height = m_center = 0;
    }
  }
}

void LimitCell::Draw(wxDC *dc, wxDC *antialiassingDC) {
  Cell::Draw(dc, antialiassingDC);
  if (DrawThisCell()) {
    // SetCurrentPoint() has told them where to draw themselves
    m_name->DrawList(dc, antialiassingDC);
    m_under->DrawList(dc, antialiassingDC);
    m_base->DrawList(dc, antialiassingDC);
  }
}

namespace {
/*! limit(base,var,to): the command a limit is, from the text of what it is
    the limit of and of what is under "lim"

  What is under "lim" reads var->to, or var->to+ and var->to- for a limit
  from above and from below, which are limit()'s plus and minus.
*/
wxString LimitCommand(const wxString &base, const wxString &under) {
  const auto arrowpos = under.Find(wxS("->"));
  wxString var;
  wxString to;
  if (arrowpos >= 0) {
    var = under.Left(arrowpos);
    to = under.Right(under.Length() - arrowpos - 2);
  } else
    var = under;
  // A one-sided limit is shown as x->0+ or x->0-
  wxString direction;
  if (to.EndsWith(wxS("+")))
    direction = wxS(",plus");
  else if (to.EndsWith(wxS("-")))
    direction = wxS(",minus");
  if (!direction.IsEmpty())
    to.RemoveLast();
  return wxS("limit(") + base + wxS(",") + var + wxS(",") + to + direction +
    wxS(")");
}
} // namespace

wxString LimitCell::ToString() const {
  if (IsBrokenIntoLines())
    return wxEmptyString;
  return LimitCommand(m_base->ListToString(), m_under->ListToString());
}

// The same command as ToString(), and as the cells it is broken into lines
// as: "x->0" under a limit isn't Octave or Matlab either.
wxString LimitCell::ToMatlab() const {
  if (IsBrokenIntoLines())
    return wxEmptyString;
  return LimitCommand(m_base->ListToMatlab(), m_under->ListToMatlab());
}

wxString LimitCell::ToTeX() const {
  return wxS("\\lim_") + TeXGroup(m_under->ListToTeX()) + wxS(" ") +
    m_base->ListToTeX();
}

wxString LimitCell::ToTypst() const {
  return wxm::typst::Join(wxm::typst::Attach(wxS("lim"), {},
                                             m_under->ListToTypst()),
                          m_base->ListToTypst());
}

wxString LimitCell::ToMathML() const {
  wxString s(wxS("<munder><mo>lim</mo>"));
  s += m_under->ListToMathML() + wxS("</munder>");
  s += m_base->ListToMathML();
  return s;
}

wxString LimitCell::ToOMML() const {
  // A function whose name is a "lim" with something below it
  return wxS("<m:func><m:fName><m:limLow><m:e>") + m_name->ListToOMML() +
    wxS("</m:e><m:lim>") + m_under->ListToOMML() +
    wxS("</m:lim></m:limLow></m:fName><m:e>") + m_base->ListToOMML() +
    wxS("</m:e></m:func>");
}

wxString LimitCell::ToXML() const {
  wxString s = wxS("<lm") + GetXMLFlags() + wxS(">");
  s += wxS("<r>") + m_name->ListToXML() + wxS("</r>");
  s += wxS("<r>") + m_under->ListToXML() + wxS("</r>");
  s += wxS("<r>") + m_base->ListToXML() + wxS("</r>");
  s += wxS("</lm>");
  return s;
}

bool LimitCell::BreakUp() const {
  if (IsBrokenIntoLines())
    return false;

  BreakUpAndMark();
  return true;
}
