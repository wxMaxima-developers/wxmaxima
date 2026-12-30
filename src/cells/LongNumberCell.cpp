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
  This file defines the class LongNumberCell

  LongNumberCell is the Cell that is used as a placeholder for items that
  should be overridden, before they are displayed.
*/

#include "LongNumberCell.h"
#include <algorithm>
#include "CellImpl.h"
#include "CellList.h"
#include "DigitCell.h"
#include "DigitGrouping.h"
#include "StringUtils.h"

LongNumberCell::LongNumberCell(GroupCell *group, Configuration *config,
                               const wxString &number)
  : TextCell(group, config, number, TS_NUMBER) {
  // TextCell's constructor could only run its own UpdateDisplayedText().
  UpdateDisplayedText();
}

LongNumberCell::LongNumberCell(GroupCell *group, const LongNumberCell &cell)
  : LongNumberCell(group, cell.m_configuration, cell.m_text) {
  SetAltCopyText(cell.GetAltCopyText());
  SetHighlight(cell.GetHighlight());
  CopyCommonData(cell);
}

DEFINE_CELL(LongNumberCell)

void LongNumberCell::UpdateDisplayedText() const {
  m_numStart.clear();
  m_ellipsis.clear();
  m_exponent.clear();
  m_sizeCache.clear();
  const unsigned int displayedDigits = m_configuration->GetDisplayedDigits();
  if ((m_displayedText.Length() <= displayedDigits) ||
      m_configuration->ShowAllDigits())
    return;

  const size_t left = std::min<size_t>(displayedDigits / 3, 30);
  // A bigfloat's exponent tells its magnitude, so it stays in view.
  const size_t exponentStart = wxm::ExponentStart(m_displayedText);
  if (exponentStart <= left)
    return;
  // Only the digits: not a decimal point among them. With obase > 10 some
  // digits are letters.
  long hiddenDigits = 0;
  for (size_t i = left; i < exponentStart; ++i)
    if (wxIsalnum(m_displayedText[i]))
      hiddenDigits++;
  if (hiddenDigits == 0)
    return;
  m_numStart = m_displayedText.Left(left);
  m_ellipsis = wxString::Format(TR_("\u2026[%li digits]"), hiddenDigits);
  m_exponent = m_displayedText.Mid(exponentStart);
}

Cell *LongNumberCell::GetInnerCell(size_t index) const
{
  if(index != 0)
    return nullptr;
  else
    return m_innerCell.get();
}

void LongNumberCell::Recalculate(AFontSize fontsize) const {
  bool changed = false;
  if (IsBrokenIntoLines() && m_innerCell)
    changed |= m_innerCell->RecalculateList(fontsize);

  if (changed || NeedsRecalculation(fontsize)) {
    // If the config settings about how many digits to display has changed we
    // need to regenerate the info which number to show.
    if (ConfigChanged())
      UpdateDisplayedText();
    if (IsBrokenIntoLines()) {
      Cell::Recalculate(fontsize); // NOLINT(bugprone-parent-virtual-call): broken into lines, nothing to measure
      m_width = 0;
      m_height = 0;
      m_center = 0;
      m_numStart.clear();
      m_ellipsis.clear();
      m_exponent.clear();
    } else {
      if (m_numStart.IsEmpty())
        TextCell::Recalculate(fontsize);
      else {
        Cell::Recalculate(fontsize); // NOLINT(bugprone-parent-virtual-call): measures the elided number itself
        wxDC *dc = m_configuration->GetRecalcDC();
        SetFont(dc, m_fontSize_Scaled);
        auto numStartSize = CalculateTextSize(dc, m_numStart, numberStart);
        auto ellipsisSize = CalculateTextSize(dc, m_ellipsis, ellipsis);
        auto exponentSize = CalculateTextSize(dc, m_exponent, numberEnd);
        // The gaps are computed for the whole number, so that the groups of
        // its first digits are the ones it would have if shown in full.
        UpdateDigitGroupGaps();
        m_numStartWidth = DrawGroupedDigits(dc, m_numStart, 0, 0, false);
        m_ellipsisWidth = ellipsisSize.GetWidth();
        m_width = m_numStartWidth + m_ellipsisWidth + exponentSize.GetWidth() +
          2 * MC_TEXT_PADDING;
        m_height = std::max({numStartSize.GetHeight(), ellipsisSize.GetHeight(),
                             exponentSize.GetHeight()}) +
                   2 * MC_TEXT_PADDING;
        m_center = m_height / 2;
      }
    }
  }
}

void LongNumberCell::SetCurrentPoint(wxPoint point) const {
  TextCell::SetCurrentPoint(point);
  if (IsBrokenIntoLines() && m_innerCell)
    m_innerCell->SetCurrentPointList(point);
}

void LongNumberCell::Draw(wxDC *dc, wxDC *antialiassingDC) {
  if (InUpdateRegion()) {
    wxPoint point = m_currentPoint;
    if (m_numStart == wxEmptyString)
      TextCell::Draw(dc, antialiassingDC);
    else {
      Cell::Draw(dc, antialiassingDC); // NOLINT(bugprone-parent-virtual-call): draws the elided number itself
      if (IsBrokenIntoLines())
        return;
      SetTextColor(dc);
      SetFont(dc, m_fontSize_Scaled);
      DrawGroupedDigits(dc, m_numStart, point.x + MC_TEXT_PADDING,
                        point.y - m_center + MC_TEXT_PADDING, true);
      // Both through Configuration::DrawText(): on paper the exponent starts
      // where the measured width of the ellipsis ends.
      m_configuration->DrawText(dc, m_exponent,
                                point.x + MC_TEXT_PADDING + m_numStartWidth +
                                m_ellipsisWidth,
                                point.y - m_center + MC_TEXT_PADDING);
      wxColor textColor = dc->GetTextForeground();
      wxColor backgroundColor = dc->GetTextBackground();
      dc->SetTextForeground(
                            wxColor((textColor.Red() + backgroundColor.Red()) / 2,
                                    (textColor.Green() + backgroundColor.Green()) / 2,
                                    (textColor.Blue() + backgroundColor.Blue()) / 2));
      m_configuration->DrawText(dc, m_ellipsis,
                                point.x + MC_TEXT_PADDING + m_numStartWidth,
                                point.y - m_center + MC_TEXT_PADDING);
    }
  }
}

wxString LongNumberCell::ToString() const {
  // The groups of digits it is shown as know their own text.
  if (IsBrokenIntoLines())
    return wxEmptyString;
  return TextCell::ToString();
}

wxString LongNumberCell::ToMatlab() const {
  if (IsBrokenIntoLines())
    return wxEmptyString;
  return TextCell::ToMatlab();
}

wxString LongNumberCell::ToTeX() const {
  if (TeXLinear() && m_innerCell)
    return m_innerCell->ListToTeX();
  return TextCell::ToTeX();
}

bool LongNumberCell::BreakUp() const {
  if (IsBrokenIntoLines())
    return false;

  if (!m_configuration->ShowAllDigits())
    return false;
  if (!m_configuration->LineBreaksInLongNums())
    return false;
  if (m_text.IsEmpty())
    return false;

  if (!m_innerCell) {
    const int groupSize = wxm::LocaleDigitGroupSize();

    wxString prefix = "";
    wxString suffix = "";
    wxString middle = "";

    int len = m_text.Length();
    int start = 0;
    while (start < len) {
      wxChar c = m_text[start];
      if (wxIsdigit(c) || c == '.') {
        break;
      }
      prefix += c;
      start++;
    }

    // A bigfloat's exponent ends the last group: split into groups of its
    // own, "b−50" read as "b−5 0", or as "b−5" if a line ended after it.
    const int exponentStart = static_cast<int>(wxm::ExponentStart(m_text));
    suffix = m_text.Mid(exponentStart);
    int end = exponentStart - 1;
    while (end >= start) {
      wxChar c = m_text[end];
      if (wxIsdigit(c) || c == '.') {
        break;
      }
      suffix = c + suffix;
      end--;
    }

    if (start <= end) {
      middle = m_text.Mid(start, end - start + 1);
    }

    wxString integerPart = "";
    wxString fractionalPart = "";
    int dotPos = middle.Find('.');
    bool hasDot = (dotPos != wxNOT_FOUND);
    if (hasDot) {
      integerPart = middle.Left(dotPos);
      fractionalPart = middle.Mid(dotPos + 1);
    } else {
      integerPart = std::move(middle);
    }

    std::vector<wxString> intGroups;
    int L_int = integerPart.Length();
    int firstSize = L_int % groupSize;
    if (firstSize == 0 && L_int > 0) firstSize = groupSize;
    if (firstSize > 0) {
      intGroups.push_back(integerPart.Left(firstSize));
    }
    for (int i = firstSize; i < L_int; i += groupSize) {
      intGroups.push_back(integerPart.Mid(i, groupSize));
    }

    std::vector<wxString> fracGroups;
    int L_frac = fractionalPart.Length();
    for (int i = 0; i < L_frac; i += groupSize) {
      fracGroups.push_back(fractionalPart.Mid(i, groupSize));
    }

    std::vector<wxString> finalGroups;
    if (!intGroups.empty()) {
      finalGroups.push_back(prefix + intGroups[0]);
      for (size_t i = 1; i < intGroups.size(); ++i) {
        finalGroups.push_back(intGroups[i]);
      }
      if (hasDot) {
        finalGroups.back() += wxS(".");
        for (const auto &g : fracGroups) {
          finalGroups.push_back(g);
        }
      }
    } else {
      if (hasDot) {
        if (!fracGroups.empty()) {
          finalGroups.push_back(prefix + wxS(".") + fracGroups[0]);
          for (size_t i = 1; i < fracGroups.size(); ++i) {
            finalGroups.push_back(fracGroups[i]);
          }
        } else {
          finalGroups.push_back(prefix + wxS("."));
        }
      } else {
        if (!prefix.IsEmpty()) {
          finalGroups.push_back(prefix);
        }
      }
    }

    if (!finalGroups.empty()) {
      finalGroups.back() += suffix;
    } else {
      finalGroups.push_back(prefix + suffix);
    }

    // Lets each group decide whether it is followed by a digit-group gap
    // (GH #192), using the same rules an unbroken number is drawn by.
    const size_t numberDigits =
      wxm::DigitGroupGaps(m_text, 0, groupSize).empty()
      ? 0 : integerPart.Length() + fractionalPart.Length();

    Cell *last = nullptr;
    for (const auto &groupStr : finalGroups) {
      auto digits = std::make_unique<DigitCell>(GetGroup(), m_configuration,
                                                groupStr, TS_NUMBER);
      digits->SetNumberDigits(numberDigits);
      if (!last) {
        m_innerCell = std::move(digits);
        last = m_innerCell.get();
      } else {
        // Not CellList::AppendCell(): that resets the size of the whole
        // group, and this runs while the group is being laid out, which
        // then ends with a group of height 0 that is never laid out again.
        CellList::SetNext(last, std::move(digits));
        last = last->GetNext();
      }
    }
  }
  Cell::BreakUpAndMark();
  return true;
}
