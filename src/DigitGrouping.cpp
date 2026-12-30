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
  Defines where a number gets its digit-group gaps, see DigitGrouping.h.
*/

#include "DigitGrouping.h"
#include <algorithm>
#include <clocale>
#include <cmath>

namespace wxm {

namespace {
bool IsAsciiDigit(wxUniChar c) { return (c >= wxS('0')) && (c <= wxS('9')); }

bool IsSign(wxUniChar c) {
  return (c == wxS('-')) || (c == wxS('+')) || (c == wxUniChar(0x2212));
}
} // namespace

std::size_t ExponentStart(const wxString &number) {
  const std::size_t len = number.Length();
  std::size_t pos = len;
  while ((pos > 0) && IsAsciiDigit(number[pos - 1]))
    pos--;
  if (pos == len)
    return len;
  if ((pos > 0) && IsSign(number[pos - 1]))
    pos--;
  if (pos == 0)
    return len;
  const wxUniChar marker = number[pos - 1];
  if ((marker != wxS('b')) && (marker != wxS('B')) && (marker != wxS('e')) &&
      (marker != wxS('E')))
    return len;
  pos--;
  if (number.find(wxS('.')) >= pos)
    return len;
  return pos;
}

int DigitGroupGapWidth(double fontSize) {
  // 5/24 em is halfway between 1/6 and 1/4 em. Rounded rather than truncated,
  // so that the gap doesn't fall back to the old, narrower width at sizes where
  // 5/24 em ends in a fraction of a pixel.
  return std::max(1, static_cast<int>(std::lround(fontSize * 5 / 24)));
}

int LocaleDigitGroupSize() {
  const struct lconv *lc = localeconv();
  if (lc && lc->grouping && ((lc->grouping[0] == 3) || (lc->grouping[0] == 4)))
    return lc->grouping[0];
  return 3;
}

std::vector<size_t> DigitGroupGaps(const wxString &number, size_t minDigits,
                                   size_t groupSize) {
  std::vector<size_t> gaps;
  if (groupSize == 0)
    return gaps;
  const size_t len = number.Length();

  size_t pos = 0;
  while ((pos < len) && IsSign(number[pos]))
    pos++;

  // The integer part: [intStart, intEnd)
  const size_t intStart = pos;
  while ((pos < len) && IsAsciiDigit(number[pos]))
    pos++;
  const size_t intEnd = pos;

  // The fractional part: [fracStart, fracEnd)
  size_t fracStart = pos;
  if ((pos < len) && (number[pos] == wxS('.'))) {
    pos++;
    fracStart = pos;
    while ((pos < len) && IsAsciiDigit(number[pos]))
      pos++;
  }
  const size_t fracEnd = pos;

  const size_t intDigits = intEnd - intStart;
  const size_t fracDigits = fracEnd - fracStart;
  if ((intDigits + fracDigits < minDigits) || (intDigits + fracDigits == 0))
    return gaps;

  // Anything directly after the mantissa that isn't an exponent marker means
  // this isn't a plain number (a hexadecimal one with obase > 10, say, or a
  // digit-led identifier): better to leave it alone than to group half of it.
  if (pos < len) {
    const wxUniChar c = number[pos];
    if (!((c == wxS('e')) || (c == wxS('E')) || (c == wxS('b')) ||
          (c == wxS('B')) || (c == wxS('d')) || (c == wxS('D'))))
      return gaps;
  }

  for (size_t i = intStart + 1; i < intEnd; i++)
    if ((intEnd - i) % groupSize == 0)
      gaps.push_back(i);
  for (size_t i = fracStart + groupSize; i < fracEnd; i += groupSize)
    gaps.push_back(i);
  return gaps;
}

std::vector<std::vector<size_t>> DigitGroupGapsInTokens(
  const std::vector<std::pair<wxString, bool>> &tokens, size_t minDigits,
  size_t groupSize) {
  std::vector<std::vector<size_t>> result(tokens.size());
  const size_t n = tokens.size();
  auto isNumber = [&](size_t i) { return (i < n) && tokens[i].second; };
  auto isPoint = [&](size_t i) { return (i < n) && (tokens[i].first == wxS(".")); };
  auto allDigits = [](const wxString &text) {
    for (const auto c : text)
      if (!IsAsciiDigit(c))
        return false;
    return !text.IsEmpty();
  };

  size_t i = 0;
  while (i < n) {
    // The tokens [i, end) form one number: "123", "123" "." "456" or "." "456"
    size_t end = i;
    if (isNumber(i)) {
      end = i + 1;
      // Only a plain integer can be followed by a decimal point: "5e10.3"
      // is no number.
      if (allDigits(tokens[i].first) && isPoint(end) && isNumber(end + 1))
        end += 2;
    } else if (isPoint(i) && isNumber(i + 1) && ((i == 0) || !isNumber(i - 1)))
      end = i + 2;
    if (end == i) {
      i++;
      continue;
    }

    wxString number;
    std::vector<size_t> offsets;
    for (size_t k = i; k < end; k++) {
      offsets.push_back(number.Length());
      number += tokens[k].first;
    }
    for (const auto gap : DigitGroupGaps(number, minDigits, groupSize)) {
      size_t k = end - i;
      while ((k > 0) && (offsets[k - 1] > gap))
        k--;
      // k - 1 is the last token starting at or before the gap
      if (k > 0)
        result[i + k - 1].push_back(gap - offsets[k - 1]);
    }
    i = end;
  }
  return result;
}

} // namespace wxm
