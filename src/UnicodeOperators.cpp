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
  The Unicode operators plain Maxima doesn't read, see UnicodeOperators.h.
*/

#include "UnicodeOperators.h"
#include "MaximaTokenizer.h"

namespace wxm {

const std::vector<std::pair<wxString, wxString>> &UnicodeOperatorReplacements() {
  static const std::vector<std::pair<wxString, wxString>> replacements = {
    {wxS("\u00B2"), wxS("^2")},
    {wxS("\u00B3"), wxS("^3")},
    {wxS("\u00BC"), wxS("(1/4)")},
    {wxS("\u00BD"), wxS("(1/2)")},
    {wxS("\u00BE"), wxS("(3/4)")},
    {wxS("\u2150"), wxS("(1/7)")},
    {wxS("\u2151"), wxS("(1/9)")},
    {wxS("\u2152"), wxS("(1/10)")},
    {wxS("\u2153"), wxS("(1/3)")},
    {wxS("\u2154"), wxS("(2/3)")},
    {wxS("\u2155"), wxS("(1/5)")},
    {wxS("\u2156"), wxS("(2/5)")},
    {wxS("\u2157"), wxS("(3/5)")},
    {wxS("\u2158"), wxS("(4/5)")},
    {wxS("\u2159"), wxS("(1/6)")},
    {wxS("\u215A"), wxS("(5/6)")},
    {wxS("\u215B"), wxS("(1/8)")},
    {wxS("\u215C"), wxS("(3/8)")},
    {wxS("\u215D"), wxS("(5/8)")},
    {wxS("\u215E"), wxS("(7/8)")},
    {wxS("\u215F"), wxS("1/")},     // not an exact mathematical expression
    {wxS("\u2189"), wxS("(0/3)")},  // used in baseball??
    {wxS("\u2205"), wxS("[]")},     // an empty list
    {wxS("\u2212"), wxS("-")},
    {wxS("\u2260"), wxS("#")},      // the "not equal" sign
    {wxS("\u2264"), wxS("<=")},
    {wxS("\u2265"), wxS(">=")},
    {wxS("\u00B7"), wxS("*")},      // a Unicode multiplication sign
    {wxS("\u2052"), wxS("-")},      // commercial minus sign
    {wxS("\uFE63"), wxS("-")},      // Unicode small minus sign
    {wxS("\uFF0D"), wxS("-")},      // Unicode big minus sign
    {wxS("\uFF0B"), wxS("+")},      // Unicode big plus
    {wxS("\uFB29"), wxS("+")},      // Hebrew alternate plus
  };
  return replacements;
}

wxString UnicodeOperatorsToAscii(const wxString &code,
                                 const Configuration *configuration) {
  // Nothing to do, the common case: no need to tokenize.
  bool found = false;
  for (const auto &[from, to] : UnicodeOperatorReplacements())
    if (code.Contains(from)) {
      found = true;
      break;
    }
  if (!found)
    return code;

  wxString retval;
  for (const auto &token : MaximaTokenizer(code, configuration).PopTokens()) {
    wxString text = token.GetText();
    switch (token.GetTextStyle()) {
    case TS_CODE_DEFAULT:
    case TS_CODE_OPERATOR:
    case TS_CODE_VARIABLE:
    case TS_CODE_FUNCTION:
    case TS_CODE_NUMBER:
      for (const auto &[from, to] : UnicodeOperatorReplacements())
        text.Replace(from, to);
      break;
    default:
      // Strings, comments, Lisp: what the user wrote is what they meant.
      break;
    }
    retval += text;
  }
  return retval;
}

} // namespace wxm
