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

  This file defines helpers that take the arguments of a Maxima command
  apart.
*/

#include "MaximaArguments.h"

namespace wxm {
namespace {
/*! Where the bracket that is open at the start of text is closed

  Returns the position of the first closing bracket without a counterpart in
  text, or text's length if there is none. The positions of the commas that
  aren't inside of further brackets or strings are appended to commas.
*/
size_t FindEnd(const wxString &text, std::vector<size_t> *commas) {
  int depth = 0;
  bool inString = false;
  for (size_t i = 0; i < text.Length(); ++i) {
    const wxUniChar ch = text[i];
    if (ch == wxS('\\')) {
      // The next character is escaped, inside of a string and outside of it
      ++i;
      continue;
    }
    if (ch == wxS('"'))
      inString = !inString;
    if (inString)
      continue;
    if ((ch == wxS('(')) || (ch == wxS('[')) || (ch == wxS('{')))
      ++depth;
    else if ((ch == wxS(')')) || (ch == wxS(']')) || (ch == wxS('}'))) {
      if (depth == 0)
        return i;
      --depth;
    } else if ((ch == wxS(',')) && (depth == 0) && commas)
      commas->push_back(i);
  }
  return text.Length();
}

wxString Trimmed(wxString text) {
  text.Trim(true);
  text.Trim(false);
  return text;
}
} // namespace

std::vector<wxString> SplitAtCommas(const wxString &text) {
  std::vector<size_t> commas;
  const size_t end = FindEnd(text, &commas);
  if (Trimmed(text.Left(end)).IsEmpty())
    return {};
  std::vector<wxString> parts;
  size_t start = 0;
  for (const size_t comma : commas) {
    parts.push_back(Trimmed(text.Mid(start, comma - start)));
    start = comma + 1;
  }
  parts.push_back(Trimmed(text.Mid(start, end - start)));
  return parts;
}

std::vector<wxString> CallArguments(const wxString &command) {
  const size_t open = command.find(wxS('('));
  if (open == wxString::npos)
    return {};
  return SplitAtCommas(command.Mid(open + 1));
}

bool IsMaximaList(const wxString &text) {
  const wxString list = Trimmed(text);
  return list.StartsWith(wxS("[")) && list.EndsWith(wxS("]")) &&
         (FindEnd(list.Mid(1), nullptr) == list.Length() - 2);
}

std::vector<wxString> ListElements(const wxString &text) {
  if (!IsMaximaList(text))
    return {};
  const wxString list = Trimmed(text);
  return SplitAtCommas(list.Mid(1, list.Length() - 2));
}

wxString UnquoteMaximaString(const wxString &text) {
  const wxString literal = Trimmed(text);
  if ((literal.Length() < 2) || !literal.StartsWith(wxS("\"")) ||
      !literal.EndsWith(wxS("\"")))
    return literal;
  wxString result;
  for (size_t i = 1; i + 1 < literal.Length(); ++i) {
    if ((literal[i] == wxS('\\')) && (i + 2 < literal.Length()))
      ++i;
    result += literal[i];
  }
  return result;
}

} // namespace wxm
