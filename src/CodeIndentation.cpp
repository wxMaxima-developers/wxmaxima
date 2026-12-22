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
  Implements the class that calculates the indentation of Maxima code.
*/

#include "CodeIndentation.h"
#include <algorithm>
#include <wx/debug.h>
#include <wx/wxcrt.h>

namespace wxm {

namespace {
//! How many characters each level of parentheses indents
constexpr std::size_t indentWidth = 4;

bool IsOpening(wxUniChar ch) {
  return (ch == wxS('(')) || (ch == wxS('[')) || (ch == wxS('{'));
}

bool IsClosing(wxUniChar ch) {
  return (ch == wxS(')')) || (ch == wxS(']')) || (ch == wxS('}'));
}

//! Up to count characters, starting at this one
wxString NextCharacters(wxString::const_iterator it,
                        const wxString::const_iterator &end, int count) {
  wxString characters;
  for (; (count > 0) && (it < end); --count, ++it)
    characters += *it;
  return characters;
}

//! Does the text start with this word, and not only with a longer one?
bool StartsWithWord(const wxString &text, const wxString &word) {
  return text.StartsWith(word) &&
         ((text.Length() == word.Length()) || !wxIsalnum(text.at(word.Length())));
}
} // namespace

CodeIndentation::CodeIndentation(const wxString &code)
  : m_next(code.begin()), m_end(code.end()) {}

void CodeIndentation::IndentStatementBody() {
  if (m_depths.empty())
    m_depths.push_back(indentWidth);
  else
    m_depths.back() += indentWidth;
}

void CodeIndentation::ReadUpTo(std::size_t position) {
  for (; (m_position < position) && (m_next < m_end); ++m_position, ++m_next) {
    const wxUniChar ch = *m_next;

    if (ch == wxS('\"')) {
      m_inString = !m_inString;
      continue;
    }
    if (m_inString)
      continue;

    if (IsOpening(ch))
      m_depths.push_back(m_depths.empty() ? indentWidth
                                          : m_depths.back() + indentWidth);
    else if (IsClosing(ch)) {
      if (!m_depths.empty())
        m_depths.pop_back();
    } else if (ch == wxS(',')) {
      // A comma removes all extra indentation from a "do" or an "if".
      if (!m_depths.empty()) {
        m_depths.pop_back();
        m_depths.push_back(m_depths.empty() ? 0 : m_depths.back() + indentWidth);
      }
    } else if ((ch == wxS(';')) || (ch == wxS('$'))) {
      // The end of a statement restarts indentation completely.
      m_depths.assign(1, 0);
    }

    // A "do" or an "if" at the start of the code indents what follows.
    if (m_position == 0) {
      const wxString start = NextCharacters(m_next, m_end, 3);
      if (StartsWithWord(start, wxS("do")) || StartsWithWord(start, wxS("if")))
        IndentStatementBody();
    }
  }
}

std::size_t CodeIndentation::DepthAt(std::size_t position) {
  wxASSERT(position >= m_position);
  ReadUpTo(position);

  // A line that starts by closing a parenthesis is indented like the line that
  // opened it.
  const std::size_t closed = ((m_next < m_end) && IsClosing(*m_next)) ? 1 : 0;
  std::size_t depth =
    (m_depths.size() > closed) ? m_depths[m_depths.size() - 1 - closed] : 0;

  // "then" and "else" are indented like their "if". Only if something other
  // than a space follows them, though: an "if" that isn't at the start of the
  // code doesn't indent anything they would have to undo.
  wxString word = NextCharacters(m_next, m_end, 5);
  word.Trim().Trim(false);
  if ((word.Length() > 4) &&
      (StartsWithWord(word, wxS("else")) || StartsWithWord(word, wxS("then"))))
    depth -= std::min(depth, indentWidth);
  return depth;
}

} // namespace wxm
