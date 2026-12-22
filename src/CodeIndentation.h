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
  How far a line of Maxima code is to be indented.
*/

#ifndef CODEINDENTATION_H
#define CODEINDENTATION_H

#include <wx/string.h>
#include <cstddef>
#include <vector>

namespace wxm {

/*! Tells how many characters a line starting at a given position of a piece of
  code is to be indented by, from the parentheses open at that position.

  That needs everything in front of the position to be read. An object of this
  class therefore remembers how far it has read: asking it for one position
  after the other, from the start of the code to its end, reads the code only
  once in total. Starting anew for every line of a cell with some 100000
  characters, like a pasted matrix, takes seconds each time the cell is styled.
*/
class CodeIndentation {
public:
  //! \param code The code. It has to outlive this object, unchanged.
  explicit CodeIndentation(const wxString &code);

  /*! The indentation of a line that starts at this position.

    Positions have to be asked for in ascending order.
  */
  std::size_t DepthAt(std::size_t position);

private:
  //! Reads the code up to this position
  void ReadUpTo(std::size_t position);
  //! Adds a tab's width to the current indentation, for a "do" or an "if"
  void IndentStatementBody();

  //! The next character to read
  wxString::const_iterator m_next;
  wxString::const_iterator m_end;
  //! The position of m_next
  std::size_t m_position = 0;
  //! Did reading stop inside a string?
  bool m_inString = false;
  //! By how many characters each open parenthesis indents what is inside it
  std::vector<std::size_t> m_depths{0};
};

} // namespace wxm

#endif // CODEINDENTATION_H
