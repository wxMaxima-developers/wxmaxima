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

  This file declares helpers that take the arguments of a Maxima command
  apart.
*/

#ifndef MAXIMAARGUMENTS_H
#define MAXIMAARGUMENTS_H

#include <vector>
#include <wx/string.h>

namespace wxm {

/*! Splits a string at its top-level commas

  Commas inside of parentheses, brackets, braces and strings don't count, so
  "f(x,y), [x,-5,5]" has two parts. Blanks around the parts are removed; an
  empty string has no parts.
*/
std::vector<wxString> SplitAtCommas(const wxString &text);

/*! The arguments of a function call like "plot2d(sin(x),[x,-5,5])$"

  Everything after the closing parenthesis is ignored; a missing closing
  parenthesis is treated as if it was there. Empty if there is no opening one.
*/
std::vector<wxString> CallArguments(const wxString &command);

/*! Whether text is a list, that is: whether its first character is a "[" that
  is closed by its last one. Not true for "[a]+[b]".
*/
bool IsMaximaList(const wxString &text);

/*! The elements of a list, or an empty vector if text isn't one */
std::vector<wxString> ListElements(const wxString &text);

/*! The contents of a Maxima string literal, or text itself if it isn't one

  The reverse of MaximaStringLiteral().
*/
wxString UnquoteMaximaString(const wxString &text);

} // namespace wxm

#endif // MAXIMAARGUMENTS_H
