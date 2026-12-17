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
  The Unicode operators wxMaxima accepts in code but plain Maxima doesn't.

  A code cell may contain "3 ≥ 2", "a·b", "x²" or "½": wxMaxima replaces them
  by their ASCII spelling before it sends a cell to Maxima
  (Worksheet::UnicodeToMaxima()). Both that and the .mac export
  (Format::TreeToWXM()) take the list from here, so that a .mac file is a
  program plain Maxima can run, as the worksheet is in wxMaxima.

  Not in this list: the symbols wxMathML.lisp makes Maxima aliases of
  (π, √, ∑, ⋀, ...). Those are names Maxima only knows inside wxMaxima, and
  replacing them would need more than a character mapping.
*/

#ifndef WXM_UNICODEOPERATORS_H
#define WXM_UNICODEOPERATORS_H

#include <wx/string.h>
#include <utility>
#include <vector>

class Configuration;

namespace wxm {

//! Each character wxMaxima replaces, and what Maxima reads instead.
const std::vector<std::pair<wxString, wxString>> &UnicodeOperatorReplacements();

/*! Replaces every UnicodeOperatorReplacements() character in Maxima code

  Unlike Worksheet::UnicodeToMaxima() it leaves strings, comments and Lisp
  alone and changes nothing else (no spaces, no parentheses), so running it
  twice gives the same as running it once.
*/
wxString UnicodeOperatorsToAscii(const wxString &code,
                                 const Configuration *configuration);

} // namespace wxm

#endif // WXM_UNICODEOPERATORS_H
