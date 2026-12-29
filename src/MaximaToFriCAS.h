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
  Translates Maxima code to FriCAS code, for "Copy for FriCAS".

  This is deliberately not a full translator -- that would need to
  understand every Maxima function and program construct. It only handles
  what is easy to get right:

  - The places where the two languages spell the same thing differently:
    `x:1` is `x := 1`, `f(x):=x^2` is `f(x) == x^2`, `#` is `~=`, `inf` is
    `%plusInfinity`, `{a,b}` is `set([a,b])`, `n!` is `factorial(n)`, `A.B`
    is `A*B`, and `matrix([1,2],[3,4])` is `matrix([[1,2],[3,4]])`.
  - Functions whose arguments are arranged differently: `diff()` becomes
    `D()`; `integrate(f,x,a,b)`, `sum(f,k,a,b)` and `product(f,k,a,b)` take
    a segment (`x = a..b`), and `limit(f,x,a)` an equation (`x = a`).
  - A short list of functions FriCAS knows under another name (`gamma` is
    `Gamma`, `realpart` is `real`, ...).

  Everything else is copied unchanged. A Maxima function FriCAS doesn't have
  therefore arrives under its Maxima name, so FriCAS complains about it
  instead of quietly calculating something else. Maxima's own syntax and
  FriCAS' overlap a lot (`%pi`, `%e`, `%i`, `^`, `sqrt()`, lists, `=`,
  `and`/`or`/`not`, ...), which is what makes this worth doing at all.

  Statements end in a line break (`;`) or in a `;` (`$`, which in FriCAS too
  means "don't show the result"), and comments become FriCAS' `--` comments
  ahead of the statement they were in.

  The rules were checked against FriCAS 1.3.10. GUI-free, so
  test_MaximaToFriCAS can pin them directly.
*/

#ifndef MAXIMATOFRICAS_H
#define MAXIMATOFRICAS_H

#include <wx/string.h>

namespace wxm {

/*! Translates Maxima code (one or more statements) to FriCAS code

  \param maxima The Maxima code. A statement without a terminator counts
  as one that ends in ";".
  \return The FriCAS code, one statement per line, without a trailing line
  break.
*/
wxString MaximaToFriCAS(const wxString &maxima);

} // namespace wxm

#endif // MAXIMATOFRICAS_H
