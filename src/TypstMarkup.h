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
  The building blocks of the Typst export (GH #2687).

  Typst's maths syntax looks like LaTeX's with the backslashes taken out, but
  it reads differently in a few places that an exporter has to get right, and
  that each cell's ToTypst() would otherwise have to get right on its own:

  - Several letters in a row are one name: "ab" is the variable ab, which
    doesn't exist, and is an error. A name of more than one letter is therefore
    written as a string, "ab", which Typst sets upright, as the LaTeX export's
    \\mathrm{ab} does. Single letters stay bare and italic.
  - A name directly followed by "(" is a function call, so "dot(x)" puts a dot
    accent on x. Cells are therefore joined with a space (Join()); spaces
    between tokens don't show in Typst maths.
  - "/" is a fraction, "_" and "^" attach scripts, "&" aligns, "#" starts code,
    "$" ends the equation and "//" a comment: in text they are escaped with a
    backslash (MathText()).
  - Round parentheses around a script or a fraction's operand only group, they
    don't show: x^(a+b). So a script that is more than one token gets them
    (Script()) and one that already is a parenthesized group gets a second pair,
    or the parentheses Maxima wanted to show would vanish.
  - Inside a function call's parentheses "," and ";" separate the arguments.
    Arg() escapes the ones that belong to the maths.

  GUI-free, so test_TypstMarkup can pin it directly.
*/

#ifndef TYPSTMARKUP_H
#define TYPSTMARKUP_H

#include <wx/string.h>

namespace wxm::typst {

//! A Typst string literal: "text", with backslashes, quotes and newlines escaped
wxString String(const wxString &text);

/*! A piece of text in maths: bare if Typst reads it as what it shows, else a string

  Text containing a word of two or more letters becomes a String() (Typst would
  read the word as a variable name). Otherwise every character Typst maths
  treats specially is escaped with a backslash.
*/
wxString MathText(const wxString &text);

/*! True if Typst reads this piece of maths as one unit

  A single character (or escaped character), a number, a name like pi or
  dots.h, a string, or a group in matching delimiters from start to end.
*/
bool IsAtom(const wxString &math);

//! True if math is one group in round parentheses from start to end
bool IsParenGroup(const wxString &math);

/*! Makes a piece of maths usable as a script: x^Script(...)

  Atoms stay as they are, anything else is put in parentheses -- which Typst
  then removes again, so a parenthesized group gets a second pair.
*/
wxString Script(const wxString &math);

/*! Makes a piece of maths usable as an argument of a function like sqrt()

  Escapes the commas and semicolons that are not inside a bracket, a string or
  a function call of their own, as those would separate arguments.
*/
wxString Arg(const wxString &math);

/*! A base with scripts attached

  \param base The base
  \param sup  The superscript, or empty
  \param sub  The subscript, or empty
  \param preSup  A superscript in front of the base, or empty
  \param preSub  A subscript in front of the base, or empty

  Written as base_sub^sup where that is enough, as attach() where the base is
  more than one unit or there are scripts in front.
*/
wxString Attach(const wxString &base, const wxString &sup,
                const wxString &sub = {}, const wxString &preSup = {},
                const wxString &preSub = {});

//! Two pieces of maths, separated by a space if both are there
wxString Join(const wxString &a, const wxString &b);

/*! Escapes text for Typst markup (prose, not maths)

  \param text The text
  \param keepBullets Leave a line's leading "* " alone, so the markdown pass
  that follows can still see the bullet.
*/
wxString Markup(const wxString &text, bool keepBullets = false);

/*! A raw (verbatim) block, fenced with more backticks than the code contains

  \param code The text
  \param lang The language tag, or empty
*/
wxString RawBlock(const wxString &code, const wxString &lang = {});

} // namespace wxm::typst

#endif // TYPSTMARKUP_H
