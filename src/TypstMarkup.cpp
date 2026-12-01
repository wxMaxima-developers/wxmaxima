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
  The building blocks of the Typst export; see TypstMarkup.h.
*/

#include "TypstMarkup.h"

#include <algorithm>

namespace wxm::typst {
namespace {

/*! Whether Typst counts this character as part of a name

  Decided without the C library's locale, which in the C locale knows no
  letters outside ASCII: Typst does, so "αβ" is a name, too. Everything that
  isn't ASCII, punctuation or a symbol is treated as a letter.
*/
bool IsLetter(wxUniChar ch) {
  const auto c = static_cast<unsigned long>(ch.GetValue());
  if (c < 0x80)
    return ((c >= 'a') && (c <= 'z')) || ((c >= 'A') && (c <= 'Z'));
  // Latin-1 letters, without × and ÷
  if ((c >= 0xC0) && (c <= 0x24F))
    return (c != 0xD7) && (c != 0xF7);
  // Greek and Cyrillic
  return ((c >= 0x370) && (c <= 0x3FF)) || ((c >= 0x400) && (c <= 0x4FF));
}

bool IsDigit(wxUniChar ch) { return (ch >= wxS('0')) && (ch <= wxS('9')); }

bool IsOpening(wxUniChar ch) {
  return (ch == wxS('(')) || (ch == wxS('[')) || (ch == wxS('{'));
}

bool IsClosing(wxUniChar ch) {
  return (ch == wxS(')')) || (ch == wxS(']')) || (ch == wxS('}'));
}

/*! The index of the delimiter that closes the one at start, or npos

  Strings and escaped characters are skipped, so neither a "(" in a string nor
  a \( counts.
*/
size_t MatchingClose(const wxString &math, size_t start) {
  int depth = 0;
  for (size_t i = start; i < math.Length(); i++) {
    const wxUniChar ch = math[i];
    if (ch == wxS('\\')) {
      i++;
      continue;
    }
    if (ch == wxS('"')) {
      for (i++; (i < math.Length()) && (math[i] != wxS('"')); i++)
        if (math[i] == wxS('\\'))
          i++;
      continue;
    }
    if (IsOpening(ch))
      depth++;
    else if (IsClosing(ch)) {
      depth--;
      if (depth == 0)
        return i;
    }
  }
  return wxString::npos;
}

//! A run of letters (and the digits that follow them) Typst reads as a name
bool HasMultiLetterName(const wxString &text) {
  int run = 0;
  for (const auto &ch : text) {
    if (IsLetter(ch) || ((run > 0) && IsDigit(ch))) {
      if (++run > 1)
        return true;
    } else
      run = 0;
  }
  return false;
}
} // namespace

wxString String(const wxString &text) {
  wxString result = wxS("\"");
  for (const auto &ch : text) {
    if (ch == wxS('\\'))
      result += wxS("\\\\");
    else if (ch == wxS('"'))
      result += wxS("\\\"");
    else if (ch == wxS('\n'))
      result += wxS("\\n");
    else if (ch == wxS('\t'))
      result += wxS("\\t");
    else if (ch != wxS('\r'))
      result += ch;
  }
  return result + wxS("\"");
}

wxString MathText(const wxString &text) {
  if (HasMultiLetterName(text))
    return String(text);
  // Everything else Typst maths gives a meaning of its own. Commas and
  // semicolons are left to Arg(), as they are only special inside a call.
  static const wxString special = wxS("\\$#\"_^&@/*'()[]{}|<>~`");
  wxString result;
  for (const auto &ch : text) {
    if (special.Find(ch) != wxNOT_FOUND)
      result += wxS('\\');
    result += ch;
  }
  return result;
}

bool IsParenGroup(const wxString &math) {
  wxString core = math;
  core.Trim(true).Trim(false);
  return core.StartsWith(wxS("(")) &&
    (MatchingClose(core, 0) == core.Length() - 1);
}

bool IsAtom(const wxString &math) {
  wxString core = math;
  core.Trim(true).Trim(false);
  if (core.IsEmpty())
    return false;
  if (core.Length() == 1)
    return true;
  // An escaped character
  if ((core.Length() == 2) && (core[0] == wxS('\\')))
    return true;
  // A number: digits, at most one decimal point, not at the end
  if (IsDigit(core[0])) {
    bool point = false;
    for (const auto &ch : core) {
      if (ch == wxS('.')) {
        if (point)
          return false;
        point = true;
      } else if (!IsDigit(ch))
        return false;
    }
    return !core.EndsWith(wxS("."));
  }
  // A string, with no unescaped quote before its end
  if (core[0] == wxS('"')) {
    for (size_t i = 1; i < core.Length(); i++) {
      if (core[i] == wxS('\\'))
        i++;
      else if (core[i] == wxS('"'))
        return i == core.Length() - 1;
    }
    return false;
  }
  // A group in delimiters
  if (IsOpening(core[0]))
    return MatchingClose(core, 0) == core.Length() - 1;
  // A name like pi or dots.h, possibly called: sqrt(x), op("asin")
  if (IsLetter(core[0])) {
    size_t i = 0;
    while ((i < core.Length()) && (IsLetter(core[i]) || (core[i] == wxS('.'))))
      i++;
    if (i == core.Length())
      return true;
    return (core[i] == wxS('(')) && (MatchingClose(core, i) == core.Length() - 1);
  }
  return false;
}

wxString Script(const wxString &math) {
  wxString core = math;
  core.Trim(true).Trim(false);
  if (core.IsEmpty())
    return wxS("\"\"");
  if (IsParenGroup(core) || !IsAtom(core))
    return wxS("(") + core + wxS(")");
  return core;
}

wxString Arg(const wxString &math) {
  wxString core = math;
  core.Trim(true).Trim(false);
  if (core.IsEmpty())
    return wxS("\"\"");
  wxString result;
  int depth = 0;
  for (size_t i = 0; i < core.Length(); i++) {
    const wxUniChar ch = core[i];
    if (ch == wxS('\\')) {
      result += ch;
      if (++i < core.Length())
        result += core[i];
      continue;
    }
    if (ch == wxS('"')) {
      result += ch;
      for (i++; i < core.Length(); i++) {
        result += core[i];
        if (core[i] == wxS('\\')) {
          if (++i < core.Length())
            result += core[i];
        } else if (core[i] == wxS('"'))
          break;
      }
      continue;
    }
    if (IsOpening(ch))
      depth++;
    else if (IsClosing(ch))
      depth--;
    if ((depth == 0) && ((ch == wxS(',')) || (ch == wxS(';'))))
      result += wxS('\\');
    result += ch;
  }
  return result;
}

wxString Attach(const wxString &base, const wxString &sup, const wxString &sub,
                const wxString &preSup, const wxString &preSub) {
  if (preSup.IsEmpty() && preSub.IsEmpty() && IsAtom(base)) {
    wxString result = base;
    result.Trim(true).Trim(false);
    if (!sub.IsEmpty())
      result += wxS("_") + Script(sub);
    if (!sup.IsEmpty())
      result += wxS("^") + Script(sup);
    return result;
  }
  // tr and br rather than t and b: those would put the scripts above and
  // below a base Typst considers a big operator.
  wxString result = wxS("attach(") + Arg(base);
  if (!sup.IsEmpty())
    result += wxS(", tr: ") + Arg(sup);
  if (!sub.IsEmpty())
    result += wxS(", br: ") + Arg(sub);
  if (!preSup.IsEmpty())
    result += wxS(", tl: ") + Arg(preSup);
  if (!preSub.IsEmpty())
    result += wxS(", bl: ") + Arg(preSub);
  return result + wxS(")");
}

wxString Join(const wxString &a, const wxString &b) {
  if (a.IsEmpty())
    return b;
  if (b.IsEmpty())
    return a;
  if (a.EndsWith(wxS(" ")) || b.StartsWith(wxS(" ")))
    return a + b;
  return a + wxS(" ") + b;
}

wxString Markup(const wxString &text, bool keepBullets) {
  // Escaped anywhere. "*" and "_" would start strong and emphasized text,
  // "<"/">" a label, "@" a reference, "#" code, "$" maths, "[" and "]" a
  // content block, "`" raw text and "~" a non-breaking space.
  static const wxString special = wxS("\\#$*_`<>@[]~");
  wxString result;
  bool lineStart = true;
  for (size_t i = 0; i < text.Length(); i++) {
    const wxUniChar ch = text[i];
    if (ch == wxS('\n')) {
      result += ch;
      lineStart = true;
      continue;
    }
    if (lineStart && ((ch == wxS(' ')) || (ch == wxS('\t')))) {
      result += ch;
      continue;
    }
    if (lineStart) {
      lineStart = false;
      if (keepBullets && text.Mid(i).StartsWith(wxS("* "))) {
        result += wxS("* ");
        i++;
        // The item's text, after the bullet, may itself start with a marker.
        while ((i + 1 < text.Length()) && (text[i + 1] == wxS(' ')))
          result += text[++i];
        lineStart = true;
        continue;
      }
      // At the start of a line these begin a heading, a list or a term list
      if ((ch == wxS('=')) || (ch == wxS('-')) || (ch == wxS('+')) ||
          (ch == wxS('/'))) {
        result += wxS('\\');
        result += ch;
        continue;
      }
      // ... and "1." a numbered list.
      if (IsDigit(ch)) {
        size_t end = i;
        while ((end < text.Length()) && IsDigit(text[end]))
          end++;
        if ((end < text.Length()) && (text[end] == wxS('.'))) {
          result += text.Mid(i, end - i) + wxS("\\.");
          i = end;
          continue;
        }
      }
    }
    // "//" and "/*" start a comment
    if ((ch == wxS('/')) && (i + 1 < text.Length()) &&
        ((text[i + 1] == wxS('/')) || (text[i + 1] == wxS('*')))) {
      result += wxS("\\/");
      continue;
    }
    if (special.Find(ch) != wxNOT_FOUND)
      result += wxS('\\');
    result += ch;
  }
  return result;
}

wxString RawBlock(const wxString &code, const wxString &lang) {
  size_t longest = 0;
  size_t run = 0;
  for (const auto &ch : code) {
    if (ch == wxS('`'))
      longest = std::max(longest, ++run);
    else
      run = 0;
  }
  const wxString fence(wxS('`'), std::max<size_t>(3, longest + 1));
  return fence + lang + wxS("\n") + code + wxS("\n") + fence;
}

} // namespace wxm::typst
