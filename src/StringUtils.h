// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2020 Kuba Ober <kuba@mareimbrium.org>
//
//  Everyone is permitted to copy and distribute verbatim copies
//  of this licence document, but changing it is not allowed.
//
//                       WXWINDOWS LIBRARY LICENCE
//     TERMS AND CONDITIONS FOR COPYING, DISTRIBUTION AND MODIFICATION
//
//  This library is free software; you can redistribute it and/or modify it
//  under the terms of the GNU Library General Public Licence as published by
//  the Free Software Foundation; either version 2 of the Licence, or (at your
//  option) any later version.
//
//  This library is distributed in the hope that it will be useful, but WITHOUT
//  ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
//  FITNESS FOR A PARTICULAR PURPOSE.  See the GNU Library General Public
//  Licence for more details.
//
//  You should have received a copy of the GNU Library General Public Licence
//  along with this software, usually in a file named COPYING.LIB.  If not,
//  write to the Free Software Foundation, Inc., 51 Franklin Street, Fifth
//  Floor, Boston, MA 02110-1301 USA.
//
//  EXCEPTION NOTICE
//
//  1. As a special exception, the copyright holders of this library give
//  permission for additional uses of the text contained in this release of the
//  library as licenced under the wxWindows Library Licence, applying either
//  version 3.1 of the Licence, or (at your option) any later version of the
//  Licence as published by the copyright holders of version 3.1 of the Licence
//  document.
//
//  2. The exception is that you may use, copy, link, modify and distribute
//  under your own terms, binary object code versions of works based on the
//  Library.
//
//  3. If you copy code from files distributed under the terms of the GNU
//  General Public Licence or the GNU Library General Public Licence into a
//  copy of this library, as this licence permits, the exception does not apply
//  to the code that you add in this way.  To avoid misleading anyone as to the
//  status of such modified files, you must delete this exception notice from
//  such code and/or adjust the licensing conditions notice accordingly.
//
//  4. If you write modifications of your own for this library, it is your
//  choice whether to permit this exception to apply to your modifications.  If
//  you do not wish that, you must delete the exception notice from such code
//  and/or adjust the licensing conditions notice accordingly.
//
//  SPDX-License-Identifier: wxWindows

#ifndef WXMAXIMA_STRINGUTILS_H
#define WXMAXIMA_STRINGUTILS_H

#include <wx/string.h>
#include <wx/translation.h>
#include <cstddef>
#include <string>

namespace wxm {

/*! An empty instance of the wxString object.
 *
 * This instance can be returned by const reference where an empty string is
 * desired.
 * This is different from wxEmptyString, the latter being of a different type.
 * The code `const wxString &fun() { return wxEmptyString; }` is undefined
 * behavior, as a temporary wxString instance is returned.
 */
  extern const wxString emptyString;

/*! Provides a static instance of a string - it will only be constructed once.
 *
 * Usage: S_("foo") - in place of wxS("foo")
 */
#define S_(string) ([]()->const wxString &{ static const wxString str(wxS(string)); return str; }())

/*! Translates a string literal that contains characters outside ASCII.
 *
 * Use it instead of _() for such a literal: _() hands its narrow string to
 * wxString, which decodes it with the C library's current character set,
 * so outside a UTF-8 locale "⇔" would reach the catalogue lookup as
 * garbage. wxS() decodes it at compile time instead. Wrapping a wxS()
 * literal in _() is no alternative: xgettext only extracts a literal that
 * is the macro's direct argument, so such strings never reached the
 * translators. xgettext knows this macro as a keyword
 * (locales/wxMaxima/CMakeLists.txt), and the ctest
 * check-translatable-literals fails on a wxS() inside _().
 */
#define TR_(string) wxGetTranslation(wxS(string))


// UTF-8 conversion

/*! wxString -> UTF-8 std::string.
 *
 * Lives here rather than in the files that need it because both of them --
 * the MCP tools and the AI providers -- talk to nlohmann::json, which accepts
 * no other encoding. They used to carry a private copy each, which a unity
 * build (several .cpp files compiled as one translation unit) rejects: two
 * identical definitions in what has become one anonymous namespace.
 */
inline std::string ToUtf8(const wxString &s) { return s.ToUTF8().data(); }

//! UTF-8 std::string -> wxString. The inverse of ToUtf8().
inline wxString FromUtf8(const std::string &s) {
  return wxString::FromUTF8(s.c_str());
}

// Characters XML cannot contain

/*! This character, or U+FFFD if XML 1.0 has no way to express it.

  That concerns all control characters except tab, newline and carriage
  return, and the non-characters U+FFFE and U+FFFF. They may not even be
  written as "&#x1B;": one of them makes the whole document unreadable. Yet
  they do turn up, e.g. in text copied from a terminal, or in what Maxima
  prints for ascii(1).
*/
  wxUniChar XmlCharacter(wxUniChar ch);

/*! Applies XmlCharacter() to each character of the string.

  It first applies ReplaceUnencodableCharacters(), which a character-by-character
  check can't do: it needs to see both halves of a surrogate pair.
*/
  void ReplaceNonXmlCharacters(wxString &str);

// Characters a string holds as two code units

/*! Is this code unit the first half of a surrogate pair?

  Where wxString is UTF-16 (MS Windows), a character outside the Basic
  Multilingual Plane -- an emoji, a mathematical letter like 𝑥 -- takes two of
  the string's code units: a high surrogate followed by a low one. Where it
  is UTF-32 every character is one code unit, and a surrogate is no character
  at all.
*/
  inline bool IsHighSurrogate(wxUniChar ch) {
    return (ch.GetValue() >= 0xD800) && (ch.GetValue() <= 0xDBFF);
  }
//! Is this code unit the second half of a surrogate pair? See IsHighSurrogate().
  inline bool IsLowSurrogate(wxUniChar ch) {
    return (ch.GetValue() >= 0xDC00) && (ch.GetValue() <= 0xDFFF);
  }

/*! Does \p pos lie between the two halves of a surrogate pair?

  Such a position is no place in the text: text inserted there, or deleting
  what lies on one side of it, leaves half a character. No encoding can
  express that, so converting the text to UTF-8 fails, which made a worksheet
  unsaveable (see ReplaceUnencodableCharacters()).
*/
  bool SplitsSurrogatePair(const wxString &text, std::size_t pos);

//! The position behind the character that starts at \p pos: both halves of a surrogate pair.
  std::size_t NextCharacter(const wxString &text, std::size_t pos);

//! The position of the character that ends at \p pos: both halves of a surrogate pair.
  std::size_t PreviousCharacter(const wxString &text, std::size_t pos);

/*! Replaces with U+FFFD what can't be converted to UTF-8.

  That is a surrogate that isn't half of a pair (where wxString is UTF-16), or
  any surrogate (where it is UTF-32), and a value above U+10FFFF, which only a
  UTF-32 string can hold. One of them makes the conversion of the whole text
  fail: a .wxmx can then not be saved at all ("Produced invalid XML"), and a
  .wxm loses the line that holds it.
*/
  void ReplaceUnencodableCharacters(wxString &str);

// String normalization

//! Removes all NULs from the string, converts "\r\n" to "\n", and lone "\r" to "\n".
  void NormalizeEOLsRemoveNULs(wxString &str);

} // namespace wxm

#endif
