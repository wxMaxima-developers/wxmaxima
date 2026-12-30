// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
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

#include <algorithm>
#include <iterator>
#include <utility>
#include "StringUtils.h"


namespace wxm {

  const wxString emptyString;

  wxUniChar XmlCharacter(wxUniChar ch) {
    const auto value = ch.GetValue();
    const bool allowed = (value >= 0x20)
                           ? ((value != 0xFFFE) && (value != 0xFFFF))
                           : ((value == '\t') || (value == '\n') || (value == '\r'));
    return allowed ? ch : wxUniChar(0xFFFD);
  }

  namespace {
    //! Does wxString keep a character outside the BMP as a surrogate pair?
    constexpr bool stringIsUtf16 = (sizeof(wxStringCharType) == 2);

    //! Can UTF-8 express this code unit on its own: no surrogate, nothing above U+10FFFF?
    bool EncodableOnItsOwn(wxUniChar ch) {
      const auto value = ch.GetValue();
      return (value < 0xD800) || ((value > 0xDFFF) && (value <= 0x10FFFF));
    }
  } // namespace

  bool SplitsSurrogatePair(const wxString &text, std::size_t pos) {
    return (pos > 0) && (pos < text.length()) &&
      IsHighSurrogate(text[pos - 1]) && IsLowSurrogate(text[pos]);
  }

  std::size_t NextCharacter(const wxString &text, std::size_t pos) {
    if (pos >= text.length())
      return text.length();
    ++pos;
    if (SplitsSurrogatePair(text, pos))
      ++pos;
    return pos;
  }

  std::size_t PreviousCharacter(const wxString &text, std::size_t pos) {
    pos = std::min(pos, text.length());
    if (pos == 0)
      return 0;
    --pos;
    if (SplitsSurrogatePair(text, pos))
      --pos;
    return pos;
  }

  void ReplaceUnencodableCharacters(wxString &str) {
    // Nearly every text is fine as it is: don't copy it then.
    bool needed = false;
    for (const wxUniChar ch : std::as_const(str))
      if (!EncodableOnItsOwn(ch)) {
        needed = true;
        break;
      }
    if (!needed)
      return;

    wxString replaced;
    replaced.reserve(str.length());
    const wxString::const_iterator end = str.end();
    for (wxString::const_iterator it = str.begin(); it != end; ++it) {
      const wxUniChar ch = *it;
      if (EncodableOnItsOwn(ch)) {
        replaced += ch;
        continue;
      }
      if constexpr (stringIsUtf16) {
        const wxString::const_iterator next = it + 1;
        if (IsHighSurrogate(ch) && (next != end) && IsLowSurrogate(*next)) {
          replaced += ch;
          replaced += *next;
          it = next;
          continue;
        }
      }
      replaced += wxUniChar(0xFFFD);
    }
    str = std::move(replaced);
  }

  void ReplaceNonXmlCharacters(wxString &str) {
    ReplaceUnencodableCharacters(str);
    // Nearly every text is fine as it is: don't copy it then.
    bool needed = false;
    for (const wxUniChar ch : std::as_const(str))
      if (XmlCharacter(ch) != ch) {
        needed = true;
        break;
      }
    if (!needed)
      return;

    wxString replaced;
    replaced.reserve(str.length());
    for (const wxUniChar ch : std::as_const(str))
      replaced += XmlCharacter(ch);
    str = std::move(replaced);
  }

  // String normalization

  void NormalizeEOLsRemoveNULs(wxString *str) {
    using std::swap;
    wxString normalized;
    normalized.reserve(str->size());

    // Clean up the output from zeroes, and normalize the line endings
    wxStringCharType prevCh = {};
    for (auto const ch : const_cast<const wxString &>(*str)) {
      if (ch == '\0') {                          /* "\0" -> "" */
      } else if (prevCh == '\r' && ch != '\n') { /* "\r[^\n]" -> "\n" */
        normalized += '\n';
      } else if (ch != '\r') {
        normalized += ch;
      }
      prevCh = ch;
    }
    if (prevCh == '\r') { /* "\r$" -> "\n" */
      normalized += '\n';
    }

    swap(*str, normalized);
  }

} // namespace wxm
