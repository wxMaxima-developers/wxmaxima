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
  The plain-text flavour wxMaxima puts on the clipboard (GH #2748).
*/

#ifndef WXM_CLIPBOARDTEXT_H
#define WXM_CLIPBOARDTEXT_H

#include <wx/dataobj.h>

namespace wxm {

/*! A wxTextDataObject whose every advertised format carries the text.

  On GTK, wxTextDataObject offers the text twice: as UTF8_STRING
  (wxDF_UNICODETEXT) and as the legacy STRING target (wxDF_TEXT), and
  encodes the latter in the C library's current locale. Where that locale
  cannot represent the text -- the "C" locale and anything non-ASCII, a
  Greek letter, a multiplication dot -- the conversion fails and STRING is
  advertised with no bytes behind it.

  Until wxWidgets 3.3.4 that was hidden whenever the text was part of a
  wxDataObjectComposite, which is how wxMaxima offers almost every copy:
  the composite asked its children for their preferred format's data
  whatever format was requested, so STRING got the UTF-8 bytes. 3.3.4
  passes the requested format on, and the empty STRING flavour became
  visible (GH #2748, first noticed by test_WorksheetClipboard on Fedora).

  This class keeps wxWidgets' encoding wherever it works and only falls back
  to the UTF-8 the composite used to hand out when it doesn't, so a program
  that asks for STRING never gets an empty paste.
*/
class ClipboardTextDataObject final : public wxTextDataObject
{
public:
  explicit ClipboardTextDataObject(const wxString &text = wxEmptyString)
    : wxTextDataObject(text) {}

  size_t GetDataSize(const wxDataFormat &format) const override;
  bool GetDataHere(const wxDataFormat &format, void *buf) const override;

  // Don't hide the base class' other overloads
  using wxTextDataObject::GetDataSize;
  using wxTextDataObject::GetDataHere;

private:
  //! The format to encode the text in when asked for format
  wxDataFormat EncodingFor(const wxDataFormat &format) const;
};

} // namespace wxm

#endif // WXM_CLIPBOARDTEXT_H
