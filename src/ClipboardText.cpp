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

#include "ClipboardText.h"

namespace wxm {

wxDataFormat ClipboardTextDataObject::EncodingFor(const wxDataFormat &format) const {
  // An empty text legitimately has no bytes in any encoding.
  if (GetText().empty())
    return format;
  // The base class returns 0 exactly when the conversion to the requested
  // encoding failed. Then the preferred format's encoding is what a
  // composite used to hand out for every format before wxWidgets 3.3.4.
  if (wxTextDataObject::GetDataSize(format) == 0)
    return GetPreferredFormat();
  return format;
}

size_t ClipboardTextDataObject::GetDataSize(const wxDataFormat &format) const {
  return wxTextDataObject::GetDataSize(EncodingFor(format));
}

bool ClipboardTextDataObject::GetDataHere(const wxDataFormat &format,
                                          void *buf) const {
  return wxTextDataObject::GetDataHere(EncodingFor(format), buf);
}

} // namespace wxm
