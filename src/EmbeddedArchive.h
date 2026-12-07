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

#ifndef WXM_EMBEDDEDARCHIVE_H
#define WXM_EMBEDDEDARCHIVE_H

#include "EmbeddedData.h"
#include <wx/buffer.h>
#include <wx/string.h>
#include <vector>

namespace wxm {
/*! A zip archive that is compiled into the binary

  Lots of small files (one translation catalogue per language, the pages and
  pictures of the manual) are embedded as one zip archive: one file to embed,
  and deflate shrinks text such as .mo or .html files to a third or so. Each
  member is decompressed only when it is asked for, so a binary carrying 50
  languages only ever unpacks the one in use.

  Reads the data in place: the archive never needs to be copied.
*/
class EmbeddedArchive {
public:
  explicit EmbeddedArchive(EmbeddedData data) : m_data(data) {}
  //! The names of the archive's files, in the order the archive lists them
  std::vector<wxString> Names() const;
  /*! Decompresses the file with the given name

    \return true and the contents in \p contents if the archive has such a
    file and it could be read, false otherwise.
  */
  bool Read(const wxString &name, wxMemoryBuffer &contents) const;
  //! True if the archive holds no data at all (i.e. nothing was embedded)
  bool Empty() const { return m_data.Empty(); }

private:
  EmbeddedData m_data;
};
} // namespace wxm

#endif // WXM_EMBEDDEDARCHIVE_H
