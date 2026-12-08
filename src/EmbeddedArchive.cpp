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
  Reads zip archives that are compiled into the binary.
*/

#include "EmbeddedArchive.h"

#include <wx/log.h>
#include <wx/mstream.h>
#include <wx/zipstrm.h>

#include <memory>
#include <vector>

namespace wxm {

// Both functions silence wxWidgets' own messages about a damaged archive:
// they report failure through their result, and the translations are read
// before wxMaxima has a log window, when a message would become a dialog.

std::vector<wxString> EmbeddedArchive::Names() const {
  wxLogNull quiet;
  std::vector<wxString> names;
  if (Empty())
    return names;
  wxMemoryInputStream input(m_data.data, m_data.size);
  wxZipInputStream zip(input);
  std::unique_ptr<wxZipEntry> entry;
  while (entry.reset(zip.GetNextEntry()), entry)
    if (!entry->IsDir())
      names.push_back(entry->GetName(wxPATH_UNIX));
  return names;
}

bool EmbeddedArchive::Read(const wxString &name, wxMemoryBuffer &contents) const {
  wxLogNull quiet;
  if (Empty())
    return false;
  wxMemoryInputStream input(m_data.data, m_data.size);
  wxZipInputStream zip(input);
  std::unique_ptr<wxZipEntry> entry;
  while (entry.reset(zip.GetNextEntry()), entry) {
    if (entry->IsDir() || (entry->GetName(wxPATH_UNIX) != name))
      continue;
    contents.Clear();
    // GetSize() is what the archive says; a damaged archive may say anything,
    // so it is only a hint and the loop below reads until the end.
    const auto expected = entry->GetSize();
    if ((expected > 0) && (expected < (wxFileOffset{1} << 30)))
      contents.SetBufSize(static_cast<size_t>(expected));
    // On the heap: 64 KB on the stack is more than MSVC's analyser (PREfast)
    // accepts for one function, and more than a thread's stack may have.
    std::vector<char> buffer(65536);
    while (zip.CanRead()) {
      zip.Read(buffer.data(), buffer.size());
      const size_t got = zip.LastRead();
      if (got == 0)
        break;
      contents.AppendData(buffer.data(), got);
    }
    // A checksum error or a truncated member: don't hand out half a file.
    return zip.GetLastError() == wxSTREAM_EOF || zip.GetLastError() == wxSTREAM_NO_ERROR;
  }
  return false;
}

} // namespace wxm
