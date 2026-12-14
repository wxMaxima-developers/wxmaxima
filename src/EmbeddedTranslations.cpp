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
  Loads wxMaxima's translations from the copy compiled into the binary.
*/

#include "EmbeddedTranslations.h"

#include <wx/log.h>

EmbeddedTranslationsLoader::EmbeddedTranslationsLoader(wxm::EmbeddedData catalogues,
                                                       const wxString &domain)
  : m_archive(catalogues), m_domain(domain) {}

wxString EmbeddedTranslationsLoader::CatalogueName(const wxString &lang) {
  wxString name = lang.BeforeFirst(wxS('.')).BeforeFirst(wxS('@'));
  // Only letters, digits and "_" occur in a language name. Anything else
  // can't name a catalogue in the archive, and must not name a path.
  for (const auto ch : name)
    if (!wxIsalnum(ch) && (ch != wxS('_')))
      return wxEmptyString;
  return name;
}

wxMsgCatalog *EmbeddedTranslationsLoader::LoadCatalog(const wxString &domain,
                                                      const wxString &lang) {
  if (domain == m_domain) {
    const wxString name = CatalogueName(lang);
    wxMemoryBuffer data;
    if (!name.IsEmpty() && m_archive.Read(name + wxS(".mo"), data)) {
      // CreateFromData() copies the messages out, so it can read them from
      // data directly; no copy of our own is needed (and no memcpy() for
      // static analysers to wonder about).
      const wxScopedCharBuffer buffer = wxScopedCharBuffer::CreateNonOwned(
        static_cast<const char *>(data.GetData()), data.GetDataLen());
      // A raw pointer on purpose: wxTranslations takes ownership, and with
      // wxWidgets 3.2 a wxMsgCatalog can't even be deleted outside wxBase
      // (its inline destructor needs a symbol wxBase doesn't export).
      wxMsgCatalog *catalogue;
      {
        // Before the log window exists a message would be a dialog; a
        // damaged catalogue just isn't used.
        wxLogNull quiet;
        catalogue = wxMsgCatalog::CreateFromData(buffer, domain);
      }
      if (catalogue) {
        m_loadedEmbedded.Add(name);
        return catalogue;
      }
    }
  }
  return wxFileTranslationsLoader::LoadCatalog(domain, lang);
}

wxArrayString EmbeddedTranslationsLoader::EmbeddedLanguages() const {
  wxArrayString languages;
  for (const auto &file : m_archive.Names())
    if (file.EndsWith(wxS(".mo")))
      languages.Add(file.BeforeLast(wxS('.')));
  languages.Sort();
  return languages;
}

wxArrayString EmbeddedTranslationsLoader::GetAvailableTranslations(const wxString &domain) const {
  wxArrayString languages = wxFileTranslationsLoader::GetAvailableTranslations(domain);
  if (domain == m_domain)
    for (const auto &language : EmbeddedLanguages())
      if (languages.Index(language) == wxNOT_FOUND)
        languages.Add(language);
  return languages;
}
