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

#ifndef WXM_EMBEDDEDTRANSLATIONS_H
#define WXM_EMBEDDEDTRANSLATIONS_H

#include "EmbeddedArchive.h"
#include <wx/arrstr.h>
#include <wx/translation.h>

/*! Loads wxMaxima's translations from the copy compiled into the binary

  Builds with WXM_EMBED_TRANSLATIONS (the default on Windows and macOS) carry
  every language's wxMaxima.mo in a zip archive inside the executable, named
  <language>.mo (de.mo, pt_BR.mo, ...). That way the translations can't go
  missing because a package put them somewhere wxMaxima doesn't look, and
  nobody who can write to one of the directories wxMaxima searches can swap
  them for something else.

  For wxMaxima's own catalogue the embedded copy comes first. Everything
  else is a wxFileTranslationsLoader's job, as without this class: the
  catalogues of wxWidgets itself ("wxstd"), which belong to the wxWidgets
  installation, and a language that isn't embedded, so that a translator can
  still try out a new .mo file by putting it where wxMaxima looks for them.
*/
class EmbeddedTranslationsLoader : public wxFileTranslationsLoader
{
public:
  /*! \param catalogues The zip archive holding the .mo files
      \param domain The catalogue the archive holds: wxMaxima's own
   */
  explicit EmbeddedTranslationsLoader(wxm::EmbeddedData catalogues,
                                      const wxString &domain = wxS("wxMaxima"));

  wxMsgCatalog *LoadCatalog(const wxString &domain,
                            const wxString &lang) override;
  wxArrayString GetAvailableTranslations(const wxString &domain) const override;

  //! The languages the binary has a translation for, sorted
  wxArrayString EmbeddedLanguages() const;

  /*! The name a language's catalogue has in the archive

    Drops what a locale name may carry after the language and country:
    "de_DE.UTF-8" and "sr_RS@latin" become "de_DE" and "sr_RS". wxTranslations
    itself tries the bare language ("de") next if there is no "de_DE".
  */
  static wxString CatalogueName(const wxString &lang);

  /*! The embedded catalogues LoadCatalog() has loaded so far

    For the log: this loader runs before wxMaxima has a log window, when a
    wxLogMessage() would pop up a dialog.
  */
  const wxArrayString &LoadedEmbedded() const { return m_loadedEmbedded; }

private:
  wxm::EmbeddedArchive m_archive;
  wxArrayString m_loadedEmbedded;
  wxString m_domain;
};

#endif // WXM_EMBEDDEDTRANSLATIONS_H
