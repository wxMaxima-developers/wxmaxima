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
  Which programs wxMaxima runs as gnuplot without asking.
*/

#include "GnuplotProgram.h"

#include <wx/config.h>
#include <wx/filename.h>
#include <wx/regex.h>
#include <wx/tokenzr.h>

namespace wxm {
namespace {
//! The config key holding the approved programs, one path per line.
const wxString approvedKey = wxS("Security/approvedGnuplotPrograms");

//! The command without the quotes wxMaxima puts around a path with blanks.
wxString Unquoted(wxString command) {
  command.Trim(true).Trim(false);
  while ((command.Length() >= 2) &&
         (((command.StartsWith(wxS("\"")) && command.EndsWith(wxS("\"")))) ||
          ((command.StartsWith(wxS("'")) && command.EndsWith(wxS("'"))))))
    command = command.Mid(1, command.Length() - 2);
  return command;
}
} // namespace

bool IsKnownGnuplotProgram(const wxString &command) {
  const wxString path = Unquoted(command);
  if (path.IsEmpty())
    return false;
  // Both separators on every platform: the name comes from Maxima, which on
  // Windows may well use forward slashes.
  wxString name = path.AfterLast(wxS('/')).AfterLast(wxS('\\')).Lower();
  for (const auto &ending : {wxS(".exe"), wxS(".com"), wxS(".bat")})
    if (name.EndsWith(ending)) {
      name = name.Left(name.Length() - wxStrlen(ending));
      break;
    }
  static const wxRegEx gnuplotName(
    wxS("^[wp]?gnuplot([-_]?[0-9]+(\\.[0-9]+)*)?(-(qt|x11|nox|wx|wxt))?$"),
    wxRE_EXTENDED | wxRE_NOSUB);
  return gnuplotName.Matches(name);
}

bool GnuplotProgramApproved(wxConfigBase *config, const wxString &command) {
  if (!config)
    return false;
  const wxString path = Unquoted(command);
  if (path.IsEmpty())
    return false;
  wxStringTokenizer approved(config->Read(approvedKey, wxEmptyString), wxS("\n"));
  while (approved.HasMoreTokens())
    if (approved.GetNextToken() == path)
      return true;
  return false;
}

void ApproveGnuplotProgram(wxConfigBase *config, const wxString &command) {
  if (!config || GnuplotProgramApproved(config, command))
    return;
  const wxString path = Unquoted(command);
  if (path.IsEmpty() || path.Contains(wxS("\n")))
    return;
  wxString approved = config->Read(approvedKey, wxEmptyString);
  if (!approved.IsEmpty())
    approved += wxS("\n");
  config->Write(approvedKey, approved + path);
}

} // namespace wxm
