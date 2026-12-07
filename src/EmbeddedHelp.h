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

#ifndef WXM_EMBEDDEDHELP_H
#define WXM_EMBEDDEDHELP_H

#include "EmbeddedArchive.h"
#include <wx/string.h>

namespace wxm {
/*! The HTML manual that is compiled into the binary

  Builds with WXM_EMBED_HELP (the default on Windows and macOS) carry the
  manual, its pictures and its translations as a zip archive inside the
  executable, so wxMaxima doesn't have to search for the installed copy,
  which every Linux distribution puts in a different place, and which
  whoever can write to one of the places searched could replace.

  The manual is shown by the help sidebar (wxWebView) or by the user's web
  browser, and the latter can only open real files. So the first time it is
  needed in a session, the archive is unpacked into a directory of the
  user's own (<UserConfDir>/manual, readable by nobody else), and every file
  that differs from the compiled-in one is written anew, so what is shown is
  always what was compiled in. Both
  then open the same file:// URLs as for an installed manual.
*/
class EmbeddedHelp {
public:
  //! Hands over the archive; main.cpp calls this if the build has one
  static void SetArchive(EmbeddedData data) { m_archive = data; }
  //! True if this build has a manual compiled in
  static bool Available() { return !m_archive.Empty(); }
  /*! The directory the manual has been unpacked to

    Unpacks it on the first call, into <userConfDir>/manual (the caller passes
    Dirstructure::UserConfDir(); a parameter so that this class needs nothing
    of the rest of wxMaxima and can be tested on its own). Empty if there is no compiled-in manual or
    unpacking failed: then wxMaxima looks for an installed manual, as builds
    without one do.
  */
  static wxString Directory(const wxString &userConfDir);

  /*! Unpacks an archive into a directory, creating it if need be

    Directories it creates can be entered by the user only. A file that
    already holds the right contents is left alone; any other is
    written under a temporary name and then renamed, so another wxMaxima
    showing the manual from there meanwhile never reads half a file.
    \return false if the archive was empty, damaged or a file couldn't be
    written; members with an unsafe name (see SafeMemberName()) are refused
    without failing the rest.
  */
  static bool Extract(const EmbeddedArchive &archive, const wxString &dir);

  /*! True if an archive member of this name stays inside the directory

    A relative path with "/" separators, none of whose parts is empty, "."
    or "..", and without a backslash or ":" (which Windows reads as a separator or
    a drive). The archive is our own, so this is defence in depth only.
  */
  static bool SafeMemberName(const wxString &name);

private:
  static EmbeddedData m_archive;
};
} // namespace wxm

#endif // WXM_EMBEDDEDHELP_H
