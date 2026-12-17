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
  Telling the caller of a command-line run why it stopped.

  A --batch or --export run is usually started by a script, which sees
  nothing of the log window: everything wxLogMessage() says only reaches it
  with --logtostderr. What a script needs to know -- that Maxima reported an
  error, asked a question nobody can answer, or that an export failed --
  therefore also goes to stderr, through ReportOnStderr().

  On Windows, wxmaxima.exe is a GUI-subsystem program, and its stderr is
  only connected to anything if the caller handed it one: wxmaxima-cli.exe
  does, and main.cpp's RedirectStdioToParent() binds it. Without one
  (wxMaxima started from a desktop icon) the write simply goes nowhere.
*/

#ifndef WXM_STDERRREPORT_H
#define WXM_STDERRREPORT_H

#include <wx/string.h>
#include <cstdio>

namespace wxm {

//! Writes "wxMaxima: <message>" and a line break to stderr, as UTF-8.
inline void ReportOnStderr(const wxString &message) {
  const wxString line = wxS("wxMaxima: ") + message + wxS("\n");
  const wxScopedCharBuffer utf8 = line.utf8_str();
  std::fwrite(utf8.data(), 1, utf8.length(), stderr);
  std::fflush(stderr);
}

} // namespace wxm

#endif // WXM_STDERRREPORT_H
