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
  Reading and judging what the Maxima process writes to its stdout and stderr.

  Results arrive over the network socket; these streams carry what gnuplot and
  the Lisp below Maxima have to say. Without any GUI, so a unit test can check it.
*/

#ifndef MAXIMACONSOLE_H
#define MAXIMACONSOLE_H

#include <wx/stream.h>
#include <wx/string.h>
#include <wx/tokenzr.h>
#include <wx/txtstrm.h>

namespace wxm {

/*! Reads what a pipe holds right now

  Asks CanRead() before each character instead of after it: the other order lost
  the last character of everything not followed by more output.
*/
inline wxString ReadWhatIsThere(wxTextInputStream &text, const wxInputStream &pipe) {
  wxString contents;
  while (pipe.CanRead()) {
    const wxChar ch = text.GetChar();
    if (ch == wxS('\0'))
      break;
    contents += ch;
  }
  // The end of the last line isn't an additional, empty line
  if (contents.EndsWith(wxS("\n")))
    contents.RemoveLast();
  return contents;
}

/*! Is there anything in stderr output the user should know about?

  Gnuplot and the libraries it uses write a few messages that don't mean that
  something went wrong.
*/
inline bool ContainsErrorMessage(const wxString &text) {
  wxStringTokenizer lines(text, wxS("\r\n"));
  while (lines.HasMoreTokens()) {
    wxString line = lines.GetNextToken();
    line.Trim(true).Trim(false);
    if (line.IsEmpty() || (line == wxS("End of animation sequence")) ||
        line.Contains(wxS("frames in animation sequence")) ||
        // may occur with Gnuplot 6 and fontconfig
        (line == wxS("Fontconfig warning: using without calling FcInit()")) ||
        // Maybe related to Gnuplot / Wayland?
        (line == wxS("QSocketNotifier: Can only be used with threads started with QThread")))
      continue;
    return true;
  }
  return false;
}

} // namespace wxm

#endif // MAXIMACONSOLE_H
