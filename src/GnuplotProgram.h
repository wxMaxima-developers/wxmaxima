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
  Is the program Maxima names as gnuplot one wxMaxima may run itself?

  Maxima tells wxMaxima which gnuplot to use (its variable gnuplot_command),
  and wxMaxima runs that program on its own: to ask it which terminals it
  offers, for "Pop out interactively" and in Help > Troubleshooting. Whatever
  sets that variable -- a maxima-init.mac, a package, a worksheet -- could
  make wxMaxima start any program. So wxMaxima runs it without asking only if
  its name is one of gnuplot's own; any other program the user has to allow
  once (remembered by its path).
*/

#ifndef WXM_GNUPLOTPROGRAM_H
#define WXM_GNUPLOTPROGRAM_H

#include <wx/string.h>

class wxConfigBase;

namespace wxm {

/*! Does this command name one of gnuplot's own programs?

  Only the file name counts, case-insensitively and without a ".exe", ".com"
  or ".bat" ending: gnuplot, wgnuplot, pgnuplot, with an optional version
  ("gnuplot5", "gnuplot-6.0") and an optional build flavour ("gnuplot-qt",
  "gnuplot-x11", "gnuplot-nox", "gnuplot-wx"). Surrounding quotes are
  ignored. An empty command is not a gnuplot.
*/
bool IsKnownGnuplotProgram(const wxString &command);

//! Has the user allowed this (otherwise unknown) program to be run as gnuplot?
bool GnuplotProgramApproved(wxConfigBase *config, const wxString &command);

//! Remembers that the user allowed this program to be run as gnuplot.
void ApproveGnuplotProgram(wxConfigBase *config, const wxString &command);

} // namespace wxm

#endif // WXM_GNUPLOTPROGRAM_H
