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
  Tests for wxm::IsKnownGnuplotProgram() and the remembered approvals of
  other programs Maxima names as gnuplot.
*/

#include "GnuplotProgram.h"

#include <wx/fileconf.h>
#include <wx/init.h>

// Not CATCH_CONFIG_MAIN: see test_SyntaxErrorLocation.cpp for why.
#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

using wxm::ApproveGnuplotProgram;
using wxm::GnuplotProgramApproved;
using wxm::IsKnownGnuplotProgram;

SCENARIO("gnuplot's own programs are run without asking") {
  for (const auto &name :
         {wxS("gnuplot"), wxS("wgnuplot"), wxS("pgnuplot"), wxS("gnuplot-qt"),
          wxS("gnuplot-x11"), wxS("gnuplot-nox"), wxS("gnuplot-wx"), wxS("gnuplot5"),
          wxS("gnuplot-6.0"), wxS("/usr/bin/gnuplot"), wxS("/opt/homebrew/bin/gnuplot"),
          wxS("C:\\Program Files\\gnuplot\\bin\\wgnuplot.exe"),
          wxS("\"C:\\Program Files\\gnuplot\\bin\\gnuplot.exe\""),
          wxS("C:/Program Files/gnuplot/bin/GNUPLOT.EXE"),
          wxS("/Applications/Gnuplot.app/Contents/Resources/bin/gnuplot"),
          wxS("gnuplot.bat")}) {
    INFO(wxString(name).utf8_string());
    CHECK(IsKnownGnuplotProgram(name));
  }
}

SCENARIO("Other programs named as gnuplot aren't") {
  for (const auto &name :
         {wxS(""), wxS("\"\""), wxS("sh"), wxS("/bin/sh"), wxS("cmd.exe"),
          wxS("C:\\Windows\\System32\\calc.exe"), wxS("gnuplot.sh"),
          wxS("notgnuplot"), wxS("gnuplot-evil"), wxS("gnuplotx"),
          wxS("/tmp/gnuplot/evil"), wxS("gnuplot;rm"), wxS("gnuplot -e x")}) {
    INFO(wxString(name).utf8_string());
    CHECK_FALSE(IsKnownGnuplotProgram(name));
  }
}

SCENARIO("An approved program stays approved, and only that one") {
  // In memory only: nothing touches the disk.
  wxFileConfig config(wxEmptyString, wxEmptyString, wxEmptyString, wxEmptyString, 0);
  const wxString mine = wxS("/home/me/bin/my-plotter");
  CHECK_FALSE(GnuplotProgramApproved(&config, mine));
  ApproveGnuplotProgram(&config, mine);
  CHECK(GnuplotProgramApproved(&config, mine));
  CHECK(GnuplotProgramApproved(&config, wxS("\"") + mine + wxS("\"")));
  CHECK_FALSE(GnuplotProgramApproved(&config, wxS("/home/me/bin/my")));
  CHECK_FALSE(GnuplotProgramApproved(&config, wxS("/home/me/bin/my-plotter2")));

  ApproveGnuplotProgram(&config, wxS("/opt/other"));
  ApproveGnuplotProgram(&config, mine);  // no duplicate
  CHECK(GnuplotProgramApproved(&config, wxS("/opt/other")));
  CHECK(config.Read(wxS("Security/approvedGnuplotPrograms"), wxEmptyString) ==
        mine + wxS("\n/opt/other"));

  // A newline would let one approval smuggle in another
  ApproveGnuplotProgram(&config, wxS("/a\n/b"));
  CHECK_FALSE(GnuplotProgramApproved(&config, wxS("/b")));
  CHECK_FALSE(GnuplotProgramApproved(nullptr, mine));
}

int main(int argc, char *argv[]) {
  wxInitializer initializer;
  return Catch::Session().run(argc, argv);
}
