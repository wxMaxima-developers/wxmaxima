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
  Reading Maxima's stdout and stderr (MaximaConsole.h)
*/

#include "MaximaConsole.h"
#include <string_view>
#include <wx/mstream.h>

// Not CATCH_CONFIG_MAIN: see test_SyntaxErrorLocation.cpp for why.
#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxString Read(std::string_view text) {
  wxMemoryInputStream pipe(text.data(), text.size());
  wxTextInputStream stream(pipe, wxS('\t'), wxConvAuto(wxFONTENCODING_UTF8));
  return wxm::ReadWhatIsThere(stream, pipe);
}
} // namespace

SCENARIO("Everything a stream holds is read, up to its last character") {
  CHECK(Read("undefined variable: x") == wxS("undefined variable: x"));
  CHECK(Read("one\ntwo") == wxS("one\ntwo"));
  CHECK(Read("") == wxString());
  // One line is one line, whether it is terminated or not
  CHECK(Read("one\n") == wxS("one"));
}

SCENARIO("Gnuplot's harmless messages are no error") {
  CHECK(!wxm::ContainsErrorMessage(wxString()));
  CHECK(!wxm::ContainsErrorMessage(wxS("\n \n")));
  CHECK(!wxm::ContainsErrorMessage(wxS("End of animation sequence")));
  CHECK(!wxm::ContainsErrorMessage(wxS("End of animation sequence\r\n")));
  CHECK(!wxm::ContainsErrorMessage(
    wxS("End of animation sequence\n12 frames in animation sequence\n")));
}

SCENARIO("An error is found among harmless messages") {
  CHECK(wxm::ContainsErrorMessage(wxS("line 3: undefined variable: x")));
  CHECK(wxm::ContainsErrorMessage(
    wxS("End of animation sequence\nline 3: undefined variable: x\n")));
}

int main(int argc, char *argv[]) { return Catch::Session().run(argc, argv); }
