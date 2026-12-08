// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2026 The wxMaxima developers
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
//  Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA  02111-1307  USA
//
//  SPDX-License-Identifier: GPL-2.0+

/*! \file
  Pins how a plot's gnuplot script is turned into one that writes a PDF
  (GnuplotPdf.h), for the LaTeX export's vector plots. Needs no gnuplot.
*/

#include "GnuplotPdf.h"

// Not CATCH_CONFIG_MAIN: see test_SyntaxErrorLocation.cpp
#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
//! The start of a script plot2d writes for a wxplot2d() (Maxima 5.46)
const wxString plot2d =
  wxS("reset\n"
      "unset output\n"
      "unset multiplot\n"
      "set terminal pngcairo dashed background \"white\" enhanced font "
      "\"arial,10\" fontscale 1.0 size 1200,900; set zeroaxis;; \n"
      "set zero 0.0\n"
      "set term pngcairo\n"
      "set output \"/tmp/maxout_1.png\"\n"
      "set title \"a;b\"\n"
      "plot [0. : 5.] '-' notitle with lines\n");

//! How often needle occurs in haystack
int Count(const wxString &haystack, const wxString &needle) {
  int count = 0;
  for (size_t pos = haystack.find(needle); pos != wxString::npos;
       pos = haystack.find(needle, pos + needle.Length()))
    count++;
  return count;
}
} // namespace

SCENARIO("A plot script is turned into one that writes a PDF") {
  const wxString script = wxm::GnuplotPdfScript(plot2d, wxS("/tmp/x/p_1.pdf"));
  INFO("script:\n" << script);
  THEN("it selects pdfcairo, with the font and the size of the bitmap") {
    // 1200x900 pixels at the 72 dpi the cairo terminals draw text with
    CHECK(script.StartsWith(
            wxS("set terminal pdfcairo enhanced font \"arial,10\" fontscale 1.0 "
                "size 16.667in,12.500in\nset output '/tmp/x/p_1.pdf'\n")));
  }
  THEN("no other terminal or output survives") {
    CHECK(Count(script, wxS("set term")) == 1);
    CHECK(Count(script, wxS("set output ")) == 1);
    CHECK(Count(script, wxS("unset output")) == 1);
    CHECK(!script.Contains(wxS("png")));
    CHECK(!script.Contains(wxS("unset output\nunset multiplot")));
  }
  THEN("the rest of a line is kept, and a quoted semicolon isn't a separator") {
    CHECK(script.Contains(wxS("\n set zeroaxis;;")));
    CHECK(script.Contains(wxS("\nset title \"a;b\"\n")));
    CHECK(script.Contains(wxS("\nset zero 0.0\n")));
  }
  THEN("the output is closed at the end, which finishes the PDF") {
    CHECK(script.EndsWith(wxS("unset output\n")));
  }
}

SCENARIO("A size with a unit, and an SVG terminal") {
  CHECK(wxm::GnuplotPdfScript(wxS("set terminal pdfcairo size 10cm,5cm\nplot x\n"),
                              wxS("a.pdf"))
          .StartsWith(wxS("set terminal pdfcairo enhanced size 10cm,5cm\n")));
  CHECK(wxm::GnuplotPdfScript(wxS("set terminal svg size 720,360 font \",16\"\nplot x\n"),
                              wxS("a.pdf"))
          .StartsWith(wxS("set terminal pdfcairo enhanced font \",16\" size "
                          "10.000in,5.000in\n")));
}

SCENARIO("Statements that only look like a terminal or output stay") {
  const wxString script =
    wxm::GnuplotPdfScript(wxS("set tics out\nset offsets 1,1,1,1\n"
                              "set origin 0,0\nset title 'set term x'\n"),
                          wxS("a.pdf"));
  CHECK(script.Contains(wxS("\nset tics out\nset offsets 1,1,1,1\n"
                            "set origin 0,0\nset title 'set term x'\n")));
}

SCENARIO("A file name is quoted for gnuplot") {
  CHECK(wxm::GnuplotPdfScript(wxS(""), wxS("C:\\a b\\it's.pdf"))
          .Contains(wxS("set output 'C:/a b/it''s.pdf'\n")));
}

int main(int argc, char *argv[]) { return Catch::Session().run(argc, argv); }
