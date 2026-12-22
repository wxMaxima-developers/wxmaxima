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
  Re-renders a plot as a vector PDF from the gnuplot script that made it.

  The LaTeX export writes every plot as the bitmap the worksheet shows (a PNG),
  which isn't scalable. TeX can't include an SVG without running Inkscape, but
  pdfLaTeX, LuaLaTeX, XeLaTeX and dvipdfmx all include PDF. So, where a plot
  still has its gnuplot script, gnuplot is run once more with its pdfcairo
  terminal and the PDF is written next to the PNG; the export's
  \\includegraphics names neither extension, so each engine takes the PDF and
  falls back to the PNG where there is none.
*/

#ifndef WXM_GNUPLOTPDF_H
#define WXM_GNUPLOTPDF_H

#include <wx/string.h>

namespace wxm {
/*! The gnuplot script that writes the plot of script as a PDF to pdfFile

  Every terminal and output a plot script selects is dropped (Maxima's
  scripts select one in the preamble and again further down), and a pdfcairo
  terminal is selected instead. Its size, font and fontscale come from the
  last terminal the script selected with a size: a pngcairo plot of W x H
  pixels draws its text at 72 dpi, so a PDF of W/72 x H/72 inches has text of
  the same size relative to the plot, whatever size TeX scales it to.

  GUI-free, and needs no gnuplot: test_GnuplotPdf checks it directly.
*/
wxString GnuplotPdfScript(const wxString &script, const wxString &pdfFile);

/*! Runs gnuplot on the plot script scriptFile, writing a PDF to pdfFile

  Waits for gnuplot to finish. Returns false, and leaves no file behind, if
  gnuplot is empty, can't be run, has no pdfcairo terminal or fails, or if it
  hasn't finished after timeoutSeconds (not on MS Windows).
*/
bool RenderGnuplotPdf(const wxString &gnuplot, const wxString &scriptFile,
                      const wxString &pdfFile, int timeoutSeconds = 120);
} // namespace wxm

#endif // WXM_GNUPLOTPDF_H
