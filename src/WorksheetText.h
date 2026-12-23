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
//  You should have received a copy of the GNU General Public License
//  along with this program; if not, write to the Free Software
//  Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA
//
//  SPDX-License-Identifier: GPL-2.0+

/*! \file
  Worksheets as text, for version control: --print-wxm and --textdiff.

  A .wxmx is a zip file, which neither a person nor a program like git can
  read in a diff. Its .wxm form is plain text that holds everything a person
  edits (the cells' text, but no output, no text formatting and no attached
  files). So "wxmaxima --print-wxm file.wxmx" prints that text, which is what
  git's textconv wants, and "wxmaxima --textdiff a.wxmx b.wxmx" prints a
  unified diff of it.

  "wxmaxima --export=sheet.wxmx sheet.wxm" turns a .wxm into a .wxmx the
  same way, without a display: a .wxm has no output, so its content.xml is
  only the cells' text, written here from the Format::WXMCell that
  Format::CellsFromWXM() reads.

  All of these have to work where nothing else of wxMaxima does: without a display
  (a git hook on a server, a terminal over ssh) and without starting Maxima.
  wxWidgets' GUI can't even be initialised without a display, and cells need
  it initialised. So main() runs these before it initialises anything, and
  this file reads a .wxmx's content.xml straight into Format::WXMCell, which
  Format::CellToWXM() then writes exactly as a .wxm save would --
  test_WorksheetText checks that against the cell-based save for every
  worksheet among the tests. Only wxBase and wxXML are used here, and nothing
  that needs wxWidgets to be initialised.
*/

#ifndef WXM_WORKSHEETTEXT_H
#define WXM_WORKSHEETTEXT_H

#include "WXMformat.h"
#include <optional>
#include <vector>
#include <wx/string.h>

namespace wxm::worksheettext {

/*! A worksheet file as the text of a .wxm file

  A .wxmx (recognised by its contents, not by its name: version control
  systems hand temporary files with other names to their diff tools) is
  converted. Anything else is a text file already (a .wxm, a .mac, ...) and
  is returned as it is, with its line endings made "\n".

  \param error Says why if nothing could be read.
  \return std::nullopt if the file couldn't be read.
*/
std::optional<wxString> FileToWXM(const wxString &file, wxString *error = nullptr);

/*! The cells of a worksheet file, as a .wxm keeps them

  A .wxmx is recognised by its contents, as in FileToWXM(); anything else is
  read as a .wxm.
*/
std::optional<std::vector<Format::WXMCell>> ReadCells(const wxString &file,
                                                      wxString *error = nullptr);

/*! The content.xml of a .wxmx with these cells

  What wxMaxima itself would save for a worksheet made of these cells, before
  it has been evaluated.

  \param files Receives the files the document refers to (the images of
  image cells) with their names in the .wxmx.
*/
wxString ContentXML(const std::vector<Format::WXMCell> &cells,
                    std::vector<std::pair<wxString, wxMemoryBuffer>> *files);

/*! Saves these cells as a .wxmx

  Writes the file under a temporary name first, so a failure leaves an
  existing file as it was.
*/
bool WriteWXMX(const std::vector<Format::WXMCell> &cells, const wxString &file,
               wxString *error = nullptr);

/*! The .wxm text of a .wxmx's content.xml

  \param attachmentsFile The .wxmx the images of image cells are read from.
  \return std::nullopt if the XML isn't a wxMaxima document.
*/
std::optional<wxString> ContentXMLToWXM(const wxString &xml,
                                        const wxString &attachmentsFile,
                                        wxString *error = nullptr);

/*! A unified diff of two texts, as GNU diff -u prints it

  \param from The old text, in lines separated by "\n".
  \param to The new text.
  \param fromLabel What the "---" line names the old text.
  \param toLabel What the "+++" line names the new text.
  \param context How many unchanged lines to show around each change.
  \return An empty string if the texts are equal.
*/
wxString UnifiedDiff(const wxString &from, const wxString &to,
                     const wxString &fromLabel, const wxString &toLabel,
                     int context = 3);

//! Exit codes of --textdiff, the same as diff's
enum DiffExitCode { Same = 0, Different = 1, Trouble = 2 };

/*! Does the command line (the program first) ask for something RunIfRequested() does?

  That is --print-wxm, --textdiff, or an --export that needs no worksheet
  window: one file, no --batch or --eval, and only exports to .wxm (from a
  .wxm or .wxmx) or to .wxmx (from a .wxm).
*/
bool IsRequested(const std::vector<wxString> &args);

/*! Runs --print-wxm, --textdiff or an --export if IsRequested()

  Called by main() before wxWidgets is initialised, so nothing here may need
  that: the point is that it works without a display.

  \param args The arguments, the program first.
  \return The exit code if the command has run; std::nullopt otherwise, in
  which case wxMaxima starts as usual (and does any --export itself).
*/
std::optional<int> RunIfRequested(const std::vector<wxString> &args);

} // namespace wxm::worksheettext

#endif // WXM_WORKSHEETTEXT_H
