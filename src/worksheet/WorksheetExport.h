// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2012-2013 Doug Ilijev <doug.ilijev@gmail.com>
//            (C) 2015-2026 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  Document serializers extracted from the Worksheet class.

  These functions turn a worksheet's cell tree into HTML, LaTeX and .mac/.wxm
  batch files, plus the RTF document frame used by the clipboard code. They
  are document functionality, not view functionality: they read only the cell
  tree and the Configuration, never the scrolling/cursor/mouse state, which is
  why they live outside the Worksheet class. Worksheet keeps thin wrappers
  that add the view-side bracketing (busy cursor, clip-region toggling, the
  saved-flag and backup-file dance).

  test_WorksheetExport pins the byte-exact output of everything in here.
*/

#ifndef WORKSHEETEXPORT_H
#define WORKSHEETEXPORT_H

#include <wx/gdicmn.h>
#include <wx/string.h>
#include <wx/textfile.h>
#include <cstdint>
#include <memory>
#include <vector>

class Cell;
class ViewCellPointers;
class GroupCell;
class Configuration;

namespace WorksheetExport {
/*! Export the tree to an HTML file.

  Writes the HTML, with its stylesheet inlined, to \a file. The equation
  images (in the format selected by Configuration::HTMLequationFormat()),
  animations, embedded images and the optional .wxmx copy of the document are
  either embedded into the same file as data: URIs
  (Configuration::HTMLExportSelfContained(), off by default) or written into
  a <name>_htmlimg directory next to it (the default).

  \param cellPointers and \param hCaret are only passed through to the
  embedded .wxmx copy, which stores the cursor position.
*/
bool ExportToHTML(GroupCell *tree, Configuration *configuration,
                  const wxString &file,
                  ViewCellPointers *cellPointers, GroupCell *hCaret);

/*! Copy the cell range into a fresh list of cells.

  \param asData
  - true:  The cells are copied in the cell list order.
  - false: The cells are copied in the draw list order
*/
std::unique_ptr<Cell> CopySelection(Cell *start, Cell *end, bool asData = false);

//! Render the cell range into an image file; returns the image's size.
wxSize CopyToFile(const wxString &file, Cell *start, Cell *end, bool asData,
                  double scale, const Configuration *const *configuration);

/*! Export the tree to a Typst document (GH #2687)

  Images go to a <name>_img directory beside it, as in the LaTeX export.
*/
bool ExportToTypst(GroupCell *tree, Configuration *configuration,
                   const wxString &file);

/*! The plots whose gnuplot commands came with the worksheet and aren't approved

  ExportToTeX() runs a plot's gnuplot commands to write it as a vector PDF.
  Since those can run any program it leaves the plots listed here as bitmaps,
  unless the user agreed to run them (Cell::ApproveGnuplotSource()).
*/
std::vector<Cell *> PlotsNeedingApproval(GroupCell *tree);

//! Export the tree to a LaTeX document; images go to a <name>_img directory.
bool ExportToTeX(GroupCell *tree, Configuration *configuration,
                 const wxString &file, ViewCellPointers *cellPointers,
                 GroupCell *hCaret);

/*! Serialize the tree as .wxm (wxm = true) or .mac lines into output.

  \param cellMap With fixReorderedIndices, the (%iN)/(%oN) indices are
  rewritten through this map (see CalculateReorderedCellIndices) so the
  numbering matches a fresh evaluation order.
*/
void ExportToMAC(wxTextFile &output, GroupCell *tree, bool wxm,
                 const std::vector<int> &cellMap, bool fixReorderedIndices);

//! Add a (possibly multi-line) string to output as individual lines.
void AddLineToFile(wxTextFile &output, const wxString &s);

/*! Determine the (%iN)/(%oN) indices a fresh evaluation would assign.

  Fills cellMap with old-index -> new-index so ExportToMAC can renumber
  references inside the exported code.
*/
void CalculateReorderedCellIndices(GroupCell *tree, int &cellIndex,
                                   std::vector<int> &cellMap);

/*! The RTF document header: font, color and stylesheet tables.

  \param extraColors Colours (0xRRGGBB) to append to the colour table after
         the styles' ones, for text the user coloured: the k-th of them
         (counting from 1) is colour number RTFStyleColors() + k.
*/
wxString RTFStart(Configuration *configuration,
                  const std::vector<std::uint32_t> &extraColors = {});

//! How many colours RTFStart() puts into the colour table for the styles
std::size_t RTFStyleColors();

//! The RTF document footer matching RTFStart().
wxString RTFEnd();

/*! Render a range of GroupCells as one self-contained HTML document (GH
  #2265/#2266/#2267): the stylesheet is inlined into a <style> element and
  every image is inlined as a base64 data: URI, so the result has no
  external file references at all and can be dropped straight onto the
  clipboard for "Copy as HTML" or otherwise used outside the context of the
  original document's directory.

  Unlike ExportToHTML() this never touches the user's own files: any
  temporary files it needs (images have to be rendered to a real path, see
  OutCommon.cpp's PrivateTempDir() for why) are written to and cleaned up
  from a private, mode-0700 scratch directory.

  \param startGroup, \param endGroup  The inclusive range of top-level cells
  to render (both must be non-null and endGroup must be reachable from
  startGroup via GetNext()).
  \return the HTML document, or an empty string if the private scratch
  directory couldn't be created.
*/
wxString SelectionToSelfContainedHTML(GroupCell *startGroup,
                                      GroupCell *endGroup,
                                      Configuration *configuration);

/*! Render a list of output cells as one self-contained HTML document (GH #2369)

  What "Copy as HTML" uses when the selection is part of a cell's output, not
  whole cells -- for example a block of a matrix's entries, which
  Worksheet::CopySelection() hands over as a new matrix of just that block.
  The cells are rendered the way SelectionToSelfContainedHTML() renders a
  cell's output, with the same inlined stylesheet and images.

  \param cells  The first cell of the list; the list is not modified.
  \return the HTML document, or an empty string if cells is null or the
  private scratch directory couldn't be created.
*/
wxString OutputToSelfContainedHTML(Cell *cells, Configuration *configuration);
/*! A MathML document showing a list of cells, nicely indented

  What "Copy as MathML" puts on the clipboard. Carries the Maxima command as
  an annotation unless the cells contain a label.
*/
wxString CellsToMathML(const Cell *cells);

/*! The RTF for a list of cells, without RTFStart() and RTFEnd()

  \param cells A copy of a selection or an output.
  \param matrixEntries If true, and cells is a single matrix all of whose
  entries are plain text, the RTF is a table of those entries (see
  MatrCell::ToRTFTable()). Otherwise it is the cells' ordinary RTF, maths
  as equations.
*/
wxString CellsRTFBody(const Cell *cells, bool matrixEntries);

/*! The LaTeX of the cells from start to end (inclusive; nullptr: to the end)

  What "Copy as LaTeX" makes of part of an output, without the \\[ and \\]
  around it: a label starts an equation of its own ("\\]\n\\[" in between),
  as \\tag{}s can't share one.

  \param splitAtLabels   Whether labels start a new equation (only for maths,
                         not for whole cells).
  \param equationPerLine Whether every line of the output starts a new
                         equation, too -- needed when the labels are left out.
*/
wxString CellsToTeX(const Cell *start, const Cell *end, bool splitAtLabels,
                    bool equationPerLine);

//! The Typst of part of an output ("$ ... $"), or an empty string
wxString CellsToTypst(const Cell *start, const Cell *end);

/*! The delimiter between the values of a CSV file

  A comma, unless that is the decimal separator: then a tab.
*/
wxString CSVDelimiter();

//! The plain text of the cells from start to end, a line per output line
wxString CellsToText(const Cell *start, const Cell *end);

/*! The Octave/Matlab code of the cells from start to end

  Walks the draw list, as a cell that is broken into lines is copied as the
  cells it is shown as. If start is a GroupCell: the output of every code
  cell up to end, and the text of the other cells as % comments.
*/
wxString CellsToMatlab(const Cell *start, const Cell *end);

/*! The FriCAS code of the cells from start to end (wxm::MaximaToFriCAS())

  If start is a GroupCell, every group cell from start to end: a code
  cell's input and its output, and other cells' text as FriCAS comments.
  Otherwise part of an output, one statement per output line. Labels,
  plots and animations are left out, error and warning messages become
  comments.
*/
wxString CellsToFriCAS(const Cell *start, const Cell *end);

//! The file formats OutputToFile() can write, chosen by the file's extension
enum class OutputFileFormat {
  unknown, png, jpeg, bmp, xpm, svg, emf, pdf,
  // The formats of "Copy as" that aren't pictures
  tex, typst, text, matlab, csv, mathml, rtf, html, gif };

//! Is this one of the formats that are written as text (all but pictures)?
bool IsTextOutputFormat(OutputFileFormat format);

/*! The format OutputToFile() writes a file of this name in

  Goes by the extension, ignoring its case: .png, .jpg/.jpeg, .bmp, .xpm,
  .svg, .emf, .pdf, and the other formats of the "Copy as" menu: .tex,
  .typ (Typst), .txt, .m (Octave/Matlab), .csv, .mml (MathML), .rtf,
  .html/.htm and .gif (an animation). Returns OutputFileFormat::unknown for anything else, and
  for .emf/.pdf where this wxMaxima can't write them (EMF only exists on
  Windows, PDF needs wxPdfDocument): OutputToFile() then writes nothing.
*/
OutputFileFormat OutputFileFormatFor(const wxString &file);

//! The extensions OutputFileFormatFor() knows on this build, for messages
wxString OutputFileExtensions();

//! What OutputToFile() achieved
enum class OutputFileResult { ok, noOutput, unknownFormat, failed,
  //! .csv for an output without exactly one matrix
  notAMatrix,
  //! .gif for an output without exactly one animation
  notAnAnimation };

/*! Copy a cell's output for rendering, optionally without its labels

  Copies in draw-list order, as CopySelection() does. Without labels, every
  LabelCell -- the "(%o1)" in front of a result, or a user label -- is left
  out; a forced line break it started moves to the cell that follows, so
  every result still starts a line of its own. A label-less disp() output's
  first cell also sits in the label slot, but isn't a LabelCell, and stays.

  \param output The first cell of the output list (GroupCell::GetLabel()).
  \param labels Whether to keep the labels.
  \param asData Copy the cells as they are, not as they are broken into
                lines (see CopySelection()): what the text formats need.
  \return The copy, or nullptr if nothing is left.
*/
std::unique_ptr<Cell> CopyOutput(Cell *output, bool labels,
                                 bool asData = false);

/*! OutputToFile() for the formats IsTextOutputFormat() names, and GIF

  \param output The first cell of the output list (GroupCell::GetLabel()).
*/
OutputFileResult TextOutputToFile(Cell *output, const wxString &file,
                                  OutputFileFormat format,
                                  Configuration *const *configuration,
                                  bool labels);

/*! Render a cell's whole output into a file (wxoutputtofile())

  The output is rendered as "Copy as image"/"Save selection to file" render a
  selection, with the light style set whatever the worksheet looks like:
  bitmaps with BitmapOut, SVG with Svgout, EMF with Emfout and PDF with
  Pdfout (a page cut to the output, the fonts embedded). The other formats
  are what the matching "Copy as" entry makes of the output, written as
  UTF-8: LaTeX always with \\[ \\] around each equation, CSV only for an
  output with exactly one matrix and GIF only for one with exactly one
  animation (other cells, such as labels or messages, don't count).

  \param group  The cell whose output is written.
  \param file   The file to (over)write. Its extension decides the format,
                see OutputFileFormatFor().
  \param scale  The scale of a bitmap or SVG; ignored for EMF and PDF.
  \param labels Whether the output's labels are written, too
                (see CopyOutput()).
  \param width  If > 0, the width in pixels of a bitmap or SVG, in place of
                scale: a bitmap gets exactly this width, an SVG about it
                (text doesn't scale linearly, and an SVG can't be resampled).
                Ignored for EMF and PDF, like scale.
*/
OutputFileResult OutputToFile(GroupCell *group, const wxString &file,
                              double scale,
                              Configuration *const *configuration,
                              bool labels = true, int width = 0);
} // namespace WorksheetExport

#endif // WORKSHEETEXPORT_H
