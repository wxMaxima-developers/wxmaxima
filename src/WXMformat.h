// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2008-2009 Ziga Lenarcic <zigalenarcic@users.sourceforge.net>
//            (C) 2012-2013 Doug Ilijev <doug.ilijev@gmail.com>
//            (C) 2015-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
//            (C) 2020      Kuba Ober <kuba@bertec.com>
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

#ifndef WXMFORMAT_H
#define WXMFORMAT_H

#include <memory>
#include "cells/GroupCell.h"
#include <vector>

class wxTextBuffer;

//! An identifier for each of the headers in a WXM file
// This enum's elements must be synchronized with (GroupCell.h) GroupType
enum WXMHeaderId {
  WXM_INVALID = GC_TYPE_INVALID,
  WXM_INPUT = GC_TYPE_CODE,
  WXM_TITLE = GC_TYPE_TITLE,
  WXM_SECTION = GC_TYPE_SECTION,
  WXM_SUBSECTION = GC_TYPE_SUBSECTION,
  WXM_SUBSUBSECTION = GC_TYPE_SUBSUBSECTION,
  WXM_HEADING5 = GC_TYPE_HEADING5,
  WXM_HEADING6 = GC_TYPE_HEADING6,
  WXM_COMMENT = GC_TYPE_TEXT,
  WXM_CAPTION = GC_TYPE_IMAGE,
  WXM_PAGEBREAK = GC_TYPE_PAGEBREAK,
  WXM_IMAGE,
  WXM_ANSWER,
  WXM_QUESTION,
  WXM_FOLD, WXM_FOLD_END,
  WXM_HIDE,
  WXM_AUTOANSWER,
  // The WXM_HIDDEN_* entries try to recover broken wxm files
  WXM_HIDDEN_INPUT = GC_TYPE_CODE + 128,
  WXM_HIDDEN_TITLE = GC_TYPE_TITLE + 128,
  WXM_HIDDEN_SECTION = GC_TYPE_SECTION + 128,
  WXM_HIDDEN_SUBSECTION = GC_TYPE_SUBSECTION + 128,
  WXM_HIDDEN_SUBSUBSECTION = GC_TYPE_SUBSUBSECTION + 128,
  WXM_HIDDEN_HEADING5 = GC_TYPE_HEADING5 + 128,
  WXM_HIDDEN_HEADING6 = GC_TYPE_HEADING6 + 128,
  WXM_HIDDEN_COMMENT = GC_TYPE_TEXT + 128,
  WXM_HIDDEN_CAPTION = GC_TYPE_IMAGE + 128,

  WXM_MAX // Must be the last member
};

namespace Format
{
  //! How a .wxm file keeps a text cell's "/*" and "*/" from ending its comment (GH #1907)
  enum class TextEscaping {
    //! A U+2060 word joiner between each '*' and '/'. Written since 26.11.
    WordJoiner,
    //! "&" as "&amp;" and a '/' next to a '*' as "&#47;". Written by 26.09 and 26.10.
    HtmlEntities
  };

/*! What a .wxm file keeps of one cell

  A .wxm has no room for output, text formatting or attached files, so this
  is all of a cell that ends up in one. Format::TreeToWXM() turns a cell into
  one of these, and wxm::WorksheetText builds them straight from a .wxmx
  file's content.xml, without making any cells (which need a display). Both
  write the result with CellToWXM(), so a .wxm written either way is the
  same.
*/
  struct WXMCell {
    //! The cell's type. An attachment is written as the text cell it is saved as.
    GroupType type = GC_TYPE_CODE;
    //! The text of the cell's editor
    wxString text;
    //! Is the cell's output hidden?
    bool hidden = false;
    //! The remembered answers to Maxima's questions (code cells only), in order
    std::vector<std::pair<wxString, wxString>> knownAnswers;
    //! Does the cell answer Maxima's questions on its own (code cells only)?
    bool autoAnswer = false;
    //! Does the image cell contain an image?
    bool hasImage = false;
    //! An image cell's image file's extension, e.g. "png"; empty if it has none
    wxString imageExtension;
    //! An image cell's image file, as it is stored
    wxMemoryBuffer image;
    //! The cells folded into this one (headings only)
    std::vector<WXMCell> folded;
  };

  /*! Remembers an answer to a question as GroupCell::SetAnswer() does

    A question is answered once: a new answer replaces the old one in its
    place. An empty answer is ignored.
  */
  void AddKnownAnswer(WXMCell &cell, const wxString &question, const wxString &answer);

  //! What a .wxm file keeps of a cell and the cells folded into it
  WXMCell ToWXMCell(GroupCell *cell);

  //! A cell and the ones folded into it, as text in a .wxm file
  wxString CellToWXM(const WXMCell &cell);

/*! A whole .wxm file made of these cells

  What Worksheet::ExportToWXM() writes: the header lines, the cells and the
  lines at the end, with "\n" line endings.
*/
  wxString DocumentToWXM(const std::vector<WXMCell> &cells);

/*! Convert a given cell to its wxm representation.
 * \param wxm
 * - true: We mean to export to a .wxm file.
 * - false: We generate a.mac file instead that doesn't look nice with a dedicated comment per input line.
 * \param cell The starting cell of the tree of cells that is to be converted
 */
  wxString TreeToWXM(GroupCell *cell, bool wxm = true);

/*! Reads a .wxm file's lines into what it says about its cells

  Builds no cells, so it needs no display: wxmaxima --export can turn a .wxm
  into a .wxmx before wxWidgets starts its GUI. TreeFromWXM() makes the cells.

  \param depth How deeply this is folded inside other cells; past 250 the
  fold is dropped.
  \param escaping How the text cells are escaped. A file's "Created with
  wxMaxima" line overrides it.
*/
  std::vector<WXMCell> CellsFromWXM(const std::vector<wxString> &wxmLines, int depth = 0,
                                    TextEscaping escaping = TextEscaping::WordJoiner);

  //! The worksheet cells CellsFromWXM() read
  std::unique_ptr<GroupCell> TreeFromWXMCells(const std::vector<WXMCell> &cells,
                                              Configuration *config);

/*! Converts a wxm description into individual cells

  \param escaping How the text cells are escaped. A file's "Created with
  wxMaxima" line overrides it, so this only matters for text without one,
  like the clipboard's.
*/
  std::unique_ptr<GroupCell> TreeFromWXM(const std::vector<wxString> &wxmLines, Configuration *config, int depth = 0,
                                         TextEscaping escaping = TextEscaping::WordJoiner);

/*! Parses the contents of a .wxm file into individual cells.
 * Invokes TreeFromWXM on pre-processed data,
 * concatenates the results.
 * \returns the tree, or nullptr on failure.
 */
  std::unique_ptr<GroupCell> ParseWXMFile(wxTextBuffer &text, Configuration *config);

/*! Parses the contents of a preloaded .mac file into individual cells.
 *
 * Invokes TreeFromWXM on pre-processed data.
 * \returns the cell tree, or nullptr on failure.
 */
  std::unique_ptr<GroupCell> ParseMACContents(const wxString &macContents, Configuration *config);

/*! Parses the contents of a .mac or a .out file into individual cells.
 * Invokes ParseMACContents on pre-processed data.
 * \returns the cell tree, or nullptr on failure.
 */
  std::unique_ptr<GroupCell> ParseMACFile(wxTextBuffer &text, bool xMaximaFile, Configuration *config);

//! First line of the WXM files - used by both loading and saving code.
  extern const wxString WXMFirstLine;
//! The "Created with wxMaxima" line a .wxm file's header ends with
  extern const wxString CreatedWithLine;
//! What every version's CreatedWithLine starts with
  extern const wxString CreatedWithLinePrefix;
  //! The next to last line of a .wxm file
  extern const wxString EndOfFileComment;
  //! The last line of a .wxm file: Maxima aborts on loading a file that ends in a comment
  extern const wxString EndOfFileString;
  extern const wxString m_emptyString;

}; // namespace Format

#endif // WXMFORMAT_H
