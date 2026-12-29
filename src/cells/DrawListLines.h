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
  Measures the display lines of a flattened draw list.

  A cell's own GetCenterList()/GetMaxDrop()/GetLineWidth() describe the line
  that starts at that cell by walking OnDrawList() from it. That only works for
  a cell in the outermost list: the draw list descends into a cell that is
  broken into lines, and a walk that *starts* inside such a cell's pieces has
  no way back out -- cells have no parent pointer -- so it ends with the piece
  it started in. A line that starts in the middle of a broken fraction's
  numerator therefore never saw the denominator that follows on the same line,
  and was spaced for the numerator's few cells alone: the denominator's
  exponents were drawn over the line above.

  The functions here walk the draw list from its real start and so know every
  cell of each line. Whoever positions or sizes whole output lines (GroupCell,
  the image/SVG/EMF exporters) asks them instead of the line's first cell.
*/

#ifndef WXMAXIMA_DRAWLISTLINES_H
#define WXMAXIMA_DRAWLISTLINES_H

#include <wx/defs.h>
#include <vector>

class Cell;

namespace wxm {

//! One display line of a draw list, as DrawListLines() measures it.
struct DrawListLine {
  //! The cell the line starts with
  Cell *first = nullptr;
  //! The largest distance from the baseline to the top of any cell on the line
  wxCoord center = 0;
  //! The largest distance from the baseline to the bottom of any cell on it
  wxCoord drop = 0;
  //! The sum of the widths of the line's cells
  wxCoord width = 0;
  //! The line's height, center plus drop
  wxCoord Height() const { return center + drop; }
};

/*! Splits the draw list starting at \p list into its display lines.

  A line starts at \p list itself and at every later cell that
  BreakLineHere(). Cells that are broken into lines contribute nothing
  themselves: their pieces, which follow them in the draw list, do.
  \p list must be the start of the whole list, not a cell inside it.
 */
std::vector<DrawListLine> DrawListLines(Cell *list);

} // namespace wxm

#endif // WXMAXIMA_DRAWLISTLINES_H
