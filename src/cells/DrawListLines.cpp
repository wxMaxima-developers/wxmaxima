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
  Measures the display lines of a flattened draw list; see DrawListLines.h.
*/

#include "DrawListLines.h"
#include "Cell.h"
#include <algorithm>

std::vector<wxm::DrawListLine> wxm::DrawListLines(Cell *list) {
  std::vector<DrawListLine> lines;
  for (Cell &cell : OnDrawList(list)) {
    if (lines.empty() || cell.BreakLineHere()) {
      lines.emplace_back();
      lines.back().first = &cell;
    }
    // A broken cell has no size of its own; its pieces come next in the list.
    if (cell.IsBrokenIntoLines())
      continue;
    DrawListLine &line = lines.back();
    const wxCoord center = cell.GetCenter();
    line.center = std::max(line.center, center);
    line.drop = std::max(line.drop, cell.GetHeight() - center);
    line.width += cell.GetWidth();
  }
  return lines;
}
