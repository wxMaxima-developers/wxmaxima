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
  Implementation of WorksheetLayout, the worksheet's layout engine.
*/

#include "WorksheetLayout.h"
#include "Configuration.h"
#include "cells/GroupCell.h"
#include <wx/log.h>
#include <wx/stopwatch.h>
#include <algorithm>
#include <utility>
#include <vector>

WorksheetLayout::WorksheetLayout(Configuration *config, WorksheetView &view,
                                 std::function<GroupCell *()> getTree,
                                 std::function<GroupCell *()> getLastCell)
  : m_configuration(config), m_view(view), m_getTree(std::move(getTree)),
    m_getLastCell(std::move(getLastCell)) {}

bool WorksheetLayout::RecalculateIfNeeded(bool timeout, long timeSliceMs) {
  if (m_configuration->GetCanvasSize().x < 1)
    return (false);
  if (m_configuration->GetCanvasSize().y < 1)
    return (false);

  GroupCell *tree = m_getTree();
  if (!m_recalculateStart || !tree) {
    m_recalculateStart = {};
    m_recalculateEnd = {};
    // A time-sliced pass that reached the end of the worksheet returns without
    // passing the tail below, so this is where its compensation happens.
    ApplyScrollCompensation();
    return false;
  }

  if (!tree->Contains(m_recalculateStart)) {
    // The scheduled start is stale; we no longer know where the dirty cells
    // are, so walk the whole document (an open-ended range).
    m_recalculateStart = tree;
    m_recalculateEnd = {};
  }

  int viewX, viewY;
  m_view.GetViewPosition(&viewX, &viewY);
  m_configuration->SetWorksheetPosition(wxPoint(viewX, viewY));

  if (m_recalculateStart == tree)
    m_maxWidth_Cached = -1;

  // One walk drives both modes. When timeout is set the pass is time-sliced:
  // it advances the resume point (m_recalculateStart) cell by cell and yields
  // (returns) once timeSliceMs is up, resuming here next time. Otherwise it lays
  // out the whole scheduled range in one go and the shared tail below does the
  // final AdjustSize(). The stopwatch also feeds the end-of-worksheet log.
  {
    wxStopWatch stopwatch;
    bool propagationNeeded = true;
    bool reachedEnd = false;
    int cellsVisited = 0;
    int cellsRecalculated = 0;
    for (auto &cell : OnList(m_recalculateStart.get())) {
      cellsVisited++;
      GroupCell *group = static_cast<GroupCell *>(&cell);
      bool neededRecalc = group->NeedsRecalculation();
      if (neededRecalc) cellsRecalculated++;
      bool movedThisTime = false;
      bool sizeChanged = false;

      if (neededRecalc) {
        int oldHeight = group->GetHeight();
        sizeChanged = group->Recalculate();
        if (group->GetHeight() != oldHeight)
          sizeChanged = true;
        movedThisTime = true;
        // The time-sliced path calls AdjustSize() itself when it reaches the end
        // of the worksheet; the one-shot path defers it to the shared tail and so
        // has to record here that a size change makes it necessary.
        if (sizeChanged && !timeout)
          m_adjustWorksheetSizeNeeded = true;

        // Widen the cached document width only if it covers the whole
        // document. A pass that starts at the first cell discards it (see
        // above) and may stop early, before reaching a wide cell that needs no
        // layout: counting just the cells it recalculated would then leave
        // that cell out, and the worksheet narrower than its contents
        // (GH #2480). GetMaxPoint() measures every cell instead.
        if (m_maxWidth_Cached >= 0) {
          int currentWidth = GroupCellWidthWithMargins(cell.GetWidth());
          m_maxWidth_Cached = std::max(m_maxWidth_Cached, currentWidth);
        }
      } else if (propagationNeeded) {
        movedThisTime = group->Reposition();
      } else {
        // Within the dirty range, keep scanning even past a clean,
        // non-propagating cell: cells can be marked for recalculation
        // non-contiguously (e.g. by folding/hiding or by asynchronous Maxima
        // output landing in specific cells).
      }
      propagationNeeded = movedThisTime || sizeChanged;

      // Once the last cell of the dirty range has been processed and no
      // reposition propagation is pending, the pass is complete: everything
      // below is clean AND still in the right position. This is only sound
      // because every way a cell becomes dirty reports through
      // RequestRecalculation() (see GroupCell::MarkNeedsRecalculate());
      // m_recalculateEnd == null means the range is open-ended and the walk
      // continues to the end of the document.
      if (m_recalculateEnd && &cell == m_recalculateEnd)
        reachedEnd = true;
      if (reachedEnd && !propagationNeeded) {
        if (timeout)
          // Parity with the sliced path's end-of-worksheet AdjustSize() call:
          // let the shared tail below do the (cached, deduped) adjustment.
          m_adjustWorksheetSizeNeeded = true;
        wxLogMessage(_("Recalculation covered the whole dirty range => stopping early (Visited %d cells, recalculated %d, in %ld ms)"), cellsVisited, cellsRecalculated, stopwatch.Time());
        if (m_configuration->GetDebugmode()) {
          // Tripwire: stopping early is only sound if no dirty cell exists
          // past the stop point, i.e. if every dirty-marking path reported
          // through RequestRecalculation(). Scan the remainder and complain
          // if the invariant is broken (the pass after the next full
          // relayout would self-heal, but the bug should not stay hidden).
          for (Cell *rest = cell.GetNext(); rest; rest = rest->GetNext())
            wxASSERT_MSG(
              !static_cast<GroupCell *>(rest)->NeedsRecalculation(),
              wxS("Bug: a cell was marked dirty without the layout engine "
                  "learning about it - see GroupCell::MarkNeedsRecalculate()"));
        }
        break;
      }

      const bool atEnd = (cell.GetNext() == nullptr);
      if (timeout) {
        if (!atEnd)
          m_recalculateStart = cell.GetNext();
        else {
          wxLogMessage(_("Recalculation hit the end of the worksheet => Updating its size (Visited %d cells, recalculated %d, in %ld ms)"), cellsVisited, cellsRecalculated, stopwatch.Time());
          m_recalculateStart = {};
          AdjustSize();
        }
        if (stopwatch.Time() > timeSliceMs) {
          m_lastCellsVisited = cellsVisited;
          m_lastCellsRecalculated = cellsRecalculated;
          // Yield to the event loop, but keep m_recalculateStart pointing at the
          // cell we stopped before so the next call resumes there. Returning here
          // (instead of breaking out to the shared tail below) is essential: that
          // tail clears m_recalculateStart on the assumption the whole range was
          // walked, which would drop the resume point and leave every cell past
          // this slice permanently un-recalculated.
          return true;
        }
      } else if (atEnd) {
        wxLogMessage(_("Recalculated the whole worksheet at once => Updating its size (Visited %d cells, recalculated %d, in %ld ms)"), cellsVisited, cellsRecalculated, stopwatch.Time());
      }
    }
    m_lastCellsVisited = cellsVisited;
    m_lastCellsRecalculated = cellsRecalculated;
  }
  // Clear the pending-recalculation marker before AdjustSize(): the whole
  // scheduled range has been walked, so cell positions are valid now and
  // AdjustSize()'s stale-position guard must let this legitimate call through.
  m_recalculateStart = {};
  m_recalculateEnd = {};
  if (m_adjustWorksheetSizeNeeded)
    AdjustSize();
  ApplyScrollCompensation();

  return true;
}

int WorksheetLayout::AnchorY(const ScrollAnchor &anchor) {
  // The same numbers GroupCell::Reposition() derives its successor's position
  // from, so a cell's bottom moves exactly as far as the cell below it would.
  //
  // Not GetMaxDrop(), though: unlike GetHeight() and GetCenter(), it doesn't
  // recalculate a cell whose size has been reset, and then reads 0. That is
  // the normal state of the cell output arrives for: sending a command to
  // Maxima resets its group's size (MaximaEvaluator), and a quick answer
  // arrives before any layout pass has run. Measured as 0, the drop was
  // counted as part of the shift once the pass had laid the cell out again,
  // and the cursor below it ended up that drop too high on screen.
  const int y = anchor.cell->GetCurrentPoint().y;
  if (anchor.atBottom)
    return y + anchor.cell->GetHeight() - anchor.cell->GetCenter();
  return y - anchor.cell->GetCenter();
}

void WorksheetLayout::ArmScrollCompensation() {
  if (m_scrollAnchor || !m_getScrollAnchor)
    return;
  const ScrollAnchor anchor = m_getScrollAnchor();
  // A cell that hasn't been positioned yet has no on-screen place to keep.
  if (!anchor.cell || anchor.cell->GetCurrentPoint().y < 0)
    return;
  m_scrollAnchor = anchor.cell;
  m_scrollAnchorAtBottom = anchor.atBottom;
  m_scrollAnchorIsCursor = true;
  m_scrollAnchorY = AnchorY(anchor);
}

void WorksheetLayout::ArmScrollCompensation(GroupCell *cell) {
  if (m_scrollAnchor || !cell || cell->GetCurrentPoint().y < 0)
    return;
  m_scrollAnchor = cell;
  m_scrollAnchorAtBottom = false;
  m_scrollAnchorIsCursor = false;
  m_scrollAnchorY = AnchorY({cell, false});
}

GroupCell *WorksheetLayout::FirstGroupReachingBelow(GroupCell *tree, int y) {
  for (auto &cell : OnList(tree)) {
    auto &group = static_cast<GroupCell &>(cell);
    if (group.GetCurrentPoint().y < 0)
      continue;
    if (AnchorY({&group, true}) > y)
      return &group;
  }
  return nullptr;
}

void WorksheetLayout::ApplyScrollCompensation() {
  if (!m_scrollAnchor || m_recalculateStart)
    return;
  const ScrollAnchor anchor{m_scrollAnchor.get(), m_scrollAnchorAtBottom};
  m_scrollAnchor = {};
  // The cursor moved elsewhere meanwhile: the point to keep still is gone.
  if (m_scrollAnchorIsCursor &&
      (!m_getScrollAnchor || !(m_getScrollAnchor() == anchor)))
    return;
  if (anchor.cell->GetCurrentPoint().y < 0)
    return;
  const int shift = AnchorY(anchor) - m_scrollAnchorY;
  if (shift == 0)
    return;

  const int oldOffset = m_configuration->GetWorksheetTopOffset();
  const ScrollCompensation comp = ComputeScrollCompensation(
    m_view.GetViewScrollUnitY(), m_scrollUnit, oldOffset, shift);
  if (comp.topOffset != oldOffset) {
    m_configuration->SetWorksheetTopOffset(comp.topOffset);
    // Every cell's size is still valid, only its position moved: repositioning
    // is enough, and cheap, compared to a recalculation.
    for (auto &cell : OnList(m_getTree()))
      static_cast<GroupCell &>(cell).Reposition();
    m_adjustWorksheetSizeNeeded = true;
  }
  // The document got longer: make sure the view may scroll far enough.
  AdjustSize();
  m_view.ScrollViewToUnitY(comp.scrollUnitsY);
}

void WorksheetLayout::RequestRecalculation(Cell *start) {
  if (!m_getTree())
    return;
  wxASSERT(start);
  if (!start)
    return;

  GroupCell *group = start->GetGroup();
  if (!group)
    return;

  if (m_recalculateStart == group)
    return;

  group->MarkNeedsRecalculate();

  // Walk from group towards the start of its list. The walk classifies the
  // request against the pending dirty range [m_recalculateStart,
  // m_recalculateEnd] in a single pass:
  // - If we meet m_recalculateEnd and then m_recalculateStart, group lies
  //   BELOW the range: extend its end down to group.
  // - If we meet m_recalculateStart without having met the end, the range
  //   already covers group (its end - possibly the open document end - lies
  //   further down).
  // - If we end at the tree's first cell, group lies ABOVE the range (or no
  //   range is pending): it becomes the new start.
  // - If we end anywhere else, group is not part of the worksheet at all
  //   (a freshly constructed cell that is not spliced in yet, or a cell in
  //   a hidden/folded subtree). Adopting such a cell would make the layout
  //   pass walk the wrong list and silently drop the range that was already
  //   scheduled - so ignore the request; detached cells get scheduled when
  //   they are spliced into the tree, hidden ones when their fold parent is
  //   unfolded.
  bool sawEnd = false;
  Cell *chainHead = group;
  for (Cell *walk = group; walk; walk = walk->GetPrevious()) {
    if (m_recalculateEnd && walk == m_recalculateEnd)
      sawEnd = true;
    if (walk == m_recalculateStart) {
      if (sawEnd)
        m_recalculateEnd = group;
      return;
    }
    chainHead = walk;
  }
  if (chainHead != m_getTree())
    return;
  if (!m_recalculateStart) {
    // No pending range: this request is the whole range.
    m_recalculateStart = group;
    m_recalculateEnd = group;
  } else {
    // group lies above the pending range: move the start up to it. The end
    // keeps covering the old range (staying open-ended if it was).
    m_recalculateStart = group;
  }
}

void WorksheetLayout::RequestFullRecalculation() {
  GroupCell *tree = m_getTree();
  if (!tree)
    return;
  tree->MarkNeedsRecalculate();
  m_recalculateStart = tree;
  m_recalculateEnd = {};
}

void WorksheetLayout::UpdateConfigurationClientSize() {
  int clientWidth, clientHeight;
  m_view.GetViewClientSize(&clientWidth, &clientHeight);
  // In the page view the worksheet is as wide as a page (see
  // Configuration::PageView()).
  m_configuration->SetCanvasSize(
    m_configuration->WorksheetCanvasSize(wxSize(clientWidth, clientHeight)));
}

int WorksheetLayout::GroupCellWidthWithMargins(int cellWidth) const {
  const int margin =
    m_configuration->Scale_Px(m_configuration->GetIndent() +
                              m_configuration->GetDefaultFontSize());
  return margin + cellWidth + margin;
}

void WorksheetLayout::GetMaxPoint(int *width, int *height) {
  // The height we return is read off the cells' positions, which are only
  // meaningful once a scheduled recalculation has finished. Reading them while
  // one is pending yields a silently-wrong (too small) height. AdjustSize() -
  // our only caller - guards against that; this assertion surfaces any future
  // caller that forgets to, instead of shipping a subtly wrong scroll range.
  wxASSERT_MSG(!m_recalculateStart,
               wxS("GetMaxPoint() called with a recalculation still pending: "
                   "cell positions are stale. Run RecalculateIfNeeded() first."));

  int currentHeight = m_configuration->GetIndent();
  *width = m_configuration->GetBaseIndent();

  if (m_maxWidth_Cached >= 0) {
    *width = std::max(*width, m_maxWidth_Cached);
  } else {
    // Collect each cell's width (including margins) and let the GUI-free width
    // math take the max - see ComputeWorksheetContentWidth() / test_WorksheetSizeMath.
    std::vector<int> cellWidths;
    for (Cell const &tmp : OnList(m_getTree()))
      cellWidths.push_back(GroupCellWidthWithMargins(tmp.GetWidth()));
    *width = ComputeWorksheetContentWidth(cellWidths,
                                          m_configuration->GetBaseIndent());
    m_maxWidth_Cached = *width;
  }
  GroupCell *lastCell = m_getLastCell();
  if (lastCell) {
    // Collect the trailing cells' geometry (last cell backward, up to and
    // including the anchor) and let the GUI-free height math replay the walk -
    // see ComputeWorksheetContentHeight() / test_WorksheetSizeMath.
    std::vector<TrailingGroupGeometry> trailing;
    for (Cell *walk = lastCell; walk; walk = walk->GetPrevious()) {
      const bool stale = walk->HasStaleSize();
      const int y = walk->GetCurrentPoint().y;
      trailing.push_back({stale, y, walk->GetMaxDrop()});
      if (stale && y >= 0)
        break; // reached the anchor
    }
    *height = ComputeWorksheetContentHeight(
        trailing, m_configuration->GetGroupSkip(),
        m_configuration->GetBaseIndent());
  } else {
    *height = currentHeight;
  }
}

void WorksheetLayout::AdjustSize() {
  // The virtual size is derived from the cell positions (GetMaxPoint reads the
  // last cell's y). Those positions are only valid once the scheduled layout
  // pass has actually run. While a recalculation is still pending -
  // RequestRecalculation() recorded a start point but RecalculateIfNeeded() has
  // not finished walking the list yet - reading them here would underestimate
  // the height and, at scroll position 0, leave the worksheet with no scroll
  // range at all (the bug that made a freshly opened diff-viewer pane
  // unscrollable). Defer instead: flag the size as needing adjustment and let
  // RecalculateIfNeeded() call us back once the positions are correct. This
  // makes "AdjustSize() with stale positions" harmless no matter who triggers
  // it, rather than relying on every caller to recalculate first.
  if (m_recalculateStart) {
    m_adjustWorksheetSizeNeeded = true;
    return;
  }

  // Measure the document here (cell tree), then let the GUI-free
  // ApplyWorksheetVirtualSize() read the window through the WorksheetView
  // interface, run the arithmetic (ComputeWorksheetVirtualSize) and push the
  // result back to the scrollbars - see WorksheetSizeMath.h, unit-tested there.
  const bool hasTree = (m_getTree() != nullptr);
  int maxWidth = m_configuration->GetBaseIndent();
  int maxHeight = maxWidth;
  if (hasTree)
    GetMaxPoint(&maxWidth, &maxHeight);

  ApplyWorksheetVirtualSize(m_view, hasTree, maxWidth, maxHeight,
                            m_configuration->GetGroupSkip(), m_virtualSizeCache, m_scrollUnit);
  m_adjustWorksheetSizeNeeded = false;
}
