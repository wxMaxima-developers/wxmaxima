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
  The pure arithmetic that turns a laid-out worksheet's extent into the
  scrollable (virtual) size and scroll granularity.

  Kept deliberately free of any GUI/wxWidgets dependency so the scroll-range
  math - historically a source of "the pane won't scroll" bugs - can be
  unit-tested in isolation. WorksheetLayout::AdjustSize() measures the document
  (GetMaxPoint) and the window (GetClientSize) and feeds the numbers here, then
  applies the result with SetVirtualSize()/SetScrollRate().
*/

#ifndef WORKSHEETSIZEMATH_H
#define WORKSHEETSIZEMATH_H

#include <algorithm>
#include <vector>

/*! Compute the worksheet's content width.

  That is the document's base indent, widened to fit the widest group cell. Each
  entry in \p cellWidthsWithMargins is a cell's width including its left and right
  margins (WorksheetLayout::GroupCellWidthWithMargins).

  \param cellWidthsWithMargins Per-cell widths (already including margins).
  \param baseIndent            The minimum width (Configuration::GetBaseIndent).

  Kept GUI-free (no Cell/Configuration dependency) so it can be unit-tested in
  isolation - see test_WorksheetSizeMath.
*/
inline int ComputeWorksheetContentWidth(
    const std::vector<int> &cellWidthsWithMargins, int baseIndent) {
  int width = baseIndent;
  for (int cellWidth : cellWidthsWithMargins)
    width = std::max(width, cellWidth);
  return width;
}

//! One trailing group cell's geometry, as GetMaxPoint's height walk needs it.
struct TrailingGroupGeometry {
  //! Whether the cell's size still needs recomputing (GroupCell::HasStaleSize).
  bool sizeIsStale = false;
  //! The cell's laid-out top position (GetCurrentPoint().y); < 0 = not yet set.
  int currentY = 0;
  //! The cell's extent below its baseline (GetMaxDrop()).
  int maxDrop = 0;
};

/*! Compute the worksheet's content height from its trailing cells' geometry.

  This is the backward walk WorksheetLayout::GetMaxPoint() runs from the last cell:
  it accumulates the heights of the cells at the bottom whose position is not yet
  trustworthy (stale-and-unpositioned, or still-being-laid-out) until it reaches
  an "anchor" - a cell whose size is stale but whose top position (y) is already
  valid - and pins the total to that anchor's top plus everything accumulated
  below it. If the walk runs off the top of the document (no such anchor), the
  height falls back to the document's base indent plus the accumulated heights.

  \param trailing   The cells starting at the LAST cell and running backward. The
                    walk stops at (and includes) the first entry that is the
                    anchor, i.e. sizeIsStale && currentY >= 0.
  \param groupSkip  The vertical gap between group cells (Configuration::GetGroupSkip).
  \param baseIndent The document's top margin (Configuration::GetBaseIndent), used
                    only when there is no anchor.

  Kept GUI-free (no Cell/Configuration dependency) so this fiddly stale-cell
  accounting can be unit-tested in isolation - see test_WorksheetSizeMath.
*/
inline int ComputeWorksheetContentHeight(
    const std::vector<TrailingGroupGeometry> &trailing, int groupSkip,
    int baseIndent) {
  int extraHeight = 0;
  for (const TrailingGroupGeometry &cell : trailing) {
    if (cell.sizeIsStale && cell.currentY >= 0)
      // The anchor: its top position is trusted; add its drop and everything
      // accumulated below it.
      return cell.currentY + cell.maxDrop + extraHeight;
    if (cell.sizeIsStale)
      // Stale and not yet positioned (currentY < 0): count its own extent.
      extraHeight += cell.maxDrop + groupSkip;
    else
      // Not stale but still unpositioned mid-layout: reserve a nominal height.
      extraHeight += groupSkip + 20;
  }
  return baseIndent + extraHeight;
}


//! The scrollable size + scroll granularity computed for a worksheet.
struct WorksheetVirtualSize {
  //! The virtual width (device px).
  int width = 40;
  //! The virtual (scrollable) height (device px).
  int height = 40;
  //! The scroll rate (device px per scroll unit).
  int scrollUnit = 10;
};

/*! Compute a worksheet's virtual size and scroll unit.

  \param hasTree            Whether the worksheet has any content. Without it the
                            result is a small fixed size with a sane scroll unit.
  \param maxPointWidth      The document's right extent (WorksheetLayout::GetMaxPoint x).
  \param maxPointHeight     The document's bottom extent (WorksheetLayout::GetMaxPoint y).
  \param clientHeight       The visible height of the worksheet window.
  \param currentScrollPixelY The current vertical scroll offset in pixels.
  \param groupSkip          The vertical gap between group cells
                            (Configuration::GetGroupSkip): the room a horizontal
                            cursor below the last cell needs.

  Invariants (that the callers rely on):
  - a vertical scrollbar always has room to move: height >= clientHeight + 10;
  - the virtual size never shrinks below what the current scroll position needs
    (height >= currentScrollPixelY + clientHeight), so wxWidgets does not
    clamp the scroll position and jump the view;
  - scrolling past the end of the document is limited to one scroll unit plus
    one group skip: enough to see a horizontal cursor below the last cell with
    a little air beneath it, instead of the screenful of empty worksheet the
    over-scroll used to allow;
  - the scroll unit is at least 10 px, so scrolling never feels sluggish on
    hi-res screens nor degenerates on tiny ones.

  The scroll-position clamp deliberately has no "+ 10" margin of its own: with
  one, every AdjustSize() while the view was scrolled to the very bottom grew
  the virtual height by another 10 px, so editing at the end of a worksheet
  slowly ratcheted the over-scroll back up.
*/
inline WorksheetVirtualSize ComputeWorksheetVirtualSize(bool hasTree,
                                                        int maxPointWidth,
                                                        int maxPointHeight,
                                                        int clientHeight,
                                                        int currentScrollPixelY,
                                                        int groupSkip) {
  WorksheetVirtualSize result;
  int scrollUnitBasisHeight = 40;
  if (hasTree)
    scrollUnitBasisHeight = clientHeight;
  result.scrollUnit = std::max(scrollUnitBasisHeight / 30, 10);
  if (hasTree) {
    result.width = maxPointWidth;
    // Allow scrolling one scroll step past the room a horizontal cursor below
    // the last cell needs.
    int height = maxPointHeight + groupSkip + result.scrollUnit;
    // Keep a vertical scrollbar active.
    result.height = std::max(clientHeight + 10, height);
    // Never shrink below what the current scroll position requires.
    result.height =
      std::max(result.height, currentScrollPixelY + clientHeight);
  }
  return result;
}

//! Where to scroll to, and how far to shift the document, to keep a point still.
struct ScrollCompensation {
  //! The new vertical scroll position, in scroll units.
  int scrollUnitsY = 0;
  //! The new worksheet top offset (Configuration::GetWorksheetTopOffset), in px.
  int topOffset = 0;
};

/*! Compute the scroll position that keeps a point of the worksheet still on screen.

  When Maxima appends output to a cell above the cursor, everything below that
  cell moves down, the cursor with it. Scrolling down by the same amount would
  put it back - but the view can only scroll in whole scroll units (10 px or
  more), so on its own that would still leave the cursor jittering by up to
  one unit on every append. The remainder is absorbed by the worksheet's top
  offset: an extra top margin of less than one scroll unit that shifts the
  whole document down. Scrolling one unit further than needed and moving the
  document down by the excess makes the compensation pixel-exact.

  With the scroll position S, the top offset t and the point having moved down
  by \p shift pixels, the point stays where it was on screen exactly if the new
  values S', t' satisfy S' - t' = S + shift - t. This picks the smallest S'
  that is a multiple of the scroll unit and allows a t' in [0, scrollUnit).
  Near the top of the document, where S' cannot go below 0, t' is clamped to
  that range and the compensation is only as good as it can be.

  \param scrollUnitsY The current vertical scroll position, in scroll units.
  \param scrollUnit   The scroll granularity in px (> 0).
  \param topOffset    The current top offset in px.
  \param shift        How far (px) the point to keep still has moved down in the
                      document; negative if it moved up.

  Kept GUI-free so it can be unit-tested in isolation - see test_WorksheetSizeMath.
*/
inline ScrollCompensation ComputeScrollCompensation(int scrollUnitsY,
                                                    int scrollUnit,
                                                    int topOffset, int shift) {
  ScrollCompensation result;
  if (scrollUnit < 1)
    scrollUnit = 1;
  // The pixel position the view's top edge must be at, measured in a document
  // whose top offset is 0.
  const int target = scrollUnitsY * scrollUnit + shift - topOffset;
  if (target <= 0) {
    result.scrollUnitsY = 0;
    result.topOffset = std::clamp(-target, 0, scrollUnit - 1);
    return result;
  }
  // Round up to a whole scroll unit and shift the document down by the excess.
  result.scrollUnitsY = (target + scrollUnit - 1) / scrollUnit;
  result.topOffset = result.scrollUnitsY * scrollUnit - target;
  return result;
}

/*! Where to scroll to, so that the top or the bottom of a cell is in view.

  Scrolls as little as it takes: a point already in view (with half a scroll
  unit to spare) leaves the view where it is, one above it ends up near the
  view's top edge and one below it near the bottom edge.

  The bottom edge matters: this used to put a point below the view at the
  view's *top*, which scrolled everything above it out of sight. Pasting
  cells into a long document (the cursor goes below the pasted cells) then
  showed only the end of the output in front of them, and moving the
  horizontal cursor down past the window's bottom jumped a whole window
  instead of a line.

  \param cellTop      The top of the cell, in worksheet pixels.
  \param cellBottom   The bottom of the cell, in worksheet pixels.
  \param toTop        Bring the cell's top into view rather than its bottom.
  \param viewTop      The current vertical scroll position, in pixels.
  \param viewHeight   The height of the visible area, in pixels.
  \param scrollUnit   The scroll granularity in px (> 0).
  \return The new vertical scroll position in scroll units, or -1 to stay.

  Kept GUI-free so it can be unit-tested in isolation - see test_WorksheetSizeMath.
*/
inline int ScrollUnitsToShowCell(int cellTop, int cellBottom, bool toTop,
                                 int viewTop, int viewHeight, int scrollUnit) {
  if (scrollUnit < 1)
    scrollUnit = 1;
  const int point = toTop ? cellTop : cellBottom;
  if (point - scrollUnit < viewTop)
    // Above the view: just below its top edge.
    return std::max(point / scrollUnit - 1, 0);
  if (point + scrollUnit > viewTop + viewHeight) {
    if (toTop)
      return std::max(point / scrollUnit - 1, 0);
    // Below the view: just above its bottom edge, rounding up to a whole unit
    // so the point isn't cut off.
    const int target = point + scrollUnit - viewHeight;
    return std::max((target + scrollUnit - 1) / scrollUnit, 0);
  }
  return -1;
}

/*! The narrow view surface the worksheet's layout pipeline needs.

  Worksheet's AdjustSize() historically read the window (client size, scroll
  position) and wrote the scrollbars (virtual size, scroll rate) inline, which
  meant the deduplication and scroll-position-preserving logic could only ever
  run inside a live GUI. This abstract interface pulls those four operations out
  so the apply step can be driven headlessly by a mock view.

  The method names deliberately differ from the wxScrolled ones they forward to,
  so a class can inherit both wxScrolled and this without name-collision. Kept
  GUI-free (plain ints, no wx types) so a mock has nothing to pull in.
*/
class WorksheetView {
public:
  virtual ~WorksheetView() = default;
  //! The visible client area, in device pixels.
  virtual void GetViewClientSize(int *width, int *height) const = 0;
  //! The current vertical scroll position, in scroll units (not pixels).
  virtual int GetViewScrollUnitY() const = 0;
  //! Set the scrollable (virtual) area, in device pixels.
  virtual void SetViewVirtualSize(int width, int height) = 0;
  //! Set the scroll granularity (device pixels per scroll unit) on both axes.
  virtual void SetViewScrollRate(int rate) = 0;
  //! The view's position within its parent, in device pixels (wxWindow::GetPosition).
  virtual void GetViewPosition(int *x, int *y) const = 0;
  //! Scroll vertically to the given position, in scroll units.
  virtual void ScrollViewToUnitY(int unitY) = 0;
};

//! Remembers the last virtual size applied, so an unchanged size is a no-op.
struct WorksheetVirtualSizeCache {
  int lastWidth = -1;
  int lastHeight = -1;
};

/*! Measure the view, compute the virtual size and apply it, skipping no-ops.

  This is the view-facing half of WorksheetLayout::AdjustSize(): it reads the client
  size and scroll position from \p view, feeds them (with the already-measured
  document extent \p maxWidth / \p maxHeight) to ComputeWorksheetVirtualSize(),
  and - only if the result actually changed and is positive - pushes it back to
  the view and updates the scroll rate.

  \param view       The window abstraction (real worksheet or a test mock).
  \param hasTree     Whether the worksheet has content (ignores the extent if not).
  \param maxWidth    The document's right extent (WorksheetLayout::GetMaxPoint x).
  \param maxHeight   The document's bottom extent (WorksheetLayout::GetMaxPoint y).
  \param groupSkip   The gap between group cells (Configuration::GetGroupSkip).
  \param cache       The last-applied size, updated in place to dedupe.
  \param scrollUnit  Read to turn the scroll position into pixels, and updated to
                     the new granularity. WorksheetLayout keeps it as a member
                     because Worksheet's scroll handlers read it too.
*/
inline void ApplyWorksheetVirtualSize(WorksheetView &view, bool hasTree,
                                      int maxWidth, int maxHeight,
                                      int groupSkip,
                                      WorksheetVirtualSizeCache &cache,
                                      int &scrollUnit) {
  int clientWidth, clientHeight;
  view.GetViewClientSize(&clientWidth, &clientHeight);

  int currentScrollPixelY = 0;
  if (hasTree)
    currentScrollPixelY = view.GetViewScrollUnitY() * scrollUnit;

  const WorksheetVirtualSize vs = ComputeWorksheetVirtualSize(
    hasTree, maxWidth, maxHeight, clientHeight, currentScrollPixelY,
    groupSkip);

  if ((cache.lastWidth != vs.width || cache.lastHeight != vs.height) &&
      vs.height > 0) {
    cache.lastWidth = vs.width;
    cache.lastHeight = vs.height;
    view.SetViewVirtualSize(vs.width, vs.height);
    scrollUnit = vs.scrollUnit;
    view.SetViewScrollRate(vs.scrollUnit);
  }
}

#endif
