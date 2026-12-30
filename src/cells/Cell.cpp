// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//  Copyright (C) 2014-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
//  Copyright (C) 2020      Kuba Ober <kuba@bertec.com>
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

/**
 * @file Cell.cpp
 * @brief Core layout and rendering logic for worksheet cells.
 * 
 * ## The 3-Pass Layout Pipeline
 * 
 * To ensure consistent cell positioning and resolve issues with complex mathematical 
 * layouts (fractions, exponents, etc.) and line-breaking, wxMaxima uses a strict 
 * three-pass system:
 * 
 * ### Pass 1: Measure (Recalculate)
 * In this pass, each cell determines its intrinsic size (width, height, and baseline 
 * center). This pass is recursive and handles the "BreakUp" (linearization) of wide 
 * 2D objects into their 1D forms. 
 * @see Recalculate()
 * 
 * ### Pass 2: Arrange (SetCurrentPoint)
 * Once sizes are known, this pass recursively calculates and assigns absolute 
 * worksheet coordinates (`m_currentPoint`) to every cell in the hierarchy. This 
 * is the single source of truth for positioning.
 * @see SetCurrentPoint()
 * 
 * ### Pass 3: Paint (Draw)
 * This is a fast, rendering-only pass. It simply draws the cell content using 
 * the coordinates pre-calculated in Pass 2. It performs no layout logic itself.
 * @see Draw()
 */

#include "Cell.h"
#include "CellList.h"
#include "GroupCell.h"
#include "TextCell.h"
#include "VisiblyInvalidCell.h"
#include "StringUtils.h"
#include "TypstMarkup.h"
#include <algorithm>
#include <random>
#include <utility>
#include <wx/regex.h>
#include <wx/scrolwin.h>
#include <wx/sstream.h>
#include <wx/xml/xml.h>
#include "SvgBitmap.h"
#include <wx/bmpbndl.h>

const wxString &Cell::GetLocalToolTip() const { return *m_toolTip; }

DocumentCellPointers *Cell::GetDocumentCellPointers() const {
  return m_configuration->GetDocumentCellPointers();
}

ViewCellPointers *Cell::GetViewCellPointers() const {
  return m_configuration->GetViewCellPointers();
}

const wxString Cell::GetToolTip(const wxPoint point) const {
  if (!ContainsPoint(point))
    return wxm::emptyString;

  for (const Cell &cell : OnInner(this))
    for (const Cell &tmp : OnList(&cell)) {
      auto &toolTip = tmp.GetToolTip(point);
      if (!toolTip.empty())
        return toolTip;
    }

  return GetLocalToolTip();
}

wxString Cell::GetLinkAt(wxPoint point) {
  if (!ContainsPoint(point))
    return {};
  for (Cell &cell : OnInner(this))
    for (Cell &tmp : OnList(&cell)) {
      wxString link = tmp.GetLinkAt(point);
      if (!link.empty())
        return link;
    }
  return {};
}

Cell::Cell(GroupCell *group, Configuration *config)
  : m_group(group), m_configuration(config), m_toolTip(&wxm::emptyString) {
  wxASSERT((!group) || ((group->GetType() == MC_TYPE_GROUP || group == this)));
  // Invalidate the size fields directly instead of calling ResetSize(): a
  // GroupCell passes itself as m_group while it is still inside this base-class
  // (Cell) constructor, so ResetSize()'s m_group->MarkNeedsRecalculate() would
  // invoke a GroupCell method on an object whose GroupCell part isn't
  // constructed yet - undefined behaviour, flagged by UBSan. A freshly built,
  // unlinked cell has nothing to notify anyway: it reports NeedsRecalculation()
  // until it is laid out once it has been inserted into the tree.
  m_cellCfgCnt_last--;
  m_width.Invalidate();
  m_height.Invalidate();
  m_center.Invalidate();
}

Cell::~Cell() {
  if (m_ownsToolTip)
    wxDELETE(m_toolTip);
  m_ownsToolTip = false;

  CellList::DeleteList(this);
}

void Cell::SetType(CellType type) {
  m_type = type;

  switch (m_type) {
  case MC_TYPE_MAIN_PROMPT:
    SetStyle(TS_MAIN_PROMPT);
    break;
  case MC_TYPE_PROMPT:
    SetStyle(TS_OTHER_PROMPT);
    break;
  case MC_TYPE_LABEL:
    SetStyle(TS_LABEL);
    // FIXME - this code probably intended to line-break here
    // HardLineBreak();
    break;
  case MC_TYPE_INPUT:
    SetStyle(TS_CODE_DEFAULT);
    break;
  case MC_TYPE_ERROR:
    SetStyle(TS_ERROR);
    break;
  case MC_TYPE_WARNING:
    SetStyle(TS_WARNING);
    break;
  case MC_TYPE_TEXT:
    SetStyle(TS_TEXT);
    break;
  case MC_TYPE_ASCIIMATHS:
    SetStyle(TS_ASCIIMATHS);
    break;
  case MC_TYPE_SUBSUBSECTION:
    SetStyle(TS_SUBSUBSECTION);
    break;
  case MC_TYPE_HEADING5:
    SetStyle(TS_HEADING5);
    break;
  case MC_TYPE_HEADING6:
    SetStyle(TS_HEADING6);
    break;
  case MC_TYPE_SUBSECTION:
    SetStyle(TS_SUBSECTION);
    break;
  case MC_TYPE_SECTION:
    SetStyle(TS_SECTION);
    break;
  case MC_TYPE_TITLE:
    SetStyle(TS_TITLE);
    break;
  default:
    SetStyle(TS_MATH);
    break;
  }
  if ((m_group) && (m_group != this))
    GetGroup()->ResetSize();
}

wxBitmap Cell::BitmapFromSVG(wxString svgData, wxSize size)
{
  svgData.Replace("\"currentColor\"",
                  "\"#" + wxColor2HtmlString(GetForegroundColor()) + "\"");
  svgData.Replace("\"#FFFFFF\"",
                  "\"#" + wxColor2HtmlString(m_configuration->DefaultBackgroundColor()) + "\"");
  wxBitmapBundle sumbitmap = wxBitmapBundle::FromSVG(svgData.c_str(),
                                                     size);
  wxBitmap bmp(sumbitmap.GetBitmap(size));
  return bmp;
}

bool Cell::FirstLineOnlyEditor() const
{
  // Not GetGroup(), which asserts on a missing group: an editor gets its
  // group only after MathParser has made it and set its text, which styles
  // it. A damaged worksheet whose <cell> tag is broken even hands MathParser
  // an <editor> of no group at all, which made opening it show wxWidgets'
  // assertion dialog.
  const GroupCell *group = m_group;
  if (!group)
    return false;
  wxASSERT(group->GetType() == MC_TYPE_GROUP);
  return group->FirstLineOnlyEditor();
}

wxString Cell::wxColor2HtmlString(wxColor col)
{
  return wxString::Format("%02X%02X%02X%02X",
                          (unsigned int) col.Red(),
                          (unsigned int) col.Green(),
                          (unsigned int) col.Blue(),
                          (unsigned int) col.Alpha());
}

void Cell::CopyCommonData(const Cell &cell) {
  if (m_ownsToolTip) {
    wxDELETE(m_toolTip);
    m_ownsToolTip = false;
  }
  m_toolTip = &wxm::emptyString;

  wxASSERT(cell.m_toolTip);
  if (cell.m_ownsToolTip) {
    m_ownsToolTip = true;
    if(cell.m_toolTip)
      m_toolTip = new wxString(*cell.m_toolTip);
  } else
    m_toolTip = cell.m_toolTip;

  m_forceBreakLine = cell.m_forceBreakLine;
  m_highlight = cell.m_highlight;
  m_highlightRGBA = cell.m_highlightRGBA;
  HighlightInnerCells();
  m_type = cell.m_type;
  SetStyle(cell.GetTextStyle());
  Hide(cell.m_isHidden);
  m_isHidableMultSign = cell.m_isHidableMultSign;
  // A copy is often the same cell in another place: the table of contents
  // moves cells by copying them, cut and paste moves them through a copy,
  // and printing and the exports work on a copy of the worksheet. So it
  // keeps the UUID a link names the cell by, and the XML attributes of a
  // newer wxMaxima we don't know. A paste into a worksheet that still holds
  // the original drops the UUID again (Worksheet::ForgetUUIDsInUse()).
  if (cell.m_rareData)
    m_rareData = std::make_unique<RareCellData>(*cell.m_rareData);
  if (cell.IsBrokenIntoLines())
    BreakUp();
}

std::unique_ptr<Cell> Cell::CopyList(GroupCell *group) const {
  CellListBuilder<> copy;
  for (auto &src : OnList(this))
    copy.Append(src.Copy(group));
  /* The warning from gcc is correct. But an old MacOs compiler errors out
     on correct code, here. */
#ifdef __GNUC__
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wredundant-move"
#endif
  return std::move(copy);
#ifdef __GNUC__
#pragma GCC diagnostic pop
#endif
}

std::unique_ptr<Cell> Cell::CopyList(GroupCell *group, const Cell *cell) {
  return cell ? cell->CopyList(group) : nullptr;
}

void Cell::ClearCacheList() {
  for (Cell &tmp : OnList(this))
    tmp.ClearCache();
}

unsigned long Cell::CellsInListRecursive() const {
  //! The number of cells the current group contains (-1, if no GroupCell)
  unsigned cells = 0;

  for (const Cell &tmp : OnList(this)) {
    ++cells;
    for (const Cell &cell : OnInner(&tmp))
      cells += cell.CellsInListRecursive();
  }
  return cells;
}

wxRect Cell::CropToUpdateRegion(wxRect rect) const {
  if (!m_configuration->ClipToDrawRegion())
    return rect;
  else
    return rect.Intersect(m_configuration->GetUpdateRegion());
}

void Cell::FontsChangedList() {
  for (Cell &tmp : OnList(this)) {
    tmp.FontsChanged();
    for (Cell &cell : OnInner(&tmp))
      cell.FontsChangedList();
  }
}

void Cell::SetGroupList(GroupCell *group) {
  for (Cell &cell : OnList(this)) {
    cell.m_group = group;
    for (Cell &inner : OnInner(&cell))
      inner.SetGroupList(group);
  }
}

GroupCell *Cell::GetGroup() const {
  GroupCell *group = m_group;
  wxASSERT_MSG(
               group,
               _("Bug: Math Cell that claims to have no group Cell it belongs to"));
  return group;
}

const Cell *Cell::GetDrawListRoot() const {
  if (m_type == MC_TYPE_GROUP)
    return this;
  // Not GetGroup(): a cell made outside of a worksheet has no group, which
  // GetGroup() asserts on.
  const GroupCell *const group = m_group;
  if ((group == nullptr) || (group->GetLabel() == nullptr))
    return this;
  return group->GetLabel();
}

const Cell *Cell::GetLastDrawnPart() const {
  const Cell *cell = this;
  while (cell->IsBrokenIntoLines()) {
    const Cell *lastPiece = nullptr;
    for (size_t i = cell->GetBrokenCellCount(); (i > 0) && !lastPiece; --i)
      lastPiece = cell->GetBrokenCell(i - 1);
    if (!lastPiece)
      break;
    cell = lastPiece->last();
  }
  return cell;
}

wxCoord Cell::GetHeight() const {
  if (NeedsRecalculation()) {
    // if (!m_fontSize.IsValid())
    //   GetGroup()->Recalculate(m_configuration->GetMathFontSize());
    // else
      Recalculate(m_fontSize);
  }
  return m_height;
}

int Cell::GetWidth() const {
  if (NeedsRecalculation()) {
    // if (!m_fontSize.IsValid())
    //   GetGroup()->Recalculate(m_configuration->GetMathFontSize());
    // else
      Recalculate(m_fontSize);
  }
  return m_width;
}

wxCoord Cell::GetCenter() const {
  if (NeedsRecalculation()) {
    // if (!m_fontSize.IsValid())
    //   GetGroup()->Recalculate(m_configuration->GetMathFontSize());
    // else
      Recalculate(m_fontSize);
  }
  return m_center;
}

bool Cell::NeedsRecalculation(AFontSize fontSize) const {
  if (!m_fontSize.IsValid()) {
    Configuration::g_stats.recalculationNeeded_FontInvalid++;
    return true;
  }
  if (!HasValidSize()) {
    Configuration::g_stats.recalculationNeeded_SizeInvalid++;
    return true;
  }
  if (fontSize.IsValid() &&
      !EqualToWithin(Scale_Px(fontSize), m_fontSize_Scaled, 0.2f)) {
    Configuration::g_stats.recalculationNeeded_FontMismatch++;
    return true;
  }
  if (ConfigChanged()) {
    Configuration::g_stats.recalculationNeeded_ConfigChanged++;
    return true;
  }
  return false;
}

void Cell::UpdateListCaches() const {
  if (m_cachedCenterList.IsValid() && m_cachedMaxDrop.IsValid() &&
      m_cachedLineWidth.IsValid() &&
      m_listCacheCfgCnt == m_configuration->CellCfgCnt())
    return;

  int maxCenter = 0;
  int maxDrop = 0;
  int lineWidth = 0;
  bool lineWidthBroken = false;
  bool centerDropBroken = false;

  // Only the first display line matters, so the walk ends with it. It used
  // to go on to the end of the list for SumOfWidths()'s sake, which made
  // laying out an output of n lines take n^2 steps (GH #2594): each line asks
  // for the height of the list starting at it.
  for (const Cell &tmp : OnDrawList(this)) {
    if (lineWidthBroken && centerDropBroken)
      break;
    const int tmpWidth = tmp.GetWidth();

    if (!lineWidthBroken) {
      if (&tmp != this) {
        if (tmp.m_isBrokenIntoLines || tmp.m_breakLine ||
            (tmp.m_type == MC_TYPE_MAIN_PROMPT))
          lineWidthBroken = true;
      }
      if (!lineWidthBroken)
        lineWidth += tmpWidth;
    }

    if (!centerDropBroken) {
      if ((&tmp != this) && (tmp.m_breakLine))
        centerDropBroken = true;

      if (!centerDropBroken && !tmp.m_isBrokenIntoLines) {
        maxCenter = std::max(maxCenter, static_cast<int>(tmp.GetCenter()));
        maxDrop = std::max(maxDrop, static_cast<int>(tmp.GetHeight() - tmp.GetCenter()));
      }
    }
  }

  m_cachedCenterList = maxCenter;
  m_cachedMaxDrop = maxDrop;
  m_cachedLineWidth = lineWidth;
  m_listCacheCfgCnt = m_configuration->CellCfgCnt();
}

int Cell::GetCenterList() const {
  UpdateListCaches();
  return m_cachedCenterList;
}

int Cell::GetMaxDrop() const {
  UpdateListCaches();
  return m_cachedMaxDrop;
}

int Cell::GetHeightList() const { return GetCenterList() + GetMaxDrop(); }

int Cell::SumOfWidths() const {
  int fullWidth = 0;
  for (const Cell &tmp : OnDrawList(this))
    fullWidth += tmp.GetWidth();
  return fullWidth;
}

int Cell::GetLineWidth() const {
  UpdateListCaches();
  return m_cachedLineWidth;
}

/*! Draw this cell to dc

  To make this work each derived class must draw the content of the cell
  and then call MathCell::Draw(...).
*/
/**
 * @brief Pass 3 (Paint): Renders the cell to the device context.
 *
 * This method uses the pre-calculated worksheet coordinates (Pass 2).
 * It is a fast, rendering-only pass.
 */
void Cell::Draw(wxDC *dc, wxDC *WXUNUSED(adc)) {
  if (!FontSizeMatchesExpectation()) {
    // This cell was re-measured at a different font size than the one its
    // owner laid it out with: it will draw at a size the surrounding cached
    // extents (e.g. a parenthesis width) don't account for.
    Configuration::g_stats.cellsDrawnAtWrongFontSize++;
    if (m_configuration->GetDebugmode())
      wxLogMessage(wxS("Cell %s drawn at font size %.1f but laid out for %.1f"),
                   GetInfo().GetName(), double(m_fontSize.Get()),
                   double(m_fontSize_expected.Get()));
  }
  if (m_configuration->GetDebugmode()) {
    if (!m_isHidden) {
      wxASSERT(GetWidth() >= 0);
      wxASSERT(GetHeight() >= 0);
      wxASSERT_MSG(FontSizeMatchesExpectation(),
                   wxS("Cell drawn at a different font size than it was laid out with"));
    }
    // A cell drawn in 2D lays out and draws its contents itself, which only
    // works if none of them is broken into lines (see BreakUpCells()). The
    // exception is a GroupCell: its output is laid out via the draw list.
    if (!m_isBrokenIntoLines && (m_type != MC_TYPE_GROUP))
      for (const Cell &inner : OnInner(this))
        for (const Cell &cell : OnList(&inner))
          wxASSERT_MSG(!cell.IsBrokenIntoLines(),
                       wxS("Cell broken into lines inside a cell drawn in 2D"));
  }
  m_configuration->NotifyOfCellRedraw(this);

  // Mark all cells that contain tooltips
  if (!m_toolTip->empty() && (GetTextStyle() != TS_LABEL) &&
      (GetTextStyle() != TS_USERLABEL) && m_configuration->ClipToDrawRegion() &&
      !m_configuration->GetPrinting() && !m_group->GetSuppressTooltipMarker() &&
      (!m_configuration->HideMarkerForThisMessage(*m_toolTip))) {
    wxRect rect = Cell::CropToUpdateRegion(GetRect());
    if (m_configuration->InUpdateRegion(rect) && !rect.IsEmpty()) {
      dc->SetPen(*wxTRANSPARENT_PEN);
      dc->SetBrush(m_configuration->GetTooltipBrush());
      dc->DrawRectangle(rect);
    }
  }
}
void Cell::ClearToolTip() {
  if (m_ownsToolTip)
    const_cast<wxString *>(m_toolTip)->Truncate(0); //-V575
  else
    m_toolTip = &wxm::emptyString;
}

void Cell::SetToolTip(const wxString &tooltip) const {
  if (m_ownsToolTip)
    const_cast<wxString &>(*m_toolTip) = tooltip;
  else {
    m_toolTip = nullptr;
    m_ownsToolTip = true;
    m_toolTip = new wxString(tooltip);
  }
}

void Cell::SetToolTip(const wxString *toolTip) const {
  if (!toolTip)
    toolTip = &wxm::emptyString;
  if (m_ownsToolTip) {
    m_ownsToolTip = false;
    wxDELETE(m_toolTip);
  }
  m_toolTip = toolTip;
}

void Cell::AddToolTip(const wxString &tip) {
  if (tip.empty())
    return;
  // A tooltip we don't own is a text shared with other cells: Replace it by a
  // copy of our own we can add to.
  if (!m_ownsToolTip)
    SetToolTip(wxString(*m_toolTip));
  auto &wrToolTip = const_cast<wxString &>(*m_toolTip);
  if (!m_toolTip->empty() && !m_toolTip->EndsWith(wxS("\n")))
    wrToolTip << '\n';
  wrToolTip << tip;
}

void Cell::SetAltCopyText(const wxString &text) {
  wxASSERT_MSG(
               text.empty(),
               wxString::Format(_("Bug: AltCopyTexts not implemented for %s cell"),
                                GetInfo().GetName()));
}

void Cell::SetIsExponentList() {
  for (Cell &tmp : OnList(this)) {
    tmp.SetIsExponent();
  }
}

void Cell::SetIsExponent() {
  for (Cell &tmp : OnInner(this)) {
    tmp.SetIsExponentList();
  }
}

void Cell::SetCurrentPoint(wxPoint point) const {
  m_currentPoint = point;
}

void Cell::SetCurrentPointList(wxPoint point) {
  for (Cell &tmp : OnList(this)) {
    tmp.SetCurrentPoint(point);
    point.x += tmp.GetWidth();
  }
}

void Cell::SetCurrentPointDrawList(wxPoint point) {
  for (Cell &tmp : OnDrawList(this)) {
    tmp.SetCurrentPoint(point);
    point.x += tmp.GetWidth();
  }
}

void Cell::DrawList(wxDC *dc, wxDC *adc) {
  for (Cell &tmp : OnDrawList(this)) {
    tmp.Draw(dc, adc);
  }
}

bool Cell::RecalculateList(AFontSize fontsize) const {
  const Cell *lastChanged = nullptr;
  for (const Cell &tmp : OnList(this)) {
    if (m_configuration->IsLayoutCancelled())
      break;
    if (tmp.RecalculateTracked(fontsize, false))
      lastChanged = &tmp;
  }
  if (lastChanged)
    InvalidateListCachesThrough(lastChanged);
  return lastChanged != nullptr;
}

void Cell::InvalidateListCachesThrough(const Cell *last) const {
  for (const Cell *cell = this; cell; cell = cell->GetNext()) {
    cell->m_cachedMaxDrop.Invalidate();
    cell->m_cachedCenterList.Invalidate();
    cell->m_cachedLineWidth.Invalidate();
    if (cell == last)
      break;
  }
  // The cells before this one on its line
  InvalidateListCache();
}

bool Cell::RecalculateTracked(AFontSize fontsize,
                              bool invalidateListCache) const {
  m_fontSize_expected = fontsize;
  const bool wasValid = HasValidSize();
  const wxCoord oldWidth = m_width.GetOrElse(-1);
  const wxCoord oldHeight = m_height.GetOrElse(-1);
  const wxCoord oldCenter = m_center.GetOrElse(-1);
  Recalculate(fontsize);
  const bool changed = !wasValid || oldWidth != m_width.GetOrElse(-1) ||
                       oldHeight != m_height.GetOrElse(-1) ||
                       oldCenter != m_center.GetOrElse(-1);
  // A changed size makes the cached list extents of this cell's list stale;
  // the usual invalidation (ResetSize) may not have run if the change came
  // from a font size mismatch alone.
  if (changed && invalidateListCache)
    InvalidateListCache();
  return changed;
}

bool Cell::FontSizeMatchesExpectation() const {
  // A cell that is broken into lines isn't drawn itself; its visible children
  // carry their own expectations.
  if (m_isBrokenIntoLines)
    return true;
  // No expectation recorded (never recalculated through an owner), or never
  // recalculated at all: nothing to compare.
  if (!m_fontSize_expected.IsValid() || !m_fontSize.IsValid())
    return true;
  // NeedsRecalculation() tolerates sub-0.2px differences of the scaled size,
  // so the stored size may legitimately deviate a little from the dictated
  // one. Real deviations are at least FRAC_DEC (= 1) in unscaled units.
  return EqualToWithin(m_fontSize, m_fontSize_expected, 0.5f);
}

void Cell::ResetSizeList() const {
  for (const Cell &tmp : OnList(this))
    {
      tmp.ResetSize();
      for (Cell &cell : OnInner(&tmp))
        cell.ResetSize();
    }
}

void Cell::Recalculate(const AFontSize fontsize) const {
  AFontSize actualFontSize =
    fontsize.IsValid()
    ? fontsize
    : (m_fontSize.IsValid() ? m_fontSize : m_configuration->GetMathFontSize());
  if (NeedsRecalculation(actualFontSize)) {
    m_fontSize = actualFontSize;
    m_fontSize_Scaled = Scale_Px(actualFontSize);

    if (!HasValidSize()) {
      m_width = 0;
      m_height = 0;
      m_center = 0;
    }
  }
  m_cellCfgCnt_last = m_configuration->CellCfgCnt();
}

bool Cell::DrawThisCell() {
  // If the cell isn't on the worksheet we don't draw it.
  if (!HasValidPosition())
    return false;

  // If a cell is broken into lines the cells it contains are displayed but
  // not the cell itself (example: Denominator and Numerator are displayed
  // but not the horizontal line with denominator above and numerator below.
  if (m_isBrokenIntoLines)
    return false;

  return (InUpdateRegion());
}

bool Cell::HasValidSize() const {
  return m_width.IsValid() && m_height.IsValid() && m_center.IsValid();
}

bool Cell::HasStaleSize() const {
  return m_width.IsValid() && m_height.IsValid() && m_center.IsValid();
}

bool Cell::HasValidPosition() const {
  // (-1, -1) is what m_currentPoint starts out as, i.e. "never positioned".
  // Any other position is a real one, even a negative one: the entries of a
  // scrolled matrix (MatrCell, OversizedMatrices::scroll) sit left of or
  // above the worksheet's origin once they have been scrolled past it, and
  // an entry that only starts there can still reach into the viewport. Had
  // such a cell counted as unpositioned, it wouldn't draw itself, and a
  // fraction at the start of a sum vanished from a scrolled matrix while the
  // rest of the sum was still visible.
  return m_currentPoint != wxPoint(-1, -1);
}

void Cell::SetConfigurationList(Configuration *config) {
  for (Cell &tmp : OnList(this))
    tmp.SetConfiguration(config);
}

void Cell::SetConfiguration(Configuration *config) {
  m_configuration = config;
  for (Cell &cell : OnInner(this))
    cell.SetConfigurationList(config);
}

int Cell::GetLineIndent() const {
  if ((GetTextStyle() != TS_LABEL) &&
      (GetTextStyle() != TS_USERLABEL) &&
      (GetTextStyle() != TS_MAIN_PROMPT) &&
      (GetTextStyle() != TS_OTHER_PROMPT) &&
      (GetTextStyle() != TS_ASCIIMATHS) && m_configuration->IndentMaths())
    return Scale_Px(m_configuration->GetLabelWidth()) + 2 * MC_TEXT_PADDING;
  return 0;
}

void Cell::BreakLines_List() const
{
  // 1st step: Tell all cells to display as beautiful 2d object, if that is
  // possible.
  UnBreakUpCells();
  RecalculateList(m_configuration->GetMathFontSize());

  // 2nd step: Convert all objects that are wider than a line to 1D objects that
  // (hopefully) can be broken into lines
  if (m_configuration->GetLayoutStrategy() !=
      Configuration::LayoutStrategy::layout2DWheneverPossible) {
    if (BreakUpCells())
      RecalculateList(m_configuration->GetMathFontSize());
  }

  // 3rd step: Determine a sane maximum line width
  int fullWidth = m_configuration->GetCanvasSize().x - m_configuration->GetIndent();
  int currentWidth = GetLineIndent();
  //  if ((this->GetTextStyle() != TS_LABEL) && (this->GetTextStyle() != TS_USERLABEL))
  //  fullWidth -= m_configuration->GetIndent();

  // We don't want the text go exactly to the right border.
  fullWidth -= Scale_Px(5);

  // Don't let the layout degenerate for small window widths
  if (fullWidth < Scale_Px(150))
    fullWidth = Scale_Px(150);

  // 4th step: break the output into lines.
  //
  // A hidden multiplication sign at a soft line break is drawn after all
  // (GH #2263): otherwise nothing would tell that the expression continues
  // with a product on the next line. We want it to end the line:
  //  - Such a sign only stays on the current line if its visible form fits,
  //    as it might end up ending that line.
  //  - If it doesn't fit, breaking the line right before it would move it to
  //    the start of the next line. If the cell before it follows another
  //    hidden multiplication sign, the line is broken before that cell
  //    instead, so the line ends with that sign, which is known to fit
  //    visibly, by the first rule.
  //  - Only if that isn't possible (e.g. if a single factor fills a whole
  //    line) the sign starts the next line, and is drawn there.
  //
  // A line is as wide as it is drawn (GroupCell::UpdateOutputPositions()): its
  // first cell's line indentation plus the widths of its cells. Until 2026-12
  // the cell after a line break added its own line indentation, too, although
  // it is drawn right after the first cell: every line, the one with the
  // "(%o1)" label included, was broken a label column's width early.
  if (!IsHidden()) {
    // The two cells drawn before tmp, if they are on tmp's line
    const Cell *prev = nullptr;
    const Cell *prevPrev = nullptr;
    for (const Cell &tmp : OnDrawList(this)) {
      if (m_configuration->IsLayoutCancelled())
        return;
      tmp.SoftLineBreak(false);
      tmp.SetAtLineBreak(false);
      wxCoord const cellWidth = tmp.GetWidth();
      wxCoord const neededWidth =
        tmp.IsHiddenMultSign() ? tmp.GetWidthAtLineBreak() : cellWidth;
      if (tmp.HasHardLineBreak()) {
        tmp.SoftLineBreak(true);
        currentWidth = tmp.GetLineIndent();
        prev = prevPrev = nullptr;
      } else if (currentWidth + neededWidth >= fullWidth) {
        // The width of the line, without tmp, if it were broken before prev,
        // not before tmp
        wxCoord widthAfterMovingBack = 0;
        if (prev)
          widthAfterMovingBack = prev->GetLineIndent() + prev->GetWidth();
        if (tmp.IsHiddenMultSign() && prev && prevPrev &&
            !prev->BreakLineHere() && prevPrev->IsHiddenMultSign() &&
            (widthAfterMovingBack + neededWidth < fullWidth)) {
          prev->SoftLineBreak(true);
          prevPrev->SetAtLineBreak(true);
          currentWidth = widthAfterMovingBack;
        } else {
          if (prev && prev->IsHiddenMultSign())
            prev->SetAtLineBreak(true);
          if (tmp.IsHiddenMultSign())
            tmp.SetAtLineBreak(true);
          tmp.SoftLineBreak(true);
          currentWidth = tmp.GetLineIndent();
          prev = prevPrev = nullptr;
        }
      }
      // tmp's width might have changed if it now is at a line break
      currentWidth += tmp.GetWidth();
      prevPrev = prev;
      prev = &tmp;
    }
  }
}

void Cell::SetAtLineBreak(bool atLineBreak) const {
  if (m_atLineBreak == atLineBreak)
    return;
  m_atLineBreak = atLineBreak;
  // Only a hidden multiplication sign changes its size. The size is
  // recalculated on the next GetWidth(); the group is recalculating anyway,
  // as we are called while it breaks its output into lines.
  if (IsHiddenMultSign()) {
    m_width.Invalidate();
    m_height.Invalidate();
    m_center.Invalidate();
    InvalidateListCache();
  }
}

bool Cell::IsHiddenMultSign() const {
  return m_isHidableMultSign && !m_isHidden &&
    m_configuration->HidemultiplicationSign();
}

bool Cell::IsDrawnHidden() const {
  return m_isHidden || (IsHiddenMultSign() && !m_atLineBreak);
}

bool Cell::BreakUpCells() const {
  int clientWidth;
  if (m_configuration->GetLayoutStrategy() ==
      Configuration::LayoutStrategy::layoutPrefer1D) {
    clientWidth = -1; // linearize everything regardless of width
  } else {
    clientWidth =
      .8 * m_configuration->GetCanvasSize().x - m_configuration->GetIndent();
    if (clientWidth < Scale_Px(50))
      clientWidth = Scale_Px(50);
  }

  bool anyChanged = false;
  bool changedInThisPass = true;

  // We repeat this process until no more cells are converted to linear mode.
  // This is necessary because converting a parent to linear mode might increase
  // the font size of its sub-cells, making them too wide for the line.
  while (changedInThisPass) {
    if (m_configuration->IsLayoutCancelled())
      return anyChanged;
    changedInThisPass = false;
    std::vector<WideCell> wideCells;

    if (!IsHidden()) {
      for (const Cell &tmp : OnDrawList(this)) {
        if (m_configuration->IsLayoutCancelled())
          break;
        if (!tmp.IsBrokenIntoLines()) {
          if (tmp.GetWidth() < 0)
            tmp.Recalculate(m_configuration->GetMathFontSize());

          if (tmp.GetWidth() > clientWidth) {
            tmp.CollectWideCells(wideCells, clientWidth);
          }
        }
      }
    }

    if (!wideCells.empty()) {
      for (const WideCell &wide : wideCells) {
        // Only a cell that is broken into lines hands its contents to the
        // draw list; the contents of a cell that stays in 2D are laid out,
        // positioned and drawn by that cell. Breaking up a cell inside one
        // that stays in 2D (a subscript, a matrix, a diff() fraction - none of
        // them has a linear form - or one that just wasn't wide enough)
        // would leave it in its linear, zero-width form inside the 2D one: no
        // one would position or draw its contents, and UnBreakUpCells(),
        // which walks the draw list, would never return it to 2D again.
        // Parents precede their contents in wideCells, so the parent's
        // BreakUp() has already been tried here.
        if ((wide.parent >= 0) &&
            !wideCells[wide.parent].cell->IsBrokenIntoLines())
          continue;
        if (wide.cell->BreakUp()) {
          Configuration::g_stats.cellsConvertedToLinear++;
          changedInThisPass = true;
          anyChanged = true;
        }
      }
      if (changedInThisPass) {
        RecalculateList(m_configuration->GetMathFontSize());
      }
    }
  }

  return anyChanged;
}

void Cell::CollectWideCells(std::vector<WideCell> &wideCells,
                            int clientWidth, int parent) const {
  if (IsBrokenIntoLines())
    return;

  // If this cell is already wider than the threshold, it's a candidate for
  // linearization. If it isn't, it stays in 2D - and so do its contents: a
  // cell broken into lines inside a 2D one would be drawn by no one.
  if (GetWidth() <= clientWidth)
    return;
  wideCells.push_back({this, parent});
  const int self = static_cast<int>(wideCells.size()) - 1;

  // Also recursively check sub-cells. We use a threshold of 80% because
  // sub-cells often use a smaller font size. If they are already 80% of the
  // available width at a small font size, they will almost certainly exceed
  // 100% when their parent is linearized and their font size increases.
  for (const Cell &inner : OnInner(this)) {
    // Note: We don't check GetWidth() > 0.8 * clientWidth here directly
    // because we want to recursively find the deepest wide cells first
    // if possible, but actually we just collect them all.
    if (inner.GetWidth() > 0.8 * clientWidth) {
      inner.CollectWideCells(wideCells, clientWidth, self);
    }
  }
}

bool Cell::UnBreakUpCells() const {
  bool retval = false;
  for (const Cell &tmp : OnDrawList(this)) {
    if (tmp.IsBrokenIntoLines()) {
      Configuration::g_stats.cellsConvertedTo2D++;
      tmp.Unbreak();
      retval = true;
    }
  }
  return retval;
}


wxRect Cell::GetRect(bool wholeList) const {
  if (wholeList)
    return wxRect(m_currentPoint.x, m_currentPoint.y - GetCenterList(),
                  GetLineWidth(), GetHeightList());
  else
    return wxRect(m_currentPoint.x, m_currentPoint.y - GetCenter(), GetWidth(),
                  GetHeight());
}

bool Cell::InUpdateRegion() const {
  if (!m_configuration->ClipToDrawRegion())
    return true;
  if (HasStaleSize())
    return m_configuration->InUpdateRegion(GetRect());
  if (HasValidPosition()) {
    // The cell hasn't been recalculated yet: we perform a best-attempt
    // guess at its extents. This case may happen when the canvas is being
    // scrolled by the user, or when maxima is updating it.
    wxRect cellRect;
    cellRect.SetPosition(m_currentPoint);
    cellRect.SetWidth(m_configuration->GetCanvasSize().x);
    if(m_height.IsValid() && m_height > 0)
      {
        cellRect.SetHeight(m_height);
      }
    else
      {
        if (m_next && m_next->HasValidPosition())
          cellRect.SetHeight(m_next->m_currentPoint.y - m_currentPoint.y);
        else
          cellRect.SetHeight(1);
      }
    return m_configuration->InUpdateRegion(cellRect);
  }
  return false;
}

void Cell::DrawBoundingBox(wxDC &dc, bool all) {
  wxRect rect = GetRect(all);
  if (InUpdateRegion()) {
    dc.DrawRectangle(CropToUpdateRegion(rect));
  }
}

bool Cell::IsCompound() const {
  for (const Cell &tmp : OnList(this))
    if (tmp.IsOperator())
      return true;
  return false;
}

wxString Cell::ToString() const { return {}; }

static const wxString space = wxS(" ");

wxString Cell::VariablesAndFunctionsList() const {
  wxString retval;
  for (const Cell &tmp : OnDrawList(this)) {
    if ((tmp.GetTextStyle() == TS_LABEL) || (tmp.GetTextStyle() == TS_USERLABEL) ||
        (tmp.GetTextStyle() == TS_MAIN_PROMPT) || (tmp.GetTextStyle() == TS_VARIABLE) ||
        (tmp.GetTextStyle() == TS_FUNCTION)) {
      retval << tmp.ToString() << space;
    }
  }
  return retval;
}

// Follows the draw list: a cell that is broken into lines returns no text of its
// own, the cells it is shown as do.
wxString Cell::ListToString() const {
  wxString retval;
  bool firstline = true;

  for (const Cell &tmp : OnDrawList(this)) {
    if ((!firstline) && (tmp.m_forceBreakLine)) {
      if (!retval.EndsWith(wxS('\n')))
        retval += wxS("\n");
      // if(
      //    (tmp.GetTextStyle() != TS_LABEL) &&
      //    (tmp.GetTextStyle() != TS_USERLABEL) &&
      //    (tmp.GetTextStyle() != TS_MAIN_PROMPT) &&
      //    (tmp.GetTextStyle() != TS_OTHER_PROMPT))
      //   retval += wxS("\t");
    }
    // if(firstline)
    // {
    //   if((tmp.GetTextStyle() != TS_LABEL) &&
    //      (tmp.GetTextStyle() != TS_USERLABEL) &&
    //      (tmp.GetTextStyle() != TS_MAIN_PROMPT) &&
    //      (tmp.GetTextStyle() != TS_OTHER_PROMPT))
    //     retval += wxS("\t");
    // }
    retval += tmp.ToString();

    firstline = false;
  }
  return retval;
}

wxString Cell::ToMatlab() const { return {}; }

wxString Cell::MatlabLineBreakBefore() const {
  if (m_forceBreakLine)
    return wxS("\n");
  if (m_breakLine && !IsTextContinuation())
    return wxS(" ...\n");
  return {};
}

wxString Cell::ListToMatlab() const {
  wxString retval;
  bool firstline = true;
  for (const Cell &tmp : OnDrawList(this)) {
    // A cell that is broken into lines and its first piece may both start
    // the line: it gets one line break.
    if (!firstline && !retval.EndsWith(wxS("\n")))
      retval += tmp.MatlabLineBreakBefore();
    retval += tmp.ToMatlab();
    firstline = false;
  }
  return retval;
}

wxString Cell::ToTeX() const { return {}; }

wxString Cell::TeXGroup(const wxString &tex) {
  wxString core = tex;
  core.Trim(true);
  core.Trim(false);
  if (core.IsEmpty())
    return wxS("{}");
  // A single character
  if (core.Length() == 1)
    return core;
  if (core[0] == wxS('\\')) {
    // A control symbol like \{ or \%
    if (core.Length() == 2 && !wxIsalpha(core[1]))
      return core;
    // A control word like \alpha
    bool controlWord = true;
    for (size_t i = 1; i < core.Length(); i++)
      if (!wxIsalpha(core[i])) {
        controlWord = false;
        break;
      }
    // The space keeps the control word from merging with a letter that
    // follows, as in x^\alpha y.
    if (controlWord)
      return core + wxS(" ");
  }
  // A group that spans the whole string. "{a}{b}" starts and ends with a
  // brace, too, but isn't one group: check that the first brace closes last.
  if (core.StartsWith(wxS("{")) && core.EndsWith(wxS("}"))) {
    int depth = 0;
    bool closesEarly = false;
    for (size_t i = 0; i < core.Length(); i++) {
      if (core[i] == wxS('\\')) {
        i++; // skips escaped braces
        continue;
      }
      if (core[i] == wxS('{'))
        depth++;
      else if (core[i] == wxS('}')) {
        depth--;
        if ((depth == 0) && (i + 1 < core.Length())) {
          closesEarly = true;
          break;
        }
      }
    }
    if (!closesEarly)
      return core;
  }
  return wxS("{") + core + wxS("}");
}

bool Cell::TeXNeedsGrowingDelimiters(const wxString &tex) {
  for (const auto &tall :
         {wxS("\\frac"), wxS("\\begin"), wxS("\\sum"), wxS("\\prod"),
          wxS("\\int"), wxS("\\lim"), wxS("\\left"), wxS("\\sqrt"),
          wxS("\\overline"), wxS("\\boxed")})
    if (tex.Contains(tall))
      return true;
  return false;
}

wxString Cell::ListToTeX() const {
  // Called for the contents of another cell: a numerator, a root's radicand,
  // a list's elements, ... (a whole output is written by
  // GroupCell::ToTeXCodeCell()). The window's line breaker marks soft breaks
  // even inside a fraction once that fraction is shown in its linear form, so
  // a line break must not end up here: "\\]\\[" in the middle of a \\frac{}
  // is a TeX error, and the export has to be that of the unbroken expression
  // anyway (GH #408) -- LaTeX breaks its lines itself. Only a label starts a
  // new equation (unless nothing was written yet, which would leave an empty
  // one in front).
  //
  // The LaTeX export's own layout, made for the width of a page, is the
  // exception (Configuration::TeXFollowsLayout()): its line breaks are marked,
  // and TeXLineBreaks() keeps those LaTeX allows.
  const bool markBreaks = m_configuration->TeXFollowsLayout();
  wxString retval;
  for (const Cell &tmp : OnList(this)) {
    if ((!retval.IsEmpty()) && (tmp.GetTextStyle() == TS_LABEL))
      retval += wxS("\\]\\[");
    else if (markBreaks && (!retval.IsEmpty()) && tmp.BreakLineHere())
      retval += texSoftBreak;
    retval += tmp.ToTeX();
  }
  return retval;
}

bool Cell::TeXLinear() const {
  return m_configuration->TeXFollowsLayout() && IsBrokenIntoLines();
}

wxString Cell::TeXLineBreaks(const wxString &tex, bool *broken) {
  wxString result;
  bool anyBreak = false;
  // Braces, \left...\right and \begin...\end all nest, so one depth will
  // do for all of them.
  int depth = 0;
  for (size_t i = 0; i < tex.Length(); ++i) {
    const wxUniChar c = tex[i];
    if (c == texSoftBreak) {
      if (depth == 0) {
        result += wxS("\\\\\n");
        anyBreak = true;
      }
      continue;
    }
    if (c == wxS('\\')) {
      // A control word, or a backslash followed by one other character
      size_t end = i + 1;
      while ((end < tex.Length()) && wxIsalpha(tex[end]))
        ++end;
      if (end == i + 1)
        end = std::min(i + 2, tex.Length());
      const wxString command = tex.Mid(i + 1, end - i - 1);
      if ((command == wxS("left")) || (command == wxS("begin")))
        ++depth;
      else if ((command == wxS("right")) || (command == wxS("end")))
        --depth;
      result += tex.Mid(i, end - i);
      i = end - 1;
      continue;
    }
    if (c == wxS('{'))
      ++depth;
    else if (c == wxS('}'))
      --depth;
    result += c;
  }
  if (broken)
    *broken = anyBreak;
  return result;
}

wxString Cell::ToTypst() const { return {}; }

wxString Cell::ListToTypst() const {
  wxString retval;
  for (const Cell &tmp : OnList(this)) {
    // A label starts a new line of the equation -- unless nothing was written
    // yet. In Typst maths a backslash followed by a space is a line break.
    // As in ListToTeX(), the window's soft line breaks don't count.
    if ((!retval.IsEmpty()) &&
        ((tmp.GetTextStyle() == TS_LABEL) ||
         (tmp.GetTextStyle() == TS_USERLABEL)))
      retval += wxS(" \\ ");
    retval = wxm::typst::Join(retval, tmp.ToTypst());
  }
  return retval;
}

wxString Cell::ToXML() const { return {}; }

wxString Cell::GetXMLFlags() const {
  wxString flags;
  if (HasHardLineBreak())
    flags += wxS(" breakline=\"true\"");

  if (!GetAltCopyText().empty())
    flags += wxS(" altCopy=\"") + Cell::XMLescape(GetAltCopyText()) + wxS("\"");

  if (!GetLocalToolTip().empty())
    flags += wxS(" tooltip=\"") + Cell::XMLescape(GetLocalToolTip()) + wxS("\"");

  flags += GetExtraXMLAttributes();
  return flags;
}

wxString Cell::ToMathML() const { return {}; }

wxString Cell::ListToMathML(bool startofline) const {
  bool highlight = false;
  wxString retval;

  // If the region to export contains linebreaks or labels we put it into a
  // table.
  bool needsTable = false;
  for (const Cell &tmp : OnList(this)) {
    if (tmp.HasHardLineBreak() || tmp.GetType() == MC_TYPE_LABEL) {
      needsTable = true;
      break;
    }
  }

  // If the list contains multiple cells we wrap them in a <mrow> in order to
  // group them into a single object.
  bool const multiCell = m_next.get();

  // Export all cells
  wxString color;
  for (const Cell &tmp : OnList(this)) {
    // Do we need to end a highlighting region?
    if (highlight &&
        ((!tmp.m_highlight) || (tmp.GetHighlightColorString() != color))) {
      retval += wxS("</mrow>");
      highlight = false;
    }

    // Handle linebreaks
    if ((&tmp != this) && (tmp.HasHardLineBreak()))
      retval +=
        wxS("</mtd></mtr>\n<mtr columnalign=\"left\"><mtd>");

    // If a linebreak isn't followed by a label we need to introduce an empty
    // one.
    if ((((tmp.HasHardLineBreak()) || (startofline && (this == &tmp))) &&
         ((tmp.GetTextStyle() != TS_LABEL) && (tmp.GetTextStyle() != TS_USERLABEL))) &&
        (needsTable))
      retval += wxS("<mtext></mtext></mtd><mtd>");

    // Do we need to start a highlighting region?
    if ((tmp.m_highlight) && (!highlight)) {
      color = tmp.GetHighlightColorString();
      retval += wxS("<mrow mathcolor=\"") +
        (color.IsEmpty() ? wxString(wxS("red")) : color) + wxS("\">");
    }
    highlight = tmp.m_highlight;

    retval += tmp.ToMathML();
  }

  // If the region we converted to MathML ended within a highlighted region
  // we need to close this region now.
  if (highlight)
    retval += wxS("</mrow>");

  // If we grouped multiple cells as a single object we need to close this group
  // now
  if ((multiCell) && (!needsTable))
    retval = wxS("<mrow>") + retval + wxS("</mrow>\n");

  // If we put the region we exported into a table we need to end this table
  // now. We deliberately use a plain <mtr> rather than <mlabeledtr side="left">:
  // labeled rows and the mtable "side" attribute were dropped from MathML Core,
  // so browsers that render MathML natively (Chrome, Safari, ...) ignore them.
  // A plain multi-column <mtr> is part of MathML Core and renders everywhere;
  // in the HTML export the equation label rides beside the <math> as HTML
  // instead (see WorksheetExport.cpp).
  if (needsTable)
    retval = wxS("<mtable columnalign=\"left\">\n<mtr><mtd>") + retval +
      wxS("</mtd></mtr>\n</mtable>");
  return retval;
}

wxString Cell::OMML2RTF(wxXmlNode *node) {
  wxString result;

  while (node != nullptr) {
    if (node->GetType() == wxXML_ELEMENT_NODE) {
      const wxString& ommlname = node->GetName();
      result += wxS("{\\m") + ommlname.Right(ommlname.Length() - 2);

      // Convert the attributes
      wxXmlAttribute *attributes = node->GetAttributes();
      while (attributes != nullptr) {
        wxString ommlatt = attributes->GetName();
        result += wxS("{\\m") + ommlatt.Right(ommlatt.Length() - 2) + wxS(" ") +
          attributes->GetValue() + wxS("}");
        attributes = attributes->GetNext();
      }

      // Convert all child nodes
      if (node->GetChildren() != nullptr) {
        result += OMML2RTF(node->GetChildren());
      }
      result += wxS("}");
    } else
      result += wxS(" ") + RTFescape(node->GetContent());

    node = node->GetNext();
  }
  return result;
}

wxString Cell::OMML2RTF(wxString ommltext) {
  if (ommltext.empty())
    return {};

  // An XML document needs a single root element, an equation doesn't: this one
  // isn't part of the result.
  wxXmlDocument ommldoc;
  ommltext = wxS("<m:oMath>") + ommltext + wxS("</m:oMath>");

  wxStringInputStream ommlStream(ommltext);

  ommldoc.Load(ommlStream);

  const wxXmlNode *const root = ommldoc.GetRoot();
  if (!root)
    return {};
  const wxString result = OMML2RTF(root->GetChildren());
  if (result.empty())
    return {};
  return wxS("{\\mmath {\\*\\moMath") + result + wxS("}}");
}

wxString Cell::XMLescape(wxString input) {
  input.Replace(wxS("&"), wxS("&amp;"));
  input.Replace(wxS("<"), wxS("&lt;"));
  input.Replace(wxS(">"), wxS("&gt;"));
  input.Replace(wxS("'"), wxS("&apos;"));
  input.Replace(wxS("\""), wxS("&quot;"));
  // Whether a surrogate has its other half can't be told character by
  // character, so the whole text is checked first.
  wxm::ReplaceUnencodableCharacters(input);
  wxString output;
  output.reserve(input.Length());
  for (const wxUniChar ch : std::as_const(input))
    {
      // Characters XML can't express would make the worksheet unsaveable.
      const wxUniChar i = wxm::XmlCharacter(ch);
      if((i < wxUniChar(0x0020)) ||
         ((i >= wxUniChar(0x007F)) && (i <= wxUniChar(0x009F))))
        output += wxString::Format("&#x%02X;", static_cast<int>(i.GetValue()));
      else
        output += i;
    }
  return output;
}

wxString Cell::RTFescape(wxString input, bool MarkDown) {
  // Characters with a special meaning in RTF
  input.Replace(wxS("\\"), wxS("\\\\"));
  input.Replace(wxS("{"), wxS("\\{"));
  input.Replace(wxS("}"), wxS("\\}"));

  // Encode unicode characters in a rather mind-boggling way
  wxString output;
  wxString::const_iterator it = input.begin();
  for (; it != input.end(); ++it) {
    const wxUniChar ch = *it;
    // Compare a wide enough type: where wchar_t is only 16 bits (Windows)
    // "codepoint < 65536" would otherwise be flagged as always-true and the
    // surrogate-pair branch as unreachable.
    const long codepoint = static_cast<long>(ch.GetValue());
    if (ch == wxS('\n')) {
      if ((it != input.begin() && *(it - 1) == wxS('\n')) || !MarkDown)
        output += wxS("\\par}\n{\\pard ");
      else
        output += wxS("\n");
    } else if (ch == wxS('\r')) {
      output += wxS("\\line ");
    } else {
      if ((codepoint < 128) && (codepoint > 0)) {
        output += ch;
      } else {
        if (codepoint < 32768) {
          output += wxString::Format("\\u%li?", codepoint);
        } else if (codepoint < 65536) {
          output += wxString::Format("\\u%li?", codepoint - 65536);
        } else {
          // Surrogate pair for characters > 0xFFFF
          unsigned int cp = static_cast<unsigned int>(codepoint);
          unsigned short high =
              static_cast<unsigned short>(((cp - 0x10000) >> 10) + 0xD800);
          unsigned short low =
              static_cast<unsigned short>((cp & 0x3FF) + 0xDC00);
          output += wxString::Format("\\u%i?\\u%i?", static_cast<int>(high) - 65536,
                                     static_cast<int>(low) - 65536);
        }
      }
    }
  }
  return (output);
}

wxString Cell::ToOMML() const { return {}; }

wxString Cell::ListToOMML(bool WXUNUSED(startofline)) const {
  wxString retval;

  for (const Cell &tmp : OnList(this)) {
    // Hard linebreaks aren't supported by OMML: what follows one needs a new
    // equation object
    if ((&tmp != this) && tmp.HasHardLineBreak())
      break;

    wxString token = tmp.ToOMML();

    if (token.empty()) {
      // A cell that isn't displayed doesn't end the equation, anything else
      // that isn't maths does.
      if (tmp.IsHidden())
        continue;
      break;
    }

    retval += token;
  }

  // No run (<m:r>) around it all: a run may contain only text, and everything
  // this ends up in (<m:e>, <m:num>, <m:sub>, ...) may hold several elements.
  return retval;
}

wxString Cell::ListToRTF(bool startofline) const {
  wxString retval;

  const Cell *tmp = this;
  while (tmp != nullptr) {
    if ((tmp != this) && tmp->HasHardLineBreak())
      startofline = true;

    const wxString rtf = tmp->ToRTF();

    if ((tmp->GetTextStyle() == TS_LABEL) ||
        (tmp->GetTextStyle() == TS_USERLABEL)) {
      // A label starts a new line, and what it is the label of follows it.
      retval +=
        wxS("\\par}\n{\\pard\\s22\\li1105\\lin1105\\fi-1105\\f0\\fs24 ") + rtf +
        wxS("\\tab");
      startofline = false;
      tmp = tmp->GetNext();
      continue;
    }

    const wxString omml = rtf.empty() ? tmp->ListToOMML() : wxString();
    if (startofline && !(rtf.empty() && omml.empty())) {
      retval += wxS("\\par}\n{\\pard\\s21\\li1105\\lin1105\\f0\\fs24 ");
      startofline = false;
    }

    if (omml.empty()) {
      retval += rtf;
      tmp = tmp->GetNext();
      continue;
    }

    // Math! Skip all cells ListToOMML() has put into this equation.
    retval += OMML2RTF(omml);
    do
      tmp = tmp->GetNext();
    while ((tmp != nullptr) && !tmp->HasHardLineBreak() &&
           (tmp->IsHidden() || !tmp->ToOMML().empty()));
  }
  return retval;
}

void Cell::SelectPointText(wxPoint WXUNUSED(point)) {}

void Cell::SelectRectText(wxPoint WXUNUSED(one), wxPoint WXUNUSED(two)) {}

void Cell::PasteFromClipboard(bool WXUNUSED(primary)) {}

wxString Cell::ListToXML() const {
  // Each run of cells highlighted in the same colour goes into one <hl>; a
  // change of colour closes the run and opens the next one.
  bool highlight = false;
  wxString color;
  wxString retval;

  for (const Cell &tmp : OnList(this)) {
    if (highlight &&
        ((!tmp.GetHighlight()) || (tmp.GetHighlightColorString() != color))) {
      retval += wxS("</hl>\n");
      highlight = false;
    }

    if ((tmp.GetHighlight()) && (!highlight)) {
      color = tmp.GetHighlightColorString();
      if (color.IsEmpty())
        retval += wxS("<hl boxname=\"highlight\">\n");
      else
        retval += wxS("<hl boxname=\"highlight\" color=\"") + color + wxS("\">\n");
      highlight = true;
    }

    retval += tmp.ToXML();
  }

  if (highlight) {
    retval += wxS("</hl>\n");
  }

  return retval;
}

wxString Cell::GetDiffPart() const {
  wxString s = ToString();
  if (s == wxEmptyString)
    return s;

  return wxS(",") + s + wxS(",1");
}

Cell::Range Cell::GetCellsInRect(const wxRect &rect) const {
  Range r = GetListCellsInRect(rect);
  if (r.first && r.last == r.first)
    return r.first->GetInnerCellsInRect(rect);
  return r;
}

Cell::Range Cell::GetListCellsInRect(const wxRect &rect) const {
  Range r = {};
  for (Cell const &tmp : OnDrawList(this))
    if (rect.Intersects(tmp.GetRect(false))) {
      auto *const cell = const_cast<Cell *>(&tmp);
      if (!r.first)
        r.first = cell;
      r.last = cell;
    }
  return r;
}

Cell::Range Cell::GetInnerCellsInRect(const wxRect &rect) const {
  Range retval = {const_cast<Cell *>(this), const_cast<Cell *>(this)};
  for (Cell const &cell : OnInner(this))
    for (Cell const &tmp : OnList(&cell))
      if (tmp.ContainsRect(rect)) {
        auto r = tmp.GetCellsInRect(rect);
        if (r.first)
          retval = r;
      }

  return retval;
}

bool Cell::ContainsRect(const wxRect &sm, bool all) const {
  wxRect big = GetRect(all);
  if (big.x <= sm.x && big.y <= sm.y && big.x + big.width >= sm.x + sm.width &&
      big.y + big.height >= sm.y + sm.height)
    return true;
  return false;
}

/*! Resets remembered size and position info for this cell and all cells inside
  it

  Resets cached data like width and the height of the current cell
  as well as the vertical position of the center. Then repeats this
  with
*/
void Cell::ResetSize_Recursively() const {
  ResetSize();
  for (Cell &cell : OnInner(this))
    for (Cell &tmp : OnList(&cell))
      tmp.ResetSize_Recursively();
}


void Cell::ResetSize_RecursivelyList() const {
  for (const Cell &tmp : OnList(this))
    tmp.ResetSize_Recursively();
}

void Cell::TallyImageLoadFailures_Recursively(int &dataUnavailable,
                                              int &decodeFailed) const {
  TallyImageLoadFailures(dataUnavailable, decodeFailed);
  for (Cell &cell : OnInner(this))
    for (Cell &tmp : OnList(&cell))
      tmp.TallyImageLoadFailures_Recursively(dataUnavailable, decodeFailed);
}

void Cell::TallyImageLoadFailures_RecursivelyList(int &dataUnavailable,
                                                  int &decodeFailed) const {
  for (const Cell &tmp : OnList(this))
    tmp.TallyImageLoadFailures_Recursively(dataUnavailable, decodeFailed);
}

void Cell::ResetSize() const {
  m_cellCfgCnt_last--;
  m_width.Invalidate();
  m_height.Invalidate();
  m_center.Invalidate();
  InvalidateListCache();
  if (m_group)
    m_group->MarkNeedsRecalculate();
}

void Cell::InvalidateListCache() const {
  for (const Cell *walk = this; walk; walk = walk->m_previous) {
    const bool alreadyInvalid = walk->m_cachedMaxDrop.IsInvalid() &&
                                walk->m_cachedCenterList.IsInvalid() &&
                                walk->m_cachedLineWidth.IsInvalid();

    walk->m_cachedMaxDrop.Invalidate();
    walk->m_cachedCenterList.Invalidate();
    walk->m_cachedLineWidth.Invalidate();

    if (alreadyInvalid && walk->m_width.IsInvalid() && walk->m_height.IsInvalid())
      break;
    // The caches only describe the first line of the list starting at a
    // cell, and the line of every cell before this one ends before it. So
    // they don't depend on anything from here on: without this, every cell
    // added to the end of an output invalidated, and later recomputed, the
    // caches of the whole output (GH #2594).
    if ((walk != this) && walk->m_breakLine)
      break;
  }
}

Cell *Cell::first() const {
  const Cell *tmp = this;
  while (tmp->m_previous)
    tmp = tmp->m_previous;

  wxASSERT(tmp);
  return const_cast<Cell *>(tmp);
}

Cell *Cell::last() const {
  const Cell *tmp = this;
  while (tmp->m_next)
    tmp = tmp->GetNext();

  wxASSERT(tmp);
  return const_cast<Cell *>(tmp);
}

bool Cell::BreakUp() const { return false; }

void Cell::BreakUpAndMark() const {
  wxASSERT(!m_isBrokenIntoLines);
  if (!m_isBrokenIntoLines)
    {
      MakeBreakUpCells();
      // The cells only the linear form shows ("sqrt(", "^", ...) are new.
      HighlightInnerCells();
      Cell::BreakUp();
      ResetSize_Recursively();
      m_isBrokenIntoLines = true;
    }
}

void Cell::Unbreak() const {
  if (m_isBrokenIntoLines) {
    ResetSize_Recursively();
    // Unbreak the inner cells, too
    for (Cell &cell : OnInner(this))
      cell.UnbreakList();
    m_isBrokenIntoLines = false;
  }
  SoftLineBreak(false);
  SetAtLineBreak(false);
}

void Cell::UnbreakList() const {
  for (const Cell &tmp : OnList(this))
    tmp.Unbreak();
}

void Cell::SetHighlight(bool highlight) {
  m_highlight = highlight;
  HighlightInnerCells();
}

void Cell::SetHighlight(bool highlight, const wxString &color) {
  m_highlight = highlight;
  m_highlightRGBA = 0;
  if (highlight && !color.IsEmpty()) {
    wxColour const parsed(color);
    // A colour wx can't parse, or a fully transparent one (which would draw
    // nothing at all), falls back to the highlight colour.
    if (parsed.IsOk() && parsed.Alpha() != wxALPHA_TRANSPARENT)
      m_highlightRGBA = parsed.GetRGBA();
  }
  HighlightInnerCells();
}

void Cell::HighlightInnerCells() const {
  if (!m_highlight)
    return;
  for (const Cell &inner : OnInner(this))
    for (const Cell &cell : OnList(&inner))
      if (!cell.m_highlight) {
        // The inner cells are this cell's own parts (the break-up cells are
        // even mutable, for being made from const code), so how they are
        // drawn is how this cell is drawn.
        auto &part = const_cast<Cell &>(cell);
        part.m_highlight = true;
        part.m_highlightRGBA = m_highlightRGBA;
        part.HighlightInnerCells();
      }
}

wxColour Cell::GetHighlightColor() const {
  wxColour color;
  if (m_highlight && m_highlightRGBA != 0)
    color.SetRGBA(m_highlightRGBA);
  return color;
}

wxString Cell::GetHighlightColorString() const {
  wxColour const color = GetHighlightColor();
  if (!color.IsOk())
    return {};
  return color.GetAsString(wxC2S_HTML_SYNTAX);
}

wxColour Cell::GetForegroundColor() const {
  wxColour color;
  if (m_highlight)
    color = GetHighlightColor().IsOk() ? GetHighlightColor()
      : m_configuration->GetColor(TS_HIGHLIGHT);
  else
    color = m_configuration->GetColor(GetTextStyle());

  return color;
}

// Set the pen in device context according to the style of the cell.
void Cell::DrawAngleBracketsAround(wxDC *dc, wxDC *antialiassingDC,
                                   Cell *openCell, Cell *closeCell,
                                   const Cell *contents) const {
  const wxCoord height = contents->GetHeightList();
  if (height <= openCell->GetHeight()) {
    openCell->Draw(dc, antialiassingDC);
    closeCell->Draw(dc, antialiassingDC);
    return;
  }
  const wxCoord top = contents->GetCurrentPoint().y - contents->GetCenterList();
  const wxCoord bottom = top + height;
  const wxCoord middle = (top + bottom) / 2;
  SetPen(dc, 1);
  const wxPoint openPoint = openCell->GetCurrentPoint();
  const wxCoord openInset = openCell->GetWidth() / 4;
  const wxPoint opening[3] = {
    {openPoint.x + openCell->GetWidth() - openInset, top},
    {openPoint.x + openInset, middle},
    {openPoint.x + openCell->GetWidth() - openInset, bottom}};
  antialiassingDC->DrawLines(3, opening);
  const wxPoint closePoint = closeCell->GetCurrentPoint();
  const wxCoord closeInset = closeCell->GetWidth() / 4;
  const wxPoint closing[3] = {
    {closePoint.x + closeInset, top},
    {closePoint.x + closeCell->GetWidth() - closeInset, middle},
    {closePoint.x + closeInset, bottom}};
  antialiassingDC->DrawLines(3, closing);
}

void Cell::SetPen(wxDC *dc, double lineWidth) const {
  wxPen pen = *(wxThePenList->FindOrCreatePen(
                                              GetForegroundColor(),
                                              lineWidth * m_configuration->GetDefaultLineWidth(),
                                              wxPENSTYLE_SOLID));
  dc->SetPen(pen);
}

void Cell::SetBrush(wxDC *dc) const {
  wxBrush brush = *(wxTheBrushList->FindOrCreateBrush(GetForegroundColor()));
  dc->SetBrush(brush);
}

const wxString &Cell::GetValue() const { return wxm::emptyString; }

void Cell::SetTextColor(wxDC *dc) {
  wxColour color;
  if (m_highlight) {
    color = GetHighlightColor().IsOk() ? GetHighlightColor()
      : m_configuration->GetColor(TS_HIGHLIGHT);
  } else {
    switch (m_type) {
    case MC_TYPE_PROMPT:
      color = m_configuration->GetColor(TS_OTHER_PROMPT);
      break;
    case MC_TYPE_MAIN_PROMPT:
      color = m_configuration->GetColor(TS_MAIN_PROMPT);
      break;
    case MC_TYPE_ERROR:
      color = wxColour(wxS("red"));
      break;
    case MC_TYPE_WARNING:
      color = m_configuration->GetColor(TS_WARNING);
      break;
    case MC_TYPE_LABEL:
      color = m_configuration->GetColor(TS_LABEL);
      break;
    default:
      color = m_configuration->GetColor(GetTextStyle());
      break;
    }
  }
  dc->SetTextForeground(color);
}

bool Cell::IsMath() const {
  return !(GetTextStyle() == TS_LABEL || GetTextStyle() == TS_USERLABEL ||
           GetTextStyle() == TS_CODE_DEFAULT);
}

#if wxUSE_ACCESSIBILITY

CellAccessible *Cell::GetAccessible() {
  if (!m_accessible)
    m_accessible = std::make_unique<CellAccessible>(this);
  return m_accessible.get();
}

wxAccStatus CellAccessible::GetDescription(int childId, wxString *description) {
  return m_cell->GetDescription(childId, description);
}

wxAccStatus Cell::GetDescription(int childId, wxString *description) const {
  if (!description)
    return wxACC_FAIL;

  if (childId == 0)
    return (*description = _("Math output")), wxACC_OK;

  Cell *childCell = {};
  if (GetChild(childId, &childCell) == wxACC_OK && childCell)
    return childCell->GetDescription(0, description);

  description->clear();
  return wxACC_FAIL;
}

wxAccStatus CellAccessible::GetParent(wxAccessible **parent) {
  if(!parent)
    return wxACC_FAIL;

  Cell *parentCell = nullptr;
  auto rc = m_cell->GetParent(&parentCell);
  if (rc == wxACC_OK) {
    if (!parentCell && m_cell->GetConfiguration()->GetWorkSheet())
      {
        *parent =
          m_cell->GetConfiguration()->GetWorkSheet()->GetAccessible();
        return wxACC_OK;
      }
    if(parentCell)
      {
        *parent = parentCell->GetAccessible();
        return wxACC_OK;
      }
    else
      {
        *parent = nullptr;
        return wxACC_OK;
      }
  }
  return rc;
}

wxAccStatus Cell::GetName(int childId, wxString *name) const {
  if (!name)
    return wxACC_FAIL;

  if (childId != 0) {
    Cell *childCell = nullptr;
    if (GetChild(childId, &childCell) == wxACC_OK && childCell)
      return childCell->GetName(0, name);
    return wxACC_FAIL;
  }

  // Use the text representation as the accessible name - or, if the user
  // configured a screen reader that can speak MathML, the MathML one.
  // The fragment is wrapped into a complete namespaced <math> document (the
  // same shape the clipboard export uses): that is what MathML-aware tools
  // need in order to recognize the string as MathML.
  if (m_configuration->ScreenReaderAnnouncesMathML() && IsMath())
    *name = wxS("<math xmlns=\"http://www.w3.org/1998/Math/MathML\">") +
            ToMathML() + wxS("</math>");
  else
    *name = ToString();
  return name->empty() ? wxACC_NOT_IMPLEMENTED : wxACC_OK;
}

wxAccStatus CellAccessible::GetName(int childId, wxString *name) {
  return m_cell->GetName(childId, name);
}

wxAccStatus Cell::GetState(int childId, long *state) const {
  if (!state)
    return wxACC_FAIL;

  if (childId != 0) {
    Cell *childCell = nullptr;
    if (GetChild(childId, &childCell) == wxACC_OK && childCell)
      return childCell->GetState(0, state);
    return wxACC_FAIL;
  }

  *state = wxACC_STATE_SYSTEM_READONLY;
  return wxACC_OK;
}

wxAccStatus CellAccessible::GetState(int childId, long *state) {
  return m_cell->GetState(childId, state);
}

wxAccStatus Cell::GetParent(Cell **parent) const {
  if (!parent)
    return wxACC_FAIL;

  // GroupCells have m_group pointing to themselves; other cells point to
  // their containing GroupCell. If we are the GroupCell, the parent is the
  // worksheet (represented as nullptr here).
  if (this == GetGroup()) {
    *parent = nullptr;
    return wxACC_OK;
  }

  *parent = GetGroup();
  return wxACC_OK;
}

wxAccStatus CellAccessible::GetValue(int childId, wxString *strValue) {
  return m_cell->GetValue(childId, strValue);
}

wxAccStatus Cell::GetValue(int childId, wxString *strValue) const {
  if (!strValue)
    return wxACC_FAIL;

  Cell *childCell = nullptr;
  if (GetChild(childId, &childCell) == wxACC_OK)
    {
      if (m_configuration->ScreenReaderAnnouncesMathML() && childCell->IsMath())
        *strValue = wxS("<math xmlns=\"http://www.w3.org/1998/Math/MathML\">") +
                    childCell->ToMathML() + wxS("</math>");
      else
        *strValue = childCell->ToString();
      return wxACC_OK;
    }

  strValue->clear();
  return wxACC_FAIL;
}

wxAccStatus CellAccessible::GetChildCount(int *childCount) {
  if (!childCount)
    return wxACC_FAIL;

  int count = 0;
  for ([[maybe_unused]] const Cell &cell : OnInner(m_cell))
    ++count;

  *childCount = count;
  return wxACC_OK;
}

static wxAccStatus ReturnCell(wxAccStatus rc, Cell *cell,
                              wxAccessible **accCell) {
  if (accCell)
    *accCell = cell ? cell->GetAccessible() : nullptr;
  return rc;
}

wxAccStatus CellAccessible::HitTest(const wxPoint &pt, int *childId,
                                    wxAccessible **child) {
  Cell *childCell = nullptr;
  auto rc = m_cell->HitTest(pt, childId, &childCell);
  return ReturnCell(rc, childCell, child);
}

wxAccStatus Cell::HitTest(const wxPoint &pt, int *childId, Cell **child) {
  wxRect rect;
  GetLocation(rect, 0);
  // If this cell doesn't contain the point none of the sub-cells does.
  if (!rect.Contains(pt))
    {
      if(childId)
        *childId = 0;
      if(child)
        *child = nullptr;
      return wxACC_FAIL;
    }

  int id = 0; // Child #0 is this very cell
  for (Cell &cell : OnInner(this)) {
    // GetChildCount(), GetChild(), and this loop all skip null children - thus
    // the child identifiers present the same via the accessibility API.
    // This is facilitated by the inner cell iterators not ever returning a null
    // cell :)
    ++id; // The first valid inner cell will have id #1, and so on.

    cell.GetLocation(rect, 0);
    if (rect.Contains(pt))
      {
        if(childId)
          *childId = id;
        if(child)
          *child = &cell;
        return wxACC_OK;
      }
  }
  if(childId)
    *childId = 0;
  if(child)
    *child = this;
  return wxACC_OK;
}

wxAccStatus CellAccessible::GetChild(int childId, wxAccessible **child) {
  Cell *childCell = nullptr;
  auto rc = m_cell->GetChild(childId, &childCell);
  return ReturnCell(rc, childCell, child);
}

wxAccStatus Cell::GetChild(int childId, Cell **child) const {
  if (!child)
    return wxACC_FAIL;

  if (childId == 0)
    {
      *child = const_cast<Cell *>(this);
      return wxACC_OK;
    }

  if (childId > 0)
    for (Cell &cell : OnInner(this))
      if (--childId == 0)
        {
          *child = &cell;
          return wxACC_OK;
        }

  return wxACC_FAIL;
}

wxAccStatus CellAccessible::GetFocus(int *childId, wxAccessible **child) {
  Cell *childCell = nullptr;
  auto rc = m_cell->GetFocus(childId, &childCell);
  return ReturnCell(rc, childCell, child);
}

wxAccStatus Cell::GetFocus(int *childId, Cell **child) const {
  int id = 0;
  for (Cell &cell : OnInner(this)) {
    ++id;

    int dummy;
    if (cell.GetFocus(&dummy, child) == wxACC_OK)
      {
        if(childId)
          *childId = id;
        if(child)
          *child = &cell;
        return wxACC_OK;
      }
  }

  if (childId)
    *childId = 0;
  if(child)
    *child = nullptr;
  return wxACC_FAIL;
}

wxAccStatus CellAccessible::GetDefaultAction(int childId,
                                             wxString *actionName) {
  return m_cell->GetDefaultAction(childId, actionName);
}

wxAccStatus Cell::GetDefaultAction(int childId, wxString *actionName) const {
  if (!actionName)
    return wxACC_FAIL;

  if (childId == 0)
    {
      actionName->Clear();
      return wxACC_OK;
    }

  Cell *childCell = nullptr;
  if (GetChild(childId, &childCell) == wxACC_OK && childCell)
    return childCell->GetDefaultAction(0, actionName);

  actionName->clear();
  return wxACC_OK;
}

wxAccStatus CellAccessible::GetLocation(wxRect &rect, int elementId) {
  return m_cell->GetLocation(rect, elementId);
}

wxAccStatus Cell::GetLocation(wxRect &rect, int elementId) {
  if (elementId == 0) {
    wxScrolledCanvas *ws = m_configuration->GetWorkSheet();
    if (!ws)
      return wxACC_FAIL;

    // Get cell rectangle in worksheet coordinates
    rect = GetRect();

    // Convert to window coordinates by subtracting scroll position
    int x, y;
    ws->GetViewStart(&x, &y);
    int ppuX, ppuY;
    ws->GetScrollPixelsPerUnit(&ppuX, &ppuY);
    rect.Offset(-x * ppuX, -y * ppuY);

    // Clip to visible region of the worksheet
    wxRect clientRect = ws->GetClientRect();
    rect.Intersect(clientRect);

    if (rect.IsEmpty()) {
      // Cell is completely scrolled out of view
      rect = wxRect(0, 0, 0, 0);
    } else {
      // Convert to screen coordinates
      wxPoint screenPos = ws->ClientToScreen(rect.GetTopLeft());
      rect.SetTopLeft(screenPos);
    }

    return wxACC_OK;
  }

  Cell *childCell = nullptr;
  if (GetChild(elementId, &childCell) == wxACC_OK && childCell)
    return childCell->GetLocation(rect, 0);

  return wxACC_FAIL;
}

wxAccStatus CellAccessible::GetRole(int childId, wxAccRole *role) {
  return m_cell->GetRole(childId, role);
}

wxAccStatus Cell::GetRole(int childId, wxAccRole *role) const {
  if (!role)
    return wxACC_FAIL;

  if (childId == 0)
    return (*role = wxROLE_SYSTEM_STATICTEXT), wxACC_OK;

  Cell *childCell = nullptr;
  if (GetChild(childId, &childCell) == wxACC_OK && childCell)
    return childCell->GetRole(0, role);

  return wxACC_FAIL;
}

#endif

size_t Cell::GetInnerCellCount() const { return 0; }

Cell *Cell::GetInnerCell(size_t) const {
  // This method should never have been called since there are no inner cells
  // in this class.
  wxASSERT_MSG(false, "Invalid use of GetInnerCell with no inner cells");
  return nullptr;
}

std::ostream& operator<<(std::ostream& out, const CellType celltype){
  std::string result;
  switch(celltype){
  case MC_TYPE_DEFAULT: result = "MC_TYPE_DEFAULT"; break;
  case MC_TYPE_MAIN_PROMPT: result = "MC_TYPE_MAIN_PROMPT"; break;
  case MC_TYPE_PROMPT: result = "MC_TYPE_PROMPT"; break;
  case MC_TYPE_LABEL: result = "MC_TYPE_LABEL"; break;
  case   MC_TYPE_INPUT: result = "MC_TYPE_INPUT"; break;
  case MC_TYPE_WARNING: result = "MC_TYPE_WARNING"; break;
  case MC_TYPE_ERROR: result = "MC_TYPE_ERROR"; break;
  case MC_TYPE_TEXT: result = "MC_TYPE_TEXT"; break;
  case MC_TYPE_ASCIIMATHS: result = "MC_TYPE_ASCIIMATHS"; break;
  case MC_TYPE_SUBSECTION: result = "MC_TYPE_SUBSECTION"; break;
  case MC_TYPE_SUBSUBSECTION: result = "MC_TYPE_SUBSUBSECTION"; break;
  case MC_TYPE_HEADING5: result = "MC_TYPE_HEADING5"; break;
  case MC_TYPE_HEADING6: result = "MC_TYPE_HEADING6"; break;
  case MC_TYPE_SECTION: result = "MC_TYPE_SECTION"; break;
  case MC_TYPE_TITLE: result = "MC_TYPE_TITLE"; break;
  case MC_TYPE_IMAGE: result = "MC_TYPE_IMAGE"; break;
  case MC_TYPE_SLIDE: result = "MC_TYPE_SLIDE"; break;
  case MC_TYPE_GROUP: result = "MC_TYPE_GROUP"; break;
  default: result = "!!!Bug: Unknown cell type!!!";
  }
  return out << result;
}

void Cell::GenerateUUID() {
  // rand() was never seeded, so every session drew the same "random" parts.
  static thread_local std::mt19937 generator{std::random_device{}()};
  std::uniform_int_distribution<unsigned int> part(0, 0xFFFF);
  wxLongLong now = wxDateTime::UNow().GetValue();
  RareData().uuid = wxString::Format(wxS("%08lx-%04x-%04x-%04x-%012llx"),
                            static_cast<long>(now.GetLo() & 0xFFFFFFFF),
                            part(generator), part(generator), part(generator),
                            now.GetValue());
}

wxString Cell::GetExtraXMLAttributes() const {
  wxString flags;
  if (!m_rareData)
    return flags;
  if (!m_rareData->uuid.IsEmpty())
    flags += wxS(" uuid=\"") + Cell::XMLescape(m_rareData->uuid) + wxS("\"");
  for (auto const &[name, val] : m_rareData->extraAttributes) {
    flags += wxS(" ") + name + wxS("=\"") + Cell::XMLescape(val) +
             wxS("\"");
  }
  return flags;
}

void Cell::AddExtraAttribute(const wxString &name, const wxString &value) {
  RareData().extraAttributes[name] = value;
}

void Cell::SetUUID(const wxString &uuid) {
  // Clearing the UUID of a cell that has none must not allocate.
  if (uuid.IsEmpty() && !m_rareData)
    return;
  RareData().uuid = uuid;
}

Cell::RareCellData &Cell::RareData() {
  if (!m_rareData)
    m_rareData = std::make_unique<RareCellData>();
  return *m_rareData;
}
