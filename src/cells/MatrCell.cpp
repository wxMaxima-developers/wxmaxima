// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2014-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file defines the class MatrCell

  MatrCell is the Cell type that represents matrices and matrix-like
  elements like the table_form command.
*/

#include "MatrCell.h"
#include "TypstMarkup.h"
#include "CellImpl.h"
#include "MatrixScrollHost.h"
#include "TextCell.h"
#include "TextBreaks.h"

#include <algorithm>
#include <limits>
#include <optional>

MatrCell::MatrCell(GroupCell *group, Configuration *config)
  : Cell(group, config) {
}

MatrCell::MatrCell(GroupCell *group, const MatrCell &cell)
  : MatrCell(group, cell.m_configuration) {
  CopyCommonData(cell);
  m_specialMatrix = cell.m_specialMatrix;
  m_inferenceMatrix = cell.m_inferenceMatrix;
  m_parenType = cell.m_parenType;
  m_oversizedMode = cell.m_oversizedMode;
  m_banding = cell.m_banding;
  m_wrapStrings = cell.m_wrapStrings;
  m_rowNames = cell.m_rowNames;
  m_colNames = cell.m_colNames;
  m_nestedInMatrix = cell.m_nestedInMatrix;
  m_alwaysBanded = cell.m_alwaysBanded;
  m_matWidth = cell.m_matWidth;
  m_matHeight = cell.m_matHeight;
  for (size_t i = 0; i < cell.m_matWidth * cell.m_matHeight; i++)
    if (i < cell.m_cells.size())
      m_cells.emplace_back(cell.m_cells.at(i)->CopyList(group));

  for (size_t i = 0; i < m_matHeight; i++)
    m_dropCenters.emplace_back(-1, -1);

  for (size_t i = 0; i < m_matWidth; i++)
    m_widths.emplace_back(-1);
}

DEFINE_CELL(MatrCell)

void MatrCell::Recalculate(AFontSize const fontsize) const {
  AFontSize const fontsize_entry{MC_MIN_SIZE, fontsize - 2};
  bool changed = false;
  for (const auto &cell : m_cells) {
    if (m_configuration->IsLayoutCancelled()) {
      // The layout deadline fired before we finished measuring the entries, so
      // the m_widths / m_width / m_height computation below never ran. Make
      // sure the guard below can't consider this cell up to date and leave the
      // matrix frozen with stale (or first-pass garbage) column widths once
      // the group is re-laid-out later (GroupCell::RecalculateOutput clears
      // the cancel flag and may drop m_layoutSuppressed): invalidate the size
      // so we are forced to recompute on the next, non-deadline-bound pass.
      m_width.Invalidate();
      return;
    }
    changed |= cell->RecalculateList(fontsize_entry);
  }

  if (changed || NeedsRecalculation(fontsize)) {
    Cell::Recalculate(fontsize);

    // The extent of each column and row, the gaps between them included
    std::vector<wxCoord> colSizes;
    std::vector<wxCoord> rowSizes;
    wxCoord fullWidth = 0;
    wxCoord fullHeight = 0;
    const auto measure = [&]() {
      colSizes.clear();
      m_widths.clear();
      for (size_t i = 0; i < m_matWidth; i++) {
        wxCoord width = 0;
        for (size_t j = 0; j < m_matHeight; j++) {
          if ((m_matWidth * j + i) < m_cells.size())
            width = std::max(width, EntryWidth(j, i));
        }
        m_widths.emplace_back(width);
        colSizes.emplace_back(width + ElementSkip()*2);
      }

      rowSizes.clear();
      m_dropCenters.clear();
      for (size_t i = 0; i < m_matHeight; i++) {
        wxCoord center = 0, drop = 0;
        for (size_t j = 0; j < m_matWidth; j++)
          if (m_matWidth * i + j < m_cells.size()) {
            center = std::max(center, EntryCenter(i, j));
            drop = std::max(drop, EntryDrop(i, j));
          }
        m_dropCenters.emplace_back(drop, center);
        rowSizes.emplace_back(center + drop + ElementSkip()*2);
      }

      fullWidth = 0;
      for (wxCoord size : colSizes)
        fullWidth += size;
      fullHeight = 0;
      for (wxCoord size : rowSizes)
        fullHeight += size;
    };
    // Whatever the last layout wrapped may not need wrapping any more.
    m_wrappedLines.clear();
    measure();
    m_scrollableSize = wxSize(fullWidth, fullHeight);

    // Which way to deal with a matrix too large for the window. Scrolling
    // needs a window to put scrollbars in; where there is none (printing, a
    // context without a worksheet) the matrix is elided instead, since paper
    // can't scroll. (The graphical exporters switch all this off; see
    // OutCommon.)
    // A matrix wx_matrix() gave a mode of its own uses that one, unless the
    // configuration says it mustn't (the graphical exporters).
    Configuration::OversizedMatrices mode =
      m_configuration->OversizedMatricesFor(GetOversizedMode());
    MatrixScrollHost *const host = m_configuration->GetMatrixScrollHost();
    // The page view shows a matrix the way it will be printed, and paper
    // can't scroll either.
    if ((mode == Configuration::OversizedMatrices::scroll) &&
        ((host == nullptr) || m_configuration->PaperLayout()))
      mode = Configuration::OversizedMatrices::elide;
    // Only the outermost matrix scrolls. A viewport inside a viewport would
    // mean two sets of scrollbars for one thing -- and the inner ones, being
    // real windows, couldn't even be clipped to the outer viewport. Shown in
    // full instead, a nested matrix simply makes the outer one wider, and
    // that one scrolls over all of it.
    if ((mode == Configuration::OversizedMatrices::scroll) && m_nestedInMatrix)
      mode = Configuration::OversizedMatrices::showInFull;

    // How much room there is. The canvas size is part of the configuration,
    // and changing it forces a recalculation (see
    // Configuration::SetCanvasSize()), so this is redone whenever the window
    // or the printed page changes size. A context that never set a canvas
    // size gets the whole matrix, rather than one cut down to nothing.
    // In the page view the height that counts is a page's, as on paper.
    const wxSize canvas = m_configuration->GetLayoutCanvasSize();
    // What Cell::BreakLines_List() lets a line of maths use, less the label
    // column that usually sits to the left of the matrix.
    const wxCoord widthBudget = std::max(
      static_cast<wxCoord>(canvas.x - m_configuration->GetIndent() -
                           Scale_Px(m_configuration->GetLabelWidth()) -
                           Scale_Px(15)),
      Scale_Px(150));
    // A matrix taller than most of the window can never be seen whole
    // without scrolling past it, which is where the 80% comes from.
    const wxCoord heightBudget =
      std::max(static_cast<wxCoord>(canvas.y * 8 / 10), Scale_Px(100));

    m_colElision = {};
    m_rowElision = {};
    m_hasHorizontalScrollbar = false;
    m_hasVerticalScrollbar = false;
    m_scrollbarThickness = 0;
    m_paperBlocks.clear();
    m_paperCaptions.clear();
    m_paperScale = 1;

    // On paper a matrix shown in full has to fit the page somehow: an elided
    // one does already, and a scrolling one is elided there (see above).
    // Too wide, it is shrunk to the width of the page, but not below
    // MinPaperScale: smaller print is unreadable. If that isn't enough, its
    // columns are split into blocks that each fit, printed one below the
    // other. Too tall, it is continued on the next page, between two rows
    // (PageBreakCandidates()).
    //
    // On paper the matrix must really fit, or it would be cut off at the
    // edge of the page. Cell::BreakLines_List() lets a line use the width of
    // the page less a margin; the matrix shares it with its label, or, on a
    // line of its own, with the indentation of maths, which is the label
    // column. A label wider than its column moves the matrix to such a line.
    // Until 2026-12 the line breaker counted the label column twice, and so
    // did this.
    const wxCoord paperWidthBudget = std::max(
      static_cast<wxCoord>(canvas.x - m_configuration->GetIndent() - Scale_Px(5) -
                           (Scale_Px(m_configuration->GetLabelWidth()) +
                            2 * MC_TEXT_PADDING) -
                           Scale_Px(5)),
      Scale_Px(150));
    // A matrix too wide for the room it has first tries to fit by wrapping
    // its long strings (see "Long strings are wrapped first" in MatrCell.h),
    // before anything is left out, scrolled, shrunk or split. On paper the
    // room is the page's. A nested matrix leaves that to its outer one.
    {
      const bool paperRoom = m_configuration->PaperLayout() &&
        (mode == Configuration::OversizedMatrices::showInFull);
      wxCoord wrapBudget = paperRoom ? paperWidthBudget : widthBudget;
      // Wrapping makes the matrix taller. Should that give it a vertical
      // scrollbar, the scrollbar takes room from the columns: leave room for
      // it, rather than end up with a horizontal scrollbar for a few pixels.
      if (mode == Configuration::OversizedMatrices::scroll)
        wrapBudget -= host->ScrollbarThickness();
      if ((canvas.x > 0) && (fullWidth > wrapBudget) &&
          WrapStrings(wrapBudget, fontsize_entry)) {
        measure();
        m_scrollableSize = wxSize(fullWidth, fullHeight);
      }
    }
    // The page view lays a matrix out as it will be printed, too.
    const bool onPaper = m_configuration->PaperLayout() &&
      (mode == Configuration::OversizedMatrices::showInFull) &&
      !m_nestedInMatrix && (canvas.x > 0) && (canvas.y > 0) && (m_matWidth > 0) &&
      (m_matHeight > 0) && (m_cells.size() >= m_matWidth * m_matHeight);
    bool splitColumns = false;
    if (onPaper && (fullWidth > paperWidthBudget)) {
      const AFontSize minimum(MC_MIN_SIZE, fontsize_entry * MinPaperScale);
      AFontSize tried = fontsize_entry;
      // The gaps between the entries don't shrink with the font, so a font
      // made smaller by the factor the matrix is too wide still leaves it a
      // bit too wide: approach the size that fits from above.
      // Wrapping strings makes a matrix fit, if it can: what is left to
      // shrink is a matrix that couldn't be wrapped.
      m_wrappedLines.clear();
      for (int attempt = 0; (attempt < 16) && (fullWidth > paperWidthBudget); attempt++) {
        AFontSize next(minimum, tried * (static_cast<double>(paperWidthBudget) / fullWidth));
        // A matrix a pixel too wide asks for a font so little smaller that
        // it rounds to the size already tried: try the next smaller one.
        if (!(next < tried))
          next = AFontSize(minimum, tried - 0.05);
        if (!(next < tried))
          break;
        tried = next;
        for (const auto &cell : m_cells)
          cell->RecalculateList(tried);
        measure();
      }
      if (fullWidth <= paperWidthBudget)
        m_paperScale = tried.Get() / fontsize_entry.Get();
      else {
        // Shrinking isn't enough: split it, at full size.
        for (const auto &cell : m_cells)
          cell->RecalculateList(fontsize_entry);
        measure();
        splitColumns = true;
      }
      m_scrollableSize = wxSize(fullWidth, fullHeight);
    }
    if (onPaper && (splitColumns || (fullHeight > canvas.y))) {
      // Which columns go into which block: as many as fit, at least one.
      std::vector<std::pair<size_t, size_t>> ranges;
      if (splitColumns) {
        size_t first = 0;
        wxCoord used = 0;
        for (size_t i = 0; i < m_matWidth; i++) {
          if ((i > first) && (used + colSizes.at(i) > paperWidthBudget)) {
            ranges.emplace_back(first, i);
            first = i;
            used = 0;
          }
          used += colSizes.at(i);
        }
        ranges.emplace_back(first, m_matWidth);
      } else
        ranges.emplace_back(0, m_matWidth);

      wxCoord y = 0;
      wxCoord width = 0;
      for (const auto &[first, end] : ranges) {
        PaperBlock block;
        block.firstCol = first;
        block.endCol = end;
        block.top = y;
        if (splitColumns) {
          // Spreadsheets label their column blocks the same way.
          const wxString caption = (end - first == 1) ?
            wxString::Format(_("Column %lu"), static_cast<unsigned long>(first + 1)) :
            wxString::Format(_("Columns %lu to %lu"),
                             static_cast<unsigned long>(first + 1),
                             static_cast<unsigned long>(end));
          auto cell = std::make_unique<TextCell>(m_group.get(), m_configuration,
                                                 caption, TS_TEXT);
          cell->RecalculateList(fontsize_entry);
          block.captionHeight = cell->GetHeight() + ElementSkip();
          m_paperCaptions.emplace_back(std::move(cell));
        }
        block.width = Scale_Px(14);
        wxCoord blockWidth = 0;
        for (size_t i = first; i < end; i++)
          blockWidth += colSizes.at(i);
        block.width = std::max(block.width, blockWidth);
        width = std::max(width, block.width);
        y += block.captionHeight + fullHeight + PaperBlockGap();
        m_paperBlocks.push_back(block);
      }
      m_contentSize = wxSize(width, fullHeight);
      m_width = width;
      m_height = y - PaperBlockGap();
      // Lined up with its label by its first row, which is on the first page,
      // rather than by its middle, which can be several pages further down.
      m_center = m_paperBlocks.front().captionHeight + ElementSkip() +
        m_dropCenters.front().center;
      return;
    }
    if (mode == Configuration::OversizedMatrices::elide) {
      if (canvas.x > 0)
        m_colElision = ChooseElision(colSizes, DotsGap(), widthBudget);
      if (canvas.y > 0)
        m_rowElision = ChooseElision(rowSizes, DotsGap(), heightBudget);

      // Hiding stuff might have change The extent of each column and row
      if(m_rowElision.Active())
        {
          colSizes.clear();
          m_widths.clear();
          for (size_t i = 0; i < m_matWidth; i++) {
            wxCoord width = 0;
            for (size_t j = 0; j < m_matHeight; j++) {
              if (((m_matWidth * j + i) < m_cells.size()) && (!m_rowElision.Hides(j)))
                width = std::max(width, EntryWidth(j, i));
            }
            m_widths.emplace_back(width);
            colSizes.emplace_back(width + ElementSkip()*2);
          }
        }

      if(m_colElision.Active())
        {
          rowSizes.clear();
          m_dropCenters.clear();
          for (size_t i = 0; i < m_matHeight; i++) {
            wxCoord center = 0, drop = 0;
            for (size_t j = 0; j < m_matWidth; j++)
              if ((m_matWidth * i + j < m_cells.size()) && (!m_colElision.Hides(j))) {
                center = std::max(center, EntryCenter(i, j));
                drop = std::max(drop, EntryDrop(i, j));
              }
            m_dropCenters.emplace_back(drop, center);
            rowSizes.emplace_back(center + drop + ElementSkip()*2);
          }
        }
    } else if (mode == Configuration::OversizedMatrices::scroll) {
      const wxCoord thickness = host->ScrollbarThickness();
      // A vertical scrollbar takes room from the columns, so it can make a
      // horizontal one necessary. Not the other way round: the height budget
      // is for the viewport alone.
      m_hasVerticalScrollbar = (canvas.y > 0) && (fullHeight > heightBudget);
      m_hasHorizontalScrollbar =
        (canvas.x > 0) &&
        (fullWidth > widthBudget - (m_hasVerticalScrollbar ? thickness : 0));
      if (IsScrolling())
        m_scrollbarThickness = thickness;
    }

    // The box between the brackets
    wxCoord contentWidth = m_colElision.Active() ? DotsGap() : 0;
    for (size_t i = 0; i < colSizes.size(); i++)
      if (!m_colElision.Hides(i))
        contentWidth += colSizes.at(i);
    if (m_hasHorizontalScrollbar)
      contentWidth = widthBudget - (m_hasVerticalScrollbar ? m_scrollbarThickness : 0);
    if (contentWidth < Scale_Px(14))
      contentWidth = Scale_Px(14);

    wxCoord contentHeight = m_rowElision.Active() ? DotsGap() : 0;
    for (size_t i = 0; i < rowSizes.size(); i++)
      if (!m_rowElision.Hides(i))
        contentHeight += rowSizes.at(i);
    if (m_hasVerticalScrollbar)
      contentHeight = heightBudget;
    if (contentHeight == 0)
      contentHeight = fontsize + ElementSkip()*2;

    m_contentSize = wxSize(contentWidth, contentHeight);
    // Keep the scroll position the reader chose across a relayout, as far as
    // the new size allows it.
    ClampScrollPosition();

    // The scrollbars sit to the right of and below the box, outside the
    // brackets. The centre line stays that of the box, so the matrix still
    // lines up with its label; a horizontal scrollbar just adds to the drop.
    m_width = contentWidth + (m_hasVerticalScrollbar ? m_scrollbarThickness : 0);
    m_height = contentHeight + (m_hasHorizontalScrollbar ? m_scrollbarThickness : 0);
    m_center = contentHeight / 2;
  }
}

const TextCell *MatrCell::WrappableString(const Cell *entry) {
  if (!entry || entry->GetNext() || (entry->GetTextStyle() != TS_STRING))
    return nullptr;
  return dynamic_cast<const TextCell *>(entry);
}

std::vector<wxCoord>
MatrCell::DistributeColumnWidths(const std::vector<wxCoord> &narrowest,
                                 const std::vector<wxCoord> &widest,
                                 wxCoord available) {
  if (narrowest.size() != widest.size())
    return {};
  long long sumNarrowest = 0, sumWidest = 0;
  for (size_t i = 0; i < widest.size(); i++) {
    sumNarrowest += narrowest.at(i);
    sumWidest += std::max(widest.at(i), narrowest.at(i));
  }
  if (sumWidest <= available)
    return widest;
  if (sumNarrowest > available)
    return {};
  // Every column gets its narrowest width; what is left over goes to the
  // columns in proportion to how much more each would like. Rounded down,
  // so the columns never add up to more than there is.
  const long long spare = available - sumNarrowest;
  const long long wanted = sumWidest - sumNarrowest;
  std::vector<wxCoord> widths;
  widths.reserve(widest.size());
  for (size_t i = 0; i < widest.size(); i++) {
    const long long more = std::max(widest.at(i), narrowest.at(i)) - narrowest.at(i);
    widths.push_back(narrowest.at(i) + static_cast<wxCoord>(more * spare / wanted));
  }
  return widths;
}

bool MatrCell::WrapStrings(wxCoord budget, AFontSize fontsize) const {
  m_wrappedLines.clear();
  if (!m_wrapStrings || m_nestedInMatrix || (m_matWidth == 0) ||
      (m_matHeight == 0) || (m_cells.size() < m_matWidth * m_matHeight))
    return false;

  // A line never ends in the space it may be broken after.
  // Trim() returns a reference, so returning its result would copy: the
  // trimmed parameter itself is returned, which moves.
  const auto trimmed = [](wxString text) -> wxString {
    text.Trim(true);
    return text;
  };

  // The pieces each string may be broken into lines between, and each
  // column's narrowest and widest width.
  std::vector<std::vector<wxString>> pieces(m_cells.size());
  std::vector<wxCoord> narrowest(m_matWidth, 0), widest(m_matWidth, 0);
  bool breakable = false;
  for (size_t row = 0; row < m_matHeight; row++)
    for (size_t col = 0; col < m_matWidth; col++) {
      const Cell *entry = GetInnerCell(static_cast<int>(row), static_cast<int>(col));
      const wxCoord width = entry->SumOfWidths();
      wxCoord least = width;
      if (const TextCell *text = WrappableString(entry)) {
        auto split = wxm::SplitAtTextBreaks(text->GetDisplayedString());
        if (split.size() > 1) {
          least = 0;
          for (const auto &piece : split)
            least = std::max(least, text->WidthOfText(trimmed(piece)));
          pieces.at(row * m_matWidth + col) = std::move(split);
          breakable = true;
        }
      }
      widest.at(col) = std::max(widest.at(col), width);
      narrowest.at(col) = std::max(narrowest.at(col), least);
    }
  if (!breakable)
    return false;

  const auto widths = DistributeColumnWidths(
    narrowest, widest,
    budget - static_cast<wxCoord>(m_matWidth) * 2 * ElementSkip());
  // Even wrapped as narrow as can be it doesn't fit: leave it to eliding,
  // scrolling or splitting, which keep the strings readable at least.
  if (widths.empty())
    return false;

  m_wrappedLines.resize(m_cells.size());
  bool wrapped = false;
  for (size_t index = 0; index < pieces.size(); index++) {
    if (pieces.at(index).empty())
      continue;
    const auto *text = static_cast<const TextCell *>(m_cells.at(index).get());
    const wxCoord width = widths.at(index % m_matWidth);
    if (text->GetWidth() <= width)
      continue;
    // As many pieces on each line as fit, each line measured as the one
    // piece of text it is drawn as (layout skill, invariant 6). Each piece
    // fits on a line of its own, as the column is at least as wide as the
    // widest of them.
    std::vector<wxString> lines;
    wxString line;
    for (const auto &piece : pieces.at(index)) {
      if (!line.empty() && (text->WidthOfText(trimmed(line + piece)) > width)) {
        lines.push_back(trimmed(line));
        line.clear();
      }
      line += piece;
    }
    if (!line.empty())
      lines.push_back(trimmed(std::move(line)));
    if (lines.size() < 2)
      continue;
    auto &cells = m_wrappedLines.at(index);
    for (const auto &lineText : lines) {
      auto cell = std::make_unique<TextCell>(m_group.get(), m_configuration,
                                             lineText, text->GetTextStyle());
      cell->ShowVerbatim();
      cell->SetHighlight(text->GetHighlight(), text->GetHighlightColorString());
      cell->RecalculateList(fontsize);
      cells.emplace_back(std::move(cell));
    }
    wrapped = true;
  }
  if (!wrapped)
    m_wrappedLines.clear();
  return wrapped;
}

const std::vector<std::unique_ptr<Cell>> *MatrCell::WrappedLines(size_t row,
                                                                 size_t col) const {
  const size_t index = row * m_matWidth + col;
  if ((col >= m_matWidth) || (index >= m_wrappedLines.size()) ||
      m_wrappedLines.at(index).empty())
    return nullptr;
  return &m_wrappedLines.at(index);
}

size_t MatrCell::WrappedLineCount(size_t row, size_t col) const {
  const auto *lines = WrappedLines(row, col);
  return lines ? lines->size() : 0;
}

wxString MatrCell::WrappedLine(size_t row, size_t col, size_t line) const {
  const auto *lines = WrappedLines(row, col);
  if (!lines || (line >= lines->size()))
    return {};
  return lines->at(line)->GetDisplayedString();
}

wxCoord MatrCell::EntryWidth(size_t row, size_t col) const {
  if (const auto *lines = WrappedLines(row, col)) {
    wxCoord width = 0;
    for (const auto &line : *lines)
      width = std::max(width, line->GetWidth());
    return width;
  }
  return GetInnerCell(static_cast<int>(row), static_cast<int>(col))->SumOfWidths();
}

wxCoord MatrCell::EntryCenter(size_t row, size_t col) const {
  if (const auto *lines = WrappedLines(row, col))
    return lines->front()->GetCenter();
  return GetInnerCell(static_cast<int>(row), static_cast<int>(col))->GetCenterList();
}

wxCoord MatrCell::EntryDrop(size_t row, size_t col) const {
  if (const auto *lines = WrappedLines(row, col)) {
    wxCoord drop = lines->front()->GetDrop();
    for (size_t k = 1; k < lines->size(); k++)
      drop += lines->at(k)->GetHeight();
    return drop;
  }
  return GetInnerCell(static_cast<int>(row), static_cast<int>(col))->GetMaxDrop();
}

wxCoord MatrCell::EntryIndent(size_t row, size_t col) const {
  // Wrapped strings start at the left edge of their column: centred, every
  // one of them would start somewhere else, as each is as wide as its own
  // longest line.
  if (WrappedLines(row, col))
    return 0;
  return (m_widths.at(col) - EntryWidth(row, col)) / 2;
}

void MatrCell::PlaceEntry(size_t row, size_t col, wxPoint point) const {
  // The entry itself is placed even if it is wrapped: EntrySlotRect() and
  // whatever else asks where an entry is find it at its first line.
  GetInnerCell(static_cast<int>(row), static_cast<int>(col))->SetCurrentPointList(point);
  if (const auto *lines = WrappedLines(row, col)) {
    // One line below the other, all starting at the same left edge: wrapped
    // text reads best ragged right.
    const Cell *previous = nullptr;
    for (const auto &line : *lines) {
      if (previous)
        point.y += previous->GetDrop() + line->GetCenter();
      line->SetCurrentPoint(point);
      previous = line.get();
    }
  }
}

void MatrCell::DrawEntry(size_t row, size_t col, wxDC *dc,
                         wxDC *antialiassingDC) const {
  if (const auto *lines = WrappedLines(row, col)) {
    for (const auto &line : *lines)
      line->Draw(dc, antialiassingDC);
    return;
  }
  GetInnerCell(static_cast<int>(row), static_cast<int>(col))->DrawList(dc, antialiassingDC);
}

void MatrCell::ClampScrollPosition() const {
  const wxCoord maxX = std::max(0, m_scrollableSize.x - m_contentSize.x);
  const wxCoord maxY = std::max(0, m_scrollableSize.y - m_contentSize.y);
  m_scroll.x = m_hasHorizontalScrollbar ? std::clamp(m_scroll.x, 0, maxX) : 0;
  m_scroll.y = m_hasVerticalScrollbar ? std::clamp(m_scroll.y, 0, maxY) : 0;
}

bool MatrCell::ScrollTo(wxPoint position) {
  const wxPoint old = m_scroll;
  m_scroll = position;
  ClampScrollPosition();
  if (m_scroll == old)
    return false;
  // Nothing about the layout changes but where the entries sit, so reposition
  // just them rather than asking for a recalculation.
  if (m_currentPoint != wxPoint(-1, -1))
    SetCurrentPoint(m_currentPoint);
  return true;
}

// Moves one axis of a viewport by as little as possible so that it covers the
// range [first, first + size); if that can't fit, the start of it is shown.
static wxCoord ScrollDeltaToShow(wxCoord viewFirst, wxCoord viewSize,
                                 wxCoord first, wxCoord size) {
  if ((first < viewFirst) || (size > viewSize))
    return first - viewFirst;
  if (first + size > viewFirst + viewSize)
    return (first + size) - (viewFirst + viewSize);
  return 0;
}

bool MatrCell::ScrollEntryIntoView(size_t row, size_t col) {
  if (!IsScrolling() || (row >= m_matHeight) || (col >= m_matWidth) ||
      ((row * m_matWidth + col) >= m_cells.size()) ||
      (m_currentPoint == wxPoint(-1, -1)))
    return false;
  const wxRect view = ViewportRect();
  const wxRect slot = EntrySlotRect(row, col);
  // The slot includes half the gap around the entry, so an entry next to the
  // viewport's edge doesn't end up flush against it. At the matrix's own
  // edges that half gap lies outside the scroll range, and ScrollTo()'s
  // clamping takes care of that.
  const wxPoint delta(ScrollDeltaToShow(view.x, view.width, slot.x, slot.width),
                      ScrollDeltaToShow(view.y, view.height, slot.y, slot.height));
  if (delta == wxPoint(0, 0))
    return false;
  return ScrollTo(m_scroll + delta);
}

wxRect MatrCell::ViewportRect() const {
  // Inside the brackets' margins, which is where the entries of a matrix
  // that isn't scrolled begin and end, too.
  return wxRect(m_currentPoint.x + ElementSkip(),
                m_currentPoint.y - m_center + ElementSkip(),
                m_contentSize.x - 2 * ElementSkip(),
                m_contentSize.y - 2 * ElementSkip());
}

wxRect MatrCell::HorizontalScrollbarRect() const {
  if (!m_hasHorizontalScrollbar)
    return {};
  return wxRect(m_currentPoint.x, m_currentPoint.y - m_center + m_contentSize.y,
                m_contentSize.x, m_scrollbarThickness);
}

wxRect MatrCell::VerticalScrollbarRect() const {
  if (!m_hasVerticalScrollbar)
    return {};
  return wxRect(m_currentPoint.x + m_contentSize.x, m_currentPoint.y - m_center,
                m_scrollbarThickness, m_contentSize.y);
}

bool MatrCell::IsEntryShown(size_t row, size_t col) const {
  if (IsElided(row, col))
    return false;
  if ((row * m_matWidth + col) >= m_cells.size())
    return false;
  if (!IsScrolling())
    return true;
  return GetInnerCell(static_cast<int>(row), static_cast<int>(col))
    ->GetRect(true).Intersects(ViewportRect());
}

MatrCell::Elision MatrCell::ChooseElision(const std::vector<wxCoord> &sizes,
                                          wxCoord gapSize, wxCoord budget) {
  const size_t n = sizes.size();
  // With fewer than three there is nothing between the first and the last to
  // leave out.
  if (n < 3)
    return {};
  wxCoord total = 0;
  for (wxCoord size : sizes)
    total += size;
  if (total <= budget)
    return {};

  // Not even the first and the last are guaranteed a place: if one of them
  // alone is too wide for the window, everything but the dots is left out
  // (GH #2438). So nothing is counted as used yet but the gap for the dots.
  size_t left = 0, right = 0;
  wxCoord used = gapSize;
  // Alternate between the two ends, so what is left out is the middle
  // and both edges of the matrix stay in view, stopping at the first one that
  // doesn't fit so neither end gets far ahead of the other.
  bool fromLeft = true;
  while (left + right < n) {
    const size_t next = fromLeft ? left : n - 1 - right;
    if (used + sizes.at(next) > budget)
      break;
    used += sizes.at(next);
    if (fromLeft)
      left++;
    else
      right++;
    fromLeft = !fromLeft;
  }
  if (left + right >= n)
    return {};
  Elision elision;
  elision.first = left;
  elision.count = n - left - right;
  return elision;
}

wxCoord MatrCell::DotPitch() const {
  // Roughly the spacing of TeX's \cdots, measured in the entries' font size.
  const double em = Scale_Px(AFontSize{MC_MIN_SIZE, m_fontSize - 2}).Get();
  return std::max(Scale_Px(4), static_cast<wxCoord>(.8 * em + 0.5));
}

wxCoord MatrCell::DotRadius() const {
  const double em = Scale_Px(AFontSize{MC_MIN_SIZE, m_fontSize - 2}).Get();
  return std::max(static_cast<wxCoord>(1), static_cast<wxCoord>(0.07 * em + 0.5));
}

void MatrCell::DrawDots(wxDC *dc, wxPoint start, wxPoint step) const {
  const wxCoord radius = DotRadius();
  for (int dot = 0; dot < 3; dot++)
    dc->DrawCircle(start + wxPoint(dot * step.x, dot * step.y), radius);
}

void MatrCell::DrawElisionMarks(wxDC *dc) const {
  SetPen(dc, 0);
  SetBrush(dc);
  const wxCoord pitch = DotPitch();

  // Walk the columns and rows the way SetCurrentPoint() does, noting where
  // the gap for the dots begins and the middle of every column and row that
  // is shown.
  wxCoord gapX = 0;
  std::vector<wxCoord> colMiddles;
  wxCoord x = m_currentPoint.x + ElementSkip();
  for (size_t i = 0; i < m_matWidth; i++) {
    if (m_colElision.Active() && (i == m_colElision.first)) {
      gapX = x;
      x += DotsGap();
    }
    if (m_colElision.Hides(i))
      continue;
    colMiddles.emplace_back(x + m_widths.at(i) / 2);
    x += m_widths.at(i) + ElementSkip()*2;
  }
  wxCoord gapY = 0;
  std::vector<wxCoord> rowMiddles;
  wxCoord y = m_currentPoint.y - m_center + ElementSkip();
  for (size_t j = 0; j < m_matHeight; j++) {
    if (m_rowElision.Active() && (j == m_rowElision.first)) {
      gapY = y;
      y += DotsGap();
    }
    if (m_rowElision.Hides(j))
      continue;
    rowMiddles.emplace_back(y + m_dropCenters.at(j).center);
    y += m_dropCenters.at(j).Sum() + ElementSkip()*2;
  }

  // ⋯ in every row that is shown, at the height the row's entries are
  // centred on; ⋮ in every column that is shown; ⋱ where the two gaps cross.
  if (m_colElision.Active())
    for (wxCoord middle : rowMiddles)
      DrawDots(dc, {gapX + (DotsSkip() - ElementSkip()), middle}, {pitch, 0});
  if (m_rowElision.Active())
    for (wxCoord middle : colMiddles)
      DrawDots(dc, {middle, gapY + (DotsSkip() - ElementSkip())}, {0, pitch});
  if (m_colElision.Active() && m_rowElision.Active())
    DrawDots(dc, {gapX + (DotsSkip() - ElementSkip()), gapY + (DotsSkip() - ElementSkip())}, {pitch, pitch});
}

void MatrCell::DrawBands(wxDC *dc) const {
  // Faint enough to read as shading, not as a colour: roughly 5% of the text
  // colour over whatever lies beneath, 10% where a row and a column cross.
  const wxColour text = GetForegroundColor();
  const wxColour tint(text.Red(), text.Green(), text.Blue(), 14);
  const wxBrush oldBrush = dc->GetBrush();
  const wxPen oldPen = dc->GetPen();
  dc->SetPen(*wxTRANSPARENT_PEN);
  dc->SetBrush(wxBrush(tint));

  // The bands fill the box between the brackets, not the brackets' margins.
  const wxRect inside = ViewportRect();

  // Each row's band runs from halfway through the gap above it to halfway
  // through the gap below, so neighbouring bands meet without a seam. Same
  // walk as SetCurrentPoint(), including the scroll offset and the gap left
  // for the dots of an elided matrix.
  wxCoord y = m_currentPoint.y - m_center - m_scroll.y;
  for (size_t j = 0; j < m_matHeight; j++) {
    if (m_rowElision.Active() && (j == m_rowElision.first))
      y += DotsGap();
    if (m_rowElision.Hides(j))
      continue;
    const wxCoord size = m_dropCenters.at(j).Sum() + ElementSkip()*2;
    if (j % 2 == 1) {
      const wxRect band =
        wxRect(inside.x, y, inside.width, size).Intersect(inside);
      if (!band.IsEmpty())
        dc->DrawRectangle(band);
    }
    y += size;
  }

  wxCoord x = m_currentPoint.x - m_scroll.x;
  for (size_t i = 0; i < m_matWidth; i++) {
    if (m_colElision.Active() && (i == m_colElision.first))
      x += DotsGap();
    if (m_colElision.Hides(i))
      continue;
    const wxCoord size = m_widths.at(i) + ElementSkip()*2;
    if (i % 2 == 1) {
      const wxRect band =
        wxRect(x, inside.y, size, inside.height).Intersect(inside);
      if (!band.IsEmpty())
        dc->DrawRectangle(band);
    }
    x += size;
  }

  dc->SetBrush(oldBrush);
  dc->SetPen(oldPen);
}

void MatrCell::SetCurrentPoint(wxPoint point) const {
  Cell::SetCurrentPoint(point);
  if (!m_paperBlocks.empty()) {
    // Laid out for paper: the blocks of columns one below the other, each
    // headed by its caption, if it has one.
    const wxCoord top = point.y - m_center;
    for (size_t k = 0; k < m_paperBlocks.size(); k++) {
      const PaperBlock &block = m_paperBlocks.at(k);
      if (k < m_paperCaptions.size()) {
        const Cell *caption = m_paperCaptions.at(k).get();
        caption->SetCurrentPoint(wxPoint(point.x + ElementSkip(),
                                         top + block.top + caption->GetCenter()));
      }
      wxPoint mp(point.x + ElementSkip(), 0);
      for (size_t i = block.firstCol; i < block.endCol; i++) {
        mp.y = top + block.top + block.captionHeight + ElementSkip();
        for (size_t j = 0; j < m_matHeight; j++) {
          mp.y += m_dropCenters.at(j).center;
          wxPoint mp1(mp);
          mp1.x = mp.x + EntryIndent(j, i);
          PlaceEntry(j, i, mp1);
          mp.y += (m_dropCenters.at(j).drop + ElementSkip()*2);
        }
        mp.x += (m_widths.at(i) + ElementSkip()*2);
      }
    }
    return;
  }
  // The entries that are left out are not positioned at all. They keep
  // whatever position they had before, which is why GetToolTip() and
  // GetInnerCellsInRect() skip them rather than trust it.
  // A scrolling matrix positions every entry, including those scrolled out
  // of the viewport: Draw() clips them, and IsEntryShown() keeps them out of
  // hit-testing.
  wxPoint mp;
  mp.x = point.x + ElementSkip() - m_scroll.x;
  for (size_t i = 0; i < m_matWidth; i++) {
    if (m_colElision.Active() && (i == m_colElision.first))
      mp.x += DotsGap();
    if (m_colElision.Hides(i))
      continue;
    mp.y = point.y - m_center + ElementSkip() - m_scroll.y;
    for (size_t j = 0; j < m_matHeight; j++) {
      if (m_rowElision.Active() && (j == m_rowElision.first))
        mp.y += DotsGap();
      if (m_rowElision.Hides(j))
        continue;
      if ((j * m_matWidth + i) < m_cells.size()) {
        mp.y += m_dropCenters.at(j).center;
        wxPoint mp1(mp);
        mp1.x = mp.x + EntryIndent(j, i);
        PlaceEntry(j, i, mp1);
        mp.y += (m_dropCenters.at(j).drop + ElementSkip()*2);
      }
    }
    mp.x += (m_widths.at(i) + ElementSkip()*2);
  }
}

std::vector<wxCoord> MatrCell::PageBreakCandidates() const {
  std::vector<wxCoord> candidates;
  if (m_paperBlocks.empty() || (m_currentPoint == wxPoint(-1, -1)))
    return candidates;
  const wxCoord top = m_currentPoint.y - m_center;
  for (size_t k = 0; k < m_paperBlocks.size(); k++) {
    const PaperBlock &block = m_paperBlocks.at(k);
    // Before a block's heading, which so stays with the block's first row ...
    if (k > 0)
      candidates.push_back(top + block.top);
    // ... and halfway between two rows, where one row's slot ends and the
    // next one's begins (see SetCurrentPoint()).
    wxCoord y = top + block.top + block.captionHeight;
    for (size_t j = 0; j < m_matHeight; j++) {
      if (j > 0)
        candidates.push_back(y);
      y += m_dropCenters.at(j).Sum() + ElementSkip()*2;
    }
  }
  return candidates;
}

bool MatrCell::EntryAt(const wxPoint point, size_t &row, size_t &col) const {
  if (!ViewportRect().Contains(point))
    return false;
  // The same walk as DrawBands(), which is what shows the user where one row
  // or column ends and the next begins.

  bool rowFound = false;
  wxCoord y = m_currentPoint.y - m_center - m_scroll.y;
  for (size_t j = 0; (j < m_matHeight) && !rowFound; j++) {
    if (m_rowElision.Active() && (j == m_rowElision.first)) {
      // On the dots: no row at all.
      if (point.y < y + DotsGap())
        return false;
      y += DotsGap();
    }
    if (m_rowElision.Hides(j))
      continue;
    y += m_dropCenters.at(j).Sum() + ElementSkip()*2;
    if (point.y < y) {
      row = j;
      rowFound = true;
    }
  }

  bool colFound = false;
  wxCoord x = m_currentPoint.x - m_scroll.x;
  for (size_t i = 0; (i < m_matWidth) && !colFound; i++) {
    if (m_colElision.Active() && (i == m_colElision.first)) {
      if (point.x < x + DotsGap())
        return false;
      x += DotsGap();
    }
    if (m_colElision.Hides(i))
      continue;
    x += m_widths.at(i) + ElementSkip()*2;
    if (point.x < x) {
      col = i;
      colFound = true;
    }
  }

  return rowFound && colFound && ((row * m_matWidth + col) < m_cells.size());
}

const wxString MatrCell::GetToolTip(const wxPoint point) const {
  if (!ContainsPoint(point))
    return wxm::emptyString;

  // Which entry the mouse is over, as Maxima would index it (M[2,3]), so a
  // row or a column can be told apart in a big matrix without counting.
  // Only the outermost matrix says so: in a matrix of matrices that is the
  // position that is hard to see, and two positions stacked on top of each
  // other would leave it unclear which one belongs to which matrix.
  wxString position;
  size_t row = 0, col = 0;
  if (!IsNestedInMatrix() && EntryAt(point, row, col))
    position = wxString::Format(_("Row %lu, column %lu"),
                                static_cast<unsigned long>(row + 1),
                                static_cast<unsigned long>(col + 1));
  // Puts the position on a line of its own ahead of what else there is to say.
  const auto withPosition = [&position](const wxString &toolTip) -> wxString {
    if (position.empty())
      return toolTip;
    if (toolTip.empty())
      return position;
    return position + wxS("\n") + toolTip;
  };

  // Same as Cell::GetToolTip(), but asking only the entries that are shown:
  // an elided one still carries the position it had before it was left out,
  // and one scrolled out of the viewport sits somewhere outside the matrix.
  for (size_t j = 0; j < m_matHeight; j++)
    for (size_t i = 0; i < m_matWidth; i++) {
      if (!IsEntryShown(j, i))
        continue;
      // A wrapped string is where its lines are, not where its single,
      // unbroken cell would be.
      if (const auto *lines = WrappedLines(j, i)) {
        for (const auto &line : *lines) {
          auto &toolTip = line->GetToolTip(point);
          if (!toolTip.empty())
            return withPosition(toolTip);
        }
        continue;
      }
      for (const Cell &tmp : OnList(GetInnerCell(j, i))) {
        auto &toolTip = tmp.GetToolTip(point);
        if (!toolTip.empty())
          return withPosition(toolTip);
      }
    }

  // Anywhere else on an elided matrix -- including its entries, which have no
  // tooltip of their own, just as Cell::GetToolTip() lets a parent's tooltip
  // cover its children -- say what is missing, that nothing is lost by it,
  // and how to see it anyway (the MatrixViewer, GH #2344). That last hint is a
  // sentence of its own, so the existing translations of the rest still fit.
  const wxString seeAll = wxS(" ") + _("Double-click the matrix to see all of it.");
  const unsigned long firstRow = m_rowElision.first + 1;
  const unsigned long lastRow = m_rowElision.first + m_rowElision.count;
  const unsigned long firstCol = m_colElision.first + 1;
  const unsigned long lastCol = m_colElision.first + m_colElision.count;
  if (m_rowElision.Active() && m_colElision.Active())
    return withPosition(wxString::Format(
      _("Rows %lu to %lu and columns %lu to %lu of this matrix are not shown, "
        "so that it fits the window. Copying the matrix copies all of it."),
      firstRow, lastRow, firstCol, lastCol) + seeAll);
  if (m_rowElision.Active())
    return withPosition(wxString::Format(
      _("Rows %lu to %lu of this matrix are not shown, so that it fits the "
        "window. Copying the matrix copies all of it."),
      firstRow, lastRow) + seeAll);
  if (m_colElision.Active())
    return withPosition(wxString::Format(
      _("Columns %lu to %lu of this matrix are not shown, so that it fits the "
        "window. Copying the matrix copies all of it."),
      firstCol, lastCol) + seeAll);

  return withPosition(GetLocalToolTip());
}

Cell::Range MatrCell::GetInnerCellsInRect(const wxRect &rect) const {
  // Cell::GetInnerCellsInRect(), minus the entries that are left out or
  // scrolled out of view.
  // A wrapped string isn't drawn where its cell is, so it can't be selected
  // as that cell: a rectangle inside it selects the matrix, which
  // Worksheet::SelectOutputRect() narrows down to the one entry.
  Range retval = {const_cast<MatrCell *>(this), const_cast<MatrCell *>(this)};
  for (size_t j = 0; j < m_matHeight; j++)
    for (size_t i = 0; i < m_matWidth; i++) {
      if (!IsEntryShown(j, i) || WrappedLines(j, i))
        continue;
      for (Cell const &tmp : OnList(GetInnerCell(j, i)))
        if (tmp.ContainsRect(rect)) {
          auto r = tmp.GetCellsInRect(rect);
          if (r.first)
            retval = r;
        }
    }
  return retval;
}

wxRect MatrCell::EntrySlotRect(size_t row, size_t col) const {
  // Mirrors SetCurrentPoint(): each entry is indented by EntryIndent(), and its
  // centre line sits m_dropCenters[row].center below the top of its row.
  // Neighbouring slots are ElementSkip()*2 apart, half of which goes to each.
  const Cell *entry = GetInnerCell(static_cast<int>(row), static_cast<int>(col));
  return wxRect(entry->GetCurrentX() -
                EntryIndent(row, col) - ElementSkip(),
                entry->GetCurrentY() - m_dropCenters.at(row).center - ElementSkip(),
                m_widths.at(col) + 2 * ElementSkip(),
                m_dropCenters.at(row).Sum() + 2 * ElementSkip());
}

std::optional<MatrixBlock> MatrCell::BlockInRect(const wxRect &rect) const {
  std::optional<MatrixBlock> block;
  for (size_t row = 0; row < m_matHeight; row++)
    for (size_t col = 0; col < m_matWidth; col++) {
      if (!IsEntryShown(row, col) || !EntrySlotRect(row, col).Intersects(rect))
        continue;
      if (!block)
        block = MatrixBlock{row, row, col, col};
      else {
        block->firstRow = std::min(block->firstRow, row);
        block->lastRow = std::max(block->lastRow, row);
        block->firstCol = std::min(block->firstCol, col);
        block->lastCol = std::max(block->lastCol, col);
      }
    }
  return block;
}

bool MatrCell::IsWholeMatrix(const MatrixBlock &block) const {
  return (block.firstRow == 0) && (block.firstCol == 0) &&
    (block.lastRow + 1 >= m_matHeight) && (block.lastCol + 1 >= m_matWidth);
}

wxRect MatrCell::BlockRect(const MatrixBlock &block) const {
  wxRect rect;
  for (size_t row = block.firstRow; row <= block.lastRow && row < m_matHeight; row++)
    for (size_t col = block.firstCol; col <= block.lastCol && col < m_matWidth; col++)
      if (IsEntryShown(row, col))
        rect = rect.IsEmpty() ? EntrySlotRect(row, col)
          : rect.Union(EntrySlotRect(row, col));
  if (IsScrolling())
    rect.Intersect(ViewportRect());
  return rect;
}

MatrixEntry MatrCell::StepEntry(const MatrixEntry &entry, int rowStep,
                                int colStep) const {
  // Steps one index in the given direction, then on past whatever this
  // elision hides. Returns index unchanged if that would leave the matrix.
  const auto step = [](size_t index, int direction, size_t size,
                       const Elision &elision) {
    if (direction == 0)
      return index;
    size_t next = index;
    do {
      if ((direction < 0) ? (next == 0) : (next + 1 >= size))
        return index;
      next = (direction < 0) ? next - 1 : next + 1;
    } while (elision.Hides(next));
    return next;
  };
  return MatrixEntry{step(entry.row, rowStep, m_matHeight, m_rowElision),
                     step(entry.col, colStep, m_matWidth, m_colElision)};
}

std::unique_ptr<MatrCell> MatrCell::CopyBlock(const MatrixBlock &block,
                                              GroupCell *group) const {
  auto copy = std::make_unique<MatrCell>(group, m_configuration);
  copy->CopyCommonData(*this);
  copy->m_specialMatrix = m_specialMatrix;
  copy->m_inferenceMatrix = m_inferenceMatrix;
  copy->m_parenType = m_parenType;
  copy->m_oversizedMode = m_oversizedMode;
  copy->m_banding = m_banding;
  copy->m_wrapStrings = m_wrapStrings;
  copy->m_nestedInMatrix = m_nestedInMatrix;
  copy->m_rowNames = m_rowNames && (block.firstCol == 0);
  copy->m_colNames = m_colNames && (block.firstRow == 0);
  if ((m_matHeight == 0) || (m_matWidth == 0))
    return copy;

  const size_t lastRow = std::min(block.lastRow, m_matHeight - 1);
  const size_t lastCol = std::min(block.lastCol, m_matWidth - 1);
  for (size_t row = block.firstRow; row <= lastRow; row++) {
    copy->NewRow();
    for (size_t col = block.firstCol; col <= lastCol; col++)
      if ((row * m_matWidth + col) < m_cells.size())
        copy->m_cells.emplace_back(
          GetInnerCell(static_cast<int>(row), static_cast<int>(col))->CopyList(group));
  }
  for (size_t col = block.firstCol; col <= lastCol; col++)
    copy->NewColumn();
  return copy;
}

void MatrCell::Draw(wxDC *dc, wxDC *antialiassingDC) {
  Cell::Draw(dc, antialiassingDC);
  SetBrush(dc);
  if (DrawThisCell() && !m_paperBlocks.empty()) {
    DrawOnPaper(dc, antialiassingDC);
    return;
  }
  if (DrawThisCell()) {
    wxPoint point = m_currentPoint;
    // The box between the brackets. For a scrolling matrix m_width and
    // m_height also hold the scrollbars, which the brackets must stay clear of.
    const wxCoord width = m_contentSize.x;
    {
      // A scrolling matrix's entries, and the heading lines that scroll with
      // them, are cut off where they leave the viewport.
      std::optional<wxDCClipper> clip, antialiassedClip;
      if (IsScrolling()) {
        clip.emplace(*dc, ViewportRect());
        if (antialiassingDC != dc)
          antialiassedClip.emplace(*antialiassingDC, ViewportRect());
      }
      // Beneath the entries. Translucent, so it needs a separate graphics
      // context to blend on; drawing it opaque would hide the selection.
      if (IsBanded() && (antialiassingDC != dc))
        DrawBands(antialiassingDC);
      for (size_t i = 0; i < m_matWidth; i++) {
        for (size_t j = 0; j < m_matHeight; j++) {
          if (IsEntryShown(j, i))
            DrawEntry(j, i, dc, antialiassingDC);
        }
      }
      if (m_colElision.Active() || m_rowElision.Active())
        DrawElisionMarks(antialiassingDC);
      SetPen(antialiassingDC, 1.5);
      // m_rowNames/m_colNames come straight from the .wxmx XML attributes and
      // are set independently of whether the matrix actually has any
      // columns/rows (MathParser sets them unconditionally). A special matrix
      // with rownames/colnames but zero columns/rows leaves m_widths /
      // m_dropCenters empty, so guard the at(0) accesses - .at() would throw
      // and, uncaught, terminate wxMaxima on such a (corrupt) document.
      if (m_specialMatrix && !m_inferenceMatrix) {
        if (m_rowNames && !m_widths.empty())
          antialiassingDC->DrawLine(
            point.x + m_widths.at(0) + 2 * ElementSkip() - m_scroll.x,
            point.y - m_center + Scale_Px(2),
            point.x + m_widths.at(0) + 2 * ElementSkip() - m_scroll.x,
            point.y + m_center - Scale_Px(2));
        if (m_colNames && !m_dropCenters.empty())
          antialiassingDC->DrawLine(
            point.x + Scale_Px(1),
            point.y - m_center + m_dropCenters.at(0).Sum() + 2 * ElementSkip() - m_scroll.y,
            point.x + Scale_Px(1) + width,
            point.y - m_center + m_dropCenters.at(0).Sum() + 2 * ElementSkip() - m_scroll.y);
      }
    }
    // The brackets frame the box from its top to its bottom, centred on the
    // matrix's centre line.
    DrawBrackets(dc, antialiassingDC,
                 wxRect(point.x, point.y - m_center, width, 2 * m_center));

    // The scrollbars aren't ours to draw: they are real windows the host
    // owns. Tell it this matrix needs them, and where.
    if (IsScrolling())
      if (MatrixScrollHost *host = m_configuration->GetMatrixScrollHost())
        host->MatrixDrawn(this);
  }
}

void MatrCell::DrawBrackets(wxDC *dc, wxDC *antialiassingDC, wxRect box) const {
  const wxPoint point = box.GetTopLeft();
  const wxCoord width = box.width;
  const wxCoord height = box.height;
  const wxCoord top = box.y;
  const wxCoord bottom = box.y + box.height;
  const wxCoord middle = box.y + box.height / 2;
  SetPen(antialiassingDC, 1.5);
  if (m_specialMatrix) {
    if (m_inferenceMatrix)
      antialiassingDC->DrawLine(point.x + Scale_Px(1), top + Scale_Px(2),
                                point.x + Scale_Px(1), bottom - Scale_Px(2));
  } else {
    switch (m_parenType) {
    case paren_rounded: {
      SetPen(dc, 1);
      wxCoord signWidth = Scale_Px(4);
      if (height <= signWidth / 3)
        signWidth = height / 3;

      // Left bracket
      wxPoint pointsL[5] = {
        {point.x + Scale_Px(1) + signWidth, top},
        {point.x + Scale_Px(1) + signWidth / 2,
         top + signWidth / 2},
        {point.x + Scale_Px(1), middle},
        {point.x + Scale_Px(1) + signWidth / 2,
         bottom - signWidth / 2},
        {point.x + Scale_Px(1) + signWidth, bottom}};
      antialiassingDC->DrawSpline(5, pointsL);
      pointsL[2] = {point.x + Scale_Px(1.5), middle};
      antialiassingDC->DrawSpline(5, pointsL);

      // Right bracket
      wxPoint pointsR[5] = {
        {point.x + width - Scale_Px(1) - signWidth, top},
        {point.x + width - Scale_Px(1) - signWidth / 2,
         top + signWidth / 2},
        {point.x + width - Scale_Px(1.5), middle},
        {point.x + width - Scale_Px(1) - signWidth / 2,
         bottom - signWidth / 2},
        {point.x + width - Scale_Px(1) - signWidth, bottom}};
      antialiassingDC->DrawSpline(5, pointsR);
      pointsR[2] = {point.x + width - Scale_Px(1), middle};
      antialiassingDC->DrawSpline(5, pointsR);
      break;
    }
    case paren_angled: {
      SetPen(dc, 1);
      wxCoord signWidth = Scale_Px(4);
      if (height <= signWidth / 3)
        signWidth = height / 3;

      // Left bracket
      wxPoint pointsL[3] = {
        {point.x + Scale_Px(1) + signWidth, top},
        {point.x + Scale_Px(1), middle},
        {point.x + Scale_Px(1) + signWidth, bottom}};
      antialiassingDC->DrawLines(3, pointsL);

      // Right bracket
      wxPoint pointsR[3] = {
        {point.x + width - Scale_Px(1) - signWidth, top},
        {point.x + width - Scale_Px(1.5), middle},
        {point.x + width - Scale_Px(1) - signWidth, bottom}};
      antialiassingDC->DrawLines(3, pointsR);
      break;
    }
    case paren_straight: {
      SetPen(dc, 1);
      wxCoord signWidth = Scale_Px(4);
      if (height <= signWidth / 3)
        signWidth = height / 3;

      // Left bracket
      wxPoint pointsL[2] = {
        {point.x + Scale_Px(1) + signWidth / 2, top},
        {point.x + Scale_Px(1) + signWidth / 2, bottom}};
      antialiassingDC->DrawLines(2, pointsL);

      // Right bracket
      wxPoint pointsR[2] = {{point.x + width - Scale_Px(1) - signWidth / 2,
                               top},
                            {point.x + width - Scale_Px(1) - signWidth / 2,
                             bottom}};
      antialiassingDC->DrawLines(2, pointsR);
      break;
    }
    case paren_brackets: {
      SetPen(dc, 1.5);
      // left bracket
      const wxPoint pointsL[4] = {{point.x + ElementSkip(), top + Scale_Px(2)},
                                  {point.x + Scale_Px(1), top + Scale_Px(2)},
                                  {point.x + Scale_Px(1), bottom - Scale_Px(2)},
                                  {point.x + ElementSkip(), bottom - Scale_Px(2)}};
      antialiassingDC->DrawLines(4, pointsL);

      // right bracket
      const wxCoord right = point.x + width - 1;
      const wxPoint pointsR[4] = {{right - ElementSkip(), top + Scale_Px(2)},
                                  {right - Scale_Px(1), top + Scale_Px(2)},
                                  {right - Scale_Px(1), bottom - Scale_Px(2)},
                                  {right - ElementSkip(), bottom - Scale_Px(2)}};
      antialiassingDC->DrawLines(4, pointsR);
      break;
    }
    case paren_none:
      break;
    }
  }
}

void MatrCell::DrawOnPaper(wxDC *dc, wxDC *antialiassingDC) {
  // Everything, unless a page is being printed: then what lies on it.
  wxCoord pageTop = std::numeric_limits<wxCoord>::min();
  wxCoord pageBottom = std::numeric_limits<wxCoord>::max();
  m_configuration->GetPrintedPage(pageTop, pageBottom);
  const auto onPage = [&](wxCoord y) { return (y >= pageTop) && (y < pageBottom); };

  const wxPoint point = m_currentPoint;
  const wxCoord top = point.y - m_center;
  for (size_t k = 0; k < m_paperBlocks.size(); k++) {
    const PaperBlock &block = m_paperBlocks.at(k);
    if (k < m_paperCaptions.size()) {
      Cell *caption = m_paperCaptions.at(k).get();
      if (onPage(caption->GetCurrentPoint().y))
        caption->Draw(dc, antialiassingDC);
    }
    // The rows this page shows: those whose middle lies on it. The pages
    // are cut between rows (PageBreakCandidates()), so that is each row on
    // exactly one page.
    const wxCoord boxTop = top + block.top + block.captionHeight;
    // m_matHeight stands for "no row is on this page".
    size_t firstRow = m_matHeight, lastRow = 0;
    wxCoord segmentTop = boxTop, segmentBottom = boxTop;
    wxCoord y = boxTop;
    for (size_t j = 0; j < m_matHeight; j++) {
      const wxCoord size = m_dropCenters.at(j).Sum() + ElementSkip()*2;
      if (onPage(y + size / 2)) {
        if (firstRow == m_matHeight) {
          firstRow = j;
          segmentTop = y;
        }
        lastRow = j;
        segmentBottom = y + size;
      }
      y += size;
    }
    if (firstRow == m_matHeight)
      continue;

    for (size_t i = block.firstCol; i < block.endCol; i++)
      for (size_t j = firstRow; j <= lastRow; j++)
        DrawEntry(j, i, dc, antialiassingDC);

    // The heading lines of a table_form, as in Draw().
    SetPen(antialiassingDC, 1.5);
    if (m_specialMatrix && !m_inferenceMatrix) {
      if (m_rowNames && (block.firstCol == 0)) {
        const wxCoord x = point.x + m_widths.at(0) + 2 * ElementSkip();
        antialiassingDC->DrawLine(x, segmentTop + Scale_Px(2), x,
                                  segmentBottom - Scale_Px(2));
      }
      if (m_colNames && (firstRow == 0) && (lastRow > 0)) {
        const wxCoord lineY = boxTop + m_dropCenters.at(0).Sum() + 2 * ElementSkip();
        antialiassingDC->DrawLine(point.x + Scale_Px(1), lineY,
                                  point.x + Scale_Px(1) + block.width, lineY);
      }
    }
    // Brackets around just the rows on this page: closed at its bottom, and
    // opened again on the next.
    DrawBrackets(dc, antialiassingDC,
                 wxRect(point.x, segmentTop, block.width, segmentBottom - segmentTop));
  }
}

wxString MatrCell::OversizedModeName(Configuration::OversizedMatrices mode) {
  // These are wx_matrix()'s option values as well as the XML attribute's, so
  // they are part of the file format: don't rename them.
  switch (mode) {
  case Configuration::OversizedMatrices::showInFull:
    return wxS("full");
  case Configuration::OversizedMatrices::elide:
    return wxS("elide");
  case Configuration::OversizedMatrices::scroll:
    return wxS("scroll");
  }
  return wxS("elide");
}

std::optional<Configuration::OversizedMatrices>
MatrCell::OversizedModeFromName(const wxString &name) {
  for (auto mode : {Configuration::OversizedMatrices::showInFull,
                    Configuration::OversizedMatrices::elide,
                    Configuration::OversizedMatrices::scroll})
    if (name == OversizedModeName(mode))
      return mode;
  return std::nullopt;
}

void MatrCell::AddNewCell(std::unique_ptr<Cell> &&cell) {
  MarkNestedMatrices(cell.get());
  m_cells.emplace_back(std::move(cell));
}

void MatrCell::MarkNestedMatrices(Cell *list) {
  // Every way a matrix ends up inside another goes through AddNewCell()
  // (MathParser builds matrices bottom-up) or through copying one that
  // already did (the copy constructor carries the flag over), so marking
  // here, once, is enough -- and needs no parent pointers, which cells don't
  // have.
  for (Cell &cell : OnList(list)) {
    if (auto *matrix = dynamic_cast<MatrCell *>(&cell))
      matrix->m_nestedInMatrix = true;
    for (Cell &inner : OnInner(&cell))
      MarkNestedMatrices(&inner);
  }
}

wxString MatrCell::ToString() const {
  wxString s = wxS("matrix(\n");
  for (size_t i = 0; i < m_matHeight; i++) {
    s += wxS("\t\t[");
    for (size_t j = 0; j < m_matWidth; j++) {
      s += GetInnerCell(i, j)->ListToString();
      if (j < m_matWidth - 1)
        s += wxS(",\t");
    }
    s += wxS("]");
    if (i < m_matHeight - 1)
      s += wxS(",");
    s += wxS("\n");
  }
  s += wxS("\t)");
  return s;
}

wxString MatrCell::ToMatlab() const {
  // ToDo: We ignore colNames and rowNames here. Are they currently in use?
  wxString s;

  s = wxS("[");
  for (size_t i = 0; i < m_matHeight; i++) {
    for (size_t j = 0; j < m_matWidth; j++) {
      s += GetInnerCell(i, j)->ListToMatlab();
      if (j < m_matWidth - 1)
        s += wxS(", ");
    }
    if (i < m_matHeight - 1)
      s += wxS(";\n");
  }

  s += wxS("];");

  return s;
}

wxString MatrCell::ToCSV(const wxString &delimiter) const {
  wxString s;
  for (size_t row = 0; row < m_matHeight; row++) {
    for (size_t col = 0; col < m_matWidth; col++) {
      if (col > 0)
        s += delimiter;
      if ((row * m_matWidth + col) >= m_cells.size())
        continue;
      wxString entry =
        GetInnerCell(static_cast<int>(row), static_cast<int>(col))->ListToString();
      if (entry.Contains(delimiter) || entry.Contains(wxS("\"")) ||
          entry.Contains(wxS("\n")) || entry.Contains(wxS("\r"))) {
        entry.Replace(wxS("\""), wxS("\"\""));
        entry = wxS("\"") + entry + wxS("\"");
      }
      s += entry;
    }
    s += wxS("\n");
  }
  return s;
}

wxString MatrCell::ToRTFTable() const {
  if ((m_matHeight == 0) || (m_matWidth == 0) ||
      (m_cells.size() < m_matHeight * m_matWidth))
    return {};

  // The RTF of each entry, and the width of each column in twips
  std::vector<wxString> entries;
  entries.reserve(m_matHeight * m_matWidth);
  // The space RTF leaves between a cell's text and either of its borders
  constexpr long gap = 108;
  // About the width of an average character of the 12pt font RTFStart()
  // sets up. Too wide is better than too narrow: a too narrow column breaks
  // its numbers into several lines.
  constexpr long charWidth = 130;
  constexpr long minColumnWidth = 600;
  std::vector<long> columnWidths(m_matWidth, minColumnWidth);
  for (size_t row = 0; row < m_matHeight; row++)
    for (size_t col = 0; col < m_matWidth; col++) {
      const Cell *entry =
        GetInnerCell(static_cast<int>(row), static_cast<int>(col));
      if (!entry)
        return {};
      wxString rtf;
      for (const Cell &cell : OnList(entry)) {
        const wxString cellRtf = cell.ToRTF();
        // Needs maths, which RTF can only hold as an equation object.
        if (cellRtf.IsEmpty())
          return {};
        rtf += cellRtf;
      }
      if (((row == 0) && m_colNames) || ((col == 0) && m_rowNames))
        rtf = wxS("\\b ") + rtf + wxS("\\b0");
      entries.push_back(std::move(rtf));
      columnWidths[col] = std::max(
        columnWidths[col],
        static_cast<long>(entry->ListToString().Length()) * charWidth +
        2 * gap);
    }

  // Every row of an RTF table repeats where its cells end.
  wxString rowDefinition = wxString::Format(wxS("\\trowd\\trgaph%li\\trleft0"),
                                            gap);
  long right = 0;
  for (const long width : columnWidths) {
    right += width;
    rowDefinition += wxString::Format(wxS("\\cellx%li"), right);
  }
  rowDefinition += wxS("\n");

  wxString table;
  auto entry = entries.begin();
  for (size_t row = 0; row < m_matHeight; row++) {
    table += rowDefinition;
    for (size_t col = 0; col < m_matWidth; col++)
      table += wxS("\\pard\\intbl\\f0\\fs24 ") + *(entry++) + wxS("\\cell\n");
    table += wxS("\\row\n");
  }
  // Paragraphs after the table are no part of it.
  return table + wxS("\\pard\n");
}

wxString MatrCell::ToTeX() const {
  // ToDo: We ignore colNames and rowNames here. Are they currently in use?
  wxString s;

  if (!m_specialMatrix) {
    switch (m_parenType) {
    case paren_rounded:
      s = wxS("\\begin{pmatrix}");
      break;
    case paren_brackets:
      s = wxS("\\begin{bmatrix}");
      break;
    case paren_straight:
      s = wxS("\\begin{vmatrix}");
      break;
    case paren_angled:
      s = wxS("\\left\\langle \\begin{matrix}");
      break;
    case paren_none:
      s = wxS("\\begin{matrix}");
      break;
    }
  } else {
    s = wxS("\\begin{array}{");
    for (size_t j = 0; j < m_matWidth; j++)
      s += wxS("c");
    s += wxS("}");
  }
  for (size_t i = 0; i < m_matHeight; i++) {
    for (size_t j = 0; j < m_matWidth; j++) {
      s += GetInnerCell(i, j)->ListToTeX();
      if (j < m_matWidth - 1)
        s += wxS(" & ");
    }
    if (i < m_matHeight - 1)
      s += wxS("\\\\\n");
  }
  if (!m_specialMatrix) {
    switch (m_parenType) {
    case paren_rounded:
      s += wxS("\\end{pmatrix}");
      break;
    case paren_brackets:
      s += wxS("\\end{bmatrix}");
      break;
    case paren_straight:
      s += wxS("\\end{vmatrix}");
      break;
    case paren_angled:
      s += wxS("\\end{matrix}\\right\\rangle ");
      break;
    case paren_none:
      s += wxS("\\end{matrix}");
      break;
    }
  } else
    s += wxS("\\end{array}");
  return s;
}

wxString MatrCell::ToTypst() const {
  wxString delim;
  if (m_specialMatrix)
    delim = wxS("#none");
  else
    switch (m_parenType) {
    case paren_rounded:
      delim = wxS("\"(\"");
      break;
    case paren_straight:
      delim = wxS("\"|\"");
      break;
    case paren_none:
      delim = wxS("#none");
      break;
    case paren_brackets:
    case paren_angled:
      delim = wxS("\"[\"");
      break;
    }
  // Entries are separated by commas, rows by semicolons
  wxString s = wxS("mat(delim: ") + delim;
  for (size_t i = 0; i < m_matHeight; i++) {
    for (size_t j = 0; j < m_matWidth; j++) {
      s += (j == 0) ? ((i == 0) ? wxS(", ") : wxS("; ")) : wxS(", ");
      s += wxm::typst::Arg(GetInnerCell(i, j)->ListToTypst());
    }
  }
  return s + wxS(")");
}

wxString MatrCell::ToMathML() const {
  wxString retval;
  if (!m_specialMatrix) {
    wxString openchar;
    switch (m_parenType) {
    case paren_rounded:
      openchar = wxS("(");
      break;
    case paren_brackets:
      openchar = wxS("[");
      break;
    case paren_angled:
      openchar = wxS("&#x27E8;");
      break;
    case paren_straight:
      openchar = wxS("|");
      break;
    default:
      break;
    }
    if (m_parenType != paren_none)
      retval = wxS("<mrow><mo>") + openchar + wxS("</mo><mrow>");
  }
  retval += wxS("<mtable>");

  for (size_t i = 0; i < m_matHeight; i++) {
    retval += wxS("<mtr>");
    for (size_t j = 0; j < m_matWidth; j++)
      retval += wxS("<mtd>") + GetInnerCell(i, j)->ListToMathML() + wxS("</mtd>");
    retval += wxS("</mtr>");
  }
  retval += wxS("</mtable>\n");
  if (!m_specialMatrix && m_parenType != paren_none) {
    wxString closechar;
    switch (m_parenType) {
    case paren_rounded:
      closechar = wxS(")");
      break;
    case paren_brackets:
      closechar = wxS("]");
      break;
    case paren_angled:
      closechar = wxS("&#x27E9;");
      break;
    case paren_straight:
      closechar = wxS("|");
      break;
    default:
      break;
    }
    retval += wxS("</mrow><mo>") + closechar + wxS("</mo></mrow>\n");
  }
  return retval;
}

wxString MatrCell::ToOMML() const {
  wxString retval;

  // A <m:d> without any properties would be a pair of parentheses.
  if (!m_specialMatrix) {
    retval = wxS("<m:d>");
    // Same m:begChr="..." m:endChr="..." m:grow="1" attribute form
    // ParenCell/ListCell/IntervalCell::ToOMML() already use -- not the
    // <m:begChr>...</m:begChr><m:grow>"1"</m:grow> child-element form this
    // used to have, which put literal quote characters into m:grow's value
    // (OMML2RTF() turns element text content into raw RTF, so
    // "<m:grow>\"1\"</m:grow>" produced the RTF math control word
    // "{\mgrow "1"}" instead of the well-formed "{\mgrow 1}" every other
    // delimiter-emitting cell type here already produces) -- Word/LibreOffice
    // silently ignored the malformed grow flag and fell back to a small,
    // non-stretchy delimiter regardless of the matrix's actual height (GH #1457).
    switch (m_parenType) {
    case paren_rounded:
      retval += wxS("<m:dPr m:begChr=\"(\" m:endChr=\")\" m:grow=\"1\"></m:dPr>");
      break;
    case paren_brackets:
      retval += wxS("<m:dPr m:begChr=\"[\" m:endChr=\"]\" m:grow=\"1\"></m:dPr>");
      break;
    case paren_angled:
      retval += wxS("<m:dPr m:begChr=\"&lt;\" m:endChr=\"&gt;\" m:grow=\"1\"></m:dPr>");
      break;
    case paren_straight:
      retval += wxS("<m:dPr m:begChr=\"|\" m:endChr=\"|\" m:grow=\"1\"></m:dPr>");
      break;
    case paren_none:
      retval += wxS("<m:dPr m:begChr=\" \" m:endChr=\" \" m:grow=\"1\"></m:dPr>");
      break;
    }
    retval += wxS("<m:e>");
  }

  retval += wxS("<m:m>");

  for (size_t i = 0; i < m_matHeight; i++) {
    retval += wxS("<m:mr>");
    for (size_t j = 0; j < m_matWidth; j++)
      retval += wxS("<m:e>") + GetInnerCell(i, j)->ListToOMML() +
        wxS("</m:e>");
    retval += wxS("</m:mr>");
  }

  retval += wxS("</m:m>");
  if (!m_specialMatrix)
    retval += wxS("</m:e></m:d>");
  return retval;
}

wxString MatrCell::ToXML() const {
  wxString flags = GetXMLFlags();
  switch (m_parenType) {
  case paren_rounded:
    flags += wxS(" roundedParens=\"true\"");
    break;
  case paren_brackets:
    flags += wxS(" roundedParens=\"false\" bracketParens=\"true\"");
    break;
  case paren_angled:
    flags += wxS(" roundedParens=\"false\" angledParens=\"true\"");
    break;
  case paren_straight:
    flags += wxS(" roundedParens=\"false\" straightParens=\"true\"");
    break;
  case paren_none:
    flags += wxS(" roundedParens=\"false\" noneParens=\"true\"");
    break;
  }

  if (const auto mode = GetOversizedMode())
    flags += wxS(" oversized=\"") + OversizedModeName(*mode) + wxS("\"");
  if (const auto banding = GetBanding())
    flags += *banding ? wxS(" banding=\"true\"") : wxS(" banding=\"false\"");
  if (!m_wrapStrings)
    flags += wxS(" wrapstrings=\"false\"");

  wxString s = wxS("<tb") + flags;
  if (m_specialMatrix) {
    s += wxS(" special=\"true\"");
    s += wxString::Format(wxS(" inference=\"%s\""),
                          m_inferenceMatrix ? "true" : "false");
    s += wxString::Format(wxS(" rownames=\"%s\""), m_rowNames ? "true" : "false");
    s += wxString::Format(wxS(" colnames=\"%s\""), m_colNames ? "true" : "false");
  }
  s += wxS(">");

  for (size_t i = 0; i < m_matHeight; i++) {
    s += wxS("<mtr>");
    for (size_t j = 0; j < m_matWidth; j++)
      s += wxS("<mtd>") + GetInnerCell(i, j)->ListToXML() + wxS("</mtd>");
    s += wxS("</mtr>");
  }
  s += wxS("</tb>");

  return s;
}

void MatrCell::SetDimension() {
  if (m_matHeight != 0)
    m_matWidth = m_matWidth / m_matHeight;
}
