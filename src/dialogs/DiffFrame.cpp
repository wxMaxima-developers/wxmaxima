// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//  Copyright (C) 2026 Gemini CLI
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

#include "DiffFrame.h"
#include "ClipboardText.h"
#include "XmlTree.h"
#include "DiffAlgorithm.h"
#include "DiffScrollSync.h"
#include "WXMformat.h"
#include "MathParser.h"
#include "cells/CellList.h"
#include "wxMaximaArtProvider.h"
#include <wx/artprov.h>
#include <wx/file.h>
#include <wx/wfstream.h>
#include <wx/zipstrm.h>
#include <wx/txtstrm.h>
#include <wx/dcbuffer.h>
#include <wx/clipbrd.h>
#include <wx/accel.h>
#include "cells/AttachmentCell.h"
#include "cells/EditorCell.h"
#include "cells/ImgCellBase.h"
#include <cstring>
#include <iterator>
#include <map>
#include <algorithm>

// A thin vertical strip painted next to a worksheet that shows, minimap-style,
// where the differences are along the whole document, plus an outline box for the
// range currently on screen. Clicking it jumps to the nearest difference.
class DiffMarkerBar : public wxWindow {
public:
  DiffMarkerBar(wxWindow *parent, Worksheet *ws, DiffFrame *frame, size_t paneIdx,
                Configuration *config)
    : wxWindow(parent, wxID_ANY, wxDefaultPosition, wxDefaultSize,
               wxFULL_REPAINT_ON_RESIZE),
      m_ws(ws), m_frame(frame), m_config(config), m_paneIdx(paneIdx) {
    SetMinSize(wxSize(12, -1));
    SetBackgroundStyle(wxBG_STYLE_PAINT);
    SetToolTip(_("Positions of the differences. Click to jump to one."));
    Bind(wxEVT_PAINT, &DiffMarkerBar::OnPaint, this);
    Bind(wxEVT_LEFT_DOWN, &DiffMarkerBar::OnClick, this);
  }

private:
  int DocHeight() const { return std::max(1, m_ws->GetVirtualSize().y); }
  int ViewTopPx() const {
    int x = 0, y = 0, xu = 0, yu = 0;
    m_ws->GetViewStart(&x, &y);
    m_ws->GetScrollPixelsPerUnit(&xu, &yu);
    return y * yu;
  }

  void OnPaint(wxPaintEvent &WXUNUSED(event)) {
    wxAutoBufferedPaintDC dc(this);
    const wxSize sz = GetClientSize();
    dc.SetBackground(*wxTheBrushList->FindOrCreateBrush(GetBackgroundColour()));
    dc.Clear();
    if (sz.y <= 0)
      return;

    const long long docH = DocHeight();
    const int barH = sz.y;

    // The range currently on screen, as an outline box (text colour so it shows
    // in any theme).
    const long long viewTop = ViewTopPx();
    const long long viewH = m_ws->GetClientSize().y;
    const int vy0 = static_cast<int>(viewTop * barH / docH);
    const int vy1 = static_cast<int>((viewTop + viewH) * barH / docH);
    dc.SetBrush(*wxTRANSPARENT_BRUSH);
    dc.SetPen(*wxThePenList->FindOrCreatePen(m_config->GetColor(TS_TEXT), 1,
                                             wxPENSTYLE_SOLID));
    dc.DrawRectangle(0, vy0, sz.x - 1, std::max(3, vy1 - vy0));

    // The difference markers (current one bigger and in the selection colour).
    for (const auto &m : m_frame->DiffMarksForPane(m_paneIdx)) {
      const int yy = static_cast<int>(static_cast<long long>(m.docY) * barH / docH);
      const wxColour col = m.current ? m_config->GetColor(TS_SELECTION)
                                     : m_config->GetColor(TS_HIGHLIGHT);
      dc.SetPen(*wxThePenList->FindOrCreatePen(col, 1, wxPENSTYLE_SOLID));
      dc.SetBrush(*wxTheBrushList->FindOrCreateBrush(col));
      const int h = m.current ? 5 : 3;
      dc.DrawRectangle(1, yy - h / 2, sz.x - 2, h);
    }
  }

  void OnClick(wxMouseEvent &ev) {
    const int barH = GetClientSize().y;
    if (barH <= 0)
      return;
    const int docY =
      static_cast<int>(static_cast<long long>(ev.GetY()) * DocHeight() / barH);
    m_frame->JumpToNearestDiff(m_paneIdx, docY);
  }

  Worksheet *m_ws;
  DiffFrame *m_frame;
  Configuration *m_config;
  size_t m_paneIdx;
};

/**
 * @class SpacerGroupCell
 * @brief A specialized GroupCell that provides empty vertical space for alignment.
 *
 * When two or three files are compared and one file lacks a cell that exists
 * in the others, this cell is inserted as a placeholder to keep the
 * corresponding cells in the other worksheets aligned horizontally.
 */
class SpacerGroupCell : public GroupCell {
public:
  SpacerGroupCell(Configuration *config, wxCoord height)
      : GroupCell(config, GC_TYPE_INVALID), m_forcedHeight(height) {
    m_height = m_forcedHeight;
    m_width = 0;
    m_center = 0;
  }

  /**
   * @brief Forces the cell to a specific height determined by its matching
   * counterpart in another worksheet.
   */
  void Recalculate(AFontSize fontsize) const override {
    Cell::Recalculate(fontsize); // NOLINT(bugprone-parent-virtual-call): a spacer has no contents to lay out
    m_height = m_forcedHeight;
    m_width = 0;
    m_center = 0;
    Reposition();
  }

  std::unique_ptr<Cell> Copy(GroupCell *parent) const override {
    (void)parent;
    return std::make_unique<SpacerGroupCell>(m_configuration, m_forcedHeight);
  }

private:
  wxCoord m_forcedHeight;
};

int DiffFrame::CurrentScrollY(size_t idx) const {
  if (idx >= m_worksheets.size())
    return 0;
  int x, y, ux, uy;
  m_worksheets[idx]->GetViewStart(&x, &y);
  m_worksheets[idx]->GetScrollPixelsPerUnit(&ux, &uy);
  return y * uy;
}

bool DiffFrame::IsDiffEntry(const DiffEntry &e) const {
  for (auto cell : e.cells) {
    if (cell && (cell->GetGroupType() == GC_TYPE_INVALID || cell->GetHighlight()))
      return true;
  }
  return false;
}

// Finds the index of the next (@p direction = +1) or previous (-1) difference to
// jump to, or -1 if there is none in that direction. If the current difference is
// off-screen (e.g. after a wheel scroll) the search starts from the viewport
// rather than from m_currentDiffIdx, so navigation resumes from what the user is
// actually looking at. Shared by the Prev/Next handlers and by UpdateDiffNavUI(),
// which greys the buttons out exactly when this returns -1.
int DiffFrame::FindAdjacentDiff(int direction) const {
  const int n = (int)m_diffEntries.size();
  int startIdx = m_currentDiffIdx + direction;
  if (!m_worksheets.empty()) {
    const int y_top = CurrentScrollY(0);
    const int y_bottom = y_top + m_worksheets[0]->GetClientSize().y;
    bool currentVisible = false;
    if (m_currentDiffIdx >= 0 && m_currentDiffIdx < n) {
      GroupCell *cell = m_diffEntries[m_currentDiffIdx].cells[0];
      if (cell && cell->GetRect().y >= y_top && cell->GetRect().y <= y_bottom)
        currentVisible = true;
    }
    if (!currentVisible) {
      if (direction > 0) {
        startIdx = 0;
        for (int i = 0; i < n; ++i)
          if (m_diffEntries[i].cells[0] &&
              m_diffEntries[i].cells[0]->GetRect().y >= y_top) {
            startIdx = i;
            break;
          }
      } else {
        startIdx = n - 1;
        for (int i = n - 1; i >= 0; --i)
          if (m_diffEntries[i].cells[0] &&
              m_diffEntries[i].cells[0]->GetRect().y < y_top) {
            startIdx = i;
            break;
          }
      }
    }
  }
  for (int i = startIdx; i >= 0 && i < n; i += direction)
    if (IsDiffEntry(m_diffEntries[i]))
      return i;
  return -1;
}

// Makes difference @p idx the current one: selects its cell in every pane (so the
// cell's bracket is drawn in the selection colour and visibly "jumps" from one
// difference to the next even when the target is already on screen and nothing
// scrolls), and scrolls it into view. Panes whose entry has no cell for this
// difference get their selection cleared.
void DiffFrame::SetCurrentDiff(int idx) {
  m_currentDiffIdx = idx;
  const bool valid = idx >= 0 && idx < (int)m_diffEntries.size();
  for (size_t j = 0; j < m_worksheets.size(); ++j) {
    GroupCell *cell = valid ? m_diffEntries[idx].cells[j] : nullptr;
    if (cell) {
      m_worksheets[j]->SetSelection(cell);
      m_worksheets[j]->ScheduleScrollToCell(cell);
      m_worksheets[j]->ScrollToCellIfNeeded();
    } else {
      m_worksheets[j]->ClearSelection();
    }
    m_worksheets[j]->Refresh();
  }
}

void DiffFrame::OnDiffNext(wxCommandEvent &WXUNUSED(event)) {
  int i = FindAdjacentDiff(+1);
  if (i >= 0)
    SetCurrentDiff(i);
}

void DiffFrame::OnDiffPrev(wxCommandEvent &WXUNUSED(event)) {
  int i = FindAdjacentDiff(-1);
  if (i >= 0)
    SetCurrentDiff(i);
}

std::vector<DiffFrame::DiffMark> DiffFrame::DiffMarksForPane(size_t paneIdx) const {
  std::vector<DiffMark> marks;
  if (paneIdx >= m_worksheets.size())
    return marks;
  for (int i = 0; i < (int)m_diffEntries.size(); ++i) {
    if (!IsDiffEntry(m_diffEntries[i]))
      continue;
    GroupCell *cell = m_diffEntries[i].cells[paneIdx];
    if (cell)
      marks.push_back({cell->GetRect().y, i == m_currentDiffIdx});
  }
  return marks;
}

void DiffFrame::JumpToNearestDiff(size_t paneIdx, int docY) {
  if (paneIdx >= m_worksheets.size())
    return;
  int best = -1, bestDist = 0;
  for (int i = 0; i < (int)m_diffEntries.size(); ++i) {
    if (!IsDiffEntry(m_diffEntries[i]))
      continue;
    GroupCell *cell = m_diffEntries[i].cells[paneIdx];
    if (!cell)
      continue;
    const int dist = std::abs(cell->GetRect().y - docY);
    if (best < 0 || dist < bestDist) {
      best = i;
      bestDist = dist;
    }
  }
  if (best >= 0)
    SetCurrentDiff(best);
}

void DiffFrame::OnIdle(wxIdleEvent &event) {
  event.Skip();
  UpdateDiffNavUI();
}

void DiffFrame::UpdateDiffNavUI() {
  if (!m_toolBar)
    return;

  // The indicator and the highlighted bracket both track the *current* difference
  // (m_currentDiffIdx, set by the Prev/Next buttons), so the number and the
  // bracket always agree.
  int total = 0;
  int current = 0; // 1-based ordinal of m_currentDiffIdx among the differences
  for (int i = 0; i < (int)m_diffEntries.size(); ++i) {
    if (!IsDiffEntry(m_diffEntries[i]))
      continue;
    ++total;
    if (i == m_currentDiffIdx)
      current = total;
  }

  wxString status;
  if (total == 0)
    status = _("No differences");
  else if (current == 0)
    status = wxString::Format(_("%d differences"), total);
  else
    status = wxString::Format(_("Difference %d / %d"), current, total);
  if (m_diffStatus && m_diffStatus->GetLabel() != status)
    m_diffStatus->SetLabel(status);

  // Grey a button out exactly when its handler would do nothing.
  const bool hasPrev = FindAdjacentDiff(-1) >= 0;
  const bool hasNext = FindAdjacentDiff(+1) >= 0;
  if (static_cast<int>(hasPrev) != m_shownPrevEnabled) {
    m_toolBar->EnableTool(EventIDs::button_diff_prev, hasPrev);
    m_shownPrevEnabled = static_cast<int>(hasPrev);
  }
  if (static_cast<int>(hasNext) != m_shownNextEnabled) {
    m_toolBar->EnableTool(EventIDs::button_diff_next, hasNext);
    m_shownNextEnabled = static_cast<int>(hasNext);
  }

  // Repaint the minimap strips when the visible range, the current difference,
  // or any worksheet's document height changed. The strips scale every marker
  // (and the viewport box) against GetVirtualSize().y, and a worksheet can change
  // height without a frame resize or a scroll -- a lazy recalculation after the
  // frame settled, or a font/zoom change -- so tracking only viewTop/current here
  // left the markers painted at stale positions until the next scroll.
  const int viewTop = m_worksheets.empty() ? 0 : CurrentScrollY(0);
  bool heightsChanged = false;
  if (m_lastBarDocHeights.size() != m_worksheets.size()) {
    m_lastBarDocHeights.assign(m_worksheets.size(), -1);
    heightsChanged = true;
  }
  for (size_t i = 0; i < m_worksheets.size(); ++i) {
    const int h = m_worksheets[i]->GetVirtualSize().y;
    if (h != m_lastBarDocHeights[i]) {
      m_lastBarDocHeights[i] = h;
      heightsChanged = true;
    }
  }
  if (viewTop != m_lastBarViewTop || current != m_lastBarCurrent || heightsChanged) {
    m_lastBarViewTop = viewTop;
    m_lastBarCurrent = current;
    for (auto *bar : m_markerBars)
      bar->Refresh();
  }
}

DiffFrame::DiffFrame(wxWindow *parent, const wxArrayString &files, Configuration *config)
  : wxFrame(parent, wxID_ANY, _("wxMaxima Diff Viewer"), wxDefaultPosition, wxSize(1000, 800)),
    m_configuration(config) {
// Each DiffEntry stores one GroupCell* per pane in a fixed-size cells[3] array,
// and the pane loops index it by m_worksheets.size(). Both call sites (the -d
// command line in main.cpp and the compare-files menu) already reject anything
// but 2 or 3 files, but assert the upper bound here too so a future caller that
// drops that check trips in debug/ASan instead of reading past cells[3].
wxASSERT_MSG(files.size() <= 3,
             wxS("DiffFrame supports at most 3 files (DiffEntry::cells[3])."));
wxBoxSizer *topSizer = new wxBoxSizer(wxVERTICAL);

// Add a simple toolbar for synchronization controls
wxToolBar *toolBar = CreateToolBar();
m_toolBar = toolBar;
const int idSyncHorizontal = wxWindow::NewControlId();
const int idSyncVertical = wxWindow::NewControlId();
  wxBitmapBundle syncBmp = wxArtProvider::GetBitmapBundle(wxmaximaART_SYNC_HORIZONTAL, wxART_TOOLBAR);
  toolBar->AddCheckTool(idSyncHorizontal, _("Sync Horizontal"), syncBmp, wxNullBitmap, _("Toggle horizontal scroll synchronization"));
  // There is no dedicated "sync vertical" icon, so reuse the horizontal one
  // rotated by 90°: a horizontal double-arrow becomes a vertical one.
  wxBitmapBundle syncVBmp = syncBmp;
  {
    wxBitmap hBmp = syncBmp.GetBitmap(syncBmp.GetDefaultSize());
    if (hBmp.IsOk()) {
      wxImage vImg = hBmp.ConvertToImage().Rotate90();
      if (vImg.IsOk())
        syncVBmp = wxBitmapBundle::FromBitmap(wxBitmap(vImg));
    }
  }
  toolBar->AddCheckTool(idSyncVertical, _("Sync Vertical"), syncVBmp, wxNullBitmap, _("Toggle vertical scroll synchronization"));

toolBar->ToggleTool(idSyncHorizontal, m_syncHorizontal);
toolBar->ToggleTool(idSyncVertical, m_syncVertical);
toolBar->Bind(wxEVT_TOOL, &DiffFrame::OnToggleHorizontalSync, this, idSyncHorizontal);
toolBar->Bind(wxEVT_TOOL, &DiffFrame::OnToggleVerticalSync, this, idSyncVertical);

toolBar->AddSeparator();
wxBitmapBundle prevBmp = wxArtProvider::GetBitmapBundle(wxART_GO_UP, wxART_TOOLBAR);
wxBitmapBundle nextBmp = wxArtProvider::GetBitmapBundle(wxART_GO_DOWN, wxART_TOOLBAR);
toolBar->AddTool(EventIDs::button_diff_prev, _("Previous Difference"), prevBmp, _("Jump to previous difference"));
toolBar->AddTool(EventIDs::button_diff_next, _("Next Difference"), nextBmp, _("Jump to next difference"));
toolBar->Bind(wxEVT_TOOL, &DiffFrame::OnDiffPrev, this, EventIDs::button_diff_prev);
toolBar->Bind(wxEVT_TOOL, &DiffFrame::OnDiffNext, this, EventIDs::button_diff_next);

// Indicator showing which difference is currently in view ("Difference N / M").
// A fixed width + wxST_NO_AUTORESIZE keeps the toolbar layout stable as the
// number changes, so the idle handler can just SetLabel() without Realize().
m_diffStatus = new wxStaticText(toolBar, wxID_ANY, wxEmptyString,
                                wxDefaultPosition, wxSize(150, -1),
                                wxALIGN_CENTRE_HORIZONTAL | wxST_NO_AUTORESIZE);
toolBar->AddControl(m_diffStatus);

toolBar->AddSeparator();

  m_searchCtrl = new wxSearchCtrl(toolBar, wxID_ANY, wxEmptyString, wxDefaultPosition, wxSize(200, -1), wxTE_PROCESS_ENTER);
  m_searchCtrl->SetDescriptiveText(_("Search input / UUID"));
  m_searchCtrl->ShowCancelButton(true);
  toolBar->AddControl(m_searchCtrl);
  m_searchCtrl->Bind(wxEVT_TEXT, &DiffFrame::OnSearch, this);
  m_searchCtrl->Bind(wxEVT_TEXT_ENTER, &DiffFrame::OnSearchEnter, this);
  // The search button inside the field (where the platform draws one).
  m_searchCtrl->Bind(wxEVT_SEARCH, &DiffFrame::OnSearchEnter, this);
  m_searchCtrl->Bind(wxEVT_SEARCHCTRL_CANCEL_BTN, &DiffFrame::OnSearchCancel, this);

  // Explicit, labelled buttons for moving between matches: the search field
  // alone gave no visible hint that pressing Enter again (or F3) moves on, and
  // the search field's own search button does nothing more on MSW.
  const int idFindPrev = wxWindow::NewControlId();
  const int idFindNext = wxWindow::NewControlId();
  wxButton *findPrevButton = new wxButton(toolBar, idFindPrev, _("Find previous"),
                                          wxDefaultPosition, wxDefaultSize, wxBU_EXACTFIT);
  findPrevButton->SetToolTip(_("Previous match (Shift+F3 or Shift+Enter)"));
  wxButton *findNextButton = new wxButton(toolBar, idFindNext, _("Find next"),
                                          wxDefaultPosition, wxDefaultSize, wxBU_EXACTFIT);
  findNextButton->SetToolTip(_("Next match (F3 or Enter)"));
  toolBar->AddControl(findPrevButton);
  toolBar->AddControl(findNextButton);
  findPrevButton->Bind(wxEVT_BUTTON, &DiffFrame::OnFindPrev, this);
  findNextButton->Bind(wxEVT_BUTTON, &DiffFrame::OnFindNext, this);

  toolBar->Realize();

  // The diff viewer has no menu bar, so the keyboard shortcuts the main window
  // gets from its menus need an accelerator table here.
  const int idFocusSearch = wxWindow::NewControlId();
  wxAcceleratorEntry accelerators[] = {
    wxAcceleratorEntry(wxACCEL_CTRL, 'C', wxID_COPY),
    wxAcceleratorEntry(wxACCEL_CTRL, WXK_INSERT, wxID_COPY),
    wxAcceleratorEntry(wxACCEL_CTRL, 'A', wxID_SELECTALL),
    wxAcceleratorEntry(wxACCEL_CTRL, 'F', idFocusSearch),
    wxAcceleratorEntry(wxACCEL_NORMAL, WXK_F3, idFindNext),
    wxAcceleratorEntry(wxACCEL_SHIFT, WXK_F3, idFindPrev),
  };
  SetAcceleratorTable(wxAcceleratorTable(static_cast<int>(std::size(accelerators)),
                                         accelerators));
  Bind(wxEVT_MENU, &DiffFrame::OnFindNext, this, idFindNext);
  Bind(wxEVT_MENU, &DiffFrame::OnFindPrev, this, idFindPrev);
  Bind(wxEVT_MENU, &DiffFrame::OnFocusSearch, this, idFocusSearch);
  Bind(wxEVT_MENU, &DiffFrame::OnSelectAll, this, wxID_SELECTALL);
  // Copy, and the "Copy as" entries of the worksheet's context menu: the
  // context menu's events travel from the worksheet up to this frame.
  for (const int id : {static_cast<int>(wxID_COPY),
                       static_cast<int>(EventIDs::popid_copy_matlab),
                       static_cast<int>(EventIDs::popid_copy_fricas),
                       static_cast<int>(EventIDs::popid_copy_csv),
                       static_cast<int>(EventIDs::popid_copy_tex),
                       static_cast<int>(EventIDs::popid_copy_typst),
                       static_cast<int>(EventIDs::popid_copy_text),
                       static_cast<int>(EventIDs::popid_copy_mathml),
                       static_cast<int>(EventIDs::popid_copy_image),
                       static_cast<int>(EventIDs::popid_copy_animation),
                       static_cast<int>(EventIDs::popid_copy_svg),
#if wxUSE_ENH_METAFILE
                       static_cast<int>(EventIDs::popid_copy_emf),
#endif
                       static_cast<int>(EventIDs::popid_copy_rtf),
                       static_cast<int>(EventIDs::popid_copy_html),
                       static_cast<int>(EventIDs::popid_copy_link),
                       static_cast<int>(EventIDs::menu_copy_uuid)})
    Bind(wxEVT_MENU, &DiffFrame::OnCopyCommand, this, id);

  // Keep the "Difference N / M" indicator and the Prev/Next button enabled-state
  // current as the user scrolls (by wheel as well as by the buttons).
  Bind(wxEVT_IDLE, &DiffFrame::OnIdle, this);

  wxBoxSizer *mainSizer = new wxBoxSizer(wxHORIZONTAL);

  m_lastScrollY.assign(files.size(), 0);

  // Initialize worksheets for each file provided
  for (size_t i = 0; i < files.size(); ++i) {
    m_worksheetConfigurations.push_back(std::make_unique<Configuration>(*m_configuration));
    Worksheet *ws = new Worksheet(this, wxID_ANY, m_worksheetConfigurations.back().get());
    // A copy of a configuration writes all its settings to the config file
    // when it is destroyed, unless it is temporary -- and the copy constructor
    // copies the main window's non-temporary state. So without this, closing
    // the diff viewer would overwrite anything changed in the main window
    // while it was open with what the config file said when it was opened
    // (GH #2356).
    m_worksheetConfigurations.back()->MakeTemporary();
    m_worksheets.push_back(ws);
    ws->SetCurrentFile(files[i]);

    // A minimap strip beside each pane marking where the differences are.
    DiffMarkerBar *bar = new DiffMarkerBar(this, ws, this, i,
                                           m_worksheetConfigurations.back().get());
    m_markerBars.push_back(bar);

    // Each pane gets a header showing the file it displays. The (read-only) field
    // is middle-ellipsized when the name is wider than the column, so the start
    // and the file's basename stay visible; the full path is in the tooltip.
    wxTextCtrl *fileLabel =
      new wxTextCtrl(this, wxID_ANY, files[i], wxDefaultPosition, wxDefaultSize,
                     wxTE_READONLY | wxBORDER_SIMPLE);
    fileLabel->SetToolTip(files[i]);
    const wxString& fullName = files[i];
    auto ellipsize = [fileLabel, fullName]() {
      wxClientDC dc(fileLabel);
      dc.SetFont(fileLabel->GetFont());
      fileLabel->ChangeValue(wxControl::Ellipsize(
        fullName, dc, wxELLIPSIZE_MIDDLE, fileLabel->GetClientSize().x));
    };
    fileLabel->Bind(wxEVT_SIZE, [ellipsize](wxSizeEvent &e) {
      e.Skip();
      ellipsize();
    });

    wxBoxSizer *paneSizer = new wxBoxSizer(wxVERTICAL);
    paneSizer->Add(fileLabel, 0, static_cast<int>(wxEXPAND) | wxALL, 2);
    wxBoxSizer *wsRow = new wxBoxSizer(wxHORIZONTAL);
    wsRow->Add(ws, 1, wxEXPAND);
    wsRow->Add(bar, 0, wxEXPAND);
    paneSizer->Add(wsRow, 1, wxEXPAND);
    mainSizer->Add(paneSizer, 1, wxEXPAND);

    // Remember which pane the user works in: copy and select-all act on it.
    // (Skip() so the worksheet still sees the click / the focus change.)
    auto activate = [this, i](wxEvent &ev) {
      ev.Skip();
      m_activePane = i;
    };
    ws->Bind(wxEVT_LEFT_DOWN, activate);
    ws->Bind(wxEVT_RIGHT_DOWN, activate);
    ws->Bind(wxEVT_SET_FOCUS, activate);

    // Bind all vertical scroll event types to our synchronization handler
    ws->Bind(wxEVT_SCROLLWIN_THUMBTRACK, &DiffFrame::OnScroll, this);
    ws->Bind(wxEVT_SCROLLWIN_THUMBRELEASE, &DiffFrame::OnScroll, this);
    ws->Bind(wxEVT_SCROLLWIN_LINEUP, &DiffFrame::OnScroll, this);
    ws->Bind(wxEVT_SCROLLWIN_LINEDOWN, &DiffFrame::OnScroll, this);
    ws->Bind(wxEVT_SCROLLWIN_PAGEUP, &DiffFrame::OnScroll, this);
    ws->Bind(wxEVT_SCROLLWIN_PAGEDOWN, &DiffFrame::OnScroll, this);
    ws->Bind(wxEVT_SCROLLWIN_TOP, &DiffFrame::OnScroll, this);
    ws->Bind(wxEVT_SCROLLWIN_BOTTOM, &DiffFrame::OnScroll, this);

    // Bind horizontal scroll events
    ws->Bind(wxEVT_SCROLLWIN_THUMBTRACK, &DiffFrame::OnScroll, this);
    ws->Bind(wxEVT_SCROLLWIN_THUMBRELEASE, &DiffFrame::OnScroll, this);

    // The mouse wheel / touchpad does not emit wxEVT_SCROLLWIN_* on all
    // platforms (notably Windows), so the scrollbar-only bindings above miss
    // it and the panes stop following each other. Catch the wheel directly:
    // let the worksheet scroll, then sync the others to its new position once
    // the scroll has actually been applied.
    ws->Bind(wxEVT_MOUSEWHEEL, [this, i](wxMouseEvent &ev) {
      ev.Skip();
      const int idx = static_cast<int>(i);
      CallAfter([this, idx] {
        if (idx < static_cast<int>(m_worksheets.size()))
          SyncScrollFrom(idx, CurrentScrollY(static_cast<size_t>(idx)));
      });
    });
  }

  topSizer->Add(mainSizer, 1, wxEXPAND);
  SetSizer(topSizer);
  
  // Align cells between files and populate the worksheets
  AlignCells();
  
  m_resizeTimer.SetOwner(this);
  Bind(wxEVT_TIMER, [this](wxTimerEvent &) { RelayoutWorksheets(); });
  Bind(wxEVT_SIZE, [this](wxSizeEvent &event) {
    event.Skip();
    // A drag-resize fires a burst of size events; re-laying out every cell of
    // every worksheet on each one is O(cells) and made big worksheets feel
    // quadratic. Debounce: restart a short timer and relayout once, after the
    // resize settles. Using a timer (rather than CallAfter per event) both
    // coalesces the burst and still fires without an idle loop, and runs after
    // the sizer has resized the worksheets, so the newly exposed area is not
    // left blank (seen on Windows).
    m_resizeTimer.StartOnce(40);
  });

  // Lay the worksheets out exactly once, after the frame has been shown and
  // sized. AlignCells() already recalculated the individual cells (to measure
  // their heights), and showing the frame fires a wxEVT_SIZE that runs
  // RelayoutWorksheets() at the real client size. Doing an extra full
  // Recalculate() here, at the default pre-show size, is wasted work that the
  // first resize immediately throws away -- it was making the diff viewer
  // recalculate the whole worksheet several times during startup. This timer is
  // a belt-and-braces trigger in case no size event arrives.
  m_resizeTimer.StartOnce(40);
}

DiffFrame::~DiffFrame() {
  // Child windows are normally destroyed by the wxWindow base class
  // destructor - i.e. AFTER this class's members, and that includes
  // m_worksheetConfigurations, which each worksheet's destructor (and the
  // destructors of the cells it owns) still dereferences. Destroy the
  // worksheets deterministically while their configurations are whole.
  for (auto *ws : m_worksheets)
    ws->Destroy();
  m_worksheets.clear();
}

void DiffFrame::RelayoutWorksheets() {
  if (m_worksheets.empty())
    return;
  // Cell line-wrapping (and hence the whole layout) only changes when the
  // available width changes. A shown/resized window emits several size events
  // that often share the same width (height-only changes, scrollbar appearing,
  // ...); re-running ResetSize_RecursivelyList()+Recalculate() for each of them
  // is wasted work that re-touched every cell (and re-queried every font). Skip
  // it unless the width actually changed.
  const int width = m_worksheets[0]->GetClientSize().x;
  if (width == m_lastLayoutWidth)
    return;
  m_lastLayoutWidth = width;

  for (auto ws : m_worksheets) {
    ws->UpdateConfigurationClientSize();
    if (ws->GetTree()) {
      ws->GetTree()->ResetSize_RecursivelyList();
      // Worksheet::Recalculate() only *schedules* the layout (it marks cells
      // dirty and remembers where to resume); it does not size or position any
      // cell. Calling AdjustSize() right after it therefore ran with stale cell
      // positions, so GetMaxPoint() underestimated the document height and the
      // virtual size came out roughly one screenful tall - i.e. no vertical
      // scroll range. Because the width guard above then skips every further
      // relayout at the same width, the pane stayed unscrollable until the user
      // resized the window (which changes the width and forces a real layout).
      // RecalculateIfNeeded() does the actual work - size, reposition, and then
      // AdjustSize() once the positions are correct (see the comment in
      // Worksheet::InsertGroupCells and the identical call in SyncScrollFrom).
      ws->RequestRecalculation();
      ws->RecalculateIfNeeded();
    }
    ws->AdjustSize();
    ws->Refresh();
  }

  // The cells (and thus the document height) just moved, so the minimap marks are
  // stale. Repaint the strips and reset the idle-refresh cache so the next idle
  // pass doesn't suppress a needed repaint.
  m_lastBarViewTop = -1;
  for (auto *bar : m_markerBars)
    bar->Refresh();
}

void DiffFrame::OnToggleHorizontalSync(wxCommandEvent &event) {
  m_syncHorizontal = event.IsChecked();
}

void DiffFrame::OnToggleVerticalSync(wxCommandEvent &event) {
  m_syncVertical = event.IsChecked();
}

void DiffFrame::OnSearch(wxCommandEvent &WXUNUSED(event)) {
  const wxString query = m_searchCtrl->GetValue();
  if (query.IsEmpty()) {
    for (auto ws : m_worksheets) ws->ClearSelection();
    return;
  }
  SearchPanes(query, true, true);
}

void DiffFrame::OnSearchEnter(wxCommandEvent &WXUNUSED(event)) {
  // wxEVT_TEXT_ENTER carries no modifier state, so ask the keyboard.
  FindNext(!wxGetKeyState(WXK_SHIFT));
}

void DiffFrame::OnFindNext(wxCommandEvent &WXUNUSED(event)) { FindNext(true); }

void DiffFrame::OnFindPrev(wxCommandEvent &WXUNUSED(event)) { FindNext(false); }

void DiffFrame::OnFocusSearch(wxCommandEvent &WXUNUSED(event)) {
  m_searchCtrl->SetFocus();
  m_searchCtrl->SelectAll();
}

bool DiffFrame::FindNext(bool down) {
  const wxString query = m_searchCtrl->GetValue();
  if (query.IsEmpty())
    return false;
  return SearchPanes(query, down, false);
}

bool DiffFrame::SearchPanes(const wxString &query, bool down, bool incremental) {
  // Is this the UUID of a cell, as "Copy position (UUID)" copies it?
  wxString uuid = query.Strip(wxString::both).Lower();
  if (uuid.StartsWith(wxS("{")) && uuid.EndsWith(wxS("}")))
    uuid = uuid.Mid(1, uuid.Length() - 2);
  if (!uuid.IsEmpty())
    for (size_t i = 0; i < m_diffEntries.size(); ++i)
      for (size_t j = 0; j < m_worksheets.size(); ++j) {
        const GroupCell *cell = m_diffEntries[i].cells[j];
        if (cell && cell->GetUUID().Lower() == uuid) {
          SetCurrentDiff(static_cast<int>(i));
          return true;
        }
      }

  // Search the input cells, starting with the pane that holds the last match.
  // A pane's own search wraps around, so normally that pane is the only one
  // searched; the others are only tried if it contains no match at all.
  if (m_searchPane >= m_worksheets.size())
    m_searchPane = 0;
  for (size_t n = 0; n < m_worksheets.size(); ++n) {
    const size_t idx = (m_searchPane + n) % m_worksheets.size();
    Worksheet *ws = m_worksheets[idx];
    if (incremental) {
      // A match selects the matched text and leaves the caret at its far end.
      // Searching on from there whenever another letter is typed would skip
      // the match that just grew by that letter, so search from its near end.
      if (EditorCell *editor = ws->GetActiveCell())
        editor->CaretToPosition(down ? editor->SelectionLeft()
                                     : editor->SelectionRight());
    }
    if (ws->FindNext(query, down, true, true, false, false)) {
      m_searchPane = idx;
      ws->ScrollToCaretIfNeeded();
      ws->ScrollToCellIfNeeded();
      ws->Refresh();
      ws->Update();
      // A programmatic scroll sends no scroll event, so bring the other panes
      // along by hand.
      SyncScrollFrom(static_cast<int>(idx), CurrentScrollY(idx));
      return true;
    }
  }
  return false;
}

Worksheet *DiffFrame::ActivePane() const {
  // A pane that has the keyboard focus wins over the one last clicked into.
  for (wxWindow *w = wxWindow::FindFocus(); w; w = w->GetParent())
    for (Worksheet *ws : m_worksheets)
      if (w == ws)
        return ws;
  if (m_activePane < m_worksheets.size() &&
      (m_worksheets[m_activePane]->CanCopy() ||
       m_worksheets[m_activePane]->GetActiveCell()))
    return m_worksheets[m_activePane];
  // Else the first pane that has something to copy.
  for (Worksheet *ws : m_worksheets)
    if (ws->CanCopy() || ws->GetActiveCell())
      return ws;
  return GetPane(m_activePane);
}

void DiffFrame::OnCopyCommand(wxCommandEvent &event) {
  const int id = event.GetId();
  // The accelerator table turns Ctrl+C into this command even when a text
  // field (the search field, a file name) has the focus.
  if (id == wxID_COPY) {
    if (auto *text = dynamic_cast<wxTextEntry *>(wxWindow::FindFocus())) {
      text->Copy();
      return;
    }
  }
  Worksheet *ws = ActivePane();
  if (!ws)
    return;
  if (id == wxID_COPY)
    ws->Copy();
  else if (id == EventIDs::popid_copy_link) {
    const wxString &link = ws->GetContextMenuLink();
    if (!link.empty() && wxTheClipboard->Open()) {
      wxTheClipboard->SetData(new wxm::ClipboardTextDataObject(link));
      wxTheClipboard->Close();
    }
  }
  else if (id == EventIDs::menu_copy_uuid) {
    // Unlike the main window this doesn't give a cell without a UUID a new
    // one: the files aren't saved from here, so it would lead nowhere.
    const Cell *cell = ws->GetSelectionStart();
    if (cell && !cell->GetUUID().empty() && wxTheClipboard->Open()) {
      wxTheClipboard->SetData(new wxm::ClipboardTextDataObject(cell->GetUUID()));
      wxTheClipboard->Close();
    }
  }
  else if (id == EventIDs::popid_copy_csv)
    ws->CopyCSV();
  else if (!ws->CanCopy())
    return;
  else if (id == EventIDs::popid_copy_matlab)
    ws->CopyMatlab();
  else if (id == EventIDs::popid_copy_fricas)
    ws->CopyFriCAS();
  else if (id == EventIDs::popid_copy_tex)
    ws->CopyTeX();
  else if (id == EventIDs::popid_copy_typst)
    ws->CopyTypst();
  else if (id == EventIDs::popid_copy_text)
    ws->CopyText();
  else if (id == EventIDs::popid_copy_mathml)
    ws->CopyMathML();
  else if (id == EventIDs::popid_copy_image)
    ws->CopyBitmap();
  else if (id == EventIDs::popid_copy_animation)
    ws->CopyAnimation();
  else if (id == EventIDs::popid_copy_svg)
    ws->CopySVG();
#if wxUSE_ENH_METAFILE
  else if (id == EventIDs::popid_copy_emf)
    ws->CopyEMF();
#endif
  else if (id == EventIDs::popid_copy_rtf)
    ws->CopyRTF();
  else if (id == EventIDs::popid_copy_html)
    ws->CopyHTML();
}

void DiffFrame::OnSelectAll(wxCommandEvent &WXUNUSED(event)) {
  if (auto *text = dynamic_cast<wxTextEntry *>(wxWindow::FindFocus())) {
    text->SelectAll();
    return;
  }
  if (Worksheet *ws = ActivePane()) {
    ws->SelectAll();
    ws->Refresh();
  }
}

void DiffFrame::OnSearchCancel(wxCommandEvent &WXUNUSED(event)) {
  m_searchCtrl->SetValue(wxEmptyString);
  for (auto ws : m_worksheets) {
      ws->ClearSelection();
  }
}

void DiffFrame::OnScroll(wxScrollWinEvent &event) {
  // Prevent recursive calls when we manually scroll other worksheets
  if (m_syncing) return;
  
  Worksheet* ws_src = dynamic_cast<Worksheet*>(event.GetEventObject());
  if (!ws_src) { event.Skip(); return; }
  
  // Identify which worksheet triggered the scroll
  int src_idx = -1;
  for (size_t i = 0; i < m_worksheets.size(); ++i) {
      if (m_worksheets[i] == ws_src) { src_idx = (int)i; break; }
  }
  if (src_idx == -1) { event.Skip(); return; }

  // Let the worksheet scroll, too
  event.Skip();

  const bool horizontal = event.GetOrientation() == wxHORIZONTAL;
  if (!(horizontal ? m_syncHorizontal : m_syncVertical))
    return;

  // Only the events of the scrollbar's thumb say where they scroll to: all
  // others carry position 0, which must not be mistaken for the top.
  if ((event.GetEventType() == wxEVT_SCROLLWIN_THUMBTRACK) ||
      (event.GetEventType() == wxEVT_SCROLLWIN_THUMBRELEASE)) {
    if (horizontal)
      SyncHorizontalScrollFrom(src_idx, event.GetPosition());
    else {
      int ux = 0, uy = 0;
      ws_src->GetScrollPixelsPerUnit(&ux, &uy);
      const int maxTop =
        std::max(0, ws_src->GetVirtualSize().y - ws_src->GetClientSize().y + uy - 1);
      SyncScrollFrom(src_idx, std::clamp(event.GetPosition() * uy, 0, maxTop));
    }
    return;
  }

  // For lines, pages, top and bottom: ask the worksheet where it scrolled to,
  // once it has.
  CallAfter([this, src_idx, horizontal] {
    if (src_idx >= static_cast<int>(m_worksheets.size()))
      return;
    if (horizontal)
      SyncHorizontalScrollFrom(src_idx, m_worksheets[src_idx]->GetViewStart().x);
    else
      SyncScrollFrom(src_idx, CurrentScrollY(static_cast<size_t>(src_idx)));
  });
}

void DiffFrame::SyncHorizontalScrollFrom(int src_idx, int x) {
  if (m_syncing || !m_syncHorizontal)
    return;
  m_syncing = true;
  for (size_t i = 0; i < m_worksheets.size(); ++i)
    if (i != static_cast<size_t>(src_idx))
      m_worksheets[i]->Scroll(x, -1);
  m_syncing = false;
}

void DiffFrame::SyncScrollFrom(int src_idx, int y_new_src) {
  if (m_syncing) return;
  if (!m_syncVertical) return;
  if (src_idx < 0 || src_idx >= static_cast<int>(m_worksheets.size())) return;
  int y_old_src = m_lastScrollY[src_idx];
  
  // If position hasn't changed, nothing to do
  if (y_new_src == y_old_src) return;

  m_syncing = true;

  // Ensure all worksheets have updated their cell positions
  for (auto ws : m_worksheets) ws->RecalculateIfNeeded();

  // Collect the per-diff-entry top coordinates of the source worksheet's cells.
  std::vector<int> srcTops(m_diffEntries.size());
  for (size_t k = 0; k < m_diffEntries.size(); ++k) {
    GroupCell *cell = m_diffEntries[k].cells[src_idx];
    srcTops[k] = cell ? cell->GetRect().y : DIFFSYNC_NO_CELL;
  }

  // Scroll every other worksheet to keep it aligned with the source. A single
  // top-anchored rule handles both scroll directions; the geometry lives in the
  // GUI-free, unit-tested ComputeSyncedScrollY() (see DiffScrollSync.h).
  for (size_t j = 0; j < m_worksheets.size(); ++j) {
    if (j == static_cast<size_t>(src_idx)) continue;
    std::vector<int> otherTops(m_diffEntries.size());
    for (size_t k = 0; k < m_diffEntries.size(); ++k) {
      GroupCell *cell = m_diffEntries[k].cells[j];
      otherTops[k] = cell ? cell->GetRect().y : DIFFSYNC_NO_CELL;
    }
    const int target = ComputeSyncedScrollY(srcTops, otherTops, y_new_src);
    if (target != DIFFSYNC_NO_CELL) {
      int ux_other, uy_other;
      m_worksheets[j]->GetScrollPixelsPerUnit(&ux_other, &uy_other);
      if (uy_other > 0) {
        // Freeze/Thaw around the programmatic scroll so Windows does not paint an
        // intermediate frame scrolled to the top before it settles at the target
        // (the synced pane otherwise visibly flashes back to the start). Harmless
        // on platforms that don't have the issue.
        m_worksheets[j]->Freeze();
        m_worksheets[j]->Scroll(-1, target / uy_other);
        m_worksheets[j]->Thaw();
      }
    }
  }

  // Finalize: Record the actual scroll positions of all worksheets
  for (size_t i = 0; i < m_worksheets.size(); ++i) {
      int x, y;
      m_worksheets[i]->GetViewStart(&x, &y);
      int _, uy_i;
      m_worksheets[i]->GetScrollPixelsPerUnit(&_, &uy_i);
      m_lastScrollY[i] = y * uy_i;
  }

  m_syncing = false;
}

static std::unique_ptr<GroupCell> LoadTree(const wxString &file, Configuration *config) {
    if (file.Lower().EndsWith(wxS(".wxm"))) {
      wxTextFile text(file);
      if (text.Open()) {
        return Format::ParseWXMFile(text, config);
      }
    } else if (file.Lower().EndsWith(wxS(".wxmx"))) {
        wxXmlDocument xmldoc;
        const wxm::FreeXmlTreeOnExit free_xmldoc(xmldoc);
        wxFileInputStream wxmxFile(file);
        if (!wxmxFile.IsOk()) return nullptr;
        wxZipInputStream wxmxContents(wxmxFile);
        while (wxZipEntry *entry = wxmxContents.GetNextEntry()) {
            if (entry->GetName() == wxS("content.xml")) {
                xmldoc.Load(wxmxContents);
                delete entry;
                break;
            }
            delete entry;
        }
        if (xmldoc.IsOk()) {
            MathParser parser(config, file);
            return parser.CreateTreeFromXMLNode(xmldoc.GetRoot());
        }
    }
    return nullptr;
}

void DiffFrame::LoadFiles(const wxArrayString &WXUNUSED(files)) {
}

/**
 * @brief Coordinates the cell-by-cell alignment of multiple files.
 *
 * This method:
 * 1. Loads the cell trees for each file.
 * 2. Extracts UUIDs for matching.
 * 3. Performs multi-way alignment (supporting 2 or 3 files).
 * 4. Populates the worksheets with either matched cells (highlighted if 
 *    content differs) or SpacerGroupCells for gaps.
 */
namespace {
// Flattens a cell list into the diff's comparison sequence, recursing into
// each cell's folded (hidden) subtree right after the cell itself - the same
// document order TreeToWXM()/ToXML() serialize a fold in. Folded content used
// to be invisible to the diff viewer entirely (a plain OnList() walk never
// follows GetHiddenTree()), so a worksheet that differed only inside a
// collapsed section showed up as identical. Flattening means the rebuilt diff
// worksheets always show folded cells expanded - there is no equivalent of
// "still folded, but flagged as containing a change" without much more work,
// and expanded-but-highlighted is the more useful default for reviewing a
// change anyway.
void CollectCellsWithHidden(GroupCell *tree, std::vector<GroupCell *> &cells,
                            std::vector<Diff::CellMatchData> &matchData) {
  for (auto &c : OnList(tree)) {
    cells.push_back(&c);
    Diff::CellMatchData md;
    md.uuid = c.GetUUID();
    md.type = c.GetGroupType();
    auto ed = c.GetEditable();
    if (ed) md.content = ed->GetValue();
    matchData.push_back(std::move(md));
    if (c.GetHiddenTree())
      CollectCellsWithHidden(c.GetHiddenTree(), cells, matchData);
  }
}

bool SameData(const wxMemoryBuffer &a, const wxMemoryBuffer &b) {
  return (a.GetDataLen() == b.GetDataLen()) &&
    ((a.GetDataLen() == 0) ||
     (memcmp(a.GetData(), b.GetData(), a.GetDataLen()) == 0));
}

/*! The image an image cell shows; nullptr if it has none

  Starts with the label slot, as that is where output without a label keeps its
  first cell. */
const ImgCellBase *FindImage(const GroupCell *group) {
  for (const Cell &cell : OnList(group->GetLabel()))
    if (const auto *image = dynamic_cast<const ImgCellBase *>(&cell))
      return image;
  return nullptr;
}

/*! Do two cells differ in something that isn't their text?

  True if they are of different types or if the image or the attached file that
  is their content isn't the same. The output of code cells isn't compared.
*/
bool ContentDiffers(const GroupCell *a, const GroupCell *b) {
  if (a->GetGroupType() != b->GetGroupType())
    return true;
  if (a->GetGroupType() == GC_TYPE_ATTACHMENT) {
    const AttachmentCell *fileA = a->GetAttachment();
    const AttachmentCell *fileB = b->GetAttachment();
    if (!fileA || !fileB)
      return fileA != fileB;
    return (fileA->GetFileName() != fileB->GetFileName()) ||
      !SameData(fileA->GetData(), fileB->GetData());
  }
  if (a->GetGroupType() == GC_TYPE_IMAGE) {
    const ImgCellBase *imageA = FindImage(a);
    const ImgCellBase *imageB = FindImage(b);
    if (!imageA || !imageB)
      return imageA != imageB;
    const std::shared_ptr<Image> dataA = imageA->GetDisplayedImage();
    const std::shared_ptr<Image> dataB = imageB->GetDisplayedImage();
    if (!dataA || !dataB)
      return dataA != dataB;
    return !SameData(dataA->GetCompressedImage(), dataB->GetCompressedImage());
  }
  return false;
}
} // namespace

void DiffFrame::AlignCells() {
  size_t numFiles = m_worksheets.size();
  if (numFiles < 2) return;

  std::vector<std::unique_ptr<GroupCell>> sourceTrees;
  std::vector<std::vector<GroupCell*>> cellLists;
  std::vector<std::vector<Diff::CellMatchData>> matchDataLists;

  // Extract cell structure and metadata from each file
  for (size_t i = 0; i < numFiles; ++i) {
      // Parse with the per-worksheet Configuration (whose worksheet pointer the
      // Worksheet ctor set), not the app-wide m_configuration (which has no
      // worksheet in --diff mode). Otherwise the cells' GetWorksheet() returns
      // null -> assert in debug, null-deref of GetCellPointers() in release.
      sourceTrees.push_back(LoadTree(m_worksheets[i]->GetCurrentFile(),
                                     m_worksheetConfigurations[i].get()));
      std::vector<GroupCell*> cells;
      std::vector<Diff::CellMatchData> matchData;
      if (sourceTrees.back())
          CollectCellsWithHidden(sourceTrees.back().get(), cells, matchData);
      cellLists.push_back(std::move(cells));
      matchDataLists.push_back(std::move(matchData));
  }

  // finalAlignment will contain rows of indices into each tree
  std::vector<std::vector<int>> finalAlignment; 

  if (numFiles == 2) {
      int threshold = Diff::FindOptimalThreshold(matchDataLists[0], matchDataLists[1]);
      auto a = Diff::Align2(matchDataLists[0], matchDataLists[1], threshold);
      for (auto const &p : a) {
          finalAlignment.push_back({p.first, p.second});
      }
  } else if (numFiles == 3) {
      // For 3-way diff, we perform a 2-step alignment
      int t12 = Diff::FindOptimalThreshold(matchDataLists[0], matchDataLists[1]);
      auto a12 = Diff::Align2(matchDataLists[0], matchDataLists[1], t12);
      
      // Create a "merged" metadata sequence for comparison with file 3
      std::vector<Diff::CellMatchData> matchData12;
      for (auto const &p : a12) {
          if (p.first != -1) matchData12.push_back(matchDataLists[0][p.first]);
          else matchData12.push_back(matchDataLists[1][p.second]);
      }
      
      int t123 = Diff::FindOptimalThreshold(matchData12, matchDataLists[2]);
      auto a123 = Diff::Align2(matchData12, matchDataLists[2], t123);
      
      int idx12 = 0;
      for (auto const &p : a123) {
          if (p.first != -1) {
              finalAlignment.push_back({a12[idx12].first, a12[idx12].second, p.second});
              idx12++;
          } else {
              finalAlignment.push_back({-1, -1, p.second});
          }
      }
  }

  // Clear existing worksheet content and rebuild using the alignment
  for (auto ws : m_worksheets) ws->DestroyTree();

  m_diffEntries.clear();
  std::vector<CellListBuilder<GroupCell>> builders(numFiles);
  for (auto const &row : finalAlignment) {
      // Calculate the maximum height for this "row" of cells
      std::vector<wxCoord> heights;
      for (size_t i = 0; i < numFiles; ++i) {
          if (row[i] != -1) {
              cellLists[i][row[i]]->Recalculate(m_configuration->GetDefaultFontSize());
              heights.push_back(cellLists[i][row[i]]->GetHeight());
          }
      }
      wxCoord maxHeight = heights.empty() ? 0 : *std::ranges::max_element(heights);

      DiffEntry entry = { {nullptr, nullptr, nullptr} };
      for (size_t i = 0; i < numFiles; ++i) {
          if (row[i] != -1) {
              // Cell exists in this file: Insert a copy
              std::unique_ptr<Cell> anyCopy = cellLists[i][row[i]]->Copy(nullptr);
              if (dynamic_cast<GroupCell *>(anyCopy.get()) == nullptr)
                continue; // A GroupCell's copy is a GroupCell; only paranoia.
              auto copy = std::unique_ptr<GroupCell>(static_cast<GroupCell *>(anyCopy.release()));
              // GroupCell's copy ctor deep-copies a hidden (folded) subtree
              // too, but CollectCellsWithHidden() already flattened this
              // cell's own hidden children into their own rows above -
              // keeping the copy's would duplicate that content.
              copy->UnhideTree();
              // A copy gets no UUID, but here it stands for the original.
              copy->SetUUID(cellLists[i][row[i]]->GetUUID());

              // Check if the cell content differs from any of the matching cells
              // in other files, and collect the intra-cell ranges that differ
              // (the parts of this cell's text the other file's cell lacks).
              bool modified = false;
              std::vector<Diff::CharRange> inlineRanges;
              for (size_t j = 0; j < numFiles; ++j) {
                  if (i != j) {
                      if (row[j] == -1) {
                          // Matching cell doesn't exist in file j
                          modified = true;
                      } else {
                          if (ContentDiffers(cellLists[i][row[i]], cellLists[j][row[j]]))
                              modified = true;
                          // Check if textual content differs
                          auto ed1 = cellLists[i][row[i]]->GetEditable();
                          auto ed2 = cellLists[j][row[j]]->GetEditable();
                          if (ed1 && ed2) {
                              // '\r' is a soft-wrap marker occupying a space's
                              // position: normalizing keeps the compare honest
                              // and the diff ranges valid however either cell
                              // is later wrapped (the swap is in-place).
                              wxString v1 = ed1->GetValue();
                              wxString v2 = ed2->GetValue();
                              v1.Replace(wxS('\r'), wxS(' '));
                              v2.Replace(wxS('\r'), wxS(' '));
                              if (v1 != v2) {
                                  modified = true;
                                  std::vector<Diff::CharRange> mine, theirs;
                                  Diff::InlineDiff(v1, v2, mine, theirs);
                                  inlineRanges.insert(inlineRanges.end(),
                                                      mine.begin(), mine.end());
                              }
                          } else if (ed1 != ed2) {
                              modified = true;
                          }
                      }
                  }
              }
              if (modified) copy->SetHighlight(true);
              if (!inlineRanges.empty() && copy->GetEditable())
                  copy->GetEditable()->SetDiffHighlights(
                      Diff::MergeRanges(std::move(inlineRanges)));
              entry.cells[i] = builders[i].Append(std::move(copy));
          } else {
              // Gap in this file: Insert a SpacerGroupCell to maintain alignment.
              // Use this worksheet's Configuration (see the note in AlignCells)
              // so the spacer's GetWorksheet() is valid.
              entry.cells[i] = builders[i].Append(
                  std::make_unique<SpacerGroupCell>(m_worksheetConfigurations[i].get(), maxHeight));
          }
      }
      m_diffEntries.push_back(entry);
  }
  for (size_t i = 0; i < numFiles; ++i) {
      m_worksheets[i]->InsertGroupCells(builders[i].TakeHead());
  }
}


