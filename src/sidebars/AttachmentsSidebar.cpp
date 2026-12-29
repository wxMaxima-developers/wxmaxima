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
  The "Attachments and Plots" sidebar. See AttachmentsSidebar.
*/

#include "AttachmentsSidebar.h"
#include "ClipboardText.h"
#include "Configuration.h"
#include "EventIDs.h"
#include "Image.h"
#include "cells/AttachmentCell.h"
#include "cells/CellList.h"
#include "cells/EditorCell.h"
#include "cells/GroupCell.h"
#include "cells/ImgCell.h"
#include "cells/ImgCellBase.h"
#include "cells/LabelCell.h"
#include "dialogs/PlotViewer.h"
#include "worksheet/Worksheet.h"
#include <wx/clipbrd.h>
#include <wx/control.h>
#include <wx/dc.h>
#include <wx/filename.h>
#include <wx/menu.h>
#include <wx/settings.h>
#include <wx/sizer.h>
#include <wx/stattext.h>
#include <wx/stopwatch.h>
#include <wx/dcbuffer.h>
#include <wx/image.h>
#include <wx/vscroll.h>
#include <algorithm>
#include <cmath>

namespace {
//! The text of a context menu entry
wxString ActionLabel(AttachmentsSidebar::Action action) {
  using Action = AttachmentsSidebar::Action;
  // Most of these are the worksheet's own context menu entries, word for
  // word, so that they need no new translations.
  switch (action) {
  case Action::Open: return _("Open Attachment");
  case Action::SaveAs: return _("Save Attachment As...");
  case Action::CopyImage: return _("Copy");
  case Action::CopyAnimation: return _("Copy Animation");
  case Action::SaveImage: return _("Save Image...");
  case Action::ShowEnlarged: return _("Show Enlarged");
  case Action::CopyFileName: return _("Copy File Name");
  case Action::CopyPath: return _("Copy File Path");
  case Action::CopyUuid: return _("Copy position (UUID)");
  }
  return {};
}

//! Is this one of the entries that copy a text?
bool CopiesText(AttachmentsSidebar::Action action) {
  using Action = AttachmentsSidebar::Action;
  return (action == Action::CopyFileName) || (action == Action::CopyPath) ||
    (action == Action::CopyUuid);
}

//! The image an ImgCellBase shows, if it has one with a size
std::shared_ptr<Image> ShownImage(const Cell *cell) {
  const auto *image = dynamic_cast<const ImgCellBase *>(cell);
  if (!image || (image->GetOriginalWidth() == 0) ||
      (image->GetOriginalHeight() == 0))
    return nullptr;
  return image->GetDisplayedImage();
}

/*! The image a still image's cell shows, which can be replaced by another one

  nullptr for an animation, whose image changes with every frame. */
std::shared_ptr<Image> StillImage(const Cell *cell) {
  return (cell && (cell->GetType() == MC_TYPE_IMAGE)) ? ShownImage(cell) : nullptr;
}

//! Appends the attachments and images of tree and its folded-away parts
void CollectInto(GroupCell *tree, std::vector<AttachmentsSidebar::Item> &items) {
  for (GroupCell &group : OnList(tree)) {
    if (group.GetGroupType() == GC_TYPE_ATTACHMENT) {
      if (AttachmentCell *attachment = group.GetAttachment())
        items.push_back({AttachmentsSidebar::Kind::Attachment, &group, attachment});
    } else {
      // From the label slot on, not from GetOutput(): output without a label
      // keeps its first cell (often the plot) in that slot.
      // GetType() first: it is a plain member, and this loop runs over every
      // output cell of the worksheet once a second while the sidebar is shown.
      for (Cell &cell : OnList(group.GetLabel()))
        if (((cell.GetType() == MC_TYPE_IMAGE) || (cell.GetType() == MC_TYPE_SLIDE)) &&
            ShownImage(&cell))
          items.push_back({AttachmentsSidebar::Kind::Image, &group, &cell});
    }
    if (group.GetHiddenTree())
      CollectInto(group.GetHiddenTree(), items);
  }
}
} // namespace

/*! The plots' thumbnails, in rows of AttachmentsSidebar::m_columns, each
    with its label below it

  A wxVScrolledWindow whose rows are rows of thumbnails: only the rows that
  are visible are drawn. It used to be a wxVListBox, one thumbnail per row,
  which can't show several side by side; and before that wxListCtrl's icon
  view, which the generic implementation lays out in rows running off to the
  right of a narrow sidebar, with a gap of several lines between an icon and
  its label.

  Like a list box it sends wxEVT_LISTBOX when a thumbnail is clicked or
  chosen with the keyboard, and wxEVT_LISTBOX_DCLICK on a double-click or
  Enter, with the thumbnail's number as the event's selection.
*/
class ThumbnailGrid : public wxVScrolledWindow
{
public:
  explicit ThumbnailGrid(AttachmentsSidebar *sidebar)
    : wxVScrolledWindow(sidebar, wxID_ANY, wxDefaultPosition, wxDefaultSize,
                        wxBORDER_THEME | wxWANTS_CHARS),
      m_sidebar(sidebar) {
    SetBackgroundStyle(wxBG_STYLE_PAINT);
    SetBackgroundColour(wxSystemSettings::GetColour(wxSYS_COLOUR_LISTBOX));
    Bind(wxEVT_PAINT, &ThumbnailGrid::OnPaint, this);
    Bind(wxEVT_LEFT_DOWN, &ThumbnailGrid::OnLeftDown, this);
    Bind(wxEVT_LEFT_DCLICK, &ThumbnailGrid::OnLeftDClick, this);
    Bind(wxEVT_KEY_DOWN, &ThumbnailGrid::OnKeyDown, this);
    Bind(wxEVT_CONTEXT_MENU, &ThumbnailGrid::OnContextMenu, this);
  }

  //! The space around a thumbnail
  int Margin() const { return FromDIP(4); }
  //! The height of a thumbnail's label
  int LabelHeight() const { return GetCharHeight(); }

  //! Call after the number of thumbnails or of columns changed
  void ItemsChanged() {
    const std::size_t columns = Columns();
    SetRowCount((m_sidebar->m_images.size() + columns - 1) / columns);
    if ((m_selection != wxNOT_FOUND) &&
        (static_cast<std::size_t>(m_selection) >= m_sidebar->m_images.size()))
      m_selection = wxNOT_FOUND;
    RefreshAll();
  }

  int GetSelection() const { return m_selection; }
  void SetSelection(int n) {
    if (n == m_selection)
      return;
    m_selection = n;
    Refresh();
  }

  //! Redraw thumbnail number n
  void RefreshItem(std::size_t n) { RefreshRow(n / Columns()); }

  //! The number of the thumbnail at a point, or wxNOT_FOUND
  int HitTest(wxPoint point) const {
    const int row = VirtualHitTest(point.y);
    if (row == wxNOT_FOUND)
      return wxNOT_FOUND;
    const int cellWidth = CellWidth();
    if (cellWidth <= 0)
      return wxNOT_FOUND;
    const int column = point.x / cellWidth;
    if (column >= static_cast<int>(Columns()))
      return wxNOT_FOUND;
    const std::size_t n = static_cast<std::size_t>(row) * Columns() +
      static_cast<std::size_t>(column);
    return (n < m_sidebar->m_images.size()) ? static_cast<int>(n) : wxNOT_FOUND;
  }

protected:
  wxCoord OnGetRowHeight(size_t WXUNUSED(row)) const override {
    return m_sidebar->m_thumbSize.y + LabelHeight() + 3 * Margin();
  }

private:
  std::size_t Columns() const {
    return static_cast<std::size_t>(std::max(1, m_sidebar->m_columns));
  }
  //! The width of one column; the columns share the whole width
  int CellWidth() const {
    return GetClientSize().x / static_cast<int>(Columns());
  }

  //! Draws a thumbnail rendered for another size scaled to the current one
  static wxBitmap Scaled(const wxBitmap &bitmap, wxSize size, double scale) {
    wxImage image = bitmap.ConvertToImage();
    image.Rescale(std::max(1, static_cast<int>(std::lround(size.x * scale))),
                  std::max(1, static_cast<int>(std::lround(size.y * scale))),
                  wxIMAGE_QUALITY_NORMAL);
    wxBitmap scaled(image);
    scaled.SetScaleFactor(scale);
    return scaled;
  }

  void DrawItem(wxDC &dc, const wxRect &rect, std::size_t n) const {
    const AttachmentsSidebar::Entry &entry = m_sidebar->m_images[n];
    const wxSize thumb = m_sidebar->m_thumbSize;
    const int margin = Margin();
    const bool selected = (static_cast<int>(n) == m_selection);
    if (selected) {
      dc.SetPen(*wxTRANSPARENT_PEN);
      dc.SetBrush(wxSystemSettings::GetColour(wxSYS_COLOUR_HIGHLIGHT));
      dc.DrawRectangle(rect);
    }
    const wxRect thumbRect(rect.x + (rect.width - thumb.x) / 2, rect.y + margin,
                           thumb.x, thumb.y);
    if (entry.thumbnail.IsOk()) {
      // The thumbnail is drawn at its logical size (its scale factor says
      // how many of its pixels make one), centred where it is narrower.
      wxSize size(static_cast<int>(entry.thumbnail.GetLogicalWidth()),
                  static_cast<int>(entry.thumbnail.GetLogicalHeight()));
      wxBitmap bitmap = entry.thumbnail;
      if (entry.renderedFor != thumb) {
        // Rendered for another size: shown scaled until it is rendered again
        size = PlotViewer::FitInto(size, thumb).GetSize();
        if (!size.IsFullySpecified() || (size.x <= 0) || (size.y <= 0))
          return;
        bitmap = Scaled(bitmap, size, GetContentScaleFactor());
      }
      dc.DrawBitmap(bitmap, thumbRect.x + (thumb.x - size.x) / 2,
                    thumbRect.y + (thumb.y - size.y) / 2, true);
    } else {
      // Not rendered yet: an empty frame where it will be
      dc.SetPen(wxPen(wxSystemSettings::GetColour(wxSYS_COLOUR_GRAYTEXT)));
      dc.SetBrush(*wxTRANSPARENT_BRUSH);
      dc.DrawRectangle(thumbRect);
    }
    dc.SetFont(GetFont());
    dc.SetTextForeground(wxSystemSettings::GetColour(
                           selected ? wxSYS_COLOUR_HIGHLIGHTTEXT : wxSYS_COLOUR_LISTBOXTEXT));
    const wxRect textRect(rect.x + margin, thumbRect.GetBottom() + margin,
                          rect.width - 2 * margin, LabelHeight());
    dc.DrawLabel(wxControl::Ellipsize(entry.label, dc, wxELLIPSIZE_END,
                                      textRect.width),
                 textRect, wxALIGN_CENTER_HORIZONTAL | wxALIGN_TOP);
  }

  void OnPaint(wxPaintEvent &WXUNUSED(event)) {
    wxAutoBufferedPaintDC dc(this);
    dc.SetBackground(wxBrush(GetBackgroundColour()));
    dc.Clear();
    const wxSize client = GetClientSize();
    const int cellWidth = CellWidth();
    const std::size_t columns = Columns();
    int y = 0;
    for (std::size_t row = GetVisibleRowsBegin();
         (row < GetVisibleRowsEnd()) && (y < client.y); row++) {
      const int height = OnGetRowHeight(row);
      for (std::size_t column = 0; column < columns; column++) {
        const std::size_t n = row * columns + column;
        if (n >= m_sidebar->m_images.size())
          break;
        DrawItem(dc, wxRect(static_cast<int>(column) * cellWidth, y,
                            cellWidth, height), n);
      }
      y += height;
    }
  }

  //! Select thumbnail n, scroll it into view and tell the sidebar
  void Choose(int n, wxEventType type) {
    if (n == wxNOT_FOUND)
      return;
    SetSelection(n);
    const std::size_t row = static_cast<std::size_t>(n) / Columns();
    if (!IsRowVisible(row))
      ScrollToRow(row);
    wxCommandEvent event(type, GetId());
    event.SetEventObject(this);
    event.SetInt(n);
    ProcessWindowEvent(event);
  }

  void OnLeftDown(wxMouseEvent &event) {
    SetFocus();
    Choose(HitTest(event.GetPosition()), wxEVT_LISTBOX);
  }

  void OnLeftDClick(wxMouseEvent &event) {
    Choose(HitTest(event.GetPosition()), wxEVT_LISTBOX_DCLICK);
  }

  //! A right-click, or the menu key: selects the thumbnail and shows its menu
  void OnContextMenu(wxContextMenuEvent &event) {
    int n = m_selection;
    // wxDefaultPosition: the menu key, which means the selected thumbnail
    if (event.GetPosition() != wxDefaultPosition)
      n = HitTest(ScreenToClient(event.GetPosition()));
    if (n == wxNOT_FOUND)
      return;
    SetFocus();
    Choose(n, wxEVT_LISTBOX);
    m_sidebar->ShowContextMenu(AttachmentsSidebar::Kind::Image, n);
  }

  void OnKeyDown(wxKeyEvent &event) {
    const int count = static_cast<int>(m_sidebar->m_images.size());
    if (count == 0) {
      event.Skip();
      return;
    }
    const int columns = static_cast<int>(Columns());
    int n = m_selection;
    switch (event.GetKeyCode()) {
    case WXK_LEFT: n = (n == wxNOT_FOUND) ? 0 : n - 1; break;
    case WXK_RIGHT: n = (n == wxNOT_FOUND) ? 0 : n + 1; break;
    case WXK_UP: n = (n == wxNOT_FOUND) ? 0 : n - columns; break;
    case WXK_DOWN: n = (n == wxNOT_FOUND) ? 0 : n + columns; break;
    case WXK_HOME: n = 0; break;
    case WXK_END: n = count - 1; break;
    case WXK_RETURN:
    case WXK_NUMPAD_ENTER:
      Choose(m_selection, wxEVT_LISTBOX_DCLICK);
      return;
    default:
      event.Skip();
      return;
    }
    if ((n >= 0) && (n < count) && (n != m_selection))
      Choose(n, wxEVT_LISTBOX);
  }

  AttachmentsSidebar *m_sidebar;
  int m_selection = wxNOT_FOUND;
};

AttachmentsSidebar::AttachmentsSidebar(wxWindow *parent, wxm::CurrentTarget<Worksheet> worksheet,
                                       int id)
  : wxPanel(parent, id), m_worksheet(std::move(worksheet)),
    m_thumbSize(FromDIP(wxSize(128, 96))) {
  auto *sizer = new wxBoxSizer(wxVERTICAL);

  // Shown instead of both sections while the worksheet has neither
  m_emptyHint = new wxStaticText(this, wxID_ANY, EmptyHintText());
  sizer->Add(m_emptyHint, wxSizerFlags().Expand().Border(wxALL));

  // The two sections: one above the other, or beside each other in a pane
  // much wider than tall (UpdateOrientation())
  m_sectionsSizer = new wxBoxSizer(wxVERTICAL);
  auto *attachmentSizer = new wxBoxSizer(wxVERTICAL);
  attachmentSizer->Add(m_attachmentHeading = new wxStaticText(this, wxID_ANY, _("Attached files")),
                       wxSizerFlags().Border(wxLEFT | wxRIGHT | wxTOP));
  m_attachmentList = new wxListCtrl(this, wxID_ANY, wxDefaultPosition,
                                    FromDIP(wxSize(150, 60)),
                                    wxLC_REPORT | wxLC_NO_HEADER | wxLC_SINGLE_SEL);
  m_attachmentList->AppendColumn(wxEmptyString);
  attachmentSizer->Add(m_attachmentList, wxSizerFlags(1).Expand().Border(wxALL));
  m_sectionsSizer->Add(attachmentSizer, wxSizerFlags(1).Expand());

  auto *imageSizer = new wxBoxSizer(wxVERTICAL);
  imageSizer->Add(m_imageHeading = new wxStaticText(this, wxID_ANY, _("Plots and images")),
                  wxSizerFlags().Border(wxLEFT | wxRIGHT | wxTOP));
  m_imageList = new ThumbnailGrid(this);
  imageSizer->Add(m_imageList, wxSizerFlags(1).Expand().Border(wxALL));
  m_sectionsSizer->Add(imageSizer, wxSizerFlags(3).Expand());
  sizer->Add(m_sectionsSizer, wxSizerFlags(1).Expand());
  SetSizer(sizer);
  ShowSections();
  Bind(wxEVT_SIZE, [this](wxSizeEvent &event) {
    // A static text doesn't wrap by itself; the sidebar is narrow.
    const int width = GetClientSize().x - FromDIP(10);
    if ((width > 0) && (width != m_emptyHintWidth)) {
      m_emptyHintWidth = width;
      m_emptyHint->SetLabel(EmptyHintText());
      m_emptyHint->Wrap(width);
    }
    UpdateOrientation();
    event.Skip();
  });
  m_imageList->Bind(wxEVT_SIZE, [this](wxSizeEvent &event) {
    UpdateThumbnailLayout();
    event.Skip();
  });
  // Small, so that the pane can be docked as a strip below the worksheet.
  // It opens at PreferredSize() instead (wxMaximaFrame).
  SetMinClientSize(FromDIP(wxSize(140, 140)));

  m_pollTimer.SetOwner(this);
  m_thumbnailTimer.SetOwner(this);
  Bind(wxEVT_TIMER, &AttachmentsSidebar::OnTimer, this);
  Bind(wxEVT_SHOW, &AttachmentsSidebar::OnShow, this);
  m_attachmentList->Bind(wxEVT_LIST_ITEM_SELECTED,
                         &AttachmentsSidebar::OnAttachmentSelected, this);
  m_attachmentList->Bind(wxEVT_LIST_ITEM_ACTIVATED,
                         &AttachmentsSidebar::OnAttachmentActivated, this);
  m_attachmentList->Bind(wxEVT_LIST_ITEM_RIGHT_CLICK,
                         &AttachmentsSidebar::OnAttachmentRightClick, this);
  m_imageList->Bind(wxEVT_LISTBOX, &AttachmentsSidebar::OnImageSelected, this);
  m_imageList->Bind(wxEVT_LISTBOX_DCLICK, &AttachmentsSidebar::OnImageActivated, this);
  m_attachmentList->Bind(wxEVT_SIZE, [this](wxSizeEvent &event) {
    m_attachmentList->SetColumnWidth(0, m_attachmentList->GetClientSize().x);
    event.Skip();
  });
}

AttachmentsSidebar::~AttachmentsSidebar() {
  m_pollTimer.Stop();
  m_thumbnailTimer.Stop();
}

std::vector<AttachmentsSidebar::Item> AttachmentsSidebar::Collect(GroupCell *tree) {
  std::vector<Item> items;
  if (tree)
    CollectInto(tree, items);
  return items;
}

void AttachmentsSidebar::SetActive(bool active) {
  if (active == m_active)
    return;
  m_active = active;
  if (m_active)
    UpdateIfChanged();
  ScheduleWork();
}

void AttachmentsSidebar::ScheduleWork() {
  if (!m_active) {
    m_pollTimer.Stop();
    m_thumbnailTimer.Stop();
    return;
  }
  if (!m_pollTimer.IsRunning())
    m_pollTimer.Start(pollIntervalMs);
  if ((m_nextThumbnail < m_images.size()) && !m_thumbnailTimer.IsRunning())
    m_thumbnailTimer.StartOnce(1);
}

void AttachmentsSidebar::OnShow(wxShowEvent &event) {
  // A docked pane is hidden by hiding its window. A floating one is hidden by
  // hiding its frame instead; wxMaximaFrame deactivates us for that.
  SetActive(event.IsShown());
  event.Skip();
}

void AttachmentsSidebar::OnTimer(wxTimerEvent &event) {
  // Shown as a pane, but not on screen right now (the window is minimized,
  // or not shown yet at startup): nothing to update for anybody. Closing the
  // pane deactivates us (wxMaximaFrame), so this check is all that runs here.
  if (!IsShownOnScreen())
    return;
  if (&event.GetTimer() == &m_pollTimer)
    UpdateIfChanged();
  else
    RenderPendingThumbnails(thumbnailBudgetMs);
  ScheduleWork();
}

bool AttachmentsSidebar::Differs(const std::vector<Item> &items) const {
  std::size_t attachments = 0;
  std::size_t images = 0;
  for (const Item &item : items) {
    const std::vector<Entry> &list =
      (item.kind == Kind::Attachment) ? m_attachments : m_images;
    std::size_t &index = (item.kind == Kind::Attachment) ? attachments : images;
    if (index >= list.size())
      return true;
    // A deleted cell's CellPtr is null, so this also catches a new cell that
    // was allocated where an old one used to be.
    const Entry &entry = list[index++];
    if ((entry.cell.get() != item.cell) || (entry.group.get() != item.group))
      return true;
    if ((item.kind == Kind::Image) && (entry.image.lock() != StillImage(item.cell)))
      return true;
  }
  return (attachments != m_attachments.size()) || (images != m_images.size());
}

bool AttachmentsSidebar::UpdateIfChanged() {
  if (!m_worksheet)
    return false;
  m_scanCount++;
  const std::vector<Item> items = Collect(m_worksheet->GetTree());
  if (!Differs(items))
    return false;
  Rebuild(items);
  return true;
}

void AttachmentsSidebar::Rebuild(const std::vector<Item> &items) {
  std::vector<Entry> attachments;
  std::vector<Entry> images;
  for (const Item &item : items) {
    Entry entry;
    entry.group = item.group;
    entry.cell = item.cell;
    if (item.kind == Kind::Image) {
      entry.label = ImageLabel(item.group, item.cell);
      entry.image = StillImage(item.cell);
      // Keep a thumbnail we already have. Only a live cell matches: a
      // deleted one's CellPtr is null.
      for (const Entry &old : m_images)
        if ((old.cell.get() == item.cell) && (old.image.lock() == entry.image.lock())) {
          entry.thumbnail = old.thumbnail;
          entry.renderedFor = old.renderedFor;
          break;
        }
      images.push_back(std::move(entry));
    } else
      attachments.push_back(std::move(entry));
  }

  m_ignoreSelection = true;
  m_attachmentList->Freeze();
  m_attachmentList->DeleteAllItems();
  for (std::size_t i = 0; i < attachments.size(); i++)
    m_attachmentList->InsertItem(static_cast<long>(i),
                                 AttachmentText(attachments[i].cell.get()));
  m_attachmentList->Thaw();

  m_attachments = std::move(attachments);
  m_images = std::move(images);
  m_nextThumbnail = 0;
  m_imageList->SetSelection(wxNOT_FOUND);
  m_imageList->ItemsChanged();
  m_ignoreSelection = false;
  ShowSections();
}

void AttachmentsSidebar::ShowSections() {
  const bool attachments = !m_attachments.empty();
  const bool images = !m_images.empty();
  bool changed = false;
  // wxWindow::Show() returns false if nothing changed: re-layout only if
  // a section actually appeared or disappeared.
  changed |= m_emptyHint->Show(!attachments && !images);
  changed |= m_attachmentHeading->Show(attachments);
  changed |= m_attachmentList->Show(attachments);
  changed |= m_imageHeading->Show(images);
  changed |= m_imageList->Show(images);
  if (changed)
    Layout();
}

bool AttachmentsSidebar::RenderPendingThumbnails(long budgetMs) {
  wxStopWatch watch;
  while (m_nextThumbnail < m_images.size()) {
    Entry &entry = m_images[m_nextThumbnail];
    if ((!entry.thumbnail.IsOk() || (entry.renderedFor != m_thumbSize)) && entry.cell) {
      if (watch.Time() >= budgetMs)
        break;
      const wxBitmap thumbnail = RenderThumbnail(entry.cell.get());
      // A failed rendering keeps the old one, if any, rather than none.
      if (thumbnail.IsOk()) {
        entry.thumbnail = thumbnail;
        entry.renderedFor = m_thumbSize;
        m_imageList->RefreshItem(m_nextThumbnail);
      } else if (!entry.thumbnail.IsOk())
        entry.renderedFor = m_thumbSize;
    }
    m_nextThumbnail++;
  }
  return m_nextThumbnail < m_images.size();
}

wxBitmap AttachmentsSidebar::RenderThumbnail(const Cell *cell) const {
  // ShownImage() already returns nullptr for anything but an ImgCellBase, but
  // Coverity can't see that (CID 514482): check the cast here, too.
  const auto *imgCell = dynamic_cast<const ImgCellBase *>(cell);
  if (!imgCell)
    return wxBitmap();
  const std::shared_ptr<Image> image = ShownImage(imgCell);
  if (!image)
    return wxBitmap();
  const wxRect area = PlotViewer::FitInto(
    wxSize(static_cast<int>(imgCell->GetOriginalWidth()),
           static_cast<int>(imgCell->GetOriginalHeight())),
    m_thumbSize);
  if (area.IsEmpty())
    return wxBitmap();
  const double scale = GetContentScaleFactor();
  wxBitmap thumbnail = image->BitmapAt(
    wxSize(std::max(1, static_cast<int>(std::lround(area.width * scale))),
           std::max(1, static_cast<int>(std::lround(area.height * scale)))));
  if (thumbnail.IsOk())
    thumbnail.SetScaleFactor(scale);
  return thumbnail;
}

wxString AttachmentsSidebar::AttachmentText(const Cell *cell) {
  const auto *attachment = dynamic_cast<const AttachmentCell *>(cell);
  if (!attachment)
    return wxEmptyString;
  return wxString::Format(
    wxS("%s (%s)"), attachment->GetFileName(),
    wxFileName::GetHumanReadableSize(
      wxULongLong(attachment->GetData().GetDataLen()), wxS("0"), 1));
}

wxString AttachmentsSidebar::ImageLabel(const GroupCell *group, const Cell *image) {
  if (const auto *imgCell = dynamic_cast<const ImgCellBase *>(image)) {
    const wxString fileName = imgCell->GetFileName();
    if (!fileName.IsEmpty())
      return fileName;
  }
  if (!group)
    return _("Image");
  // The label of the output line the image is on: the last label before it.
  wxString label;
  for (const Cell &cell : OnList(group->GetLabel())) {
    if (&cell == image)
      break;
    if (dynamic_cast<const LabelCell *>(&cell))
      label = cell.ToString();
  }
  label.Trim(true).Trim(false);
  if (label.StartsWith(wxS("(")) && label.EndsWith(wxS(")")))
    label = label.Mid(1, label.Length() - 2);
  if (!label.IsEmpty())
    return label;
  if (const EditorCell *input = group->GetEditable()) {
    wxString text = input->GetValue().BeforeFirst(wxS('\n'));
    text.Trim(true).Trim(false);
    constexpr std::size_t maxLength = 24;
    if (text.Length() > maxLength)
      text = text.Left(maxLength - 1) + wxString(wxUniChar(0x2026));
    if (!text.IsEmpty())
      return text;
  }
  return _("Image");
}

wxString AttachmentsSidebar::GetImageLabel(long n) const {
  if ((n < 0) || (static_cast<std::size_t>(n) >= m_images.size()))
    return wxEmptyString;
  return m_images[static_cast<std::size_t>(n)].label;
}

wxString AttachmentsSidebar::GetAttachmentText(long n) const {
  return m_attachmentList->GetItemText(n);
}

bool AttachmentsSidebar::HasThumbnail(long n) const {
  return (n >= 0) && (static_cast<std::size_t>(n) < m_images.size()) &&
    m_images[static_cast<std::size_t>(n)].thumbnail.IsOk() &&
    (m_images[static_cast<std::size_t>(n)].renderedFor == m_thumbSize);
}

void AttachmentsSidebar::GoTo(Kind kind, long n) {
  const std::vector<Entry> &list = (kind == Kind::Attachment) ? m_attachments : m_images;
  if ((n < 0) || (static_cast<std::size_t>(n) >= list.size()) || !m_worksheet)
    return;
  const Entry &entry = list[static_cast<std::size_t>(n)];
  GroupCell *group = entry.group.get();
  Cell *cell = entry.cell.get();
  if (!group || !cell)
    return;
  if (group->RevealHidden()) {
    m_worksheet->FoldOccurred();
    m_worksheet->RequestRecalculation();
  }
  if (!m_worksheet->GetTree() || !m_worksheet->GetTree()->Contains(group))
    return;
  m_worksheet->ScrolledAwayFromEvaluation(true);
  m_worksheet->SetSelection(cell);
  m_worksheet->ScheduleScrollToCell(cell, true);
  m_worksheet->RequestRedraw();
}

void AttachmentsSidebar::OnAttachmentSelected(wxListEvent &event) {
  if (!m_ignoreSelection)
    GoTo(Kind::Attachment, event.GetIndex());
}

void AttachmentsSidebar::OnImageSelected(wxCommandEvent &event) {
  // event.GetSelection(), not the list's: wxQt reports before it moves it.
  if (!m_ignoreSelection)
    GoTo(Kind::Image, event.GetSelection());
}

void AttachmentsSidebar::OnAttachmentActivated(wxListEvent &event) {
  const long n = event.GetIndex();
  if ((n < 0) || (static_cast<std::size_t>(n) >= m_attachments.size()) || !m_worksheet)
    return;
  if (const auto *attachment = dynamic_cast<const AttachmentCell *>(
        m_attachments[static_cast<std::size_t>(n)].cell.get()))
    attachment->Open(m_worksheet->GetCurrentFile());
}

void AttachmentsSidebar::OnAttachmentRightClick(wxListEvent &event) {
  ShowContextMenu(Kind::Attachment, event.GetIndex());
}

Cell *AttachmentsSidebar::EntryCell(Kind kind, long n) const {
  const std::vector<Entry> &list = (kind == Kind::Attachment) ? m_attachments : m_images;
  if ((n < 0) || (static_cast<std::size_t>(n) >= list.size()))
    return nullptr;
  const Entry &entry = list[static_cast<std::size_t>(n)];
  if (!entry.group)
    return nullptr;
  return entry.cell.get();
}

wxString AttachmentsSidebar::FileNameOf(const Cell *cell) {
  if (const auto *attachment = dynamic_cast<const AttachmentCell *>(cell))
    return attachment->GetFileName();
  if (const auto *image = dynamic_cast<const ImgCellBase *>(cell))
    return image->GetFileName();
  return {};
}

wxString AttachmentsSidebar::PathOf(const Cell *cell, const Configuration &config) {
  if (!config.SaveImgFileName())
    return {};
  if (const auto *image = dynamic_cast<const ImgCell *>(cell))
    return image->GetOrigImageFile();
  return {};
}

std::vector<AttachmentsSidebar::Action>
AttachmentsSidebar::ContextMenuActions(Kind kind, long n) const {
  std::vector<Action> actions;
  const Cell *cell = EntryCell(kind, n);
  if (!cell || !m_worksheet)
    return actions;
  if (kind == Kind::Attachment) {
    actions.push_back(Action::Open);
    actions.push_back(Action::SaveAs);
  } else {
    actions.push_back(Action::CopyImage);
    if (cell->GetType() == MC_TYPE_SLIDE)
      actions.push_back(Action::CopyAnimation);
    actions.push_back(Action::SaveImage);
    actions.push_back(Action::ShowEnlarged);
  }
  if (!FileNameOf(cell).IsEmpty())
    actions.push_back(Action::CopyFileName);
  if (!PathOf(cell, *m_worksheet->GetConfig()).IsEmpty())
    actions.push_back(Action::CopyPath);
  actions.push_back(Action::CopyUuid);
  return actions;
}

wxString AttachmentsSidebar::TextToCopy(Kind kind, long n, Action action) {
  Cell *cell = EntryCell(kind, n);
  if (!cell || !m_worksheet)
    return {};
  switch (action) {
  case Action::CopyFileName:
    return FileNameOf(cell);
  case Action::CopyPath:
    return PathOf(cell, *m_worksheet->GetConfig());
  case Action::CopyUuid: {
    // An attachment is saved by its group (AttachmentCell::ToXML() writes
    // nothing), so the group's UUID is the one that survives a save. An
    // image saves its own, which is what the worksheet's context menu
    // copies, too. Either is found by Worksheet::FindCellByUUID().
    Cell *named = cell;
    if (kind == Kind::Attachment)
      named = cell->GetGroup();
    if (!named)
      return {};
    if (named->GetUUID().IsEmpty()) {
      named->GenerateUUID();
      m_worksheet->SetSaved(false);
    }
    return named->GetUUID();
  }
  default:
    return {};
  }
}

bool AttachmentsSidebar::DoAction(Kind kind, long n, Action action) {
  Cell *cell = EntryCell(kind, n);
  if (!cell || !m_worksheet)
    return false;
  if (CopiesText(action)) {
    const wxString text = TextToCopy(kind, n, action);
    if (text.IsEmpty() || !wxTheClipboard->Open())
      return false;
    wxTheClipboard->SetData(new wxm::ClipboardTextDataObject(text));
    wxTheClipboard->Close();
    return true;
  }
  switch (action) {
  case Action::Open:
    if (const auto *attachment = dynamic_cast<const AttachmentCell *>(cell))
      return attachment->Open(m_worksheet->GetCurrentFile());
    return false;
  case Action::SaveAs:
    if (const auto *attachment = dynamic_cast<const AttachmentCell *>(cell))
      return attachment->SaveAs(this, m_worksheet->GetCurrentFile());
    return false;
  case Action::CopyImage:
    return cell->CopyToClipboard();
  case Action::ShowEnlarged:
    if (const auto *image = dynamic_cast<const ImgCellBase *>(cell)) {
      m_worksheet->OpenPlotViewer(*image);
      return true;
    }
    return false;
  case Action::CopyAnimation:
  case Action::SaveImage: {
    // Both work on the worksheet's selection, and saving an image is a
    // dialog the main window's menu handler owns: select the image, then
    // ask the main window to do what its own context menu would.
    GoTo(kind, n);
    if ((m_worksheet->GetSelectionStart() != cell) ||
        (m_worksheet->GetSelectionEnd() != cell))
      return false;
    if (action == Action::CopyAnimation)
      return m_worksheet->CopyAnimation();
    wxWindow *frame = wxGetTopLevelParent(m_worksheet);
    if (!frame)
      return false;
    wxCommandEvent save(wxEVT_MENU, EventIDs::popid_image);
    save.SetEventObject(this);
    return frame->GetEventHandler()->ProcessEvent(save);
  }
  default:
    return false;
  }
}

void AttachmentsSidebar::ShowContextMenu(Kind kind, long n) {
  const std::vector<Action> actions = ContextMenuActions(kind, n);
  if (actions.empty())
    return;
  // Remember the cell, not the number: the list may be rebuilt while the
  // menu is open (the worksheet changes, the poll timer keeps running).
  const CellPtr<Cell> cell(EntryCell(kind, n));
  wxMenu menu;
  // Menu ids only used while the menu is open: the action's position
  const int firstId = wxID_HIGHEST + 1;
  for (std::size_t i = 0; i < actions.size(); i++) {
    if ((i > 0) && CopiesText(actions[i]) && !CopiesText(actions[i - 1]))
      menu.AppendSeparator();
    menu.Append(firstId + static_cast<int>(i), ActionLabel(actions[i]));
  }
  const int choice = GetPopupMenuSelectionFromUser(menu);
  if ((choice < firstId) || (choice >= firstId + static_cast<int>(actions.size())))
    return;
  // Find the entry again; it may have moved or been deleted meanwhile.
  const std::vector<Entry> &list = (kind == Kind::Attachment) ? m_attachments : m_images;
  for (std::size_t i = 0; i < list.size(); i++)
    if (cell && (list[i].cell.get() == cell.get())) {
      DoAction(kind, static_cast<long>(i),
               actions[static_cast<std::size_t>(choice - firstId)]);
      return;
    }
}

void AttachmentsSidebar::OnImageActivated(wxCommandEvent &event) {
  const long n = event.GetSelection();
  if ((n < 0) || (static_cast<std::size_t>(n) >= m_images.size()) || !m_worksheet)
    return;
  if (const auto *image = dynamic_cast<const ImgCellBase *>(
        m_images[static_cast<std::size_t>(n)].cell.get()))
    m_worksheet->OpenPlotViewer(*image);
}

AttachmentsSidebar::ThumbnailLayout
AttachmentsSidebar::FitThumbnails(wxSize area, int labelHeight, int margin,
                                  int maxWidth, int minWidth) {
  // Thumbnails 4:3, each with margin around it and its label below it
  const auto heightOf = [](int width) { return width * 3 / 4; };
  const auto widthOf = [](int height) { return height * 4 / 3; };
  const int extraWidth = 2 * margin;
  const int extraHeight = labelHeight + 3 * margin;
  const int width = std::max(1, area.x);
  // Columns at most maxWidth wide, sharing the width
  int columns = std::max(1, (width + maxWidth + extraWidth - 1) / (maxWidth + extraWidth));
  int thumbWidth = width / columns - extraWidth;
  // A pane too low for a row of those: as tall as fits, as many as fit.
  // Not below minWidth, though: then it's better to scroll.
  const int fitHeight = area.y - extraHeight;
  if ((heightOf(thumbWidth) > fitHeight) && (widthOf(fitHeight) >= minWidth)) {
    thumbWidth = widthOf(fitHeight);
    columns = std::max(1, width / (thumbWidth + extraWidth));
  }
  // A narrow sidebar: one column as wide as there is, but not absurdly small
  thumbWidth = std::max(thumbWidth, 16);
  return {wxSize(thumbWidth, heightOf(thumbWidth)), columns};
}

void AttachmentsSidebar::UpdateThumbnailLayout() {
  const wxSize area = m_imageList->GetClientSize();
  if ((area.x <= 0) || (area.y <= 0))
    return;
  const ThumbnailLayout layout =
    FitThumbnails(area, m_imageList->LabelHeight(), m_imageList->Margin(),
                  FromDIP(maxThumbnailWidth), FromDIP(minThumbnailWidth));
  if ((layout.thumbnail == m_thumbSize) && (layout.columns == m_columns))
    return;
  m_columns = layout.columns;
  if (layout.thumbnail != m_thumbSize) {
    m_thumbSize = layout.thumbnail;
    // Every thumbnail is out of date now. They are shown scaled until the
    // sash stops moving and they are rendered again.
    m_nextThumbnail = 0;
    if (m_active)
      m_thumbnailTimer.StartOnce(resizeDelayMs);
  }
  m_imageList->ItemsChanged();
}

bool AttachmentsSidebar::IsHorizontal() const {
  return m_sectionsSizer->GetOrientation() == wxHORIZONTAL;
}

void AttachmentsSidebar::UpdateOrientation() {
  const wxSize size = GetClientSize();
  if ((size.x <= 0) || (size.y <= 0))
    return;
  // Docked above or below the worksheet. Some hysteresis, so that a pane
  // about as wide as the threshold doesn't flip back and forth.
  bool horizontal = IsHorizontal();
  if (size.x > 2 * size.y)
    horizontal = true;
  else if (size.x < 3 * size.y / 2)
    horizontal = false;
  if (horizontal == IsHorizontal())
    return;
  m_sectionsSizer->SetOrientation(horizontal ? wxHORIZONTAL : wxVERTICAL);
  Layout();
}

bool AttachmentsSidebar::AttachmentSectionShown() const {
  return m_attachmentList->IsShown();
}

bool AttachmentsSidebar::ImageSectionShown() const {
  return m_imageList->IsShown();
}

bool AttachmentsSidebar::EmptyHintShown() const {
  return m_emptyHint->IsShown();
}

wxString AttachmentsSidebar::EmptyHintText() {
  return _("This worksheet has no attached files, plots or images.");
}
