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
#include "Image.h"
#include "cells/AttachmentCell.h"
#include "cells/CellList.h"
#include "cells/EditorCell.h"
#include "cells/GroupCell.h"
#include "cells/ImgCellBase.h"
#include "cells/LabelCell.h"
#include "dialogs/PlotViewer.h"
#include "worksheet/Worksheet.h"
#include <wx/control.h>
#include <wx/dc.h>
#include <wx/filename.h>
#include <wx/menu.h>
#include <wx/settings.h>
#include <wx/sizer.h>
#include <wx/stattext.h>
#include <wx/stopwatch.h>
#include <wx/vlbox.h>
#include <algorithm>
#include <cmath>

namespace {
//! Menu ids of the attachment list's context menu; used only while it is open
enum { id_open = wxID_HIGHEST + 1, id_saveAs };

//! The image an ImgCellBase shows, if it has one with a size
std::shared_ptr<Image> ShownImage(const Cell *cell) {
  const auto *image = dynamic_cast<const ImgCellBase *>(cell);
  if (!image || (image->GetOriginalWidth() == 0) ||
      (image->GetOriginalHeight() == 0))
    return nullptr;
  return image->GetDisplayedImage();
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

/*! The list of thumbnails: each one centred, with its label below it

  A wxVListBox, which only draws the rows that are visible. wxListCtrl's icon
  view was tried first, but the generic one lays its icons out in rows that
  run off to the right of a narrow sidebar, and left a gap of several lines
  between an icon and its label.
*/
class ThumbnailList : public wxVListBox
{
public:
  explicit ThumbnailList(AttachmentsSidebar *sidebar)
    : wxVListBox(sidebar, wxID_ANY), m_sidebar(sidebar) {}

protected:
  void OnDrawItem(wxDC &dc, const wxRect &rect, size_t n) const override {
    if (n >= m_sidebar->m_images.size())
      return;
    const AttachmentsSidebar::Entry &entry = m_sidebar->m_images[n];
    const wxSize thumb = m_sidebar->m_thumbSize;
    const int margin = FromDIP(4);
    const wxRect thumbRect(rect.x + (rect.width - thumb.x) / 2, rect.y + margin,
                           thumb.x, thumb.y);
    if (entry.thumbnail.IsOk()) {
      // The thumbnail is drawn at its logical size (its scale factor says
      // how many of its pixels make one), centred where it is narrower.
      const wxSize size(static_cast<int>(entry.thumbnail.GetLogicalWidth()),
                        static_cast<int>(entry.thumbnail.GetLogicalHeight()));
      dc.DrawBitmap(entry.thumbnail,
                    thumbRect.x + (thumb.x - size.x) / 2,
                    thumbRect.y + (thumb.y - size.y) / 2, true);
    } else {
      // Not rendered yet: an empty frame where it will be
      dc.SetPen(wxPen(wxSystemSettings::GetColour(wxSYS_COLOUR_GRAYTEXT)));
      dc.SetBrush(*wxTRANSPARENT_BRUSH);
      dc.DrawRectangle(thumbRect);
    }
    dc.SetFont(GetFont());
    dc.SetTextForeground(IsSelected(n) ?
                         wxSystemSettings::GetColour(wxSYS_COLOUR_HIGHLIGHTTEXT) :
                         GetForegroundColour());
    const wxRect textRect(rect.x + margin, thumbRect.GetBottom() + margin,
                          rect.width - 2 * margin, dc.GetCharHeight());
    dc.DrawLabel(wxControl::Ellipsize(entry.label, dc, wxELLIPSIZE_END,
                                      textRect.width),
                 textRect, wxALIGN_CENTER_HORIZONTAL | wxALIGN_TOP);
  }

  wxCoord OnMeasureItem(size_t WXUNUSED(n)) const override {
    return m_sidebar->m_thumbSize.y + GetCharHeight() + FromDIP(12);
  }

private:
  AttachmentsSidebar *m_sidebar;
};

AttachmentsSidebar::AttachmentsSidebar(wxWindow *parent, Worksheet *worksheet,
                                       int id)
  : wxPanel(parent, id), m_worksheet(worksheet),
    m_thumbSize(FromDIP(wxSize(128, 96))) {
  auto *sizer = new wxBoxSizer(wxVERTICAL);

  // Shown instead of both sections while the worksheet has neither
  m_emptyHint = new wxStaticText(this, wxID_ANY, EmptyHintText());
  sizer->Add(m_emptyHint, wxSizerFlags().Expand().Border(wxALL));
  sizer->Add(m_attachmentHeading = new wxStaticText(this, wxID_ANY, _("Attached files")),
             wxSizerFlags().Border(wxLEFT | wxRIGHT | wxTOP));
  m_attachmentList = new wxListCtrl(this, wxID_ANY, wxDefaultPosition,
                                    FromDIP(wxSize(200, 80)),
                                    wxLC_REPORT | wxLC_NO_HEADER | wxLC_SINGLE_SEL);
  m_attachmentList->AppendColumn(wxEmptyString);
  sizer->Add(m_attachmentList, wxSizerFlags(1).Expand().Border(wxALL));

  sizer->Add(m_imageHeading = new wxStaticText(this, wxID_ANY, _("Plots and images")),
             wxSizerFlags().Border(wxLEFT | wxRIGHT));
  m_imageList = new ThumbnailList(this);
  sizer->Add(m_imageList, wxSizerFlags(3).Expand().Border(wxALL));
  SetSizer(sizer);
  ShowSections();
  // A static text doesn't wrap by itself; the sidebar is narrow.
  Bind(wxEVT_SIZE, [this](wxSizeEvent &event) {
    const int width = GetClientSize().x - FromDIP(10);
    if ((width > 0) && (width != m_emptyHintWidth)) {
      m_emptyHintWidth = width;
      m_emptyHint->SetLabel(EmptyHintText());
      m_emptyHint->Wrap(width);
    }
    event.Skip();
  });
  // Room for one thumbnail and its label beside the scrollbar: the frame
  // makes a sidebar's minimum size its default size, too.
  SetMinClientSize(wxSize(m_thumbSize.x + FromDIP(60), FromDIP(400)));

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
      // Keep a thumbnail we already have. Only a live cell matches: a
      // deleted one's CellPtr is null.
      for (const Entry &old : m_images)
        if (old.cell.get() == item.cell) {
          entry.thumbnail = old.thumbnail;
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
  m_imageList->SetItemCount(m_images.size());
  m_imageList->RefreshAll();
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
    if (!entry.thumbnail.IsOk() && entry.cell) {
      if (watch.Time() >= budgetMs)
        break;
      entry.thumbnail = RenderThumbnail(entry.cell.get());
      if (entry.thumbnail.IsOk())
        m_imageList->RefreshRow(m_nextThumbnail);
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
    m_images[static_cast<std::size_t>(n)].thumbnail.IsOk();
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
  const long n = event.GetIndex();
  if ((n < 0) || (static_cast<std::size_t>(n) >= m_attachments.size()) || !m_worksheet)
    return;
  const CellPtr<Cell> cell = m_attachments[static_cast<std::size_t>(n)].cell;
  wxMenu menu;
  menu.Append(id_open, _("Open Attachment"));
  menu.Append(id_saveAs, _("Save Attachment As..."));
  const int choice = GetPopupMenuSelectionFromUser(menu);
  // The worksheet may have changed while the menu was open.
  const auto *attachment = dynamic_cast<const AttachmentCell *>(cell.get());
  if (!attachment)
    return;
  if (choice == id_open)
    attachment->Open(m_worksheet->GetCurrentFile());
  else if (choice == id_saveAs)
    attachment->SaveAs(this, m_worksheet->GetCurrentFile());
}

void AttachmentsSidebar::OnImageActivated(wxCommandEvent &event) {
  const long n = event.GetSelection();
  if ((n < 0) || (static_cast<std::size_t>(n) >= m_images.size()) || !m_worksheet)
    return;
  if (const auto *image = dynamic_cast<const ImgCellBase *>(
        m_images[static_cast<std::size_t>(n)].cell.get()))
    m_worksheet->OpenPlotViewer(*image);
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
