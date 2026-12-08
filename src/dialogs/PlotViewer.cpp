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
  The viewer a double-click on a plot or image opens.
*/

#include "PlotViewer.h"
#include "Configuration.h"
#include "Image.h"
#include "cells/AnimationCell.h"
#include "cells/CellList.h"
#include "cells/GroupCell.h"
#include "cells/ImgCellBase.h"
#include <wx/dcbuffer.h>
#include <wx/display.h>
#include <algorithm>
#include <cmath>

namespace {
//! The title of a viewer showing this cell's image
wxString ViewerTitle(const ImgCellBase &cell) {
  if (const auto *animation = dynamic_cast<const AnimationCell *>(&cell))
    return wxString::Format(_("Animation, frame %i of %i"),
                            animation->GetDisplayedIndex() + 1,
                            animation->Length());
  if (cell.CanPopOut())
    return _("Plot");
  return _("Image");
}
} // namespace

PlotViewer::PlotViewer(wxWindow *parent, const ImgCellBase &image,
                       Configuration *config)
  : wxFrame(parent, wxID_ANY, ViewerTitle(image)),
    m_configuration(std::make_unique<Configuration>(*config)) {
  // The copy only provides colours: never write it back to the config file.
  m_configuration->MakeTemporary();

  // A copy of the image's data, not of the Image: an Image shares its parsed
  // SVG, and the one bitmap that caches, with its copies, so rendering it at
  // full-screen size would push the worksheet's own rendering out of it.
  if (const auto shown = image.GetDisplayedImage()) {
    m_image = std::make_unique<Image>(m_configuration.get(),
                                      shown->GetCompressedImage(),
                                      shown->GetExtension());
    m_imageSize = wxSize(static_cast<int>(m_image->GetOriginalWidth()),
                         static_cast<int>(m_image->GetOriginalHeight()));
  }

  m_canvas = new wxWindow(this, wxID_ANY);
  // Everything is painted by OnPaint(), which also clears the background.
  m_canvas->SetBackgroundStyle(wxBG_STYLE_PAINT);
  m_canvas->SetToolTip(_("F11 or double-click: full screen. Esc: close."));
  auto *sizer = new wxBoxSizer(wxVERTICAL);
  sizer->Add(m_canvas, 1, wxEXPAND);
  SetSizer(sizer);

  // As large as most of the screen, with the image's aspect ratio: the point
  // of the viewer is to see the plot larger than the worksheet shows it.
  int display = wxDisplay::GetFromWindow(parent ? parent : this);
  if (display == wxNOT_FOUND)
    display = 0;
  const wxRect screen =
    wxDisplay(static_cast<unsigned int>(display)).GetClientArea();
  wxSize size = FitInto(m_imageSize, wxSize(screen.width * 9 / 10,
                                            screen.height * 9 / 10)).GetSize();
  size.x = std::max(size.x, 300);
  size.y = std::max(size.y, 200);
  SetClientSize(size);
  Centre();

  m_canvas->Bind(wxEVT_PAINT, &PlotViewer::OnPaint, this);
  m_canvas->Bind(wxEVT_LEFT_DCLICK, &PlotViewer::OnDoubleClick, this);
  m_canvas->Bind(wxEVT_SIZE, &PlotViewer::OnSize, this);
  Bind(wxEVT_CHAR_HOOK, &PlotViewer::OnCharHook, this);
}

PlotViewer::~PlotViewer() {
  // The image refers to the configuration; let it go first.
  m_image.reset();
}

wxRect PlotViewer::FitInto(wxSize image, wxSize area) {
  if ((image.x <= 0) || (image.y <= 0) || (area.x <= 0) || (area.y <= 0))
    return wxRect();
  const double scale = std::min(static_cast<double>(area.x) / image.x,
                                static_cast<double>(area.y) / image.y);
  // Never 0 pixels in one direction, however extreme the aspect ratio.
  const int width = std::clamp(static_cast<int>(std::lround(image.x * scale)),
                               1, area.x);
  const int height = std::clamp(static_cast<int>(std::lround(image.y * scale)),
                                1, area.y);
  return wxRect((area.x - width) / 2, (area.y - height) / 2, width, height);
}

ImgCellBase *PlotViewer::ImageAt(const GroupCell *group, wxPoint point) {
  // Hidden output isn't drawn, so its cells' positions are stale.
  if (!group || group->IsHidden() || !group->ContainsPointOrOutput(point))
    return nullptr;
  // From the label slot on, not from GetOutput(): output without a label
  // keeps its first cell in that slot, and it is drawn just the same.
  for (Cell &cell : OnList(group->GetLabel())) {
    auto *image = dynamic_cast<ImgCellBase *>(&cell);
    if (image && image->ContainsPoint(point) && image->GetDisplayedImage() &&
        (image->GetOriginalWidth() > 0) && (image->GetOriginalHeight() > 0))
      return image;
  }
  return nullptr;
}

wxRect PlotViewer::GetImageRect() const {
  return FitInto(m_imageSize, m_canvas->GetClientSize());
}

wxBitmap PlotViewer::GetRenderedBitmap() {
  const wxRect rect = GetImageRect();
  if (!m_image || rect.IsEmpty())
    return wxBitmap();
  // Render at the screen's physical resolution: on a HiDPI screen a window
  // pixel is several screen pixels, and the point is a sharp image.
  const double scale = m_canvas->GetContentScaleFactor();
  const wxSize physical(std::max(1, static_cast<int>(std::lround(rect.width * scale))),
                        std::max(1, static_cast<int>(std::lround(rect.height * scale))));
  if (!m_rendered.IsOk() || (physical != m_renderedSize)) {
    m_rendered = m_image->BitmapAt(physical);
    m_renderedSize = physical;
    if (m_rendered.IsOk())
      m_rendered.SetScaleFactor(scale);
  }
  return m_rendered;
}

void PlotViewer::OnPaint(wxPaintEvent &WXUNUSED(event)) {
  wxAutoBufferedPaintDC dc(m_canvas);
  // The worksheet's background, so a plot with a transparent background looks
  // as it does there.
  dc.SetBackground(*(wxTheBrushList->FindOrCreateBrush(
                       m_configuration->DefaultBackgroundColor())));
  dc.Clear();
  const wxRect rect = GetImageRect();
  const wxBitmap bitmap = GetRenderedBitmap();
  if (!bitmap.IsOk())
    return;
  if (m_configuration->DrawImageBackdrop()) {
    dc.SetPen(*wxTRANSPARENT_PEN);
    dc.SetBrush(*(wxTheBrushList->FindOrCreateBrush(
                    m_configuration->GetColor(TS_IMAGE_BACKDROP))));
    dc.DrawRectangle(rect);
  }
  dc.DrawBitmap(bitmap, rect.GetTopLeft(), true);
}

void PlotViewer::OnSize(wxSizeEvent &event) {
  // The image is centred, so all of it moves when the window's size changes.
  m_canvas->Refresh();
  event.Skip();
}

void PlotViewer::OnCharHook(wxKeyEvent &event) {
  if (event.GetKeyCode() == WXK_ESCAPE) {
    if (IsFullScreen())
      ToggleFullScreen();
    else
      Close();
  }
  else if ((event.GetKeyCode() == WXK_F11) && !event.HasAnyModifiers())
    ToggleFullScreen();
  else
    event.Skip();
}

void PlotViewer::OnDoubleClick(wxMouseEvent &WXUNUSED(event)) {
  ToggleFullScreen();
}

void PlotViewer::ToggleFullScreen() {
  ShowFullScreen(!IsFullScreen());
}
