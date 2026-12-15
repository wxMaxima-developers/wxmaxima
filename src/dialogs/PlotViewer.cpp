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
#include <iterator>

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

  m_isSvg = m_image && (m_image->GetExtension() == wxS("svgz"));
  m_isPlot = image.CanPopOut();

  // A panel, so the buttons get the dialog background on every platform.
  auto *panel = new wxPanel(this, wxID_ANY);
  auto *buttons = new wxBoxSizer(wxHORIZONTAL);
  // Why enlarging a plot may not make it smoother, where users look for it.
  const wxString plotNote = m_isPlot ?
    wxString(wxS("\n")) +
    _("Enlarging a plot shows no more points than it was computed with: for "
      "more detail, plot it again with a larger nticks or adapt_depth.") :
    wxString();
  const struct {
    wxString label;
    wxString tooltip;
  } fitButtons[] = {
    {_("Fit &window"), _("Show all of the image, as large as the window allows (F)")},
    {_("Fit wi&dth"),
     _("Make the image as wide as the window and scroll up and down (W)") + plotNote},
    {_("Fit &height"),
     _("Make the image as tall as the window and scroll sideways, e.g. for a "
       "plot much wider than high (H)") + plotNote}
  };
  for (std::size_t i = 0; i < std::size(fitButtons); i++) {
    m_fitButtons[i] = new wxToggleButton(panel, wxID_ANY, fitButtons[i].label);
    m_fitButtons[i]->SetToolTip(fitButtons[i].tooltip);
    m_fitButtons[i]->Bind(wxEVT_TOGGLEBUTTON, [this, i](wxCommandEvent &) {
      SetFitMode(static_cast<FitMode>(i));
      // Back to the canvas, so the arrow keys scroll it.
      m_canvas->SetFocus();
    });
    buttons->Add(m_fitButtons[i], wxSizerFlags().Border(wxALL, 3));
  }
  m_fitButtons[0]->SetValue(true);

  m_canvas = new wxScrolled<wxWindow>(panel, wxID_ANY);
  // Everything is painted by OnPaint(), which also clears the background.
  m_canvas->SetBackgroundStyle(wxBG_STYLE_PAINT);
  m_canvas->SetToolTip(_("F11 or double-click: full screen. Esc: close."));
  m_canvas->SetScrollRate(10, 10);
  m_canvas->ShowScrollbars(wxSHOW_SB_NEVER, wxSHOW_SB_NEVER);
  auto *sizer = new wxBoxSizer(wxVERTICAL);
  sizer->Add(buttons);
  sizer->Add(m_canvas, wxSizerFlags(1).Expand());
  panel->SetSizer(sizer);
  CreateStatusBar();

  // As large as most of the screen, with the image's aspect ratio: the point
  // of the viewer is to see the plot larger than the worksheet shows it.
  int display = wxDisplay::GetFromWindow(parent ? parent : this);
  if (display == wxNOT_FOUND)
    display = 0;
  const wxRect screen =
    wxDisplay(static_cast<unsigned int>(display)).GetClientArea();
  // The buttons and the status bar take room the image doesn't get.
  const wxSize decoration(0, buttons->GetMinSize().y +
                          GetStatusBar()->GetSize().y);
  wxSize size = FitInto(m_imageSize, wxSize(screen.width * 9 / 10,
                                            screen.height * 9 / 10 -
                                            decoration.y)).GetSize() +
    decoration;
  size.x = std::max(size.x, std::max(300, buttons->GetMinSize().x));
  size.y = std::max(size.y, 200);
  SetClientSize(size);
  Centre();

  m_canvas->Bind(wxEVT_PAINT, &PlotViewer::OnPaint, this);
  m_canvas->Bind(wxEVT_LEFT_DCLICK, &PlotViewer::OnDoubleClick, this);
  m_canvas->Bind(wxEVT_SIZE, &PlotViewer::OnSize, this);
  m_canvas->Bind(wxEVT_MOUSEWHEEL, &PlotViewer::OnMouseWheel, this);
  Bind(wxEVT_CHAR_HOOK, &PlotViewer::OnCharHook, this);
  UpdateScrolling();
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

wxRect PlotViewer::Place(FitMode mode, wxSize image, wxSize area,
                         int maxSide, double maxArea) {
  if ((image.x <= 0) || (image.y <= 0) || (area.x <= 0) || (area.y <= 0))
    return wxRect();
  if (mode == FitMode::window)
    return FitInto(image, area);
  double scale = (mode == FitMode::width) ?
    static_cast<double>(area.x) / image.x :
    static_cast<double>(area.y) / image.y;
  // Limit the bitmap this asks for.
  scale = std::min(scale, maxSide / static_cast<double>(std::max(image.x, image.y)));
  scale = std::min(scale, std::sqrt(maxArea / (static_cast<double>(image.x) * image.y)));
  const int width = std::max(1, static_cast<int>(std::lround(image.x * scale)));
  const int height = std::max(1, static_cast<int>(std::lround(image.y * scale)));
  // Centred in whichever direction it is smaller than the area; it starts at
  // the top or left edge in the direction it scrolls.
  return wxRect(std::max(0, (area.x - width) / 2),
                std::max(0, (area.y - height) / 2), width, height);
}

wxString PlotViewer::DetailHint(double zoom, bool isSvg, bool isPlot) {
  const int percent = static_cast<int>(std::lround(zoom * 100));
  wxString text = isPlot ?
    wxString::Format(_("Shown at %i%% of the size it was plotted at."), percent) :
    wxString::Format(_("Shown at %i%% of its original size."), percent);
  // Below this, enlarging doesn't make a missing detail noticeable.
  constexpr double noticeable = 1.5;
  if (zoom < noticeable)
    return text;
  text += wxS(" ");
  if (!isSvg && isPlot)
    text += _("A bitmap plot only gets blurrier when enlarged: \"Create "
              "scalable plots\" in the configuration or a larger wxplot_size "
              "give it more detail.");
  else if (!isSvg)
    text += _("Enlarging a bitmap adds no detail.");
  else if (isPlot)
    text += _("Curves still consist of the points they were computed at: if "
              "one looks jagged, plot it again with a larger nticks or "
              "adapt_depth (surfaces: grid, xu_grid, yv_grid).");
  else
    return text.Trim();
  return text;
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
  // Keep the bitmap within what the graphics system can allocate, counted in
  // physical pixels.
  const double scale = std::max(1.0, m_canvas->GetContentScaleFactor());
  return Place(m_fitMode, m_imageSize, m_canvas->GetClientSize(),
               static_cast<int>(32000 / scale), 64e6 / (scale * scale));
}

void PlotViewer::SetFitMode(FitMode mode) {
  m_fitMode = mode;
  for (std::size_t i = 0; i < std::size(m_fitButtons); i++)
    m_fitButtons[i]->SetValue(static_cast<FitMode>(i) == mode);
  // A scrollbar takes room from the other direction. Showing the one that is
  // needed always, and the other never, keeps the image's size from deciding
  // whether there is a scrollbar, which would decide the image's size.
  m_canvas->ShowScrollbars(
    (mode == FitMode::height) ? wxSHOW_SB_ALWAYS : wxSHOW_SB_NEVER,
    (mode == FitMode::width) ? wxSHOW_SB_ALWAYS : wxSHOW_SB_NEVER);
  m_wheelRemainder = 0;
  m_canvas->Scroll(0, 0);
  UpdateScrolling();
}

void PlotViewer::UpdateScrolling() {
  const wxRect rect = GetImageRect();
  const wxSize visible = m_canvas->GetClientSize();
  m_canvas->SetVirtualSize(std::max(rect.GetRight() + 1, visible.x),
                           std::max(rect.GetBottom() + 1, visible.y));
  UpdateStatus();
  m_canvas->Refresh();
}

wxString PlotViewer::GetStatusText() const {
  return GetStatusBar() ? GetStatusBar()->GetStatusText() : wxString();
}

void PlotViewer::UpdateStatus() {
  const wxRect rect = GetImageRect();
  if (!GetStatusBar() || rect.IsEmpty() || (m_imageSize.x <= 0))
    return;
  const wxString text =
    DetailHint(static_cast<double>(rect.width) / m_imageSize.x, m_isSvg, m_isPlot);
  // A hint too long for the window is shortened with an ellipsis, and the
  // status bar then shows all of it as its tooltip (wxSTB_SHOW_TIPS).
  SetStatusText(text);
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
  m_canvas->DoPrepareDC(dc);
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
  // The image is centred or fills a direction, so all of it moves when the
  // window's size changes.
  UpdateScrolling();
  event.Skip();
}

void PlotViewer::OnMouseWheel(wxMouseEvent &event) {
  // Fitted to the height there is nothing to scroll vertically, and a plot
  // much wider than high is read by scrolling sideways: let the ordinary
  // wheel do that, as a horizontal wheel or a touchpad already does.
  if ((m_fitMode != FitMode::height) ||
      (event.GetWheelAxis() != wxMOUSE_WHEEL_VERTICAL) ||
      (event.GetWheelDelta() <= 0)) {
    event.Skip();
    return;
  }
  // Turning the wheel towards the user (a negative rotation) scrolls on
  // towards the end, as it would scroll down. Counted in scroll units, of
  // which a wheel step scrolls as many as it scrolls lines; touchpads send
  // fractions of a step, which add up.
  m_wheelRemainder -= static_cast<double>(event.GetWheelRotation()) /
    event.GetWheelDelta() * event.GetLinesPerAction();
  const int units = static_cast<int>(m_wheelRemainder);
  if (units == 0)
    return;
  m_wheelRemainder -= units;
  m_canvas->Scroll(std::max(0, m_canvas->GetViewStart().x + units), -1);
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
  else if (!event.HasAnyModifiers() && (event.GetKeyCode() == 'F'))
    SetFitMode(FitMode::window);
  else if (!event.HasAnyModifiers() && (event.GetKeyCode() == 'W'))
    SetFitMode(FitMode::width);
  else if (!event.HasAnyModifiers() && (event.GetKeyCode() == 'H'))
    SetFitMode(FitMode::height);
  else
    event.Skip();
}

void PlotViewer::OnDoubleClick(wxMouseEvent &WXUNUSED(event)) {
  ToggleFullScreen();
}

void PlotViewer::ToggleFullScreen() {
  ShowFullScreen(!IsFullScreen());
}
