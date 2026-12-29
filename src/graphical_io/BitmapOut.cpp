// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//  Copyright (C) 2015-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file defines the class BitMap that renders math as bitmap.
*/

#include "BitmapOut.h"
#include "cells/Cell.h"
#include <algorithm>
#include <cmath>
#include <memory>
#include <wx/clipbrd.h>
#include <wx/filename.h>
// wxIMAGE_OPTION_PNG_DESCRIPTION
#include <wx/imagpng.h>

#define BM_FULL_WIDTH 1000

BitmapOut::BitmapOut(const Configuration * const *configuration, double scale)
  : m_cmn(configuration, BM_FULL_WIDTH, scale) {
  m_cmn.SetSize({10, 10});
  // A plain placeholder bitmap plus SetUserScale below: the same scale regime
  // Layout() uses for the real canvas, so cell measurement during PrepareLayout
  // and the final drawing agree. (Not CreateScaled, which would add a second
  // scale factor on top of the user scale -- see the comment in Layout().)
  m_bmp.Create(10, 10, 24);
  m_dc.SelectObject(m_bmp);
  m_dc.SetUserScale(scale, scale);
  m_dc.SetPen(wxNullPen);
  m_cmn.SetRecalculationContext(&m_dc);

  auto *config = m_cmn.GetConfiguration();
  config->SetRecalcContext(m_dc);
  config->SetCanvasSize(wxSize(BM_FULL_WIDTH, BM_FULL_WIDTH));
}

BitmapOut::BitmapOut(const Configuration * const *configuration,
                     std::unique_ptr<Cell> &&tree, double scale, long maxSize)
  : BitmapOut(configuration, scale) {
  Render(std::move(tree), maxSize);
}

BitmapOut::~BitmapOut() = default;

bool BitmapOut::Render(std::unique_ptr<Cell> &&tree, long int maxSize) {
  m_tree = std::move(tree);
  m_isOk = Layout(maxSize);
  return m_isOk;
}

bool BitmapOut::Layout(long int maxSize) {
  if(m_tree == nullptr)
    return false;

  if (!m_cmn.PrepareLayout(m_tree.get()))
    return false;

  auto scale = m_cmn.GetScale();
  auto size = m_cmn.GetScaledSize();

  // Bitmaps that are bigger than the available memory can lead to crashes within
  // MS Windows or the X server. The limit on the sides applies even if the
  // caller sets no maxSize: it used to be checked only together with
  // maxSize, so a large enough matrix asked for a bitmap of many gigabytes.
  if ((size.x >= 20000) || (size.y >= 20000) ||
      (maxSize >= 0 && (long)size.x * size.y >= maxSize))
    goto failed;

  // Allocate the canvas at the full *device* size (the already-scaled size) and
  // let SetUserScale(scale) below do the magnification. Using
  // CreateScaled(rawSize, scale) here gave the bitmap its own scale factor on
  // top of the user scale, so drawing was magnified by `scale` twice: at the
  // default BitmapScale of 3 the content was laid down three times too large for
  // the canvas and only its upper-left third survived (equations exported to
  // HTML as bitmaps came out mostly blank). A plain bitmap sized to the scaled
  // extent matches the single SetUserScale magnification. At scale == 1 this is
  // identical to the old CreateScaled(size, 1), so the clipboard "copy as
  // bitmap" path (which always renders at scale 1) is unchanged.
  //
  // The depth 24 hinders wxWidgets from creating rgb0 bitmaps that some
  // windows applications will interpret as rgba if they appear on
  // the clipboards and therefore render them all-transparent.
  m_bmp.Create(size.x, size.y, 24);

  if (!m_bmp.IsOk())
    goto failed;

  m_dc.SelectObject(m_bmp);
  if (!m_dc.IsOk())
    goto failed;

  m_dc.SetUserScale(scale, scale);
  m_dc.SetPen(wxNullPen);
  Draw();
  return true;

 failed:
  m_bmp = wxNullBitmap;
  return false;
}

wxBitmap BitmapOut::RenderForClipboard(const Configuration * const *configuration,
                                       const std::function<std::unique_ptr<Cell>()> &cells,
                                       double scale) {
  // A BitmapOut holds a whole copy of the Configuration (~11 KB), so the two
  // tries below live on the heap: on the stack they made this function use
  // over 21 KB of it, which MSVC's code analysis warns about.
  {
    auto output = std::make_unique<BitmapOut>(configuration, cells(), scale,
                                              CLIPBOARD_MAX_PIXELS);
    if (output->IsOk())
      return output->GetBitmap();
    if (scale <= 1)
      return {};
    // The layout is done even if the bitmap was too large: if even a bitmap
    // at scale 1 would be too large, don't lay the cells out a second time.
    const wxSize size = output->m_cmn.GetScaledSize();
    const double unscaledPixels = (double)size.x * size.y / (scale * scale);
    if (size.x <= 0 || size.y <= 0 || unscaledPixels >= CLIPBOARD_MAX_PIXELS)
      return {};
  }
  auto output = std::make_unique<BitmapOut>(configuration, cells(), 1,
                                            CLIPBOARD_MAX_PIXELS);
  return output->IsOk() ? output->GetBitmap() : wxBitmap();
}

void BitmapOut::Draw() {
  auto config = m_cmn.GetConfiguration();
  config->ClipToDrawRegion(false);

  auto bgColor = config->GetStyle(TS_TEXT_BACKGROUND)->GetColor();
  m_dc.SetBackground(*(wxTheBrushList->FindOrCreateBrush(bgColor,
                                                         wxBRUSHSTYLE_SOLID)));
  m_dc.Clear();

  m_cmn.Draw(m_tree.get());
}

wxSize BitmapOut::ToFile(const wxString &file, int width) {
  // Assign a resolution to the bitmap.
  wxImage img = m_bmp.ConvertToImage();
  if ((width > 0) && img.IsOk() && (img.GetWidth() > 0) &&
      (img.GetWidth() != width)) {
    const int height = std::max(
      1, static_cast<int>(std::lround(static_cast<double>(img.GetHeight()) *
                                      width / img.GetWidth())));
    img.Rescale(width, height, wxIMAGE_QUALITY_HIGH);
  }
  int resolution = m_cmn.GetScreenConfig().GetRecalcDC()->GetPPI().x;
  img.SetOption(wxIMAGE_OPTION_RESOLUTION, resolution * m_cmn.GetScale());

#if wxCHECK_VERSION(3, 3, 1)
  // A PNG of an equation is just pixels: nothing in it says what the maths is,
  // so a screen reader meeting one has nothing to announce and anyone finding
  // the file later has no idea what it holds. wxWidgets 3.3.1 and up can write
  // PNG text chunks, so carry the equation's text form along inside the file
  // itself. Only PNG has somewhere to put this - the .bmp/.xpm/.jpg branches
  // below simply have no such chunk, and older wxWidgets ignores the option.
  const wxString description = OutCommon::AccessibleText(m_tree.get());
  if (!description.IsEmpty())
    img.SetOption(wxIMAGE_OPTION_PNG_DESCRIPTION, description);
#endif

  bool success = false;
  // Case doesn't matter: wxoutputtofile("Plot.PNG") is a PNG, not
  // "Plot.PNG.png".
  const wxString ext = wxFileName(file).GetExt().Lower();
  if (ext == wxS("bmp"))
    success = img.SaveFile(file, wxBITMAP_TYPE_BMP);
  else if (ext == wxS("xpm"))
    success = img.SaveFile(file, wxBITMAP_TYPE_XPM);
  else if ((ext == wxS("jpg")) || (ext == wxS("jpeg")))
    success = img.SaveFile(file, wxBITMAP_TYPE_JPEG);
  else {
    if (ext == wxS("png"))
      success = img.SaveFile(file, wxBITMAP_TYPE_PNG);
    else
      success = img.SaveFile(file + wxS(".png"), wxBITMAP_TYPE_PNG);
  }

  if (success)
    return m_cmn.GetScaledSize();
  else
    return wxDefaultSize;
}

std::unique_ptr<wxBitmapDataObject> BitmapOut::GetDataObject() const {
  return m_isOk ? std::make_unique<wxBitmapDataObject>(GetBitmap()) : nullptr;
}

bool BitmapOut::ToClipboard() const {
  if (!m_isOk)
    return false;
  wxASSERT_MSG(!wxTheClipboard->IsOpened(),
               _("Bug: The clipboard is already opened"));
  if (wxTheClipboard->Open()) {
    bool res = wxTheClipboard->SetData(GetDataObject().release());
    wxTheClipboard->Close();
    return res;
  }
  return false;
}
