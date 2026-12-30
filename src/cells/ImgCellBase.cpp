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
  This file defines the class ImgCellBase.

  Pointers to this class can both point to images or to animations.
*/

#include "ImgCellBase.h"
#include "CellImpl.h"
#include "CellPointers.h"
#include "Image.h"
#include "StringUtils.h"
#include "graphical_io/SVGout.h"
#include <wx/clipbrd.h>
#include <wx/file.h>
#include <wx/filename.h>
#include <wx/filesys.h>
#include <wx/fs_mem.h>
#include <wx/mstream.h>

ImgCellBase::ImgCellBase(GroupCell *group, Configuration *config)
  : Cell(group, config) {}

ImgCellBase::~ImgCellBase() = default;

void ImgCellBase::DrawImageBackdrop(wxDC *dc, const wxRect &rect) const {
  if (!m_configuration->DrawImageBackdrop())
    return;
  dc->SetPen(*wxTRANSPARENT_PEN);
  dc->SetBrush(*(wxTheBrushList->FindOrCreateBrush(
                   m_configuration->GetColor(TS_IMAGE_BACKDROP))));
  dc->DrawRectangle(rect);
}

wxString ImgCellBase::UserScaleXMLFlags(double scale, bool fitToWindow) {
  if (!fitToWindow)
    return wxS(" scale=\"native\"");
  // FromCDouble(): MathParser reads it back with ToCDouble(), whatever the
  // locale.
  if (scale != 1.0)
    return wxS(" scale=\"") + wxString::FromCDouble(scale) + wxS("\"");
  return wxEmptyString;
}

std::unique_ptr<wxDataObject> ImgCellBase::ClipboardDataObject(Image &image) {
  auto data = std::make_unique<wxDataObjectComposite>();
  const wxBitmap bitmap = image.GetUnscaledBitmap();
  // The bitmap stays the preferred format: it is what copying an image used
  // to offer alone, and what every program can paste.
  data->Add(new wxBitmapDataObject(bitmap), true);
#ifdef __WXQT__
  // On wxQt a bitmap inside a composite reaches nobody (see
  // LazyPngDataObject), so it gets PNG bytes, too.
  if (bitmap.IsOk()) {
    wxMemoryOutputStream png;
    if (bitmap.ConvertToImage().SaveFile(png, wxBITMAP_TYPE_PNG)) {
      auto *pngData = new wxCustomDataObject(wxDataFormat(wxS("image/png")));
      std::string bytes(png.GetLength(), '\0');
      png.CopyTo(bytes.data(), bytes.size());
      pngData->SetData(bytes.size(), bytes.data());
      data->Add(pngData);
    }
  }
#endif
  const std::string svg = image.SvgText();
  if (!svg.empty()) {
    auto *svgData = new wxCustomDataObject(Svgout::GetDataFormat());
    svgData->SetData(svg.size(), svg.data());
    data->Add(svgData);
  }
  return data;
}

bool ImgCellBase::ImageToClipboard(Image &image) {
  wxASSERT_MSG(!wxTheClipboard->IsOpened(),
               wxS("Bug: The clipboard is already opened"));
  if (!wxTheClipboard->Open())
    return false;
  const bool res = wxTheClipboard->SetData(ClipboardDataObject(image).release());
  wxTheClipboard->Close();
  return res;
}

wxString ImgCellBase::ImageToRTF(Image &image) {
  wxString picture;
  wxMemoryBuffer imgdata;
  const wxString extension = image.GetExtension().Lower();
  // The size of the picture in pixels
  wxSize pixels(static_cast<int>(image.GetOriginalWidth()),
                static_cast<int>(image.GetOriginalHeight()));
  // An image wxMaxima can't read gets the placeholder the worksheet shows:
  // a word processor couldn't read its data either.
  const bool invalid = image.IsInvalid();
  if (!invalid && (extension == wxS("png"))) {
    imgdata = image.GetCompressedImage();
    picture = wxS("{\\pict\\pngblip");
  } else if (!invalid && ((extension == wxS("jpg")) || (extension == wxS("jpeg")))) {
    imgdata = image.GetCompressedImage();
    picture = wxS("{\\pict\\jpegblip");
  } else {
    picture = wxS("{\\pict\\pngblip");
    // Converting an invalid bitmap would assert, and saving the result, too.
    const wxBitmap bitmap = image.GetUnscaledBitmap();
    if (!bitmap.IsOk())
      return wxEmptyString;
    const wxImage imagedata = bitmap.ConvertToImage();
    wxMemoryOutputStream stream;
    if (!imagedata.IsOk() || !imagedata.SaveFile(stream, wxBITMAP_TYPE_PNG))
      return wxEmptyString;
    imgdata.AppendData(stream.GetOutputStreamBuffer()->GetBufferStart(),
                       stream.GetOutputStreamBuffer()->GetBufferSize());
    pixels = imagedata.GetSize();
  }
  // No picture rather than an empty one
  if (imgdata.GetDataLen() == 0)
    return wxEmptyString;

  picture += wxString::Format(wxS("\\picw%lu\\pich%lu\\picwgoal%lu\\pichgoal%lu "),
                              (unsigned long)pixels.x,
                              (unsigned long)pixels.y,
                              (unsigned long)image.GetOriginalWidth() * 1440 / image.GetPPI(),
                              (unsigned long)image.GetOriginalHeight() * 1440 / image.GetPPI());

  // The image data, as hexadecimal digits
  static constexpr char hexDigits[] = "0123456789abcdef";
  const auto *const data = static_cast<const unsigned char *>(imgdata.GetData());
  const size_t length = imgdata.GetDataLen();
  picture.reserve(picture.length() + 2 * length + 2);
  for (size_t i = 0; i < length; i++) {
    picture += hexDigits[data[i] >> 4];
    picture += hexDigits[data[i] & 0xF];
  }
  picture += wxS("}\n");
  return picture;
}
