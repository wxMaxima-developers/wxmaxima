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
  This file defines the class ImgCell

  ImgCell is the Cell type that represents still images in maxima's output
  or in user-provided images.
*/

// 72 points per inch / 96 pixels per inch
#define SELECTION_BORDER_WDTH Scale_Px(3)

#include "ImgCell.h"
#include "TypstMarkup.h"
#include "CellImpl.h"
#include "CellPointers.h"
#include "StringUtils.h"
#include <memory>
#include <wx/clipbrd.h>
#include <wx/file.h>
#include <wx/filename.h>
#include <wx/fs_mem.h>
#include <wx/mstream.h>

ImgCell::ImgCell(GroupCell *group, Configuration *config)
  : ImgCellBase(group, config), m_imageBorderWidth(1) {
  m_type = MC_TYPE_IMAGE;
}

ImgCell::ImgCell(GroupCell *group, Configuration *config,
                 const wxMemoryBuffer &image, const wxString &type)
  : ImgCell(group, config) {
  m_image = std::make_unique<Image>(m_configuration, image, type);
}

ImgCell::ImgCell(GroupCell *group, Configuration *config,
                 const wxBitmap &bitmap)
  : ImgCell(group, config) {
  m_image = std::make_unique<Image>(m_configuration, bitmap);
}

int ImgCell::s_counter = 0;

// constructor which load image
ImgCell::ImgCell(GroupCell *group, Configuration *config, const wxString &image,
                 const AttachmentSource &attachments, bool remove)
  : ImgCell(group, config) {
  if (image != wxEmptyString) {
    m_image =
      std::make_shared<Image>(m_configuration, image, attachments, remove);
  } else
    m_image = std::make_shared<Image>(m_configuration);
  m_drawBoundingBox = false;
}

void ImgCell::SetConfiguration(Configuration *config) {
  m_configuration = config;
  m_image->SetConfiguration(config);
}

ImgCell::ImgCell(GroupCell *group, const ImgCell &cell)
  : ImgCell(group, cell.m_configuration) {
  CopyCommonData(cell);
  m_image = std::make_shared<Image>(cell.m_configuration, *cell.m_image);
  m_drawBoundingBox = cell.m_drawBoundingBox;
  m_origImageFile = cell.m_origImageFile;
  m_fileName = cell.m_fileName;
}

void ImgCell::SetOrigImageFile(const wxString &file) {
  m_origImageFile = file;
  m_fileName = wxFileName(file).GetFullName();
}

DEFINE_CELL(ImgCell)

void ImgCell::ReloadImage(const wxString &image) {
  // Store old size limits
  double width = m_image->GetMaxWidth();
  double height = m_image->GetMaxHeight();
  double scale = m_image->GetUserScale();
  bool fitToWindow = m_image->GetFitToWindow();

  // Load new image
  m_image = std::make_shared<Image>(m_configuration, image, AttachmentSource(), false);

  // Restore size limits
  m_image->SetMaxHeight(height);
  m_image->SetMaxWidth(width);
  m_image->SetUserScale(scale);
  m_image->SetFitToWindow(fitToWindow);
}

void ImgCell::LoadImage(const wxString& image, bool remove) {
  m_image = std::make_shared<Image>(m_configuration, image, AttachmentSource(), remove);
}

void ImgCell::SetBitmap(const wxBitmap &bitmap) {
  m_width.Invalidate();
  m_height.Invalidate();
  m_image = std::make_shared<Image>(m_configuration, bitmap);
}

// ImgCell::ImgCell(GroupCell *group, const ImgCell &cell):
//     ImgImgCellBase(group, cell.m_configuration
// {
//   InitBitFields_ImgCell();
//   CopyCommonData(cell);
//   m_drawRectangle = cell.m_drawRectangle;
//   m_drawBoundingBox = false;
//   m_image = cell.m_image;
// }

ImgCell::~ImgCell() { ImgCell::ClearCache(); }

const wxString ImgCell::GetToolTip(const wxPoint point) const {
  if (!ContainsPoint(point))
    return wxm::emptyString;

  m_viewCellPointers->SetCellUnderPointer(const_cast<ImgCell *>(this));

  return GetLocalToolTip();
}

void ImgCell::Recalculate(AFontSize fontsize) const {
  Cell::Recalculate(fontsize); // NOLINT(bugprone-parent-virtual-call): ImgCellBase's is pure virtual
  if (m_image) {
    // Here we recalculate the height, as well:
    //  - This doesn't cost much time and
    //  - as image cell's sizes might change when the resolution does
    //    we might have intermittent calculation issues otherwise
    if (m_configuration->PaperLayout()) {
      // As big as on paper (in the page view, too)
      m_image->Recalculate(m_configuration->PaperImageScale());
      if (m_configuration->GetPrinting())
        m_imageBorderWidth = Scale_Px(1);
    } else
      m_image->Recalculate();
    m_width = m_image->m_width + 2 * m_imageBorderWidth;
    m_height = m_image->m_height + 2 * m_imageBorderWidth;
    m_center = m_height / 2;
  }
}

void ImgCell::SetCurrentPoint(wxPoint point) const {
  Cell::SetCurrentPoint(point);
}

void ImgCell::Draw(wxDC *dc, wxDC *antialiassingDC) {
  Cell::Draw(dc, antialiassingDC); // NOLINT(bugprone-parent-virtual-call): ImgCellBase's is pure virtual
  if (DrawThisCell() && (m_image != nullptr)) {
    wxPoint point = GetCurrentPoint();
    if (!InUpdateRegion())
      return;

    wxMemoryDC bitmapDC;

    if (m_drawBoundingBox)
      dc->SetBrush(*(wxTheBrushList->FindOrCreateBrush(
                                                       m_configuration->GetColor(TS_SELECTION))));
    else
      SetPen(dc);

    if (m_drawRectangle || m_drawBoundingBox)
      dc->DrawRectangle(wxRect(point.x, point.y - m_center, m_width, m_height));

    // GetBitmap() recalculates the image's size for the scale it is given:
    // in the page view that has to be the one Recalculate() used.
    wxBitmap bitmap =
      (m_configuration->GetPrinting() ? m_image->GetUnscaledBitmap()
       : m_configuration->PaperLayout() ? m_image->GetBitmap(m_configuration->PaperImageScale())
       : m_image->GetBitmap());
    bitmapDC.SelectObject(bitmap);

    int xDst = point.x + m_imageBorderWidth;
    int yDst = point.y - m_center + m_imageBorderWidth;
    int widthDst = m_width - 2 * m_imageBorderWidth;
    int heightDst = m_height - 2 * m_imageBorderWidth;
    int xSrc = 0;
    int ySrc = 0;
    if (m_drawBoundingBox && m_imageBorderWidth == 0) {
      xDst += SELECTION_BORDER_WDTH;
      yDst += SELECTION_BORDER_WDTH;
      widthDst -= 2 * SELECTION_BORDER_WDTH;
      heightDst -= 2 * SELECTION_BORDER_WDTH;
      xSrc += SELECTION_BORDER_WDTH;
      ySrc += SELECTION_BORDER_WDTH;
    }
    DrawImageBackdrop(dc, wxRect(xDst, yDst, widthDst, heightDst));
    if (m_configuration->GetPrinting()) {
      dc->StretchBlit(xDst, yDst, widthDst, heightDst, &bitmapDC, xSrc, ySrc,
                      bitmap.GetWidth(), bitmap.GetHeight(), wxCOPY,
                      // The unscaled bitmap still carries a GIF's or XPM's
                      // transparency as a mask, not as alpha (GH #2227).
                      true);
    } else
      dc->Blit(xDst, yDst, widthDst, heightDst, &bitmapDC, xSrc, ySrc);
  } else
    {
      // The cell isn't drawn => No need to keep it's image cache for now.
      if(!GetRect().Intersects(m_configuration->GetVisibleRegion()))
        ClearCache();
    }

  // The next time we need to draw a bounding box we will be informed again.
  m_drawBoundingBox = false;
}

wxString ImgCell::ToString() const { return _(" (Graphics) "); }

wxString ImgCell::ToMatlab() const { return _(" (Graphics) "); }

wxString ImgCell::ToTeX() const { return _(" (Graphics) "); }

wxSize ImgCell::ToImageFile(wxString filename) {
  return m_image->ToImageFile(filename);
}

wxString ImgCell::ToTypst() const {
  return wxm::typst::String(wxString(_(" (Graphics) ")).Trim().Trim(false));
}

wxString ImgCell::ToRTF() const {
  return ImageToRTF(*m_image);
}

wxString ImgCell::ToMathML() const {
  return wxS("<mtext>") + _("(Image)") + wxS("</mtext>");
}

wxString ImgCell::ToXML() const {
  wxString basename = m_viewCellPointers->WXMXGetNewFileName();

  // add the file to memory
  if (m_image) {
    m_configuration->PushFileToSave(basename + m_image->GetExtension(),
                                    m_image->GetCompressedImage());
  }

  wxString flags = GetXMLFlags();

  if (m_image)
    flags += wxString::Format(wxS(" ppi=\"%li\""), static_cast<long>(m_image->GetPPI()));

  if (!m_drawRectangle)
    flags += wxS(" rect=\"false\"");

  if (m_image)
    {
      // FromCDouble(): a dot as the decimal separator whatever the locale,
      // as MathParser reads it. "%f" wrote a comma in a German locale, and a
      // worksheet saved there lost its limits where the locale has a dot.
      if (m_image->GetMaxWidth() > 0)
        flags += wxS(" maxWidth=\"") + wxString::FromCDouble(m_image->GetMaxWidth()) +
          wxS("\"");
      if (m_image->GetMaxHeight() > 0)
        flags += wxS(" maxHeight=\"") + wxString::FromCDouble(m_image->GetMaxHeight()) +
          wxS("\"");
      flags += UserScaleXMLFlags(m_image->GetUserScale(), m_image->GetFitToWindow());
    }

  if (!m_fileName.IsEmpty())
    flags += wxS(" fileName=\"") + XMLescape(m_fileName) + wxS("\"");

  if (m_origImageFile != wxEmptyString) {
    if (m_configuration->SaveImgFileName()) {
      flags += wxString::Format(wxS(" origImageFile=\"%s\""),
                                XMLescape(m_origImageFile));
    }
  }

  if (m_image) {
    // Only the file names are saved, not our temp directory. Asking for the
    // names, not the files, also keeps saving from writing the files out.
    if (!m_image->GnuplotDataName().IsEmpty()) {
      wxString gnuplotData = m_image->GnuplotDataName() + wxS(".gz");
      m_configuration->PushFileToSave(gnuplotData,
                                      m_image->GetCompressedGnuplotData());
      flags += wxS(" gnuplotdata_gz=\"") + XMLescape(std::move(gnuplotData)) + wxS("\"");
    }
    if (!m_image->GnuplotSourceName().IsEmpty()) {
      wxString gnuplotSource = m_image->GnuplotSourceName() + wxS(".gz");
      m_configuration->PushFileToSave(gnuplotSource,
                                      m_image->GetCompressedGnuplotSource());
      flags += wxS(" gnuplotsource_gz=\"") + XMLescape(std::move(gnuplotSource)) + wxS("\"");
    }

    return (wxS("<img") + flags + wxS(">") + XMLescape(std::move(basename)) +
            XMLescape(m_image->GetExtension()) +
            wxS("</img>"));
  }
  else
    return  (wxS("<img") + flags + wxS(">") +
             wxS("</img>"));
}

void ImgCell::DrawBoundingBox(wxDC &WXUNUSED(dc), bool WXUNUSED(all)) {
  m_drawBoundingBox = true;
}

bool ImgCell::CopyToClipboard() const {
  if (!m_image)
    return false;
  return ImageToClipboard(*m_image);
}
