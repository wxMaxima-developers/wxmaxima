// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2007-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2014-2016 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file declares the class AnimationCell

  AnimationCell is the Cell type that represents animations.
*/

#ifndef ANIMATIONCELL_H
#define ANIMATIONCELL_H

#include "Cell.h"
#include "Image.h"
#include "ImgCellBase.h"
#include <memory>
#include <wx/image.h>
#include <wx/timer.h>

#include <wx/fs_arc.h>
#include <wx/mstream.h>
#include <wx/wfstream.h>

#include <vector>

class AnimationCell final : public ImgCellBase
{
public:
  /*! The constructor

    \param framerate The individual frame rate that has to be set for this cell only.
    If the default frame rate from the config is to be used instead this parameter
    has to be set to -1.
    \param config A pointer to the pointer to the configuration storage of the
    worksheet this cell belongs to.
    \param attachments Where the images of this animation can be found: a
    .wxmx file, the attachments of a self-contained XML document, or empty
    for the file system.
    \param group     The parent GroupCell this cell belongs to.
  */
  AnimationCell(GroupCell *group, Configuration *config,
                const AttachmentSource &attachments, double framerate = -1);
  AnimationCell(GroupCell *group, Configuration *config, double framerate = -1);
  AnimationCell(GroupCell *group, const AnimationCell &cell);
  //! A constructor that loads the compressed file from a wxMemoryBuffer
  AnimationCell(GroupCell *group, Configuration *config, const wxMemoryBuffer &image, const wxString &type);
  AnimationCell(GroupCell *group, Configuration *config, const wxString &image, bool remove);
  /*! A constructor that takes the frames as images

    \param framerate the frame rate in Hz, as the variable wxanimate_framerate
           would set it
  */
  AnimationCell(GroupCell *group, Configuration *config,
                const std::vector<wxImage> &frames, double framerate);
  std::unique_ptr<Cell> Copy(GroupCell *group) const override;
  void operator=(const AnimationCell&) = delete;
  AnimationCell(const AnimationCell&) = delete;

  void SetConfiguration(Configuration *config) override;
  std::shared_ptr<Image> GetDisplayedImage() const override
    { return IsOk() ? m_images.at(m_displayed) : nullptr; }
  int GetPPI() const override {if(IsOk()) return m_images.at(m_displayed)->GetPPI(); else return 0;}
  size_t GetOriginalWidth() const override {
    if(IsOk())return m_images.at(m_displayed)->GetOriginalWidth(); else return 0;}
  size_t GetOriginalHeight() const override {
    if(IsOk())return m_images.at(m_displayed)->GetOriginalHeight(); else return 0;}
  //! Unlike GetOriginalWidth()/Height(), this tallies EVERY frame, not just
  //! the one currently displayed.
  void TallyImageLoadFailures(int &dataUnavailable, int &decodeFailed) const override {
    for (const auto &image : m_images) {
      if (!image) continue;
      switch (image->GetLoadFailureKind()) {
      case Image::LoadFailureKind::DataUnavailable: dataUnavailable++; break;
      case Image::LoadFailureKind::DecodeFailed: decodeFailed++; break;
      default: break;
      }
    }
  }
  wxString GetExtension() const override
    { if (IsOk())return m_images.at(m_displayed)->GetExtension(); else return wxEmptyString; }

  const CellTypeInfo &GetInfo() override;
  ~AnimationCell() override;
  int Length() const {return m_images.size();}
  void LoadImages(const wxMemoryBuffer& imageData);
  void LoadImages(const wxString& imageFile);
  //! Set the animation's resolution
  void SetPPI(int ppi) override;
  //! A class that publishes wxm data to the clipboard
  static wxDataFormat m_gifFormat;

  //! Can the current image be exported in SVG format?
  bool CanExportSVG() const override {return (m_images.at(m_displayed) != nullptr) && m_images.at(m_displayed)->CanExportSVG();}

  //! A Gif object for the clipboard
  class GifDataObject : public wxCustomDataObject
  {
  public:
    explicit GifDataObject(const wxMemoryOutputStream &str);

    GifDataObject();

  private:
    wxCharBuffer m_databuf;
  };

  bool IsOk() const;

  const wxString GetToolTip(wxPoint point) const override;

  /*! Remove all cached scaled images from memory

    To be called when the animation is outside of the displayed portion
    of the screen; The bitmaps will be re-generated when needed.
  */
  void ClearCache() override;

  void LoadImages(wxArrayString images, bool deleteRead);

  int GetDisplayedIndex() const { return m_displayed; }

  wxImage GetBitmap(int n) const
    { return m_images.at(n)->GetUnscaledBitmap().ConvertToImage(); }

  void SetDisplayedIndex(int ind);

  //! Exports the image the animation currently displays
  wxSize ToImageFile(wxString file) override;

  //! Exports the whole animation as animated gif
  wxSize ToGif(const wxString& file);

  /*! Exports the whole animation as animated PNG (APNG)

    Unlike ToGif() this keeps every colour and partial transparency. A
    program that doesn't know APNG shows the frame the animation currently
    displays.

    \return the size of that frame, or wxDefaultSize if writing failed
  */
  wxSize ToApng(const wxString& file);

  bool CopyToClipboard() const override;

  //! Put the animation on the clipboard.
  bool CopyAnimationToClipboard();

  /*! Get the frame rate of this AnimationCell [in Hz].

    Returns either the frame rate set for this slide show cell individually or
    the default frame rate chosen in the config.
  */
  double GetFrameRate() const;

  /*! Reload the animation timer starting and instantiating and registering it if necessary.

    If the timer is already running, the request to reload it is ignored.
  */
  void ReloadTimer();

  /*! Stops the timer

    Also deletes the timer as on MSW there aren't many timers available.
  */
  void StopTimer();

  /*! Set the frame rate of this AnimationCell [in Hz].

    \param Freq The requested frequency [in Hz] or -1 for: Use the default value.
    \return The frame rate that was actually set.
  */
  double SetFrameRate(double Freq);

  bool AnimationRunning() const { return m_animationRunning; }
  void AnimationRunning(bool run);
  void ToggleAnimationRunning(){AnimationRunning(!AnimationRunning());}
  bool CanPopOut() const override
    { return m_images.at(m_displayed) && (m_images.at(m_displayed)->HasGnuplotSource()); }

  void GnuplotSource(int image, wxString gnuplotFilename, wxString dataFilename,
                     const AttachmentSource &attachments)
    { m_images.at(image)->GnuplotSource(std::move(gnuplotFilename),
                                     std::move(dataFilename), attachments); }
  void CompressedGnuplotSource(int image, wxString gnuplotFilename, wxString dataFilename,
                               const AttachmentSource &attachments)
    { m_images.at(image)->CompressedGnuplotSource(std::move(gnuplotFilename),
                                               std::move(dataFilename),
                                               attachments); }

  wxString GnuplotSource() const override
    {
      if (!m_images.at(m_displayed))
        return wxEmptyString;
      else
        return m_images.at(m_displayed)->GnuplotSource();
    }
  bool GnuplotSourceNeedsApproval() const override
    {
      return m_images.at(m_displayed) &&
        m_images.at(m_displayed)->GnuplotSourceNeedsApproval();
    }
  void ApproveGnuplotSource() override
    {
      if (m_images.at(m_displayed))
        m_images.at(m_displayed)->ApproveGnuplotSource();
    }

private:
  ViewCellPointers *const m_viewCellPointers = GetViewCellPointers(); // must come before m_timer (!)
  std::unique_ptr<wxTimer> m_timer;
  std::vector<std::shared_ptr<Image>> m_images;

  /*! The framerate of this cell, in frames per second.

    A positive value is this cell's own frame rate; a value <= 0 means: use the
    default frame rate from the configuration. Floating-point so animations can
    run at fractional or below-one-per-second rates.
  */
  double m_framerate = -1;
  int m_displayed = 0;
  int m_imageBorderWidth = 0;

//** Bitfield objects (1 bytes)
//**
  bool m_animationRunning : 1 = true;
  bool m_drawBoundingBox : 1 = false;
  //! Where LoadImages() reads the images from; emptied once they are read
  AttachmentSource m_attachments;

  int GetImageBorderWidth() const override { return m_imageBorderWidth; }

  void Recalculate(const AFontSize fontsize) const override;

  using Cell::SetCurrentPoint;
  void SetCurrentPoint(wxPoint point) const override;
  void Draw(wxDC *dc, wxDC *antialiassingDC) override;

  wxString ToMatlab() const override;
  wxString ToMathML() const override;
  wxString ToRTF() const override;
  wxString ToString() const override;
  wxString ToTeX() const override;
  wxString ToTypst() const override;
  wxString ToXML() const override;

  wxCoord GetMaxWidth() const override;
  wxCoord GetHeightList() const override { return m_height; }
  void SetMaxWidth(wxCoord width) override;
  double GetUserScale() const override;
  void SetUserScale(double scale) override;
  bool GetFitToWindow() const override;
  void SetFitToWindow(bool fit) override;
  void SetMaxHeight(wxCoord height) override;

  void DrawBoundingBox(wxDC &WXUNUSED(dc), bool WXUNUSED(all) = false)  override
    { m_drawBoundingBox = true; }
};

#endif // ANIMATIONCELL_H
