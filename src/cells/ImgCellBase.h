// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2014-2015 Gunter Königsmann <wxMaxima@physikbuch.de>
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

#ifndef IMGCELLBASE_H
#define IMGCELLBASE_H

#include <memory>
#include "Cell.h"
#include <wx/image.h>
#include "Image.h"

#include <wx/filesys.h>
#include <wx/fs_arc.h>

/* ! The base class of ImgCell and Animation

   Images and animation share most of the functionality with each other => we
   can generate a class ImgCellBase that allows us to create pointers that both
   can point to an ImgCell and an Animation and that can use the methods common
   to both
*/
class Image;

class ImgCellBase : public Cell
{
public:
  ImgCellBase(GroupCell *group, Configuration *config);

  std::unique_ptr<Cell> Copy(GroupCell *group) const override = 0;
  const CellTypeInfo &GetInfo() override = 0;
  ~ImgCellBase() override;

  //! This class can be derived from wxAccessible which has no copy constructor
  ImgCellBase &operator=(const ImgCellBase&) = delete;

  //! The name of the file with gnuplot commands that created this file
  wxString GnuplotSource() const override = 0;

  //! Set the image's resolution
  virtual void SetPPI(int ppi) = 0;
  virtual int GetPPI() const = 0;
  virtual size_t GetOriginalWidth() const = 0;
  virtual size_t GetOriginalHeight() const = 0;

  void TallyImageLoadFailures(int &dataUnavailable,
                                      int &decodeFailed) const override = 0;

  //! Can this image be exported in SVG format?
  virtual bool CanExportSVG() const = 0;

  /*! The image this cell currently shows: for an animation, the frame on screen

    nullptr if there is none. Used by the plot viewer, which copies it.
  */
  virtual std::shared_ptr<Image> GetDisplayedImage() const = 0;

  /*! The RTF picture (a {\\pict ...} group) that shows this image

    PNG and JPEG data is embedded as it is; any other format is converted to
    PNG first, since RTF knows no other bitmap format.
  */
  static wxString ImageToRTF(Image &image);

  /*! What copying an image puts on the clipboard

    Always the bitmap. An SVG image (a scalable plot) is offered as
    image/svg+xml, too, unchanged, so a program that takes vector graphics
    gets the plot that scales instead of its rendering at one size.
  */
  static std::unique_ptr<wxDataObject> ClipboardDataObject(Image &image);

  //! Puts ClipboardDataObject() on the clipboard
  static bool ImageToClipboard(Image &image);

  friend class AnimationCell;

  /*! Writes the image to a file

    The image file that is written is either a bit-per-bit copy of the original
    file loaded into the ImgCellybase - or in the case that there is no original file
    a losslessly compressed png version of the bitmap.

    See also GetExtension().
  */
  virtual wxSize ToImageFile(wxString filename)  = 0;

  /*! Removes the cached scaled image from memory

    The scaled version of the image will be recreated automatically once it is
    needed.
  */
  void ClearCache() override = 0;

  const wxString GetToolTip(wxPoint point) const override = 0;

  //! Copies the cell to the system's clipboard
  bool CopyToClipboard() const override = 0;

  //! Returns the file name extension that matches the image type
  virtual wxString GetExtension() const = 0;

  /*! The name of the file the image was written to or loaded from, without directory

    Known only where the user chose that file: draw()'s file_name option,
    show_image(), or an image inserted from a file. Empty for a plot that
    gnuplot drew into one of wxMaxima's temporary files.
  */
  virtual wxString GetFileName() const { return {}; }

  wxCoord GetHeightList() const override = 0;
  //! The largest width this image is shown with, in inches; <= 0: no limit
  virtual double GetMaxWidth() const = 0;
  /*! The largest height this image is shown with, in inches; <= 0: no limit

    Not GetHeightList(), which is the height it is shown with, in pixels: a
    2020 renaming of Cell's functions gave the two the same name, after which
    "Restrict Maximum size" offered the image's height in pixels as its
    largest height.
  */
  virtual double GetMaxHeight() const = 0;
  //! Sets the largest width this image is shown with, in inches; <= 0: no limit
  virtual void SetMaxWidth(double inches) = 0;
  //! Sets the largest height this image is shown with, in inches; <= 0: no limit
  virtual void SetMaxHeight(double inches) = 0;

  /*! The factor this image is displayed larger or smaller with (wxplot_scale)

    Applied after the image has been fitted into the window, see
    Image::GetUserScale().
  */
  virtual double GetUserScale() const = 0;
  //! Sets the factor GetUserScale() returns; values <= 0 are ignored
  virtual void SetUserScale(double scale) = 0;
  //! Is this image shrunk to fit into the window? See Image::GetFitToWindow().
  virtual bool GetFitToWindow() const = 0;
  //! Sets what GetFitToWindow() returns
  virtual void SetFitToWindow(bool fit) = 0;
  /*! The scale="..." attribute ToXML() writes for wxplot_scale, or nothing

    "native" if the image isn't fitted into the window, else the factor,
    written with a decimal point whatever the locale, if it isn't 1.
  */
  static wxString UserScaleXMLFlags(double scale, bool fitToWindow);

  void Recalculate(const AFontSize fontsize) const override = 0;

  void Draw(wxDC *dc, wxDC *antialiassingDC) override = 0;

protected:
  /*! Fills the rectangle an image is about to be drawn into with the backdrop
    for its transparent parts, if the configuration asks for one

    See Configuration::ImageBackdrop. Leaves the DC's pen and brush changed.
  */
  void DrawImageBackdrop(wxDC *dc, const wxRect &rect) const;

public:

  wxString ToMatlab() const override = 0;
  wxString ToRTF() const override = 0;
  wxString ToString() const override = 0;
  wxString ToTeX() const override = 0;
  wxString ToXML() const override = 0;

  bool CanPopOut() const override = 0;
};

#endif // IMGCELLBASE_H
