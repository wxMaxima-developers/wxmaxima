// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//  Copyright (C) 2015      Gunter Königsmann <wxMaxima@physikbuch.de>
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

#ifndef BITMAPOUT_H
#define BITMAPOUT_H

#include "OutCommon.h"
#include <functional>

/*! Renders portions of the work sheet (including 2D maths) as bitmap.

  This is used for exporting HTML with embedded maths as bitmap
  and for putting bitmaps for the clipboard
*/
//cppcheck-suppress ODR
class BitmapOut final
{
public:
  /*! The constructor.

    \param scale By which factor the resolution should be increased in respect
    to the default 755 DPI?
    \param configuration A pointer to the pointer to this worksheet's configuration
    storage
  */
  explicit BitmapOut(const Configuration * const *configuration, double scale = 1);
  //! Constructs and renders the bitmap, setting the IsOK() status accordingly.
  explicit BitmapOut(const Configuration * const *configuration, std::unique_ptr<Cell> &&tree, double scale = 1, long maxSize = -1);
  ~BitmapOut();

  /*! Renders tree as bitmap

    \param tree The list of cells that is to be rendered
    \param maxSize maxSize tells the maximum size [in square pixels] that will be rendered.
    -1 means: No limit.

    \return true, if the bitmap could be created.
  */
  bool Render(std::unique_ptr<Cell> &&tree, long int maxSize = -1);

  /*! The largest bitmap, in pixels, that is put on the clipboard.

    Without a limit, copying a large matrix as a whole (a selected block only
    contains the selected entries) asked for a bitmap of several gigabytes:
    copying a 300x300 matrix grew wxMaxima to 8 GB and kept it busy for
    minutes. wxQt draws every clipboard format when Ctrl+C is pressed, so
    there nothing reached the clipboard until that was over. 32 million
    pixels are 128 MB, more than any program pasting a picture wants.
  */
  static constexpr long CLIPBOARD_MAX_PIXELS = 32000000;

  /*! Draws cells as a bitmap for the clipboard

    Draws at the given scale if the bitmap stays below CLIPBOARD_MAX_PIXELS,
    else at scale 1 if that is small enough, and else not at all.

    \param configuration A pointer to the pointer to the configuration to draw with
    \param cells Makes a fresh copy of the cells each time it is called: a
    BitmapOut consumes the cells it draws, and the second try needs them again.
    \param scale The scale to try first
    \return The bitmap, or an invalid bitmap if it would have been too large.
  */
  static wxBitmap RenderForClipboard(const Configuration * const *configuration,
                                     const std::function<std::unique_ptr<Cell>()> &cells,
                                     double scale);

  //! Returns whether the tree rendering succeeded.
  bool IsOk() const { return m_isOk; }

  /*! Exports this bitmap to a file

    \param file  The file; its extension picks the format.
    \param width If > 0, the width in pixels the file gets: the bitmap is
                 resampled to it, keeping its aspect ratio. For a bitmap
                 rendered at nearly that width already, as
                 wxoutputtofile(..., width=...) does, so that text doesn't
                 blur.
    \return The size of the bitmap in millimeters. Sizes <0 indicate that the export has failed.
  */
  wxSize ToFile(const wxString &file, int width = 0);

  //! Returns the bitmap representation of the list of cells that was passed to SetData()
  wxBitmap GetBitmap() const { return m_bmp; }

  std::unique_ptr<wxBitmapDataObject> GetDataObject() const;

  //! Copies the bitmap representation of the list of cells that was passed to SetData()
  bool ToClipboard() const;

private:
  std::unique_ptr<Cell> m_tree;
  OutCommon m_cmn;
  wxBitmap m_bmp;
  wxMemoryDC m_dc;
  bool m_isOk = false;

  bool Layout(long int maxSize = -1);
  void Draw();
};

#endif // BITMAPOUT_H
