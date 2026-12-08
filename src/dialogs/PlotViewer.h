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

#ifndef PLOTVIEWER_H
#define PLOTVIEWER_H

#include "precomp.h"
#include <wx/wx.h>
#include <memory>

class Configuration;
class GroupCell;
class Image;
class ImgCellBase;

/*! A window that shows a plot or image as large as the screen allows

  Double-clicking a plot (or any image, or an animation) in the worksheet
  opens this viewer. It shows the image alone -- no worksheet, no sidebars,
  no toolbar -- scaled to fill its window while keeping its aspect ratio,
  and F11 or a double-click switch it to full screen and back.

  An SVG image (which plots are by default where LunaSVG can render their
  text) is rendered anew at every size, so it stays sharp at any size; a
  bitmap is rescaled with high quality, which can't add detail it doesn't
  have. On a HiDPI screen the image is rendered at the screen's physical
  resolution.

  Like the matrix viewer, it is independent of the cell it was opened from:
  it keeps a copy of the image (for an animation, of the frame shown when it
  was opened), so re-evaluating or deleting the cell doesn't affect it, and
  several viewers can be open at once. Escape leaves full screen, or closes
  the viewer.
*/
class PlotViewer : public wxFrame
{
public:
  /*! Opens a viewer showing the image this cell displays

    \param parent The window the viewer belongs to; it closes with it.
    \param image  The cell to show the image of. Only copied: the viewer keeps
                  no reference to it.
    \param config The worksheet's configuration. The viewer keeps a temporary
                  copy for the background colour.
  */
  PlotViewer(wxWindow *parent, const ImgCellBase &image, Configuration *config);
  ~PlotViewer() override;

  /*! The largest rectangle with the image's aspect ratio that fits into area

    Centred in area. Empty if either size is.
  */
  static wxRect FitInto(wxSize image, wxSize area);

  /*! The image a double-click at this point should open a viewer for

    \param group The group cell that was double-clicked.
    \param point The point that was clicked, in worksheet (unscrolled)
                 coordinates.

    nullptr if there is no image with something to show at that point.
  */
  static ImgCellBase *ImageAt(const GroupCell *group, wxPoint point);

  //! The size of the image in its own pixels (its original size)
  wxSize GetImageSize() const { return m_imageSize; }
  //! Where in the window's client area the image is drawn
  wxRect GetImageRect() const;
  //! The bitmap shown, as rendered for the current window size
  wxBitmap GetRenderedBitmap();

private:
  //! Draws the image, rendering it anew if the window's size changed
  void OnPaint(wxPaintEvent &event);
  //! Escape leaves full screen or closes, F11 toggles full screen
  void OnCharHook(wxKeyEvent &event);
  //! Toggles full screen
  void OnDoubleClick(wxMouseEvent &event);
  //! Schedules a re-rendering at the new size
  void OnSize(wxSizeEvent &event);
  //! Switches between full screen and a normal window
  void ToggleFullScreen();

  //! A temporary copy of the worksheet's configuration; outlives m_image
  std::unique_ptr<Configuration> m_configuration;
  //! The viewer's own copy of the image
  std::unique_ptr<Image> m_image;
  //! The image's original size in pixels
  wxSize m_imageSize;
  //! The panel the image is drawn on; a child window, owned by wxWidgets
  wxWindow *m_canvas = nullptr;
  //! The image as rendered for the last size it was drawn at
  wxBitmap m_rendered;
  //! The size (in physical pixels) m_rendered was rendered at
  wxSize m_renderedSize;
};

#endif // PLOTVIEWER_H
