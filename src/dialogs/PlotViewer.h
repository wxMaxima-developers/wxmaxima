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
#include <wx/scrolwin.h>
#include <wx/tglbtn.h>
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

  Three buttons choose how the image is fitted (FitMode): all of it into the
  window, or as wide as the window, scrolling up and down, or as tall as the
  window, scrolling sideways -- the latter is what a plot many times wider
  than high (a long time series, a waveform) needs to be readable. The status
  bar says how much the image is enlarged and, for an enlarged plot, why
  that may not show more detail (see DetailHint()).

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

  //! How the image is fitted into the window
  enum class FitMode {
    window, //!< All of the image, as large as the window allows
    width,  //!< As wide as the window; scrolls vertically
    height  //!< As tall as the window; scrolls horizontally
  };

  /*! The largest rectangle with the image's aspect ratio that fits into area

    Centred in area. Empty if either size is.
  */
  static wxRect FitInto(wxSize image, wxSize area);

  /*! Where the image goes for this fit mode, in scrolled coordinates

    \param mode     How to fit the image.
    \param image    The image's size.
    \param area     The visible part of the canvas.
    \param maxSide  No side of the result gets longer than this...
    \param maxArea  ...nor its area larger than this: fitting a 1:50 image to
                    a window's width would otherwise ask for a bitmap no
                    graphics system can allocate. The result then keeps the
                    aspect ratio and is centred in the direction that would
                    have been filled.

    Fitting to the width fills area's width and is as high as the aspect
    ratio says; if that is less than area's height, it is centred vertically
    (and vice versa for the height). Empty if the image or area is.
  */
  static wxRect Place(FitMode mode, wxSize image, wxSize area,
                      int maxSide = 32000, double maxArea = 64e6);

  /*! The status bar's text for an image shown at this zoom factor

    \param zoom   How many window pixels one of the image's pixels takes up.
    \param isSvg  Is the image a scalable vector graphic (rendered anew at
                  every size) rather than a bitmap (only rescaled)?
    \param isPlot Was it made by a plot command (it can be popped out)?

    Says how much the image is enlarged. If it is enlarged noticeably, it
    also says why that may not show more detail: a bitmap only gets
    blurrier, and an SVG plot's curves still consist of only the points
    Maxima computed (nticks, adapt_depth, or grid for surfaces) -- the
    question this answers is why a plot doesn't get smoother when zoomed.
  */
  static wxString DetailHint(double zoom, bool isSvg, bool isPlot);

  /*! The image a double-click at this point should open a viewer for

    \param group The group cell that was double-clicked.
    \param point The point that was clicked, in worksheet (unscrolled)
                 coordinates.

    nullptr if there is no image with something to show at that point.
  */
  static ImgCellBase *ImageAt(const GroupCell *group, wxPoint point);

  //! The size of the image in its own pixels (its original size)
  wxSize GetImageSize() const { return m_imageSize; }
  //! Where on the canvas the image is drawn, in scrolled coordinates
  wxRect GetImageRect() const;
  //! The size of the area that can be scrolled through
  wxSize GetScrollableSize() const { return m_canvas->GetVirtualSize(); }
  //! The size of the part of the canvas that is visible
  wxSize GetVisibleSize() const { return m_canvas->GetClientSize(); }
  //! How the image is currently fitted into the window
  FitMode GetFitMode() const { return m_fitMode; }
  //! Fits the image into the window in a different way
  void SetFitMode(FitMode mode);
  //! The text the status bar shows
  wxString GetStatusText() const;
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
  //! When the image scrolls sideways, the ordinary wheel scrolls it sideways
  void OnMouseWheel(wxMouseEvent &event);
  //! Sets the scrollable area for the current fit mode and window size
  void UpdateScrolling();
  //! Shows the zoom factor and DetailHint() in the status bar
  void UpdateStatus();
  //! Switches between full screen and a normal window
  void ToggleFullScreen();

  //! A temporary copy of the worksheet's configuration; outlives m_image
  std::unique_ptr<Configuration> m_configuration;
  //! The viewer's own copy of the image
  std::unique_ptr<Image> m_image;
  //! The image's original size in pixels
  wxSize m_imageSize;
  //! The panel the image is drawn on; a child window, owned by wxWidgets
  wxScrolled<wxWindow> *m_canvas = nullptr;
  //! The buttons that choose the fit mode, in FitMode's order; owned by wxWidgets
  wxToggleButton *m_fitButtons[3] = {nullptr, nullptr, nullptr};
  //! How the image is fitted into the window
  FitMode m_fitMode = FitMode::window;
  //! Is the image a scalable vector graphic?
  bool m_isSvg = false;
  //! Was the image made by a plot command?
  bool m_isPlot = false;
  //! Wheel rotation not yet turned into whole units of sideways scrolling
  double m_wheelRemainder = 0;
  //! The image as rendered for the last size it was drawn at
  wxBitmap m_rendered;
  //! The size (in physical pixels) m_rendered was rendered at
  wxSize m_renderedSize;
};

#endif // PLOTVIEWER_H
