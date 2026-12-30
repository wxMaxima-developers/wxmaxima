// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//  Copyright (C) 2017-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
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

#ifndef MAXSIZECHOOSER_H
#define MAXSIZECHOOSER_H

#include "precomp.h"
#include <wx/wx.h>
#include <wx/statline.h>
#include <wx/spinctrl.h>

/*! The dialog that "Restrict Maximum size" in an image's right-click menu opens

  It shows the limits in centimetres. The image, and the maxWidth/maxHeight
  attributes a .wxmx saves them in, keep them in inches (Image::GetMaxWidth()),
  so the dialog takes and returns inches. A field the user didn't change
  returns exactly what it was given, rather than that rounded to the tenth of
  a centimetre the field shows.

  Until 2026-12 its title said millimetres, its fields centimetres and the
  image took the numbers as inches -- and its height field started with the
  image's height in pixels.
*/
class MaxSizeChooser : public wxDialog
{
public:
  /*! \param widthInches, heightInches The image's limits so far, in inches;
    <= 0 means: none.
  */
  MaxSizeChooser(wxWindow *parent, int id,
                 double widthInches,
                 double heightInches,
                 const wxPoint &pos = wxDefaultPosition,
                 const wxSize &size = wxDefaultSize, long style = wxDEFAULT_DIALOG_STYLE);

  //! The largest width the user chose, in inches; <= 0 means: no limit
  double GetMaxWidthInches() const
    { return Chosen(m_imageWidth, m_widthInches); }
  //! The largest height the user chose, in inches; <= 0 means: no limit
  double GetMaxHeightInches() const
    { return Chosen(m_imageHeight, m_heightInches); }

  //! A limit in inches as the dialog shows it: in centimetres, or -1 for none
  static double ToCentimetres(double inches);
  //! A limit the dialog shows (in centimetres; <= 0: none) in inches
  static double ToInches(double centimetres);

  //! The field for the width, in centimetres (for the tests)
  wxSpinCtrlDouble *WidthField() const { return m_imageWidth; }
  //! The field for the height, in centimetres (for the tests)
  wxSpinCtrlDouble *HeightField() const { return m_imageHeight; }

private:
  //! What a field asks for: the limit it was given if it wasn't changed
  static double Chosen(const wxSpinCtrlDouble *field, double givenInches);
  wxSpinCtrlDouble *m_imageWidth;
  wxSpinCtrlDouble *m_imageHeight;
  //! The limits the dialog was given, in inches
  double m_widthInches;
  double m_heightInches;
  wxButton *button_1;
  wxButton *button_2;
};

#endif // MAXSIZECHOOSER_H
