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
  Declares wxm::PageSettings, the paper a worksheet is printed on.
*/

#ifndef PAGESETTINGS_H
#define PAGESETTINGS_H

#include "precomp.h"
#include <wx/defs.h>
#include <wx/gdicmn.h>
#include <wx/string.h>
#include <optional>

class wxXmlNode;

namespace wxm {

/*! The paper a worksheet is printed or exported to PDF on

  The user's configuration holds a default (Configuration::DefaultPageSettings()),
  and a document may carry settings of its own, saved in its .wxmx
  (Configuration::DocumentPageSettings()). Printing, the PDF export and the
  page view (Configuration::PageView()) all use the document's settings if it
  has any, else the default ones (Configuration::PageSettingsInUse()).

  The margins are in millimetres. The scale makes everything on the paper
  bigger or smaller, as the "Print scale" always did.
*/
struct PageSettings
{
  //! The paper size, as wxWidgets' print dialog knows it
  wxPaperSize paper = wxPAPER_A4;
  //! Portrait or landscape
  wxPrintOrientation orientation = wxPORTRAIT;
  //! The margins, in mm
  double marginTop = 10;
  double marginBottom = 10;
  double marginLeft = 10;
  double marginRight = 10;
  //! Makes everything on paper bigger (> 1) or smaller (< 1)
  double scale = 1.0;
  /*! The printer resolution text is measured for, in dots per inch

    Every text engine rounds the width of each character to whole device
    pixels, so a line is a little longer or shorter at one resolution than
    at another (about 0.3% between 600 and 1200 dpi). The page view, the
    print preview, the printout and the PDF all measure text as if printed
    at this resolution, whatever the real one, so they break lines and pages
    in the same places (Configuration::TextExtent()). Setting it to the
    printer's own resolution makes the printed text fit its room exactly.
  */
  long layoutDpi = DefaultLayoutDpi;
  //! The layoutDpi a document without one gets: the commonest printer resolution
  static constexpr long DefaultLayoutDpi = 600;

  bool operator==(const PageSettings &) const = default;

  /*! The size of the paper in mm, as it is oriented

    A paper size wxWidgets' paper database doesn't know (wxPAPER_NONE, or a
    value from a newer wxWidgets) is taken to be A4.
  */
  wxRealPoint PaperSizeMm() const;
  /*! The size of the part of the paper inside the margins, in mm

    Never less than 10 mm in either direction, however big the margins are,
    so that something can always be printed.
  */
  wxRealPoint PrintableSizeMm() const;

  /*! The size of the printable area in the worksheet's unzoomed pixels

    wxMaxima's sizes are meant for a 96 dpi screen (see Printout), and the
    scale makes everything on paper bigger, which leaves less of the
    worksheet's pixels room on a page. Multiplied by the zoom factor this is
    how wide and tall a page is in the worksheet.
  */
  wxRealPoint PrintableSizeAt96Dpi() const;

  /*! Makes the values sensible: margins between 0 and 100 mm, a scale
      between 0.1 and 4, a layout resolution between 72 and 4800 dpi, a
      paper size wxWidgets knows. Reading a .wxmx
      someone else wrote must not produce a page nothing fits on.
  */
  PageSettings &Sanitize();

  /*! The attributes a .wxmx's root element stores these settings in

    Starts with a space; each attribute's name starts with "page_", which
    no older wxMaxima reads, so older versions just ignore it.
  */
  wxString ToXMLAttributes() const;
  /*! The settings a .wxmx's root element stores, if it stores any

    \return std::nullopt if the document has no page settings of its own
            (no "page_paper" attribute): it uses the default ones then.
  */
  static std::optional<PageSettings> FromXML(const wxXmlNode *root);

  //! The paper's name in the language of the user interface ("A4 sheet, 210 x 297 mm")
  static wxString PaperName(wxPaperSize paper);

  /*! The paper a number read from a file or the configuration stands for

    Never cast such a number to wxPaperSize directly: the enum only holds
    the values from wxPAPER_NONE to its last paper, and putting any other
    number into it is undefined behaviour (UBSan: "load of value 99999,
    which is not a valid value for type 'wxPaperSize'").

    eturn wxPAPER_NONE for a number no paper has, which Sanitize() then
            makes A4. So is a paper a newer wxWidgets than the one wxMaxima
            was compiled with might add.
  */
  static wxPaperSize PaperFromNumber(long number);
  //! As PaperFromNumber(), for the orientation: anything but wxLANDSCAPE is portrait
  static wxPrintOrientation OrientationFromNumber(long number);
};

} // namespace wxm

#endif // PAGESETTINGS_H
