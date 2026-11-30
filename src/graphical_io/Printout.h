// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2016 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file declares the class MathPrintOut

  MathPrintOut is the class that handles printing.
*/

#ifndef MATHPRINTOUT_H
#define MATHPRINTOUT_H

#include "precomp.h"
#include <wx/wx.h>
#include <wx/print.h>
#include <wx/dcmemory.h>

#include <vector>

#include "cells/GroupCell.h"
#include "graphical_io/PageSettings.h"

class Printout : public wxPrintout
{
public:
  Printout(const wxString& title, GroupCell *tree, double scaleFactor);

  /*! Decides where the pages start, see wxm::BreakIntoPages()

    The PDF export breaks its pages the same way.
  */
  void BreakPages();

  /*! Determine the sizes of all worksheet objects
   */
  void Recalculate();

  /*! Is called by wxWidgets when it wants us to print a specific page */
  bool OnPrintPage(int num) override;

  bool HasPage(int num) override;

  void GetPageInfo(int *minPage, int *maxPage, int *fromPage, int *toPage) override;

  bool OnBeginDocument(int startPage, int endPage) override;

  void OnPreparePrinting() override;

  //! The paper the worksheet is printed on: the document's, if it has its own
  const wxm::PageSettings &GetPageSettings() const { return m_pageSettings; }

  /*! The part of the page inside the margins, in device units

    The margins come from the page settings, in mm.
  */
  wxRect PrintableArea();

private:
  //! The page settings this printout uses, see GetPageSettings()
  wxm::PageSettings m_pageSettings;
  //! The copy of the worksheet we print
  std::unique_ptr<GroupCell> m_tree;
  //! The worksheet y coordinate each page starts at (see wxm::BreakIntoPages())
  std::vector<wxCoord> m_pageStarts;
  //! The config that is active during printing
  Configuration m_configuration;
  //! A pointer to m_configuration we can point to
  Configuration *const m_configPointer;
#if defined(__GNUC__) && !defined(__clang__) && __GNUC__ < 12
  // GCC < 12 doesn't support [[maybe_unused]] on non-static data members and
  // warns "attribute ignored" about it (fixed in GCC 12); Clang needs the
  // attribute here to silence -Wunused-private-field, so it can't just be
  // removed.
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wattributes"
#endif
  [[maybe_unused]] const double m_scaleFactor;
#if defined(__GNUC__) && !defined(__clang__) && __GNUC__ < 12
#pragma GCC diagnostic pop
#endif
  // Sets Configuration::Printing() to true while we print
  Printing m_printing;
};

#endif // MATHPRINTOUT_H
