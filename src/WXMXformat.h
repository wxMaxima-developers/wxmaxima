// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2008-2009 Ziga Lenarcic <zigalenarcic@users.sourceforge.net>
//            (C) 2012-2013 Doug Ilijev <doug.ilijev@gmail.com>
//            (C) 2015-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
//            (C) 2020      Kuba Ober <kuba@bertec.com>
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

#ifndef WXMXFORMAT_H
#define WXMXFORMAT_H

#include <memory>
#include "cells/GroupCell.h"
#include "Configuration.h"
#include <vector>

#define DOCUMENT_VERSION_MAJOR 1
/*! The part of the .wxmx format version number that appears after the dot.

  - Updated to version 1.1 after user selectable animation-speeds were introduced:
  Old wxMaxima versions play them back in the default speed instead but still
  open the file.
  - Bumped to version 1.2 after saving highlighting was introduced: Older versions
  of wxMaxima will ignore the highlighting on opening .wxmx files.
  - Bumped to version 1.3 after sub-subsections were introduced:
  Old wxMaxima versions interpret them as subsections but still open the file.
  - Bumped to version 1.4 when we started allowing to embed .jpg images in a .wxmx
  file. wxMaxima versions between 13.04 and 15.08 replace these images by a
  "image cannot be loaded" marker but will correctly display the rest of the file.
  - Bumped to version 1.5 when GroupCells were added an attribute that allows them to
  be used as an answer to questions.
  - Bumped to version 1.6 when files could be attached to a worksheet
  (GC_TYPE_ATTACHMENT). Older versions show an attachment as a text cell that
  says what is missing, and lose the file when they save the worksheet. So
  only a file that contains an attachment says 1.6, which makes them warn
  that it may not load correctly; every other file still says 1.5 (see
  DocumentVersionMinor()), as they can open it without losing anything.

  This is the newest version this wxMaxima reads without a warning.
*/
#define DOCUMENT_VERSION_MINOR 6

namespace Format
{
  /*! The minor format version a document with these files to save needs

    1.6 if one of them is an attachment, else 1.5. See DOCUMENT_VERSION_MINOR.
  */
  int DocumentVersionMinor(const Configuration *configuration);

  //! The text of the format.txt file at the start of every .wxmx
  wxString WXMXFormatDescription();

  bool ExportToWXMX(GroupCell *cells, const wxString &file,
                    Configuration *configuration, ViewCellPointers *cellPointers,
                    const std::vector<wxString> &variables, const GroupCell * const cursorCell = nullptr);

  /*! The cells as one self-contained XML document (GH #2474)

    The same XML a .wxmx keeps in its content.xml -- but where a .wxmx keeps
    the images and gnuplot files those cells refer to next to it in the zip
    archive, this document carries them itself, base64-encoded:

        <wxMaximaDocument version="1.5" zoom="100">
          <cell type="text">...</cell>
          <cell type="code">...<img>image1.png</img>...</cell>
          <attachments>
            <file name="image1.png">iVBORw0KGgo...</file>
          </attachments>
        </wxMaximaDocument>

    This is what wxMaxima puts on the clipboard when cells are copied, as it
    keeps everything a .wxm loses: text formatting, output, images.
    TreeFromXMLDocument() reads it back.

    \param cells The first cell; it and every cell after it are written.
  */
  wxString CellsToXMLDocument(const GroupCell *cells, Configuration *configuration);

  /*! Reads a document CellsToXMLDocument() wrote

    \return The cells, or nullptr if xml isn't such a document.
  */
  std::unique_ptr<GroupCell> TreeFromXMLDocument(const wxString &xml,
                                                 Configuration *configuration);

  //! The name of the element that holds a self-contained document's files
  inline const wxString &AttachmentsTag() {
    static const wxString tag(wxS("attachments"));
    return tag;
  }

}

#endif // WXMXFORMAT_H
