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

#ifndef ATTACHMENTCELL_H
#define ATTACHMENTCELL_H

#include "TextCell.h"
#include <wx/buffer.h>

/*! A file attached to the worksheet

  The output of a GC_TYPE_ATTACHMENT GroupCell: a file of any kind (a PDF, a
  spreadsheet, measured data, ...) that travels inside the .wxmx. It is
  shown as a framed line naming the file and its size; the file itself can
  be opened with the program the system uses for its type, or saved
  elsewhere.

  How it is stored, and why it is stored that way, is described at
  GroupCell::ToXML(): in short, an attachment is written as an ordinary text
  cell carrying an extra attribute, so that older wxMaxima versions show a
  note explaining what is missing instead of failing to open the file.

  The file's contents are a reference-counted wxMemoryBuffer, so copying the
  cell (undo, copy and paste) doesn't copy the file.
*/
class AttachmentCell final : public TextCell
{
public:
  /*! An attachment

    \param name The file's name, without a directory. It is passed through
                SanitizeName(), as it may come from a file someone else wrote.
    \param data The file's contents
  */
  AttachmentCell(GroupCell *group, Configuration *config, const wxString &name,
                 const wxMemoryBuffer &data);
  AttachmentCell(GroupCell *group, const AttachmentCell &cell);
  std::unique_ptr<Cell> Copy(GroupCell *group) const override;
  const CellTypeInfo &GetInfo() override;

  //! The file's name, without a directory
  const wxString &GetFileName() const { return m_fileName; }
  //! The file's contents
  const wxMemoryBuffer &GetData() const { return m_data; }

  /*! Where in a .wxmx (or in the attachments of a clipboard document) the
    file is stored

    "attachments/<n>/<name>": a directory per attachment, so two attachments
    of the same name don't collide, and the file keeps its name (and with
    it the extension programs recognise it by) when someone unpacks the
    .wxmx with an ordinary zip program.
  */
  static wxString ArchivePath(std::size_t number, const wxString &name);
  //! The prefix every ArchivePath() starts with
  static const wxString &ArchiveDirectory();

  /*! Hands the file to the configuration's list of files to save and
    returns the name it will be saved under

    Called by GroupCell::ToXML(), once per save.
  */
  wxString RegisterForSaving() const;

  /*! The text older wxMaxima versions show instead of the attachment

    They read the attachment as a text cell, so this is the first line of
    that text cell. Names the file and the last version that cannot show it.
  */
  wxString FallbackNote() const;
  //! What FallbackNote() starts with, which tells it apart from a caption
  static const wxString &FallbackNotePrefix();

  /*! Makes a file name safe to create a file with

    Keeps only the part after the last (back)slash, removes characters that
    are invalid in a file name on any of our platforms, and leading dots, so
    that a crafted .wxmx can't make wxMaxima write outside the directory it
    chose, or create a hidden file. Returns "attachment" if nothing is left.
  */
  static wxString SanitizeName(const wxString &name);

  /*! True if a file of this name might be run as a program when opened

    Opening an attachment means handing it to whatever program the system
    associates with its type, which for an executable or a script is the
    attachment itself. A worksheet may come from anywhere, so wxMaxima only
    offers to save such a file, not to open it.
  */
  static bool IsRiskyToOpen(const wxString &name);

  /*! Writes the file to a directory only the user can read, and opens it
    with the program the system associates with its type

    \param worksheetFile The file the worksheet was loaded from, if any. On
           MSW its "Mark of the Web" (which zone it was downloaded from)
           is copied to the extracted file, so that e.g. an Office
           document from the internet still opens in Protected View.
    \return false, after telling the user why, if that didn't work, or if
            IsRiskyToOpen() refused.
  */
  bool Open(const wxString &worksheetFile) const;

  /*! Saves the file under a name the user picks

    \param parent The parent window of the file dialog
    \param worksheetFile As for Open(): its Mark of the Web goes with the file
    \return false if the user cancelled, or the file couldn't be written.
  */
  bool SaveAs(wxWindow *parent, const wxString &worksheetFile) const;

  /*! Gives a file the "Mark of the Web" another file has

    MSW records where a downloaded file came from in its Zone.Identifier
    stream, and programs that open documents use that to decide whether to
    trust them. A file wxMaxima writes from a downloaded worksheet would lack
    it. Does nothing on other systems, or if \p from has no such stream.
  */
  static void CopyMarkOfTheWeb(const wxString &from, const wxString &to);

  //! Writes the file to the given path; returns false on failure
  bool WriteTo(const wxString &path) const;

  void Draw(wxDC *dc, wxDC *antialiassingDC) override;
  const wxString GetToolTip(wxPoint point) const override;

  //! The group writes the attachment, see GroupCell::ToXML()
  wxString ToXML() const override { return {}; }
  wxString ToString() const override;
  wxString ToTeX() const override;
  wxString ToTypst() const override;
  wxString ToMathML() const override;
  wxString ToOMML() const override { return {}; }
  wxString ToMatlab() const override { return ToString(); }

private:
  //! The text the cell displays: the name and the size of the file
  static wxString DisplayText(const wxString &name, const wxMemoryBuffer &data);

  //! The file's name, without a directory
  wxString m_fileName;
  //! The file's contents
  wxMemoryBuffer m_data;
};

#endif // ATTACHMENTCELL_H
