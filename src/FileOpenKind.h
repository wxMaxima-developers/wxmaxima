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
  Decides whether wxMaxima can open a file it was handed, and how.

  A file given on the command line, by the desktop ("Open with") or by the
  macOS Finder used to be opened whatever it was: every one got a window and
  a Maxima process of its own, and anything that wasn't a worksheet was sent
  to Maxima as load("file"). Selecting wxmaxima.exe and its DLLs and opening
  them with wxMaxima therefore started dozens of windows and Maxima
  processes at once, each asking its Lisp to load an executable -- which
  GCL, for one, really tries to link in as native code. The machine ran out
  of memory long before anything useful happened.

  Opening a file is now refused unless its type is one wxMaxima knows, and a
  file whose format is text is refused if it looks binary. Loading a package
  stays possible for the package types Maxima itself recognises; the "Load
  package" menu, which the user picks a file for explicitly, is unaffected.

  Deliberately GUI-free, so test_FileOpenKind can check it directly.
*/

#ifndef WXM_FILEOPENKIND_H
#define WXM_FILEOPENKIND_H

#include <wx/arrstr.h>
#include <wx/string.h>

#include <vector>

namespace wxm {

//! What wxMaxima does with a file it is asked to open
enum class FileOpenKind {
  WxmWorksheet,  //!< .wxm (and its backup .wxm~): read into the worksheet
  WxmxWorksheet, //!< .wxmx (and .wxmx~, .zip): read into the worksheet
  MacFile,       //!< .mac or xmaxima's .out: read into the worksheet
  XmlWorksheet,  //!< .xml, the content.xml from a broken .wxmx
  Demo,          //!< .dem: run by Maxima's demo()
  Package,       //!< a Lisp or Maxima source package: run by Maxima's load()
  Unsupported    //!< anything else: refused
};

/*! Which kind of file this is, judged by its name alone

  A "#uuid" suffix, by which a cell in a worksheet can be addressed, is
  ignored.
*/
FileOpenKind ClassifyFileForOpening(const wxString &file);

/*! True if the start of the file looks like binary data rather than text

  Looks at the first few kilobytes: a NUL byte, or the signature of a
  Windows, Linux or macOS executable, counts as binary. A file that can't be
  read counts as not binary; opening it will report that properly.
*/
bool FileLooksBinary(const wxString &file);

/*! Why wxMaxima won't open this file, or an empty string if it will

  Combines ClassifyFileForOpening() with FileLooksBinary() for the kinds that
  are text. The file has to exist for the content check; whether it exists
  is not checked here.
*/
wxString WhyFileCannotBeOpened(const wxString &file);

/*! A file name as a Maxima string literal, quotes included

  For building commands like load("file"). A file name on Linux and macOS
  may contain a double quote, which used to end the string early: importing
  a CSV file named `data.csv"),system("...` ran a shell command. A backslash
  is a Maxima escape character too, so an unescaped Windows path lost all of
  its backslashes.
*/
wxString MaximaStringLiteral(const wxString &str);

/*! A Lisp expression that evaluates to str, for use in a `:lisp-quiet` command

  Everything that isn't a constant and goes into a `:lisp` command has to pass
  through this: file names, and whatever was read from a worksheet. A variable
  name from a .wxmx once was pasted between plain quotes, so a name containing
  a quote ended the string and the rest of it ran as Lisp code as soon as the
  worksheet was opened.

  Escaping the quotes and backslashes isn't enough: Maxima reads a `:lisp`
  command up to the end of the line, string or not, and takes what follows
  for ordinary Maxima input. Lisp strings know no escape sequence for a line
  break, so a text containing control characters becomes a
  `(concatenate 'string ...)` that adds them by their code. Everything else
  is a plain string literal.
*/
wxString LispStringExpression(const wxString &str);

/*! The write_data() command the "Export Matrix/List to CSV" wizards send

  \p data is Maxima code naming what to write, \p separator the separator
  as Maxima code ('comma, 'tab, ...). The file name goes through
  MaximaStringLiteral(): it used to be pasted between plain quotes, so a
  quote in it could inject Maxima code, and every backslash of a Windows
  path was lost.
*/
wxString WriteDataCommand(const wxString &data, const wxString &file,
                          const wxString &separator);

/*! What dropping a file onto the worksheet does with it

  See ClassifyDroppedFile().
*/
enum class FileDropAction {
  InsertFileName, //!< The file's name is typed into the cell being edited
  OpenWorksheet,  //!< Opened, in this window if it is empty, else in a new one
  InsertImage,    //!< Becomes an image cell
  Attach          //!< Becomes an attachment cell (see AttachmentCell)
};

/*! What to do with a file dropped onto the worksheet

  Worksheets are opened and images become image cells, as they always did;
  a `.txt` file, or any file dropped with Shift held, has its name inserted
  as text. Every other file is attached to the worksheet: before attachments
  existed it was refused.

  \param file The file's name; only the name is looked at.
  \param insertName True if the file's name is to be inserted whatever the
         file is (Shift held while dropping).
  \param attach True if the file is to be attached whatever it is (Ctrl,
         on macOS Cmd, held while dropping): an image as the file rather
         than as a picture, or a worksheet that belongs to this one.
         \p insertName wins if both are set.
*/
FileDropAction ClassifyDroppedFile(const wxString &file, bool insertName,
                                   bool attach);

/*! What the menu shown after a right-button drag offers for these files

  Attaching them and inserting their names always works; opening them only
  if every one of them is a worksheet, and inserting them as images only if
  every one is an image. In the order the menu lists them.
*/
std::vector<FileDropAction> PossibleDropActions(const wxArrayString &files);

} // namespace wxm

#endif // WXM_FILEOPENKIND_H
