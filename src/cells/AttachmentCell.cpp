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
  This file defines the class AttachmentCell, a file attached to a worksheet.
*/

#include "AttachmentCell.h"
#include "CellImpl.h"
#include "Dirstructure.h"
#include "StringUtils.h"
#include "dialogs/LoggingMessageDialog.h"
#include <wx/ffile.h>
#include <wx/filedlg.h>
#include <wx/filename.h>
#include <wx/utils.h>
#include <algorithm>

AttachmentCell::AttachmentCell(GroupCell *group, Configuration *config,
                               const wxString &name, const wxMemoryBuffer &data)
  : TextCell(group, config, DisplayText(SanitizeName(name), data), TS_TEXT),
    m_fileName(SanitizeName(name)), m_data(data) {}

const wxString AttachmentCell::GetToolTip(wxPoint point) const {
  // Not a tooltip set with SetToolTip(): a cell that has one gets the yellow
  // background that marks warnings.
  if (!ContainsPoint(point))
    return {};
  return _("A file attached to this worksheet. Double-click it to open it, "
           "or right-click it to save it elsewhere.");
}

AttachmentCell::AttachmentCell(GroupCell *group, const AttachmentCell &cell)
  : AttachmentCell(group, cell.m_configuration, cell.m_fileName, cell.m_data) {
  CopyCommonData(cell);
}

DEFINE_CELL(AttachmentCell)

wxString AttachmentCell::DisplayText(const wxString &name,
                                     const wxMemoryBuffer &data) {
  return wxString::Format(_("Attached file: %s (%s)"), name,
                          wxFileName::GetHumanReadableSize(
                            wxULongLong(data.GetDataLen())));
}

const wxString &AttachmentCell::ArchiveDirectory() {
  static const wxString dir(wxS("attachments/"));
  return dir;
}

wxString AttachmentCell::ArchivePath(std::size_t number, const wxString &name) {
  return ArchiveDirectory() + wxString::Format(wxS("%zu/"), number) +
    SanitizeName(name);
}

wxString AttachmentCell::RegisterForSaving() const {
  // Numbered by the attachments already collected for this save, which is
  // what makes the names unique within one .wxmx: the list is emptied at the
  // start of every save (and of every copy to the clipboard).
  std::size_t number = 1;
  for (const auto &file : m_configuration->GetFilesToSave())
    if (file.FileName().StartsWith(ArchiveDirectory()))
      number++;
  const wxString path = ArchivePath(number, m_fileName);
  m_configuration->PushFileToSave(path, m_data);
  return path;
}

wxString AttachmentCell::FallbackNote() const {
  // Deliberately not translated: this text ends up in the file, and is read
  // by whoever opens it with an old version, in whatever language they use.
  // It names 26.12 as that is the last release that doesn't know
  // attachments.
  return FallbackNotePrefix() + m_fileName + wxS(" (") +
    wxFileName::GetHumanReadableSize(wxULongLong(m_data.GetDataLen())) +
    wxS("). wxMaxima 26.12 and older cannot open attached files, and saving "
        "this worksheet with them deletes the file.]");
}

const wxString &AttachmentCell::FallbackNotePrefix() {
  static const wxString prefix(wxS("[Attached file: "));
  return prefix;
}

namespace {
/*! Unicode format characters (category Cf) that could disguise a file name

  Bidi overrides and isolates reorder what is displayed, so "evil\u202Efdp.exe"
  would be shown as "evilexe.pdf"; zero-width characters hide where a name
  differs from another. wxWidgets has no API for a character's category, so
  these are the Cf ranges that matter in practice.
*/
bool IsInvisibleFormatChar(wxUniChar c) {
  const auto v = c.GetValue();
  return (v == 0x00AD) || (v == 0x061C) || (v == 0x180E) ||
    ((v >= 0x200B) && (v <= 0x200F)) || ((v >= 0x202A) && (v <= 0x202E)) ||
    ((v >= 0x2060) && (v <= 0x206F)) || (v == 0xFEFF) ||
    ((v >= 0xFFF9) && (v <= 0xFFFB)) || ((v >= 0xE0000) && (v <= 0xE007F));
}

/*! The name without the dots and blanks at its end

  What MSW makes of a file name: it drops them, so "a.exe . " names the file
  "a.exe".
*/
wxString WithoutTrailingDotsAndBlanks(wxString name) {
  while (!name.IsEmpty() &&
         ((name.Last() == wxS('.')) || wxIsspace(name.Last())))
    name.RemoveLast();
  return name;
}
} // namespace

wxString AttachmentCell::SanitizeName(const wxString &name) {
  wxString result = name.AfterLast(wxS('/')).AfterLast(wxS('\\'));
  // Characters MSW doesn't allow in file names, and control characters,
  // which nothing should have in one.
  static const wxString forbidden(wxS("<>:\"|?*"));
  wxString clean;
  for (const wxUniChar c : result) {
    if ((c < 32) || (c == 127) || (forbidden.Find(c) != wxNOT_FOUND) ||
        IsInvisibleFormatChar(c))
      clean += wxS('_');
    else
      clean += c;
  }
  // MSW ignores a name's trailing dots and blanks, which would make
  // "evil.exe." an executable there. In any order, too: removing first the
  // blanks and then the dots made "evil.exe ." into "evil.exe ", whose
  // extension "exe " no check knows, but which MSW saves, and runs, as
  // "evil.exe".
  clean = WithoutTrailingDotsAndBlanks(clean);
  // No hidden files, and no "." or "..".
  while (!clean.IsEmpty() && ((clean[0] == wxS('.')) || wxIsspace(clean[0])))
    clean.Remove(0, 1);
  if (clean.IsEmpty())
    clean = wxS("attachment");
  return clean;
}

bool AttachmentCell::IsRiskyToOpen(const wxString &name) {
  // Extensions systems run as a program, or as a script, when such a file is
  // opened. Not complete, which is why this only decides what is *offered*:
  // the user still opens the file with a program of their choice.
  static const wxStringCharType *const risky[] = {
    // MSW programs, installers, scripts and shortcuts
    wxS("exe"), wxS("com"), wxS("bat"), wxS("cmd"), wxS("msi"), wxS("msp"),
    wxS("scr"), wxS("pif"), wxS("cpl"), wxS("dll"), wxS("lnk"), wxS("url"),
    wxS("reg"), wxS("inf"), wxS("hta"), wxS("js"), wxS("jse"), wxS("vbs"),
    wxS("vbe"), wxS("wsf"), wxS("wsh"), wxS("ws"), wxS("wsc"), wxS("sct"),
    wxS("scf"), wxS("shs"), wxS("ps1"), wxS("psm1"), wxS("appref-ms"),
    wxS("chm"), wxS("msc"), wxS("msix"), wxS("msixbundle"), wxS("appx"),
    wxS("appxbundle"), wxS("appinstaller"), wxS("application"),
    wxS("gadget"), wxS("settingcontent-ms"), wxS("library-ms"),
    wxS("searchconnector-ms"), wxS("diagcab"), wxS("xll"), wxS("mht"),
    wxS("mhtml"),
    // Disk images: mounting one drops the Mark of the Web of its contents
    wxS("iso"), wxS("img"), wxS("vhd"), wxS("vhdx"), wxS("dmg"),
    // Office documents that may contain macros
    wxS("docm"), wxS("dotm"), wxS("xlsm"), wxS("xltm"), wxS("xlam"),
    wxS("pptm"), wxS("potm"), wxS("ppam"), wxS("ppsm"),
    // Java
    wxS("jar"), wxS("jnlp"),
    // Unix shells, macOS and Linux programs, packages and links
    wxS("sh"), wxS("bash"), wxS("zsh"), wxS("csh"), wxS("command"),
    wxS("terminal"), wxS("tool"), wxS("workflow"), wxS("action"),
    wxS("webloc"), wxS("inetloc"), wxS("app"), wxS("pkg"), wxS("desktop"),
    wxS("run"), wxS("bin"), wxS("appimage"), wxS("deb"), wxS("rpm"),
    wxS("flatpakref"), wxS("flatpakrepo"), wxS("scpt"),
    // Interpreted languages
    wxS("py"), wxS("pyw"), wxS("pyz"), wxS("pyc"), wxS("pl"), wxS("rb")};
  // As MSW reads the name, so that "evil.exe ." counts as the "evil.exe"
  // it would be saved as. SanitizeName() already removes these characters;
  // this is for any other name the check is asked about.
  const wxString ext =
    wxFileName(WithoutTrailingDotsAndBlanks(name)).GetExt().Lower();
  if (ext.IsEmpty())
    // A file without an extension may well be a program on Linux and macOS
    return true;
  for (const wxStringCharType *r : risky)
    if (ext == r)
      return true;
  return false;
}

bool AttachmentCell::WriteTo(const wxString &path) const {
  wxFFile file(path, wxS("wb"));
  if (!file.IsOpened())
    return false;
  if (m_data.GetDataLen() &&
      (file.Write(m_data.GetData(), m_data.GetDataLen()) != m_data.GetDataLen()))
    return false;
  return file.Close();
}

void AttachmentCell::CopyMarkOfTheWeb([[maybe_unused]] const wxString &from,
                                      [[maybe_unused]] const wxString &to) {
#ifdef __WXMSW__
  if (from.IsEmpty())
    return;
  // An NTFS alternate data stream is opened like a file named file:stream
  wxFFile source(from + wxS(":Zone.Identifier"), wxS("rb"));
  if (!source.IsOpened())
    return;
  wxString zone;
  if (!source.ReadAll(&zone, wxConvUTF8) || zone.IsEmpty())
    return;
  wxFFile target(to + wxS(":Zone.Identifier"), wxS("wb"));
  if (target.IsOpened())
    target.Write(zone, wxConvUTF8);
#endif
}

bool AttachmentCell::Open(const wxString &worksheetFile) const {
  if (IsRiskyToOpen(m_fileName)) {
    LoggingMessageBox(
      wxString::Format(_("\"%s\" might be a program. wxMaxima doesn't open such "
                         "files, as a worksheet can come from anybody. Save it "
                         "with \"Save Attachment As...\" instead, if you trust it."),
                       m_fileName),
      _("Attachment not opened"), wxOK | wxICON_WARNING);
    return false;
  }

  // The file keeps its name, so the system knows which program opens it. So
  // it gets a directory of its own, in a place only this user can read.
  wxString base = Dirstructure::UserConfDir();
  if (!base.IsEmpty()) {
    if (!base.EndsWith(wxFileName::GetPathSeparator()))
      base += wxFileName::GetPathSeparator();
    base += wxS("tmp");
    if (!wxFileName::DirExists(base))
      wxFileName::Mkdir(base, wxS_IRUSR | wxS_IWUSR | wxS_IXUSR, wxPATH_MKDIR_FULL);
    base += wxFileName::GetPathSeparator();
  }
  // CreateTempFileName() makes a file of a name nobody else has, which then
  // becomes our directory.
  const wxString dir = wxFileName::CreateTempFileName(base + wxS("attachment_"));
  bool ok = !dir.IsEmpty() && wxRemoveFile(dir) &&
    wxFileName::Mkdir(dir, wxS_IRUSR | wxS_IWUSR | wxS_IXUSR);
  const wxString path = dir + wxFileName::GetPathSeparator() + m_fileName;
  ok = ok && WriteTo(path);
  if (ok)
    CopyMarkOfTheWeb(worksheetFile, path);
  ok = ok && wxLaunchDefaultApplication(path);
  if (!ok)
    LoggingMessageBox(
      wxString::Format(_("Could not open the attached file \"%s\"."), m_fileName),
      _("Error"), wxOK | wxICON_ERROR);
  return ok;
}

bool AttachmentCell::SaveAs(wxWindow *parent, const wxString &worksheetFile) const {
  wxFileDialog dialog(parent, _("Save Attachment As"), wxEmptyString, m_fileName,
                      wxFileSelectorDefaultWildcardStr,
                      wxFD_SAVE | wxFD_OVERWRITE_PROMPT);
  if (dialog.ShowModal() != wxID_OK)
    return false;
  if (WriteTo(dialog.GetPath())) {
    CopyMarkOfTheWeb(worksheetFile, dialog.GetPath());
    return true;
  }
  LoggingMessageBox(
    wxString::Format(_("Could not write \"%s\"."), dialog.GetPath()),
    _("Error"), wxOK | wxICON_ERROR);
  return false;
}

void AttachmentCell::Draw(wxDC *dc, wxDC *antialiassingDC) {
  TextCell::Draw(dc, antialiassingDC);
  if (!DrawThisCell() || IsDrawnHidden())
    return;
  // A frame, so it reads as a thing one can click on, not as a line of text.
  const wxRect rect = GetRect();
  dc->SetPen(*wxThePenList->FindOrCreatePen(m_configuration->GetColor(TS_LINK),
                                            1, wxPENSTYLE_SOLID));
  dc->SetBrush(*wxTRANSPARENT_BRUSH);
  dc->DrawRoundedRectangle(rect, std::max(2, rect.GetHeight() / 6));
}

wxString AttachmentCell::ToString() const {
  return wxS("[") + GetValue() + wxS("]");
}

wxString AttachmentCell::ToTeX() const {
  // Plain text: escape what LaTeX would read as a command or a comment.
  wxString text;
  for (const wxUniChar c : GetValue()) {
    switch (static_cast<wxChar>(c.GetValue())) {
    case wxS('\\'): text += wxS("\\textbackslash{}"); break;
    case wxS('~'): text += wxS("\\textasciitilde{}"); break;
    case wxS('^'): text += wxS("\\textasciicircum{}"); break;
    case wxS('{'): case wxS('}'): case wxS('$'): case wxS('&'):
    case wxS('#'): case wxS('%'): case wxS('_'):
      text += wxS('\\');
      text += c;
      break;
    default:
      text += c;
    }
  }
  return wxS("\\fbox{") + text + wxS("}");
}

wxString AttachmentCell::ToTypst() const {
  // Typst's string literals only need the quote and the backslash escaped.
  wxString text = GetValue();
  text.Replace(wxS("\\"), wxS("\\\\"));
  text.Replace(wxS("\""), wxS("\\\""));
  return wxS("#box(stroke: 0.5pt, inset: 2pt)[#\"") + text + wxS("\"]");
}

wxString AttachmentCell::ToMathML() const {
  return wxS("<mtext>") + XMLescape(GetValue()) + wxS("</mtext>");
}
