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
#include <array>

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

wxString AttachmentCell::SanitizeName(const wxString &name) {
  wxString result = name.AfterLast(wxS('/')).AfterLast(wxS('\\'));
  // Characters MSW doesn't allow in file names, and control characters,
  // which nothing should have in one.
  static const wxString forbidden(wxS("<>:\"|?*"));
  wxString clean;
  for (const wxUniChar c : result) {
    if ((c < 32) || (c == 127) || (forbidden.Find(c) != wxNOT_FOUND))
      clean += wxS('_');
    else
      clean += c;
  }
  // No hidden files, and no "." or "..". MSW also ignores trailing dots and
  // blanks, which would make "evil.exe." an executable there.
  while (clean.StartsWith(wxS(".")))
    clean = clean.Mid(1);
  clean.Trim(true).Trim(false);
  while (clean.EndsWith(wxS(".")))
    clean.RemoveLast();
  if (clean.IsEmpty())
    clean = wxS("attachment");
  return clean;
}

bool AttachmentCell::IsRiskyToOpen(const wxString &name) {
  // Extensions systems run as a program, or as a script, when such a file is
  // opened. Not complete, which is why this only decides what is *offered*:
  // the user still opens the file with a program of their choice.
  static const std::array<const wxChar *, 40> risky = {
    wxS("exe"), wxS("com"),  wxS("bat"),    wxS("cmd"),     wxS("msi"),
    wxS("msp"), wxS("scr"),  wxS("pif"),    wxS("cpl"),     wxS("dll"),
    wxS("lnk"), wxS("url"),  wxS("reg"),    wxS("inf"),     wxS("hta"),
    wxS("js"),  wxS("jse"),  wxS("vbs"),    wxS("vbe"),     wxS("wsf"),
    wxS("wsh"), wxS("ps1"),  wxS("psm1"),   wxS("appref-ms"), wxS("jar"),
    wxS("sh"),  wxS("bash"), wxS("zsh"),    wxS("csh"),     wxS("command"),
    wxS("app"), wxS("pkg"),  wxS("desktop"), wxS("run"),    wxS("bin"),
    wxS("appimage"), wxS("py"), wxS("pl"),  wxS("rb"),      wxS("scpt")};
  const wxString ext = wxFileName(name).GetExt().Lower();
  if (ext.IsEmpty())
    // A file without an extension may well be a program on Linux and macOS
    return true;
  for (const wxChar *r : risky)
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

bool AttachmentCell::Open() const {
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
  ok = ok && wxLaunchDefaultApplication(path);
  if (!ok)
    LoggingMessageBox(
      wxString::Format(_("Could not open the attached file \"%s\"."), m_fileName),
      _("Error"), wxOK | wxICON_ERROR);
  return ok;
}

bool AttachmentCell::SaveAs(wxWindow *parent) const {
  wxFileDialog dialog(parent, _("Save Attachment As"), wxEmptyString, m_fileName,
                      wxFileSelectorDefaultWildcardStr,
                      wxFD_SAVE | wxFD_OVERWRITE_PROMPT);
  if (dialog.ShowModal() != wxID_OK)
    return false;
  if (WriteTo(dialog.GetPath()))
    return true;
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
