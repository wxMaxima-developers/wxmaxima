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
  Unpacks the HTML manual that is compiled into the binary.
*/

#include "EmbeddedHelp.h"

#include <wx/file.h>
#include <wx/filefn.h>
#include <wx/filename.h>
#include <wx/log.h>
#include <wx/tokenzr.h>
#include <wx/utils.h>

#include <cstring>

namespace wxm {

EmbeddedData EmbeddedHelp::m_archive;

namespace {
//! Creates a directory (and its parents) only the user may enter
bool MakePrivateDirectory(const wxString &dir) {
  return wxFileName::DirExists(dir) ||
    wxFileName::Mkdir(dir, wxS_IRUSR | wxS_IWUSR | wxS_IXUSR, wxPATH_MKDIR_FULL);
}

//! True if the file exists and holds exactly these bytes
bool SameContents(const wxString &name, const wxMemoryBuffer &contents) {
  if (!wxFileExists(name) || (wxFileName::GetSize(name) != contents.GetDataLen()))
    return false;
  wxFile file(name);
  if (!file.IsOpened())
    return false;
  wxMemoryBuffer existing(contents.GetDataLen());
  const ssize_t got = file.Read(existing.GetWriteBuf(contents.GetDataLen()),
                                contents.GetDataLen());
  return (got == static_cast<ssize_t>(contents.GetDataLen())) &&
    (std::memcmp(existing.GetData(), contents.GetData(), contents.GetDataLen()) == 0);
}
} // namespace

bool EmbeddedHelp::SafeMemberName(const wxString &name) {
  if (name.IsEmpty() || name.StartsWith(wxS("/")) || name.Contains(wxS("\\")) ||
      name.Contains(wxS(":")))
    return false;
  wxStringTokenizer parts(name, wxS("/"), wxTOKEN_RET_EMPTY_ALL);
  while (parts.HasMoreTokens()) {
    const wxString part = parts.GetNextToken();
    if (part.IsEmpty() || (part == wxS(".")) || (part == wxS("..")))
      return false;
  }
  return true;
}

bool EmbeddedHelp::Extract(const EmbeddedArchive &archive, const wxString &dir) {
  const auto names = archive.Names();
  if (names.empty() || !MakePrivateDirectory(dir))
    return false;
  bool ok = true;
  for (const auto &name : names) {
    if (!SafeMemberName(name)) {
      wxLogMessage(wxS("Embedded manual: refusing the file name %s"), name);
      continue;
    }
    wxMemoryBuffer contents;
    if (!archive.Read(name, contents)) {
      ok = false;
      continue;
    }
    wxFileName file(dir, wxEmptyString);
    wxStringTokenizer parts(name, wxS("/"));
    while (parts.CountTokens() > 1)
      file.AppendDir(parts.GetNextToken());
    file.SetFullName(parts.GetNextToken());
    if (!MakePrivateDirectory(file.GetPath())) {
      ok = false;
      continue;
    }
    // Unchanged files are left alone: wxMaxima unpacks the manual at every
    // start, and reading a file is cheaper than writing it.
    if (SameContents(file.GetFullPath(), contents))
      continue;
    // Written beside the target, then renamed over it: renaming is atomic,
    // so a wxMaxima reading the manual meanwhile sees the old or the new
    // file, never a part of one.
    const wxString temporary =
      file.GetFullPath() + wxString::Format(wxS(".%lu.part"), wxGetProcessId());
    {
      wxFile out;
      if (!out.Create(temporary, true, wxS_IRUSR | wxS_IWUSR) ||
          (out.Write(contents.GetData(), contents.GetDataLen()) != contents.GetDataLen()) ||
          !out.Close()) {
        wxRemoveFile(temporary);
        ok = false;
        continue;
      }
    }
    if (!wxRenameFile(temporary, file.GetFullPath(), true)) {
      // On Windows a file another process has open can't be replaced. It
      // came from the same kind of archive, so keep it.
      wxRemoveFile(temporary);
      if (!wxFileExists(file.GetFullPath()))
        ok = false;
    }
  }
  return ok;
}

wxString EmbeddedHelp::Directory(const wxString &userConfDir) {
  // Once per session: -1 = not tried yet, 0 = failed, 1 = unpacked
  static int state = -1;
  static wxString directory;
  if (state >= 0)
    return directory;
  state = 0;
  if (!Available())
    return {};
  wxString dir = userConfDir;
  if (dir.IsEmpty())
    return {};
  if (!dir.EndsWith(wxFileName::GetPathSeparator()))
    dir += wxFileName::GetPathSeparator();
  dir += wxS("manual");
  if (!Extract(EmbeddedArchive(m_archive), dir)) {
    wxLogMessage(wxS("Could not unpack the compiled-in manual into %s"), dir);
    return {};
  }
  state = 1;
  directory = dir;
  wxLogMessage(wxS("Unpacked the compiled-in manual into %s"), dir);
  return directory;
}

} // namespace wxm
