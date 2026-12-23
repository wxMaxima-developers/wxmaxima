// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2015-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
//            (C) 2008-2009 Ziga Lenarcic <zigalenarcic@users.sourceforge.net>
//            (C) 2011-2011 cw.ahbong <cw.ahbong@gmail.com>
//            (C) 2012-2013 Doug Ilijev <doug.ilijev@gmail.com>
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
  This file defines the class DirStructure

  DirStructure informs about what directory is to be found where on the current
  system.
*/

#include "Dirstructure.h"
#include "dialogs/LoggingMessageDialog.h"
#include "Version.h"
#include "BuildConfig.h"
#include "PackagePrefixes.h"
#include <wx/dir.h>
#include <wx/filefn.h>
#include <wx/filename.h>

Dirstructure::Dirstructure():
  m_helpDir(ResourcesDir())
{
  m_dirStructure = this;

  // The path Gentoo hides the manual at
  if (wxDirExists(m_helpDir + wxString::Format("/doc/wxmaxima-%s", WXMAXIMA_VERSION)))
    m_helpDir += wxString::Format("/doc/wxmaxima-%s", WXMAXIMA_VERSION);
  if (wxDirExists(m_helpDir + wxS("/doc/wxmaxima")))
    m_helpDir += wxS("/doc/wxmaxima");

  if (wxDirExists(m_helpDir + wxS("/html")))
    m_helpDir += wxS("/html");

  if (wxDirExists(m_helpDir + wxS("/info")))
    m_helpDir += wxS("/info");

  if (wxDirExists(m_helpDir + wxS("/help")))
    m_helpDir += wxS("/help");

  if (!wxGetEnv(wxS("MAXIMA_USERDIR"), &m_userConfDir))
    m_userConfDir = wxGetHomeDir();
  m_userConfDir += "/";

#ifndef __WXMSW__
  m_userConfDir += wxS(".");
#endif

  m_userConfDir += wxS("maxima");

  if (!wxDirExists(m_userConfDir)) {
    if (!wxMkdir(m_userConfDir, wxS_DIR_DEFAULT))
      wxLogMessage(_("Warning: Cannot create %s, the directory maxima keeps "
                     "configuration, user packages and caches in.\n"
                     "Make sure that your system's home directory "
                     "is set up correctly"),
                   m_userConfDir.mb_str());
  }
  m_userConfDir += "/";
}

wxString Dirstructure::PrivateTempDir() {
  wxString dir = UserConfDir();
  if (dir.IsEmpty())
    return {};
  if (!dir.EndsWith(wxFileName::GetPathSeparator()))
    dir += wxFileName::GetPathSeparator();
  dir += wxS("tmp");
  if (!wxFileName::DirExists(dir) &&
      !wxFileName::Mkdir(dir, wxS_IRUSR | wxS_IWUSR | wxS_IXUSR, wxPATH_MKDIR_FULL))
    return {};
  return dir + wxFileName::GetPathSeparator();
}

wxString Dirstructure::CreatePrivateTempFile(const wxString &prefix,
                                             const wxString &extension) {
  const wxString temp = wxFileName::CreateTempFileName(PrivateTempDir() + prefix);
  if (temp.IsEmpty())
    return {};
  // wxWidgets can't give a temporary file an extension.
  if (!wxRenameFile(temp, temp + extension, false)) {
    wxRemoveFile(temp);
    return {};
  }
  return temp + extension;
}

void Dirstructure::UserConfDir(const wxString &userConfDir) {
  // The path typically arrives as maxima's maxima_userdir variable; a
  // gcl-compiled maxima reports it with a trailing newline, which used to
  // end up in a directory named "...\n".
  wxString trimmed = userConfDir;
  trimmed.Trim(true).Trim(false);
  wxFileName dir(trimmed + wxS("/"));
  dir.MakeAbsolute();
  m_userConfDir = dir.GetFullPath();
  if (!wxDirExists(m_userConfDir))
    // wxMkdir's 2nd parameter is the permission bits: passing the
    // wxPATH_MKDIR_FULL flag (=1) here used to create the directory with
    // mode 0001, unwritable for everyone - which then broke every cache
    // maxima or wxMaxima keeps in the user directory.
    wxFileName::Mkdir(m_userConfDir, wxS_DIR_DEFAULT, wxPATH_MKDIR_FULL);
}

wxString Dirstructure::ResourcesDir() {
  wxString exepath = wxStandardPaths::Get().GetExecutablePath();
  if (!exepath.IsEmpty()) {
    // Our resources dir is somewhere near to the dir the binary can be found.
    wxFileName exe(exepath);

    // We only need the drive and the directory part of the path to the binary
    exe.ClearExt();
    exe.SetName(wxEmptyString);

    // If the binary is in a source or bin folder the resources dir is one level
    // above
    wxArrayString dirs = exe.GetDirs();
    if ((dirs.Last().Upper() == wxS("SRC")) ||
        (dirs.Last().Upper() == wxS("BIN"))) {
      exe.RemoveLastDir();
      dirs = exe.GetDirs();
    }

    // If the binary is in the wxMaxima folder the resources dir is two levels
    // above as we are in MacOS/wxmaxima
    if ((dirs.Last().Upper() == wxS("MACOS")))
      exe.RemoveLastDir();

    // If there is a Resources folder the resources are there
    if (wxDirExists(exe.GetPath() + wxS("/Resources")))
      exe.AppendDir("Resources");

    // If there is a share folder the resources are there
    if (wxDirExists(exe.GetPath() + wxS("/share")))
      exe.AppendDir("share");

    exepath = exe.GetPath();
  } else {
    exepath = wxString::FromUTF8(CMAKE_INSTALL_PREFIX);
  }
  return exepath;
}

wxString Dirstructure::DataDir() {
  wxString dir = ResourcesDir();
  if (wxDirExists(dir + wxS("/data")))
    dir += wxS("/data");
  if (wxDirExists(dir + wxS("/wxMaxima")))
    dir += wxS("/wxMaxima");

  return dir;
}

wxString Dirstructure::MaximaDefaultLocation() {
  wxFileName exe = wxStandardPaths::Get().GetExecutablePath();
  exe.MakeAbsolute();
  wxFileName maxima;
#if defined __WXMSW__ || defined __WXOSX__
  // The path is an argument, never part of the format: a "%" in it would
  // make wxLogMessage() read arguments that were never passed.
  const auto logNotFound = [](const wxString &path) {
    wxLogMessage(_("Maxima not found as %s"), path);
  };
  // Declared only on the platforms whose branches below use it; on other
  // platforms (e.g. Linux) that code is #if'd out, so an unconditional
  // declaration would be an unused variable and -Werror would reject it.
  wxString maximaLocation;
#endif

  // -------------------------- MS Windows only ------------------------
#if defined __WXMSW__
  wxString exeDir = exe.GetPathWithSep();
  maxima = exeDir + "../bin/maxima.bat";
  maxima.MakeAbsolute();
  if (wxFileExists(maximaLocation = maxima.GetFullPath()))
    return maximaLocation;

  logNotFound(maximaLocation);
  maxima = exeDir + "maxima.bat";
  maxima.MakeAbsolute();
  if (wxFileExists(maximaLocation = maxima.GetFullPath()))
    return maximaLocation;

  logNotFound(maximaLocation);
  maxima = exeDir + "bin/maxima.bat";
  maxima.MakeAbsolute();
  if (wxFileExists(maximaLocation = maxima.GetFullPath()))
    return maximaLocation;

  logNotFound(maximaLocation);
  maxima = exeDir + "../maxima.bat";
  maxima.MakeAbsolute();
  if (wxFileExists(maximaLocation = maxima.GetFullPath()))
    return maximaLocation;

  logNotFound(maximaLocation);
  maxima = exeDir + "maxima";
  maxima.MakeAbsolute();
  if (wxFileExists(maximaLocation = maxima.GetFullPath()))
    return maximaLocation;

  logNotFound(maximaLocation);
  maxima = exeDir + "bin/maxima";
  maxima.MakeAbsolute();
  if (wxFileExists(maximaLocation = maxima.GetFullPath()))
    return maximaLocation;

  logNotFound(maximaLocation);
  maxima = exeDir + "../maxima";
  maxima.MakeAbsolute();
  if (wxFileExists(maximaLocation = maxima.GetFullPath()))
    return maximaLocation;

  logNotFound(maximaLocation);
  maxima = exeDir + "../bin/maxima";
  maxima.MakeAbsolute();
  if (wxFileExists(maximaLocation = maxima.GetFullPath()))
    return maximaLocation;

  logNotFound(maximaLocation);
#elif defined __WXOSX__

  // -------------------------- Mac OS only ------------------------

  // The package managers' prefixes, starting with the one wxMaxima was built
  // for (GH #1347)
  for (const auto &prefix : wxm::PackagePrefixes(wxString::FromUTF8(CMAKE_INSTALL_PREFIX))) {
    maximaLocation = prefix + wxS("/bin/maxima");
    if (wxFileExists(maximaLocation))
      return maximaLocation;
    logNotFound(maximaLocation);
  }

  maximaLocation = "/Applications/Maxima.app";
  if (wxFileExists(maximaLocation))
    return maximaLocation;

  logNotFound(maximaLocation);
  maximaLocation = "/Applications/maxima.app";
  if (wxFileExists(maximaLocation))
    return maximaLocation;

  logNotFound(maximaLocation);
  maximaLocation = "/usr/bin/maxima";
  if (wxFileExists(maximaLocation))
    return maximaLocation;

  wxString exeDir = exe.GetPathWithSep();
  logNotFound(maximaLocation);
  maxima = exeDir + "maxima";
  maxima.MakeAbsolute();
  if (wxFileExists(maximaLocation = maxima.GetFullPath()))
    return maximaLocation;

  logNotFound(maximaLocation);
#endif
  return wxS("maxima");
}

wxString Dirstructure::UserAutocompleteFile() {
  wxString newFileName = UserConfDir() + wxS("wxmaxima.ac");
  // Older versions used other names for this file. Take over the newest of
  // them that exists -- only one: renaming a second one onto the first would
  // silently replace the user's symbols with an even older list.
  for (const auto &oldName : {wxS(".wxmaxima.ac"), wxS(".wxmax.ac")}) {
    if (wxFileExists(newFileName))
      break;
    const wxString potentialOldFile = UserConfDir() + oldName;
    if (wxFileExists(potentialOldFile) &&
        !wxRenameFile(potentialOldFile, newFileName, false))
      wxLogMessage(_("Cannot rename %s to %s"), potentialOldFile, newFileName);
  }
  return newFileName;
}

Dirstructure *Dirstructure::m_dirStructure = nullptr;
wxString Dirstructure::m_userConfDir;
