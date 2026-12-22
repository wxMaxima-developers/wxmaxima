// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2015      Gunter Königsmann <wxMaxima@physikbuch.de>
//            (C) 2013 Doug Ilijev <doug.ilijev@gmail.com>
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
  This file declares the class DirStructure

  DirStructure informs about what directory is to be found where on the current system.
*/

#ifndef DIRSTRUCTURE_H
#define DIRSTRUCTURE_H



#include "precomp.h"
#include <wx/wx.h>
#include <wx/string.h>
#include <wx/stdpaths.h>
#include <wx/utils.h>

/*! An object that represents the directory structure wxMaxima is installed in

  wxMaxima finds its data in different places on different operating systems:
  - wxStandardPaths::GetExecutablePath() on windows
  - PREFIX+"/share/wxMaxima/" on Linux
  - wxStandardPaths::GetExecutablePath()+"/wxMaxima.app/Contents/Resources" on mac.

  - on linux in
*/
class Dirstructure
{
public:
  //! The constructor and destructor
  Dirstructure();
  ~Dirstructure(){ m_dirStructure = nullptr; }
private:
  //! The directory all data is stored relative to.
  static wxString ResourcesDir();

public:
  //! The directory the user stores its data in.
  static wxString UserConfDir() {return m_userConfDir;}

  /*! A directory only this user can enter, for wxMaxima's throwaway files

    A mode-0700 "tmp" subdirectory of UserConfDir(). Unlike the shared
    system temp directory nobody else can plant a file or a symlink there
    under a name wxMaxima is about to use.

    \return the directory with a trailing path separator, or an empty string
    if it couldn't be created (UserConfDir() unknown or unusable).
  */
  static wxString PrivateTempDir();
  /*! Creates an empty file only the current user can read

    In PrivateTempDir() or, if there is none, in the system's temporary
    directory.

    \param prefix What the file's name starts with (on MS Windows only its first
    three characters are used)
    \param extension The file's extension, including the dot
    \return The file's full path, or an empty string if it can't be created.
  */
  static wxString CreatePrivateTempFile(const wxString &prefix, const wxString &extension);
  //! Set the directory the user stores its data in.
  static void UserConfDir(const wxString &userConfDir);

  //! The directory general data is stored in
  static wxString DataDir();

  //! The directory the help file is stored in
  wxString HelpDir() const {return m_helpDir;}
  //! Set the directory the help file is stored in
  void HelpDir(const wxString &helpDir){m_helpDir = helpDir;}

  /*! The file private accelerator key information is stored in

   */
  static wxString UserAutocompleteFile();

  //! The path to wxMaxima's own AutoComplete file
  static wxString AutocompleteFile()
    { return DataDir() + wxS("/autocomplete.txt"); }

  /*! The directory the locale data is to be found in

    Is only used on MSW and MAC
  */
  static wxString LocaleDir()
    { return ResourcesDir() + wxS("/locale"); }

  //! The executable file path to the maxima executable (or .bat on Windows)
  static wxString MaximaDefaultLocation();

  static wxString AnchorsCacheFile()
    {
      // UserConfDir() already ends in a path separator; don't add another or the
      // cache path gets a stray "//" (a "strange directory" in the logs).
      return UserConfDir() + "manual_anchors.xml";
    }

  static Dirstructure *Get()
    {
      return m_dirStructure;
    }
private:
  wxString m_helpDir;
  static wxString m_userConfDir;
  static Dirstructure *m_dirStructure;
};

#endif // DIRSTRUCTURE_H
