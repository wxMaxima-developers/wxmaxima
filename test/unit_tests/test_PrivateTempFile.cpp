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
  Dirstructure::CreatePrivateTempFile(), which autosaving writes to: nobody
  else may read the file, and no other file may be left behind.
*/

#include <wx/app.h>
#include <wx/dir.h>
#include <wx/filename.h>
#include <wx/log.h>

#include "Dirstructure.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

SCENARIO("A private temporary file is created where only its user can read it") {
  // A temporary directory of our own standing in for ~/.maxima
  const wxString userDir = wxFileName::CreateTempFileName(wxS("wxm_private_temp"));
  REQUIRE(!userDir.IsEmpty());
  REQUIRE(wxRemoveFile(userDir));
  Dirstructure::UserConfDir(userDir);

  const wxString first = Dirstructure::CreatePrivateTempFile(wxS("untitled_"), wxS(".wxmx"));
  const wxString second = Dirstructure::CreatePrivateTempFile(wxS("untitled_"), wxS(".wxmx"));
  CHECK(wxFileExists(first));
  CHECK(wxFileExists(second));
  CHECK(first != second);
  CHECK(first.StartsWith(Dirstructure::PrivateTempDir()));
  // MS Windows only uses the first three characters of the prefix.
  CHECK(wxFileName(first).GetFullName().StartsWith(wxS("unt")));
#ifndef __WXMSW__
  CHECK(wxFileName(first).GetFullName().StartsWith(wxS("untitled_")));
#endif
  CHECK(first.EndsWith(wxS(".wxmx")));

  // The name without the extension, which wxWidgets created, is gone again.
  wxArrayString files;
  wxDir::GetAllFiles(Dirstructure::PrivateTempDir(), &files);
  CHECK(files.GetCount() == 2);

#ifdef __UNIX__
  wxStructStat info;
  REQUIRE(wxStat(Dirstructure::PrivateTempDir(), &info) == 0);
  CHECK((info.st_mode & 0077) == 0);
#endif
  CHECK(wxFileName::Rmdir(userDir, wxPATH_RMDIR_RECURSIVE));
}

class TestApp : public wxApp {
public:
  bool OnInit() override { return true; }
};
wxDECLARE_APP(TestApp);

int main(int argc, char **argv) {
  wxLog::EnableLogging(false);
  wxApp::SetInstance(new TestApp());
  wxEntryStart(argc, argv);
  wxTheApp->CallOnInit();
  const int result = Catch::Session().run(argc, argv);
  wxEntryCleanup();
  return result;
}
