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
  Tests for Configuration::FindProgram(), which turns the configured Maxima
  (on Linux by default the bare name "maxima") or help browser into a path.

  It used to accept a bare name that existed in the current directory before
  looking anywhere else -- and the current directory is wherever wxMaxima was
  started from, e.g. the folder of a double-clicked worksheet. Whoever could
  put a file named "maxima" there had it run instead of Maxima.
*/

#include <wx/app.h>
#include <wx/ffile.h>
#include <wx/filefn.h>
#include <wx/filename.h>
#include <wx/log.h>
#include <wx/utils.h>

#include "Configuration.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

class TestApp : public wxApp {
public:
  bool OnInit() override { return true; }
};
wxDECLARE_APP(TestApp);

namespace {
//! A private directory holding one (empty) "program", removed again on exit.
class ProgramDir {
public:
  explicit ProgramDir(const wxString &programName) {
    m_dir = wxFileName::CreateTempFileName(wxS("wxm-findprogram"));
    wxRemoveFile(m_dir);
    wxMkdir(m_dir, 0700);
    m_program = m_dir + wxFileName::GetPathSeparator() + programName;
    wxFFile(m_program, wxS("w")).Write(wxS("#!/bin/sh\n"));
  }
  ~ProgramDir() {
    wxRemoveFile(m_program);
    wxRmdir(m_dir);
  }
  const wxString &Dir() const { return m_dir; }
  const wxString &Program() const { return m_program; }

private:
  wxString m_dir;
  wxString m_program;
};

//! Changes the current directory for one scope.
class ChangeCwd {
public:
  explicit ChangeCwd(const wxString &dir) : m_old(wxGetCwd()) {
    wxSetWorkingDirectory(dir);
  }
  ~ChangeCwd() { wxSetWorkingDirectory(m_old); }

private:
  wxString m_old;
};

//! Sets an environment variable for one scope.
class SetEnv {
public:
  SetEnv(const wxString &name, const wxString &value) : m_name(name) {
    m_had = wxGetEnv(name, &m_old);
    wxSetEnv(name, value);
  }
  ~SetEnv() {
    if (m_had)
      wxSetEnv(m_name, m_old);
    else
      wxUnsetEnv(m_name);
  }

private:
  wxString m_name;
  wxString m_old;
  bool m_had = false;
};
} // namespace

SCENARIO("A program in the current directory is not run by its bare name") {
  GIVEN("a directory containing a file named like the configured program") {
    const ProgramDir planted(wxS("wxm-findprogram-test-prog"));
    WHEN("it is the current directory and not in the PATH") {
      const ChangeCwd cwd(planted.Dir());
      const SetEnv path(wxS("PATH"), wxS("/nonexistent-wxm-dir"));
      THEN("the bare name isn't found") {
        CHECK(Configuration::FindProgram(wxS("wxm-findprogram-test-prog")).IsEmpty());
      }
      THEN("an explicit path to it still is") {
        CHECK(Configuration::FindProgram(planted.Program()) == planted.Program());
        const wxString relative = wxString(wxS(".")) +
          wxFileName::GetPathSeparator() + wxS("wxm-findprogram-test-prog");
        CHECK(Configuration::FindProgram(relative) == relative);
      }
    }
    WHEN("its directory is in the PATH") {
      const SetEnv path(wxS("PATH"), planted.Dir());
      THEN("the bare name is found there, as an absolute path") {
        const wxString found =
          Configuration::FindProgram(wxS("wxm-findprogram-test-prog"));
        CHECK(wxFileName(found).IsAbsolute());
        CHECK(wxFileName(found).SameAs(wxFileName(planted.Program())));
      }
    }
  }
}

SCENARIO("A missing program is reported as not found") {
  CHECK(Configuration::FindProgram(wxEmptyString).IsEmpty());
  const SetEnv path(wxS("PATH"), wxS("/nonexistent-wxm-dir"));
  CHECK(Configuration::FindProgram(wxS("wxm-no-such-program")).IsEmpty());
}

int main(int argc, char **argv) {
  wxLog::EnableLogging(false);
  wxApp::SetInstance(new TestApp());
  wxEntryStart(argc, argv);
  wxTheApp->CallOnInit();

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
