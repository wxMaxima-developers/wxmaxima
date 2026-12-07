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
  Tests EmbeddedHelp, which unpacks the HTML manual compiled into wxMaxima
  so that the help sidebar and a web browser can show it.

  Most scenarios use an archive made here; a build with WXM_EMBED_HELP also
  links the real one into this test, and then it is checked that the manual
  is in it and that every picture a manual shows came along.
*/

#include "EmbeddedHelp.h"

#include <wx/dir.h>
#include <wx/ffile.h>
#include <wx/filename.h>
#include <wx/init.h>
#include <wx/mstream.h>
#include <wx/regex.h>
#include <wx/zipstrm.h>

#include <string>
#include <utility>
#include <vector>

// Not CATCH_CONFIG_MAIN: see test_SyntaxErrorLocation.cpp for why.
#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

using wxm::EmbeddedArchive;
using wxm::EmbeddedHelp;

#ifdef WXM_TEST_REAL_MANUAL
WXM_DECLARE_EMBEDDED(test_manual);
#endif

namespace {
using Bytes = std::vector<unsigned char>;

Bytes MakeZip(const std::vector<std::pair<wxString, std::string>> &files) {
  wxMemoryOutputStream memory;
  {
    wxZipOutputStream zip(memory);
    for (const auto &[name, contents] : files) {
      zip.PutNextEntry(name);
      zip.Write(contents.data(), contents.size());
    }
    zip.Close();
  }
  Bytes bytes(memory.GetSize());
  memory.CopyTo(bytes.data(), bytes.size());
  return bytes;
}

std::string ReadFile(const wxString &name) {
  wxFFile file(name, wxS("rb"));
  REQUIRE(file.IsOpened());
  wxString contents;
  REQUIRE(file.ReadAll(&contents, wxConvUTF8));
  return contents.utf8_string();
}

//! A fresh directory, removed with all it holds when this goes out of scope
class ScratchDir {
public:
  ScratchDir() {
    const wxString file = wxFileName::CreateTempFileName(wxS("wxm_help_test"));
    wxRemoveFile(file);
    m_dir = file;
  }
  ~ScratchDir() { wxFileName::Rmdir(m_dir, wxPATH_RMDIR_RECURSIVE); }
  ScratchDir(const ScratchDir &) = delete;
  ScratchDir &operator=(const ScratchDir &) = delete;
  wxString Path(const wxString &name) const {
    return m_dir + wxFileName::GetPathSeparator() + name;
  }
  const wxString &Dir() const { return m_dir; }

private:
  wxString m_dir;
};
} // namespace

SCENARIO("Only archive members that stay inside the directory are unpacked") {
  CHECK(EmbeddedHelp::SafeMemberName(wxS("wxmaxima.html")));
  CHECK(EmbeddedHelp::SafeMemberName(wxS("de/SidePanes.png")));
  CHECK_FALSE(EmbeddedHelp::SafeMemberName(wxS("")));
  CHECK_FALSE(EmbeddedHelp::SafeMemberName(wxS("../evil.html")));
  CHECK_FALSE(EmbeddedHelp::SafeMemberName(wxS("de/../../evil.html")));
  CHECK_FALSE(EmbeddedHelp::SafeMemberName(wxS("/etc/evil")));
  CHECK_FALSE(EmbeddedHelp::SafeMemberName(wxS("de//x.png")));
  CHECK_FALSE(EmbeddedHelp::SafeMemberName(wxS("./x.png")));
  CHECK_FALSE(EmbeddedHelp::SafeMemberName(wxS("C:x.png")));
  CHECK_FALSE(EmbeddedHelp::SafeMemberName(wxS("de\\..\\..\\evil")));
}

SCENARIO("An embedded manual is unpacked") {
  const Bytes archive = MakeZip({{wxS("wxmaxima.html"), "<html>English</html>"},
                                 {wxS("wxmaxima.de.html"), "<html>Deutsch</html>"},
                                 {wxS("de/SidePanes.png"), std::string("\x89PNG\0x", 6)},
                                 {wxS("../evil.html"), "outside"}});
  const EmbeddedArchive embedded({archive.data(), archive.size()});
  ScratchDir scratch;
  const wxString target = scratch.Path(wxS("manual"));
  WHEN("it is unpacked into a directory that doesn't exist yet") {
    REQUIRE(EmbeddedHelp::Extract(embedded, target));
    THEN("every file is there, subdirectories included, byte for byte") {
      const wxString sep = wxFileName::GetPathSeparator();
      CHECK(ReadFile(target + sep + wxS("wxmaxima.html")) == "<html>English</html>");
      CHECK(ReadFile(target + sep + wxS("wxmaxima.de.html")) == "<html>Deutsch</html>");
      CHECK(wxFileName(target + sep + wxS("de") + sep + wxS("SidePanes.png")).GetSize() == 6);
    }
    THEN("a member whose name leads outside was not written") {
      CHECK_FALSE(wxFileExists(scratch.Path(wxS("evil.html"))));
    }
    THEN("no temporary file is left behind") {
      wxArrayString files;
      wxDir::GetAllFiles(target, &files);
      CHECK(files.size() == 3);
    }
#ifndef __WINDOWS__
    THEN("nobody but the user can enter the directory") {
      wxStructStat info;
      REQUIRE(wxStat(target, &info) == 0);
      CHECK((info.st_mode & 0777) == 0700);
    }
#endif
    AND_WHEN("a file was changed and it is unpacked again") {
      {
        wxFFile file(target + wxFileName::GetPathSeparator() + wxS("wxmaxima.html"), wxS("wb"));
        file.Write(wxS("<html>Replaced</html>"));
      }
      REQUIRE(EmbeddedHelp::Extract(embedded, target));
      THEN("the compiled-in contents are back") {
        CHECK(ReadFile(target + wxFileName::GetPathSeparator() + wxS("wxmaxima.html")) ==
              "<html>English</html>");
      }
    }
  }
  GIVEN("an archive without data") {
    THEN("nothing is unpacked, and that is reported") {
      CHECK_FALSE(EmbeddedHelp::Extract(EmbeddedArchive(wxm::EmbeddedData{}), target));
    }
  }
  GIVEN("a build without a compiled-in manual") {
    THEN("there is no directory to show it from") {
      EmbeddedHelp::SetArchive({});
      CHECK_FALSE(EmbeddedHelp::Available());
      CHECK(EmbeddedHelp::Directory(scratch.Dir()).IsEmpty());
    }
  }
}

#ifdef WXM_TEST_REAL_MANUAL
SCENARIO("The manual compiled into wxMaxima is complete") {
  const EmbeddedArchive manual(WXM_EMBEDDED(test_manual));
  const auto names = manual.Names();
  auto has = [&names](const wxString &name) {
    return std::find(names.begin(), names.end(), name) != names.end();
  };
  REQUIRE(has(wxS("wxmaxima.html")));
  CHECK(has(wxS("wxmaxima.css")));
  wxRegEx picture(wxS("src=\"(\\./)?([^\":]+)\""), wxRE_ADVANCED);
  REQUIRE(picture.IsValid());
  int manuals = 0;
  for (const auto &name : names) {
    if (!name.EndsWith(wxS(".html")))
      continue;
    ++manuals;
    INFO("Manual: " << name.utf8_string());
    wxMemoryBuffer contents;
    REQUIRE(manual.Read(name, contents));
    wxString html = wxString::FromUTF8(static_cast<const char *>(contents.GetData()),
                                       contents.GetDataLen());
    // Every picture the manual shows, except those it takes from the web
    while (picture.Matches(html)) {
      const wxString file = picture.GetMatch(html, 2);
      INFO("Picture: " << file.utf8_string());
      CHECK(has(file));
      size_t start, length;
      picture.GetMatch(&start, &length, 0);
      html = html.Mid(start + length);
    }
  }
  CHECK(manuals >= 1);
}
#endif

int main(int argc, char *argv[]) {
  wxInitializer init;
  return Catch::Session().run(argc, argv);
}
