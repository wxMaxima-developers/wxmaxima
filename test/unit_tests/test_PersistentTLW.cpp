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
  Tests wxm::PersistentTLW, which remembers window geometry without handing
  wxConfig an uninitialised int (see PersistentTLW.h).

  wxWidgets' own geometry restore reads "Maximized" into an uninitialised
  int; wxConfigBase::Read(key, int *) keeps that value when the key is
  missing and asserts it is below INT_MAX, so startup aborted at random with
  "int overflow in wxConfig::Read". The first scenario hands RestoreInt()
  exactly the value that made it assert.
*/

#include <wx/app.h>
#include <wx/config.h>
#include <wx/fileconf.h>
#include <wx/filename.h>
#include <wx/frame.h>
#include <wx/log.h>

#include "PersistentTLW.h"

#include <climits>

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

class TestApp : public wxApp {
public:
  bool OnInit() override { return true; }
};
wxDECLARE_APP(TestApp);

namespace {
//! How many wxWidgets assertions have failed since the counter was reset
int g_failedAsserts = 0;

//! Points wxConfig at a fresh, empty file for as long as it exists
struct EmptyConfig {
  EmptyConfig()
    : file(wxFileName::CreateTempFileName(wxS("wxm_persisttest"))),
      oldConfig(wxConfig::Set(new wxFileConfig(wxS("wxMaxima"), wxEmptyString,
                                               file))) {}
  ~EmptyConfig() {
    delete wxConfig::Set(oldConfig);
    wxRemoveFile(file);
  }
  wxString file;
  wxConfigBase *oldConfig;
};
} // namespace

/* Each window below is deleted right away, not Destroy()ed: a persistent
   object binds to its window's destroy event and only goes away when that
   event saves and unregisters it, so it has to stay registered until then,
   and the deletion has to happen while EmptyConfig still points wxConfig at
   the scratch file. A stack-held PersistentTLW, or an Unregister() before the
   window dies, leaves the event bound to a deleted object (ThreadSanitizer
   reports the use after free). */

SCENARIO("Restoring a field that isn't stored never asserts") {
  EmptyConfig config;
  wxFrame *frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  frame->SetName(wxS("persistentTLWTest"));
  wxm::PersistentTLW &persistent = *new wxm::PersistentTLW(frame);
  wxPersistenceManager::Get().Register(frame, &persistent);

  GIVEN("an int holding INT_MAX, as an uninitialised one may") {
    int value = INT_MAX;
    g_failedAsserts = 0;
    wxAssertHandler_t oldHandler =
      wxSetAssertHandler([](const wxString &, int, const wxString &,
                            const wxString &, const wxString &) {
        g_failedAsserts++;
      });
    const bool found = persistent.RestoreInt(wxS("Maximized"), &value);
    wxSetAssertHandler(oldHandler);

    THEN("the field is reported as missing, without an assertion") {
      CHECK(!found);
      CHECK(g_failedAsserts == 0);
    }
    THEN("the int is left as it was") {
      CHECK(value == INT_MAX);
    }
  }
  delete frame;
}

SCENARIO("A window's geometry survives being saved and restored") {
  EmptyConfig config;
  const wxString name = wxS("persistentTLWRoundtrip");
  const wxSize size(431, 287);

  wxFrame *first = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  first->SetName(name);
  const bool foundBeforeSaving = wxm::RegisterAndRestore(first);
  first->SetSize(size);
  delete first; // saves its geometry, see above

  wxFrame *second = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  second->SetName(name);
  const bool foundAfterSaving = wxm::RegisterAndRestore(second);
  const wxSize restoredSize = second->GetSize();
  delete second;

  THEN("nothing is found before anything was saved") {
    CHECK(!foundBeforeSaving);
  }
  THEN("a new window of the same name gets the stored size back") {
    CHECK(foundAfterSaving);
    CHECK(restoredSize == size);
  }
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
