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
  The configuration dialog shows the settings it is given: those of the
  configuration, those imported from a file, and a warning where one only
  takes effect after a restart.
*/

#include <functional>
#include <wx/app.h>
#include <wx/choice.h>
#include <wx/config.h>
#include <wx/fileconf.h>
#include <wx/filename.h>
#include <wx/log.h>
#include <wx/radiobut.h>
#include <wx/spinctrl.h>
#include <wx/textctrl.h>

#include "Configuration.h"
#include "dialogs/ConfigDialogue.h"
#include "dialogs/LoggingMessageDialog.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxString g_configFile;

//! An empty user configuration, so scenarios don't influence each other
void FreshConfig() {
  delete wxConfig::Set(nullptr);
  if (wxFileExists(g_configFile))
    wxRemoveFile(g_configFile);
  wxConfig::Set(new wxFileConfig(wxS("wxMaxima"), wxEmptyString, g_configFile));
}

//! Is there a window below `parent` for which `matches` is true?
bool AnyWindow(const wxWindow *parent, const std::function<bool(const wxWindow *)> &matches) {
  for (const wxWindow *child : parent->GetChildren())
    if (matches(child) || AnyWindow(child, matches))
      return true;
  return false;
}

bool TextShown(const wxWindow *parent, const wxString &text) {
  return AnyWindow(parent, [&](const wxWindow *window) {
    const auto *ctrl = dynamic_cast<const wxTextCtrl *>(window);
    return ctrl && (ctrl->GetValue() == text);
  });
}

bool NumberShown(const wxWindow *parent, int number) {
  return AnyWindow(parent, [&](const wxWindow *window) {
    const auto *ctrl = dynamic_cast<const wxSpinCtrl *>(window);
    return ctrl && (ctrl->GetValue() == number);
  });
}

//! Remembers what is logged; a wxLogBuffer is emptied when it is shown
class MessageCollector : public wxLog {
public:
  wxString m_messages;
protected:
  void DoLogText(const wxString &msg) override { m_messages += msg + wxS("\n"); }
};

bool RadioButtonSet(const wxWindow *parent, const wxString &label) {
  return AnyWindow(parent, [&](const wxWindow *window) {
    const auto *button = dynamic_cast<const wxRadioButton *>(window);
    return button && (button->GetLabel() == label) && button->GetValue();
  });
}
} // namespace

SCENARIO("The dialog shows how long numbers are displayed") {
  FreshConfig();
  {
    Configuration config;
    config.ShowAllDigits(true);
    config.LineBreaksInLongNums(false);
    config.WriteSettings();
  }
  auto *dialog = new ConfigDialogue(nullptr);
  CHECK(RadioButtonSet(dialog, wxS("Display all digits")));
  dialog->Destroy();
}

SCENARIO("Importing settings shows what the file contains") {
  FreshConfig();
  const wxString exported = wxFileName::CreateTempFileName(wxS("wxm_exported"));
  {
    Configuration config;
    config.DocumentclassOptions(wxS("fleqn,imported"));
    config.SetDisplayedDigits(77);
    config.WriteSettings(exported);
  }
  FreshConfig();
  auto *dialog = new ConfigDialogue(nullptr);
  REQUIRE_FALSE(TextShown(dialog, wxS("fleqn,imported")));
  REQUIRE_FALSE(NumberShown(dialog, 77));
  dialog->ImportSettings(exported);
  THEN("strings and numbers arrive in the dialog") {
    CHECK(TextShown(dialog, wxS("fleqn,imported")));
    CHECK(NumberShown(dialog, 77));
  }
  THEN("nothing is stored before the user presses OK") {
    CHECK(wxConfig::Get()->Read(wxS("documentclassoptions"), wxString()) !=
          wxS("fleqn,imported"));
  }
  dialog->Destroy();
  wxRemoveFile(exported);
}

SCENARIO("Closing the dialog without OK stores nothing") {
  // The dialog edits a configuration of its own. Until 2026-12 that one was
  // not temporary, so its destructor wrote every setting it held back: an
  // import, a style change or "reset to defaults" was stored even when the
  // user cancelled, the stored zoom became the dialog's 1.0, and every open
  // window reloaded its settings, since they had "changed".
  FreshConfig();
  wxConfig::Get()->Write(wxS("ZoomFactor"), 1.5);
  wxConfig::Get()->Write(wxS("configID"), 4242L);
  const wxString exported = wxFileName::CreateTempFileName(wxS("wxm_exported"));
  {
    Configuration config(nullptr, Configuration::temporary);
    config.DocumentclassOptions(wxS("fleqn,cancelled"));
    config.WriteSettings(exported);
  }
  auto *dialog = new ConfigDialogue(nullptr);
  dialog->ImportSettings(exported);
  delete dialog;
  THEN("the imported settings aren't stored") {
    CHECK(wxConfig::Get()->Read(wxS("documentclassoptions"), wxString()) !=
          wxS("fleqn,cancelled"));
  }
  THEN("the stored zoom stays") {
    CHECK(wxConfig::Get()->ReadDouble(wxS("ZoomFactor"), 0) == 1.5);
  }
  THEN("no window is told that the settings have changed") {
    CHECK(wxConfig::Get()->ReadLong(wxS("configID"), 0) == 4242L);
  }
  wxRemoveFile(exported);
}

SCENARIO("Changing the language warns that a restart is needed") {
  FreshConfig();
  auto *dialog = new ConfigDialogue(nullptr);
  LoggingMessageDialog::SetNonInteractive(true);
  MessageCollector log;
  wxLog *const oldTarget = wxLog::SetActiveTarget(&log);
  wxLog::EnableLogging(true);

  auto *language = dynamic_cast<wxChoice *>(dialog->FindWindow(language_id));
  REQUIRE(language != nullptr);
  wxCommandEvent event(wxEVT_CHOICE, language_id);
  event.SetEventObject(language);
  language->GetEventHandler()->ProcessEvent(event);

  wxLog::EnableLogging(false);
  wxLog::SetActiveTarget(oldTarget);
  CHECK(log.m_messages.Contains(wxS("restart wxMaxima")));
  dialog->Destroy();
}

SCENARIO("A label choice outside the valid range isn't used") {
  FreshConfig();
  wxConfig::Get()->Write(wxS("showLabelChoice"), 42);
  Configuration config;
  CHECK(config.GetLabelChoice() == Configuration::labels_none);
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

  // Keep the dialog away from the user's real configuration.
  g_configFile = wxFileName::CreateTempFileName(wxS("wxm_configdialogtest"));

  const int result = Catch::Session().run(argc, argv);

  delete wxConfig::Set(nullptr);
  wxRemoveFile(g_configFile);
  wxEntryCleanup();
  return result;
}
