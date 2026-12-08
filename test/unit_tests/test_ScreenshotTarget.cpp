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
  Tests for reading a screenshot scene's [Screenshot] group. GUI-free.
*/

#include "Screenshot.h"
#include <wx/fileconf.h>
#include <wx/sstream.h>

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

using wxm::ParseScreenshotTarget;
using Kind = wxm::ScreenshotTarget::Kind;

SCENARIO("Screenshot/show names what the screenshot shows") {
  THEN("Nothing, or \"window\", means the main window") {
    REQUIRE(ParseScreenshotTarget(wxEmptyString));
    CHECK(ParseScreenshotTarget(wxEmptyString)->kind == Kind::Window);
    REQUIRE(ParseScreenshotTarget(wxS("window")));
    CHECK(ParseScreenshotTarget(wxS("window"))->kind == Kind::Window);
  }
  THEN("\"worksheet\" means the worksheet") {
    REQUIRE(ParseScreenshotTarget(wxS("worksheet")));
    CHECK(ParseScreenshotTarget(wxS("worksheet"))->kind == Kind::Worksheet);
  }
  THEN("\"cells\" means the cells, drawn without the screen") {
    REQUIRE(ParseScreenshotTarget(wxS("cells")));
    CHECK(ParseScreenshotTarget(wxS("cells"))->kind == Kind::Cells);
  }
  THEN("A sidebar is named by its pane name") {
    const auto target = ParseScreenshotTarget(wxS("pane:structure"));
    REQUIRE(target);
    CHECK(target->kind == Kind::Pane);
    CHECK(target->pane == wxString(wxS("structure")));
  }
  THEN("A configuration dialog page is named by its number") {
    const auto target = ParseScreenshotTarget(wxS("config:1"));
    REQUIRE(target);
    CHECK(target->kind == Kind::Config);
    CHECK(target->page == 1);
  }
  THEN("Anything else is refused") {
    CHECK(!ParseScreenshotTarget(wxS("everything")));
    CHECK(!ParseScreenshotTarget(wxS("pane:")));
    CHECK(!ParseScreenshotTarget(wxS("config:")));
    CHECK(!ParseScreenshotTarget(wxS("config:-1")));
    CHECK(!ParseScreenshotTarget(wxS("config:first")));
  }
}

namespace {
//! A configuration read from text, never touching a file
std::unique_ptr<wxFileConfig> Config(const char *text) {
  wxStringInputStream stream(wxString::FromUTF8(text));
  return std::make_unique<wxFileConfig>(stream);
}
} // namespace

SCENARIO("A scene's [Screenshot] group is read completely") {
  GIVEN("A scene that names everything") {
    const auto config = Config("[Screenshot]\n"
                               "show=pane:structure\n"
                               "sidebars=structure, history,,\n"
                               "sidebarWidth=250\n"
                               "width=800\n"
                               "height=600\n");
    const auto scene = wxm::ReadScreenshotScene(*config);
    REQUIRE(scene);
    THEN("Every setting is taken, and empty sidebar names are dropped") {
      CHECK(scene->target.kind == Kind::Pane);
      CHECK(scene->target.pane == wxString(wxS("structure")));
      CHECK(scene->setSidebars);
      REQUIRE(scene->sidebars.GetCount() == 2);
      CHECK(scene->sidebars[0] == wxString(wxS("structure")));
      CHECK(scene->sidebars[1] == wxString(wxS("history")));
      CHECK(scene->size == wxSize(800, 600));
      CHECK(scene->sidebarWidth == 250);
    }
  }
  GIVEN("A scene with no [Screenshot] group at all") {
    const auto scene = wxm::ReadScreenshotScene(*Config("[Other]\nx=1\n"));
    REQUIRE(scene);
    THEN("The main window is shown as it is") {
      CHECK(scene->target.kind == Kind::Window);
      CHECK(!scene->setSidebars);
      CHECK(scene->size == wxDefaultSize);
      CHECK(scene->sidebarWidth == 0);
    }
  }
  GIVEN("An empty sidebar list") {
    const auto scene =
      wxm::ReadScreenshotScene(*Config("[Screenshot]\nsidebars=\n"));
    REQUIRE(scene);
    THEN("It hides every sidebar") {
      CHECK(scene->setSidebars);
      CHECK(scene->sidebars.IsEmpty());
    }
  }
  GIVEN("Only one of the two dimensions") {
    const auto scene =
      wxm::ReadScreenshotScene(*Config("[Screenshot]\nwidth=800\n"));
    REQUIRE(scene);
    THEN("The size is left alone") { CHECK(scene->size == wxDefaultSize); }
  }
  GIVEN("Something that can't be shown") {
    THEN("The scene is refused") {
      CHECK(!wxm::ReadScreenshotScene(*Config("[Screenshot]\nshow=all\n")));
    }
  }
}

SCENARIO("A screenshot of cells is cropped to what is drawn") {
  GIVEN("A white image with a black rectangle in it") {
    wxImage image(100, 80);
    image.SetRGB(wxRect(0, 0, 100, 80), 255, 255, 255);
    image.SetRGB(wxRect(30, 20, 10, 5), 0, 0, 0);
    THEN("Only the rectangle and the padding around it are left") {
      const wxImage trimmed = wxm::TrimToContent(image, 4);
      CHECK(trimmed.GetWidth() == 18);
      CHECK(trimmed.GetHeight() == 13);
      CHECK(trimmed.GetRed(4, 4) == 0);
      CHECK(trimmed.GetRed(0, 0) == 255);
    }
    THEN("Padding never reaches past the image's edges") {
      wxImage corner(image);
      corner.SetRGB(wxRect(95, 75, 5, 5), 0, 0, 0);
      const wxImage trimmed = wxm::TrimToContent(corner, 10);
      CHECK(trimmed.GetWidth() == 100 - 20);
      CHECK(trimmed.GetHeight() == 80 - 10);
    }
  }
  GIVEN("An image that is all background") {
    wxImage image(20, 10);
    image.SetRGB(wxRect(0, 0, 20, 10), 1, 2, 3);
    THEN("It stays as it is") {
      CHECK(wxm::TrimToContent(image, 4).GetSize() == wxSize(20, 10));
    }
  }
}

SCENARIO("Animation steps and keys are read") {
  using StepKind = wxm::AnimationStep::Kind;
  THEN("Text to type is taken as it is, spaces and all") {
    const auto step = wxm::ParseAnimationStep(wxS("type:f(x) := x^2;"));
    REQUIRE(step);
    CHECK(step->kind == StepKind::Type);
    CHECK(step->text == wxString(wxS("f(x) := x^2;")));
  }
  THEN("A key may have modifiers") {
    const auto step = wxm::ParseAnimationStep(wxS("key:Shift+Return"));
    REQUIRE(step);
    CHECK(step->kind == StepKind::Key);
    CHECK(step->keyCode == WXK_RETURN);
    CHECK(step->modifiers == wxMOD_SHIFT);
  }
  THEN("wait and pause are steps") {
    REQUIRE(wxm::ParseAnimationStep(wxS("wait")));
    CHECK(wxm::ParseAnimationStep(wxS("wait"))->kind == StepKind::Wait);
    const auto pause = wxm::ParseAnimationStep(wxS("pause:500"));
    REQUIRE(pause);
    CHECK(pause->kind == StepKind::Pause);
    CHECK(pause->ms == 500);
  }
  THEN("Anything else is refused") {
    CHECK(!wxm::ParseAnimationStep(wxS("type:")));
    CHECK(!wxm::ParseAnimationStep(wxS("key:hyper+x")));
    CHECK(!wxm::ParseAnimationStep(wxS("pause:soon")));
    CHECK(!wxm::ParseAnimationStep(wxS("pause:-1")));
    CHECK(!wxm::ParseAnimationStep(wxS("click:10,10")));
  }
  THEN("Keys are named the way the README says") {
    int code = 0;
    int modifiers = 0;
    CHECK(wxm::ParseKey(wxS("ctrl+space"), code, modifiers));
    CHECK(code == WXK_SPACE);
    CHECK(modifiers == wxMOD_CONTROL);
    CHECK(wxm::ParseKey(wxS("ctrl+shift+f5"), code, modifiers));
    CHECK(code == WXK_F5);
    CHECK(modifiers == (wxMOD_CONTROL | wxMOD_SHIFT));
    CHECK(wxm::ParseKey(wxS("esc"), code, modifiers));
    CHECK(code == WXK_ESCAPE);
    CHECK(modifiers == wxMOD_NONE);
    // Letters as upper case, as wxWidgets' key codes are.
    CHECK(wxm::ParseKey(wxS("ctrl+a"), code, modifiers));
    CHECK(code == 'A');
    // "+" itself can be a key.
    CHECK(wxm::ParseKey(wxS("ctrl++"), code, modifiers));
    CHECK(code == '+');
    CHECK(!wxm::ParseKey(wxS("f13"), code, modifiers));
    CHECK(!wxm::ParseKey(wxS(""), code, modifiers));
  }
}

SCENARIO("A scene's [Animation] group is read") {
  GIVEN("A scene with steps and frame times") {
    const auto config = Config("[Screenshot]\n"
                               "show=cells\n"
                               "[Animation]\n"
                               "step1=type:1+1;\n"
                               "step2=key:shift+return\n"
                               "step3=wait\n"
                               "step5=pause:100\n"
                               "typingMs=50\n"
                               "lastMs=2000\n");
    wxString error;
    const auto scene = wxm::ReadScreenshotScene(*config, &error);
    REQUIRE(scene);
    REQUIRE(scene->animation);
    THEN("The steps up to the first gap in their numbers are taken") {
      CHECK(scene->animation->steps.size() == 3);
    }
    THEN("Frame times not given keep their defaults") {
      CHECK(scene->animation->typingMs == 50);
      CHECK(scene->animation->lastMs == 2000);
      CHECK(scene->animation->stepMs == wxm::ScreenshotAnimation().stepMs);
    }
  }
  GIVEN("A scene without one") {
    const auto scene = wxm::ReadScreenshotScene(*Config("[Screenshot]\nshow=cells\n"));
    REQUIRE(scene);
    THEN("It is a still") { CHECK(!scene->animation); }
  }
  GIVEN("A step that doesn't exist") {
    wxString error;
    const auto scene = wxm::ReadScreenshotScene(
      *Config("[Screenshot]\nshow=cells\n[Animation]\nstep1=dance\n"), &error);
    THEN("The scene is refused, and the error names the step") {
      CHECK(!scene);
      CHECK(error.Contains(wxS("step1")));
    }
  }
  GIVEN("An animation of something keystrokes don't reach") {
    wxString error;
    const auto scene = wxm::ReadScreenshotScene(
      *Config("[Screenshot]\nshow=pane:history\n[Animation]\nstep1=wait\n"), &error);
    THEN("The scene is refused with a reason") {
      CHECK(!scene);
      CHECK(!error.IsEmpty());
    }
  }
}

SCENARIO("ContentRect finds what is drawn on the background") {
  wxImage image(40, 30);
  image.SetRGB(wxRect(0, 0, 40, 30), 255, 255, 255);
  CHECK(wxm::ContentRect(image).IsEmpty());
  image.SetRGB(wxRect(5, 6, 3, 2), 0, 0, 0);
  CHECK(wxm::ContentRect(image) == wxRect(5, 6, 3, 2));
}

int main(int argc, char *argv[]) { return Catch::Session().run(argc, argv); }
