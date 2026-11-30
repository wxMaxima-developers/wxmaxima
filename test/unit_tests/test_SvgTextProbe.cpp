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
  Tests SvgBitmap::RendersText(), which decides whether plots may be SVG.
*/

#include <wx/app.h>
#include <wx/image.h>
#include <wx/sysopt.h>
#include "SvgBitmap.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

// NanoSVG ignores text; LunaSVG draws it. wxBitmapBundle::FromSVG() uses
// NanoSVG whenever it is enabled, so LunaSVG only renders if NanoSVG is off.
SCENARIO("Only a wxWidgets that renders SVG with LunaSVG is said to draw text") {
#if wxUSE_NANOSVG || !wxUSE_LUNASVG
  REQUIRE(!SvgBitmap::RendersText());
#else
  // Needs the font gnuplot asks for, or LunaSVG's fallback for it: Arial on
  // MSW and macOS, DejaVu Sans on Linux.
  REQUIRE(SvgBitmap::RendersText());
#endif
}

SCENARIO("The log says why plots are or aren't SVG") {
  const wxString diagnosis =
    SvgBitmap::TextRenderingDiagnosis(SvgBitmap::RendersText());
  REQUIRE(diagnosis.Contains(wxString::Format(wxS("%d.%d.%d"), wxMAJOR_VERSION,
                                              wxMINOR_VERSION, wxRELEASE_NUMBER)));
#if wxUSE_NANOSVG
  REQUIRE(diagnosis.Contains(wxS("NanoSVG")));
  REQUIRE(diagnosis.Contains(wxS("wxUSE_NANOSVG=OFF")));
#endif
  // The advice names the values wxWidgets' CMake build accepts: builtin, sys
  // or OFF. It rejects 0 and 1 ("Invalid value "0" for option wxUSE_NANOSVG").
  REQUIRE(!diagnosis.Contains(wxS("SVG=0")));
  REQUIRE(!diagnosis.Contains(wxS("SVG=1")));
  if (SvgBitmap::RendersText())
    REQUIRE(diagnosis.Contains(wxS("are available")));
  else
    REQUIRE(diagnosis.Contains(wxS("option for scalable plots is hidden")));
}

// The run-time probe tells the renderers apart by a clip path, which only
// LunaSVG honours. On a sane install it agrees with wx/setup.h.
SCENARIO("The renderer found at run time is the one wx/setup.h names") {
#if wxUSE_NANOSVG
  REQUIRE(SvgBitmap::RendererInUse() == SvgBitmap::Renderer::nanoSVG);
#elif defined(wxUSE_LUNASVG) && wxUSE_LUNASVG
  REQUIRE(SvgBitmap::RendererInUse() == SvgBitmap::Renderer::lunaSVG);
#else
  REQUIRE(SvgBitmap::RendererInUse() == SvgBitmap::Renderer::none);
#endif
  // ...and so no note about mismatching headers is added
  REQUIRE(!SvgBitmap::TextRenderingDiagnosis(SvgBitmap::RendersText())
          .Contains(wxS("Note:")));
}

namespace {
SvgBitmap::RendererFacts Facts(SvgBitmap::Renderer renderer, bool rendersText,
                               bool headersNano, bool headersLuna,
                               const wxString &compiled = wxS("3.3.2"),
                               const wxString &runtime = wxS("3.3.2")) {
  SvgBitmap::RendererFacts facts;
  facts.renderer = renderer;
  facts.rendersText = rendersText;
  facts.headersNanoSVG = headersNano;
  facts.headersLunaSVG = headersLuna;
  facts.compiledVersion = compiled;
  facts.runtimeVersion = runtime;
  return facts;
}
} // namespace

SCENARIO("The diagnosis names the renderer that is really used") {
  GIVEN("A LunaSVG that draws text") {
    const wxString text = SvgBitmap::TextRenderingDiagnosis(
      Facts(SvgBitmap::Renderer::lunaSVG, true, false, true));
    REQUIRE(text.Contains(wxS("are available")));
    REQUIRE(!text.Contains(wxS("Note:")));
  }
  GIVEN("A LunaSVG that finds no font") {
    const wxString text = SvgBitmap::TextRenderingDiagnosis(
      Facts(SvgBitmap::Renderer::lunaSVG, false, false, true));
    REQUIRE(text.Contains(wxS("DejaVu Sans")));
    REQUIRE(!text.Contains(wxS("Note:")));
  }
  GIVEN("A wxWidgets built with both renderers") {
    const wxString text = SvgBitmap::TextRenderingDiagnosis(
      Facts(SvgBitmap::Renderer::nanoSVG, false, true, true));
    THEN("it says that NanoSVG wins, and how to switch it off") {
      REQUIRE(text.Contains(wxS("LunaSVG as well")));
      REQUIRE(text.Contains(wxS("-DwxUSE_NANOSVG=OFF")));
      REQUIRE(text.Contains(wxS("--without-nanosvg")));
      REQUIRE(!text.Contains(wxS("Note:")));
    }
  }
  GIVEN("Headers of a LunaSVG-only wxWidgets, but a NanoSVG one loaded") {
    // The case that made wxMaxima blame NanoSVG on a wxWidgets built without
    // it: the setup.h wxMaxima was compiled with isn't the loaded library's.
    const wxString text = SvgBitmap::TextRenderingDiagnosis(
      Facts(SvgBitmap::Renderer::nanoSVG, false, false, true,
            wxS("3.3.3"), wxS("3.2.4")));
    THEN("it names both wxWidgets and the renderer actually used") {
      REQUIRE(text.Contains(wxS("wxWidgets 3.2.4 renders SVG with NanoSVG")));
      REQUIRE(text.Contains(wxS("Note:")));
      REQUIRE(text.Contains(wxS("3.3.3")));
      REQUIRE(text.Contains(wxS("names LunaSVG")));
    }
  }
  GIVEN("Same version, but the headers disagree with the library") {
    const wxString text = SvgBitmap::TextRenderingDiagnosis(
      Facts(SvgBitmap::Renderer::lunaSVG, true, true, true));
    REQUIRE(text.Contains(wxS("are available")));
    REQUIRE(text.Contains(wxS("Note:")));
  }
  GIVEN("No renderer at all") {
    const wxString text = SvgBitmap::TextRenderingDiagnosis(
      Facts(SvgBitmap::Renderer::none, false, false, false));
    REQUIRE(text.Contains(wxS("no SVG at all")));
    REQUIRE(text.Contains(wxS("--with-lunasvg")));
  }
}

SCENARIO("Asking twice gives the same answer") {
  REQUIRE(SvgBitmap::RendersText() == SvgBitmap::RendersText());
}

class MyApp : public wxApp
{
public:
  MyApp() {
    // See test_ImgCell.cpp: suppresses wx 3.3's modal manifest warning
    wxSystemOptions::SetOption(wxS("msw.no-manifest-check"), 1);
  }
  bool OnInit() override {
    int rc = Catch::Session().run();
    std::exit(rc);
    return false;
  }
};

IMPLEMENT_APP(MyApp);
