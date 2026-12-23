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
  The text size cache shared by all cells (wxm::TextExtentCache, used by
  Configuration::TextExtent()).

  A cache like this is only a speedup as long as it never answers with a
  size measured for something else: another font, another DC, paper instead
  of screen. These tests pin exactly that, and that a layout comes out the
  same whether the cache is cold or warm.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcgraph.h>
#include <wx/dcmemory.h>
#include <wx/frame.h>
#include <wx/log.h>

#include "Configuration.h"
#include "MathParser.h"
#include "TextExtentCache.h"
#include "cells/Cell.h"
#include "cells/CellIterators.h"
#include "cells/GroupCell.h"
#include "cells/TextCell.h"
#include "worksheet/Worksheet.h"

#include <vector>

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

using wxm::TextExtentCache;

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;

wxFont FontOfSize(double points, wxFontWeight weight = wxFONTWEIGHT_NORMAL) {
  return wxFont(wxFontInfo(points).Family(wxFONTFAMILY_SWISS).Weight(weight));
}

//! What the DC itself says, bypassing every cache
TextExtentCache::Extent Measured(wxDC &dc, const wxString &text) {
  TextExtentCache::Extent extent;
  dc.GetTextExtent(text, &extent.width, &extent.height, &extent.descent);
  return extent;
}

TextExtentCache::Extent ViaConfiguration(wxDC &dc, const wxString &text) {
  TextExtentCache::Extent extent;
  const wxSize size = g_cfg->TextExtent(&dc, text, &extent.descent);
  extent.width = size.x;
  extent.height = size.y;
  return extent;
}

// The output of expand((x+y)^6), as wxMathML.lisp sends it: many repeated
// short strings, which is what the cache is for.
const char *const polynomialXml =
  R"(<mth><lbl altCopy="%o1">(%o1) </lbl><msup><mrow><mi>y</mi></mrow><mn>6</mn></msup><mo>+</mo><mn>6</mn><h>*</h><mi>x</mi><h>*</h><msup><mrow><mi>y</mi></mrow><mn>5</mn></msup><mo>+</mo><mn>15</mn><h>*</h><msup><mrow><mi>x</mi></mrow><mn>2</mn></msup><h>*</h><msup><mrow><mi>y</mi></mrow><mn>4</mn></msup><mo>+</mo><mn>20</mn><h>*</h><msup><mrow><mi>x</mi></mrow><mn>3</mn></msup><h>*</h><msup><mrow><mi>y</mi></mrow><mn>3</mn></msup><mo>+</mo><mn>15</mn><h>*</h><msup><mrow><mi>x</mi></mrow><mn>4</mn></msup><h>*</h><msup><mrow><mi>y</mi></mrow><mn>2</mn></msup><mo>+</mo><mn>6</mn><h>*</h><msup><mrow><mi>x</mi></mrow><mn>5</mn></msup><h>*</h><mi>y</mi><mo>+</mo><msup><mrow><mi>x</mi></mrow><mn>6</mn></msup><mo>+</mo><f><mrow><mn>1</mn></mrow><mrow><mi>x</mi><mo>+</mo><mn>1</mn></mrow></f></mth>)";

//! Every cell's size, in tree order, after laying out a fresh copy of polynomialXml
std::vector<wxSize> LaidOutSizes() {
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("x;"));
  MathParser parser(g_cfg);
  auto output = parser.ParseLine(wxString::FromUTF8(polynomialXml));
  REQUIRE(output != nullptr);
  group->AppendOutput(std::move(output));
  group->Recalculate();
  std::vector<wxSize> sizes;
  std::function<void(Cell *)> collect = [&](Cell *list) {
    for (Cell *cell = list; cell; cell = cell->GetNext()) {
      sizes.emplace_back(cell->GetWidth(), cell->GetHeight());
      for (Cell &inner : OnInner(cell))
        collect(&inner);
    }
  };
  collect(group->GetLabel());
  return sizes;
}

const wxm::TextExtentCache &Cache() { return g_cfg->TextExtentCacheInUse(); }
// The cache is a mutable member of a non-const Configuration, so casting the
// const away is safe; nothing in wxMaxima needs to empty it on purpose.
void ClearCache() { const_cast<wxm::TextExtentCache &>(Cache()).Clear(); }
} // namespace

SCENARIO("Configuration::TextExtent() answers from its cache exactly what the "
         "DC would") {
  GIVEN("several fonts and strings") {
    const std::vector<wxFont> fonts = {FontOfSize(10), FontOfSize(20),
                                       FontOfSize(10, wxFONTWEIGHT_BOLD)};
    const std::vector<wxString> texts = {wxS("+"), wxS("x"), wxS("15"),
                                         wxS("WWWW"), wxS("α→y")};
    for (const auto &font : fonts) {
      g_dc->SetFont(font);
      for (const auto &text : texts) {
        const auto direct = Measured(*g_dc, text);
        THEN("the first and the second (cached) answer equal the DC's") {
          CHECK(ViaConfiguration(*g_dc, text) == direct);
          CHECK(ViaConfiguration(*g_dc, text) == direct);
        }
      }
    }
  }
}

SCENARIO("The same text in another font is measured again") {
  GIVEN("\"WWWW\" measured at 10 points") {
    g_dc->SetFont(FontOfSize(10));
    const auto small = ViaConfiguration(*g_dc, wxS("WWWW"));
    WHEN("it is asked for at 20 points") {
      g_dc->SetFont(FontOfSize(20));
      const auto large = ViaConfiguration(*g_dc, wxS("WWWW"));
      THEN("the answer is the 20 point size, not the cached 10 point one") {
        CHECK(large.width > small.width);
        CHECK(large == Measured(*g_dc, wxS("WWWW")));
      }
    }
  }
}

SCENARIO("A repeated measurement is a cache hit") {
  g_dc->SetFont(FontOfSize(12));
  ViaConfiguration(*g_dc, wxS("repeated"));
  const auto hits = Cache().Hits();
  const auto size = Cache().Size();
  ViaConfiguration(*g_dc, wxS("repeated"));
  ViaConfiguration(*g_dc, wxS("repeated"));
  CHECK(Cache().Hits() == hits + 2);
  CHECK(Cache().Size() == size);
}

SCENARIO("Measurements in different contexts don't share an entry") {
  TextExtentCache cache;
  const wxFont font = FontOfSize(12);
  const TextExtentCache::Extent extent{10, 20, 3};
  GIVEN("a size measured on screen") {
    cache.Insert(font, wxS("a"), TextExtentCache::Context::ForScreen(*g_dc),
                 extent);
    THEN("it is found on the same DC") {
      CHECK(cache.Find(font, wxS("a"),
                       TextExtentCache::Context::ForScreen(*g_dc)) == extent);
    }
    THEN("it isn't found on paper") {
      CHECK_FALSE(cache.Find(font, wxS("a"),
                             TextExtentCache::Context::ForPaper(1, 1, 600)));
    }
    THEN("it isn't found on a DC of another kind") {
      wxGCDC gcdc(*g_dc);
      CHECK_FALSE(cache.Find(font, wxS("a"),
                             TextExtentCache::Context::ForScreen(gcdc)));
    }
    THEN("it isn't found on the same DC at another user scale") {
      g_dc->SetUserScale(2, 2);
      const auto scaled = TextExtentCache::Context::ForScreen(*g_dc);
      g_dc->SetUserScale(1, 1);
      CHECK_FALSE(cache.Find(font, wxS("a"), scaled));
    }
    THEN("it isn't found for another text or font") {
      const auto context = TextExtentCache::Context::ForScreen(*g_dc);
      CHECK_FALSE(cache.Find(font, wxS("b"), context));
      CHECK_FALSE(cache.Find(FontOfSize(13), wxS("a"), context));
    }
  }
  GIVEN("sizes measured on paper") {
    cache.Insert(font, wxS("a"), TextExtentCache::Context::ForPaper(1, 1, 600),
                 extent);
    THEN("another zoom, print scale or resolution doesn't find them") {
      CHECK(cache.Find(font, wxS("a"),
                       TextExtentCache::Context::ForPaper(1, 1, 600)) == extent);
      CHECK_FALSE(cache.Find(font, wxS("a"),
                             TextExtentCache::Context::ForPaper(2, 1, 600)));
      CHECK_FALSE(cache.Find(font, wxS("a"),
                             TextExtentCache::Context::ForPaper(1, 0.5, 600)));
      CHECK_FALSE(cache.Find(font, wxS("a"),
                             TextExtentCache::Context::ForPaper(1, 1, 1200)));
    }
  }
}

// On MS Windows every wxFont that was used holds a GDI font handle, and a
// window's DC hands back a font with data of its own after every SetFont():
// wxMSWDCImpl::SetFont() adjusts a copy to the window's resolution. The cache
// used to keep a copy of the font in every entry, which kept one GDI handle
// alive per entry until Windows' limit of 10000 was reached and nothing
// could be drawn any more (found by Gunter: dragging a selection used up
// the handles within seconds).
SCENARIO("The cache holds only a few fonts, and finds a size by the font's attributes") {
  TextExtentCache cache;
  const auto context = TextExtentCache::Context::ForScreen(*g_dc);
  const wxFont font = FontOfSize(31);
  REQUIRE(font.GetRefData() != nullptr);
  const auto references = font.GetRefData()->GetRefCount();
  cache.Insert(font, wxS("a"), context, {1, 2, 3});
  THEN("once other fonts were used, the font isn't referenced by the cache") {
    // Each with data of its own, as a window's DC on MS Windows hands them out
    for (int i = 0; i < 20; ++i) {
      wxFont other(font);
      other.SetFractionalPointSize(10 + i);
      cache.Insert(other, wxS("b"), context, {1, 2, 3});
    }
    CHECK(font.GetRefData()->GetRefCount() == references);
  }
  THEN("an equal font with data of its own finds the size") {
    wxFont copy(font);
    copy.SetFractionalPointSize(30);
    copy.SetFractionalPointSize(31);
    REQUIRE(copy.GetRefData() != font.GetRefData());
    const auto found = cache.Find(copy, wxS("a"), context);
    REQUIRE(found.has_value());
    CHECK(*found == TextExtentCache::Extent{1, 2, 3});
  }
  THEN("fonts that differ in size, weight or style don't") {
    CHECK_FALSE(cache.Find(FontOfSize(30), wxS("a"), context));
    CHECK_FALSE(cache.Find(FontOfSize(31, wxFONTWEIGHT_BOLD), wxS("a"), context));
    wxFont italic(font);
    italic.SetStyle(wxFONTSTYLE_ITALIC);
    CHECK_FALSE(cache.Find(italic, wxS("a"), context));
    wxFont underlined(font);
    underlined.SetUnderlined(true);
    CHECK_FALSE(cache.Find(underlined, wxS("a"), context));
  }
}

SCENARIO("The cache stays bounded, ignores invalid fonts and isn't copied") {
  TextExtentCache cache;
  const wxFont font = FontOfSize(12);
  const auto context = TextExtentCache::Context::ForScreen(*g_dc);
  WHEN("more than MaxEntries sizes are inserted") {
    for (std::size_t i = 0; i <= TextExtentCache::MaxEntries; ++i)
      cache.Insert(font, wxString::Format(wxS("%zu"), i), context, {1, 1, 0});
    THEN("it holds no more than MaxEntries") {
      CHECK(cache.Size() <= TextExtentCache::MaxEntries);
      CHECK(cache.Size() > 0);
    }
  }
  WHEN("a font that isn't ok is used") {
    cache.Insert(wxNullFont, wxS("a"), context, {1, 1, 0});
    THEN("nothing is stored or found") {
      CHECK(cache.Size() == 0);
      CHECK_FALSE(cache.Find(wxNullFont, wxS("a"), context));
    }
  }
  WHEN("a filled cache is copied") {
    cache.Insert(font, wxS("a"), context, {1, 1, 0});
    TextExtentCache copy(cache);
    TextExtentCache assigned;
    assigned.Insert(font, wxS("b"), context, {1, 1, 0});
    assigned = cache;
    THEN("the copies are empty, the original isn't") {
      CHECK(copy.Size() == 0);
      CHECK(assigned.Size() == 0);
      CHECK(cache.Size() == 1);
    }
  }
}

SCENARIO("A window resize keeps the measured sizes") {
  g_dc->SetFont(FontOfSize(12));
  ViaConfiguration(*g_dc, wxS("something"));
  const auto size = Cache().Size();
  REQUIRE(size > 0);
  const wxSize canvas = g_cfg->GetCanvasSize();
  g_cfg->SetCanvasSize(wxSize(canvas.x + 100, canvas.y));
  g_cfg->SetCanvasSize(canvas);
  const auto hits = Cache().Hits();
  CHECK(Cache().Size() == size);
  CHECK(ViaConfiguration(*g_dc, wxS("something")) ==
        Measured(*g_dc, wxS("something")));
  CHECK(Cache().Hits() == hits + 1);
}

SCENARIO("A layout comes out the same with a cold and a warm cache") {
  GIVEN("an output laid out with an empty cache") {
    ClearCache();
    const auto cold = LaidOutSizes();
    WHEN("the same output is laid out again, answered from the cache") {
      const auto hits = Cache().Hits();
      const auto warm = LaidOutSizes();
      THEN("every cell has the same size") {
        CHECK(Cache().Hits() > hits);
        CHECK(warm == cold);
      }
    }
  }
  GIVEN("the page view, which measures as on paper") {
    g_cfg->PageView(true);
    ClearCache();
    const auto cold = LaidOutSizes();
    const auto warm = LaidOutSizes();
    g_cfg->PageView(false);
    THEN("cold and warm agree") {
      CHECK(warm == cold);
    }
  }
}

SCENARIO("A size measured on screen isn't reused on paper, or vice versa") {
  const wxString text =
    wxS("The quick brown fox jumps over the lazy dog, 0123456789 times.");
  g_dc->SetFont(FontOfSize(12));
  // What paper and screen say when nothing is cached
  g_cfg->PageView(true);
  ClearCache();
  const auto paper = ViaConfiguration(*g_dc, text);
  g_cfg->PageView(false);
  ClearCache();
  const auto screen = ViaConfiguration(*g_dc, text);
  WHEN("the screen size is cached and the page view is switched on") {
    g_cfg->PageView(true);
    THEN("the paper size is what is measured") {
      CHECK(ViaConfiguration(*g_dc, text) == paper);
    }
    g_cfg->PageView(false);
  }
  WHEN("both are cached") {
    g_cfg->PageView(true);
    ViaConfiguration(*g_dc, text);
    g_cfg->PageView(false);
    THEN("the screen still gets the screen size") {
      CHECK(ViaConfiguration(*g_dc, text) == screen);
    }
  }
}

SCENARIO("Measuring in a font the DC hasn't selected gives the DC's own size") {
  const wxFont large = FontOfSize(20);
  const wxString text = wxS("lazily selected");
  g_dc->SetFont(large);
  const auto direct = Measured(*g_dc, text);
  GIVEN("a DC with another font selected and nothing cached") {
    ClearCache();
    g_dc->SetFont(FontOfSize(9));
    TextExtentCache::Extent viaFont;
    const wxSize size = g_cfg->TextExtent(g_dc, large, text, &viaFont.descent);
    viaFont.width = size.x;
    viaFont.height = size.y;
    THEN("the size is the one in the font asked for") {
      CHECK(viaFont == direct);
    }
    AND_WHEN("it is asked for again, from the cache") {
      g_dc->SetFont(FontOfSize(9));
      const wxSize again = g_cfg->TextExtent(g_dc, large, text);
      THEN("the size is the same") {
        CHECK(again == wxSize(direct.width, direct.height));
      }
    }
  }
}

SCENARIO("A new drawing context is asked for its resolution again") {
  // Configuration remembers the resolution of the DC it last measured on
  // (asking a DC is slow); a DC of another resolution must not be filed
  // under the old one.
  g_dc->SetFont(FontOfSize(12));
  ViaConfiguration(*g_dc, wxS("resolution"));
  wxBitmap otherBitmap(200, 200);
  wxMemoryDC otherDC;
  otherDC.SelectObject(otherBitmap);
  wxGCDC gcdc(otherDC);
  gcdc.SetFont(FontOfSize(12));
  g_cfg->SetRecalcContext(gcdc);
  const TextExtentCache::Extent viaConfiguration = ViaConfiguration(gcdc, wxS("resolution"));
  g_cfg->SetRecalcContext(*g_dc);
  CHECK(viaConfiguration == Measured(gcdc, wxS("resolution")));
}

SCENARIO("Symbols are shown as before the lookup became a table") {
  struct Case {
    const wchar_t *text;
    bool keepPercent;
    const wchar_t *shown;
  };
  const std::vector<Case> cases = {
    {L"inf", true, L"\u221E"},
    {L"minf", true, L"-\u221E"},
    {L"%pi", true, L"\u03C0"},
    {L"%pi", false, L"\u03C0"},
    {L"<=", true, L"\u2264"},
    {L"->", true, L"\u2192"},
    {L" --> ", true, L"\u2794"},
    {L"%e", true, L"%e"},
    {L"%e", false, L"e"},
    {L"%i", false, L"i"},
    {L"x", false, L"x"},
    {L"a->b", true, L"a\u2192b"},
#ifndef __WXMSW__
    {L" and ", true, L" \u22C0 "},
    {L"not", true, L"\u00AC"},
#endif
  };
  const bool keepPercentBefore = g_cfg->CheckKeepPercent();
  for (const auto &c : cases) {
    g_cfg->SetKeepPercent(c.keepPercent);
    const TextCell cell(nullptr, g_cfg, c.text, TS_VARIABLE);
    INFO("text: \"" << wxString(c.text).utf8_str() << "\" keepPercent: "
         << c.keepPercent);
    CHECK(cell.GetDisplayedString() == wxString(c.shown));
  }
  g_cfg->SetKeepPercent(keepPercentBefore);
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

  g_bmp = new wxBitmap(800, 600);
  g_dc = new wxMemoryDC();
  g_dc->SelectObject(*g_bmp);
  g_cfg = new Configuration(g_dc);
  g_cfg->SetZoomFactor(1.0);
  // GroupCell::Recalculate() needs a worksheet to report to
  auto *frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  auto *worksheet = new Worksheet(frame, wxID_ANY, g_cfg, wxDefaultPosition,
                                  wxDefaultSize, /*reactToEvents=*/false);
  g_cfg->SetWorkSheet(worksheet);
  g_cfg->SetCanvasSize(wxSize(800, 600));

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
