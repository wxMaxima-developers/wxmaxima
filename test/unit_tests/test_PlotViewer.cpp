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
  The viewer a double-click on a plot or image opens.

  Checks that the viewer fits the image into its window keeping the aspect
  ratio, renders an SVG anew at the size it is shown at (so it stays sharp)
  and a bitmap rescaled to that size, that a double-click finds the image,
  and that the viewer doesn't depend on the cell it was opened from.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/frame.h>
#include <wx/log.h>
#include <wx/mstream.h>
#include <wx/zstream.h>

#include "Configuration.h"
#include "cells/CellList.h"
#include "cells/GroupCell.h"
#include "cells/ImgCell.h"
#include "dialogs/PlotViewer.h"
#include "worksheet/Worksheet.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
Configuration *g_cfg = nullptr;
Worksheet *g_ws = nullptr;
wxFrame *g_frame = nullptr;
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
} // namespace

//! A 40x20 SVG with a red 20x10 rectangle in its middle, gzipped as wxMaxima
//! stores every SVG.
static wxMemoryBuffer RedRectSvgz() {
  const char svg[] =
    "<?xml version=\"1.0\"?>\n"
    "<svg width=\"40\" height=\"20\" viewBox=\"0 0 40 20\" "
    "xmlns=\"http://www.w3.org/2000/svg\">"
    "<rect x=\"10\" y=\"5\" width=\"20\" height=\"10\" fill=\"#ff0000\"/></svg>";
  wxMemoryOutputStream mstream;
  {
    wxZlibOutputStream zstream(mstream, wxZ_BEST_COMPRESSION, wxZLIB_GZIP);
    zstream.Write(svg, sizeof(svg) - 1);
  }
  wxMemoryBuffer svgz;
  svgz.AppendData(mstream.GetOutputStreamBuffer()->GetBufferStart(),
                  mstream.GetSize());
  return svgz;
}

//! A 30x10 PNG: red left half, blue right half
static wxMemoryBuffer HalvesPng() {
  wxImage img(30, 10);
  for (int x = 0; x < 30; x++)
    for (int y = 0; y < 10; y++)
      img.SetRGB(x, y, (x < 15) ? 255 : 0, 0, (x < 15) ? 0 : 255);
  wxMemoryOutputStream mstream;
  REQUIRE(img.SaveFile(mstream, wxBITMAP_TYPE_PNG));
  wxMemoryBuffer png;
  png.AppendData(mstream.GetOutputStreamBuffer()->GetBufferStart(),
                 mstream.GetSize());
  return png;
}

static bool IsRed(const wxImage &img, int x, int y) {
  return (img.GetRed(x, y) > 200) && (img.GetGreen(x, y) < 50) &&
    (img.GetBlue(x, y) < 50);
}

SCENARIO("FitInto() keeps the aspect ratio and centres the image") {
  GIVEN("a 40x20 image") {
    const wxSize image(40, 20);
    THEN("a wide area is filled in height, centred horizontally") {
      CHECK(PlotViewer::FitInto(image, wxSize(1000, 100)) ==
            wxRect(400, 0, 200, 100));
    }
    THEN("a tall area is filled in width, centred vertically") {
      CHECK(PlotViewer::FitInto(image, wxSize(400, 1000)) ==
            wxRect(0, 400, 400, 200));
    }
    THEN("an area of the same shape is filled entirely, enlarging it") {
      CHECK(PlotViewer::FitInto(image, wxSize(1920, 960)) ==
            wxRect(0, 0, 1920, 960));
    }
    THEN("a smaller area shrinks it") {
      CHECK(PlotViewer::FitInto(image, wxSize(20, 20)) == wxRect(0, 5, 20, 10));
    }
    THEN("an empty area gives an empty rectangle") {
      CHECK(PlotViewer::FitInto(image, wxSize(0, 100)).IsEmpty());
    }
  }
  GIVEN("an extremely wide image") {
    THEN("it still gets at least one pixel of height") {
      const wxRect rect = PlotViewer::FitInto(wxSize(100000, 1), wxSize(100, 100));
      CHECK(rect.width == 100);
      CHECK(rect.height == 1);
    }
  }
  GIVEN("an image without a size") {
    THEN("nothing is drawn") {
      CHECK(PlotViewer::FitInto(wxSize(0, 0), wxSize(100, 100)).IsEmpty());
    }
  }
}

SCENARIO("Image::BitmapAt() renders at exactly the size asked for") {
  GIVEN("an SVG of 40x20 pixels") {
    Image image(g_cfg, RedRectSvgz(), wxS("svgz"));
    WHEN("it is rendered at ten times its size") {
      const wxBitmap bitmap = image.BitmapAt(wxSize(400, 200));
      THEN("it has that size and the rectangle is where it belongs") {
        REQUIRE(bitmap.IsOk());
        CHECK(bitmap.GetWidth() == 400);
        CHECK(bitmap.GetHeight() == 200);
        const wxImage img = bitmap.ConvertToImage();
        // The rectangle spans x 100..300, y 50..150: rendered, not a 40x20
        // bitmap blown up, so its edges are sharp to the pixel.
        CHECK(IsRed(img, 200, 100));
        CHECK(IsRed(img, 102, 52));
        CHECK(!IsRed(img, 97, 100));
        CHECK(!IsRed(img, 200, 47));
      }
    }
  }
  GIVEN("a PNG of 30x10 pixels") {
    Image image(g_cfg, HalvesPng(), wxS("png"));
    WHEN("it is rendered at 300x100") {
      const wxBitmap bitmap = image.BitmapAt(wxSize(300, 100));
      THEN("it is rescaled to that size") {
        REQUIRE(bitmap.IsOk());
        CHECK(bitmap.GetSize() == wxSize(300, 100));
        const wxImage img = bitmap.ConvertToImage();
        CHECK(IsRed(img, 50, 50));
        CHECK(img.GetBlue(250, 50) > 200);
      }
    }
  }
  GIVEN("any image") {
    Image image(g_cfg, RedRectSvgz(), wxS("svgz"));
    THEN("an empty size gives no bitmap") {
      CHECK(!image.BitmapAt(wxSize(0, 10)).IsOk());
    }
  }
}

SCENARIO("A double-click finds the image, and the viewer shows a copy of it") {
  GIVEN("a group whose output is an SVG image") {
    auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("plot;"));
    auto image = std::make_unique<ImgCell>(group.get(), g_cfg, RedRectSvgz(),
                                           wxS("svgz"));
    // Without a label in front, the image is the group's label slot, which
    // GetOutput() skips: ImageAt() has to find it there, too.
    group->AppendOutput(std::move(image));
    group->Recalculate();
    group->SetCurrentPoint(wxPoint(50, 50));
    auto *img = dynamic_cast<ImgCellBase *>(group->GetLabel());
    REQUIRE(img != nullptr);
    const wxRect rect = img->GetRect();
    REQUIRE(!rect.IsEmpty());

    THEN("a point inside the image finds it") {
      CHECK(PlotViewer::ImageAt(group.get(), rect.GetPosition() +
                                wxPoint(rect.width / 2, rect.height / 2)) == img);
    }
    THEN("a point beside it finds nothing") {
      CHECK(PlotViewer::ImageAt(group.get(),
                                wxPoint(rect.GetRight() + 50,
                                        rect.GetTop() + 1)) == nullptr);
    }
    THEN("there is nothing to find in a hidden group") {
      group->Hide(true);
      CHECK(PlotViewer::ImageAt(group.get(), rect.GetPosition() +
                                wxPoint(1, 1)) == nullptr);
      group->Hide(false);
    }

    WHEN("a viewer is opened for it") {
      auto *viewer = new PlotViewer(g_frame, *img, g_cfg);
      viewer->SetClientSize(wxSize(800, 600));
      viewer->Layout();
      THEN("it shows the image at its original aspect ratio") {
        CHECK(viewer->GetImageSize() == wxSize(40, 20));
        const wxRect shown = viewer->GetImageRect();
        CHECK(shown.width == 2 * shown.height);
        AND_THEN("larger than the worksheet does, rendered at that size") {
          CHECK(shown.width > rect.width);
          const wxBitmap bitmap = viewer->GetRenderedBitmap();
          REQUIRE(bitmap.IsOk());
          // In logical pixels; on a HiDPI screen the bitmap has more.
          CHECK(std::abs(bitmap.GetLogicalWidth() - shown.width) <= 1);
          CHECK(std::abs(bitmap.GetLogicalHeight() - shown.height) <= 1);
        }
      }
      AND_WHEN("the cell it was opened from is deleted") {
        group.reset();
        THEN("the viewer still shows the image") {
          CHECK(viewer->GetRenderedBitmap().IsOk());
        }
      }
      viewer->Destroy();
    }
  }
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
  // PNG etc. for the bitmap tests, as wxMaxima itself registers them.
  wxInitAllImageHandlers();

  g_bmp = new wxBitmap(400, 400);
  g_dc = new wxMemoryDC();
  g_dc->SelectObject(*g_bmp);
  g_cfg = new Configuration(g_dc);
  g_cfg->SetZoomFactor(1.0);
  g_frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  g_ws = new Worksheet(g_frame, wxID_ANY, g_cfg, wxDefaultPosition,
                       wxDefaultSize, /*reactToEvents=*/false);
  g_cfg->SetWorkSheet(g_ws);

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
