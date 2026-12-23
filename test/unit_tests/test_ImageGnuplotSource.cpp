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
  The copy of a plot's gnuplot source and data an Image keeps.

  Keeping it means compressing it, which for a plot with a lot of data took
  seconds -- and the worksheet's layout waited for it. These tests pin that
  the "MB per plot" limit is applied again (it was ignored from 2023 on),
  that what is kept comes back unchanged, and that compressing can be
  stopped half-way.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/ffile.h>
#include <wx/filename.h>
#include <wx/log.h>
#include <wx/mstream.h>
#include <wx/zstream.h>

#include "Configuration.h"
#include "Image.h"

#include <array>
#include <string>

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
Configuration *g_cfg = nullptr;

//! Writes a temp file with these contents, removed again on destruction
struct TempFile {
  explicit TempFile(const std::string &contents)
    : name(wxFileName::CreateTempFileName(wxS("maxout_test"))) {
    wxFFile file(name, wxS("wb"));
    REQUIRE(file.IsOpened());
    REQUIRE(file.Write(contents.data(), contents.size()) == contents.size());
  }
  ~TempFile() { wxRemoveFile(name); }
  wxString name;
};

std::string Decompress(const wxMemoryBuffer &compressed) {
  wxMemoryInputStream in(compressed.GetData(), compressed.GetDataLen());
  wxZlibInputStream z(in, wxZLIB_AUTO);
  std::string result;
  std::array<char, 4096> buf;
  while (z.CanRead()) {
    z.Read(buf.data(), buf.size());
    result.append(buf.data(), z.LastRead());
  }
  return result;
}

//! Plot data as gnuplot gets it: two columns of numbers
std::string PlotData(std::size_t bytes) {
  std::string data;
  for (int i = 0; data.size() < bytes; ++i)
    data += std::to_string(i * 0.001) + " " + std::to_string((i * 7919) % 1000) + "\n";
  return data;
}

//! A wxImage the size of a plot, for an Image to hold
wxBitmap PlotBitmap() { return wxBitmap(64, 48); }
} // namespace

SCENARIO("A plot keeps a copy of its gnuplot files only up to the limit") {
  const std::string source = "set term pngcairo\nplot 'x.data'\n";
  GIVEN("A limit of 1 MB per plot") {
    g_cfg->MaxGnuplotMegabytes(1);
    WHEN("the data is smaller") {
      const std::string data = PlotData(200 * 1000);
      TempFile sourceFile(source), dataFile(data);
      Image image(g_cfg, PlotBitmap());
      image.GnuplotSource(sourceFile.name, dataFile.name, {});
      THEN("both are kept, unchanged") {
        CHECK(!image.GnuplotSourceName().IsEmpty());
        CHECK(!image.GnuplotDataName().IsEmpty());
        CHECK(Decompress(image.GetCompressedGnuplotSource()) == source);
        CHECK(Decompress(image.GetCompressedGnuplotData()) == data);
        CHECK(image.HasGnuplotSource());
      }
    }
    WHEN("source and data together are bigger") {
      const std::string data = PlotData(1200 * 1000);
      TempFile sourceFile(source), dataFile(data);
      Image image(g_cfg, PlotBitmap());
      image.GnuplotSource(sourceFile.name, dataFile.name, {});
      THEN("nothing is kept for the worksheet file") {
        CHECK(image.GnuplotSourceName().IsEmpty());
        CHECK(image.GnuplotDataName().IsEmpty());
        CHECK(image.GetCompressedGnuplotData().GetDataLen() == 0);
      }
      THEN("the plot can still be popped out from Maxima's files") {
        CHECK(image.HasGnuplotSource());
        CHECK(image.GnuplotSource() == sourceFile.name);
      }
    }
  }
  GIVEN("A limit of 0") {
    g_cfg->MaxGnuplotMegabytes(0);
    TempFile sourceFile(source), dataFile("1 2\n");
    Image image(g_cfg, PlotBitmap());
    image.GnuplotSource(sourceFile.name, dataFile.name, {});
    THEN("no copy is kept at all") {
      CHECK(image.GnuplotSourceName().IsEmpty());
      CHECK(image.GnuplotDataName().IsEmpty());
    }
  }
  g_cfg->MaxGnuplotMegabytes(4);
}

SCENARIO("The default limit is 4 MB per plot") {
  Configuration cfg(nullptr, Configuration::temporary);
  CHECK(cfg.MaxGnuplotMegabytes() == 4);
  CHECK(Image::GnuplotSizeLimit(&cfg) == 4u * 1000 * 1000);
}

SCENARIO("Only the name of Maxima's data file is replaced in a gnuplot source") {
  const std::string source =
    "set term pngcairo\n"
    "plot '/tmp/maxout_1234_2_56789.data' index 0 with points\n"
    "0.5 0.25\n";
  CHECK(Image::HideDataFileName(source) ==
        "set term pngcairo\n"
        "plot '<DATAFILENAME>' index 0 with points\n"
        "0.5 0.25\n");
  const std::string noDataFile = "plot sin(x)\n1 2\n";
  CHECK(Image::HideDataFileName(noDataFile) == noDataFile);
}

SCENARIO("Compressing a gnuplot file can be stopped") {
  const std::string data = PlotData(500 * 1000);
  wxMemoryBuffer compressed;
  stop_source stop;
  stop.request_stop();
  // Compilers without std::jthread have a stop_source that can't stop.
  if (stop.stop_requested()) {
    CHECK_FALSE(Image::CompressGnuplotFile(data, stop.get_token(), compressed));
    CHECK(compressed.GetDataLen() == 0);
  }
  CHECK(Image::CompressGnuplotFile(data, stop_source().get_token(), compressed));
  CHECK(Decompress(compressed) == data);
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
  wxInitAllImageHandlers();

  auto *bmp = new wxBitmap(800, 600);
  auto *dc = new wxMemoryDC();
  dc->SelectObject(*bmp);
  g_cfg = new Configuration(dc, Configuration::temporary);

  const int result = Catch::Session().run(argc, argv);
  wxEntryCleanup();
  return result;
}
