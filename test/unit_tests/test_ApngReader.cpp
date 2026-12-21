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
//  You should have received a copy of the GNU General Public License
//  along with this program; if not, write to the Free Software
//  Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA
//
//  SPDX-License-Identifier: GPL-2.0+

/*! \file
  Tests for the animated-PNG reader (ApngReader.h). GUI-free.

  Files are made two ways: by Apng.h's writer (a round trip), and by hand
  here, frame control by frame control, for what the writer never produces:
  frames that are blended over the canvas, disposed of, or restored.
*/

#include "Apng.h"
#include "ApngReader.h"
#include <wx/image.h>
#include <wx/init.h>
#include <wx/mstream.h>
#include <algorithm>
#include <array>
#include <cstdint>
#include <string>
#include <vector>

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {

void TestPutU32(std::vector<unsigned char> &out, std::uint32_t value) {
  out.push_back(static_cast<unsigned char>(value >> 24));
  out.push_back(static_cast<unsigned char>(value >> 16));
  out.push_back(static_cast<unsigned char>(value >> 8));
  out.push_back(static_cast<unsigned char>(value));
}

void TestPutU16(std::vector<unsigned char> &out, std::uint16_t value) {
  out.push_back(static_cast<unsigned char>(value >> 8));
  out.push_back(static_cast<unsigned char>(value));
}

void Chunk(std::vector<unsigned char> &out, const std::string &type,
           const std::vector<unsigned char> &data) {
  TestPutU32(out, static_cast<std::uint32_t>(data.size()));
  std::vector<unsigned char> typeAndData(type.begin(), type.end());
  typeAndData.insert(typeAndData.end(), data.begin(), data.end());
  out.insert(out.end(), typeAndData.begin(), typeAndData.end());
  TestPutU32(out, wxm::PngCrc(typeAndData.data(), typeAndData.size()));
}

//! An RGBA image of one colour
wxImage Rgba(int w, int h, unsigned char r, unsigned char g, unsigned char b,
             unsigned char a) {
  wxImage image(w, h);
  image.SetRGB(wxRect(0, 0, w, h), r, g, b);
  image.InitAlpha();
  std::fill_n(image.GetAlpha(), static_cast<std::size_t>(w) * static_cast<std::size_t>(h), a);
  return image;
}

//! The IDAT contents wx makes of image as an 8-bit RGBA PNG
std::vector<unsigned char> RgbaIdat(const wxImage &image) {
  wxImage copy = image.Copy();
  copy.SetOption(wxIMAGE_OPTION_PNG_FORMAT, wxPNG_TYPE_COLOUR);
  copy.SetOption(wxIMAGE_OPTION_PNG_BITDEPTH, 8);
  wxMemoryOutputStream stream;
  REQUIRE(copy.SaveFile(stream, wxBITMAP_TYPE_PNG));
  std::vector<unsigned char> png(stream.GetSize());
  stream.CopyTo(png.data(), png.size());
  REQUIRE(png[8 + 4 + 4 + 9] == 6); // really RGBA
  std::vector<unsigned char> idat;
  std::size_t pos = 8;
  while (pos + 12 <= png.size()) {
    const std::uint32_t length = (std::uint32_t(png[pos]) << 24) | (std::uint32_t(png[pos + 1]) << 16) |
                                 (std::uint32_t(png[pos + 2]) << 8) | png[pos + 3];
    if (std::string(reinterpret_cast<const char *>(&png[pos + 4]), 4) == "IDAT")
      idat.insert(idat.end(), png.begin() + long(pos + 8), png.begin() + long(pos + 8 + length));
    pos += 12 + length;
  }
  return idat;
}

//! A frame of a hand-made APNG
struct HandFrame {
  wxImage image;
  int x;
  int y;
  int dispose;
  int blend;
  int delayMs = 100;
};

//! An RGBA APNG of the given size whose default image is its first frame
std::vector<unsigned char> HandMadeApng(int w, int h, const std::vector<HandFrame> &frames) {
  std::vector<unsigned char> file = {0x89, 'P', 'N', 'G', '\r', '\n', 0x1a, '\n'};
  std::vector<unsigned char> ihdr;
  TestPutU32(ihdr, static_cast<std::uint32_t>(w));
  TestPutU32(ihdr, static_cast<std::uint32_t>(h));
  ihdr.insert(ihdr.end(), {8, 6, 0, 0, 0});
  Chunk(file, "IHDR", ihdr);
  std::vector<unsigned char> actl;
  TestPutU32(actl, static_cast<std::uint32_t>(frames.size()));
  TestPutU32(actl, 0);
  Chunk(file, "acTL", actl);
  std::uint32_t sequence = 0;
  for (std::size_t i = 0; i < frames.size(); ++i) {
    const HandFrame &f = frames[i];
    std::vector<unsigned char> fctl;
    TestPutU32(fctl, sequence++);
    TestPutU32(fctl, static_cast<std::uint32_t>(f.image.GetWidth()));
    TestPutU32(fctl, static_cast<std::uint32_t>(f.image.GetHeight()));
    TestPutU32(fctl, static_cast<std::uint32_t>(f.x));
    TestPutU32(fctl, static_cast<std::uint32_t>(f.y));
    TestPutU16(fctl, static_cast<std::uint16_t>(f.delayMs));
    TestPutU16(fctl, 1000);
    fctl.push_back(static_cast<unsigned char>(f.dispose));
    fctl.push_back(static_cast<unsigned char>(f.blend));
    Chunk(file, "fcTL", fctl);
    const auto idat = RgbaIdat(f.image);
    if (i == 0)
      Chunk(file, "IDAT", idat);
    else {
      std::vector<unsigned char> fdat;
      TestPutU32(fdat, sequence++);
      fdat.insert(fdat.end(), idat.begin(), idat.end());
      Chunk(file, "fdAT", fdat);
    }
  }
  Chunk(file, "IEND", {});
  return file;
}

std::vector<wxm::ApngFrame> Read(const std::vector<unsigned char> &file) {
  wxMemoryInputStream stream(file.data(), file.size());
  return wxm::ReadApng(stream);
}

bool IsApng(const std::vector<unsigned char> &file) {
  wxMemoryInputStream stream(file.data(), file.size());
  return wxm::IsApng(stream);
}

std::vector<unsigned char> Written(const std::vector<wxm::ApngFrame> &frames,
                                   const wxImage &still) {
  wxMemoryOutputStream stream;
  REQUIRE(wxm::WriteApng(frames, still, stream));
  std::vector<unsigned char> bytes(stream.GetSize());
  stream.CopyTo(bytes.data(), bytes.size());
  return bytes;
}

wxImage Grey(int w, int h, unsigned char grey) {
  wxImage image(w, h);
  image.SetRGB(wxRect(0, 0, w, h), grey, grey, grey);
  return image;
}

bool SamePixels(const wxImage &a, const wxImage &b) {
  if (a.GetSize() != b.GetSize())
    return false;
  const std::size_t n = static_cast<std::size_t>(a.GetWidth()) * static_cast<std::size_t>(a.GetHeight());
  return std::equal(a.GetData(), a.GetData() + 3 * n, b.GetData(), b.GetData() + 3 * n);
}

} // namespace

SCENARIO("What our own writer writes reads back unchanged") {
  GIVEN("Three opaque frames, the second and third alike, and a different still") {
    const wxImage first = Grey(40, 30, 255);
    wxImage second = first.Copy();
    second.SetRGB(wxRect(10, 5, 4, 3), 10, 20, 30);
    wxImage third = second.Copy();
    third.SetRGB(wxRect(0, 0, 2, 2), 200, 0, 0);
    const auto file =
      Written({{first, 100}, {second, 200}, {third, 300}}, Grey(40, 30, 128));
    THEN("It is recognised as an APNG") { CHECK(IsApng(file)); }
    const auto frames = Read(file);
    THEN("Every frame comes back whole, with its delay; the still is not a frame") {
      REQUIRE(frames.size() == 3);
      CHECK(SamePixels(frames[0].image, first));
      CHECK(SamePixels(frames[1].image, second));
      CHECK(SamePixels(frames[2].image, third));
      CHECK(frames[0].delayMs == 100);
      CHECK(frames[1].delayMs == 200);
      CHECK(frames[2].delayMs == 300);
    }
    THEN("Opaque frames get no alpha channel") {
      for (const auto &frame : frames)
        CHECK(!frame.image.HasAlpha());
    }
  }
}

SCENARIO("A plain PNG is no APNG") {
  wxMemoryOutputStream stream;
  REQUIRE(Grey(5, 5, 0).SaveFile(stream, wxBITMAP_TYPE_PNG));
  std::vector<unsigned char> png(stream.GetSize());
  stream.CopyTo(png.data(), png.size());
  CHECK(!IsApng(png));
  CHECK(Read(png).empty());
  CHECK(!IsApng({'G', 'I', 'F', '8', '9', 'a', 0, 0}));
}

SCENARIO("Frames are drawn, blended and disposed of as the APNG says") {
  // Canvas 4x2. Frame 0: all red, opaque. Frame 1: a half-transparent blue
  // pixel at (1,0), blended over, then restored (PREVIOUS). Frame 2: an
  // opaque green 2x1 at (2,1), replacing, then cleared (BACKGROUND).
  // Frame 3: a 1x1 fully transparent pixel at (0,0) with SOURCE, which
  // punches a hole.
  const std::vector<HandFrame> spec = {
    {Rgba(4, 2, 255, 0, 0, 255), 0, 0, 0, 0},
    {Rgba(1, 1, 0, 0, 255, 128), 1, 0, 2, 1},
    {Rgba(2, 1, 0, 255, 0, 255), 2, 1, 1, 0},
    {Rgba(1, 1, 0, 0, 0, 0), 0, 0, 0, 0},
  };
  const auto frames = Read(HandMadeApng(4, 2, spec));
  REQUIRE(frames.size() == 4);
  for (const auto &frame : frames) {
    REQUIRE(frame.image.GetSize() == wxSize(4, 2));
    REQUIRE(frame.image.HasAlpha());
  }
  THEN("Blending OVER mixes a half-transparent pixel into what is there") {
    const wxImage &f = frames[1].image;
    CHECK(f.GetRed(1, 0) == 127);
    CHECK(f.GetBlue(1, 0) == 128);
    CHECK(f.GetAlpha(1, 0) == 255);
    CHECK(f.GetRed(0, 0) == 255);
  }
  THEN("PREVIOUS restores the area before the next frame") {
    const wxImage &f = frames[2].image;
    CHECK(f.GetRed(1, 0) == 255);
    CHECK(f.GetBlue(1, 0) == 0);
    CHECK(f.GetGreen(2, 1) == 255);
    CHECK(f.GetGreen(3, 1) == 255);
  }
  THEN("BACKGROUND clears the area to transparent, and SOURCE replaces "
       "even with a transparent pixel") {
    const wxImage &f = frames[3].image;
    CHECK(f.GetAlpha(2, 1) == 0);
    CHECK(f.GetAlpha(3, 1) == 0);
    CHECK(f.GetAlpha(0, 0) == 0);
    CHECK(f.GetAlpha(1, 1) == 255);
    CHECK(f.GetRed(1, 1) == 255);
  }
}

SCENARIO("Broken or oversized APNGs are refused") {
  const std::vector<HandFrame> twoFrames = {
    {Rgba(4, 2, 255, 0, 0, 255), 0, 0, 0, 0},
    {Rgba(2, 2, 0, 0, 255, 255), 1, 0, 0, 0},
  };
  GIVEN("A frame that sticks out of the canvas") {
    auto spec = twoFrames;
    spec[1].x = 3;
    CHECK(Read(HandMadeApng(4, 2, spec)).empty());
  }
  GIVEN("A chunk with a wrong CRC") {
    auto file = HandMadeApng(4, 2, twoFrames);
    file[file.size() - 20] ^= 0x55;
    CHECK(Read(file).empty());
  }
  GIVEN("A file cut short") {
    auto file = HandMadeApng(4, 2, twoFrames);
    file.resize(file.size() / 2);
    CHECK(Read(file).empty());
  }
  GIVEN("A canvas larger than allowed") {
    // Only the header matters: the size is refused before anything is decoded
    std::vector<HandFrame> spec = {{Rgba(1, 1, 0, 0, 0, 255), 0, 0, 0, 0}};
    CHECK(Read(HandMadeApng(100000, 100000, spec)).empty());
  }
  GIVEN("A canvas too tall to save again, though small in pixels") {
    // Found by fuzz_apng: libpng refuses images taller than a million pixels
    std::vector<HandFrame> spec = {{Rgba(1, 1, 0, 0, 0, 255), 0, 0, 0, 0}};
    CHECK(Read(HandMadeApng(16, 1048588, spec)).empty());
  }
  GIVEN("A valid file") {
    THEN("It is read") { CHECK(Read(HandMadeApng(4, 2, twoFrames)).size() == 2); }
  }
}

// Made by another encoder (Pillow 12, palette mode with a tRNS chunk giving
// partial transparency, frames cropped to what changed): the palette and
// transparency chunks have to be handed to every frame's decoding. The
// expected pixels are those Pillow and ffmpeg decode, which agree here.
SCENARIO("An APNG from another encoder, with a palette, is read") {
  const auto frames = wxm::ReadApngFile(wxS(WXM_APNG_FIXTURE));
  REQUIRE(frames.size() == 6);
  for (const auto &frame : frames) {
    CHECK(frame.delayMs == 80);
    REQUIRE(frame.image.GetSize() == wxSize(40, 30));
    REQUIRE(frame.image.HasAlpha());
  }
  const wxImage &last = frames.back().image;
  CHECK(last.GetRed(31, 11) == 200);
  CHECK(last.GetGreen(31, 11) == 30);
  CHECK(last.GetAlpha(31, 11) == 255);
  CHECK(last.GetAlpha(0, 0) == 0);
  CHECK(last.GetBlue(2, 27) == 255);
  CHECK(last.GetAlpha(2, 27) == 128);
  CHECK(frames.front().image.GetAlpha(2, 27) == 0);
}

SCENARIO("Frames with different delays become frames of one delay") {
  const wxImage a = Grey(2, 2, 0);
  const wxImage b = Grey(2, 2, 255);
  GIVEN("Delays of 100 and 300 ms") {
    int delay = 0;
    const auto images = wxm::EqualDelayFrames({{a, 100}, {b, 300}}, delay);
    THEN("The second frame is repeated three times at 100 ms") {
      CHECK(delay == 100);
      REQUIRE(images.size() == 4);
      CHECK(SamePixels(images[0], a));
      CHECK(SamePixels(images[3], b));
    }
  }
  GIVEN("Delays that would need too many repetitions") {
    int delay = 0;
    const auto images = wxm::EqualDelayFrames({{a, 10}, {b, 990}}, delay, 50);
    THEN("Every frame is shown once, at the average delay") {
      CHECK(images.size() == 2);
      CHECK(delay == 500);
    }
  }
  GIVEN("A delay of 0") {
    int delay = 0;
    wxm::EqualDelayFrames({{a, 0}, {b, 20}}, delay);
    THEN("It counts as 10 ms") { CHECK(delay == 10); }
  }
}

int main(int argc, char *argv[]) {
  wxInitializer initializer;
  wxInitAllImageHandlers();
  return Catch::Session().run(argc, argv);
}
