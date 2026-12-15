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
  Tests for the animated-PNG writer (Apng.h). GUI-free: the file is taken
  apart chunk by chunk here, so no APNG-aware decoder is needed.
*/

#include "Apng.h"
#include <wx/image.h>
#include <wx/init.h>
#include <wx/mstream.h>
#include <wx/zstream.h>
#include <algorithm>
#include <array>
#include <string>
#include <vector>

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {

struct Chunk {
  std::string type;
  std::vector<unsigned char> data;
  bool crcOk;
};

std::uint32_t U32(const unsigned char *p) {
  return (std::uint32_t(p[0]) << 24) | (std::uint32_t(p[1]) << 16) |
         (std::uint32_t(p[2]) << 8) | std::uint32_t(p[3]);
}

//! The file's chunks; empty if it doesn't start like a PNG
std::vector<Chunk> Chunks(const std::vector<unsigned char> &file) {
  static const std::array<unsigned char, 8> signature = {0x89, 'P', 'N', 'G',
                                                        '\r', '\n', 0x1a, '\n'};
  std::vector<Chunk> chunks;
  if ((file.size() < signature.size()) ||
      !std::equal(signature.begin(), signature.end(), file.begin(),
                  file.begin() + static_cast<std::ptrdiff_t>(signature.size())))
    return chunks;
  std::size_t pos = 8;
  while (pos + 12 <= file.size()) {
    const std::uint32_t length = U32(&file[pos]);
    REQUIRE(pos + 12 + length <= file.size());
    Chunk chunk;
    chunk.type.assign(reinterpret_cast<const char *>(&file[pos + 4]), 4);
    chunk.data.assign(file.begin() + long(pos + 8), file.begin() + long(pos + 8 + length));
    chunk.crcOk = wxm::PngCrc(&file[pos + 4], length + 4) == U32(&file[pos + 8 + length]);
    chunks.push_back(chunk);
    pos += 12 + length;
  }
  return chunks;
}

wxImage Filled(int w, int h, unsigned char grey) {
  wxImage image(w, h);
  image.SetRGB(wxRect(0, 0, w, h), grey, grey, grey);
  return image;
}

std::vector<unsigned char> Write(const std::vector<wxm::ApngFrame> &frames,
                                 const wxImage &still, bool &ok) {
  wxMemoryOutputStream stream;
  ok = wxm::WriteApng(frames, still, stream);
  std::vector<unsigned char> bytes(stream.GetSize());
  if (!bytes.empty())
    stream.CopyTo(bytes.data(), bytes.size());
  return bytes;
}

} // namespace

SCENARIO("The PNG chunk CRC is the standard one") {
  const unsigned char iend[] = {'I', 'E', 'N', 'D'};
  CHECK(wxm::PngCrc(iend, 4) == 0xAE426082U);
}

SCENARIO("DifferingRect finds the changed pixels") {
  const wxImage a = Filled(30, 20, 255);
  wxImage b = a.Copy();
  CHECK(wxm::DifferingRect(a, b).IsEmpty());
  b.SetRGB(wxRect(3, 4, 5, 6), 0, 0, 0);
  b.SetRGB(20, 15, 1, 1, 1);
  CHECK(wxm::DifferingRect(a, b) == wxRect(3, 4, 18, 12));
  CHECK(wxm::DifferingRect(a, Filled(10, 10, 0)).IsEmpty());
}

SCENARIO("An animation is written as an APNG") {
  GIVEN("Three frames, the last two alike, and a still") {
    const wxImage first = Filled(40, 30, 255);
    wxImage second = first.Copy();
    second.SetRGB(wxRect(10, 5, 4, 3), 0, 0, 0);
    const wxImage still = Filled(40, 30, 128);
    bool ok = false;
    const auto file =
      Write({{first, 100}, {second, 200}, {second, 300}}, still, ok);
    REQUIRE(ok);
    const auto chunks = Chunks(file);
    REQUIRE(chunks.size() >= 7);
    THEN("Every chunk's CRC is right, and it starts with IHDR and acTL") {
      for (const auto &chunk : chunks)
        CHECK(chunk.crcOk);
      CHECK(chunks[0].type == "IHDR");
      CHECK(chunks[1].type == "acTL");
      CHECK(chunks.back().type == "IEND");
    }
    THEN("Alike frames are merged: two frames, looping forever") {
      REQUIRE(chunks[1].data.size() == 8);
      CHECK(U32(&chunks[1].data[0]) == 2);
      CHECK(U32(&chunks[1].data[4]) == 0);
    }
    THEN("The default image comes before the first frame control, so it "
         "isn't part of the animation") {
      std::size_t firstIdat = chunks.size();
      std::size_t firstFctl = chunks.size();
      for (std::size_t i = chunks.size(); i-- > 0;) {
        if (chunks[i].type == "IDAT")
          firstIdat = i;
        if (chunks[i].type == "fcTL")
          firstFctl = i;
      }
      CHECK(firstIdat < firstFctl);
    }
    THEN("A program without APNG support sees the still") {
      wxMemoryInputStream stream(file.data(), file.size());
      wxImage image(stream, wxBITMAP_TYPE_PNG);
      REQUIRE(image.IsOk());
      CHECK(image.GetSize() == wxSize(40, 30));
      CHECK(image.GetRed(20, 20) == 128);
    }
    THEN("Sequence numbers count up from 0; the second frame covers only "
         "what changed and shows for both of the alike frames' time") {
      std::uint32_t expected = 0;
      std::vector<const Chunk *> fctls;
      for (const auto &chunk : chunks) {
        if ((chunk.type == "fcTL") || (chunk.type == "fdAT"))
          CHECK(U32(chunk.data.data()) == expected++);
        if (chunk.type == "fcTL")
          fctls.push_back(&chunk);
      }
      REQUIRE(fctls.size() == 2);
      const auto &f0 = fctls[0]->data;
      CHECK(U32(&f0[4]) == 40);
      CHECK(U32(&f0[8]) == 30);
      const auto &f1 = fctls[1]->data;
      CHECK(U32(&f1[4]) == 4);   // width
      CHECK(U32(&f1[8]) == 3);   // height
      CHECK(U32(&f1[12]) == 10); // x
      CHECK(U32(&f1[16]) == 5);  // y
      CHECK(((f1[20] << 8) | f1[21]) == 500); // delay numerator
      CHECK(((f1[22] << 8) | f1[23]) == 1000);
    }
  }
  GIVEN("Frames with partial transparency, as a saved animation can have") {
    wxImage first = Filled(20, 10, 255);
    first.InitAlpha();
    for (int x = 0; x < 20; ++x)
      for (int y = 0; y < 10; ++y)
        first.SetAlpha(x, y, static_cast<unsigned char>(x * 10));
    // Changes only the opacity of an area that is fully opaque in the
    // still, so the frame's own sub-image would need no alpha at all
    wxImage second = first.Copy();
    second.SetAlpha(1, 1, 255);
    wxImage still = Filled(20, 10, 0);
    still.InitAlpha();
    still.SetAlpha(0, 0, 0);
    bool ok = false;
    const auto file = Write({{first, 100}, {second, 100}}, still, ok);
    REQUIRE(ok);
    const auto chunks = Chunks(file);
    REQUIRE(!chunks.empty());
    THEN("The file is RGBA, so every frame's data decodes in its format") {
      REQUIRE(chunks[0].data.size() == 13);
      CHECK(chunks[0].data[8] == 8); // bit depth
      CHECK(chunks[0].data[9] == 6); // colour type: RGB + alpha
    }
    THEN("A change in opacity alone is a change: two frames") {
      CHECK(U32(&chunks[1].data[0]) == 2);
      CHECK(wxm::DifferingRect(first, second) == wxRect(1, 1, 1, 1));
    }
    THEN("The opaque 1x1 second frame is still stored with alpha: a filter "
         "byte and four bytes of RGBA") {
      std::vector<unsigned char> compressed;
      int fdats = 0;
      for (const auto &chunk : chunks)
        if ((chunk.type == "fdAT") && (++fdats > 1) && (chunk.data.size() > 4))
          compressed.insert(compressed.end(), chunk.data.begin() + 4, chunk.data.end());
      REQUIRE(!compressed.empty());
      wxMemoryInputStream raw(compressed.data(), compressed.size());
      wxZlibInputStream zlib(raw, wxZLIB_ZLIB);
      std::array<unsigned char, 64> buffer{};
      zlib.Read(buffer.data(), buffer.size());
      CHECK(zlib.LastRead() == 5);
    }
    THEN("A program without APNG support sees the still, with its alpha") {
      wxMemoryInputStream stream(file.data(), file.size());
      wxImage image(stream, wxBITMAP_TYPE_PNG);
      REQUIRE(image.IsOk());
      CHECK(image.HasAlpha());
    }
  }
  GIVEN("Opaque frames") {
    bool ok = false;
    const auto file =
      Write({{Filled(8, 8, 0), 100}}, Filled(8, 8, 0), ok);
    REQUIRE(ok);
    const auto chunks = Chunks(file);
    REQUIRE(!chunks.empty());
    THEN("The file stays plain RGB") { CHECK(chunks[0].data[9] == 2); }
  }
  GIVEN("Frames that don't fit the still") {
    bool ok = true;
    Write({{Filled(10, 10, 0), 100}}, Filled(20, 10, 0), ok);
    THEN("Nothing is written") { CHECK(!ok); }
  }
  GIVEN("No frames") {
    bool ok = true;
    Write({}, Filled(10, 10, 0), ok);
    THEN("Nothing is written") { CHECK(!ok); }
  }
}

int main(int argc, char *argv[]) {
  wxInitializer initializer;
  wxInitAllImageHandlers();
  return Catch::Session().run(argc, argv);
}
