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
  Writes animated PNG files; see Apng.h.

  The format: https://wiki.mozilla.org/APNG_Specification
*/

#include "Apng.h"
#include <wx/mstream.h>
#include <algorithm>
#include <array>
#include <string>

namespace {

//! A chunk of a PNG file: its four-letter type and its data
struct PngChunk {
  std::string type;
  std::vector<unsigned char> data;
};

void PutUint32(std::vector<unsigned char> &out, std::uint32_t value) {
  out.push_back(static_cast<unsigned char>(value >> 24));
  out.push_back(static_cast<unsigned char>(value >> 16));
  out.push_back(static_cast<unsigned char>(value >> 8));
  out.push_back(static_cast<unsigned char>(value));
}

void PutUint16(std::vector<unsigned char> &out, std::uint16_t value) {
  out.push_back(static_cast<unsigned char>(value >> 8));
  out.push_back(static_cast<unsigned char>(value));
}

std::uint32_t GetUint32(const unsigned char *p) {
  return (static_cast<std::uint32_t>(p[0]) << 24) |
         (static_cast<std::uint32_t>(p[1]) << 16) |
         (static_cast<std::uint32_t>(p[2]) << 8) | static_cast<std::uint32_t>(p[3]);
}

constexpr std::array<unsigned char, 8> pngSignature = {0x89, 'P', 'N', 'G',
                                                       '\r', '\n', 0x1a, '\n'};

/*! The chunks of the PNG wxImage makes of image

  Always 8-bit RGB, or 8-bit RGBA if withAlpha, so that every frame has the
  IHDR of the still: wx would otherwise pick a format per image, and an
  fdAT's data is decoded in the format the file's one IHDR names.
*/
std::vector<PngChunk> EncodePng(const wxImage &source, bool withAlpha) {
  wxImage image = source.Copy();
  if (withAlpha) {
    // InitAlpha() turns a mask into alpha, or makes an opaque alpha channel
    if (!image.HasAlpha())
      image.InitAlpha();
  } else {
    if (image.HasAlpha())
      image.ClearAlpha();
    if (image.HasMask())
      image.SetMask(false);
  }
  image.SetOption(wxIMAGE_OPTION_PNG_FORMAT, wxPNG_TYPE_COLOUR);
  image.SetOption(wxIMAGE_OPTION_PNG_BITDEPTH, 8);
  wxMemoryOutputStream stream;
  if (!image.SaveFile(stream, wxBITMAP_TYPE_PNG))
    return {};
  std::vector<unsigned char> bytes(stream.GetSize());
  stream.CopyTo(bytes.data(), bytes.size());

  std::vector<PngChunk> chunks;
  if ((bytes.size() < pngSignature.size()) ||
      !std::equal(pngSignature.begin(), pngSignature.end(), bytes.begin(),
                  bytes.begin() + static_cast<std::ptrdiff_t>(pngSignature.size())))
    return {};
  std::size_t pos = pngSignature.size();
  while (pos + 12 <= bytes.size()) {
    const std::uint32_t length = GetUint32(&bytes[pos]);
    if (pos + 12 + length > bytes.size())
      return {};
    PngChunk chunk;
    chunk.type.assign(reinterpret_cast<const char *>(&bytes[pos + 4]), 4);
    chunk.data.assign(bytes.begin() + static_cast<std::ptrdiff_t>(pos + 8),
                      bytes.begin() + static_cast<std::ptrdiff_t>(pos + 8 + length));
    chunks.push_back(std::move(chunk));
    pos += 12 + length;
  }
  return chunks;
}

void WriteChunk(std::vector<unsigned char> &out, const std::string &type,
                const std::vector<unsigned char> &data) {
  PutUint32(out, static_cast<std::uint32_t>(data.size()));
  std::vector<unsigned char> typeAndData(type.begin(), type.end());
  typeAndData.insert(typeAndData.end(), data.begin(), data.end());
  out.insert(out.end(), typeAndData.begin(), typeAndData.end());
  PutUint32(out, wxm::PngCrc(typeAndData.data(), typeAndData.size()));
}

//! A copy of image whose mask, if any, is turned into alpha
wxImage WithAlpha(const wxImage &image) {
  wxImage copy = image.Copy();
  if (copy.HasMask())
    copy.InitAlpha();
  return copy;
}

} // namespace

std::uint32_t wxm::PngCrc(const unsigned char *data, std::size_t length,
                          std::uint32_t crc) {
  static const auto table = [] {
    std::array<std::uint32_t, 256> t{};
    // Filled through a range-for rather than t[n]: PREfast (C28020) does
    // not carry a loop bound such as "n < t.size()" over to the index
    // annotation of std::array::operator[], so any indexed write here was
    // reported as out of range. Without an index there is nothing to check.
    std::uint32_t n = 0;
    for (auto &entry : t) {
      auto c = n++;
      for (int k = 0; k < 8; ++k)
        c = (c & 1) ? (0xedb88320U ^ (c >> 1)) : (c >> 1);
      entry = c;
    }
    return t;
  }();
  crc = ~crc;
  for (std::size_t i = 0; i < length; ++i)
    // The index type's range is the table's size, which PREfast can see
    crc = table[static_cast<std::uint8_t>(crc ^ data[i])] ^ (crc >> 8);
  return ~crc;
}

wxRect wxm::DifferingRect(const wxImage &a, const wxImage &b) {
  if (!a.IsOk() || !b.IsOk() || (a.GetSize() != b.GetSize()))
    return wxRect();
  const int width = a.GetWidth();
  const int height = a.GetHeight();
  const unsigned char *pa = a.GetData();
  const unsigned char *pb = b.GetData();
  // An image without alpha counts as opaque
  const unsigned char *alphaA = a.HasAlpha() ? a.GetAlpha() : nullptr;
  const unsigned char *alphaB = b.HasAlpha() ? b.GetAlpha() : nullptr;
  int left = width;
  int right = -1;
  int top = height;
  int bottom = -1;
  for (int y = 0; y < height; ++y) {
    const std::size_t pixelRow = static_cast<std::size_t>(y) * static_cast<std::size_t>(width);
    for (int x = 0; x < width; ++x) {
      const std::size_t pixel = pixelRow + static_cast<std::size_t>(x);
      const std::size_t i = pixel * 3;
      const unsigned char opacityA = alphaA ? alphaA[pixel] : 255;
      const unsigned char opacityB = alphaB ? alphaB[pixel] : 255;
      if ((pa[i] != pb[i]) || (pa[i + 1] != pb[i + 1]) || (pa[i + 2] != pb[i + 2]) ||
          (opacityA != opacityB)) {
        left = std::min(left, x);
        right = std::max(right, x);
        top = std::min(top, y);
        bottom = std::max(bottom, y);
      }
    }
  }
  if (right < 0)
    return wxRect();
  return wxRect(left, top, right - left + 1, bottom - top + 1);
}

bool wxm::WriteApng(const std::vector<ApngFrame> &frames, const wxImage &still,
                    wxOutputStream &out) {
  if (frames.empty() || !still.IsOk())
    return false;
  const wxSize size = still.GetSize();
  // If anything is transparent, every image is written with alpha
  bool withAlpha = still.HasAlpha() || still.HasMask();
  for (const auto &frame : frames) {
    if (!frame.image.IsOk() || (frame.image.GetSize() != size))
      return false;
    withAlpha = withAlpha || frame.image.HasAlpha() || frame.image.HasMask();
  }

  // What each frame of the file draws: the part that changed, and where.
  struct Part {
    wxRect rect;
    int delayMs;
  };
  std::vector<Part> parts;
  parts.push_back({wxRect(wxPoint(0, 0), size), frames.front().delayMs});
  std::vector<std::size_t> sources = {0};
  for (std::size_t i = 1; i < frames.size(); ++i) {
    // A mask isn't seen by DifferingRect(), alpha is
    const wxImage &before = frames[i - 1].image;
    const wxImage &now = frames[i].image;
    const wxRect changed = (before.HasMask() || now.HasMask())
      ? DifferingRect(WithAlpha(before), WithAlpha(now))
      : DifferingRect(before, now);
    if (changed.IsEmpty())
      parts.back().delayMs += frames[i].delayMs;
    else {
      parts.push_back({changed, frames[i].delayMs});
      sources.push_back(i);
    }
  }

  const auto stillChunks = EncodePng(still, withAlpha);
  if (stillChunks.empty() || (stillChunks.front().type != "IHDR"))
    return false;

  std::vector<unsigned char> file(pngSignature.begin(), pngSignature.end());
  WriteChunk(file, "IHDR", stillChunks.front().data);
  std::vector<unsigned char> actl;
  PutUint32(actl, static_cast<std::uint32_t>(parts.size()));
  PutUint32(actl, 0); // loop forever
  WriteChunk(file, "acTL", actl);
  // The still: what a program not knowing APNG shows. Not part of the
  // animation, since the first fcTL comes after it.
  for (const auto &chunk : stillChunks)
    if (chunk.type == "IDAT")
      WriteChunk(file, "IDAT", chunk.data);

  std::uint32_t sequence = 0;
  for (std::size_t p = 0; p < parts.size(); ++p) {
    const Part &part = parts[p];
    const auto chunks = EncodePng(frames[sources[p]].image.GetSubImage(part.rect), withAlpha);
    if (chunks.empty())
      return false;
    std::vector<unsigned char> fctl;
    PutUint32(fctl, sequence++);
    PutUint32(fctl, static_cast<std::uint32_t>(part.rect.GetWidth()));
    PutUint32(fctl, static_cast<std::uint32_t>(part.rect.GetHeight()));
    PutUint32(fctl, static_cast<std::uint32_t>(part.rect.GetX()));
    PutUint32(fctl, static_cast<std::uint32_t>(part.rect.GetY()));
    // The delay as a fraction: milliseconds / 1000.
    PutUint16(fctl, static_cast<std::uint16_t>(std::clamp(part.delayMs, 0, 65535)));
    PutUint16(fctl, 1000);
    fctl.push_back(0); // dispose_op NONE: the next frame draws over this one
    fctl.push_back(0); // blend_op SOURCE: replace, don't blend
    WriteChunk(file, "fcTL", fctl);
    for (const auto &chunk : chunks)
      if (chunk.type == "IDAT") {
        std::vector<unsigned char> fdat;
        PutUint32(fdat, sequence++);
        fdat.insert(fdat.end(), chunk.data.begin(), chunk.data.end());
        WriteChunk(file, "fdAT", fdat);
      }
  }
  WriteChunk(file, "IEND", {});
  out.Write(file.data(), file.size());
  return out.IsOk();
}
