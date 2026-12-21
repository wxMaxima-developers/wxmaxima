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
  Reads animated PNG files; see ApngReader.h.
*/

#include "ApngReader.h"
#include <wx/log.h>
#include <wx/mstream.h>
#include <wx/wfstream.h>
#include <algorithm>
#include <array>
#include <cmath>
#include <cstdint>
#include <numeric>
#include <string>

// The helpers' names differ from Apng.cpp's on purpose: a unity build
// compiles both files as one, where two anonymous namespaces are one.
namespace {

constexpr std::array<unsigned char, 8> apngSignature = {0x89, 'P', 'N', 'G',
                                                       '\r', '\n', 0x1a, '\n'};
//! A file larger than this isn't read at all
constexpr std::size_t maxFileBytes = 512U * 1024U * 1024U;

std::uint32_t GetU32(const unsigned char *p) {
  return (static_cast<std::uint32_t>(p[0]) << 24) |
         (static_cast<std::uint32_t>(p[1]) << 16) |
         (static_cast<std::uint32_t>(p[2]) << 8) | static_cast<std::uint32_t>(p[3]);
}

std::uint16_t GetU16(const unsigned char *p) {
  return static_cast<std::uint16_t>((p[0] << 8) | p[1]);
}

void PutU32(std::vector<unsigned char> &out, std::uint32_t value) {
  out.push_back(static_cast<unsigned char>(value >> 24));
  out.push_back(static_cast<unsigned char>(value >> 16));
  out.push_back(static_cast<unsigned char>(value >> 8));
  out.push_back(static_cast<unsigned char>(value));
}

void WriteFrameChunk(std::vector<unsigned char> &out, const char *type,
                const unsigned char *data, std::size_t length) {
  PutU32(out, static_cast<std::uint32_t>(length));
  const std::size_t typeStart = out.size();
  out.insert(out.end(), type, type + 4);
  out.insert(out.end(), data, data + length);
  PutU32(out, wxm::PngCrc(&out[typeStart], length + 4));
}

//! Reads up to limit bytes; false if the stream holds more
bool ReadAll(wxInputStream &in, std::vector<unsigned char> &bytes,
             std::size_t limit) {
  // On the heap: 64 kB is too much stack for PREfast (C6262)
  std::vector<unsigned char> buffer(65536);
  while (true) {
    in.Read(buffer.data(), buffer.size());
    const std::size_t got = in.LastRead();
    if (got == 0)
      break;
    if (bytes.size() + got > limit)
      return false;
    bytes.insert(bytes.end(), buffer.begin(),
                 buffer.begin() + static_cast<std::ptrdiff_t>(got));
  }
  return true;
}

//! A chunk inside a file held in memory
struct ChunkView {
  std::string type;
  const unsigned char *data = nullptr;
  std::size_t length = 0;
};

/*! The chunks of a PNG file in memory

  \return false if it isn't a PNG, a chunk runs past the end or has a wrong
          CRC
*/
bool SplitChunks(const std::vector<unsigned char> &bytes,
                 std::vector<ChunkView> &chunks) {
  if ((bytes.size() < apngSignature.size()) ||
      !std::equal(apngSignature.begin(), apngSignature.end(), bytes.begin(),
                  bytes.begin() + apngSignature.size()))
    return false;
  std::size_t pos = apngSignature.size();
  while (pos + 12 <= bytes.size()) {
    const std::size_t length = GetU32(&bytes[pos]);
    if (length > bytes.size() - pos - 12)
      return false;
#ifndef FUZZING_BUILD_MODE_UNSAFE_FOR_PRODUCTION
    // A fuzzer's mutations would almost never get past this, so fuzz_apng
    // skips it, as libpng's own fuzzers do; every frame handed to wxImage
    // gets fresh CRCs anyway.
    if (wxm::PngCrc(&bytes[pos + 4], length + 4) != GetU32(&bytes[pos + 8 + length]))
      return false;
#endif
    ChunkView chunk;
    chunk.type.assign(reinterpret_cast<const char *>(&bytes[pos + 4]), 4);
    chunk.data = &bytes[pos + 8];
    chunk.length = length;
    chunks.push_back(chunk);
    pos += 12 + length;
    if (chunk.type == "IEND")
      break;
  }
  return true;
}

enum class Dispose : unsigned char { None = 0, Background = 1, Previous = 2 };
enum class Blend : unsigned char { Source = 0, Over = 1 };

//! One frame as the file describes it
struct RawFrame {
  std::uint32_t width = 0;
  std::uint32_t height = 0;
  std::uint32_t x = 0;
  std::uint32_t y = 0;
  int delayMs = 100;
  Dispose dispose = Dispose::None;
  Blend blend = Blend::Source;
  //! The frame's compressed image data: its IDAT or fdAT contents, joined
  std::vector<unsigned char> data;
};

//! Decodes a frame's data as the PNG it would be on its own
wxImage DecodeFrame(const std::vector<unsigned char> &ihdr,
                    const std::vector<ChunkView> &decodingChunks,
                    const RawFrame &frame) {
  std::vector<unsigned char> png(apngSignature.begin(), apngSignature.end());
  std::vector<unsigned char> header(ihdr);
  header[0] = static_cast<unsigned char>(frame.width >> 24);
  header[1] = static_cast<unsigned char>(frame.width >> 16);
  header[2] = static_cast<unsigned char>(frame.width >> 8);
  header[3] = static_cast<unsigned char>(frame.width);
  header[4] = static_cast<unsigned char>(frame.height >> 24);
  header[5] = static_cast<unsigned char>(frame.height >> 16);
  header[6] = static_cast<unsigned char>(frame.height >> 8);
  header[7] = static_cast<unsigned char>(frame.height);
  WriteFrameChunk(png, "IHDR", header.data(), header.size());
  for (const auto &chunk : decodingChunks)
    WriteFrameChunk(png, chunk.type.c_str(), chunk.data, chunk.length);
  WriteFrameChunk(png, "IDAT", frame.data.data(), frame.data.size());
  WriteFrameChunk(png, "IEND", nullptr, 0);

  // A broken frame makes wx log an error; the caller gives up quietly instead
  wxLogNull noLog;
  wxMemoryInputStream stream(png.data(), png.size());
  wxImage image;
  if (!image.LoadFile(stream, wxBITMAP_TYPE_PNG))
    return wxImage();
  if ((static_cast<std::uint32_t>(image.GetWidth()) != frame.width) ||
      (static_cast<std::uint32_t>(image.GetHeight()) != frame.height))
    return wxImage();
  // tRNS gives wx a mask for some formats; the compositing wants alpha
  if (!image.HasAlpha())
    image.InitAlpha();
  return image;
}

/*! Draws src onto dst at (x, y), the whole of src fitting inside dst

  Both images have alpha.
*/
void DrawFrame(wxImage &dst, const wxImage &src, int x0, int y0, Blend blend) {
  const int dstWidth = dst.GetWidth();
  const int width = src.GetWidth();
  const int height = src.GetHeight();
  unsigned char *dRgb = dst.GetData();
  unsigned char *dAlpha = dst.GetAlpha();
  const unsigned char *sRgb = src.GetData();
  const unsigned char *sAlpha = src.GetAlpha();
  for (int y = 0; y < height; ++y)
    for (int x = 0; x < width; ++x) {
      const std::size_t s = static_cast<std::size_t>(y) * static_cast<std::size_t>(width) +
                            static_cast<std::size_t>(x);
      const std::size_t d = static_cast<std::size_t>(y + y0) * static_cast<std::size_t>(dstWidth) +
                            static_cast<std::size_t>(x + x0);
      const unsigned sa = sAlpha[s];
      if ((blend == Blend::Source) || (sa == 255)) {
        dRgb[3 * d] = sRgb[3 * s];
        dRgb[3 * d + 1] = sRgb[3 * s + 1];
        dRgb[3 * d + 2] = sRgb[3 * s + 2];
        dAlpha[d] = static_cast<unsigned char>(sa);
        continue;
      }
      if (sa == 0)
        continue;
      // "Over": the frame's pixel in front of what is there, both with
      // straight (not premultiplied) alpha
      const unsigned da = dAlpha[d];
      const unsigned behind = da * (255 - sa); // the old pixel's share * 255
      const unsigned outAlpha255 = sa * 255 + behind; // the new alpha * 255
      for (int c = 0; c < 3; ++c) {
        const unsigned value =
          (sRgb[3 * s + static_cast<std::size_t>(c)] * sa * 255 +
           dRgb[3 * d + static_cast<std::size_t>(c)] * behind + outAlpha255 / 2) /
          outAlpha255;
        dRgb[3 * d + static_cast<std::size_t>(c)] = static_cast<unsigned char>(value);
      }
      dAlpha[d] = static_cast<unsigned char>((outAlpha255 + 127) / 255);
    }
}

//! Makes a rectangle of image fully transparent black
void ClearRect(wxImage &image, const wxRect &rect) {
  image.SetRGB(rect, 0, 0, 0);
  unsigned char *alpha = image.GetAlpha();
  for (int y = rect.GetTop(); y <= rect.GetBottom(); ++y)
    std::fill_n(alpha + static_cast<std::size_t>(y) * static_cast<std::size_t>(image.GetWidth()) +
                  static_cast<std::size_t>(rect.GetLeft()),
                rect.GetWidth(), 0);
}

std::vector<wxm::ApngFrame> ReadApngBytes(const std::vector<unsigned char> &bytes) {
  std::vector<ChunkView> chunks;
  if (!SplitChunks(bytes, chunks))
    return {};

  std::vector<unsigned char> ihdr;
  std::vector<ChunkView> decodingChunks;
  std::vector<RawFrame> frames;
  bool animated = false;
  bool idatSeen = false;
  // Whether the default image (IDAT) is the animation's first frame
  bool idatIsFrame = false;
  for (const auto &chunk : chunks) {
    if (chunk.type == "IHDR") {
      if (chunk.length != 13)
        return {};
      ihdr.assign(chunk.data, chunk.data + chunk.length);
    } else if (chunk.type == "acTL") {
      if (chunk.length != 8)
        return {};
      animated = true;
    } else if (chunk.type == "fcTL") {
      if (chunk.length != 26)
        return {};
      if (frames.size() >= wxm::apngMaxFrames)
        return {};
      RawFrame frame;
      frame.width = GetU32(chunk.data + 4);
      frame.height = GetU32(chunk.data + 8);
      frame.x = GetU32(chunk.data + 12);
      frame.y = GetU32(chunk.data + 16);
      const unsigned numerator = GetU16(chunk.data + 20);
      unsigned denominator = GetU16(chunk.data + 22);
      // The specification: a denominator of 0 means 1/100 s
      if (denominator == 0)
        denominator = 100;
      frame.delayMs = static_cast<int>((numerator * 1000U + denominator / 2) / denominator);
      if (chunk.data[24] > 2 || chunk.data[25] > 1)
        return {};
      frame.dispose = static_cast<Dispose>(chunk.data[24]);
      frame.blend = static_cast<Blend>(chunk.data[25]);
      if (!idatSeen && frames.empty())
        idatIsFrame = true;
      frames.push_back(std::move(frame));
    } else if (chunk.type == "IDAT") {
      idatSeen = true;
      if (idatIsFrame && (frames.size() == 1))
        frames.front().data.insert(frames.front().data.end(), chunk.data,
                                   chunk.data + chunk.length);
    } else if (chunk.type == "fdAT") {
      if ((chunk.length < 4) || frames.empty())
        return {};
      frames.back().data.insert(frames.back().data.end(), chunk.data + 4,
                                chunk.data + chunk.length);
    } else if (!idatSeen && ((chunk.type == "PLTE") || (chunk.type == "tRNS") ||
                             (chunk.type == "gAMA") || (chunk.type == "sBIT"))) {
      // What decoding a frame on its own needs from the file's header
      decodingChunks.push_back(chunk);
    }
  }
  if (!animated || ihdr.empty() || frames.empty())
    return {};

  const std::uint64_t canvasWidth = GetU32(ihdr.data());
  const std::uint64_t canvasHeight = GetU32(ihdr.data() + 4);
  if ((canvasWidth == 0) || (canvasHeight == 0) ||
      (canvasWidth > wxm::apngMaxSide) || (canvasHeight > wxm::apngMaxSide) ||
      (canvasWidth * canvasHeight > wxm::apngMaxCanvasPixels) ||
      (canvasWidth * canvasHeight * frames.size() > wxm::apngMaxTotalPixels))
    return {};
  for (const auto &frame : frames)
    if ((frame.width == 0) || (frame.height == 0) || frame.data.empty() ||
        (std::uint64_t(frame.x) + frame.width > canvasWidth) ||
        (std::uint64_t(frame.y) + frame.height > canvasHeight))
      return {};

  wxImage canvas(static_cast<int>(canvasWidth), static_cast<int>(canvasHeight));
  canvas.InitAlpha();
  ClearRect(canvas, wxRect(0, 0, canvas.GetWidth(), canvas.GetHeight()));

  std::vector<wxm::ApngFrame> result;
  result.reserve(frames.size());
  for (std::size_t i = 0; i < frames.size(); ++i) {
    const RawFrame &frame = frames[i];
    const wxImage image = DecodeFrame(ihdr, decodingChunks, frame);
    if (!image.IsOk())
      return {};
    const wxRect rect(static_cast<int>(frame.x), static_cast<int>(frame.y),
                      static_cast<int>(frame.width), static_cast<int>(frame.height));
    Dispose dispose = frame.dispose;
    // The specification: on the first frame PREVIOUS is treated as BACKGROUND
    if ((i == 0) && (dispose == Dispose::Previous))
      dispose = Dispose::Background;
    wxImage before;
    if (dispose == Dispose::Previous)
      before = canvas.GetSubImage(rect);

    DrawFrame(canvas, image, rect.GetX(), rect.GetY(), frame.blend);
    result.push_back({canvas.Copy(), frame.delayMs});

    if (dispose == Dispose::Background)
      ClearRect(canvas, rect);
    else if (dispose == Dispose::Previous)
      DrawFrame(canvas, before, rect.GetX(), rect.GetY(), Blend::Source);
  }

  // Alpha only costs memory if every pixel of every frame is opaque
  const std::size_t pixels = static_cast<std::size_t>(canvasWidth * canvasHeight);
  const bool opaque = std::all_of(result.begin(), result.end(), [pixels](const wxm::ApngFrame &f) {
    const unsigned char *alpha = f.image.GetAlpha();
    return std::all_of(alpha, alpha + pixels, [](unsigned char a) { return a == 255; });
  });
  if (opaque)
    for (auto &frame : result)
      frame.image.ClearAlpha();
  return result;
}

} // namespace

bool wxm::IsApng(wxInputStream &in) {
  std::array<unsigned char, 8> signature{};
  in.Read(signature.data(), signature.size());
  if ((in.LastRead() != signature.size()) || (signature != apngSignature))
    return false;
  std::vector<unsigned char> skip;
  while (true) {
    std::array<unsigned char, 8> header{};
    in.Read(header.data(), header.size());
    if (in.LastRead() != header.size())
      return false;
    const std::string type(reinterpret_cast<const char *>(&header[4]), 4);
    if (type == "acTL")
      return true;
    if ((type == "IDAT") || (type == "IEND"))
      return false;
    // The chunk's data and its CRC
    const std::size_t length = GetU32(header.data()) + std::size_t{4};
    if (length > maxFileBytes)
      return false;
    skip.resize(length);
    in.Read(skip.data(), skip.size());
    if (in.LastRead() != skip.size())
      return false;
  }
}

bool wxm::IsApngFile(const wxString &file) {
  wxLogNull noLog;
  wxFileInputStream in(file);
  return in.IsOk() && IsApng(in);
}

std::vector<wxm::ApngFrame> wxm::ReadApng(wxInputStream &in) {
  std::vector<unsigned char> bytes;
  if (!ReadAll(in, bytes, maxFileBytes))
    return {};
  return ReadApngBytes(bytes);
}

std::vector<wxm::ApngFrame> wxm::ReadApngFile(const wxString &file) {
  wxLogNull noLog;
  wxFileInputStream in(file);
  if (!in.IsOk())
    return {};
  return ReadApng(in);
}

std::vector<wxImage> wxm::EqualDelayFrames(const std::vector<ApngFrame> &frames,
                                           int &delayMs, std::size_t maxFrames) {
  // A delay of 0 means "as fast as possible"; a browser shows such a frame
  // for about 10 ms, too.
  constexpr int minDelay = 10;
  std::vector<wxImage> images;
  delayMs = 100;
  if (frames.empty())
    return images;
  int shortest = std::max(frames.front().delayMs, minDelay);
  long long total = 0;
  for (const auto &frame : frames) {
    shortest = std::min(shortest, std::max(frame.delayMs, minDelay));
    total += std::max(frame.delayMs, minDelay);
  }
  std::vector<std::size_t> repeats;
  repeats.reserve(frames.size());
  std::size_t count = 0;
  for (const auto &frame : frames) {
    const auto n = static_cast<std::size_t>(
      std::max(1L, std::lround(static_cast<double>(std::max(frame.delayMs, minDelay)) / shortest)));
    repeats.push_back(n);
    count += n;
  }
  if (count > maxFrames) {
    // Too many: every frame once, at the average speed
    std::fill(repeats.begin(), repeats.end(), 1);
    count = frames.size();
    shortest = static_cast<int>(total / static_cast<long long>(frames.size()));
  }
  images.reserve(count);
  for (std::size_t i = 0; i < frames.size(); ++i)
    for (std::size_t n = 0; n < repeats[i]; ++n)
      images.push_back(frames[i].image);
  delayMs = shortest;
  return images;
}
