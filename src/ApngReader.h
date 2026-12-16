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
  Reads animated PNG (APNG) files, so that one inserted into a worksheet
  becomes an animation rather than a still image. Apng.h writes them.

  wxWidgets has no APNG decoder, and doesn't need one, for the same reason
  it needs no encoder: every frame of an APNG is an ordinary PNG image
  stream cut into fcTL + fdAT chunks. The reader puts each frame back
  together as a small standalone PNG (the file's IHDR with the frame's size,
  its palette and transparency chunks, the frame's data as IDAT), lets
  wxImage decode that, and then does the part that is APNG proper: drawing
  the frame onto the canvas at its offset (blend_op SOURCE or OVER) and
  clearing or restoring its area afterwards (dispose_op NONE, BACKGROUND or
  PREVIOUS), as the specification
  (https://www.w3.org/TR/png-3/#apng-frame-control) describes.

  The file comes from outside, so its sizes are checked before anything is
  allocated for them: a frame must lie inside the canvas, and the canvas and
  the number of frames are limited (see the constants below).
*/
#ifndef WXM_APNGREADER_H
#define WXM_APNGREADER_H

#include "Apng.h"
#include <wx/stream.h>
#include <wx/string.h>
#include <cstddef>
#include <cstdint>
#include <vector>

namespace wxm {

//! The largest canvas ReadApng() accepts, in pixels
constexpr std::size_t apngMaxCanvasPixels = 8192U * 8192U;
/*! The widest and tallest canvas ReadApng() accepts, in pixels

  libpng itself refuses an image wider or taller than a million pixels, so
  without a limit like this a file could make frames that can't be saved
  again (found by fuzz_apng: a 16 x 1048588 canvas).
*/
constexpr std::uint32_t apngMaxSide = 16384;
//! The most frames ReadApng() accepts
constexpr std::size_t apngMaxFrames = 2000;
/*! The most pixels all decoded frames together may have

  Every frame is kept as large as the canvas, so this is what limits the
  memory: about 1 GB.
*/
constexpr std::uint64_t apngMaxTotalPixels = 256U * 1024U * 1024U;

/*! Whether data looks like an animated PNG: a PNG signature, and an acTL
    chunk before the image data

  A cheap test that reads only the chunk headers; ReadApng() can still fail.
*/
bool IsApng(wxInputStream &in);
//! IsApng() for a file
bool IsApngFile(const wxString &file);

/*! Reads the frames of an animated PNG

  \return the composited frames, each as large as the whole animation and
          with an alpha channel only if some pixel isn't opaque; empty if
          this isn't an APNG, or a broken or unreasonably large one. The
          file's default image is part of the animation only if the APNG
          says so.
*/
std::vector<ApngFrame> ReadApng(wxInputStream &in);
//! ReadApng() for a file
std::vector<ApngFrame> ReadApngFile(const wxString &file);

/*! Frames that each show for the same time, as an AnimationCell plays them

  An APNG gives every frame a delay of its own, and Apng.h's writer merges
  frames that look alike into one with a longer delay. An AnimationCell has
  one frame rate. So every frame is repeated as often as its delay is a
  multiple of the shortest delay (rounded), which keeps the timing --
  unless that would make more than maxFrames frames, in which case each
  frame is shown once.

  \param delayMs receives the time each of the returned frames shows
*/
std::vector<wxImage> EqualDelayFrames(const std::vector<ApngFrame> &frames,
                                      int &delayMs,
                                      std::size_t maxFrames = apngMaxFrames);

} // namespace wxm

#endif // WXM_APNGREADER_H
