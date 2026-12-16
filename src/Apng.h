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
  Writes animated PNG (APNG) files: the manual's animated screenshots, and
  animations the user saves (AnimationCell::ToApng()).

  Why APNG rather than GIF: an APNG is an ordinary PNG with three extra
  ancillary chunks (acTL, fcTL, fdAT) that a program not knowing them has to
  skip. So a browser plays the animation, while everything else -- the PDF
  manual's LaTeX, wxHtml, the CSS-size rules made with ImageMagick's
  identify, the *.png globs that install the manual -- sees a plain PNG and
  needs no change at all. GIF would have needed a still-image fallback for
  the PDF and is limited to 256 colours.

  What that "plain PNG" shows is chosen here: the file's default image (its
  IDAT) is a separate still, not the animation's first frame (the APNG
  specification allows that by putting the first fcTL after the IDAT). The
  screenshots use the last frame, which shows the result rather than an
  empty worksheet.

  wxWidgets has no APNG writer, but it doesn't need one: each frame is
  encoded as a normal PNG by wxImage, and its IDAT chunks are copied into
  fdAT chunks. Every frame after the first only covers the rectangle that
  differs from the frame before (drawn over it, dispose_op NONE), which keeps
  a typing animation small.

  The file is 8-bit RGB, or RGBA if any of the images has an alpha channel
  or a mask. Unlike GIF, which knows only 256 colours and pixels that are
  either fully transparent or opaque, nothing is lost that way.
*/
#ifndef WXM_APNG_H
#define WXM_APNG_H

#include <wx/gdicmn.h>
#include <wx/image.h>
#include <wx/stream.h>
#include <cstdint>
#include <vector>

namespace wxm {

//! One frame of an animation
struct ApngFrame {
  //! The picture; every frame of an animation has the same size
  wxImage image;
  //! How long it is shown, in milliseconds
  int delayMs = 100;
};

/*! The smallest rectangle containing every pixel in which two images of the
    same size differ

  Colour and alpha are compared; an image without alpha counts as opaque.

  \return an empty rectangle if they are alike (or differ in size)
*/
wxRect DifferingRect(const wxImage &a, const wxImage &b);

/*! Writes an animated PNG

  \param frames the animation, played in an endless loop. A frame that
         looks like the one before it is merged into it (its time added).
  \param still the image a program without APNG support shows; same size
         as the frames.
  \return false if there are no frames, the sizes differ or writing failed
*/
bool WriteApng(const std::vector<ApngFrame> &frames, const wxImage &still,
               wxOutputStream &out);

//! The CRC-32 a PNG chunk ends with, over its type and data
std::uint32_t PngCrc(const unsigned char *data, std::size_t length,
                     std::uint32_t crc = 0);

} // namespace wxm

#endif // WXM_APNG_H
