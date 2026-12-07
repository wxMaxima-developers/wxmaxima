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
  Access to the files cmake/WxmEmbed.cmake compiles into the binary.

  A file embedded under the name <name> is a byte array the build defines
  with C linkage. Declare it with WXM_DECLARE_EMBEDDED(<name>) at namespace
  scope, in a source file that only the wxmaxima executable compiles (the
  unit tests link a different set of embedded files, or none), and get it
  with WXM_EMBEDDED(<name>).
*/

#ifndef WXM_EMBEDDEDDATA_H
#define WXM_EMBEDDEDDATA_H

#include <cstddef>

namespace wxm {
//! A read-only block of data that is part of the binary
struct EmbeddedData {
  //! The first byte; the data is followed by a NUL that \ref size leaves out
  const unsigned char *data = nullptr;
  //! The number of bytes
  std::size_t size = 0;
  //! True if there is any data
  bool Empty() const { return (data == nullptr) || (size == 0); }
};
} // namespace wxm

//! Declares the symbols cmake/WxmEmbed.cmake defines for an embedded file
#define WXM_DECLARE_EMBEDDED(name)                          \
  extern "C" const unsigned char wxm_embedded_##name[];     \
  extern "C" const std::size_t wxm_embedded_##name##_size

//! The data of a file declared with WXM_DECLARE_EMBEDDED()
#define WXM_EMBEDDED(name)                                  \
  (wxm::EmbeddedData{wxm_embedded_##name, wxm_embedded_##name##_size})

#endif // WXM_EMBEDDEDDATA_H
