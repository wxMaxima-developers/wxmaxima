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
  Reads from a socket without going through wxWidgets: see NativeRecv.h.

  A translation unit of its own, as winsock2.h has to come before windows.h.
*/

#ifdef _WIN32
#include <winsock2.h>
#else
#include <sys/socket.h>
#endif

#include "NativeRecv.h"

long NativeRecv(std::uintptr_t socket, char *buf, std::size_t size) {
#ifdef _WIN32
  const auto handle = static_cast<SOCKET>(socket);
  const auto length = static_cast<int>(size);
#else
  const auto handle = static_cast<int>(socket);
  const auto length = size;
#endif
  return static_cast<long>(recv(handle, buf, length, 0)); // flawfinder: ignore -- own loopback peer, bounded by size
}
