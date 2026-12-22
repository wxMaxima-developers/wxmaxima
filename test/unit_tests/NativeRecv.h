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

#ifndef NATIVERECV_H
#define NATIVERECV_H

#include <cstddef>
#include <cstdint>

/*! recv() on the handle wxSocketBase::GetSocket() returns.

  On MS Windows wxSocketBase::Read() returns nothing any more once the news
  that the peer has closed the connection arrived, even if data the peer sent
  before that is still waiting. recv() still delivers that data.

  \return The number of bytes read, 0 if the peer has closed the connection and
  everything it sent was read, or a negative number on an error, which includes
  that nothing has arrived yet.
*/
long NativeRecv(std::uintptr_t socket, char *buf, std::size_t size);

#endif // NATIVERECV_H
