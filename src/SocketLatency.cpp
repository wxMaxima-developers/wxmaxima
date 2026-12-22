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
  The operating-system specific half of SocketLatency.h. Deliberately includes
  no wxWidgets header: see SocketLatency.h.
*/

#ifdef _WIN32
#include <winsock2.h>
#include <ws2tcpip.h>
#include <mstcpip.h>
#else
#include <sys/socket.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#endif

#include "SocketLatency.h"

namespace wxm {

bool ReduceSocketLatency(NativeSocket socket) {
  bool ok = true;
#ifdef _WIN32
  const auto sock = static_cast<SOCKET>(socket);
  BOOL noDelay = TRUE;
  ok = setsockopt(sock, IPPROTO_TCP, TCP_NODELAY,
                  reinterpret_cast<const char *>(&noDelay),
                  sizeof(noDelay)) == 0;
#ifdef SIO_TCP_SET_ACK_FREQUENCY
  // Acknowledge every segment at once instead of waiting for a second one or
  // for the delayed-ACK timer (200 ms by default). Windows 8 and newer.
  DWORD ackFrequency = 1;
  DWORD bytesReturned = 0;
  if (WSAIoctl(sock, SIO_TCP_SET_ACK_FREQUENCY, &ackFrequency,
               sizeof(ackFrequency), nullptr, 0, &bytesReturned, nullptr,
               nullptr) != 0)
    ok = false;
#endif
#else
  const int fd = static_cast<int>(socket);
#ifdef TCP_NODELAY
  int noDelay = 1;
  ok = setsockopt(fd, IPPROTO_TCP, TCP_NODELAY, &noDelay, sizeof(noDelay)) == 0;
#endif
#endif
  return ok;
}

bool AcknowledgePromptly([[maybe_unused]] NativeSocket socket) {
#if !defined(_WIN32) && defined(TCP_QUICKACK)
  int quickAck = 1;
  return setsockopt(static_cast<int>(socket), IPPROTO_TCP, TCP_QUICKACK,
                    &quickAck, sizeof(quickAck)) == 0;
#else
  return true;
#endif
}

} // namespace wxm
