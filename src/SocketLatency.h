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
  Settings that keep wxMaxima's connection to Maxima from waiting for TCP
  timers.

  wxMaxima and Maxima talk over a loopback TCP connection, one statement at a
  time: wxMaxima sends a statement, waits for Maxima's prompt, then sends the
  next one. TCP's defaults are made for bulk transfer across a network, and
  two of them stall exactly this pattern (GH #2828):

  - Nagle's algorithm holds back a small write as long as an earlier one
    hasn't been acknowledged yet. wxMaxima sends a command in more than one
    write; Maxima prints its output and its prompt in several.
  - Delayed acknowledgement makes the receiver wait (40 ms on Linux, up to
    200 ms on MS Windows) before it acknowledges data, hoping to piggyback the
    acknowledgement on an answer.

  Together, every statement's round trip waited for the delayed-ACK timer once:
  Maxima's prompt sat in Maxima's socket until wxMaxima's operating system got
  round to acknowledging the output before it. We can't switch off Nagle on
  Maxima's side of the connection (that would need code for every Lisp Maxima
  runs on), so we acknowledge promptly on ours, and switch off Nagle for what
  we send.

  This file only includes operating-system headers and is compiled without the
  precompiled header: on MS Windows the functions it needs are declared in
  winsock2.h, which can't be included after windows.h, which wxWidgets'
  headers include.
*/
#ifndef SOCKETLATENCY_H
#define SOCKETLATENCY_H

#include <cstdint>

namespace wxm {
//! A socket, as the operating system knows it (wxSocketBase::GetSocket()).
using NativeSocket = std::intptr_t;

/*! Configures a freshly connected socket for low latency: no Nagle algorithm
    and, where the operating system has a lasting setting for it (MS Windows),
    no delayed acknowledgements.

    \return false if the operating system refused any of it. The connection
    then still works, just with the delays described above.
 */
bool ReduceSocketLatency(NativeSocket socket);

/*! Asks for the data that arrives next to be acknowledged at once.

    Linux has no lasting setting for that: TCP_QUICKACK falls back to delayed
    acknowledgements by itself, so this has to be repeated before every wait
    for data. Does nothing where ReduceSocketLatency() already covered it.

    \return false if the operating system refused the setting. That doesn't
    change on the next try (the socket doesn't support it), so a caller can
    stop asking; the connection still works, with delayed acknowledgements.
 */
bool AcknowledgePromptly(NativeSocket socket);
} // namespace wxm

#endif // SOCKETLATENCY_H
