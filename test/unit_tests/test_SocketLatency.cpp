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
  Tests wxm::ReduceSocketLatency() and wxm::AcknowledgePromptly() (GH #2828).

  A loopback connection plays wxMaxima's side and Maxima's: "Maxima" answers
  every request in two small writes, as the real one prints its output and its
  prompt, with Nagle's algorithm left on, as it is in every Lisp. Unless our
  side acknowledges the first write at once, the second one waits for our
  delayed-ACK timer.

  Only operating-system headers before Catch, and this file is kept out of
  unity batches: see SocketLatency.h for why winsock2.h must come first.
*/

#ifdef _WIN32
#include <winsock2.h>
#include <ws2tcpip.h>
#else
#include <arpa/inet.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <sys/socket.h>
#include <unistd.h>
#endif

#include "SocketLatency.h"
#include <algorithm>
#include <array>
#include <chrono>
#include <string>
#include <thread>
#include <vector>

// Not CATCH_CONFIG_MAIN: see test_SyntaxErrorLocation.cpp for why.
#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
#ifdef _WIN32
using Sock = SOCKET;
void CloseSock(Sock s) { closesocket(s); }
#else
using Sock = int;
void CloseSock(Sock s) { close(s); }
#endif

//! A connected loopback TCP pair: first is "wxMaxima", second "Maxima".
std::pair<Sock, Sock> ConnectedPair() {
  Sock listener = socket(AF_INET, SOCK_STREAM, 0);
  sockaddr_in addr{};
  addr.sin_family = AF_INET;
  addr.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
  addr.sin_port = 0;
  REQUIRE(bind(listener, reinterpret_cast<sockaddr *>(&addr), sizeof(addr)) == 0);
  REQUIRE(listen(listener, 1) == 0);
  socklen_t len = sizeof(addr);
  REQUIRE(getsockname(listener, reinterpret_cast<sockaddr *>(&addr), &len) == 0);
  Sock client = socket(AF_INET, SOCK_STREAM, 0);
  REQUIRE(connect(client, reinterpret_cast<sockaddr *>(&addr), sizeof(addr)) == 0);
  Sock server = accept(listener, nullptr, nullptr);
  CloseSock(listener);
  return {server, client};
}

bool SendAll(Sock s, const std::string &data) {
  return send(s, data.data(), static_cast<int>(data.size()), 0) ==
         static_cast<int>(data.size());
}

/*! The test's only recv(): at most \p size bytes into \p buf.

  Flawfinder flags every recv() as input from outside the program; here the
  peer is the loopback socket this test connected to itself, and the length
  is always the buffer's own size, so there is nothing to validate.
 */
long ReceiveSome(Sock s, char *buf, std::size_t size) {
  return static_cast<long>(recv(s, buf, static_cast<int>(size), 0)); // flawfinder: ignore -- own loopback peer, bounded by size
}

//! Reads until \p count bytes arrived; false if the connection ended first.
bool ReceiveBytes(Sock s, std::size_t count, bool promptAcks) {
  std::array<char, 64> buf{};
  while (count > 0) {
    if (promptAcks && !wxm::AcknowledgePromptly(static_cast<wxm::NativeSocket>(s)))
      return false;
    const auto got = ReceiveSome(s, buf.data(), std::min(count, buf.size()));
    if (got <= 0)
      return false;
    count -= static_cast<std::size_t>(got);
  }
  return true;
}

/*! The median time, in ms, from sending a request until both parts of
    "Maxima's" two-write answer have arrived.
 */
double MedianRoundTripMs(bool withFix) {
  auto [ours, maxima] = ConnectedPair();
  if (withFix)
    REQUIRE(wxm::ReduceSocketLatency(static_cast<wxm::NativeSocket>(ours)));
  constexpr int rounds = 30;
  std::thread peer([maxima = maxima] {
    for (int i = 0; i < rounds; ++i) {
      char request;
      if (ReceiveSome(maxima, &request, 1) != 1)
        return;
      // Output, then prompt: two writes, as Maxima does it.
      SendAll(maxima, "<mth>x</mth>");
      SendAll(maxima, "<PROMPT>");
    }
  });
  std::vector<double> times;
  for (int i = 0; i < rounds; ++i) {
    const auto start = std::chrono::steady_clock::now();
    REQUIRE(SendAll(ours, "x"));
    REQUIRE(ReceiveBytes(ours, 12 + 8, withFix));
    times.push_back(std::chrono::duration<double, std::milli>(
                      std::chrono::steady_clock::now() - start).count());
  }
  peer.join();
  CloseSock(ours);
  CloseSock(maxima);
  std::sort(times.begin(), times.end());
  return times[times.size() / 2];
}
} // namespace

SCENARIO("ReduceSocketLatency switches off Nagle's algorithm") {
  auto [ours, peer] = ConnectedPair();
  REQUIRE(wxm::ReduceSocketLatency(static_cast<wxm::NativeSocket>(ours)));
  int noDelay = 0;
  socklen_t len = sizeof(noDelay);
  REQUIRE(getsockopt(ours, IPPROTO_TCP, TCP_NODELAY,
                     reinterpret_cast<char *>(&noDelay), &len) == 0);
  CHECK(noDelay != 0);
  CloseSock(ours);
  CloseSock(peer);
}

// Only where we know the fix works: Linux's delayed ACK is 40 ms, and
// TCP_QUICKACK avoids it. MS Windows gets SIO_TCP_SET_ACK_FREQUENCY instead,
// unmeasured so far; macOS has no per-socket setting at all.
#ifdef TCP_QUICKACK
SCENARIO("A two-part answer arrives without waiting for a TCP timer") {
  const double fixed = MedianRoundTripMs(true);
  INFO("median round trip with the fix: " << fixed << " ms, without: "
       << MedianRoundTripMs(false) << " ms");
  // Well below the 40 ms delayed-ACK timer, yet loose enough for a busy
  // CI machine: unloaded, this takes ~0.1 ms.
  CHECK(fixed < 20.0);
}
#endif

int main(int argc, char *argv[]) {
#ifdef _WIN32
  WSADATA wsaData;
  WSAStartup(MAKEWORD(2, 2), &wsaData);
#endif
  const int result = Catch::Session().run(argc, argv);
#ifdef _WIN32
  WSACleanup();
#endif
  return result;
}
