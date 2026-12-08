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
  The checks that keep web pages and other programs away from the MCP server.
*/

#include "McpRequestGuard.h"

#include <algorithm>
#include <array>
#include <cctype>
#include <random>
#include <string_view>

namespace wxm::mcp {
namespace {

std::string Lower(std::string_view s) {
  std::string result(s);
  std::transform(result.begin(), result.end(), result.begin(),
                 [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
  return result;
}

/*! Is this "host[:port]" this machine?

  Exactly localhost, 127.0.0.1 or [::1], optionally followed by a port of
  digits only. Anything else -- another name, a user name, a path -- isn't.
*/
bool IsLoopbackAuthority(std::string_view authority) {
  static constexpr std::array<std::string_view, 3> hosts = {
    "localhost", "127.0.0.1", "[::1]"};
  const std::string lower = Lower(authority);
  for (const std::string_view host : hosts) {
    if (lower.compare(0, host.size(), host) != 0)
      continue;
    const std::string_view rest = std::string_view(lower).substr(host.size());
    if (rest.empty())
      return true;
    if ((rest.size() >= 2) && (rest.size() <= 6) && (rest[0] == ':') &&
        std::all_of(rest.begin() + 1, rest.end(),
                    [](unsigned char c) { return std::isdigit(c) != 0; }))
      return true;
  }
  return false;
}

} // namespace

bool OriginAllowed(const std::string &origin) {
  if (origin.empty())
    return true;
  const std::string lower = Lower(origin);
  for (const std::string_view scheme : {std::string_view("http://"),
                                        std::string_view("https://")})
    if (lower.compare(0, scheme.size(), scheme) == 0)
      return IsLoopbackAuthority(std::string_view(lower).substr(scheme.size()));
  // "null" (a sandboxed page or a local file), another scheme, or garbage
  return false;
}

bool HostAllowed(const std::string &host) {
  if (host.empty())
    return true;
  return IsLoopbackAuthority(host);
}

const std::string &SessionToken() {
  // std::random_device reads the OS's generator (getrandom()/urandom,
  // BCryptGenRandom with MinGW since GCC 9.2 and with MSVC); its output is
  // not run through a predictable engine. A function-local static is
  // initialised exactly once, even with several threads.
  static const std::string token = [] {
    std::random_device device;
    std::uniform_int_distribution<int> nibble(0, 15);
    std::string result;
    for (int i = 0; i < 64; ++i)
      result += "0123456789abcdef"[nibble(device)];
    return result;
  }();
  return token;
}

bool AuthorizationAllowed(const std::string &authorization,
                          const std::string &token) {
  if (token.empty())
    return false;
  constexpr std::string_view scheme = "bearer ";
  std::string_view value(authorization);
  while (!value.empty() && ((value.front() == ' ') || (value.front() == '\t')))
    value.remove_prefix(1);
  if ((value.size() < scheme.size()) ||
      (Lower(value.substr(0, scheme.size())) != scheme))
    return false;
  value.remove_prefix(scheme.size());
  while (!value.empty() && ((value.front() == ' ') || (value.front() == '\t')))
    value.remove_prefix(1);
  while (!value.empty() && ((value.back() == ' ') || (value.back() == '\t')))
    value.remove_suffix(1);
  if (value.size() != token.size())
    return false;
  // Constant time: look at every character whatever the first mismatch.
  unsigned char difference = 0;
  for (std::size_t i = 0; i < token.size(); ++i)
    difference |= static_cast<unsigned char>(value[i] ^ token[i]);
  return difference == 0;
}

std::string ClientConfiguration(int port, const std::string &token) {
  return "{\n"
    "  \"mcpServers\": {\n"
    "    \"wxmaxima\": {\n"
    "      \"type\": \"http\",\n"
    "      \"url\": \"http://127.0.0.1:" + std::to_string(port) + "/mcp\",\n"
    "      \"headers\": {\n"
    "        \"Authorization\": \"Bearer " + token + "\"\n"
    "      }\n"
    "    }\n"
    "  }\n"
    "}\n";
}

} // namespace wxm::mcp
