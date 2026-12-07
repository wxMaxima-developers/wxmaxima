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
  The checks that keep web pages away from the MCP server.
*/

#include "McpRequestGuard.h"

#include <algorithm>
#include <array>
#include <cctype>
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

} // namespace wxm::mcp
