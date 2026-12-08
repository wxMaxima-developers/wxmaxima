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
  Which HTTP requests the MCP server answers: the checks that keep web pages
  and other programs away from it.
*/

#ifndef MCPREQUESTGUARD_H
#define MCPREQUESTGUARD_H

#include <string>

namespace wxm::mcp {

/*! Is a request with this Origin header allowed?

  A browser sends Origin with every cross-site request. Only pages served
  from this machine itself (http or https on localhost, 127.0.0.1 or [::1],
  with any port) are allowed; so are clients that send no Origin at all,
  which is what non-browser MCP clients do.

  The host is compared as a whole: "http://localhost.example.com" is a web
  site that can point its name at 127.0.0.1 (DNS rebinding), not localhost.
*/
bool OriginAllowed(const std::string &origin);

/*! Is a request with this Host header allowed?

  DNS rebinding makes a browser send a page's requests to 127.0.0.1 while
  the page still counts as its own site, so its scripts may read the
  answers. The Host header then names the page's site, not localhost, which
  is what this check catches. A missing header (HTTP/1.0 clients) is
  allowed: browsers always send one.
*/
bool HostAllowed(const std::string &host);

/*! The token an MCP client must send, new for every run of wxMaxima.

  Without it any program on this computer -- and, on a computer several
  people use, any of their programs -- could read the worksheet through the
  server. 32 random bytes from the operating system's random number
  generator, as 64 hex digits; made once per process, so every wxMaxima
  window and the configuration dialog show the same one.
*/
const std::string &SessionToken();

/*! Does this Authorization header carry the token?

  Expects "Bearer <token>" (the scheme in any case, as HTTP allows). The
  token is compared in constant time, so the time an answer takes doesn't
  tell how many leading characters of a guess were right.
*/
bool AuthorizationAllowed(const std::string &authorization,
                          const std::string &token);

/*! What to paste into an MCP client's configuration to reach the server.

  A JSON "mcpServers" entry with the URL and the Authorization header, the
  form most MCP clients read.
*/
std::string ClientConfiguration(int port, const std::string &token);

} // namespace wxm::mcp

#endif // MCPREQUESTGUARD_H
