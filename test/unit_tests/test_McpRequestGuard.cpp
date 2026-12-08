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
  Tests for the MCP server's Origin and Host checks, which keep web pages
  away from the worksheet. Plain C++, so tested directly.
*/

#include "mcp/McpRequestGuard.h"

// Not CATCH_CONFIG_MAIN: see test_SyntaxErrorLocation.cpp for why.
#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

using wxm::mcp::AuthorizationAllowed;
using wxm::mcp::ClientConfiguration;
using wxm::mcp::HostAllowed;
using wxm::mcp::OriginAllowed;
using wxm::mcp::SessionToken;

SCENARIO("Pages from this machine and non-browser clients may talk to the MCP server") {
  CHECK(OriginAllowed(""));
  CHECK(OriginAllowed("http://localhost"));
  CHECK(OriginAllowed("http://localhost:6274"));
  CHECK(OriginAllowed("https://127.0.0.1:8080"));
  CHECK(OriginAllowed("http://[::1]:3000"));
  CHECK(OriginAllowed("HTTP://LocalHost:6274"));

  CHECK(HostAllowed(""));
  CHECK(HostAllowed("localhost:2345"));
  CHECK(HostAllowed("127.0.0.1:2345"));
  CHECK(HostAllowed("127.0.0.1"));
  CHECK(HostAllowed("[::1]:2345"));
}

SCENARIO("Web sites may not, even when they look local") {
  // These all passed the old prefix check: a site called localhost.<something>
  // can resolve to 127.0.0.1 (DNS rebinding) and then read the answers.
  CHECK_FALSE(OriginAllowed("http://localhost.attacker.example"));
  CHECK_FALSE(OriginAllowed("http://127.0.0.1.attacker.example:2345"));
  CHECK_FALSE(OriginAllowed("http://localhost:2345.attacker.example"));
  CHECK_FALSE(OriginAllowed("http://localhost@attacker.example"));
  CHECK_FALSE(OriginAllowed("http://localhostattacker.example"));
  // Ordinary sites, and pages without a site of their own
  CHECK_FALSE(OriginAllowed("https://attacker.example"));
  CHECK_FALSE(OriginAllowed("null"));
  CHECK_FALSE(OriginAllowed("file://"));
  CHECK_FALSE(OriginAllowed("http://localhost:"));
  CHECK_FALSE(OriginAllowed("http://localhost:1234567"));

  CHECK_FALSE(HostAllowed("attacker.example:2345"));
  CHECK_FALSE(HostAllowed("localhost.attacker.example:2345"));
  CHECK_FALSE(HostAllowed("127.0.0.1.nip.io:2345"));
  CHECK_FALSE(HostAllowed("localhost:2345/x"));
}

SCENARIO("The session token is long, random-looking and stays the same during a run") {
  const std::string &token = SessionToken();
  CHECK(token.size() == 64);
  CHECK(token.find_first_not_of("0123456789abcdef") == std::string::npos);
  CHECK(&SessionToken() == &token);
  // 64 hex digits from a real generator: not all the same digit
  CHECK(token.find_first_not_of(token[0]) != std::string::npos);
}

SCENARIO("Only a request carrying the token is let in") {
  const std::string token = "0123456789abcdef0123456789abcdef"
                            "0123456789abcdef0123456789abcdef";
  CHECK(AuthorizationAllowed("Bearer " + token, token));
  CHECK(AuthorizationAllowed("bearer " + token, token));
  CHECK(AuthorizationAllowed("  Bearer   " + token + " ", token));

  CHECK_FALSE(AuthorizationAllowed("", token));
  CHECK_FALSE(AuthorizationAllowed(token, token));
  CHECK_FALSE(AuthorizationAllowed("Basic " + token, token));
  CHECK_FALSE(AuthorizationAllowed("Bearer", token));
  CHECK_FALSE(AuthorizationAllowed("Bearer " + token.substr(1), token));
  CHECK_FALSE(AuthorizationAllowed("Bearer " + token + "0", token));
  std::string wrongLast = token;
  wrongLast.back() = 'x';
  CHECK_FALSE(AuthorizationAllowed("Bearer " + wrongLast, token));
  // An empty token never matches, not even an empty one
  CHECK_FALSE(AuthorizationAllowed("Bearer ", ""));
}

SCENARIO("The client configuration names the port and the token") {
  const std::string config = ClientConfiguration(8765, "abc123");
  CHECK(config.find("\"url\": \"http://127.0.0.1:8765/mcp\"") != std::string::npos);
  CHECK(config.find("\"Authorization\": \"Bearer abc123\"") != std::string::npos);
}
int main(int argc, char *argv[]) { return Catch::Session().run(argc, argv); }
