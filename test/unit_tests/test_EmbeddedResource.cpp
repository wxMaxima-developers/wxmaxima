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
  Tests that cmake/WxmEmbed.cmake compiles files into a binary byte for byte.

  The same fixture is embedded twice, once the way this compiler gets by
  default (#embed or .incbin; an array with MSVC) and once as a generated
  array, so every compiler also checks the fallback the others never use.
  CMake hands the fixtures' paths over as WXM_EMBED_FIXTURE_DIR.
*/

#include "EmbeddedData.h"

#include <algorithm>
#include <fstream>
#include <iterator>
#include <string>
#include <vector>

// Not CATCH_CONFIG_MAIN: see test_SyntaxErrorLocation.cpp for why.
#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

WXM_DECLARE_EMBEDDED(test_sample_default);
WXM_DECLARE_EMBEDDED(test_sample_array);
WXM_DECLARE_EMBEDDED(test_empty_default);
WXM_DECLARE_EMBEDDED(test_empty_array);

namespace {
std::vector<unsigned char> ReadFile(const std::string &name) {
  std::ifstream file(std::string(WXM_EMBED_FIXTURE_DIR) + "/" + name, std::ios::binary);
  REQUIRE(file.good());
  return {std::istreambuf_iterator<char>(file), std::istreambuf_iterator<char>()};
}

void CheckEmbedded(wxm::EmbeddedData embedded, const std::vector<unsigned char> &expected) {
  REQUIRE(embedded.data != nullptr);
  // REQUIRE, not CHECK: comparing the contents of differently sized
  // buffers would read past the end of the shorter one.
  REQUIRE(embedded.size == expected.size());
  CHECK(std::equal(expected.begin(), expected.end(), embedded.data,
                   embedded.data + embedded.size));
  // The NUL after the data, which lets text be used as a C string
  CHECK(embedded.data[embedded.size] == 0);
}
} // namespace

SCENARIO("A file is embedded byte for byte") {
  const auto expected = ReadFile("sample.bin");
  REQUIRE(expected.size() > 10);
  GIVEN("the compiler's own way of embedding it") {
    CheckEmbedded(WXM_EMBEDDED(test_sample_default), expected);
  }
  GIVEN("a generated array") {
    CheckEmbedded(WXM_EMBEDDED(test_sample_array), expected);
  }
}

SCENARIO("An empty file can be embedded") {
  GIVEN("the compiler's own way of embedding it") {
    CHECK(WXM_EMBEDDED(test_empty_default).size == 0);
    CHECK(WXM_EMBEDDED(test_empty_default).Empty());
    CHECK(WXM_EMBEDDED(test_empty_default).data[0] == 0);
  }
  GIVEN("a generated array") {
    CHECK(WXM_EMBEDDED(test_empty_array).size == 0);
    CHECK(WXM_EMBEDDED(test_empty_array).data[0] == 0);
  }
}

int main(int argc, char *argv[]) { return Catch::Session().run(argc, argv); }
