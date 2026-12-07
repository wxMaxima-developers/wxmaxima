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
  Tests EmbeddedArchive and EmbeddedTranslationsLoader, which give wxMaxima
  the translation catalogues that are compiled into its binary.

  Most scenarios use an archive made here, in memory, from catalogues made
  here, too; so they run whether or not this build embeds the translations.
  A build that does (WXM_EMBED_TRANSLATIONS) also links the real archive into
  this test, and then every catalogue in it is checked.
*/

#include "EmbeddedTranslations.h"

#include <wx/init.h>
#include <wx/mstream.h>
#include <wx/zipstrm.h>

#include <cstdint>
#include <string>
#include <utility>
#include <vector>

// Not CATCH_CONFIG_MAIN: see test_SyntaxErrorLocation.cpp for why.
#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

#ifdef WXM_TEST_REAL_TRANSLATIONS
WXM_DECLARE_EMBEDDED(test_translations);
#endif

namespace {
using Bytes = std::vector<unsigned char>;

void AppendU32(std::string &out, std::uint32_t value) {
  for (int i = 0; i < 4; ++i)
    out += static_cast<char>((value >> (8 * i)) & 0xff);
}

/*! A GNU .mo file holding the given translations (msgid -> msgstr)

  The entries must be sorted by msgid, as msgfmt writes them; the header
  entry (msgid "") that says the catalogue is UTF-8 is added here.
*/
std::string MakeMo(std::vector<std::pair<std::string, std::string>> entries) {
  entries.insert(entries.begin(),
                 {"", "Content-Type: text/plain; charset=UTF-8\n"});
  const auto count = static_cast<std::uint32_t>(entries.size());
  const std::uint32_t originals = 28;
  const std::uint32_t translations = originals + 8 * count;
  std::uint32_t offset = translations + 8 * count;
  std::string tables, strings;
  for (const auto &[original, translation] : entries) {
    (void)translation;
    AppendU32(tables, static_cast<std::uint32_t>(original.size()));
    AppendU32(tables, offset + static_cast<std::uint32_t>(strings.size()));
    strings += original + '\0';
  }
  for (const auto &[original, translation] : entries) {
    (void)original;
    AppendU32(tables, static_cast<std::uint32_t>(translation.size()));
    AppendU32(tables, offset + static_cast<std::uint32_t>(strings.size()));
    strings += translation + '\0';
  }
  std::string mo;
  AppendU32(mo, 0x950412de); // magic number
  AppendU32(mo, 0);          // revision
  AppendU32(mo, count);
  AppendU32(mo, originals);
  AppendU32(mo, translations);
  AppendU32(mo, 0); // no hash table
  AppendU32(mo, 0);
  return mo + tables + strings;
}

//! A zip archive with the given files, as cmake -E tar would write it
Bytes MakeZip(const std::vector<std::pair<wxString, std::string>> &files) {
  wxMemoryOutputStream memory;
  {
    wxZipOutputStream zip(memory);
    for (const auto &[name, contents] : files) {
      zip.PutNextEntry(name);
      zip.Write(contents.data(), contents.size());
    }
    zip.Close();
  }
  Bytes bytes(memory.GetSize());
  memory.CopyTo(bytes.data(), bytes.size());
  return bytes;
}

wxm::EmbeddedData DataOf(const Bytes &bytes) { return {bytes.data(), bytes.size()}; }

//! An archive with a German and a Brazilian catalogue and a damaged one
Bytes SampleArchive() {
  return MakeZip({{wxS("de.mo"), MakeMo({{"Hello", "Hallo"}, {"World", "Welt"}})},
                  {wxS("pt_BR.mo"), MakeMo({{"Hello", "Olá"}})},
                  {wxS("xx.mo"), "This is no catalogue at all"},
                  {wxS("README"), "Not a catalogue, and not named like one"}});
}
} // namespace

SCENARIO("An embedded zip archive is read in place") {
  const Bytes archive = SampleArchive();
  const wxm::EmbeddedArchive embedded(DataOf(archive));
  THEN("it lists its files") {
    const auto names = embedded.Names();
    REQUIRE(names.size() == 4);
    CHECK(names[0] == wxS("de.mo"));
    CHECK(names[3] == wxS("README"));
  }
  THEN("a file can be read back") {
    wxMemoryBuffer contents;
    REQUIRE(embedded.Read(wxS("README"), contents));
    CHECK(std::string(static_cast<const char *>(contents.GetData()), contents.GetDataLen()) ==
          "Not a catalogue, and not named like one");
  }
  THEN("a file it doesn't have can't") {
    wxMemoryBuffer contents;
    CHECK_FALSE(embedded.Read(wxS("fr.mo"), contents));
  }
  GIVEN("data that is no zip archive") {
    const Bytes garbage(1000, 0x42);
    const wxm::EmbeddedArchive broken(DataOf(garbage));
    THEN("it has no files, and nothing can be read from it") {
      wxMemoryBuffer contents;
      CHECK(broken.Names().empty());
      CHECK_FALSE(broken.Read(wxS("de.mo"), contents));
    }
  }
  GIVEN("a build without the data") {
    const wxm::EmbeddedArchive none(wxm::EmbeddedData{});
    THEN("there is nothing in it") {
      wxMemoryBuffer contents;
      CHECK(none.Empty());
      CHECK(none.Names().empty());
      CHECK_FALSE(none.Read(wxS("de.mo"), contents));
    }
  }
}

SCENARIO("A locale name becomes the name of a catalogue") {
  CHECK(EmbeddedTranslationsLoader::CatalogueName(wxS("de")) == wxS("de"));
  CHECK(EmbeddedTranslationsLoader::CatalogueName(wxS("de_DE.UTF-8")) == wxS("de_DE"));
  CHECK(EmbeddedTranslationsLoader::CatalogueName(wxS("sr_RS@latin")) == wxS("sr_RS"));
  THEN("nothing that could name another file is accepted") {
    CHECK(EmbeddedTranslationsLoader::CatalogueName(wxS("../de")).IsEmpty());
    CHECK(EmbeddedTranslationsLoader::CatalogueName(wxS("de/x")).IsEmpty());
  }
}

SCENARIO("wxMaxima's texts are translated from the embedded catalogues") {
  const Bytes archive = SampleArchive();
  GIVEN("translations that use the embedded archive") {
    wxTranslations translations;
    auto *const loader = new EmbeddedTranslationsLoader(DataOf(archive));
    translations.SetLoader(loader);
    THEN("it says which languages it has, for wxMaxima's catalogue only") {
      const wxArrayString languages = translations.GetAvailableTranslations(wxS("wxMaxima"));
      CHECK(languages.Index(wxS("de")) != wxNOT_FOUND);
      CHECK(languages.Index(wxS("pt_BR")) != wxNOT_FOUND);
      CHECK(languages.Index(wxS("README")) == wxNOT_FOUND);
      CHECK(translations.GetAvailableTranslations(wxS("wxstd")).Index(wxS("pt_BR")) ==
            wxNOT_FOUND);
    }
    WHEN("German as spoken in Germany is asked for") {
      translations.SetLanguage(wxS("de_DE"));
      REQUIRE(translations.AddCatalog(wxS("wxMaxima")));
      THEN("the German catalogue is used") {
        const wxString *hello = translations.GetTranslatedString(wxS("Hello"), wxS("wxMaxima"));
        REQUIRE(hello != nullptr);
        CHECK(*hello == wxS("Hallo"));
        CHECK(loader->LoadedEmbedded().Index(wxS("de")) != wxNOT_FOUND);
      }
    }
    WHEN("Brazilian Portuguese is asked for") {
      translations.SetLanguage(wxS("pt_BR"));
      REQUIRE(translations.AddCatalog(wxS("wxMaxima")));
      THEN("its non-ASCII text arrives intact") {
        const wxString *hello = translations.GetTranslatedString(wxS("Hello"), wxS("wxMaxima"));
        REQUIRE(hello != nullptr);
        CHECK(*hello == wxString::FromUTF8("Olá"));
      }
    }
  }
  GIVEN("a damaged catalogue") {
    EmbeddedTranslationsLoader loader(DataOf(archive));
    THEN("it is not used, and nothing breaks") {
      CHECK(loader.LoadCatalog(wxS("wxMaxima"), wxS("xx")) == nullptr);
      CHECK(loader.LoadedEmbedded().IsEmpty());
    }
  }
  GIVEN("another catalogue than wxMaxima's") {
    EmbeddedTranslationsLoader loader(DataOf(archive));
    THEN("the embedded archive isn't asked") {
      CHECK(loader.LoadCatalog(wxS("wxstd"), wxS("de")) == nullptr);
      CHECK(loader.LoadedEmbedded().IsEmpty());
    }
  }
}

#ifdef WXM_TEST_REAL_TRANSLATIONS
SCENARIO("Every catalogue compiled into wxMaxima can be loaded") {
  EmbeddedTranslationsLoader loader(WXM_EMBEDDED(test_translations));
  const wxArrayString languages = loader.EmbeddedLanguages();
  // As many as there are .po files, which is about 50
  REQUIRE(languages.size() > 20);
  for (const auto &language : languages) {
    INFO("Language: " << language.utf8_string());
    wxMsgCatalog *const catalogue = loader.LoadCatalog(wxS("wxMaxima"), language);
    CHECK(catalogue != nullptr);
    // Owned by nobody here: wxWidgets 3.2 can't delete a wxMsgCatalog
    // outside its own library (see EmbeddedTranslations.cpp).
  }
  THEN("German says \"Datei\" for \"File\"") {
    wxTranslations translations;
    translations.SetLoader(new EmbeddedTranslationsLoader(WXM_EMBEDDED(test_translations)));
    translations.SetLanguage(wxS("de"));
    REQUIRE(translations.AddCatalog(wxS("wxMaxima")));
    const wxString *file = translations.GetTranslatedString(wxS("&File"), wxS("wxMaxima"));
    REQUIRE(file != nullptr);
    CHECK(*file == wxS("&Datei"));
  }
}
#endif

int main(int argc, char *argv[]) {
  wxInitializer init;
  return Catch::Session().run(argc, argv);
}
