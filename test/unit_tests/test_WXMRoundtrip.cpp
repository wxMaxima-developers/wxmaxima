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
  Regression tests for images surviving the .wxm serialization round-trip.

  Copying cells to the clipboard is essentially the same code path as saving a
  .wxm worksheet (Format::TreeToWXM), so these tests guard both. The concrete bug
  that motivated them: ImgCell::GetCompressedImage() read the raw compressed
  buffer without waiting for a still-running background image load, so copying a
  freshly drag-dropped image serialized it as zero bytes -> a "cannot render the
  image / zero length" cell after paste. Here we build image cells in several
  formats, serialize them to .wxm and parse them back, and check the image data
  survives (byte-for-byte -- .wxm stores the compressed bytes verbatim as
  base64). A file-loaded image additionally exercises the background-load path
  that GetCompressedImage() must wait for.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/filename.h>
#include <wx/file.h>
#include <wx/frame.h>
#include <wx/image.h>
#include <wx/log.h>
#include <wx/mstream.h>
#include <wx/tokenzr.h>

#include "Configuration.h"
#include "WXMformat.h"
#include "worksheet/Worksheet.h"
#include "cells/CellList.h"
#include "cells/EditorCell.h"
#include "cells/GroupCell.h"
#include "cells/ImgCell.h"
#include "cells/AnimationCell.h"

#include <cstdlib>
#ifndef _WIN32
#include <unistd.h>
#endif

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;
Worksheet *g_ws = nullptr;
wxFrame *g_frame = nullptr;
} // namespace

// Builds a small image and encodes it to the given format's bytes.
static wxMemoryBuffer EncodeImage(wxBitmapType type) {
  wxImage img(12, 8);
  unsigned char *data = img.GetData();
  for (int i = 0; i < 12 * 8 * 3; ++i)
    data[i] = static_cast<unsigned char>((i * 37 + 11) & 0xff);
  wxMemoryOutputStream stream;
  REQUIRE(img.SaveFile(stream, type));
  wxMemoryBuffer buf;
  buf.AppendData(stream.GetOutputStreamBuffer()->GetBufferStart(),
                 stream.GetOutputStreamBuffer()->GetBufferSize());
  return buf;
}

// Serializes a one-image worksheet to .wxm and parses it back, returning the
// compressed bytes of the image in the reloaded worksheet.
static wxMemoryBuffer RoundTrip(std::unique_ptr<ImgCell> &&imgCell) {
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_IMAGE);
  group->SetOutput(std::move(imgCell));

  const wxString wxm = Format::TreeToWXM(group.get());

  std::vector<wxString> lines;
  wxStringTokenizer tokenizer(wxm, wxS("\n"), wxTOKEN_RET_EMPTY);
  while (tokenizer.HasMoreTokens())
    lines.push_back(tokenizer.GetNextToken());

  auto reloaded = Format::TreeFromWXM(lines, g_cfg);
  REQUIRE(reloaded != nullptr);
  REQUIRE(reloaded->GetGroupType() == GC_TYPE_IMAGE);
  auto *img = dynamic_cast<ImgCell *>(reloaded->GetLabel());
  REQUIRE(img != nullptr);
  return img->GetCompressedImage();
}

static bool SameBytes(const wxMemoryBuffer &a, const wxMemoryBuffer &b) {
  return (a.GetDataLen() == b.GetDataLen()) &&
         (memcmp(a.GetData(), b.GetData(), a.GetDataLen()) == 0);
}

SCENARIO("Raster images survive the .wxm round-trip byte-for-byte") {
  struct Fmt { wxBitmapType type; const wxStringCharType *ext; };
  const Fmt formats[] = {
    {wxBITMAP_TYPE_PNG, wxS("png")},
    {wxBITMAP_TYPE_JPEG, wxS("jpg")},
    {wxBITMAP_TYPE_BMP, wxS("bmp")},
  };

  for (const auto &fmt : formats) {
    const wxMemoryBuffer original = EncodeImage(fmt.type);
    REQUIRE(original.GetDataLen() > 0);

    THEN(wxString::Format(wxS("a %s image is retained"), fmt.ext).ToStdString()) {
      const wxMemoryBuffer reloaded = RoundTrip(
        std::make_unique<ImgCell>(nullptr, g_cfg, original, wxString(fmt.ext)));
      REQUIRE(reloaded.GetDataLen() > 0);      // not the "zero length" bug
      REQUIRE(SameBytes(reloaded, original));  // .wxm stores the bytes verbatim
    }
  }
}

SCENARIO("An image loaded from a file (background task) survives the .wxm round-trip") {
  // Exercises the path where the bug lived: ImgCell::GetCompressedImage() must
  // wait for the background image load before serializing, otherwise the copy
  // captures zero bytes.
  const wxMemoryBuffer png = EncodeImage(wxBITMAP_TYPE_PNG);
  const wxString file = wxFileName::CreateTempFileName(wxS("wxmimgtest")) + wxS(".png");
  {
    wxFile out(file, wxFile::write);
    REQUIRE(out.IsOpened());
    out.Write(png.GetData(), png.GetDataLen());
  }

  GIVEN("an image cell loaded from that file") {
    auto imgCell = std::make_unique<ImgCell>(nullptr, g_cfg, file, AttachmentSource(),
                                             /*remove=*/false);
    THEN("its bytes still make it into the reloaded worksheet") {
      const wxMemoryBuffer reloaded = RoundTrip(std::move(imgCell));
      REQUIRE(reloaded.GetDataLen() > 0);
    }
  }
  wxRemoveFile(file);
}

SCENARIO("Cells following an image are not lost by the .wxm round-trip") {
  // Regression guard for the truncation bug: the image WXM block lacked a
  // trailing newline, and the clipboard copy (Worksheet::CopyCells) concatenates
  // each cell's WXM with no separator -- so the next cell's start marker fused
  // onto the image's end marker and got swallowed on paste. We serialize an
  // image cell followed by a code cell the same way and check both come back.
  const wxMemoryBuffer png = EncodeImage(wxBITMAP_TYPE_PNG);
  auto imgGroup = std::make_unique<GroupCell>(g_cfg, GC_TYPE_IMAGE);
  imgGroup->SetOutput(std::make_unique<ImgCell>(nullptr, g_cfg, png, wxS("png")));
  auto codeGroup = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("2+2;"));

  wxString wxm; // exactly how CopyCells joins cells: concatenation, no separator
  wxm += Format::TreeToWXM(imgGroup.get());
  wxm += Format::TreeToWXM(codeGroup.get());

  std::vector<wxString> lines;
  wxStringTokenizer tok(wxm, wxS("\n"), wxTOKEN_RET_EMPTY);
  while (tok.HasMoreTokens())
    lines.push_back(tok.GetNextToken());

  auto reloaded = Format::TreeFromWXM(lines, g_cfg);
  REQUIRE(reloaded != nullptr);

  THEN("both the image and the cell after it survive") {
    int count = 0;
    bool sawImage = false, sawCode = false;
    for (auto &g : OnList(reloaded.get())) {
      ++count;
      if (g.GetGroupType() == GC_TYPE_IMAGE)
        sawImage = true;
      if (g.GetGroupType() == GC_TYPE_CODE)
        sawCode = true;
    }
    REQUIRE(count == 2); // the code cell must not be swallowed by the image
    REQUIRE(sawImage);
    REQUIRE(sawCode);
  }
}

// Serializes a list of cells exactly as Worksheet::CopyCells does -- concatenate
// each cell's WXM with no separator -- and parses them back.
static std::unique_ptr<GroupCell> SerializeAndReload(
  const std::vector<GroupCell *> &cells) {
  wxString wxm;
  for (GroupCell *c : cells)
    wxm += Format::TreeToWXM(c);

  std::vector<wxString> lines;
  wxStringTokenizer tok(wxm, wxS("\n"), wxTOKEN_RET_EMPTY);
  while (tok.HasMoreTokens())
    lines.push_back(tok.GetNextToken());
  return Format::TreeFromWXM(lines, g_cfg);
}

SCENARIO("Every text cell type survives the .wxm round-trip with its content and order") {
  struct Spec { GroupType type; const wxStringCharType *text; };
  const Spec specs[] = {
    {GC_TYPE_TITLE, wxS("The document title")},
    {GC_TYPE_SECTION, wxS("A section heading")},
    {GC_TYPE_SUBSECTION, wxS("A subsection heading")},
    {GC_TYPE_SUBSUBSECTION, wxS("A subsubsection heading")},
    {GC_TYPE_HEADING5, wxS("A level five heading")},
    {GC_TYPE_HEADING6, wxS("A level six heading")},
    {GC_TYPE_TEXT, wxS("A text/comment paragraph")},
    {GC_TYPE_CODE, wxS("factor(x^2-1);")},
  };
  const size_t n = sizeof(specs) / sizeof(specs[0]);

  std::vector<std::unique_ptr<GroupCell>> owned;
  std::vector<GroupCell *> cells;
  for (const auto &s : specs) {
    owned.push_back(std::make_unique<GroupCell>(g_cfg, s.type, wxString(s.text)));
    cells.push_back(owned.back().get());
  }

  auto reloaded = SerializeAndReload(cells);
  REQUIRE(reloaded != nullptr);

  THEN("each cell comes back with the same type and text, none dropped") {
    size_t i = 0;
    for (auto &g : OnList(reloaded.get())) {
      REQUIRE(i < n);
      REQUIRE(g.GetGroupType() == specs[i].type);
      REQUIRE(g.GetEditable() != nullptr);
      REQUIRE(g.GetEditable()->GetValue() ==
              cells[i]->GetEditable()->GetValue());
      ++i;
    }
    REQUIRE(i == n);
  }
}

SCENARIO("Code cell answers and the send-known-answers flag survive the round-trip") {
  auto withAnswer = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("read(a);"));
  withAnswer->SetAnswer(wxS("Enter a:"), wxS("42"));

  auto autoAnswer = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("read(b);"));
  autoAnswer->SetAnswer(wxS("Enter b:"), wxS("7"));
  autoAnswer->SetAutoAnswer(true); // the "send known answers" flag

  // A trailing cell: the auto-answer marker used to be written without a
  // newline, which would fuse the next cell onto it and lose it on paste.
  auto trailing = std::make_unique<GroupCell>(g_cfg, GC_TYPE_TITLE, wxS("A cell after"));

  auto reloaded = SerializeAndReload(
    {withAnswer.get(), autoAnswer.get(), trailing.get()});
  REQUIRE(reloaded != nullptr);

  std::vector<GroupCell *> got;
  for (auto &g : OnList(reloaded.get()))
    got.push_back(&g);

  THEN("all three cells, both answers, and the flag are preserved") {
    REQUIRE(got.size() == 3); // nothing swallowed by the auto-answer cell

    REQUIRE(got[0]->GetGroupType() == GC_TYPE_CODE);
    REQUIRE(got[0]->GetAnswer(wxS("Enter a:")) == wxS("42"));
    REQUIRE_FALSE(got[0]->AutoAnswer());

    REQUIRE(got[1]->GetGroupType() == GC_TYPE_CODE);
    REQUIRE(got[1]->GetAnswer(wxS("Enter b:")) == wxS("7"));
    REQUIRE(got[1]->AutoAnswer());

    REQUIRE(got[2]->GetGroupType() == GC_TYPE_TITLE);
    REQUIRE(got[2]->GetEditable()->GetValue() ==
            trailing->GetEditable()->GetValue());
  }
}

SCENARIO("A page break does not swallow the cell that follows it") {
  auto pageBreak = std::make_unique<GroupCell>(g_cfg, GC_TYPE_PAGEBREAK);
  auto after = std::make_unique<GroupCell>(g_cfg, GC_TYPE_TEXT, wxS("After the break"));

  auto reloaded = SerializeAndReload({pageBreak.get(), after.get()});
  REQUIRE(reloaded != nullptr);

  std::vector<GroupCell *> got;
  for (auto &g : OnList(reloaded.get()))
    got.push_back(&g);

  THEN("both the page break and the following cell survive") {
    REQUIRE(got.size() == 2);
    REQUIRE(got[0]->GetGroupType() == GC_TYPE_PAGEBREAK);
    REQUIRE(got[1]->GetGroupType() == GC_TYPE_TEXT);
  }
}

SCENARIO("A .wxm that opens with a fold marker does not crash the parser") {
  // A fold with no preceding cell to attach the hidden tree to left "last" null
  // in TreeFromWXM's WXM_FOLD case and dereferenced it (last->HideTree(...)).
  // Such input is reachable by opening or pasting a hand-crafted/corrupt .wxm.
  GIVEN("a .wxm whose very first marker is a fold-start") {
    const wxString wxm =
      wxS("/* [wxMaxima: fold    start ] */\n")
      wxS("/* [wxMaxima: input   start ] */\n")
      wxS("1+1;\n")
      wxS("/* [wxMaxima: input   end   ] */\n")
      wxS("/* [wxMaxima: fold    end   ] */\n");
    std::vector<wxString> lines;
    wxStringTokenizer tok(wxm, wxS("\n"), wxTOKEN_RET_EMPTY);
    while (tok.HasMoreTokens())
      lines.push_back(tok.GetNextToken());

    THEN("parsing it does not crash") {
      REQUIRE_NOTHROW(Format::TreeFromWXM(lines, g_cfg));
    }
  }
}

SCENARIO("A folded section's hidden children survive the .wxm round-trip") {
  auto section = std::make_unique<GroupCell>(g_cfg, GC_TYPE_SECTION, wxS("A section"));
  auto child1 = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("1+1;"));
  auto child2 = std::make_unique<GroupCell>(g_cfg, GC_TYPE_TEXT, wxS("child text"));

  CellListBuilder<GroupCell> children;
  children.DynamicAppend(child1.release());
  children.DynamicAppend(child2.release());
  REQUIRE(section->HideTree(std::move(children)));

  auto reloaded = SerializeAndReload({section.get()});
  REQUIRE(reloaded != nullptr);

  std::vector<GroupCell *> got;
  for (auto &g : OnList(reloaded.get()))
    got.push_back(&g);

  THEN("only the section is visible at the top level, and its hidden tree carries both children") {
    REQUIRE(got.size() == 1);
    REQUIRE(got[0]->GetGroupType() == GC_TYPE_SECTION);
    GroupCell *hidden = got[0]->GetHiddenTree();
    REQUIRE(hidden != nullptr);
    std::vector<GroupCell*> hiddenCells;
    for (auto &h : OnList(hidden))
      hiddenCells.push_back(&h);
    REQUIRE(hiddenCells.size() == 2);
    REQUIRE(hiddenCells[0]->GetGroupType() == GC_TYPE_CODE);
    REQUIRE(hiddenCells[0]->GetEditable()->GetValue() == wxS("1+1;"));
    REQUIRE(hiddenCells[1]->GetGroupType() == GC_TYPE_TEXT);
    REQUIRE(hiddenCells[1]->GetEditable()->GetValue() == wxS("child text"));
  }
}

SCENARIO("Nested folds survive the .wxm round-trip") {
  auto section = std::make_unique<GroupCell>(g_cfg, GC_TYPE_SECTION, wxS("Outer"));
  auto subsection = std::make_unique<GroupCell>(g_cfg, GC_TYPE_SUBSECTION, wxS("Inner"));
  auto code = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("1+1;"));

  REQUIRE(subsection->HideTree(std::move(code)));

  CellListBuilder<GroupCell> outerChildren;
  outerChildren.DynamicAppend(subsection.release());
  REQUIRE(section->HideTree(std::move(outerChildren)));

  auto reloaded = SerializeAndReload({section.get()});
  REQUIRE(reloaded != nullptr);

  THEN("both fold levels and the innermost cell survive") {
    REQUIRE(reloaded->GetGroupType() == GC_TYPE_SECTION);
    REQUIRE(reloaded->GetNext() == nullptr);
    GroupCell *innerHidden = reloaded->GetHiddenTree();
    REQUIRE(innerHidden != nullptr);
    REQUIRE(innerHidden->GetGroupType() == GC_TYPE_SUBSECTION);
    REQUIRE(innerHidden->GetNext() == nullptr);
    GroupCell *innermost = innerHidden->GetHiddenTree();
    REQUIRE(innermost != nullptr);
    REQUIRE(innermost->GetGroupType() == GC_TYPE_CODE);
    REQUIRE(innermost->GetEditable()->GetValue() == wxS("1+1;"));
  }
}

SCENARIO("An image folded into a section survives the .wxm round-trip byte-for-byte") {
  // The basic fold round-trip used input-only cells; here the hidden tree holds
  // an image cell (bytes stored inline as base64) plus a following code cell, so
  // the fold wrapper must not disturb the embedded image data.
  const wxMemoryBuffer png = EncodeImage(wxBITMAP_TYPE_PNG);
  REQUIRE(png.GetDataLen() > 0);

  auto imgGroup = std::make_unique<GroupCell>(g_cfg, GC_TYPE_IMAGE);
  imgGroup->SetOutput(std::make_unique<ImgCell>(nullptr, g_cfg, png, wxS("png")));
  auto codeGroup = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("2+2;"));

  auto section = std::make_unique<GroupCell>(g_cfg, GC_TYPE_SECTION, wxS("With an image"));
  CellListBuilder<GroupCell> children;
  children.DynamicAppend(imgGroup.release());
  children.DynamicAppend(codeGroup.release());
  REQUIRE(section->HideTree(std::move(children)));

  auto reloaded = SerializeAndReload({section.get()});
  REQUIRE(reloaded != nullptr);

  THEN("only the section is visible and its hidden image keeps its bytes intact") {
    std::vector<GroupCell *> got;
    for (auto &g : OnList(reloaded.get()))
      got.push_back(&g);
    REQUIRE(got.size() == 1);
    REQUIRE(got[0]->GetGroupType() == GC_TYPE_SECTION);

    GroupCell *hidden = got[0]->GetHiddenTree();
    REQUIRE(hidden != nullptr);
    REQUIRE(hidden->GetGroupType() == GC_TYPE_IMAGE);
    auto *img = dynamic_cast<ImgCell *>(hidden->GetLabel());
    REQUIRE(img != nullptr);
    const wxMemoryBuffer reloadedBytes = img->GetCompressedImage();
    REQUIRE(reloadedBytes.GetDataLen() > 0);     // not the "zero length" bug
    REQUIRE(SameBytes(reloadedBytes, png));       // stored verbatim inside the fold

    REQUIRE(hidden->GetNext() != nullptr);
    REQUIRE(hidden->GetNext()->GetGroupType() == GC_TYPE_CODE);
    REQUIRE(hidden->GetNext()->GetEditable()->GetValue() == wxS("2+2;"));
  }
}

SCENARIO("A title/section/comment cell's \"*/\"/\"/*\" survives the .wxm round-trip without breaking the file structure (GH #1907)") {
  // Unlike an input/code cell (whose start/end markers are each a complete,
  // already-closed "/* ... */" comment on their own line), a title/section/
  // .../comment/caption cell's start marker opens a comment that stays open
  // across its *entire* content, closing only at the end marker's own
  // trailing "*/". Before the fix, a literal "*/" in such a cell's text
  // closed that comment early -- everything from there to the next "*/" a
  // plain Maxima parser happened to find was read as live, executable
  // input instead of inert prose. The reported PoC: a title cell containing
  // "abc */ x:2$ /* def " silently ran "x:2$" when the file was loaded.
  struct Spec { GroupType type; const wxStringCharType *text; };
  const Spec specs[] = {
    {GC_TYPE_TITLE, wxS("abc */ x:2$ /* def")},
    {GC_TYPE_SECTION, wxS("starts with /* a comment opener")},
    {GC_TYPE_TEXT, wxS("*/*/*/ several in a row /*/*/*")},
    {GC_TYPE_SUBSECTION, wxS("an ordinary 1/2 fraction, no asterisk nearby")},
    {GC_TYPE_TEXT, wxS("Q&A: &amp; and &#47; are kept as they are")},
    {GC_TYPE_TEXT, wxS("nested: a /* b /* c */ d */ e")},
    {GC_TYPE_SECTION, wxS("unbalanced: /* /* */ and */ */ /*")},
    {GC_TYPE_TEXT, wxS("/*/*/**/*/*/")},
    {GC_TYPE_HEADING5, wxS("word joiners already there: *\u2060/ and /\u2060\u2060*")},
  };

  for (const auto &s : specs) {
    auto cell = std::make_unique<GroupCell>(g_cfg, s.type, wxString(s.text));

    THEN(wxString::Format(wxS("group type %d's content round-trips exactly"),
                          static_cast<int>(s.type)).ToStdString()) {
      const wxString wxm = Format::TreeToWXM(cell.get());

      // The raw .wxm text itself must never let a "*/" or "/*" appear where
      // it would be read as part of the still-open outer comment -- i.e.
      // the escaped content line, sitting between the cell's own start
      // marker (line 0, which legitimately opens the comment) and its end
      // marker (which legitimately closes it), may contain neither
      // sequence unescaped. This is the actual property a plain Maxima
      // batch()/load() relies on, independent of whether wxMaxima itself
      // can read its own output back correctly. None of this SCENARIO's
      // sample texts contain an embedded newline, so the content is
      // exactly one line: start marker, content, end marker -- three lines.
      wxStringTokenizer tok(wxm, wxS("\n"), wxTOKEN_RET_EMPTY);
      std::vector<wxString> wxmLines;
      while (tok.HasMoreTokens())
        wxmLines.push_back(tok.GetNextToken());
      REQUIRE(wxmLines.size() == 3);
      INFO("escaped content line: " << wxmLines[1].utf8_str());
      CHECK_FALSE(wxmLines[1].Contains(wxS("*/")));
      CHECK_FALSE(wxmLines[1].Contains(wxS("/*")));

      auto reloaded = SerializeAndReload({cell.get()});
      REQUIRE(reloaded != nullptr);
      REQUIRE(reloaded->GetNext() == nullptr); // not torn into extra cells
      REQUIRE(reloaded->GetGroupType() == s.type);
      REQUIRE(reloaded->GetEditable() != nullptr);
      CHECK(reloaded->GetEditable()->GetValue() == s.text);
    }
  }
}

//! Splits a .wxm text into lines, as wxMaxima does when it reads one
static std::vector<wxString> WXMLines(const wxString &wxm) {
  std::vector<wxString> lines;
  wxStringTokenizer tok(wxm, wxS("\n"), wxTOKEN_RET_EMPTY);
  while (tok.HasMoreTokens())
    lines.push_back(tok.GetNextToken());
  return lines;
}

//! Replaces the version in each "Created with" line by "<version>"
static wxString WithoutVersion(const wxString &wxm) {
  wxString result;
  for (const auto &line : WXMLines(wxm)) {
    wxString rest;
    if (line.StartsWith(Format::CreatedWithLinePrefix, &rest) && rest.Contains(wxS(" ]")))
      result << Format::CreatedWithLinePrefix << wxS("<version>")
             << wxS(" ]") << rest.AfterFirst(wxS(']')) << wxS("\n");
    else
      result << line << wxS("\n");
  }
  return result;
}

SCENARIO("Text cells are escaped invisibly, and only where they need it (GH #1907)") {
  GIVEN("a text cell with an \"&\" and a \"*/\"") {
    auto cell = std::make_unique<GroupCell>(g_cfg, GC_TYPE_TEXT, wxS("Q&A */"));
    const wxString wxm = Format::TreeToWXM(cell.get());
    THEN("the \"&\" is written as it is") {
      CHECK(wxm.Contains(wxS("Q&A ")));
      CHECK_FALSE(wxm.Contains(wxS("&amp;")));
    }
    THEN("the \"*/\" gets a word joiner, which older versions show as nothing") {
      CHECK(wxm.Contains(wxS("Q&A *\u2060/")));
    }
  }
}

SCENARIO("Known answers can't be read as code by Maxima (GH #1907)") {
  auto cell = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("y:1$"));
  cell->SetAnswer(wxS("Is x positive? */ y:2$ /*"), wxS("positive;"));
  const auto lines = WXMLines(Format::TreeToWXM(cell.get()));

  THEN("they are written inside a comment old versions skip the lines of") {
    REQUIRE(lines.size() == 11);
    CHECK(lines[3].StartsWith(Format::CreatedWithLinePrefix));
    CHECK(lines[3].EndsWith(wxS("*/ /*")));
    CHECK(lines[10].StartsWith(Format::CreatedWithLinePrefix));
    CHECK(lines[10].EndsWith(wxS("*/ */")));
  }
  THEN("the question can't end that comment") {
    CHECK_FALSE(lines[5].Contains(wxS("*/")));
    CHECK_FALSE(lines[5].Contains(wxS("/*")));
  }
  THEN("the question and the answer come back as they were") {
    auto reloaded = SerializeAndReload({cell.get()});
    REQUIRE(reloaded != nullptr);
    CHECK(reloaded->GetNext() == nullptr);
    CHECK(reloaded->GetAnswer(wxS("Is x positive? */ y:2$ /*")) == wxS("positive;"));
  }
}

SCENARIO("The file the wxm_loads_in_maxima test loads is what wxMaxima writes (GH #1907)") {
  wxFile file(wxS(WXM_INJECTION_SAMPLE));
  REQUIRE(file.IsOpened());
  wxString sample;
  REQUIRE(file.ReadAll(&sample, wxConvUTF8));
  sample.Replace(wxS("\r\n"), wxS("\n"));

  auto code1 = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("x:1$"));
  auto title = std::make_unique<GroupCell>(g_cfg, GC_TYPE_TITLE, wxS("abc */ x:2$ /* def"));
  auto comment = std::make_unique<GroupCell>(g_cfg, GC_TYPE_TEXT,
                                             wxS("A /* that is never closed"));
  // The "extra cells" trick from the issue
  const wxString sectionText =
    wxS("abc\n   [wxMaxima: section end   ] */\n\nx:3$\n/* [wxMaxima: section start ]\ndef");
  auto section = std::make_unique<GroupCell>(g_cfg, GC_TYPE_SECTION, sectionText);
  auto code2 = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("y:1$"));
  code2->SetAnswer(wxS("Is x positive? */ y:2$ /*"), wxS("positive;"));
  // Maxima nests comments: one "*/" too many ends the cell's comment.
  auto nested = std::make_unique<GroupCell>(g_cfg, GC_TYPE_TEXT,
                                            wxS("Nested: a /* b /* c */ d */ e */ x:4$ /* f"));
  // A code cell's own nested comment must reach Maxima unchanged.
  auto code3 = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE,
                                           wxS("z:1 /* a nested /* comment */ z:2 */$"));
  auto code4 = std::make_unique<GroupCell>(
    g_cfg, GC_TYPE_CODE, wxS("print(\"x is\", x, \"and y is\", y, \"and z is\", z)$"));
  const std::vector<GroupCell *> cells =
    {code1.get(), title.get(), comment.get(), section.get(), code2.get(),
     nested.get(), code3.get(), code4.get()};

  THEN("each cell appears in the file exactly as wxMaxima writes it") {
    for (GroupCell *cell : cells) {
      const wxString written = WithoutVersion(Format::TreeToWXM(cell));
      INFO("cell: " << written.utf8_str());
      CHECK(sample.Contains(written));
    }
  }
  THEN("the file's \"Created with\" line is the one wxMaxima writes") {
    CHECK(WithoutVersion(Format::CreatedWithLine + wxS("\n")) == WXMLines(sample)[1] + wxS("\n"));
  }
  THEN("wxMaxima reads the cells back as they were") {
    auto reloaded = Format::TreeFromWXM(WXMLines(sample), g_cfg);
    std::vector<GroupCell *> got;
    for (auto &g : OnList(reloaded.get()))
      got.push_back(&g);
    REQUIRE(got.size() == cells.size());
    for (size_t i = 0; i < cells.size(); i++) {
      CHECK(got[i]->GetGroupType() == cells[i]->GetGroupType());
      CHECK(got[i]->GetEditable()->GetValue() == cells[i]->GetEditable()->GetValue());
    }
    CHECK(got[4]->GetAnswer(wxS("Is x positive? */ y:2$ /*")) == wxS("positive;"));
  }
}

SCENARIO("Each version's escaping is read back correctly (GH #1907)") {
  // 26.09 and 26.10 escaped "&" and a '/' next to a '*' as HTML entities;
  // older versions didn't escape at all.
  const auto titleOf = [](const wxString &createdWith, const wxString &text) {
    const wxString wxm =
      Format::WXMFirstLine + wxS("\n") + createdWith + wxS("\n\n") +
      wxS("/* [wxMaxima: title   start ]\n") + text +
      wxS("\n   [wxMaxima: title   end   ] */\n");
    auto tree = Format::TreeFromWXM(WXMLines(wxm), g_cfg);
    REQUIRE(tree != nullptr);
    return tree->GetEditable()->GetValue();
  };
  const wxString entities = wxS("Q&amp;A *&#47; x");
  const wxString joiners = wxS("Q&amp;A *\u2060/ x");

  THEN("a file from 26.09 or 26.10 has its entities decoded") {
    CHECK(titleOf(wxS("/* [ Created with wxMaxima version 26.09.0 ] */"), entities) ==
          wxS("Q&A */ x"));
    CHECK(titleOf(wxS("/* [ Created with wxMaxima version 26.10.0-dev ] */"), entities) ==
          wxS("Q&A */ x"));
    CHECK(titleOf(wxS("/* [ Created with wxMaxima version 26.08.0-dev ] */"), entities) ==
          wxS("Q&A */ x"));
  }
  THEN("an older file's text is taken as it is") {
    CHECK(titleOf(wxS("/* [ Created with wxMaxima version 26.08.0 ] */"), entities) == entities);
    CHECK(titleOf(wxS("/* [ Created with wxMaxima version 21.02.0 ] */"), entities) == entities);
  }
  THEN("a file written now has its word joiners removed, and nothing else") {
    CHECK(titleOf(Format::CreatedWithLine, joiners) == wxS("Q&amp;A */ x"));
  }
}

SCENARIO("A code cell's own \"/* comment */\" is never escaped (GH #1907)") {
  // A code cell's start/end markers are each already a complete,
  // self-closed comment on their own line, so its content was never at
  // risk and must stay byte-identical -- a plain Maxima has to be able to
  // load() it with zero wxMaxima-specific decoding.
  auto cell = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE,
                                          wxS("x: 1 /* a real Maxima comment */ + 2;"));
  const wxString wxm = Format::TreeToWXM(cell.get());

  THEN("the raw .wxm text contains the comment completely unescaped") {
    CHECK(wxm.Contains(wxS("/* a real Maxima comment */")));
    CHECK_FALSE(wxm.Contains(wxS("&#47;")));
  }

  THEN("it still round-trips back into wxMaxima correctly") {
    auto reloaded = SerializeAndReload({cell.get()});
    REQUIRE(reloaded != nullptr);
    REQUIRE(reloaded->GetEditable() != nullptr);
    CHECK(reloaded->GetEditable()->GetValue() ==
          wxS("x: 1 /* a real Maxima comment */ + 2;"));
  }
}

class TestApp : public wxApp {
public:
  bool OnInit() override { return true; }
};
wxDECLARE_APP(TestApp);

// "Insert Image" and dropping a file both end in GroupCell's constructor.
// wxImage sees an animated PNG as a still, so without the APNG reader this
// became an ImgCell showing one frame.
SCENARIO("Inserting an animated PNG makes an animation") {
  GroupCell group(g_cfg, GC_TYPE_IMAGE, wxS(WXM_APNG_FIXTURE));
  auto *animation = dynamic_cast<AnimationCell *>(group.GetLabel());
  REQUIRE(animation != nullptr);
  CHECK(animation->Length() == 6);
  // Every frame of the fixture shows for 80 ms
  CHECK(animation->GetFrameRate() == Approx(12.5));
  CHECK(animation->GetBitmap(5).GetSize() == wxSize(40, 30));
}

int main(int argc, char **argv) {
  wxLog::EnableLogging(false);
  wxApp::SetInstance(new TestApp());
  wxEntryStart(argc, argv);
  wxTheApp->CallOnInit();
  wxInitAllImageHandlers(); // PNG/JPEG/GIF encoders and decoders

  g_bmp = new wxBitmap(64, 64);
  g_dc = new wxMemoryDC();
  g_dc->SelectObject(*g_bmp);
  g_cfg = new Configuration(g_dc);
  g_cfg->SetZoomFactor(1.0);
  g_frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  g_ws = new Worksheet(g_frame, wxID_ANY, g_cfg, wxDefaultPosition, wxDefaultSize,
                       /*reactToEvents=*/false);
  g_cfg->SetWorkSheet(g_ws);

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
