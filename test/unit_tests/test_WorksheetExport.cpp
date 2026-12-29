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
  Safety net for the export/serialization cluster of Worksheet.

  ExportToHTML/ExportToTeX/ExportToMAC, the RTF header/footer and the
  selection-to-string converters form the document-serialization part of
  Worksheet (they read only the cell tree, the selection and the
  Configuration). This test pins their behavior down before that cluster is
  moved out of the Worksheet class:

  - A rich document (the real content.xml corpus parsed through MathParser,
    plus sentinel title/section/text/code cells) is loaded into a real
    Worksheet.
  - Every exporter runs twice; the resulting file trees must be byte-for-byte
    identical, and must contain the sentinel texts. The double run also proves
    exporting leaves the worksheet in a state that exports identically again.

  Refactor harness: set WXM_EXPORT_DUMP_DIR=<dir> to keep the exported files.
  Run once at the old revision and once at the new one with different dirs and
  `diff -r` them - byte-identical trees mean the extraction preserved behavior.
*/

#include <wx/app.h>
#include <wx/arrstr.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/dir.h>
#include <wx/ffile.h>
// Not pulled in transitively on wxMSW (whose default wxConfig is the registry
// one), so include it explicitly for the hermetic wxFileConfig below.
#include <wx/fileconf.h>
#include <wx/filename.h>
#include <wx/frame.h>
#include <wx/image.h>
#include <wx/log.h>
#include <wx/mstream.h>
#include <wx/wfstream.h>
#include <wx/utils.h>
#include <wx/xml/xml.h>
#include <wx/zipstrm.h>
#include <wx/zstream.h>

#include "cells/LabelCell.h"
#include "Configuration.h"
#include "Image.h"
#include "MathParser.h"
#include "MathImport.h"
#include "WXMXformat.h"
#include "AttachmentSource.h"
#include "worksheet/Worksheet.h"
#include "worksheet/WorksheetExport.h"
#include "graphical_io/PDFout.h"
#include "cells/GroupCell.h"
#include "cells/AnimationCell.h"
#include <wx/base64.h>
#include "cells/ImgCell.h"

#include <algorithm>
#include <cstdlib>
#include <map>
#include <string>
#ifndef _WIN32
#include <unistd.h>
#endif

#ifndef WXM_CORPUS_DIR
#define WXM_CORPUS_DIR "."
#endif

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;
Worksheet *g_ws = nullptr;
wxFrame *g_frame = nullptr;
//! The root all exported files land under (kept if WXM_EXPORT_DUMP_DIR is set)
wxString g_outputRoot;
bool g_keepOutput = false;
} // namespace

static wxString ReadTextFile(const wxString &path) {
  wxFFile f(path, wxS("rb"));
  REQUIRE(f.IsOpened());
  wxString contents;
  REQUIRE(f.ReadAll(&contents, wxConvUTF8));
  return contents;
}

//! Reads a file as raw bytes (images aren't UTF-8).
static std::string ReadBinaryFile(const wxString &path) {
  wxFFile f(path, wxS("rb"));
  REQUIRE(f.IsOpened());
  std::string contents;
  contents.resize(static_cast<size_t>(f.Length()));
  if (!contents.empty())
    REQUIRE(f.Read(&contents[0], contents.size()) == contents.size());
  return contents;
}

/*! Blanks the numbers in wxSVGFileDC's id="imageNN" attributes.

  wxSVGFileDC numbers embedded bitmaps with a process-global counter that is
  never reset, so the same document exported twice yields different (but
  equally meaningless - nothing references them) image ids. Normalize them so
  the byte comparison checks the actual content.
*/
static void NormalizeSvgImageIds(std::string *svg) {
  const std::string needle = "id=\"image";
  size_t pos = 0;
  while ((pos = svg->find(needle, pos)) != std::string::npos) {
    size_t digits = pos + needle.size();
    size_t end = digits;
    while (end < svg->size() && isdigit(static_cast<unsigned char>((*svg)[end])))
      ++end;
    svg->erase(digits, end - digits);
    pos = digits;
  }
}

/*! The entry names and bytes of a zip archive, without the zip metadata.

  A .wxmx is a zip; its entries carry wall-clock modification timestamps, so
  two exports of identical content yield different archive bytes. The entry
  contents are what the export produces - compare those.
*/
static std::string ZipContentFingerprint(const wxString &path) {
  wxFFileInputStream in(path);
  REQUIRE(in.IsOk());
  wxZipInputStream zip(in);
  std::string out;
  while (std::unique_ptr<wxZipEntry> entry{zip.GetNextEntry()}) {
    out += entry->GetName().utf8_str();
    out += '\0';
    char buf[4096]; // flawfinder: ignore -- Read() below is bounded by sizeof(buf)
    for (;;) {
      zip.Read(buf, sizeof(buf));
      if (zip.LastRead() == 0)
        break;
      out.append(buf, zip.LastRead());
    }
    out += '\0';
  }
  REQUIRE(!out.empty());
  return out;
}

//! Collects every file below dir as relative-path -> comparable bytes.
static void CollectFiles(const wxString &dir, const wxString &rel,
                         std::map<wxString, std::string> *out) {
  wxDir d(dir);
  REQUIRE(d.IsOpened());
  wxString name;
  bool cont = d.GetFirst(&name, wxEmptyString, wxDIR_FILES);
  while (cont) {
    std::string bytes;
    if (name.EndsWith(wxS(".wxmx"))) {
      bytes = ZipContentFingerprint(dir + wxS("/") + name);
    } else {
      bytes = ReadBinaryFile(dir + wxS("/") + name);
      if (name.EndsWith(wxS(".svg")))
        NormalizeSvgImageIds(&bytes);
    }
    (*out)[rel + name] = std::move(bytes);
    cont = d.GetNext(&name);
  }
  cont = d.GetFirst(&name, wxEmptyString, wxDIR_DIRS);
  while (cont) {
    CollectFiles(dir + wxS("/") + name, rel + name + wxS("/"), out);
    cont = d.GetNext(&name);
  }
}

static std::map<wxString, std::string> SnapshotDir(const wxString &dir) {
  std::map<wxString, std::string> out;
  CollectFiles(dir, wxEmptyString, &out);
  return out;
}

//! The two snapshots must contain the same files with the same bytes.
static void RequireIdenticalTrees(const std::map<wxString, std::string> &a,
                                  const std::map<wxString, std::string> &b) {
  for (const auto &entry : a) {
    INFO("file: " << entry.first.ToStdString());
    auto it = b.find(entry.first);
    REQUIRE(it != b.end());
    REQUIRE(entry.second == it->second);
  }
  REQUIRE(a.size() == b.size());
}

//! A subdirectory of the output root, freshly created.
static wxString MakeExportDir(const wxString &name) {
  const wxString dir = g_outputRoot + wxS("/") + name;
  if (!wxDirExists(dir))
    REQUIRE(wxMkdir(dir));
  return dir;
}

static std::unique_ptr<GroupCell> ParseXmlString(const wxString &xml) {
  const wxScopedCharBuffer utf8 = xml.utf8_str();
  wxMemoryInputStream in(utf8.data(), utf8.length());
  wxXmlDocument doc;
  REQUIRE(doc.Load(in));
  REQUIRE(doc.GetRoot() != nullptr);
  MathParser mp(g_cfg);
  std::unique_ptr<GroupCell> tree = mp.CreateTreeFromXMLNode(doc.GetRoot());
  REQUIRE(tree != nullptr);
  return tree;
}

static std::unique_ptr<GroupCell> ParseCorpusFile(const wxString &name) {
  const wxString path =
    wxFileName(wxString(wxS(WXM_CORPUS_DIR)), name).GetFullPath();
  return ParseXmlString(ReadTextFile(path));
}

// Sentinel texts that must be findable in every export format.
static const wxStringCharType *const kTitleSentinel = wxS("ExportNetDocumentTitle");
static const wxStringCharType *const kSectionSentinel = wxS("ExportNetSectionHeading");
static const wxStringCharType *const kTextSentinel = wxS("ExportNetTextParagraph");
//! A text cell with a link (GH #2396), holding characters both exporters escape.
static const wxStringCharType *const kLinkSentinel =
  wxS("ExportNetLink https://example.org/a_b%20c?x=1&y=2#top (see).");
static const wxStringCharType *const kCodeSentinel = wxS("factor(xexportnet^2-1);");

// A code cell whose output is *non-math* text: a warning (whose message
// contains characters that must be HTML-escaped) and a labelled string. Both
// must be exported as plain text, not routed through the equation renderer.
static const wxStringCharType *const kStringSentinel = wxS("ExportNetString value");
static const wxStringCharType *const kTextOutputXml = wxS(
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
  "<wxMaximaDocument version=\"1.5\" zoom=\"100\">\n"
  "<cell type=\"code\">\n"
  "<input><editor type=\"input\"><line>warnexample;</line></editor></input>\n"
  "<output>\n"
  "<mth><t breakline=\"true\" type=\"warning\">ExportNetWarning: replaced a"
  " &amp; b &lt; c</t></mth>\n"
  "</output>\n"
  "</cell>\n"
  "<cell type=\"code\">\n"
  "<input><editor type=\"input\"><line>strexample;</line></editor></input>\n"
  "<output>\n"
  "<mth><lbl altCopy=\"(%o9)&#9;\">(%o9) </lbl><st>ExportNetString value</st>"
  "</mth>\n"
  "</output>\n"
  "</cell>\n"
  "<cell type=\"code\">\n"
  "<input><editor type=\"input\"><line>textexample;</line></editor></input>\n"
  "<output>\n"
  "<mth><t breakline=\"true\">ExportNetTextOutput line: alpha=&#945; "
  "backslash=\\ nabla=&#8711; equiv=&#8801; approx=&#8776; ok</t></mth>\n"
  "</output>\n"
  "</cell>\n"
  // A labelled block of 2-D ASCII-art maths: four lines whose meaning is
  // carried entirely by their column alignment (a fraction bar drawn out of
  // hyphens, an exponent parked above the base). Math mode would collapse the
  // spaces and drop the line breaks, so this pins the verbatim block.
  "<cell type=\"code\">\n"
  "<input><editor type=\"input\"><line>asciiartexample;</line></editor></input>\n"
  "<output>\n"
  "<mth><lbl altCopy=\"(%o11)&#9;\">(%o11) </lbl>"
  "<t breakline=\"true\" type=\"ASCII-Art\">                        2</t>\n"
  "<t breakline=\"true\" type=\"ASCII-Art\">    ExportNetAsciiArt x  + 1</t>\n"
  "<t breakline=\"true\" type=\"ASCII-Art\">    ------------------------</t>\n"
  "<t breakline=\"true\" type=\"ASCII-Art\">         ExportNetAsciiArt x</t>\n"
  "</mth>\n"
  "</output>\n"
  "</cell>\n"
  // The same with the box-drawing characters Maxima >= 5.49 draws its 2-D
  // display with (display2d_unicode): a matrix, a sum and an integral.
  "<cell type=\"code\">\n"
  "<input><editor type=\"input\"><line>unicodeartexample;</line></editor></input>\n"
  "<output>\n"
  "<mth><lbl altCopy=\"(%o13)&#9;\">(%o13) </lbl>"
  "<t breakline=\"true\" type=\"ASCII-Art\">UnicodeArt &#9484;   &#9488; ____</t>\n"
  "<t breakline=\"true\" type=\"ASCII-Art\">UnicodeArt &#9474; 1 &#9474; &#9586;    &#8992;</t>\n"
  "<t breakline=\"true\" type=\"ASCII-Art\">UnicodeArt &#9474; &#9472; &#9474;  &#10217;   &#9134;</t>\n"
  "<t breakline=\"true\" type=\"ASCII-Art\">UnicodeArt &#9474; 2 &#9474; &#9585;    &#8993;</t>\n"
  "<t breakline=\"true\" type=\"ASCII-Art\">UnicodeArt &#9492;   &#9496; &#8254;&#8254;&#8254;&#8254; &#9516;</t>\n"
  "</mth>\n"
  "</output>\n"
  "</cell>\n"
  // A matrix wx_matrix(..., oversized=scroll) asked to scroll: the HTML export
  // puts it into a scrolling box of its own. Every other matrix in the
  // document follows the configuration, which elides by default, so this is
  // the only one that gets such a box.
  "<cell type=\"code\">\n"
  "<input><editor type=\"input\"><line>scrollmatrixexample;</line></editor></input>\n"
  "<output>\n"
  "<mth><lbl altCopy=\"(%o12)&#9;\">(%o12) </lbl>"
  "<tb oversized=\"scroll\" roundedParens=\"true\"><mtr>"
  "<mtd><mi>ExportNetScrollMatrix</mi></mtd><mtd><mn>2</mn></mtd>"
  "</mtr></tb></mth>\n"
  "</output>\n"
  "</cell>\n"
  // build_info()'s output, as wxMathML.lisp sends it (GH #2708): a structure
  // whose fields are strings full of characters LaTeX treats specially --
  // underscores, parentheses, a blank line and quotes in the bug-report text.
  "<cell type=\"code\">\n"
  "<input><editor type=\"input\"><line>build_info();</line></editor></input>\n"
  "<output>\n"
  "<mth><lbl altCopy=\"(%o13)&#9;\">(%o13) </lbl>"
  "<fn lisp=\"wxxml-function\"><munder altCopy=\"%build_info\"><mrow><mi>%build</mi></mrow><mrow><mi>info</mi></mrow></munder><mrow><p>"
  "<mrow><mi lisp=\"*var-tag*\">version</mi><mo>=</mo><st>5.50.0</st></mrow><mo>,</mo>"
  "<mrow><mi lisp=\"*var-tag*\">timestamp</mi><mo>=</mo><st>2024-04-01 09:31:47</st></mrow><mo>,</mo>"
  "<mrow><mi lisp=\"*var-tag*\">host</mi><mo>=</mo><st>x86_64-pc-linux-gnu</st></mrow><mo>,</mo>"
  "<mrow><munder altCopy=\"lisp_name\"><mrow><mi>lisp</mi></mrow><mrow><mi>name</mi></mrow></munder><mo>=</mo><st>ECL</st></mrow><mo>,</mo>"
  "<mrow><munder altCopy=\"lisp_version\"><mrow><mi>lisp</mi></mrow><mrow><mi>version</mi></mrow></munder><mo>=</mo><st>GCL 2.6.14 git tag Version_2_6_15pre7</st></mrow><mo>,</mo>"
  "<mrow><mi lisp=\"*var-tag*\">maxima_userdir</mi><mo>=</mo><st>/home/user/.maxima</st></mrow><mo>,</mo>"
  "<mrow><mi lisp=\"*var-tag*\">maxima_objdir</mi><mo>=</mo><st>/root/.maxima/binary/5_46_0/gcl/GCL_2_6_14_git_tag_Version_2_6_15pre7</st></mrow><mo>,</mo>"
  "<mrow><munder altCopy=\"maxima_frontend_version\"><mrow><mi>maxima_frontend</mi></mrow><mrow><mi>version</mi></mrow></munder><mo>=</mo><st>26.10.0</st></mrow><mo>,</mo>"
  "<mrow><munder altCopy=\"maxima_frontend_bugreportinfo\"><mrow><mi>maxima_frontend</mi></mrow><mrow><mi>bugreportinfo</mi></mrow></munder><mo>=</mo>"
  "<st>A problem in the graphical user interface is probably a wxMaxima bug.\n\n"
  "The wxMaxima bug database is available at\n\n"
  "    https://github.com/wxMaxima-developers/wxmaxima/issues\n\n"
  "Submit bug reports by following the 'New issue' link on that page.</st></mrow>"
  "</p></mrow></fn></mth>\n"
  "</output>\n"
  "</cell>\n"
  // A string on its own, holding every character LaTeX's text mode needs
  // escaped: it is exported as text, not as maths.
  "<cell type=\"code\">\n"
  "<input><editor type=\"input\"><line>strspecial;</line></editor></input>\n"
  "<output>\n"
  "<mth><lbl altCopy=\"(%o14)&#9;\">(%o14) </lbl>"
  "<st>ExportNetSpecial #1 a\\b ^x {y} 50% $z &amp; ~w</st></mth>\n"
  "</output>\n"
  "</cell>\n"
  "</wxMaximaDocument>\n");

/*! Fills the worksheet with the real math corpus plus sentinel cells.

  Built once; all scenarios export the same document, which is exactly what
  the refactor-diff harness wants (one fixed input, many outputs).
*/
static void BuildDocumentOnce() {
  if (g_ws->GetTree())
    return;

  // A rich body of real math output, exported by actual wxMaxima.
  g_ws->InsertGroupCells(ParseCorpusFile(wxS("sampleWorksheet.xml")), nullptr);
  g_ws->InsertGroupCells(ParseCorpusFile(wxS("math-constructs.xml")),
                         g_ws->GetLastCellInWorksheet());
  // Non-math text output (a warning and a string), to pin that it is exported
  // as text rather than as a <math> element or a rendered image.
  g_ws->InsertGroupCells(ParseXmlString(kTextOutputXml),
                         g_ws->GetLastCellInWorksheet());

  // Sentinels for asserting content presence per format.
  auto appendCell = [](GroupType type, const wxStringCharType *text) {
    g_ws->InsertGroupCells(
      std::make_unique<GroupCell>(g_cfg, type, wxString(text)),
      g_ws->GetLastCellInWorksheet());
  };
  appendCell(GC_TYPE_TITLE, kTitleSentinel);
  appendCell(GC_TYPE_SECTION, kSectionSentinel);
  appendCell(GC_TYPE_TEXT, kTextSentinel);
  appendCell(GC_TYPE_TEXT, kLinkSentinel);
  appendCell(GC_TYPE_CODE, kCodeSentinel);

  g_ws->RecalculateIfNeeded();
}

static void RequireContainsSentinels(const wxString &text) {
  REQUIRE(text.Contains(kTitleSentinel));
  REQUIRE(text.Contains(kSectionSentinel));
  REQUIRE(text.Contains(kTextSentinel));
  REQUIRE(text.Contains(wxS("xexportnet")));
}

/*! Every <img src="..."> in the HTML must point at a file that exists.

  Regression guard: the bitmap equation flavor used to build the link from the
  .html file's own extension instead of ".png", producing "doc_0html" links to
  files named "doc_0.png".
*/
static void RequireImgSrcsExist(const wxString &html, const wxString &htmlDir) {
  size_t checked = 0;
  const wxString needle = wxS("<img src=\"");
  size_t pos = 0;
  wxString remainder = html;
  while ((pos = remainder.find(needle)) != wxString::npos) {
    remainder = remainder.Mid(pos + needle.length());
    const size_t end = remainder.find(wxS("\""));
    REQUIRE(end != wxString::npos);
    const wxString src = remainder.Left(end);
    INFO("img src: " << src.ToStdString());
    REQUIRE(wxFileExists(htmlDir + wxS("/") + src));
    ++checked;
  }
  // The document contains math output, so the image flavors must link images.
  REQUIRE(checked > 0);
}

/*! Guard against clipped equation bitmaps in the HTML "bitmap" flavor.

  BitmapOut sizes its canvas to the rendered content, so a correctly drawn
  equation fills essentially the whole image. A scale-handling regression made
  the exporter magnify the drawing by BitmapScale (default 3) once too often, so
  at scale 3 the equation was laid down three times too large for the canvas and
  only its upper-left third (or nothing at all) survived -- the exported images
  came out mostly or entirely blank. The content assertions never noticed
  because they only look at the HTML text, not the pixels.

  For every exported equation PNG we therefore require that it contains ink at
  all, and -- for images large enough that clipping is unambiguous -- that the
  ink's bounding box covers at least half the canvas in both dimensions. Post-fix
  the large images cover >=0.97 of the width and >=0.73 of the height; the buggy
  ones dropped below 0.2 in at least one dimension or were completely blank, so
  the 0.5 threshold separates them with a wide margin. Small glyph images (a lone
  "1", a comma) legitimately leave more slack, so only the non-blank check
  applies to them.
*/
/*! Every exported equation SVG must be labelled for assistive technology.

  An <img> pointing at an SVG is an opaque picture to a screen reader: the
  maths inside it is drawn as anonymous paths, so without a label the reader
  announces nothing useful. wxWidgets 3.3.3 gives wxSVGFileDC a document
  <title> and accessible groups, and Svgout uses both (GH #2230): the document
  is titled with the equation's text form, and the drawing is wrapped in a
  role="math" group carrying the same text as aria-label.

  Guarded on the wxWidgets version exactly like the code under test, so on an
  older wxWidgets this simply doesn't apply rather than failing.
*/
static void RequireSvgIsLabelled(const wxString &htmlDir) {
#if wxCHECK_VERSION(3, 3, 3)
  const wxString imgDir = htmlDir + wxS("/doc_htmlimg");
  wxArrayString svgs;
  wxDir::GetAllFiles(imgDir, &svgs, wxS("*.svg"), wxDIR_FILES);
  REQUIRE(svgs.GetCount() > 0);
  for (const wxString &svg : svgs) {
    INFO("equation svg: " << svg.ToStdString());
    const wxString xml = ReadTextFile(svg);
    REQUIRE(xml.Contains(wxS("role=\"math\"")));
    REQUIRE(xml.Contains(wxS("aria-label=\"")));
    REQUIRE(xml.Contains(wxS("<title>")));
    // The label must not be empty, and must not have been left as the raw
    // multi-line ASCII-art text: it is spoken, so Svgout folds whitespace.
    REQUIRE_FALSE(xml.Contains(wxS("aria-label=\"\"")));
    REQUIRE_FALSE(xml.Contains(wxS("<title></title>")));
    REQUIRE_FALSE(xml.Contains(wxS("aria-label=\"  ")));
  }
#else
  wxUnusedVar(htmlDir);
#endif
}

/*! Every exported equation PNG must carry its text form inside the file.

  A PNG of an equation is just pixels: a screen reader meeting one has nothing
  to announce, and anyone finding the file later cannot tell what it holds.
  BitmapOut therefore sets wxIMAGE_OPTION_PNG_DESCRIPTION (GH #2231), which
  wxWidgets 3.3.1 and up writes as a PNG text chunk keyed "Description".

  The chunks are walked rather than the bytes searched, so a stray
  "Description" inside the compressed image data cannot make this pass by
  accident. wxWidgets writes iTXt (UTF-8); tEXt is accepted too so this does
  not break if that ever changes - hence skipping any run of NULs after the
  keyword, which covers iTXt's compression/language fields and tEXt's absence
  of them alike.

  Guarded on the wxWidgets version exactly like the code under test.
*/
static void RequireBitmapsDescribed(const wxString &htmlDir) {
#if wxCHECK_VERSION(3, 3, 1)
  const wxString imgDir = htmlDir + wxS("/doc_htmlimg");
  wxArrayString pngs;
  wxDir::GetAllFiles(imgDir, &pngs, wxS("doc_*.png"), wxDIR_FILES);
  REQUIRE(pngs.GetCount() > 0);
  static const std::string keyword("Description\0", 12);
  for (const wxString &png : pngs) {
    INFO("equation bitmap: " << png.ToStdString());
    const std::string bytes = ReadBinaryFile(png);
    REQUIRE(bytes.size() > 8);
    bool described = false;
    for (size_t pos = 8; pos + 12 <= bytes.size();) {
      const unsigned char *const p =
        reinterpret_cast<const unsigned char *>(bytes.data()) + pos;
      const size_t len = (static_cast<size_t>(p[0]) << 24) |
                         (static_cast<size_t>(p[1]) << 16) |
                         (static_cast<size_t>(p[2]) << 8) |
                         static_cast<size_t>(p[3]);
      const std::string type = bytes.substr(pos + 4, 4);
      if (pos + 12 + len > bytes.size())
        break;
      if ((type == "iTXt" || type == "tEXt") && len > keyword.size()) {
        const std::string body = bytes.substr(pos + 8, len);
        if (body.compare(0, keyword.size(), keyword) == 0) {
          size_t textStart = keyword.size();
          while (textStart < body.size() && body[textStart] == '\0')
            ++textStart;
          // The description must actually say something.
          REQUIRE(textStart < body.size());
          described = true;
        }
      }
      if (type == "IEND")
        break;
      pos += 12 + len;
    }
    REQUIRE(described);
  }
#else
  wxUnusedVar(htmlDir);
#endif
}

static void RequireBitmapsNotClipped(const wxString &htmlDir) {
  const wxString imgDir = htmlDir + wxS("/doc_htmlimg");
  wxArrayString pngs;
  wxDir::GetAllFiles(imgDir, &pngs, wxS("doc_*.png"), wxDIR_FILES);
  REQUIRE(pngs.GetCount() > 0);
  for (const wxString &png : pngs) {
    wxImage img;
    INFO("equation bitmap: " << png.ToStdString());
    REQUIRE(img.LoadFile(png));
    const int w = img.GetWidth(), h = img.GetHeight();
    REQUIRE(w > 0);
    REQUIRE(h > 0);

    // The top-left pixel is background (the canvas is cleared to the text
    // background colour before drawing); anything differing from it is ink.
    const unsigned char bgR = img.GetRed(0, 0), bgG = img.GetGreen(0, 0),
                        bgB = img.GetBlue(0, 0);
    int minX = w, minY = h, maxX = -1, maxY = -1;
    for (int y = 0; y < h; ++y)
      for (int x = 0; x < w; ++x) {
        const int dr = std::abs((int)img.GetRed(x, y) - bgR);
        const int dg = std::abs((int)img.GetGreen(x, y) - bgG);
        const int db = std::abs((int)img.GetBlue(x, y) - bgB);
        if (dr + dg + db > 48) {
          minX = std::min(minX, x); maxX = std::max(maxX, x);
          minY = std::min(minY, y); maxY = std::max(maxY, y);
        }
      }

    // Every exported equation must render *something*.
    REQUIRE(maxX >= 0);

    // On images big enough that a partial render is unambiguous, the ink must
    // fill a good part of the canvas the exporter sized to fit it.
    if (w >= 200 && h >= 100) {
      const double coverX = double(maxX - minX + 1) / w;
      const double coverY = double(maxY - minY + 1) / h;
      INFO("ink coverage " << coverX << " x " << coverY << " of " << w << "x" << h);
      REQUIRE(coverX >= 0.5);
      REQUIRE(coverY >= 0.5);
    }
  }
}

/*! Validate an exported HTML file with HTML Tidy, when it is installed.

  Our HTML is assembled by string concatenation, so a structural slip (an
  unbalanced tag, a badly nested element) is easy to introduce and invisible to
  the content assertions. Tidy catches those. It is optional: if the `tidy`
  binary isn't on PATH (wxExecute returns -1) the check is skipped so the suite
  still runs everywhere.

  Tidy's exit code is 0 (clean), 1 (warnings) or 2 (errors). We fail only on
  errors: warnings are advisory and version-dependent -- e.g. tidy 5.6.0
  (Ubuntu 24.04) doesn't know the HTML5 `loading` attribute our <img> tags use
  and warns about it, while newer tidy is silent. Errors are the real
  structural problems this guards against. tidy writes its messages to either
  stream depending on version, so capture both for a failing test's log.
*/
static void RequireValidHtml(const wxString &htmlPath) {
  wxArrayString out, err;
  const wxString cmd = wxS("tidy -q -e \"") + htmlPath + wxS("\"");
  const long rc = wxExecute(cmd, out, err, wxEXEC_SYNC);
  if (rc < 0)
    return; // tidy not installed -> skip cleanly
  for (const auto &line : out)
    INFO("tidy: " << line.ToStdString());
  for (const auto &line : err)
    INFO("tidy: " << line.ToStdString());
  REQUIRE(rc < 2);
}

//! How many times needle occurs in haystack.
static size_t CountOccurrences(const wxString &haystack, const wxString &needle) {
  size_t n = 0;
  for (size_t pos = haystack.find(needle); pos != wxString::npos;
       pos = haystack.find(needle, pos + needle.length()))
    ++n;
  return n;
}

SCENARIO("HTML export succeeds, is deterministic and contains the document") {
  BuildDocumentOnce();
  // This scenario checks the image files the export writes next to the
  // .html, so it pins the (default) linked layout; the self-contained one
  // has its own scenario below.
  const bool oldSelfContained = g_cfg->HTMLExportSelfContained();
  g_cfg->HTMLExportSelfContained(false);

  // Every equation-rendering flavor is a separate code path in the exporter;
  // bitmap and svg additionally exercise the CopyToFile image rendering.
  struct EqFormat { Configuration::htmlExportFormat format; const wxStringCharType *name; };
  const EqFormat formats[] = {
    {Configuration::mathML, wxS("mathml_native")},
    {Configuration::mathML_mathJaX, wxS("mathml_fillin")},
    {Configuration::bitmap, wxS("bitmap")},
    {Configuration::svg, wxS("svg")},
  };
  const Configuration::htmlExportFormat oldFormat =
    g_cfg->HTMLequationFormat();

  for (const auto &eq : formats) {
    g_cfg->HTMLequationFormat(eq.format);
    const wxString dir1 =
      MakeExportDir(wxString(wxS("html_run1_")) + eq.name);
    const wxString dir2 =
      MakeExportDir(wxString(wxS("html_run2_")) + eq.name);
    REQUIRE(g_ws->ExportToHTML(dir1 + wxS("/doc.html")));
    REQUIRE(g_ws->ExportToHTML(dir2 + wxS("/doc.html")));

    THEN((wxString(wxS("the ")) + eq.name +
          wxS(" flavor is deterministic and complete")).ToStdString()) {
      const auto snap1 = SnapshotDir(dir1);
      const auto snap2 = SnapshotDir(dir2);
      REQUIRE(snap1.count(wxS("doc.html")) == 1);
      // The image-rendering flavors must actually produce equation images.
      if (eq.format == Configuration::bitmap ||
          eq.format == Configuration::svg)
        REQUIRE(snap1.size() > 3);
      RequireIdenticalTrees(snap1, snap2);
      const wxString html = ReadTextFile(dir1 + wxS("/doc.html"));
      RequireContainsSentinels(html);
      // Non-math output must be emitted as text in every flavor: it carries
      // the .outputtext class, its message is HTML-escaped, and it is never
      // wrapped in <math> (which would turn a sentence into a run of <mo>).
      REQUIRE(html.Contains(wxS("class=\"outputtext\"")));
      REQUIRE(html.Contains(wxS("replaced a &amp; b &lt; c")));
      REQUIRE(html.Contains(kStringSentinel));
      REQUIRE_FALSE(html.Contains(wxS("<mo>ExportNetWarning")));
      // A text cell's link becomes an anchor with the address as its text,
      // the "&" escaped once and nothing else touched (GH #2396).
      REQUIRE(html.Contains(
        wxS("<a href=\"https://example.org/a_b%20c?x=1&amp;y=2#top\">"
            "https://example.org/a_b%20c?x=1&amp;y=2#top</a> (see).")));
      // The matrix that scrolls on screen scrolls in the browser, too, in
      // every flavor; the other matrices are left as they were. As an image
      // it keeps its real size rather than being shrunk to 90% of the page.
      REQUIRE(html.Contains(wxS(".matrixscroll {")));
      REQUIRE(CountOccurrences(html, wxS("<div class=\"matrixscroll\">")) == 1);
      {
        const size_t box = html.find(wxS("<div class=\"matrixscroll\">"));
        const size_t boxEnd = html.find(wxS("</div>"), box);
        const wxString inBox = html.substr(box, boxEnd - box);
        if (eq.format == Configuration::bitmap ||
            eq.format == Configuration::svg) {
          CHECK(inBox.Contains(wxS("<img ")));
          CHECK_FALSE(inBox.Contains(wxS("max-width")));
        } else {
          CHECK(inBox.Contains(wxS("ExportNetScrollMatrix")));
        }
      }
      // The exported HTML must be structurally valid (skipped if tidy absent).
      RequireValidHtml(dir1 + wxS("/doc.html"));
      // Image links must not dangle (broken-link regression, see helper).
      if (eq.format == Configuration::bitmap ||
          eq.format == Configuration::svg)
        RequireImgSrcsExist(html, dir1);
      // The bitmap flavor must not clip equations to a corner of the canvas
      // (a BitmapScale double-magnification regression, see helper).
      if (eq.format == Configuration::bitmap) {
        RequireBitmapsNotClipped(dir1);
        // ...and must say what maths they show (see helper).
        RequireBitmapsDescribed(dir1);
      }
      // The svg flavor must label its equations for screen readers (see
      // helper); an unlabelled SVG is an anonymous picture to them.
      if (eq.format == Configuration::svg)
        RequireSvgIsLabelled(dir1);
      // Both MathML flavors emit native <math> with the label beside it as
      // HTML. MathML Core dropped <mlabeledtr>, so it must never appear.
      if (eq.format == Configuration::mathML ||
          eq.format == Configuration::mathML_mathJaX) {
        REQUIRE(html.Contains(wxS("<math")));
        REQUIRE(html.Contains(wxS("class=\"equation\"")));
        REQUIRE(html.Contains(wxS("class=\"eqlabel\"")));
        REQUIRE_FALSE(html.Contains(wxS("mlabeledtr")));
        // MathJax must never be loaded as an unconditional <script src>.
        REQUIRE_FALSE(
          html.Contains(wxS("<script id=\"MathJax-script\" async src=")));
      }
      // The default MathML mode must be fully self-contained: no MathJax, no
      // JavaScript, no reference to any external server at all.
      if (eq.format == Configuration::mathML) {
        REQUIRE_FALSE(html.Contains(wxS("MathJax")));
        REQUIRE_FALSE(html.Contains(wxS("mathjax")));
        REQUIRE_FALSE(html.Contains(wxS("<script")));
      }
      // The fall-back mode adds MathJax, but only via feature detection.
      if (eq.format == Configuration::mathML_mathJaX) {
        REQUIRE(html.Contains(wxS("window.MathJax")));
        REQUIRE(html.Contains(wxS("loadMathJaxIfNeeded")));
      }
    }
  }
  g_cfg->HTMLequationFormat(oldFormat);
  g_cfg->HTMLExportSelfContained(oldSelfContained);
}

SCENARIO("Nothing in a worksheet becomes HTML code when it is exported") {
  const wxString hostile = wxS("a<script>alert(\"x\")</script>");
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE);

  // Names of variables and functions can contain any character, too.
  for (const auto style : {TS_VARIABLE, TS_FUNCTION, TS_GREEK_CONSTANT, TS_SPECIAL_CONSTANT,
                           TS_NUMBER, TS_STRING, TS_LABEL, TS_USERLABEL, TS_TEXT}) {
    INFO("Style " << static_cast<int>(style));
    const TextCell cell(group.get(), g_cfg, hostile, style);
    CHECK_FALSE(cell.ToMathML().Contains(wxS("<script")));
    CHECK(cell.ToMathML().Contains(wxS("&lt;script&gt;")));
  }

  GIVEN("an image whose type, which a .wxm file states as text, is no file extension") {
    wxMemoryBuffer data;
    data.AppendData("no image", 8);
    for (const auto *type : {"png\" onerror=\"alert(1)", "x/../../../evil.png", "x\\..\\evil.png",
                             "png:stream"}) {
      INFO(type);
      ImgCell image(group.get(), g_cfg, data, wxString(type));
      for (const wxUniChar c : image.GetExtension())
        CHECK((c.IsAscii() && wxIsalnum(c)));
      const wxString html = WorksheetExport::OutputToSelfContainedHTML(&image, g_cfg);
      CHECK_FALSE(html.Contains(wxS("onerror")));
      CHECK_FALSE(html.Contains(wxS("..")));
    }
    CHECK(ImgCell(group.get(), g_cfg, data, wxS("jpeg")).GetExtension() == wxS("jpeg"));
  }

  GIVEN("a file name with characters special to HTML") {
#ifndef __WXMSW__ // where file names can't contain them
    BuildDocumentOnce();
    const wxString dir = MakeExportDir(wxS("html_special_name"));
    REQUIRE(g_ws->ExportToHTML(dir + wxS("/a<b>&c.html")));
    CHECK(ReadTextFile(dir + wxS("/a<b>&c.html"))
            .Contains(wxS("<title>a&lt;b&gt;&amp;c</title>")));
#endif
  }
}

//! The declarations of the first rule for \p selector in an exported page
static wxString CssRule(const wxString &html, const wxString &selector) {
  const wxString start = wxS("\n") + selector + wxS(" {\n");
  const auto from = html.find(start);
  REQUIRE(from != wxString::npos);
  const auto to = html.find(wxS("}"), from);
  REQUIRE(to != wxString::npos);
  return html.Mid(from + start.length(), to - from - start.length());
}

SCENARIO("The exported page uses the worksheet's fonts and colors (GH #2840)") {
  BuildDocumentOnce();
  const wxString dir = MakeExportDir(wxS("html_stylesheet"));
  // Puts the styles back in the end, whatever fails
  struct StyleGuard {
    TextStyle style;
    Style old;
    explicit StyleGuard(TextStyle s) : style(s), old(*g_cfg->GetStyle(s)) {}
    ~StyleGuard() { *g_cfg->GetWritableStyle(style) = old; }
  };
  const StyleGuard guards[] = {StyleGuard(TS_TEXT), StyleGuard(TS_SECTION),
                               StyleGuard(TS_TITLE), StyleGuard(TS_CODE_DEFAULT),
                               StyleGuard(TS_DOCUMENT_BACKGROUND)};
  *g_cfg->GetWritableStyle(TS_TEXT) = Style().FontSize(12);
  g_cfg->GetWritableStyle(TS_TEXT)->SetFontName(wxS("Text Font"));
  *g_cfg->GetWritableStyle(TS_SECTION) =
    Style().FontSize(18).Color(1, 2, 3).Italic().Underlined().Strikethrough();
  g_cfg->GetWritableStyle(TS_SECTION)->SetFontName(wxS("ExportNetFont"));
  g_cfg->GetWritableStyle(TS_TITLE)->SetFontName(wxS("a\"; } </style><script>\\"));
  *g_cfg->GetWritableStyle(TS_CODE_DEFAULT) = Style().FontSize(6).Bold();
  g_cfg->GetWritableStyle(TS_CODE_DEFAULT)->SetFontName(wxS("Code Font"));
  g_cfg->GetWritableStyle(TS_DOCUMENT_BACKGROUND)->SetColor(wxColour(4, 5, 6));

  REQUIRE(g_ws->ExportToHTML(dir + wxS("/doc.html")));
  wxString html = ReadTextFile(dir + wxS("/doc.html"));
  // The export writes the platform's line ends, once.
  CHECK_FALSE(html.Contains(wxS("\r\r")));
  html.Replace(wxS("\r\n"), wxS("\n"));

  const wxString body = CssRule(html, wxS("body"));
  CHECK(body.Contains(wxS("  font-family: \"Text Font\", ")));
  CHECK(body.Contains(wxS("  background-color: rgb(4, 5, 6);\n")));

  const wxString section = CssRule(html, wxS(".section"));
  CHECK(section.Contains(wxS("  font-family: \"ExportNetFont\", ")));
  CHECK(section.Contains(wxS("  color: rgb(1, 2, 3);\n")));
  // Relative to the text's size, so the reader's own setting still counts
  CHECK(section.Contains(wxS("  font-size: 1.50em;\n")));
  CHECK(section.Contains(wxS("  font-style: italic;\n")));
  CHECK(section.Contains(wxS("  text-decoration: underline line-through;\n")));
  CHECK_FALSE(section.Contains(wxS("font-weight")));

  const wxString code = CssRule(html, wxS(".input"));
  CHECK(code.Contains(wxS("  font-family: \"Code Font\", ")));
  CHECK(code.Contains(wxS("  font-size: 0.50em;\n")));
  CHECK(code.Contains(wxS("  font-weight: bold;\n")));

  // A font's name can't end the rule or the stylesheet.
  CHECK_FALSE(html.Contains(wxS("<script")));
  CHECK(html.Contains(wxS("font-family: \"a\\22 ; } \\3c /style\\3e \\3c script\\3e \\5c \", ")));

  // Every declaration ends in a semicolon and a line break. (A stray backslash
  // used to swallow the rule after the section's font.)
  for (const auto &rule : {body, section, code}) {
    INFO(rule);
    for (const auto &line : wxSplit(rule, wxS('\n'), wxS('\0')))
      CHECK((line.IsEmpty() || (line.StartsWith(wxS("  ")) && line.EndsWith(wxS(";")))));
  }
}

SCENARIO("The exported page is a light one even if the worksheet is dark") {
  BuildDocumentOnce();
  const wxString dir = MakeExportDir(wxS("html_dark"));
  const auto oldAppearance = g_cfg->GetAppearance();
  g_cfg->SetAppearance(Configuration::Appearance::dark);
  const wxColour background = g_cfg->GetStyle(TS_DOCUMENT_BACKGROUND)->GetColor();
  const bool exported = g_ws->ExportToHTML(dir + wxS("/doc.html"));
  g_cfg->SetAppearance(oldAppearance);
  REQUIRE(exported);
  REQUIRE(background.GetLuminance() < 0.5);
  wxString html = ReadTextFile(dir + wxS("/doc.html"));
  html.Replace(wxS("\r\n"), wxS("\n"));
  CHECK(CssRule(html, wxS("body")).Contains(wxS("background-color: rgb(255, 255, 255);")));
}

SCENARIO("A self-contained HTML export is a single file (GH #2266)") {
  BuildDocumentOnce();
  const Configuration::htmlExportFormat oldFormat =
    g_cfg->HTMLequationFormat();
  const bool oldSelfContained = g_cfg->HTMLExportSelfContained();
  const bool oldWxmx = g_cfg->ExportContainsWXMX();
  g_cfg->HTMLExportSelfContained(true);
  g_cfg->ExportContainsWXMX(true);

  // The image flavors are the ones that write files; a file name with a
  // space exercises the URL-encoding a linked export would apply to it.
  const Configuration::htmlExportFormat formats[] = {Configuration::bitmap,
                                                     Configuration::svg};
  for (const auto format : formats) {
    g_cfg->HTMLequationFormat(format);
    const wxString dir = MakeExportDir(
      format == Configuration::bitmap ? wxS("html_selfcontained_bitmap")
                                      : wxS("html_selfcontained_svg"));
    REQUIRE(g_ws->ExportToHTML(dir + wxS("/my doc.html")));

    THEN("only the .html file is written") {
      const auto snap = SnapshotDir(dir);
      REQUIRE(snap.size() == 1);
      REQUIRE(snap.count(wxS("my doc.html")) == 1);
      REQUIRE_FALSE(wxDirExists(dir + wxS("/my doc_htmlimg")));
    }
    THEN("every image is a data: URI and the stylesheet is inline") {
      const wxString html = ReadTextFile(dir + wxS("/my doc.html"));
      RequireContainsSentinels(html);
      REQUIRE(html.Contains(wxS("<style>")));
      const size_t imgs = CountOccurrences(html, wxS("<img "));
      REQUIRE(imgs > 0);
      REQUIRE(CountOccurrences(html, wxS("src=\"data:image/")) == imgs);
      REQUIRE_FALSE(html.Contains(wxS("_htmlimg")));
      RequireValidHtml(dir + wxS("/my doc.html"));
    }
    THEN("the .wxmx source is embedded under its real name") {
      const wxString html = ReadTextFile(dir + wxS("/my doc.html"));
      REQUIRE(html.Contains(wxS("href=\"data:application/zip;base64,UEsD")));
      REQUIRE(html.Contains(wxS("download=\"my doc.wxmx\"")));
    }
  }

  g_cfg->HTMLequationFormat(oldFormat);
  g_cfg->HTMLExportSelfContained(oldSelfContained);
  g_cfg->ExportContainsWXMX(oldWxmx);
}

/*! Compile an exported .tex with a LaTeX engine, when it is installed.

  The LaTeX export is assembled by string concatenation across ~30 ToTeX() cell
  methods, so a malformed macro or an unbalanced math mode is easy to introduce
  and invisible to the content assertions -- but it breaks the whole document.
  Actually compiling it is the real guard. We exercise both engine families,
  because the preamble branches on \ifPDFTeX: `pdflatex` (inputenc path) and
  `lualatex` (fontspec + unicode-math path). Optional: if the engine isn't on
  PATH (wxExecute returns -1) that engine is skipped so the suite still runs
  everywhere (e.g. CI without a TeX toolchain). The engine runs in the .tex's
  own directory so the relative <name>_img/ graphics paths resolve; a per-engine
  jobname keeps their aux/pdf outputs from clobbering each other.
*/
static void RequireTexCompiles(const wxString &texPath, const wxString &engine) {
  const wxFileName texFile(texPath);
  wxArrayString out, err;
  wxExecuteEnv env;
  env.cwd = texFile.GetPath();
  const wxString cmd = engine +
    wxS(" -interaction=nonstopmode -halt-on-error -jobname=out_") + engine +
    wxS(" \"") + texFile.GetFullName() + wxS("\"");
  const long rc = wxExecute(cmd, out, err, wxEXEC_SYNC, &env);
  if (rc < 0)
    return; // this engine not installed -> skip cleanly
  if (rc != 0) {
    INFO("engine: " << engine.ToStdString());
    for (const auto &line : out)
      INFO(line.ToStdString());
  }
  REQUIRE(rc == 0);
}

SCENARIO("TeX export succeeds, is deterministic and contains the document") {
  BuildDocumentOnce();

  const wxString dir1 = MakeExportDir(wxS("tex_run1"));
  const wxString dir2 = MakeExportDir(wxS("tex_run2"));
  REQUIRE(g_ws->ExportToTeX(dir1 + wxS("/doc.tex")));
  REQUIRE(g_ws->ExportToTeX(dir2 + wxS("/doc.tex")));

  THEN("both runs produce byte-identical file trees") {
    RequireIdenticalTrees(SnapshotDir(dir1), SnapshotDir(dir2));
  }

  THEN("the TeX file is a document and contains the content") {
    const wxString tex = ReadTextFile(dir1 + wxS("/doc.tex"));
    REQUIRE(tex.Contains(wxS("\\documentclass")));
    REQUIRE(tex.Contains(wxS("\\end{document}")));
    RequireContainsSentinels(tex);
    // A text cell's link is written verbatim as a \url{}, which needs the
    // url package (GH #2396).
    REQUIRE(tex.Contains(wxS("\\usepackage{url}")));
    REQUIRE(tex.Contains(wxS("\\url{https://example.org/a_b%20c?x=1&y=2#top}")));
  }

  THEN("non-math output is emitted as text, not forced through math mode") {
    const wxString tex = ReadTextFile(dir1 + wxS("/doc.tex"));
    // The warning is emitted as \texttt{...} text ...
    REQUIRE(tex.Contains(wxS("\\texttt{%error")));
    // ... without the old "escape out of and back into math mode" hack.
    REQUIRE_FALSE(tex.Contains(wxS("\\] \\texttt{%error")));
    // A plain text output line survives too.
    REQUIRE(tex.Contains(wxS("ExportNetTextOutput")));
  }

  THEN("strings are exported as text, inside an equation, too (GH #2708)") {
    const wxString tex = ReadTextFile(dir1 + wxS("/doc.tex"));
    // In math mode the spaces were dropped and every letter became a variable.
    REQUIRE(tex.Contains(
      wxS("\\text{\"GCL 2.6.14 git tag Version\\_{}2\\_{}6\\_{}15pre7\"}")));
    REQUIRE(tex.Contains(wxS("\\text{\"Submit bug reports by following the "
                             "'New issue' link on that page.\"}")));
    // A string of its own is text, too, and its special characters stay
    // characters: a "#" used to become \neq, and then a stray "\\#".
    REQUIRE(tex.Contains(
      wxS("\\text{\"ExportNetSpecial \\#{}1 a\\ensuremath{\\backslash}b "
          "\\textasciicircum{}x \\{y\\} 50\\%{} \\${}z \\&{} "
          "\\textasciitilde{}w\"}")));
  }

  THEN("2-D ASCII-art output keeps its alignment in a verbatim block") {
    const wxString tex = ReadTextFile(dir1 + wxS("/doc.tex"));
    REQUIRE(tex.Contains(wxS("\\begin{verbatim}")));
    REQUIRE(tex.Contains(wxS("\\end{verbatim}")));
    // The art is emitted character for character: the indentation that parks
    // the exponent above its base, and the fraction bar as plain ASCII hyphens
    // -- the parser turns "-" into a unicode minus for the screen, and a
    // unicode minus would abort the pdfTeX run.
    REQUIRE(tex.Contains(wxS("                        2")));
    REQUIRE(tex.Contains(wxS("    ExportNetAsciiArt x  + 1")));
    REQUIRE(tex.Contains(wxS("    ------------------------")));
    // Its label is written as coloured text rather than as an equation tag,
    // which would have left an empty numbered equation in front of the block.
    REQUIRE(tex.Contains(wxS("\\textcolor{labelcolor}{\\texttt{(\\%o11)}}")));
    REQUIRE_FALSE(tex.Contains(wxS("\\tag{%o11}")));
  }

  THEN("box-drawing characters in 2-D output become ASCII, column for column") {
    wxString tex = ReadTextFile(dir1 + wxS("/doc.tex"));
    // pdfLaTeX aborts on them, and the monospace font has none of them.
    tex.Replace(wxS("\r\n"), wxS("\n"));
    REQUIRE(tex.Contains(wxS("UnicodeArt +   + ____\n")));
    REQUIRE(tex.Contains(wxS("UnicodeArt | 1 | \\    /\n")));
    REQUIRE(tex.Contains(wxS("UnicodeArt | - |  >   |\n")));
    REQUIRE(tex.Contains(wxS("UnicodeArt | 2 | /    /\n")));
    REQUIRE(tex.Contains(wxS("UnicodeArt +   + ---- +\n")));
  }

  THEN("the worksheet itself is carried inside the PDF") {
    // The .tex only says \attachfile; whether anything actually reaches the
    // PDF is decided by the LaTeX run, so this asks the finished PDF rather
    // than the source. Skipped where the tools are absent, like the compile
    // check below.
    const bool wanted = g_cfg->ExportContainsWXMX();
    g_cfg->ExportContainsWXMX(true);
    const wxString dir = MakeExportDir(wxS("tex_attach"));
    REQUIRE(g_ws->ExportToTeX(dir + wxS("/doc.tex")));
    g_cfg->ExportContainsWXMX(wanted);

    // The worksheet is written beside the .tex, which is where LaTeX looks.
    REQUIRE(wxFileExists(dir + wxS("/doc.wxmx")));

    const wxString tex = ReadTextFile(dir + wxS("/doc.tex"));
    REQUIRE(tex.Contains(wxS("\\usepackage{attachfile2}")));
    REQUIRE(tex.Contains(wxS("\\attachfile")));

    RequireTexCompiles(dir + wxS("/doc.tex"), wxS("pdflatex"));
    const wxString pdf = dir + wxS("/out_pdflatex.pdf");
    if (wxFileExists(pdf)) {
      wxArrayString out, err;
      if (wxExecute(wxS("pdfdetach -list \"") + pdf + wxS("\""), out, err,
                    wxEXEC_SYNC) == 0) {
        wxString listing;
        for (const auto &line : out)
          listing += line + wxS("\n");
        INFO(listing.ToStdString());
        REQUIRE(listing.Contains(wxS("doc.wxmx")));
      }
    }
  }

  THEN("the exported LaTeX compiles under both engine families") {
    // pdfTeX (inputenc path) and a Unicode engine (fontspec + unicode-math
    // path); each is skipped if that binary isn't installed.
    RequireTexCompiles(dir1 + wxS("/doc.tex"), wxS("pdflatex"));
    RequireTexCompiles(dir1 + wxS("/doc.tex"), wxS("lualatex"));
  }
}

/*! Compiles an exported Typst document, if the typst compiler is installed.

  Skipped where it isn't, like the LaTeX check above.
*/
static void RequireTypstCompiles(const wxString &typPath) {
  const wxFileName typFile(typPath);
  wxArrayString out, err;
  wxExecuteEnv env;
  env.cwd = typFile.GetPath();
  const long rc = wxExecute(wxS("typst compile \"") + typFile.GetFullName() +
                              wxS("\" out_typst.pdf"),
                            out, err, wxEXEC_SYNC, &env);
  if (rc < 0)
    return; // typst not installed -> skip cleanly
  // Collected first: an INFO() only lasts until the end of its block
  wxString messages;
  for (const auto &line : err)
    messages += line + wxS("\n");
  INFO(messages.ToStdString());
  REQUIRE(rc == 0);
}

SCENARIO("Typst export succeeds, is deterministic and contains the document") {
  BuildDocumentOnce();

  const wxString dir1 = MakeExportDir(wxS("typst_run1"));
  const wxString dir2 = MakeExportDir(wxS("typst_run2"));
  REQUIRE(g_ws->ExportToTypst(dir1 + wxS("/doc.typ")));
  REQUIRE(g_ws->ExportToTypst(dir2 + wxS("/doc.typ")));

  THEN("both runs produce byte-identical file trees") {
    RequireIdenticalTrees(SnapshotDir(dir1), SnapshotDir(dir2));
  }

  // wxTextOutputStream writes the platform's line ends (\r\n on Windows);
  // the expectations below are written with \n.
  wxString typ = ReadTextFile(dir1 + wxS("/doc.typ"));
  typ.Replace(wxS("\r\n"), wxS("\n"));
  INFO(typ.ToStdString());

  THEN("the document defines its helpers and contains the content") {
    REQUIRE(typ.Contains(wxS("#let wxinput(label, body)")));
    REQUIRE(typ.Contains(wxS("#let wxoutput(label, body)")));
    RequireContainsSentinels(typ);
    REQUIRE(typ.Contains(wxS("= ExportNetSectionHeading")));
    REQUIRE(typ.Contains(wxS("```maxima\nfactor(xexportnet^2-1);\n```")));
    // The link is a #link() with the address unescaped (GH #2396)
    REQUIRE(typ.Contains(
      wxS("#link(\"https://example.org/a_b%20c?x=1&y=2#top\")")));
  }

  THEN("non-math output is text, and a warning is red") {
    REQUIRE(typ.Contains(wxS("#text(fill: red)[ExportNetWarning: replaced a &"
                             " b \\< c]")));
    REQUIRE(typ.Contains(wxS("#wxoutput[(%o9)][\"ExportNetString value\"]")));
  }

  THEN("2-D ASCII art keeps its alignment in a raw block") {
    REQUIRE(typ.Contains(wxS("#wxoutput[(%o11)][```\n"
                             "                        2\n"
                             "    ExportNetAsciiArt x  + 1\n")));
  }

  THEN("every image the document names was written") {
    size_t images = 0;
    for (size_t pos = typ.find(wxS("image(\"")); pos != wxString::npos;
         pos = typ.find(wxS("image(\""), pos + 1)) {
      const size_t start = pos + 7;
      const wxString file = typ.Mid(start, typ.find(wxS("\""), start) - start);
      INFO(file.ToStdString());
      REQUIRE(wxFileExists(dir1 + wxS("/") + file));
      images++;
    }
    INFO("images: " << images);
  }

  THEN("the document compiles") {
    RequireTypstCompiles(dir1 + wxS("/doc.typ"));
  }
}

SCENARIO("Batch (.mac) and .wxm export succeed, are deterministic and complete") {
  BuildDocumentOnce();

  for (const wxStringCharType *ext : {wxS("mac"), wxS("wxm")}) {
    const wxString name = wxString(wxS("doc.")) + ext;
    const wxString dir1 = MakeExportDir(wxString(wxS("mac_run1_")) + ext);
    const wxString dir2 = MakeExportDir(wxString(wxS("mac_run2_")) + ext);
    REQUIRE(g_ws->ExportToMAC(dir1 + wxS("/") + name));
    REQUIRE(g_ws->ExportToMAC(dir2 + wxS("/") + name));

    THEN((wxString(wxS("the .")) + ext +
          wxS(" export is deterministic and complete")).ToStdString()) {
      RequireIdenticalTrees(SnapshotDir(dir1), SnapshotDir(dir2));
      const wxString mac = ReadTextFile(dir1 + wxS("/") + name);
      // The wxMaxima version header is a .wxm-only feature: a .mac is the
      // user's own Maxima program and gets no line it didn't have (GH #2353).
      REQUIRE(mac.Contains(wxS("Created with wxMaxima")) ==
              (wxString(ext) == wxS("wxm")));
      REQUIRE(mac.Contains(wxS("xexportnet")));
      // Comment-type cells survive as maxima comments in both flavors.
      REQUIRE(mac.Contains(kTextSentinel));
    }
  }
}

SCENARIO("The selection-to-string converters are deterministic and complete") {
  BuildDocumentOnce();
  g_ws->SetSelection(g_ws->GetTree(), g_ws->GetLastCellInWorksheet());

  THEN("GetString returns the whole selection, stably") {
    const wxString s1 = g_ws->GetString(true);
    const wxString s2 = g_ws->GetString(true);
    REQUIRE(s1 == s2);
    REQUIRE(s1.Contains(wxS("xexportnet")));
  }

  THEN("ConvertSelectionToMathML is stable and produces math markup") {
    const wxString m1 = g_ws->ConvertSelectionToMathML();
    const wxString m2 = g_ws->ConvertSelectionToMathML();
    REQUIRE(m1 == m2);
    REQUIRE(m1.Contains(wxS("<math")));
  }

  THEN("CanCopyAsMathML offers MathML only for selections with real math") {
    // Selecting whole GroupCells or an in-output text message must not offer
    // MathML; selecting a code cell's math output must. (A whole-GroupCell
    // selection serializes to empty MathML -- GroupCell has no ToMathML -- so
    // the offer is judged on in-output selections, which is the useful case.)
    bool mathOutputOffered = false;
    GroupCell *warn = nullptr;
    for (GroupCell *g = g_ws->GetTree(); g != nullptr; g = g->GetNext()) {
      if (g->GetEditable() &&
          g->GetEditable()->ToString().Contains(wxS("warnexample")))
        warn = g;
      // Select this cell's whole output (label .. last output cell).
      Cell *out = g->GetLabel();
      if (out == nullptr)
        continue;
      Cell *outEnd = out;
      while (outEnd->GetNext() != nullptr)
        outEnd = outEnd->GetNext();
      g_ws->SetSelection(out, outEnd);
      if (g_ws->CanCopyAsMathML())
        mathOutputOffered = true;
    }
    // At least one corpus cell has genuine math output.
    REQUIRE(mathOutputOffered);

    // The plain-text warning output serializes to <mo>/<mtext> only, so it
    // must never offer MathML.
    REQUIRE(warn != nullptr);
    Cell *wout = warn->GetLabel();
    REQUIRE(wout != nullptr);
    g_ws->SetSelection(wout, wout);
    REQUIRE_FALSE(g_ws->CanCopyAsMathML());
  }

  THEN("the RTF frame is stable and well-formed") {
    const wxString start = g_ws->RTFStart();
    const wxString end = g_ws->RTFEnd();
    REQUIRE(start.StartsWith(wxS("{\\rtf")));
    REQUIRE(end.Contains(wxS("}")));
    REQUIRE(start == g_ws->RTFStart());
  }

  g_ws->ClearSelection();
}

SCENARIO("Per-cell output export writes one image file per selected output") {
  BuildDocumentOnce();
  g_ws->SetSelection(g_ws->GetTree(), g_ws->GetLastCellInWorksheet());

  for (const bool svg : {true, false}) {
    const wxString dir =
      MakeExportDir(svg ? wxS("outimg_svg") : wxS("outimg_png"));
    const int written = g_ws->ExportSelectionOutputToDir(dir, svg);

    THEN("one non-empty file of the requested type is written per output") {
      REQUIRE(written > 0);
      const auto snap = SnapshotDir(dir);
      // Exactly one file per exported output (names are de-duplicated).
      REQUIRE(snap.size() == static_cast<size_t>(written));
      const wxString ext = svg ? wxS(".svg") : wxS(".png");
      for (const auto &entry : snap) {
        INFO("file: " << entry.first.ToStdString());
        REQUIRE(entry.first.EndsWith(ext));
        REQUIRE_FALSE(entry.second.empty());
      }
    }
  }

  g_ws->ClearSelection();
}

SCENARIO("wxoutputtofile() picks the format by the file's extension") {
  using WorksheetExport::OutputFileFormat;
  using WorksheetExport::OutputFileFormatFor;
  REQUIRE(OutputFileFormatFor(wxS("a.png")) == OutputFileFormat::png);
  REQUIRE(OutputFileFormatFor(wxS("/x/a.PNG")) == OutputFileFormat::png);
  REQUIRE(OutputFileFormatFor(wxS("a.jpg")) == OutputFileFormat::jpeg);
  REQUIRE(OutputFileFormatFor(wxS("a.JPEG")) == OutputFileFormat::jpeg);
  REQUIRE(OutputFileFormatFor(wxS("a.bmp")) == OutputFileFormat::bmp);
  REQUIRE(OutputFileFormatFor(wxS("a.xpm")) == OutputFileFormat::xpm);
  REQUIRE(OutputFileFormatFor(wxS("a.svg")) == OutputFileFormat::svg);
  REQUIRE(OutputFileFormatFor(wxS("a.pdf")) ==
          (Pdfout::Available() ? OutputFileFormat::pdf
                               : OutputFileFormat::unknown));
#if wxUSE_ENH_METAFILE
  REQUIRE(OutputFileFormatFor(wxS("a.emf")) == OutputFileFormat::emf);
#else
  REQUIRE(OutputFileFormatFor(wxS("a.emf")) == OutputFileFormat::unknown);
#endif
  // No extension, an unknown one, or a dot in a directory name only
  REQUIRE(OutputFileFormatFor(wxS("a")) == OutputFileFormat::unknown);
  REQUIRE(OutputFileFormatFor(wxS("a.docx")) == OutputFileFormat::unknown);
  REQUIRE(OutputFileFormatFor(wxS("a.svg/b")) == OutputFileFormat::unknown);
}

//! The first group cell of the worksheet that has output, and one without
static void FindGroupsWithAndWithoutOutput(GroupCell **with,
                                           GroupCell **without) {
  *with = nullptr;
  *without = nullptr;
  for (auto &group : OnList(g_ws->GetTree())) {
    if ((group.GetLabel() != nullptr) && (*with == nullptr) &&
        (group.GetGroupType() == GC_TYPE_CODE))
      *with = &group;
    if ((group.GetLabel() == nullptr) && (*without == nullptr))
      *without = &group;
  }
}

//! The first bytes of a file
static std::string FileStart(const wxString &path, std::size_t length) {
  return ReadBinaryFile(path).substr(0, length);
}

SCENARIO("wxoutputtofile() writes a cell's output into a file") {
  BuildDocumentOnce();
  GroupCell *withOutput = nullptr;
  GroupCell *withoutOutput = nullptr;
  FindGroupsWithAndWithoutOutput(&withOutput, &withoutOutput);
  REQUIRE(withOutput != nullptr);
  REQUIRE(withoutOutput != nullptr);
  const wxString dir = MakeExportDir(wxS("outputtofile"));
  using WorksheetExport::OutputFileResult;

  WHEN("it is written as a bitmap, an SVG or a PDF") {
    // file name -> what the file has to start with
    std::vector<std::pair<wxString, std::string>> files = {
      {wxS("out.png"), std::string("\x89PNG", 4)},
      {wxS("out.JPG"), std::string("\xFF\xD8", 2)},
      {wxS("out.bmp"), std::string("BM")},
      {wxS("out.svg"), std::string("<?xml")}};
    if (Pdfout::Available())
      files.emplace_back(wxS("out.pdf"), std::string("%PDF-"));
    for (const auto &file : files) {
      const wxString path = dir + wxS("/") + file.first;
      wxRemoveFile(path);
      INFO("file: " << file.first.utf8_string());
      // The file is there, in that format...
      REQUIRE(g_ws->ExportOutputToFile(withOutput, path, 0) ==
              OutputFileResult::ok);
      REQUIRE(wxFileExists(path));
      REQUIRE(FileStart(path, file.second.size()) == file.second);
      // ...and there is no "out.JPG.png" next to it
      REQUIRE_FALSE(wxFileExists(path + wxS(".png")));
    }
  }

  WHEN("an SVG is written") {
    const wxString path = dir + wxS("/content.svg");
    REQUIRE(g_ws->ExportOutputToFile(withOutput, path, 0) ==
            OutputFileResult::ok);
    THEN("it is a whole SVG document") {
      const wxString svg = ReadTextFile(path);
      REQUIRE(svg.Contains(wxS("<svg")));
      REQUIRE(svg.Contains(wxS("</svg>")));
    }
  }

  WHEN("it is copied without its labels (showlabels=false)") {
    Cell *const output = withOutput->GetLabel();
    REQUIRE(output != nullptr);
    const auto withLabels = WorksheetExport::CopyOutput(output, true);
    const auto withoutLabels = WorksheetExport::CopyOutput(output, false);
    REQUIRE(withLabels);
    REQUIRE(withoutLabels);
    // Labels, and the cells after them that start a result
    std::size_t labelCount = 0;
    std::size_t resultsAfterLabels = 0;
    bool afterLabel = false;
    for (const Cell &cell : OnList(withLabels.get())) {
      const bool isLabel = dynamic_cast<const LabelCell *>(&cell) != nullptr;
      if (afterLabel && !isLabel)
        ++resultsAfterLabels;
      afterLabel = isLabel && cell.HasHardLineBreak();
      if (isLabel)
        ++labelCount;
    }
    std::size_t withoutCount = 0;
    std::size_t hardBreaks = 0;
    bool anyLabel = false;
    for (const Cell &cell : OnList(withoutLabels.get())) {
      ++withoutCount;
      anyLabel = anyLabel || (dynamic_cast<const LabelCell *>(&cell) != nullptr);
      if (cell.HasHardLineBreak())
        ++hardBreaks;
    }
    std::size_t withCount = 0;
    for (const Cell &cell : OnList(withLabels.get())) {
      (void)cell;
      ++withCount;
    }
    THEN("the labels, and only they, are gone") {
      REQUIRE(labelCount > 0);
      REQUIRE_FALSE(anyLabel);
      REQUIRE(withoutCount == withCount - labelCount);
    }
    THEN("every result still starts a line of its own") {
      REQUIRE(hardBreaks >= resultsAfterLabels);
    }
    THEN("the file is written") {
      const wxString path = dir + wxS("/nolabels.svg");
      REQUIRE(g_ws->ExportOutputToFile(withOutput, path, 0, false) ==
              OutputFileResult::ok);
      const wxString svg = ReadTextFile(path);
      REQUIRE(svg.Contains(wxS("</svg>")));
    }
  }

  WHEN("a bitmap is written at twice the scale") {
    const wxString small = dir + wxS("/scale1.png");
    const wxString big = dir + wxS("/scale2.png");
    REQUIRE(g_ws->ExportOutputToFile(withOutput, small, 1) ==
            OutputFileResult::ok);
    REQUIRE(g_ws->ExportOutputToFile(withOutput, big, 2) ==
            OutputFileResult::ok);
    THEN("it is about twice as wide") {
      wxImage smallImg(small);
      wxImage bigImg(big);
      REQUIRE(smallImg.IsOk());
      REQUIRE(bigImg.IsOk());
      // Not exactly twice: text doesn't scale linearly (hinting and the
      // rounding of every glyph advance to whole pixels differ between font
      // sizes), which made one CI runner's output 934 px instead of 916.
      // Five percent still tells scale 2 from scale 1 or 3.
      const double ratio = static_cast<double>(bigImg.GetWidth()) /
                           static_cast<double>(smallImg.GetWidth());
      REQUIRE(ratio >= 1.9);
      REQUIRE(ratio <= 2.1);
    }
  }

  WHEN("a bitmap is written with a width in pixels") {
    const wxString path = dir + wxS("/width.png");
    wxRemoveFile(path);
    for (const int width : {150, 300, 1234}) {
      INFO("width: " << width);
      REQUIRE(g_ws->ExportOutputToFile(withOutput, path, 0, true, width) ==
              OutputFileResult::ok);
      wxImage img(path);
      REQUIRE(img.IsOk());
      // Exactly: the file is for a page or a web page that asked for it
      REQUIRE(img.GetWidth() == width);
    }
  }

  WHEN("an SVG is written with a width in pixels") {
    const wxString path = dir + wxS("/width.svg");
    REQUIRE(g_ws->ExportOutputToFile(withOutput, path, 0, true, 600) ==
            OutputFileResult::ok);
    // The width a browser shows an SVG at is its width attribute, which
    // wxSVGFileDC writes in centimetres: width="15.88cm"
    const wxString svg = ReadTextFile(path);
    const int start = svg.Find(wxS(" width=\""));
    REQUIRE(start != wxNOT_FOUND);
    double cm = 0;
    REQUIRE(svg.Mid(start + 8).BeforeFirst(wxS('c')).ToCDouble(&cm));
    THEN("it is shown that many CSS pixels (96 per inch) wide") {
      // Up to the rounding of the centimetres to two places
      REQUIRE(cm / 2.54 * 96 == Approx(600).margin(1));
    }
  }

  WHEN("the extension names no format wxMaxima can write") {
    const wxString path = dir + wxS("/out.docx");
    wxRemoveFile(path);
    THEN("nothing is written") {
      REQUIRE(g_ws->ExportOutputToFile(withOutput, path, 0) ==
              OutputFileResult::unknownFormat);
      REQUIRE_FALSE(wxFileExists(path));
      REQUIRE_FALSE(wxFileExists(path + wxS(".png")));
    }
  }

  WHEN("the cell has no output") {
    const wxString path = dir + wxS("/nothing.png");
    wxRemoveFile(path);
    THEN("nothing is written") {
      REQUIRE(g_ws->ExportOutputToFile(withoutOutput, path, 0) ==
              OutputFileResult::noOutput);
      REQUIRE(g_ws->ExportOutputToFile(nullptr, path, 0) ==
              OutputFileResult::noOutput);
      REQUIRE_FALSE(wxFileExists(path));
    }
  }

  WHEN("the directory doesn't exist") {
    const wxString path = dir + wxS("/no/such/dir/out.png");
    THEN("it says that it failed") {
      wxLogNull noLog; // wxImage::SaveFile() complains, too
      REQUIRE(g_ws->ExportOutputToFile(withOutput, path, 0) ==
              OutputFileResult::failed);
    }
  }
}

//! Code cells: two results, (%o1) x^2 and (%o2) a 2x2 matrix; the matrix
//! alone; x^2 alone
static const wxStringCharType *const kTwoResultsXml = wxS(
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
  "<wxMaximaDocument version=\"1.5\" zoom=\"100\">\n"
  "<cell type=\"code\">\n"
  "<input><editor type=\"input\"><line>x^2;matrix([1,2],[3,4]);</line>"
  "</editor></input>\n"
  "<output>\n"
  "<mth><lbl altCopy=\"(%o1)\">(%o1) </lbl><e><v>x</v><n>2</n></e>"
  "<lbl altCopy=\"(%o2)\">(%o2) </lbl><tb><mtr><mtd><n>1</n></mtd>"
  "<mtd><n>2</n></mtd></mtr><mtr><mtd><n>3</n></mtd><mtd><n>4</n></mtd>"
  "</mtr></tb></mth>\n"
  "</output>\n"
  "</cell>\n"
  "<cell type=\"code\">\n"
  "<input><editor type=\"input\"><line>matrix([1,2],[3,4]);</line>"
  "</editor></input>\n"
  "<output>\n"
  "<mth><lbl altCopy=\"(%o3)\">(%o3) </lbl><tb><mtr><mtd><n>1</n></mtd>"
  "<mtd><n>2</n></mtd></mtr><mtr><mtd><n>3</n></mtd><mtd><n>4</n></mtd>"
  "</mtr></tb></mth>\n"
  "</output>\n"
  "</cell>\n"
  "<cell type=\"code\">\n"
  "<input><editor type=\"input\"><line>x^2;</line></editor></input>\n"
  "<output>\n"
  "<mth><lbl altCopy=\"(%o4)\">(%o4) </lbl><e><v>x</v><n>2</n></e></mth>\n"
  "</output>\n"
  "</cell>\n"
  "</wxMaximaDocument>\n");

//! How often needle occurs in haystack
static int Occurrences(const wxString &haystack, const wxString &needle) {
  int count = 0;
  for (std::size_t pos = haystack.find(needle); pos != wxString::npos;
       pos = haystack.find(needle, pos + needle.Length()))
    ++count;
  return count;
}

SCENARIO("wxoutputtofile() writes the text formats of the Copy as menu") {
  BuildDocumentOnce();
  GroupCell *const before = g_ws->GetLastCellInWorksheet();
  g_ws->InsertGroupCells(ParseXmlString(kTwoResultsXml), before);
  g_ws->RecalculateIfNeeded();
  GroupCell *const twoResults = before->GetNext();
  REQUIRE(twoResults != nullptr);
  GroupCell *const matrixOnly = twoResults->GetNext();
  REQUIRE(matrixOnly != nullptr);
  GroupCell *const noMatrix = matrixOnly->GetNext();
  REQUIRE(noMatrix != nullptr);
  const wxString dir = MakeExportDir(wxS("outputtofile_text"));
  using WorksheetExport::OutputFileResult;

  const auto write = [&](GroupCell *group, const wxString &name,
                         bool labels = true) {
    const wxString path = dir + wxS("/") + name;
    wxRemoveFile(path);
    INFO("file: " << name.utf8_string());
    REQUIRE(g_ws->ExportOutputToFile(group, path, 0, labels) ==
            OutputFileResult::ok);
    return ReadTextFile(path);
  };

  WHEN("it is written as LaTeX") {
    THEN("each result is an equation of its own, labels or not") {
      const wxString tex = write(twoResults, wxS("out.tex"));
      REQUIRE(tex.StartsWith(wxS("\\[")));
      REQUIRE(Occurrences(tex, wxS("\\[")) == 2);
      REQUIRE(Occurrences(tex, wxS("\\]")) == 2);
      REQUIRE(tex.Contains(wxS("%o1")));
      const wxString noLabels = write(twoResults, wxS("nolabels.tex"), false);
      REQUIRE(Occurrences(noLabels, wxS("\\[")) == 2);
      REQUIRE(Occurrences(noLabels, wxS("\\]")) == 2);
      REQUIRE_FALSE(noLabels.Contains(wxS("%o1")));
    }
  }
  WHEN("it is written as plain text") {
    THEN("it is what Copy as plain text makes of it, a line per result") {
      const wxString text = write(twoResults, wxS("out.txt"));
      REQUIRE(text.Contains(wxS("(%o1)")));
      REQUIRE(text.Contains(wxS("x^2")));
      const wxString noLabels = write(twoResults, wxS("nolabels.txt"), false);
      REQUIRE_FALSE(noLabels.Contains(wxS("(%o")));
      REQUIRE(noLabels.StartsWith(wxS("x^2\nmatrix(")));
    }
  }
  WHEN("it is written as Typst, Octave/Matlab, MathML, RTF or HTML") {
    REQUIRE(write(twoResults, wxS("out.typ")).StartsWith(wxS("$ ")));
    REQUIRE(write(twoResults, wxS("out.m")).Contains(wxS("x^2")));
    REQUIRE(write(twoResults, wxS("out.mml")).Contains(wxS("<math")));
    REQUIRE(write(twoResults, wxS("out.rtf")).StartsWith(wxS("{\\rtf")));
    const wxString html = write(twoResults, wxS("out.html"));
    REQUIRE(html.Contains(wxS("<html")));
    REQUIRE(html.Contains(wxS("</html>")));
  }
  WHEN("it is written as CSV") {
    THEN("the one matrix in the output is written as its values") {
      const wxString d = WorksheetExport::CSVDelimiter();
      for (GroupCell *group : {matrixOnly, twoResults}) {
        const wxString csv = write(group, wxS("matrix.csv"));
        REQUIRE(csv.Contains(wxS("1") + d + wxS("2")));
        REQUIRE(csv.Contains(wxS("3") + d + wxS("4")));
        REQUIRE_FALSE(csv.Contains(wxS("%o")));
        REQUIRE_FALSE(csv.Contains(wxS("x")));
      }
    }
    THEN("an output without a matrix is refused, and nothing is written") {
      const wxString path = dir + wxS("/none.csv");
      wxRemoveFile(path);
      REQUIRE(g_ws->ExportOutputToFile(noMatrix, path, 0) ==
              OutputFileResult::notAMatrix);
      REQUIRE_FALSE(wxFileExists(path));
    }
  }
  WHEN("an output that isn't an animation is written as GIF") {
    const wxString path = dir + wxS("/out.gif");
    wxRemoveFile(path);
    REQUIRE(g_ws->ExportOutputToFile(twoResults, path, 0) ==
            OutputFileResult::notAnAnimation);
    REQUIRE_FALSE(wxFileExists(path));
  }
}

SCENARIO("An animation exports to LaTeX as \\animategraphics and compiles") {
  // A small multi-frame GIF, loaded into an AnimationCell the way an exported
  // slideshow would be.
  const wxString gif =
    wxFileName(wxString(wxS(WXM_TESTFILES_DIR)), wxS("anim3frames.gif"))
      .GetFullPath();
  REQUIRE(wxFileExists(gif));
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE);
  AnimationCell anim(group.get(), g_cfg, gif, /*remove=*/false);
  REQUIRE(anim.Length() == 3);

  const wxString dir = MakeExportDir(wxS("anim"));
  std::size_t counter = 0;
  const wxString tex = GroupCell::ToTeXAnimation(&anim, dir + wxS("/doc_img"),
                                                 wxS("doc"), &counter);

  THEN("it emits \\animategraphics over all frames and writes the frames") {
    REQUIRE(tex.Contains(wxS("\\animategraphics")));
    REQUIRE(tex.Contains(wxS("{0}{2}"))); // 3 frames -> indices 0..2
    for (int i = 0; i < 3; i++)
      REQUIRE(wxFileExists(
        dir + wxString::Format(wxS("/doc_img/doc_1_frame_%d.png"), i)));
  }

  THEN("the \\animategraphics compiles with the animate package") {
    const wxString docTex = dir + wxS("/anim.tex");
    wxFFile f(docTex, wxS("wb"));
    REQUIRE(f.IsOpened());
    REQUIRE(f.Write(wxS("\\documentclass{article}\n\\usepackage{graphicx}\n"
                        "\\usepackage{animate}\n\\begin{document}\n") +
                      tex + wxS("\n\\end{document}\n"),
                    wxConvUTF8));
    f.Close();
    RequireTexCompiles(docTex, wxS("pdflatex"));
  }
}

SCENARIO("An animation exports to HTML as an animated PNG") {
  // Same fixture as above. The HTML export used to write animations as GIF,
  // which drops colours and the alpha channel; every current browser plays
  // APNG, and an older one still shows its default image.
  const wxString gif =
    wxFileName(wxString(wxS(WXM_TESTFILES_DIR)), wxS("anim3frames.gif"))
      .GetFullPath();
  REQUIRE(wxFileExists(gif));
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE);
  AnimationCell anim(group.get(), g_cfg, gif, /*remove=*/false);
  REQUIRE(anim.Length() == 3);

  const wxString html = WorksheetExport::OutputToSelfContainedHTML(&anim, g_cfg);

  THEN("it is embedded as an image/png, not as a gif") {
    REQUIRE(html.Contains(wxS("src=\"data:image/png;base64,")));
    REQUIRE_FALSE(html.Contains(wxS("image/gif")));
  }
  THEN("the embedded PNG is animated") {
    const wxString marker = wxS("src=\"data:image/png;base64,");
    const int start = html.Find(marker);
    REQUIRE(start != wxNOT_FOUND);
    const wxString rest = html.Mid(start + marker.Length());
    const wxString b64 = rest.Left(rest.Find(wxS('"')));
    const wxMemoryBuffer png = wxBase64Decode(b64);
    const std::string bytes(static_cast<const char *>(png.GetData()),
                            png.GetDataLen());
    REQUIRE(bytes.size() > 8);
    REQUIRE(bytes.compare(0, 8, "\x89PNG\r\n\x1a\n") == 0);
    // acTL must come before the image data for a browser to animate it.
    const auto actl = bytes.find("acTL");
    REQUIRE(actl != std::string::npos);
    REQUIRE(actl < bytes.find("IDAT"));
  }
}

SCENARIO("An SVG image exports to LaTeX as a PNG TeX can include") {
  // An SVG plot (wxMaxima's default where LunaSVG renders text) or an SVG
  // image the user inserted used to be written as .svgz, which no TeX engine
  // can include: "File `doc_img/doc_1' not found".
  const char svg[] =
    "<?xml version=\"1.0\"?>"
    "<svg width=\"40\" height=\"20\" viewBox=\"0 0 40 20\" "
    "xmlns=\"http://www.w3.org/2000/svg\">"
    "<rect x=\"10\" y=\"5\" width=\"20\" height=\"10\" fill=\"#ff0000\"/></svg>";
  wxMemoryOutputStream mstream;
  {
    wxZlibOutputStream zstream(mstream, wxZ_BEST_COMPRESSION, wxZLIB_GZIP);
    zstream.Write(svg, sizeof(svg) - 1);
  }
  wxMemoryBuffer svgz;
  svgz.AppendData(mstream.GetOutputStreamBuffer()->GetBufferStart(),
                  mstream.GetOutputStreamBuffer()->GetBufferSize());
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE);
  ImgCell img(group.get(), g_cfg, svgz, wxS("svgz"));

  const wxString dir = MakeExportDir(wxS("svgimg"));
  std::size_t counter = 0;
  const wxString tex = GroupCell::ToTeXImage(&img, dir + wxS("/doc_img"),
                                             wxS("doc"), &counter);
  INFO(tex.ToStdString());

  THEN("a PNG is written instead of the .svgz") {
    REQUIRE(tex.Contains(wxS("doc_img/doc_1")));
    REQUIRE(wxFileExists(dir + wxS("/doc_img/doc_1.png")));
    REQUIRE_FALSE(wxFileExists(dir + wxS("/doc_img/doc_1.svgz")));
    wxImage png;
    REQUIRE(png.LoadFile(dir + wxS("/doc_img/doc_1.png"), wxBITMAP_TYPE_PNG));
    REQUIRE(png.GetWidth() > 0);
  }

  THEN("the document compiles") {
    const wxString docTex = dir + wxS("/doc.tex");
    wxFFile f(docTex, wxS("wb"));
    REQUIRE(f.IsOpened());
    REQUIRE(f.Write(wxS("\\documentclass{article}\n\\usepackage{graphicx}\n"
                        "\\begin{document}\n") +
                      tex + wxS("\n\\end{document}\n"),
                    wxConvUTF8));
    f.Close();
    RequireTexCompiles(docTex, wxS("pdflatex"));
  }
}

SCENARIO("A slideshow Maxima asks to save as a gif is saved (GH #2361)") {
  // What with_slider_draw_bare(..., file_name=...) sends: the frames as
  // usual, plus the gif file wxMaxima is to assemble them into.
  const wxString dir = MakeExportDir(wxS("gifFile"));
  wxString frames;
  const unsigned char shades[] = {0, 128, 255};
  for (int i = 0; i < 3; i++) {
    wxImage frame(40, 30);
    frame.SetRGB(wxRect(0, 0, 40, 30), shades[i], 0, 255 - shades[i]);
    const wxString name = dir + wxString::Format(wxS("/frame%d.png"), i);
    REQUIRE(frame.SaveFile(name, wxBITMAP_TYPE_PNG));
    frames += name + wxS(";");
  }
  const wxString gif = dir + wxS("/anim.gif");
  wxRemoveFile(gif);

  MathParser parser(g_cfg);
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE);
  parser.SetGroup(group.get());
  auto cell = parser.ParseLine(wxS("<mth><slide running=\"false\" gifFile=\"") +
                               gif + wxS("\">") + frames + wxS("</slide></mth>"));
  REQUIRE(cell != nullptr);
  auto *anim = dynamic_cast<AnimationCell *>(cell.get());
  REQUIRE(anim != nullptr);
  REQUIRE(anim->Length() == 3);

  THEN("the gif file exists and holds every frame") {
    REQUIRE(wxFileExists(gif));
    CHECK(wxImage::GetImageCount(gif, wxBITMAP_TYPE_GIF) == 3);
  }
  THEN("the request isn't saved with the worksheet, so reopening it won't "
       "write the file again") {
    CHECK_FALSE(static_cast<const Cell *>(anim)->ToXML().Contains(wxS("gifFile")));
  }
}

SCENARIO("A worksheet can't make wxMaxima write a gif anywhere") {
  // The gifFile attribute is a request from Maxima. In a worksheet file, or
  // in the XML on the clipboard, it would let whoever wrote the file
  // overwrite any file the user can write to.
  const wxString dir = MakeExportDir(wxS("gifFileFromWorksheet"));
  wxString frames;
  for (int i = 0; i < 2; i++) {
    wxImage frame(20, 20);
    const wxString name = dir + wxString::Format(wxS("/frame%d.png"), i);
    REQUIRE(frame.SaveFile(name, wxBITMAP_TYPE_PNG));
    frames += name + wxS(";");
  }
  const wxString victim = dir + wxS("/victim.txt");
  {
    wxFFile f(victim, wxS("wb"));
    REQUIRE(f.IsOpened());
    REQUIRE(f.Write(wxS("precious")));
  }
  const wxString slide = wxS("<slide running=\"false\" gifFile=\"") + victim +
    wxS("\">") + frames + wxS("</slide>");

  WHEN("the slideshow is read from a worksheet's XML") {
    MathParser parser(g_cfg, AttachmentSource::FromMemory({}));
    auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE);
    parser.SetGroup(group.get());
    auto cell = parser.ParseLine(wxS("<mth>") + slide + wxS("</mth>"));
    REQUIRE(cell != nullptr);
    THEN("the file named in gifFile is left alone") {
      wxFFile f(victim, wxS("rb"));
      REQUIRE(f.IsOpened());
      wxString contents;
      REQUIRE(f.ReadAll(&contents));
      CHECK(contents == wxS("precious"));
    }
  }
  WHEN("the slideshow is pasted as wxMaxima's XML clipboard flavour") {
    auto tree = Format::TreeFromXMLDocument(
      wxS("<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
          "<wxMaximaDocument version=\"1.6\"><cell type=\"code\">"
          "<input><editor type=\"input\"><line>x</line></editor></input>"
          "<output><mth>") + slide + wxS("</mth></output></cell></wxMaximaDocument>"),
      g_cfg);
    REQUIRE(tree != nullptr);
    THEN("the file named in gifFile is left alone") {
      wxFFile f(victim, wxS("rb"));
      REQUIRE(f.IsOpened());
      wxString contents;
      REQUIRE(f.ReadAll(&contents));
      CHECK(contents == wxS("precious"));
    }
  }
}

namespace {
//! gzip-compresses text, as a .wxmx stores gnuplot sources
std::string Gzipped(const wxString &text) {
  wxMemoryOutputStream mstream;
  {
    wxZlibOutputStream zstream(mstream, wxZ_BEST_COMPRESSION, wxZLIB_GZIP);
    const wxScopedCharBuffer utf8 = text.utf8_str();
    zstream.Write(utf8.data(), utf8.length());
    zstream.Close();
  }
  const wxStreamBuffer *buffer = mstream.GetOutputStreamBuffer();
  return std::string(static_cast<const char *>(buffer->GetBufferStart()),
                     buffer->GetBufferSize());
}
} // namespace

SCENARIO("A worksheet's gnuplot file names are never used as paths") {
  // The gnuplot source a worksheet brings along is named in the worksheet,
  // which can come from anybody. Before this, a name that existed on disk
  // was run instead of the worksheet's own source, and deleted when the
  // cell went away -- in the shared temp dir, where another user can plant
  // a file under a name a worksheet uses.
  const wxString victim = wxFileName::GetTempDir() + wxFileName::GetPathSeparator() +
    wxString::Format(wxS("wxm_victim_%lu.gnuplot"), wxGetProcessId());
  {
    wxFFile f(victim, wxS("wb"));
    REQUIRE(f.IsOpened());
    REQUIRE(f.Write(wxS("precious")));
  }

  wxImage image(10, 10);
  wxMemoryOutputStream png;
  REQUIRE(image.SaveFile(png, wxBITMAP_TYPE_PNG));
  AttachmentSource::Files files;
  files[wxS("image1.png")] =
    std::string(static_cast<const char *>(png.GetOutputStreamBuffer()->GetBufferStart()),
                png.GetOutputStreamBuffer()->GetBufferSize());
  files[victim + wxS(".gz")] =
    Gzipped(wxS("plot '<DATAFILENAME>' with lines\n"));
  files[wxS("data1.data.gz")] = Gzipped(wxS("1 2\n3 4\n"));

  wxString gnuplotSource;
  {
    MathParser parser(g_cfg, AttachmentSource::FromMemory(std::move(files)));
    auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE);
    parser.SetGroup(group.get());
    auto cell = parser.ParseLine(
      wxS("<mth><img gnuplotsource_gz=\"") + victim +
      wxS(".gz\" gnuplotdata_gz=\"data1.data.gz\">image1.png</img></mth>"));
    REQUIRE(cell != nullptr);

    THEN("running it needs the user's OK") {
      CHECK(cell->GnuplotSourceNeedsApproval());
    }
    THEN("saving keeps only the file names, and writes no files") {
      const wxString xml = cell->ToXML();
      CHECK(xml.Contains(wxS("gnuplotsource_gz=\"") +
                         wxFileName(victim).GetFullName() + wxS(".gz\"")));
      CHECK(xml.Contains(wxS("gnuplotdata_gz=\"data1.data.gz\"")));
    }
    gnuplotSource = cell->GnuplotSource();
    THEN("the source is written to a file of its own, with the data file "
         "quoted in it") {
      REQUIRE_FALSE(gnuplotSource.IsEmpty());
      CHECK(gnuplotSource != victim);
      wxFFile f(gnuplotSource, wxS("rb"));
      REQUIRE(f.IsOpened());
      wxString contents;
      REQUIRE(f.ReadAll(&contents));
      CHECK(contents.StartsWith(wxS("plot '")));
      CHECK_FALSE(contents.Contains(wxS("<DATAFILENAME>")));
    }
  }
  THEN("the file the worksheet named is untouched, and ours is gone") {
    wxFFile f(victim, wxS("rb"));
    REQUIRE(f.IsOpened());
    wxString contents;
    REQUIRE(f.ReadAll(&contents));
    CHECK(contents == wxS("precious"));
    CHECK_FALSE(wxFileExists(gnuplotSource));
  }
  wxRemoveFile(victim);
}

SCENARIO("The LaTeX export runs a worksheet's gnuplot commands only if allowed") {
  wxImage image(10, 10);
  wxMemoryOutputStream png;
  REQUIRE(image.SaveFile(png, wxBITMAP_TYPE_PNG));
  AttachmentSource::Files files;
  files[wxS("image1.png")] =
    std::string(static_cast<const char *>(png.GetOutputStreamBuffer()->GetBufferStart()),
                png.GetOutputStreamBuffer()->GetBufferSize());
  files[wxS("plot1.gnuplot.gz")] = Gzipped(
    wxS("set terminal pngcairo size 72,72\nset print 'was_run.txt'\nprint 'yes'\nplot x\n"));

  MathParser parser(g_cfg, AttachmentSource::FromMemory(std::move(files)));
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE);
  parser.SetGroup(group.get());
  auto plot = parser.ParseLine(
    wxS("<mth><img gnuplotsource_gz=\"plot1.gnuplot.gz\">image1.png</img></mth>"));
  REQUIRE(plot != nullptr);
  group->SetOutput(std::move(plot));
  Cell *const plotInTree = group->GetLabel();

  // Only the question whether gnuplot is started matters, so without gnuplot
  // the parts that need it to have run are left out.
  wxPathList path;
  path.AddEnvList(wxS("PATH"));
#ifdef __WXMSW__
  const wxString gnuplot = path.FindAbsoluteValidPath(wxS("gnuplot.exe"));
#else
  const wxString gnuplot = path.FindAbsoluteValidPath(wxS("gnuplot"));
#endif
  const wxString oldGnuplot = g_cfg->GnuplotCommand();
  g_cfg->GnuplotCommand(gnuplot);

  const wxString dir = MakeExportDir(wxS("tex_gnuplot_consent"));
  const wxString oldCwd = wxGetCwd();
  REQUIRE(wxSetWorkingDirectory(dir));
  const auto exportTeX = [&] {
    return WorksheetExport::ExportToTeX(group.get(), g_cfg, dir + wxS("/doc.tex"), nullptr,
                                        nullptr);
  };
  const bool oldEmbed = g_cfg->ExportContainsWXMX();
  g_cfg->ExportContainsWXMX(false);

  REQUIRE(WorksheetExport::PlotsNeedingApproval(group.get()) ==
          std::vector<Cell *>{plotInTree});
  CHECK(exportTeX());
  CHECK(wxFileExists(dir + wxS("/doc_img/doc_1.png")));
  CHECK_FALSE(wxFileExists(dir + wxS("/doc_img/doc_1.pdf")));
  CHECK_FALSE(wxFileExists(dir + wxS("/was_run.txt")));

  plotInTree->ApproveGnuplotSource();
  CHECK(WorksheetExport::PlotsNeedingApproval(group.get()).empty());
  CHECK(exportTeX());
  if (!gnuplot.IsEmpty())
    CHECK(wxFileExists(dir + wxS("/was_run.txt")));

  REQUIRE(wxSetWorkingDirectory(oldCwd));
  g_cfg->ExportContainsWXMX(oldEmbed);
  g_cfg->GnuplotCommand(oldGnuplot);
}

SCENARIO("File names in gnuplot strings are quoted") {
  CHECK(Image::GnuplotQuoted(wxS("/home/x/data")) == wxS("'/home/x/data'"));
  CHECK(Image::GnuplotQuoted(wxS("/home/O'Brien/data")) ==
        wxS("'/home/O''Brien/data'"));
}

SCENARIO("Plots from Maxima's own output pop out without asking") {
  MathParser parser(g_cfg);
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE);
  parser.SetGroup(group.get());
  auto cell = parser.ParseLine(
    wxS("<mth><img del=\"no\" gnuplotsource=\"/nonexistent/a.gnuplot\" "
        "gnuplotdata=\"/nonexistent/a.data\">/nonexistent/a.png</img></mth>"));
  REQUIRE(cell != nullptr);
  CHECK_FALSE(cell->GnuplotSourceNeedsApproval());
}

SCENARIO("Copied MathML carries the Maxima command along (GH #760)") {
  MathParser parser(g_cfg);
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE);
  parser.SetGroup(group.get());
  // x^2+1/y as wxMathML.lisp sends it
  auto cell = parser.ParseLine(
    wxS("<mth><e><v>x</v><n>2</n></e><v>+</v><f><n>1</n><v>y</v></f></mth>"));
  REQUIRE(cell != nullptr);
  const wxString mathml = Worksheet::CellsToMathML(cell.get());

  THEN("the annotation is there, and is what pasting the MathML gives back") {
    CHECK(mathml.Contains(wxS("encoding=\"application/x-maxima\"")));
    const auto back = wxm::MathMLToMaxima(mathml);
    REQUIRE(back.Ok());
    CHECK(back.maxima == cell->ListToString());
  }
  THEN("without the annotation, the layout alone reads as the same formula") {
    wxString layoutOnly = mathml;
    const int start = layoutOnly.Find(wxS("<annotation"));
    const int end = layoutOnly.Find(wxS("</annotation>"));
    REQUIRE(start != wxNOT_FOUND);
    REQUIRE(end != wxNOT_FOUND);
    layoutOnly.Remove(static_cast<std::size_t>(start),
                      static_cast<std::size_t>(end - start) + 13);
    const auto back = wxm::MathMLToMaxima(layoutOnly);
    REQUIRE(back.Ok());
    CHECK(back.maxima == wxS("x^2+1/y"));
  }
}

class TestApp : public wxApp {
public:
  bool OnInit() override { return true; }
};
wxDECLARE_APP(TestApp);

int main(int argc, char **argv) {
  wxLog::EnableLogging(false);
  wxApp::SetInstance(new TestApp());
  wxEntryStart(argc, argv);
  wxTheApp->CallOnInit();
  wxInitAllImageHandlers(); // the HTML export renders math to PNG files

  // Hermetic settings: ExportToHTML reads styles from the global wxConfig.
  const wxString cfgFile = wxFileName::CreateTempFileName(wxS("wxmexportcfg"));
  wxConfig::Set(new wxFileConfig(wxS("wxMaxima"), wxEmptyString, cfgFile));

  // Where the exported files go; kept if the refactor-diff harness asks for
  // it. Developer-set env var read by this test binary only, never by the
  // shipped application.
  if (const char *dump = getenv("WXM_EXPORT_DUMP_DIR")) { // flawfinder: ignore
    g_outputRoot = wxString::FromUTF8(dump);
    g_keepOutput = true;
    if (!wxDirExists(g_outputRoot))
      wxMkdir(g_outputRoot);
  } else {
    g_outputRoot = wxFileName::CreateTempFileName(wxS("wxmexport"));
    wxRemoveFile(g_outputRoot);
    wxMkdir(g_outputRoot);
  }

  g_bmp = new wxBitmap(1000, 1000);
  g_dc = new wxMemoryDC();
  g_dc->SelectObject(*g_bmp);
  g_cfg = new Configuration(g_dc);
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(800, 600));
  g_frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  g_ws = new Worksheet(g_frame, wxID_ANY, g_cfg, wxDefaultPosition, wxDefaultSize,
                       /*reactToEvents=*/false);
  g_cfg->SetWorkSheet(g_ws);

  const int result = Catch::Session().run(argc, argv);

  if (!g_keepOutput)
    wxFileName::Rmdir(g_outputRoot, wxPATH_RMDIR_RECURSIVE);
  wxRemoveFile(cfgFile);
  wxEntryCleanup();
  return result;
}
