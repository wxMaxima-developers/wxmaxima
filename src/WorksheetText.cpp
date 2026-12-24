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
//  You should have received a copy of the GNU General Public License
//  along with this program; if not, write to the Free Software
//  Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA
//
//  SPDX-License-Identifier: GPL-2.0+

/*! \file
  Worksheets as text: --print-wxm and --textdiff. See WorksheetText.h.
*/

#include "WorksheetText.h"
#include "CommandLine.h"
#include "Version.h"
#include "WXMformat.h"
#include "AttachmentSource.h"
#include "WXMXformat.h"
#include "ExportFormat.h"
#include "StringUtils.h"
#include "cells/Cell.h"
#include "cells/TextFormat.h"
#include <wx/ffile.h>
#include <wx/filename.h>
#include <wx/mstream.h>
#include <wx/sstream.h>
#include <wx/wfstream.h>
#include <wx/xml/xml.h>
#include <wx/zipstrm.h>
#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdio>
#include <memory>
#include <string_view>
#include <utility>
#ifdef __WXMSW__
#include <fcntl.h>
#include <io.h>
#endif

namespace wxm::worksheettext {

namespace {
//! wxMaxima::EXIT_FILE_OPEN_FAILED, which only the GUI's headers define
constexpr int exitFileOpenFailed = 92;
//! wxMaxima::EXIT_EXPORT_FAILED
constexpr int exitExportFailed = 97;

//! The longest content.xml read, as MaximaFileIO::OpenWXMXFile() limits it
constexpr size_t maxContentXMLBytes = 256u * 1024 * 1024;

//! The first element node among a node and its siblings, or nullptr
const wxXmlNode *FirstElement(const wxXmlNode *node) {
  while (node && (node->GetType() != wxXML_ELEMENT_NODE))
    node = node->GetNext();
  return node;
}

//! The next element node after this one, or nullptr
const wxXmlNode *NextElement(const wxXmlNode *node) {
  return node ? FirstElement(node->GetNext()) : nullptr;
}

/*! The text of an <editor> tag, as the cell's editor would hold it

  The same steps MathParser::ParseEditorTag(), EditorCell::SetValue() and
  EditorCell::ToString(true) take: the lines (with their formatting dropped)
  joined by newlines, line and paragraph separators as newlines, and
  non-breaking spaces as spaces.
*/
wxString EditorText(const wxXmlNode *editor) {
  wxString text;
  TextFormat::Formats formats;
  for (const wxXmlNode *line = editor->GetChildren(); line; line = line->GetNext()) {
    if ((line->GetType() != wxXML_ELEMENT_NODE) || (line->GetName() != wxS("line")))
      continue;
    // ParseEditorTag() adds a newline only once the text isn't empty, so
    // empty first lines vanish there, too.
    if (!text.IsEmpty())
      text += wxS("\n");
    TextFormat::ReadLine(line, text, formats);
  }
  text.Replace(wxS("\u2028"), wxS("\n"));
  text.Replace(wxS("\u2029"), wxS("\n"));
  // Old versions saved the soft line breaks of word-wrapped text as '\r',
  // which EditorCell::StyleText() turns back into the spaces they were.
  text.Replace(wxS("\r"), wxS(" "));
  text.Replace(wxS("\u00a0"), wxS(" "));
  return text;
}

//! The cell type a <cell> tag's attributes name, as MathParser reads them
std::optional<GroupType> CellType(const wxXmlNode *node) {
  const wxString type = node->GetAttribute(wxS("type"), wxS("text"));
  if (type == wxS("code"))
    return GC_TYPE_CODE;
  if (type == wxS("image"))
    return GC_TYPE_IMAGE;
  if (type == wxS("pagebreak"))
    return GC_TYPE_PAGEBREAK;
  // An attachment is saved as a text cell, and is one in a .wxm
  if (type == wxS("text"))
    return GC_TYPE_TEXT;
  if (type == wxS("title"))
    return GC_TYPE_TITLE;
  if (type == wxS("section"))
    return GC_TYPE_SECTION;
  if (type == wxS("subsection")) {
    // Subsubsections and the headings below are saved as subsections with a
    // deeper sectioning level, for older versions' sake; level 0 is a file
    // from before sectioning levels.
    const wxString level = node->GetAttribute(wxS("sectioning_level"), wxS("0"));
    if ((level == wxS("0")) || (level == wxS("3")))
      return GC_TYPE_SUBSECTION;
    if (level == wxS("4"))
      return GC_TYPE_SUBSUBSECTION;
    if (level == wxS("5"))
      return GC_TYPE_HEADING5;
    return GC_TYPE_HEADING6;
  }
  if (type == wxS("subsubsection"))
    return GC_TYPE_SUBSUBSECTION;
  if (type == wxS("heading5"))
    return GC_TYPE_HEADING5;
  if (type == wxS("heading6"))
    return GC_TYPE_HEADING6;
  // MathParser::ParseCellTag() drops a cell of a type it doesn't know
  return std::nullopt;
}

/*! Reads a <cell> tag the way MathParser::ParseCellTag() does

  Only what a .wxm keeps. Nesting is bounded by the folds' own depth limit in
  TreeFromWXM(), so a crafted file can't overflow the stack.
*/
std::optional<Format::WXMCell> ReadCell(const wxXmlNode *node,
                                        const AttachmentSource &attachments,
                                        int depth) {
  if (depth > 250)
    return std::nullopt;
  const auto type = CellType(node);
  if (!type)
    return std::nullopt;
  Format::WXMCell cell;
  cell.type = *type;
  cell.hidden = (node->GetAttribute(wxS("hide"), wxS("false")) == wxS("true"));
  if (cell.type == GC_TYPE_CODE) {
    cell.autoAnswer = (node->GetAttribute(wxS("auto_answer"), wxS("no")) == wxS("yes"));
    wxString answer;
    for (long i = 1;
         node->GetAttribute(wxString::Format(wxS("answer%li"), i), &answer); i++) {
      wxString question;
      if (!node->GetAttribute(wxString::Format(wxS("question%li"), i), &question))
        question = wxString::Format(wxS("Question #%li"), i);
      Format::AddKnownAnswer(cell, question, answer);
    }
  }

  // The first output is the image of an image cell (GroupCell::GetLabel())
  bool firstOutput = true;
  for (const wxXmlNode *child = FirstElement(node->GetChildren()); child;
       child = NextElement(child)) {
    const wxString &name = child->GetName();
    if (name == wxS("editor"))
      cell.text = EditorText(child);
    else if (name == wxS("input")) {
      const wxXmlNode *editor = FirstElement(child->GetChildren());
      if (editor && (editor->GetName() == wxS("editor")))
        cell.text = EditorText(editor);
    } else if (name == wxS("fold")) {
      for (const wxXmlNode *folded = FirstElement(child->GetChildren()); folded;
           folded = NextElement(folded))
        if (folded->GetName() == wxS("cell"))
          if (auto foldedCell = ReadCell(folded, attachments, depth + 1))
            cell.folded.push_back(std::move(*foldedCell));
    } else {
      if (firstOutput && (cell.type == GC_TYPE_IMAGE) && (name == wxS("img"))) {
        // As Image::LoadImage(): the extension of the name it has in the
        // .wxmx, if it is a plain one.
        const wxXmlNode *content = child->GetChildren();
        const wxString file = content ? content->GetContent() : wxString();
        wxString extension = wxFileName(file).GetExt().Lower();
        for (const auto c : extension)
          if (!c.IsAscii() || !wxIsalnum(c)) {
            extension.clear();
            break;
          }
        cell.hasImage = true;
        cell.imageExtension = std::move(extension);
        cell.image = attachments.Read(file);
      }
      firstOutput = false;
    }
  }
  return cell;
}

//! The lines of a text, and whether its last line ended in a newline
struct Lines {
  std::vector<wxString> lines;
  bool lastHasNewline = true;
};

Lines SplitLines(const wxString &text) {
  Lines result;
  size_t start = 0;
  const size_t length = text.Length();
  while (start < length) {
    const size_t end = text.find(wxS('\n'), start);
    if (end == wxString::npos) {
      result.lines.push_back(text.Mid(start));
      result.lastHasNewline = false;
      break;
    }
    result.lines.push_back(text.Mid(start, end - start));
    start = end + 1;
  }
  return result;
}

//! One step of an edit script
enum class Op { Equal, Delete, Insert };

/*! Myers' O(ND) difference algorithm, in its linear-space form

  Divides the problem at the "middle snake" of the shortest edit script and
  recurses on both halves, so the memory needed grows with the number of
  lines, not with the square of the number of differences -- two unrelated
  worksheets of some thousand lines each would need gigabytes otherwise.
  See E. Myers, "An O(ND) Difference Algorithm and Its Variations",
  Algorithmica 1 (1986), section 4b.
*/
class LineDiff {
public:
  LineDiff(const Lines &a, const Lines &b) : m_a(a), m_b(b) {
    Compare(0, a.lines.size(), 0, b.lines.size());
  }
  //! The edit script, one step per line
  const std::vector<Op> &Script() const { return m_script; }

  /*! The same script with each run of changes as its deletions, then its insertions

    Myers' algorithm can interleave them; diff prints the old lines of a
    changed block before the new ones, which is also what is easiest to read.
  */
  std::vector<Op> GroupedScript() const {
    std::vector<Op> result = m_script;
    size_t i = 0;
    while (i < result.size()) {
      if (result[i] == Op::Equal) {
        i++;
        continue;
      }
      size_t end = i;
      size_t deletions = 0;
      while ((end < result.size()) && (result[end] != Op::Equal)) {
        if (result[end] == Op::Delete)
          deletions++;
        end++;
      }
      std::fill(result.begin() + static_cast<std::ptrdiff_t>(i),
                result.begin() + static_cast<std::ptrdiff_t>(i + deletions), Op::Delete);
      std::fill(result.begin() + static_cast<std::ptrdiff_t>(i + deletions),
                result.begin() + static_cast<std::ptrdiff_t>(end), Op::Insert);
      i = end;
    }
    return result;
  }

private:
  /*! Are line i of a and line j of b the same?

    A last line without a newline differs from the same text with one, as it
    does for diff: otherwise a newline added at the end would be no change.
  */
  bool Equal(size_t i, size_t j) const {
    if (m_a.lines[i] != m_b.lines[j])
      return false;
    const bool aNoNewline = (i + 1 == m_a.lines.size()) && !m_a.lastHasNewline;
    const bool bNoNewline = (j + 1 == m_b.lines.size()) && !m_b.lastHasNewline;
    return aNoNewline == bNoNewline;
  }

  void Emit(Op op, size_t count) {
    m_script.insert(m_script.end(), count, op);
  }

  //! Appends the edit script turning a[aLo, aHi) into b[bLo, bHi)
  void Compare(size_t aLo, size_t aHi, size_t bLo, size_t bHi) {
    // The lines both start with, and the ones both end with
    size_t prefix = 0;
    while ((aLo + prefix < aHi) && (bLo + prefix < bHi) &&
           Equal(aLo + prefix, bLo + prefix))
      prefix++;
    Emit(Op::Equal, prefix);
    aLo += prefix;
    bLo += prefix;
    size_t suffix = 0;
    while ((aLo + suffix < aHi) && (bLo + suffix < bHi) &&
           Equal(aHi - suffix - 1, bHi - suffix - 1))
      suffix++;
    aHi -= suffix;
    bHi -= suffix;

    if (aLo == aHi)
      Emit(Op::Insert, bHi - bLo);
    else if (bLo == bHi)
      Emit(Op::Delete, aHi - aLo);
    else {
      const Snake snake = MiddleSnake(aLo, aHi, bLo, bHi);
      // Each half needs fewer edits than the whole, as both ends differ
      // here; the check only guards against an endless recursion should
      // that ever not hold.
      if (((snake.x0 == aLo) && (snake.y0 == bLo) && (snake.x1 == aHi) &&
           (snake.y1 == bHi)) ||
          ((snake.x0 == aHi) && (snake.y0 == bHi)) ||
          ((snake.x1 == aLo) && (snake.y1 == bLo))) {
        Emit(Op::Delete, aHi - aLo);
        Emit(Op::Insert, bHi - bLo);
      } else {
        Compare(aLo, snake.x0, bLo, snake.y0);
        Emit(Op::Equal, snake.x1 - snake.x0);
        Compare(snake.x1, aHi, snake.y1, bHi);
      }
    }
    Emit(Op::Equal, suffix);
  }

  //! A diagonal run of equal lines, from (x0, y0) to (x1, y1)
  struct Snake {
    size_t x0, y0, x1, y1;
  };

  /*! The snake in the middle of a shortest edit script

    Searches forward from the start and backward from the end at the same
    time, d edits at a time, until the two searches overlap on a diagonal.
  */
  Snake MiddleSnake(size_t aLo, size_t aHi, size_t bLo, size_t bHi) const {
    const long n = static_cast<long>(aHi - aLo);
    const long m = static_cast<long>(bHi - bLo);
    const long delta = n - m;
    const bool odd = (delta % 2) != 0;
    const long maxD = (n + m + 1) / 2;
    const long offset = maxD + 1;
    // forward[k]: the furthest x on diagonal k = x - y from the start;
    // backward[c]: the furthest distance from the end on diagonal c, counted
    // in the reversed sequences, where c = delta - k.
    std::vector<long> forward(2 * offset + 1, 0);
    std::vector<long> backward(2 * offset + 1, 0);
    for (long d = 0; d <= maxD; d++) {
      for (long k = -d; k <= d; k += 2) {
        long x;
        if ((k == -d) || ((k != d) && (forward[offset + k - 1] < forward[offset + k + 1])))
          x = forward[offset + k + 1];
        else
          x = forward[offset + k - 1] + 1;
        long y = x - k;
        const long x0 = x;
        const long y0 = y;
        while ((x < n) && (y < m) && Equal(aLo + x, bLo + y)) {
          x++;
          y++;
        }
        forward[offset + k] = x;
        const long c = delta - k;
        if (odd && (c >= -(d - 1)) && (c <= d - 1) &&
            (forward[offset + k] + backward[offset + c] >= n))
          return {aLo + static_cast<size_t>(x0), bLo + static_cast<size_t>(y0),
                  aLo + static_cast<size_t>(x), bLo + static_cast<size_t>(y)};
      }
      for (long c = -d; c <= d; c += 2) {
        long x;
        if ((c == -d) || ((c != d) && (backward[offset + c - 1] < backward[offset + c + 1])))
          x = backward[offset + c + 1];
        else
          x = backward[offset + c - 1] + 1;
        long y = x - c;
        const long x0 = x;
        const long y0 = y;
        while ((x < n) && (y < m) &&
               Equal(aLo + static_cast<size_t>(n - x - 1),
                     bLo + static_cast<size_t>(m - y - 1))) {
          x++;
          y++;
        }
        backward[offset + c] = x;
        const long k = delta - c;
        if (!odd && (k >= -d) && (k <= d) &&
            (backward[offset + c] + forward[offset + k] >= n))
          return {aLo + static_cast<size_t>(n - x), bLo + static_cast<size_t>(m - y),
                  aLo + static_cast<size_t>(n - x0), bLo + static_cast<size_t>(m - y0)};
      }
    }
    // Not reached: the searches always meet by d = maxD.
    return {aLo, bLo, aLo, bLo};
  }

  const Lines &m_a;
  const Lines &m_b;
  std::vector<Op> m_script;
};

//! "l,s" of a hunk header, as diff -u writes it
wxString HunkRange(size_t start, size_t count) {
  // An empty range names the line before it; a range of one line has no count.
  if (count == 0)
    return wxString::Format(wxS("%zu,0"), start);
  if (count == 1)
    return wxString::Format(wxS("%zu"), start + 1);
  return wxString::Format(wxS("%zu,%zu"), start + 1, count);
}

//! Writes text to a file, or to stdout if the file name is empty
bool WriteOutput(const wxString &text, const wxString &file, wxString *error) {
  const wxScopedCharBuffer utf8 = text.utf8_str();
  if (file.IsEmpty()) {
#ifdef __WXMSW__
    // The text has "\n" line endings already; don't let the C runtime make
    // "\r\r\n" of a "\r\n" a .wxm might contain. If stdout can't be switched
    // (it is then usually not open at all) we still try to write to it, which
    // reports the failure.
    [[maybe_unused]] const bool binary =
      (_setmode(_fileno(stdout), _O_BINARY) != -1);
#endif
    const bool ok = (fwrite(utf8.data(), 1, utf8.length(), stdout) == utf8.length()) &&
      (fflush(stdout) == 0);
    if (!ok && error)
      *error = wxS("Could not write to the standard output.");
    return ok;
  }
  wxFFile out(file, wxS("wb"));
  // wxFFile::Write() of nothing reports a failure
  if (!out.IsOpened() ||
      ((utf8.length() > 0) && !out.Write(utf8.data(), utf8.length())) ||
      !out.Close()) {
    if (error)
      *error = wxString::Format(wxS("Could not write %s."), file);
    return false;
  }
  return true;
}

//! Writes an error message to stderr
void ReportError(const wxString &message) {
  // Not utf8_str() of a temporary: the buffer may point into the string.
  const wxString line = message + wxS("\n");
  const wxScopedCharBuffer utf8 = line.utf8_str();
  fwrite(utf8.data(), 1, utf8.length(), stderr);
  fflush(stderr);
}
} // namespace

//! The cells a .wxmx's content.xml describes
static std::optional<std::vector<Format::WXMCell>> ContentXMLToCells(const wxString &xml,
                                                              const wxString &attachmentsFile,
                                                              wxString *error) {
  const wxScopedCharBuffer utf8 = xml.utf8_str();
  wxMemoryInputStream istream(utf8.data(), utf8.length());
  wxXmlDocument doc;
  {
    // Nothing may log: there may be no log target that works before
    // wxWidgets is initialised.
    wxLogNull noLog;
#if wxCHECK_VERSION(3, 3, 0)
    doc.Load(istream, wxXMLDOC_KEEP_WHITESPACE_NODES);
#else
    doc.Load(istream, wxS("UTF-8"), wxXMLDOC_KEEP_WHITESPACE_NODES);
#endif
  }
  if (!doc.IsOk() || !doc.GetRoot() ||
      (doc.GetRoot()->GetName() != wxS("wxMaximaDocument"))) {
    if (error)
      *error = wxS("This is no wxMaxima document.");
    return std::nullopt;
  }

  const AttachmentSource attachments = AttachmentSource::FromWxmx(attachmentsFile);
  std::vector<Format::WXMCell> cells;
  for (const wxXmlNode *node = FirstElement(doc.GetRoot()->GetChildren()); node;
       node = NextElement(node))
    if (node->GetName() == wxS("cell"))
      if (auto cell = ReadCell(node, attachments, 0))
        cells.push_back(std::move(*cell));
  return cells;
}

std::optional<wxString> ContentXMLToWXM(const wxString &xml,
                                        const wxString &attachmentsFile,
                                        wxString *error) {
  const auto cells = ContentXMLToCells(xml, attachmentsFile, error);
  if (!cells)
    return std::nullopt;
  return Format::DocumentToWXM(*cells);
}

namespace {
//! A worksheet file as it was read: a text file, or a .wxmx's cells
struct ReadFile {
  //! The text of a text file, with "\n" line endings
  std::optional<wxString> text;
  //! The cells of a .wxmx
  std::vector<Format::WXMCell> cells;
};

//! Reads a worksheet file; a .wxmx is recognised by its contents
std::optional<ReadFile> Read(const wxString &file, wxString *error) {
  wxFFile in(file, wxS("rb"));
  if (!in.IsOpened()) {
    if (error)
      *error = wxString::Format(wxS("Could not open %s."), file);
    return std::nullopt;
  }
  std::array<char, 4> magic = {};
  const bool isZip = (in.Read(magic.data(), magic.size()) == magic.size()) &&
    (magic[0] == 'P') && (magic[1] == 'K') && (magic[2] == 3) &&
    (magic[3] == 4);

  if (!isZip) {
    // A text file: as it is, but with "\n" line endings
    wxString text;
    in.Seek(0);
    if (!in.ReadAll(&text, wxConvUTF8) && !in.ReadAll(&text, wxConvISO8859_1)) {
      if (error)
        *error = wxString::Format(wxS("Could not read %s."), file);
      return std::nullopt;
    }
    text.Replace(wxS("\r\n"), wxS("\n"));
    return ReadFile{text, {}};
  }
  in.Close();

  wxFFileInputStream wxmx(file);
  wxZipInputStream zip(wxmx, wxConvLocal);
  std::unique_ptr<wxZipEntry> entry;
  while (!zip.Eof()) {
    entry.reset(zip.GetNextEntry());
    if (!entry || (entry->GetName(wxPATH_UNIX) == wxS("content.xml")))
      break;
  }
  if (!entry) {
    if (error)
      *error = wxString::Format(wxS("%s contains no content.xml."), file);
    return std::nullopt;
  }
  wxMemoryBuffer data;
  constexpr size_t chunkSize = 65536;
  while (zip.IsOk() && !zip.Eof() && (data.GetDataLen() < maxContentXMLBytes)) {
    zip.Read(data.GetAppendBuf(chunkSize), chunkSize);
    data.UngetAppendBuf(zip.LastRead());
    if (zip.LastRead() == 0)
      break;
  }
  wxString xml(static_cast<const char *>(data.GetData()), wxConvUTF8, data.GetDataLen());
  // A typical error of old wxMaxima versions was an ESC character in
  // content.xml, which no XML parser accepts (see OpenWXMXFile()).
  xml.Replace(wxS("\x1b"), wxEmptyString);
  auto cells = ContentXMLToCells(xml, file, error);
  if (!cells)
    return std::nullopt;
  return ReadFile{std::nullopt, std::move(*cells)};
}

//! The lines of a .wxm text, as Format::ParseWXMFile() hands them on
std::vector<wxString> WXMLines(const wxString &text) {
  std::vector<wxString> lines;
  size_t start = 0;
  while (true) {
    const size_t end = text.find(wxS('\n'), start);
    if (end == wxString::npos) {
      // wxTextBuffer has no empty line after a final line ending
      if (start < text.Length() || lines.empty())
        lines.push_back(text.Mid(start));
      break;
    }
    lines.push_back(text.Mid(start, end - start));
    start = end + 1;
  }
  return lines;
}

//! The name a .wxmx gives the image of the nth image cell
wxString ImageName(size_t n, const wxString &extension) {
  return wxString::Format(wxS("image%zu."), n) + extension;
}

//! The <editor> tag of a cell, as EditorCell::ToXML() writes it
wxString EditorXML(GroupType type, const wxString &text) {
  wxString editorType;
  switch (type) {
  case GC_TYPE_TEXT:
    editorType = wxS("text");
    break;
  case GC_TYPE_TITLE:
    editorType = wxS("title\" sectioning_level=\"1");
    break;
  case GC_TYPE_SECTION:
    editorType = wxS("section\" sectioning_level=\"2");
    break;
  case GC_TYPE_SUBSECTION:
    editorType = wxS("subsection\" sectioning_level=\"3");
    break;
  case GC_TYPE_SUBSUBSECTION:
    editorType = wxS("subsection\" sectioning_level=\"4");
    break;
  case GC_TYPE_HEADING5:
    editorType = wxS("subsection\" sectioning_level=\"5");
    break;
  case GC_TYPE_HEADING6:
    editorType = wxS("subsection\" sectioning_level=\"6");
    break;
  default:
    // A code cell's input, and an image's caption
    editorType = wxS("input");
  }
  // One <line>: Cell::XMLescape() writes a newline as "&#x0A;"
  return wxS("<editor type=\"") + editorType + wxS("\">\n<line>") +
    Cell::XMLescape(text) + wxS("</line>\n</editor>\n");
}

//! A cell and the ones folded into it, as GroupCell::ToXML() writes them
wxString CellXML(const Format::WXMCell &cell,
                 std::vector<std::pair<wxString, wxMemoryBuffer>> *files) {
  wxString xml = wxS("\n<cell");
  switch (cell.type) {
  case GC_TYPE_CODE:
    xml += wxS(" type=\"code\"");
    for (size_t i = 0; i < cell.knownAnswers.size(); i++) {
      xml += wxString::Format(wxS(" question%zu=\""), i + 1) +
        Cell::XMLescape(cell.knownAnswers[i].first) + wxS("\"");
      xml += wxString::Format(wxS(" answer%zu=\""), i + 1) +
        Cell::XMLescape(cell.knownAnswers[i].second) + wxS("\"");
    }
    if (cell.autoAnswer)
      xml += wxS(" auto_answer=\"yes\"");
    break;
  case GC_TYPE_IMAGE:
    xml += wxS(" type=\"image\"");
    break;
  case GC_TYPE_TITLE:
    xml += wxS(" type=\"title\" sectioning_level=\"1\"");
    break;
  case GC_TYPE_SECTION:
    xml += wxS(" type=\"section\" sectioning_level=\"2\"");
    break;
  case GC_TYPE_SUBSECTION:
    xml += wxS(" type=\"subsection\" sectioning_level=\"3\"");
    break;
  case GC_TYPE_SUBSUBSECTION:
    xml += wxS(" type=\"subsection\" sectioning_level=\"4\"");
    break;
  case GC_TYPE_HEADING5:
    xml += wxS(" type=\"subsection\" sectioning_level=\"5\"");
    break;
  case GC_TYPE_HEADING6:
    xml += wxS(" type=\"subsection\" sectioning_level=\"6\"");
    break;
  case GC_TYPE_PAGEBREAK:
    return xml + wxS(" type=\"pagebreak\"/>");
  default:
    // A text cell; an attachment is one in a .wxm
    xml += wxS(" type=\"text\"");
    break;
  }
  if (cell.hidden)
    xml += wxS(" hide=\"true\"");
  xml += wxS(">\n");

  if (cell.type == GC_TYPE_CODE)
    xml += wxS("<input>\n") + EditorXML(cell.type, cell.text) + wxS("</input>");
  else
    xml += EditorXML(cell.type, cell.text);

  if ((cell.type == GC_TYPE_IMAGE) && cell.hasImage) {
    // Only a plain extension may become part of a name in the zip archive
    wxString extension = cell.imageExtension.Lower();
    for (const auto c : extension)
      if (!c.IsAscii() || !wxIsalnum(c)) {
        extension = wxS("png");
        break;
      }
    const wxString name = ImageName(files->size() + 1, extension);
    files->emplace_back(name, cell.image);
    xml += wxS("<img>") + Cell::XMLescape(name) + wxS("</img>");
  }

  if (!cell.folded.empty() && (cell.type >= GC_TYPE_TITLE) &&
      (cell.type <= GC_TYPE_HEADING6)) {
    xml += wxS("<fold>");
    for (const auto &folded : cell.folded)
      xml += CellXML(folded, files);
    xml += wxS("</fold>");
  }
  return xml + wxS("\n</cell>\n");
}
} // namespace

std::optional<std::vector<Format::WXMCell>> ReadCells(const wxString &file,
                                                      wxString *error) {
  auto loaded = Read(file, error);
  if (!loaded)
    return std::nullopt;
  if (loaded->text)
    return Format::CellsFromWXM(WXMLines(*loaded->text));
  return std::move(loaded->cells);
}

std::optional<wxString> FileToWXM(const wxString &file, wxString *error) {
  const auto loaded = Read(file, error);
  if (!loaded)
    return std::nullopt;
  if (loaded->text)
    return loaded->text;
  return Format::DocumentToWXM(loaded->cells);
}

wxString ContentXML(const std::vector<Format::WXMCell> &cells,
                    std::vector<std::pair<wxString, wxMemoryBuffer>> *files) {
  wxString xml = wxS("<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n");
  xml << wxS("\n<!--   Created using wxMaxima ") << wxS(WXMAXIMA_VERSION)
      << wxS("   -->");
  xml << wxS("\n<!--https://wxMaxima-developers.github.io/wxmaxima/-->\n");
  // 1.5: a .wxm can't hold an attachment, the only thing that needs 1.6
  // (Format::DocumentVersionMinor()).
  xml << wxS("\n<wxMaximaDocument version=\"") << DOCUMENT_VERSION_MAJOR
      << wxS(".5\" zoom=\"100\">\n");
  for (const auto &cell : cells)
    xml += CellXML(cell, files);
  // The safety net Format::ExportToWXMX() has, too
  wxm::ReplaceNonXmlCharacters(xml);
  xml += wxS("\n</wxMaximaDocument>");
  return xml;
}

bool WriteWXMX(const std::vector<Format::WXMCell> &cells, const wxString &file,
               wxString *error) {
  std::vector<std::pair<wxString, wxMemoryBuffer>> files;
  // Named strings: the buffer utf8_str() returns may point into the string.
  const wxString contentText = ContentXML(cells, &files);
  const wxString mimetypeText = wxS("text/x-wxmathml");
  const wxString formatText = Format::WXMXFormatDescription();
  const wxScopedCharBuffer content = contentText.utf8_str();
  const wxScopedCharBuffer mimetype = mimetypeText.utf8_str();
  const wxScopedCharBuffer format = formatText.utf8_str();

  const wxString temporary = file + wxS("~");
  bool ok = true;
  {
    wxFFileOutputStream out(temporary);
    ok = out.IsOk();
    if (ok) {
      wxZipOutputStream zip(out);
      // Uncompressed, as Format::ExportToWXMX() writes it: version control
      // can then see which lines changed, and the mimetype comes first and
      // readable, as for .odt or .epub.
      zip.SetLevel(0);
      const auto add = [&zip](const wxString &name, const void *data, size_t length) {
        return zip.PutNextEntry(name) &&
          ((length == 0) || zip.Write(data, length).IsOk()) && zip.CloseEntry();
      };
      ok = add(wxS("mimetype"), mimetype.data(), mimetype.length()) &&
        add(wxS("format.txt"), format.data(), format.length()) &&
        add(wxS("content.xml"), content.data(), content.length());
      for (const auto &[name, data] : files)
        ok = ok && add(name, data.GetData(), data.GetDataLen());
      ok = zip.Close() && ok;
    }
    ok = out.Close() && ok;
  }
  if (ok)
    ok = wxRenameFile(temporary, file, true);
  if (!ok) {
    if (wxFileExists(temporary))
      wxRemoveFile(temporary);
    if (error)
      *error = wxString::Format(wxS("Could not write %s."), file);
  }
  return ok;
}

wxString UnifiedDiff(const wxString &from, const wxString &to,
                     const wxString &fromLabel, const wxString &toLabel,
                     int context) {
  const Lines a = SplitLines(from);
  const Lines b = SplitLines(to);
  const LineDiff diff(a, b);
  const std::vector<Op> script = diff.GroupedScript();
  const size_t ctx = (context < 0) ? 0 : static_cast<size_t>(context);

  // The position in a and b before each step of the script
  std::vector<size_t> aPos(script.size() + 1, 0);
  std::vector<size_t> bPos(script.size() + 1, 0);
  for (size_t i = 0; i < script.size(); i++) {
    aPos[i + 1] = aPos[i] + ((script[i] != Op::Insert) ? 1 : 0);
    bPos[i + 1] = bPos[i] + ((script[i] != Op::Delete) ? 1 : 0);
  }

  wxString result;
  size_t i = 0;
  while (i < script.size()) {
    if (script[i] == Op::Equal) {
      i++;
      continue;
    }
    // A hunk: the changes from here on that are at most 2 * context
    // unchanged lines apart, with context lines around them.
    const size_t hunkStart = (i > ctx) ? i - ctx : 0;
    size_t lastChange = i;
    size_t j = i;
    while (j < script.size()) {
      if (script[j] != Op::Equal) {
        lastChange = j;
        j++;
        continue;
      }
      size_t equalEnd = j;
      while ((equalEnd < script.size()) && (script[equalEnd] == Op::Equal))
        equalEnd++;
      if ((equalEnd == script.size()) || (equalEnd - j > 2 * ctx))
        break;
      j = equalEnd;
    }
    const size_t hunkEnd = std::min(script.size(), lastChange + 1 + ctx);

    if (result.IsEmpty())
      result << wxS("--- ") << fromLabel << wxS("\n")
             << wxS("+++ ") << toLabel << wxS("\n");
    result << wxS("@@ -")
           << HunkRange(aPos[hunkStart], aPos[hunkEnd] - aPos[hunkStart])
           << wxS(" +")
           << HunkRange(bPos[hunkStart], bPos[hunkEnd] - bPos[hunkStart])
           << wxS(" @@\n");
    for (size_t k = hunkStart; k < hunkEnd; k++) {
      const bool fromA = (script[k] != Op::Insert);
      const Lines &lines = fromA ? a : b;
      const size_t line = fromA ? aPos[k] : bPos[k];
      result << ((script[k] == Op::Equal) ? wxS(" ")
                 : (script[k] == Op::Delete) ? wxS("-") : wxS("+"))
             << lines.lines[line] << wxS("\n");
      if ((line + 1 == lines.lines.size()) && !lines.lastHasNewline)
        result << wxS("\\ No newline at end of file\n");
    }
    i = hunkEnd;
  }
  return result;
}

namespace {
//! Does the command line ask for --print-wxm or --textdiff?
bool TextCommandRequested(const std::vector<wxString> &args) {
  // Only the switches themselves decide; everything else is parsed later.
  for (size_t i = 1; i < args.size(); i++) {
    if (args[i] == wxS("--"))
      break;
    if ((args[i] == wxS("--print-wxm")) || (args[i] == wxS("--textdiff")))
      return true;
  }
  return false;
}

//! Does the command line contain an --export?
bool ExportRequested(const std::vector<wxString> &args) {
  for (size_t i = 1; i < args.size(); i++) {
    if (args[i] == wxS("--"))
      break;
    if (args[i].StartsWith(wxS("--export")))
      return true;
  }
  return false;
}

/*! Can these settings' exports be done without a worksheet window?

  Only conversions between the formats a .wxm keeps everything of: without
  --batch or --eval nothing is evaluated, a .wxm has no output to lose, and
  a .wxm made from a .wxmx keeps what a .wxm can. A .wxmx made from a .wxmx
  would lose the output, so that one is left to the worksheet window.
*/
bool ExportsNeedNoWindow(const cmdline::Settings &settings) {
  if (settings.batch || settings.eval || settings.diff ||
      settings.screenshot || settings.exports.empty() ||
      (settings.filesToOpen.size() != 1))
    return false;
  const wxString input = settings.filesToOpen.front().Lower();
  const bool fromWXM = input.EndsWith(wxS(".wxm"));
  const bool fromWXMX = input.EndsWith(wxS(".wxmx"));
  for (const auto &file : settings.exports) {
    const auto format = ExportFormatFromFileName(file);
    if (!format)
      return false;
    if ((*format == ExportFormat::WXM) && (fromWXM || fromWXMX))
      continue;
    if ((*format == ExportFormat::WXMX) && fromWXM)
      continue;
    return false;
  }
  return true;
}

//! Parses the command line, if it has asked for an --export
std::optional<cmdline::Settings> ParseForExport(const std::vector<wxString> &args) {
  if (!ExportRequested(args))
    return std::nullopt;
  wxCmdLineParser parser;
  {
    // A command line that doesn't parse is the worksheet window's to report
    wxLogNull noLog;
    if (cmdline::Parse(parser, args) != 0)
      return std::nullopt;
  }
  return cmdline::Interpret(parser);
}

//! Does the --export the settings ask for
int RunExports(const cmdline::Settings &settings) {
  wxLogNull noLog;
  const wxString &input = settings.filesToOpen.front();
  wxString error;
  const auto cells = ReadCells(input, &error);
  if (!cells) {
    ReportError(error);
    return exitFileOpenFailed;
  }
  for (const auto &file : settings.exports) {
    const bool ok = (ExportFormatFromFileName(file) == ExportFormat::WXMX)
      ? WriteWXMX(*cells, file, &error)
      : WriteOutput(Format::DocumentToWXM(*cells), file, &error);
    if (!ok) {
      ReportError(error);
      return exitExportFailed;
    }
  }
  return 0;
}
} // namespace

bool IsRequested(const std::vector<wxString> &args) {
  if (TextCommandRequested(args))
    return true;
  const auto settings = ParseForExport(args);
  return settings && ExportsNeedNoWindow(*settings);
}

std::optional<int> RunIfRequested(const std::vector<wxString> &args) {
  if (!TextCommandRequested(args)) {
    const auto settings = ParseForExport(args);
    if (settings && ExportsNeedNoWindow(*settings))
      return RunExports(*settings);
    return std::nullopt;
  }

  wxCmdLineParser parser;
  const int parseResult = cmdline::Parse(parser, args);
  if (parseResult == -1)
    return 0;
  if (parseResult != 0)
    return Trouble;
  const cmdline::Settings settings = cmdline::Interpret(parser);
  // wxWidgets' own messages (wxFFile's "can't open file", the zip reader's
  // complaints) would come with a time stamp and say the same as ours.
  wxLogNull noLog;
  const wxString output = settings.output.value_or(wxString());

  if (settings.printWXM && settings.textDiff) {
    ReportError(wxS("--print-wxm and --textdiff can't be combined."));
    return Trouble;
  }

  if (settings.printWXM) {
    if (settings.params.empty()) {
      ReportError(wxS("--print-wxm needs a worksheet to print."));
      return Trouble;
    }
    wxString text;
    for (const auto &file : settings.params) {
      wxString error;
      const auto wxm = FileToWXM(file, &error);
      if (!wxm) {
        ReportError(error);
        return Trouble;
      }
      text += *wxm;
    }
    wxString error;
    if (!WriteOutput(text, output, &error)) {
      ReportError(error);
      return Trouble;
    }
    return 0;
  }

  if (settings.params.size() != 2) {
    ReportError(wxS("--textdiff needs exactly two worksheets to compare."));
    return Trouble;
  }
  wxString texts[2];
  for (int i = 0; i < 2; i++) {
    wxString error;
    const auto wxm = FileToWXM(settings.params[i], &error);
    if (!wxm) {
      ReportError(error);
      return Trouble;
    }
    texts[i] = *wxm;
  }
  const wxString diff = UnifiedDiff(texts[0], texts[1], settings.params[0],
                                    settings.params[1]);
  wxString error;
  if (!WriteOutput(diff, output, &error)) {
    ReportError(error);
    return Trouble;
  }
  return diff.IsEmpty() ? Same : Different;
}

} // namespace wxm::worksheettext
