// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C) 2006-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2012 Doug Ilijev <doug.ilijev@gmail.com>
//            (C) 2014-2020 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file defines the class EditorCell

  EditorCell is the Cell type that represents the field that contains user
  input.
*/

#include "EditorCell.h"
#include "ClipboardText.h"
#include "XmlTree.h"
#include "MathImport.h"
#include "DigitGrouping.h"

#include "Bidi.h"
#include "CellImpl.h"
#include "CellPointers.h"
#include "MarkDown.h"
#include "UnicodeNames.h"
#include "UrlDetection.h"
#include "TypstMarkup.h"
#include "wxMaxima.h"
#include "wxMaximaFrame.h"
#include <algorithm>
#include <array>
#include <functional>
#include <optional>
#include <unordered_map>
#include <ranges>
#include <wx/clipbrd.h>
#include <wx/log.h>
#include <wx/sstream.h>
#include <wx/xml/xml.h>
#include <wx/regex.h>
#include <wx/tokenzr.h>
#include "RegexSearch.h"
#include "worksheet/WorksheetExport.h"

EditorCell::EditorCell(GroupCell *group, Configuration *config,
                       wxString text)
  : Cell(group, config), m_text(text) {
  // Do NOT translate '\r' to '\n' here: '\r' is wxMaxima's *soft* (word-wrap)
  // line break and '\n' is a *hard* one. Converting them freezes a transient
  // layout decision into permanent content -- e.g. when a cell is copied (the
  // copy ctor delegates here) after having been word-wrapped at a tiny/zero
  // width, every soft break became a hard one and the text stayed broken after
  // every word regardless of the real width. The Unicode line/paragraph
  // separators below are genuine hard breaks, so those do map to '\n'.
  text.Replace(wxS("\u2028"), "\n");
  text.Replace(wxS("\u2029"), "\n");
  if(m_configuration->GetMatchParens())
    {
      if(text == wxS("("))
        {
          SetValue(wxS("()"));
          CursorPosition(1);
        }
      else if(text == wxS("["))
        {
          SetValue(wxS("[]"));
          CursorPosition(1);
        }
      else if(text == wxS("{"))
        {
          SetValue(wxS("{}"));
          CursorPosition(1);
        }
      else SetValue(NormalizeLineEndings(text));
    }
  else SetValue(NormalizeLineEndings(text));
  m_height = m_charHeight + 2 * Scale_Px(2);
  m_center = m_height / 2;
  m_width = 2 * Scale_Px(2);
  SetStyle(TS_CODE_DEFAULT);
}

wxString EditorCell::EscapeHTMLChars(wxString input) {
  input.Replace(wxS("&"), wxS("&amp;"));
  input.Replace(wxS("\""), wxS("&quot;"));
  input.Replace(wxS("<"), wxS("&lt;"));
  input.Replace(wxS(">"), wxS("&gt;"));
  input.Replace(wxS("\n"), wxS("<br>\n"));
  input.Replace(wxS("\r"), wxS(" "));
  return input;
}

DEFINE_CELL(EditorCell)

namespace {
/*! Whether the character at \p pos is escaped by a backslash.

  In Maxima a backslash makes the next character an ordinary part of a name,
  so the "(" in "a\\(3" opens nothing (GH #528). A run of backslashes escapes
  itself pairwise: "\\\\(" is an escaped backslash followed by a real "(".
  So the character is escaped exactly when an odd number of backslashes
  immediately precedes it.
*/
bool IsEscaped(const wxString &text, size_t pos) {
  size_t backslashes = 0;
  while ((pos > backslashes) && (pos - backslashes - 1 < text.Length()) &&
         (text.at(pos - backslashes - 1) == wxS('\\')))
    backslashes++;
  return (backslashes % 2) == 1;
}

//! Whether the text in front of \p pos in Maxima code is inside a string.
//!
//! Used to decide whether a typed comment opener gets its closer
//! auto-inserted (GH #1641). Maxima comments nest and a quote inside a
//! comment starts no string, so both have to be tracked; a backslash escapes
//! the next character, inside a string and in a name alike.
bool InsideMaximaString(const wxString &text, size_t pos) {
  bool inString = false;
  size_t commentDepth = 0;
  size_t end = std::min(pos, text.Length());
  for (size_t i = 0; i < end; i++) {
    wxChar ch = text.at(i);
    wxChar next = (i + 1 < end) ? wxChar(text.at(i + 1)) : wxChar(0);
    if (inString) {
      if (ch == wxS('\\'))
        i++;
      else if (ch == wxS('"'))
        inString = false;
    } else if ((ch == wxS('/')) && (next == wxS('*'))) {
      commentDepth++;
      i++;
    } else if ((commentDepth > 0) && (ch == wxS('*')) && (next == wxS('/'))) {
      commentDepth--;
      i++;
    } else if (commentDepth == 0) {
      if (ch == wxS('\\'))
        i++;
      else if (ch == wxS('"'))
        inString = true;
    }
  }
  return inString;
}
} // namespace

// --- EditorCell split ----------------------------------------------------
// Two subclasses along the only axis that actually diverges: code vs. prose.
// CodeEditorCell is Maxima input (and the editor Maxima's questions are
// answered in - those expect Maxima input too); TextEditorCell is text and all
// sectioning levels (which differ only in font size). For now they add almost
// little behavior yet (the IsCodeEditor() discriminator and the StyleTypedText()
// code-vs-prose styling seam): most logic still lives in EditorCell keyed on
// m_type. Construction is funnelled through
// EditorCell::Create so every EditorCell is born as the right subtype. A cell's
// type never flips in place across the code/text boundary: the "Convert to ..."
// commands go through Worksheet::SetCellStyle, which builds a fresh GroupCell of
// the target type (hence the right subclass here) and records undo. So the
// instance's subclass always matches its role, ready for behavior to move into
// overrides. They live here rather than in the header because nothing outside
// this file needs to name them yet; they only reach the world via Create()/Copy().
class CodeEditorCell final : public EditorCell {
public:
  CodeEditorCell(GroupCell *group, Configuration *config, wxString text = {})
    : EditorCell(group, config, std::move(text)) {}
  CodeEditorCell(GroupCell *group, const CodeEditorCell &cell)
    : EditorCell(group, cell) {}
  std::unique_ptr<Cell> Copy(GroupCell *group) const override;
  bool IsCodeEditor() const override { return true; }
  //! Code cells get Maxima syntax styling instead of the prose default.
  void StyleTypedText() const override { StyleTextCode(); }
  //! Code input auto-closes a just-typed bracket/quote and %-prefixes a leading
  //! operator; prose does neither.
  wxString PreprocessNewValue(const wxString &text,
                              std::size_t &cursorPos) const override;
  //! Code cells always serialize as type="input".
  wxString XMLTypeAttribute() const override { return wxS(" type=\"input\""); }
  //! Code serializes to RTF snippet-by-snippet, keeping the syntax
  //! highlighting; prose maps its heading/text style in the base.
  wxString ToRTF() const override;
};

class TextEditorCell final : public EditorCell {
public:
  TextEditorCell(GroupCell *group, Configuration *config, wxString text = {})
    : EditorCell(group, config, std::move(text)) {}
  TextEditorCell(GroupCell *group, const TextEditorCell &cell)
    : EditorCell(group, cell) {}
  std::unique_ptr<Cell> Copy(GroupCell *group) const override;
};

DEFINE_CELL_COPY(CodeEditorCell)
DEFINE_CELL_COPY(TextEditorCell)

wxString CodeEditorCell::PreprocessNewValue(const wxString &text,
                                            std::size_t &cursorPos) const {
  wxString result = text;
  if (m_configuration->GetMatchParens()) {
    // A just-typed opening bracket/quote is auto-closed, with the caret placed
    // inside it.
    if (text == wxS("(")) {
      result = wxS("()");
      cursorPos = 1;
    } else if (text == wxS("[")) {
      result = wxS("[]");
      cursorPos = 1;
    } else if (text == wxS("{")) {
      result = wxS("{}");
      cursorPos = 1;
    } else if (text == wxS("\"")) {
      result = wxS("\"\"");
      cursorPos = 1;
    } else {
      cursorPos = result.Length();
    }
  } else {
    cursorPos = result.Length();
  }

  // A cell that starts with a binary operator is a continuation of the previous
  // result: prefix "%" so e.g. "*2" becomes "%*2".
  if (m_configuration->GetInsertAns()) {
    if (result == wxS("+") || result == wxS("*") || result == wxS("/") ||
        result == wxS("^") || result == wxS("=") || result == wxS(",")) {
      result = wxS("%") + result;
      cursorPos = result.Length();
    }
  }
  return result;
}

bool EditorCell::IsCodeType(CellType type) {
  return (type == MC_TYPE_INPUT) || (type == MC_TYPE_PROMPT);
}

std::unique_ptr<EditorCell> EditorCell::Create(GroupCell *group,
                                               Configuration *config,
                                               CellType type, wxString text) {
  if (IsCodeType(type))
    return std::make_unique<CodeEditorCell>(group, config, std::move(text));
  return std::make_unique<TextEditorCell>(group, config, std::move(text));
}

void EditorCell::AddDrawParameter(wxString param) {
  SaveValue();

  if (param == wxEmptyString)
    return;

  wxString paramTrimmed = param;
  paramTrimmed.Trim();
  if (paramTrimmed == wxEmptyString)
    return;

  size_t pos = 1;

  // Insert a comma in front of the parameter, if necessary
  wxString::const_iterator ch = m_text.begin();
  bool commaNeededBefore = false;
  bool commaNeededAfter = false;
  while (ch < m_text.end()) {
    if ((*ch == wxS('(')) || (*ch == wxS('[')) || (*ch == wxS(',')))
      commaNeededBefore = false;
    else {
      if (!((*ch == wxS(' ')) || (*ch == wxS('\n')) || (*ch == wxS('\r')) ||
            (*ch == wxS('\t'))))
        commaNeededBefore = true;
    }

    if (pos > CursorPosition())
      break;
    else {
      ++ch;
      ++pos;
    }
  }

  // if(ch < m_text.end())
  //  ++ch;

  while (ch < m_text.end()) {
    if ((*ch == wxS(')')) || (*ch == wxS(']')) || (*ch == wxS(','))) {
      commaNeededAfter = false;
      break;
    }
    if ((*ch != wxS(' ')) && (*ch != wxS('\n')) && (*ch != wxS('\r')) &&
        (*ch != wxS('\t'))) {
      commaNeededAfter = true;
      break;
    }

    ++ch;
    ++pos;
  }

  if (commaNeededAfter)
    param += wxS(",");

  wxString textAfterParameter =
    m_text.Right(m_text.Length() - CursorPosition());
  m_text = m_text.Left(CursorPosition());
  m_text.Trim();
  if (commaNeededBefore) {
    m_text += wxS(",");
    CursorMove(1);
  }

  wxStringTokenizer lines(param, wxS("\n"), wxTOKEN_RET_EMPTY_ALL);
  while (lines.HasMoreTokens()) {
    // Todo: Don't insert a newline if we are at the beginning of a line.
    ProcessNewline(false);
    wxString line = lines.GetNextToken();
    line.Trim(false);
    m_text += line;
    CursorMove(line.Length());
  }
  m_text += textAfterParameter;
  StyleText();
  ContainsChanges(true);
}

void EditorCell::SearchStartedHere(size_t index) const {
  m_viewCellPointers->SetSearchStart(const_cast<EditorCell *>(this), index);
}

void EditorCell::SearchStartedHere() const {
  m_viewCellPointers->SetSearchStart(const_cast<EditorCell *>(this),
                                 CursorPosition());
}

void EditorCell::MouseSelectionStartedHere() const {
  m_viewCellPointers->SetMouseSelectionStart(const_cast<EditorCell *>(this));
}

void EditorCell::KeyboardSelectionStartedHere() const {
  m_viewCellPointers->SetKeyboardSelectionStart(const_cast<EditorCell *>(this));
}

wxString EditorCell::GetFullCommandUnderCursor() {
  if (!IsActive())
    return wxEmptyString;

  if (m_text == wxEmptyString)
    return wxEmptyString;

  wxString result;
  size_t pos = 1;

  wxString::const_iterator ch = m_text.begin();
  while (ch < m_text.end()) {
    result += *ch;
    if (*ch == wxS('\\')) {
      ++ch;
      ++pos;
      if (ch < m_text.end())
        result += *ch;
    } else {
      if ((*ch == ';') || (*ch == '$')) {
        if (CursorPosition() < pos)
          return result;
        result.Clear();
      }
    }

    if (ch < m_text.end()) {
      ++ch;
      ++pos;
    }
  }
  return result;
}

wxString EditorCell::PrependNBSP(wxString input) {
  bool firstSpace = true;
  wxString retval;

  input.Replace(wxS("\r"), wxS(" "));

  for (const auto &ch : input) {
    if (ch == wxS('\n'))
      firstSpace = true;

    if (ch == wxS(' ')) {
      if (firstSpace) {
        firstSpace = false;
        retval += ch;
      } else
        retval += wxS("\u00A0");
    } else {
      retval += ch;
      firstSpace = true;
    }
  }
  return retval;
}

EditorCell::EditorCell(GroupCell *group, const EditorCell &cell)
  : EditorCell(group, cell.m_configuration, cell.m_text) {
  CopyCommonData(cell);
  m_history = cell.m_history;
  if (cell.m_formatState)
    m_formatState = std::make_unique<FormatState>(*cell.m_formatState);
}

wxString EditorCell::ToString() const { return ToString(false); }

wxString EditorCell::ToString(bool dontLimitToSelection) const {
  // Soft breaks live in a side table, never in m_text, so the content needs no
  // scrubbing before it is handed out.
  wxString text = m_text;
  // Convert non-breakable spaces to breakable ones
  text.Replace(wxS("\u00a0"), wxS(" "));

  if (SelectionActive() && (!dontLimitToSelection)) {
    auto start = SelectionLeft();
    auto end   = SelectionRight();
    if (start >= m_text.Length())
      {
        if(m_text.Length() > 0)
          start = m_text.Length() - 1;
        else
          start = 0;
      }
    if(end > 0)
      end--;
    text = m_text.SubString(start, end);
  }
  return text;
}

wxString EditorCell::ToMatlab() const { return ToMatlab(false); }

wxString EditorCell::ToMatlab(bool dontLimitToSelection) const {
  wxString text = m_text;
  // Convert non-breakable spaces to breakable ones
  text.Replace(wxS("\u00a0"), wxS(" "));

  if (SelectionActive() && (!dontLimitToSelection)) {
    auto start = SelectionLeft();
    auto end   = SelectionRight();
    if (start >= m_text.Length())
      {
        if(m_text.Length() > 0)
          start = m_text.Length() - 1;
        else
          start = 0;
      }
    if(end > 0)
      end--;
    text = m_text.SubString(start, end);
  }
  return text;
}

wxString CodeEditorCell::ToRTF() const {
  // The (dead in practice) MC_TYPE_PROMPT case: prompts are code editors by
  // construction (see EditorCell::IsCodeType), but the visible (%i1) labels
  // are TextCells, so an EditorCell of this type shouldn't occur.
  if (m_type == MC_TYPE_PROMPT)
    return wxString::Format(wxS("\\cf%li"), static_cast<long>(GetTextStyle())) +
      wxS("\\pard\\s22\\li1105\\lin1105\\fi-1105\\f0\\fs24 ") +
      RTFescape(GetValue()) + wxS("\n");

  wxString retval(wxS(" "));
  for (const auto &textSnippet : m_styledText) {
    wxString escaped = RTFescape(textSnippet.GetText());

    if (textSnippet.IsStyleSet()) {
      retval +=
        wxString::Format(wxS("\\cf%li "), static_cast<long>(textSnippet.GetTextStyle()));
      retval += escaped;
    } else {
      retval += wxString::Format(wxS("\\cf%li "), static_cast<long>(TS_CODE_DEFAULT));
      retval += wxS("{") + escaped + wxS("}\n");
    }
    if (textSnippet.GetText().Contains(wxS("\n"))) {
      retval += wxS("\\pard\\s21\\li1105\\lin1105\\f0\\fs24 ");
    }
  }
  retval += wxString::Format(wxS("\\cf%li "), static_cast<long>(TS_CODE_DEFAULT));
  return retval;
}

wxString EditorCell::ToRTF() const {
  wxString retval;

  switch (m_type) {
  case MC_TYPE_TITLE:
    retval += wxS("\\pard\\s16\\b\\f0\\fs56 ") + FormattedRTF(0, m_text.Length(), false) + wxS("\n");
    break;
  case MC_TYPE_SECTION:
    retval += wxS("\\pard\\s1\\b\\f0\\fs40 ") + FormattedRTF(0, m_text.Length(), false) + wxS("\n");
    break;
  case MC_TYPE_SUBSECTION:
    retval += wxS("\\pard\\s2\\b\\f0\\fs36 ") + FormattedRTF(0, m_text.Length(), false) + wxS("\n");
    break;
  case MC_TYPE_SUBSUBSECTION:
    retval += wxS("\\pard\\s3\\b\\f0\\fs32 ") + FormattedRTF(0, m_text.Length(), false) + wxS("\n");
    break;
  case MC_TYPE_HEADING5:
    retval += wxS("\\pard\\s4\\b\\f0\\fs32 ") + FormattedRTF(0, m_text.Length(), false) + wxS("\n");
    break;
  case MC_TYPE_HEADING6:
    retval += wxS("\\pard\\s5\\b\\f0\\fs32 ") + FormattedRTF(0, m_text.Length(), false) + wxS("\n");
    break;
  case MC_TYPE_TEXT:
    retval += wxS("\\pard\\s0 ") + FormattedRTF(0, m_text.Length(), true);
    break;
  // MC_TYPE_INPUT and MC_TYPE_PROMPT are code types (see IsCodeType); they
  // never occur here since CodeEditorCell overrides ToRTF().
  default:
    retval += wxS("\\pard\\s0 ") + FormattedRTF(0, m_text.Length(), false);
    break;
  }
  return retval;
}

namespace {
/*! Replace each tab of a code cell by spaces up to the next tab stop

  On screen a tab reaches the next stop 4 space widths further on (see
  EditorCell::NextTabStop()). LaTeX would read it as one ordinary space, and
  drop it entirely at the start of a line, so indentation made of tabs
  vanished from the export (GH #2817). Counting characters instead of pixels
  is exact for indentation, which is all whitespace.
 */
wxString ExpandTabsForTeX(const wxString &text) {
  if (text.Find(wxS('\t')) == wxNOT_FOUND)
    return text;
  constexpr std::size_t tabWidth = 4;
  wxString result;
  std::size_t column = 0;
  for (const wxUniChar ch : text) {
    if (ch == wxS('\t')) {
      const std::size_t spaces = tabWidth - (column % tabWidth);
      result.Append(wxS(' '), spaces);
      column += spaces;
      continue;
    }
    result += ch;
    column = (ch == wxS('\n')) ? 0 : column + 1;
  }
  return result;
}
} // namespace

wxString EditorCell::ToTeX() const {
  wxString text = m_text;
  if (m_type == MC_TYPE_INPUT)
    text = ExpandTabsForTeX(text);
  if (!text.StartsWith(wxS("TeX:"))) {
    // A text cell's links (GH #2396) become \url{}s. They are taken out
    // before the character escaping below and put back at the end, since
    // \url{} wants the address verbatim. Headings keep theirs as text:
    // they end up inside \section{} and friends, where \url{} can't cope
    // with a "#" or "%".
    std::vector<wxString> links;
    if (m_type == MC_TYPE_TEXT)
      text = wxm::ProtectUrls(text, links);
    // LaTeX's special characters stand in for themselves only after every
    // other replacement below has run: the commands those insert contain
    // backslashes and braces of their own, which mustn't be escaped, and a
    // non-breaking space becomes a "~", which mustn't turn into \sim. So they
    // are parked in characters from Unicode's private use area first.
    // (The URL placeholders use U+E001 and U+E002.)
    static const std::array<std::pair<wxUniChar, wxString>, 7> special = {{
        {wxUniChar(0xE010), wxS("\\textbackslash{}")},
        {wxUniChar(0xE011), wxS("\\{")},
        {wxUniChar(0xE012), wxS("\\}")},
        {wxUniChar(0xE013), wxS("\\#")},
        {wxUniChar(0xE014), wxS("\\textasciitilde{}")},
        {wxUniChar(0xE015), wxS("\\textasciicircum{}")},
        {wxUniChar(0xE016), wxS("~")}}};
    const wxString specialChars = wxS("\\{}#~^\u00a0");
    for (size_t i = 0; i < special.size(); ++i)
      text.Replace(wxString(specialChars[i]), wxString(special[i].first));
    text.Replace(wxS("\u00B0"), wxS("\\ensuremath{^\\circ}"));
    text.Replace(wxS("\u2212"), wxS("-")); // unicode minus sign
    text.Replace(wxS("\u2052"), wxS("-")); // commercial minus sign
    text.Replace(wxS("\uFE63"), wxS("-")); // unicode small minus sign
    text.Replace(wxS("\uFF0D"), wxS("-")); // unicode big minus sign
    text.Replace(wxS("\uFF0B"), wxS("+")); // unicode big plus
    text.Replace(wxS("\uFB29"), wxS("+")); // hebrew alternate plus
    text.Replace(wxS("\u03B1"), wxS("\\ensuremath{\\alpha}"));
    text.Replace(wxS("\u00B1"), wxS("\\ensuremath{\\pm}"));
    text.Replace(wxS("\u00B2"), wxS("\\ensuremath{^2}"));
    text.Replace(wxS("\u00B3"), wxS("\\ensuremath{^3}"));
    text.Replace(wxS("\u221A"), wxS("\\ensuremath{\\sqrt{}}"));
    text.Replace(wxS("\u2148"), wxS("\\ensuremath{\\mathrm{i}}"));
    text.Replace(wxS("\u2147"), wxS("\\ensuremath{\\mathrm{e}}"));
    text.Replace(wxS("\u210f"), wxS("\\ensuremath{\\hbar}"));
    text.Replace(wxS("\u2203"), wxS("\\ensuremath{\\exists}"));
    text.Replace(wxS("\u2204"), wxS("\\ensuremath{\\nexists}"));
    text.Replace(wxS("\u2208"), wxS("\\ensuremath{\\in}"));
    text.Replace(wxS("\u21D2"), wxS("\\ensuremath{\\Longrightarrow}"));
    text.Replace(wxS("\u221e"), wxS("\\ensuremath{\\infty}"));
    text.Replace(wxS("\u22C0"), wxS("\\ensuremath{\\wedge}"));
    text.Replace(wxS("\u22C1"), wxS("\\ensuremath{\\vee}"));
    text.Replace(wxS("\u22bb"), wxS("\\ensuremath{\\oplus}"));
    text.Replace(wxS("\u22BC"), wxS("\\ensuremath{\\overline{\\wedge}}"));
    text.Replace(wxS("\u22BD"), wxS("\\ensuremath{\\overline{\\vee}}"));
    text.Replace(wxS("\u21D4"), wxS("\\ensuremath{\\Leftrightarrow}"));
    text.Replace(wxS("\u2284"), wxS("\\ensuremath{\\not\\subset}"));
    text.Replace(wxS("\u25B6"), wxS("\\ensuremath{\\blacktriangleright}"));
    text.Replace(wxS("\u25B8"), wxS("\\ensuremath{\\blacktriangleright}"));
    text.Replace(wxS("\u00AC"), wxS("\\ensuremath{\\neg}"));
    text.Replace(wxS("\u22C3"), wxS("\\ensuremath{\\cup}"));
    text.Replace(wxS("\u22C2"), wxS("\\ensuremath{\\cap}"));
    text.Replace(wxS("\u2286"), wxS("\\ensuremath{\\subseteq}"));
    text.Replace(wxS("\u2282"), wxS("\\ensuremath{\\subset}"));
    text.Replace(wxS("\u2288"), wxS("\\ensuremath{\\not\\subseteq}"));
    text.Replace(wxS("\u0127"), wxS("\\ensuremath{\\hbar}"));
    text.Replace(wxS("\u0126"), wxS("\\ensuremath{\\bar{H}}"));
    text.Replace(wxS("\u2205"), wxS("\\ensuremath{\\emptyset}"));
    text.Replace(wxS("\u00BD"), wxS("\\ensuremath{\\frac{1}{2}}"));
    text.Replace(wxS("\u03B2"), wxS("\\ensuremath{\\beta}"));
    text.Replace(wxS("\u03B3"), wxS("\\ensuremath{\\gamma}"));
    text.Replace(wxS("\u03B4"), wxS("\\ensuremath{\\delta}"));
    text.Replace(wxS("\u03B5"), wxS("\\ensuremath{\\epsilon}"));
    text.Replace(wxS("\u03B6"), wxS("\\ensuremath{\\zeta}"));
    text.Replace(wxS("\u03B7"), wxS("\\ensuremath{\\eta}"));
    text.Replace(wxS("\u03B8"), wxS("\\ensuremath{\\theta}"));
    text.Replace(wxS("\u03B9"), wxS("\\ensuremath{\\iota}"));
    text.Replace(wxS("\u03BA"), wxS("\\ensuremath{\\kappa}"));
    text.Replace(wxS("\u03BB"), wxS("\\ensuremath{\\lambda}"));
    text.Replace(wxS("\u03BC"), wxS("\\ensuremath{\\mu}"));
    text.Replace(wxS("\u03BD"), wxS("\\ensuremath{\\nu}"));
    text.Replace(wxS("\u03BE"), wxS("\\ensuremath{\\xi}"));
    text.Replace(wxS("\u03BF"), wxS("o"));
    text.Replace(wxS("\u03C0"), wxS("\\ensuremath{\\pi}"));
    text.Replace(wxS("\u03C1"), wxS("\\ensuremath{\\rho}"));
    text.Replace(wxS("\u03C3"), wxS("\\ensuremath{\\sigma}"));
    text.Replace(wxS("\u03C4"), wxS("\\ensuremath{\\tau}"));
    text.Replace(wxS("\u03C5"), wxS("\\ensuremath{\\upsilon}"));
    text.Replace(wxS("\u03C6"), wxS("\\ensuremath{\\phi}"));
    text.Replace(wxS("\u03C7"), wxS("\\ensuremath{\\chi}"));
    text.Replace(wxS("\u03C8"), wxS("\\ensuremath{\\psi}"));
    text.Replace(wxS("\u03C9"), wxS("\\ensuremath{\\omega}"));
    text.Replace(wxS("\u0391"), wxS("A"));
    text.Replace(wxS("\u0392"), wxS("B"));
    text.Replace(wxS("\u0393"), wxS("\\ensuremath{\\Gamma}"));
    text.Replace(wxS("\u0394"), wxS("\\ensuremath{\\Delta}"));
    text.Replace(wxS("\u0395"), wxS("E"));
    text.Replace(wxS("\u0396"), wxS("Z"));
    text.Replace(wxS("\u0397"), wxS("H"));
    text.Replace(wxS("\u0398"), wxS("\\ensuremath{\\Theta}"));
    text.Replace(wxS("\u0399"), wxS("I"));
    text.Replace(wxS("\u039A"), wxS("K"));
    text.Replace(wxS("\u039B"), wxS("\\ensuremath{\\Lambda}"));
    text.Replace(wxS("\u039C"), wxS("M"));
    text.Replace(wxS("\u039D"), wxS("N"));
    text.Replace(wxS("\u039E"), wxS("\\ensuremath{\\Xi}"));
    text.Replace(wxS("\u039F"), wxS("O"));
    text.Replace(wxS("\u03A0"), wxS("\\ensuremath{\\Pi}"));
    text.Replace(wxS("\u03A1"), wxS("P"));
    text.Replace(wxS("\u03A3"), wxS("\\ensuremath{\\Sigma}"));
    text.Replace(wxS("\u03A4"), wxS("T"));
    text.Replace(wxS("\u03A5"), wxS("\\ensuremath{\\Upsilon}"));
    text.Replace(wxS("\u03A6"), wxS("\\ensuremath{\\Phi}"));
    text.Replace(wxS("\u03A7"), wxS("X"));
    text.Replace(wxS("\u03A8"), wxS("\\ensuremath{\\Psi}"));
    text.Replace(wxS("\u03A9"), wxS("\\ensuremath{\\Omega}"));
    text.Replace(wxS("\u2202"), wxS("\\ensuremath{\\partial}"));
    text.Replace(wxS("\u222b"), wxS("\\ensuremath{\\int}"));
    text.Replace(wxS("\u2245"), wxS("\\ensuremath{\\approx}"));
    text.Replace(wxS("\u221d"), wxS("\\ensuremath{\\propto}"));
    text.Replace(wxS("\u2260"), wxS("\\ensuremath{\\neq}"));
    text.Replace(wxS("\u2264"), wxS("\\ensuremath{\\leq}"));
    text.Replace(wxS("\u2265"), wxS("\\ensuremath{\\geq}"));
    text.Replace(wxS("\u226A"), wxS("\\ensuremath{\\ll}"));
    text.Replace(wxS("\u226B"), wxS("\\ensuremath{\\gg}"));
    text.Replace(wxS("\u220e"), wxS("\\ensuremath{\\blacksquare}"));
    text.Replace(wxS("\u2263"), wxS("\\ensuremath{\\equiv}"));
    text.Replace(wxS("\u2211"), wxS("\\ensuremath{\\sum}"));
    text.Replace(wxS("\u220F"), wxS("\\ensuremath{\\prod}"));
    text.Replace(wxS("\u2225"), wxS("\\ensuremath{\\parallel}"));
    text.Replace(wxS("\u27C2"), wxS("\\ensuremath{\\bot}"));
    text.Replace(wxS("_"), wxS("\\_"));
    text.Replace(wxS("$"), wxS("\\$"));
    text.Replace(wxS("%"), wxS("\\%"));
    text.Replace(wxS("&"), wxS("\\&"));
    text.Replace(wxS("@"), wxS("\\ensuremath{@}"));
    text.Replace(wxS("<"), wxS("\\ensuremath{<}"));
    text.Replace(wxS(">"), wxS("\\ensuremath{>}"));
    text.Replace(wxS("\u219D"), wxS("\\ensuremath{\\rightsquigarrow}"));
    text.Replace(wxS("\u2192"), wxS("\\ensuremath{\\rightarrow}"));
    text.Replace(wxS("\u27F6"), wxS("\\ensuremath{\\longrightarrow}"));
    // Now we might want to introduce some markdown:
    MarkDownTeX MarkDown(m_configuration);
    if (m_type != MC_TYPE_INPUT) {
      // A heading ends up inside \section{} and friends, where an empty line
      // (which MarkDown() puts between two lines of text) is an error.
      if (m_type != MC_TYPE_TEXT)
        text.Replace(wxS("\n"), wxS(" "));
      text = MarkDown.MarkDown(text);
    }
    else {
      // Each line after the first starts with an empty \mbox{}, for two
      // reasons:
      //  - TeX throws away the glue at the start of a line that follows a
      //    line break, so without a box in front of it the
      //    indentation ("\ "s) of every line but the first vanished
      //    (GH #2817).
      //  - It keeps a line that starts with "[" -- a parallel assignment like
      //    "[x,y]:[1,2]" (GH #2785) -- from being read as the optional
      //    argument of the "\\" before it: "\\" skips the line break looking
      //    for one, and then failed with "Missing number".
      // It goes after the newline: a "}" at the end of a line would turn that
      // newline into a space at the start of the next one.
      text.Replace(wxS("\n"), wxS("\\\\\n\\mbox{}"));
      text.Replace(wxS(" "), wxS("\\ "));
    }
    for (const auto &[marker, tex] : special)
      text.Replace(wxString(marker), tex);
    text = wxm::RestoreUrls(text, links, [](const wxString &url) {
      return wxS("\\url{") + url + wxS("}");
    });
  } else {
    text = text.Mid(5, text.Length());
  }
  return text;
}

wxString EditorCell::ToTypst() const {
  // Code is shown verbatim
  if (m_type == MC_TYPE_INPUT)
    return wxm::typst::RawBlock(m_text, wxS("maxima"));
  // A text cell's links become #link()s, which want the address unescaped,
  // so they are taken out before the escaping and put back afterwards.
  // Headings keep theirs as text, as the LaTeX export does.
  std::vector<wxString> links;
  wxString text = m_text;
  if (m_type == MC_TYPE_TEXT)
    text = wxm::ProtectUrls(text, links);
  text = wxm::typst::Markup(text, m_type == MC_TYPE_TEXT);
  if (m_type == MC_TYPE_TEXT) {
    MarkDownTypst markDown(m_configuration);
    text = markDown.MarkDown(text);
  }
  return wxm::RestoreUrls(text, links, [](const wxString &url) {
    return wxS("#link(") + wxm::typst::String(url) + wxS(")");
  });
}

wxString EditorCell::ToXML() const {
  wxString xmlstring = XMLescape(m_text);
  // Handle hard and soft line breaks separately
  xmlstring.Replace(wxS("&#0A;"), wxS("</line>\n<line>"));
  xmlstring.Replace(wxS("&#0D;"), wxS(" "));
  // XMLescape() writes a newline as "&#x0A;", which the line above doesn't
  // match, so the whole text is one <line> - and its formatting is saved as
  // attributes of it (see TextFormat.h), counted from the start of the text.
  wxString lineAttributes;
  if (m_formatState) {
    lineAttributes = TextFormat::LineAttributes(m_text, GetFormats(), 0, m_text.Length());
    // Attributes of a newer version, kept as long as the text they were
    // made for is unchanged.
    const auto &unknown = m_formatState->unknownLineAttributes;
    if ((unknown.size() == 1) && (unknown.front().first == m_text))
      lineAttributes += unknown.front().second;
  }
  xmlstring = wxS("<line") + lineAttributes + wxS(">") + xmlstring + wxS("</line>\n");
  wxString head = wxS("<editor");
  head += GetXMLFlags();
  head += XMLTypeAttribute();
  head += wxS(">\n");

  return head + xmlstring + wxS("</editor>\n");
}

wxString EditorCell::XMLTypeAttribute() const {
  switch (m_type) {
  case MC_TYPE_TEXT:
    return wxS(" type=\"text\"");
  case MC_TYPE_TITLE:
    return wxS(" type=\"title\" sectioning_level=\"1\"");
  case MC_TYPE_SECTION:
    return wxS(" type=\"section\" sectioning_level=\"2\"");
  case MC_TYPE_SUBSECTION:
    return wxS(" type=\"subsection\" sectioning_level=\"3\"");
  case MC_TYPE_SUBSUBSECTION:
    // We save subsubsections as subsections with a higher sectioning level:
    // This makes them backwards-compatible in the way that they are displayed
    // as subsections on old wxMaxima installations.
    return wxS(" type=\"subsection\" sectioning_level=\"4\"");
  case MC_TYPE_HEADING5:
    return wxS(" type=\"subsection\" sectioning_level=\"5\"");
  case MC_TYPE_HEADING6:
    return wxS(" type=\"subsection\" sectioning_level=\"6\"");
  case MC_TYPE_INPUT:
  default:
    return wxS(" type=\"input\"");
  }
}

void EditorCell::ConvertNumToUNicodeChar() {
  if (CursorPosition() == 0)
    return;
  int numLen = 0;
  wxString::const_iterator it = m_text.begin() + CursorPosition();
  while (it != m_text.begin()) {
    --it;
    wxChar ch = *it;
    if (((ch >= '0') && (ch <= '9')) ||
        ((ch >= 'a') && (ch <= 'f')) ||
        ((ch >= 'A') && (ch <= 'F'))) {
      numLen++;
      CursorMove(-1);
    } else
      break;
  }

  wxString numString =
    m_text.SubString(CursorPosition(),
                     CursorPosition() + numLen - 1);
  long number;
  if (!numString.ToLong(&number, 16))
    return;

  wxString newChar;
  {
    wxLogNull suppressConversationErrors;
    newChar = wxChar(number);
  }
  m_text = m_text.Left(CursorPosition()) + newChar +
    m_text.Right(m_text.Length() - CursorPosition() - numLen);
  CursorMove(newChar.Length());
}

bool EditorCell::NeedsRecalculation(AFontSize fontSize) const {
  if (Cell::NeedsRecalculation(fontSize))
    return true;
  if (m_isDirty) {
    Configuration::g_stats.recalculationNeeded_EditorDirty++;
    return true;
  }
  return false;
}

void EditorCell::Recalculate(AFontSize fontsize) const {
  if(NeedsRecalculation(fontsize))
    {
      // Needs to be before the StyleText() as it sets m_fontsize_scaled
      Cell::Recalculate(fontsize);
      // Perhaps we should test if the fons have actually changed here.
      FontsChanged();
      m_isDirty = false;
      m_widths.clear();
      StyleText();
      SetFont(m_configuration->GetRecalcDC());

      // Measure the text height using characters that might extend below or above
      // the region ordinary characters move in.
      wxCoord charWidth, charDescent;
      wxDC *dc = m_configuration->GetRecalcDC();
      m_configuration->TextExtent(dc, wxS("äXÄgy"), &charWidth, &m_charHeight, &charDescent);
      // The extent of the text of a line that holds nothing but plain text.
      const wxCoord plainHeight = m_charHeight;
      const wxCoord plainAscent = m_charHeight - charDescent;

      // We want a little bit of vertical space between two text lines (and between
      // two labels).
      m_charHeight += 2 * MC_TEXT_PADDING;
      wxCoord width = 0, tokenwidth, tokenheight, linewidth = 0;

      if (m_text == wxEmptyString)
        width = charWidth;

      m_numberOfLines = 1;

      // In a text cell a line grows when something in it reaches above or
      // below the plain text: superscripts, subscripts, or characters the font
      // doesn't have and a taller fallback font draws. Code cells keep their
      // fixed grid of lines.
      const bool lineHeightsVary = !IsCodeEditor();
      std::vector<LineSlot> lineSlots(1);
      // How far a bold or italic font's ascent and descent differ from the
      // plain font's. They are the same design, but on MSW a bold font's
      // extent can be a pixel taller, which made every line containing bold
      // text a pixel taller than the others. Measured once per font, with
      // the same characters as the plain text's extent above.
      std::array<std::optional<wxSize>, TextFormat::FontVariants> metricsDelta;
      auto fontMetricsDelta = [&](TextFormat::Format fontFormat) {
        std::optional<wxSize> &delta = metricsDelta.at(TextFormat::FontIndex(fontFormat));
        if (!delta) {
          wxCoord w, h, d;
          m_configuration->TextExtent(dc, wxS("äXÄgy"), &w, &h, &d);
          delta = wxSize((h - d) - plainAscent, d - charDescent);
        }
        return *delta;
      };

      for (auto &textSnippet : m_styledText) {
        if ((textSnippet.GetText().StartsWith(wxS('\n')) ||
             (textSnippet.GetText().StartsWith(wxS('\r'))))) {
          m_numberOfLines++;
          linewidth = textSnippet.GetIndentPixels();
          if (lineHeightsVary)
            lineSlots.emplace_back();
        } else if (textSnippet.GetText() == wxS("\t")) {
          // A tab's width depends on where it starts on the line, so unlike
          // every other token it must never be cached via SetWidth().
          linewidth = NextTabStop(linewidth);
          width = std::max(width, linewidth);
        } else {
          if (lineHeightsVary) {
            wxCoord descent;
            const TextFormat::Format fontFormat =
              textSnippet.GetFormat() & TextFormat::WidthAffecting;
            // What the font's own design adds above and below the plain
            // text's extent; only bold and italic text gets it subtracted.
            wxSize fontDelta;
            if (fontFormat != TextFormat::None) {
              const wxFont previousFont = dc->GetFont();
              dc->SetFont(GetFont(fontFormat));
              m_configuration->TextExtent(dc, textSnippet.GetText(), &tokenwidth, &tokenheight, &descent);
              if (!(fontFormat & TextFormat::VerticalPosition))
                fontDelta = fontMetricsDelta(fontFormat);
              dc->SetFont(previousFont);
            } else
              m_configuration->TextExtent(dc, textSnippet.GetText(), &tokenwidth, &tokenheight, &descent);
            // Put this snippet's baseline where the plain text has it, moved
            // up or down if it is a superscript or a subscript.
            const wxCoord yOffset = plainAscent - (tokenheight - descent) +
              BaselineShift(textSnippet.GetFormat(), plainAscent);
            textSnippet.SetYOffset(yOffset);
            // The line only grows for what reaches beyond the extent the
            // snippet's font has anyway: a raised or lowered snippet, or a
            // character a taller fallback font draws.
            LineSlot &slot = lineSlots.back();
            slot.above = std::max(slot.above, -yOffset - fontDelta.x);
            slot.below = std::max(slot.below,
                                  yOffset + tokenheight - plainHeight - fontDelta.y);
          } else if ((textSnippet.GetFormat() & TextFormat::WidthAffecting) ||
                     !textSnippet.GetDigitGaps().empty())
            tokenwidth = SnippetWidth(textSnippet);
          else
            m_configuration->TextExtent(dc, textSnippet.GetText(), &tokenwidth, &tokenheight);
          textSnippet.SetWidth(tokenwidth);
          linewidth += tokenwidth;
          width = std::max(width, linewidth);
        }
      }

      // Handle folding
      if (FirstLineOnlyEditor()) {
        m_numberOfLines = 1;
        lineSlots.resize(1);
      }

      // Where each line starts. Only needed if a line is taller than the
      // others: most cells keep an empty m_lineSlots and a fixed line height.
      m_lineSlots.clear();
      if (std::any_of(lineSlots.begin(), lineSlots.end(), [](const LineSlot &slot) {
        return (slot.above > 0) || (slot.below > 0);
      })) {
        wxCoord top = 0;
        for (auto &slot : lineSlots) {
          top += slot.above;
          slot.top = top;
          top += m_charHeight + slot.below;
        }
        m_lineSlots = std::move(lineSlots);
      }

      // Add a line border
      m_width = width + 2 * Scale_Px(2);

      // Calculate the cell height
      if (!m_lineSlots.empty())
        m_height = m_lineSlots.back().top + m_charHeight + m_lineSlots.back().below +
          2 * Scale_Px(2);
      else if (FirstLineOnlyEditor())
        m_height = m_charHeight + 2 * Scale_Px(2);
      else
        m_height =
            m_numberOfLines * m_charHeight + 2 * static_cast<size_t>(Scale_Px(2));

      if (m_height < m_charHeight + 2 * Scale_Px(2))
        m_height = (m_charHeight) + 2 * Scale_Px(2);

      // The center is in the middle of the 1st line's plain text
      m_center = LineTop(0) + m_charHeight / 2;
      m_height = std::max(m_height.GetOrElse(0), m_charHeight + 2 * Scale_Px(2));

      // Our height/center just changed. The cached list geometry (GetHeightList(),
      // GetCenterList(), GetMaxDrop()) of this cell and of every preceding cell on
      // the same draw list -- e.g. the "(%i1)" prompt label that the containing
      // GroupCell sums up to find its input height -- now has to be recomputed.
      // Recalculate() does not go through ResetSize(), so we invalidate it here;
      // otherwise the GroupCell keeps the old input height and does not grow when
      // the user adds a line to an (already evaluated) input cell.
      InvalidateListCache();

      m_containsChanges = false;
    }
}

wxString EditorCell::ToHTML() const {
  wxString retval;

  for (const auto &tmp : OnList(this)) {
    for (const auto &textSnippet : tmp.m_styledText) {
      wxString text = PrependNBSP(EscapeHTMLChars(textSnippet.GetText()));

      if (textSnippet.IsStyleSet()) {
        switch (textSnippet.GetTextStyle()) {
        case TS_CODE_COMMENT:
          retval +=
            wxS("<span class=\"code_comment\">") + text + wxS("</span>");
          break;
        case TS_CODE_VARIABLE:
          retval +=
            wxS("<span class=\"code_variable\">") + text + wxS("</span>");
          break;
        case TS_CODE_FUNCTION:
          retval +=
            wxS("<span class=\"code_function\">") + text + wxS("</span>");
          break;
        case TS_CODE_NUMBER:
          retval += wxS("<span class=\"code_number\">") + text + wxS("</span>");
          break;
        case TS_CODE_STRING:
          retval += wxS("<span class=\"code_string\">") + text + wxS("</span>");
          break;
        case TS_CODE_OPERATOR:
          retval +=
            wxS("<span class=\"code_operator\">") + text + wxS("</span>");
          break;
        case TS_CODE_LISP:
          retval += wxS("<span class=\"code_lisp\">") + text + wxS("</span>");
          break;
        case TS_CODE_ENDOFLINE:
        default:
          retval +=
            wxS("<span class=\"code_endofline\">") + text + wxS("</span>");
          break;
        }
      } else
        retval += text;
    }
  }
  return retval;
}

wxPoint EditorCell::SelectionLineSpan(size_t lineStart, size_t lineEnd,
                                      wxCoord *width) {
  size_t column, line;
  PositionToXY(lineStart, &column, &line);
  wxPoint point = LineColumnToPoint(line, column, lineStart);
  *width = 0;
  if (lineEnd <= lineStart)
    return point;

  // Both edges come from the very function that places the caret, rather
  // than one caret position plus a separately measured width: the caret (and
  // Draw()) add up the widths of the individual styled text snippets, while
  // measuring the selected text as one string lets the font kern or ligate
  // across snippet boundaries - which, with many TrueType fonts, gives a
  // different width and left the highlight a few pixels off the text.
  //
  // lineEnd's own line and column are forced to the ones lineStart has: at a
  // soft break lineEnd is where the *next* display line begins, which is
  // where PositionToPoint(lineEnd) would put it.
  const wxCoord endX =
    LineColumnToPoint(line, column + (lineEnd - lineStart), lineEnd).x;

  // Whichever edge is further left is where the rectangle starts. On a
  // right-to-left line the selected run is drawn from its *end* leftwards,
  // so that is lineEnd's edge, not lineStart's; on a mixed-direction line
  // each edge sits in whatever bidi run it belongs to (see
  // MixedDirectionOffset()), and a range spanning more than one run gets a
  // single bounding rectangle - the same approximation a wholly
  // right-to-left line already makes.
  *width = (endX > point.x) ? (endX - point.x) : (point.x - endX);
  point.x = std::min(point.x, endX);
  return point;
}

void EditorCell::MarkSelection(wxDC *dc, size_t start, size_t end, TextStyle style) {
  if (start > m_text.Length())
    start = m_text.Length();
  if (end > m_text.Length())
    end = m_text.Length();
  if (start >= end)
    return;

  wxPoint point;
  size_t pos_left = start;

#if defined(__WXOSX__)
  dc->SetPen(wxNullPen); // no border on rectangles
#else
  dc->SetPen(*(wxThePenList->FindOrCreatePen(
                                             m_configuration->GetColor(style), 1, wxPENSTYLE_SOLID)));
  // window linux, set a pen
#endif
  dc->SetBrush(*(wxTheBrushList->FindOrCreateBrush(
                                                   m_configuration->GetColor(style)))); // highlight c.
  // Walk the selection one display line at a time, drawing a rect per line.
  // Display lines are bounded by hard newlines (a '\n' in m_text) and by soft
  // breaks (the zero-width entries in m_softBreaks); the latter no longer sit
  // in the content, so we consult the side table for them.
  size_t pos = pos_left;
  while (pos < end) {
    size_t lineStart = pos;
    while ((pos < end) && (m_text[pos] != '\n') &&
           !((pos != lineStart) && IsSoftBreakBefore(pos)))
      pos++;

    wxCoord selectionWidth = 0;
    point = SelectionLineSpan(lineStart, pos, &selectionWidth);

    wxRect rect;
#if defined(__WXOSX__)
    rect = GetRect(); // rectangle representing the cell
    if ((pos < end) && (m_text[pos] == '\n')) // draw to the right border (mac)
      selectionWidth = rect.GetRight() - point.x;
#endif

    // The highlight covers all of the line, including whatever in it reaches
    // above or below its plain text.
    size_t column, line;
    PositionToXY(lineStart, &column, &line);
    wxCoord slotTop, slotHeight;
    LineSlotExtent(line, &slotTop, &slotHeight);
    rect = wxRect(point.x, m_currentPoint.y - m_center + slotTop + Scale_Px(1),
                  selectionWidth, slotHeight);
    // draw the rectangle if it is in the region that is to be updated.
    if (m_configuration->InUpdateRegion(rect))
      dc->DrawRectangle(CropToUpdateRegion(rect));

    // A hard newline is a real character and is consumed; a soft break is
    // zero-width, so the next line simply starts at the break offset.
    if ((pos < end) && (m_text[pos] == '\n'))
      pos++;
  }
}

/* Draws the editor cell including selection and cursor

   The order this cell is drawn is:
   1. Mark text that coincides with the selection
   2. mark the diff viewer's changed-text ranges (wxCOPY), TS_DIFF_CHANGED color
   3. draw selection (wxCOPY), TS_SELECTION color
   4. mark matching parenthesis (wxCOPY), TS_SELECTION color
   5. draw all text (wxCOPY)
   6. draw the caret (wxCOPY), TS_CURSOR color

   The text is not taken from m_text but from the list of styled text snippets
   StyleText() converts m_text into. This way the decisions needed for styling
   text are cached for later use.
*/
void EditorCell::SetCurrentPoint(wxPoint point) const {
  Cell::SetCurrentPoint(point);
}

template <typename SnippetFunc>
void EditorCell::WalkDrawnSnippets(wxDC *dc, SnippetFunc &&onSnippet) {
  const wxPoint textStartingPoint = GetCurrentPoint();
  wxPoint textCurrentPoint = textStartingPoint;
  wxCoord lastIndent = 0;
  // In a right-to-left document only the point each line *starts* at moves:
  // the snippets keep their order, since that order is already the logical
  // one and the toolkit shapes and orders the text inside each of them.
  const std::vector<wxCoord> rtlLineOffsets = RightToLeftLineOffsets();
  size_t rtlLine = 0;
  if (!rtlLineOffsets.empty())
    textCurrentPoint.x += rtlLineOffsets.front();
  size_t line = 0;
  textCurrentPoint.y += LineTop(0);
  for (auto &textSnippet : m_styledText) {
    // A newline is a separate token.
    if ((textSnippet.GetText() == wxS("\n")) || (textSnippet.GetText() == wxS("\r"))) {
      if ((textSnippet.GetText() == wxS("\n")))
        lastIndent = textSnippet.GetIndentPixels();

      // A newline =>
      // set the point to the beginning of the next line.
      textCurrentPoint.x = textStartingPoint.x;
      textCurrentPoint.y = textStartingPoint.y + LineTop(++line);
      textCurrentPoint.x += textSnippet.GetIndentPixels();
      if (++rtlLine < rtlLineOffsets.size())
        textCurrentPoint.x += rtlLineOffsets.at(rtlLine);
    } else if (textSnippet.GetText() == wxS("\t")) {
      // A tab draws no glyph of its own -- it just advances to the next
      // tab stop, measured from the current line's own start (including
      // its indentation).
      const wxCoord lineOrigin = textStartingPoint.x + lastIndent;
      textCurrentPoint.x =
        lineOrigin + NextTabStop(textCurrentPoint.x - lineOrigin);
    } else {
      // Determine the box the text will be in.
      wxCoord width;
      if (!textSnippet.SizeKnown()) {
        wxCoord height;
        if (textSnippet.GetFormat() & TextFormat::WidthAffecting) {
          const wxFont previousFont = dc->GetFont();
          dc->SetFont(GetFont(textSnippet.GetFormat()));
          m_configuration->TextExtent(dc, textSnippet.GetText(), &width, &height);
          dc->SetFont(previousFont);
        } else if (!textSnippet.GetDigitGaps().empty())
          width = SnippetWidth(textSnippet);
        else
          m_configuration->TextExtent(dc, textSnippet.GetText(), &width, &height);
        textSnippet.SetWidth(width);
      } else
        width = textSnippet.GetWidth();
      onSnippet(textSnippet,
                wxPoint(textCurrentPoint.x, textCurrentPoint.y - m_center),
                width, textStartingPoint.x + lastIndent);
      textCurrentPoint.x += width;
    }
  }
}

void EditorCell::Draw(wxDC *dc, wxDC *antialiassingDC) {
  Cell::Draw(dc, antialiassingDC);

  if (!IsHidden() && (DrawThisCell())) {
    wxPoint point = GetCurrentPoint();
    wxRect rect = GetRect();
    if (m_height.IsInvalid() || m_width.IsInvalid())
      return;
    wxCoord y = rect.GetY();
    if((m_height < 1) || (m_width < 1) || (y < 0))
      return;

    // Set the background to the cell's background color
    if (GetTextStyle() == TS_TEXT) {
      if (m_configuration->InUpdateRegion(rect) &&
          (m_configuration->EditorBackgroundColor() !=
           m_configuration->DefaultBackgroundColor()))
        {
          wxBrush *br;
          br = wxTheBrushList->FindOrCreateBrush(m_configuration->EditorBackgroundColor());
          dc->SetBrush(*br);
          dc->SetPen(*wxTRANSPARENT_PEN);
          auto width = m_configuration->GetCanvasSize().GetWidth() - rect.x;
          rect.SetWidth(width);
          dc->DrawRectangle(CropToUpdateRegion(rect));
        }
    }
    SetFont(dc);

    m_selectionChanged = false;

    //
    // Mark text that coincides with the selection
    //
    // wxString::find() answers wxString::npos, not wxNOT_FOUND: kept in a
    // signed 64-bit variable, a 32-bit build's npos became 4294967295, never
    // equal to -1, and this loop never ended -- every 32-bit build froze
    // drawing a code cell while anything was selected.
    const wxString &selectionString = m_documentCellPointers->GetSelectionString();
    if (!selectionString.IsEmpty()) {
      size_t start = 0;
      while ((start = m_text.find(selectionString, start)) != wxString::npos) {
        const size_t end = start + selectionString.Length();

        // Mark only text that won't be marked in the next step:
        // This would not only be unnecessary but also could cause
        // selections to flicker in very long texts
        if ((!IsActive()) || (start != SelectionLeft()))
          MarkSelection(dc, start, end, TS_EQUALSSELECTION);
        start = end;
      }
    }

    //
    // Mark the ranges the diff viewer flagged as differing. The stored ranges
    // are only valid for the text they were computed from; every edit changes
    // the text's length (soft-wrapping doesn't - it swaps ' ' and '\r' in
    // place), so a length mismatch means "stale, don't draw".
    //
    if (!m_diffHighlights.empty() &&
        m_text.Length() == m_diffHighlightsTextLength) {
      for (const auto &range : m_diffHighlights)
        MarkSelection(dc, range.first, range.second, TS_DIFF_CHANGED);
    }

    //
    // Mark the statement Maxima is evaluating right now. Before the error
    // marks, so that those win where both apply.
    //
    if (const auto running =
        m_documentCellPointers->GetEvaluatingStatement(this, m_text))
      MarkSelection(dc, running->first, running->second,
                    TS_EVALUATING_STATEMENT);

    //
    // Mark the statements Maxima reported an error for, and within them the
    // place a syntax error was found at (GH #289).
    //
    if (ErrorMarksValid()) {
      for (const auto &range : m_errorMarks->statements)
        MarkSelection(dc, range.first, range.second, TS_ERROR_STATEMENT);
      for (const auto &range : m_errorMarks->spots)
        MarkSelection(dc, range.first, range.second, TS_ERROR_SPOT);
    }

    if (IsActive()) // draw selection or matching parens
      {
        //
        // Mark selection
        //
        if (SelectionActive())
          MarkSelection(dc, SelectionLeft(),
                        SelectionRight(), TS_SELECTION);

        //
        // Matching parens - draw only if we don't have selection
        //
        else if ((m_paren1 != -1 && m_paren2 != -1) &&
                 (m_configuration->ShowMatchingParens())) {
          {

#if defined(__WXOSX__)
            dc->SetPen(wxNullPen); // no border on rectangles
#else
            dc->SetPen(*(wxThePenList->FindOrCreatePen(m_configuration->GetColor(TS_SELECTION), 1,
                                                       wxPENSTYLE_SOLID))); // window linux, set a pen
#endif
            dc->SetBrush(*(wxTheBrushList->FindOrCreateBrush(m_configuration->GetColor(TS_SELECTION)))); // highlight c.
          }
          if (m_paren1 >= 0 && static_cast<size_t>(m_paren1) < m_text.Length() &&
              m_paren2 >= 0 && static_cast<size_t>(m_paren2) < m_text.Length()) {
            wxPoint matchPoint = PositionToPoint(m_paren1);
            wxCoord width, height;
            m_configuration->TextExtent(dc, m_text.at(m_paren1), &width, &height);
            wxRect matchRect(matchPoint.x + 1,
                             matchPoint.y + Scale_Px(2) - m_center + 1,
                             width - 1, height - 1);
            if (m_configuration->InUpdateRegion(matchRect))
              dc->DrawRectangle(CropToUpdateRegion(matchRect));
            matchPoint = PositionToPoint(m_paren2);
            m_configuration->TextExtent(dc, m_text.at(m_paren2), &width, &height);
            matchRect = wxRect(matchPoint.x + 1,
                               matchPoint.y + Scale_Px(2) - m_center + 1,
                               width - 1, height - 1);
            if (m_configuration->InUpdateRegion(matchRect))
              dc->DrawRectangle(CropToUpdateRegion(matchRect));
          }
        } // else if (m_paren1 != -1 && m_paren2 != -1)
      }   // if (IsActive())

    //
    // Draw the text
    //

    wxRect updateRegion = m_configuration->GetUpdateRegion();
    std::optional<wxColour> lastColor;
    TextFormat::Format lastFontFormat = TextFormat::None;
    WalkDrawnSnippets(dc, [&](const StyledText &textSnippet, wxPoint topLeft,
                              wxCoord width, wxCoord indentX) {
      // Grab a pen of the right color: the style's, unless the user gave the
      // text a colour of its own. A link keeps the link colour, which is
      // what tells it is one.
      const TextStyle style =
        textSnippet.IsLink() ? TS_LINK : textSnippet.GetTextStyle();
      const wxColour color =
        (!textSnippet.IsLink() && TextFormat::IsColored(textSnippet.GetFormat()))
        ? FormatColor(textSnippet.GetFormat())
        : m_configuration->GetColor(style);
      if (lastColor != color) {
        dc->SetTextForeground(color);
        lastColor = color;
      }

      // Draw a char that shows we continue an indentation - if this is
      // needed. It belongs to no formatted text, so it uses the plain font.
      if (!textSnippet.GetIndentChar().IsEmpty()) {
        if (lastFontFormat != TextFormat::None) {
          SetFont(dc);
          lastFontFormat = TextFormat::None;
        }
        dc->DrawText(textSnippet.GetIndentChar(), indentX, topLeft.y);
      }

      // Bold and italic text needs a font of its own (GH #492)
      const TextFormat::Format fontFormat =
        textSnippet.GetFormat() & TextFormat::WidthAffecting;
      if (fontFormat != lastFontFormat) {
        dc->SetFont(GetFont(fontFormat));
        lastFontFormat = fontFormat;
      }

      // Superscripts, subscripts and characters from a taller font sit
      // higher or lower than the line's plain text (see Recalculate()).
      const wxCoord yOffset = textSnippet.GetYOffset();
      const wxCoord textY = topLeft.y + yOffset;
      const wxRect textRect(topLeft.x, std::min(topLeft.y, textY), width,
                            m_charHeight + std::abs(yOffset));
      // Draw the text only if it overlaps the update region
      if (((!m_configuration->ClipToDrawRegion())) ||
          (updateRegion.Intersects(textRect))) {
        DrawSnippetText(dc, textSnippet, topLeft.x, textY);
        // Underline and strikethrough are drawn by hand rather than by
        // switching to an underlined font, for the reason links are (see
        // below): that way nothing about the text's measurements can change.
        if (textSnippet.GetFormat() & (TextFormat::Underline | TextFormat::Strikethrough)) {
          wxCoord w, h, descent;
          m_configuration->TextExtent(dc, textSnippet.GetText(), &w, &h, &descent);
          const wxCoord baseline = textY + h - descent;
          dc->SetPen(*(wxThePenList->FindOrCreatePen(color, 1, wxPENSTYLE_SOLID)));
          if (textSnippet.GetFormat() & TextFormat::Underline)
            dc->DrawLine(topLeft.x, baseline + 1, topLeft.x + width, baseline + 1);
          if (textSnippet.GetFormat() & TextFormat::Strikethrough) {
            // Through the middle of a lower-case letter: a little less than
            // a third of the height above the baseline.
            const wxCoord strikeY = baseline - (h - descent) * 3 / 10;
            dc->DrawLine(topLeft.x, strikeY, topLeft.x + width, strikeY);
          }
        }
        if (textSnippet.IsLink()) {
          // Underline the link by hand instead of switching to an underlined
          // font: that way nothing about the text's measurements can change.
          wxCoord w, h, descent;
          m_configuration->TextExtent(dc, textSnippet.GetText(), &w, &h, &descent);
          const wxCoord baseline = textY + h - descent + 1;
          dc->SetPen(*(wxThePenList->FindOrCreatePen(
            m_configuration->GetColor(TS_LINK), 1, wxPENSTYLE_SOLID)));
          dc->DrawLine(topLeft.x, baseline, topLeft.x + width, baseline);
        }
      }
    });
    if (lastFontFormat != TextFormat::None)
      SetFont(dc);
    //
    // Draw the caret
    //

    if (m_displayCaret && m_hasFocus && IsActive()) {
      size_t caretInLine = 0;
      size_t caretInColumn = 0;
      PositionToXY(CursorPosition(), &caretInColumn, &caretInLine);

      size_t lineWidth = GetLineWidth(caretInLine, caretInColumn);
      dc->SetPen(*(wxThePenList->FindOrCreatePen(m_configuration->GetColor(TS_CURSOR),
                                                 1, wxPENSTYLE_SOLID)));
      dc->SetBrush(*(wxTheBrushList->FindOrCreateBrush(m_configuration->GetColor(TS_CURSOR),
                                                       wxBRUSHSTYLE_SOLID)));
      dc->DrawRectangle(
                        point.x + lineWidth - m_configuration->GetCursorWidth(),
                        point.y + Scale_Px(1) - m_center + LineTop(caretInLine),
                        m_configuration->GetCursorWidth(), m_charHeight - Scale_Px(5));
    }
  }
}

wxString EditorCell::GetLinkAt(wxPoint point) {
  if (IsHidden())
    return {};
  if (!m_tokens_valid)
    StyleText();
  if (!m_containsLinks || m_height.IsInvalid() || m_width.IsInvalid() ||
      !GetRect().Contains(point))
    return {};
  wxDC *dc = m_configuration->GetRecalcDC();
  if (!dc)
    return {};
  SetFont(dc);
  wxString link;
  WalkDrawnSnippets(dc, [&](const StyledText &textSnippet, wxPoint topLeft,
                            wxCoord width, wxCoord) {
    if (textSnippet.IsLink() &&
        wxRect(topLeft.x, topLeft.y, width, m_charHeight).Contains(point))
      link = textSnippet.GetText();
  });
  return link;
}

void EditorCell::SetType(CellType type) {
  m_widths.clear();
  Cell::SetType(type);
}

void EditorCell::SetStyle(TextStyle style) {
  m_widths.clear();
  Cell::SetStyle(style);
}

void EditorCell::SetFont(wxDC *dc) const {
  if(!dc)
    return;
  const wxFont &font = GetFont();
  if(!dc->GetFont().IsSameAs(font))
    dc->SetFont(font);
}

wxSize EditorCell::GetTextSize(wxString const &text) const {
  wxDC * const dc = m_configuration->GetRecalcDC();

  // If we already know this text piece's size we return the cached value
  if (auto it = m_widths.find(text); it != m_widths.end())
    return it->second;

  // Ask wxWidgets to return this text piece's size (slow!)
  wxSize sz = m_configuration->TextExtent(dc, text);
  m_widths[text] = sz;
  return sz;
}

wxSize EditorCell::GetTextSize(const wxString &text,
                               TextFormat::Format format) const {
  format &= TextFormat::WidthAffecting;
  if (format == TextFormat::None)
    return GetTextSize(text);

  // The same cache as the plain text's, under a key no text can collide
  // with: U+FDD0... are Unicode noncharacters, never part of real text.
  const wxString key = wxString(wxUniChar(0xFDD0 + static_cast<int>(TextFormat::FontIndex(format)))) + text;
  if (auto it = m_widths.find(key); it != m_widths.end())
    return it->second;

  wxDC *dc = m_configuration->GetRecalcDC();
  const wxFont previousFont = dc->GetFont();
  dc->SetFont(GetFont(format));
  const wxSize sz = m_configuration->TextExtent(dc, text);
  dc->SetFont(previousFont);
  m_widths[key] = sz;
  return sz;
}

const wxFont &EditorCell::GetFont(TextFormat::Format format) const {
  format &= TextFormat::WidthAffecting;
  if ((format == TextFormat::None) || !m_formatState)
    return GetFont();
  FormatState &formatState = *m_formatState;
  const wxFont &base = GetFont();
  // A new zoom factor or a changed style setting gives a new base font, and
  // every formatted variant has to follow it.
  if (!formatState.fontsBase || !formatState.fontsBase->IsSameAs(base)) {
    for (auto &font : formatState.fonts)
      font.reset();
    formatState.fontsBase = base;
  }
  // Which fonts were made already can't be told by wxFont::IsOk(): with
  // wxWidgets' Qt port even a default-constructed wxFont is "ok" (a default
  // font of its own), which made every formatted text use that font.
  std::optional<wxFont> &font = formatState.fonts.at(TextFormat::FontIndex(format));
  if (!font) {
    font = base;
    if (format & TextFormat::Bold)
      font->MakeBold();
    if (format & TextFormat::Italic)
      font->MakeItalic();
    if (format & TextFormat::VerticalPosition)
      font->SetFractionalPointSize(font->GetFractionalPointSize() * g_superSubscriptScale);
  }
  return *font;
}

wxCoord EditorCell::BaselineShift(TextFormat::Format format, wxCoord plainAscent) {
  // About what word processors do: a superscript's baseline sits a bit
  // above the middle of a capital letter, a subscript's a little below the
  // plain baseline - far enough down for its descenders to need more room.
  if (format & TextFormat::Superscript)
    return -plainAscent * 2 / 5;
  if (format & TextFormat::Subscript)
    return plainAscent / 5;
  return 0;
}

wxCoord EditorCell::LineTop(size_t line) const {
  if (m_lineSlots.empty())
    return static_cast<wxCoord>(line) * m_charHeight;
  if (line < m_lineSlots.size())
    return m_lineSlots[line].top;
  // A line Recalculate() didn't know about (the text changed since): below
  // the last one, at the usual line height.
  const LineSlot &last = m_lineSlots.back();
  return last.top + last.below +
    static_cast<wxCoord>(line - m_lineSlots.size() + 1) * m_charHeight;
}

void EditorCell::LineSlotExtent(size_t line, wxCoord *top, wxCoord *height) const {
  *top = LineTop(line);
  *height = m_charHeight;
  if (line < m_lineSlots.size()) {
    *top -= m_lineSlots[line].above;
    *height += m_lineSlots[line].above + m_lineSlots[line].below;
  }
}

size_t EditorCell::LineAt(wxCoord y) const {
  if (y < 0)
    return 0;
  if (m_lineSlots.empty())
    return static_cast<size_t>(y / std::max<wxCoord>(m_charHeight, 1));
  for (size_t line = 0; line < m_lineSlots.size(); ++line) {
    const LineSlot &slot = m_lineSlots[line];
    if (y < slot.top + m_charHeight + slot.below)
      return line;
  }
  const LineSlot &last = m_lineSlots.back();
  const wxCoord belowLast = y - (last.top + m_charHeight + last.below);
  return m_lineSlots.size() + static_cast<size_t>(belowLast / std::max<wxCoord>(m_charHeight, 1));
}

EditorCell::FormatState &EditorCell::GetFormatState() const {
  if (!m_formatState) {
    m_formatState = std::make_unique<FormatState>();
    m_formatState->formatsText = m_text;
  }
  return *m_formatState;
}

void EditorCell::SyncFormats() const {
  if (!m_formatState)
    return;
  FormatState &formatState = *m_formatState;
  if (formatState.formatsText == m_text)
    return;
  formatState.formats = TextFormat::Reconcile(
    formatState.formatsText, formatState.formats, m_text, formatState.hasPending,
    formatState.pendingPos, formatState.pendingFormat);
  formatState.formatsText = m_text;
  // A pending format is for the very next edit only: from then on what is
  // typed continues whatever precedes it - which is the pending format, if
  // the edit was typing at the place it was set for.
  formatState.hasPending = false;
}

const TextFormat::Formats &EditorCell::GetFormats() const {
  static const TextFormat::Formats noFormats;
  if (!m_formatState)
    return noFormats;
  SyncFormats();
  return m_formatState->formats;
}

void EditorCell::SetFormats(TextFormat::Formats formats) {
  if (!CanFormat() || TextFormat::IsPlain(formats)) {
    if (m_formatState) {
      m_formatState->formats.clear();
      m_formatState->formatsText = m_text;
    }
  } else {
    FormatState &formatState = GetFormatState();
    formats.resize(m_text.Length(), TextFormat::None);
    formatState.formats = std::move(formats);
    formatState.formatsText = m_text;
    formatState.hasPending = false;
  }
  StyleText();
  m_isDirty = true;
}

void EditorCell::SetUnknownLineAttributes(
  std::vector<std::pair<wxString, wxString>> attributes) {
  if (attributes.empty() && !m_formatState)
    return;
  GetFormatState().unknownLineAttributes = std::move(attributes);
}

void EditorCell::CopyFormatsFrom(const EditorCell &source) {
  if (!source.m_formatState || !CanFormat())
    return;
  source.SyncFormats();
  m_formatState = std::make_unique<FormatState>(*source.m_formatState);
  m_formatState->hasPending = false;
  // The formats still describe the source's text; the next SyncFormats()
  // maps them onto ours, should the two differ.
  StyleText();
  m_isDirty = true;
}

wxString EditorCell::SelectionToXML() const {
  const size_t start = std::min(SelectionLeft(), m_text.Length());
  const size_t end = std::min(std::max(SelectionRight(), start), m_text.Length());
  // A soft line break is a space that happens to sit at the end of a line;
  // swapping it back keeps the text exactly as long as its formats.
  wxString text = m_text;
  text.Replace(wxS("\r"), wxS(" "));
  wxString attributes;
  if (m_formatState)
    attributes = TextFormat::LineAttributes(text, GetFormats(), start, end);
  return wxS("<line") + attributes + wxS(">") +
    XMLescape(text.SubString(start, end - 1)) + wxS("</line>");
}

bool EditorCell::InsertXML(const wxString &xml) {
  wxXmlDocument doc;
  const wxm::FreeXmlTreeOnExit free_doc(doc);
  {
    wxLogNull suppressor;
    wxStringInputStream stream(xml);
    // Without KEEP_WHITESPACE a copied run of blanks would arrive empty.
#if wxCHECK_VERSION(3, 3, 0)
    const bool loaded = doc.Load(stream, wxXMLDOC_KEEP_WHITESPACE_NODES);
#else
    const bool loaded = doc.Load(stream, wxS("UTF-8"), wxXMLDOC_KEEP_WHITESPACE_NODES);
#endif
    if (!loaded || !doc.GetRoot() ||
        (doc.GetRoot()->GetName() != wxS("line")))
      return false;
  }
  wxString text;
  TextFormat::Formats pasted;
  TextFormat::ReadLine(doc.GetRoot(), text, pasted);
  // Only the clipboard's own line endings would make a line break here, and
  // SelectionToXML() writes none but '\n'.
  text.Replace(wxS("\r"), wxS(" "));
  InsertFormatted(text, pasted);
  return true;
}

bool EditorCell::InsertHTML(const wxString &html, wxString plainText) {
  wxString text;
  TextFormat::Formats formats;
  TextFormat::ReadHTML(html, text, formats);
  if (text.IsEmpty())
    return false;
  // The program that put the HTML on the clipboard knows best which
  // characters it meant (a list's bullet, a tab between table cells), so its
  // plain text wins, and only the formats come from the HTML.
  plainText.Replace(wxS("\r\n"), wxS("\n"));
  plainText.Replace(wxS("\r"), wxS("\n"));
  while (!plainText.IsEmpty() &&
         ((plainText.Last() == '\n') || (plainText.Last() == ' ')))
    plainText.RemoveLast();
  if (!plainText.IsEmpty() && (plainText != text)) {
    formats = TextFormat::Reconcile(text, formats, plainText);
    text = std::move(plainText);
  }
  InsertFormatted(text, formats);
  return true;
}

void EditorCell::InsertFormatted(const wxString &text,
                                 const TextFormat::Formats &pasted) {
  const size_t start = SelectionActive() ? SelectionLeft() : CursorPosition();
  InsertText(text);
  if (!CanFormat())
    return;

  // InsertText() let the new characters continue the format in front of
  // them, as it does for typing. They have formats of their own, though.
  TextFormat::Formats formats = GetFormats();
  if (TextFormat::IsPlain(formats) && TextFormat::IsPlain(pasted))
    return;
  formats.resize(m_text.Length(), TextFormat::None);
  for (size_t i = 0; (i < text.Length()) && (start + i < formats.size()); ++i)
    formats[start + i] = TextFormat::At(pasted, i);
  SetFormats(std::move(formats));
  m_width.Invalidate();
  m_height.Invalidate();
  m_center.Invalidate();
}

namespace {
//! Which entry of an RTF document's colour table each text colour (0xRRGGBB) is
using RTFColorTable = std::unordered_map<std::uint32_t, std::size_t>;

/*! The RTF control words that switch a format on, each followed by a blank

  \param colorTable Where the text colours are in the document's colour
         table; null if the text is to be written without its colours.
*/
wxString RTFFormatWords(TextFormat::Format format, const RTFColorTable *colorTable) {
  wxString words;
  if (colorTable && TextFormat::IsColored(format)) {
    const auto entry = colorTable->find(TextFormat::ColorOf(format));
    if (entry != colorTable->end())
      words += wxString::Format(wxS("\\cf%lu"), static_cast<unsigned long>(entry->second));
  }
  if (format & TextFormat::Bold)
    words += wxS("\\b");
  if (format & TextFormat::Italic)
    words += wxS("\\i");
  if (format & TextFormat::Underline)
    words += wxS("\\ul");
  if (format & TextFormat::Strikethrough)
    words += wxS("\\strike");
  if (format & TextFormat::Superscript)
    words += wxS("\\super");
  if (format & TextFormat::Subscript)
    words += wxS("\\sub");
  return words + wxS(" ");
}

//! The HTML elements a format stands for, outermost first
std::vector<wxString> HTMLFormatTags(TextFormat::Format format) {
  std::vector<wxString> tags;
  if (format & TextFormat::Bold)
    tags.emplace_back(wxS("b"));
  if (format & TextFormat::Italic)
    tags.emplace_back(wxS("i"));
  if (format & TextFormat::Underline)
    tags.emplace_back(wxS("u"));
  if (format & TextFormat::Strikethrough)
    tags.emplace_back(wxS("s"));
  if (format & TextFormat::Superscript)
    tags.emplace_back(wxS("sup"));
  if (format & TextFormat::Subscript)
    tags.emplace_back(wxS("sub"));
  return tags;
}

wxString FormattedRTF(const wxString &text, const TextFormat::Formats &formats,
                      size_t start, size_t end, bool markDown,
                      const RTFColorTable *colorTable) {
  wxString rtf;
  for (const auto &run : TextFormat::Runs(text, formats, start, end)) {
    const wxString runText = text.SubString(run.start, run.end - 1);
    if (runText == wxS("\n")) {
      // What RTFescape() makes of it, which needs to see the character in
      // front of it: in a text cell only an empty line ends a paragraph.
      if (!markDown || ((run.start > 0) && (text[run.start - 1] == wxS('\n'))))
        rtf += wxS("\\par}\n{\\pard ");
      else
        rtf += wxS("\n");
    } else if (run.format == TextFormat::None)
      rtf += Cell::RTFescape(runText, markDown);
    else
      // A group, so that whatever it switches on ends with it
      rtf += wxS("{") + RTFFormatWords(run.format, colorTable) +
        Cell::RTFescape(runText, markDown) + wxS("}");
  }
  return rtf;
}

wxString FormattedHTML(const wxString &text, const TextFormat::Formats &formats,
                       size_t start, size_t end) {
  wxString html;
  for (const auto &run : TextFormat::Runs(text, formats, start, end)) {
    const std::vector<wxString> tags = HTMLFormatTags(run.format);
    const bool colored = TextFormat::IsColored(run.format);
    if (colored)
      html += wxS("<span style=\"color:") +
        TextFormat::ColorToString(TextFormat::ColorOf(run.format)) + wxS("\">");
    for (const auto &tag : tags)
      html += wxS("<") + tag + wxS(">");
    html += EditorCell::EscapeHTMLChars(text.SubString(run.start, run.end - 1));
    for (const auto &tag : std::ranges::reverse_view(tags))
      html += wxS("</") + tag + wxS(">");
    if (colored)
      html += wxS("</span>");
  }
  return html;
}

//! The text with the soft line breaks turned back into the spaces they are
wxString WithoutSoftBreaks(wxString text) {
  text.Replace(wxS("\r"), wxS(" "));
  return text;
}
} // namespace

wxString EditorCell::FormattedRTF(size_t start, size_t end, bool markDown) const {
  return ::FormattedRTF(m_text, GetFormats(), start, end, markDown, nullptr);
}

wxString EditorCell::FormattedHTML(size_t start, size_t end) const {
  return ::FormattedHTML(m_text, GetFormats(), start, end);
}

wxString EditorCell::SelectionToRTF() const {
  const size_t start = std::min(SelectionLeft(), m_text.Length());
  const size_t end = std::min(std::max(SelectionRight(), start), m_text.Length());
  // The text colours used, appended to the colour table RTFStart() writes
  // for the styles: RTF names a colour by its index in that table.
  const TextFormat::Formats &formats = GetFormats();
  std::vector<std::uint32_t> colors;
  RTFColorTable colorTable;
  for (size_t i = start; (i < end) && (i < formats.size()); ++i)
    if (TextFormat::IsColored(formats[i]) &&
        !colorTable.contains(TextFormat::ColorOf(formats[i]))) {
      colors.push_back(TextFormat::ColorOf(formats[i]));
      colorTable[colors.back()] = WorksheetExport::RTFStyleColors() + colors.size();
    }
  // RTFStart() opens a group for the body that RTFEnd() closes.
  return WorksheetExport::RTFStart(m_configuration, colors) + wxS("\\pard\\s0 ") +
    ::FormattedRTF(WithoutSoftBreaks(m_text), formats, start, end,
                   m_type == MC_TYPE_TEXT, &colorTable) +
    wxS("\\par") + WorksheetExport::RTFEnd();
}

wxString EditorCell::SelectionToHTML() const {
  const size_t start = std::min(SelectionLeft(), m_text.Length());
  const size_t end = std::min(std::max(SelectionRight(), start), m_text.Length());
  return wxS("<!DOCTYPE html>\n<html>\n<head><meta charset=\"utf-8\"></head>\n"
             "<body>\n") +
    ::FormattedHTML(WithoutSoftBreaks(m_text), GetFormats(), start, end) +
    wxS("\n</body>\n</html>\n");
}




wxDataFormat EditorCell::FormattedTextDataFormat() {
  // Made on first use: a wxDataFormat can't be registered before wxWidgets
  // is initialized.
  static const wxDataFormat format(wxS("application/x-wxmaxima-formatted-text"));
  return format;
}

bool EditorCell::HasFormat(TextFormat::Format flag) const {
  if (!CanFormat() || !m_formatState)
    return false;
  const TextFormat::Formats &formats = GetFormats();
  if (SelectionActive()) {
    for (size_t i = SelectionLeft(); i < SelectionRight(); ++i)
      if (!(TextFormat::At(formats, i) & flag))
        return false;
    return true;
  }
  const FormatState &formatState = *m_formatState;
  if (formatState.hasPending && (formatState.pendingPos == CursorPosition()))
    return formatState.pendingFormat & flag;
  return TextFormat::FormatForInsertionAt(m_text, formats, CursorPosition()) & flag;
}

bool EditorCell::ToggleFormat(TextFormat::Format flag) {
  if (!CanFormat())
    return false;
  const bool switchOn = !HasFormat(flag);
  return ChangeFormat([flag, switchOn](TextFormat::Format format) {
    return switchOn ? TextFormat::WithFlag(format, flag)
                    : static_cast<TextFormat::Format>(format & ~flag);
  });
}

std::optional<std::uint32_t> EditorCell::GetTextColor() const {
  if (!CanFormat() || !m_formatState)
    return std::nullopt;
  const TextFormat::Formats &formats = GetFormats();
  TextFormat::Format format;
  if (SelectionActive()) {
    format = TextFormat::At(formats, SelectionLeft());
    for (size_t i = SelectionLeft(); i < SelectionRight(); ++i) {
      const TextFormat::Format f = TextFormat::At(formats, i);
      if (!TextFormat::IsColored(f) || (TextFormat::ColorOf(f) != TextFormat::ColorOf(format)))
        return std::nullopt;
    }
  } else if (m_formatState->hasPending && (m_formatState->pendingPos == CursorPosition()))
    format = m_formatState->pendingFormat;
  else
    format = TextFormat::FormatForInsertionAt(m_text, formats, CursorPosition());
  if (!TextFormat::IsColored(format))
    return std::nullopt;
  return TextFormat::ColorOf(format);
}

bool EditorCell::SetTextColor(std::optional<std::uint32_t> rgb) {
  return ChangeFormat([rgb](TextFormat::Format format) {
    return rgb ? TextFormat::WithColor(format, *rgb) : TextFormat::WithoutColor(format);
  });
}

wxColour EditorCell::FormatColor(TextFormat::Format format) {
  const std::uint32_t rgb = TextFormat::ColorOf(format);
  return wxColour(static_cast<unsigned char>((rgb >> 16) & 0xFF),
                  static_cast<unsigned char>((rgb >> 8) & 0xFF),
                  static_cast<unsigned char>(rgb & 0xFF));
}

bool EditorCell::ChangeFormat(
  const std::function<TextFormat::Format(TextFormat::Format)> &change) {
  if (!CanFormat())
    return false;
  SyncFormats();
  FormatState &formatState = GetFormatState();

  if (!SelectionActive()) {
    // Nothing to format yet: remember it for what is typed next.
    const TextFormat::Format format =
      (formatState.hasPending && (formatState.pendingPos == CursorPosition()))
      ? formatState.pendingFormat
      : TextFormat::FormatForInsertionAt(m_text, formatState.formats, CursorPosition());
    formatState.pendingFormat = change(format);
    formatState.pendingPos = CursorPosition();
    formatState.hasPending = true;
    return false;
  }

  SaveValue();
  TextFormat::Formats &formats = formatState.formats;
  formats.resize(m_text.Length(), TextFormat::None);
  for (size_t i = SelectionLeft(); i < SelectionRight(); ++i)
    formats[i] = change(formats[i]);
  if (TextFormat::IsPlain(formats))
    formats.clear();
  formatState.formatsText = m_text;
  formatState.hasPending = false;

  StyleText();
  m_isDirty = true;
  m_width.Invalidate();
  m_height.Invalidate();
  m_center.Invalidate();
  return true;
}

void EditorCell::SetForeground(wxDC *dc) {
  dc->SetTextForeground(m_configuration->GetColor(GetTextStyle()));
}

wxString EditorCell::GetCurrentCommand() const {
  // Discard all chars behind the cursor.
  wxString lineTillCursor = m_text.Left(CursorPosition());

  wxString command;
  wxString possibleCommand;
  wxString::const_iterator it = lineTillCursor.begin();
  while (it != lineTillCursor.end()) {
    if (wxIsalpha(*it) || (*it == wxS('_')) || (*it == wxS('\\'))) {
      if (*it == '\\') {
        possibleCommand += *it;
        ++it;
      }
      if (it != lineTillCursor.end()) {
        possibleCommand += *it;
        ++it;
      }
      while ((it != lineTillCursor.end()) &&
             ((wxIsalnum(*it) || (*it == wxS('_')) || (*it == wxS('\\'))))) {
        if (*it == '\\') {
          possibleCommand += *it;
          ++it;
        }
        if (it != lineTillCursor.end()) {
          possibleCommand += *it;
          ++it;
        }
      }
    } else
      switch (wxChar(*it)) {
      case ' ':
      case '\t':
      case '\n':
      case '\r':
        while ((it != lineTillCursor.end()) &&
               ((*it == wxS(' ')) || (*it == wxS('\t')) || (*it == wxS('\n')) ||
                (*it == wxS('\r'))))
          ++it;
        if ((it != lineTillCursor.end()) && (*it == wxS('('))) {
          command = possibleCommand;
          possibleCommand.Clear();
          ++it;
        }
        break;
      case '(':
        if ((possibleCommand != wxEmptyString))
          command = possibleCommand;
        ++it;
        break;
      case '$':
      case ';': {
        command.Clear();
        possibleCommand.Clear();
        ++it;
        break;
      }
      default:
        possibleCommand.Clear();
        ++it;
        break;
      }
  }
  return command;
}

wxString EditorCell::NormalizeLineEndings(const wxString &input_) {
  wxString input = input_;
  input.Replace(wxS("\r\n"), wxS("\n"));
  return input;
}

wxCoord EditorCell::NextTabStop(wxCoord startX) const {
  const wxCoord tabWidth = 4 * GetTextSize(wxS(" ")).GetWidth();
  if (tabWidth <= 0)
    return startX;
  return ((startX / tabWidth) + 1) * tabWidth;
}

wxCoord EditorCell::MeasureTextWidth(wxCoord startX, const wxString &text) const {
  if (text.Find(wxS('\t')) == wxNOT_FOUND)
    return GetTextSize(text).GetWidth();

  wxCoord x = startX;
  wxString run;
  for (const auto ch : text) {
    if (ch == wxS('\t')) {
      if (!run.empty()) {
        x += GetTextSize(run).GetWidth();
        run.clear();
      }
      x = NextTabStop(x);
    } else
      run += ch;
  }
  if (!run.empty())
    x += GetTextSize(run).GetWidth();
  return x - startX;
}

wxCoord EditorCell::MeasureTextWidth(wxCoord startX, const wxString &text,
                                    std::size_t startPos) const {
  const TextFormat::Formats &formats = GetFormats();
  if (formats.empty())
    return MeasureTextWidth(startX, text);

  // Measure each stretch of equal formatting in its own font, splitting at
  // tabs, whose width depends on where they start.
  wxCoord x = startX;
  wxString run;
  TextFormat::Format runFormat = TextFormat::None;
  for (size_t i = 0; i < text.Length(); ++i) {
    const wxUniChar ch = text[i];
    const TextFormat::Format format =
      TextFormat::At(formats, startPos + i) & TextFormat::WidthAffecting;
    if ((ch == wxS('\t')) || (format != runFormat)) {
      if (!run.empty()) {
        x += GetTextSize(run, runFormat).GetWidth();
        run.clear();
      }
      runFormat = format;
    }
    if (ch == wxS('\t'))
      x = NextTabStop(x);
    else
      run += ch;
  }
  if (!run.empty())
    x += GetTextSize(run, runFormat).GetWidth();
  return x - startX;
}

wxCoord EditorCell::DigitGroupGapWidth() const {
  // The same gap TextCell leaves in output numbers.
  return wxm::DigitGroupGapWidth(m_fontSize_Scaled.Get());
}

wxCoord EditorCell::SnippetWidth(const StyledText &snippet, size_t length) const {
  const wxString &text = snippet.GetText();
  length = std::min(length, text.Length());
  const std::vector<size_t> &gaps = snippet.GetDigitGaps();
  if (gaps.empty())
    return GetTextSize(text.Left(length), snippet.GetFormat()).GetWidth();

  // Measured group by group, the way DrawSnippetText() draws them. A gap
  // belongs to the characters after it, so a prefix ending right before
  // one doesn't include it: the caret sits directly after a digit.
  wxCoord width = 0;
  size_t groupStart = 0;
  for (const auto gap : gaps) {
    if (gap >= length)
      break;
    width += GetTextSize(text.Mid(groupStart, gap - groupStart),
                         snippet.GetFormat()).GetWidth() + DigitGroupGapWidth();
    groupStart = gap;
  }
  return width + GetTextSize(text.Mid(groupStart, length - groupStart),
                             snippet.GetFormat()).GetWidth();
}

void EditorCell::DrawSnippetText(wxDC *dc, const StyledText &snippet,
                                 wxCoord x, wxCoord y) const {
  const std::vector<size_t> &gaps = snippet.GetDigitGaps();
  if (gaps.empty()) {
    m_configuration->DrawText(dc, snippet.GetText(), x, y);
    return;
  }
  const wxString &text = snippet.GetText();
  size_t groupStart = 0;
  for (size_t i = 0; i <= gaps.size(); i++) {
    const size_t groupEnd = (i < gaps.size()) ? gaps[i] : text.Length();
    const wxString group = text.Mid(groupStart, groupEnd - groupStart);
    m_configuration->DrawText(dc, group, x, y);
    x += m_configuration->TextExtent(dc, group).GetWidth() + DigitGroupGapWidth();
    groupStart = groupEnd;
  }
}

wxCoord EditorCell::DigitGapsWidthIn(size_t from, size_t to) const {
  // A gap at position p sits between the characters p - 1 and p, so it is
  // inside [from, to) only if both of them are.
  const auto first =
    std::upper_bound(m_digitGapPositions.begin(), m_digitGapPositions.end(), from);
  const auto last =
    std::lower_bound(m_digitGapPositions.begin(), m_digitGapPositions.end(), to);
  if (last <= first)
    return 0;
  return static_cast<wxCoord>(last - first) * DigitGroupGapWidth();
}

size_t EditorCell::BeginningOfLine(size_t pos) const {
  if (m_text.empty())
    return 0;
  if (pos > m_text.size())
    pos = m_text.size();
  // The display line starts at the nearest boundary before pos: the character
  // after the previous hard newline, or the nearest soft break at/below pos
  // (soft breaks are display-line starts, kept in the side table), whichever
  // is closer.
  size_t lineStart = 0;
  for (size_t i = pos; i > 0; --i) {
    if (m_text[i - 1] == wxS('\n')) {
      lineStart = i;
      break;
    }
  }
  auto sb = std::ranges::upper_bound(m_softBreaks, pos);
  if (sb != m_softBreaks.begin())
    lineStart = wxMax(lineStart, *(sb - 1));
  return lineStart;
}

size_t EditorCell::EndOfLine(size_t pos) {
  if (pos >= m_text.size())
    return m_text.size();

  // Advance to the next display-line boundary: a hard newline or a soft break.
  // The soft break at pos itself (this line's own start) must not end it.
  const size_t startPos = pos;
  while ((pos < m_text.size()) && (m_text[pos] != wxS('\n')) &&
         !((pos != startPos) && IsSoftBreakBefore(pos)))
    ++pos;

  return pos;
}

#if defined __WXOSX__

bool EditorCell::HandleCtrlCommand(wxKeyEvent &ev) {
  int code = ev.GetKeyCode();
  bool done = true;

  if (code >= 32)
    return false;

  code = code + 'A' - 1;

  switch (code) {
  case 'K': {
    ClearSelection();
    SaveValue();
    size_t end = EndOfLine(CursorPosition());
    if (end == CursorPosition())
      end++;
    m_text = m_text.Left(CursorPosition()) +
      m_text.Mid(end);
    m_isDirty = true;
    break;
  }

  case 'E': {
    ClearSelection();
    size_t end = EndOfLine(CursorPosition());
    if (ev.ShiftDown())
      SetSelection(CursorPosition(), end);
    else
      CursorPosition(end);
    m_displayCaret = true;
    break;
  }

  case 'A': {
    ClearSelection();
    size_t start = BeginningOfLine(CursorPosition());
    if (ev.ShiftDown())
      SetSelection(start, CursorPosition());
    else
      CursorPosition(start);
    m_displayCaret = true;
    break;
  }

  default:
    done = false;
    break;
  }

  return done;
}

#endif // __WXOSX__

void EditorCell::ProcessEvent(wxKeyEvent &event) {
  bool done;
#ifdef __WXOSX__
  done = HandleCtrlCommand(event);
  if (!done)
#endif
    done = HandleSpecialKey(event);

  if ((!done) && (wxIsprint(event.GetUnicodeKey())))
    HandleOrdinaryKey(event);

  if (m_type == MC_TYPE_INPUT)
    FindMatchingParens();

  if (m_isDirty) {
    if (GetGroup())
      GetGroup()->MarkNeedsRecalculate();
    StyleText();
  }
  m_displayCaret = true;
}

size_t EditorCell::GetIndentDepth(wxString text, size_t positionOfCaret) const {
  // Don't indent parenthesis that aren't part of code cells.
  if (m_type != MC_TYPE_INPUT)
    return 0;

  // A list of by how many chars we need to indent the current line.
  std::vector<size_t> indentChars;
  indentChars.push_back(0);

  wxString::const_iterator it = text.begin();

  // Determine how many parenthesis this cell opens or closes before the point
  size_t pos = 0;
  while ((pos < positionOfCaret) && (it < text.end())) {
    wxChar ch = *it;
    if (ch == wxS('\\')) {
      ++pos;
      ++it;
      continue;
    }

    if (ch == wxS('\"')) {
      ++pos;
      ++it;
      while ((it < text.end()) && (pos < positionOfCaret) &&
             (*it != wxS('\"'))) {
        ++pos;
        ++it;
      }
    }

    if ((ch == wxS('(')) || (ch == wxS('[')) || (ch == wxS('{'))) {
      if (indentChars.empty())
        indentChars.push_back(4);
      else
        indentChars.push_back(indentChars.back() + 4);
    }

    if ((ch == wxS(')')) || (ch == wxS(']')) || (ch == wxS('}'))) {
      if (!indentChars.empty())
        indentChars.pop_back();
    }

    // A comma removes all extra indentation from a "do" or an "if".
    if (ch == wxS(',')) {
      // Discard any extra indentation from a "then" or a "do" from the last
      // item of indentChars.
      if (!indentChars.empty()) {
        size_t lst;
        indentChars.pop_back();
        if (!indentChars.empty())
          lst = indentChars.back() + 4;
        else
          lst = 0;
        indentChars.push_back(lst);
      }
    }

    // A semicolon or a dollar sign restarts indentation completely.
    if ((ch == wxS(';')) || (ch == wxS('$'))) {
      // Discard any indentation data
      while (!indentChars.empty())
        indentChars.pop_back();

      // Start fresh with zero indentation.
      indentChars.push_back(0);
    }

    // A "do" or an "if" increases the current indentation level by a tab.
    if ((!wxIsalnum(ch)) || (pos == 0)) {
      // Concatenate the current with the following two characters
      wxString::const_iterator it2(it);
      wxString rest(*it2);
      ++it2;
      if (it2 < text.end()) {
        rest += wxString(*it2);
        ++it2;
        if (it2 < text.end())
          rest += wxString(*it2);
      }
      // Handle a "do"
      if (rest.StartsWith(wxS("do")) &&
          ((rest.Length() < 3) || (!wxIsalnum(rest.at(2))))) {
        size_t lst = 0;
        if (!indentChars.empty()) {
          lst = indentChars.back();
          indentChars.pop_back();
        }
        indentChars.push_back(lst + 4);
      }

      // Handle a "if"
      if (rest.StartsWith(wxS("if")) &&
          ((rest.Length() < 3) || (!wxIsalnum(rest.at(2))))) {
        size_t lst = 0;
        if (!indentChars.empty()) {
          lst = indentChars.back();
          indentChars.pop_back();
        }
        indentChars.push_back(lst + 4);
      }
    }

    if (it < text.end()) {
      ++pos;
      ++it;
    }
  }

  if (it < text.end()) {
    if ((text.at(positionOfCaret) == wxS(')')) ||
        (text.at(positionOfCaret) == wxS(']')) ||
        (text.at(positionOfCaret) == wxS('}'))) {
      if (!indentChars.empty())
        indentChars.pop_back();
    }
  }

  size_t retval;
  if (indentChars.empty())
    retval = 0;
  else
    retval = indentChars.back();

  // A fast way to get the next 5 characters
  wxString rightOfCursor;
  for (int i = 0; i < 5; i++) {
    if (it >= text.end())
      break;

    rightOfCursor += *it;
    ++it;
  }

  rightOfCursor.Trim();
  rightOfCursor.Trim(false);
  if (((rightOfCursor.StartsWith(wxS("else"))) ||
       (rightOfCursor.StartsWith(wxS("then")))) &&
      (rightOfCursor.Length() > 4) && (!(wxIsalnum(rightOfCursor.at(4)))))
    {
      if(retval >= 4)
        retval -= 4;
      else
        retval = 0;
    }

  return retval;
}

void EditorCell::ProcessNewline(bool keepCursorAtStartOfLine) {
  if (SelectionActive()) // we have a selection, delete it, then proceed
    {
      SaveValue();
      auto start = SelectionLeft();
      auto end =   SelectionRight();
      m_text = m_text.Left(start) + m_text.Mid(end);
      CursorPosition(start);
      ClearSelection();
    }

  {
    bool autoIndent = m_configuration->GetAutoIndent();
    // If the cursor is at the beginning of a line we will move it there again
    // after indenting.
    bool cursorAtStartOfLine =
      keepCursorAtStartOfLine &&
      (CursorPosition() == BeginningOfLine(CursorPosition()));

    // If the cursor is part of the whitespace at the beginning of the line
    // we move it to its end if this makes sense.
    if (autoIndent) {
      size_t i = BeginningOfLine(CursorPosition());
      wxString::const_iterator it = m_text.begin() + i;
      wxString::const_iterator it_end = m_text.begin() + CursorPosition();
      while (it < it_end && *it == wxS(' ')) {
        ++i;
        ++it;
      }
      if (i == CursorPosition()) {
        it = m_text.begin() + CursorPosition();
        while (it < m_text.end() && *it == wxS(' ')) {
          CursorMove(1);
          ++it;
        }
      }
    }

    size_t indentChars = GetIndentDepth(m_text, CursorPosition());

    // The string we indent with.
    wxString indentString;
    if (autoIndent && (indentChars > 0))
      for (size_t i = 0; i < indentChars; i++)
        indentString += wxS(" ");

    wxString newLines = m_text.SubString(CursorPosition(), m_text.Length());
    if (autoIndent) {
      // Remove leading spaces from the text that follows the cursor
      wxString newLines_noleadingSpaces;
      newLines_noleadingSpaces.reserve(newLines.Length());
      wxString::const_iterator it = newLines.begin();
      for (; (it != newLines.end()) && (*it == ' '); ++it) {
      }

      for (; it != newLines.end(); ++it)
        newLines_noleadingSpaces += *it;
      newLines = std::move(newLines_noleadingSpaces);
    }
    m_text = m_text.Left(CursorPosition()) + wxS("\n") +
      indentString + newLines;
    CursorMove(1);
    if ((indentChars > 0) && (autoIndent)) {
      CursorPosition(BeginningOfLine(CursorPosition()));
      CursorMove(indentChars);
    }
    m_isDirty = true;
    m_containsChanges = true;

    if ((!m_configuration->CursorJump()) ||
        ((cursorAtStartOfLine) && (!autoIndent)))
      CursorPosition(BeginningOfLine(CursorPosition()));
  }
}

bool EditorCell::HandleSpecialKey(wxKeyEvent &event) {
  bool done = true;

  if (((event.GetKeyCode() == 'x') || (event.GetKeyCode() == 'u')) &&
      (event.AltDown())) {
    ConvertNumToUNicodeChar();
    return true;
  }

  // The arrow keys move the caret by what the user sees, not by what is stored.
  // In a right-to-left line the two disagree: the text is drawn in the reverse
  // of its stored order, so stepping *forward* through it moves the caret to the
  // *left* on screen. Pressing Left there therefore has to do what Right does to
  // the stored text, and the other way round -- otherwise the caret walks the
  // wrong way and the key that looks like it should undo the last movement
  // repeats it.
  if ((event.GetKeyCode() == WXK_LEFT) || (event.GetKeyCode() == WXK_RIGHT)) {
    size_t cursorColumn, cursorLine;
    PositionToXY(CursorPosition(), &cursorColumn, &cursorLine);

    bool rightToLeft = false;
    bool decided = false;
    if (LineIsMixedDirection(cursorLine)) {
      // Which way is "forward" on screen depends on the run the caret is
      // actually sitting in, not the line as a whole - the same reason
      // MixedDirectionOffset() exists for PositionToPoint().
      std::vector<BidiRun> runs;
      if (GetLineBidiRuns(cursorLine, &runs)) {
        const size_t pos = CursorPosition();
        for (const auto &r : runs)
          if ((pos >= r.logicalStart) && (pos <= r.logicalEnd)) {
            rightToLeft = r.rightToLeft;
            decided = true;
            break;
          }
      }
    }
    // Otherwise (a wholly one-direction line, or a mixed one libfribidi can't
    // reorder): the line's own direction, if it has one.
    if (!decided)
      rightToLeft = LineIsRightToLeft(cursorLine) && !LineIsMixedDirection(cursorLine);

    if (rightToLeft)
      event.m_keyCode = (event.GetKeyCode() == WXK_LEFT) ? WXK_RIGHT : WXK_LEFT;
  }

  switch (event.GetKeyCode()) {
  case WXK_LEFT:
    {
      SaveValue();
      size_t pos = CursorPosition();
      if (event.ControlDown()) {
        size_t lastpos = CursorPosition();
        while ((pos > 0) &&
               (wxIsalnum(m_text.at(pos - 1)) ||
                m_text.at(pos - 1) == wxS('_') ||
                ((pos > 1) &&
                 (m_text.at(pos - 2) == wxS('\\'))))) {
          if ((pos > 1) &&
              (m_text.at(pos - 2) == wxS('\\')))
            pos--;
          pos--;
        }

        while ((pos > 0) &&
               (wxIsspace(m_text.at(pos - 1))))
          pos--;

        if ((lastpos == pos) && (pos > 0))
          pos--;
      } else if (event.AltDown()) {
        long count = 0;

        while (pos > 0 && count >= 0) {
          pos--;
          if (m_text.at(pos) == '(' ||
              m_text.at(pos) == '[')
            count--;
          else if (m_text.at(pos) == ')' ||
                   m_text.at(pos) == ']')
            count++;
        }
      } else if (pos > 0)
        pos--;

      if (event.ShiftDown())
        SelectionEnd(pos);
      else
        CursorPosition(pos);
    }
    break;

  case WXK_RIGHT:
    {
      auto pos = CursorPosition();
      SaveValue();

      if (event.ControlDown()) {
        size_t lastpos = pos;

        while ((pos < m_text.Length()) &&
               (wxIsalnum(m_text.at(pos)) ||
                m_text.at(pos) == wxS('_') ||
                m_text.at(pos) == wxS('\\'))) {
          if (m_text.at(pos) == wxS('\\'))
            pos++;
          if (pos < m_text.Length())
            pos++;
        }

        while ((pos < m_text.Length()) &&
               (wxIsspace(m_text.at(pos))))
          pos++;

        if ((pos < m_text.Length()) &&
            (lastpos == pos))
          pos++;
      } else if (event.AltDown()) {
        long long count = 0;

        while (pos < m_text.Length() && count >= 0) {
          pos++;
          if ((m_text.at(pos - 1) == '(') ||
              (m_text.at(pos - 1) == '['))
            count++;
          else if ((m_text.at(pos - 1) == ')') ||
                   (m_text.at(pos - 1) == ']'))
            count--;
        }
      }

      else if (pos < m_text.Length())
        pos++;

      if (event.ShiftDown())
        SelectionEnd(pos);
      else
        CursorPosition(pos);

      break;
    }
  case WXK_END:
    {
      auto pos = CursorPosition();
      SaveValue();

      if (event.ControlDown()) {
        pos = m_text.Length();
      } else {
        // Stop at the end of the current display line (hard newline or soft
        // break); soft breaks live in the side table, not the content.
        pos = EndOfLine(pos);
      }

      if (event.ShiftDown())
        SelectionEnd(pos);
      else
        CursorPosition(pos);
      break;
    }
  case WXK_HOME:
    {
      auto pos = CursorPosition();
      SaveValue();

      if (event.ControlDown())
        pos = 0;
      else {
        size_t col, lin;
        PositionToXY(pos, &col, &lin);
        pos = XYToPosition(0, lin);
      }

      if (event.ShiftDown())
        SelectionEnd(pos);
      else
        CursorPosition(pos);
      break;
    }

  case WXK_PAGEDOWN:
    {
      auto pos = CursorPosition();
      SaveValue();
      size_t column;
      size_t line;
      PositionToXY(pos, &column, &line); // get current line

      if (line < m_numberOfLines - 1) // can we go down ?
        {
          line = std::min(line + LinesPerPage(), m_numberOfLines - 1);
          pos = XYToPosition(column, line);
        } else { // we can't go down. move caret to the end
        pos = m_text.Length();
      }

      if (event.ShiftDown())
        SelectionEnd(pos);
      else
        CursorPosition(pos);
      break;
    }

  case WXK_DOWN:
    {
      auto pos = CursorPosition();
      SaveValue();
      size_t column, line;
      PositionToXY(pos, &column, &line); // get current line

      if (line < m_numberOfLines - 1) // can we go down ?
        pos = XYToPosition(column, line + 1);
      else { // we can't go down. move caret to the end
        pos = m_text.Length();
      }

      if (event.ShiftDown())
        SelectionEnd(pos);
      else
        CursorPosition(pos);
    }
    break;

  case WXK_PAGEUP:
    {
      auto pos = CursorPosition();
      SaveValue();

      size_t column, line;
      PositionToXY(pos, &column, &line); // get current line

      if (line > 0) // can we go up?
        {
          line -= std::min(line, LinesPerPage());
          pos = XYToPosition(column, line);
        } else { // we can't move up, move to the beginning
        pos = 0;
      }

      if (event.ShiftDown())
        SelectionEnd(pos);
      else
        CursorPosition(pos);
    }
    break;

  case WXK_UP:
    {
      auto pos = CursorPosition();
      SaveValue();

      size_t column, line;
      PositionToXY(pos, &column, &line); // get current line

      if (line > 0) // can we go up?
        pos = XYToPosition(column, line - 1);
      else { // we can't move up, move to the beginning
        pos = 0;
      }

      if (event.ShiftDown())
        SelectionEnd(pos);
      else
        CursorPosition(pos);
    }
    break;

  case WXK_RETURN:
    SaveValue();
    ProcessNewline();
    StyleText();
    break;

  case WXK_DELETE:
    if (!event.CmdDown()) {
      SaveValue(History::Action::removeChar);
      if (!SelectionActive()) {
        if (CursorPosition() < m_text.Length()) {
          m_isDirty = true;
          m_containsChanges = true;
          m_text = m_text.Left(CursorPosition()) +
            m_text.SubString(CursorPosition() + 1, m_text.Length());
        }
      } else {
        m_isDirty = true;
        m_containsChanges = true;
        SaveValue();
        auto start = SelectionLeft();
        auto end   = SelectionRight();
        m_text = m_text.Left(start) + m_text.Mid(end);
        CursorPosition(start);
      }
    } else {
#ifdef __WXMSW__
      // The character MS Windows generates for Ctrl+Backspace has the code
      // of WXK_DELETE. Only the raw code (VK_DELETE) tells the real key.
      const bool isDeleteKey = (event.GetRawKeyCode() == 0x2E);
#else
      const bool isDeleteKey = true;
#endif
      DeleteWord(isDeleteKey);
    }
    StyleText();
    break;

  case WXK_BACK:
    SaveValue();
    {
      auto pos = CursorPosition();
      if (SelectionActive()) {
        m_containsChanges = true;
        m_isDirty = true;
        auto start = SelectionLeft();
        auto end   = SelectionRight();
        m_text = m_text.Left(start) + m_text.Mid(end);
        CursorPosition(start);
        StyleText();
        break;
      } else {
        if (!event.CmdDown()) {
          // Backspace without Ctrl => Delete one character if there are
          // characters to delete.
          if (pos > 0) {
            m_containsChanges = true;
            m_isDirty = true;

            // Plain single-character delete. This also removes a whole tab
            // in one press, since a tab is one real character in m_text now
            // (no more need for the old special case that gobbled up to 4
            // trailing spaces to emulate deleting a space-expanded tab).
            /// If deleting ( in () then delete both.
            size_t right = pos;
            // An escaped opener ("\\(") never got a partner auto-inserted,
            // so the character after it is not its closing half.
            if (pos < m_text.Length() &&
                m_configuration->GetMatchParens() &&
                !IsEscaped(m_text, pos - 1) &&
                ((m_text.at(pos - 1) == '[' &&
                  m_text.at(pos) == ']') ||
                 (m_text.at(pos - 1) == '(' &&
                  m_text.at(pos) == ')') ||
                 (m_text.at(pos - 1) == '{' &&
                  m_text.at(pos) == '}') ||
                 (m_text.at(pos - 1) == '"' &&
                  m_text.at(pos) == '"')))
              right++;
            // Deleting the "*" of an empty auto-closed comment "/*|*/"
            // deletes its "*/", too, leaving the "/" (GH #1641).
            else if (IsCodeEditor() && m_configuration->GetMatchParens() &&
                     (pos >= 2) && (m_text.Mid(pos - 2, 2) == wxS("/*")) &&
                     (m_text.Mid(pos, 2) == wxS("*/")) &&
                     !InsideMaximaString(m_text, pos - 2))
              right += 2;
            m_text = m_text.Left(pos - 1) +
              m_text.Mid(right);
            pos--;
          }

        } else {
          DeleteWord(false);
          pos = CursorPosition();
        }
      }
      StyleText();
      CursorPosition(pos);
    }
    break;

  case WXK_TAB:
    {
      auto pos = CursorPosition();

      m_isDirty = true;
      // A template found stays selected, so typing replaces it.
      if (FindNextTemplate(event.ShiftDown()))
        break;
      {
        m_containsChanges = true;
        {
          if (SelectionActive()) {
            // Selection active and Tab
            SaveValue();

            auto start = SelectionLeft();
            auto end   = SelectionRight();
            // GH #2208: see the matching comment in FindNext() -- keep this
            // in size_t/wxString::npos terms rather than converting to a
            // signed type and comparing against wxNOT_FOUND, which only
            // happens to work on a 64-bit build.
            size_t newLineIndex = std::min(m_text.find(wxS('\n'), start),
                                            m_text.find(wxS('\r'), start));

            if (((newLineIndex != wxString::npos) && (newLineIndex < end)) ||
                (m_text.SubString(newLineIndex, start).Trim() == wxEmptyString)) {
              start = BeginningOfLine(start);
              size_t p = start;

              if (end < m_text.Length() && (m_text.at(end) == wxS('\n')))
                end++;

              if (end > m_text.Length())
                end = m_text.Length();

              while (p < end) {
                if (event.ShiftDown()) {
                  if (p < end && m_text.at(p) == wxS('\t')) {
                    m_text.erase(p, 1);
                    if (end > 0)
                      end--;
                  } else {
                    // No leading tab to remove (e.g. an already
                    // space-indented document): fall back to removing up to
                    // 4 leading spaces, as before.
                    for (int i = 0; i < 4; i++) {
                      if (p < end && m_text.at(p) == wxS(' ')) {
                        m_text.erase(p, 1);
                        if (end > 0)
                          end--;
                      } else
                        break;
                    }
                  }
                } else {
                  m_text.insert(p, wxS("\t"));
                  end += 1;
                  p += 1;
                }
                wxString::const_iterator it = m_text.begin() + p;
                while (it != m_text.end() && p < end && *it != wxS('\n') && *it != wxS('\r')) {
                  p++;
                  ++it;
                }
                if (it != m_text.end() && p < end && (*it == wxS('\n') || *it == wxS('\r'))) {
                  p++;
                  ++it;
                }
              }
              // Keep the selection alive (as [start, end)) rather than
              // collapsing it to a caret: CursorPosition(start) would set
              // both selection ends to start, undoing the SetSelection()
              // just above and preventing repeated Tab/Shift+Tab presses
              // from indenting/dedenting further.
              SetSelection(start, end);
            } else {
              m_text.erase(start, end - start);
              CursorPosition(start);
            }
            StyleText();
            break;
          } else {
            if (!event.ShiftDown()) {
              // No selection and Tab was pressed without Shift: insert a
              // real tab character.
              SaveValue();
              m_text.insert(pos, wxS("\t"));
              pos += 1;
            } else {
              // No selection and Shift+Tab: dedent by one leading tab if
              // there is one; otherwise fall back to removing up to 4
              // leading spaces, for already space-indented documents.
              SaveValue();
              size_t start = BeginningOfLine(pos);
              if ((start < m_text.Length()) && (m_text.at(start) == wxS('\t'))) {
                m_text.erase(start, 1);
                if (pos > start)
                  pos = start;
              } else if (m_text.SubString(start, start + 3) == wxS("    ")) {
                m_text.erase(start, 4);
                if (pos > start) {
                  pos = start;
                  wxString::const_iterator it = m_text.begin() + pos;
                  while (it != m_text.end() && *it == wxS(' ')) {
                    pos++;
                    ++it;
                  }
                }
              }
            }
          }
        }
      }
      CursorPosition(pos);
    }
    StyleText();
    break;

    /* Ignored keys */
  case WXK_WINDOWS_LEFT:
  case WXK_WINDOWS_RIGHT:
  case WXK_WINDOWS_MENU:
  case WXK_COMMAND:
  case WXK_START:
    break;

  default:
    done = false;
    break;
  }

  return done;
}

size_t EditorCell::LinesPerPage() const {
  // One line less than fits the window, so one line stays visible.
  const wxCoord lineHeight = std::max<wxCoord>(m_charHeight, 1);
  return static_cast<size_t>(
    std::max<wxCoord>(m_configuration->GetCanvasSize().y / lineHeight - 1, 1));
}

void EditorCell::DeleteWord(bool forward) {
  SaveValue();
  size_t start = SelectionLeft();
  size_t end = SelectionRight();
  if (!SelectionActive()) {
    // The rest of the word or number the cursor is in, then the blanks and
    // newlines next to it - or else a single character.
    if (forward) {
      while ((end < m_text.Length()) && wxIsalnum(m_text.at(end)))
        end++;
      while ((end < m_text.Length()) && wxIsspace(m_text.at(end)))
        end++;
      if ((end == start) && (end < m_text.Length()))
        end++;
    } else {
      while ((start > 0) && wxIsalnum(m_text.at(start - 1)))
        start--;
      while ((start > 0) && wxIsspace(m_text.at(start - 1)))
        start--;
      if ((end == start) && (start > 0))
        start--;
    }
  }
  if (start == end)
    return;
  m_containsChanges = true;
  m_isDirty = true;
  m_text = m_text.Left(start) + m_text.Mid(end);
  CursorPosition(start);
}

bool EditorCell::HandleOrdinaryKey(wxKeyEvent &event) {
  if (event.ControlDown() && !event.AltDown())
    return false;

  m_isDirty = true;
  m_containsChanges = true;
  bool insertLetter = true;

  if(SelectionActive())
    SaveValue();
  else
    SaveValue(History::Action::addChar);

  wxChar keyCode;
  keyCode = event.GetUnicodeKey();

  // If we got passed a non-printable character we have to send it back to the
  // hotkey management.
  if (keyCode == WXK_NONE) {
    event.Skip();
    return false;
  }

  // It may be not too intelligent to cache all pieces of a word we arrived at
  // during typing
  if (keyCode == ' ')
    m_widths.clear();

  // if we have a selection either put parens around it (and don't write the
  // letter afterwards) or delete selection and write letter (insertLetter =
  // true).
  if (SelectionActive()) {
    auto start = SelectionLeft();
    auto end   = SelectionRight();

    switch (keyCode) {
    case '(':
      m_text = m_text.Left(start) + wxS("(") +
        m_text.Mid(start, end - start) + wxS(")") + m_text.Mid(end);
      CursorPosition(start);
      insertLetter = false;
      break;
    case '\"':
      m_text = m_text.Left(start) + wxS("\"") +
        m_text.Mid(start, end - start) + wxS("\"") + m_text.Mid(end);
      CursorPosition(start);
      insertLetter = false;
      break;
    case '{':
      m_text = m_text.Left(start) + wxS("{") +
        m_text.Mid(start, end - start) + wxS("}") + m_text.Mid(end);
      CursorPosition(start);
      insertLetter = false;
      break;
    case '[':
      m_text = m_text.Left(start) + wxS("[") +
        m_text.Mid(start, end - start) + wxS("]") + m_text.Mid(end);
      CursorPosition(start);
      insertLetter = false;
      break;
    case ')':
      m_text = m_text.Left(start) + wxS("(") +
        m_text.Mid(start, end - start) + wxS(")") + m_text.Mid(end);
      CursorPosition(end + 2);
      insertLetter = false;
      break;
    case '}':
      m_text = m_text.Left(start) + wxS("{") +
        m_text.Mid(start, end - start) + wxS("}") + m_text.Mid(end);
      CursorPosition(end + 2);
      insertLetter = false;
      break;
    case ']':
      m_text = m_text.Left(start) + wxS("[") +
        m_text.Mid(start, end - start) + wxS("]") + m_text.Mid(end);
      CursorPosition(end + 2);
      insertLetter = false;
      break;
    default: // delete selection
      m_text = m_text.Left(start) + m_text.Mid(end);
      CursorPosition(start);
      break;
    }
    ClearSelection();
    StyleText();
  } // end if (SelectionActive())

    // insert letter if we didn't insert brackets around selection
  if (insertLetter) {
    wxString chr;

    chr = event.GetUnicodeKey();

    if (event.ShiftDown())
      chr.Replace(wxS(" "), wxS("\u00a0"));

    m_text = m_text.Left(CursorPosition()) + chr +
      m_text.Mid(CursorPosition());

    CursorMove(1);

    // A bracket or quote typed right after a backslash is an ordinary
    // character of a name or string (GH #528): it neither gets a partner
    // inserted nor jumps over a closing bracket that follows it.
    if (m_configuration->GetMatchParens() &&
        !IsEscaped(m_text, CursorPosition() - 1)) {
      switch (keyCode) {
      case '(':
        m_text = m_text.Left(CursorPosition()) + wxS(")") +
          m_text.SubString(CursorPosition(), m_text.Length());
        break;
      case '[':
        m_text = m_text.Left(CursorPosition()) + wxS("]") +
          m_text.SubString(CursorPosition(), m_text.Length());
        break;
      case '{':
        m_text = m_text.Left(CursorPosition()) + wxS("}") +
          m_text.SubString(CursorPosition(), m_text.Length());
        break;
      case '"':
        if (CursorPosition() < m_text.Length() &&
            m_text.at(CursorPosition()) == '"')
          m_text = m_text.Left(CursorPosition() - 1) +
            m_text.SubString(CursorPosition(), m_text.Length());
        else
          m_text = m_text.Left(CursorPosition()) + wxS("\"") +
            m_text.SubString(CursorPosition(), m_text.Length());
        break;
      case ')': // jump over ')'
        if (CursorPosition() < m_text.Length() &&
            m_text.at(CursorPosition()) == ')')
          m_text = m_text.Left(CursorPosition() - 1) +
            m_text.Mid(CursorPosition());
        break;
      case ']': // jump over ']'
        if (CursorPosition() < m_text.Length() &&
            m_text.at(CursorPosition()) == ']')
          m_text = m_text.Left(CursorPosition() - 1) +
            m_text.Mid(CursorPosition());
        break;
      case '}': // jump over '}'
        if (CursorPosition() < m_text.Length() &&
            m_text.at(CursorPosition()) == '}')
          m_text = m_text.Left(CursorPosition() - 1) +
            m_text.Mid(CursorPosition());
        break;
      case '+':
        // case '-': // this could mean negative.
      case '*':
      case '/':
      case '^':
      case '=':
      case ',':
        size_t len = m_text.Length();
        if (m_configuration->GetInsertAns()) {
          // Insert an "%" before an operator that begins this cell
          if (len == 1 && CursorPosition() == 1) {
            m_text = m_text.Left(CursorPosition() - 1) + wxS("%") +
              m_text.SubString(CursorPosition() - 1, m_text.Length());
            CursorMove(1);
          }

          // If this operator happens to be the first letter of a comment start
          // sign we remove the "%" again as the unability to begin a code cell
          // with a comment in the obvious way tends to surprise users.
          if ((len == 3) && (CursorPosition() == 3) &&
              (m_text.StartsWith(wxS("%/*")))) {
            m_text = m_text.SubString(CursorPosition() - 2, m_text.Length());
            CursorMove(-1);
          }
        }
        break;
      }

      // Comments (GH #1641): "/*" gets its "*/" like "(" gets its ")",
      // and typing "*/" in front of that closer jumps over it instead of
      // adding a second one. Only in code, as comments mean nothing in
      // text cells, and not inside a string, where "/*" is just text.
      if (IsCodeEditor()) {
        size_t cur = CursorPosition();
        if ((keyCode == '*') && (cur >= 2) && (m_text.at(cur - 2) == '/') &&
            !IsEscaped(m_text, cur - 2) &&
            !InsideMaximaString(m_text, cur - 2)) {
          // Even if a "*/" follows already: that one closes an enclosing
          // comment, and Maxima's comments nest.
          m_text = m_text.Left(cur) + wxS("*/") + m_text.Mid(cur);
        } else if ((((keyCode == '*') && (m_text.Mid(cur, 2) == wxS("*/"))) ||
                    ((keyCode == '/') && (cur >= 2) &&
                     (m_text.at(cur - 2) == '*') &&
                     (cur < m_text.Length()) && (m_text.at(cur) == '/'))) &&
                   !InsideMaximaString(m_text, cur - 1)) {
          // Jump over the "*" of an existing closer, or, for "*|/" plus
          // "/", over its "/": either way the typed character goes.
          m_text = m_text.Left(cur - 1) + m_text.Mid(cur);
        }
      }
    }
  } // end if (insertLetter)

  StyleText();
  return true;
}

/**
 * For a given quotation mark ("), find a matching quote.
 * Since there are no nested quotes, an odd-numbered, non-escaped quote
 * is an opening quote, and an even-numbered non-escaped quote
 * is a closing quote.
 *
 * @return true if matching quotation marks were found; false otherwise
 */
bool EditorCell::FindMatchingQuotes() {
  size_t pos = 0;
  for (auto const &tok : m_tokens) {
    if ((tok.GetText().StartsWith(wxS("\""))) &&
        (tok.GetText().EndsWith(wxS("\"")))) {
      size_t tokenEnd = pos + tok.GetText().Length() - 1;
      if ((CursorPosition() == tokenEnd) ||
          (CursorPosition() == pos)) {
        m_paren1 = pos;
        m_paren2 = tokenEnd;
        return true;
      }
    }
    if (pos > CursorPosition())
      return false;
    pos += tok.GetText().Length();
  }
  return false;
}

void EditorCell::FindMatchingParens() {
  m_paren1 = m_paren2 = -1;
  if (CursorPosition() >= m_text.Length())
    return;

  // An escaped bracket or quote is part of a name or string, not a
  // delimiter, so it has no partner to highlight (GH #528).
  if (IsEscaped(m_text, CursorPosition()))
    return;

  wxChar charUnderCursor = m_text.at(CursorPosition());
  if (charUnderCursor == wxS('\"')) {
    FindMatchingQuotes();
    return;
  }
  if ((charUnderCursor == wxS('(')) || (charUnderCursor == wxS('[')) ||
      (charUnderCursor == wxS('{'))) {
    long parenLevel = 0;
    size_t pos = 0;
    for (auto const &tok : m_tokens) {
      if (pos >= CursorPosition()) {
        if ((tok.GetText().StartsWith(wxS("("))) ||
            (tok.GetText().StartsWith(wxS("["))) ||
            (tok.GetText().StartsWith(wxS("{"))))
          parenLevel++;
        else {
          if ((tok.GetText().StartsWith(wxS(")"))) ||
              (tok.GetText().StartsWith(wxS("]"))) ||
              (tok.GetText().StartsWith(wxS("}")))) {
            parenLevel--;
            if (parenLevel == 0) {
              m_paren1 = CursorPosition();
              m_paren2 = pos;
              return;
            }
          }
        }
      }
      pos += tok.GetText().Length();
    }
    return;
  }
  if ((charUnderCursor == wxS(')')) || (charUnderCursor == wxS(']')) ||
      (charUnderCursor == wxS('}'))) {
    // Signed: walking backwards, pos goes below 0 after the first token.
    long parenLevel = 0;
    long pos = static_cast<long>(m_text.Length()) - 1;
    const long cursor = static_cast<long>(CursorPosition());
    auto const tokens = MaximaTokenizer(m_text, m_configuration).PopTokens();
    for (const auto &token : std::ranges::reverse_view(tokens)) {
      if (pos <= cursor) {
        if ((token.GetText().StartsWith(wxS("("))) ||
            (token.GetText().StartsWith(wxS("["))) ||
            (token.GetText().StartsWith(wxS("{")))) {
          parenLevel--;
          if (parenLevel == 0) {
            m_paren1 = pos;
            m_paren2 = CursorPosition();
            return;
          }
        } else {
          if ((token.GetText().StartsWith(wxS(")"))) ||
              (token.GetText().StartsWith(wxS("]"))) ||
              (token.GetText().StartsWith(wxS("}")))) {
            parenLevel++;
          }
        }
      }
      pos -= static_cast<long>(token.GetText().Length());
    }
  }
}

wxString EditorCell::InterpretEscapeString(const wxString &txt) {
  auto &escCode = Configuration::GetEscCode(txt);
  if (!escCode.empty())
    return escCode;

  if (auto unicodeval = wxm::HexCodePoint(txt)) {
    if (*unicodeval > 32)
      return wxString(wxUniChar(*unicodeval));
    return wxS(" ");
  }
  return {};
}

void EditorCell::DeactivateCursor() {
//  EditorCell *editor = m_documentCellPointers->GetActiveCell();
//  if (editor) {
//    editor->ClearSelection();
//    editor->m_paren1 = editor->m_paren2 = -1;
//  }
  m_documentCellPointers->ClearActiveCell();
  m_documentCellPointers->ClearSelectionString();
}

bool EditorCell::ActivateCursor() {
  bool retval = false;
  if (!m_documentCellPointers->GetActiveCell())
    DeactivateCursor();

  // Sanity check: Ensure cursor is within bounds
  if (m_selectionStart > m_text.Length())
    m_selectionStart = m_text.Length();
  if (m_selectionEnd > m_text.Length())
    m_selectionEnd = m_text.Length();

  SaveValue();
  m_displayCaret = true;
  m_hasFocus = true;
  m_documentCellPointers->SetActiveCell(this);

  // Activating keeps a selection made just before. This used to call
  // ClearSelection(), which until 2026-12 did nothing, so that is what every
  // caller has been relying on.
  m_paren1 = m_paren2 = -1;

  // upon activation unhide the parent groupcell
  if (FirstLineOnlyEditor()) {
    GroupCell *group = GetGroup();
    if (group) {
      group->Hide(false);
      retval = true;
    }
  }
  if (GetType() == MC_TYPE_INPUT)
    FindMatchingParens();
  return retval;
}

bool EditorCell::AddEnding() {
  // Lisp cells don't require a maxima line ending
  if (m_configuration->InLispMode())
    return false;

  // Cells that aren't code cells don't require a maxima line ending.
  if (GetType() != MC_TYPE_INPUT)
    return false;

  bool endingNeeded = true;

  auto IsWhitespace = [](const wxString& s) {
    for (size_t i = 0; i < s.length(); ++i) {
      wxUniChar c = s[i];
      if (!wxIsspace(c) && c != wxUniChar(0x00a0) && c != wxUniChar(0x2028) && c != wxUniChar(0x2029))
        return false;
    }
    return true;
  };

  for (auto const &tok : GetAllTokens()) {
    TextStyle itemStyle = tok.GetTextStyle();
    if ((itemStyle == TS_CODE_ENDOFLINE) || (itemStyle == TS_CODE_LISP)) {
      endingNeeded = false;
    } else {
      if (!IsWhitespace(tok.GetText()) && (itemStyle != TS_CODE_COMMENT))
        endingNeeded = true;
    }
  }

  if (endingNeeded) {
    wxString trimmed = m_text;
    trimmed.Replace(wxS("\u00a0"), " ");
    trimmed.Trim(true);
    if (trimmed.EndsWith(wxS(";")) || trimmed.EndsWith(wxS("$"))) {
      endingNeeded = false;
    }
  }

  if (endingNeeded) {
    m_text += wxS(";");
      m_paren1 = m_paren2 = -1;
      m_width.Invalidate();
    StyleText();
    return true;
  }
  return false;
}

//
// lines and columns are counted from zero
// position of caret is pos if caret is just before the character
//   at position pos in m_text.
//
// Maps a content offset to a display (column, line) pair. Display lines are
// bounded by hard newlines (a '\n' char in m_text) AND by soft breaks (kept in
// the m_softBreaks side table, never in m_text). A soft break is zero-width -
// it sits *between* two characters - so it advances the line without consuming
// a character, unlike the '\n' it stands in for.
void EditorCell::PositionToXY(size_t position, size_t *x, size_t *y) {
  size_t col = 0, lin = 0;
  size_t pos = 0;

  wxString::const_iterator it = m_text.begin();
  while ((pos < position) && (it < m_text.end())) {
    if (IsSoftBreakBefore(pos)) {
      col = 0;
      lin++;
    }
    if (*it == '\n') {
      col = 0;
      lin++;
    } else
      col++;

    ++it;
    ++pos;
  }
  // A caret sitting exactly on a soft break belongs to the following line.
  if (IsSoftBreakBefore(position)) {
    col = 0;
    lin++;
  }

  *x = col;
  *y = lin;
}

size_t EditorCell::XYToPosition(size_t x, size_t y) {
  size_t lin = 0, pos = 0;
  const size_t len = m_text.Length();

  // Phase 1: walk to the first content offset of display line y.
  while (lin < y) {
    if (IsSoftBreakBefore(pos)) {
      // Zero-width soft break: line y begins right here, no char consumed.
      if (++lin == y)
        break;
    }
    if (pos >= len)
      break;
    if (m_text[pos] == '\n') {
      // Hard newline: consume it; the next line starts just past it.
      ++pos;
      if (++lin == y)
        break;
      continue;
    }
    ++pos;
  }

  // Phase 2: advance x columns within line y, stopping at the line's end.
  const size_t lineStart = pos;
  size_t col = 0;
  while ((pos < len) && (col < x)) {
    // The break that starts this very line (at lineStart) must not end it.
    if ((pos != lineStart) && IsSoftBreakBefore(pos))
      break;
    if (m_text[pos] == '\n')
      break;
    ++pos;
    ++col;
  }

  return pos;
}

wxPoint EditorCell::PositionToPoint(size_t pos) {
  size_t cX, cY;
  PositionToXY(pos, &cX, &cY);
  return LineColumnToPoint(cY, cX, pos);
}

wxPoint EditorCell::LineColumnToPoint(size_t cY, size_t cX, size_t pos) {
  SetFont(m_configuration->GetRecalcDC());

  wxCoord x = m_currentPoint.x, y = m_currentPoint.y;

  if ((x < 0) || (y < 0))
    return wxDefaultPosition;

  wxCoord mixedOffset;
  if (LineIsMixedDirection(cY) && MixedDirectionOffset(cY, pos, &mixedOffset)) {
    // The real bidi algorithm places this exactly - the same computation
    // MarkSelection() already uses (see MixedDirectionOffset()) - superseding
    // the single-direction mirror/plain-width choice below, which only knows
    // whether the *whole line* is one direction.
    x += mixedOffset;
  } else {
    const wxCoord width = GetLineWidth(cY, cX);

    // A right-to-left line is drawn in the reverse of the order it is stored
    // in, so the text before a position is drawn *after* it: the caret
    // belongs that far in from the line's right end rather than from its
    // left. Mirroring the measurement is exact as long as the line is wholly
    // one direction, which is the case LineIsRightToLeft() answers for.
    if (LineIsRightToLeft(cY) && !LineIsMixedDirection(cY))
      x += GetLineWidth(cY, LineLength(cY)) - width;
    else
      x += width;
  }

  // The caret has to follow the text when a right-to-left line is set flush
  // right - the same shift Draw() applies to that line.
  x += RightToLeftLineOffset(cY);
  y += LineTop(cY) - LineTop(0);

  return wxPoint(x, y);
}

void EditorCell::SelectPointText(const wxPoint point) {
  SetFont(m_configuration->GetRecalcDC());
  wxPoint posInCell(point);

  wxASSERT_MSG(m_currentPoint.x >= 0, _("Bug: x position of cell is unknown!"));
  wxASSERT_MSG(m_currentPoint.y >= 0, _("Bug: y position of cell is unknown!"));
  posInCell -= m_currentPoint;
  //  posInCell -= wxPoint(m_fontSize, 2);

  // The point's distance from the top of the first line
  size_t lin = LineAt(posInCell.y + m_center);
  size_t lineStart = XYToPosition(0, lin);

  auto pos = lineStart;
  // Find the text snippet the line we search for begins with
  size_t currentLine = 1;
  wxCoord indentPixels = 0;
  std::vector<StyledText>::const_iterator textSnippet;
  for (textSnippet = m_styledText.begin();
       ((textSnippet != m_styledText.end()) && (currentLine <= lin));
       ++textSnippet) {
    if ((textSnippet->GetText() == '\n') || (textSnippet->GetText() == '\r')) {
      indentPixels = textSnippet->GetIndentPixels();
      currentLine++;
    }
  }
  // Handle indentation: a wrapped continuation line is drawn shifted right by
  // its indentPixels (see Draw), so a click's x must be measured from there.
  // This applies to code and text cells alike. A right-to-left line is shifted
  // right once more, to sit flush with the widest one, so take that off too --
  // otherwise a click lands on the wrong character.
  posInCell.x -= indentPixels;
  posInCell.x -= RightToLeftLineOffset(lin > 0 ? lin - 1 : 0);

  if (GetType() == MC_TYPE_INPUT) {
    // Code cell

    wxCoord xpos = 0;
    // Find the text snippet the cursor is in
    while ((textSnippet != m_styledText.end()) && (xpos < posInCell.x)) {
      wxString txt = textSnippet->GetText();

      if ((txt == wxS("\n")) || (txt == wxS("\r")))
        break;

      if (txt == wxS("\t")) {
        // A tab's width is position-dependent, so it can't be measured via
        // GetTextSize(); treat the whole tab as one unit and round at its own
        // midpoint, mirroring how the general case rounds at half its first
        // character's width.
        const wxCoord stop = NextTabStop(xpos);
        if (xpos + (stop - xpos) / 2 < posInCell.x) {
          xpos = stop;
          pos += 1;
        } else
          break;
        ++textSnippet;
        continue;
      }

      // Step over a snippet only if the click lies at or past its right
      // edge; a click inside it is resolved to a character below. (This used
      // to also demand half the snippet's first character beyond the edge,
      // so a click on the last character's right half stopped one short.)
      wxCoord w = SnippetWidth(*textSnippet);
      if (xpos + w <= posInCell.x) {
        xpos += w;
        pos += txt.Length();
      } else
        break;

      ++textSnippet;
    }

    wxString snippet;
    if (textSnippet != m_styledText.end())
      snippet = textSnippet->GetText();

    if (snippet == wxS("\t")) {
      // Same whole-unit rounding as the coarse scan above: land before or
      // after the tab depending on which side of its midpoint the click fell.
      const wxCoord stop = NextTabStop(xpos);
      if (xpos + (stop - xpos) / 2 < posInCell.x)
        pos++;
    } else {
      // Now determine which char inside this text snippet the cursor is at:
      // the caret goes after character i-1 if the click lies right of that
      // character's midpoint. The edges come from SnippetWidth(), which
      // measures exactly what Draw() paints, digit-group gaps included.
      if ((textSnippet != m_styledText.end()) && (snippet != wxS("\r")) &&
          (snippet != wxS("\n"))) {
        wxCoord left = 0;
        for (size_t i = 1; i <= snippet.Length(); i++) {
          const wxCoord right = SnippetWidth(*textSnippet, i);
          if (xpos + (left + right) / 2 < posInCell.x)
            pos++;
          else
            break;
          left = right;
        }
      }
    }
    m_displayCaret = true;
    FindMatchingParens();
    // The line that now follows is pure paranoia.
    pos = std::min(pos, m_text.Length());
  } else {
    // Text cell: search for the position on this display line whose caret -
    // as PositionToPoint() places it, the same source of truth Draw() and
    // MarkSelection() use - is closest to the click, instead of re-deriving
    // the mapping by hand. A per-character forward scan comparing against a
    // monotonically growing substring width (what used to be here) assumes
    // stored order is drawn order, which only holds for left-to-right text:
    // on a right-to-left line it resolved a click to the *mirror image* of
    // the right position, and a mixed-direction line fares no better.
    auto distanceTo = [&](size_t candidate) {
      const wxCoord x = PositionToPoint(candidate).x;
      return (x > point.x) ? (x - point.x) : (point.x - x);
    };

    size_t lineEnd = lineStart + LineLength(lin);
    // A caret on the soft break that ends this line belongs to the next
    // display line (see PositionToXY()), at that line's left edge - not a
    // place a click on this line may resolve to.
    if ((lineEnd > lineStart) && IsSoftBreakBefore(lineEnd))
      lineEnd--;
    size_t best = lineStart;
    wxCoord bestDist = distanceTo(lineStart);
    for (size_t candidate = lineStart + 1; candidate <= lineEnd; candidate++) {
      const wxCoord dist = distanceTo(candidate);
      if (dist < bestDist) {
        bestDist = dist;
        best = candidate;
      }
    }
    pos = best;

    m_displayCaret = true;
  }
  CursorPosition(pos);
}

void EditorCell::SelectRectText(const wxPoint one, const wxPoint two) {
  SelectPointText(one);
  size_t start = CursorPosition();
  SelectPointText(two);
  m_paren2 = m_paren1 = -1;
  SelectionStart(start);
}

// IsPointInSelection
// Return true if coordinates "point" fall into selection
// If they don't or there is no selection it returns false
bool EditorCell::IsPointInSelection(wxPoint point) {
  if ((!SelectionActive()) || !IsActive())
    return false;

  wxRect rect = GetRect();
  if (!rect.Contains(point))
    return false;

  wxString text = m_text;
  SetFont(m_configuration->GetRecalcDC());
  // Determine the line the point would be in
  wxPoint posInCell(point);
  posInCell.x -= m_currentPoint.x - 2;
  posInCell.y -= m_currentPoint.y - 2 - m_center;
  size_t lin = LineAt(posInCell.y);
  size_t lineStart = XYToPosition(0, lin);
  size_t positionOfCaret = lineStart;

  // Find the text snippet the line we search for begins with for determining
  // the indentation needed.
  size_t currentLine = 1;
  wxCoord indentPixels = 0;

  for (const auto &textSnippet : m_styledText) {
    if (currentLine >= lin)
      break;
    if ((textSnippet.GetText() == '\n') || (textSnippet.GetText() == '\r')) {
      indentPixels = textSnippet.GetIndentPixels();
      currentLine++;
    }
  }

  // Handle indentation
  posInCell.x -= indentPixels;

  wxString::const_iterator it = m_text.begin() + positionOfCaret;
  // Stop at the hard newline OR the soft break that ends this display line;
  // the soft break that STARTED it (at lineStart) must not end it immediately.
  while (it != m_text.end() && *it != '\n' &&
         !((positionOfCaret != lineStart) && IsSoftBreakBefore(positionOfCaret))) {
    wxCoord width;
    wxString strng = m_text.SubString(lineStart, positionOfCaret);
    width = GetTextSize(strng).GetWidth() +
      DigitGapsWidthIn(lineStart, positionOfCaret + 1);
    if (width > posInCell.x)
      break;
    positionOfCaret++;
    ++it;
  }
  positionOfCaret = std::min(positionOfCaret, text.Length());
  return ((SelectionLeft() <= positionOfCaret) &&
           (positionOfCaret < SelectionRight()));
}

wxString EditorCell::DivideAtCaret() {
  wxString original = m_text;
  m_containsChanges = true;
  wxString newText = m_text.Left(CursorPosition());

  // Remove an eventual newline from the end of the old cell
  // that would appear if the cell is divided at the beginning of a line.
  if (newText.Length() > 0) {
    // Search for the end of whitespace at the end of the new cell
    size_t whiteSpaceEnd = newText.Length() - 1;
    wxString::const_iterator it = newText.begin() + whiteSpaceEnd;
    while (it < newText.end() && (*it == wxS(' ') || *it == wxS('\t'))) {
      whiteSpaceEnd++;
      ++it;
    }

    if (it < newText.end() && (*it == wxS('\n') || *it == wxS('\r')))
      newText = newText.Left(whiteSpaceEnd);
  }

  SetValue(newText);
  wxString retval = original.Mid(CursorPosition());
  // Remove an eventual newline from the beginning of a new cell
  // that would appear if the cell is divided at the end of a line.
  if (retval.Length() > 0) {
    // Search for the end of whitespace at the beginning of the new cell
    size_t whiteSpaceEnd = 0;
    wxString::const_iterator it = retval.begin();
    while (it < retval.end() && (*it == wxS(' ') || *it == wxS('\t'))) {
      whiteSpaceEnd++;
      ++it;
    }

    if (it < retval.end() && (*it == wxS('\n') || *it == wxS('\r')))
      retval = retval.Mid(whiteSpaceEnd + 1);
    m_containsChanges = true;
  }
  return retval;
}

void EditorCell::UpdateSelectionString() {
  wxString oldSelectionString = m_documentCellPointers->GetSelectionString();
  wxString selectionString =
    m_text.Mid(SelectionLeft(),
               SelectionRight() - SelectionLeft());
  m_documentCellPointers->SetSelectionString(selectionString);
  if(selectionString != oldSelectionString)
    m_selectionChanged = true;
}

void EditorCell::CommentSelection() {
  if (!SelectionActive())
    return;
  SaveValue();
  m_containsChanges = true;
  m_isDirty = true;
  // SetValue() moves the selection, and a selection made from right to left
  // starts at its right end.
  const size_t start = SelectionLeft();
  const size_t end = SelectionRight();
  SetValue(m_text.Left(start) + wxS("/*") + m_text.Mid(start, end - start) +
           wxS("*/") + m_text.Mid(end));
  CursorPosition(end + 4);
}

wxString EditorCell::GetWordUnderCaret() {
  size_t start = CursorPosition();
  if (start >= m_text.Length())
    start = m_text.Length();

  wxString retval;
  size_t pos = 0;
  wxString::const_iterator it;
  for (it = m_text.begin(); it < m_text.end(); ++it) {
    if (!wxIsalnum(*it) && !(*it == '\\') && !(*it == '_') && !(*it == '&') &&
        !(*it == '%') && !(*it == '?')) {
      if (pos >= start)
        break;
      else
        retval.Clear();
    } else
      retval += *it;

    pos++;

    if (*it == '\\') {
      ++it;
      if (it == m_text.end())
        break;
      retval += *it;
      pos++;
    }
  }
  return retval;
}

/***
 * SelectWordUnderCaret
 * - called from MathCtrl::OnDoubleClick, MathCtrl::Autocomplete and
 * wxMaxima::HelpMenu Selects word under cursor (aA-zZ, 0-9, %, _, count) or the
 * inside of brackets using m_paren1 and m_paren2 if available and selectParens
 * is true. Returns the selected string if selected a word successfully - used
 * for F1 help and MathCtrl::Autocomplete.
 */
wxString EditorCell::SelectWordUnderCaret(bool WXUNUSED(selectParens),
                                          bool toRight,
                                          bool includeDoubleQuotes) {
  size_t start = 0;
  size_t pos = 0;
  for (wxString::const_iterator it = m_text.begin(); it != m_text.end(); ++it) {
    if (*it == '\\') {
      pos++;
      ++it;
      if (it == m_text.end())
        break;
      pos++;
      continue;
    }
    if (!wxIsalnum(*it) && !(*it == '\\') && !(*it == '_') && !(*it == '?') &&
        !(*it == '%') && !((*it == '\"') && includeDoubleQuotes)) {
      // !!toRight is 0, if toRight is false or guaranteed to be 1, if toRight
      // !! toRight either is 0 or 1.
      if (pos >= CursorPosition() + !!toRight)
        break;
      else
        start = pos + 1;
    }
    pos++;
  }
  if (pos > 0)
    SetSelection(start, pos);

  if (pos > 0 && start != pos)
    return m_documentCellPointers->GetSelectionString();
  else
    return wxS("%");
}

bool EditorCell::CopyToClipboard() const {
  wxASSERT_MSG(!wxTheClipboard->IsOpened(),
               _("Bug: The clipboard is already opened"));
  auto start = SelectionLeft();
  size_t end;
  if(SelectionRight() > 0)
    end = SelectionRight() - 1;
  else
    end = 0;
  if (end > m_text.Length())
    end = m_text.Length();
  wxString s = m_text.SubString(start, end);
  // Copying non-breakable spaces in code to external applications is likely to
  // cause problems
  if (GetType() == MC_TYPE_INPUT)
    s.Replace(wxS("\u00a0"), wxS(" "));
  // Text copied out of a text cell keeps its bold, italic, ...: for pasting
  // into another one in our own format, and for other programs as RTF and
  // HTML, of which they pick the one they like best (GH #2475). The plain
  // text stays the preferred format, so that a program that takes anything
  // isn't handed markup.
  std::string xml, rtf;
  wxString html;
  if (CanFormat()) {
    xml = SelectionToXML().utf8_string();
    rtf = SelectionToRTF().utf8_string();
    html = SelectionToHTML();
  }
  const auto dataObject = [&s, &xml, &rtf, &html]() -> wxDataObject * {
    if (xml.empty())
      return new wxm::ClipboardTextDataObject(s);
    auto *data = new wxDataObjectComposite;
    data->Add(new wxm::ClipboardTextDataObject(s), true);
    const auto addCustom = [data](const wxDataFormat &format,
                                  const std::string &bytes) {
      auto *object = new wxCustomDataObject(format);
      object->SetData(bytes.size(), bytes.data());
      data->Add(object);
    };
    addCustom(FormattedTextDataFormat(), xml);
    // The three names RTF goes by: the MIME types GTK and macOS programs
    // look for, and the one Windows registers CF_RTF under (GH #2264). The
    // same ones Worksheet offers whole cells' RTF under.
    addCustom(wxDataFormat(wxS("application/rtf")), rtf);
    addCustom(wxDataFormat(wxS("text/rtf")), rtf);
    addCustom(wxDataFormat(wxS("Rich Text Format")), rtf);
    // The \0 works around wxWidgets sometimes losing the end of the string,
    // as in Worksheet::CopyMathML().
    data->Add(new wxHTMLDataObject(html + wxS('\0')));
    return data;
  };
  if (!s.IsEmpty() && (wxTheClipboard->Open())) {
    if (!wxTheClipboard->SetData(dataObject())) {
      wxLogMessage(_("Cannot put the copied text on the clipboard (1st try)"));
      wxMicroSleep(500000);
      if (!wxTheClipboard->SetData(dataObject())) {
        wxLogMessage(
                     _("Cannot put the copied text on the clipboard (2nd try)"));
        wxMicroSleep(500000);
        if (!wxTheClipboard->SetData(dataObject()))
          wxLogMessage(_("Cannot put the copied text on the clipboard"));
      }
    }
    wxTheClipboard->Close();
    return true;
  } else
    return false;
}

bool EditorCell::CutToClipboard() {
  if (!SelectionActive())
    return false;

  SaveValue();
  m_containsChanges = true;
  if (!CopyToClipboard())
    return false;

  auto start = SelectionLeft();
  auto end = SelectionRight();
  CursorPosition(start);

  // We cannot use SetValue() here, since SetValue() tends to move the cursor.
  m_text = m_text.Left(start) + m_text.Mid(end);
  StyleText();

  ClearSelection();
  m_paren1 = m_paren2 = -1;
  m_width.Invalidate();
  m_height.Invalidate();
  m_center.Invalidate();

  return true;
}

void EditorCell::InsertText(wxString text) {
  SaveValue();
  m_containsChanges = true;

  text = NormalizeLineEndings(text);

  ReplaceSelection(GetSelectionString(), text);

  if (GetType() == MC_TYPE_INPUT)
    FindMatchingParens();

  m_text.Replace(wxS("\u2028"), "\n");
  m_text.Replace(wxS("\u2029"), "\n");

  //  m_width.Invalidate();
  m_height.Invalidate();
  m_center.Invalidate();
  //  InvalidateMaxDrop();
  StyleText();
}

void EditorCell::PasteFromClipboard(const bool primary) {
  wxTheClipboard->UsePrimarySelection(primary);
  wxASSERT_MSG(
               wxTheClipboard->IsOpened(),
               _("Bug: The clipboard isn't open on pasting into an editor cell"));
  bool pasted = false;
  if (CanFormat() && wxTheClipboard->IsSupported(FormattedTextDataFormat())) {
    wxCustomDataObject data(FormattedTextDataFormat());
    if (wxTheClipboard->GetData(data) && (data.GetSize() > 0))
      pasted = InsertXML(wxString::FromUTF8(static_cast<const char *>(data.GetData()),
                                            data.GetSize()));
    if (pasted) {
      m_containsChanges = true;
      StyleText();
    }
  }
  wxString text;
  const bool hasText = wxTheClipboard->IsSupported(wxDF_TEXT) ||
    wxTheClipboard->IsSupported(wxDF_UNICODETEXT);
  if (!pasted && hasText) {
    wxTextDataObject obj;
    wxTheClipboard->GetData(obj);
    text = obj.GetText();
  }
  // Formatted text from other programs (GH #2475). Not from the primary
  // selection: that is offered while the user is still selecting, and asking
  // for a second format there means a second round trip to the other program.
  if (!pasted && !primary && CanFormat() && wxTheClipboard->IsSupported(wxDF_HTML)) {
    wxHTMLDataObject html;
    if (wxTheClipboard->GetData(html))
      pasted = InsertHTML(html.GetHTML(), text);
    if (pasted) {
      m_containsChanges = true;
      StyleText();
    }
  }
  if (!pasted && hasText) {
    // Normalize external line endings to the hard break '\n': Windows uses
    // "\r\n" and classic macOS a lone '\r'. Internally '\r' is wxMaxima's *soft*
    // word-wrap break, so pasted text must not smuggle one in (it would freeze a
    // line break into the content). Done here, on the incoming clipboard string
    // only, so existing soft breaks already in m_text are untouched.
    text.Replace(wxS("\r\n"), wxS("\n"));
    text.Replace(wxS("\r"), wxS("\n"));
    // MathML pasted into code is never meant as XML: it is a formula from a
    // browser or an equation editor, and Maxima code is what is wanted
    // (GH #760). If it can't be converted unambiguously the XML is pasted as
    // it is, which at least shows what came in.
    if (IsCodeType(m_type) && wxm::LooksLikeMathML(text)) {
      const auto converted = wxm::MathMLToMaxima(text);
      if (converted.Ok())
        text = converted.maxima;
      else
        wxLogMessage(_("Pasted MathML can't be converted to Maxima: %s"),
                     converted.error);
    }
    InsertText(std::move(text));
    m_containsChanges = true;
    StyleText();
  }
  if (primary)
    wxTheClipboard->UsePrimarySelection(false);
}

std::vector<wxCoord> EditorCell::RightToLeftLineOffsets() {
  std::vector<wxCoord> offsets;
  if (!m_configuration->RightToLeftDocument())
    return offsets;

  // Prose follows the document's direction; code does not. "مقدار : 5;" is
  // still Maxima syntax and reads left to right even though the variable's own
  // name is Farsi -- the same reason an equation is never mirrored. So an input
  // or prompt cell keeps its left margin in a right-to-left document, and only
  // text, title and section cells move.
  if (IsCodeType(m_type))
    return offsets;

  // Measure every line, then shift each one right by whatever is left over of
  // the width available to it: the result is prose set flush right with a
  // ragged left margin, which is what a right-to-left script wants.
  //
  // The reference is Configuration::GetLineWidth() -- the viewport less
  // everything that sits left of a text cell's text and less the right-hand
  // margin, i.e. exactly the width this cell's lines were wrapped into, and
  // exactly the width available from the point Draw() starts at. Aligning to
  // the widest line *within the cell* instead would be wrong: a single-line
  // paragraph is its own widest line and so would never move at all.
  wxDC *const dc = m_configuration->GetRecalcDC();
  SetFont(dc);
  const wxCoord available = m_configuration->GetLineWidth();

  std::vector<wxCoord> lineWidths;
  wxCoord lineWidth = 0;
  for (const auto &textSnippet : m_styledText) {
    if ((textSnippet.GetText() == wxS("\n")) ||
        (textSnippet.GetText() == wxS("\r"))) {
      lineWidths.push_back(lineWidth);
      lineWidth = textSnippet.GetIndentPixels();
    } else if (textSnippet.SizeKnown())
      lineWidth += textSnippet.GetWidth();
    else {
      wxCoord width, height;
      m_configuration->TextExtent(dc, textSnippet.GetText(), &width, &height);
      lineWidth += width;
    }
  }
  lineWidths.push_back(lineWidth);

  // A line that is wider than the space available (an unbreakable word, say)
  // stays where it is rather than being pushed off to the left.
  offsets.reserve(lineWidths.size());
  for (const wxCoord width : lineWidths)
    offsets.push_back(std::max(available - width, 0));
  return offsets;
}

wxCoord EditorCell::RightToLeftLineOffset(size_t line) {
  const std::vector<wxCoord> offsets = RightToLeftLineOffsets();
  if (line < offsets.size())
    return offsets.at(line);
  return 0;
}

bool EditorCell::IsStrongRightToLeft(wxUniChar c) {
  const auto u = static_cast<wxUint32>(c);
  return
    // Hebrew, and the alphabetic presentation forms that follow it
    ((u >= 0x0590) && (u <= 0x05FF)) || ((u >= 0xFB1D) && (u <= 0xFB4F)) ||
    // Arabic, including the Farsi and Urdu letters, plus its supplements
    ((u >= 0x0600) && (u <= 0x06FF)) || ((u >= 0x0750) && (u <= 0x077F)) ||
    ((u >= 0x08A0) && (u <= 0x08FF)) ||
    // Arabic presentation forms A and B
    ((u >= 0xFB50) && (u <= 0xFDFF)) || ((u >= 0xFE70) && (u <= 0xFEFF)) ||
    // Syriac, Thaana, N'Ko, Samaritan, Mandaic
    ((u >= 0x0700) && (u <= 0x074F)) || ((u >= 0x0780) && (u <= 0x07BF)) ||
    ((u >= 0x07C0) && (u <= 0x07FF)) || ((u >= 0x0800) && (u <= 0x083F)) ||
    ((u >= 0x0840) && (u <= 0x085F));
}

bool EditorCell::IsStrongLeftToRight(wxUniChar c) {
  // Everything a Latin, Greek or Cyrillic script writes with, which is as much
  // as this needs to tell apart from the right-to-left blocks above. Digits are
  // deliberately not here: they take their direction from their surroundings.
  return wxIsalpha(c) && !IsStrongRightToLeft(c);
}

bool EditorCell::LineIsRightToLeft(size_t line) {
  const size_t start = XYToPosition(0, line);
  // Only this display line: a wrapped paragraph's other lines are drawn,
  // and therefore aligned, on their own.
  const size_t end = start + LineLength(line);
  for (size_t pos = start; pos < end; pos++) {
    const wxUniChar c = m_text.at(pos);
    if (IsStrongRightToLeft(c))
      return true;
    if (IsStrongLeftToRight(c))
      return false;
  }
  // Nothing strong either way: follow the document.
  return m_configuration->RightToLeftDocument();
}

size_t EditorCell::LineLength(size_t line) {
  // A display line ends at a hard newline or at the soft (word-wrap) break
  // that starts the next display line, the same boundaries XYToPosition()
  // uses. Stopping only at the newline (as this once did) made a wrapped
  // paragraph's every display line reach to the paragraph's end, so a click
  // on one display line could pick a caret position on another (GH #2477).
  const size_t start = XYToPosition(0, line);
  size_t length = 0;
  while ((start + length < m_text.Length()) &&
         (m_text.at(start + length) != wxS('\n')) &&
         !((length > 0) && IsSoftBreakBefore(start + length)))
    length++;
  return length;
}

bool EditorCell::LineIsMixedDirection(size_t line) {
  const size_t start = XYToPosition(0, line);
  bool sawRightToLeft = false;
  bool sawLeftToRight = false;
  // Only this display line: a wrapped paragraph's other lines are drawn,
  // and therefore aligned, on their own.
  const size_t end = start + LineLength(line);
  for (size_t pos = start; pos < end; pos++) {
    const wxUniChar c = m_text.at(pos);
    sawRightToLeft = sawRightToLeft || IsStrongRightToLeft(c);
    sawLeftToRight = sawLeftToRight || IsStrongLeftToRight(c);
  }
  return sawRightToLeft && sawLeftToRight;
}

bool EditorCell::GetLineBidiRuns(size_t line, std::vector<BidiRun> *runs) {
  if (!Bidi::IsAvailable())
    return false;

  const size_t lineStart = XYToPosition(0, line);
  const size_t lineLen = LineLength(line);
  if (lineLen == 0)
    return false;

  const wxString lineText = m_text.SubString(lineStart, lineStart + lineLen - 1);
  *runs = Bidi::GetRuns(lineText, m_configuration->RightToLeftDocument());
  // Bidi::GetRuns() only ever sees this one line's text, so its runs are
  // relative to it; shift them to absolute m_text positions so every caller
  // here can compare them against the positions it already works with.
  for (auto &r : *runs) {
    r.logicalStart += lineStart;
    r.logicalEnd += lineStart;
  }
  return true;
}

bool EditorCell::MixedDirectionOffset(size_t line, size_t position, wxCoord *offset) {
  std::vector<BidiRun> runs;
  if (!GetLineBidiRuns(line, &runs))
    return false;

  const BidiRun *run = nullptr;
  for (const auto &r : runs)
    if ((position >= r.logicalStart) && (position <= r.logicalEnd)) {
      run = &r;
      break;
    }
  if (!run)
    return false;

  // A wrapped continuation line starts indented (see Draw()/GetLineWidth());
  // the run composition below measures from where the *text* starts, so the
  // indent has to be added back on top to land in the same coordinate space
  // as GetLineWidth() and PositionToPoint()'s other callers.
  wxCoord x = GetLineWidth(line, 0);

  // Runs that come before this one on screen, in full: they sit to this
  // run's left regardless of their own direction.
  for (const auto &r : runs) {
    if (&r == run)
      break;
    x += MeasureTextWidth(x, m_text.SubString(r.logicalStart, r.logicalEnd - 1),
                          r.logicalStart) +
      DigitGapsWidthIn(r.logicalStart, r.logicalEnd);
  }

  // Within the run itself: a left-to-right run measures normally, from its
  // own start; a right-to-left one is drawn back to front, so a position's
  // distance from the run's *left* edge is the width of what comes *after*
  // it in logical order - the same reasoning SelectionLineSpan() uses for a
  // wholly-right-to-left line, just local to this one run instead of the
  // whole line.
  if (run->rightToLeft) {
    if (position < run->logicalEnd)
      x += MeasureTextWidth(x, m_text.SubString(position, run->logicalEnd - 1),
                            position) +
        DigitGapsWidthIn(position, run->logicalEnd);
  } else {
    if (position > run->logicalStart)
      x += MeasureTextWidth(x, m_text.SubString(run->logicalStart, position - 1),
                            run->logicalStart) +
        DigitGapsWidthIn(run->logicalStart, position);
  }
  *offset = x;
  return true;
}

wxCoord EditorCell::GetLineWidth(size_t line, size_t pos) {
  // Find the text snippet the line we search for begins with for determining
  // the indentation needed.
  size_t currentLine = 1;
  wxCoord indentPixels = 0;
  SetFont(m_configuration->GetRecalcDC());

  // Determine how many pixels the line is indented.
  for (const auto &textSnippet : m_styledText) {
    if (currentLine > line)
      break;
    if ((textSnippet.GetText() == '\n') || (textSnippet.GetText() == '\r')) {
      indentPixels = textSnippet.GetIndentPixels();
      currentLine++;
    }
  }

  // If the caller wants to know the position of the first character we can
  // already return a number
  if (pos == 0) {
    return indentPixels;
  }

  // TODO: Are we sure that this for loop does generate a result the last one
  // didn't calculate?
  size_t lin = 0;
  std::vector<StyledText>::const_iterator textSnippet;
  for (textSnippet = m_styledText.begin();
       (textSnippet < m_styledText.end()) && (lin < line); ++textSnippet) {
    wxString text = textSnippet->GetText();
    if ((text.Right(1) == '\n') || (text.Right(1) == '\r'))
      lin++;
  }

  // Handle the case that the caller wants to know a position beyond the
  // end of the text
  if (lin < line)
    return 0;

  // Step through the text snippets before the cursor in the current line
  // and add up their lengths
  wxCoord lineWidth = indentPixels;
  wxString snippet;
  for (; textSnippet < m_styledText.end(); ++textSnippet) {
    snippet = textSnippet->GetText();
    if(snippet.Length() <= pos)
      {
        pos -= snippet.Length();
        // A tab is always its own isolated, single-character snippet (see
        // MaximaTokenizer), so this is the "fully consumed" case for it; its
        // width is position-dependent, hence NextTabStop() rather than a
        // GetTextSize() lookup.
        lineWidth = (snippet == wxS("\t"))
          ? NextTabStop(lineWidth)
          : lineWidth + SnippetWidth(*textSnippet);
      }
    else
      {
        // pos < snippet.Length() here; for a lone-tab snippet (length 1) the
        // only way to land here is pos == 0, where Left(0) is already
        // correctly "" / width 0, so no tab special-case is needed.
        lineWidth += SnippetWidth(*textSnippet, pos);
        break;
      }
  }

  return std::max(lineWidth, (wxCoord)m_configuration->GetCursorWidth());
}

bool EditorCell::History::AddState(const EditorCell::History::HistoryEntry& entry, Action action)
{
  if((m_lastAction == action) && (action != any))
    return false;
  m_lastAction = action;

  // After an undo m_historyPosition is the state we are at; otherwise it is
  // the end of the history.
  if(m_historyPosition >= m_history.size())
    {
      if(!m_history.empty() && m_history.back().SameContent(entry))
        return false;
    }
  else
    {
      if(m_history.at(m_historyPosition).SameContent(entry))
        return false;
      // If we add a history item and not are at the end of history then we want to
      // erase the "now future" history first. Or find out where in the history we are.

      for(ptrdiff_t i = static_cast<ptrdiff_t>(m_history.size()) - 1;
          i >= static_cast<ptrdiff_t>(m_historyPosition); --i)
        {
          if(m_history.at(static_cast<size_t>(i)).SameContent(entry))
            {
              m_historyPosition = static_cast<size_t>(i);
              return false;
            }
        }
      // The state we are at is the one the new one was made from: it stays.
      while(m_historyPosition + 1 < m_history.size())
        m_history.pop_back();
    }

  m_history.push_back(entry);
  m_historyPosition = m_history.size();

  return true;
}
bool EditorCell::History::AddState(const wxString &text, long long selStart, long long selEnd,
                                   Action action, TextFormat::Formats formats)
{
  return AddState(EditorCell::History::HistoryEntry(text, selStart, selEnd, std::move(formats)),
                  action);
}

bool EditorCell::History::Undo()
{
  if(CanUndo())
    {
      m_historyPosition--;
      return true;
    }
  else
    return false;
}
bool EditorCell::History::Redo()
{
  if(CanRedo())
    {
      m_historyPosition++;
      return true;
    }
  return false;
}
bool EditorCell::History::CanUndo() const {return m_historyPosition > 0;}
bool EditorCell::History::CanUndoTo(const HistoryEntry &current) const {
  // Edited since the last undo: The state we were at can be gone back to.
  if ((m_historyPosition < m_history.size()) &&
      !m_history[m_historyPosition].SameContent(current))
    return true;
  const size_t end = std::min(m_historyPosition, m_history.size());
  for (size_t i = 0; i < end; ++i)
    if (!m_history[i].SameContent(current))
      return true;
  return false;
}

bool EditorCell::CanRedo() const {
  return m_history.CanRedo() &&
    m_history.GetState().SameContent(History::HistoryEntry(GetValue(), 0, 0, GetFormats()));
}

bool EditorCell::CanUndo() const {
  return m_history.CanUndoTo(History::HistoryEntry(GetValue(), 0, 0, GetFormats()));
}
bool EditorCell::History::CanRedo() const {return m_historyPosition + 1 < m_history.size();}
EditorCell::History::HistoryEntry EditorCell::History::GetState() const {
  // After AddState() m_historyPosition == m_history.size() (one past the last
  // entry), and on a fresh cell the history is empty. Never index past the end:
  // a caller that asks for the state with nothing to restore gets the most
  // recent entry (or a default-constructed one) instead of an out-of-range throw.
  if(m_history.empty())
    return HistoryEntry();
  size_t idx = m_historyPosition;
  if(idx >= m_history.size())
    idx = m_history.size() - 1;
  return m_history.at(idx);}
void EditorCell::History::ClearUndoBuffer() {
  m_history.clear();
  m_historyPosition = 0;}

void EditorCell::SetState(const EditorCell::History::HistoryEntry &state) {
  m_text = state.GetText();
  // The formats saved with the text are the ones that belong to it - no
  // need to work them out from the text we had before.
  if (m_formatState || !state.GetFormats().empty()) {
    FormatState &formatState = GetFormatState();
    formatState.formats = state.GetFormats();
    formatState.formatsText = m_text;
    formatState.hasPending = false;
  }
  StyleText();
  m_paren1 = m_paren2 = -1;
  m_isDirty = true;
  m_width.Invalidate();
  m_height.Invalidate();
  m_center.Invalidate();
  SetSelection(state.SelectionStart(), state.SelectionEnd());
}

bool EditorCell::IsActive() const {
  return this == m_documentCellPointers->GetActiveCell();
}

void EditorCell::Undo() {
  // Save the value before issuing the first undo so we can undo that undo, if
  // we want - and likewise if the text was edited after an undo.
  if(!CanRedo())
      SaveValue();

  // Now actually undo the last change.
  m_history.Undo();

  if(m_history.GetState().SameContent(History::HistoryEntry(GetValue(), 0, 0, GetFormats())))
    m_history.Undo();

  // We cannot use SetValue() here, since SetValue() tends to move the cursor.
  SetState(m_history.GetState());
}

void EditorCell::Redo() {
  // Nothing to redo (e.g. right after typing, or on a fresh cell): don't touch
  // the state. Without this guard the old code still called GetState(), which
  // indexed one past the end of the history vector.
  // After an edit there is nothing to redo, either: that would lose the edit.
  if(!CanRedo())
    return;
  m_history.Redo();
  // We cannot use SetValue() here, since SetValue() tends to move the cursor.
  SetState(m_history.GetState());
}

void EditorCell::SaveValue(History::Action action) {
  m_history.AddState(GetValue(), SelectionStart(), SelectionEnd(), action, GetFormats());
}

bool EditorCell::BreakAfterOperator(const wxString &token,
                                    const wxString &prevToken,
                                    const wxString &nextToken) {
  // '*' is shown as U+00B7 and '-' as U+2212 when "change asterisk" is on, so
  // match both the raw and the display forms.
  auto isStar = [](const wxString &t) {
    return (t == wxS("*")) || (t == wxS("·"));
  };
  if (isStar(token)) {
    // Never split the "**" power operator (two adjacent '*' tokens): not
    // between the stars, and not right after the second one.
    if (isStar(prevToken) || isStar(nextToken))
      return false;
    return true;
  }
  return (token == wxS("+")) || (token == wxS("-")) || (token == wxS("−")) ||
         (token == wxS("/")) || (token == wxS("(")) || (token == wxS(")")) ||
         (token == wxS(";")) || (token == wxS("$"));
}

void EditorCell::HandleSoftLineBreaks_Code(SoftBreakCandidate &candidate,
                                           wxCoord &lineWidth,
                                           wxCoord tokenWidth,
                                           wxCoord &indentationPixels) const {
  // If we don't want to autowrap code we don't do nothing here.
  if (!m_configuration->GetAutoWrapCode())
    return;

  // A folded cell shows only a one-line preview; wrapping it would place a
  // soft break in text the user cannot currently see.
  if (FirstLineOnlyEditor())
    return;

  SetFont(m_configuration->GetRecalcDC());

  //  Does the line extend too much to the right to fit on the screen /
  //  to be easy to read?
  const wxCoord width = tokenWidth;
  lineWidth += width;

  if ((lineWidth + indentationPixels < m_configuration->GetLineWidth()) ||
      !candidate.valid)
    return;

  wxCoord charWidth = GetTextSize(" ").GetWidth();
  wxCoord newIndent =
    charWidth * static_cast<wxCoord>(GetIndentDepth(m_text, candidate.textPos));
  // Progress guarantee: every continuation line keeps at least half the
  // worksheet width for content. Unclamped, a deeply nested line's
  // continuation indentation could reach or exceed the line width, making the
  // wrapped line as wide as the unwrapped one - the "wrapping made the line
  // longer" failure that got this feature disabled.
  indentationPixels =
    wxMin(newIndent, static_cast<wxCoord>(m_configuration->GetLineWidth()) / 2);
  // The wrap condition above counted this token in lineWidth; the token now
  // starts the continuation line, so reset lineWidth to just its width (adding
  // indentationPixels here as well would double-count and wrap too early).
  lineWidth = width;

  // Record the break OUTSIDE the content. The side-table offset is the start of
  // the continuation line; StyleText appends breaks left to right, keeping
  // m_softBreaks ascending for IsSoftBreakBefore()'s binary search.
  m_softBreaks.push_back(candidate.textPos);
  if (candidate.insert) {
    // Operator break: a zero-width "\r" marker goes right after the operator.
    if (candidate.snippetIdx <= m_styledText.size())
      m_styledText.insert(m_styledText.begin() + candidate.snippetIdx,
                          StyledText(wxS("\r"), GetTextStyle(), indentationPixels));
  } else {
    // Space break: the space's render snippet becomes the "\r" marker in place,
    // standing in for the consumed space one-for-one so m_text and m_styledText
    // stay in per-line lockstep.
    if ((candidate.snippetIdx < m_styledText.size()) &&
        (m_styledText[candidate.snippetIdx].GetText() == wxS(" "))) {
      m_styledText[candidate.snippetIdx].SetText(wxS("\r"));
      m_styledText[candidate.snippetIdx].SetIndentation(indentationPixels);
    }
  }
  candidate.valid = false;
}

void EditorCell::StyleTextCode() const {
  // We have to style code
  SoftBreakCandidate candidate;
  // If a space is part of the initial spaces that do the indentation of a cell
  // it is not eligible for soft line breaks: It would add a soft line break
  // that causes the same indentation to be introduced in the new line again and
  // therefore would not help at all.
  wxCoord indentationPixels = 0;
  wxString textToStyle = m_text;
  SetFont(m_configuration->GetRecalcDC());
  wxString suppressedLinesInfo;

  // Handle folding of EditorCells
  if (FirstLineOnlyEditor()) {
    long long newlinepos = textToStyle.Find(wxS("\n"));
    if (newlinepos != wxNOT_FOUND) {
      size_t lines = textToStyle.Freq(wxS('\n'));
      textToStyle = textToStyle.Left(static_cast<size_t>(newlinepos));
      if (lines > 1)
        suppressedLinesInfo =
          wxString::Format(_(" ... + %li hidden lines"), static_cast<long>(lines));
      else
        suppressedLinesInfo = _(" ... + 1 hidden line");
    }
  }

  // Split the line into commands, numbers etc.
  m_tokens = MaximaTokenizer(textToStyle, m_configuration).PopTokens();

  // Where numbers get the gaps between their digit groups (GH #192)
  std::vector<std::vector<size_t>> digitGaps;
  if (m_configuration->DigitGrouping()) {
    std::vector<std::pair<wxString, bool>> tokens;
    tokens.reserve(m_tokens.size());
    for (const auto &token : m_tokens)
      tokens.emplace_back(token.GetText(),
                          token.GetTextStyle() == TS_CODE_NUMBER);
    digitGaps = wxm::DigitGroupGapsInTokens(
      tokens, static_cast<size_t>(m_configuration->DigitGroupingMinDigits()),
      static_cast<size_t>(wxm::LocaleDigitGroupSize()));
  }

  // Now handle the text pieces one by one
  size_t pos = 0;
  wxCoord lineWidth = 0;

  for (size_t ti = 0; ti < m_tokens.size(); ++ti) {
    auto const &token = m_tokens[ti];
    const size_t tokenStart = pos;
    pos += token.GetText().Length();
    auto &tokenString = token.GetText();
    if (tokenString.IsEmpty())
      continue;
    wxChar Ch = tokenString.at(0);

    // Handle Spaces
    if (Ch == wxS(' ')) {
      // All spaces except the last one (that could cause a line break)
      // share the same token
      if (tokenString.Length() > 1)
        m_styledText.emplace_back(tokenString.Right(tokenString.Length() - 1), GetTextStyle());

      // Now we push the last space to the list of tokens and remember this
      // space as the space that potentially serves as the next point to
      // introduce a soft line break. pos was already advanced past this
      // token, so its last character sits at pos - 1.
      m_styledText.emplace_back(wxS(" "), GetTextStyle());
      // This space is the next candidate spot for a soft break. Only a plain
      // space qualifies: the tokenizer renders non-breakable spaces as ' ' too,
      // and breaking there would misrepresent where the content wraps. pos was
      // already advanced past the token, so the space sits at pos - 1 and the
      // continuation line would begin at pos.
      candidate = SoftBreakCandidate{
        m_styledText.size() - 1, pos, false,
        (pos >= 1) && (pos - 1 < m_text.Length()) && (m_text[pos - 1] == wxS(' '))};
      // The spaces belong to the current display line, too.
      lineWidth += GetTextSize(tokenString).GetWidth();
      continue;
    }

    // Handle a Tab: the tokenizer always hands it to us as its own isolated,
    // single-character token (never merged with surrounding spaces), so it
    // can be pushed straight through. Its width depends on where it starts on
    // the line, so unlike every other token it is never measured via
    // GetTextSize()/cached via SetWidth() -- Draw()/Recalculate()/
    // GetLineWidth() all expand it to the next tab stop at the point they use
    // it instead. Deliberately not registered as a soft-break candidate the
    // way a space is: wrapping exactly at a tab is out of scope here, a line
    // can still wrap at the next space after one as today.
    if (Ch == wxS('\t')) {
      m_styledText.emplace_back(tokenString, GetTextStyle());
      lineWidth = NextTabStop(lineWidth);
      continue;
    }

    // Most of the other item types can contain Newlines - that we want as
    // separate tokens
    wxString txt = tokenString;
    wxString line;
    bool containedNewline = false;
    for (wxString::const_iterator it2 = txt.begin(); it2 < txt.end(); ++it2) {
      if (*it2 != '\n')
        line += wxString(*it2);
      else {
        containedNewline = true;
        if (line != wxEmptyString)
          PushCodeLine(token.GetTextStyle(), line);
        m_styledText.emplace_back(token.GetTextStyle(), "\n");
        // A hard newline starts a fresh display line: the width accumulated
        // for the previous line and its wrap bookkeeping no longer apply -
        // in particular a space on the previous line must never receive
        // this line's soft break.
        lineWidth = 0;
        indentationPixels = 0;
        candidate.valid = false;
        line.Clear();
      }
    }
    wxCoord lineRemnantWidth = 0;
    if (line != wxEmptyString) {
      lineRemnantWidth = PushCodeLine(token.GetTextStyle(), line);
      // A number never contains a newline, so this snippet is all of it.
      if ((ti < digitGaps.size()) && !digitGaps[ti].empty() && !containedNewline) {
        for (const auto gap : digitGaps[ti])
          m_digitGapPositions.push_back(tokenStart + gap);
        m_styledText.back().SetDigitGaps(std::move(digitGaps[ti]));
        // The gaps widen the number.
        lineRemnantWidth = SnippetWidth(m_styledText.back());
      }
    }
    if (containedNewline) {
      // Only the remnant after the last hard newline counts towards the
      // current display line; there is no soft-break candidate in it yet.
      if (line != wxEmptyString)
        lineWidth += GetTextSize(line).GetWidth();
    } else {
      HandleSoftLineBreaks_Code(candidate, lineWidth, lineRemnantWidth,
                                indentationPixels);
      // Having weighed this token (and possibly broken before it), a breakable
      // operator now becomes the candidate spot for the following tokens: a
      // zero-width break inserted just after the operator's render snippet.
      if (token.GetTextStyle() == TS_CODE_OPERATOR) {
        const wxString prevText =
          (ti > 0) ? m_tokens[ti - 1].GetText() : wxString();
        const wxString nextText =
          (ti + 1 < m_tokens.size()) ? m_tokens[ti + 1].GetText() : wxString();
        if (BreakAfterOperator(tokenString, prevText, nextText))
          candidate = SoftBreakCandidate{m_styledText.size(), pos, true, true};
      }
    }
    if ((token.GetTextStyle() == TS_CODE_VARIABLE) ||
        (token.GetTextStyle() == TS_CODE_FUNCTION)) {
      m_wordList.push_back(token);
      continue;
    }
  }
  std::ranges::sort(m_wordList);
  if(!suppressedLinesInfo.IsEmpty())
    m_styledText.emplace_back(TS_CODE_COMMENT, suppressedLinesInfo);
}

wxCoord EditorCell::PushCodeLine(TextStyle style, const wxString &line) const {
  // Only a comment can hold a link: anywhere else in code "http://..." is
  // Maxima syntax (a string, or a division by a symbol) that a click must not
  // open.
  std::vector<wxm::UrlSpan> links;
  if (style == TS_CODE_COMMENT) {
    // The comment's own "/*" and "*/" consist of characters a link may
    // contain, so "/* https://a.org*/" would otherwise link to
    // "https://a.org*/". Blanking them out (keeping every other character
    // where it is) ends a link there, and the usual trimming of a trailing
    // "." or ")" still happens in front of them.
    wxString body = line;
    body.Replace(wxS("/*"), wxS("  "));
    body.Replace(wxS("*/"), wxS("  "));
    links = wxm::FindUrls(body);
  }
  if (links.empty()) {
    m_styledText.emplace_back(style, line);
    return SnippetWidth(m_styledText.back());
  }

  m_containsLinks = true;
  wxCoord width = 0;
  auto push = [&](const wxString &piece, bool isLink) {
    m_styledText.emplace_back(style, piece);
    if (isLink)
      m_styledText.back().SetLink();
    width += SnippetWidth(m_styledText.back());
  };
  size_t copied = 0;
  for (const auto &link : links) {
    if (link.start > copied)
      push(line.Mid(copied, link.start - copied), false);
    push(line.Mid(link.start, link.length), true);
    copied = link.start + link.length;
  }
  if (copied < line.Length())
    push(line.Mid(copied), false);
  return width;
}

void EditorCell::PushTextLine(const wxString &line, const wxString &indentChar,
                              std::size_t startPos) const {
  if (line.Find(wxS('\t')) == wxNOT_FOUND) {
    PushTextRun(line, indentChar, startPos);
    return;
  }

  bool pushedAny = false;
  wxString run;
  std::size_t runStart = startPos;
  std::size_t pos = startPos;
  for (const auto ch : line) {
    if (ch == wxS('\t')) {
      PushTextRun(run, pushedAny ? wxString() : indentChar, runStart);
      pushedAny = true;
      run.clear();
      m_styledText.emplace_back(wxS("\t"), GetTextStyle());
      runStart = pos + 1;
    } else
      run += ch;
    ++pos;
  }
  PushTextRun(run, pushedAny ? wxString() : indentChar, runStart);
}

void EditorCell::PushTextRun(const wxString &run, const wxString &indentChar,
                             std::size_t startPos) const {
  const std::vector<wxm::UrlSpan> links = wxm::FindUrls(run);
  if (links.empty()) {
    PushFormattedPiece(run, indentChar, startPos, false);
    return;
  }

  m_containsLinks = true;
  // The text in front of the first link is pushed even if it is empty: it is
  // the snippet that carries the line's indentation marker.
  size_t copied = 0;
  bool first = true;
  for (const auto &link : links) {
    if (first || link.start > copied)
      PushFormattedPiece(run.Mid(copied, link.start - copied),
                         first ? indentChar : wxString(), startPos + copied, false);
    first = false;
    PushFormattedPiece(run.Mid(link.start, link.length), wxString(),
                       startPos + link.start, true);
    copied = link.start + link.length;
  }
  if (copied < run.Length())
    PushFormattedPiece(run.Mid(copied), wxString(), startPos + copied, false);
}

void EditorCell::PushFormattedPiece(const wxString &piece, const wxString &indentChar,
                                    std::size_t startPos, bool isLink) const {
  const TextFormat::Formats &formats =
    m_formatState ? m_formatState->formats : TextFormat::Formats();
  // A link stays one snippet whatever its formatting, since GetLinkAt()
  // returns a snippet's text as the address: it is drawn with the format its
  // first character has.
  std::size_t splitFrom = std::min<std::size_t>(1, piece.Length());
  if (isLink || formats.empty() || (startPos >= formats.size()))
    splitFrom = piece.Length();

  std::size_t snippetStart = 0;
  for (std::size_t i = splitFrom; i <= piece.Length(); ++i) {
    if ((i < piece.Length()) &&
        (TextFormat::At(formats, startPos + i) == TextFormat::At(formats, startPos + i - 1)))
      continue;
    m_styledText.emplace_back(piece.Mid(snippetStart, i - snippetStart),
                                      GetTextStyle(), 0,
                                      (snippetStart == 0) ? indentChar : wxString());
    m_styledText.back().SetFormat(TextFormat::At(formats, startPos + snippetStart));
    if (isLink)
      m_styledText.back().SetLink();
    snippetStart = i;
  }
}

void EditorCell::StyleTextTexts() const {
  // The formats have to describe the very text the snippets are cut from.
  SyncFormats();
  const bool formatted = m_formatState && !m_formatState->formats.empty();

  // Remove all bullets of item lists as we will introduce them again in the
  // next step, as well.
  m_text.Replace(wxS("\u2022"), wxS("*"));

  // Insert new soft line breaks where we hit the right border of the worksheet,
  // if this has been requested in the config dialogue
  if (m_configuration->GetAutoWrap()) {
    SetFont(m_configuration->GetRecalcDC());
    wxString line;
    size_t lastSpacePos = 0;
    wxString::iterator lastSpaceIt = m_text.end();
    size_t lastLineStart = 0;
    // Where in m_text the line that is pushed next starts
    size_t lineStartPos = 0;
    wxCoord width;

    // Is this a new line - or the remainder of the line after a soft break?
    bool newLine = true;
    std::vector<wxString> prefixes;
    std::vector<wxCoord> indentPixels;
    wxString indentChar;

    size_t i = 0;
    wxCoord indent;
    wxString::iterator it = m_text.begin();
    while (it < m_text.end()) {
      // Extract a line inserting a soft linebreak if necessary
      while (it < m_text.end()) {
        wxString::iterator nextChar(it);
        ++nextChar;
        // Handle hard linebreaks or indent a soft linebreak if necessary
        if ((*it == '\n') || (nextChar >= m_text.end())) {
          // Can we introduce a soft line break?
          // One of the next questions will be: Do we need to?
          if (lastSpaceIt != m_text.end() && lastSpacePos > 0) {
            // How far has the current line to be indented?
            if ((!indentPixels.empty()) && (!newLine))
              indent = indentPixels.back();
            else
              indent = 0;

            // How long is the current line already?
            width = MeasureTextWidth(0, m_text.SubString(lastLineStart, i), lastLineStart);
            // Do we need to introduce a soft line break?
            if (width + indent >= m_configuration->GetLineWidth()) {
              // We need a line break in front of the last space
              *lastSpaceIt = wxS('\r');
              lineStartPos = lastLineStart;
              line = m_text.SubString(lastLineStart, lastSpacePos - 1);
              i = lastSpacePos;
              it = lastSpaceIt;
              lastLineStart = i + 1;
              lastSpacePos = 0;
              lastSpaceIt = m_text.end();
              // In this case we have to skip the it++ at the end of the loop
              // as we want to re-process the character at the new position.
              goto lineProcessed;
            }
          }
          lineStartPos = lastLineStart;
          if ((*it == '\n') || (*it == '\r')) {
            if (i > lastLineStart)
              line = m_text.SubString(lastLineStart, i - 1);
            else
              line.Clear();
          } else
            line = m_text.SubString(lastLineStart, i);

          lastLineStart = i + 1;
          lastSpacePos = 0;
          lastSpaceIt = m_text.end();
          break;
        } else {
          // We cannot introduce soft linebreaks since there were no spaces we
          // could break at.
          //
          // TODO: If we handled spaces before we handled soft line breaks this
          // branch would be unnecessary, right?

          // Spaces, newlines and reaching the end of the text all trigger
          // auto-wrapping
          if ((*it == ' ') || (nextChar >= m_text.end())) {
            // Determine the current line's length
            width = MeasureTextWidth(0, m_text.SubString(lastLineStart, i), lastLineStart);
            // Determine the current indentation
            if ((!indentPixels.empty()) && (!newLine))
              indent = indentPixels.back();
            else
              indent = 0;

            // Does the line extend too much to the right to fit on the screen /
            // to be easy to read?
            if (width + indent >= m_configuration->GetLineWidth()) {
              // We need a line break. Does the current line contain a space we
              // can break the line at?
              if (lastSpaceIt != m_text.end() && lastSpacePos > 0) {
                // Introduce a soft line break
                *lastSpaceIt = wxS('\r');
                lineStartPos = lastLineStart;
                line = m_text.SubString(lastLineStart, lastSpacePos - 1);
                i = lastSpacePos;
                it = lastSpaceIt;
                lastLineStart = i + 1;
                lastSpacePos = 0;
                lastSpaceIt = m_text.end();
                break;
              } else {
                if (*it == wxS(' ')) {
                  *it = wxS('\r');
                  lineStartPos = lastLineStart;
                  line = m_text.SubString(lastLineStart, i - 1);
                  lastLineStart = i + 1;
                  lastSpacePos = 0;
                  lastSpaceIt = m_text.end();
                  break;
                }
              }
            }
          }
        }

        // Remember the current space as a point we potentially can break lines
        // at
        if (*it == ' ') {
          lastSpacePos = i;
          lastSpaceIt = it;
        }

        ++it;
        ++i;
      }
lineProcessed:
  // If we fold the cell we only show the first line of text.
  if (FirstLineOnlyEditor()) {
        const wxString hiddenLines = wxString::Format(_(" ... + %li hidden lines"),
                                                      static_cast<long>(m_text.Freq(wxS('\n'))));
        if (formatted) {
          PushTextLine(line, wxEmptyString, lineStartPos);
          m_styledText.emplace_back(hiddenLines, GetTextStyle());
        } else
          m_styledText.emplace_back(line + hiddenLines, GetTextStyle());
        break;
      }

      // Determine how much which line has to be indented for bullet lists
      // or citations

      // Handle the start of new lines
      if (newLine) {
        // Let's see if the line begins with a "begin indenting" marker:
        wxString line_trimmed(line);
        line_trimmed.Trim(false);
        if ((line_trimmed.StartsWith(wxS("* "))) ||
            (line_trimmed.StartsWith(wxS("\u2022 "))) ||
            (line_trimmed.StartsWith(wxS("\u00B7 "))) ||
            (line_trimmed.StartsWith(wxS("> ")))) {
          // An "begin indenting" marker

          // Remember what a line that is part of this indentation level has to
          // begin with
          wxCoord w;

          indentChar = line.Left(line.Length() - line_trimmed.Length() + 2);

          // Remember how far to indent subsequent lines
          w = GetTextSize(indentChar).GetWidth();

          // Every line of a Quote begins with a ">":
          if (!line_trimmed.StartsWith(wxS("> ")))
            indentChar.Clear();

          // Equip bullet lists with real bullets
          if (line_trimmed.StartsWith(wxS("* "))) {
            auto posOfBullet = line.find("*");
            if (posOfBullet != wxString::npos)
              line.at(posOfBullet) = L'\u2022';
          }
          if (line_trimmed.StartsWith(L"\u00B7 ")) {
            auto posOfBullet = line.find(L"\u00B7");
            if (posOfBullet != wxString::npos)
              line.at(posOfBullet) = L'\u2022';
          }

          // Remember what a continuation for this indenting object would begin
          // with
          prefixes.push_back(wxS("  ") +
                             line.Left(line.Length() - line_trimmed.Length()));
          indentPixels.push_back(w);
        } else {
          // No "begin indenting" marker => Let's see if this is a continuation
          // of an indentation
          while (!prefixes.empty()) {
            if (line.StartsWith(prefixes.back()))
              break;
            prefixes.pop_back();
            indentPixels.pop_back();
          }
          // We don't need indentation as this line was indented
          // by spaces already.
        }
      }

      if (prefixes.empty())
        indentChar.Clear();

      if ((!indentPixels.empty()) && (!newLine))
        indent = indentPixels.back();
      else
        indent = 0;

      // Equip the last soft linebreak with indentation.
      if (m_styledText.size() > 0) {
        if (m_styledText.back().GetText() == wxS("\r"))
          m_styledText.back().SetIndentation(indent);
      }
      // Store the indented line in the list of styled text snippets
      PushTextLine(line, indentChar, lineStartPos);

      if (it != m_text.end()) {
        // If the cell doesn't end with the last char of this line we have to
        // add a line ending to the list of styled text snippets
        if ((i + 1 < m_text.Length()) ||
            (it != m_text.end() && *it == wxS('\n'))) {
          // Store the line ending in the list of styled text snippets
          if (*it == wxS('\n'))
            m_styledText.emplace_back(wxS("\n"), GetTextStyle(), 0, indentChar);
          else
            m_styledText.emplace_back(wxS("\r"), GetTextStyle(), 0, indentChar);
        }
        // Is this a real new line of comment - or did we insert a soft
        // linebreak?
        newLine = ((i + 1 >= m_text.Length()) || (*it == wxS('\n')));

        ++i;
        ++it;
      }
    } // The loop that loops over all lines

    // The prose wrapper above writes its soft breaks as '\r' markers into
    // m_text while it works (it reads them back to detect continuation lines).
    // Move them out to the side table now and restore m_text to pristine
    // content: nothing outside StyleText() ever sees the transient markers.
    // Each entry is the zero-width offset just AFTER the broken space (the
    // start of the continuation line); the left-to-right scan keeps
    // m_softBreaks ascending, as IsSoftBreakBefore()'s binary search requires.
    // A folded cell renders only its first line, so - like the code path - it
    // records no breaks; the scrub still runs so no marker survives in m_text.
    const bool recordBreaks = !FirstLineOnlyEditor();
    for (size_t p = 0; p < m_text.Length(); ++p) {
      if (m_text[p] == wxS('\r')) {
        if (recordBreaks)
          m_softBreaks.push_back(p + 1);
        m_text[p] = wxS(' ');
      }
    }
  }   // Do we want to autowrap lines?
  else {
    m_text.Replace(wxS("\r"), wxS("\n"));
    wxStringTokenizer lines(m_text, wxS("\n"), wxTOKEN_RET_EMPTY_ALL);
    size_t lineStartPos = 0;
    while (lines.HasMoreTokens()) {
      wxString line = lines.GetNextToken();
      if (FirstLineOnlyEditor()) {
        const wxString hiddenLines = wxString::Format(_(" ... + %li hidden lines"),
                                                      static_cast<long>(m_text.Freq(wxS('\n'))));
        if (formatted) {
          PushTextLine(line, wxEmptyString, lineStartPos);
          m_styledText.emplace_back(hiddenLines, GetTextStyle());
        } else
          PushTextLine(line + hiddenLines, wxEmptyString, lineStartPos);
        break;
      }

      PushTextLine(line, wxEmptyString, lineStartPos);
      lineStartPos += line.Length() + 1;
      if ((lines.HasMoreTokens()))
        m_styledText.emplace_back(wxS("\n"), GetTextStyle(), 0, wxEmptyString);
    }
  }
  // Every change to m_text above replaced one character by another, so the
  // formats still fit it: no need to work them out anew on the next
  // SyncFormats().
  if (m_formatState)
    m_formatState->formatsText = m_text;
} // Style text, not code?

const MaximaTokenizer::TokenList &EditorCell::GetAllTokens() const {
  if(FirstLineOnlyEditor())
    {
      if(!m_tokens_including_hidden_valid)
        {
          m_tokens_including_hidden =
            MaximaTokenizer(m_text, m_configuration).PopTokens();
          m_tokens_including_hidden_valid = true;
        }
      return m_tokens_including_hidden;
    }
  else
    {
      if(!m_tokens_valid)
        StyleText();
      return m_tokens;
    }
}

void EditorCell::StyleText() const {
  wxASSERT(m_configuration->GetRecalcDC() != nullptr);
  if(!m_configuration->GetRecalcDC())
    {
      wxLogMessage(_("Bug: dc == NULL"));
      return;
    }
  // We will need to determine the width of text and therefore need to set
  // the font type and size.
  SetFont(m_configuration->GetRecalcDC());

  m_wordList.clear();
  m_styledText.clear();
  m_containsLinks = false;
  // Soft breaks are derived layout data; re-derive them from scratch on every
  // restyle. They live in a side table (m_softBreaks), never inside m_text.
  m_softBreaks.clear();
  m_digitGapPositions.clear();

  if (m_text != wxEmptyString) {
    // Defensive normalization: a bare '\r' can only reach us as raw input
    // (legacy files, paste). Real soft breaks are never stored in the content
    // any more, so this touches nothing in normal operation.
    m_text.Replace(wxS("\r"), wxS(" "));
    // Style as code or prose, dispatched by the concrete subclass.
    StyleTypedText();
  }
  m_tokens_valid = true;
}

// Base = prose; CodeEditorCell overrides this to style Maxima code. This is the
// virtual seam that replaced StyleText()'s old `if (m_type == MC_TYPE_INPUT)`.
void EditorCell::StyleTypedText() const { StyleTextTexts(); }

wxString EditorCell::PreprocessNewValue(const wxString &text,
                                        std::size_t &cursorPos) const {
  cursorPos = text.Length();
  return text;
}

namespace {
const std::vector<std::pair<std::size_t, std::size_t>> noErrorMarks;
}

void EditorCell::AddErrorStatement(std::size_t start, std::size_t end) {
  if (start >= end)
    return;
  // Marks set for a different text mean nothing in this one.
  if (!ErrorMarksValid()) {
    m_errorMarks = std::make_unique<ErrorMarks>();
    m_errorMarks->text = m_text;
  }
  m_errorMarks->statements.emplace_back(start, end);
}

void EditorCell::AddErrorSpot(std::size_t start, std::size_t end) {
  if (start >= end)
    return;
  if (!ErrorMarksValid()) {
    m_errorMarks = std::make_unique<ErrorMarks>();
    m_errorMarks->text = m_text;
  }
  m_errorMarks->spots.emplace_back(start, end);
}

void EditorCell::ClearErrorMarks() { m_errorMarks.reset(); }

const std::vector<std::pair<std::size_t, std::size_t>> &
EditorCell::GetErrorStatements() const {
  return m_errorMarks ? m_errorMarks->statements : noErrorMarks;
}

const std::vector<std::pair<std::size_t, std::size_t>> &
EditorCell::GetErrorSpots() const {
  return m_errorMarks ? m_errorMarks->spots : noErrorMarks;
}

void EditorCell::SetValue(const wxString &text) {
  std::size_t cursorPos = 0;
  m_text = PreprocessNewValue(text, cursorPos);
  CursorPosition(cursorPos);

  // The old text's diff-highlight ranges mean nothing in the new text.
  m_diffHighlights.clear();
  m_diffHighlightsTextLength = 0;
  // Neither do its error marks.
  ClearErrorMarks();

  FindMatchingParens();
  m_containsChanges = true;

  m_text.Replace(wxS("\u2028"), "\n");
  m_text.Replace(wxS("\u2029"), "\n");

  // Style the text.
  StyleText();

  // The new text may have a different number of lines and a different width:
  // the size computed for the old one is stale. Recalculate() only measures
  // the text anew if the cell is dirty or has no valid size, so without this
  // an undo of the worksheet (which restores a cell's text via SetValue())
  // kept the height of the text it replaced, and a code cell that got its
  // lines back was laid out as if it still had fewer -- overlapping its
  // output and the cells below. SetState() does the same for the cell's own
  // undo.
  m_isDirty = true;
  ResetSize();
}

bool EditorCell::CheckChanges() {
  if (m_containsChanges != m_containsChangesCheck) {
    m_containsChangesCheck = m_containsChanges;
    return true;
  }

  return false;
}

size_t EditorCell::ReplaceAll(wxString oldString, const wxString &newString,
                              bool ignoreCase) {
  if (oldString == wxEmptyString)
    return 0;

  SaveValue();
  wxString newText;
  size_t count = 0;
  if (!ignoreCase) {
    newText = m_text;
    count = newText.Replace(oldString, newString);
  } else {
    wxString src = m_text;
    wxString src_LowerCase = src;
    src_LowerCase.MakeLower();
    oldString.MakeLower();
    auto pos = src_LowerCase.Find(oldString);
    while (pos >= 0) {
      newText += src.Left(pos);
      newText += newString;
      size_t charsToCopy = src.Length() - pos - oldString.Length();
      src_LowerCase = src_LowerCase.Right(charsToCopy);
      src = src.Right(charsToCopy);
      count++;
      pos = src_LowerCase.Find(oldString);
    }
    newText += src;
  }
  if (count > 0) {
    m_text = std::move(newText);
    m_containsChanges = true;
    ClearSelection();
    StyleText();
  }

  // If text is selected setting the selection again updates m_selectionString
  SetSelection(SelectionStart(), SelectionEnd());

  m_text.Replace(wxS("\u2028"), "\n");
  m_text.Replace(wxS("\u2029"), "\n");

  return count;
}

size_t EditorCell::ReplaceAll_RegEx(const wxString &oldString, const wxString &newString) {
  if (oldString == wxEmptyString)
    return 0;

  wxLogNull suppressor;
  SaveValue();
  wxString newText;
  size_t count = 0;
  RegexSearch regexsearch(oldString);
  newText = m_text;
  count = regexsearch.ReplaceAll(&newText, newString);
  if(count > 0) {
    m_text = std::move(newText);
    m_containsChanges = true;
    ClearSelection();
    StyleText();
  }

  // If text is selected setting the selection again updates m_selectionString
  SetSelection(SelectionStart(), SelectionEnd());

  m_text.Replace(wxS("\u2028"), "\n");
  m_text.Replace(wxS("\u2029"), "\n");
  return count;
}


bool EditorCell::FindNext(wxString str, const bool &down,
                          const bool &ignoreCase) {
  // If the search string is empty we prepare everything for a new search
  if (str.IsEmpty()) {
    if (down)
      CursorPosition(0);
    else
      CursorPosition(m_text.Length());
    return false;
  }

  // Default to start the search at the right end of the cell
  size_t start;
  if (down)
    start = 0;
  else
    start = m_text.Length();

  wxString originalStr = str;
  // Handle ignore-case
  wxString text(m_text);
  if (ignoreCase) {
    str.MakeLower();
    text.MakeLower();
  }

  // If this cell is already active we might already be at a suitable
  // start position for the search or within a search.
  if (IsActive()) {
    // If the last search already has marked a match for our word we want
    // to search for the next match.
    if (GetSelectionString().IsSameAs(originalStr, !ignoreCase)) {
      if (down)
        {
          start = SelectionLeft() + 1;
          if(start >= m_text.Length())
            return false;
        }
      else
        {
          if(SelectionLeft() > 0)
            start = SelectionLeft() - 1;
          else
            return false;
        }
    } else {
      // The search expression itself changed -- e.g. the user typed another
      // character into the find box. Re-test the search *at* the current match
      // (not one position past it) so that, when the now longer (or shorter)
      // expression still matches where the current match is, the selection is
      // simply extended/contracted in place instead of jumping to the next
      // match further down the worksheet.
      if (down)
        start = SelectionLeft();
      else
        start = SelectionRight();
    }
  } else { // Inactive cell => try to make sure we start at a sane position
    if (down) {
      CursorPosition(0);
    } else {
      CursorPosition(m_text.Length());
    }
  }
  // GH #2208: wxString::find()/rfind() return size_t, whose "not found"
  // value is wxString::npos (size_t(-1)), not wxNOT_FOUND -- assigning it to
  // a signed 64-bit variable and comparing against wxNOT_FOUND (-1) only
  // works by accident on a 64-bit build, where size_t is also 64 bits wide
  // and the bit pattern reinterprets as -1. On a 32-bit build size_t is
  // 32 bits, so npos zero-extends to a large positive number instead,
  // making a failed search silently look like a match at a huge offset.
  size_t strStart = wxString::npos;
  if (down)
    strStart = text.find(str, start);
  else
    strStart = text.rfind(str, start);

  if (strStart != wxString::npos) {
    if (down)
      SetSelection(strStart, strStart + str.Length());
    else
      SetSelection(strStart + str.Length(), strStart);
    return true;
  }
  else
    {
      if (IsActive()) {
        if (down) {
          CursorPosition(0);
        } else {
          CursorPosition(m_text.Length());
        }
      }
      return false;
    }
}


bool EditorCell::FindNext_RegEx(const wxString& str, const bool &down) {
  wxString text(m_text);

  wxLogNull suppressor;
  RegexSearch regexSearch(str);
  RegexSearch::Match match;

  size_t start;
  if (down)
    start = 0;
  else
    start = m_text.Length();

  // If this cell is already active we might already be at a suitable
  // start position for the search or within a search.
  if (IsActive()) {
    // If the last search already has marked a match for our word we want
    // to search for the next match.
    RegexSearch::Match selMatch = regexSearch.FindNext(GetSelectionString(), 0);
    if (selMatch.Found() && selMatch.GetStart() == 0 && selMatch.GetEnd() == GetSelectionString().Length()) {
      if (down)
        start = SelectionLeft() + 1;
      else
        {
          if(SelectionRight() == 0)
            return false;
          start = SelectionRight() - 1;
        }
      if(start >= m_text.Length())
        return false;
    } else {
      // We are at the start of a match, but the search expression has changed
      if (SelectionStart() > 0) {
        if (down)
          start = SelectionLeft() + 1;
        else
          {
            if(SelectionRight() == 0)
              return false;
            start = SelectionRight() - 1;
          }
        if(start >= m_text.Length())
          return false;
      } else {
        if (down)
          start = SelectionLeft();
        else
          start = SelectionRight();
      }
    }
  }

  if (down)
    match =  regexSearch.FindNext(text, start);
  else
    match =  regexSearch.FindNext_Reverse(text, start);
  if(match.Found())
    {
      SetSelection(match.GetStart(), match.GetEnd());
      return true;
    }
  if (IsActive()) {
    if (down) {
      CursorPosition(0);
    } else {
      CursorPosition(m_text.Length());
    }
  }
  return false;
}

bool EditorCell::ReplaceSelection(const wxString &oldStr,
                                  const wxString &newString, bool keepSelected,
                                  bool ignoreCase, bool replaceMaximaString) {
  wxString text(m_text);

  auto start = SelectionLeft();
  auto end = SelectionRight();
  if (!SelectionActive()) {
    SaveValue();
    wxString left;
    wxString right;
    if(CursorPosition() < m_text.length())
      {
        left = m_text.Left(CursorPosition());
        right = m_text.Right(m_text.Length() - CursorPosition());
      }
    else
      {
        left = m_text;
      }
    m_text = left + newString + right;
    CursorPosition(CursorPosition() + newString.Length());
    StyleText();
    return true;
  }

  if (ignoreCase) {
    if (text.SubString(start, end - 1).Upper() != wxString(oldStr).Upper())
      return false;
  } else {
    if (text.SubString(start, end - 1) != oldStr)
      return false;
  }

  // We cannot use SetValue() here, since SetValue() tends to move the cursor.
  wxString text_left = text.Left(start);
  wxString text_right = text.Mid(end);
  SaveValue();
  m_text = text_left + newString + text_right;
  StyleText();

  m_containsChanges = true;
  CursorPosition(end + newString.Length() - oldStr.Length());

  if (replaceMaximaString) {
    if ((newString.EndsWith("\"") || (text_right.StartsWith("\"")))) {
      if (!((newString.EndsWith("\"") && (text_right.StartsWith("\"")))))
        CursorMove(-1);
    }
  }

  if (keepSelected)
    SelectionStart(start);
  else
    ClearSelection();

  if (GetType() == MC_TYPE_INPUT)
    FindMatchingParens();

  StyleText();
  return true;
}


bool EditorCell::ReplaceSelection_RegEx(const wxString &oldStr,
                                        const wxString &newString) {
  wxString text(m_text);
  wxLogNull suppressor;

  auto start = SelectionLeft();
  auto end   = SelectionRight();

  RegexSearch regexSearch(oldStr);
  RegexSearch::Match match;
  match =  regexSearch.FindNext(text, start);
  if((start != end) && (match.GetLength() != end - start))
    return false;

  SaveValue();
  match =  regexSearch.Replace(&text, start, newString);
  if(!match.Found())
    return false;
  m_text = std::move(text);
  CursorPosition(match.GetEnd());

  if (GetType() == MC_TYPE_INPUT)
    FindMatchingParens();

  StyleText();
  return true;
}

wxString EditorCell::GetSelectionString() const {
  wxString retval = m_text.SubString(SelectionLeft(), SelectionRight() - 1);
  return retval;
}

TextStyle EditorCell::GetSelectionStyle() const {
  size_t pos = 0;

  if (SelectionActive()) {
    for (const auto &textSnippet: m_styledText) {
      const wxString &text = textSnippet.GetText();
      if ((SelectionLeft() <= pos) &&
          (pos + text.Length() < SelectionRight())) {
        if (textSnippet.IsStyleSet())
          return textSnippet.GetTextStyle();
      }
      if (pos > SelectionRight())
        return TS_INVALID;
      pos += text.Length();
    }
  } else {
    for (const auto &textSnippet: m_styledText) {
      const wxString &text = textSnippet.GetText();
      if ((CursorPosition() >= pos) &&
          (CursorPosition() < pos + text.Length())) {
        if (textSnippet.IsStyleSet())
          return textSnippet.GetTextStyle();
      }
      if (pos > SelectionRight())
        return TS_INVALID;
      pos += text.Length();
    }
  }
  return TS_INVALID;
}

/***
 * FindNextTemplate selects the next template
 * of moves the cursor behind the first closing
 * paren in the current line.
 */
bool EditorCell::FindNextTemplate(bool left) {
  static wxRegEx leftVarsRegex, rightVarsRegex;
  static const bool leftVarsRegexOk =
    leftVarsRegex.Compile(wxS("(<[^> \n]+>)[^>]*$"));
  static const bool rightVarsRegexOk =
    rightVarsRegex.Compile(wxS("(<[^> \n]+>)"));

  wxASSERT(leftVarsRegexOk);
  wxASSERT(rightVarsRegexOk);

  const wxRegEx &varsRegex = left ? leftVarsRegex : rightVarsRegex;

  // A template that is selected already isn't the next one.
  const size_t positionOfCaret = left ? SelectionLeft() : SelectionRight();
  const wxString before = m_text.Left(positionOfCaret);
  const wxString after = m_text.Mid(positionOfCaret);

  // First search in the direction of search, then in the rest of the text.
  for (const bool searchAfter : {!left, left}) {
    size_t start, length;
    if (varsRegex.Matches(searchAfter ? after : before) &&
        varsRegex.GetMatch(&start, &length, 1)) {
      if (searchAfter)
        start += positionOfCaret;
      SetSelection(start, start + length);
      return true;
    }
  }

  return false;
}

void EditorCell::CaretToEnd() {
  CursorPosition(m_text.Length());
  if (GetType() == MC_TYPE_INPUT)
    FindMatchingParens();
}

void EditorCell::CaretToStart() {
  CursorPosition(0);
  if (GetType() == MC_TYPE_INPUT)
    FindMatchingParens();
}

void EditorCell::CaretToPosition(size_t pos) {
  CursorPosition(pos);
  if (GetType() == MC_TYPE_INPUT)
    FindMatchingParens();
}

#if wxUSE_ACCESSIBILITY
wxAccStatus EditorCell::GetName(int childId, wxString *name) const {
  if (childId != 0 || !name)
    return wxACC_FAIL;
  *name = ToString();
  return wxACC_OK;
}

wxAccStatus EditorCell::GetState(int childId, long *state) const {
  if (childId != 0 || !state)
    return wxACC_FAIL;
  *state = wxACC_STATE_SYSTEM_FOCUSABLE;
  if (IsActive())
    *state |= wxACC_STATE_SYSTEM_FOCUSED;
  return wxACC_OK;
}

wxAccStatus EditorCell::GetDescription(int childId,
                                       wxString *description) const {
  if (childId != 0)
    return wxACC_FAIL;

  if (description == nullptr)
    return wxACC_FAIL;

  switch (GetType()) {
  case MC_TYPE_INPUT:
    *description = _("Maxima code");
    break;
    //  case MC_TYPE_CHAPTER:
    //    *description = _("A chapter heading");
    //    break;
  case MC_TYPE_SECTION:
    *description = _("A section heading");
    break;
  case MC_TYPE_SUBSECTION:
    *description = _("A subsection heading");
    break;
  case MC_TYPE_SUBSUBSECTION:
    *description = _("A sub-subsection heading");
    break;
  case MC_TYPE_HEADING5:
    *description = _("A sub-sub-subsection heading");
    break;
  case MC_TYPE_HEADING6:
    *description = _("A sub-sub-sub-subsection heading");
    break;
  case MC_TYPE_TEXT:
    *description =
      _("Comment (ordinary worksheet text that isn't fed to maxima)");
    break;
  default:
    *description = _("Bug: Unknown type of text");
    break;
  }
  return wxACC_OK;
}

wxAccStatus EditorCell::GetDefaultAction(int WXUNUSED(childId),
                                         wxString *actionName) const {
  if (actionName != nullptr) {
    *actionName = _("Type in text");
    return wxACC_OK;
  }
  return wxACC_FAIL;
}

wxAccStatus EditorCell::GetValue(int WXUNUSED(childId),
                                 wxString *strValue) const {
  wxString retval = ToString();

  // If the blinking caret is currently visible we hide the char under the caret
  if ((m_displayCaret) && (CursorPosition() > 0)) {
    if ((CursorPosition() < retval.Length())) {
      if (retval.at(CursorPosition()) == wxS(' '))
        retval.at(CursorPosition()) = wxS('%');
      else
        retval.at(CursorPosition()) = wxS(' ');
    } else
      retval += wxS("%");
  }
  *strValue = retval;
  return wxACC_OK;
}

wxAccStatus EditorCell::GetFocus(int *childId, Cell **child) const {
  if (IsActive()) {
    if (child != nullptr)
      *child = const_cast<EditorCell *>(this);
    if (childId != nullptr)
      *childId = 0;
    return wxACC_OK;
  } else {
    if (child != nullptr)
      *child = nullptr;
    if (childId != nullptr)
      *childId = 0;
    return wxACC_FAIL;
  }
}

wxAccStatus EditorCell::GetRole(int childId, wxAccRole *role) const {
  if ((childId == 0) && (role != nullptr)) {
    *role = wxROLE_SYSTEM_TEXT;
    return wxACC_OK;
  } else {
    return wxACC_FAIL;
  }
}

#endif

/* const std::vector<EditorCell::StyledText> &EditorCell::GetStyledText()
   {
   if(!m_tokens_valid);
   {
   StyleText();
   m_tokens_valid = true;
   }
   return m_styledText;
   }
*/
