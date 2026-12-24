// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2008-2009 Ziga Lenarcic <zigalenarcic@users.sourceforge.net>
//            (C) 2011-2011 cw.ahbong <cw.ahbong@gmail.com>
//            (C) 2012-2013 Doug Ilijev <doug.ilijev@gmail.com>
//            (C) 2015-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
//            (C) 2020      Kuba Ober <kuba@bertec.com>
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

#include <utility>
#include <algorithm>
#include <memory>
#include <optional>
#include <cstdlib>
#include <vector>
#include "UnicodeOperators.h"
#include "WXMformat.h"
#include "Version.h"
#include "cells/CellList.h"
#include "cells/ImgCell.h"
#include <wx/debug.h>
#include <wx/textbuf.h>
#include <wx/tokenzr.h>

namespace Format {

  const wxString WXMFirstLine =
    wxS("/* [wxMaxima batch file version 1] [ DO NOT EDIT BY HAND! ]*/");
  const wxString CreatedWithLinePrefix =
    wxS("/* [ Created with wxMaxima version ");
  // The tag after the version tells TreeFromWXM() how the text cells of this
  // file are escaped (see InsertWordJoiners()). Old versions skip every line
  // that starts with CreatedWithLinePrefix, so they don't see it.
  static const wxString WordJoinerTag = wxS(" ] [ escaping: word joiner ] */");
  const wxString CreatedWithLine =
    CreatedWithLinePrefix + wxS(WXMAXIMA_VERSION) + WordJoinerTag;
  // Known answers are written between these two lines (GH #1907). The
  // question and answer markers are complete comments, so without them the
  // question and the answer would be read as code by Maxima's batch(). These
  // open and close a comment around them -- Maxima nests comments, so the
  // markers inside don't end it -- and start with CreatedWithLinePrefix,
  // which every wxMaxima version skips: 26.05 and older drop every line they
  // don't know, newer ones skip lines that start with it.
  static const wxString KnownAnswersStart =
    CreatedWithLinePrefix + wxS(WXMAXIMA_VERSION " ] [ known answers start ] */ /*");
  static const wxString KnownAnswersEnd =
    CreatedWithLinePrefix + wxS(WXMAXIMA_VERSION " ] [ known answers end ] */ */");

  const wxString EndOfFileComment =
    wxS("/* Old versions of Maxima abort on loading files that end in a comment. */");
  const wxString EndOfFileString = wxS("\"Created with wxMaxima " WXMAXIMA_VERSION "\"$");

  struct WXMHeader //-V730
  {
    WXMHeaderId id;
    wxString start = {};
    wxString end = {};
  };

  static const WXMHeader WXMHeaders[] = {
    {WXM_INPUT, wxS("/* [wxMaxima: input   start ] */"),
        wxS("/* [wxMaxima: input   end   ] */")},
    {WXM_TITLE, wxS("/* [wxMaxima: title   start ]"),
     wxS("   [wxMaxima: title   end   ] */")},
    {WXM_SECTION, wxS("/* [wxMaxima: section start ]"),
     wxS("   [wxMaxima: section end   ] */")},
    {WXM_SUBSECTION, wxS("/* [wxMaxima: subsect start ]"),
     wxS("   [wxMaxima: subsect end   ] */")},
    {WXM_SUBSUBSECTION, wxS("/* [wxMaxima: subsubsect start ]"),
     wxS("   [wxMaxima: subsubsect end   ] */")},
    {WXM_HEADING5, wxS("/* [wxMaxima: heading5 start ]"),
     wxS("   [wxMaxima: heading5 end   ] */")},
    {WXM_HEADING6, wxS("/* [wxMaxima: heading6 start ]"),
     wxS("   [wxMaxima: heading6 end   ] */")},
    {WXM_COMMENT, wxS("/* [wxMaxima: comment start ]"),
     wxS("   [wxMaxima: comment end   ] */")},
    {WXM_CAPTION, wxS("/* [wxMaxima: caption start ]"),
     wxS("   [wxMaxima: caption end   ] */")},
    {WXM_PAGEBREAK, wxS("/* [wxMaxima: page break    ] */")},
    {WXM_IMAGE, wxS("/* [wxMaxima: image   start ]"),
     wxS("   [wxMaxima: image   end   ] */")},
    {WXM_ANSWER, wxS("/* [wxMaxima: answer  start ] */"),
     wxS("/* [wxMaxima: answer  end   ] */")},
    {WXM_QUESTION, wxS("/* [wxMaxima: question  start ] */"),
     wxS("/* [wxMaxima: question  end   ] */")},
    {WXM_FOLD, wxS("/* [wxMaxima: fold    start ] */"),
     wxS("/* [wxMaxima: fold    end   ] */")},
    {WXM_FOLD_END, wxS("/* [wxMaxima: fold    end   ] */")},
    {WXM_HIDE, wxS("/* [wxMaxima: hide output   ] */")},
    {WXM_AUTOANSWER, wxS("/* [wxMaxima: autoanswer    ] */")},
    {WXM_HIDDEN_INPUT, wxS("/* [wxMaxima: hide output   ] *//* [wxMaxima: input   start ] */"),
        wxS("/* [wxMaxima: input   end   ] */")},
    {WXM_HIDDEN_TITLE, wxS("/* [wxMaxima: hide output   ] *//* [wxMaxima: title   start ]"),
     wxS("   [wxMaxima: title   end   ] */")},
    {WXM_HIDDEN_SECTION, wxS("/* [wxMaxima: hide output   ] *//* [wxMaxima: section start ]"),
     wxS("   [wxMaxima: section end   ] */")},
    {WXM_HIDDEN_SUBSECTION, wxS("/* [wxMaxima: hide output   ] *//* [wxMaxima: subsect start ]"),
     wxS("   [wxMaxima: subsect end   ] */")},
    {WXM_HIDDEN_SUBSUBSECTION, wxS("/* [wxMaxima: hide output   ] *//* [wxMaxima: subsubsect start ]"),
     wxS("   [wxMaxima: subsubsect end   ] */")},
    {WXM_HIDDEN_HEADING5, wxS("/* [wxMaxima: hide output   ] *//* [wxMaxima: heading5 start ]"),
     wxS("   [wxMaxima: heading5 end   ] */")},
    {WXM_HIDDEN_HEADING6, wxS("/* [wxMaxima: hide output   ] *//* [wxMaxima: heading6 start ]"),
     wxS("   [wxMaxima: heading6 end   ] */")},
    {WXM_HIDDEN_COMMENT, wxS("/* [wxMaxima: hide output   ] *//* [wxMaxima: comment start ]"),
     wxS("   [wxMaxima: comment end   ] */")},
    {WXM_HIDDEN_CAPTION, wxS("/* [wxMaxima: hide output   ] *//* [wxMaxima: caption start ]"),
     wxS("   [wxMaxima: caption end   ] */")},
  };

  class WXMHeaderCollection {
  public:
    static constexpr std::size_t size = sizeof(WXMHeaders) / sizeof(WXMHeaders[0]);
    WXMHeaderCollection() {
      bool check = std::is_sorted(
                                  std::begin(WXMHeaders), std::end(WXMHeaders),
                                  [](const WXMHeader &l, const WXMHeader &r) { return l.id < r.id; });
      wxASSERT(check);
    }
    static const wxString &GetStart(WXMHeaderId index) {
      if((index >= 0 && std::size_t(index) < size))
        return WXMHeaders[index].start;
      else
        return m_emptyString;
    }
    static const wxString &GetEnd(WXMHeaderId index) {
      if((index >= 0 && std::size_t(index) < size))
        return WXMHeaders[index].end;
      else
        return m_emptyString;
    }
    static const wxString &GetStart(GroupType type) {
      return GetStart(WXMHeaderId(type));
    }
    static const wxString &GetEnd(GroupType type) {
      return GetEnd(WXMHeaderId(type));
    }
    static WXMHeaderId LookupStart(const wxString &start) {
      for (auto &c : WXMHeaders)
        // cppcheck-suppress useStlAlgorithm
        if (c.start == start)
          return c.id;
      return WXM_INVALID;
    }
    static bool IsEndMarker(const wxString &line) {
      for (auto &c : WXMHeaders)
        if (!c.end.empty() && c.end == line)
          return true;
      return false;
    }
    static bool IsAnyMarker(const wxString &line) {
      for (auto &c : WXMHeaders)
        if (c.start == line || (!c.end.empty() && c.end == line))
          return true;
      return false;
    }
  };

  static WXMHeaderCollection Headers;

  static wxString EscapeWXMContent(const wxString &content) {
    wxStringTokenizer tokens(content, wxS('\n'), wxTOKEN_RET_EMPTY_ALL);
    wxString result;
    while (tokens.HasMoreTokens()) {
      wxString line = tokens.GetNextToken();
      if (Headers.IsAnyMarker(line))
        result << wxS(" ") << line;
      else
        result << line;
      if (tokens.HasMoreTokens())
        result << wxS('\n');
    }
    return result;
  }

  // GH #1907: unlike an input/code cell -- whose start and end markers are
  // each a single, already-closed "/* ... */" comment on their own line, so
  // the code between them sits outside any comment at all -- a
  // title/section/subsection/heading/comment/caption cell's start marker
  // ("/* [wxMaxima: title   start ]", no closing "*/") opens a C-style
  // comment that stays open across that cell's *entire* content, only
  // closing at the end marker's own trailing "*/". A literal "*/" inside
  // such a cell's own text therefore closes that comment early: everything
  // from there up to whatever "*/" a plain `load()`/`batch()` scan happens
  // to find next is read as live, executable Maxima input instead of inert
  // prose -- e.g. a title cell containing "abc */ x:2$ /* def " silently
  // runs "x:2$" when the file is loaded. A "/*" is as bad: Maxima nests
  // comments, so it leaves the comment open until the end of the file.
  //
  // So a '*' and a '/' next to each other are separated by U+2060 WORD
  // JOINER, an invisible, zero-width character that also forbids a line
  // break. Maxima sees no comment delimiter any more (its UTF-8 bytes contain
  // neither '*' nor '/', so this holds for Lisps that read bytes, too), and
  // wxMaxima versions that don't know about this show the text unchanged.
  // Every marker line contains a "/*" or "*/", so a line of text that looks
  // like a marker can't end the cell either.
  //
  // 26.09 and 26.10 escaped with HTML entities instead ("&amp;" and "&#47;"),
  // which older versions show as they are, and which rewrote every "&".
  // UnescapeWXMSlashes() still reads their files; see EscapingOfFile().
  static const wxUniChar WordJoiner(0x2060);

  //! Would a and b be a "/*" or "*/" if they were next to each other?
  static bool IsCommentDelimiter(wxUniChar a, wxUniChar b) {
    return ((a == wxS('*')) && (b == wxS('/'))) ||
      ((a == wxS('/')) && (b == wxS('*')));
  }

  /*! Puts one more word joiner between each '*' and '/' that are next to each other

    "Next to each other" ignores the word joiners already between them: the
    text may contain some, and writing one more than it had is what lets
    RemoveWordJoiners() restore it exactly.
  */
  static wxString InsertWordJoiners(const wxString &text) {
    wxString result;
    result.reserve(text.Length() + 8);
    const size_t length = text.Length();
    for (size_t i = 0; i < length; i++) {
      const wxUniChar c = text[i];
      result << c;
      if ((c != wxS('*')) && (c != wxS('/')))
        continue;
      size_t next = i + 1;
      while ((next < length) && (text[next] == WordJoiner))
        next++;
      if ((next < length) && IsCommentDelimiter(c, text[next]))
        result << WordJoiner;
    }
    return result;
  }

  //! The exact inverse of InsertWordJoiners()
  static wxString RemoveWordJoiners(const wxString &text) {
    wxString result;
    result.reserve(text.Length());
    const size_t length = text.Length();
    for (size_t i = 0; i < length; i++) {
      const wxUniChar c = text[i];
      result << c;
      if ((c != wxS('*')) && (c != wxS('/')))
        continue;
      size_t next = i + 1;
      while ((next < length) && (text[next] == WordJoiner))
        next++;
      if ((next > i + 1) && (next < length) && IsCommentDelimiter(c, text[next]))
        i++; // Drop one of the word joiners
    }
    return result;
  }

  //! Undoes the HTML entities 26.09 and 26.10 escaped text cells with
  static wxString UnescapeWXMSlashes(const wxString &content) {
    wxString result = content;
    result.Replace(wxS("&#47;"), wxS("/"));
    result.Replace(wxS("&amp;"), wxS("&"));
    return result;
  }

  /*! How the text cells of the file a "Created with" line comes from are escaped

    \return std::nullopt if the line isn't a file's "Created with" line.
  */
  static std::optional<TextEscaping> EscapingOfFile(const wxString &line) {
    wxString rest;
    if (!line.StartsWith(CreatedWithLinePrefix, &rest))
      return std::nullopt;
    if (rest.EndsWith(WordJoinerTag))
      return TextEscaping::WordJoiner;
    wxString version;
    if (!rest.EndsWith(wxS(" ] */"), &version) || version.Contains(wxS(" ")))
      return std::nullopt;
    long major = 0;
    long minor = 0;
    if (!version.BeforeFirst(wxS('.')).ToLong(&major) ||
        !version.AfterFirst(wxS('.')).BeforeFirst(wxS('.')).ToLong(&minor))
      return TextEscaping::WordJoiner;
    // The entities were introduced in the 26.08.0-dev snapshots and replaced
    // in the 26.10.0-dev ones, which write WordJoinerTag.
    if ((major == 26) &&
        ((minor == 9) || (minor == 10) ||
         ((minor == 8) && version.EndsWith(wxS("-dev")))))
      return TextEscaping::HtmlEntities;
    return TextEscaping::WordJoiner;
  }

  /// Would Maxima read "/* text */" back as exactly one comment?
  ///
  /// Maxima nests comments: each "/*" opens a level and each "*/" closes
  /// one, and the two characters of a pair are used up, so "/*/" only opens.
  /// Strings mean nothing inside a comment. A text cell for which this holds
  /// is written to a .mac as it is -- which every comment read from a .mac
  /// is, so a .mac round trips unchanged (GH #2353). Only text typed in
  /// wxMaxima can fail it, and ParseMACContents() applies the same rules.
  static bool IsMaximaCommentBody(const wxString &text) {
    int depth = 1;
    for (size_t i = 0; i + 1 < text.Length(); i++) {
      if (text[i] == wxS('/') && text[i + 1] == wxS('*')) {
        depth++;
        i++;
      } else if (text[i] == wxS('*') && text[i + 1] == wxS('/')) {
        if (--depth == 0)
          return false;
        i++;
      }
    }
    return depth == 1;
  }

  static wxString EscapeWXMTextContent(const wxString &content) {
    return EscapeWXMContent(InsertWordJoiners(content));
  }

  WXMCell ToWXMCell(GroupCell *cell) {
    WXMCell result;
    result.hidden = cell->IsHidden();
    result.type = cell->GetGroupType();
    switch (result.type) {
    case GC_TYPE_CODE:
      result.text = cell->GetEditable()->ToString(true);
      result.knownAnswers = cell->m_knownAnswers;
      result.autoAnswer = cell->AutoAnswer();
      break;
    case GC_TYPE_ATTACHMENT:
      // A .wxm is plain text and can't carry the file an attachment holds:
      // it becomes the comment older versions show instead of it, which
      // says what is missing.
      result.type = GC_TYPE_TEXT;
      result.text = cell->AttachmentFallbackText();
      break;
    case GC_TYPE_TEXT:
    case GC_TYPE_SECTION:
    case GC_TYPE_SUBSECTION:
    case GC_TYPE_SUBSUBSECTION:
    case GC_TYPE_HEADING5:
    case GC_TYPE_HEADING6:
    case GC_TYPE_TITLE:
      result.text = cell->GetEditable()->ToString(true);
      break;
    case GC_TYPE_IMAGE:
      result.text = cell->GetEditable()->ToString(true);
      // GetType() == MC_TYPE_IMAGE alone doesn't make the cast safe for a
      // static analyser, so the cast's own result is what is tested.
      if (const auto *image = dynamic_cast<const ImgCell *>(cell->GetLabel())) {
        result.hasImage = true;
        result.imageExtension = image->GetExtension();
        result.image = image->GetCompressedImage();
      }
      break;
    default:
      break;
    }
    if (cell->GetHiddenTree())
      for (auto &folded : OnList(cell->GetHiddenTree()))
        result.folded.push_back(ToWXMCell(&folded));
    return result;
  }

  wxString CellToWXM(const WXMCell &cell) {
    wxString retval;
    if (cell.hidden)
      retval += Headers.GetStart(WXM_HIDE) + '\n';

    switch (cell.type) {
    case GC_TYPE_CODE:
      retval << Headers.GetStart(cell.type) << '\n'
             << EscapeWXMContent(cell.text) << '\n'
             << Headers.GetEnd(cell.type) << '\n';

      // Export the list of known answers
      if (!cell.knownAnswers.empty())
        retval << KnownAnswersStart << '\n';
      for (auto const &[question, answer] : cell.knownAnswers)
        retval << Headers.GetStart(WXM_QUESTION) << '\n'
               << EscapeWXMTextContent(question) << '\n'
               << Headers.GetEnd(WXM_QUESTION) << '\n'
               << Headers.GetStart(WXM_ANSWER) << '\n'
               << EscapeWXMTextContent(answer) << '\n'
               << Headers.GetEnd(WXM_ANSWER) << '\n';
      if (!cell.knownAnswers.empty())
        retval << KnownAnswersEnd << '\n';
      if (cell.autoAnswer)
        // The trailing newline matters here too (see the image case below):
        // the clipboard copy concatenates cells' WXM without a separator, so
        // without it the next cell fuses onto the auto-answer marker and is
        // lost on paste.
        retval << Headers.GetStart(WXM_AUTOANSWER) << '\n';
      break;
    case GC_TYPE_TEXT:
      retval << Headers.GetStart(WXM_COMMENT) << '\n'
             << EscapeWXMTextContent(cell.text) << '\n'
             << Headers.GetEnd(WXM_COMMENT) << '\n';
      break;
    case GC_TYPE_SECTION:
    case GC_TYPE_SUBSECTION:
    case GC_TYPE_SUBSUBSECTION:
    case GC_TYPE_HEADING5:
    case GC_TYPE_HEADING6:
    case GC_TYPE_TITLE:
      retval << Headers.GetStart(cell.type) << '\n'
             << EscapeWXMTextContent(cell.text) << '\n'
             << Headers.GetEnd(cell.type) << '\n';
      break;
    case GC_TYPE_IMAGE:
      retval << Headers.GetStart(cell.type) << '\n'
             << EscapeWXMTextContent(cell.text) << '\n'
             << Headers.GetEnd(cell.type) << '\n';
      if (cell.hasImage)
        retval << Headers.GetStart(WXM_IMAGE) << '\n'
               << cell.imageExtension << '\n'
               << wxBase64Encode(cell.image) << '\n'
               // The trailing newline matters: every other cell type ends its
               // WXM with one, and the clipboard copy path (Worksheet::CopyCells)
               // concatenates cells' WXM without any separator. Without it the
               // next cell's start marker fuses onto the "end image" line, so on
               // paste getLinesUntil() never finds the end marker and swallows
               // every following cell into this image.
               << Headers.GetEnd(WXM_IMAGE) << '\n';
      break;
    case GC_TYPE_PAGEBREAK:
      // Trailing newline as for the other cell types: the clipboard copy joins
      // cells' WXM without a separator, so a following cell would otherwise fuse
      // onto the page-break marker and be lost on paste.
      retval << Headers.GetStart(WXM_PAGEBREAK) << '\n';
      break;
    default:
      break;
    }

    // Export eventual hidden trees.
    if (!cell.folded.empty()) {
      retval += Headers.GetStart(WXM_FOLD) + '\n';
      for (const auto &folded : cell.folded)
        retval += CellToWXM(folded);
      retval += Headers.GetEnd(WXM_FOLD) + '\n';
    }
    return retval;
  }

  wxString DocumentToWXM(const std::vector<WXMCell> &cells) {
    wxString result;
    result << WXMFirstLine << '\n' << CreatedWithLine << '\n';
    // Each cell as WorksheetExport::AddLineToFile() adds it to the file: its
    // lines, without the empty one after its last newline.
    for (const auto &cell : cells) {
      const wxString text = CellToWXM(cell);
      if (text.IsEmpty() || (text == wxS("\n"))) {
        result << '\n';
        continue;
      }
      wxStringTokenizer lines(text, wxS("\n"), wxTOKEN_RET_EMPTY_ALL);
      while (lines.HasMoreTokens()) {
        const wxString line = lines.GetNextToken();
        if (lines.HasMoreTokens() || !line.IsEmpty())
          result << line << '\n';
      }
    }
    result << '\n' << EndOfFileComment << '\n' << EndOfFileString << '\n';
    return result;
  }

  //! A cell as a line of a .mac file
  static wxString TreeToMAC(GroupCell *cell) {
    wxString retval;
    if (cell->IsHidden())
      retval += Headers.GetStart(WXM_HIDE) + '\n';

    auto const groupType = cell->GetGroupType();
    switch (groupType) {
    case GC_TYPE_CODE:
      // A .mac is for plain Maxima, which doesn't know the Unicode
      // operators wxMaxima translates before sending a cell.
      retval << wxm::UnicodeOperatorsToAscii(cell->GetEditable()->ToString(true),
                                             cell->GetConfiguration())
             << '\n';
      break;
    case GC_TYPE_TEXT:
    case GC_TYPE_ATTACHMENT: {
      // A .mac is a Maxima program, which the user may have written in an
      // editor: its comments come back as they were read (GH #2353). Only
      // a text that would end its comment early, or leave it open, is
      // escaped (GH #1907), by the word joiners a .wxm uses, which
      // ParseMACContents() removes again. An attachment's file can't be
      // part of a text file: it becomes the note older versions show.
      const wxString text = (groupType == GC_TYPE_ATTACHMENT)
        ? cell->AttachmentFallbackText()
        : cell->GetEditable()->ToString(true);
      retval << wxS("/* ")
             << (IsMaximaCommentBody(text) ? text : InsertWordJoiners(text))
             << wxS(" */\n");
      break;
    }
    case GC_TYPE_SECTION:
    case GC_TYPE_SUBSECTION:
    case GC_TYPE_SUBSUBSECTION:
    case GC_TYPE_HEADING5:
    case GC_TYPE_HEADING6:
    case GC_TYPE_TITLE:
      // A heading's start marker leaves a comment open until its end marker,
      // in a .mac as much as in a .wxm, so a "*/" in its text has to be
      // escaped there, too (GH #2353). TreeFromWXM() undoes it for both.
      retval << Headers.GetStart(groupType) << '\n'
             << InsertWordJoiners(cell->GetEditable()->ToString(true)) << '\n'
             << Headers.GetEnd(groupType) << '\n';
      break;
    case GC_TYPE_IMAGE:
      retval << Headers.GetStart(groupType) << '\n'
             << InsertWordJoiners(cell->GetEditable()->ToString(true)) << '\n'
             << Headers.GetEnd(groupType) << '\n';
      if (const auto *image = dynamic_cast<const ImgCell *>(cell->GetLabel())) {
        retval << Headers.GetStart(WXM_IMAGE) << '\n'
               << image->GetExtension() << '\n'
               << wxBase64Encode(image->GetCompressedImage()) << '\n'
               << Headers.GetEnd(WXM_IMAGE) << '\n';
      }
      break;
    case GC_TYPE_PAGEBREAK:
      retval << Headers.GetStart(WXM_PAGEBREAK) << '\n';
      break;
    default:
      break;
    }

    // Export eventual hidden trees.
    if (cell->GetHiddenTree())
      for (auto &tmp : OnList(cell->GetHiddenTree()))
        retval += TreeToMAC(&tmp);
    return retval;
  }

  wxString TreeToWXM(GroupCell *cell, bool wxm) {
    if (wxm)
      return CellToWXM(ToWXMCell(cell));
    return TreeToMAC(cell);
  }

  void AddKnownAnswer(WXMCell &cell, const wxString &question, const wxString &answer) {
    if (answer.empty())
      return;
    for (auto &[q, a] : cell.knownAnswers)
      if (q == question) {
        a = answer;
        return;
      }
    cell.knownAnswers.emplace_back(question, answer);
  }

  std::vector<WXMCell> CellsFromWXM(const std::vector<wxString> &wxmLines,
                                    int depth, TextEscaping escaping) {
    std::vector<WXMCell> cells;
    // Each nested WXM_FOLD recurses; bound that so a crafted .wxm (or pasted
    // text) with pathologically deep fold nesting can't overflow the stack.
    // Mirrors MathParser's XML nesting cap; real documents nest folds only a
    // handful of levels, so a deep-enough fold is simply dropped.
    if (depth > 250)
      return cells;

    auto wxmLine = wxmLines.begin();
    auto const end = wxmLines.end();

    //! Consumes and concatenates lines until a closing tag is reached,
    //! consumes the tag and returns the line.
    const auto getLinesUntil = [&wxmLine, end](const wxString &tag) -> wxString {
      wxString line;
      bool first = true;
      while (wxmLine != end) {
        wxString thisLn = *wxmLine++;
        if (thisLn.StartsWith(wxS(" ")) && Headers.IsAnyMarker(thisLn.Mid(1)))
          thisLn = thisLn.Mid(1);
        if (thisLn == tag)
          break;
        if (!first)
          line << '\n';
        line << thisLn;
        first = false;
      }
      return line;
    };

    //! Undoes the escaping of a text cell's or a known answer's text
    const auto unescape = [&escaping](const wxString &text) -> wxString {
      if (escaping == TextEscaping::HtmlEntities)
        return UnescapeWXMSlashes(text);
      return RemoveWordJoiners(text);
    };

    // A hide marker hides the next cell that has an editor; a page break
    // doesn't use it up.
    bool hide = false;
    //! Appends a cell, hidden if a hide marker came before it
    const auto addCell = [&cells, &hide](GroupType type, const wxString &text) {
      WXMCell cell;
      cell.type = type;
      cell.text = text;
      cell.hidden = hide;
      hide = false;
      cells.push_back(std::move(cell));
    };
    wxString question;

    while (wxmLine != end) {
      WXMCell *const last = cells.empty() ? nullptr : &cells.back();
      wxString thisLine = *wxmLine++;
      if (thisLine.StartsWith(wxS(" ")) && Headers.IsAnyMarker(thisLine.Mid(1)))
        thisLine = thisLine.Mid(1);
      WXMHeaderId headerId = Headers.LookupStart(thisLine);
      if (headerId == WXM_INVALID)
        if (auto fileEscaping = EscapingOfFile(thisLine))
          escaping = *fileEscaping;

      switch (headerId) {
        // Read hide tag
      case WXM_HIDE:
        hide = true;
        break;

        // Read title, section, subsection, subsubsection, heading5, heading6,
        // comment and an image's caption -- these need unescape() to reverse
        // EscapeWXMTextContent()'s write-side escaping (GH #1907).
      case WXM_TITLE:
      case WXM_SECTION:
      case WXM_SUBSECTION:
      case WXM_SUBSUBSECTION:
      case WXM_HEADING5:
      case WXM_HEADING6:
      case WXM_COMMENT:
      case WXM_CAPTION:
        addCell(GroupType(headerId), unescape(getLinesUntil(Headers.GetEnd(headerId))));
        break;

        // Read input -- must stay byte-identical to what was written (no
        // unescaping): a code cell's start/end markers are each a complete,
        // already-closed comment on their own line, so its content was
        // never inside an open comment and was never escaped on write
        // either (see EscapeWXMTextContent()'s callers) -- a plain Maxima
        // must be able to load() this file with zero wxMaxima-specific
        // decoding.
      case WXM_INPUT:
        addCell(GroupType(headerId), getLinesUntil(Headers.GetEnd(headerId)));
        break;
        // Same unescape()/byte-identical split as above, for the
        // hidden variants.
      case WXM_HIDDEN_TITLE:
      case WXM_HIDDEN_SECTION:
      case WXM_HIDDEN_SUBSECTION:
      case WXM_HIDDEN_SUBSUBSECTION:
      case WXM_HIDDEN_HEADING5:
      case WXM_HIDDEN_HEADING6:
      case WXM_HIDDEN_COMMENT:
      case WXM_HIDDEN_CAPTION:
        hide = true;
        addCell(GroupType(headerId - 128), unescape(getLinesUntil(Headers.GetEnd(headerId))));
        break;
      case WXM_HIDDEN_INPUT:
        hide = true;
        addCell(GroupType(headerId - 128), getLinesUntil(Headers.GetEnd(headerId)));
        break;

        // Read an image bitmap
      case WXM_IMAGE:
        if (wxmLine != end) { // Read the image type
          wxString const imgtype = *wxmLine++;
          auto ln = getLinesUntil(Headers.GetEnd(headerId));
          if (last && last->type == GC_TYPE_IMAGE) {
            last->hasImage = true;
            last->imageExtension = imgtype;
            last->image = wxBase64Decode(ln);
          }
        }
        break;

        // Read an answer. WXM_ANSWER's own start/end markers are both
        // self-closed single-line comments (like WXM_INPUT's); since GH #1907
        // the comment around the answers (KnownAnswersStart) is what keeps
        // Maxima from reading them, so they are escaped like a text cell.
      case WXM_ANSWER: {
        const wxString answer = unescape(getLinesUntil(Headers.GetEnd(headerId)));
        if (last && !question.empty()) {
          AddKnownAnswer(*last, question, answer);
          question.Clear();
        }
      } break;

        // Read a question -- see the WXM_ANSWER comment just above.
      case WXM_QUESTION:
        question = unescape(getLinesUntil(Headers.GetEnd(headerId)));
        break;

        // Read autoanswer tag
      case WXM_AUTOANSWER:
        if (last)
          last->autoAnswer = true;
        break;

        // Read a page break tag
      case WXM_PAGEBREAK: {
        WXMCell pagebreak;
        pagebreak.type = GC_TYPE_PAGEBREAK;
        cells.push_back(std::move(pagebreak));
      } break;

        // Read a folded tree and build it
      case WXM_FOLD: {
        std::vector<wxString> hiddenTree;
        auto const &endHeader = Headers.GetEnd(headerId);
        while (wxmLine != end && *wxmLine != endHeader)
          hiddenTree.push_back(*wxmLine++);

        // A fold marker with no preceding cell to attach the hidden tree to
        // (e.g. a .wxm/pasted text that opens with the fold marker) is dropped.
        if (last)
          last->folded = CellsFromWXM(hiddenTree, depth + 1, escaping);
      } break;

      case WXM_INVALID:
        // A line outside any marker belongs to the cell above, if it has an
        // editor (a page break has none).
        if (last && (last->type != GC_TYPE_PAGEBREAK)) {
          if (thisLine.Trim().IsEmpty())
            break;
          if (thisLine.StartsWith(wxS("/* Old versions of Maxima abort on loading files that end in a comment.")) ||
              thisLine.StartsWith(wxS("\"Created with wxMaxima ")) ||
              thisLine == WXMFirstLine ||
              thisLine.StartsWith(CreatedWithLinePrefix))
            break;

          if (!last->text.empty())
            last->text << '\n';
          last->text << thisLine;
        }
        break;
      case WXM_FOLD_END:
      case WXM_MAX:
        {}
      }
    }
    return cells;
  }

  std::unique_ptr<GroupCell> TreeFromWXMCells(const std::vector<WXMCell> &cells,
                                              Configuration *config) {
    CellListBuilder<GroupCell> tree;
    for (const auto &wxmCell : cells) {
      std::unique_ptr<GroupCell> cell;
      if (wxmCell.type == GC_TYPE_PAGEBREAK)
        cell = std::make_unique<GroupCell>(config, GC_TYPE_PAGEBREAK);
      else if (wxmCell.type == GC_TYPE_IMAGE) {
        cell = std::make_unique<GroupCell>(config, GC_TYPE_IMAGE);
        cell->GetEditable()->SetValue(wxmCell.text);
        if (wxmCell.hasImage)
          cell->SetOutput(std::make_unique<ImgCell>(cell.get(), config, wxmCell.image,
                                                    wxmCell.imageExtension));
      }
      else
        cell = std::make_unique<GroupCell>(config, wxmCell.type, wxmCell.text);
      if (wxmCell.hidden)
        cell->Hide(true);
      for (const auto &[question, answer] : wxmCell.knownAnswers)
        cell->SetAnswer(question, answer);
      if (wxmCell.autoAnswer)
        cell->SetAutoAnswer(true);
      if (!wxmCell.folded.empty())
        cell->HideTree(TreeFromWXMCells(wxmCell.folded, config));
      tree.Append(std::move(cell));
    }
  /* The warning from gcc is correct. But an old MacOs compiler errors out
     on correct code, here. */
#ifdef __GNUC__
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wredundant-move"
#endif
    return std::move(tree);
#ifdef __GNUC__
#pragma GCC diagnostic pop
#endif
  }

  std::unique_ptr<GroupCell> TreeFromWXM(const std::vector<wxString> &wxmLines,
                                         Configuration *config, int depth,
                                         TextEscaping escaping) {
    // Show a busy cursor while we read
    wxBusyCursor crs;
    return TreeFromWXMCells(CellsFromWXM(wxmLines, depth, escaping), config);
  }

  std::unique_ptr<GroupCell> ParseWXMFile(wxTextBuffer &text,
                                          Configuration *config) {
    std::vector<wxString> wxmLines;
    for (auto line = text.GetFirstLine();; line = text.GetNextLine()) {
      wxmLines.push_back(line);
      if (text.Eof())
        break;
    }

    return Format::TreeFromWXM(wxmLines, config);
  }

  std::unique_ptr<GroupCell> ParseMACContents(const wxString &macContents,
                                              Configuration *config) {
    wxString wxmLines;
    CellListBuilder<GroupCell> tree;
    auto const end = macContents.end();

    struct State {
      wxChar lastChar;
      wxString::const_iterator ch;
    };
    auto const readUntil = [end](wxString &line, State s, wxChar until) {
      while (s.ch != end) {
        wxChar c = *s.ch++;
        line += s.lastChar = c;
        if (c == until)
          break;
      }
      return s;
    };

    wxString line;
    for (State s{' ', macContents.begin()}; s.ch != macContents.end();) {
      wxChar c = *s.ch;
      // Handle comments
      if (s.lastChar == '/' && c == '*') {
        // Does the current line contain nothing but a comment?
        bool isCommentLine = false;
        wxString trimmed = line;
        trimmed.Trim(false);
        if (trimmed == wxS('/')) {
          isCommentLine = true;
          line = std::move(trimmed);
        }

        // Skip to the end of the comment. Maxima nests comments, and a
        // "/*" or "*/" uses up both of its characters (see
        // IsMaximaCommentBody()), so this has to do the same, or a comment
        // containing "/* ... */" or "/*/" would end in the wrong place.
        // The first pair found is the "/*" that got us here.
        int depth = 0;
        while (s.ch != macContents.end()) {
          wxChar ch = *s.ch++;
          line += ch;
          if (s.lastChar == wxS('/') && ch == wxS('*')) {
            depth++;
            s.lastChar = wxS(' ');
          } else if (s.lastChar == wxS('*') && ch == wxS('/')) {
            s.lastChar = wxS(' ');
            if (--depth == 0)
              break;
          } else
            s.lastChar = ch;
        }

        if (isCommentLine) {
          line.Trim(true);
          line.Trim(false);

          // Is this a comment from wxMaxima?
          if (line.StartsWith(wxS("/* [wxMaxima: "))) {
            // Add the rest of this comment block to the "line". Stop at EOF too:
            // readUntil() returns unchanged once the iterator reaches the end, so
            // a wxMaxima comment block with no matching " end   ] */" marker (a
            // truncated/corrupt .mac) would otherwise spin here forever.
            while (s.ch != end &&
                   !line.EndsWith(" end   ] */") &&
                   !line.EndsWith(" end   ] */\n")) {
              s = readUntil(line, s, '\n');
            }

            // If the last block was a caption block we need to read in the image
            // the caption was for, as well.
            if (line.StartsWith(Headers.GetStart(WXM_CAPTION))) {
              if (s.ch != macContents.end())
                line += s.lastChar = *s.ch++;

              s = readUntil(line, s, '\n');

              while (s.ch != end &&
                     !line.EndsWith(" end   ] */") &&
                     !line.EndsWith(" end   ] */\n")) {
                s = readUntil(line, s, '\n');
              }
            }

            // Add this array of lines to the block of wxm code we will interpret.
            wxmLines += line;
          } else {
            if (!wxmLines.IsEmpty()) {
              // Convert the comment block to an array of lines
              wxStringTokenizer tokenizer(wxmLines, "\n", wxTOKEN_RET_EMPTY);
              std::vector<wxString> commentLines;
              while (tokenizer.HasMoreTokens())
                commentLines.push_back(tokenizer.GetNextToken());

              // Interpret the comment block
              if (!tree.Append(TreeFromWXM(commentLines, config)))
                tree.Append(
                            std::make_unique<GroupCell>(config, GC_TYPE_TEXT, wxmLines));
              wxmLines.Clear();
            }
            if ((line.EndsWith(" */")) || (line.EndsWith("\n*/")))
              line.Truncate(line.length() - 3);
            else
              line.Truncate(line.length() - 2);

            if ((line.StartsWith("/* ")) || (line.StartsWith("/*\n")))
              line.erase(0, 3);
            else
              line.erase(0, 2);

            // A text that isn't one comment had word joiners inserted on
            // export (see TreeToWXM()).
            tree.Append(std::make_unique<GroupCell>(config, GC_TYPE_TEXT,
                                                    RemoveWordJoiners(line)));
          }
          line.clear();
        }
      }
      // Handle strings
      else if (c == '\"') {
        // Skip to the end of the string
        s = readUntil(line, s, '"');
      }
      // Handle escaped chars
      else if (c == '\\') {
        line += s.lastChar = c;
        ++s.ch;
      }
      // Handle all other chars
      else {
        line += c;

        // A line ending followed by a new line means: We want to insert a new
        // code cell.
        if ((s.lastChar == wxS('$') || s.lastChar == wxS(';')) &&
            (c == wxS('\n'))) {
          line.Trim(true);
          line.Trim(false);
          tree.Append(std::make_unique<GroupCell>(config, GC_TYPE_CODE, line));
          line.clear();
        }
        s.lastChar = c;
        ++s.ch;
      }
    }
    if (!wxmLines.IsEmpty()) {
      // Convert the comment block to an array of lines
      wxStringTokenizer tokenizer(wxmLines, "\n", wxTOKEN_RET_EMPTY);
      std::vector<wxString> commentLines;
      while (tokenizer.HasMoreTokens())
        commentLines.push_back(tokenizer.GetNextToken());

      // Interpret the comment block
      if (!tree.Append(TreeFromWXM(commentLines, config)))
        tree.Append(std::make_unique<GroupCell>(config, GC_TYPE_TEXT, wxmLines));
      wxmLines.Clear();
    }

    line.Trim(true);
    line.Trim(false);
    if (!line.empty())
      tree.Append(std::make_unique<GroupCell>(config, GC_TYPE_CODE, line));

  /* The warning from gcc is correct. But an old MacOs compiler errors out
     on correct code, here. */
#ifdef __GNUC__
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wredundant-move"
#endif
    return std::move(tree);
#ifdef __GNUC__
#pragma GCC diagnostic pop
#endif
  }

  std::unique_ptr<GroupCell> ParseMACFile(wxTextBuffer &text, bool xMaximaFile,
                                          Configuration *config) {
    bool input = true;
    wxString macContents;

    for (auto line = text.GetFirstLine();; line = text.GetNextLine()) {
      if (xMaximaFile) {
        // Detect output cells.
        if (line.StartsWith(wxS("(%o")))
          input = false;

        if (line.StartsWith(wxS("(%i"))) {
          int end = line.Find(wxS(")"));
          if (end > 0) {
            line = line.Right(line.Length() - end - 2);
            input = true;
          }
        }
      }

      if (input)
        macContents << line << wxS('\n');

      if (text.Eof())
        break;
    }

    return Format::ParseMACContents(macContents, config);
  }

} // namespace Format
const wxString Format::m_emptyString;
