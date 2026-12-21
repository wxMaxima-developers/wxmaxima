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
  Character formatting (bold, italic, superscript, ...) of the text in a text
  cell (GH #492).

  Everything here is a pure function of strings and vectors, needing neither a
  cell nor a GUI, so that it can be tested on its own.

  <b>The model</b>: one Format per character of the cell's text, stored in a
  vector indexed exactly like the wxString it describes. An empty vector means
  "no formatting at all", which is what every cell that never had any carries,
  so plain cells pay nothing.

  <b>How it is saved</b>: .wxmx stores a text cell as one \c \<line\> element
  per line. Formatting goes into attributes of those elements, one per
  format, each a list of half-open ranges counted in Unicode code points from
  the start of the line:

      <line bold="0-4,10-12" italic="6-9">Bold, italic and bold</line>

  This is not a pretty format, but it is the one older wxMaxima versions can
  read: they take the element's text and never look at its attributes, so they
  show the text unformatted instead of losing any of it. Inline tags
  (\c \<b\>, \c \<i\>, ...) would have been nicer, but an older version reading
  \c \<line\>a \<b\>b\</b\> c\</line\> keeps only the "a ".

  ReadLine() nevertheless understands such inline tags too, so a future
  version can switch to them: \c \<b\>/\c \<strong\>, \c \<i\>/\c \<em\>,
  \c \<u\>, \c \<s\>/\c \<strike\>/\c \<del\>, \c \<sup\> and \c \<sub\> set
  the matching format, a \c color or CSS \c style attribute (as in
  <code>\<span style="color:#c00000"\></code> or
  <code>\<font color="red"\></code>) the text colour, and any other tag is
  read as if it weren't there - its text is kept, only the formatting it
  stands for is lost.

  <b>Text colour</b> is part of a character's Format, too: the flag HasColor
  plus the colour itself in the upper 24 bits (see WithColor()). A character
  without HasColor is drawn in the colour of the cell's style, which is what
  follows the light/dark colour scheme; a chosen colour is drawn as it is.
  It is saved as one attribute listing each range together with its colour:

      <line color="0-4:#c00000,6-9:#0000ff">Red, blue and plain</line>

*/

#ifndef TEXTFORMAT_H
#define TEXTFORMAT_H

#include <cstdint>
#include <cstddef>
#include <vector>
#include <wx/string.h>

class wxXmlNode;

namespace TextFormat {

/*! The formatting of one character: a combination of the flags below.

  The lowest byte holds the flags; the upper 24 bits hold the text colour as
  0xRRGGBB, which only counts if HasColor is set (see WithColor()).
*/
using Format = std::uint32_t;

enum : Format {
  None = 0,
  Bold = 1,
  Italic = 2,
  Underline = 4,
  Strikethrough = 8,
  //! Smaller, and raised above the baseline
  Superscript = 16,
  //! Smaller, and lowered below the baseline
  Subscript = 32,
  //! The character has a colour of its own, see ColorOf()
  HasColor = 128
};

//! The bits that hold the text colour and say whether there is one
constexpr Format ColorBits = 0xFFFFFF00u | HasColor;

//! Does this character have a colour of its own?
constexpr bool IsColored(Format format) { return (format & HasColor) != 0; }

//! The colour of a character as 0xRRGGBB; only meaningful if IsColored().
constexpr std::uint32_t ColorOf(Format format) { return format >> 8; }

//! format, drawn in the colour rgb (0xRRGGBB) instead of the style's one
constexpr Format WithColor(Format format, std::uint32_t rgb) {
  return static_cast<Format>((format & ~ColorBits) | HasColor | ((rgb & 0xFFFFFFu) << 8));
}

//! format, drawn in the colour of the cell's style again
constexpr Format WithoutColor(Format format) {
  return static_cast<Format>(format & ~ColorBits);
}

//! The colour rgb (0xRRGGBB) written the way HTML, CSS and .wxmx write it: "#rrggbb"
wxString ColorToString(std::uint32_t rgb);

/*! Parse a colour the way CSS writes it.

  Understands "#rgb", "#rrggbb", "rgb(r, g, b)" (also with percentages) and
  the basic named colours of HTML 4 plus orange.
  \return false if text is none of these.
*/
bool ParseColor(const wxString &text, std::uint32_t &rgb);

//! The flags that change a character's width, and therefore the font it is
//! measured and drawn with. Underline and strikethrough are lines drawn on top.
constexpr Format WidthAffecting = Bold | Italic | Superscript | Subscript;

//! How many different fonts the WidthAffecting flags can ask for
constexpr std::size_t FontVariants = 16;

//! A number below FontVariants that tells the fonts the WidthAffecting flags
//! ask for apart.
constexpr std::size_t FontIndex(Format format) {
  return static_cast<std::size_t>((format & (Bold | Italic)) |
                                  ((format & (Superscript | Subscript)) >> 2));
}

//! The flags that move a character up or down. A character is never both.
constexpr Format VerticalPosition = Superscript | Subscript;

/*! The format that results from switching flag on in format.

  Superscript and subscript exclude each other: switching one on switches the
  other off.
*/
constexpr Format WithFlag(Format format, Format flag) {
  if (flag & VerticalPosition)
    format &= static_cast<Format>(~VerticalPosition);
  return static_cast<Format>(format | flag);
}

//! One Format per character, indexed like the text it belongs to; empty = plain.
using Formats = std::vector<Format>;

//! Does this formatting vector describe plain text?
bool IsPlain(const Formats &formats);

//! The format of character pos, None past the end (or for plain text).
inline Format At(const Formats &formats, std::size_t pos) {
  return (pos < formats.size()) ? formats[pos] : Format(None);
}

/*! The format a character typed at pos gets.

  The one of the character before it, as in any word processor (typing at the
  end of a bold word continues it in bold) - unless there is none on the same
  line, in which case the character after it decides.
*/
Format FormatForInsertionAt(const wxString &text, const Formats &formats,
                            std::size_t pos);

/*! The formatting of newText, given that it came from oldText by editing.

  Finds which characters of newText already existed in oldText and lets them
  keep their format; characters that are new take the format of the
  character(s) they replaced, or else of the one before them (as in any word
  processor, typing at the end of a bold word continues it in bold).

  One contiguous edit - typing, deleting, pasting, replacing a selection -
  is mapped exactly via the common prefix and suffix. Several separate edits
  at once (a "replace all", indenting several lines) are mapped by a
  longest-common-subsequence diff of the part that changed, which is
  bounded in size; past that bound the changed part keeps its formats by
  position.

  \param pendingPos, pendingFormat If hasPending and the edit was a pure
         insertion at pendingPos, the inserted characters get pendingFormat:
         that is what pressing "bold" with nothing selected and then typing
         does.
  \return the new formatting, empty if it is plain.
*/
Formats Reconcile(const wxString &oldText, const Formats &oldFormats,
                  const wxString &newText, bool hasPending = false,
                  std::size_t pendingPos = 0, Format pendingFormat = None);

//! A stretch of text whose characters all have the same format
struct Run {
  //! The index of its first character
  std::size_t start;
  //! The index after its last character
  std::size_t end;
  Format format;
};

/*! Splits [start, end) of text into runs of equally formatted characters.

  For the formats of other programs (RTF, HTML), which switch formatting on
  and off around runs of text rather than storing one format per character.
  A hard line break ('\n') is always a run of its own and never formatted,
  so a run never spans two paragraphs: RTF and HTML both end a paragraph in
  a way that doesn't nest in a formatting group.
*/
std::vector<Run> Runs(const wxString &text, const Formats &formats,
                      std::size_t start, std::size_t end);

/*! The attributes that store the formatting of [lineStart, lineEnd) of text.

  \return a string like <code> bold="0-4" italic="2-3"</code> (with a leading
          space), or an empty one if that line is plain.
*/
wxString LineAttributes(const wxString &text, const Formats &formats,
                        std::size_t lineStart, std::size_t lineEnd);

/*! Append the text and formatting of a \c \<line\> element.

  \param line    The \c \<line\> element.
  \param text    The line's text is appended to it.
  \param formats Receives one format per appended character. Resized to
                 match text first, so it may be passed empty.
  \param unknownAttributes If not null, receives every attribute of \c line
                 this version doesn't understand, serialized as
                 <code> name="value"</code>, so a newer version's formatting
                 survives being opened and saved by this one.
*/
void ReadLine(const wxXmlNode *line, wxString &text, Formats &formats,
              wxString *unknownAttributes = nullptr);

/*! The text and formatting of an HTML fragment other programs put on the
    clipboard.

  Lenient, as clipboard HTML is rarely well-formed XML: unclosed \<br\>,
  \<meta\> or \<p\>, entities like \&nbsp;, a Windows CF_HTML header.
  Reads what is inside \<body\>, or else between the
  \<!--StartFragment--\> and \<!--EndFragment--\> markers, if there are
  any. Understands the elements FlagForTag() knows and the CSS a
  \<span\> or any other element carries in its style attribute
  (font-weight, font-style, text-decoration, vertical-align, color), which
  is how Google Docs and Word mark their formatting - including switching a
  format off again, as Google Docs wraps a whole copy in
  \<b style="font-weight:normal"\> - and the color attribute of a
  \<font\>. Black text is read as text in the default colour: those
  programs mark nearly everything as black, which would be unreadable once
  the worksheet is shown in dark mode. Whitespace collapses as a browser
  collapses it; \<br\> and the end of a paragraph, heading, list item, table
  row or \<div\> make a line break; \<script\>, \<style\> and \<head\>
  are skipped.

  \param formats Receives one format per character of text.
*/
void ReadHTML(const wxString &html, wxString &text, Formats &formats);

/*! Parse a range list like "0-4,10-12" (half-open, in code points).

  Malformed entries are skipped. Exposed for the tests.
*/
std::vector<std::pair<std::size_t, std::size_t>> ParseRanges(const wxString &ranges);

//! A range of characters, counted in code points, and the colour it has
struct ColorRange {
  std::size_t start;
  std::size_t end;
  std::uint32_t rgb;
};

/*! Parse a colour range list like "0-4:#c00000,6-9:#0000ff".

  Malformed entries are skipped. Exposed for the tests.
*/
std::vector<ColorRange> ParseColorRanges(const wxString &ranges);

//! How many Unicode code points text[0, index) holds - which differs from
//! index where wxString stores UTF-16 (MS Windows) and the text contains a
//! character outside the Basic Multilingual Plane.
std::size_t CodePointsBefore(const wxString &text, std::size_t start, std::size_t index);

//! The wxString index of the codePoints'th code point after start.
std::size_t IndexOfCodePoint(const wxString &text, std::size_t start,
                             std::size_t codePoints);
} // namespace TextFormat

#endif // TEXTFORMAT_H
