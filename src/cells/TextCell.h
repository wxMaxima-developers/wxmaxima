// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2014-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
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

#ifndef TEXTCELL_H
#define TEXTCELL_H

#include <wx/regex.h>
#include "Cell.h"
#include "UrlDetection.h"
#include <vector>

/*! A Text cell

  Everything on the worksheet that is composed of characters with the exception
  of input cells: Input cells are handled by EditorCell instead.
*/
// 304 bytes <- 744 bytes
// cppcheck-suppress ctuOneDefinitionRuleViolation
class TextCell : public Cell
{
public:
  TextCell(GroupCell *group, Configuration *config, const wxString &text = {}, TextStyle style = TS_FUNCTION);
  TextCell(GroupCell *group, const TextCell &cell);
  ~TextCell() override = default;
  const CellTypeInfo &GetInfo() override;
  std::unique_ptr<Cell> Copy(GroupCell *group) const override;

  AFontSize GetScaledTextSize() const;

  void SetStyle(TextStyle style) override;

  //! Set the text contained in this cell
  void SetValue(const wxString &text) override;

  void Recalculate(const AFontSize fontsize) const override;

  using Cell::SetCurrentPoint;
  void SetCurrentPoint(wxPoint point) const override;
  void Draw(wxDC *dc, wxDC *antialiassingDC) override;
  const wxFont &GetFont(AFontSize fontsize) const {
    return m_configuration->GetStyle(GetTextStyle())->GetFont(fontsize);
  }
  //cppcheck-suppress functionConst
  void SetFont(wxDC *dc, AFontSize fontsize) const;

  wxCoord GetWidthAtLineBreak() const override;

  /*! Calling this function signals that the "(" this cell ends in isn't part of the function name

    The "(" is the opening parenthesis of a function instead.
  */
  void DontEscapeOpeningParenthesis() { m_dontEscapeOpeningParenthesis = true; }

  wxString ToMatlab() const override;
  wxString ToMathML() const override;
  wxString ToOMML() const override;
  wxString ToRTF() const override;
  wxString ToString() const override;
  const wxString GetDisplayedString() const override {return m_displayedText;}
  wxString ToTeX() const override;
  wxString ToTypst() const override;
  wxString ToXML() const override;

  bool IsOperator() const override;

  const wxString &GetValue() const override { return m_text; }

  wxString GetGreekStringTeX() const;

  wxString GetSymbolTeX() const;

  wxString GetGreekStringUnicode() const;

  wxString GetSymbolUnicode(bool keepPercent) const;

  bool IsShortNum() const override;

  void SetType(CellType type) override;

  void SetAltCopyText(const wxString &text) override {m_altCopyText = text;}

  void SetPromptTooltip(bool use) { m_promptTooltip = use; }

  /*! Mark this cell as the continuation of the text in the cell before it.

    A long line of text Maxima sends is split into one cell per piece it may be
    broken into lines between (see wxm::SplitAtTextBreaks()), as the worksheet
    only breaks lines between cells. For such a line to look as if it were a
    single cell as long as it fits into the window
    - there is no padding between a cell and its continuation, and
    - a continuation doesn't start a new line, even in the ASCII-maths style,
      every other cell of which does.
  */
  void SetTextContinuation(bool continuation);
  bool IsTextContinuation() const override { return m_textContinuation; }

  /*! Show the text exactly as it was given

    Without this a cell replaces some texts by symbols as it displays them:
    "inf" by ∞, "->" by an arrow, "not" by ¬, ... A line of a string a
    MatrCell wrapped (see MatrCell::WrapStrings()) is a piece of text that was
    displayed already, and a line that happens to read "not" must stay
    "not".
  */
  void ShowVerbatim();

  /*! How wide this cell would be if it held only this text, padding included

    Measured the way Recalculate() measures the cell's own text, in the font
    of the last layout, so the cell must have been laid out before.
  */
  wxCoord WidthOfText(const wxString &text) const;

  /*! The link drawn at point, if any (GH #2396).

    A string Maxima prints -- print("See https://...") or an error message
    naming a web page -- shows its http://, https:// and mailto: addresses as
    links, just as a text cell does. Free for a cell without links, which is
    known from the moment its text is set.
  */
  wxString GetLinkAt(wxPoint point) override;

  /*! \name Selecting some of the characters of a text cell (GH #825)

    A mouse drag inside text Maxima printed -- a message, an error, a
    warning, a string -- selects characters rather than whole cells, see
    Worksheet::SelectOutputText(). The positions are indices between the
    characters of the text as it is displayed (GetDisplayedString()), from 0
    (before the first one) to its length (after the last one).
    @{
  */
  /*! Can a drag select only some of this cell's characters?

    True for text, not maths: the styles of messages, errors, warnings,
    ASCII-art and strings. A drag over maths still selects whole cells.
  */
  bool AllowsCharacterSelection() const;
  //! The length of the displayed text: the position after its last character
  std::size_t DisplayedLength() const { return m_displayedText.Length(); }
  /*! The position between two characters nearest to x

    A point left of the text gives 0, right of it the length: a drag that
    goes past the end of a line still selects up to its end.
  */
  std::size_t CharacterIndexAt(wxCoord x) const;
  /*! The x coordinate of a position between two characters

    Measured run by run, the way Draw() paints the text (links are drawn
    separately), so a selection's edges sit where the glyphs are.
  */
  wxCoord CharacterX(std::size_t index) const;
  //! Where the characters [from, to) are drawn
  wxRect CharacterRect(std::size_t from, std::size_t to) const;
  /*! The characters [from, to) as text to copy

    What is displayed, with the substitutions UpdateDisplayedText() makes
    undone the way ToString() undoes them (the minus sign, arrows). Unlike
    ToString() this adds no quotes around a string and no line ending: the
    characters, nothing else.
  */
  wxString CharactersToString(std::size_t from, std::size_t to) const;
  //! @}

protected:
  /*! The text the exporters start from

    Unlike ToString() never empty just because the cell is shown as other cells:
    the exporters don't follow the screen's line breaks.
  */
  virtual wxString TextForExport() const { return ToString(); }
  mutable wxString m_altCopyText;
  //! Returns the XML flags this cell needs in wxMathML
  wxString GetXMLFlags() const override;
  //! The text we actually display depends on many factors, unfortunately
  virtual void UpdateDisplayedText() const;
  /*! The links in m_displayedText.

    Only those also found in m_text verbatim count: UpdateDisplayedText()
    replaces "->" by an arrow, and a link has to open what Maxima printed,
    not what it looks like on screen.
  */
  std::vector<wxm::UrlSpan> LinkSpans() const;

  /*! Recomputes m_digitGroupGaps for m_displayedText (GH #192).

    Leaves them empty unless this is a number (TS_NUMBER) and
    Configuration::DigitGrouping() is on.
  */
  void UpdateDigitGroupGaps() const;
  //! The width of one digit-group gap at this cell's font size
  wxCoord DigitGroupGapWidth() const;
  /*! Draws text, the first text.Length() characters of m_displayedText, with
    the digit-group gaps that fall into it -- or, if dc is only being measured
    with (draw = false), just returns the width that would take.

    The groups are measured one at a time, the way they are drawn, so that
    the width Recalculate() reserves is exactly the width Draw() needs.
    dc has to have the cell's font set already.
  */
  wxCoord DrawGroupedDigits(wxDC *dc, const wxString &text, wxCoord x,
                            wxCoord y, bool draw) const;
  /*! Where in m_displayedText Draw() leaves a gap between two digit groups.

    Indices before which the gap goes, see wxm::DigitGroupGaps(). The text
    itself never contains these gaps, so copying, saving and exporting the
    cell is unaffected.
  */
  mutable std::vector<size_t> m_digitGroupGaps;
  /*! Walks m_displayedText as Draw() paints it: plain runs and links.

    func(text, x, width, isLink) is called for each run from left to right,
    x being where the run starts. Draw() and GetLinkAt() both use this, so
    what is painted as a link and what is found under the pointer can't
    disagree.
  */
  template <typename RunFunc> void WalkTextRuns(wxDC *dc, wxCoord x, RunFunc &&func) const;
  //! Update the tooltip for this cell
  void UpdateToolTip();
  const wxString &GetAltCopyText() const override { return m_altCopyText; }

  void FontsChanged() const override
    {
      m_sizeCache.clear();
    }

  enum TextIndex : int8_t
  {
    noText,
    cellText,
    userLabelText,
    numberStart,
    ellipsis,
    numberEnd
  };

  struct SizeEntry {
    wxSize textSize;
    AFontSize fontSize;
    TextIndex index = cellText;
    SizeEntry(wxSize textSize, AFontSize fontSize, TextIndex index) :
      textSize(textSize), fontSize(fontSize), index(index) {}
    SizeEntry() = default;
  };

  wxSize CalculateTextSize(wxDC *dc, const wxString &text, TextCell::TextIndex const index) const;
  //! CalculateTextSize() in a font the DC may not have selected; leaves the DC's font undefined
  wxSize CalculateTextSize(wxDC *dc, const wxFont &font, const wxString &text,
                           TextCell::TextIndex const index) const;

  static wxRegEx m_unescapeRegEx;
  static wxRegEx m_roundingErrorRegEx1;
  static wxRegEx m_roundingErrorRegEx2;
  static wxRegEx m_roundingErrorRegEx3;
  static wxRegEx m_roundingErrorRegEx4;

//** Large objects (120 bytes)
//**
  //! The text we keep inside this cell
  wxString m_text;
  //! The text we display: We might want to convert some characters or do similar things
  mutable wxString m_displayedText;
  mutable std::vector<SizeEntry> m_sizeCache;
  //! The width this cell has if it is at a line break, see GetWidthAtLineBreak()
  mutable wxCoord m_widthAtLineBreak = 0;

//** Bitfield objects (1 bytes)
//**
  //! Is an ending "(" of a function name the opening parenthesis of the function?
  bool m_dontEscapeOpeningParenthesis : 1 = false;
  //! Default to a special tooltip for prompts?
  bool m_promptTooltip : 1 = false;
  //! Does m_displayedText contain a link? Keeps Draw() a single DrawText() if not.
  mutable bool m_hasLinks : 1 = false;
  //! Does this cell continue the text of the cell before it? See SetTextContinuation().
  bool m_textContinuation : 1 = false;
  //! Is the text displayed exactly as it is? See ShowVerbatim().
  bool m_verbatim : 1 = false;

  //! The space left of the text: none if we continue the cell before us.
  wxCoord LeftPadding() const;
  //! The space right of the text: none if the next cell continues our text.
  wxCoord RightPadding() const;
};

#endif // TEXTCELL_H
