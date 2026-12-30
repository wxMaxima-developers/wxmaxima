// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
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

/*! \file
  This file defines the class TextCell

  TextCell is the Cell type that is used in order to display text that is
  contained in maxima's output.
*/

#include "TextCell.h"
#include <unordered_map>
#include <wx/hashmap.h>
#include "CellImpl.h"
#include "DigitGrouping.h"
#include "StringUtils.h"
#include "TypstMarkup.h"
#include <wx/config.h>
#include <unordered_set>

TextCell::TextCell(GroupCell *group, Configuration *config,
                   const wxString &text, TextStyle style)
  : Cell(group, config)
{
  switch (style) {
  case TS_MATH:
  case TS_VARIABLE:
  case TS_NUMBER:
  case TS_FUNCTION:
  case TS_SPECIAL_CONSTANT:
  case TS_GREEK_CONSTANT:
  case TS_STRING:
    m_type = MC_TYPE_TEXT;
    break;
  case TS_CODE_DEFAULT:
    m_type = MC_TYPE_INPUT;
    break;
  case TS_MAIN_PROMPT:
    m_type = MC_TYPE_MAIN_PROMPT;
    break;
  case TS_OTHER_PROMPT:
    m_type = MC_TYPE_PROMPT;
    break;
  case TS_LABEL:
  case TS_USERLABEL:
    m_type = MC_TYPE_LABEL;
    break;
  case TS_HIGHLIGHT:
    m_type = MC_TYPE_TEXT;
    break;
  case TS_WARNING:
    m_type = MC_TYPE_WARNING;
    break;
  case TS_ASCIIMATHS:
    m_type = MC_TYPE_ASCIIMATHS;
    break;
  case TS_ERROR:
    m_type = MC_TYPE_ERROR;
    break;
  case TS_TEXT:
    m_type = MC_TYPE_TEXT;
    break;
  case TS_HEADING6:
    m_type = MC_TYPE_HEADING6;
    break;
  case TS_HEADING5:
    m_type = MC_TYPE_HEADING5;
    break;
  case TS_SUBSUBSECTION:
    m_type = MC_TYPE_SUBSUBSECTION;
    break;
  case TS_SUBSECTION:
    m_type = MC_TYPE_SUBSECTION;
    break;
  case TS_SECTION:
    m_type = MC_TYPE_SECTION;
    break;
  case TS_TITLE:
    m_type = MC_TYPE_TITLE;
    break;
  case TS_OPERATOR:
    m_type = MC_TYPE_TEXT;
    break;
  default:
    wxLogMessage(_("Unexpected text style %li for TextCell"), static_cast<long>(style));
    m_type = MC_TYPE_TITLE;
  }
  TextCell::SetStyle(style);
  TextCell::SetValue(text);
}

TextCell::TextCell(GroupCell *group, const TextCell &cell)
  : TextCell(group, cell.m_configuration, cell.m_text, cell.GetTextStyle()) {
  CopyCommonData(cell);
  SetBigSkip(cell.HasBigSkip());
  SetHighlight(cell.GetHighlight());
  m_dontEscapeOpeningParenthesis = cell.m_dontEscapeOpeningParenthesis;
  m_textContinuation = cell.m_textContinuation;
  m_altCopyText = cell.m_altCopyText;
  if (cell.m_verbatim)
    ShowVerbatim();
}

void TextCell::SetTextContinuation(bool continuation) {
  if (m_textContinuation == continuation)
    return;
  m_textContinuation = continuation;
  ResetSize();
}

wxCoord TextCell::LeftPadding() const {
  // ASCII maths is drawn without a left padding; its width still contains
  // one, which ends up right of the text.
  if (m_textContinuation || (GetTextStyle() == TS_ASCIIMATHS))
    return 0;
  return MC_TEXT_PADDING;
}

wxCoord TextCell::RightPadding() const {
  if (GetNext() && GetNext()->IsTextContinuation())
    return 0;
  if (GetTextStyle() == TS_ASCIIMATHS)
    return 2 * MC_TEXT_PADDING;
  return MC_TEXT_PADDING;
}

DEFINE_CELL(TextCell)

void TextCell::ShowVerbatim() {
  m_verbatim = true;
  UpdateDisplayedText();
}

wxCoord TextCell::WidthOfText(const wxString &text) const {
  if (text.empty())
    return LeftPadding() + RightPadding();
  return m_configuration->TextExtent(m_configuration->GetRecalcDC(),
                                     GetFont(m_fontSize_Scaled), text).GetWidth() +
    LeftPadding() + RightPadding();
}

void TextCell::SetCurrentPoint(wxPoint point) const {
  Cell::SetCurrentPoint(point);
}

void TextCell::SetStyle(TextStyle style) {
  m_sizeCache.clear();
  Cell::SetStyle(style);
  if ((m_text == wxS("gamma")) && (GetTextStyle() == TS_FUNCTION))
    m_displayedText = wxS("\u0393");
  if ((m_text == wxS("psi")) && (GetTextStyle() == TS_FUNCTION))
    m_displayedText = wxS("\u03A8");
  if ((style == TS_LABEL) || (style == TS_USERLABEL) || (style == TS_MAIN_PROMPT))
    ForceBreakLine();
  ResetSize();
}

void TextCell::SetType(CellType type) {
  m_sizeCache.clear();
  Cell::SetType(type);
}

void TextCell::UpdateToolTip() {
  if (m_promptTooltip)
    SetToolTip(_("Most questions can be avoided using the assume() and the "
                 "declare() command. If that isn't possible the \"Automatically "
                 "answer questions\" button makes wxMaxima automatically fill in "
                 "all answers it still remembers from a previous run."));

  if (m_text.empty())
    return;

  auto const &c_text = m_text;

  if (GetTextStyle() == TS_VARIABLE) {
    if (m_text == wxS("pnz"))
      SetToolTip(_(
                   "Either positive, negative or zero.\n"
                   "Normally the result of sign() if the sign cannot be determined."));

    else if (m_text == wxS("pz"))
      SetToolTip(_("Either positive or zero.\n"
                   "A possible result of sign()."));

    else if (m_text == wxS("nz"))
      SetToolTip(_("Either negative or zero.\n"
                   "A possible result of sign()."));

    else if (m_text == wxS("und"))
      SetToolTip(_("The result was undefined."));
    else if (m_text == wxS("ind"))
      SetToolTip(_("The result was indefinite, which might be infinity, both "
                   "plus or minus infinity or something additionally "
                   "potentially involving a complex infinity."));
    else if (m_text == wxS("zeroa"))
      SetToolTip(_("Infinitesimal above zero."));
    else if (m_text == wxS("zerob"))
      SetToolTip(_("Infinitesimal below zero."));
    else if (m_text == wxS("inf"))
      SetToolTip(&S_("+∞."));
    else if (m_text == wxS("infinity"))
      SetToolTip(_("Complex infinity."));
    else if (m_text == wxS("minf"))
      SetToolTip(&S_("-∞."));
    else if (m_text.StartsWith(S_("%r"))) {
      if (std::all_of(std::next(c_text.begin(), 2), c_text.end(), wxIsdigit))
        SetToolTip(_("A variable that can be assigned a number to.\n"
                     "Often used by solve() and algsys(), if there is an "
                     "infinite number of results."));
    } else if (m_text.StartsWith(S_("%i"))) {
      if (std::all_of(std::next(c_text.begin(), 2), c_text.end(), wxIsdigit))
        SetToolTip(_("An integration constant."));
    }
  }

  else if (GetTextStyle() == TS_NUMBER) {
    // Only a float can show a rounding error, and all four patterns need its
    // decimal point: integers, the most common numbers, skip the regexes.
    if (m_text.Contains(wxS('.')) &&
        ((m_roundingErrorRegEx1.Matches(m_text)) ||
        (m_roundingErrorRegEx2.Matches(m_text)) ||
        (m_roundingErrorRegEx3.Matches(m_text)) ||
        (m_roundingErrorRegEx4.Matches(m_text))))
      SetToolTip(_(
                   "As calculating 0.1^12 demonstrates maxima by default doesn't tend "
                   "to "
                   "hide what looks like being the small error using floating-point "
                   "numbers introduces.\n"
                   "If this seems to be the case here the error can be avoided by using "
                   "exact numbers like 1/10, 1*10^-1 or rat(.1).\n"
                   "It also can be hidden by setting fpprintprec to an appropriate "
                   "value. "
                   "But be aware in this case that even small errors can add up."));
  }

  // Every message explained below is a sentence, so it contains a space. The
  // single words, numbers and operators nearly every cell holds skip the two
  // dozen comparisons: this runs for each cell Maxima sends. A new pattern
  // without a space would need this test changed.
  else if (m_text.Contains(wxS(' '))) {
    if (m_text.Contains(S_("LINE SEARCH FAILED. SEE")) ||
        m_text.Contains(S_("DOCUMENTATION OF ROUTINE MCSRCH")) ||
        m_text.Contains(S_("ERROR RETURN OF LINE SEARCH:")) ||
        m_text.Contains(
                        S_("POSSIBLE CAUSES: FUNCTION OR GRADIENT ARE INCORRECT")))
      SetToolTip(_("This message can appear when trying to numerically find an optimum. "
                   "In this case it might indicate that a starting point lies in a "
                   "local "
                   "optimum that fits the data best if one parameter is increased to "
                   "infinity or decreased to -infinity. It also can indicate that an "
                   "attempt was made to fit data to an equation that actually matches "
                   "the data best if one parameter is set to +/- infinity."));

    else if (m_text.StartsWith(S_("incorrect syntax")) &&
             m_text.Contains(S_("is not an infix operator")))
      SetToolTip(_("A command or number wasn't preceded by a \":\", a \"$\", a "
                   "\";\" or a \",\".\n"
                   "Most probable cause: A missing comma between two list items."));
    else if (m_text.StartsWith(S_("incorrect syntax")) &&
             m_text.Contains(S_("Found LOGICAL expression where ALGEBRAIC "
                                "expression expected")))
      SetToolTip(_("Most probable cause: A dot instead a comma between two "
                   "list items containing assignments."));
    else if (m_text.StartsWith(S_("incorrect syntax")) &&
             m_text.Contains(S_("is not a prefix operator")))
      SetToolTip(_("Most probable cause: Two commas or similar separators in a row."));
    else if (m_text.Contains(S_("Illegal use of delimiter")))
      SetToolTip(_("Most probable cause: an operator was directly followed "
                     "by a closing parenthesis."));
    else if (m_text.StartsWith(
                               S_("find_root: function has same sign at endpoints: ")))
      SetToolTip(_("Maxima tried to find out where between two points a curve crosses "
                   "the zero line. Since the curve is on the same side of the zero line "
                   "in both points its algorithms fails here. Set find_root_error to "
                   "false if you want it to return false instead of an error."));
    else if (m_text.StartsWith(S_("part: fell off the end.")))
      SetToolTip(_("part() or the [] operator was used in order to extract "
                   "the nth element "
                   "of something that was less than n elements long."));
    else if (m_text.StartsWith(S_("rest: fell off the end.")))
      SetToolTip(_("rest() tried to drop more entries from a list than the "
                   "list was long."));
    else if (m_text.StartsWith(S_("assignment: cannot assign to")))
      SetToolTip(_("The value of few special variables is assigned by Maxima and "
                   "cannot be changed by the user. Also a few constructs aren't "
                   "variable names and therefore cannot be written to."));
    else if (m_text.StartsWith(S_("rat: replaced ")))
      SetToolTip(_("Normally computers use floating-point numbers that can be handled "
                   "incredibly fast while being accurate to dozens of digits. "
                   "They will, though, introduce a small error into some common "
                   "numbers. "
                   "For example 0.1 is represented as "
                   "3602879701896397/36028797018963968.\n"
                   "As mathematics is based on the fact that numbers that are exactly "
                   "equal cancel each other out small errors can quickly add up to big "
                   "errors "
                   "(see Wilkinson's Polynomials or Rump's Polynomials). Some maxima "
                   "commands therefore use rat() in order to automatically convert "
                   "floats to "
                   "exact numbers (like 1/10 or sqrt(2)/2) where floating-point errors "
                   "might "
                   "add up.\n\n"
                   "This error message doesn't occur if exact numbers (1/10 instead of "
                   "0.1) "
                   "are used.\n"
                   "The info that numbers have automatically been converted can be "
                   "suppressed "
                   "by setting ratprint to false."));
    else if (m_text.StartsWith(S_("desolve: can't handle this case.")))
      SetToolTip(_("The list of time-dependent variables to solve to doesn't match "
                   "the time-dependent variables the list of dgls contains."));
    else if (m_text.StartsWith(
                               S_("expt: undefined: 0 to a negative exponent.")))
      SetToolTip(_("Division by 0."));
    else if (m_text.StartsWith(
                               S_("Refusing to factor polynomial")))
      SetToolTip(_("This warning can be deactivated by setting factor_max_degree_print_warning to false."));
    else if (m_text.StartsWith(S_("incorrect syntax: parser: incomplete "
                                  "number; missing exponent?")))
      SetToolTip(_("Might also indicate a missing multiplication sign (\"*\")."));
    else if (m_text.Contains(S_("arithmetic error DIVISION-BY-ZERO signalled")))
      SetToolTip(_("Besides a division by 0 the reason for this error message can be a "
                   "calculation that returns +/-infinity."));
    else if (m_text.Contains(S_("isn't in the domain of")))
      SetToolTip(_("Most probable cause: A function was called with a "
                   "parameter that causes "
                   "it to return infinity and/or -infinity."));
    else if (m_text.StartsWith(S_("Only symbols can be bound")))
      SetToolTip(_("This error message is most probably caused by a try to assign "
                   "a value to a number instead of a variable name.\n"
                   "One probable cause is using a variable that already has a numeric "
                   "value as a loop counter."));
    else if (m_text.StartsWith(
                               S_("append: operators of arguments must all be the same.")))
      SetToolTip(_("Most probably it was attempted to append something to a list "
                   "that isn't a list.\n"
                   "Enclosing the new element for the list in brackets ([]) "
                   "converts it to a list and makes it appendable."));
    else if (m_text.Contains(S_("matrix: all rows must be the same length")))
      SetToolTip(_("Might be caused by reading an csv file with an empty last line:\n"
                   "Technically that line can be described as having the length 0 "
                   "which differs from the other lines of this file."));
    else if (m_text.Contains(S_("expected a polynomial")))
      SetToolTip(_("If the thing maxima complains about actually looks like a "
                   "polynomial "
                   "you can try running it through ratdisrep() in order to fix that "
                   "problem."));
    else if (m_text.Contains(S_("Control stack exhausted")))
      SetToolTip(_("Often caused by recursive function calls. Some lisps "
                   "allow increasing "
                   "the control stack size using command-line arguments."));
    else if (m_text.Contains(S_(": invalid index")))
      SetToolTip(_("The [] or the part() command tried to access a list or matrix "
                   "element that doesn't exist."));
    else if (m_text.StartsWith(
                               S_("apply: subscript must be an integer; found:")))
      SetToolTip(_("the [] operator tried to extract an element of a list, a matrix, "
                   "an equation or an array. But instead of an integer number "
                   "something was used whose numerical value is unknown or not an "
                   "integer.\n"
                   "Floating-point numbers are bound to contain small rounding errors "
                   "and therefore in most cases don't work as an array index that"
                   "needs to be an exact integer number."));
    else if (m_text.StartsWith(S_(": improper argument: "))) {
      auto const prevString =
        GetPrevious() ? GetPrevious()->ToString() : wxm::emptyString;
      if (prevString == wxS("at"))
        SetToolTip(_("The second argument of at() isn't an equation or a list of "
                     "equations. Most probably it was lacking an \"=\"."));
      else if (prevString == wxS("subst"))
        SetToolTip(_("The first argument of subst() isn't an equation or a list of "
                     "equations. Most probably it was lacking an \"=\"."));
      else
        SetToolTip(_("The argument of a function was of the wrong type. Most probably "
                     "an equation was expected but was lacking an \"=\"."));
    }
  }
}

void TextCell::SetValue(const wxString &text) {
  m_sizeCache.clear();
  m_text = text;
  ResetSize();
  UpdateDisplayedText();
  UpdateToolTip();
}

AFontSize TextCell::GetScaledTextSize() const { return m_fontSize_Scaled; }

wxSize TextCell::CalculateTextSize(wxDC *const dc, const wxString &text,
                                   TextCell::TextIndex const index) const {
  AFontSize const fontSize = GetScaledTextSize();
  if (text.empty())
    return {};

  auto const size = m_configuration->TextExtent(dc, text);
  m_sizeCache.emplace_back(size, fontSize, index);
  return size;
}

wxSize TextCell::CalculateTextSize(wxDC *const dc, const wxFont &font,
                                   const wxString &text,
                                   TextCell::TextIndex const index) const {
  AFontSize const fontSize = GetScaledTextSize();
  if (text.empty())
    return {};

  auto const size = m_configuration->TextExtent(dc, font, text);
  m_sizeCache.emplace_back(size, fontSize, index);
  return size;
}

void TextCell::UpdateDisplayedText() const {
  wxString displayedText_old = m_displayedText;
  m_displayedText = m_text;
  if (m_verbatim) {
    m_hasLinks = !LinkSpans().empty();
    if (displayedText_old != m_displayedText)
      ScheduleRecalculation();
    return;
  }

  // Every pattern below contains one of these characters. Most texts (a
  // number, a variable, an operator) contain none, and this runs for every
  // cell on every layout, so they skip the five searches.
  // The set is a wxString: in a UTF-8 build of wxWidgets (MSYS2's 3.4)
  // find_first_of() given a narrow literal compares single bytes, so the
  // three bytes of the arrow would never match a character.
  static const wxString specialChars(wxS("\n>\u2192"));
  if (m_text.find_first_of(specialChars) != wxString::npos) {
    m_displayedText.Replace(wxS("\n"), wxEmptyString);
    m_displayedText.Replace(wxS("-->"), wxS("\u2794"));
    m_displayedText.Replace(wxS(" -->"), wxS("\u2794"));
    m_displayedText.Replace(wxS(" \u2212\u2192 "), wxS("\u2794"));
    m_displayedText.Replace(wxS("->"), wxS("\u2192"));
    m_displayedText.Replace(wxS("\u2212>"), wxS("\u2192"));
  }

  if (GetTextStyle() == TS_FUNCTION) {
    if (m_text == wxS("ilt"))
      SetToolTip(_("The inverse laplace transform."));

    if (m_text == wxS("gamma"))
      m_displayedText = wxS("\u0393");
    if (m_text == wxS("psi"))
      m_displayedText = wxS("\u03A8");
  }

  if ((GetTextStyle() == TS_MATH) && m_text.StartsWith(wxS("\""))) {
    m_hasLinks = !LinkSpans().empty();
    return;
  }

  if ((GetTextStyle() == TS_GREEK_CONSTANT) && m_configuration->Latin2Greek())
    m_displayedText = GetGreekStringUnicode();

  wxString unicodeSym = GetSymbolUnicode(m_configuration->CheckKeepPercent());
  if (!unicodeSym.IsEmpty())
    m_displayedText = std::move(unicodeSym);

  /// Change asterisk to a multiplication dot, if applicable
  if (m_configuration->GetChangeAsterisk()) {
    if (m_displayedText == wxS("*"))
      m_displayedText = wxS("\u00B7");
    if (m_displayedText == wxS("#"))
      m_displayedText = wxS("\u2260");
  }
  m_hasLinks = !LinkSpans().empty();
  if(displayedText_old != m_displayedText)
    ScheduleRecalculation();
}

std::vector<wxm::UrlSpan> TextCell::LinkSpans() const {
  std::vector<wxm::UrlSpan> spans = wxm::FindUrls(m_displayedText);
  std::erase_if(spans, [this](const wxm::UrlSpan &span) {
    return !m_text.Contains(m_displayedText.Mid(span.start, span.length));
  });
  return spans;
}

template <typename RunFunc>
void TextCell::WalkTextRuns(wxDC *dc, wxCoord x, RunFunc &&func) const {
  size_t done = 0;
  auto run = [&](size_t start, size_t length, bool isLink) {
    if (length == 0)
      return;
    const wxString text = m_displayedText.Mid(start, length);
    const wxCoord width = m_configuration->TextExtent(dc, text).GetWidth();
    func(text, x, width, isLink);
    x += width;
  };
  for (const auto &span : LinkSpans()) {
    run(done, span.start - done, false);
    run(span.start, span.length, true);
    done = span.start + span.length;
  }
  run(done, m_displayedText.Length() - done, false);
}

wxString TextCell::GetLinkAt(wxPoint point) {
  if (!m_hasLinks || IsDrawnHidden() ||
      m_width.IsInvalid() || m_height.IsInvalid() || !ContainsPoint(point))
    return {};
  wxDC *dc = m_configuration->GetRecalcDC();
  if (!dc)
    return {};
  SetFont(dc, m_fontSize_Scaled);
  const wxCoord padding = LeftPadding();
  wxString link;
  WalkTextRuns(dc, m_currentPoint.x + padding,
               [&](const wxString &text, wxCoord x, wxCoord width, bool isLink) {
                 if (isLink && point.x >= x && point.x < x + width)
                   link = text;
               });
  // MathParser turns every "-" Maxima sends into a unicode minus sign, which
  // is right for maths but not for a web address with a hyphen in it.
  link.Replace(wxS("\u2212"), wxS("-"));
  return link;
}

bool TextCell::AllowsCharacterSelection() const {
  if (IsDrawnHidden() || IsBrokenIntoLines())
    return false;
  switch (GetTextStyle()) {
  case TS_TEXT:
  case TS_ERROR:
  case TS_WARNING:
  case TS_ASCIIMATHS:
  case TS_STRING:
    return true;
  default:
    return false;
  }
}

wxCoord TextCell::CharacterX(std::size_t index) const {
  const wxCoord left = m_currentPoint.x + LeftPadding();
  index = std::min(index, m_displayedText.Length());
  wxDC *dc = m_configuration->GetRecalcDC();
  if (!dc || (index == 0))
    return left;
  SetFont(dc, m_fontSize_Scaled);
  // The run the index falls into is measured up to the index, every run
  // before it as a whole: the same pieces Draw() hands to DrawText().
  wxCoord result = left;
  std::size_t runStart = 0;
  bool found = false;
  WalkTextRuns(dc, left,
               [&](const wxString &text, wxCoord x, wxCoord width, bool) {
                 if (found)
                   return;
                 const std::size_t runEnd = runStart + text.Length();
                 if (index <= runEnd) {
                   result = (index == runEnd) ? x + width :
                     x + m_configuration->TextExtent(dc, text.Left(index - runStart)).GetWidth();
                   found = true;
                 }
                 runStart = runEnd;
               });
  return result;
}

std::size_t TextCell::CharacterIndexAt(wxCoord x) const {
  const std::size_t length = m_displayedText.Length();
  // The positions' x coordinates only grow, so the first position whose
  // coordinate lies right of x, or the one before it, is the nearest.
  wxCoord previousX = CharacterX(0);
  if (x <= previousX)
    return 0;
  for (std::size_t i = 1; i <= length; ++i) {
    const wxCoord posX = CharacterX(i);
    if (x < posX)
      return (x - previousX < posX - x) ? i - 1 : i;
    previousX = posX;
  }
  return length;
}

wxRect TextCell::CharacterRect(std::size_t from, std::size_t to) const {
  if (from > to)
    std::swap(from, to);
  const wxRect cellRect = GetRect();
  const wxCoord left = CharacterX(from);
  return {left, cellRect.GetTop(), CharacterX(to) - left, cellRect.GetHeight()};
}

wxString TextCell::CharactersToString(std::size_t from, std::size_t to) const {
  if (from > to)
    std::swap(from, to);
  wxString text = m_displayedText.Mid(from, to - from);
  text.Replace(wxS("−"), wxS("-")); // unicode minus sign
  text.Replace(wxS("➔"), wxS("-->"));
  text.Replace(wxS("→"), wxS("->"));
  return text;
}

void TextCell::Recalculate(AFontSize fontsize) const {
  if (NeedsRecalculation(fontsize)) {
    // Capture this before Cell::Recalculate() syncs the config counter,
    // which makes ConfigChanged() false for the rest of this pass.
    const bool configChanged = ConfigChanged();
    Cell::Recalculate(fontsize);
    // Every line of ASCII maths starts a new line - but a piece of a line
    // that was split up only to allow breaking it doesn't.
    if ((GetTextStyle() == TS_ASCIIMATHS) && !m_textContinuation)
      ForceBreakLine(true);
    if (configChanged)
        UpdateDisplayedText();
    // Measured without selecting the font into the DC first: on a cache
    // hit it isn't needed (see Configuration::TextExtent()).
    wxSize sz = CalculateTextSize(m_configuration->GetRecalcDC(),
                                  GetFont(m_fontSize_Scaled), m_displayedText,
                                  cellText);
    m_width = sz.GetWidth();
    UpdateDigitGroupGaps();
    if (!m_digitGroupGaps.empty()) {
      SetFont(m_configuration->GetRecalcDC(), m_fontSize_Scaled);
      m_width = DrawGroupedDigits(m_configuration->GetRecalcDC(),
                                  m_displayedText, 0, 0, false);
    }
    m_height = sz.GetHeight();

    m_width += LeftPadding() + RightPadding();
    m_height += 2 * MC_TEXT_PADDING;
    m_widthAtLineBreak = m_width;

    // A hidden multiplication sign leaves a narrow gap ("2 x"). Anything
    // else that is hidden (the parentheses around a linear exponent, as in
    // x^(12)) takes no room at all: a gap there read as "x^ 12".
    if (IsDrawnHidden()) {
      m_height = m_fontSize_Scaled.Get();
      if (IsHiddenMultSign() || (m_text == wxS("*")) || (m_text == wxS("\u00B7")))
        m_width = m_fontSize_Scaled.Get() / 4;
      else
        m_width = 0;
    }
    // Only a hidden multiplication sign is drawn if it is at a line break
    if (IsHidden())
      m_widthAtLineBreak = m_width;
    if (m_height < Scale_Px(4))
      m_height = Scale_Px(4);
    m_center = m_height / 2;
  }
}

void TextCell::Draw(wxDC *dc, wxDC *antialiassingDC) {
  Cell::Draw(dc, antialiassingDC);

  if (DrawThisCell() && !IsDrawnHidden()) {

    const wxCoord padding = LeftPadding();

    SetFont(dc, m_fontSize_Scaled);
    SetTextColor(dc);
    const wxCoord y = m_currentPoint.y - m_center + MC_TEXT_PADDING;
    if (!m_digitGroupGaps.empty())
      DrawGroupedDigits(dc, m_displayedText, m_currentPoint.x + padding, y,
                        true);
    else if (!m_hasLinks)
      m_configuration->DrawText(dc, m_displayedText, m_currentPoint.x + padding, y);
    else {
      // Links (GH #2396) are drawn in the link color and underlined by hand,
      // so that the font and with it the cell's size stay what Recalculate()
      // measured.
      const wxColour textColor = dc->GetTextForeground();
      const wxColour linkColor = m_configuration->GetColor(TS_LINK);
      WalkTextRuns(dc, m_currentPoint.x + padding,
                   [&](const wxString &text, wxCoord x, wxCoord width, bool isLink) {
                     dc->SetTextForeground(isLink ? linkColor : textColor);
                     m_configuration->DrawText(dc, text, x, y);
                     if (isLink) {
                       wxCoord w, h, descent;
                       m_configuration->TextExtent(dc, text, &w, &h, &descent);
                       const wxCoord baseline = y + h - descent + 1;
                       dc->SetPen(*(wxThePenList->FindOrCreatePen(
                                      linkColor, 1, wxPENSTYLE_SOLID)));
                       dc->DrawLine(x, baseline, x + width, baseline);
                     }
                   });
      dc->SetTextForeground(textColor);
    }
  }
}

void TextCell::UpdateDigitGroupGaps() const {
  m_digitGroupGaps.clear();
  if ((GetTextStyle() != TS_NUMBER) || !m_configuration->DigitGrouping())
    return;
  m_digitGroupGaps = wxm::DigitGroupGaps(
    m_displayedText,
    static_cast<size_t>(m_configuration->DigitGroupingMinDigits()),
    static_cast<size_t>(wxm::LocaleDigitGroupSize()));
}

wxCoord TextCell::DigitGroupGapWidth() const {
  // Computed from the font size rather than by measuring a thin space
  // (U+2009), which would depend on the font having that glyph at all.
  return wxm::DigitGroupGapWidth(m_fontSize_Scaled.Get());
}

wxCoord TextCell::DrawGroupedDigits(wxDC *dc, const wxString &text, wxCoord x,
                                    wxCoord y, bool draw) const {
  const wxCoord gap = DigitGroupGapWidth();
  const wxCoord start = x;
  size_t groupStart = 0;
  auto group = [&](size_t end) {
    if (end <= groupStart)
      return;
    const wxString digits = text.Mid(groupStart, end - groupStart);
    if (draw)
      m_configuration->DrawText(dc, digits, x, y);
    x += m_configuration->TextExtent(dc, digits).GetWidth();
    groupStart = end;
  };
  for (const auto pos : m_digitGroupGaps) {
    if (pos >= text.Length())
      break;
    group(pos);
    x += gap;
  }
  group(text.Length());
  return x - start;
}

wxCoord TextCell::GetWidthAtLineBreak() const {
  // Recalculates m_widthAtLineBreak along with the width, if necessary
  GetWidth();
  return m_widthAtLineBreak;
}

void TextCell::SetFont(wxDC *dc, AFontSize fontsize) const {
  if(dc == nullptr)
    {
      wxLogMessage(_("Bug: dc == NULL"));
      return;
    }

  const wxFont &font = GetFont(fontsize);
  if(!dc->GetFont().IsSameAs(font))
    dc->SetFont(font);
}

bool TextCell::IsOperator() const {
  if (wxString(wxS("+*/-\u2212\u00B7")).Find(m_text) >= 0)
    return true;
  if (GetHidableMultSign())
    return true;
  if (IsHidden())
    return true;
  return false;
}

wxString TextCell::ToString() const {
  // What Maxima calls it: the display uses nicer characters.
  wxString plainText = m_text;
  plainText.Replace(wxS("\u2212"), wxS("-")); // unicode minus sign
  plainText.Replace(wxS("\u2794"), wxS("-->"));
  plainText.Replace(wxS("\u2192"), wxS("->"));
  wxString text = GetAltCopyText().empty() ? plainText : GetAltCopyText();
  switch (GetTextStyle()) {
  case TS_VARIABLE:
  case TS_FUNCTION:
    // The only way for variable or function names to contain quotes and
    // characters that clearly represent operators is that these chars
    // are quoted by a backslash: They cannot be quoted by quotation
    // marks since maxima wouldn't allow strings here.
    {
      wxString charsNeedingQuotes = m_configuration->CharsNeedingQuotes();
      bool isOperator = true;
      if (m_text.Length() > 1) {
        for (const wxUniChar ch : plainText) {
          if ((ch == wxS(' ')) ||
              (charsNeedingQuotes.Find(ch) == wxNOT_FOUND)) {
            isOperator = false;
            break;
          }
        }
      }

      if (!isOperator) {
        wxString lastChar;
        if ((m_dontEscapeOpeningParenthesis) && (text.Length() > 0) &&
            (text.at(text.Length() - 1) == wxS('('))) {
          lastChar = text.at(text.Length() - 1);
          text = text.Left(text.Length() - 1);
        }
        for (const auto &chr : m_configuration->CharsNeedingQuotes())
          text.Replace(chr, wxString(wxS("\\")) + chr);
        text += lastChar;
      }
      break;
    }
  case TS_STRING:
    text = wxS("\"") + text + wxS("\"");
    break;

    // Labels sometimes end with a few spaces. But if they are long they don't
    // do that any more => Add a TAB to the end of any label replacing trailing
    // whitespace. But don't do this if we copy only the label.
  default:
    break;
  }
  // A soft line break before a continuation of our text only wraps it.
  if (GetNext() && GetNext()->BreakLineHere() &&
      !GetNext()->IsTextContinuation())
    text += "\n";

  return text;
}

wxString TextCell::ToMatlab() const {
  // ToString() has already escaped the characters a name can't contain. It also
  // ends the text with a newline if the next cell starts a new line, which
  // would get in the way of the comparisons below. What goes there in
  // Octave/Matlab code is the next cell's MatlabLineBreakBefore().
  wxString text = ToString();
  if (GetNext() && GetNext()->BreakLineHere() &&
      !GetNext()->IsTextContinuation() && text.EndsWith(wxS("\n")))
    text.RemoveLast();
  if (text == wxS("%e"))
    text = wxS("e");
  if (text == wxS("%catalan"))
    text = wxS("catalan");
  else if (text == wxS("%i"))
    text = wxS("i");
  else if (text == wxS("%pi"))
    text = wxString(wxS("pi"));
  else if (text == wxS("inf"))
    text = wxString(wxS("Inf"));
  else if (text == wxS("minf"))
    text = wxString(wxS("-Inf"));
  switch (GetTextStyle()) {
    // Labels sometimes end with a few spaces. But if they are long they don't
    // do that any more => Add a TAB to the end of any label replacing trailing
    // whitespace. But don't do this if we copy only the label.
  case TS_LABEL:
  case TS_USERLABEL:
  case TS_MAIN_PROMPT:
  case TS_OTHER_PROMPT: {
    text.Trim();
    text += wxS("\t");
    break;
  }
  default:
    break;
  }
  return text;
}

namespace {
/*! Wraps the letters a maths font doesn't have into \\text{}

  Maths fonts have the Latin letters without accents and the Greek ones.
  Other letters -- an umlaut, a Cyrillic or Hebrew letter, a CJK character --
  is missing there: pdfLaTeX's inputenc turns an umlaut into \\"a, which
  isn't allowed in math mode, and LuaLaTeX/XeLaTeX with unicode-math look
  the letter up in the maths font and print nothing. \\text{} (amsmath)
  switches to the text font at the size of the surrounding maths, which has
  the letter, or (LuaLaTeX, XeLaTeX) the fallback font the export's preamble
  sets up for it. Each run of such letters gets one \\text{}.

  \\param italic Whether the letters belong to a variable name, which maths
  sets in italics.
*/
wxString TeXTextFontLetters(const wxString &text, bool italic) {
  const auto needsTextFont = [](wxUniChar ch) {
    // By code point, not wxIsalpha(): that depends on the C locale, which
    // in a batch run may know no letter outside ASCII.
    const auto code = ch.GetValue();
    // Latin-1 and Latin Extended letters (but not the signs among them)
    if ((code == 0xB5) || ((code >= 0xC0) && (code <= 0x24F) &&
                           (code != 0xD7) && (code != 0xF7)))
      return true;
    // Cyrillic, Armenian, Hebrew, Arabic, ... up to Greek Extended (the
    // basic Greek letters, 0x370-0x3FF, are in the maths fonts). Signs of
    // these scripts aren't in the maths fonts either.
    if ((code >= 0x0400) && (code <= 0x1FFF))
      return true;
    // CJK, Hangul
    return ((code >= 0x3040) && (code <= 0x9FFF)) ||
      ((code >= 0xAC00) && (code <= 0xD7AF));
  };
  wxString result;
  bool inRun = false;
  for (const auto &ch : text) {
    const bool textFont = needsTextFont(ch);
    if (textFont && !inRun)
      result += italic ? wxS("\\text{\\textit{") : wxS("\\text{");
    if (!textFont && inRun)
      result += italic ? wxS("}}") : wxS("}");
    inRun = textFont;
    result += ch;
  }
  if (inRun)
    result += italic ? wxS("}}") : wxS("}");
  return result;
}
} // namespace

namespace {
/*! A cell's text as Maxima reads it, without the newline that ToString() adds
  where the window breaks the line after the cell

  What the LaTeX export decides by mustn't depend on the window's width.
*/
wxString NameWithoutLineBreak(const Cell *cell) {
  wxString text = cell->ToString();
  if (text.EndsWith(wxS("\n")))
    text.RemoveLast();
  return text;
}
} // namespace

wxString TextCell::ToTeX() const {
  wxString text = TextForExport();
  // ToString() ends the text with a newline where the window wraps the line
  // after it. The export mustn't depend on the window width.
  if (GetNext() && GetNext()->BreakLineHere() &&
      !GetNext()->IsTextContinuation() && text.EndsWith(wxS("\n")))
    text.RemoveLast();

  if (!m_configuration->CheckKeepPercent()) {
    if (text == wxS("%e"))
      text = wxS("e");
    if (text == wxS("%catalan"))
      text = wxS("G");
    else if (text == wxS("%i"))
      text = wxS("i");
    else if (text == wxS("%pi"))
      text = wxString(wxS("\u03C0"));
  }

  // The string needed in order to ensure we are in math mode. Most TextCells
  // contain names of math objects and therefore can leave this string blank.
  wxString mathModeStart;
  // The string needed in order to close the command that ensures we are in math
  // mode.
  wxString mathModeEnd = wxS(" ");

  // A string is text, even inside an equation: math mode would drop its
  // spaces and set its letters as a product of italic variables (GH #2708).
  // So it is escaped for text mode and wrapped into \text{} further down.
  const bool stringText = (GetTextStyle() == TS_STRING);

  if ((GetTextStyle() == TS_ERROR) || (GetTextStyle() == TS_WARNING) ||
      (GetTextStyle() == TS_TEXT) || stringText ||
      (GetTextStyle() == TS_LABEL) || (GetTextStyle() == TS_USERLABEL) ||
      (GetTextStyle() == TS_MAIN_PROMPT) || (GetTextStyle() == TS_OTHER_PROMPT)) {
    // These are emitted as LaTeX text (see GroupCell::ToTeXCodeCell), so any
    // math symbols must be self-contained \ensuremath{...} to stay valid
    // outside math mode.
    mathModeStart = wxS("\\ensuremath{");
    mathModeEnd = wxS("}");
    if ((GetTextStyle() == TS_LABEL) || (GetTextStyle() == TS_USERLABEL) ||
        (GetTextStyle() == TS_MAIN_PROMPT) || (GetTextStyle() == TS_OTHER_PROMPT)) {
      text.Replace(wxS("\\"), wxEmptyString);
      text.Replace(wxS("{"), wxS("\\{"));
      text.Replace(wxS("}"), wxS("\\}"));
    } else {
      // A backslash becomes \ensuremath{\backslash}, whose OWN braces must
      // survive the brace-escaping. Route it through a placeholder first, then
      // escape the text's own braces, then expand the placeholder -- otherwise
      // the brace-escaping mangles the just-inserted \ensuremath{} and any
      // backslash in output text produced broken LaTeX (\ensuremath\{...).
      const wxString backslashMarker(wxUniChar(0xE000)); // private-use char
      text.Replace(wxS("\\"), backslashMarker);
      text.Replace(wxS("{"), wxS("\\{"));
      text.Replace(wxS("}"), wxS("\\}"));
      text.Replace(backslashMarker,
                   mathModeStart + wxS("\\backslash") + mathModeEnd);
    }
  } else {
    text.Replace(wxS("\\"), mathModeStart + wxS("\\backslash") + mathModeEnd);
    text.Replace(wxS("{"), wxS("\\{"));
    text.Replace(wxS("}"), wxS("\\}"));

    // Letters the maths fonts don't have go through \text{}, in the text
    // font: see TeXTextFontLetters().
    const bool italic = (GetTextStyle() == TS_VARIABLE) ||
      (GetTextStyle() == TS_GREEK_CONSTANT) ||
      (GetTextStyle() == TS_SPECIAL_CONSTANT);
    text = TeXTextFontLetters(text, italic);
  }

  text.Replace(wxS("<"), mathModeStart + wxS("<") + mathModeEnd);
  text.Replace(wxS(">"), mathModeStart + wxS(">") + mathModeEnd);
  text.Replace(wxS("\u2212"), wxS("-")); // unicode minus sign
  text.Replace(wxS("\u00B1"), mathModeStart + wxS("\\pm") + mathModeEnd);
  text.Replace(wxS("\u03B1"), mathModeStart + wxS("\\alpha") + mathModeEnd);
  text.Replace(wxS("\u00B2"), mathModeStart + wxS("^2") + mathModeEnd);
  text.Replace(wxS("\u00B3"), mathModeStart + wxS("^3") + mathModeEnd);
  text.Replace(wxS("\u221A"), mathModeStart + wxS("\\sqrt{}") + mathModeEnd);
  text.Replace(wxS("\u2148"),
               mathModeStart + wxS("\\mathrm{i}") + mathModeEnd);
  text.Replace(wxS("\u2147"),
               mathModeStart + wxS("\\mathrm{e}") + mathModeEnd);
  text.Replace(wxS("\u210f"), mathModeStart + wxS("\\hbar") + mathModeEnd);
  text.Replace(wxS("\u2203"), mathModeStart + wxS("\\exists") + mathModeEnd);
  text.Replace(wxS("\u2204"), mathModeStart + wxS("\\nexists") + mathModeEnd);
  text.Replace(wxS("\u2208"), mathModeStart + wxS("\\in") + mathModeEnd);
  text.Replace(wxS("\u21D2"),
               mathModeStart + wxS("\\Longrightarrow") + mathModeEnd);
  text.Replace(wxS("\u221e"), mathModeStart + wxS("\\infty") + mathModeEnd);
  text.Replace(wxS("\u22C0"), mathModeStart + wxS("\\wedge") + mathModeEnd);
  text.Replace(wxS("\u22C1"), mathModeStart + wxS("\\vee") + mathModeEnd);
  text.Replace(wxS("\u22bb"), mathModeStart + wxS("\\oplus") + mathModeEnd);
  text.Replace(wxS("\u22BC"),
               mathModeStart + wxS("\\overline{\\wedge}") + mathModeEnd);
  text.Replace(wxS("\u22BD"),
               mathModeStart + wxS("\\overline{\\vee}") + mathModeEnd);
  text.Replace(wxS("\u21D4"),
               mathModeStart + wxS("\\Leftrightarrow") + mathModeEnd);
  text.Replace(wxS("\u2284"),
               mathModeStart + wxS("\\not\\subset") + mathModeEnd);
  text.Replace(wxS("\u00AC"), mathModeStart + wxS("\\neg") + mathModeEnd);
  text.Replace(wxS("\u22C3"), mathModeStart + wxS("\\cup") + mathModeEnd);
  text.Replace(wxS("\u22C2"), mathModeStart + wxS("\\cap") + mathModeEnd);
  text.Replace(wxS("\u2286"), mathModeStart + wxS("\\subseteq") + mathModeEnd);
  text.Replace(wxS("\u2282"), mathModeStart + wxS("\\subset") + mathModeEnd);
  text.Replace(wxS("\u2288"),
               mathModeStart + wxS("\\not\\subseteq") + mathModeEnd);
  text.Replace(wxS("\u0127"), mathModeStart + wxS("\\hbar") + mathModeEnd);
  text.Replace(wxS("\u0126"), mathModeStart + wxS("\\bar{H}") + mathModeEnd);
  text.Replace(wxS("\u2205"), mathModeStart + wxS("\\emptyset") + mathModeEnd);
  text.Replace(wxS("\u00BD"),
               mathModeStart + wxS("\\frac{1}{2}") + mathModeEnd);
  text.Replace(wxS("\u03B2"), mathModeStart + wxS("\\beta") + mathModeEnd);
  text.Replace(wxS("\u03B3"), mathModeStart + wxS("\\gamma") + mathModeEnd);
  text.Replace(wxS("\u03B4"), mathModeStart + wxS("\\delta") + mathModeEnd);
  text.Replace(wxS("\u03B5"), mathModeStart + wxS("\\epsilon") + mathModeEnd);
  text.Replace(wxS("\u03B6"), mathModeStart + wxS("\\zeta") + mathModeEnd);
  text.Replace(wxS("\u03B7"), mathModeStart + wxS("\\eta") + mathModeEnd);
  text.Replace(wxS("\u03B8"), mathModeStart + wxS("\\theta") + mathModeEnd);
  text.Replace(wxS("\u03B9"), mathModeStart + wxS("\\iota") + mathModeEnd);
  text.Replace(wxS("\u03BA"), mathModeStart + wxS("\\kappa") + mathModeEnd);
  text.Replace(wxS("\u03BB"), mathModeStart + wxS("\\lambda") + mathModeEnd);
  text.Replace(wxS("\u03BC"), mathModeStart + wxS("\\mu") + mathModeEnd);
  text.Replace(wxS("\u03BD"), mathModeStart + wxS("\\nu") + mathModeEnd);
  text.Replace(wxS("\u03BE"), mathModeStart + wxS("\\xi") + mathModeEnd);
  text.Replace(wxS("\u03BF"), wxS("o"));
  text.Replace(wxS("\u03C0"), mathModeStart + wxS("\\pi") + mathModeEnd);
  text.Replace(wxS("\u03C1"), mathModeStart + wxS("\\rho") + mathModeEnd);
  text.Replace(wxS("\u03C3"), mathModeStart + wxS("\\sigma") + mathModeEnd);
  text.Replace(wxS("\u03C4"), mathModeStart + wxS("\\tau") + mathModeEnd);
  text.Replace(wxS("\u03C5"), mathModeStart + wxS("\\upsilon") + mathModeEnd);
  text.Replace(wxS("\u03C6"), mathModeStart + wxS("\\phi") + mathModeEnd);
  text.Replace(wxS("\u03C7"), mathModeStart + wxS("\\chi") + mathModeEnd);
  text.Replace(wxS("\u03C8"), mathModeStart + wxS("\\psi") + mathModeEnd);
  text.Replace(wxS("\u03C9"), mathModeStart + wxS("\\omega") + mathModeEnd);
  text.Replace(wxS("\u0391"), wxS("A"));
  text.Replace(wxS("\u0392"), wxS("B"));
  text.Replace(wxS("\u0393"), mathModeStart + wxS("\\Gamma") + mathModeEnd);
  text.Replace(wxS("\u0394"), mathModeStart + wxS("\\Delta") + mathModeEnd);
  text.Replace(wxS("\u0395"), wxS("E"));
  text.Replace(wxS("\u0396"), wxS("Z"));
  text.Replace(wxS("\u0397"), wxS("H"));
  text.Replace(wxS("\u0398"), mathModeStart + wxS("\\Theta") + mathModeEnd);
  text.Replace(wxS("\u0399"), wxS("I"));
  text.Replace(wxS("\u039A"), wxS("K"));
  text.Replace(wxS("\u039B"), mathModeStart + wxS("\\Lambda") + mathModeEnd);
  text.Replace(wxS("\u039C"), wxS("M"));
  text.Replace(wxS("\u039D"), wxS("N"));
  text.Replace(wxS("\u039E"), mathModeStart + wxS("\\Xi") + mathModeEnd);
  text.Replace(wxS("\u039F"), wxS("O"));
  text.Replace(wxS("\u03A0"), mathModeStart + wxS("\\Pi") + mathModeEnd);
  text.Replace(wxS("\u03A1"), wxS("P"));
  text.Replace(wxS("\u03A3"), mathModeStart + wxS("\\Sigma") + mathModeEnd);
  text.Replace(wxS("\u03A4"), wxS("T"));
  text.Replace(wxS("\u03A5"), mathModeStart + wxS("\\Upsilon") + mathModeEnd);
  text.Replace(wxS("\u03A6"), mathModeStart + wxS("\\Phi") + mathModeEnd);
  text.Replace(wxS("\u03A7"), wxS("X"));
  text.Replace(wxS("\u03A8"), mathModeStart + wxS("\\Psi") + mathModeEnd);
  text.Replace(wxS("\u03A9"), mathModeStart + wxS("\\Omega") + mathModeEnd);
  text.Replace(wxS("\u2202"), mathModeStart + wxS("\\partial") + mathModeEnd);
  text.Replace(wxS("\u222b"), mathModeStart + wxS("\\int") + mathModeEnd);
  text.Replace(wxS("\u2245"), mathModeStart + wxS("\\approx") + mathModeEnd);
  text.Replace(wxS("\u221d"), mathModeStart + wxS("\\propto") + mathModeEnd);
  text.Replace(wxS("\u2260"), mathModeStart + wxS("\\neq") + mathModeEnd);
  text.Replace(wxS("\u2264"), mathModeStart + wxS("\\leq") + mathModeEnd);
  text.Replace(wxS("\u2265"), mathModeStart + wxS("\\geq") + mathModeEnd);
  text.Replace(wxS("\u226A"), mathModeStart + wxS("\\ll") + mathModeEnd);
  text.Replace(wxS("\u226B"), mathModeStart + wxS("\\gg") + mathModeEnd);
  text.Replace(wxS("\u220e"),
               mathModeStart + wxS("\\blacksquare") + mathModeEnd);
  text.Replace(wxS("\u2263"), mathModeStart + wxS("\\equiv") + mathModeEnd);
  text.Replace(wxS("\u2211"), mathModeStart + wxS("\\sum") + mathModeEnd);
  text.Replace(wxS("\u220F"), mathModeStart + wxS("\\prod") + mathModeEnd);
  text.Replace(wxS("\u2207"), mathModeStart + wxS("\\nabla") + mathModeEnd);
  text.Replace(wxS("\u2261"), mathModeStart + wxS("\\equiv") + mathModeEnd);
  text.Replace(wxS("\u2248"), mathModeStart + wxS("\\approx") + mathModeEnd);
  text.Replace(wxS("\u2225"), mathModeStart + wxS("\\parallel") + mathModeEnd);
  text.Replace(wxS("\u27C2"), mathModeStart + wxS("\\bot") + mathModeEnd);
  if (stringText) {
    // In text mode the space after a control symbol like \_ is printed, so
    // these are ended with {} instead. And a "#" in a string is a "#".
    text.Replace(wxS("~"), wxS("\\textasciitilde{}"));
    text.Replace(wxS("_"), wxS("\\_{}"));
    text.Replace(wxS("$"), wxS("\\${}"));
    text.Replace(wxS("%"), wxS("\\%{}"));
    text.Replace(wxS("&"), wxS("\\&{}"));
    text.Replace(wxS("#"), wxS("\\#{}"));
  } else {
    text.Replace(wxS("~"), mathModeStart + wxS("\\sim ") + mathModeEnd);
    text.Replace(wxS("_"), wxS("\\_ "));
    text.Replace(wxS("$"), wxS("\\$ "));
    text.Replace(wxS("%"), wxS("\\% "));
    text.Replace(wxS("&"), wxS("\\& "));
    text.Replace(wxS("@"), mathModeStart + wxS("@") + mathModeEnd);
    text.Replace(wxS("#"), mathModeStart + wxS("\\neq") + mathModeEnd);
  }
  text.Replace(wxS("\u00A0"), wxS("~")); // A non-breakable space
  text.Replace(wxS("\u219D"), mathModeStart + wxS("\\rightsquigarrow") + mathModeEnd);
  text.Replace(wxS("\u2192"),
               mathModeStart + wxS("\\rightarrow") + mathModeEnd);
  text.Replace(wxS("\u2794"),
               mathModeStart + wxS("\\longrightarrow") + mathModeEnd);

  // IsHidden() is set for parenthesis that don't need to be shown
  if (IsHidden() ||
      ((m_configuration->HidemultiplicationSign()) && GetHidableMultSign())) {
    // Normally in TeX the spacing between variable names following each other
    // directly is chosen to show that this is a multiplication. But a name of
    // several letters is set as \mathrm{}, after which TeX puts no space: "aa b"
    // would read "aab", like a name of its own. So a \, shows that the two
    // names are multiplied.
    if ((text == wxS("*")) || (text == wxS("\u00B7"))) {
      // We have a hidden multiplication sign
      if (
          // This multiplication sign is between 2 cells
          (GetPrevious() && GetNext()) &&
          // These cells are two variable names
          ((GetPrevious()->GetTextStyle() == TS_VARIABLE) &&
           (GetNext()->GetTextStyle() == TS_VARIABLE)) &&
          // The variable name prior to this cell has no subscript
          (!(NameWithoutLineBreak(GetPrevious()).Contains(wxS('_')))) &&
          // One of them is set as \mathrm{}. Until 2026-12 this asked the
          // length of this sign's own text instead of the name before it,
          // which only had two characters where the window broke the line
          // after it: the thin space depended on the window's width.
          ((NameWithoutLineBreak(GetPrevious()).Length() > 1) ||
           (NameWithoutLineBreak(GetNext()).Length() > 1)))
        text = wxS("\\, ");
      else
        text = wxS(" ");
    } else
      text.Clear();
  } else {
    /*
      Normally we want to draw a centered dot in this case. But if we
      are in the denominator of a d/dt or are drawing the "dx" or
      similar of an integral a centered dot looks stupid and will be
      replaced by a short space ("\,") instead. Likewise we don't want
      to begin a parenthesis with a centered dot even if this
      parenthesis does contain a product.
    */

    if (GetSuppressMultiplicationDot()) {
      text.Replace(wxS("*"), wxS("\\, "));
      text.Replace(wxS("\u00B7"), wxS("\\, "));
    } else {
      // If we want to know if the last element was a "d" we first have to
      // look if there actually is a last element.
      if (GetPrevious()) {
        if (GetPrevious()->GetTextStyle() == TS_SPECIAL_CONSTANT &&
            GetPrevious()->ToString() == wxS("d")) {
          text.Replace(wxS("*"), wxS("\\, "));
          text.Replace(wxS("\u00B7"), wxS("\\, "));
        } else {
          text.Replace(wxS("*"), wxS("\\cdot "));
          text.Replace(wxS("\u00B7"), wxS("\\cdot "));
        }
      }
    }
  }

  if (GetTextStyle() == TS_GREEK_CONSTANT) {
    if (text == wxS("\\% alpha"))
      return wxS("\\alpha ");
    else if (text == wxS("\\% beta"))
      return wxS("\\beta ");
    else if (text == wxS("\\% gamma"))
      return wxS("\\gamma ");
    else if (text == wxS("\\% delta"))
      return wxS("\\delta ");
    else if (text == wxS("\\% epsilon"))
      return wxS("\\epsilon ");
    else if (text == wxS("\\% zeta"))
      return wxS("\\zeta ");
    else if (text == wxS("\\% eta"))
      return wxS("\\eta ");
    else if (text == wxS("\\% theta"))
      return wxS("\\theta ");
    else if (text == wxS("\\% iota"))
      return wxS("\\iota ");
    else if (text == wxS("\\% kappa"))
      return wxS("\\kappa ");
    else if (text == wxS("\\% lambda"))
      return wxS("\\lambda ");
    else if (text == wxS("\\% mu"))
      return wxS("\\mu ");
    else if (text == wxS("\\% nu"))
      return wxS("\\nu ");
    else if (text == wxS("\\% xi"))
      return wxS("\\xi ");
    else if (text == wxS("\\% omicron"))
      return wxS("o");
    else if (text == wxS("\\% pi"))
      return wxS("\\pi ");
    else if (text == wxS("\\% rho"))
      return wxS("\\rho ");
    else if (text == wxS("\\% sigma"))
      return wxS("\\sigma ");
    else if (text == wxS("\\% tau"))
      return wxS("\\tau ");
    else if (text == wxS("\\% upsilon"))
      return wxS("\\upsilon ");
    else if (text == wxS("\\% phi"))
      return wxS("\\phi ");
    else if (text == wxS("\\% chi"))
      return wxS("\\chi ");
    else if (text == wxS("\\% psi"))
      return wxS("\\psi ");
    else if (text == wxS("\\% omega"))
      return wxS("\\omega ");
    else if (text == wxS("\\% Alpha"))
      return wxS("A");
    else if (text == wxS("\\% Beta"))
      return wxS("B");
    else if (text == wxS("\\% Gamma"))
      return wxS("\\Gamma ");
    else if (text == wxS("\\% Delta"))
      return wxS("\\Delta ");
    else if (text == wxS("\\% Epsilon"))
      return wxS("E");
    else if (text == wxS("\\% Zeta"))
      return wxS("Z");
    else if (text == wxS("\\% Eta"))
      return wxS("H");
    else if (text == wxS("\\% Theta"))
      return wxS("\\Theta ");
    else if (text == wxS("\\% Iota"))
      return wxS("I");
    else if (text == wxS("\\% Kappa"))
      return wxS("K");
    else if (text == wxS("\\% Lambda"))
      return wxS("\\Lambda ");
    else if (text == wxS("\\% Mu"))
      return wxS("M");
    else if (text == wxS("\\% Nu"))
      return wxS("N");
    else if (text == wxS("\\% Xi"))
      return wxS("\\Xi ");
    else if (text == wxS("\\% Omicron"))
      return wxS("O");
    else if (text == wxS("\\% Pi"))
      return wxS("\\Pi ");
    else if (text == wxS("\\% Rho"))
      return wxS("P");
    else if (text == wxS("\\% Sigma"))
      return wxS("\\Sigma ");
    else if (text == wxS("\\% Tau"))
      return wxS("T");
    else if (text == wxS("\\% Upsilon"))
      return wxS("\\Upsilon ");
    else if (text == wxS("\\% Phi"))
      return wxS("\\Phi ");
    else if (text == wxS("\\% Chi"))
      return wxS("X");
    else if (text == wxS("\\% Psi"))
      return wxS("\\Psi ");
    else if (text == wxS("\\% Omega"))
      return wxS("\\Omega ");

    return text;
  }

  if (GetTextStyle() == TS_SPECIAL_CONSTANT) {
    if (text == wxS("inf"))
      return wxS("\\infty ");
    else if (text == wxS("minf"))
      return wxS("-\\infty ");
    else if (text == wxS("%e"))
      return wxS("e");
    else if (text == wxS("%catalan"))
      return wxS("G");
    else if (text == wxS("%i"))
      return wxS("i");
    else if (text == wxS("\\% pi"))
      return wxS("\\pi ");
    else if (text == wxS("d"))
      // The "d" of an integral's "dx"/"dtheta"/... (the only other user of
      // this style, see wxxml-int in wxMathML.lisp): must render upright,
      // not in math mode's default italic (GH #972). IntCell::ToTeX()
      // already inserts the separating "\, " ahead of this cell.
      return wxS("\\mathrm{d}");
    else
      return text;
  }

  if ((GetTextStyle() == TS_LABEL) || (GetTextStyle() == TS_USERLABEL)) {
    // A label starts an equation of its own. Ending the one before is the
    // caller's job (Cell::ListToTeX(), GroupCell::ToTeXCodeCell() and
    // Worksheet::CopyTeX() all know whether one is open): doing it here, too,
    // left an empty equation between the two.
    text.Trim(true);
    // A automatically generated output label contains a "(" and ")", the "\tag{}" does also add them,
    // remove them in the case of standard label "(%onn)".
    wxString label = text;
    if (GetTextStyle() == TS_LABEL) {
      label.Replace(wxS("("), wxS(""));
      label.Replace(wxS(")"), wxS(""));
    }
    // \tag{} is typeset as text, where the space after "\%" would show.
    label.Replace(wxS("\\% "), wxS("\\%"));
    text = wxS("\\tag{") + label + wxS("}");
    // Would be a good idea, but apparently breaks mathJaX
    // text += wxS("\\label{") + label + wxS("}");
  } else {
    if (GetTextStyle() == TS_FUNCTION) {
      // Operators (<mo>) share this style with function names (<fnm>).
      // \mathop{} would give a "+" or "=" the spacing of a big operator
      // instead of that of a binary operator or a relation.
      bool isOperator = !m_text.IsEmpty();
      for (const auto &chr : m_text)
        if (wxIsalnum(chr)) {
          isOperator = false;
          break;
        }
      if ((m_text == wxS("\u2192")) || (m_text == wxS("->")))
        text = wxS("\\to ");
      else if ((m_text == wxS("\u2794")) || (m_text == wxS("-->")))
        text = wxS("\\longrightarrow ");
      else if (!isOperator && (text != wxEmptyString)) {
        text.Replace(wxS("^"), wxS("\\hat{} "));
        // A single letter would be centered vertically by \mathop{} and
        // already is in the right font.
        if (m_text.Length() > 1)
          text = wxS("\\mathop{") + text + wxS("}");
      }
    } else if ((GetTextStyle() == TS_VARIABLE) ||
               (GetTextStyle() == TS_GREEK_CONSTANT) ||
               (GetTextStyle() == TS_SPECIAL_CONSTANT)) {
      // Always in math mode, so no \ensuremath{} is needed.
      if ((m_displayedText.Length() > 1) && (text.at(1) != wxS('_')))
        text = wxS("\\mathrm{") + text + wxS("}");
      if (text == wxS("\\% pi"))
        text = wxS("\\pi ");
    } else if ((GetTextStyle() == TS_ERROR) || (GetTextStyle() == TS_WARNING)) {
      // Emitted as text by ToTeXCodeCell, so no need to escape out of and back
      // into math mode (the old "\] ... \[" dance) here.
      if (text.Length() > 1)
        text = wxS("\\texttt{%error\n") + text + wxS("}");
    } else if (GetTextStyle() == TS_MATH) {
      if ((text.Length() > 2) && (text != wxS("\\,")) && (text != wxS("\\, ") && text != wxS("\\cdot ")))
        text = wxS("\\mbox{") + text + wxS("}");
    }
  }

  if ((GetTextStyle() != TS_FUNCTION) && (GetTextStyle() != TS_OUTDATED) &&
      (GetTextStyle() != TS_VARIABLE) && (GetTextStyle() != TS_NUMBER) &&
      (GetTextStyle() != TS_GREEK_CONSTANT) && (GetTextStyle() != TS_SPECIAL_CONSTANT))
    // The {} keeps a letter that follows from extending the command's name.
    text.Replace(wxS("^"), wxS("\\textasciicircum{}"));

  if (stringText)
    text = wxS("\\text{") + text + wxS("}");

  if ((GetTextStyle() == TS_MATH) || (GetTextStyle() == TS_STRING)) {
    if (text.Length() > 1) {
      // Only where Maxima's output itself starts a new line: a soft break is
      // where the window happened to wrap, which LaTeX decides for itself --
      // and inside a fraction or a root, where the line breaker also puts
      // soft breaks, a "\\\\" is a TeX error.
      if (HasHardLineBreak())
        text = wxS("\\mbox{}\\\\") + text;
      /*      if(GetTextStyle() != TS_MATH)
              text.Replace(wxS(" "), wxS("\\, "));*/
    }
  }

  if ((GetTextStyle() == TS_LABEL) || (GetTextStyle() == TS_USERLABEL))
    text = text + wxS(" ");

  return text;
}

namespace {
//! Whether text consists of letters and digits only: a name, not an operator
bool IsAlnumOnly(const wxString &text) {
  if (text.IsEmpty())
    return false;
  for (const auto &chr : text)
    if (!wxIsalnum(chr) && (chr != wxS('_')) && (chr != wxS('%')))
      return false;
  return true;
}
} // namespace

wxString TextCell::ToTypst() const {
  using wxm::typst::MathText;
  using wxm::typst::String;
  wxString text = TextForExport();
  text.Replace(wxS("−"), wxS("-")); // unicode minus sign
  const TextStyle style = GetTextStyle();

  const bool isMultSign = (text == wxS("*")) || (text == wxS("·"));
  // IsHidden() is set for parenthesis that don't need to be shown. A hidden
  // multiplication sign leaves nothing: in Typst, as in TeX, "a b" already
  // reads as a product -- except between two names of several letters,
  // which would run together into one word without the thin space.
  if (IsHidden() ||
      (m_configuration->HidemultiplicationSign() && GetHidableMultSign())) {
    if (isMultSign && GetPrevious() && GetNext() &&
        (GetPrevious()->GetTextStyle() == TS_VARIABLE) &&
        (GetNext()->GetTextStyle() == TS_VARIABLE) &&
        ((GetPrevious()->ToString().Length() > 1) ||
         (GetNext()->ToString().Length() > 1)))
      return wxS("thin");
    // Between two numbers (15.3*10^7) nothing would leave one long number
    if (isMultSign && GetPrevious() && GetNext()) {
      const wxString before = GetPrevious()->ToString();
      const wxString after = GetNext()->ToString();
      if (!before.IsEmpty() && !after.IsEmpty() && wxIsdigit(before.Last()) &&
          wxIsdigit(after[0]))
        return wxS("dot");
    }
    return {};
  }

  if (isMultSign) {
    // No dot in the "dx" of an integral or the denominator of a d/dt
    if (GetSuppressMultiplicationDot() ||
        (GetPrevious() && (GetPrevious()->GetTextStyle() == TS_SPECIAL_CONSTANT) &&
         (GetPrevious()->ToString() == wxS("d"))))
      return wxS("thin");
    return wxS("dot");
  }

  if ((style == TS_LABEL) || (style == TS_USERLABEL)) {
    text.Trim(true).Trim(false);
    return String(text) + wxS(" quad");
  }

  // Prose: a string, a message, an error, ASCII art. Typst sets a string
  // upright, keeping its spaces.
  if ((style == TS_STRING) || (style == TS_TEXT) || (style == TS_ERROR) ||
      (style == TS_WARNING) || (style == TS_ASCIIMATHS) ||
      (style == TS_MAIN_PROMPT) || (style == TS_OTHER_PROMPT))
    return text.IsEmpty() ? wxString() : String(text);

  if (!m_configuration->CheckKeepPercent()) {
    if (text == wxS("%e"))
      return wxS("e");
    if (text == wxS("%i"))
      return wxS("i");
    if (text == wxS("%pi"))
      return wxS("pi");
    if (text == wxS("%catalan"))
      return wxS("G");
  }

  if (style == TS_GREEK_CONSTANT) {
    // Typst knows the Greek letters by the names Maxima gives them
    static const std::unordered_set<wxString, wxStringHash> greek = {
      wxS("alpha"), wxS("beta"), wxS("gamma"), wxS("delta"), wxS("epsilon"),
      wxS("zeta"), wxS("eta"), wxS("theta"), wxS("iota"), wxS("kappa"),
      wxS("lambda"), wxS("mu"), wxS("nu"), wxS("xi"), wxS("omicron"),
      wxS("pi"), wxS("rho"), wxS("sigma"), wxS("tau"), wxS("upsilon"),
      wxS("phi"), wxS("chi"), wxS("psi"), wxS("omega"), wxS("Alpha"),
      wxS("Beta"), wxS("Gamma"), wxS("Delta"), wxS("Epsilon"), wxS("Zeta"),
      wxS("Eta"), wxS("Theta"), wxS("Iota"), wxS("Kappa"), wxS("Lambda"),
      wxS("Mu"), wxS("Nu"), wxS("Xi"), wxS("Omicron"), wxS("Pi"), wxS("Rho"),
      wxS("Sigma"), wxS("Tau"), wxS("Upsilon"), wxS("Phi"), wxS("Chi"),
      wxS("Psi"), wxS("Omega")};
    wxString name = text;
    if (name.StartsWith(wxS("%")))
      name = name.Mid(1);
    if (greek.count(name) != 0)
      return name;
  }

  if (style == TS_SPECIAL_CONSTANT) {
    if (text == wxS("inf"))
      return wxS("infinity");
    if (text == wxS("minf"))
      return wxS("-infinity");
    if ((text == wxS("%e")) || (text == wxS("%i")))
      return text.Mid(1);
    if (text == wxS("%pi"))
      return wxS("pi");
    // The "d" of an integral's "dx" and of a derivative is upright (GH #972)
    if (text == wxS("d"))
      return wxS("upright(d)");
  }

  if (style == TS_FUNCTION) {
    if (IsAlnumOnly(m_text)) {
      // A function name: a single letter stays one, a longer one is set
      // upright with an operator's spacing, as LaTeX's \mathop{} does.
      if (text.Length() == 1)
        return MathText(text);
      return wxS("op(") + String(text) + wxS(")");
    }
    // An operator. The arrows Typst writes the way Maxima does; these and
    // the relations below are Typst shorthands that only work unescaped.
    if ((m_text == wxS("→")) || (m_text == wxS("->")))
      return wxS("->");
    if ((m_text == wxS("➔")) || (m_text == wxS("⟶")) ||
        (m_text == wxS("-->")))
      return wxS("-->");
    if (text == wxS("#"))
      return wxS("!=");
    if ((text == wxS("<=")) || (text == wxS(">=")) || (text == wxS(":=")) ||
        (text == wxS("::=")))
      return text;
    if (text == wxS("~"))
      return wxS("tilde.op");
  }

  // A variable Maxima shows as one character -- a Greek letter, say -- is
  // that character.
  if ((style == TS_VARIABLE) && (m_displayedText.Length() == 1) &&
      (m_displayedText != wxS(" ")))
    return MathText(m_displayedText);

  text.Trim(true).Trim(false);
  if (text.IsEmpty())
    return {};
  return MathText(text);
}

// NOTE: MathML provides tags for mathematical constants like %pi, %i, %e, ...: <pi/>, <imaginaryi/>, <exponentiale/>, ...
// (e.g. https://www.w3.org/TR/MathML3/chapter4.html#contm.imaginaryi, https://www.w3.org/TR/MathML3/chapter4.html#contm.pi, ...
// That would be the right thing(tm) to return for Maxima constants %pi, %i, ...
// But now (Oct 2024) these tags are ignored by Chrome, Firefox, or various MathML render pages on the web,
// so wxMaxima does not use these tags.
wxString TextCell::ToMathML() const {
  if (m_displayedText == wxEmptyString)
    return wxEmptyString;
  wxString text = XMLescape(GetDisplayedString());
  text.Replace(wxS("\u2212"), wxS("-")); // unicode minus sign

  // If we didn't display a multiplication dot we want to do the same in
  // MathML -- but a bare U+2062 INVISIBLE TIMES has zero width by definition
  // (that's the point of the character), which leaves far less horizontal
  // separation than the on-screen rendering does: RecalculateWidths()
  // reserves a real quarter-em gap for a hidden multiplication sign even
  // though nothing is drawn there (GH #2263). Give the <mo> explicit
  // lspace/rspace summing to that same quarter em instead of relying on
  // U+2062's own (zero) default operator spacing, and return immediately --
  // the style-specific cases in the switch below (e.g. TS_FUNCTION
  // re-deriving text from scratch) are written for real operator/variable
  // text, not for this synthetic invisible-operator marker, and would
  // otherwise discard it and fall back to a visible "*"/"\u00B7".
  if (IsHidden() ||
      ((m_configuration->HidemultiplicationSign()) && GetHidableMultSign())) {
    if ((text == wxS("*")) || (text == wxS("\u00B7")))
      return wxS("<mo lspace=\"0.125em\" rspace=\"0.125em\">&#8290;</mo>\n");
    return wxEmptyString;
  }

  // GetGreekStringUnicode() returns the plain text, so it has to be escaped
  // again: a name can contain any character.
  switch (GetTextStyle()) {
  case TS_GREEK_CONSTANT:
    text = XMLescape(GetGreekStringUnicode());
    break;
  case TS_SPECIAL_CONSTANT: {
    text = XMLescape(GetGreekStringUnicode());
    // The "d" from d/dt can be written as a special unicode symbol. But firefox
    // doesn't support this currently => Commenting it out. if((GetTextStyle() ==
    // TS_SPECIAL_CONSTANT) && (text == wxS("d")))
    //   text = wxS("&#2146;");
    if (!m_configuration->CheckKeepPercent()) {
      if (text == wxS("%e"))
        text = wxS("e");
      if (text == wxS("%catalan"))
        text = wxS("catalan");
      else if (text == wxS("%i"))
        text = wxS("i");
    }
  } break;
  case TS_VARIABLE: {
    text = XMLescape(GetGreekStringUnicode());

    if (!m_configuration->CheckKeepPercent()) {
      if (text == wxS("%pi"))
        text = wxS("\u03C0");
    }
  } break;
  case TS_FUNCTION:
    text = GetGreekStringUnicode();
    if (text == wxS("inf"))
      text = wxS("\u221e");
    if (text == wxS("minf"))
      text = wxS("-\u221e");
    if ((text == wxS("+")) || (text == wxS("-")) || (text == wxS("*")) || (text == wxS("/")) || (text == wxS("="))) {
      if ((m_configuration->GetChangeAsterisk()) && (text == wxS("*"))) {
        return wxS("<mo>\u00B7</mo>\n"); // return an Unicode centered dot instead of "*"
      } else {
        return wxS("<mo>") + text + wxS("</mo>\n");
      }
    }
    if (text == wxS("<")) {
      return wxS("<mo>&lt;</mo>");
    }
    if (text == wxS(">")) {
      return wxS("<mo>&gt;</mo>");
    }
    if (text == wxS("\u2212")) { // Unicode - sign
      return wxS("<mo>-</mo>");
    }
    else
      return wxS("<mi>") + XMLescape(std::move(text)) + wxS("</mi>\n");
  case TS_NUMBER:
    return wxS("<mn>") + text + wxS("</mn>\n");

  case TS_LABEL:
  case TS_USERLABEL:
    return wxS("<mtext>") + text + wxS("</mtext></mtd><mtd>\n");

  case TS_STRING:
  default:
    if (text.StartsWith(wxS("\"")))
      return wxS("<ms>") + text + wxS("</ms>\n");
    else
      return wxS("<mo>") + text + wxS("</mo>\n");
  }

  return wxS("<mi>") + text + wxS("</mi>\n");
}

wxString TextCell::ToOMML() const {
  // Text-only lines are better handled in RTF.
  if ((GetPrevious() && (GetPrevious()->GetTextStyle() != TS_LABEL) &&
       (!GetPrevious()->HasHardLineBreak())) &&
      (HasHardLineBreak()))
    return wxEmptyString;

  // Labels are text-only.
  if ((GetTextStyle() == TS_LABEL) || (GetTextStyle() == TS_USERLABEL))
    return wxEmptyString;

  wxString text = XMLescape(m_displayedText);

  // If we didn't display a multiplication dot we want to do the same in
  // OMML -- but unlike MathML's <mo>, a plain OMML text run has no
  // lspace/rspace equivalent, so (as with the identical situation in
  // ToRTF(), GH #1456) fall back to a literal space instead of the
  // zero-width U+2062 INVISIBLE TIMES: that leaves far less horizontal
  // separation than the on-screen rendering does, which reserves a real
  // quarter-em gap for a hidden multiplication sign even though nothing is
  // drawn there (GH #2263). Return immediately -- the style-specific cases
  // in the switch below (e.g. TS_FUNCTION re-deriving text from scratch)
  // are written for real operator/variable text, not for this synthetic
  // marker, and would otherwise discard it and fall back to a visible "*".
  if (IsHidden() ||
      ((m_configuration->HidemultiplicationSign()) && GetHidableMultSign())) {
    if ((text == wxS("*")) || (text == wxS("\u00B7")))
      return wxS("<m:r> </m:r>\n");
    return wxEmptyString;
  }
  text.Replace(wxS("*"), wxS("\u00B7"));

  switch (GetTextStyle()) {
  case TS_GREEK_CONSTANT:
  case TS_SPECIAL_CONSTANT: {
    // The "d" from d/dt can be written as a special unicode symbol. But firefox
    // doesn't support this currently => Commenting it out. if((GetTextStyle() ==
    // TS_SPECIAL_CONSTANT) && (text == wxS("d")))
    //   text = wxS("&#2146;");
    if (!m_configuration->CheckKeepPercent()) {
      if (text == wxS("%e"))
        text = wxS("e");
      if (text == wxS("%catalan"))
        text = wxS("catalan");
      else if (text == wxS("%i"))
        text = wxS("i");
    }
  }
    [[fallthrough]];
  case TS_VARIABLE: {
    if (!m_configuration->CheckKeepPercent()) {
      if (text == wxS("%pi"))
        text = wxS("\u03C0");
    }
  } break;
  case TS_FUNCTION:
    text = XMLescape(GetGreekStringUnicode());
    if (text == wxS("inf"))
      text = wxS("\u221e");
    if (text == wxS("minf"))
      text = wxS("-\u221e");
    break;
  case TS_NUMBER:
    break;

  case TS_LABEL:
  case TS_USERLABEL:
    return wxEmptyString;

  case TS_STRING:
  default:
    break;
  }
  text = wxS("<m:r>") + text + wxS("</m:r>\n");
  return text;
}

wxString TextCell::ToRTF() const {
  wxString retval;
  wxString text = TextForExport();
  // The text before a line break ends with a newline. In RTF the cell after a
  // hard break starts the new paragraph, see ListToRTF(), and soft breaks are
  // the ones of our window, not the ones of the RTF page.
  if (GetNext() && GetNext()->BreakLineHere() && text.EndsWith(wxS("\n")))
    text.RemoveLast();

  if (m_displayedText == wxEmptyString)
    return (wxS(" "));

  // IsHidden() is set for parenthesis that don't need to be shown; mirrors
  // the same check ToTeX() already does. Without it RTF export always showed
  // a multiplication sign the user had configured to be hidden on screen,
  // and -- worse -- a hidden sign between two numbers left no separator at
  // all, turning e.g. the scientific-notation "2*10^7" into "210^7" (GH #1456).
  if (IsHidden() ||
      ((m_configuration->HidemultiplicationSign()) && GetHidableMultSign())) {
    if ((text == wxS("*")) || (text == wxS("\u00b7")))
      text = wxS(" ");
    else
      text.Clear();
  }

  text.Replace(wxS("-->"), wxS("\u2192"));
  // Needed for the output of let(a/b,a+1);
  text.Replace(wxS(" --> "), wxS("\u2192"));

  retval += wxString::Format(wxS("\\cf%li{"), static_cast<long>(GetTextStyle()));
  retval += RTFescape(std::move(text));
  retval += wxS("}\\cf0");

  return retval;
}

wxString TextCell::GetXMLFlags() const {
  wxString flags = Cell::GetXMLFlags();

  if (GetTextStyle() == TS_ASCIIMATHS)
    flags += wxS(" type=\"ASCII-Art\"");

  if (m_textContinuation)
    flags += wxS(" continuation=\"true\"");

  if (GetTextStyle() == TS_OPERATOR)
    flags += wxS(" type=\"Operator\"");

  if (GetTextStyle() == TS_ERROR)
    flags += wxS(" type=\"error\"");

  if (GetTextStyle() == TS_WARNING)
    flags += wxS(" type=\"warning\"");

  if (GetTextStyle() == TS_USERLABEL)
    flags += wxS(" userdefined=\"yes\"");

  return flags;
}

wxString TextCell::ToXML() const {
  wxString tag;
  if (IsHidden() || GetHidableMultSign())
    tag = wxS("h");
  else
    switch (GetTextStyle()) {
    case TS_GREEK_CONSTANT:
      tag = wxS("g");
      break;
    case TS_SPECIAL_CONSTANT:
      tag = wxS("s");
      break;
    case TS_VARIABLE:
      tag = wxS("v");
      break;
    case TS_FUNCTION:
      tag = wxS("fnm");
      break;
    case TS_NUMBER:
      tag = wxS("n");
      break;
    case TS_STRING:
      tag = wxS("st");
      break;
    case TS_LABEL:
    case TS_USERLABEL:
    case TS_MAIN_PROMPT:
    case TS_OTHER_PROMPT:
      tag = wxS("lbl");
      break;
    default:
      tag = wxS("t");
    }

  wxString xmlstring = XMLescape(m_displayedText);
  // convert it, so that the XML configuration doesn't fail

  return wxS("<") + tag + GetXMLFlags() + wxS(">") + xmlstring + wxS("</") +
    tag + wxS(">");
}

bool TextCell::IsShortNum() const {
  return (!GetNext()) && (m_text.Length() < 4);
}

wxString TextCell::GetGreekStringUnicode() const {
  wxString txt(m_text);

  if (!txt.empty() && txt.at(0) != '%')
    txt.Prepend(wxS("%"));

  if (txt == wxS("%alpha"))
    return wxS("\u03B1");
  else if (txt == wxS("%beta"))
    return wxS("\u03B2");
  else if (txt == wxS("%gamma"))
    return wxS("\u03B3");
  else if (txt == wxS("%delta"))
    return wxS("\u03B4");
  else if (txt == wxS("%epsilon"))
    return wxS("\u03B5");
  else if (txt == wxS("%zeta"))
    return wxS("\u03B6");
  else if (txt == wxS("%eta"))
    return wxS("\u03B7");
  else if (txt == wxS("%theta"))
    return wxS("\u03B8");
  else if (txt == wxS("%iota"))
    return wxS("\u03B9");
  else if (txt == wxS("%kappa"))
    return wxS("\u03BA");
  else if (txt == wxS("%lambda"))
    return wxS("\u03BB");
  else if (txt == wxS("%mu"))
    return wxS("\u03BC");
  else if (txt == wxS("%nu"))
    return wxS("\u03BD");
  else if (txt == wxS("%xi"))
    return wxS("\u03BE");
  else if (txt == wxS("%omicron"))
    return wxS("\u03BF");
  else if (txt == wxS("%pi"))
    return wxS("\u03C0");
  else if (txt == wxS("%rho"))
    return wxS("\u03C1");
  else if (txt == wxS("%sigma"))
    return wxS("\u03C3");
  else if (txt == wxS("%tau"))
    return wxS("\u03C4");
  else if (txt == wxS("%upsilon"))
    return wxS("\u03C5");
  else if (txt == wxS("%phi"))
    return wxS("\u03C6");
  else if (txt == wxS("%chi"))
    return wxS("\u03C7");
  else if (txt == wxS("%psi"))
    return wxS("\u03C8");
  else if (txt == wxS("%omega"))
    return wxS("\u03C9");
  else if (txt == wxS("%Alpha"))
    return wxS("\u0391");
  else if (txt == wxS("%Beta"))
    return wxS("\u0392");
  else if (txt == wxS("%Gamma"))
    return wxS("\u0393");
  else if (txt == wxS("%Delta"))
    return wxS("\u0394");
  else if (txt == wxS("%Epsilon"))
    return wxS("\u0395");
  else if (txt == wxS("%Zeta"))
    return wxS("\u0396");
  else if (txt == wxS("%Eta"))
    return wxS("\u0397");
  else if (txt == wxS("%Theta"))
    return wxS("\u0398");
  else if (txt == wxS("%Iota"))
    return wxS("\u0399");
  else if (txt == wxS("%Kappa"))
    return wxS("\u039A");
  else if (txt == wxS("%Lambda"))
    return wxS("\u039B");
  else if (txt == wxS("%Mu"))
    return wxS("\u039C");
  else if (txt == wxS("%Nu"))
    return wxS("\u039D");
  else if (txt == wxS("%Xi"))
    return wxS("\u039E");
  else if (txt == wxS("%Omicron"))
    return wxS("\u039F");
  else if (txt == wxS("%Pi"))
    return wxS("\u03A0");
  else if (txt == wxS("%Rho"))
    return wxS("\u03A1");
  else if (txt == wxS("%Sigma"))
    return wxS("\u03A3");
  else if (txt == wxS("%Tau"))
    return wxS("\u03A4");
  else if (txt == wxS("%Upsilon"))
    return wxS("\u03A5");
  else if (txt == wxS("%Phi"))
    return wxS("\u03A6");
  else if (txt == wxS("%Chi"))
    return wxS("\u03A7");
  else if (txt == wxS("%Psi"))
    return wxS("\u03A8");
  else if (txt == wxS("%Omega"))
    return wxS("\u03A9");

  return m_text;
}

wxString TextCell::GetSymbolUnicode(bool keepPercent) const {
  // A table rather than a chain of comparisons: this runs for every text
  // cell on every layout, and the chain compared each text with ~25 strings.
  static const std::unordered_map<wxString, wxString, wxStringHash,
                                  wxStringEqual>
    symbols = {
      {wxS("+"), wxS("+")},
      {wxS("="), wxS("=")},
      {wxS("inf"), wxS("\u221E")},
      {wxS("minf"), wxS("-\u221E")},
      {wxS("%pi"), wxS("\u03C0")},
      {wxS("<="), wxS("\u2264")},
      {wxS(">="), wxS("\u2265")},
#ifndef __WXMSW__
      {wxS(" and "), wxS(" \u22C0 ")},
      {wxS(" or "), wxS(" \u22C1 ")},
      {wxS(" xor "), wxS(" \u22BB ")},
      {wxS(" nand "), wxS(" \u22BC ")},
      {wxS(" nor "), wxS(" \u22BD ")},
      {wxS(" implies "), wxS(" \u21D2 ")},
      {wxS(" equiv "), wxS(" \u21D4 ")},
      {wxS("not"), wxS("\u00AC")},
#endif
      {wxS("->"), wxS("\u2192")},
      // The last two ones are needed for the output of let(a/b,a+1);
      {wxS("-->"), wxS("\u2794")},
      {wxS(" --> "), wxS("\u2794")},
      {wxS(" \u2212\u2192 "), wxS("\u2794")},
    };
  //! Only shown without their % if the "keep percent" option is off
  static const std::unordered_map<wxString, wxString, wxStringHash,
                                  wxStringEqual>
    percentConstants = {
      {wxS("%e"), wxS("e")},
      {wxS("%catalan"), wxS("catalan")},
      {wxS("%i"), wxS("i")},
    };

  if (const auto symbol = symbols.find(m_text); symbol != symbols.end())
    return symbol->second;
  if (!keepPercent)
    if (const auto constant = percentConstants.find(m_text);
        constant != percentConstants.end())
      return constant->second;
  return wxEmptyString;
}

wxString TextCell::GetGreekStringTeX() const {
  if (m_text == wxS("gamma"))
    return wxS("\u00C0");
  else if (m_text == wxS("zeta"))
    return wxS("\u00B0");
  else if (m_text == wxS("psi"))
    return wxS("\u00C9");

  wxString txt(m_text);
  if (txt.at(0) != '%')
    txt = wxS("%") + txt;

  if (txt == wxS("%alpha"))
    return wxS("\u00CB");
  else if (txt == wxS("%beta"))
    return wxS("\u00CC");
  else if (txt == wxS("%gamma"))
    return wxS("\u00CD");
  else if (txt == wxS("%delta"))
    return wxS("\u00CE");
  else if (txt == wxS("%epsilon"))
    return wxS("\u00CF");
  else if (txt == wxS("%zeta"))
    return wxS("\u00B0");
  else if (txt == wxS("%eta"))
    return wxS("\u00D1");
  else if (txt == wxS("%theta"))
    return wxS("\u00D2");
  else if (txt == wxS("%iota"))
    return wxS("\u00D3");
  else if (txt == wxS("%kappa"))
    return wxS("\u00D4");
  else if (txt == wxS("%lambda"))
    return wxS("\u00D5");
  else if (txt == wxS("%mu"))
    return wxS("\u00D6");
  else if (txt == wxS("%nu"))
    return wxS("\u00B7");
  else if (txt == wxS("%xi"))
    return wxS("\u00D8");
  else if (txt == wxS("%omicron"))
    return wxS("o");
  else if (txt == wxS("%pi"))
    return wxS("\u00D9");
  else if (txt == wxS("%rho"))
    return wxS("\u00DA");
  else if (txt == wxS("%sigma"))
    return wxS("\u00DB");
  else if (txt == wxS("%tau"))
    return wxS("\u00DC");
  else if (txt == wxS("%upsilon"))
    return wxS("\u00B5");
  else if (txt == wxS("%chi"))
    return wxS("\u00DF");
  else if (txt == wxS("%psi"))
    return wxS("\u00EF");
  else if (txt == wxS("%phi"))
    return wxS("\u0027");
  else if (txt == wxS("%omega"))
    return wxS("\u0021");
  else if (txt == wxS("%Alpha"))
    return wxS("A");
  else if (txt == wxS("%Beta"))
    return wxS("B");
  else if (txt == wxS("%Gamma"))
    return wxS("\u00C0");
  else if (txt == wxS("%Delta"))
    return wxS("\u00C1");
  else if (txt == wxS("%Epsilon"))
    return wxS("E");
  else if (txt == wxS("%Zeta"))
    return wxS("Z");
  else if (txt == wxS("%Eta"))
    return wxS("H");
  else if (txt == wxS("%Theta"))
    return wxS("\u00C2");
  else if (txt == wxS("%Iota"))
    return wxS("I");
  else if (txt == wxS("%Kappa"))
    return wxS("K");
  else if (txt == wxS("%Lambda"))
    return wxS("\u00C3");
  else if (txt == wxS("%Mu"))
    return wxS("M");
  else if (txt == wxS("%Nu"))
    return wxS("N");
  else if (txt == wxS("%Xi"))
    return wxS("\u00C4");
  else if (txt == wxS("%Omicron"))
    return wxS("O");
  else if (txt == wxS("%Pi"))
    return wxS("\u00C5");
  else if (txt == wxS("%Rho"))
    return wxS("P");
  else if (txt == wxS("%Sigma"))
    return wxS("\u00C6");
  else if (txt == wxS("%Tau"))
    return wxS("T");
  else if (txt == wxS("%Upsilon"))
    return wxS("Y");
  else if (txt == wxS("%Phi"))
    return wxS("\u00C8");
  else if (txt == wxS("%Chi"))
    return wxS("X");
  else if (txt == wxS("%Psi"))
    return wxS("\u00C9");
  else if (txt == wxS("%Omega"))
    return wxS("\u00CA");

  return wxEmptyString;
}

wxString TextCell::GetSymbolTeX() const {
  if (m_text == wxS("inf"))
    return wxS("\u0031");
  if (m_text == wxS("minf"))
    return wxS("-\u0031");
  else if (m_text == wxS("+"))
    return wxS("+");
  else if (m_text == wxS("%pi"))
    return wxS("\u00D9");
  else if (m_text == wxS("="))
    return wxS("=");
  else if (m_text == wxS("->"))
    return wxS("\u0021");
  else if (m_text == wxS(">="))
    return wxS("\u00D5");
  else if (m_text == wxS("<="))
    return wxS("\u00D4");
  /*
    else if (m_text == wxS(" and "))
    return wxS(" \u005E ");
    else if (m_text == wxS(" or "))
    return wxS(" \u005F ");
    else if (m_text == wxS(" nand "))
    return wxS(" \u0022 ");
    else if (m_text == wxS(" nor "))
    return wxS(" \u0023 ");
    else if (m_text == wxS(" eq "))
    return wxS(" \u002C ");
    else if (m_text == wxS(" implies "))
    return wxS(" \u0029 ");
    else if (m_text == wxS("not"))
    return wxS("\u003A");
    else if (m_text == wxS(" xor "))
    return wxS("\u00C8");
  */

  return wxEmptyString;
}

// RegExes all TextCells share.
wxRegEx TextCell::m_unescapeRegEx(wxS("\\\\(.)"));
wxRegEx TextCell::m_roundingErrorRegEx1(wxS("\\.000000000000[0-9]+$"));
wxRegEx TextCell::m_roundingErrorRegEx2(wxS("\\.999999999999[0-9]+$"));
wxRegEx TextCell::m_roundingErrorRegEx3(wxS("\\.000000000000[0-9]+e"));
wxRegEx TextCell::m_roundingErrorRegEx4(wxS("\\.999999999999[0-9]+e"));
