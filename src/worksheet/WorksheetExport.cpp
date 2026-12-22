// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2012-2013 Doug Ilijev <doug.ilijev@gmail.com>
//            (C) 2015-2026 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  The document serializers declared in WorksheetExport.h.

  The code was moved verbatim out of Worksheet.cpp; see the header for why it
  lives here. test_WorksheetExport pins the byte-exact output.
*/

#include "WorksheetExport.h"
#include "Configuration.h"
#include "CellPointers.h"
#include "Dirstructure.h"
#include "MarkDown.h"
#include "UrlDetection.h"
#include "Version.h"
#include "WXMformat.h"
#include "WXMXformat.h"
#include "cells/AnimationCell.h"
#include "cells/AttachmentCell.h"
#include "cells/CellList.h"
#include "cells/EditorCell.h"
#include "cells/GroupCell.h"
#include "cells/ImgCell.h"
#include "cells/ImgCellBase.h"
#include "cells/MatrCell.h"
#include "graphical_io/BitmapOut.h"
#include "graphical_io/SVGout.h"
#include <wx/base64.h>
#include <wx/config.h>
#include <wx/dcmemory.h>
#include <wx/file.h>
#include <wx/filefn.h>
#include <wx/filename.h>
#include <wx/log.h>
#include <wx/mstream.h>
#include <wx/sstream.h>
#include <wx/tokenzr.h>
#include <wx/txtstrm.h>
#include <wx/uri.h>
#include <wx/wfstream.h>
#include <wx/xml/xml.h>
#include <functional>

namespace {

//! Returns the index in (%i...) or (%o...)
int GetCellIndex(Cell *cell) {
  if (!cell)
    return -1;
  wxString strindex = cell->ToString().Trim(); //(%i...)
  long temp;
  if (!strindex.Mid(3, strindex.Len() - 4).ToLong(&temp))
    return -1;
  return temp;
}

//! Simple iterator over a Maxima input string, skipping comments and strings
class SimpleMathConfigurationIterator {
public:
  explicit SimpleMathConfigurationIterator(const wxString &ainput)
    : pos(0), input(ainput) {
    // skip strings or comments at string start
    SkipStringsAndComments();
  }

  void operator++() {
    pos++;
    SkipStringsAndComments();
  }

  bool isValid() const
    { return pos < input.length(); }

  inline wxChar operator*() const
    { return input.at(pos); }

  std::size_t pos;

  //! reference to the input string
  const wxString &input;

private:
  //! Moves pos past any strings and comments that start at it
  void SkipStringsAndComments() {
    bool skipped = true;
    while (pos < input.length() && skipped) {
      const std::size_t oldpos = pos;
      if (input.at(pos) == '"') { // skip strings
        pos++;                 // skip leading "
        while (pos < input.length() && input.at(pos) != '"')
          pos++;
        pos++; // skip trailing "
      }
      if (pos + 1 < input.length() && input.at(pos) == '/' &&
          input.at(pos + 1) == '*') { // skip comments
        pos += 2;                  // skip /*
        while (pos + 1 < input.length() &&
               (input.at(pos) != '*' || input.at(pos + 1) != '/'))
          pos++;
        pos += 2; // skip */ (or run past the end of an unterminated comment)
      }
      skipped = (pos != oldpos);
    }
  }
};

/*! Reads the document's style settings from the config and writes the
  HTML stylesheet (fonts, colours, per-style bold/italic, and the
  layout rules for equations, code cells, headings, ...).

  Split out of ExportToHTML: it only reads the configuration and writes to
  the css stream, and is by far the largest self-contained chunk of the
  exporter. versionString is passed in because ExportToHTML also
  stamps them into the document body.
 */
void WriteHtmlStyleSheet(wxTextOutputStream &css, wxConfigBase *config) {
  wxString font, fontTitle, fontSection, fontSubsection, fontSubsubsection,
    fontHeading5, fontHeading6, fontText;
  wxString colorInput(wxS("blue"));
  wxString colorPrompt(wxS("red"));
  wxString colorText(wxS("black")), colorTitle(wxS("black")),
    colorSection(wxS("black")), colorSubSec(wxS("black")),
    colorSubsubSec(wxS("black")), colorHeading5(wxS("black")),
    colorHeading6(wxS("black"));
  wxString colorCodeVariable = wxS("rgb(0,128,0)");
  wxString colorCodeFunction = wxS("rgb(128,0,0)");
  wxString colorCodeComment = wxS("rgb(64,64,64)");
  wxString colorCodeNumber = wxS("rgb(128,64,0)");
  wxString colorCodeString = wxS("rgb(0,0,128)");
  wxString colorCodeOperator = wxS("rgb(0,0,128)");
  wxString colorCodeLisp = wxS("rgb(255,0,128)");
  wxString colorCodeEndOfLine = wxS("rgb(192,192,192)");

  wxString colorTextBg(wxS("white"));
  wxString colorBg(wxS("white"));

  // bold and italic
  bool boldInput = false;
  bool italicInput = false;
  bool boldPrompt = false;
  bool italicPrompt = false;
  bool boldString = false;
  bool italicString = false;

  bool boldTitle = false;
  bool italicTitle = false;
  bool underTitle = false;
  bool boldSection = false;
  bool italicSection = false;
  bool underSection = false;
  bool boldSubsection = false;
  bool boldSubsubsection = false;
  bool boldHeading5 = false;
  bool boldHeading6 = false;
  bool italicSubsection = false;
  bool italicSubsubsection = false;
  bool italicHeading5 = false;
  bool italicHeading6 = false;
  bool underSubsection = false;
  bool underSubsubsection = false;
  bool underHeading5 = false;
  bool underHeading6 = false;

  int fontSize = 12;
  // main fontsize
  config->Read(wxS("fontSize"), &fontSize);

  // read fonts
  config->Read(wxS("Style/fontname"), &font);
  config->Read(wxS("Style/Title/fontname"), &fontTitle);
  config->Read(wxS("Style/Section/fontname"), &fontSection);
  config->Read(wxS("Style/Subsection/fontname"), &fontSubsection);
  config->Read(wxS("Style/Subsubsection/fontname"), &fontSubsubsection);
  config->Read(wxS("Style/Heading5/fontname"), &fontHeading5);
  config->Read(wxS("Style/Heading6/fontname"), &fontHeading6);
  config->Read(wxS("Style/Text/fontname"), &fontText);

  // read colors
  config->Read(wxS("Style/Input/color"), &colorInput);
  config->Read(wxS("Style/MainPrompt/color"), &colorPrompt);
  config->Read(wxS("Style/Text/color"), &colorText);
  config->Read(wxS("Style/Section/color"), &colorSection);
  config->Read(wxS("Style/Subsection/color"), &colorSubSec);
  config->Read(wxS("Style/Subsubsection/color"), &colorSubsubSec);
  config->Read(wxS("Style/Heading5/color"), &colorHeading5);
  config->Read(wxS("Style/Heading6/color"), &colorHeading6);
  config->Read(wxS("Style/Title/color"), &colorTitle);
  config->Read(wxS("Style/TextBackground/color"), &colorBg);
  config->Read(wxS("Style/Background/color"), &colorTextBg);

  config->Read(wxS("Style/CodeHighlighting/Variable/color"),
               &colorCodeVariable);
  config->Read(wxS("Style/CodeHighlighting/Function/color"),
               &colorCodeFunction);
  config->Read(wxS("Style/CodeHighlighting/Comment/color"), &colorCodeComment);
  config->Read(wxS("Style/CodeHighlighting/Number/color"), &colorCodeNumber);
  config->Read(wxS("Style/CodeHighlighting/String/color"), &colorCodeString);
  config->Read(wxS("Style/CodeHighlighting/Operator/color"),
               &colorCodeOperator);
  config->Read(wxS("Style/CodeHighlighting/Lisp/color"), &colorCodeLisp);

  // read bold and italic
  config->Read(wxS("Style/Input/bold"), &boldInput);
  config->Read(wxS("Style/String/bold"), &boldString);
  config->Read(wxS("Style/Input/italic"), &italicInput);
  config->Read(wxS("Style/String/italic"), &italicString);
  config->Read(wxS("Style/MainPrompt/bold"), &boldPrompt);
  config->Read(wxS("Style/MainPrompt/italic"), &italicPrompt);

  config->Read(wxS("Style/Title/bold"), &boldTitle);
  config->Read(wxS("Style/Title/italic"), &italicTitle);
  config->Read(wxS("Style/Title/underlined"), &underTitle);
  config->Read(wxS("Style/Section/bold"), &boldSection);
  config->Read(wxS("Style/Section/italic"), &italicSection);
  config->Read(wxS("Style/Section/underlined"), &underSection);
  config->Read(wxS("Style/Subsection/bold"), &boldSubsection);
  config->Read(wxS("Style/Subsection/italic"), &italicSubsection);
  config->Read(wxS("Style/Subsection/underlined"), &underSubsection);
  config->Read(wxS("Style/Subsubsection/bold"), &boldSubsubsection);
  config->Read(wxS("Style/Subsubsection/italic"), &italicSubsubsection);
  config->Read(wxS("Style/Subsubsection/underlined"), &underSubsubsection);
  config->Read(wxS("Style/Heading5/bold"), &boldHeading5);
  config->Read(wxS("Style/Heading5/italic"), &italicHeading5);
  config->Read(wxS("Style/Heading5/underlined"), &underHeading5);
  config->Read(wxS("Style/Heading6/bold"), &boldHeading6);
  config->Read(wxS("Style/Heading6/italic"), &italicHeading6);
  config->Read(wxS("Style/Heading6/underlined"), &underHeading6);

  // BODY STYLE
  css << wxS("body {\n");
  if (font.Length()) {
    css << wxS("  font-family: ") + font + wxS(";\n");
  }
  if (colorBg.Length()) {
    wxColour color(colorBg);
    css << wxS("  background-color: ") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";\n");
  }
  css << wxS("}\n");

  // INPUT STYLE
  css << wxS(".input {\n");
  if (colorInput.Length()) {
    wxColour color(colorInput);
    css << wxS("  color: \n") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";\n");
  }
  if (boldInput)
    css << wxS("  font-weight: bold;\n");
  if (italicInput)
    css << wxS("  font-style: italic;\n");
  css << wxS("}\n");

  // COMMENT STYLE
  css << wxS(".comment {\n");
  if (fontText.Length()) {
    css << wxS("  font-family: ") + fontText + wxS(";\n");
  }

  if (colorText.Length()) {
    wxColour color(colorText);
    css << wxS("  color: ") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";\n");
  }
  if (colorTextBg.Length()) {
    wxColour color(colorTextBg);
    css << wxS("  background-color: ") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";\n");
  }
  css << wxS("  padding: 2mm;\n");
  css << wxS("}\n");

  // Colors for code highlighting
  if (colorCodeVariable.Length()) {
    wxColour color(colorCodeVariable);
    css << wxS(".code_variable {\n");
    css << wxS("  color: \n") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";\n");
    css << wxS("}\n");
  }

  css << wxS("p {\n");
  css << wxS("  margin-top: 0em;\n");
  css << wxS("  margin-bottom: 0em;\n");
  css << wxS("}\n");

  if (colorCodeFunction.Length()) {
    wxColour color(colorCodeFunction);
    css << wxS(".code_function {\n\n");
    css << wxS("  color: ") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";\n");
    css << wxS("}\n");
  }

  if (colorCodeComment.Length()) {
    wxColour color(colorCodeComment);
    css << wxS(".code_comment {\n");
    css << wxS("  color: ") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";\n");
    css << wxS("}\n");
  }

  if (colorCodeNumber.Length()) {
    wxColour color(colorCodeNumber);
    css << wxS(".code_number {\n");
    css << wxS("  color: ") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";\n");
    css << wxS("}\n");
  }

  if (colorCodeString.Length()) {
    wxColour color(colorCodeString);
    css << wxS(".code_string {\n");
    css << wxS("  color: ") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";\n");
    css << wxS("}\n");
  }

  if (colorCodeOperator.Length()) {
    wxColour color(colorCodeOperator);
    css << wxS(".code_operator {\n");
    css << wxS("  color: ") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";\n");
    css << wxS("}\n");
  }

  if (colorCodeLisp.Length()) {
    wxColour color(colorCodeLisp);
    css << wxS(".code_lisp {\n");
    css << wxS("  color: ") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";\n");
    css << wxS("}\n");
  }

  if (colorCodeEndOfLine.Length()) {
    wxColour color(colorCodeEndOfLine);
    css << wxS(".code_endofline {\n");
    css << wxS("  color: ") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";");
    css << wxS("}\n");
  }

  // SMOOTHER IMAGE SCALING FOR THE IE
  css << "img {\n";
  css << wxS("  -ms-interpolation-mode: bicubic;\n");
  css << wxS("}\n");

  // IMAGE STYLE
  css << wxS(".image {\n");
  if (fontText.Length()) {
    css << wxS("  font-family: ") + fontText + wxS(";\n");
  }
  if (colorText.Length()) {
    wxColour color(colorText);
    css << wxS("  color: ") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";\n");
  }
  css << wxS("  padding: 2mm;\n");
  css << wxS("}\n");

  // SECTION STYLE
  css << wxS(".section {\n");
  if (fontSection.Length()) {
    css << wxS("  font-family: ") + fontSection + wxS(";\n");
  }
  if (colorSection.Length()) {
    wxColour color(colorSection);
    css << wxS("  color: ") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";\n");
  }
  if (boldSection)
    css << wxS("  font-weight: bold;\n");
  if (underSection)
    css << wxS("  text-decoration: underline;\n");
  if (italicSection)
    css << wxS("  font-style: italic;\n");
  css << wxS("  font-size: 1.5em;\n");
  css << wxS("  padding: 2mm;\n");
  css << wxS("}\n");

  // SUBSECTION STYLE
  css << wxS(".subsect {\n");
  if (fontSubsection.Length()) {
    css << wxS("  font-family: ") + fontSubsection + wxS(";\n");
  }
  if (colorSubSec.Length()) {
    wxColour color(colorSubSec);
    css << wxS("  color: ") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";\n");
  }
  if (boldSubsection)
    css << wxS("  font-weight: bold;\n");
  if (underSubsection)
    css << wxS("  text-decoration: underline;\n");
  if (italicSubsection)
    css << wxS("  font-style: italic;\n");
  css << wxS("  font-size: 1.2em;\n");
  css << wxS("  padding: 2mm;\n");
  css << wxS("}\n");

  // SUBSUBSECTION STYLE
  css << wxS(".subsubsect {\n");
  if (fontSubsubsection.Length()) {
    css << wxS("  font-family: ") + fontSubsubsection + wxS(";\n");
  }
  if (colorSubsubSec.Length()) {
    wxColour color(colorSubsubSec);
    css << wxS("  color: ") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";\n");
  }
  if (boldSubsubsection)
    css << wxS("  font-weight: bold;\n");
  if (underSubsubsection)
    css << wxS("  text-decoration: underline;\n");
  if (italicSubsubsection)
    css << wxS("  font-style: italic;\n");
  css << wxS("  font-size: 1.2em;\n");
  css << wxS("  padding: 2mm;\n");
  css << wxS("}\n");

  // HEADING5 STYLE
  css << wxS(".heading5 {\n");
  if (fontHeading5.Length()) {
    css << wxS("  font-family: ") + fontHeading5 + wxS(";\n");
  }
  if (colorHeading5.Length()) {
    wxColour color(colorHeading5);
    css << wxS("  color: ") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";\n");
  }
  if (boldHeading5)
    css << wxS("  font-weight: bold;\n");
  if (underHeading5)
    css << wxS("  text-decoration: underline;\n");
  if (italicHeading5)
    css << wxS("  font-style: italic;\n");
  css << wxS("  font-size: 1.2em;\n");
  css << wxS("  padding: 2mm;\n");
  css << wxS("}\n");

  // HEADING6 STYLE
  css << wxS(".heading6 {\n");
  if (fontHeading6.Length()) {
    css << wxS("  font-family: ") + fontHeading6 + wxS(";\n");
  }
  if (colorHeading6.Length()) {
    wxColour color(colorHeading6);
    css << wxS("  color: ") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";\n");
  }
  if (boldHeading6)
    css << wxS("  font-weight: bold;\n");
  if (underHeading6)
    css << wxS("  text-decoration: underline;\n");
  if (italicHeading6)
    css << wxS("  font-style: italic;\n");
  css << wxS("  font-size: 1.2em;\n");
  css << wxS("  padding: 2mm;\n");
  css << wxS("}\n");

  // TITLE STYLE
  css << wxS(".title {\n");
  if (fontTitle.Length()) {
    css << wxS("  font-family: ") + fontTitle + wxS(";\n");
  }
  if (colorTitle.Length()) {
    wxColour color(colorTitle);
    css << wxS("  color: ") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";\n");
  }
  if (boldTitle)
    css << wxS("  font-weight: bold;\n");
  if (underTitle)
    css << wxS("  text-decoration: underline;\n");
  if (italicTitle)
    css << wxS("  font-style: italic;\n");
  css << wxS("  font-size: 2em;\n");
  css << wxS("  padding: 2mm;\n");
  css << wxS("}\n");

  // PROMPT STYLE
  css << wxS(".prompt {\n");
  if (colorPrompt.Length()) {
    wxColour color(colorPrompt);
    css << wxS("  color: ") +
      color.GetAsString(wxC2S_CSS_SYNTAX) +
      wxS(";\n");
  }
  if (boldPrompt)
    css << wxS("  font-weight: bold;\n");
  if (italicPrompt)
    css << wxS("  font-style: italic;\n");
  css << wxS("}\n");

  // EQUATION + LABEL (MathML export)
  // The equation label ("(%o1)") is laid out beside the <math> as HTML so it
  // stays visible on native-MathML browsers, which no longer support
  // <mlabeledtr>. A two-column grid keeps the label at the left margin; the
  // equation lives in the second column, whose horizontal alignment is set in
  // one place (justify-self below) so it is easy to override.
  css << wxS(".equation {\n");
  css << wxS("  display: grid;\n");
  css << wxS("  grid-template-columns: auto 1fr;\n");
  css << wxS("  align-items: baseline;\n");
  css << wxS("  column-gap: 1em;\n");
  css << wxS("  margin: 0.3em 0;\n");
  css << wxS("}\n");
  css << wxS(".eqlabel {\n");
  css << wxS("  grid-column: 1;\n");
  if (colorPrompt.Length()) {
    wxColour color(colorPrompt);
    css << wxS("  color: ") + color.GetAsString(wxC2S_CSS_SYNTAX) + wxS(";\n");
  }
  css << wxS("}\n");
  css << wxS(".equation > math {\n");
  css << wxS("  grid-column: 2;\n");
  css << wxS("  /* Equation alignment. This is the single place to change how\n");
  css << wxS("     exported equations line up: use left, center or right. */\n");
  css << wxS("  justify-self: left;\n");
  css << wxS("}\n");
  // Plain (non-math) Maxima output -- messages, warnings, errors and strings
  // -- shares the equation grid so it lines up with the equations above and
  // below it, but is emitted as ordinary text rather than as a <math> element
  // or a rendered image.
  css << wxS(".equation > .outputtext {\n");
  css << wxS("  grid-column: 2;\n");
  css << wxS("  justify-self: left;\n");
  css << wxS("  white-space: pre-wrap;\n");
  css << wxS("}\n");
  // An equation holding a matrix the worksheet shows in a scrolling viewport
  // (Configuration::OversizedMatrices::scroll, or wx_matrix()'s
  // oversized=scroll) gets one in the browser, too, rather than running off
  // the page or, as an image, being shrunk until it is unreadable. 80vh
  // mirrors the 80% of the window a scrolling matrix may be tall on screen.
  // As a grid item it needs min-width: 0, or the 1fr column would grow to the
  // equation's full width instead of letting it scroll.
  css << wxS(".matrixscroll {\n");
  css << wxS("  overflow: auto;\n");
  css << wxS("  max-height: 80vh;\n");
  css << wxS("}\n");
  css << wxS(".equation > .matrixscroll {\n");
  css << wxS("  grid-column: 2;\n");
  css << wxS("  min-width: 0;\n");
  css << wxS("}\n");

  // TABLES
  css << wxS("table {\n");
  css << wxS("  border: 0px;\n");
  css << wxS("}\n");
  css << wxS("td {\n");
  css << wxS("  vertical-align: top;\n");
  css << wxS("  padding: 1mm;\n");
  css << wxS("}\n");
}

} // namespace

void WorksheetExport::AddLineToFile(wxTextFile &output, const wxString &s) {
  if (s == wxS("\n") || s == wxEmptyString)
    output.AddLine(wxEmptyString);
  else {
    wxStringTokenizer lines(s, wxS("\n"), wxTOKEN_RET_EMPTY_ALL);
    wxString line;

    while (lines.HasMoreTokens()) {
      line = lines.GetNextToken();
      if (lines.HasMoreTokens() || !line.IsEmpty())
        output.AddLine(line);
    }
  }
}

void WorksheetExport::CalculateReorderedCellIndices(GroupCell *tree, int &cellIndex,
                                                    std::vector<int> &cellMap) {
  for (auto &tmp : OnList(tree)) {
    if (!tmp.IsHidden() && tmp.GetGroupType() == GC_TYPE_CODE) {
      wxString input;
      Cell *prompt = tmp.GetPrompt();
      const Cell *cell = tmp.GetEditable();

      if (cell)
        input = cell->ToString();

      if (prompt && cell && input.Len() > 0) {
        int outputExpressions = 0;
        int initialHiddenExpressions = 0;
        SimpleMathConfigurationIterator it(input);
        for (; it.isValid(); ++it) {
          switch (*it) {
          case '$':
            if (initialHiddenExpressions == outputExpressions)
              initialHiddenExpressions++;
            [[fallthrough]];
          case ';':
            outputExpressions++;
          }
        }

        long promptIndex = GetCellIndex(prompt);
        long outputIndex =
          GetCellIndex(tmp.GetLabel()) - initialHiddenExpressions;
        if (promptIndex >= 0)
          {
            std::size_t index = promptIndex;
            if (outputIndex < 0 && initialHiddenExpressions < outputExpressions) {
              // input index, but no output index means the expression was
              // evaluated, but produced no result
              //  => it is invalid and should be ignored
              outputExpressions = 0;
            } else if (index + outputExpressions > cellMap.size())
              cellMap.resize(index + outputExpressions);
            for (int i = 0; i < outputExpressions; i++)
              cellMap.at(index + i) = cellIndex + i;
          }

        cellIndex += outputExpressions; // new cell index
      }
    }

    if (tmp.GetHiddenTree())
      CalculateReorderedCellIndices(tmp.GetHiddenTree(), cellIndex, cellMap);
  }
}

void WorksheetExport::ExportToMAC(wxTextFile &output, GroupCell *tree, bool wxm,
                                  const std::vector<int> &cellMap,
                                  bool fixReorderedIndices) {
  //
  // Write contents
  //
  for (auto &tmp : OnList(tree)) {
    AddLineToFile(output, Format::TreeToWXM(&tmp, wxm));

    if (wxm && tmp.GetGroupType() == GC_TYPE_CODE) {
      const EditorCell *txt = tmp.GetEditable();
      if (txt && fixReorderedIndices) {
        wxString input = txt->ToString(true);

        for (SimpleMathConfigurationIterator it =
               SimpleMathConfigurationIterator(input);
             it.pos + 1 < it.input.length(); ++it)
          if (*it == '%' &&
              (input.at(it.pos + 1) == 'i' || input.at(it.pos + 1) == 'o') &&
              (it.pos == 0 || input.at(it.pos - 1) != '%')) {
            it.pos += 2;
            unsigned int startPos = it.pos;
            unsigned int temp = 0;
            for (; it.pos < input.Length() && (*it >= '0' && *it <= '9');
                 ++it.pos)
              temp = temp * 10 + (*it - '0');
            if (temp >= cellMap.size() || cellMap.at(temp) < 1)
              continue;
            wxString tempstr;
            tempstr << cellMap.at(temp);
            input.replace(startPos, it.pos - startPos, tempstr);
            it.pos = startPos + tempstr.length();
          }
      }
    }
  }
}

namespace {
/*! Write the LaTeX preamble: document class, packages and the helper macros.

  Everything the TeX export emits ahead of \begin{document} -- the
  \documentclass (with the user's configured class/options), the package list
  (with the \ifPDFTeX inputenc-vs-fontspec/unicode-math split), the
  \includeimage sizing macro, the \abs operator and the label colour, plus any
  user-supplied preamble. Split out of ExportToTeX so the exporter body reads as
  preamble / contents / footer.
 */
void WriteTeXPreamble(wxTextOutputStream &output, Configuration *configuration) {
  if (configuration->DocumentclassOptions().IsEmpty())
    output << "\\documentclass{" + configuration->Documentclass() + "}\n\n";
  else
    output << "\\documentclass[" + configuration->DocumentclassOptions() +
      "]{" + configuration->Documentclass() + "}\n\n";
  // cppcheck-suppress unknownMacro
  output << wxS("%% Created with wxMaxima " WXMAXIMA_VERSION "\n\n");
  // graphicx loads all the code needed in order to include graphics; animate
  // lets \animategraphics embed the frames of an animation as a real animation
  // that plays in PDF viewers supporting it (and shows the first frame in the
  // rest). url typesets the links in text cells.
  output << wxS(R"TEX(\setlength{\parskip}{\medskipamount}
\setlength{\parindent}{0pt}
\usepackage{iftex}
\ifPDFTeX
  % PDFLaTeX or LaTeX
  \usepackage[utf8]{inputenc}
  \usepackage[T1]{fontenc}
  \DeclareUnicodeCharacter{00B5}{\ensuremath{\mu}}
\else
  %  XeLaTeX or LuaLaTeX
  \usepackage{fontspec}
\fi
% Plain latex writes a DVI file, whose default driver (dvips) can only
% include EPS images, while the plots are PNG files. dvipdfmx can include
% them (it finds their size with extractbb, which TeX Live may run). Every
% package with a driver of its own (graphics, color, hyperref, the l3
% backend animate uses) has to agree on it, which only a global option
% achieves; \PassOptionsToPackage{...}{graphicx,color} was ignored.
\makeatletter
\ifpdf\else\ifXeTeX\else
  \g@addto@macro\@classoptionslist{,dvipdfmx}
\fi\fi
\makeatother
\usepackage{graphicx}
\usepackage{animate}
\usepackage{url}
)TEX");

  // Carries the worksheet itself inside the PDF as a file attachment, so the
  // document and the session that produced it cannot be separated. attachfile2
  // rather than attachfile: the older package fails under LuaLaTeX, while this
  // one works on pdfTeX, LuaTeX and XeTeX alike. Only loaded when there is
  // something to attach, so nobody needs the package otherwise.
  if (configuration->ExportContainsWXMX())
    output << wxS("\\usepackage{attachfile2}\n");
  // color: we want to color the labels and text cells.
  output << wxS(R"TEX(\usepackage{color}
\usepackage[leqno]{amsmath}
)TEX");
  // On the modern Unicode engines (XeLaTeX/LuaLaTeX) unicode-math lets the
  // document typeset arbitrary Unicode maths directly -- so a symbol wxMaxima
  // doesn't translate to a LaTeX command still renders instead of vanishing or
  // breaking the build. It must be loaded after amsmath, and only there (pdfTeX
  // has no Unicode-math font machinery; it keeps the inputenc path above).
  // amssymb has the symbols a text cell can contain that plain LaTeX lacks
  // (\nexists, \blacksquare, \leadsto, ...); unicode-math has them all.
  output << wxS(R"TEX(\ifPDFTeX
  \usepackage{amssymb}
\else
  \usepackage{unicode-math}
  % unicode-math calls amssymb's \blacksquare (an end-of-proof sign) \QED.
  \AtBeginDocument{\providecommand{\blacksquare}{\QED}}
\fi
)TEX");

  // Latin Modern has no Cyrillic, no arrows like U+2196, ... (testbench_simple
  // has them all). On the Unicode engines a character the fonts lack is taken
  // from a fallback font, if one is installed: LuaTeX's luaotfload looks every
  // missing glyph up in a list of fonts; XeTeX has no such thing, so its
  // interchar tokens switch to one font for whole blocks of characters (the
  // same trick ucharclasses uses). TextCell::ToTeX() sets such letters in
  // maths through \text{}, as the maths fonts would lack them, too. pdfLaTeX
  // has no way to do this with the fonts it has.
  output << wxS(R"TEX(\ifPDFTeX\else
  % Letters and signs Latin Modern doesn't have (Cyrillic, arrows, ...) are
  % taken from the first of these fonts that is installed and has them.
  \def\wxmaximafallbackfonts{}
  \def\wxmaximafallbackfirst{}
  \def\wxmaximaaddfallback#1{%
    \IfFontExistsTF{#1}{%
      \ifx\wxmaximafallbackfirst\empty\def\wxmaximafallbackfirst{#1}\fi
      \edef\wxmaximafallbackfonts{\wxmaximafallbackfonts "#1:mode=node;",}}{}}
  \wxmaximaaddfallback{FreeSerif}
  \wxmaximaaddfallback{DejaVu Serif}
  \wxmaximaaddfallback{DejaVu Sans}
  % XeTeX finds a font by its name only if fontconfig knows it, which may
  % not be the case for the ones in TeX Live itself.
  \ifXeTeX
    \wxmaximaaddfallback{FreeSerif.otf}
    \wxmaximaaddfallback{DejaVuSerif.ttf}
  \fi
  \ifx\wxmaximafallbackfirst\empty\else
    \ifLuaTeX
      % luaotfload looks each missing glyph up in the whole list.
      \directlua{luaotfload.add_fallback("wxmaximafallback",
        {\wxmaximafallbackfonts})}
      \setmainfont{Latin Modern Roman}[RawFeature={fallback=wxmaximafallback}]
    \else
      % XeTeX has no fallback: these characters switch to the first font.
      \newfontfamily\wxmaximafallbackfont{\wxmaximafallbackfirst}
      \newXeTeXintercharclass\wxmaximafallbackclass
      \def\wxmaximafallbackrange#1#2{%
        \count255=#1\relax
        \loop\ifnum\count255<#2\relax
          \XeTeXcharclass\count255=\wxmaximafallbackclass
          \advance\count255 by 1
        \repeat}
      \wxmaximafallbackrange{"0400}{"2000}
      \wxmaximafallbackrange{"2190}{"2300}
      \wxmaximafallbackrange{"25A0}{"27C0}
      \XeTeXinterchartokenstate=1
      \XeTeXinterchartoks 0 \wxmaximafallbackclass = {\begingroup\wxmaximafallbackfont}
      \XeTeXinterchartoks 4095 \wxmaximafallbackclass = {\begingroup\wxmaximafallbackfont}
      \XeTeXinterchartoks \wxmaximafallbackclass 0 = {\endgroup}
      \XeTeXinterchartoks \wxmaximafallbackclass 4095 = {\endgroup}
    \fi
  \fi
\fi
)TEX");

  // \includeimage shrinks a picture the user has included if it is higher or
  // wider than the page, and \abs is an operator for abs commands that are long
  // enough to be broken into lines.
  output << wxS(R"TEX(\usepackage{ifthen}
\newsavebox{\picturebox}
\newlength{\pictureboxwidth}
\newlength{\pictureboxheight}
\newcommand{\includeimage}[1]{
    \savebox{\picturebox}{\includegraphics{#1}}
    \settoheight{\pictureboxheight}{\usebox{\picturebox}}
    \settowidth{\pictureboxwidth}{\usebox{\picturebox}}
    \ifthenelse{\lengthtest{\pictureboxwidth > .95\linewidth}}
    {
        \includegraphics[width=.95\linewidth,height=.80\textheight,keepaspectratio]{#1}
    }
    {
        \ifthenelse{\lengthtest{\pictureboxheight>.80\textheight}}
        {
            \includegraphics[width=.95\linewidth,height=.80\textheight,keepaspectratio]{#1}

        }
        {
            \includegraphics{#1}
        }
    }
}
\newlength{\thislabelwidth}
\DeclareMathOperator{\abs}{abs}

\definecolor{labelcolor}{RGB}{100,0,0}

)TEX");

  // Add an eventual preamble requested by the user.
  wxString texPreamble = configuration->TexPreamble();
  if (!texPreamble.IsEmpty())
    output << texPreamble << wxS("\n\n");
}
} // namespace

namespace {
/*! The width the LaTeX export lays equations out for, in em

  LaTeX's standard classes make the text 345pt wide at 10pt (32.7em at 11pt,
  32.5em at 12pt), and an equation's tag takes a few em of that. The font
  wxMaxima measures with is usually wider than Latin Modern, so a layout this
  wide still fits. It is a guess, though: a document class, its options or a
  preamble can make the page anything.
*/
constexpr long texLineWidth_em = 30;

/*! A copy of the worksheet, laid out for the width of a LaTeX page

  LaTeX can't break a \\frac or a \\sqrt, nor a line inside a displayed
  equation. So the export lays a copy of the worksheet out as wxMaxima would
  for a window that narrow: a fraction or root that doesn't fit is shown in
  its linear form, and the lines are broken where wxMaxima would. With
  Configuration::TeXFollowsLayout() set, the cells' ToTeX() follow that
  (see Cell::TeXLinear() and GroupCell::ToTeXCodeCell()).
*/
class TeXLayout {
public:
  TeXLayout(GroupCell *tree, const Configuration &source)
    : m_bitmap(10, 10), m_dc(m_bitmap), m_configuration(source) {
    // A copy of the user's settings, which must not be written back.
    m_configuration.MakeTemporary();
    // Cells of our own, so nothing done with them (their selection, say)
    // touches the worksheet's.
    m_configuration.SetDocumentCellPointers(&m_documentPointers);
    m_configuration.SetViewCellPointers(&m_viewPointers);
    m_configuration.GnuplotCommand(source.GnuplotCommand());
    m_configuration.SetRecalcContext(m_dc);
    m_configuration.SetWorkSheet(nullptr);
    m_configuration.SetZoomFactor_temporarily(1.0);
    m_configuration.TeXFollowsLayout(true);
    // LaTeX gets every digit of a long number, whatever the window shows, so
    // the layout has to measure and break all of them.
    m_configuration.ShowAllDigits(true);
    m_configuration.LineBreaksInLongNums(true);
    // The maths' line breaker takes the canvas width minus the indentation,
    // the label column and a margin (Cell::BreakLines_List()).
    m_configuration.SetCanvasSize(
      wxSize(m_configuration.Scale_Px(
               m_configuration.GetMathFontSize().Get() * texLineWidth_em) +
             m_configuration.GetIndent() +
             m_configuration.Scale_Px(m_configuration.GetLabelWidth()) +
             m_configuration.Scale_Px(5),
             1000000));
    if (!tree)
      return;
    m_tree = tree->CopyList();
    m_tree->SetConfigurationList(&m_configuration);
    m_tree->ResetSize();
    // Twice, as printing does: the first pass can change what the second one
    // sees (the width of labels, for example).
    for (int pass = 0; pass < 2; pass++) {
      m_configuration.RecalculateForce();
      for (GroupCell &group : OnList(m_tree.get()))
        group.Recalculate();
    }
  }
  GroupCell *GetTree() const { return m_tree.get(); }

private:
  wxBitmap m_bitmap;
  wxMemoryDC m_dc;
  Configuration m_configuration;
  // The cells' pointers, which have to outlive the cells
  DocumentCellPointers m_documentPointers;
  ViewCellPointers m_viewPointers{nullptr};
  std::unique_ptr<GroupCell> m_tree;
};
} // namespace

std::vector<Cell *> WorksheetExport::PlotsNeedingApproval(GroupCell *tree) {
  std::vector<Cell *> plots;
  for (GroupCell &group : OnList(tree))
    for (Cell &cell : OnList(group.GetLabel()))
      if ((dynamic_cast<ImgCell *>(&cell) != nullptr) && cell.GnuplotSourceNeedsApproval())
        plots.push_back(&cell);
  return plots;
}

bool WorksheetExport::ExportToTeX(GroupCell *tree, Configuration *configuration,
                                  const wxString &file,
                                  ViewCellPointers *cellPointers,
                                  GroupCell *hCaret) {
  wxString imgDir;
  wxString path, filename, ext;

  wxFileName::SplitPath(file, &path, &filename, &ext);
  imgDir = path + wxS("/") + filename + wxS("_img");
  std::size_t imgCounter = 0;

  wxFileOutputStream outfile(file);
  if (!outfile.IsOk())
    return false;

  wxTextOutputStream output(outfile);

  WriteTeXPreamble(output, configuration);

  output << wxS("\\begin{document}\n");

  //
  // Write contents
  //
  const TeXLayout layout(tree, *configuration);
  for (auto &tmp : OnList(layout.GetTree())) {
    wxString s = tmp.ToTeX(imgDir, filename, &imgCounter);
    output << s << wxS("\n");
  }

  // The worksheet itself, embedded in the PDF the way the HTML export offers it
  // for download. It is written beside the .tex, since that is what the LaTeX
  // run has to find, and named after it.
  if (configuration->ExportContainsWXMX()) {
    const wxString wxmxFile = path + wxS("/") + filename + wxS(".wxmx");
    std::vector<wxString> noVariables;
    if (Format::ExportToWXMX(tree, wxmxFile, configuration, cellPointers,
                             noVariables, hCaret))
      output << wxS("\n\\attachfile[mimetype=application/zip,")
             << wxS("description={The wxMaxima session this document was made "
                    "from}]{")
             << filename << wxS(".wxmx}\n");
  }

  //
  // Close document
  //
  output << wxS("\\end{document}\n");

  bool done = !outfile.GetFile()->Error();
  outfile.Close();

  return done;
}

bool WorksheetExport::ExportToTypst(GroupCell *tree,
                                    Configuration *configuration,
                                    const wxString &file) {
  wxString path, filename, ext;
  wxFileName::SplitPath(file, &path, &filename, &ext);
  const wxString imgDir = path + wxS("/") + filename + wxS("_img");
  std::size_t imgCounter = 0;

  wxFileOutputStream outfile(file);
  if (!outfile.IsOk())
    return false;
  wxTextOutputStream output(outfile);

  output << wxS("// Created with wxMaxima " WXMAXIMA_VERSION "\n\n");
  output << GroupCell::TypstPreamble(configuration);
  for (auto &tmp : OnList(tree))
    output << tmp.ToTypst(imgDir, filename, &imgCounter) << wxS("\n");

  const bool done = !outfile.GetFile()->Error();
  outfile.Close();
  return done;
}

std::size_t WorksheetExport::RTFStyleColors() {
  // Entry 0 is the "auto" colour; one entry per style follows.
  return NUMBEROFSTYLES - 1;
}

wxString WorksheetExport::RTFStart(Configuration *configuration,
                                   const std::vector<std::uint32_t> &extraColors) {
  // The beginning of the RTF document
  wxString document = wxS("{\\rtf1\\ansi\\deff0\n\n");

  // The font table
  document += wxS("{\\fonttbl{\\f0\\froman Times;}}\n\n");

  // Define all colors we want to use
  document += wxS("{\\colortbl;\n");
  for (int i = 1; i < NUMBEROFSTYLES; i++) {
    wxColor color = wxColor(configuration->GetColor((TextStyle)i));
    if (color.IsOk())
      document += wxString::Format(wxS("\\red%li\\green%li\\blue%li;\n"),
                                   static_cast<long>(color.Red()),
                                   static_cast<long>(color.Green()),
                                   static_cast<long>(color.Blue()));
    else
      document += wxString::Format(wxS("\\red%i\\green%i\\blue%i;\n"), 0, 0, 0);
  }
  for (const auto rgb : extraColors)
    document += wxString::Format(wxS("\\red%lu\\green%lu\\blue%lu;\n"),
                                 static_cast<unsigned long>((rgb >> 16) & 0xFF),
                                 static_cast<unsigned long>((rgb >> 8) & 0xFF),
                                 static_cast<unsigned long>(rgb & 0xFF));
  document += wxS("}\n\n");

  /* Our style sheet:
     Style  Meaning
     0    Ordinary text
     1    Chapter Cell
     2    Section Cell
     3    Subsection Cell
     16   Title Cell
     21   Math Cell
     22   Math Cell with Label
  */
  document += wxS("{\\stylesheet\n");
  document += wxS("{\\s0\\snext0\\widctlpar\\hyphpar0\\kerning1\\li0\\ri0\\lin0"
                  "\\rin0\\fi0\\f0\\fs24 Normal;}\n");
  document += wxS("{\\s1\\outlinelevel0\\keepn\\b\\f0\\fs40\\sbasedon16\\snext0"
                  " Section Cell;}\n");
  document += wxS("{\\s2\\outlinelevel1\\keepn\\b\\f0\\fs36\\sbasedon1\\snext0 "
                  "Subsection Cell;}\n");
  document += wxS("{\\s3\\outlinelevel2\\keepn\\b\\f0\\fs32\\sbasedon2\\snext0 "
                  "SubSubsection Cell;}\n");
  document += wxS("{\\s4\\outlinelevel3\\keepn\\b\\f0\\fs30\\sbasedon2\\snext0 "
                  "Heading5 Cell;}\n");
  document += wxS("{\\s5\\outlinelevel4\\keepn\\b\\f0\\fs28\\sbasedon2\\snext0 "
                  "Heading6 Cell;}\n");
  document += wxS("{\\s16\\keepn\\b\\f0\\fs56\\snext0 Title Cell;}\n");
  document += wxS("{\\s21\\li1105\\lin1105\\f0\\fs24\\sbasedon0 Math;}\n");
  document += wxS("{\\s22\\li1105\\lin1105\\fi-"
                  "1105\\f0\\fs24\\sbasedon0\\snext21 Math+Label;}\n");
  document += wxS("}\n\n{\n");
  return document;
}

wxString WorksheetExport::RTFEnd() {
  // Close the document
  return wxS("}\n}");
}

std::unique_ptr<Cell> WorksheetExport::CopySelection(Cell *start, Cell *end,
                                                     bool asData) {
  CellListBuilder<> copy;

  if (asData)
    for (const Cell &tmp : OnList(start)) {
      copy.Append(tmp.Copy(tmp.GetGroup()));
      if (&tmp == end)
        break;
    }
  else
    for (const Cell &tmp : OnDrawList(start)) {
      copy.Append(tmp.Copy(tmp.GetGroup()));
      if (&tmp == end)
        break;
    }

  /* The warning from gcc is correct. But an old MacOs compiler errors out
     on correct code, here. */
#ifdef __GNUC__
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wredundant-move"
#endif
    return std::move(copy);
#ifdef __GNUC__
#pragma GCC diagnostic pop
#endif
}

wxSize WorksheetExport::CopyToFile(const wxString &file, Cell *start, Cell *end,
                                   bool asData, double scale,
                                   const Configuration *const *configuration) {
  auto tmp = CopySelection(start, end, asData);
  BitmapOut output(configuration, std::move(tmp), scale);
  wxSize retval = output.ToFile(file);
  return retval;
}

namespace {
/*! Emit one <img> tag pointing at an exported image in the _htmlimg/ subdir.

  Every image the HTML export writes -- rendered equations (SVG/PNG), animations
  (GIF) and embedded images -- uses the same tag shape; only the file extension,
  the optional pixel width and the alt text differ. Centralizing it here keeps
  those (formerly six, hand-copied) call sites from drifting apart.

  \param filePrefix URL-encoded base name shared by the .html file and its
                    _htmlimg/ directory.
  \param count      Index that makes the image file name unique.
  \param ext        File extension including the leading dot (e.g. ".svg").
  \param widthPx    Pixel width for the width attribute, or -1 to omit it.
  \param alt        Already-HTML-escaped alt text.
  \param withBreak  Append a <br> after the tag (for equation images that sit
                    in the running output flow).
  \param shrinkToFit Limit the image to 90% of the page's width. Off for an
                    image that sits in a .matrixscroll box, which scrolls
                    over it at its real size instead.
 */
wxString HtmlImageTag(const wxString &filePrefix, int count,
                      const wxString &ext, long widthPx, const wxString &alt,
                      bool withBreak, bool shrinkToFit = true) {
  wxString tag = wxS("  <img src=\"") + filePrefix + wxS("_htmlimg/") +
                 filePrefix + wxString::Format(wxS("_%d"), count) + ext +
                 wxS("\"");
  if (widthPx >= 0)
    tag += wxString::Format(wxS(" width=\"%li\""), widthPx);
  if (shrinkToFit)
    tag += wxS(" style=\"max-width:90%;\"");
  tag += wxS(" loading=\"lazy\" alt=\"") + alt + wxS("\">");
  if (withBreak)
    tag += wxS("<br>");
  return tag + wxS("\n");
}

/*! Writes the MathJaX fill-in <script> setup into the HTML head.

  Only the mathML_mathJaX export format wants MathJaX, and then only as a
  fall-back: native MathML needs no script and the image formats none either.
  The default (native MathML) format emits nothing here, so its page makes no
  external requests at all.

  Equations are exported as MathML, which every current browser renders
  natively. MathJaX is pulled in only as a fill-in: we feature-detect native
  MathML once the page is parsed (by measuring an <mspace> of a known size) and
  download MathJaX from its (external!) CDN only when it is missing.

  MathJaX (3 and 4) is configured by assigning to window.MathJax *before* its
  loader runs; the old MathJax.Hub.Config() call was the MathJaX 2 API and is
  silently ignored by MathJaX >= 3. displayAlign is an output-jax option, so we
  set it for both CommonHTML (the CDN default) and SVG.
 */
void WriteMathJaxSetup(wxString &output, Configuration *configuration) {
  if (configuration->HTMLequationFormat() != Configuration::mathML_mathJaX)
    return;

  output << wxS("<script>\n");
  output << wxS("  window.MathJax = {\n");
  output << wxS("    chtml: {displayAlign: \"left\"},\n");
  output << wxS("    svg: {displayAlign: \"left\"}\n");
  output << wxS("  };\n");
  output << wxS("</script>\n");
  output << wxS("<script>\n");
  output << wxS("  (function() {\n");
  output << wxS("    function loadMathJaxIfNeeded() {\n");
  output << wxS("      var probe = document.createElement(\"div\");\n");
  output << wxS("      probe.style.cssText =\n");
  output << wxS("        \"position:absolute;visibility:hidden;height:0;overflow:hidden\";\n");
  output << wxS("      probe.innerHTML =\n");
  output << wxS("        '<math><mspace width=\"77px\" height=\"23px\"></mspace></math>';\n");
  output << wxS("      document.body.appendChild(probe);\n");
  output << wxS("      var box = probe.firstChild.firstChild.getBoundingClientRect();\n");
  output << wxS("      document.body.removeChild(probe);\n");
  output << wxS("      if (Math.abs(box.width - 77) < 2 && Math.abs(box.height - 23) < 2)\n");
  output << wxS("        return; // the browser renders MathML natively\n");
  output << wxS("      var s = document.createElement(\"script\");\n");
  output << wxS("      s.id = \"MathJax-script\";\n");
  output << wxS("      s.async = true;\n");
  output << wxS("      s.src = \"") + configuration->MathJaXURL() + wxS("\";\n");
  output << wxS("      document.head.appendChild(s);\n");
  output << wxS("    }\n");
  output << wxS("    if (document.readyState === \"loading\")\n");
  output << wxS("      document.addEventListener(\"DOMContentLoaded\", loadMathJaxIfNeeded);\n");
  output << wxS("    else\n");
  output << wxS("      loadMathJaxIfNeeded();\n");
  output << wxS("  })();\n");
  output << wxS("</script>\n");
}

/*! Write the HTML `<head>` section.

  Do NOT write the closing "</head>" tag, so that e.g. an inline style sheet
  can be added. The "</head>" tag is written after that function.
  Everything that goes into the output stream ahead of the exported cells: the
  doctype, title/meta, the optional MathJaX fill-in script, the stylesheet link
  and the version-comment banner. The stylesheet itself is written separately
  into the .css file by WriteHtmlStyleSheet().
 */
void WriteHTMLHead(wxString &output, Configuration *configuration,
                   const wxString &filename,
                   const wxString &versionString) {
  output << wxS("<!DOCTYPE html>\n");
  output << wxS("<html>\n"); // We do not know the language of the
  // exported document.
  output << wxS(" <head>\n");
  output << wxS("  <title>") + EditorCell::EscapeHTMLChars(filename) + wxS("</title>\n");
  output << wxS("  <meta name=\"generator\" content=\"wxMaxima\">\n");
  output << wxS("  <meta http-equiv=\"Content-Type\" content=\"text/html; "
                "charset=utf-8\">\n");

  WriteMathJaxSetup(output, configuration);


  output << wxS("\n");
  output << wxS("<!-- *********") ;
  for (unsigned int i = 0; i < versionString.Length(); i++) output << "*";
  output << wxS("******** -->\n");
  output << wxS("<!-- *        ") + versionString + wxS("       * -->\n");
  output << wxS("<!-- *********") ;
  for (unsigned int i = 0; i < versionString.Length(); i++) output << "*";
  output << wxS("******** -->\n");
}

//! Is this cell a piece of plain (non-math) Maxima output?
bool CellIsProseText(const Cell *cell) {
  switch (cell->GetTextStyle()) {
  case TS_TEXT:
  case TS_STRING:
  case TS_ERROR:
  case TS_WARNING:
    return true;
  default:
    return false;
  }
}

/*! Is the whole output chunk (after its optional label) plain text?

  True only when there is content and every top-level cell of it is prose
  text (a message, warning, error or string). A chunk that mixes text with
  actual math -- or is empty -- returns false so it keeps going through the
  equation renderer. Strings nested *inside* a math expression don't count:
  they are not top-level cells of the chunk.
 */
bool ChunkIsPlainText(const Cell *content) {
  if (content == nullptr)
    return false;
  for (const Cell *c = content; c != nullptr; c = c->GetNext())
    if (!CellIsProseText(c))
      return false;
  return true;
}

/*! Emit a plain-text output chunk as escaped HTML text.

  Reuses the .equation grid so the text lines up with the equations around
  it, but writes the content as ordinary text (CSS white-space:pre-wrap keeps
  Maxima's line breaks) instead of a <math> element or a rendered image.
 */
void EmitPlainTextOutput(wxString &output, const wxString &labelText,
                         const Cell *content) {
  output << wxS("<div class=\"equation\">\n");
  if (!labelText.IsEmpty())
    output << wxS("  <span class=\"eqlabel\">")
           << EditorCell::EscapeHTMLChars(labelText) << wxS("</span>\n");
  output << wxS("  <span class=\"outputtext\">")
         << EditorCell::EscapeHTMLChars(content->ListToString())
         << wxS("</span>\n");
  output << wxS("</div>\n");
}

/*! Does this list hold a matrix the worksheet shows in a scrolling viewport?

  Searches the whole tree, not just the top level: a matrix is usually the
  right-hand side of an equation, or sits inside a list. Asks configuration --
  the worksheet's own one -- since the configuration a graphical exporter lays
  the chunk out with always shows matrices in full.
 */
bool ContainsScrollingMatrix(const Cell *list,
                             const Configuration *configuration) {
  for (const Cell &cell : OnList(list)) {
    if (const auto *matrix = dynamic_cast<const MatrCell *>(&cell))
      if (configuration->OversizedMatricesFor(matrix->GetOversizedMode()) ==
          Configuration::OversizedMatrices::scroll)
        return true;
    for (const Cell &inner : OnInner(&cell))
      if (ContainsScrollingMatrix(&inner, configuration))
        return true;
  }
  return false;
}

/*! Write an animation for the HTML export and add its <img> tag to output.

  The animation is written as an animated PNG (APNG): unlike a GIF it keeps
  every colour and the alpha channel, and every current browser plays it. A
  browser too old for APNG still shows the PNG's default image, which
  AnimationCell::ToApng() makes the frame the worksheet displays.
 */
void ExportAnimation(wxString &output, AnimationCell &animation,
                     const wxString &imgDir, const wxString &filename,
                     const wxString &filename_encoded, int count) {
  animation.ToApng(imgDir + wxS("/") + filename +
                   wxString::Format(wxS("_%d.png"), count));
  output << HtmlImageTag(filename_encoded, count, wxS(".png"),
                         /*widthPx=*/-1, _("Animated Diagram"),
                         /*withBreak=*/false);
}

/*! Render one output chunk (equation, image, animation or plain text).

  Writes any image file into imgDir and appends the matching <img> tag, an
  inline <math> element (native-MathML format) or -- for non-math output such
  as messages, warnings, errors and strings -- escaped HTML text. The chunk is
  a freshly-copied cell list owned by this call.
 */
void ExportOutputChunk(wxString &output, std::unique_ptr<Cell> chunk,
                       Configuration *configuration, const wxString &imgDir,
                       const wxString &filename,
                       const wxString &filename_encoded, int count) {
  auto *const animation = dynamic_cast<AnimationCell *>(chunk.get());
  auto *const image = dynamic_cast<ImgCellBase *>(chunk.get());
  if (animation != nullptr) {
    ExportAnimation(output, *animation, imgDir, filename, filename_encoded,
                    count);
  } else if (image == nullptr) {
    // Split off a leading output label (e.g. "(%o1)") so it can be shown
    // beside the content rather than fed to the math renderer.
    Cell *first = &(*chunk);
    Cell *content = first;
    wxString labelText;
    if ((first->GetTextStyle() == TS_LABEL) ||
        (first->GetTextStyle() == TS_USERLABEL)) {
      labelText = first->ToString();
      labelText.Trim(true).Trim(false);
      content = first->GetNext();
    }

    if (ChunkIsPlainText(content)) {
      // Non-math output: a message, warning, error or string. Emit it as
      // text rather than a PNG/SVG of a sentence or prose wrapped in <math>
      // (where a plain sentence turns into a run of <mo> operators).
      EmitPlainTextOutput(output, labelText, content);
      return;
    }

    // Checked before the chunk is handed on to an image renderer.
    const bool scrolls = ContainsScrollingMatrix(content, configuration);
    // A rendered image in a .matrixscroll box keeps its real size; the box
    // takes the place of the <br>, being a block of its own.
    const auto scrollableImage = [&output, scrolls](const wxString &imgTag) {
      if (scrolls)
        output << wxS("<div class=\"matrixscroll\">\n") << imgTag
               << wxS("</div>\n");
      else
        output << imgTag << wxS("\n");
    };

    switch (configuration->HTMLequationFormat()) {
    case Configuration::svg: {
      auto const alttext =
        EditorCell::EscapeHTMLChars(chunk->ListToString());
      auto const filepath = wxString::Format(wxS("%s/%s_%d.svg"),
                                             imgDir, filename, count);
      Svgout svgout(&configuration, std::move(chunk), filepath);

      scrollableImage(HtmlImageTag(filename_encoded, count, wxS(".svg"),
                                   static_cast<long>(svgout.GetSize().x),
                                   alttext, /*withBreak=*/!scrolls,
                                   /*shrinkToFit=*/!scrolls));
      break;
    }

    case Configuration::bitmap: {
      wxSize size =
        WorksheetExport::CopyToFile(imgDir + wxS("/") + filename +
                                      wxString::Format(wxS("_%d.png"), count),
                                    &(*chunk), nullptr, true,
                                    configuration->BitmapScale(), &configuration);
      wxString alttext =
        EditorCell::EscapeHTMLChars(chunk->ListToString());
      int borderwidth = chunk->GetImageBorderWidth();
      long const widthPx =
        static_cast<long>(size.x) / configuration->BitmapScale() -
        2 * borderwidth;

      scrollableImage(HtmlImageTag(filename_encoded, count, wxS(".png"),
                                   widthPx, alttext, /*withBreak=*/!scrolls,
                                   /*shrinkToFit=*/!scrolls));
      break;
    }

    default: {
      // MathML mode. A leading label cell (e.g. "(%o1)") is emitted
      // beside the equation as plain HTML rather than inside the
      // <math>: MathML Core (what native browsers implement) dropped
      // <mlabeledtr>, so an in-math label would silently vanish on
      // Chrome/Safari. The equation itself becomes a native <math>
      // element, with MathJax used only as a fill-in (see the header).
      output << wxS("<div class=\"equation\">\n");
      if (!labelText.IsEmpty())
        output << wxS("  <span class=\"eqlabel\">")
               << EditorCell::EscapeHTMLChars(labelText)
               << wxS("</span>\n");
      if (content != nullptr) {
        if (scrolls)
          output << wxS("  <div class=\"matrixscroll\">\n");
        output
          << wxS("  <math xmlns=\"http://www.w3.org/1998/Math/MathML\" "
                 "display=\"block\">")
          << content->ListToMathML() << wxS("</math>\n");
        if (scrolls)
          output << wxS("  </div>\n");
      }
      output << wxS("</div>\n");
    }
    }
  } else {
    wxString ext = wxS(".") + image->GetExtension();
    wxSize size = image->ToImageFile(imgDir + wxS("/") + filename +
                                     wxString::Format(wxS("_%d"), count) + ext);
    wxString alttext =
      EditorCell::EscapeHTMLChars(chunk->ListToString());
    int borderwidth = chunk->GetImageBorderWidth();

    output << HtmlImageTag(filename_encoded, count, ext,
                           static_cast<long>(size.x) - 2 * borderwidth,
                           alttext, /*withBreak=*/true)
           << wxS("\n");
  }
}

/*! Export a list of output cells, starting at first

  Output is a list that can consist of equations, images and animations, which
  need to be handled separately. So the list is split into chunks of one type,
  each rendered by ExportOutputChunk() and consuming one image index (count).
  A label starts a new chunk, too, so every equation keeps its own label.
 */
void ExportOutputList(wxString &output, Cell *first,
                      Configuration *configuration, const wxString &imgDir,
                      const wxString &filename,
                      const wxString &filename_encoded, int &count) {
  Cell *chunkStart = first;
  while (chunkStart != nullptr) {
    Cell *chunkEnd = chunkStart;

    if ((chunkEnd->GetType() != MC_TYPE_SLIDE) &&
        (chunkEnd->GetType() != MC_TYPE_IMAGE))
      while (chunkEnd->GetNext() != nullptr) {
        auto *chunkNext = chunkEnd->GetNext();
        if ((chunkNext->GetType() == MC_TYPE_SLIDE) ||
            (chunkNext->GetType() == MC_TYPE_IMAGE) ||
            (chunkNext->GetTextStyle() == TS_LABEL) ||
            (chunkNext->GetTextStyle() == TS_USERLABEL))
          break;
        chunkEnd = chunkNext;
      }

    // Create a list containing only our chunk.
    auto chunk = WorksheetExport::CopySelection(chunkStart, chunkEnd);

    // Export the chunk.
    ExportOutputChunk(output, std::move(chunk), configuration, imgDir,
                      filename, filename_encoded, count);
    count++;

    chunkStart = chunkEnd->GetNext();
  }
}

/*! Export one GC_TYPE_CODE group cell: the prompt, the input and the output.

  The output is a mixed list of equations, images and animations; it is split
  into single-type chunks that ExportOutputChunk() renders one at a time. Each
  chunk consumes one image index (count).
 */
void ExportCodeCell(wxString &output, GroupCell &tmp,
                    Configuration *configuration, const wxString &imgDir,
                    const wxString &filename,
                    const wxString &filename_encoded, int &count) {
  // Handle the label
  const Cell *out = tmp.GetLabel();

  if (out || (configuration->ShowCodeCells()))
    output << wxS("\n\n<!-- Code cell -->\n\n\n");

  // Handle the input
  if (configuration->ShowCodeCells()) {
    const Cell *prompt = tmp.GetPrompt();
    output << wxS("<table><tr><td>\n");
    output << wxS("  <span class=\"prompt\">\n");
    output << EditorCell::EscapeHTMLChars(prompt->ToString());
    output << wxS("\n  </span></td>\n");

    const EditorCell *input = tmp.GetEditable();
    if (input) {
      output << wxS("  <td><span class=\"input\">\n");
      output << input->ToHTML();
      output << wxS("  </span></td>\n");
    }
    output << wxS("</tr></table>\n");
  }

  // Handle the output - if output exists.
  if (out == nullptr) {
    // No output to export.x
    output << wxS("\n");
  } else {
    // We got output.
    ExportOutputList(output, tmp.GetLabel(), configuration, imgDir, filename,
                     filename_encoded, count);
  }
}

//! A link from a text cell (GH #2396) as an HTML anchor showing its address.
wxString HtmlAnchorForUrl(const wxString &url) {
  const wxString escaped = EditorCell::EscapeHTMLChars(url);
  return wxS("<a href=\"") + escaped + wxS("\">") + escaped + wxS("</a>");
}

//! EditorCell::EscapeHTMLChars(), but with every link turned into an anchor.
wxString EscapeHTMLWithLinks(const wxString &text) {
  std::vector<wxString> links;
  const wxString protectedText = wxm::ProtectUrls(text, links);
  return wxm::RestoreUrls(EditorCell::EscapeHTMLChars(protectedText), links,
                          HtmlAnchorForUrl);
}

/*! Export one non-code group cell (text, heading, section, image, page break).

  These have no math-output chunking; each maps to a single styled <div>. Image
  cells additionally write their picture into imgDir and consume one index.
 */
void ExportOtherCell(wxString &output, GroupCell &tmp, MarkDownHTML &MarkDown,
                     const wxString &imgDir, const wxString &filename,
                     const wxString &filename_encoded, int &count) {
  switch (tmp.GetGroupType()) {
  case GC_TYPE_ATTACHMENT:
    output << wxS("\n\n<!-- Attachment cell -->\n\n\n");
    output << wxS("<div class=\"comment\">\n<p>\n");
    if (const AttachmentCell *attachment = tmp.GetAttachment()) {
      // The file travels inside the HTML, as a data: URI, so the link
      // works in a self-contained export as well as next to its image
      // directory. The download attribute names the file it is saved as.
      const wxMemoryBuffer &data = attachment->GetData();
      output << wxS("<a download=\"")
             << EditorCell::EscapeHTMLChars(attachment->GetFileName())
             << wxS("\" href=\"data:application/octet-stream;base64,")
             << wxBase64Encode(data.GetData(), data.GetDataLen()) << wxS("\">")
             << EditorCell::EscapeHTMLChars(attachment->GetValue())
             << wxS("</a>\n");
    }
    if (tmp.GetEditable() && !tmp.GetEditable()->GetValue().IsEmpty())
      output << wxS("<br>\n")
             << EscapeHTMLWithLinks(tmp.GetEditable()->ToString()) << wxS("\n");
    output << wxS("</p>\n</div>\n");
    break;
  case GC_TYPE_TEXT:
    output << wxS("\n\n<!-- Text cell -->\n\n\n");
    output << wxS("<div class=\"comment\">\n");
    // A text cell can include block-level HTML elements, e.g. <ul> ...
    // </ul> (converted from Markdown) Therefore do not output <p> ... </p>
    // elements, that would result in invalid HTML.
    {
      // The links are taken out before the Markdown conversion and put back
      // afterwards, so that nothing in it can change an address.
      std::vector<wxString> links;
      const wxString text =
        wxm::ProtectUrls(tmp.GetEditable()->ToString(), links);
      output << wxm::RestoreUrls(
                  MarkDown.MarkDown(EditorCell::EscapeHTMLChars(text)), links,
                  HtmlAnchorForUrl) +
        "\n";
    }
    output << wxS("</div>\n");
    break;
  case GC_TYPE_SECTION:
    output << wxS("\n\n<!-- Section cell -->\n\n\n");
    output << wxS("<div class=\"section\">\n");
    output << wxS("<p>\n");
    output << EscapeHTMLWithLinks(tmp.GetPrompt()->ToString() +
                                          tmp.GetEditable()->ToString()) +
      "\n";
    output << wxS("</p>\n");
    output << wxS("</div>\n");
    break;
  case GC_TYPE_SUBSECTION:
    output << wxS("\n\n<!-- Subsection cell -->\n\n\n");
    output << wxS("<div class=\"subsect\">\n");
    output << wxS("<p>\n");
    output << EscapeHTMLWithLinks(tmp.GetPrompt()->ToString() +
                                          tmp.GetEditable()->ToString()) +
      "\n";
    output << wxS("</p>\n");
    output << wxS("</div>\n");
    break;
  case GC_TYPE_SUBSUBSECTION:
    output << wxS("\n\n<!-- Subsubsection cell -->\n\n\n");
    output << wxS("<div class=\"subsubsect\">\n");
    output << wxS("<p>\n");
    output << EscapeHTMLWithLinks(tmp.GetPrompt()->ToString() +
                                          tmp.GetEditable()->ToString()) +
      "\n";
    output << wxS("</p>\n");
    output << wxS("</div>\n");
    break;
  case GC_TYPE_HEADING5:
    output << wxS("\n\n<!-- Heading5 cell -->\n\n\n");
    output << wxS("<div class=\"heading5\">\n");
    output << wxS("<p>\n");
    output << EscapeHTMLWithLinks(tmp.GetPrompt()->ToString() +
                                          tmp.GetEditable()->ToString()) +
      "\n";
    output << wxS("</p>\n");
    output << wxS("</div>\n");
    break;
  case GC_TYPE_HEADING6:
    output << wxS("\n\n<!-- Heading6 cell -->\n\n\n");
    output << wxS("<div class=\"heading6\">\n");
    output << wxS("<p>\n");
    output << EscapeHTMLWithLinks(tmp.GetPrompt()->ToString() +
                                          tmp.GetEditable()->ToString()) +
      "\n";
    output << wxS("</p>\n");
    output << wxS("</div>\n");
    break;
  case GC_TYPE_TITLE:
    output << wxS("\n\n<!-- Title cell -->\n\n\n");
    output << wxS("<div class=\"title\">\n");
    output << wxS("<p>\n");
    output << EscapeHTMLWithLinks(tmp.GetEditable()->ToString()) +
      "\n";
    output << wxS("</p>\n");
    output << wxS("</div>\n");
    break;
  case GC_TYPE_PAGEBREAK:
    output << wxS("\n\n<!-- Page break cell -->\n\n\n");
    output << wxS("<div class=\"comment\">\n");
    output << wxS("<hr>\n");
    output << wxS("</div>\n");
    break;
  case GC_TYPE_IMAGE: {
    Cell *out = tmp.GetLabel();
    if(out)
      {
        output << wxS("\n\n<!-- Image cell -->\n\n\n");
        output << wxS("<div class=\"image\">\n");
        output << EscapeHTMLWithLinks(tmp.GetPrompt()->ToString() +
                                              tmp.GetEditable()->ToString())
               << wxS("\n");
        output << wxS("<br>\n");
        if (auto *animation = dynamic_cast<AnimationCell *>(tmp.GetOutput())) {
          ExportAnimation(output, *animation, imgDir, filename,
                          filename_encoded, count);
        } else {
          ImgCellBase *imgCell = dynamic_cast<ImgCellBase *>(out);
          // In a damaged worksheet this can be something else than an image.
          if(imgCell)
            {
              imgCell->ToImageFile(imgDir + wxS("/") + filename +
                                   wxString::Format(wxS("_%d."), count) +
                                   imgCell->GetExtension());
              output << HtmlImageTag(
                filename_encoded, count,
                wxS(".") + imgCell->GetExtension(), /*widthPx=*/-1,
                _("Diagram"), /*withBreak=*/false);
            }
        }
        output << wxS("</div>\n");
        count++;
      }
    else
      wxLogMessage(_("ImageCell without image."));
  } break;
  case GC_TYPE_CODE:
  case GC_TYPE_INVALID:
    break;
  }
}

/*! Write the exported cells (the HTML `<body>` contents) into output.

  Iterates the worksheet tree, dispatching code cells and every other cell type
  to their respective helpers. Image files are written next to output in imgDir.
 */
void WriteHTMLBody(wxString &output, GroupCell *tree,
                   Configuration *configuration, const wxString &imgDir,
                   const wxString &filename,
                   const wxString &filename_encoded) {
  int count = 0;
  MarkDownHTML MarkDown(configuration);

  for (auto &tmp : OnList(tree)) {
    if (tmp.GetGroupType() == GC_TYPE_CODE)
      ExportCodeCell(output, tmp, configuration, imgDir, filename,
                     filename_encoded, count);
    else
      ExportOtherCell(output, tmp, MarkDown, imgDir, filename,
                      filename_encoded, count);
  }
}

//! Base64-encode a whole file's contents, or return empty if it can't be read.
wxString FileToBase64(const wxString &path) {
  wxFile file(path, wxFile::read); // flawfinder: ignore -- wxFile::read is an open-mode enum, not the read() syscall
  if (!file.IsOpened())
    return {};
  const wxFileOffset len = file.Length();
  if (len <= 0)
    return {};
  std::vector<unsigned char> buf(static_cast<size_t>(len));
  if (file.Read(buf.data(), buf.size()) != len)
    return {};
  return wxBase64Encode(buf.data(), buf.size());
}

/*! Write the HTML footer, and optionally an embedded .wxmx download link.

  Closes the running output with the wxMaxima credit line and, when
  Configuration::ExportContainsWXMX() is set, writes a .wxmx copy of the tree
  into imgDir and links to it before closing `</body></html>`.

  If Configuration::HTMLExportSelfContained() is set, imgDir is a private
  scratch directory that is deleted after the export: the .wxmx is then read
  back and embedded as a `data:` URI whose `download` attribute restores its
  real file name, since a relative link into that directory would dangle.
 */
void WriteHTMLFooter(wxString &output, GroupCell *tree,
                     Configuration *configuration,
                     ViewCellPointers *cellPointers, GroupCell *hCaret,
                     const wxString &path, const wxString &imgDir_rel,
                     const wxString &filename,
                     const wxString &displayName) {
  output << wxS("\n");
  output << wxS(" <hr>\n");
  output << wxS(" <p><small> Created with "
                "<a href=\"https://wxMaxima-developers.github.io/wxmaxima/\">"
                "wxMaxima</a>.</small></p>\n");
  output << wxEmptyString;

  if (configuration->ExportContainsWXMX() &&
      configuration->HTMLExportSelfContained()) {
    const wxString wxmxfileName = path + wxS("/") + filename + wxS(".wxmx");
    std::vector<wxString> dummy;
    Format::ExportToWXMX(tree, wxmxfileName, configuration,
                         cellPointers, dummy, hCaret);
    const wxString base64 = FileToBase64(wxmxfileName);
    if (!base64.IsEmpty())
      output
        << wxS(" <small> The source of this Maxima session can be downloaded "
               "<a href=\"data:application/zip;base64,") +
        base64 + wxS("\" download=\"") +
        EditorCell::EscapeHTMLChars(displayName + wxS(".wxmx")) +
        wxS("\">here</a>.</small>\n");
  } else if (configuration->ExportContainsWXMX()) {
    wxString wxmxfileName_rel = imgDir_rel + wxS("/") + filename + wxS(".wxmx");
    wxString wxmxfileName = path + wxS("/") + wxmxfileName_rel;
    std::vector<wxString> dummy;
    Format::ExportToWXMX(tree, wxmxfileName, configuration,
                         cellPointers, dummy, hCaret);
    wxURI wxmxfileName_uri(wxmxfileName_rel);
    wxString wxmxfileName_encoded = wxmxfileName_uri.BuildURI(); /* handle HTML entities like " " => "%20" */

    output
      << wxS(" <small> The source of this Maxima session can be downloaded "
             "<a href=\"") +
      wxmxfileName_encoded + wxS("\">here</a>.</small>\n");
  }

  //
  // Close the document
  //
  output << wxS(" </body>\n");
  output << wxS("</html>\n");
}

//! The MIME type for one of the image extensions this exporter ever writes.
const wxStringCharType *ImageMimeType(const wxString &ext) {
  const wxString e = ext.Lower();
  if (e == wxS(".svg"))
    return wxS("image/svg+xml");
  if (e == wxS(".png"))
    return wxS("image/png");
  if (e == wxS(".gif"))
    return wxS("image/gif");
  if ((e == wxS(".jpg")) || (e == wxS(".jpeg")))
    return wxS("image/jpeg");
  if (e == wxS(".bmp"))
    return wxS("image/bmp");
  if (e == wxS(".webp"))
    return wxS("image/webp");
  return wxS("application/octet-stream");
}

/*! Rewrite every HtmlImageTag()-generated `src="..."` reference into a
  self-contained `data:` URI, by reading the matching file back out of
  imgDir (see SelectionToSelfContainedHTML()) and base64-encoding it.

  HtmlImageTag() always names a file `<prefix>_htmlimg/<prefix>_<N><ext>` in
  the HTML text, while ExportCodeCell()/ExportOtherCell() always write the
  real file (via Svgout, CopyToFile, ImgCellBase::ToImageFile or
  AnimationCell::ToApng) as `<imgDir>/<prefix>_<N><ext>` -- flat, without the
  "_htmlimg" component, which only matters for the on-disk exporter's
  relative HTML path. The two share the same basename, so no knowledge of
  the exact prefix is needed here: take whatever comes after the last "/" in
  the src and look it up directly in imgDir.
 */
void InlineImagesAsDataURIs(wxString &html, const wxString &imgDir) {
  const wxString marker = wxS("src=\"");
  size_t pos = 0;
  for (;;) {
    pos = html.find(marker, pos);
    if (pos == wxString::npos)
      break;
    const size_t srcStart = pos + marker.length();
    const size_t srcEnd = html.find(wxS('"'), srcStart);
    if (srcEnd == wxString::npos)
      break;
    const wxString relPath = html.substr(srcStart, srcEnd - srcStart);
    if (relPath.StartsWith(wxS("data:"))) {
      // Already inlined (shouldn't happen, but stay idempotent).
      pos = srcEnd;
      continue;
    }
    const wxString basename = relPath.AfterLast(wxS('/'));
    const wxString ext = wxS(".") + basename.AfterLast(wxS('.'));
    const wxString base64 =
      FileToBase64(imgDir + wxFileName::GetPathSeparator() + basename);
    if (base64.IsEmpty()) {
      // Couldn't read the file back -- leave the (broken, but harmless
      // outside the temp dir it pointed to) reference alone rather than
      // emit a truncated data: URI.
      pos = srcEnd;
      continue;
    }
    const wxString dataUri =
      wxS("data:") + wxString(ImageMimeType(ext)) + wxS(";base64,") + base64;
    html.replace(srcStart, srcEnd - srcStart, dataUri);
    pos = srcStart + dataUri.length();
  }
}

/*! A fresh, private (mode 0700), uniquely-named scratch directory for
  rendering a self-contained HTML clipboard payload's images into before
  they are read back and inlined. Mirrors OutCommon.cpp's PrivateTempDir()
  (a separate, small helper rather than a shared one: that one lives in a
  different translation unit and isn't exposed via a header), including its
  graceful fallback: if Dirstructure::UserConfDir() isn't available (e.g. no
  Dirstructure has been constructed -- true of every unit test binary, which
  never builds a full wxMaxima app object), CreateTempFileName() below falls
  back to its own default (system) temp location instead of failing outright.
  The caller removes the returned directory once done.
 */
wxString MakeSelfContainedHtmlTempDir() {
  wxString base = Dirstructure::UserConfDir();
  if (!base.IsEmpty()) {
    if (!base.EndsWith(wxFileName::GetPathSeparator()))
      base += wxFileName::GetPathSeparator();
    base += wxS("tmp");
    if (!wxFileName::DirExists(base) &&
        !wxFileName::Mkdir(base, wxS_IRUSR | wxS_IWUSR | wxS_IXUSR,
                          wxPATH_MKDIR_FULL))
      base.Clear();
    else
      base += wxFileName::GetPathSeparator();
  }

  const wxString dirPath =
    wxFileName::CreateTempFileName(base + wxS("htmlclip"));
  if (dirPath.IsEmpty())
    return {};
  // CreateTempFileName() creates an empty file to reserve the unique name;
  // turn it into a directory instead of leaving the caller a stray file.
  wxRemoveFile(dirPath);
  if (!wxFileName::Mkdir(dirPath, wxS_IRUSR | wxS_IWUSR | wxS_IXUSR))
    return {};
  return dirPath + wxFileName::GetPathSeparator();
}
} // namespace

bool WorksheetExport::ExportToHTML(GroupCell *tree, Configuration *configuration,
                                   const wxString &file,
                                   ViewCellPointers *cellPointers, GroupCell *hCaret) {
  // Don't update the worksheet whilst exporting
  //  wxWindowUpdateLocker noUpdates(this);

  // The path to the image directory as seen from the html directory
  wxString imgDir_rel;
  // The absolute path to the image directory
  wxString imgDir;
  // What happens if we split the filename into several parts.
  wxString path, filename, ext;
  wxConfigBase *config = wxConfig::Get();

  wxFileName::SplitPath(file, &path, &filename, &ext);

  // The base name the image files are written under, and its URL-encoded
  // form HtmlImageTag() puts into the src attributes.
  wxString imgPrefix = filename;
  wxString imgPrefix_encoded;
  // A self-contained export renders its images into a private scratch
  // directory, inlines them as data: URIs and deletes the directory again,
  // exactly like "Copy as HTML" does: no <name>_htmlimg folder is created.
  const bool selfContained = configuration->HTMLExportSelfContained();
  wxString tempDir;
  if (selfContained) {
    tempDir = MakeSelfContainedHtmlTempDir();
    if (tempDir.IsEmpty())
      return false;
    // MakeSelfContainedHtmlTempDir() returns the path with a trailing
    // separator; the image writers append their own.
    imgDir = tempDir.Left(tempDir.Length() - 1);
    // A fixed, ASCII-only prefix: InlineImagesAsDataURIs() looks the files up
    // by the basename in the src attribute, which for a file name with
    // spaces or non-ASCII characters would be URL-encoded and no longer
    // match the file on disk.
    imgPrefix = wxS("img");
    imgPrefix_encoded = imgPrefix;
  } else {
    imgDir_rel = filename + wxS("_htmlimg");
    imgDir = path + wxS("/") + imgDir_rel;

    if (!wxDirExists(imgDir)) {
      if (!wxMkdir(imgDir))
        return false;
    }

    wxURI filename_uri(filename);
    imgPrefix_encoded = filename_uri.BuildURI(); /* handle HTML entities like " " => "%20" */
  }

  wxString output;

  configuration->ClipToDrawRegion(false);


  wxString versionString = wxS("Created with wxMaxima version " WXMAXIMA_VERSION);

  //////////////////////////////////////////////
  // Head + styles
  //////////////////////////////////////////////

  WriteHTMLHead(output, configuration, filename, versionString);

  wxStringOutputStream cssStream;
  // Plain line feeds: writing the page to a file turns them into the platform's
  // line ends, and on MS Windows "\r\n" would become "\r\r\n" there.
  wxTextOutputStream css(cssStream, wxEOL_UNIX);
  WriteHtmlStyleSheet(css, config);
  output = output + wxS("  <style>\n") << cssStream.GetString() << wxS("\n  </style>\n");
  output = output + "</head>\n<body>";
  //////////////////////////////////////////////
  // Write the actual contents
  //////////////////////////////////////////////

  WriteHTMLBody(output, tree, configuration, imgDir, imgPrefix,
                imgPrefix_encoded);

  //////////////////////////////////////////////
  // Footer
  //////////////////////////////////////////////

  if (selfContained) {
    // Before the footer: its embedded .wxmx link is an href, not a src, but
    // there is no need to scan the (possibly large) base64 blob either.
    InlineImagesAsDataURIs(output, imgDir);
    WriteHTMLFooter(output, tree, configuration, cellPointers, hCaret, imgDir,
                    wxEmptyString, imgPrefix, filename);
    wxFileName::Rmdir(tempDir, wxPATH_RMDIR_RECURSIVE);
  } else
    WriteHTMLFooter(output, tree, configuration, cellPointers, hCaret, path,
                    imgDir_rel, filename, filename);

  configuration->ClipToDrawRegion(true);

  // Indent the document and test it for validity.
  wxXmlDocument doc;
  {
    wxLogNull suppressErrorMessages;
    wxMemoryOutputStream ostream;
    wxTextOutputStream txtstrm(ostream);
    txtstrm.WriteString(output);
    wxMemoryInputStream istream(ostream);
    doc.Load(istream);
  }

  // Replace the raw document by the indented one. If that step worked, that is
  // it.
  if (doc.IsOk()) {
    wxMemoryOutputStream ostream;
    doc.Save(ostream);
    output = wxString::FromUTF8(
                                reinterpret_cast<char *>(ostream.GetOutputStreamBuffer()->GetBufferStart()),
                                ostream.GetOutputStreamBuffer()->GetBufferSize());

    // Now the string has a header we want to drop again.

    auto newlinepos = output.Find("\n");
    if(newlinepos >= 0)
      output = output.SubString(static_cast<std::size_t>(newlinepos) + 1, output.Length());
  } else
    wxLogMessage(_("Bug: HTML output is no valid XML"));

  wxFileOutputStream outfile(file);
  if (!outfile.IsOk()) {
    return false;
  }

  wxTextOutputStream outstream(outfile);
  outstream << output;

  bool outfileOK = !outfile.GetFile()->Error();
  outfile.Close();

  configuration->ClipToDrawRegion(true);
  return outfileOK;
}

namespace {
/*! The frame shared by the "Copy as HTML" flavours: a private scratch directory
  for the images, the inlined stylesheet, and the images inlined afterwards.

  renderBody appends the body's HTML to its first argument, writing any
  image it needs into the directory its second argument names, under the
  fixed prefix "clip" -- correct only because InlineImagesAsDataURIs() looks
  the rendered images up by their basename, not by reconstructing a prefix.
*/
wxString SelfContainedHTML(
  Configuration *configuration,
  const std::function<void(wxString &body, const wxString &imgDir)> &renderBody) {
  const wxString tempDir = MakeSelfContainedHtmlTempDir();
  if (tempDir.IsEmpty())
    return {};
  // wxFileName::GetPathSeparator()-terminated; the writers below all build
  // "imgDir + separator + name", so strip the trailing one here once instead
  // of at every call site.
  const wxString imgDir =
    tempDir.Left(tempDir.Length() - 1);

  configuration->ClipToDrawRegion(false);

  // The stylesheet: generated exactly as for the on-disk exporter, but into
  // an in-memory stream (no temp file needed -- unlike the images, wx has no
  // "only writes to a real path" constraint for plain text) so it can be
  // inlined into a <style> element instead of linked from a separate file.
  wxStringOutputStream cssStream;
  wxTextOutputStream css(cssStream, wxEOL_UNIX);
  WriteHtmlStyleSheet(css, wxConfig::Get());

  wxString body;
  renderBody(body, imgDir);

  InlineImagesAsDataURIs(body, imgDir);

  configuration->ClipToDrawRegion(true);

  wxFileName::Rmdir(tempDir, wxPATH_RMDIR_RECURSIVE);

  wxString html;
  html << wxS("<!DOCTYPE html>\n<html>\n <head>\n");
  html << wxS("  <meta http-equiv=\"Content-Type\" content=\"text/html; "
             "charset=utf-8\">\n");
  html << wxS("  <style>\n") << cssStream.GetString() << wxS("\n  </style>\n");
  html << wxS(" </head>\n <body>\n");
  html << body;
  html << wxS(" </body>\n</html>\n");
  return html;
}
} // namespace

wxString WorksheetExport::SelectionToSelfContainedHTML(GroupCell *startGroup,
                                                        GroupCell *endGroup,
                                                        Configuration *configuration) {
  if (!startGroup || !endGroup)
    return {};

  return SelfContainedHTML(configuration, [&](wxString &body, const wxString &imgDir) {
    // The exact same per-cell renderers ExportToHTML() uses, so a selection
    // copied to the clipboard looks identical to the same cells exported to
    // a file.
    const wxString filename = wxS("clip");
    int count = 0;
    MarkDownHTML MarkDown(configuration);
    for (GroupCell *tmp = startGroup; tmp != nullptr; tmp = tmp->GetNext()) {
      if (tmp->GetGroupType() == GC_TYPE_CODE)
        ExportCodeCell(body, *tmp, configuration, imgDir, filename, filename,
                       count);
      else
        ExportOtherCell(body, *tmp, MarkDown, imgDir, filename, filename,
                        count);
      if (tmp == endGroup)
        break;
    }
  });
}

wxString WorksheetExport::OutputToSelfContainedHTML(Cell *cells,
                                                     Configuration *configuration) {
  if (!cells)
    return {};

  return SelfContainedHTML(configuration, [&](wxString &body, const wxString &imgDir) {
    // Rendered the way ExportCodeCell() renders a cell's output.
    const wxString filename = wxS("clip");
    int count = 0;
    ExportOutputList(body, cells, configuration, imgDir, filename, filename,
                     count);
  });
}

