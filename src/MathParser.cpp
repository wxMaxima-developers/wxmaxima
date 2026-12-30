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
  This file defines the class MathParser that reads wxmx data and math from
  Maxima.
*/

#include <cmath>
#include <functional>
#include <utility>
#include <memory>
#include <wx/filename.h>
#include <wx/config.h>
#include <wx/intl.h>
#include <wx/sstream.h>
#include <wx/tokenzr.h>

#include "MathParser.h"
#include "cells/TextFormat.h"

#include "cells/AbsCell.h"
#include "cells/AnimationCell.h"
#include "cells/AtCell.h"
#include "cells/BoxCell.h"
#include "cells/NamedBoxCell.h"
#include "cells/CellList.h"
#include "cells/ConjugateCell.h"
#include "cells/DiffCell.h"
#include "cells/ExptCell.h"
#include "cells/FunCell.h"
#include "cells/ImgCell.h"
#include "cells/AttachmentCell.h"
#include "cells/IntCell.h"
#include "cells/IntervalCell.h"
#include "cells/LabelCell.h"
#include "cells/LimitCell.h"
#include "cells/ListCell.h"
#include "cells/LongNumberCell.h"
#include "cells/MatrCell.h"
#include "cells/ParenCell.h"
#include "cells/SetCell.h"
#include "cells/SqrtCell.h"
#include "StringUtils.h"
#include "cells/SubCell.h"
#include "cells/SubSupCell.h"
#include "cells/SumCell.h"
#include "cells/ProductCell.h"
#include "cells/VisiblyInvalidCell.h"

wxXmlNode *MathParser::SkipWhitespaceNode(wxXmlNode *node) {
  if (node) {
    // If this is a text node there is a chance that this is a whitespace we
    // want to skip
    if (node->GetType() == wxXML_TEXT_NODE) {
      // This is a text node => Let's see if it is whitespace-only and skip it
      // if it is.
      wxString contents = node->GetContent();
      contents.Trim();
      if (contents.Length() <= 1)
        node = node->GetNext();
    }
  }
  return node;
}

wxXmlNode *MathParser::GetNextTag(wxXmlNode *node) {
  if (node)
    node = node->GetNext();
  return SkipWhitespaceNode(node);
}

MathParser::MathParser(Configuration *cfg, const wxString &zipfile)
  : MathParser(cfg, zipfile.IsEmpty() ? AttachmentSource()
                                      : AttachmentSource::FromWxmx(zipfile)) {}

MathParser::MathParser(Configuration *cfg, AttachmentSource attachments)
  : m_attachments(std::move(attachments)) {
  m_configuration = cfg;
  m_ParserStyle = MC_TYPE_DEFAULT;
  m_FracStyle = FracCell::FC_NORMAL;
  if (m_innerTags.empty()) {
    m_innerTags[wxS("v")] = &MathParser::ParseVariableNameTag;
    m_innerTags[wxS("mi")] = &MathParser::ParseVariableNameTag;
    m_innerTags[wxS("mo")] = &MathParser::ParseOperatorNameTag;
    m_innerTags[wxS("t")] = &MathParser::ParseMiscTextTag;
    m_innerTags[wxS("n")] = &MathParser::ParseNumberTag;
    m_innerTags[wxS("mn")] = &MathParser::ParseNumberTag;
    m_innerTags[wxS("p")] = &MathParser::ParseParenTag;
    m_innerTags[wxS("f")] = &MathParser::ParseFracTag;
    m_innerTags[wxS("mfrac")] = &MathParser::ParseFracTag;
    m_innerTags[wxS("e")] = &MathParser::ParseSupTag;
    m_innerTags[wxS("msup")] = &MathParser::ParseSupTag;
    m_innerTags[wxS("i")] = &MathParser::ParseSubTag;
    m_innerTags[wxS("munder")] = &MathParser::ParseSubTag;
    m_innerTags[wxS("fn")] = &MathParser::ParseFunTag;
    m_innerTags[wxS("g")] = &MathParser::ParseGreekTag;
    m_innerTags[wxS("s")] = &MathParser::ParseSpecialConstantTag;
    m_innerTags[wxS("fnm")] = &MathParser::ParseFunctionNameTag;
    m_innerTags[wxS("q")] = &MathParser::ParseSqrtTag;
    m_innerTags[wxS("d")] = &MathParser::ParseDiffTag;
    m_innerTags[wxS("sm")] = &MathParser::ParseSumTag;
    m_innerTags[wxS("in")] = &MathParser::ParseIntTag;
    m_innerTags[wxS("mspace")] = &MathParser::ParseSpaceTag;
    m_innerTags[wxS("at")] = &MathParser::ParseAtTag;
    m_innerTags[wxS("a")] = &MathParser::ParseAbsTag;
    m_innerTags[wxS("cj")] = &MathParser::ParseConjugateTag;
    m_innerTags[wxS("ie")] = &MathParser::ParseSubSupTag;
    m_innerTags[wxS("mmultiscripts")] = &MathParser::ParseMmultiscriptsTag;
    m_innerTags[wxS("lm")] = &MathParser::ParseLimitTag;
    m_innerTags[wxS("limit")] = &MathParser::ParseLimitTag;
    m_innerTags[wxS("r")] = &MathParser::ParseRowTag;
    m_innerTags[wxS("mrow")] = &MathParser::ParseRowTag;
    m_innerTags[wxS("tb")] = &MathParser::ParseTableTag;
    m_innerTags[wxS("mth")] = &MathParser::ParseMthTag;
    m_innerTags[wxS("line")] = &MathParser::ParseMthTag;
    m_innerTags[wxS("lbl")] = &MathParser::ParseOutputLabelTag;
    m_innerTags[wxS("st")] = &MathParser::ParseStringTag;
    m_innerTags[wxS("hl")] = &MathParser::ParseHighlightTag;
    m_innerTags[wxS("h")] = &MathParser::ParseHiddenOperatorTag;
    m_innerTags[wxS("img")] = &MathParser::ParseImageTag;
    m_innerTags[wxS("slide")] = &MathParser::ParseAnimationTag;
    m_innerTags[wxS("editor")] = &MathParser::ParseEditorTag;
    m_innerTags[wxS("cell")] = &MathParser::ParseCellTag;
    m_innerTags[wxS("ascii")] = &MathParser::ParseCharCode;
    m_innerTags[wxS("output")] = &MathParser::ParseOutputTag;
    m_innerTags[wxS("mtd")] = &MathParser::ParseMtdTag;
    m_innerTags[wxS("math")] = &MathParser::ParseMthTag;
  }
  if (m_groupTags.empty()) {
    m_groupTags[wxS("code")] = &MathParser::GroupCellFromCodeTag;
    m_groupTags[wxS("image")] = &MathParser::GroupCellFromImageTag;
    m_groupTags[wxS("pagebreak")] = &MathParser::GroupCellFromPagebreakTag;
    m_groupTags[wxS("text")] = &MathParser::GroupCellFromTextTag;
    m_groupTags[wxS("title")] = &MathParser::GroupCellFromTitleTag;
    m_groupTags[wxS("section")] = &MathParser::GroupCellFromSectionTag;
    m_groupTags[wxS("subsection")] = &MathParser::GroupCellFromSubsectionTag;
    m_groupTags[wxS("subsubsection")] =
      &MathParser::GroupCellFromSubsubsectionTag;
    m_groupTags[wxS("heading5")] = &MathParser::GroupCellHeading5Tag;
    m_groupTags[wxS("heading6")] = &MathParser::GroupCellHeading6Tag;
  }
  if (m_knownAttributes.empty()) {
    static const wxString known[] = {
      wxS("breakline"),
      wxS("attachment"),
      wxS("altCopy"),
      wxS("tooltip"),
      wxS("type"),
      wxS("hideToolTip"),
      wxS("hide"),
      wxS("sectioning_level"),
      wxS("auto_answer"),
      wxS("fr"),
      wxS("frame"),
      wxS("running"),
      wxS("ppi"),
      wxS("origImageFile"),
      wxS("fileName"),
      wxS("del"),
      wxS("rect"),
      wxS("maxWidth"),
      wxS("maxHeight"),
      wxS("userdefinedlabel"),
      wxS("userdefined"),
      wxS("boxname"),
      wxS("color"),
      wxS("diffstyle"),
      wxS("def"),
      wxS("interval"),
      wxS("leftBracketOpensLeft"),
      wxS("rightBracketOpensRight"),
      wxS("list"),
      wxS("listdelim"),
      wxS("continuation"),
      wxS("set"),
      wxS("roundedParens"),
      wxS("needsparen"),
      wxS("noneParens"),
      wxS("bracketParens"),
      wxS("straightParens"),
      wxS("angledParens"),
      wxS("special"),
      wxS("inference"),
      wxS("rownames"),
      wxS("colnames"),
      wxS("oversized"),
      wxS("banding"),
      wxS("wrapstrings"),
      wxS("line"),
      wxS("print"),
      wxS("mat"),
      wxS("pos"),
      wxS("gifFile"),
      wxS("scale")
    };
    for (const auto &s : known)
      m_knownAttributes.insert(s);
  }
}

MathParser::~MathParser() = default;

std::unique_ptr<Cell> MathParser::ParseVariableNameTag(wxXmlNode *node, int depth){
  auto children = node->GetChildren();
  if (children != nullptr)
    {
      if((m_configuration->IsOperator(children->GetContent())) ||
         (node->GetAttribute(wxS("type")) == wxS("Operator")))
        return ParseText(children, TS_OPERATOR, depth);
      else
        return ParseText(children, TS_VARIABLE, depth);
    }
  return ParseText(children, TS_VARIABLE, depth);
}

std::unique_ptr<Cell> MathParser::ParseHiddenOperatorTag(wxXmlNode *node, int depth) {
  auto retval = ParseText(node->GetChildren(), TS_MATH, depth);
  retval->SetHidableMultSign(true);
  return retval;
}

std::unique_ptr<Cell> MathParser::ParseOutputTag(wxXmlNode *node, int depth) {
  wxXmlNode *children = node->GetChildren();
  return children ? ParseTag(children, true, depth) : nullptr;
}

std::unique_ptr<Cell> MathParser::ParseMtdTag(wxXmlNode *node, int depth) {
  wxXmlNode *children = node->GetChildren();
  return children ? ParseTag(children, true, depth) : nullptr;
}

int MathParser::CountChildren(wxXmlNode *node) {
  if(node == nullptr)
    return 0;
  wxXmlNode *children = node->GetChildren();
  int num = 0;
  if (children)
    children = SkipWhitespaceNode(children);

  while (children) {
    num++;
    children = GetNextTag(children);
  }
  return num;
}

std::unique_ptr<Cell> MathParser::ParseRowTag(wxXmlNode *node, int depth) {
  if(node == nullptr)
    return nullptr;

  if (node->GetAttribute(wxS("list")) == wxS("true")) {
    wxXmlNode *child = node->GetChildren();
    child = SkipWhitespaceNode(child);
    // No special Handling for nullptr args here: They are completely legal in this
    // case.
    auto inner = ParseTag(child, true, depth);
    auto cell =
      std::make_unique<ListCell>(m_group, m_configuration, std::move(inner));
    cell->SetType(m_ParserStyle);
    cell->SetHighlight(m_highlight, m_highlightColor);
    ParseCommonAttrs(node, cell);
    return cell;
  } else if (node->GetAttribute(wxS("set")) == wxS("true")) {
    wxXmlNode *child = node->GetChildren();
    child = SkipWhitespaceNode(child);
    // No special Handling for nullptr args here: They are completely legal in this
    // case.
    auto inner = ParseTag(child, true, depth);
    auto cell =
      std::make_unique<SetCell>(m_group, m_configuration, std::move(inner));
    cell->SetType(m_ParserStyle);
    cell->SetHighlight(m_highlight, m_highlightColor);
    ParseCommonAttrs(node, cell);
    return cell;
  } else {
    if (!node->GetChildren())
      return nullptr;
    auto cells = ParseTag(node->GetChildren(), true, depth);
    // wxtooltip(): a plain <mrow> makes no cell of its own, it only
    // groups a list of cells. So the tooltip it carries goes to each of
    // them -- ParseTag() would only give it to the last one. Their inner
    // cells needn't get it: hovering over a cell shows the innermost
    // tooltip there is, and else the one of the cell containing it.
    const wxString &toolTip = node->GetAttribute(wxS("tooltip"));
    if (!toolTip.empty())
      for (Cell &cell : OnList(cells.get()))
        cell.SetToolTip(toolTip);
    return cells;
  }
}

std::unique_ptr<Cell> MathParser::ParseHighlightTag(wxXmlNode *node, int depth) {
  wxXmlNode *child = node->GetChildren();
  child = SkipWhitespaceNode(child);
  auto inner = HandleNullPointer(ParseTag(child, true, depth));

  wxString boxName = wxS("boxname");
  std::unique_ptr<Cell> cell;
  if(!node->HasAttribute(boxName))
    cell = std::make_unique<BoxCell>(m_group, m_configuration, std::move(inner));
  else
    {
      wxString name = node->GetAttribute(boxName);
      if(name == wxS("highlight"))
        {
          // box(expr, highlight) or wxcolor(expr [, color]): no frame, the
          // contents are just drawn in a colour. An inner wxcolor() wins
          // over an outer one, so its colour replaces ours while it lasts.
          // This is the only place that changes the highlight state while
          // parsing, and it restores it, so a tag that only reads it (frac,
          // at, sum, int, ...) needs no copy of its own.
          bool highlight = std::exchange(m_highlight, true);
          wxString highlightColor =
            std::exchange(m_highlightColor, node->GetAttribute(wxS("color")));
          auto tmp = ParseTag(node->GetChildren(), true, depth);
          m_highlight = highlight;
          m_highlightColor = std::move(highlightColor);
          return tmp;
        }
      else
        cell = std::make_unique<NamedBoxCell>(m_group, m_configuration, std::move(inner),
                                              name);
    }
  cell->SetType(m_ParserStyle);
  ParseCommonAttrs(node, cell);
  return cell;
}

std::unique_ptr<Cell> MathParser::ParseMiscTextTag(wxXmlNode *node, int depth) {
  if (node->GetAttribute(wxS("listdelim")) == wxS("true"))
    return {};
  else {
    TextStyle style = TS_TEXT;
    if (node->GetAttribute(wxS("type")) == wxS("error"))
      style = TS_ERROR;
    if (node->GetAttribute(wxS("type")) == wxS("ASCII-Art"))
      style = TS_ASCIIMATHS;
    if (node->GetAttribute(wxS("type")) == wxS("Operator"))
      style = TS_OPERATOR;
    if (node->GetAttribute(wxS("type")) == wxS("warning"))
      style = TS_WARNING;
    auto cell = ParseText(node->GetChildren(), style, depth);
    // A piece of a long line of text, see TextCell::SetTextContinuation()
    if (node->GetAttribute(wxS("continuation")) == wxS("true"))
      if (auto *text = dynamic_cast<TextCell *>(cell.get()))
        text->SetTextContinuation(true);
    return cell;
  }
}

namespace {
/*! Can this be an image's resolution?

  Its size is divided by it, so a 0 or a negative one makes no sense, and
  the placeholder for a broken image gets bigger with it.
*/
bool IsPlausiblePPI(long ppi) { return (ppi > 0) && (ppi <= 10000); }

//! Beyond any paper; keeps the numbers a file contains within an int
constexpr double MaxImageInches = 10000;
} // namespace

void MathParser::ReadUserScale(wxXmlNode *node, ImgCellBase *cell) {
  wxString scaleString;
  // ToCDouble(): Maxima and ToXML() both write the factor with a decimal
  // point, whatever the locale.
  double scale;
  if (!cell || !node->GetAttribute(wxS("scale"), &scaleString))
    return;
  // wxplot_scale:'native: shown at its own size, even if wider than the window
  if (scaleString == wxS("native"))
    cell->SetFitToWindow(false);
  else if (scaleString.ToCDouble(&scale) && (scale > 0) && std::isfinite(scale))
    cell->SetUserScale(scale);
}

std::unique_ptr<Cell> MathParser::ParseAnimationTag(wxXmlNode *node, int WXUNUSED(depth)) {
  wxString gnuplotSources;
  wxString gnuplotData;
  bool del = node->GetAttribute(wxS("del"), wxS("false")) == wxS("true");
  auto animation =
    std::make_unique<AnimationCell>(m_group, m_configuration, m_attachments);
  // A self-closing <slideshow/> with no child node has no content: guard against
  // dereferencing a null GetChildren().
  wxXmlNode *contentNode = node->GetChildren();
  wxString str = contentNode ? contentNode->GetContent() : wxString();
  wxArrayString images;
  wxString framerate;
  if (node->GetAttribute(wxS("fr"), &framerate)) {
    double fr;
    // ToDouble also reads the integer "fr" values written by older wxMaxima.
    if (framerate.ToDouble(&fr))
      animation->SetFrameRate(fr);
  }
  if (node->GetAttribute(wxS("running"), wxS("true")) == wxS("false"))
    animation->AnimationRunning(false);
  wxStringTokenizer imageFiles(str, wxS(";"));
  int numImgs = 0;
  while (imageFiles.HasMoreTokens()) {
    wxString imageFile = imageFiles.GetNextToken();
    if (imageFile.Length()) {
      images.Add(std::move(imageFile));
      numImgs++;
    }
  }

  animation->LoadImages(std::move(images), del);

  // Only now that the frames are there: LoadImages() starts at the first one.
  wxString frameString;
  if (node->GetAttribute(wxS("frame"), &frameString)) {
    long frame;
    if (frameString.ToLong(&frame) && (frame >= 0) && (frame < animation->Length()))
      animation->SetDisplayedIndex(static_cast<int>(frame));
  }

  wxString ppi = node->GetAttribute(wxS("ppi"), wxEmptyString);
  long ppi_num;
  if (ppi.ToLong(&ppi_num) && IsPlausiblePPI(ppi_num))
    animation->SetPPI(ppi_num);
  ReadUserScale(node, animation.get());

  if(node->GetAttribute(wxS("gnuplotSources"), &gnuplotSources) &&
     node->GetAttribute(wxS("gnuplotData"), &gnuplotData))
    {
      wxLogMessage(_("Importing uncompressed gnuplot sources for an animation"));
      wxStringTokenizer dataFiles(gnuplotData, wxS(";"));
      wxStringTokenizer gnuplotFiles(gnuplotSources, wxS(";"));
      for (int i = 0; i < numImgs; i++) {
        if ((dataFiles.HasMoreTokens()) && (gnuplotFiles.HasMoreTokens())) {
          animation->GnuplotSource(i, gnuplotFiles.GetNextToken(),
                                   dataFiles.GetNextToken(), m_attachments);
        }
      }
    }
  if(node->GetAttribute(wxS("gnuplotSources_gz"), &gnuplotSources) &&
     node->GetAttribute(wxS("gnuplotData_gz"), &gnuplotData))
    {
      wxLogMessage(_("Importing compressed gnuplot sources for an animation"));
      wxStringTokenizer dataFiles(gnuplotData, wxS(";"));
      wxStringTokenizer gnuplotFiles(gnuplotSources, wxS(";"));
      for (int i = 0; i < numImgs; i++) {
        if ((dataFiles.HasMoreTokens()) && (gnuplotFiles.HasMoreTokens())) {
          animation->CompressedGnuplotSource(i, gnuplotFiles.GetNextToken(),
                                             dataFiles.GetNextToken(), m_attachments);
        }
      }
    }

  // with_slider_draw_bare(..., file_name=...) asks for the animation to be
  // saved as a gif, too (GH #2361). draw() can't make that gif itself, as its
  // animated_gif terminal turns each scene into a frame of its own. This
  // attribute only ever comes fresh from Maxima: it is never saved, so
  // reopening a worksheet doesn't write the file again.
  //
  // It is honoured only in Maxima's own output, which is what a parser
  // without attachments reads. A worksheet file or the XML on the clipboard
  // comes from anybody, and in there the attribute would let its author
  // overwrite any file the user can write to with a gif.
  wxString gifFile;
  if (ParsesMaximaOutput() &&
      node->GetAttribute(wxS("gifFile"), &gifFile) && !gifFile.IsEmpty()) {
    const wxSize size = animation->ToGif(gifFile);
    if ((size == wxDefaultSize) || (size == wxSize(1, 1))) {
      // Deferred, as for invalid XML below: no modal dialog from inside the
      // parse.
      wxString msg =
        wxString::Format(_("Could not save the animation as \"%s\"."), gifFile);
      wxLogMessage(wxS("%s"), msg);
      if (wxTheApp)
        wxTheApp->CallAfter([msg = std::move(msg)]{
          LoggingMessageBox(msg, _("Warning"), wxOK | wxICON_WARNING);
        });
    } else
      wxLogMessage(_("Saved the animation as \"%s\"."), gifFile);
  }

  return animation;
}

std::unique_ptr<Cell> MathParser::ParseImageTag(wxXmlNode *node, int WXUNUSED(depth)) {
  std::unique_ptr<ImgCell> imageCell;
  // A self-closing <img/> with no child node has no content: guard against
  // dereferencing a null GetChildren().
  wxXmlNode *contentNode = node->GetChildren();
  wxString filename(contentNode ? contentNode->GetContent() : wxString());

  if (!m_attachments.IsEmpty()) // loading from a .wxmx or attachments
    {
      imageCell = std::make_unique<ImgCell>(m_group, m_configuration, filename,
                                            m_attachments, false);

      wxString origImageFile =
        node->GetAttribute(wxS("origImageFile"), wxEmptyString);

      if (!origImageFile.empty()) {
        imageCell->SetOrigImageFile(origImageFile);
      }
      // Saved even when origImageFile isn't (the directory left out)
      const wxString fileName = node->GetAttribute(wxS("fileName"), wxEmptyString);
      if (!fileName.empty())
        imageCell->SetFileName(fileName);
    } else {
    if (node->GetAttribute(wxS("del"), wxS("yes")) != wxS("no")) {
      if ((!wxFileExists(filename)) || (wxImage::GetImageCount(filename) < 2))
        imageCell = std::make_unique<ImgCell>(m_group, m_configuration,
                                              filename, AttachmentSource(), true);
      else
        return std::make_unique<AnimationCell>(m_group, m_configuration,
                                               filename, true);
    } else {
      // This is the only case show_image() produces ergo this is the only
      // case we might get a local path
      if ((!wxFileExists(filename)) &&
          (wxFileExists(m_configuration->GetWorkingDirectory() + wxS("/") +
                        filename)))
        filename = m_configuration->GetWorkingDirectory() + wxS("/") + filename;
      if (wxImage::GetImageCount(filename) < 2) {
        imageCell = std::make_unique<ImgCell>(m_group, m_configuration,
                                              filename, AttachmentSource(), false);
        // A file the user named (draw()'s file_name, show_image()): it stays
        // where it is, so "Reload Image" can read it again, and its name is
        // what the attachments sidebar shows.
        wxFileName file(filename);
        file.MakeAbsolute();
        imageCell->SetOrigImageFile(file.GetFullPath());
      } else
        return std::make_unique<AnimationCell>(m_group, m_configuration,
                                               filename, false);
    }
  }

  wxString ppi = node->GetAttribute(wxS("ppi"), wxEmptyString);
  long ppi_num;
  if (ppi.ToLong(&ppi_num) && IsPlausiblePPI(ppi_num) && (imageCell != nullptr))
    imageCell->SetPPI(ppi_num);

  wxString gnuplotSource;
  if(node->GetAttribute(wxS("gnuplotsource"), &gnuplotSource))
    {
      wxString gnuplotData = node->GetAttribute(wxS("gnuplotdata"), wxEmptyString);
      imageCell->GnuplotSource(gnuplotSource, std::move(gnuplotData), m_attachments);
    }
  if(node->GetAttribute(wxS("gnuplotsource_gz"), &gnuplotSource))
    {
      wxString gnuplotData = node->GetAttribute(wxS("gnuplotdata_gz"), wxEmptyString);
      imageCell->CompressedGnuplotSource(std::move(gnuplotSource), std::move(gnuplotData),
                                         m_attachments);
    }

  if (node->GetAttribute(wxS("rect"), wxS("true")) == wxS("false"))
    imageCell->DrawRectangle(false);
  // The largest size the user allows the image, in inches. With a dot as
  // the decimal separator, as ImgCell::ToXML() writes it since 2026-12;
  // before, it wrote whatever the locale had, a comma in German.
  const auto readInches = [node](const wxString &attribute, double *inches) {
    wxString text;
    if (!node->GetAttribute(attribute, &text))
      return false;
    text.Replace(wxS(","), wxS("."));
    return text.ToCDouble(inches) && (*inches > 0) && (*inches < MaxImageInches);
  };
  double inches = 0;
  if (readInches(wxS("maxWidth"), &inches))
    imageCell->SetMaxWidth(inches);
  if (readInches(wxS("maxHeight"), &inches))
    imageCell->SetMaxHeight(inches);
  ReadUserScale(node, imageCell.get());

  return imageCell;
}

std::unique_ptr<Cell> MathParser::ParseOutputLabelTag(wxXmlNode *node, int depth) {
  std::unique_ptr<Cell> tmp;
  wxString user_lbl =
    node->GetAttribute(wxS("userdefinedlabel"), m_userDefinedLabel);
  wxString userdefined = node->GetAttribute(wxS("userdefined"), wxS("no"));

  if (userdefined != wxS("yes")) {
    tmp = ParseText(node->GetChildren(), TS_LABEL, depth);
  } else {
    tmp = ParseText(node->GetChildren(), TS_USERLABEL, depth);

    // Backwards compatibility to 17.04/17.12:
    // If we cannot find the user-defined label's text but still know that there
    // is one it's value has been saved as "automatic label" instead.
    if (user_lbl == wxEmptyString) {
      // Without the parentheses around it. Mid(), as opposed to substr(),
      // doesn't throw if the label is empty.
      user_lbl = tmp->GetValue().Mid(1);
      if (!user_lbl.IsEmpty())
        user_lbl.RemoveLast();
    }
  }
  auto *label = dynamic_cast<LabelCell *>(tmp.get());
  if (label == nullptr)
    {
      wxString empty;
      auto newLabel = std::make_unique<LabelCell>(m_group, m_configuration, empty);
      label = newLabel.get();
      tmp = std::move(newLabel);
    }

  label->SetUserDefinedLabel(user_lbl);
  tmp->ForceBreakLine(true);
  return tmp;
}

std::unique_ptr<Cell> MathParser::ParseMthTag(wxXmlNode *node, int depth) {
  auto retval = ParseTag(node->GetChildren(), true, depth + 1);
  if (retval)
    retval->ForceBreakLine(true);
  else
    retval = std::make_unique<TextCell>(m_group, m_configuration, S_(" "));
  return retval;
}

std::unique_ptr<Cell> MathParser::ParseStringTag(wxXmlNode *node, int depth) {
  return ParseText(node->GetChildren(), TS_STRING, depth);
}

// ParseCellTag
// This function is responsible for creating
// a tree of groupcells when loading XML document.
// Any changes in GroupCell structure or methods
// has to be reflected here in order to ensure proper
// loading of WXMX files.
std::unique_ptr<Cell> MathParser::ParseCellTag(wxXmlNode *node, int depth) {
  std::unique_ptr<GroupCell> group;

  // read hide status
  bool hide = (node->GetAttribute(wxS("hide"), wxS("false")) == wxS("true"))
    ? true
    : false;
  // read (group)cell type
  wxString type = node->GetAttribute(wxS("type"), wxS("text"));

  auto function = m_groupTags[type];
  if (function)
    group = std::unique_ptr<GroupCell>(std::invoke(function, this, node));
  else
    return group;

  SetGroup(group.get());

  wxXmlNode *children = node->GetChildren();
  children = SkipWhitespaceNode(children);
  while (children) {
    if (children->GetName() == wxS("editor")) {
      std::unique_ptr<Cell> ed(ParseEditorTag(children, depth));
      if (ed && (group->GetGroupType() == GC_TYPE_ATTACHMENT)) {
        // The text starts with the note for versions that don't know
        // attachments; only what follows it is the caption.
        wxString caption = ed->GetValue();
        if (caption.StartsWith(AttachmentCell::FallbackNotePrefix()))
          caption = caption.Contains(wxS("\n")) ? caption.AfterFirst(wxS('\n'))
                                                : wxString();
        group->SetEditableContent(caption);
      } else if (ed) {
        group->SetEditableContent(ed->GetValue());
        // A text cell's formatting (GH #492) travels with its text.
        const auto *editor = dynamic_cast<const EditorCell *>(ed.get());
        if (editor && group->GetEditable())
          group->GetEditable()->CopyFormatsFrom(*editor);
      }
    } else if (children->GetName() ==
               wxS("fold")) { // This GroupCell contains folded groupcells
      CellListBuilder<GroupCell> tree;
      wxXmlNode *xmlcells = children->GetChildren();
      xmlcells = SkipWhitespaceNode(xmlcells);
      for (; xmlcells; xmlcells = GetNextTag(xmlcells))
        tree.DynamicAppend(ParseTag(xmlcells, false, depth));

      if (tree)
        group->HideTree(std::move(tree));
    } else if (children->GetName() == wxS("input")) {
      auto editor = ParseTag(children->GetChildren(), true, depth);
      if (!editor)
        editor = EditorCell::Create(group.get(), m_configuration, MC_TYPE_INPUT,
                                    _("Bug: Missing contents"));
      if (editor)
        group->SetEditableContent(editor->GetValue());
    } else {
      group->AppendOutput(HandleNullPointer(ParseTag(children, true, depth)));
    }

    children = GetNextTag(children);
  }

  group->Hide(hide);
  SetGroup(nullptr);
  return group;
}


std::unique_ptr<GroupCell>
MathParser::GroupCellFromSubsectionTag(wxXmlNode *node) {
  wxString sectioning_level =
    node->GetAttribute(wxS("sectioning_level"), wxS("0"));
  std::unique_ptr<GroupCell> group;
  // We save subsubsections as subsections with a higher sectioning level:
  // This makes them backwards-compatible in the way that they are displayed
  // as subsections on old wxMaxima installations.
  // A sectioning level of the value 0 means that the file is too old to
  // provide a sectioning level.
  if ((sectioning_level == wxS("0")) || (sectioning_level == wxS("3")))
    group = std::make_unique<GroupCell>(m_configuration, GC_TYPE_SUBSECTION);
  if (sectioning_level == wxS("4"))
    group = std::make_unique<GroupCell>(m_configuration,
                                        GC_TYPE_SUBSUBSECTION); //-V773
  if (sectioning_level == wxS("5"))
    group =
      std::make_unique<GroupCell>(m_configuration, GC_TYPE_HEADING5); //-V773
  if (group == nullptr)
    group = std::make_unique<GroupCell>(m_configuration, GC_TYPE_HEADING6);
  ParseCommonGroupCellAttrs(node, group);
  return group;
}

std::unique_ptr<GroupCell>
MathParser::GroupCellFromTextTag(wxXmlNode *node) {
  // An attachment is stored as a text cell that names the file it carries;
  // see GroupCell::ToXML(). If that file is missing, it degrades to the text
  // cell older versions see: a version that doesn't know attachments may
  // have kept the attribute while dropping the file, and the text then
  // still explains what was lost.
  wxString path;
  if (node->GetAttribute(wxS("attachment"), &path) && !path.IsEmpty() &&
      !m_attachments.IsEmpty()) {
    const wxMemoryBuffer data = m_attachments.Read(path);
    if (data.GetDataLen() > 0) {
      auto group = std::make_unique<GroupCell>(m_configuration, GC_TYPE_ATTACHMENT);
      group->AppendOutput(std::make_unique<AttachmentCell>(
                            group.get(), m_configuration, path, data));
      return group;
    }
    wxLogMessage(_("The worksheet names an attached file \"%s\" it doesn't contain."),
                 path);
  }
  return std::make_unique<GroupCell>(m_configuration, GC_TYPE_TEXT);
}

std::unique_ptr<GroupCell>
MathParser::GroupCellHeading6Tag(wxXmlNode *WXUNUSED(node)) {
  return std::make_unique<GroupCell>(m_configuration, GC_TYPE_HEADING6);
}

std::unique_ptr<GroupCell>
MathParser::GroupCellHeading5Tag(wxXmlNode *WXUNUSED(node)) {
  return std::make_unique<GroupCell>(m_configuration, GC_TYPE_HEADING5);
}

std::unique_ptr<GroupCell>
MathParser::GroupCellFromSubsubsectionTag(wxXmlNode *WXUNUSED(node)) {
  return std::make_unique<GroupCell>(m_configuration, GC_TYPE_SUBSUBSECTION);
}

std::unique_ptr<GroupCell> MathParser::GroupCellFromImageTag(wxXmlNode *node) {
  auto group = std::make_unique<GroupCell>(m_configuration, GC_TYPE_IMAGE);
  ParseCommonGroupCellAttrs(node, group);
  return group;
}

std::unique_ptr<GroupCell>
MathParser::GroupCellFromPagebreakTag(wxXmlNode *WXUNUSED(node)) {
  return std::make_unique<GroupCell>(m_configuration, GC_TYPE_PAGEBREAK);
}

std::unique_ptr<GroupCell>
MathParser::GroupCellFromSectionTag(wxXmlNode *WXUNUSED(node)) {
  return std::make_unique<GroupCell>(m_configuration, GC_TYPE_SECTION);
}

std::unique_ptr<GroupCell>
MathParser::GroupCellFromTitleTag(wxXmlNode *WXUNUSED(node)) {
  return std::make_unique<GroupCell>(m_configuration, GC_TYPE_TITLE);
}

std::unique_ptr<GroupCell> MathParser::GroupCellFromCodeTag(wxXmlNode *node) {
  auto group = std::make_unique<GroupCell>(m_configuration, GC_TYPE_CODE);
  wxString isAutoAnswer = node->GetAttribute(wxS("auto_answer"), wxS("no"));
  if (isAutoAnswer == wxS("yes"))
    group->SetAutoAnswer(true);
  size_t i = 1;
  wxString answer;
  wxString question;
  while (node->GetAttribute(wxString::Format(wxS("answer%li"), static_cast<long>(i)),
                            &answer)) {
    if (node->GetAttribute(wxString::Format(wxS("question%li"), static_cast<long>(i)),
                           &question))
      group->SetAnswer(question, answer);
    else
      group->SetAnswer(wxString::Format(wxS("Question #%li"), static_cast<long>(i)), answer);
    i++;
  }
  ParseCommonGroupCellAttrs(node, group);
  return group;
}

std::unique_ptr<Cell>
MathParser::HandleNullPointer(std::unique_ptr<Cell> &&cell) {
  auto tmp = std::move(cell);
  if (!tmp) {
    tmp = std::make_unique<VisiblyInvalidCell>(m_group, m_configuration);
    tmp->SetToolTip(_("The xml data from maxima or from the .wxmx file was missing data "
                      "here.\n"
                      "If you find a way how to reproduce this problem please file a bug "
                      "report against wxMaxima."));
    tmp->SetStyle(TS_ERROR);
  }
  return tmp;
}

std::unique_ptr<Cell> MathParser::ParseEditorTag(wxXmlNode *node, int WXUNUSED(depth)) {
  wxString type = node->GetAttribute(wxS("type"), wxS("input"));
  auto editor = EditorCell::Create(
    m_group, m_configuration,
    (type == wxS("input")) ? MC_TYPE_INPUT : MC_TYPE_TEXT);
  if (type == wxS("input"))
    editor->SetType(MC_TYPE_INPUT);
  else if (type == wxS("text"))
    editor->SetType(MC_TYPE_TEXT);
  else if (type == wxS("title"))
    editor->SetType(MC_TYPE_TITLE);
  else if (type == wxS("section"))
    editor->SetType(MC_TYPE_SECTION);
  else if (type == wxS("subsection"))
    editor->SetType(MC_TYPE_SUBSECTION);
  else if (type == wxS("subsubsection"))
    editor->SetType(MC_TYPE_SUBSUBSECTION);
  else if (type == wxS("heading5"))
    editor->SetType(MC_TYPE_HEADING5);
  else if (type == wxS("heading6"))
    editor->SetType(MC_TYPE_HEADING6);

  wxString text;
  // The character formatting of a text cell (GH #492), and the attributes of
  // its lines this version doesn't know, see TextFormat.h
  TextFormat::Formats formats;
  std::vector<std::pair<wxString, wxString>> unknownLineAttributes;
  wxXmlNode *line = node->GetChildren();
  while (line) {
    if (line->GetName() == wxS("line")) {
      if (!text.IsEmpty())
        text += wxS("\n");
      const std::size_t lineStart = text.Length();
      wxString unknownAttributes;
      TextFormat::ReadLine(line, text, formats, &unknownAttributes);
      if (!unknownAttributes.IsEmpty())
        unknownLineAttributes.emplace_back(text.Mid(lineStart), unknownAttributes);
    }
    line = line->GetNext();
  } // end while
  editor->SetValue(text);
  if (!TextFormat::IsPlain(formats))
    editor->SetFormats(std::move(formats));
  editor->SetUnknownLineAttributes(std::move(unknownLineAttributes));
  return editor;
}

std::unique_ptr<Cell> MathParser::ParseFracTag(wxXmlNode *node, int depth) {
  auto fracStyle = m_FracStyle;

  wxXmlNode *child = node->GetChildren();
  child = SkipWhitespaceNode(child);
  auto num = HandleNullPointer(ParseTag(child, false, depth));
  child = GetNextTag(child);
  auto denom = HandleNullPointer(ParseTag(child, false, depth));

  auto frac = std::make_unique<FracCell>(m_group, m_configuration,
                                         std::move(num), std::move(denom));
  frac->SetFracStyle(fracStyle);
  frac->SetHighlight(m_highlight, m_highlightColor);
  if (node->GetAttribute(wxS("line")) == wxS("no"))
    frac->SetFracStyle(FracCell::FC_CHOOSE);
  if (node->GetAttribute(wxS("diffstyle")) == wxS("yes"))
    frac->SetFracStyle(FracCell::FC_DIFF);
  frac->SetType(m_ParserStyle);
  frac->SetupBreakUps();
  ParseCommonAttrs(node, frac);
  return frac;
}

std::unique_ptr<Cell> MathParser::ParseDiffTag(wxXmlNode *node, int depth) {
  std::unique_ptr<DiffCell> diff;

  wxXmlNode *child = node->GetChildren();
  child = SkipWhitespaceNode(child);
  if (child) {
    auto fc = m_FracStyle;
    m_FracStyle = FracCell::FC_DIFF;
    auto diffInner = HandleNullPointer(ParseTag(child, false, depth));
    m_FracStyle = fc;
    child = GetNextTag(child);
    auto base = HandleNullPointer(ParseTag(child, true, depth));

    diff = std::make_unique<DiffCell>(m_group, m_configuration, std::move(base),
                                      std::move(diffInner));
    diff->SetType(m_ParserStyle);
  } else {
    diff = std::make_unique<DiffCell>(
                                      m_group, m_configuration,
                                      Cell::MakeVisiblyInvalidCell(m_group, m_configuration),
                                      Cell::MakeVisiblyInvalidCell(m_group, m_configuration));
  }
  ParseCommonAttrs(node, diff);
  return diff;
}

std::unique_ptr<Cell> MathParser::ParseSupTag(wxXmlNode *node, int depth) {
  bool matrix = (node->GetAttribute(wxS("mat")) == wxS("true"));
  wxXmlNode *child = node->GetChildren();
  child = SkipWhitespaceNode(child);

  auto base = HandleNullPointer(ParseTag(child, false, depth));
  auto baseText = base->ToString();
  child = GetNextTag(child);

  auto power = HandleNullPointer(ParseTag(child, false, depth));
  power->SetIsExponentList();
  auto powerText = power->ToString();

  auto expt = std::make_unique<ExptCell>(m_group, m_configuration,
                                         std::move(base), std::move(power));
  expt->IsMatrix(matrix);
  expt->SetType(m_ParserStyle);

  ParseCommonAttrs(node, expt);
  if (node->GetAttribute(wxS("mat"), wxS("false")) == wxS("true"))
    expt->SetAltCopyText(baseText + wxS("^^") + powerText);

  return expt;
}

std::unique_ptr<Cell> MathParser::ParseSubSupTag(wxXmlNode *node, int depth) {
  wxXmlNode *child = node->GetChildren();
  child = SkipWhitespaceNode(child);
  auto base = HandleNullPointer(ParseTag(child, false, depth));
  child = GetNextTag(child);

  auto subsup =
    std::make_unique<SubSupCell>(m_group, m_configuration, std::move(base));
  wxString pos;
  if ((child != nullptr) &&
      (child->GetAttribute("pos", wxEmptyString) != wxEmptyString)) {
    while (child != nullptr) {
      auto cell = HandleNullPointer(ParseTag(child, false, depth));
      pos = child->GetAttribute("pos", wxEmptyString);
      if (pos == "presub")
        subsup->SetPreSub(std::move(cell));
      else if (pos == "presup")
        subsup->SetPreSup(std::move(cell));
      else if (pos == "postsup")
        subsup->SetPostSup(std::move(cell));
      else if (pos == "postsub")
        subsup->SetPostSub(std::move(cell));
      child = SkipWhitespaceNode(child);
      child = GetNextTag(child);
    }
  } else {
    auto index = HandleNullPointer(ParseTag(child, false, depth));
    index->SetIsExponentList();
    subsup->SetIndex(std::move(index));
    child = GetNextTag(child);
    auto power = HandleNullPointer(ParseTag(child, false, depth));
    power->SetIsExponentList();
    subsup->SetExponent(std::move(power));
    subsup->SetType(m_ParserStyle);
    subsup->SetStyle(TS_VARIABLE);
    ParseCommonAttrs(node, subsup);
  }
  // A[i]^^n, see wxxml-mexpt-array in wxMathML.lisp
  subsup->IsMatrix(node->GetAttribute(wxS("mat")) == wxS("true"));
  return subsup;
}

std::unique_ptr<Cell> MathParser::ParseMmultiscriptsTag(wxXmlNode *node, int depth) {
  bool pre = false;
  bool subscript = true;
  wxXmlNode *child = node->GetChildren();
  child = SkipWhitespaceNode(child);
  auto base = HandleNullPointer(ParseTag(child, false, depth));
  child = GetNextTag(child);

  auto subsup =
    std::make_unique<SubSupCell>(m_group, m_configuration, std::move(base));
  while (child != nullptr) {
    if (child->GetName() == "mprescripts") {
      pre = true;
      subscript = true;
      child = GetNextTag(child);
      continue;
    }

    if (child->GetName() != "none") {
      if (pre && subscript)
        subsup->SetPreSub(ParseTag(child, false, depth));
      if (pre && (!subscript))
        subsup->SetPreSup(ParseTag(child, false, depth));
      if ((!pre) && subscript)
        subsup->SetPostSub(ParseTag(child, false, depth));
      if ((!pre) && (!subscript))
        subsup->SetPostSup(ParseTag(child, false, depth));
    }
    subscript = !subscript;
    child = SkipWhitespaceNode(child);
    child = GetNextTag(child);
  }
  return subsup;
}

std::unique_ptr<Cell> MathParser::ParseSubTag(wxXmlNode *node, int depth) {
  wxXmlNode *child = node->GetChildren();
  child = SkipWhitespaceNode(child);
  auto base = HandleNullPointer(ParseTag(child, false, depth));
  child = GetNextTag(child);
  auto index = HandleNullPointer(ParseTag(child, false, depth));
  index->SetIsExponentList();

  auto sub = std::make_unique<SubCell>(m_group, m_configuration,
                                       std::move(base), std::move(index));
  sub->SetType(m_ParserStyle);
  ParseCommonAttrs(node, sub);
  return sub;
}

std::unique_ptr<Cell> MathParser::ParseAtTag(wxXmlNode *node, int depth) {
  wxXmlNode *child = node->GetChildren();
  child = SkipWhitespaceNode(child);
  auto base = HandleNullPointer(ParseTag(child, false, depth));
  child = GetNextTag(child);
  auto index = HandleNullPointer(ParseTag(child, false, depth));

  auto at = std::make_unique<AtCell>(m_group, m_configuration, std::move(base),
                                     std::move(index));
  at->SetHighlight(m_highlight, m_highlightColor);
  at->SetType(m_ParserStyle);
  ParseCommonAttrs(node, at);
  return at;
}

std::unique_ptr<Cell> MathParser::ParseFunTag(wxXmlNode *node, int depth) {
  if (node->GetAttribute(wxS("interval")) == wxS("true")) {
    wxXmlNode *fnm = node->GetChildren();
    fnm = SkipWhitespaceNode(fnm);
    wxXmlNode *mrow = GetNextTag(fnm);
    if (mrow != nullptr) {
      wxXmlNode *parenthesis = mrow->GetChildren();
      parenthesis = SkipWhitespaceNode(parenthesis);
      if (CountChildren(parenthesis) == 3) {
        wxXmlNode *child = parenthesis->GetChildren();
        child = SkipWhitespaceNode(child);
        auto start = HandleNullPointer(ParseTag(child, false, depth));
        child = GetNextTag(child);
        // Skip the comma
        child = GetNextTag(child);
        auto end = HandleNullPointer(ParseTag(child, false, depth));

        auto interval = std::make_unique<IntervalCell>(
                                                       m_group, m_configuration, std::move(start), std::move(end));
        ParseCommonAttrs(node, interval);
        return interval;
      }
    }
  }
  wxXmlNode *child = node->GetChildren();
  child = SkipWhitespaceNode(child);

  auto name = HandleNullPointer(ParseTag(child, false, depth));
  child = GetNextTag(child);
  auto arg = HandleNullPointer(ParseTag(child, false, depth));

  auto fun = std::make_unique<FunCell>(m_group, m_configuration,
                                       std::move(name), std::move(arg));
  fun->SetType(m_ParserStyle);

  ParseCommonAttrs(node, fun);
  if (fun->ToString().Contains(")("))
    fun->SetToolTip(_("If this isn't a function returning a lambda() "
                      "expression a multiplication sign (*) between closing "
                      "and opening parenthesis is missing here."));
  return fun;
}

std::unique_ptr<Cell> MathParser::ParseText(wxXmlNode *node, TextStyle style, int WXUNUSED(depth)) {
  wxString str;
  CellListBuilder<TextCell> tree;
  if ((node != nullptr) && ((str = node->GetContent()) != wxEmptyString)) {
    str.Replace(wxS("-"), wxS("\u2212")); // unicode minus sign

    wxStringTokenizer lines(str, wxS('\n'));
    while (lines.HasMoreTokens()) {
      std::unique_ptr<TextCell> cell;
      wxString value = lines.GetNextToken();
      if (style == TS_NUMBER) {
        if (value.Length() >= 20)
          cell =
            std::make_unique<LongNumberCell>(m_group, m_configuration, value);
        else
          cell = std::make_unique<TextCell>(m_group, m_configuration, value,
                                            style);
      } else if ((style == TS_LABEL) || (style == TS_USERLABEL) ||
                 (style == TS_MAIN_PROMPT) || (style == TS_OTHER_PROMPT))
        cell =
          std::make_unique<LabelCell>(m_group, m_configuration, value, style);
      else
        cell =
          std::make_unique<TextCell>(m_group, m_configuration, value, style);

      switch (style) {
      case TS_ERROR:
        cell->SetType(MC_TYPE_ERROR);
        break;

      case TS_WARNING:
        cell->SetType(MC_TYPE_WARNING);
        break;

      case TS_LABEL:
      case TS_USERLABEL:
        cell->SetType(MC_TYPE_LABEL);
        break;

      default:
        cell->SetType(m_ParserStyle);
      }
      cell->SetStyle(style);
      cell->SetHighlight(m_highlight, m_highlightColor);
      if (tree)
        cell->ForceBreakLine(true);
      tree.Append(std::move(cell));
    }
  }

  if (!tree)
    tree.Append(std::make_unique<TextCell>(m_group, m_configuration));

  std::unique_ptr<TextCell> head = std::move(tree);
  ParseCommonAttrs(node, head);
  return head;
}

void MathParser::ParseCommonAttrs(wxXmlNode *node, Cell *cell) {
  if (cell == nullptr)
    return;
  if (node == nullptr)
    return;

  // One pass over the attributes, by reference: this runs for every cell
  // Maxima sends, and looking each attribute up by name (plus copying every
  // name and value) cost as much as building the cell itself.
  for (const wxXmlAttribute *attr = node->GetAttributes(); attr;
       attr = attr->GetNext()) {
    const wxString &name = attr->GetName();
    const wxString &value = attr->GetValue();
    if (name == wxS("uuid")) {
      cell->SetUUID(value);
      continue;
    }
    if (name == wxS("breakline")) {
      if (value == wxS("true"))
        cell->ForceBreakLine(true);
    } else if (name == wxS("altCopy"))
      cell->SetAltCopyText(value);
    else if (name == wxS("tooltip")) {
      if (!value.empty())
        cell->SetToolTip(value);
    }
    if (!m_knownAttributes.contains(name) &&
        !name.StartsWith(wxS("question")) &&
        !name.StartsWith(wxS("answer")) &&
        !name.StartsWith(wxS("gnuplot")))
      cell->AddExtraAttribute(name, value);
  }
}

void MathParser::ParseCommonGroupCellAttrs(
                                           wxXmlNode *node, const std::unique_ptr<GroupCell> &group) {
  if (!group || !node)
    return;

  if (node->GetAttribute(wxS("hideToolTip")) == wxS("true"))
    group->SetSuppressTooltipMarker(true);

  ParseCommonAttrs(node, group.get());
}

std::unique_ptr<Cell> MathParser::ParseCharCode(wxXmlNode *node, int WXUNUSED(depth)) {
  auto cell = std::make_unique<TextCell>(m_group, m_configuration);
  wxString str;
  if ((node != nullptr) && ((str = node->GetNodeContent()) != wxEmptyString)) {
    wxLongLong_t code;
    if (str.ToLongLong(&code)) {
      // Unicode ends at 0x10FFFF, and the surrogates aren't characters.
      if ((code > 0) && (code <= 0x10FFFF) && ((code < 0xD800) || (code > 0xDFFF)))
        str = wxString(wxUniChar(static_cast<long>(code)));
      else
        str = wxString(wxUniChar(0xFFFD)); // The replacement character
    }
    cell->SetValue(str);
    cell->SetType(m_ParserStyle);
    cell->SetStyle(TS_MATH);
    cell->SetHighlight(m_highlight, m_highlightColor);
  }
  ParseCommonAttrs(node, cell);
  return cell;
}

std::unique_ptr<Cell> MathParser::ParseSqrtTag(wxXmlNode *node, int depth) {
  wxXmlNode *child = node->GetChildren();
  child = SkipWhitespaceNode(child);

  auto inner = HandleNullPointer(ParseTag(child, true, depth));
  auto cell =
    std::make_unique<SqrtCell>(m_group, m_configuration, std::move(inner));
  cell->SetType(m_ParserStyle);
  cell->SetHighlight(m_highlight, m_highlightColor);
  ParseCommonAttrs(node, cell);
  return cell;
}

std::unique_ptr<Cell> MathParser::ParseAbsTag(wxXmlNode *node, int depth) {
  wxXmlNode *child = node->GetChildren();
  child = SkipWhitespaceNode(child);
  auto inner = HandleNullPointer(ParseTag(child, true, depth));

  auto cell =
    std::make_unique<AbsCell>(m_group, m_configuration, std::move(inner));
  cell->SetType(m_ParserStyle);
  cell->SetHighlight(m_highlight, m_highlightColor);
  ParseCommonAttrs(node, cell);
  return cell;
}

std::unique_ptr<Cell> MathParser::ParseConjugateTag(wxXmlNode *node, int depth) {
  wxXmlNode *child = node->GetChildren();
  child = SkipWhitespaceNode(child);
  auto inner = HandleNullPointer(ParseTag(child, true, depth));

  auto cell = std::make_unique<ConjugateCell>(m_group, m_configuration,
                                              std::move(inner));
  cell->SetType(m_ParserStyle);
  cell->SetHighlight(m_highlight, m_highlightColor);
  ParseCommonAttrs(node, cell);
  return cell;
}

std::unique_ptr<Cell> MathParser::ParseParenTag(wxXmlNode *node, int depth) {
  wxXmlNode *child = node->GetChildren();
  child = SkipWhitespaceNode(child);
  // No special Handling for nullptr args here: They are completely legal
  // here as they just indicate an empty parenthesis.
  auto inner = ParseTag(child, true, depth);
  auto cell =
    std::make_unique<ParenCell>(m_group, m_configuration, std::move(inner));
  cell->SetType(m_ParserStyle);
  cell->SetHighlight(m_highlight, m_highlightColor);
  cell->SetStyle(TS_VARIABLE);
  if (node->GetAttribute(wxS("print")) == wxS("no"))
    cell->SetPrint(false);
  ParseCommonAttrs(node, cell);
  return cell;
}

std::unique_ptr<Cell> MathParser::ParseLimitTag(wxXmlNode *node, int depth) {
  wxXmlNode *child = node->GetChildren();
  child = SkipWhitespaceNode(child);
  auto name = HandleNullPointer(ParseTag(child, false, depth));
  child = GetNextTag(child);
  auto under = HandleNullPointer(ParseTag(child, false, depth));
  child = GetNextTag(child);
  auto base = HandleNullPointer(ParseTag(child, false, depth));

  auto limit =
    std::make_unique<LimitCell>(m_group, m_configuration, std::move(base),
                                std::move(under), std::move(name));
  limit->SetType(m_ParserStyle);
  ParseCommonAttrs(node, limit);
  return limit;
}

std::unique_ptr<Cell> MathParser::ParseSumTag(wxXmlNode *node, int depth) {
  wxXmlNode *child = node->GetChildren();
  child = SkipWhitespaceNode(child);
  wxString type = node->GetAttribute(wxS("type"), wxS("sum"));

  auto under = HandleNullPointer(ParseTag(child, false, depth));
  child = GetNextTag(child);
  std::unique_ptr<Cell> over;
  if ((type != wxS("lsum")) && (type != wxS("lprod")))
    over = HandleNullPointer(ParseTag(child, false, depth));
  child = GetNextTag(child);
  auto base = HandleNullPointer(ParseTag(child, false, depth));

  std::unique_ptr<Cell> sum;
  if ((type == wxS("prod")) || (type == wxS("lprod")))
    sum = std::make_unique<ProductCell>(m_group, m_configuration,
                                    std::move(under), std::move(over),
                                    std::move(base));
  else
    sum = std::make_unique<SumCell>(m_group, m_configuration,
                                    std::move(under), std::move(over),
                                    std::move(base));
  sum->SetHighlight(m_highlight, m_highlightColor);
  sum->SetType(m_ParserStyle);
  sum->SetStyle(TS_VARIABLE);
  // GH #1536: wxxml-sum (wxMathML.lisp) already decided, from the real
  // Maxima expression, whether the summand needs disambiguating parens
  // (default true so an <sm> tag from before this attribute existed, e.g.
  // an old cached wxMathML.lisp or a document saved by an older wxMaxima,
  // keeps the previous always-parenthesize behavior). ProductCell is a
  // SumCell, so this cast is valid for both branches above.
  bool needsParen =
    node->GetAttribute(wxS("needsparen"), wxS("true")) != wxS("false");
  static_cast<SumCell *>(sum.get())->NeedsParen(needsParen);
  ParseCommonAttrs(node, sum);
  return sum;
}

std::unique_ptr<Cell> MathParser::ParseIntTag(wxXmlNode *node, int depth) {
  std::unique_ptr<IntCell> in;
  wxXmlNode *child = node->GetChildren();
  child = SkipWhitespaceNode(child);

  wxString definiteAtt = node->GetAttribute(wxS("def"), wxS("true"));
  if (definiteAtt != wxS("true")) {
    // An Indefinite Integral
    auto base = HandleNullPointer(ParseTag(child, false, depth));
    child = GetNextTag(child);
    auto var = HandleNullPointer(ParseTag(child, true, depth));
    in = std::make_unique<IntCell>(m_group, m_configuration, std::move(base),
                                   std::move(var));
  } else {
    // A Definite Integral
    auto under = HandleNullPointer(ParseTag(child, false, depth));
    child = GetNextTag(child);
    auto over = HandleNullPointer(ParseTag(child, false, depth));
    child = GetNextTag(child);
    auto base = HandleNullPointer(ParseTag(child, false, depth));
    child = GetNextTag(child);
    auto var = HandleNullPointer(ParseTag(child, true, depth));

    in = std::make_unique<IntCell>(m_group, m_configuration, std::move(base),
                                   std::move(under), std::move(over),
                                   std::move(var));
    in->SetIntStyle(IntCell::INT_DEF);
  }
  in->SetType(m_ParserStyle);
  in->SetHighlight(m_highlight, m_highlightColor);
  ParseCommonAttrs(node, in);
  return in;
}

std::unique_ptr<Cell> MathParser::ParseTableTag(wxXmlNode *node, int depth) {
  auto matrix = std::make_unique<MatrCell>(m_group, m_configuration);
  matrix->SetHighlight(m_highlight, m_highlightColor);

  if (node->GetAttribute(wxS("special"), wxS("false")) == wxS("true"))
    matrix->SetSpecialFlag(true);
  if (node->GetAttribute(wxS("inference"), wxS("false")) == wxS("true")) {
    matrix->SetInferenceFlag(true);
    matrix->SetSpecialFlag(true);
  }
  if (node->GetAttribute(wxS("colnames"), wxS("false")) == wxS("true"))
    matrix->ColNames(true);
  if (node->GetAttribute(wxS("rownames"), wxS("false")) == wxS("true"))
    matrix->RowNames(true);
  // How to show this matrix if it doesn't fit the window (wx_matrix()'s
  // oversized option). An unknown value, e.g. from a newer wxMaxima, is
  // ignored, leaving the matrix to follow the configuration.
  matrix->SetOversizedMode(
    MatrCell::OversizedModeFromName(node->GetAttribute(wxS("oversized"))));
  // wx_matrix()'s banding option; without it, or with a value this version
  // doesn't know, only a matrix too large for the window is banded.
  {
    const wxString banding = node->GetAttribute(wxS("banding"));
    if (banding == wxS("true"))
      matrix->SetBanding(true);
    else if (banding == wxS("false"))
      matrix->SetBanding(false);
  }
  // wx_matrix()'s wrap option: wrap=false never wraps long strings.
  if (node->GetAttribute(wxS("wrapstrings")) == wxS("false"))
    matrix->SetWrapStrings(false);
  if (node->GetAttribute(wxS("bracketParens")) == wxS("true"))
    matrix->BracketParens();
  else if (node->GetAttribute(wxS("angledParens")) == wxS("true"))
    matrix->AngledParens();
  else if (node->GetAttribute(wxS("straightParens")) == wxS("true"))
    matrix->StraightParens();
  else if ((node->GetAttribute(wxS("noneParens")) != wxS("true")) &&
           (node->GetAttribute(wxS("roundedParens"), wxS("true")) == wxS("true")))
    matrix->RoundedParens();
  else
    matrix->NoParens();

  wxXmlNode *rows = SkipWhitespaceNode(node->GetChildren());
  while (rows) {
    matrix->NewRow();
    wxXmlNode *cells = SkipWhitespaceNode(rows->GetChildren());
    while (cells) {
      matrix->NewColumn();
      matrix->AddNewCell(HandleNullPointer(ParseTag(cells, false, depth)));
      cells = GetNextTag(cells);
    }
    rows = GetNextTag(rows);
  }
  matrix->SetType(m_ParserStyle);
  matrix->SetStyle(TS_VARIABLE);
  matrix->SetDimension();
  ParseCommonAttrs(node, matrix);
  return matrix;
}

std::unique_ptr<GroupCell> MathParser::CreateTreeFromXMLNode(wxXmlNode *xmlcells) {
  CellListBuilder<GroupCell> tree;
  if (xmlcells)
    xmlcells = xmlcells->GetChildren();

  for (; xmlcells; xmlcells = xmlcells->GetNext()) {
    // The files a self-contained document carries (see
    // Format::CellsToXMLDocument()) are no cells. The AttachmentSource the
    // caller made from them is what reads them.
    if ((xmlcells->GetType() == wxXML_ELEMENT_NODE) &&
        (xmlcells->GetName() == wxS("attachments")))
      continue;
    if (xmlcells->GetType() != wxXML_TEXT_NODE) {
      tree.DynamicAppend(ParseTag(xmlcells, false));
    }
  }
  return tree.TakeHead();
}

std::unique_ptr<Cell> MathParser::ParseTag(wxXmlNode *node, bool all, int depth) {
  CellListBuilder<> tree;
  bool gotInvalid = false;

  if (depth > 250) {
    auto tmp = std::make_unique<VisiblyInvalidCell>(
                                                    m_group, m_configuration,
                                                    wxString(_("XML nesting limit exceeded")));
    return tmp;
  }

  Cell *last = nullptr;

  node = SkipWhitespaceNode(node);
  for (; node; node = GetNextTag(node)) {
    const auto &tagName = node->GetName();
    tree.ClearLastAppended();
    if (node->GetType() == wxXML_ELEMENT_NODE) {
      // Parse XML tags. The only other type of element we recognize are text
      // nodes.

      // find(), not operator[]: that would add every unknown tag to the
      // shared table.
      const auto function = m_innerTags.find(tagName);
      if ((function != m_innerTags.end()) && function->second)
        tree.Append(std::invoke(function->second, this, node, depth + 1));

      if (false)
        if (!tree.GetLastAppended() && node->GetChildren())
          tree.Append(ParseTag(node->GetChildren(), true, depth + 1));

      if (!tree.GetLastAppended() &&
          (node->GetAttribute(wxS("listdelim")) != wxS("true"))) {
        auto tmp = std::make_unique<VisiblyInvalidCell>(
                                                        m_group, m_configuration,
                                                        wxString::Format(_("Encountered an unknown XML tag: <%s>"), tagName));
        tree.Append(std::move(tmp));
        gotInvalid = true;
      }

      if (tree.GetLastAppended())
        ParseCommonAttrs(node, tree.GetLastAppended());

      // Inside wxcolor()/box(..., highlight) every cell is coloured, also
      // the containers whose parser forgot to say so (a FunCell, an
      // ExptCell, ...). A cell that is coloured already came from an inner
      // wxcolor(), whose colour wins.
      if (m_highlight && tree.GetLastAppended() &&
          !tree.GetLastAppended()->GetHighlight())
        tree.GetLastAppended()->SetHighlight(true, m_highlightColor);

      // If our current cell begins with a minus and the last cell is a
      // multiplication sign we must not hide that sign.
      if ((last) && (tree.GetLastAppended())) {
        wxString currentString = tree.GetLastAppended()->ToString();
        if (currentString.StartsWith(wxS("-")) ||
            currentString.StartsWith(wxS("\u2212")))
          last->SetHidableMultSign(false);
      }
      last = tree.GetLastAppended();
    } else {
      // We didn't get a tag but got a text cell => Parse the text.
      tree.Append(ParseText(node, TS_MATH, depth + 1));
    }

    if (gotInvalid && !all) {
      // Tell the user we ran into problems - but never with a modal dialog
      // from inside the parse: we may be sitting under a Maxima socket event
      // handler, and a modal box would pump the event queue, letting further
      // incoming data re-enter this (stateful: SetGroup) parser mid-parse.
      // Defer the box past the current handler and coalesce bursts of invalid
      // tags (a corrupt stream would otherwise queue one box per chunk) into
      // a single dialog; every occurrence is still wxLogMessage()d.
      wxString msg;
      msg = tree.GetLastAppended()->ToString();
      if (!msg.empty()) {
        wxLogMessage(_("Invalid XML: %s"), msg);
        static bool warningPending = false;
        if (wxTheApp && !warningPending) {
          warningPending = true;
          wxTheApp->CallAfter([msg = std::move(msg)]{
            LoggingMessageBox(msg, _("Warning"), wxOK | wxICON_WARNING);
            // Cleared only after the box closes: warnings arriving while it
            // is open (its modal loop pumps queued CallAfters) stay coalesced
            // instead of stacking a second box on top of it.
            warningPending = false;
          });
        }
        gotInvalid = false;
      }
    }

    if (!all)
      break;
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

std::unique_ptr<Cell> MathParser::ParseLine(wxString s, CellType style) {
  m_ParserStyle = style;
  m_FracStyle = FracCell::FC_NORMAL;
  m_highlight = false;
  m_highlightColor.clear();
  std::unique_ptr<Cell> cell;

  size_t showLength;

  switch (m_configuration->ShowLength()) {
  case 0:
    showLength = 6000;
    break;
  case 1:
    showLength = 20000;
    break;
  case 2:
    showLength = 250000;
    break;
  case 3:
    showLength = 0;
    break;
  default:
    showLength = 50000;
  }

  m_graphRegex.Replace(&s, wxS("\uFFFD"));

  if ((s.Length() < showLength) || (showLength == 0)) {
    wxXmlDocument xml;

    wxStringInputStream xmlStream(s);

    {
      wxLogNull suppressErrorMessages;
#if wxCHECK_VERSION(3, 3, 0)
      xml.Load(xmlStream, wxXMLDOC_KEEP_WHITESPACE_NODES);
#else
      xml.Load(xmlStream, wxS("UTF-8"), wxXMLDOC_KEEP_WHITESPACE_NODES);
#endif
    }

    wxXmlNode *doc = xml.GetRoot();

    if (doc != nullptr)
      cell = ParseTag(doc->GetChildren(), true, 0);
  } else {
    cell = std::make_unique<TextCell>(m_group, m_configuration,
                                      _("(Invalid XML from maxima)"),
                                      TS_WARNING);
    cell->ForceBreakLine(true);
  }
  return cell;
}

std::unique_ptr<Cell> MathParser::ParseLine(const wxXmlDocument &xml, CellType style) {
  m_ParserStyle = style;
  m_FracStyle = FracCell::FC_NORMAL;
  m_highlight = false;
  m_highlightColor.clear();
  std::unique_ptr<Cell> cell;

  wxXmlNode *doc = xml.GetRoot();
  if (doc != nullptr)
    {
      auto child = doc->GetChildren();
      cell = ParseTag(child, true, 0);
    }
  return cell;
}

wxRegEx MathParser::m_graphRegex(wxS("[[:cntrl:]]"));
MathParser::MathCellFunctionHash MathParser::m_innerTags;
MathParser::GroupCellFunctionHash MathParser::m_groupTags;
std::unordered_set<wxString, wxStringHash> MathParser::m_knownAttributes;
