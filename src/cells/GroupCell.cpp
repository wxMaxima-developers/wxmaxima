// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C) 2008-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2008-2009 Ziga Lenarcic <zigalenarcic@users.sourceforge.net>
//            (C) 2012 Doug Ilijev <doug.ilijev@gmail.com>
//            (C) 2014-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file defines the class GroupCell

  GroupCell is the Cell type that bundles user input with eventual images or
  output from maxima that belongs to it.
*/

#include "../precomp.h"
#include <algorithm>
#include <string>
#include <memory>
#include <set>
#include <utility>
#include "GroupCell.h"
#include "DrawListLines.h"
#include "ApngReader.h"
#include "GnuplotPdf.h"
#include "GnuplotProgram.h"
#include "AnimationCell.h"
#include "AttachmentCell.h"
#include "CellImpl.h"
#include "CellList.h"
#include "CellPointers.h"
#include "ImgCell.h"
#include "LabelCell.h"
#include "MarkDown.h"
#include "TextCell.h"
#include "TypstMarkup.h"
#include <wx/clipbrd.h>
#include <wx/scrolwin.h>
#include <wx/log.h>
#include <wx/string.h>
#include <wx/config.h>
#include <clocale>

#define EMPTY_INPUT_LABEL wxS(" -->  ")

GroupCell::GroupCell(Configuration *config, GroupType groupType,
                     const wxString &initString)
  : Cell(this, config), m_groupType(groupType) {
  m_mathFontSize = m_configuration->GetMathFontSize();
  ForceBreakLine();
  m_type = MC_TYPE_GROUP;

  // set up cell depending on groupType, so we have a working cell
  if (groupType != GC_TYPE_PAGEBREAK) {
    if (groupType == GC_TYPE_CODE)
      m_inputLabel =
        std::make_unique<LabelCell>(this, m_configuration, EMPTY_INPUT_LABEL);
    else
      m_inputLabel = std::make_unique<TextCell>(this, m_configuration, wxS(""));

    m_inputLabel->SetType(MC_TYPE_MAIN_PROMPT);
  }

  std::unique_ptr<EditorCell> editor = EditorCell::Create(
    this, m_configuration,
    (groupType == GC_TYPE_CODE) ? MC_TYPE_INPUT : MC_TYPE_TEXT, initString);
  AppendInput(std::move(editor));

  SetGroupType(groupType);

  // when creating an image cell, if a string is provided
  // it loads an image (without deleting it)
  if ((groupType == GC_TYPE_IMAGE) && (initString.Length() > 0)) {
    std::unique_ptr<Cell> ic;
    // An animated PNG looks like a still PNG to wxImage, which shows only
    // its default image: ask the APNG reader first.
    std::vector<wxm::ApngFrame> apngFrames;
    if (wxm::IsApngFile(initString))
      apngFrames = wxm::ReadApngFile(initString);
    if (apngFrames.size() > 1) {
      int delayMs = 100;
      const auto frames = wxm::EqualDelayFrames(apngFrames, delayMs);
      ic = std::make_unique<AnimationCell>(this, m_configuration, frames,
                                           1000.0 / std::max(delayMs, 1));
    } else if (wxImage::GetImageCount(initString) < 2) {
      ic = std::make_unique<ImgCell>(
                                     this, m_configuration, initString,
                                     AttachmentSource(), false);

      // Since this is the (only?) place where an ImgCell is constructed when
      // the user manually inserts an image file (not loaded from zip or gnuplot
      // tempfile), set the filename such that reloading the file later is
      // possible.
      static_cast<ImgCell &>(*ic).SetOrigImageFile(initString);
    } else
      ic = std::make_unique<AnimationCell>(this, m_configuration, initString,
                                           false);
    AppendOutput(std::move(ic));
  }
}

GroupCell::GroupCell(GroupCell *WXUNUSED(group), GroupCell const &cell)
  : GroupCell::GroupCell(cell) {}

GroupCell::GroupCell(GroupCell const &cell)
  : GroupCell(cell.m_configuration, cell.m_groupType) {
  CopyCommonData(cell);
  if (cell.m_inputLabel)
    SetInput(cell.m_inputLabel->CopyList(this));
  if (cell.m_output)
    SetOutput(cell.m_output->CopyList(this));
  if (cell.m_hiddenTree) {
    m_hiddenTree =
      static_unique_ptr_cast<GroupCell>(Cell::CopyList(this, cell.m_hiddenTree.get()));
    m_hiddenTree->SetHiddenTreeParent(this);
  }
  m_knownAnswers = cell.m_knownAnswers;
  m_numberedAnswersCount = cell.m_numberedAnswersCount;
  SetAutoAnswer(cell.m_autoAnswer);
  // The right-click menu's "hide tooltip marker", saved with the cell
  m_suppressTooltipMarker = cell.m_suppressTooltipMarker;
}

DEFINE_CELL(GroupCell)

void GroupCell::SetGroupType(GroupType groupType) {
  CellType type = MC_TYPE_DEFAULT;
  switch (groupType) {
  case GC_TYPE_CODE:
    type = MC_TYPE_INPUT;
    break;
  case GC_TYPE_TEXT:
    type = MC_TYPE_TEXT;
    break;
  case GC_TYPE_TITLE:
    type = MC_TYPE_TITLE;
    break;
  case GC_TYPE_SECTION:
    type = MC_TYPE_SECTION;
    break;
  case GC_TYPE_SUBSECTION:
    type = MC_TYPE_SUBSECTION;
    break;
  case GC_TYPE_SUBSUBSECTION:
    type = MC_TYPE_SUBSUBSECTION;
    break;
  case GC_TYPE_HEADING5:
    type = MC_TYPE_HEADING5;
    break;
  case GC_TYPE_HEADING6:
    type = MC_TYPE_HEADING6;
    break;
  case GC_TYPE_IMAGE:
    type = MC_TYPE_IMAGE;
    break;
  case GC_TYPE_ATTACHMENT:
    // The caption is ordinary text
    type = MC_TYPE_TEXT;
    break;
  default:
    break;
  }
  // Note: a live conversion across the code<->prose boundary would leave the
  // editable as the "wrong" EditorCell subclass here. That never happens,
  // though: cell-type conversion goes through Worksheet::SetCellStyle, which
  // builds a fresh GroupCell of the target type (so its editable is the right
  // subclass from EditorCell::Create) and records undo. SetGroupType only runs
  // at construction, where the editable was just made to match.
  if (GetEditable())
    GetEditable()->SetType(type);
  if (GetPrompt()) {
    if (groupType == GC_TYPE_CODE)
      GetPrompt()->SetType(MC_TYPE_MAIN_PROMPT);
    else
      GetPrompt()->SetType(type);
  }
  m_groupType = groupType;
  ResetSize();
}

std::unique_ptr<GroupCell> GroupCell::CopyList() const {
  GroupCell parent(m_configuration, GC_TYPE_CODE);
  auto copy = Cell::CopyList(&parent);
  return static_unique_ptr_cast<GroupCell>(std::move(copy));
}

bool GroupCell::Empty() const {
  return (
          // No next cell
          (!GetNext()) &&
          // This cell at maximum contains a prompt.
          (ToString().Length() < 6));
}

void GroupCell::ResetInputLabel() {
  if (m_groupType == GC_TYPE_CODE) {
    if (m_inputLabel)
      m_inputLabel->SetValue(EMPTY_INPUT_LABEL);
  }
}

void GroupCell::ResetInputLabelList() {
  for (auto &tmp : OnList(this)) {
    tmp.ResetInputLabel();
    // also reset input labels in the folded cells
    if (tmp.IsFoldable() && (tmp.m_hiddenTree))
      tmp.m_hiddenTree->ResetInputLabelList();
  }
}

bool GroupCell::IsFoldable() const {
  return ((m_groupType == GC_TYPE_SECTION) || (m_groupType == GC_TYPE_TITLE) ||
          (m_groupType == GC_TYPE_SUBSECTION) ||
          (m_groupType == GC_TYPE_SUBSUBSECTION) ||
          (m_groupType == GC_TYPE_HEADING5) ||
          (m_groupType == GC_TYPE_HEADING6));
}

GroupCell::~GroupCell() = default;

const wxString &GroupCell::GetAnswer(size_t answer) const {
  if ((!m_autoAnswer) && (!m_configuration->OfferKnownAnswers()))
    return wxm::emptyString;

  if (answer > 0 && answer <= m_knownAnswers.size())
    return m_knownAnswers[answer - 1].second;
  return wxm::emptyString;
}

const wxString &GroupCell::GetAnswer(const wxString &question) const {
  if ((!m_autoAnswer) && (!m_configuration->OfferKnownAnswers()))
    return wxm::emptyString;

  for (auto const &[q, a] : m_knownAnswers) {
    if (q == question)
      return a;
  }

  return GetAnswer(++m_numberedAnswersCount);
}

void GroupCell::SetAutoAnswer(bool autoAnswer) {
  m_autoAnswer = autoAnswer;
  if (GetEditable())
    GetEditable()->AutoAnswer(autoAnswer);
}

void GroupCell::MarkNeedsRecalculate() {
  if (!m_cellsAppended) {
    m_cellsAppended = true;
    m_configuration->RequestRecalculate(this);
  }
}

void GroupCell::SetAnswer(const wxString &question, const wxString &answer) {
  if (!answer.empty()) {
    for (auto &[q, a] : m_knownAnswers) {
      if (q == question) {
        a = answer;
        return;
      }
    }
    m_knownAnswers.emplace_back(question, answer);
  }
}

void GroupCell::ForgetAnswers() {
  m_knownAnswers.clear();
  m_numberedAnswersCount = 0;
}

GroupCell *GroupCell::GetLastWorkingGroup() const {
  return m_documentCellPointers->GetLastWorkingGroup();
}

wxString GroupCell::TexEscapeOutputCell(wxString Input) {
  Input.Replace(wxS("#"), wxS("\\#"));
  return (Input);
}

void GroupCell::SetInput(std::unique_ptr<Cell> &&input) {
  if (!input)
    return;
  m_inputLabel = std::move(input);
  m_updateConfusableCharWarnings = true;
  InputHeightChanged();
}

void GroupCell::AppendInput(std::unique_ptr<Cell> &&cell) {
  if (!m_inputLabel) {
    m_inputLabel = std::move(cell);
  } else {
    if (m_inputLabel->GetNext() == nullptr)
      CellList::AppendCell(m_inputLabel, std::move(cell));
    else if (m_inputLabel->GetNext()->GetValue().Length() == 0) {
      // AppendCell is needed due to its side effect of doing
      // m_group->ResetSize_Recursively. Perhaps we can decide that SetNext alone could do
      // something like that, as long as it wouldn't cause quadratic behavior.
      CellList::SetNext(m_inputLabel.get(), nullptr);
      CellList::AppendCell(m_inputLabel, std::move(cell));
    } else {
      AppendOutput(std::move(cell));
      Cell::Hide(false);
    }
  }
  m_updateConfusableCharWarnings = true;
  InputHeightChanged();
}

void GroupCell::SetOutput(std::unique_ptr<Cell> &&output) {
  m_documentCellPointers->ClearAnswerCellIfInGroup(this);

  m_output.reset();
  AppendOutput(std::move(output));
}

void GroupCell::RemoveOutput() {
  if (!m_output)
    return;
  m_numberedAnswersCount = 0;
  // If there is nothing to do we can skip the rest of this action.

  m_documentCellPointers->ClearAnswerCellIfInGroup(this);

  if (!OutputIsContent())
    m_output.reset();

  // No output left to suppress: drop any stale placeholder.
  m_layoutSuppressed = false;
  m_layoutSuppressedNotice.reset();

  m_documentCellPointers->GetErrorList().Remove(this);
  // Calculate the new cell height.

  m_height = m_inputHeight;
  if (m_inputLabel)
    m_width = m_inputLabel->SumOfWidths();
  else
    m_width = 50;

  // Move all cells that follow the current one up by the amount this cell has
  // shrunk.
  UpdateCellsInGroup();

  m_updateConfusableCharWarnings = true;
  ResetSize_Recursively();
  if (m_configuration)
    m_configuration->RequestAdjustWorksheetSize();
}

void GroupCell::RemoveCodeOutput() {
  if (m_groupType == GC_TYPE_CODE)
    RemoveOutput();
  // A folded heading is copied together with the cells it hides.
  for (auto &folded : OnList(m_hiddenTree.get()))
    folded.RemoveCodeOutput();
}

void GroupCell::AppendOutput(std::unique_ptr<Cell> &&cell) {
  wxASSERT_MSG(cell, _("Bug: Trying to append NULL to a group cell."));
  if (!cell)
    return;
  // Only walks the cells that are new
  Cell *const newLast = cell->last();
  // The output is this group's, whichever group it was made for: the
  // worksheet looks a selected cell's group up to know where to draw its
  // highlight.
  cell->SetGroupList(this);
  if (!m_output) {
    m_output = std::move(cell);
    UpdateCellsInGroup();

    auto *input = GetEditable();
    if (m_groupType == GC_TYPE_CODE && input)
      input->ContainsChanges(false);
  } else {
    // A command printing line after line used to make every step here walk
    // or re-measure the whole output so far, which made a long output
    // quadratically slow (GH #2594); none of them does now.
    //
    // The end of the output is where the last append ended, unless the
    // output has been changed some other way since.
    Cell *previousLast = m_lastAppendedOutput;
    if (!previousLast || previousLast->GetNext() ||
        (previousLast->GetGroup() != this))
      previousLast = m_output->last();
    // Only the new cells are counted, instead of the whole output again
    // (UpdateCellsInGroup()).
    m_cellsInGroup += cell->CellsInListRecursive();
    // Not CellList::AppendCell(): that resets the size of every cell in this
    // group, so all of them would be measured again. The new cells have no
    // size yet anyway, and of the old ones only the last can depend on its
    // successor (a text cell's padding does).
    CellList::SetNext(previousLast, std::move(cell));
    previousLast->ResetSize();
    ResetSize();
  }
  m_lastAppendedOutput = newLast;

  // The output changed: re-attempt its layout and drop any stale "layout
  // suppressed" placeholder.
  m_layoutSuppressed = false;
  m_layoutSuppressedNotice.reset();

  m_updateConfusableCharWarnings = true;
  MarkNeedsRecalculate();
  if (m_configuration)
    m_configuration->RequestAdjustWorksheetSize();
}

void GroupCell::UpdateConfusableCharWarnings() {
  ClearToolTip();

  wxString output;
  if (GetOutput())
    output += GetOutput()->VariablesAndFunctionsList();
  // Extract all variable and command names from the cell including input and
  // output
  std::set<wxString> names;

  if (GetEditable())
    for (auto const &tok :
           MaximaTokenizer(output, m_configuration, GetEditable()->GetAllTokens())
           .PopTokens())
      if ((tok.GetTextStyle() == TS_CODE_VARIABLE) ||
          (tok.GetTextStyle() == TS_CODE_FUNCTION))
        names.insert(tok.GetText());

  // For each name look up what it becomes if one character is exchanged for its
  // lookalike. Comparing all names with each other instead takes a second for
  // 1000 names, each time the cell has changed.
  // The pairs already reported, as "first\nsecond" in alphabetical order. Not
  // std::pairs of strings: ordering those compares pointers (see AGENTS.md).
  std::set<wxString> warnedAbout;
  const auto warnIfInUse = [&](const wxString &name, wxUniChar from, wxUniChar to) {
    if (name.Find(from) == wxNOT_FOUND)
      return;
    wxString lookalike = name;
    lookalike.Replace(from, to);
    // Exchanging the characters the other way round finds the same pair again.
    if (names.contains(lookalike) &&
        warnedAbout.insert((name < lookalike) ? name + wxS("\n") + lookalike
                                              : lookalike + wxS("\n") + name).second)
      AddToolTip(_("Warning: Lookalike chars: ") + name + wxS(" \u2260 ") + lookalike);
  };
  for (const wxString &name : names)
    for (wxString::const_iterator it = m_lookalikeChars.begin();
         it != m_lookalikeChars.end(); ++it) {
      const wxUniChar ch1 = *it++;
      wxASSERT(it != m_lookalikeChars.end());
      const wxUniChar ch2 = *it;
      warnIfInUse(name, ch1, ch2);
      warnIfInUse(name, ch2, ch1);
    }
  m_updateConfusableCharWarnings = false;
}

bool GroupCell::Recalculate() const {
  AFontSize fontSize = m_fontSize.IsValid() ? m_fontSize : m_configuration->GetDefaultFontSize();
  bool retval = NeedsRecalculation(fontSize);

  if (retval == true) {
    Cell::Recalculate(fontSize);
    m_cellsAppended = false;
    if (m_groupType == GC_TYPE_PAGEBREAK) {
      m_width = m_configuration->GetCellBracketWidth();
      m_height = Scale_Px(2);
      m_center = Scale_Px(1);
    }
    else {
      RecalculateInput();
      RecalculateOutput();
      m_height = m_outputRect.GetHeight() + m_inputHeight;
    }
    Cell::Recalculate(fontSize);
    m_cellsAppended = false;

    // Force child repositioning since size or content changed
    SetCurrentPoint(m_currentPoint);
  }
  // Move all cells that follow the current one down by the amount this cell
  // has grown.
  Reposition();
  m_cellsAppended = false;
  return retval;
}

void GroupCell::InputHeightChanged() {
  const EditorCell *editorCell = GetEditable();
  if (editorCell == nullptr)
    return;

  int oldHeight = m_height;
  int oldCenter = m_center;
  ResetSize();
  RecalculateInput();
  if (m_output != nullptr) {
    m_height += m_outputRect.GetHeight();
    m_outputRect.y = m_currentPoint.y + (m_inputHeight - m_center);
    m_width = std::max(m_width.GetOrElse(0), m_output->GetLineWidth());
  }
  if (m_height != oldHeight || m_center != oldCenter) {
    UpdateYPositionList();
  }
  // Every cell has a configuration; RecalculateInput() already relied on it.
  m_configuration->RequestAdjustWorksheetSize();
}

void GroupCell::OutputHeightChanged() {
  int oldHeight = m_height;
  ResetSize();
  RecalculateOutput();
  m_height = m_outputRect.GetHeight() + m_inputHeight;
  if (m_height != oldHeight) {
    UpdateYPositionList();
  }
  if (m_configuration)
    m_configuration->RequestAdjustWorksheetSize();
}

// Called on resize events
// We need to forget line breaks/breakup cells and
// breakup cells and compute new line breaks
void GroupCell::OnSize() { Recalculate(); }

AFontSize GroupCell::EditorFontSize() const {
  AFontSize fontSize = m_configuration->GetDefaultFontSize();
  if (GetEditable()) {
    fontSize = m_configuration->GetFontSize(GetEditable()->GetTextStyle());
    if (fontSize.IsNull())
      fontSize = m_configuration->GetDefaultFontSize();
  }
  return fontSize;
}

void GroupCell::RecalculateInput() const {
  m_currentPoint.x = m_configuration->GetIndent();

  if (m_inputLabel)
    m_inputLabel->SetCurrentPoint(CalculateLabelPosition());
  if (GetEditable())
    GetEditable()->SetCurrentPoint(CalculateInputPosition());

  // special case
  if (m_groupType == GC_TYPE_PAGEBREAK) {
    m_height = Scale_Px(3);
    m_inputWidth = m_width = m_configuration->GetCellBracketWidth();
    m_inputHeight = m_height = 2;
    m_center = 0;
    return;
  } else {
    m_width = 0;
    m_height = 0;
    m_center = 0;
    m_inputWidth = 0;
    m_inputHeight = 0;

    if ((m_configuration->ShowCodeCells()) || (m_groupType != GC_TYPE_CODE)) {
      if (GetEditable())
        GetEditable()->RecalculateList(EditorFontSize());

      if (m_inputLabel) {
        m_inputLabel->RecalculateTracked(EditorFontSize());
        m_inputWidth = m_width = m_inputLabel->SumOfWidths();

        m_inputHeight = 0;
        int max_line_height = 0;
        int max_line_center = 0;
        bool first = true;
        bool line_height_calculated = false;
        for (const Cell &tmp : OnDrawList(m_inputLabel.get())) {
          if (!first && tmp.BreakLineHere()) {
            m_inputHeight += max_line_height;
            if (m_inputHeight == max_line_height)
              m_center = max_line_center;

            m_inputHeight += m_configuration->GetInterEquationSkip();
            if (tmp.HasBigSkip())
              m_inputHeight += MC_LINE_SKIP;
            max_line_height = 0;
            max_line_center = 0;
            line_height_calculated = false;
          }
          if (!line_height_calculated) {
            max_line_height = tmp.GetHeightList();
            max_line_center = tmp.GetCenterList();
            line_height_calculated = true;
          } else {
            // More than one cell shares this line (e.g. the "(%i1)" prompt label
            // followed by the input EditorCell). The line is as tall as its
            // tallest member, so take the maximum -- otherwise a multi-line
            // EditorCell that follows a single-line label would be ignored and
            // the GroupCell would not grow with its input.
            max_line_height = std::max<int>(max_line_height, tmp.GetHeightList());
            max_line_center = std::max<int>(max_line_center, tmp.GetCenterList());
          }
          first = false;
        }
        m_inputHeight += max_line_height;
        if (m_inputHeight == max_line_height)
          m_center = max_line_center;
      }
      m_height = m_inputHeight;
    } else {
      m_inputHeight = 0;
      m_height = 0;
    }
  }
  if (!m_inputLabel)
    m_center = m_height;
  m_width = m_inputWidth;
}

void GroupCell::RecalculateOutputCells(const Cell *list) const {
  // The list caches are invalidated once for the whole list, not after
  // each cell: see Cell::RecalculateTracked().
  const Cell *lastChanged = nullptr;
  for (const Cell &tmp : OnList(list)) {
    if (tmp.RecalculateTracked(tmp.IsMath() ? m_mathFontSize
                               : m_configuration->GetDefaultFontSize(),
                               false))
      lastChanged = &tmp;
  }
  if (lastChanged)
    list->InvalidateListCachesThrough(lastChanged);
}

void GroupCell::RecalculateOutput() const {
  m_outputRect = wxRect(m_currentPoint.x, m_currentPoint.y + (m_inputHeight - m_center), 0, 0);
  if (IsHidden())
    return;

  if (m_output == nullptr)
    return;

  if (!m_layoutSuppressed) {
    // The following line is a hack, kind of: Without it the first
    // (and only) line of an image that was included using the gui, not maxima
    // (and that therefore doesn't start in a label that per definition breaks
    // a line) later will not trigger the
    //  if (tmp.BreakLineHere())
    // that causes its height to be calculated.
    m_output->ForceBreakLine();

    // Recalculate size of all output cells
    RecalculateOutputCells(m_output.get());

    if (m_configuration->MaxLayoutTime() > 0)
      m_configuration->SetLayoutDeadline(m_configuration->MaxLayoutTime());

    // Breakup cells and break lines (may exit early if deadline fires)
    BreakLines();

    if (m_configuration->MaxLayoutTime() > 0 &&
        m_configuration->IsLayoutCancelled()) {
      // Laying out the real output is too expensive. Don't destroy it (it can
      // still be exported/copied and re-laid-out later) - just flag the group
      // so DisplayedOutput() shows a lightweight placeholder from here on.
      m_layoutSuppressed = true;
    }
    m_configuration->ClearLayoutCancelled();
  }

  // From here on operate on whatever we actually display: the real output, or
  // the placeholder notice if layout was suppressed.
  Cell *const displayed = DisplayedOutput();
  if (displayed == nullptr)
    return;

  // Recalculate size of cells again: Their size might have changed during
  // breaking lines
  RecalculateOutputCells(displayed);

  // Calculate the height of the output. The lines are measured as a whole
  // rather than by asking each line's first cell: that cell may sit inside a
  // cell that is broken into lines, and then knows only the rest of its own
  // list (see DrawListLines.h). UpdateOutputPositions() places the lines by
  // the same measurement, so the two always agree.
  const std::vector<wxm::DrawListLine> lines = wxm::DrawListLines(displayed);
  for (std::size_t i = 0; i < lines.size(); i++) {
    const wxm::DrawListLine &line = lines[i];
    m_width = std::max(m_width.GetOrElse(0), line.width);
    m_outputRect.width = std::max(m_outputRect.width, static_cast<wxCoord>(m_width));
    m_outputRect.height += line.Height();

    if (i > 0)
      m_outputRect.height += m_configuration->GetInterEquationSkip();

    if (line.first->HasBigSkip())
      m_outputRect.height += MC_LINE_SKIP;
  }
}

std::vector<GroupCell::OutputResult> GroupCell::GetOutputResults() const {
  std::vector<OutputResult> results;
  if (IsHidden())
    return results;
  for (Cell &cell : OnList(DisplayedOutput())) {
    if (results.empty() || cell.HasHardLineBreak())
      results.push_back(OutputResult{&cell, &cell});
    else
      results.back().last = &cell;
  }
  std::erase_if(results, [](const OutputResult &result) {
    for (const Cell *cell = result.first; cell; cell = cell->GetNext()) {
      if (!cell->IsHidden() && !cell->ToString().IsEmpty())
        return false;
      if (cell == result.last)
        break;
    }
    return true;
  });
  return results;
}

Cell *GroupCell::DisplayedOutput() const {
  if (!m_layoutSuppressed)
    return m_output.get();

  // Lazily build (and cache) the "layout suppressed" placeholder. This is a
  // deterministic, regenerable cache value, so it is legitimate to create it
  // from a const layout pass - unlike the real output, which we never touch
  // here. The const_cast only supplies the child's owning-group back pointer.
  if (!m_layoutSuppressedNotice) {
    auto tc =
        std::make_unique<TextCell>(const_cast<GroupCell *>(this), m_configuration);
    tc->SetValue(_("(Layout took too long and was suppressed)"));
    tc->SetType(MC_TYPE_WARNING);
    tc->RecalculateTracked(m_configuration->GetDefaultFontSize());
    m_layoutSuppressedNotice = std::move(tc);
  }
  return m_layoutSuppressedNotice.get();
}

bool GroupCell::NeedsRecalculation(AFontSize fontSize) const {
  if (Cell::NeedsRecalculation(fontSize))
    return true;
  if (m_cellsAppended) {
    Configuration::g_stats.recalculationNeeded_CellsAppended++;
    return true;
  }
  return false;
}

void GroupCell::UpdateYPositionList() const {
  for (const auto &tmp : OnList(this))
    tmp.Reposition();
}

bool GroupCell::Reposition() const {
  const Cell *const previous = GetPrevious();

  wxPoint point(m_configuration->GetIndent(), m_center);
  if (!previous) {
    point.y += m_configuration->GetBaseIndent() +
      m_configuration->GetWorksheetTopOffset();
  } else {
    point.y += m_configuration->GetGroupSkip();
    if (previous->GetCurrentPoint().y >= 0)
      point.y += previous->GetCurrentPoint().y + previous->GetMaxDrop();
  }
  if (m_currentPoint != point) {
    SetCurrentPoint(point);
    return true;
  }
  return false;
}

/*! The x just past the right edge of a cell's content column.

  Deliberately the same for every cell, so that the gutter and the label column
  of a right-to-left document line up into straight columns the way they do on
  the left in a left-to-right one. Configuration::GetLineWidth() is the width
  the text is wrapped into and the label column is what GroupCell puts in front
  of it, so the two together are the content's width.
 */
wxCoord GroupCell::ContentColumnRight() const {
  return m_configuration->GetIndent() + m_configuration->GetLineWidth() +
    Scale_Px(m_configuration->GetLabelWidth()) + MC_TEXT_PADDING;
}

wxCoord GroupCell::BracketColumnLeft() const {
  if (m_configuration->RightToLeftDocument())
    return ContentColumnRight();
  return m_configuration->GetIndent() - m_configuration->GetCellBracketWidth();
}

wxPoint GroupCell::CalculateLabelPosition() const {
  if (m_configuration->RightToLeftDocument()) {
    wxCoord labelWidth = 0;
    if (m_inputLabel && (m_inputLabel->GetWidth() >= 0))
      labelWidth = m_inputLabel->GetWidth();
    return wxPoint(ContentColumnRight() - labelWidth,
                   m_currentPoint.y);
  }
  return m_currentPoint;
}

wxPoint GroupCell::CalculateInputPosition() const {
  // In a right-to-left document the label sits to the right of the text, so the
  // text starts at the cell's own x rather than a label's width further in.
  if (m_configuration->RightToLeftDocument())
    return wxPoint(m_currentPoint.x, m_currentPoint.y);
  return wxPoint(m_currentPoint.x + GetInputIndent(), m_currentPoint.y);
}

wxCoord GroupCell::GetInputIndent() const {
  int labelWidth = 0;
  if (m_configuration->IndentMaths())
    labelWidth = Scale_Px(m_configuration->GetLabelWidth()) + MC_TEXT_PADDING;

  if (m_inputLabel != nullptr) {
    if (m_inputLabel->GetWidth() >= 0)
      labelWidth =
        std::max(m_inputLabel->GetWidth() + MC_TEXT_PADDING, labelWidth);
    else
      labelWidth = std::max(m_labelWidth_cached, labelWidth);
  }

  m_labelWidth_cached = labelWidth;

  return labelWidth;
}

/**
 * @brief Pass 2 (Arrange): Calculates positions for all cells in the output.
 * 
 * This is the central logic for laying out mathematical results. It iterates
 * through the flattened draw list of output cells, handling:
 * - Line breaks (Soft and Hard).
 * - Multi-equation spacing and "Big Skips".
 * - Mathematical indentation (aligning results with the input area).
 * - Coordinate accumulation (drop and center list).
 */
bool GroupCell::IsOutputLabel(const Cell &cell) {
  return (cell.GetTextStyle() == TS_LABEL) ||
    (cell.GetTextStyle() == TS_USERLABEL);
}

std::vector<GroupCell::OutputLineWidths>
GroupCell::MeasureOutputLines(Cell *displayed) {
  std::vector<OutputLineWidths> lines;
  bool isFirst = true;
  for (const Cell &tmp : OnDrawList(displayed)) {
    if (isFirst || tmp.BreakLineHere())
      lines.emplace_back();
    OutputLineWidths &line = lines.back();
    // Only a *leading* run of labels counts as the label: a string that happens
    // to be styled like one further along the line belongs to the equation.
    if (IsOutputLabel(tmp) && (line.rest == 0))
      line.label += tmp.GetWidth();
    else
      line.rest += tmp.GetWidth();
    isFirst = false;
  }
  return lines;
}

void GroupCell::UpdateOutputPositions() const {
  Cell *const displayed = DisplayedOutput();
  if (displayed && !IsHidden()) {
    wxPoint in = m_currentPoint;
    // Offset results below the input area
    if (m_configuration->ShowCodeCells() || (m_groupType != GC_TYPE_CODE))
      in.y += (m_inputHeight - m_center);

    // The outputRect defines the bounding box for all results
    // (m_outputRect is mutable - no const_cast needed).
    m_outputRect.SetPosition(in);

    // A right-to-left document sets each result against the right-hand edge of
    // the content column, with its "(%o1)" in the label column to the right of
    // that -- the mirror of the left-to-right layout, and of what the input
    // half of the cell already does. The equation's *contents* are not
    // mirrored: an equation reads left to right in every script.
    //
    // Placing a line therefore needs its widths before the first cell of it is
    // placed, which one pass over the draw list works out. The label is what
    // starts a line, so its width and the rest's are counted separately.
    const bool rightToLeft = m_configuration->RightToLeftDocument();
    const wxCoord labelColumnLeft =
      ContentColumnRight() - Scale_Px(m_configuration->GetLabelWidth()) -
      MC_TEXT_PADDING;
    std::vector<OutputLineWidths> lineWidths;
    if (rightToLeft)
      lineWidths = MeasureOutputLines(displayed);
    // Each line's height, measured over the whole line: its first cell can't
    // tell, if it sits inside a cell that is broken into lines.
    const std::vector<wxm::DrawListLine> lines = wxm::DrawListLines(displayed);

    bool isFirst = true;
    int drop = 0;
    std::size_t lineIndex = 0;
    bool inLabelColumn = false;
    wxCoord equationStart = 0;
    for (Cell &tmp : OnDrawList(displayed)) {
      if (isFirst || tmp.BreakLineHere()) {
        if (!isFirst) {
          // Add inter-equation vertical spacing
          in.y += m_configuration->GetInterEquationSkip();
          if (tmp.HasBigSkip())
            in.y += MC_LINE_SKIP;
          lineIndex++;
        }

        // Apply horizontal indentation
        if (rightToLeft && (lineIndex < lineWidths.size())) {
          const OutputLineWidths &line = lineWidths.at(lineIndex);
          equationStart = labelColumnLeft - line.rest;
          // The label sits in its own column on the right; everything after it
          // is set flush against the left of that column.
          inLabelColumn = (line.label > 0);
          in.x = inLabelColumn ? ContentColumnRight() - line.label
            : equationStart;
        } else
          in.x = m_currentPoint.x + tmp.GetLineIndent();

        // Accumulate vertical height based on previous line's drop and current line's center
        wxASSERT(lineIndex < lines.size() && (lines[lineIndex].first == &tmp));
        if (lineIndex < lines.size()) {
          in.y += drop + lines[lineIndex].center;
          drop = lines[lineIndex].drop;
        }
      }

      // Leaving the label column means jumping back to where the equation
      // itself starts, since the two are not adjacent in a mirrored layout.
      if (inLabelColumn && !IsOutputLabel(tmp)) {
        in.x = equationStart;
        inLabelColumn = false;
      }

      // Recursively position the cell and its children
      tmp.SetCurrentPoint(in);

      // Advance horizontally
      in.x += tmp.GetWidth();
      // Recalculate() sized the output from the lines' widths alone, but a
      // line can start further right than the rect does -- behind the width
      // of a label that sits on a line of its own, for example.
      if (in.x > m_outputRect.GetRight() + 1)
        m_outputRect.SetRight(in.x - 1);
      isFirst = false;
    }
  }
}

/**
 * @brief Pass 2 (Arrange): Sets the GroupCell position and triggers child layout.
 */
void GroupCell::SetCurrentPoint(wxPoint point) const {
  Cell::SetCurrentPoint(point);
  
  // 1. Position Input Label (%i1)
  if (m_inputLabel)
    m_inputLabel->SetCurrentPointList(CalculateLabelPosition());

  // 2. Position Editor (the code area)
  EditorCell *editor = GetEditable();
  if (editor)
    editor->SetCurrentPoint(CalculateInputPosition());

  // 3. Position Output (the results area)
  UpdateOutputPositions();
}

bool GroupCell::DrawThisCell() {
  if (Cell::DrawThisCell())
    return true;
  // The output can reach further right than GetRect() does (see
  // UpdateOutputPositions()), and a repaint of just that part -- a matrix's
  // vertical scrollbar, say -- must still draw it: a scrolling matrix that
  // isn't drawn where it was repainted counts as gone and loses its
  // scrollbars.
  return HasValidPosition() && DisplayedOutput() && !IsHidden() &&
    m_configuration->InUpdateRegion(m_outputRect);
}

void GroupCell::Draw(wxDC *dc, wxDC *antialiassingDC) {
  Cell::Draw(dc, antialiassingDC);
  if (m_configuration->ShowBrackets())
    DrawBracket(dc, antialiassingDC);

  if (!DrawThisCell())
    return;

  if (m_updateConfusableCharWarnings)
    UpdateConfusableCharWarnings();

  // draw a thick line for 'page break'
  // and return
  if (m_groupType == GC_TYPE_PAGEBREAK) {
    wxRect rect = GetRect(false);
    int y = rect.GetY();
    wxPen pen(m_configuration->GetColor(TS_CURSOR), 1, wxPENSTYLE_DOT);
    dc->SetPen(pen);
    dc->DrawLine(0, y, m_configuration->GetCanvasSize().GetWidth(), y);
    return;
  }

  wxRect rect = GetRect(false);

  if (m_configuration->GetIndent() < rect.GetRight()) {
    if (rect.GetLeft() <= m_configuration->GetCellBracketWidth())
      rect.SetLeft(m_configuration->GetIndent());

    //
    // Draw input and output
    //
    SetPen(antialiassingDC);

    Cell *const displayedOutput = DisplayedOutput();
    if (displayedOutput && !IsHidden()) {
      if ((!m_configuration->ClipToDrawRegion()) ||
          (m_configuration->GetUpdateRegion().Intersects(m_outputRect))) {
        for (Cell &tmp : OnDrawList(displayedOutput)) {
          tmp.Draw(dc, antialiassingDC);
        }
      }
    }
    if ((m_configuration->ShowCodeCells()) || (m_groupType != GC_TYPE_CODE)) {
      m_configuration->Outdated(false);

      EditorCell *input = GetEditable();
      if (input)
        input->Draw(dc, antialiassingDC);

      if (GetPrompt())
        GetPrompt()->Draw(dc, antialiassingDC);

      if (m_groupType == GC_TYPE_CODE && input)
        m_configuration->Outdated(input->ContainsChanges());
    }
  }
  m_configuration->Outdated(false);
}

bool GroupCell::AddEnding() {
  return GetEditable() && GetEditable()->AddEnding();
}

wxRect GroupCell::GetRect(bool WXUNUSED(all)) const {
  return wxRect(m_currentPoint.x, m_currentPoint.y - m_center, m_width,
                m_height);
}

void GroupCell::UpdateCellsInGroup() {
  if (m_output != nullptr)
    m_cellsInGroup = 2 + m_output->CellsInListRecursive();
  else
    m_cellsInGroup = 2;
}

void GroupCell::CellUnderPointer(GroupCell *cell) {
  m_viewCellPointers->SetGroupCellUnderPointer(cell);
}

wxCoord GroupCell::GetMaxDrop() const {
  return m_height - m_center;
}

wxCoord GroupCell::GetCenterList() const {
  return m_center;
}

wxRect GroupCell::GetBracketRect() const {
  // Keep this in sync with the rectangle DrawBracket() clears and paints.
  const wxRect rect = GetRect();
  return wxRect(BracketColumnLeft(),
                rect.GetTop() - 2, m_configuration->GetCellBracketWidth(),
                rect.GetHeight() + 5);
}

void GroupCell::DrawBracket(wxDC *dc, wxDC *antialiassingDC) {
  // If the current cell doesn't know where it is on the screen we don't
  // attempt to draw it's bracket.
  if ((GetRect().GetLeft() < 0) || (GetRect().GetTop() < 0))
    return;

  bool drawBracket = !m_configuration->HideBrackets();

  if (this == m_viewCellPointers->GetGroupCellUnderPointer())
    drawBracket = true;

  int selectionStart_px = -1;
  if (m_documentCellPointers->GetSelectionStart() &&
      (m_documentCellPointers->GetSelectionStart()->GetType() == MC_TYPE_GROUP))
    selectionStart_px = m_documentCellPointers->GetSelectionStart().CastAs<GroupCell *>()
      ->m_currentPoint.y;

  int selectionEnd_px = -1;
  if (m_documentCellPointers->GetSelectionEnd() &&
      (m_documentCellPointers->GetSelectionEnd()->GetType() == MC_TYPE_GROUP))
    selectionEnd_px =
      m_documentCellPointers->GetSelectionEnd().CastAs<GroupCell *>()->m_currentPoint.y;

  // Mark this GroupCell as selected if it is selected. Else clear the space we
  // will add brackets in
  bool clearOnly = false;
  if ((m_currentPoint.y >= selectionStart_px) &&
      (m_currentPoint.y <= selectionEnd_px)) {
    dc->SetPen(*(wxThePenList->FindOrCreatePen(
                                               m_configuration->GetColor(TS_SELECTION),
                                               m_configuration->GetDefaultLineWidth(), wxPENSTYLE_SOLID)));
    // window linux, set a pen
    dc->SetBrush(*(wxTheBrushList->FindOrCreateBrush(
                                                     m_configuration->GetColor(TS_SELECTION))));
    drawBracket = true;
  } else if (m_documentCellPointers->GetErrorList().Contains(this)) {
    dc->SetPen(*wxRED_PEN);
    dc->SetBrush(*wxRED_BRUSH);
    drawBracket = true;
  } else {
    if ((m_documentCellPointers->GetAnswerCell()) &&
        (m_documentCellPointers->GetAnswerCell()->GetGroup() == this)) {
      dc->SetPen(*wxYELLOW_PEN);
      dc->SetBrush(*wxYELLOW_BRUSH);
      drawBracket = true;
    } else if (GetHighlight()) {
      dc->SetPen(*(wxThePenList->FindOrCreatePen(
                                                 m_configuration->GetColor(TS_HIGHLIGHT),
                                                 m_configuration->GetDefaultLineWidth(), wxPENSTYLE_SOLID)));
      dc->SetBrush(*(wxTheBrushList->FindOrCreateBrush(
                                                       m_configuration->GetColor(TS_HIGHLIGHT))));
      drawBracket = true;
    } else {
      dc->SetBrush(m_configuration->GetBackgroundBrush());
      dc->SetPen(*(wxThePenList->FindOrCreatePen(
                                                 m_configuration->DefaultBackgroundColor(),
                                                 m_configuration->GetDefaultLineWidth(), wxPENSTYLE_SOLID)));
      // This only erases what an earlier paint left in the bracket column.
      // The exporters and the printout (the only ones that don't clip to a
      // draw region) draw onto a fresh DC that has nothing to erase -- and
      // there the rectangle was a visible bar: a white box hiding whatever is
      // behind a pasted SVG, or a black one on a dark worksheet.
      clearOnly = true;
    }
  }
  wxRect rect = GetRect();
  rect = wxRect(BracketColumnLeft(),
                rect.GetTop() - 2, m_configuration->GetCellBracketWidth(),
                rect.GetHeight() + 5);
  if (m_configuration->InUpdateRegion(rect) &&
      !(clearOnly && !m_configuration->ClipToDrawRegion()))
    dc->DrawRectangle(Cell::CropToUpdateRegion(rect));

  //
  // Mark groupcells currently in queue.
  //
  if (m_inEvaluationQueue) {
    drawBracket = true;
    dc->SetBrush(*wxTRANSPARENT_BRUSH);
    if (m_lastInEvaluationQueue)
      {
        dc->SetPen(*(wxThePenList->FindOrCreatePen(
                                                   m_configuration->GetColor(TS_CELL_BRACKET),
                                                   2 * m_configuration->GetDefaultLineWidth(), wxPENSTYLE_SOLID)));
      }
    else
      {
        dc->SetPen(*(wxThePenList->FindOrCreatePen(
                                                   m_configuration->GetColor(TS_CELL_BRACKET),
                                                   m_configuration->GetDefaultLineWidth(), wxPENSTYLE_SOLID)));
      }
    wxRect bracketRect = wxRect(
                                BracketColumnLeft(),
                                rect.GetTop() - 2, m_configuration->GetCellBracketWidth(),
                                rect.GetHeight() + 5);
    if (m_configuration->InUpdateRegion(bracketRect))
      dc->DrawRectangle(bracketRect);
  }

  const Cell *editable = GetEditable();
  if (editable != nullptr && editable->IsActive()) {
    drawBracket = true;
    antialiassingDC->SetPen(*(wxThePenList->FindOrCreatePen(
                                                            m_configuration->GetColor(TS_ACTIVE_CELL_BRACKET),
                                                            2 * m_configuration->GetDefaultLineWidth(),
                                                            wxPENSTYLE_SOLID))); // window linux, set a pen
    dc->SetBrush(*(wxTheBrushList->FindOrCreateBrush(
                                                     m_configuration->GetColor(TS_ACTIVE_CELL_BRACKET)))); // highlight c.
  } else {
    antialiassingDC->SetPen(*(wxThePenList->FindOrCreatePen(
                                                            m_configuration->GetColor(TS_CELL_BRACKET),
                                                            m_configuration->GetDefaultLineWidth(),
                                                            wxPENSTYLE_SOLID))); // window linux, set a pen
    dc->SetBrush(*(wxTheBrushList->FindOrCreateBrush(
                                                     m_configuration->GetColor(TS_CELL_BRACKET)))); // highlight c.
  }

  if ((!IsHidden()) && (!m_hiddenTree)) {
    dc->SetBrush(*wxTRANSPARENT_BRUSH);
  }

  if (drawBracket) {
    antialiassingDC->SetBrush(dc->GetBrush());
    SetPen(antialiassingDC, 1.5);
    int bracketWidth = m_configuration->GetCellBracketWidth() -
      m_configuration->GetDefaultLineWidth();
    int lineWidth = m_configuration->GetDefaultLineWidth();
    int lineWidth_2 = m_configuration->GetDefaultLineWidth() / 2.0;
    if (IsFoldable()) { // draw the square that allows hiding and unhiding the
      // cell
      const wxPoint points[4] = {{-bracketWidth, 0},
                                 {-bracketWidth, bracketWidth},
                                 {-lineWidth, bracketWidth},
                                 {-lineWidth, 0}};
      antialiassingDC->DrawPolygon(4, points, m_currentPoint.x,
                                   m_currentPoint.y - m_center);
    } else {
      int n = 0;
      wxPoint points[9];
      // draw the triangle that allows hiding and unhiding the cell
      points[n++] = {-bracketWidth + lineWidth_2, bracketWidth - lineWidth_2};
      points[n++] = {-lineWidth, lineWidth_2};
      points[n++] = {-bracketWidth + lineWidth_2, lineWidth_2};

      // The rest of the bracket
      if (m_configuration->ShowCodeCells() && m_groupType == GC_TYPE_CODE &&
          m_output && !IsHidden()) {
        points[n++] = {-bracketWidth + lineWidth_2,
                       m_inputLabel->GetHeightList()};
        points[n++] = {-bracketWidth / 2 + lineWidth_2,
                       m_inputLabel->GetHeightList()};
        points[n++] = {-bracketWidth + lineWidth_2,
                       m_inputLabel->GetHeightList()};
      }

      // The remaining part of the vertical line at the back
      points[n++] = {-bracketWidth + lineWidth_2, m_height - lineWidth};
      // The horizontal line at the bottom
      points[n++] = {-lineWidth, m_height - lineWidth};
      points[n++] = {-bracketWidth + lineWidth_2, m_height - lineWidth};

      wxASSERT(n <= (std::end(points) - std::begin(points)));
      antialiassingDC->DrawPolygon(n, points, m_currentPoint.x,
                                   m_currentPoint.y - m_center);
    }
  }
}

wxRect GroupCell::HideRect() const {
  // The fold toggle sits at the top of the bracket, so it follows the bracket
  // to the other side of the page in a right-to-left document. Worksheet's
  // click handling asks this same rectangle, so the toggle stays where it
  // looks like it is.
  return wxRect(BracketColumnLeft() -
                m_configuration->GetDefaultLineWidth() / 2,
                m_currentPoint.y - m_center -
                m_configuration->GetDefaultLineWidth() / 2,
                m_configuration->GetCellBracketWidth() +
                m_configuration->GetDefaultLineWidth(),
                m_configuration->GetCellBracketWidth() +
                m_configuration->GetDefaultLineWidth());
}

wxString GroupCell::ToString() const {
  // We don't want illegal strings to pop up assert dialogues
  wxLogNull logNull;
  wxString str;

  if (m_inputLabel != nullptr) {
    if ((m_configuration->ShowCodeCells()) || (m_groupType != GC_TYPE_CODE)) {
      str = m_inputLabel->ToString();

      if (GetEditable() != nullptr)
        str += GetEditable()->ToString();

      str.Replace(wxS("\n"), wxS("\n\t"));
    }
  }

  if (!IsHidden()) {
    bool firstCell = true;
    for (const Cell &tmp : OnDrawList(m_output.get())) {
      if (firstCell || (tmp.HasHardLineBreak() && !str.empty()))
        str += wxS("\n");
      str += tmp.ToString();
      firstCell = false;
    }
  }
  return str;
}

wxString GroupCell::ToTeX() const {
  return ToTeX(wxEmptyString, wxEmptyString, nullptr);
}

wxString GroupCell::ToRTF() const {
  if (m_groupType == GC_TYPE_PAGEBREAK)
    return (wxS("\\page "));

  wxString retval;
  if (m_groupType == GC_TYPE_CODE) {
    if (m_inputLabel && m_configuration->ShowCodeCells()) {
      if (GetPrevious())
        retval =
          wxS("\\par}{\\pard\\s22\\li1105\\lin1105\\fi-1105\\f0\\fs24 \n");
      else
        retval += wxS("\\pard\\s22\\li1105\\lin1105\\fi-1105\\f0\\fs24 ");
      retval += RTFescape(m_inputLabel->ToString());
      retval += wxS("\\tab\n");
    } else {
      if (GetPrevious())
        retval = wxS("\\par}\n{\\pard\\s21\\li1105\\lin1105\\f0\\fs24 ");
      else
        retval = wxS("\\pard\\s21\\li1105\\lin1105\\f0\\fs24 ");
    }
  } else
    retval = wxS("\\par}\n{");

  if (GetEditable() != nullptr)
    retval += GetEditable()->ToRTF();

  const Cell *out = GetLabel();
  if (out != nullptr) {
    retval += out->ListToRTF(true);
  }
  return retval;
}

namespace {
/*! The extension an image is written with for the LaTeX export

  pdfTeX, LuaTeX and XeTeX (and dvipdfmx) read PNG and JPEG; an image in any
  other format -- an SVG plot or image, a GIF, a WebP, ... -- is written as a
  PNG instead, or \\includegraphics{} stops with "Unknown graphics extension"
  or doesn't find the file at all.
*/
wxString TeXImageExtension(wxString extension) {
  extension.MakeLower();
  if ((extension == wxS("png")) || (extension == wxS("jpg")) ||
      (extension == wxS("jpeg")))
    return extension;
  return wxS("png");
}
} // namespace

wxString GroupCell::ToTeX(const wxString &imgDir, const wxString &filename,
                          std::size_t *imgCounter) const {
  std::size_t myImgCounter = 0;
  if (imgCounter == nullptr)
    imgCounter = &myImgCounter;
  wxString str;
  switch (m_groupType) {
  case GC_TYPE_PAGEBREAK:
    str = wxS("\\pagebreak\n");
    break;

  case GC_TYPE_ATTACHMENT:
    // The file itself can't go into a LaTeX document; its name can.
    if (const AttachmentCell *attachment = GetAttachment())
      str = wxS("\n\\noindent") + attachment->ToTeX() + wxS("\n");
    if (GetEditable() && !GetEditable()->GetValue().IsEmpty())
      str += GetEditable()->ListToTeX().Trim(true) + wxS("\n");
    break;

  case GC_TYPE_IMAGE:
    if (imgDir != wxEmptyString) {
      GroupCell parent(m_configuration, GC_TYPE_CODE);
      // A damaged worksheet can contain an image cell without an image.
      std::unique_ptr<Cell> const copy =
        m_output ? m_output->Copy(&parent) : nullptr;
      auto *const imgCopy = dynamic_cast<ImgCell *>(copy.get());
      (*imgCounter)++;
      wxString image = filename + wxString::Format(wxS("_%zu"), *imgCounter);
      wxString file;

      if (!wxDirExists(imgDir))
        wxMkdir(imgDir);

      if(imgCopy)
        {
          file = imgDir + wxS("/") + image + wxS(".") +
            TeXImageExtension(imgCopy->GetExtension());
          if (imgCopy->ToImageFile(std::move(file)).x >= 0) {
            str << wxS("\\begin{figure}[htb]\n") << wxS("  \\centering\n")
            << wxS("    \\includeimage{") << filename << wxS("_img/") << image
            << wxS("}\n") << wxS("  \\caption{")
            << m_inputLabel->GetNext()->ToTeX().Trim() << wxS("}\n")
            << wxS("\\end{figure}\n");
          }
        }
    } else
      str << wxS("\n\\verb|<<GRAPHICS>>|\n");
    break;
    
  case GC_TYPE_CODE:
    str = ToTeXCodeCell(imgDir, filename, imgCounter);
    break;

  default:
    if (GetEditable() != nullptr && !IsHidden()) {
      str = GetEditable()->ListToTeX();
      str.Trim(true);
      switch (GetEditable()->GetTextStyle()) {
      case TS_TITLE:
        str = wxS("\n\\pagebreak{}\n{\\Huge {\\scshape ") + str + wxS("}}\n");
        str += wxS("\\setcounter{section}{0}\n\\setcounter{subsection}{0}\n");
        str += wxS("\\setcounter{figure}{0}\n");
        break;
      case TS_SECTION:
        // Trim() strings for TeX export to remove newlines in \section{},
        // \subsection{}, ... commands LaTeX creates an error on the following
        // code: \section{Chapter 1
        //
        // }
        str = wxS("\n\\section{") + str.Trim() + wxS("}");
        break;
      case TS_SUBSECTION:
        str = wxS("\n\\subsection{") + str.Trim() + wxS("}");
        break;
      case TS_SUBSUBSECTION:
        str = wxS("\n\\subsubsection{") + str.Trim() + wxS("}");
        break;
      case TS_HEADING5:
        str = wxS("\n\\paragraph{") + str.Trim() + wxS("}\\mbox{}\\newline\n");
        break;
      case TS_HEADING6:
        str = wxS("\n\\subparagraph{") + str.Trim() + wxS("}\\mbox{}\\newline\n");
        break;
      default:
        if (str.StartsWith(wxS("TeX:"))) {
          str = GetEditable()->ToString();
          str = str.Mid(5, str.Length());
        }
        break;
      }
    }
    break;
  }

  return str;
}

namespace {
/*! Escape LaTeX's special characters in a piece of plain text.

  Used for the label in front of ASCII-art output, which is emitted as ordinary
  text instead of as an equation tag: a Maxima label like "(%o12)" contains a
  percent sign, which LaTeX would otherwise read as the start of a comment and
  swallow the rest of the line with.

  The backslash is parked in a private-use character while the braces are
  escaped, so that the braces of the \textbackslash{} we replace it with
  afterwards don't get escaped in turn -- the ordering bug that used to produce
  \ensuremath\{\backslash\} for a backslash in an error message.
 */
wxString TexEscapePlainText(wxString text) {
  static const wxString marker(wxUniChar(0xE000));
  text.Replace(wxS("\\"), marker);
  text.Replace(wxS("{"), wxS("\\{"));
  text.Replace(wxS("}"), wxS("\\}"));
  text.Replace(wxS("$"), wxS("\\$"));
  text.Replace(wxS("&"), wxS("\\&"));
  text.Replace(wxS("#"), wxS("\\#"));
  text.Replace(wxS("%"), wxS("\\%"));
  text.Replace(wxS("_"), wxS("\\_"));
  text.Replace(wxS("~"), wxS("\\textasciitilde{}"));
  text.Replace(wxS("^"), wxS("\\textasciicircum{}"));
  text.Replace(marker, wxS("\\textbackslash{}"));
  return text;
}

/*! Make one line of 2-D ASCII art safe to put inside a verbatim environment.

  Inside verbatim nothing is special except the literal string
  "\end{verbatim}", which ends the environment early -- so that is the only
  sequence that has to be broken up. (LaTeX ignores the space we insert when
  looking for the end of a verbatim block, so the art keeps its width.)

  Since 5.49, Maxima draws its 2-D display (display2d_unicode) with box-drawing
  and integral pieces. pdfLaTeX knows none of them ("Unicode character U+2500
  not set up for use with LaTeX"), and Latin Modern Mono, which typesets
  verbatim on every engine, has none either. A fallback font won't do: its
  glyphs would be wider than the monospace ones and break the alignment the
  art consists of. So each becomes the ASCII character that looks most like
  it, one column for one column -- roughly what Maxima's ASCII mode draws.
 */
wxString TexProtectVerbatim(wxString line) {
  line.Replace(wxS("\\end{verbatim}"), wxS("\\end {verbatim}"));
  static const std::pair<wxUniChar, wxUniChar> asciiFor[] = {
    {0x2500, '-'},  // ─ fraction bar, product top
    {0x2502, '|'},  // │ matrix and product sides
    {0x250C, '+'},  // ┌ matrix corners
    {0x2510, '+'},  // ┐
    {0x2514, '+'},  // └
    {0x2518, '+'},  // ┘
    {0x252C, '+'},  // ┬ product top
    {0x2571, '/'},  // ╱ sum sign
    {0x2572, '\\'}, // ╲ sum sign
    {0x27E9, '>'},  // ⟩ sum sign
    {0x203E, '-'},  // ‾ sum sign, bottom
    {0x2320, '/'},  // ⌠ integral, top
    {0x23AE, '|'},  // ⎮ integral, middle
    {0x2321, '/'},  // ⌡ integral, bottom
  };
  for (auto ch : line) { // a wxUniCharRef: assigning writes to line
    for (const auto &[unicode, ascii] : asciiFor)
      if (ch == unicode) {
        ch = ascii;
        break;
      }
  }
  return line;
}

/*! Break a verbatim line that is longer than any page is wide

  Maxima's own line width (linel) is 79 characters, so its ASCII art fits
  into 80 columns and is left alone. Text printed without line breaks
  (printf in a loop) can be arbitrarily long, though: it ran off the paper,
  and XeTeX crashed on a line of 1000 characters ("This can't happen (ext3)"
  or a segmentation fault, depending on the version).
 */
wxString TexWrapVerbatim(const wxString &line) {
  constexpr std::size_t maxColumns = 80;
  if (line.Length() <= maxColumns)
    return line;
  wxString result;
  for (std::size_t start = 0; start < line.Length(); start += maxColumns) {
    if (start > 0)
      result += wxS("\n");
    result += line.Mid(start, maxColumns);
  }
  return result;
}
} // namespace

wxString GroupCell::ToTeXCodeCell(const wxString &imgDir, const wxString &filename,
                                  std::size_t *imgCounter) const {
  wxString str;

  // Input cells
  if (m_configuration->ShowCodeCells()) {
    // For LaTeX export we must use a dot as decimal separator
    // Save LC_NUMERIC, set it to "C", print out the float and then restore it.
    const char *old_lc_numeric;
    wxString saved_lc_numeric("C");
    old_lc_numeric =
      std::setlocale(LC_NUMERIC, nullptr); // get current LC_NUMERIC locale
    if (old_lc_numeric)
      saved_lc_numeric = wxString::FromUTF8(old_lc_numeric);
    std::setlocale(LC_NUMERIC, "C");
    str += wxString::Format(
                            "\n\n\\noindent\n%%%%%%%%%%%%%%%%\n%%%% "
                            "INPUT:\n\\begin{minipage}[t]{%fem}\\color{red}\\bfseries\n",
                            static_cast<double>(m_configuration->GetLabelWidth()) / 14.0) +
      m_inputLabel->ToTeX() + wxString("\n\\end{minipage}");
    std::setlocale(LC_NUMERIC, saved_lc_numeric.c_str());

    if (m_inputLabel->GetNext()) {
      str += wxS("\n\\begin{minipage}[t]{\\textwidth}\\color{blue}\n") +
        m_inputLabel->GetNext()->ToTeX() + "\n\\end{minipage}";
    }
  }

  if (m_output != nullptr) {
    str += wxS("\n%%%% OUTPUT:\n");
    // Need to define labelcolor if this is Copy as LaTeX!
    if (imgCounter == nullptr)
      str += wxS("\\definecolor{labelcolor}{RGB}{100,0,0}\n");

    // The output is a run of cells that each need to be typeset in math mode,
    // in a verbatim block or in neither, so walking it means opening and
    // closing those two modes from half a dozen places. These keep that
    // markup in one place - and idempotent, so a caller can just ask for the
    // mode it needs.
    bool mathMode = false;
    bool asciiArt = false;
    // Where the contents of the open equation start in str
    size_t mathStart = 0;
    // Whether the open equation has more than its label yet
    bool mathContents = false;
    const wxString displayMath = wxS("\\[\\displaystyle ");
    auto openMath = [&str, &mathMode, &mathStart, &displayMath]() {
      if (mathMode)
        return;
      str += displayMath;
      mathStart = str.Length();
      mathMode = true;
    };
    auto closeMath = [&str, &mathMode, &mathStart, &mathContents,
                      &displayMath]() {
      if (!mathMode)
        return;
      // Math mode is only ever opened right before something is written into
      // it, so the equation can't be empty. But it must not contain an empty
      // line, which ends a paragraph, and a paragraph can't end in maths.
      while (str.EndsWith(wxS("\n")))
        str.RemoveLast();
      // The line breaks the export's layout made (only marked if
      // Configuration::TeXFollowsLayout()): a display can't break, a
      // multline can.
      bool broken = false;
      const wxString contents =
        Cell::TeXLineBreaks(str.Mid(mathStart), &broken);
      str.Truncate(mathStart);
      if (broken) {
        str.Truncate(mathStart - displayMath.Length());
        str += wxS("\\begin{multline*}\n") + contents +
          wxS("\n\\end{multline*}");
      } else
        str += contents + wxS("\n\\]");
      mathMode = false;
      mathContents = false;
    };
    auto openVerbatim = [&str, &asciiArt]() {
      if (asciiArt)
        return;
      str += wxS("\n\\begin{verbatim}\n");
      asciiArt = true;
    };
    auto closeVerbatim = [&str, &asciiArt]() {
      if (!asciiArt)
        return;
      str += wxS("\\end{verbatim}\n");
      asciiArt = false;
    };

    // The cells themselves, not the draw list: a cell too wide for the window
    // is drawn as a linear sequence of pieces instead (a power as base, "^",
    // "(", exponent, ")"), and exporting those pieces turned e^{x+y} into
    // e\hat{}(x+y) (GH #408). LaTeX does its own typesetting, so the export is
    // that of the unbroken expression, whatever the window width.
    auto const outputList = OnList(m_output.get());
    for (auto it = outputList.begin(), listEnd = outputList.end();
         it != listEnd; ++it) {
      const Cell &tmp = *it;
      // 2-D ASCII-art maths -- what maxima prints when it isn't asked for XML,
      // e.g. from the Lisp side or with display2d in its plain-text mode --
      // draws fraction bars, roots and matrices out of characters, so it only
      // stays readable if its exact column alignment does. Math mode collapses
      // runs of spaces and ignores the line breaks, so a run of ASCII-art lines
      // is emitted as one verbatim block instead of as an equation.
      const bool isAsciiArt = (tmp.GetTextStyle() == TS_ASCIIMATHS);

      // Anything that isn't another art line ends the block.
      if (!isAsciiArt)
        closeVerbatim();

      if (tmp.GetType() == MC_TYPE_IMAGE) {
        str << ToTeXImage(&tmp, imgDir, filename, imgCounter);
      } else if (tmp.GetType() == MC_TYPE_SLIDE) {
        const wxString anim =
          ToTeXAnimation(&tmp, imgDir, filename, imgCounter);
        if (anim.IsEmpty())
          str << "\\text{[animated graphics - not shown in TeX export]}";
        else
          str << anim;
      } else if (isAsciiArt) {
        closeMath();
        openVerbatim();
        // ToString() gives the art back as characters (it also undoes the
        // unicode minus the parser substitutes for "-", which is what keeps
        // fraction bars printable under pdfTeX) and appends the line break the
        // next cell forces; we add exactly one line break ourselves.
        wxString line = tmp.ToString();
        while (line.EndsWith(wxS("\n")))
          line.RemoveLast();
        // A piece of a line that was split only to allow wrapping it
        // continues the line before.
        line = TexProtectVerbatim(std::move(line));
        if (tmp.IsTextContinuation() && str.EndsWith(wxS("\n"))) {
          // Take the line back out, so the whole of it gets wrapped.
          str.RemoveLast();
          const auto lineStart = str.rfind(wxS('\n'));
          if (lineStart != wxString::npos) {
            line = str.Mid(lineStart + 1) + line;
            str.Truncate(lineStart + 1);
          }
        }
        str += TexWrapVerbatim(line) + wxS("\n");
      } else {
        switch (tmp.GetTextStyle()) {
        case TS_LABEL:
        case TS_USERLABEL: {
          // A label in front of ASCII art must not open math mode: the art is
          // about to leave it again, and all that would be left of the equation
          // is an empty, numbered \[...\]. Emit the label as text instead.
          auto peek = it;
          ++peek;
          const Cell *const next = peek;
          if (next && (next->GetTextStyle() == TS_ASCIIMATHS)) {
            closeMath();
            wxString label = tmp.GetValue();
            label.Trim(true).Trim(false);
            str += wxS("\n\\noindent\\textcolor{labelcolor}{\\texttt{") +
              TexEscapePlainText(std::move(label)) + wxS("}}\n");
            break;
          }
          // A label starts an equation of its own: end the one before it.
          closeMath();
          openMath();
          str += tmp.ToTeX() + wxS("\n");
          break;
        }

        case TS_STRING:
          // TextCell::ToTeX() already escaped the string for text mode, so it
          // must not be escaped again: that turned its "\#" into "\\#".
          closeMath();
          if (tmp.IsTextContinuation() && str.EndsWith(wxS("\n")))
            str.RemoveLast();
          str += tmp.ToTeX() + wxS("\n");
          break;

        case TS_TEXT:
        case TS_ERROR:
        case TS_WARNING:
          // Non-math output (a string, a message, a warning or an error) is
          // emitted as LaTeX text, not forced through the math renderer: it is
          // prose, and wrapping a sentence in \[...\] produced garbled output.
          closeMath();
          // As above: a continuation isn't separated from the text before it.
          if (tmp.IsTextContinuation() && str.EndsWith(wxS("\n")))
            str.RemoveLast();
          str += TexEscapeOutputCell(tmp.ToTeX()) + wxS("\n");
          break;

        default: {
          // A cell with no LaTeX (a hidden one, say) must not open an
          // equation that then stays empty.
          const wxString tex = tmp.ToTeX();
          if (tex.IsEmpty())
            break;
          // A line break the export's layout made (see closeMath)
          if (mathMode && mathContents && tmp.BreakLineHere() &&
              m_configuration->TeXFollowsLayout())
            str += Cell::texSoftBreak;
          openMath();
          str += tex;
          mathContents = true;
          break;
        }
        }
      }
    }

    closeVerbatim();
    if (mathMode) {
      closeMath();
      str += wxS("\n%%%%%%%%%%%%%%%%");
    }
  } else
    str += wxS("\n\n\\noindent%\n");

  return str;
}

wxString GroupCell::ToTeXImage(const Cell *tmp, const wxString &imgDir, const wxString &filename,
                               std::size_t *imgCounter) {
  wxASSERT_MSG((imgCounter != nullptr), _("Bug: No image counter to write to!"));
  if(tmp == nullptr) {
      wxLogMessage(_("No image to export"));
      return wxEmptyString;
    }
  if (imgCounter == nullptr)
    return wxEmptyString;

  wxString str;

  if (imgDir != wxEmptyString) {
    // TODO: Is this the right Group?
    auto const copy = tmp->Copy(tmp->GetGroup());
    auto *const imgCopy = dynamic_cast<ImgCell *>(copy.get());
    if(!imgCopy)
      return wxEmptyString;
    (*imgCounter)++;
    wxString image = filename + wxString::Format(wxS("_%zu"), *imgCounter);
    if (!wxDirExists(imgDir))
      if (!wxMkdir(imgDir))
        return wxEmptyString;

    wxString file = imgDir + wxS("/") + image + wxS(".") +
      TeXImageExtension(imgCopy->GetExtension());
    // A plot gnuplot can draw again is written as a vector PDF, too. Its
    // \includegraphics names no extension: the engines and dvipdfmx all
    // prefer the PDF, and take the bitmap where there is none.
    //
    // A gnuplot script can run any program. So one that came with a worksheet
    // is run only if the user has agreed to that, and only by a gnuplot.
    const wxString &gnuplot = imgCopy->GetConfiguration()->GnuplotCommand();
    if (!tmp->GnuplotSourceNeedsApproval() &&
        (wxm::IsKnownGnuplotProgram(gnuplot) ||
         wxm::GnuplotProgramApproved(wxConfig::Get(), gnuplot))) {
      const wxString gnuplotSource = tmp->GnuplotSource();
      if (!gnuplotSource.IsEmpty())
        wxm::RenderGnuplotPdf(gnuplot, gnuplotSource,
                              imgDir + wxS("/") + image + wxS(".pdf"));
    }
    if (imgCopy->ToImageFile(std::move(file)).x >= 0)
      str += wxS("\\includegraphics[width=.95\\linewidth,height=."
                 "80\\textheight,keepaspectratio]{") +
        filename + wxS("_img/") + image + wxS("}");
    else
      str << wxS("\n\\verb|<<GRAPHICS>>|\n");
  }

  return str;
}

wxString GroupCell::ToTeXAnimation(const Cell *tmp, const wxString &imgDir,
                                   const wxString &filename,
                                   std::size_t *imgCounter) {
  const AnimationCell *const anim = dynamic_cast<const AnimationCell *>(tmp);
  if ((anim == nullptr) || (imgCounter == nullptr) || imgDir.IsEmpty())
    return wxEmptyString;
  const int frames = anim->Length();
  if (frames <= 0)
    return wxEmptyString;
  if (!wxDirExists(imgDir))
    if (!wxMkdir(imgDir))
      return wxEmptyString;

  (*imgCounter)++;
  // \animategraphics wants the frames as <base>0.png ... <base>(N-1).png.
  const wxString base =
    filename + wxString::Format(wxS("_%zu_frame_"), *imgCounter);
  int written = 0;
  for (int i = 0; i < frames; i++) {
    wxImage img = anim->GetBitmap(i);
    if (!img.IsOk())
      continue;
    if (img.SaveFile(imgDir + wxS("/") + base +
                       wxString::Format(wxS("%d"), i) + wxS(".png"),
                     wxBITMAP_TYPE_PNG))
      written++;
  }
  if (written == 0)
    return wxEmptyString;

  int fps = static_cast<int>(anim->GetFrameRate() + 0.5);
  if (fps < 1)
    fps = 1;

  // Plays in PDF viewers that support \animategraphics, first frame elsewhere.
  return wxString::Format(
    wxS("\\animategraphics[autoplay,loop,width=.95\\linewidth,"
        "height=.80\\textheight,keepaspectratio]{%d}{%s}{0}{%d}"),
    fps, filename + wxS("_img/") + base, frames - 1);
}

namespace {
//! The file formats Typst's image() reads
bool TypstReadsImageFormat(wxString extension) {
  extension.MakeLower();
  return (extension == wxS("png")) || (extension == wxS("jpg")) ||
    (extension == wxS("jpeg")) || (extension == wxS("gif")) ||
    (extension == wxS("svg")) || (extension == wxS("webp"));
}

/*! Write an image or the first frame of an animation for the Typst export

  \return The file's name relative to the document, or empty if nothing could
  be written. An animation becomes its first frame, as Typst documents don't
  move; an image in a format Typst can't read is converted to PNG.
*/
wxString WriteTypstImage(const Cell *cell, const wxString &imgDir,
                         const wxString &filename, std::size_t *imgCounter) {
  if ((cell == nullptr) || imgDir.IsEmpty() || (imgCounter == nullptr))
    return {};
  if (!wxDirExists(imgDir) && !wxMkdir(imgDir))
    return {};
  (*imgCounter)++;
  const wxString image = filename + wxString::Format(wxS("_%zu"), *imgCounter);

  if (const auto *anim = dynamic_cast<const AnimationCell *>(cell)) {
    if (anim->Length() <= 0)
      return {};
    wxImage frame = anim->GetBitmap(0);
    if (!frame.IsOk() ||
        !frame.SaveFile(imgDir + wxS("/") + image + wxS(".png"),
                        wxBITMAP_TYPE_PNG))
      return {};
    return filename + wxS("_img/") + image + wxS(".png");
  }

  // ToImageFile() isn't const, so it is called on a copy
  auto const copy = cell->Copy(cell->GetGroup());
  auto *const img = dynamic_cast<ImgCell *>(copy.get());
  if (img == nullptr)
    return {};
  const wxString extension = img->GetExtension();
  const wxString file = imgDir + wxS("/") + image + wxS(".") + extension;
  if (img->ToImageFile(file).x < 0)
    return {};
  if (TypstReadsImageFormat(extension))
    return filename + wxS("_img/") + image + wxS(".") + extension;
  wxImage converted;
  if (!converted.LoadFile(file) ||
      !converted.SaveFile(imgDir + wxS("/") + image + wxS(".png"),
                          wxBITMAP_TYPE_PNG))
    return {};
  wxRemoveFile(file);
  return filename + wxS("_img/") + image + wxS(".png");
}

//! The #image() call for a file WriteTypstImage() wrote
wxString TypstImage(const wxString &file) {
  return wxS("#image(") + wxm::typst::String(file) + wxS(", width: 95%)");
}

//! What Copy as Typst shows instead of an image
wxString TypstGraphicsPlaceholder() {
  return wxm::typst::Markup(wxString(_(" (Graphics) ")).Trim().Trim(false));
}
} // namespace

wxString GroupCell::TypstPreamble(const Configuration *configuration) {
  // The width of the label column, as the LaTeX export computes it
  const wxString labelWidth = wxString::FromCDouble(
    static_cast<double>(configuration->GetLabelWidth()) / 14.0, 2);
  return wxString(wxS("#set par(justify: false)\n\n")) +
    wxS("// A code cell's prompt beside its input\n") +
    wxS("#let wxinput(label, body) = grid(\n") +
    wxS("  columns: (") + labelWidth + wxS("em, 1fr), column-gutter: 0.5em,\n") +
    wxS("  text(fill: rgb(\"#ff0000\"), weight: \"bold\", label),\n") +
    wxS("  text(fill: rgb(\"#0000ff\"), body))\n\n") +
    wxS("// An output label beside the output\n") +
    wxS("#let wxoutput(label, body) = grid(\n") +
    wxS("  columns: (") + labelWidth + wxS("em, 1fr), column-gutter: 0.5em,\n") +
    wxS("  align: (left + horizon, left + horizon),\n") +
    wxS("  text(fill: rgb(100, 0, 0), label), body)\n\n");
}

wxString GroupCell::ToTypst() const {
  return ToTypst(wxEmptyString, wxEmptyString, nullptr);
}

wxString GroupCell::ToTypst(const wxString &imgDir, const wxString &filename,
                            std::size_t *imgCounter) const {
  const bool document = !imgDir.IsEmpty();
  wxString str;
  switch (m_groupType) {
  case GC_TYPE_PAGEBREAK:
    return wxS("#pagebreak()\n");

  case GC_TYPE_ATTACHMENT:
    if (const AttachmentCell *attachment = GetAttachment())
      str = attachment->ToTypst() + wxS("\n");
    if (GetEditable() && !GetEditable()->GetValue().IsEmpty())
      str += wxS("\n") + GetEditable()->ToTypst().Trim(true) + wxS("\n");
    return str;

  case GC_TYPE_IMAGE: {
    const Cell *const caption = m_inputLabel ? m_inputLabel->GetNext() : nullptr;
    const wxString file =
      document ? WriteTypstImage(m_output.get(), imgDir, filename, imgCounter)
               : wxString();
    if (file.IsEmpty())
      return TypstGraphicsPlaceholder() + wxS("\n");
    str = wxS("#figure(") + TypstImage(file).Mid(1);
    if (caption) {
      wxString text = caption->ToTypst();
      text.Trim(true).Trim(false);
      if (!text.IsEmpty())
        str += wxS(", caption: [") + text + wxS("]");
    }
    return str + wxS(")\n");
  }

  case GC_TYPE_CODE:
    return ToTypstCodeCell(imgDir, filename, imgCounter, document);

  default:
    break;
  }

  if ((GetEditable() == nullptr) || IsHidden())
    return {};
  str = GetEditable()->ToTypst();
  str.Trim(true).Trim(false);
  if (str.IsEmpty())
    return {};
  const TextStyle style = GetEditable()->GetTextStyle();
  if ((style != TS_TITLE) && (style != TS_SECTION) && (style != TS_SUBSECTION) &&
      (style != TS_SUBSUBSECTION) && (style != TS_HEADING5) &&
      (style != TS_HEADING6))
    return str + wxS("\n");
  // A heading is one line. str isn't needed any more, so it is changed in
  // place rather than copied.
  wxString &heading = str;
  heading.Replace(wxS("\n"), wxS(" "));
  switch (style) {
  case TS_TITLE:
    return wxS("#align(center, text(size: 2em, weight: \"bold\")[") + heading +
      wxS("])\n");
  case TS_SECTION:
    return wxS("= ") + heading + wxS("\n");
  case TS_SUBSECTION:
    return wxS("== ") + heading + wxS("\n");
  case TS_SUBSUBSECTION:
    return wxS("=== ") + heading + wxS("\n");
  case TS_HEADING5:
    return wxS("==== ") + heading + wxS("\n");
  case TS_HEADING6:
    return wxS("===== ") + heading + wxS("\n");
  default:
    return heading + wxS("\n");
  }
}

wxString GroupCell::ToTypstCodeCell(const wxString &imgDir,
                                    const wxString &filename,
                                    std::size_t *imgCounter,
                                    bool helpers) const {
  using wxm::typst::Markup;
  wxString str;

  // A block with its prompt or label: beside it in a document, which has
  // the helpers, in front of it where Copy as Typst pastes it.
  auto withLabel = [helpers](const wxString &helper, const wxString &label,
                             const wxString &body) {
    if (helpers)
      return wxS("#") + helper + wxS("[") + label + wxS("][") + body +
        wxS("]\n");
    if (label.IsEmpty())
      return body + wxS("\n");
    return label + wxS(" ") + body + wxS("\n");
  };

  if (m_configuration->ShowCodeCells() && m_inputLabel &&
      m_inputLabel->GetNext()) {
    wxString label = m_inputLabel->ToString();
    label.Trim(true).Trim(false);
    // Pasted code is wanted without its prompt
    str += withLabel(wxS("wxinput"), helpers ? Markup(label) : wxString(),
                     m_inputLabel->GetNext()->ToTypst());
  }

  if (!m_output)
    return str;

  // The output is a run of maths, prose, ASCII art and images. Each of the
  // first three is collected until something of another kind arrives and
  // then written as one block, together with the label in front of it.
  wxString label;
  wxString math;
  wxString prose;
  wxString art;
  auto flush = [&]() {
    wxString body;
    if (!math.IsEmpty())
      body = wxS("$ ") + math + wxS(" $");
    else if (!prose.IsEmpty())
      body.swap(prose); // instead of a copy: prose is cleared below anyway
    else if (!art.IsEmpty())
      body = wxm::typst::RawBlock(art);
    else
      return;
    str += withLabel(wxS("wxoutput"), label, body);
    label.Clear();
    math.Clear();
    prose.Clear();
    art.Clear();
  };

  // The cells themselves, not the draw list, as in ToTeXCodeCell(): Typst
  // does its own line breaking (GH #408).
  for (const Cell &tmp : OnList(m_output.get())) {
    const TextStyle style = tmp.GetTextStyle();
    if ((tmp.GetType() == MC_TYPE_IMAGE) || (tmp.GetType() == MC_TYPE_SLIDE)) {
      flush();
      const wxString file = WriteTypstImage(&tmp, imgDir, filename, imgCounter);
      str += withLabel(wxS("wxoutput"), label,
                       file.IsEmpty() ? TypstGraphicsPlaceholder()
                                      : TypstImage(file));
      label.Clear();
    } else if ((style == TS_LABEL) || (style == TS_USERLABEL)) {
      flush();
      label = tmp.ToString();
      label.Trim(true).Trim(false);
      label = Markup(label);
    } else if (style == TS_ASCIIMATHS) {
      // 2-D ASCII art only reads right with its columns intact: verbatim
      if (!math.IsEmpty() || !prose.IsEmpty())
        flush();
      wxString line = tmp.ToString();
      while (line.EndsWith(wxS("\n")))
        line.RemoveLast();
      if (!art.IsEmpty() && !tmp.IsTextContinuation())
        art += wxS("\n");
      art += line;
    } else if ((style == TS_STRING) || (style == TS_TEXT) ||
               (style == TS_ERROR) || (style == TS_WARNING)) {
      // Prose is written as text, not forced through the maths renderer
      if (!math.IsEmpty() || !art.IsEmpty())
        flush();
      wxString text = tmp.ToString();
      while (text.EndsWith(wxS("\n")))
        text.RemoveLast();
      text = Markup(text);
      if ((style == TS_ERROR) || (style == TS_WARNING))
        text = wxS("#text(fill: red)[") + text + wxS("]");
      // A line break in markup is a backslash at the end of the line
      if (!prose.IsEmpty() && !tmp.IsTextContinuation())
        prose += wxS(" \\\n");
      prose += text;
    } else {
      const wxString typst = tmp.ToTypst();
      if (typst.IsEmpty())
        continue;
      if (!prose.IsEmpty() || !art.IsEmpty())
        flush();
      if (!math.IsEmpty() && tmp.BreakLineHere())
        math += wxS(" \\ ");
      math = wxm::typst::Join(math, typst);
    }
  }
  flush();
  return str;
}

wxString GroupCell::ToXML() const {
  if (GetUUID().IsEmpty())
    const_cast<GroupCell *>(this)->GenerateUUID();
  wxString str;
  str = wxS("\n<cell"); // start opening tag
  str += GetExtraXMLAttributes();
  // write "type" according to m_groupType
  switch (m_groupType) {
  case GC_TYPE_CODE: {
    str += wxS(" type=\"code\"");
    size_t i = 0;
    for (auto const &[question_text, answer_text] : m_knownAnswers) {
      i++;
      // In theory the attribute should be saved and read verbatim, with the
      // exception of the characters XML wants to be quoted. In reality
      // wxWidget's newline handling seems to be broken => escape newlines.
      wxString question = Cell::XMLescape(question_text);
      wxString answer = Cell::XMLescape(answer_text);
      str += wxString::Format(wxS(" question%li=\""), static_cast<long>(i)) +
        question + wxS("\"");
      str += wxString::Format(wxS(" answer%li=\""), static_cast<long>(i)) +
        answer + wxS("\"");
    }

    if (m_autoAnswer)
      str += wxS(" auto_answer=\"yes\"");
    break;
  }
  case GC_TYPE_IMAGE:
    str += wxS(" type=\"image\"");
    break;
  case GC_TYPE_TEXT:
    str += wxS(" type=\"text\"");
    break;
  case GC_TYPE_ATTACHMENT:
    // Disguised as a text cell, so that versions that don't know attachments
    // (26.12 and older) still open the file and show the note
    // AttachmentFallbackText() starts with. Those versions ignore the
    // attachment attribute (26.07 and newer even keep it when saving, as an
    // unknown attribute) and the zip entry it names (which they drop when
    // saving, as they only write the files their cells ask for). A file that
    // contains an attachment also carries the format version 1.6, which
    // makes them warn that it may not load correctly; see
    // Format::ExportToWXMX().
    str += wxS(" type=\"text\"");
    if (const AttachmentCell *attachment = GetAttachment())
      str += wxS(" attachment=\"") +
        XMLescape(attachment->RegisterForSaving()) + wxS("\"");
    break;
  case GC_TYPE_TITLE:
    str += wxS(" type=\"title\" sectioning_level=\"1\"");
    break;
  case GC_TYPE_SECTION:
    str += wxS(" type=\"section\" sectioning_level=\"2\"");
    break;
  case GC_TYPE_SUBSECTION:
    str += wxS(" type=\"subsection\" sectioning_level=\"3\"");
    break;
  case GC_TYPE_SUBSUBSECTION:
    // We save subsubsections as subsections with a higher sectioning level:
    // This makes them backwards-compatible in the way that they are displayed
    // as subsections on old wxMaxima installations.
    str += wxS(" type=\"subsection\" sectioning_level=\"4\"");
    break;
  case GC_TYPE_HEADING5:
    str += wxS(" type=\"subsection\" sectioning_level=\"5\"");
    break;
  case GC_TYPE_HEADING6:
    str += wxS(" type=\"subsection\" sectioning_level=\"6\"");
    break;
  case GC_TYPE_PAGEBREAK: {
    str += wxS(" type=\"pagebreak\"/>");
    return str;
  } break;
  default:
    str += wxS(" type=\"unknown\"");
    break;
  }

  if (GetSuppressTooltipMarker())
    str += wxS(" hideToolTip=\"true\"");

  // write hidden status
  if (IsHidden())
    str += wxS(" hide=\"true\"");
  str += wxS(">\n");

  const Cell *input = GetEditable();
  Cell *output = GetLabel();
  // write contents
  switch (m_groupType) {
  case GC_TYPE_CODE:
    if (input != nullptr) {
      str += wxS("<input>\n");
      str += input->ListToXML();
      str += wxS("</input>");
    }
    if (output != nullptr) {
      str += wxS("\n<output>\n");
      str += wxS("<mth>");
      str += output->ListToXML();
      str += wxS("\n</mth></output>");
    }
    break;
  case GC_TYPE_IMAGE:
    if (input != nullptr)
      str += input->ListToXML();
    if (output != nullptr)
      str += output->ListToXML();
    break;
  case GC_TYPE_TEXT:
    if (input)
      str += input->ListToXML();
    break;
  case GC_TYPE_ATTACHMENT:
    // One <line>, as EditorCell::ToXML() writes it: the note for old
    // versions, then the caption. The caption's formatting isn't kept.
    str += wxS("<editor type=\"text\">\n<line>") +
      XMLescape(AttachmentFallbackText()) + wxS("</line>\n</editor>\n");
    break;
  case GC_TYPE_TITLE:
  case GC_TYPE_SECTION:
  case GC_TYPE_SUBSECTION:
  case GC_TYPE_SUBSUBSECTION:
  case GC_TYPE_HEADING5:
  case GC_TYPE_HEADING6:
    if (input)
      str += input->ListToXML();
    if (m_hiddenTree) {
      str += wxS("<fold>");
      str += m_hiddenTree->ListToXML();
      str += wxS("</fold>");
    }
    break;
  default: {
    if (output)
      str += output->ListToXML();

    break;
  }
  }
  str += wxS("\n</cell>\n");

  return str;
}

Cell::Range GroupCell::GetInnerCellsInRect(const wxRect &rect) const {
  if (m_inputLabel->ContainsRect(rect))
    return m_inputLabel->GetCellsInRect(rect);
  if (m_output && !IsHidden() && m_outputRect.Contains(rect))
    return m_output->GetCellsInRect(rect);
  return {const_cast<GroupCell *>(this), const_cast<GroupCell *>(this)};
}

Cell::Range GroupCell::GetCellsInOutputRect(const wxRect &rect,
                                            const wxPoint one,
                                            const wxPoint two) const {
  if (IsHidden())
    return {};

  wxPoint start = two, end = one;
  if (one.y < two.y || (one.y == two.y && one.x < two.x)) {
    start = one;
    end = two;
  }

  // Lets select a rectangle
  Range r = m_output->GetListCellsInRect(rect);

  if (!r.first)
    return {};

  wxASSERT(r.last);
  if (!r.last)
    return {};

  // If selection is on multiple lines, we need to correct it
  if (r.first->GetCurrentY() != r.last->GetCurrentY()) {
    const Cell *const tmp = r.last;
    // Both walks go on after the end of the list they start in: that list may
    // be a piece of a cell that is broken into lines, and what is drawn after
    // the piece only the draw list of the whole output knows. A broken cell
    // itself is drawn as nothing, so neither end of a selection is put there.
    Cell *const output = m_output.get();

    // Find the first cell in selection
    for (Cell &curr : OnDrawList(output, r.first)) {
      if (curr.IsBrokenIntoLines())
        continue;
      r.first = &curr;
      if (&curr == tmp || (curr.GetCurrentX() + curr.GetWidth() >= start.x &&
                           curr.GetCurrentY() + curr.GetDrop() >= start.y))
        break;
    }

    // Find the last cell in selection
    r.last = r.first;
    bool atFirst = true;
    for (Cell &curr : OnDrawList(output, r.first)) {
      if (atFirst) {
        atFirst = false;
        continue;
      }
      if (!curr.IsBrokenIntoLines() && curr.GetCurrentX() <= end.x &&
          curr.GetCurrentY() - curr.GetCenterList() <= end.y)
        r.last = &curr;
      if (&curr == tmp)
        break;
    }
  }

  if (r.first == r.last)
    r = r.first->GetInnerCellsInRect(rect);
  return r;
}

const wxString GroupCell::GetToolTip(const wxPoint point) const {
  // TODO: There's a question of whether we want to return
  // the local tooltip, or empty string (latter would be in line
  // with Cell's behavior.
  if (!ContainsPointOrOutput(point))
    return GetLocalToolTip();

  // Default assumption: will be overwritten by the next command,
  // if there is a more accurate solution.
  m_viewCellPointers->SetCellUnderPointer(const_cast<GroupCell *>(this));

  wxString retval = GetLocalToolTip();

  if (IsHidden())
    return retval;

  for (auto &tmp : OnList(m_inputLabel.get())) {
    if (tmp.ContainsPoint(point))
      m_viewCellPointers->SetCellUnderPointer(&tmp);
  }

  // TODO: Handle the case that m_cellUnderPointer should be a cell inside a cell
  // Hit-test what is actually on screen (the placeholder if layout is suppressed).
  for (auto &tmp : OnList(DisplayedOutput())) {
    if (tmp.ContainsPoint(point))
      m_viewCellPointers->SetCellUnderPointer(&tmp);

    // If a cell contains a cell containing a tooltip, the tooltip of the
    // containing cell will be overridden.
    // TODO: Why do we keep iterating? Is there a reason to return the
    // tooltip of the last cell with a tooltip, instead of the first one?

    auto toolTip = tmp.GetToolTip(point);
    if (!toolTip.empty())
      retval = std::move(toolTip);
  }

  return retval;
}

wxString GroupCell::GetLinkAt(wxPoint point) {
  // No overall rectangle check: an output line can reach beyond GetRect().
  if (IsHidden())
    return {};
  if (EditorCell *editor = GetEditable()) {
    wxString link = editor->GetLinkAt(point);
    if (!link.empty())
      return link;
  }
  if (!GetOutputRect().Contains(point))
    return {};
  for (Cell &tmp : OnDrawList(DisplayedOutput())) {
    wxString link = tmp.GetLinkAt(point);
    if (!link.empty())
      return link;
  }
  return {};
}

bool GroupCell::SetEditableContent(const wxString &text) {
  if (GetEditable()) {
    GetEditable()->SetValue(text);
    return true;
  } else
    return false;
}

void GroupCell::BreakLines() const {
  const Cell * const cell = m_output.get();

  if (cell == nullptr)
    return;

  //  if (NeedsRecalculation(EditorFontSize()))
  m_output->RecalculateList(m_mathFontSize);

  m_output->BreakLines_List();
}

Cell::Range GroupCell::GetCellsInOutput() const {
  if (IsHidden())
    return {};

  // What follows the last label: the result of the last statement, which
  // Maxima's % names. A label would make the text no valid Maxima input, and
  // output without one, as disp() and print() make it, is all there is.
  Range r = {};
  bool startsHere = true;
  for (Cell &tmp : OnDrawList(m_output.get())) {
    if (tmp.GetTextStyle() == TS_LABEL || tmp.GetTextStyle() == TS_USERLABEL) {
      r = {};
      startsHere = true;
      continue;
    }
    if (startsHere)
      r.first = &tmp;
    startsHere = false;
    r.last = &tmp;
  }
  return r;
}

bool GroupCell::FirstLineOnlyEditor() const
{
  return(IsHidden() && (!IsHeading()));
}

// support for hiding text, code cells
void GroupCell::Hide(bool hide) {
  // A section folds instead. Hiding shows less of a cell's editor, and a
  // page break has none: a file in which a page break was marked as hidden
  // crashed wxMaxima as soon as it was opened.
  if (IsFoldable() || !GetEditable())
    return;

  if (IsHidden() == hide)
    return;

  GetEditable()->StyleText();

  Cell::Hide(hide);

  // Don't keep cached versions of scaled images around if they aren't visible
  // at all.
  if (GetLabel())
    GetLabel()->ClearCacheList();

  // Not a plain m_cellsAppended = true: that would suppress the engine
  // notification the ResetSize() below wants to send (MarkNeedsRecalculate()
  // only notifies on the flag's false->true transition).
  MarkNeedsRecalculate();
  ResetSize();
  GetEditable()->ResetSize();
}

void GroupCell::SwitchHide() { Hide(!IsHidden()); }

//
// support for folding/unfolding sections
//
bool GroupCell::HideTree(std::unique_ptr<GroupCell> &&tree) {
  if (m_hiddenTree)
    return false;
  if(tree) {
    m_hiddenTree = std::move(tree);
    m_hiddenTree->SetHiddenTreeParent(this);

    // Clear cached images from cells that are hidden
    for (auto &tmp : OnList(m_hiddenTree.get())) {
      if (tmp.GetLabel())
        tmp.GetLabel()->ClearCacheList();
    }

    MarkNeedsRecalculate();
    return true;
  }
  else
    return false;
}

std::unique_ptr<GroupCell> GroupCell::UnhideTree() {
  if (m_hiddenTree)
    {
      MarkNeedsRecalculate();
      m_hiddenTree->SetHiddenTreeParent(m_hiddenTreeParent);
    }
  return std::move(m_hiddenTree);
}

/**
 * Unfold a tree from the bottom up, when a hidden cell needs to be seen.
 *
 * @return true if any cells were unfolded.
 */
bool GroupCell::RevealHidden() {
  if (!m_hiddenTreeParent)
    return false;
  m_hiddenTreeParent->RevealHidden();
  m_hiddenTreeParent->Unfold();
  return true;
}

/**
 * For every cell in this GroupCell, set m_hiddenTreeParent to parent.
 * This way, the field can be used to traverse up the tree no matter which
 * child we are on. In other words, every child knows its parent node.
 */
void GroupCell::SetHiddenTreeParent(GroupCell *parent, GroupCell *last) {
  for (auto &cell : OnList(this)) {
    cell.m_hiddenTreeParent = parent;
    if (&cell == last)
      break;
  }
}

GroupCell *GroupCell::Fold() {
  if (!IsFoldable() || m_hiddenTree) // already folded?? shouldn't happen
    return nullptr;
  if (GetNext() == nullptr)
    return nullptr;
  GroupType nextgct = GetNext()->GetGroupType(); // groupType of the next cell
  if ((m_groupType == nextgct) || IsLesserGCType(nextgct))
    return nullptr; // if the next gc shouldn't be folded, exit

  // now there is at least one cell to fold (at least m_next)
  GroupCell *end = GetNext();

  while (end != nullptr) {
    if (end->GetLabel())
      end->GetLabel()->ClearCacheList();

    GroupCell *tmp = end->GetNext();
    if (tmp == nullptr)
      break;
    if ((m_groupType == tmp->GetGroupType()) ||
        IsLesserGCType(tmp->GetGroupType()))
      break; // the next one of the end is not suitable for folding, break
    end = tmp;
  }
  wxASSERT(end);

  auto tornOut = CellList::TearOut(GetNext(), end);
  wxASSERT(tornOut.cellOwner);
  m_hiddenTree =
    static_unique_ptr_cast<GroupCell>(std::move(tornOut.cellOwner));
  m_hiddenTree->SetHiddenTreeParent(this);
  MarkNeedsRecalculate();
  return this;
}

// unfolds the m_hiddenTree beneath this cell
// be careful to update m_last if this happens in the main tree in MathCtrl
GroupCell *GroupCell::Unfold() {
  if (!IsFoldable() || !m_hiddenTree)
    return nullptr;

  MarkNeedsRecalculate();
  auto splicedIn = CellList::SpliceInAfter(this, std::move(m_hiddenTree));
  GetNext()->SetHiddenTreeParent(m_hiddenTreeParent,
                                 dynamic_cast<GroupCell *>(splicedIn.lastSpliced));
  return dynamic_cast<GroupCell *>(splicedIn.lastSpliced);
}

GroupCell *GroupCell::FoldAll(std::vector<GroupCell *> *affected) {
  GroupCell *result = nullptr;
  for (auto &tmp : OnList(this)) {
    if (tmp.IsFoldable() && !tmp.m_hiddenTree) {
      tmp.Fold();
      result = &tmp;
      if (affected)
        affected->push_back(&tmp);
    }
    if (tmp.m_hiddenTree != nullptr)
      tmp.m_hiddenTree->FoldAll(affected);
  }
  return result;
}

// unfolds recursively its contents
// if (all) then also calls it on it's m_next
GroupCell *GroupCell::UnfoldAll(std::vector<GroupCell *> *affected) {
  GroupCell *result = nullptr;
  for (auto &tmp : OnList(this)) {
    if (tmp.IsFoldable() && (tmp.m_hiddenTree != nullptr)) {
      tmp.Unfold();
      result = &tmp;
      if (affected)
        affected->push_back(&tmp);
    }
    if (tmp.m_hiddenTree != nullptr)
      tmp.m_hiddenTree->UnfoldAll(affected);
  }
  return result;
}

bool GroupCell::IsLesserGCType(GroupType comparedTo) const {
  switch (m_groupType) {
  case GC_TYPE_CODE:
  case GC_TYPE_TEXT:
  case GC_TYPE_PAGEBREAK:
  case GC_TYPE_IMAGE:
  case GC_TYPE_ATTACHMENT:
    return (comparedTo == GC_TYPE_TITLE) || (comparedTo == GC_TYPE_SECTION) ||
      (comparedTo == GC_TYPE_SUBSECTION) ||
      (comparedTo == GC_TYPE_SUBSUBSECTION) ||
      (comparedTo == GC_TYPE_HEADING5) || (comparedTo == GC_TYPE_HEADING6);
  case GC_TYPE_HEADING6:
    return (comparedTo == GC_TYPE_TITLE) || (comparedTo == GC_TYPE_SECTION) ||
      (comparedTo == GC_TYPE_SUBSECTION) ||
      (comparedTo == GC_TYPE_SUBSUBSECTION) ||
      (comparedTo == GC_TYPE_HEADING5);
  case GC_TYPE_HEADING5:
    return (comparedTo == GC_TYPE_TITLE) || (comparedTo == GC_TYPE_SECTION) ||
      (comparedTo == GC_TYPE_SUBSECTION) ||
      (comparedTo == GC_TYPE_SUBSUBSECTION);
  case GC_TYPE_SUBSUBSECTION:
    return (comparedTo == GC_TYPE_TITLE) || (comparedTo == GC_TYPE_SECTION) ||
      (comparedTo == GC_TYPE_SUBSECTION);
  case GC_TYPE_SUBSECTION:
    return (comparedTo == GC_TYPE_TITLE) || (comparedTo == GC_TYPE_SECTION);
  case GC_TYPE_SECTION:
    return comparedTo == GC_TYPE_TITLE;
  case GC_TYPE_TITLE:
  default:
    return false;
  }
}

bool GroupCell::IsHeading() const {
  switch (m_groupType) {
  case GC_TYPE_HEADING6:
  case GC_TYPE_HEADING5:
  case GC_TYPE_SUBSUBSECTION:
  case GC_TYPE_SUBSECTION:
  case GC_TYPE_SECTION:
  case GC_TYPE_TITLE:
    return true;
  default:
    return false;
  }
}

void GroupCell::Number(int &section, int &subsection, int &subsubsection,
                       int &heading5, int &heading6, int &image) const {
  for (auto const &tmp : OnList(this)) {
    switch (tmp.m_groupType) {
    case GC_TYPE_TITLE:
      section = subsection = subsubsection = heading5 = heading6 = 0;
      break;
    case GC_TYPE_SECTION:
      section++;
      subsection = subsubsection = heading5 = heading6 = 0;
      {
        wxString num = wxS("  ");
        num << section << wxS(" ");
        tmp.m_inputLabel->SetValue(num);
        tmp.m_inputLabel->SetStyle(TS_SECTION);
      }
      break;
    case GC_TYPE_SUBSECTION:
      subsubsection = heading5 = heading6 = 0;
      subsection++;
      {
        wxString num = wxS("  ");
        num << section << wxS(".") << subsection << wxS(" ");
        tmp.m_inputLabel->SetValue(num);
        tmp.m_inputLabel->SetStyle(TS_SUBSECTION);
      }
      break;
    case GC_TYPE_SUBSUBSECTION:
      heading5 = heading6 = 0;
      subsubsection++;
      {
        wxString num = wxS("  ");
        num << section << wxS(".") << subsection << wxS(".") << subsubsection
            << wxS(" ");
        tmp.m_inputLabel->SetValue(num);
        tmp.m_inputLabel->SetStyle(TS_SUBSUBSECTION);
      }
      break;
    case GC_TYPE_HEADING5:
      heading5++;
      heading6 = 0;
      {
        wxString num = wxS("  ");
        num << section << wxS(".") << subsection << wxS(".") << subsubsection
            << wxS(".") << heading5 << wxS(" ");
        tmp.m_inputLabel->SetValue(num);
        tmp.m_inputLabel->SetStyle(TS_HEADING5);
      }
      break;
    case GC_TYPE_HEADING6:
      heading6++;
      {
        wxString num = wxS("  ");
        num << section << wxS(".") << subsection << wxS(".") << subsubsection
            << wxS(".") << heading5 << wxS(".") << heading6 << wxS(" ");
        tmp.m_inputLabel->SetValue(num);
        tmp.m_inputLabel->SetStyle(TS_HEADING6);
      }
      break;
    case GC_TYPE_IMAGE:
      image++;
      {
        wxString num = wxString::Format(_("Figure %d:"), image);
        tmp.m_inputLabel->SetValue(num);
      }
      break;
    default:
      break;
    }

    if (IsFoldable() && tmp.m_hiddenTree)
      tmp.m_hiddenTree->Number(section, subsection, subsubsection, heading5,
                               heading6, image);
  }
}

bool GroupCell::IsMainInput(const Cell *active) const {
  return active && active == m_inputLabel->GetNext();
}

bool GroupCell::Contains(GroupCell *cell) const {
  for (auto const &tmp : OnList(this)) {
    // If this is the cell we search for we can end the search.
    if (&tmp == cell)
      return true;

    // If this cell contains a hidden tree we have to search that at well.
    if ((tmp.IsFoldable()) && (tmp.GetHiddenTree()) != nullptr) {
      if (tmp.GetHiddenTree()->Contains(cell))
        return true;
    }
  }

  return false;
}

#if wxUSE_ACCESSIBILITY
wxAccStatus GroupCell::GetName(int childId, wxString *name) const {
  if (!name)
    return wxACC_FAIL;

  if (childId != 0) {
    Cell *childCell = nullptr;
    if (GetChild(childId, &childCell) == wxACC_OK && childCell)
      return childCell->GetName(0, name);
    return wxACC_FAIL;
  }

  // ToString() produces "label input\noutput" which is the most useful
  // text to read aloud for this group
  *name = ToString();
  return name->empty() ? wxACC_NOT_IMPLEMENTED : wxACC_OK;
}

wxAccStatus GroupCell::GetDescription(int childId,
                                      wxString *description) const {
  if (description == nullptr)
    return wxACC_FAIL;

  if (childId == 0) {
    switch (m_groupType) {
    case GC_TYPE_PAGEBREAK:
      *description = _("A page break");
      break;
    case GC_TYPE_CODE:
      *description = _("A Maxima input cell with its output");
      break;
    case GC_TYPE_TEXT:
      *description = _("A text cell");
      break;
    case GC_TYPE_SECTION:
      *description = _("A section heading");
      break;
    case GC_TYPE_SUBSECTION:
      *description = _("A subsection heading");
      break;
    case GC_TYPE_SUBSUBSECTION:
      *description = _("A sub-subsection heading");
      break;
    case GC_TYPE_HEADING5:
      *description = _("A heading");
      break;
    case GC_TYPE_HEADING6:
      *description = _("A heading");
      break;
    case GC_TYPE_TITLE:
      *description = _("A title");
      break;
    case GC_TYPE_IMAGE:
      *description = _("An image cell");
      break;
    case GC_TYPE_ATTACHMENT:
      *description = _("A file attached to the worksheet");
      break;
    default:
      *description = _("A worksheet cell");
      break;
    }
    return wxACC_OK;
  } else {
    Cell *childCell = nullptr;
    if (GetChild(childId, &childCell) == wxACC_OK) {
      return childCell->GetDescription(0, description);
    }
  }

  (*description).Clear();
  return wxACC_FAIL;
}

wxAccStatus GroupCell::GetLocation(wxRect &rect, int elementId) {
  if (elementId == 0) {
    wxScrolledCanvas *ws = m_configuration->GetWorkSheet();
    if (!ws)
      return wxACC_FAIL;

    // Get cell rectangle in worksheet coordinates
    rect = GetRect();

    // Our GroupCell handles the hcaret below the cell, as well as its contents
    rect.SetBottom(rect.GetBottom() + m_configuration->GetGroupSkip());

    // If we are the 1st groupcell of the worksheet we handle the hcaret above
    // this cell, too.
    if (!GetPrevious())
      rect.SetTop(rect.GetTop() - m_configuration->GetGroupSkip());

    // Convert to window coordinates by subtracting scroll position
    int x, y;
    ws->GetViewStart(&x, &y);
    int ppuX, ppuY;
    ws->GetScrollPixelsPerUnit(&ppuX, &ppuY);
    rect.Offset(-x * ppuX, -y * ppuY);

    // Clip to visible region of the worksheet
    wxRect clientRect = ws->GetClientRect();
    rect.Intersect(clientRect);

    if (rect.IsEmpty()) {
      // Cell is completely scrolled out of view
      rect = wxRect(0, 0, 0, 0);
    } else {
      // Convert to screen coordinates
      wxPoint screenPos = ws->ClientToScreen(rect.GetTopLeft());
      rect.SetTopLeft(screenPos);
    }

    return wxACC_OK;
  } else {
    Cell *childCell = nullptr;
    if (GetChild(elementId, &childCell) == wxACC_OK && childCell)
      return childCell->GetLocation(rect, 0);
  }
  return wxACC_FAIL;
}

wxAccStatus GroupCell::GetRole(int childId, wxAccRole *role) const {
  if (!role)
    return wxACC_FAIL;

  if (childId == 0)
    return (*role = wxROLE_SYSTEM_GROUPING), wxACC_OK;

  Cell *childCell = nullptr;
  if (GetChild(childId, &childCell) == wxACC_OK && childCell)
    return childCell->GetRole(0, role);

  return wxACC_FAIL;
}

#endif

void CellList::Check(const GroupCell *c) {
  if (!c)
    return;
  wxASSERT_MSG(!c->m_next || dynamic_cast<GroupCell *>(c->m_next.get()),
               _("Bug: The successor to a GroupCell is not a GroupCell."));
  wxASSERT_MSG(!c->m_previous || dynamic_cast<GroupCell *>(c->m_previous),
               _("Bug: The predecessor to a GroupCell is not a GroupCell."));
  CellList::Check(static_cast<const Cell *>(c));
}

wxString GroupCell::m_lookalikeChars(wxS("µ") wxS("\u03bc") wxS("\u2126") wxS("\u03a9") wxS("C") wxS(
                                                                                                     "\u03F2") wxS("C") wxS("\u0421") wxS("\u03F2") wxS("\u0421") wxS("A")
                                     wxS("\u0391") wxS("A") wxS("\u0410") wxS("\u0391") wxS("\u0410") wxS(
                                                                                                          "M") wxS("\u0392") wxS("E") wxS("\u0395") wxS("E") wxS("\u0415")
                                     wxS("\u0415") wxS("\u0395") wxS("Z") wxS("\u0396") wxS("H") wxS(
                                                                                                     "\u0397") wxS("H") wxS("\u041D") wxS("\u0397") wxS("\u041D")
                                     wxS("I") wxS("\u0399") wxS("I") wxS("\u0406") wxS("l") wxS(
                                                                                                "\u0406") wxS("K") wxS("\u039A")
                                     wxS("K") wxS("\u041A") wxS("\u039A") wxS("\u041A") wxS("\u212a") wxS(
                                                                                                          "\u041A") wxS("K") wxS("\u212A") wxS("M") wxS("\u041c") wxS("\u039C")
                                     wxS("\u041c") wxS("M") wxS("\u039C") wxS("N") wxS("\u039D") wxS("O") wxS(
                                                                                                              "\u039F") wxS("O") wxS("\u041E") wxS("\u039F") wxS("\u041E") wxS("\u039F")
                                     wxS("\u041E") wxS("P") wxS("\u03A1") wxS("X") wxS("\u0425") wxS("e") wxS(
                                                                                                              "\u0435") wxS("p") wxS("\u0440") wxS("x") wxS("\u0445") wxS("y")
                                     wxS("\u0443") wxS("P") wxS("\u0420") wxS("\u03A1") wxS(
                                                                                            "\u0420") wxS("T") wxS("\u03A4") wxS("T") wxS("\u0422") wxS("\u03A4")
                                     wxS("\u0422") wxS("Y") wxS("\u03A5") wxS("\u212a") wxS(
                                                                                            "\u039A") wxS("l") wxS("I") wxS("B")
                                     wxS("\u0392") wxS("S") wxS("\u0405") wxS("\u0392") wxS(
                                                                                            "\u0412") wxS("B") wxS("\u0412") wxS("J")
                                     wxS("\u0408") wxS("a") wxS("\u0430") wxS(
                                                                              "o") wxS("\u03bf") wxS("\u03a3") wxS("\u2211")
                                     wxS("o") wxS("\u043e") wxS("\u03bf") wxS(
                                                                              "\u043e") wxS("c") wxS("\u0441") wxS("s")
                                     wxS("\u0455") wxS("t") wxS("\u03c4") wxS(
                                                                              "u") wxS("\u03c5") wxS("x") wxS("\u03c7")
                                     wxS("ü") wxS("\u03cb") wxS("\u0460") wxS(
                                                                              "\u03c9") wxS("\u0472") wxS("\u0398")
                                     wxS("У") wxS("Y") wxS("У") wxS(
                                                                    "y") wxS("ѡ") wxS("ω")
                                     wxS("Ѳ") wxS("Θ") wxS(
                                                           "θ") wxS("ѳ") wxS("ø")
                                     wxS("⌀") wxS("∅") wxS(
                                                           "⊘") wxS("∅")
                                     wxS("⌀") wxS(
                                                  "ø") wxS("⊘")
                                     wxS("ø") wxS(
                                                  "∅")
                                     wxS("⌀") wxS(
                                                  "⊘"));

AttachmentCell *GroupCell::GetAttachment() const {
  if (m_groupType != GC_TYPE_ATTACHMENT)
    return nullptr;
  // The first output cell sits in the label slot, see AppendOutput().
  return dynamic_cast<AttachmentCell *>(GetLabel());
}

wxString GroupCell::AttachmentFallbackText() const {
  wxString text;
  if (const AttachmentCell *attachment = GetAttachment())
    text = attachment->FallbackNote();
  if (GetEditable() && !GetEditable()->GetValue().IsEmpty()) {
    if (!text.IsEmpty())
      text += wxS('\n');
    text += GetEditable()->GetValue();
  }
  return text;
}

std::ostream& operator<<(std::ostream& out, const GroupType grouptype){
  std::string result;
  switch(grouptype){
  case GC_TYPE_INVALID: result = "GC_TYPE_INVALID"; break;
  case GC_TYPE_CODE: result = "GC_TYPE_CODE"; break;
  case GC_TYPE_TITLE: result = "GC_TYPE_TITLE"; break;
  case GC_TYPE_SECTION: result = "GC_TYPE_SECTION"; break;
  case GC_TYPE_SUBSECTION: result = "GC_TYPE_SUBSECTION"; break;
  case GC_TYPE_SUBSUBSECTION: result = "GC_TYPE_SUBSUBSECTION"; break;
  case GC_TYPE_HEADING5: result = "GC_TYPE_HEADING5"; break;
  case GC_TYPE_HEADING6: result = "GC_TYPE_HEADING6"; break;
  case GC_TYPE_TEXT: result = "GC_TYPE_TEXT"; break;
  case GC_TYPE_IMAGE: result = "GC_TYPE_IMAGE"; break;
  case GC_TYPE_PAGEBREAK: result = "GC_TYPE_PAGEBREAK"; break;
  case GC_TYPE_ATTACHMENT: result = "GC_TYPE_ATTACHMENT"; break;
  default: result = "!!!Bug: Unknown GroupCell type!!!";
  }
  return out << result;
}
