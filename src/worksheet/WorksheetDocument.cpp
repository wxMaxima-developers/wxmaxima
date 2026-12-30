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
  Implementation of WorksheetDocument's structural edits - see
  WorksheetDocument.h. Kept in a .cpp (rather than inline in the header) so the
  cell-list surgery does not have to be recompiled by every Worksheet.h user.
*/

#include "WorksheetDocument.h"
#include "WorksheetDocumentView.h"
#include "cells/CellList.h"
#include "cells/CellPtr.h"
#include "cells/GroupCell.h"

void WorksheetDocument::SetSaved(bool saved) {
  if (m_saved == saved)
    return;
  m_saved = saved;
  if (m_view)
    m_view->NotifySavedStateChanged();
}

GroupCell *WorksheetDocument::GetLastCell() const {
  // Folding hides the last cell in its heading, and unfolding adds cells behind
  // the heading: neither goes through InsertCells(), which keeps m_last.
  if (m_last && !m_last->GetNext() && !m_last->GetHiddenTreeParent())
    return m_last;
  GroupCell *last = m_tree.get();
  if (last)
    last = last->last();
  m_last = last;
  return m_last;
}

void WorksheetDocument::NumberSections() const {
  int s, sub, subsub, h5, h6, i;
  s = sub = subsub = i = h5 = h6 = 0;
  if (m_tree)
    m_tree->Number(s, sub, subsub, h5, h6, i);
}

GroupCell *WorksheetDocument::InsertCells(std::unique_ptr<GroupCell> &&cells,
                                          GroupCell *where) {
  if (!cells)
    return nullptr; // nothing to insert

  if (m_view)
    m_view->NotifyAdjustSizeNeeded();
  bool renumbersections = false; // only renumber when true

  // Find the last cell in the tree that is to be inserted, and note whether any
  // of the inserted cells force the section numbering to be redone.
  GroupCell *lastOfCellsToInsert = cells.get();
  if (lastOfCellsToInsert->IsFoldable() ||
      (lastOfCellsToInsert->GetGroupType() == GC_TYPE_IMAGE))
    renumbersections = true;
  while (lastOfCellsToInsert->GetNext()) {
    if (lastOfCellsToInsert->IsFoldable() ||
        (lastOfCellsToInsert->GetGroupType() == GC_TYPE_IMAGE))
      renumbersections = true;
    lastOfCellsToInsert = lastOfCellsToInsert->GetNext();
  }

  if (!m_tree) {
    m_tree = std::move(cells);
    m_last = lastOfCellsToInsert;
  } else if (!where) {
    CellList::SpliceInAfter(lastOfCellsToInsert, std::move(m_tree));
    if (m_view)
      m_view->NotifyRedraw(cells.get());
    m_tree = std::move(cells);
    m_last = nullptr; // finding new last is easier via GetLastCell()
  } else {
    if (where == m_last)
      m_last = lastOfCellsToInsert;
    else
      m_last = nullptr;
    CellList::SpliceInAfter(where, std::move(cells), lastOfCellsToInsert);
    // make sure m_last still points to the last cell of the worksheet!!
  }

  if (renumbersections)
    NumberSections();

  GroupCell *recalcStart = nullptr;
  if (where)
    recalcStart = where->GetNext();
  if (!recalcStart)
    recalcStart = m_tree.get();

  if (recalcStart && m_view) {
    m_view->NotifyRecalculation(recalcStart);
    // Also report the last inserted cell, so the layout engine's dirty range
    // covers the whole insertion, not just its first cell.
    if (lastOfCellsToInsert && lastOfCellsToInsert != recalcStart)
      m_view->NotifyRecalculation(lastOfCellsToInsert);
  }
  SetSaved(false); // document has been modified

  // AdjustSize() is intentionally NOT triggered directly here. Cell positions
  // are stale at this point (recalculation has only been scheduled, not
  // executed). Calling AdjustSize() with stale positions would compute a
  // virtualHeight that is too small, causing wxWidgets to clamp the scroll
  // position and jump the view to the top. NotifyAdjustSizeNeeded() (above)
  // ensures that RecalculateIfNeeded() will call AdjustSize() after positions
  // are correct.
  return lastOfCellsToInsert;
}

namespace {
//! Does the working group hide in the cells folded away under this cell?
bool HiddenTreeContains(const GroupCell &cell, const GroupCell *searched) {
  for (const GroupCell &tmp : OnList(cell.GetHiddenTree()))
    if ((&tmp == searched) || HiddenTreeContains(tmp, searched))
      return true;
  return false;
}

//! Takes a cell and all cells folded away under it out of the queue
void RemoveFromQueue(GroupCell &cell, EvaluationQueue &queue) {
  queue.Remove(&cell);
  for (GroupCell &tmp : OnList(cell.GetHiddenTree()))
    RemoveFromQueue(tmp, queue);
}
} // namespace

bool WorksheetDocument::CanRemoveCells(GroupCell *start,
                                      const GroupCell *end) const {
  if (!start || !end)
    return false;

  // We refuse deletion of a cell maxima is currently evaluating, folded away
  // or not.
  const GroupCell *const workingGroup = m_cellPointers.GetWorkingGroup();
  for (const GroupCell &tmp : OnList(start)) {
    if (workingGroup &&
        ((&tmp == workingGroup) || HiddenTreeContains(tmp, workingGroup)))
      return false;

    if (&tmp == end)
      return true;
  }

  return true;
}

std::unique_ptr<GroupCell> WorksheetDocument::RemoveCells(GroupCell *start,
                                                          GroupCell *end) {
  if (!CanRemoveCells(start, end))
    return nullptr;

  // check if chapters or sections need to be renumbered
  bool renumber = false;
  for (auto &tmp : OnList(start)) {
    RemoveFromQueue(tmp, m_evaluationQueue);

    if (tmp.IsFoldable() || (tmp.GetGroupType() == GC_TYPE_IMAGE))
      renumber = true;

    // Don't keep cached versions of scaled images around in the undo buffer.
    if (tmp.GetOutput())
      tmp.GetOutput()->ClearCacheList();

    if (&tmp == end)
      break;
  }

  GroupCell *cellBeforeStart = start->GetPrevious();

  auto tornOut = CellList::TearOut(start, end);
  m_last = nullptr;
  if (!tornOut.cellOwner) {
    wxASSERT(m_tree.get() == tornOut.cell);
    tornOut.cellOwner = std::move(m_tree);
    m_tree = dynamic_unique_ptr_cast<GroupCell>(std::move(tornOut.tailOwner));
  }
  auto removed = static_unique_ptr_cast<GroupCell>(std::move(tornOut.cellOwner));

  if (renumber)
    NumberSections();

  if (m_view) {
    // Geometry above the deleted region is unaffected: recalculate starting
    // at the cell before it (or from the new tree start if we deleted at the
    // top). If both are null the whole document was just emptied - nothing
    // left to recalculate (RequestRecalculation() requires a non-null start).
    GroupCell *recalcStart = cellBeforeStart ? cellBeforeStart : m_tree.get();
    if (recalcStart)
      m_view->NotifyRecalculation(recalcStart);
    m_view->NotifyRedraw(nullptr);
  }
  SetSaved(false);

  return removed;
}

bool WorksheetDocument::CanApplyTreeAction(const UndoActions &actions) const {
  if (actions.empty())
    return false;

  // An action can consist of several steps, which are undone together (see
  // TreeUndoManager::AppendAction()). Each of them that deletes cells must be
  // allowed to: undoing only the others would leave half an action applied,
  // e.g. a redone merge's text in the first cell with the cells it came from
  // still below it.
  for (auto step = actions.begin(); step != actions.end(); ++step) {
    if ((step != actions.begin()) && !step->m_partOfAtomicAction)
      break;
    if (step->m_newCellsEnd && !CanRemoveCells(step->m_start, step->m_newCellsEnd))
      return false;
  }
  return true;
}

WorksheetDocument::TextUndoResult
WorksheetDocument::UndoTextChange(const TreeUndoAction &action,
                                  UndoActions *undoForThisOperation) {
  if (!action.m_start || !m_tree->Contains(action.m_start))
    return TextUndoResult::CellGone;

  EditorCell *ed = action.m_start->GetEditable();

  // If this action actually does do nothing - the caller should try the next
  // one instead.
  if ((action.m_oldText == ed->GetValue()) ||
      (action.m_oldText + wxS(";") == ed->GetValue()))
    return TextUndoResult::NoOpSkipped;

  // Document the current state of this cell (including cursor/selection) so
  // the next action can be undone (i.e. this undo can itself be redone).
  undoForThisOperation->emplace_front(
    action.m_start, ed->GetValue(),
    static_cast<long long>(ed->SelectionStart()),
    static_cast<long long>(ed->SelectionEnd()));

  // Revert the old cell state.
  ed->SetValue(action.m_oldText);

  // Restore the cursor/selection that was recorded when this undo entry was
  // saved.
  if (action.m_oldSelStart >= 0) {
    long long selEnd =
      (action.m_oldSelEnd >= 0) ? action.m_oldSelEnd : action.m_oldSelStart;
    ed->SetSelection(static_cast<size_t>(action.m_oldSelStart),
                     static_cast<size_t>(selEnd));
  }

  wxASSERT_MSG(!action.m_newCellsEnd,
               _("Bug: Got a request to first change the contents of a cell "
                 "and to then undelete it."));
  wxASSERT_MSG(!action.m_oldCells, _("Bug: Undo action with both cell "
                                     "contents change and cell addition."));
  return TextUndoResult::Applied;
}

void WorksheetDocument::RecordFoldUndo(const std::vector<GroupCell *> &affected,
                                       TreeUndoAction::FoldDirection direction) {
  if (affected.empty())
    return;

  m_treeUndo.ClearRedoActionList();
  // Pushed newest-first (emplace_front), so the LAST entry pushed here (the
  // first cell FoldAll()/UnfoldAll() actually touched) ends up as the atomic
  // group's un-marked tail -- see TreeUndoManager::AppendAction().
  for (std::size_t i = 0; i < affected.size(); ++i) {
    m_treeUndo.UndoStack().emplace_front(affected[i], direction);
    if (i + 1 < affected.size())
      m_treeUndo.AppendAction();
  }
}

GroupCell *WorksheetDocument::Fold(GroupCell *which) {
  if (!which || !which->IsFoldable() || which->GetHiddenTree())
    return {};

  GroupCell *result = which->Fold();

  if (result) { // something has folded
    OutputChanged();
    m_treeUndo.ClearRedoActionList();
    m_treeUndo.UndoStack().emplace_front(which, TreeUndoAction::FoldDirection::Folded);
  }

  return result;
}

GroupCell *WorksheetDocument::Unfold(GroupCell *which) {
  if (!which || !which->IsFoldable() || !which->GetHiddenTree())
    return {};

  GroupCell *result = which->Unfold();

  if (result) { // something has unfolded
    OutputChanged();
    m_treeUndo.ClearRedoActionList();
    m_treeUndo.UndoStack().emplace_front(which, TreeUndoAction::FoldDirection::Unfolded);
  }

  return result;
}

GroupCell *WorksheetDocument::ToggleFold(GroupCell *which) {
  if (!which || !which->IsFoldable())
    return {};

  return which->GetHiddenTree() ? Unfold(which) : Fold(which);
}

GroupCell *WorksheetDocument::ToggleFoldAll(GroupCell *which) {
  if (!which || !which->IsFoldable())
    return {};

  bool wasFolded = which->GetHiddenTree() != nullptr;
  std::vector<GroupCell *> affected;
  GroupCell *result =
    wasFolded ? which->UnfoldAll(&affected) : which->FoldAll(&affected);

  if (result) { // something has folded/unfolded
    OutputChanged();
    RecordFoldUndo(affected, wasFolded ? TreeUndoAction::FoldDirection::Unfolded
                                       : TreeUndoAction::FoldDirection::Folded);
  }

  return result;
}

void WorksheetDocument::FoldAll() {
  if (m_tree) {
    std::vector<GroupCell *> affected;
    m_tree->FoldAll(&affected);
    OutputChanged();
    RecordFoldUndo(affected, TreeUndoAction::FoldDirection::Folded);
  }
}

void WorksheetDocument::UnfoldAll() {
  if (m_tree) {
    std::vector<GroupCell *> affected;
    m_tree->UnfoldAll(&affected);
    OutputChanged();
    RecordFoldUndo(affected, TreeUndoAction::FoldDirection::Unfolded);
  }
}

bool WorksheetDocument::CanEdit() const {
  if (!m_cellPointers.GetSelectionStart() ||
      m_cellPointers.GetSelectionEnd() != m_cellPointers.GetSelectionStart())
    return false;

  if (!m_cellPointers.GetSelectionStart()->IsEditable())
    return false;

  if (!m_cellPointers.GetSelectionStart()->GetPrevious())
    return false;

  if (m_cellPointers.GetSelectionStart()->GetPrevious()->GetType() !=
      MC_TYPE_MAIN_PROMPT)
    return false;

  return true;
}

bool WorksheetDocument::CanDeleteSelection() const {
  if (!m_cellPointers.HasCellsSelected())
    return false;

  return CanRemoveCells(m_cellPointers.GetSelectionStart()->GetGroup(),
                        m_cellPointers.GetSelectionEnd()->GetGroup());
}

bool WorksheetDocument::CanMergeSelection() const {
  // We cannot merge cells if not at least two cells are selected
  if (m_cellPointers.GetSelectionStart() == m_cellPointers.GetSelectionEnd())
    return false;

  // Parts of a cell's output are selected, not cells
  if (m_cellPointers.GetSelectionStart() &&
      (m_cellPointers.GetSelectionStart()->GetType() != MC_TYPE_GROUP))
    return false;

  // We cannot merge cells if we cannot delete the cells that are
  // removed during the merge.
  if (!CanDeleteSelection())
    return false;

  return true;
}

bool WorksheetDocument::IsSelected(CellType type) const {
  return m_cellPointers.GetSelectionStart() &&
    m_cellPointers.GetSelectionStart()->GetType() == type &&
    ((type != MC_TYPE_IMAGE && type != MC_TYPE_SLIDE) ||
     m_cellPointers.GetSelectionStart() == m_cellPointers.GetSelectionEnd());
}

bool WorksheetDocument::IsSelectionInWorkingGroup() const {
  return m_cellPointers.GetSelectionStart() && m_cellPointers.GetWorkingGroup() &&
    m_cellPointers.GetSelectionStart()->GetGroup() == m_cellPointers.GetWorkingGroup();
}

bool WorksheetDocument::CanUndoInsideCell() const {
  return m_cellPointers.GetActiveCell() && m_cellPointers.GetActiveCell()->CanUndo();
}

bool WorksheetDocument::CanRedoInsideCell() const {
  return m_cellPointers.GetActiveCell() && m_cellPointers.GetActiveCell()->CanRedo();
}
