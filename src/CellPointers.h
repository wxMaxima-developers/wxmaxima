// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//  Copyright (C) 2014-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
//  Copyright (C) 2020      Kuba Ober <kuba@bertec.com>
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

#ifndef WXMAXIMA_CELLPOINTERS_H
#define WXMAXIMA_CELLPOINTERS_H

#include "cells/Cell.h"
#include "cells/MatrixBlock.h"
#include <cstddef>
#include <optional>
#include <utility>
#include <wx/string.h>
#include <vector>

class wxWindow;
template<class T> class wxScrolled;
using wxScrolledCanvas = wxScrolled<wxWindow>;

class EditorCell;
class TextCell;

/*! The document-model half of the cell-pointer registry.

  These pointers describe the edited document itself: what is selected, which
  editor is active or answering maxima's question, which text cell maxima's
  incoming output is appended to, which group cell maxima is working on, and
  which group cells hold errors. None of them depend on how the document is
  displayed, so this half will eventually be owned by WorksheetDocument.

  Every stored pointer is a CellPtr, which auto-nulls when its cell is
  destroyed, so a stale reference reads as null instead of dangling.
*/
class DocumentCellPointers
{
public:
  //! A list of editor cells containing error messages.
  class ErrorList
  {
  public:
    ErrorList() = default;
    //! Is the list of errors empty?
    bool Empty() const { return m_errors.empty(); }
    //! Remove one specific GroupCell from the list of errors
    void Remove(GroupCell * cell);
    //! Does the list of GroupCell with errors contain cell?
    bool Contains(GroupCell * cell) const;
    //! Mark this GroupCell as containing errors
    void Add(GroupCell * cell);
    //! The first GroupCell with error that is still in the list
    GroupCell *FirstError() const;
    //! The last GroupCell with errors in the list
    GroupCell *LastError() const;
    //! Empty the list of GroupCells with errors
    void Clear() { m_errors.clear(); }
  private:
    //! A list of GroupCells that contain errors
    std::vector<CellPtr<GroupCell>> m_errors;
  };

  //! Returns the cell maxima currently works on. nullptr if there isn't such a cell.
  /*!
    \param resortToLast true = if we already have set the cell maxima works on to nullptr
    use the last cell maxima was known to work on.
  */
  GroupCell *GetWorkingGroup(bool resortToLast = false) const;
  /*! Sets the cell maxima currently works on. nullptr if there isn't such a cell.

    Also forgets the statement SetEvaluatingStatement() marked whenever this
    changes the working group: that range belongs to the command that was
    sent, and must not come back to life when the same cell becomes the
    working group again for a command that brought no range of its own.
  */
  void SetWorkingGroup(GroupCell *group);
  //! The last group cell maxima was working on (regardless of the current one).
  GroupCell *GetLastWorkingGroup() const { return m_lastWorkingGroup; }

  //! Are any whole cells (as opposed to text inside an editor) selected?
  bool HasCellsSelected() const { return m_selectionStart && m_selectionEnd; }

  //! The first cell of the currently selected range of cells, or null. Returned
  //! by reference so callers keep the CellPtr conveniences (CastAs<>,
  //! auto-nulling) without a raw-pointer copy.
  const CellPtr<Cell> &GetSelectionStart() const { return m_selectionStart; }
  //! The last cell of the currently selected range of cells, or null.
  const CellPtr<Cell> &GetSelectionEnd() const { return m_selectionEnd; }
  //! Set the first cell of the selected range (may be null).
  //! Forgets any selected matrix block, see SetSelectedMatrixBlock().
  void SetSelectionStart(Cell *cell) {
    m_selectionStart = cell; m_blockMatrix = {}; m_textFirst = {};
  }
  //! Set the last cell of the selected range (may be null).
  //! Forgets any selected matrix block, see SetSelectedMatrixBlock().
  void SetSelectionEnd(Cell *cell) {
    m_selectionEnd = cell; m_blockMatrix = {}; m_textFirst = {};
  }

  /*! Characters selected in a run of text cells (GH #825)

    \p first and \p last are the first and last cell of the run, in the order
    they are drawn; \p from is the character position in \p first the
    selection starts at, \p to the one in \p last it ends at (see
    TextCell::CharacterIndexAt()). Cells in between are selected as a whole.
  */
  struct TextRange
  {
    Cell *first = nullptr;
    std::size_t from = 0;
    Cell *last = nullptr;
    std::size_t to = 0;
    bool operator==(const TextRange &) const = default;
  };
  /*! Select only some of the characters of a run of text cells (GH #825)

    Like SetSelectedMatrixBlock() this is a refinement of an ordinary
    selection: the cells first to last are selected, and everything that
    looks at whole cells still sees them. What is copied is just the
    characters, though.
  */
  void SetSelectedText(const TextRange &range) {
    m_selectionStart = range.first;
    m_selectionEnd = range.last;
    m_blockMatrix = {};
    m_textFirst = range.first;
    m_textLast = range.last;
    m_textFrom = range.from;
    m_textTo = range.to;
  }
  /*! The characters selected in a run of text cells, if only some are

    Valid only while the selection is exactly the cells they were chosen in.
    Changing the selection in any other way forgets them -- so whatever
    selects whole cells, groups or matrix entries never has to know about
    this, and can't pick up a stale range later.
  */
  std::optional<TextRange> GetSelectedText() const {
    if (m_textFirst && m_textLast && (m_selectionStart == m_textFirst) &&
        (m_selectionEnd == m_textLast))
      return TextRange{m_textFirst.get(), m_textFrom, m_textLast.get(), m_textTo};
    return std::nullopt;
  }

  /*! Narrow the selection to a block of one matrix's entries (GH #2345)

    Selects matrix -- which must be a MatrCell -- and remembers that only
    the block with the corners anchor and corner is meant. Every copy of the
    selection then copies just that sub-matrix.

    The anchor is the corner that stays put: where a drag started. The other
    corner is the one Shift+arrow keys move (GH #2370).

    \param wholeMatrix true if the block covers every entry. The selection is
    then an ordinary whole-matrix one -- GetSelectedMatrixBlock() returns
    nothing -- but the corners are still remembered, so the keyboard can
    shrink it back into a block.
  */
  void SetSelectedMatrixBlock(Cell *matrix, const MatrixEntry &anchor,
                              const MatrixEntry &corner,
                              bool wholeMatrix = false) {
    m_selectionStart = matrix;
    m_selectionEnd = matrix;
    m_blockMatrix = matrix;
    m_textFirst = {};
    m_blockAnchor = anchor;
    m_blockCorner = corner;
    m_blockIsWholeMatrix = wholeMatrix;
  }
  /*! The selected block of a matrix's entries, if only a block is selected

    Valid only while the selection is exactly the matrix the block was chosen
    in. Changing the selection in any way forgets the block, so a matrix
    selected later -- or the same one, selected as a whole -- never picks up a
    stale one.
  */
  std::optional<MatrixBlock> GetSelectedMatrixBlock() const {
    if (IsBlockMatrixSelected() && !m_blockIsWholeMatrix)
      return MatrixBlock::Spanning(m_blockAnchor, m_blockCorner);
    return std::nullopt;
  }
  //! The two corners of a selected block: the anchor first, then the moving one
  struct BlockCorners
  {
    MatrixEntry anchor;
    MatrixEntry corner;
  };
  /*! The corners of the selected block, even if it has grown to the whole matrix

    What the keyboard needs in order to grow or shrink the block (GH #2370).
    Valid under the same condition as GetSelectedMatrixBlock(), except that it
    is also returned while the block covers the whole matrix.
  */
  std::optional<BlockCorners> GetSelectedMatrixBlockCorners() const {
    if (IsBlockMatrixSelected())
      return BlockCorners{m_blockAnchor, m_blockCorner};
    return std::nullopt;
  }

  // The out-of-line definitions convert a CellPtr to (or a raw pointer from)
  // EditorCell*/TextCell*, which needs the complete type this header only
  // forward-declares.
  //! The editor cell maxima's current question is being answered in, or null.
  EditorCell *GetAnswerCell() const;
  //! Set the editor cell maxima's current question is answered in.
  void SetAnswerCell(EditorCell *cell);
  //! Forget the editor cell that held maxima's current question.
  void ClearAnswerCell() { m_answerCell = {}; }
  //! Forget the question editor if it belongs to group, e.g. because that
  //! group's output is being reset or the group is going away.
  void ClearAnswerCellIfInGroup(GroupCell *group);

  //! The text cell the text maxima is currently sending us is being appended to.
  TextCell *GetCurrentTextCell() const;
  //! Set the text cell maxima's incoming text is being appended to (may be null).
  void SetCurrentTextCell(TextCell *cell);

  //! The editor cell the blinking text cursor is in, or null.
  EditorCell *GetActiveCell() const;
  //! Set the editor cell the blinking text cursor is in (may be null).
  void SetActiveCell(EditorCell *cell);
  //! Forget the editor cell the text cursor was in.
  void ClearActiveCell() { m_activeCell = {}; }

  //! The currently selected string, or empty.
  const wxString &GetSelectionString() const { return m_selectionString; }
  //! Set the currently selected string.
  void SetSelectionString(const wxString &str) { m_selectionString = str; }
  //! Forget the currently selected string.
  void ClearSelectionString() { m_selectionString.Clear(); }

  //! The list of cells maxima has complained about errors in.
  ErrorList &GetErrorList() { return m_errorList; }
  //! The list of cells maxima has complained about errors in (read-only view).
  const ErrorList &GetErrorList() const { return m_errorList; }

  /*! The statement of the working group's cell that Maxima is evaluating now

    A half-open range [start, end) into the text of \p editor, which
    EditorCell::Draw() highlights. \p text is that text at the time: the range
    only means something while the cell still reads the same. The mark is
    only drawn while \p editor's group is the working group, so it vanishes
    by itself as soon as Maxima has answered.
  */
  void SetEvaluatingStatement(EditorCell *editor, std::size_t start,
                              std::size_t end, const wxString &text);
  /*! The statement range SetEvaluatingStatement() set for \p editor

    Empty unless \p editor is the cell that statement is in, its group is the
    one Maxima works on and its text is still \p text.
  */
  std::optional<std::pair<std::size_t, std::size_t>>
  GetEvaluatingStatement(const EditorCell *editor, const wxString &text) const;

private:
  /*! The group cell maxima is currently working on.

    nullptr means that maxima isn't currently evaluating a cell.
  */
  CellPtr<GroupCell> m_workingGroup;
  //! The last group cell maxima was working on.
  CellPtr<GroupCell> m_lastWorkingGroup;
  //! The EditorCell that contains the currently active question from maxima
  CellPtr<EditorCell> m_answerCell;
  //! The textcell the text maxima is sending us was ending in.
  CellPtr<TextCell> m_currentTextCell;
  //! Which EditCell the blinking cursor is in?
  CellPtr<EditorCell> m_activeCell;
  /*! The first cell of the currently selected range of Cells.

    nullptr, when no Cells are selected and nullptr, if only stuff inside a EditorCell
    is selected and therefore the selection is handled by EditorCell; This cell is
    always above m_selectionEnd.
  */
  CellPtr<Cell> m_selectionStart;
  /*! The last cell of the currently selected range of Cells.

    nullptr, when no Cells are selected and nullptr, if only stuff inside a EditorCell
    is selected and therefore the selection is handled by EditorCell; This cell is
    always below m_selectionStart.
  */
  CellPtr<Cell> m_selectionEnd;
  //! The matrix a block of entries was selected in, see GetSelectedMatrixBlock().
  CellPtr<Cell> m_blockMatrix;
  //! The corner of the selected block of m_blockMatrix's entries that stays put
  MatrixEntry m_blockAnchor;
  //! The corner of the selected block that Shift+arrow keys move
  MatrixEntry m_blockCorner;
  //! The first cell of a selected run of characters, see GetSelectedText().
  CellPtr<Cell> m_textFirst;
  //! The last cell of a selected run of characters
  CellPtr<Cell> m_textLast;
  //! Where in m_textFirst the selected characters start
  std::size_t m_textFrom = 0;
  //! Where in m_textLast the selected characters end
  std::size_t m_textTo = 0;
  //! Has the block grown to cover the whole of m_blockMatrix?
  bool m_blockIsWholeMatrix = false;
  //! Is the selection exactly the matrix a block was chosen in?
  bool IsBlockMatrixSelected() const {
    return m_blockMatrix && (m_selectionStart == m_blockMatrix) &&
      (m_selectionEnd == m_blockMatrix);
  }
  /*! The currently selected string.

    Since this string is reachable from every editor cell (via the accessors
    above) it is available for highlighting other instances of the selection.
  */
  wxString m_selectionString;
  //! The list of cells maxima has complained about errors in.
  ErrorList m_errorList;
  //! See SetEvaluatingStatement()
  CellPtr<EditorCell> m_evaluatingEditor;
  std::size_t m_evaluatingStart = 0;
  std::size_t m_evaluatingEnd = 0;
  wxString m_evaluatingText;
};

/*! The view/interaction half of the cell-pointer registry.

  These pointers describe transient window state that has nothing to do with the
  document model: which cell/group cell is under the mouse pointer, where a
  mouse/keyboard/incremental-search selection was started, which cell we still
  need to scroll to, and the per-cell animation-timer ids. This half will
  eventually be owned by the Worksheet window.

  Every stored cell pointer is a CellPtr, so it auto-nulls when its cell dies.
*/
class ViewCellPointers
{
public:
  explicit ViewCellPointers(wxScrolledCanvas *worksheet) : m_worksheet(worksheet) {}

  void ScrollToCell(Cell *cell) { m_cellToScrollTo = cell; }
  Cell *CellToScrollTo() { return m_cellToScrollTo; }

  //! Is a scroll to CellToScrollTo() currently scheduled?
  bool ScrollToCellScheduled() const { return m_scrollToCell; }
  //! Schedule (or cancel) scrolling to CellToScrollTo().
  void SetScrollToCellScheduled(bool scheduled) { m_scrollToCell = scheduled; }

  //! The EditorCell an incremental search was started in, or null.
  const CellPtr<EditorCell> &SearchStart() const { return m_cellSearchStartedIn; }
  //! The cursor position an incremental search was started at (-1 = none).
  int IndexSearchStartedAt() const { return m_indexSearchStartedAt; }
  //! Record where an incremental search started (its cell and cursor index).
  //! Out-of-line: assigning the raw EditorCell* needs the complete type.
  void SetSearchStart(EditorCell *cell, int index);
  //! Forget where the search was started
  void ResetSearchStart()
    {
      m_cellSearchStartedIn = {};
      m_indexSearchStartedAt = -1;
    }

  //! The EditorCell a mouse selection was started in, or null.
  const CellPtr<EditorCell> &MouseSelectionStart() const
    { return m_cellMouseSelectionStartedIn; }
  //! Record the EditorCell a mouse selection started in (out-of-line: see above).
  void SetMouseSelectionStart(EditorCell *cell);
  //! Forget where the mouse selection was started
  void ResetMouseSelectionStart()
    { m_cellMouseSelectionStartedIn = {}; }

  //! The EditorCell a keyboard selection was started in, or null.
  const CellPtr<EditorCell> &KeyboardSelectionStart() const
    { return m_cellKeyboardSelectionStartedIn; }
  //! Record the EditorCell a keyboard selection started in (out-of-line: see above).
  void SetKeyboardSelectionStart(EditorCell *cell);
  //! Forget where the keyboard selection was started
  void ResetKeyboardSelectionStart()
    { m_cellKeyboardSelectionStartedIn = {}; }

  void SetTimerIdForCell(Cell *cell, int timerId);
  int GetTimerIdForCell(Cell *cell) const;
  Cell *GetCellForTimerId(int timerId) const;
  void RemoveTimerIdForCell(const Cell *const cell);

  //! The GroupCell currently under the mouse pointer, or null.
  GroupCell *GetGroupCellUnderPointer() const;
  //! Set the GroupCell under the mouse pointer (may be null).
  void SetGroupCellUnderPointer(GroupCell *cell);
  //! The cell currently under the mouse pointer, or null.
  Cell *GetCellUnderPointer() const { return m_cellUnderPointer; }
  //! Set the cell under the mouse pointer (may be null).
  void SetCellUnderPointer(Cell *cell) { m_cellUnderPointer = cell; }
  //! Forget which cell was under the mouse pointer.
  void ClearCellUnderPointer() { m_cellUnderPointer = {}; }

  void WXMXResetCounter() { m_wxmxImgCounter = 0; }
  wxString WXMXGetNewFileName();
  std::size_t WXMXImageCount() const { return m_wxmxImgCounter; }

  wxScrolledCanvas *GetWorksheet() { return m_worksheet; }

private:
  //! The GroupCell that is under the mouse pointer
  CellPtr<GroupCell> m_groupCellUnderPointer;
  //! The cell currently under the mouse pointer
  CellPtr<Cell> m_cellUnderPointer;
  //! The EditorCell the mouse selection has started in
  CellPtr<EditorCell> m_cellMouseSelectionStartedIn;
  //! The EditorCell the keyboard selection has started in
  CellPtr<EditorCell> m_cellKeyboardSelectionStartedIn;
  //! The EditorCell the search was started in
  CellPtr<EditorCell> m_cellSearchStartedIn;
  //! Which cursor position incremental search has started at?
  int m_indexSearchStartedAt = -1;
  //! Is scrolling to a cell scheduled?
  bool m_scrollToCell = false;
  struct CellTimerId {
    // A CellPtr, not a raw pointer: animation timers fire asynchronously, so a
    // timer entry can outlive its cell. Auto-nulling means GetCellForTimerId()
    // returns nullptr for a destroyed cell instead of a dangling pointer, even
    // if RemoveTimerIdForCell() was somehow not reached (see the "Long-lived
    // cell references" rule in CellPtr.h).
    CellPtr<Cell> cell;
    int timerId = -1;
    CellTimerId() = default;
    CellTimerId(Cell *cell, int timerId) : cell(cell), timerId(timerId) {}
  };
  //! Timer ids for animation cells
  std::vector<CellTimerId> m_timerIds;
  //! If m_scrollToCell = true: Which cell do we need to scroll to?
  CellPtr<Cell> m_cellToScrollTo;
  //! The object of the function to call if an animation has to be stepped.
  wxScrolledCanvas *const m_worksheet;
  //! The image counter for saving .wxmx files
  std::size_t m_wxmxImgCounter = 0;
};

#endif
