// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2012-2013 Doug Ilijev <doug.ilijev@gmail.com>
//            (C) 2015      Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file defines the class Worksheet

  Worksheet represents the worksheet.
*/

#ifndef WORKSHEET_H
#define WORKSHEET_H

#include <functional>
#include <optional>
#include "graphical_io/PdfExport.h"
#include "precomp.h"
#include "MaximaManual.h"
#include "EventIDs.h"
#include "RecentDocuments.h"
#include "WheelSteps.h"
#include <wx/wx.h>
#include <wx/xml/xml.h>
#include <wx/aui/aui.h>
#include <wx/textfile.h>
#include <wx/fdrepdlg.h>
#include <wx/dc.h>
#include <vector>
#include <utility>
#include <memory>
#include <list>
#include "CellPointers.h"
#include "sidebars/VariablesPane.h"
#include "Notification.h"
#include "cells/Cell.h"
#include "cells/EditorCell.h"
#include "cells/ImgCell.h"
#include "cells/ImgCellBase.h"
#include "cells/AnimationCell.h"
#include "cells/GroupCell.h"
#include "cells/MatrCell.h"
#include "TreeUndoManager.h"
#include "WorksheetCursor.h"
#include "WorksheetDocument.h"
#include "WorksheetDocumentView.h"
#include "WorksheetSearch.h"
#include "WorksheetLayout.h"
#include "MatrixScrollbars.h"
#include "ClipboardContents.h"
#include "OutputNavigation.h"
#include "cells/TextCell.h"
#include "EvaluationQueue.h"
#include "dialogs/FindReplaceDialog.h"
#include "Autocomplete.h"
#include "AutocompletePopup.h"
#include "sidebars/UnicodeSidebar.h"
#include "ToolBar.h"
#include "WorksheetExport.h"
#include <thread>

/*! The canvas that contains the spreadsheet the whole program is about.

  This canvas contains all the math-, title-, image- input- ("editor-")- etc.-
  cells of the current session.

  Most of the logic that handles that this canvas might be larger than the screen
  (and could even be larger than the computer's RAM would it have been handled as
  a big bitmap) is provided by wxWidgets:
  - If part of the screen needs to be drawn it calls the OnPaint() method.
  - If the canvas is scrolled wxWidgets the parts that are already decides how much
  of the off-screen part of the canvas is cached in a backing store
  - Also if the canvas is scrolled wxWidgets is intelligent enough to only request
  the parts of the new view that aren't available on the screen or in the backing
  store
  - If we call the Refresh() method wxWidgets requests us to draw the entire visible
  part of the worksheet anew and invalidates all cached areas it might have.
  - and the RefreshRect() method notifies wxWidgets that a rectangular region
  contains changes that need to be redrawn.

  The worksheet isn't immediately redrawn on a key press, a mouse click or on
  maxima outputting new data. Instead all such events are processed in order until
  wxMaxima has caught up with all the events (which causes wxWidgets to send a Idle
  event to the wxMaxima object) or until we reach a timeout. If the user manages
  to type faster than wxMaxima redraws the screen this allows us to skip
  a few redraws in order to process the keypresses as fast as the user types.
  Also this keeps us responsive even if maxima outputs data faster than
  wxMaxima can display it.

  The worksheet layout is structured around several key geometric parameters 
  defined in the Configuration:
  - **Top Margin**: The starting vertical position is defined by GetBaseIndent(), 
    providing initial breathing room at the top of the document.
  - **Horizontal Indentation**: The main content is indented by GetIndent(), 
    creating space on the left for cell brackets and evaluation markers.
  - **GroupCell Structure**: The worksheet is a sequence of GroupCells. Each 
    GroupCell manages its own internal layout, separating input (from the user) 
    and output (from Maxima).
  - **Vertical Spacing**: Successive GroupCells are separated by GetGroupSkip(), 
    ensuring a clear visual distinction between different calculation steps.

  \image html WorksheetLayout.svg
*/
class Worksheet : public wxScrolled<wxWindow>, public WorksheetView,
                  public WorksheetDocumentView
{
public:
  // WorksheetView: the narrow window surface the layout pipeline
  // (WorksheetLayout) drives; each forwards to the wxScrolled base.
  void GetViewClientSize(int *width, int *height) const override
    { GetClientSize(width, height); }
  int GetViewScrollUnitY() const override
    { int x, y; GetViewStart(&x, &y); return y; }
  void SetViewVirtualSize(int width, int height) override
    { SetVirtualSize(width, height); }
  void SetViewScrollRate(int rate) override { SetScrollRate(rate, rate); }
  void GetViewPosition(int *x, int *y) const override
    { const wxPoint p = GetPosition(); *x = p.x; *y = p.y; }
  /*! Scroll without showing any frame in between (the scroll compensation)

    The layout engine calls this to scroll by exactly the amount the content
    above the view grew or shrank, so what is on screen is meant to stay where
    it is. A plain Scroll() gets that wrong for a moment on MSW and macOS: it
    first paints any pending invalid region at the old scroll position -- but
    with the new layout, so shifted -- and then physically moves the window's
    pixels by the scrolled distance, which is the one thing that must not
    happen here. Freezing the window suppresses both; thawing it repaints with
    the new position. (On GTK 3 a scroll only invalidates the window, so there
    this changes nothing.)
  */
  void ScrollViewToUnitY(int unitY) override
    { Freeze(); Scroll(-1, unitY); Thaw(); RequestRedraw(); }
  /*! How many paints drew for another scroll position than the one they ended with

    Should stay 0: such a paint shows one frame of the worksheet shifted, as
    happened when a paint's own layout pass scrolled after the paint had
    already set up its DC. Lets the tests check for that.
  */
  long GetStalePaintCount() const { return m_stalePaints; }
  /*! Draws the visible part of the worksheet into dc, as a paint of the whole window would

    For the tests, which need to look at what was drawn. Reading the pixels
    back from the window works under X11 and MS Windows, but not under
    Wayland, where a client can't read its own window's contents.
    dc must be as large as the window's client area.
  */
  void PaintVisiblePartInto(wxDC &dc);

  // WorksheetDocumentView: how m_document tells this window that a structural
  // edit happened; each forwards to the real layout/redraw/save machinery.
  void NotifyRecalculation(GroupCell *start) override
    { RequestRecalculation(start); }
  void NotifyRedraw(GroupCell *start) override { RequestRedraw(start); }
  void NotifyAdjustSizeNeeded() override { m_layout.RequestAdjustSize(); }
  void NotifySavedStateChanged() override { m_updateControls = true; }

  //! The list of unsaved (autosaved) documents offered for recovery.
  RecentDocuments &UnsavedDocuments() { return m_unsavedDocuments; }
private:
  RecentDocuments m_unsavedDocuments;
public:
  //! Is an update of the worksheet controls needed?
  bool UpdateControlsNeeded(){bool result = m_updateControls; m_updateControls = false; return result;}
  void UpdateControlsNeeded(bool updateControlsNeeded){m_updateControls = updateControlsNeeded;}
private:
  //! The directory with maxima's documentation
  wxString m_maximaDocDir;
  //! The storage for UpdateControlsNeeded()
  bool m_updateControls = true;
  //! Is a scroll to the cursor scheduled?
  bool m_scrollToCaret = false;
  // The x position to scroll to
  int m_newxPosition = -1;
  // The y position to scroll to
  int m_newyPosition = -1;
  //! Which zoom level were we at when we started the zoom gesture?
  double m_zoomAtGestureStart = 1.0;
  //! When a scroll-to-cell is scheduled: scroll to the top of that cell?
  bool m_scrollToTopOfCell = false;
  //! Is our window currently active?
  bool m_windowActive = true;
  //! The rectangle we need to refresh.
  wxRegion m_regionToRefresh;
  /*! The drawing context used for calculating sizes.

    Drawing is done from a wxPaintDC in OnPaint() instead.
  */
  wxClientDC m_dc;
  //! Where do we need to start the repainting of the worksheet?
  CellPtr<GroupCell> m_redrawStart;
  //! Do we need to redraw the worksheet?
  bool m_fullRedrawRequested = false;
  /*! Does the redraw RequestRedraw(GroupCell *) asked for start below the view?

    Then nothing on screen changed and RedrawIfRequested() needn't repaint.
    Only trusts cell positions no layout pass is pending for.
  */
  bool RedrawStartBelowView() const;
  //! See GetStalePaintCount()
  long m_stalePaints = 0;
  //! The clipboard format "mathML"

  //! A class that publishes wxm data to the clipboard
  static wxDataFormat m_wxmFormat;
  /*! Copied cells as a self-contained XML document (GH #2474)

    See Format::CellsToXMLDocument(). Unlike the .wxm, it keeps text
    formatting, output and images, so a paste prefers it.
  */
  static wxDataFormat m_xmlFormat;
  //! A class that publishes MathML data to the clipboard
  static wxDataFormat m_mathmlFormat;
  //! A second way to publish MathML data for the cipboard
  static wxDataFormat m_mathmlFormat2;
  //! A class that publishes RTF data to the clipboard
  static wxDataFormat m_rtfFormat;
  //! A second way to publish RTF data on the clipboard
  static wxDataFormat m_rtfFormat2;
  //! The clipboard format name Windows registers CF_RTF under -- the one
  //! MS Word actually looks for (GH #2264); "application/rtf"/"text/rtf"
  //! are the MIME-style names Linux/GTK word processors expect instead.
  static wxDataFormat m_rtfFormat3;

  /*! An object that can be filled with MathML data for the clipboard
   */
  class MathMLDataObject : public wxCustomDataObject
  {
  public:
    explicit MathMLDataObject(const wxString &data);

    MathMLDataObject();

  private:
    wxCharBuffer m_databuf;
  };

  //! An object that can be filled with wxm data for the clipboard
  class wxmDataObject : public wxCustomDataObject
  {
  public:
    explicit wxmDataObject(const wxString &data);

    wxmDataObject();

  private:
    wxCharBuffer m_databuf;
  };

  class MathMLDataObject2 : public wxCustomDataObject
  {
  public:
    explicit MathMLDataObject2(const wxString &data);

    MathMLDataObject2();

  private:
    wxCharBuffer m_databuf;
  };

  /*! An object that can be filled with MathML data for the clipboard
   */
  class RtfDataObject : public wxCustomDataObject
  {
  public:
    explicit RtfDataObject(const wxString &data);

    RtfDataObject();

  private:
    wxCharBuffer m_databuf;
  };

  class RtfDataObject2 : public wxCustomDataObject
  {
  public:
    explicit RtfDataObject2(const wxString &data);

    RtfDataObject2();

  private:
    wxCharBuffer m_databuf;
  };

  //! Publishes RTF data under the literal "Rich Text Format" clipboard
  //! format name Windows/MS Word expects (GH #2264).
  class RtfDataObject3 : public wxCustomDataObject
  {
  public:
    explicit RtfDataObject3(const wxString &data);

    RtfDataObject3();

  private:
    wxCharBuffer m_databuf;
  };

//! true, if we have the current focus.
  bool m_hasFocus = true;
  //! The last beginning for the area being drawn
  long m_lastTop = 0;
  //! The last ending for the area being drawn
  long m_lastBottom = 0;
  /*! \defgroup UndoBufferFill Undo methods for cell additions/deletions:

    Each EditorCell has its own private undo buffer Additionally wxMaxima
    maintains an undo buffer for worksheet changes. It works the following way:

    - Cells normally aren't deleted. They are moved into an undo buffer instead.
    - The undo buffer is also notified when Cells that are added
    - If the cursor enters a cell the contents of this cell is saved
    - And if the cell is left and the contents has changed this information
    is kept in the undo buffer, as well.

    The add and delete actions offer to choose which undo buffer to use since
    there are two of them:
    - The normal undo buffer and
    - The buffer that is used instead if a cell change has been issued by the
    undo command so the undo action can be reverted.\n
    This approach allows the undo functionality to use the regular add and
    delete operations keeping the codebase small.
    @{
  */

  // TreeUndoAction/UndoActions live in TreeUndoAction.h and the undo/redo
  // state (the two stacks + the active-cell snapshot) is owned by the
  // TreeUndoManager below; only the tree surgery of applying an action
  // remains a Worksheet responsibility.

private:
  //! Owns the undo/redo stacks and the active-cell snapshot (in m_document).
  TreeUndoManager &GetTreeUndo() { return m_document.GetTreeUndo(); }
  const TreeUndoManager &GetTreeUndo() const { return m_document.GetTreeUndo(); }

public:
  //! Clear the list of actions for which an undo can be undone
  void TreeUndo_ClearRedoActionList() { GetTreeUndo().ClearRedoActionList(); }

  //! Clear the list of actions for which undo can undo
  void TreeUndo_ClearUndoActionList() { GetTreeUndo().ClearUndoActionList(); }

  //! Add another action to this undo action
  void TreeUndo_AppendAction() { GetTreeUndo().AppendAction(); }

  /*! Undo an item from a list of undo actions.

    \param sourcelist The list to take the undo information from
    \param undoForThisOperation The list to write the information to how on to undo this undo op
  */
  bool TreeUndo(UndoActions *sourcelist, UndoActions *undoForThisOperation);

  /*! Undo a text change

    Called from TreeUndo().*/
  bool TreeUndoTextChange(UndoActions *sourcelist, UndoActions *undoForThisOperation);
  /*! Undo a call deletion

    Called from TreeUndo().*/
  bool TreeUndoCellDeletion(UndoActions *sourcelist, UndoActions *undoForThisOperation);
  /*! Undo adding cells

    Called from TreeUndo().*/
  bool TreeUndoCellAddition(UndoActions *sourcelist, UndoActions *undoForThisOperation);
  /*! Undo a fold or unfold (GH #266)

    Called from TreeUndo().*/
  bool TreeUndoFold(UndoActions *sourcelist, UndoActions *undoForThisOperation);

  //! Undo a tree operation.
  bool TreeUndo()
    { return TreeUndo(&GetTreeUndo().UndoStack(), &GetTreeUndo().RedoStack()); }

  //! Redo an undone tree operation.
  bool TreeRedo()
    { return TreeUndo(&GetTreeUndo().RedoStack(), &GetTreeUndo().UndoStack()); }

  //! Can we undo a tree operation?
  bool CanTreeUndo() const;

  //! Can we redo a tree operation?
  bool CanTreeRedo() const;

  /*! The cursor has entered one cell => save the value to see if it has changed.
   */
  void TreeUndo_CellEntered();

  /*! The cursor is about to leave the current cell => Store the change if the value has changed.
   */
  void TreeUndo_CellLeft();

  /*! Remember that these cells were just added so this addition can be undone.

    \param start      The first cell that has been added
    \param end        The last cell that has been added
    \param undoBuffer Where to store the undo information. This normally is
    - GetTreeUndo().UndoStack() for the normal undo buffer or
    - GetTreeUndo().RedoStack() for the buffer that allows reverting undos
  */
  void TreeUndo_MarkCellsAsAdded(GroupCell *start, GroupCell *end, UndoActions *undoBuffer);


  /*! Remember that these cells were just added so this addition can be undone.

    \param parentOfStart The cell after the first cell that has been added
    \param end        The last cell that has been added
  */
  void TreeUndo_MarkCellsAsAdded(GroupCell *parentOfStart, GroupCell *end);
  //! @}


private:
  bool m_scrolledAwayFromEvaluation = false;
public:

  //! An enum for all classes of items one can click on
  enum ClickType
  {
    CLICK_TYPE_NONE,
    CLICK_TYPE_GROUP_SELECTION,
    CLICK_TYPE_INPUT_SELECTION,
    CLICK_TYPE_INPUT_LABEL_SELECTION,
    CLICK_TYPE_OUTPUT_SELECTION
  };

  //! An enum of individual IDs for all timers this class handles
  enum TimerIDs
  {
    TIMER_ID,
    CARET_TIMER_ID,
    DISPLAY_TIMEOUT_ID
  };

  /*! Copy the currently selected cells

    If only a block of a matrix's entries is selected, this is a new matrix
    holding just that block, see CopySelectedMatrixBlock().
  */
  std::unique_ptr<Cell> CopySelection(bool asData = false) const;

  /*! The selected sub-matrix, as a new matrix, or null (GH #2345)

    Non-null only if the selection is a block of one matrix's entries, see
    SelectOutputRect(). Every "Copy ..." command copies this instead of the
    whole matrix then.
  */
  std::unique_ptr<MatrCell> CopySelectedMatrixBlock() const;

  /*! Are the entries of a matrix selected, rather than the matrix? (GH #959)

    True if the selection was made by dragging across, or stepping through,
    the entries of one matrix -- a block of them or all of them -- and not by
    selecting the matrix as a whole, parentheses and all. Copying such a
    selection puts the entries on the clipboard as an RTF table, see
    SelectionRTFBody().
  */
  bool MatrixEntriesSelected() const;
  /*! The RTF for a copy of the selection, without RTFStart() and RTFEnd()

    \param cells A copy of the selection, as CopySelection() makes it.
    \param matrixEntries The value MatrixEntriesSelected() had when the copy
    was made. If true, and cells is a single matrix all of whose entries are
    plain text, the RTF is a table of those entries (see
    MatrCell::ToRTFTable()) that spreadsheets and word processors paste as a
    table. Otherwise it is the cells' ordinary RTF, maths as equations.
  */
  static wxString SelectionRTFBody(const Cell *cells, bool matrixEntries);

  /*! Select what a rectangle dragged across a cell's output covers

    \param group    the cell whose output was clicked into
    \param down, up where the mouse button went down and where it is now

    What ClickNDrag() does for a drag that started in an output. A drag
    within text Maxima printed selects characters, see wxm::OutputTextRange()
    (GH #825). A rectangle that lies within one matrix but spans several of
    its entries selects the block of entries it touches (GH #2345); anything
    else selects the output cells it covers, as it always did.
  */
  void SelectOutputRect(GroupCell *group, wxPoint down, wxPoint up);

  /*! \name Walking through a cell's output with the keyboard (GH #2382)

    Down at the end of a cell's input selects the first result of its output
    (see GroupCell::GetOutputResults()) instead of leaving the cell; further
    Down presses step through the results and, past the last one, on to the
    horizontal cursor below the cell, as before. Up walks back the same way,
    into the input's end. A selected result can be copied and has its
    right-click menu on the context-menu key, like one clicked with the mouse.
    Configuration::ArrowKeysSkipOutput() switches the Up/Down part off again,
    for users who prefer the old behaviour.
    @{
  */
  /*! Which result of its cell's output is selected, if exactly one is

    True only for a selection that is one whole result, as SelectOutputResult()
    makes it; a part of a result selected with the mouse doesn't count.
  */
  std::optional<std::size_t> SelectedOutputResult() const;
  //! Select one result of a cell's output, scroll to it and announce it
  void SelectOutputResult(GroupCell *group, std::size_t index);
  /*! Move between results with the Up or Down key while no editor is active

    Handles the key if a result is selected, or if Up is pressed with the
    horizontal cursor right below a cell that has output. Returns false,
    having done nothing, otherwise.
  */
  bool StepOutputResult(int keyCode);
  /*! Down at the end of a cell's input: select the output's first result

    Returns false, having done nothing, if the active editor isn't a cell's
    input or the cell has no output to step into.
  */
  bool EnterOutputFromInput();

  /*! The selected part of an output, as a node of OutputNavigation's tree

    A one-entry block of a matrix counts as that entry; any other selection
    of output cells as the run from its first to its last cell, whether or
    not that run is a node of the tree. std::nullopt if nothing, or not
    output, is selected.
  */
  std::optional<OutputNavigation::Item> SelectedOutputItem() const;
  //! Select a node of the output tree, scroll to it and announce it
  void SelectOutputItem(const OutputNavigation::Item &item);
  /*! Walk through the parts of the selected output with the keyboard

    What Enter, Escape and the arrow keys do while a part of an output is
    selected (GH #2382, steps two and three):

    - Enter selects the first part of the selected expression.
    - Escape selects what the selection is a part of; from a whole result
      it goes back into the cell's input.
    - Left and Right select the previous or next part at the same level.
      In a matrix, all four arrow keys move from entry to entry.
    - Shift+Left and Shift+Right grow or shrink the selection over the
      neighbouring parts. In a matrix Shift+arrow keys grow a block instead,
      see StepSelectedMatrixBlock().

    Returns false, having done nothing, if the key isn't one of these or the
    selection isn't one it knows how to walk from. Left and Right on a whole
    result, for example, keep doing what they did before, which for an
    animation is stepping through its frames.
  */
  bool NavigateOutput(int keyCode, bool shift);
  //! @}

  /*! Grow or shrink the selected block of a matrix's entries (GH #2370)

    \param keyCode WXK_LEFT, WXK_RIGHT, WXK_UP or WXK_DOWN

    What Shift+arrow keys do while a block is selected: move the block's far
    corner -- the one opposite to where the drag started -- one entry in
    that direction. A block that grows to cover the whole matrix becomes an
    ordinary whole-matrix selection, but can still be shrunk again. Returns
    false, and does nothing, if no block is selected or keyCode isn't an
    arrow key.
  */
  bool StepSelectedMatrixBlock(int keyCode);

  /*! Copy the currently given list of cells

    \param start The cell to start copying at
    \param end   The cell the copy has to end with
    \param asData
    - true:  The cells are copied in the cell list order.
    - false: The cells are copied in the draw list order
  */
  std::unique_ptr<Cell> CopySelection(Cell *start, Cell *end, bool asData = false) const;

  //! Get the coordinates of the bottom right point of the worksheet.
  void GetMaxPoint(int *width, int *height) { m_layout.GetMaxPoint(width, height); }

  //! Is executed if a timer associated with Worksheet has expired.
  void OnTimer(wxTimerEvent &event);

  //! Handle pinch-to-zoom-events using the gesture interface
  void OnZoom(wxZoomGestureEvent &event);

  void OnMouseExit(wxMouseEvent &event);

  void OnMouseEnter(wxMouseEvent &event);

  /*! Is called by wxWidgets when it wants to redraw the worksheet or a part of it.

    The canonical way to schedule triggering this function is calling the
    Refresh() or RequestRedraw() function of this class.

    Using multiple threads in order to speed up this process is kind of hard:
    * Using more than one wxPaintDC at the same time isn't supported by most
    (if not all) operating systems.
    * Drawing in a wxMemoryDC and then blitting the result in the central
    wxPaintDC works, but each wxMemoryDC needs to draw into a separate bitmap
    for that to work.
  */
  void OnPaint(wxPaintEvent &event);
  //! What OnPaint() does once it has a DC: draws the parts of updateRegion (window coordinates)
  void Paint(wxDC &dc, const wxRegion &updateRegion);
  /*! In the page view: draws a dashed line where each page but the first starts

    \param pageStarts What wxm::BreakIntoPages() says for a page's height.
    \param top, bottom The part of the worksheet being redrawn.
  */
  void DrawPageBreaks(wxDC &dc, const std::vector<wxCoord> &pageStarts,
                      wxCoord top, wxCoord bottom);
  //! Draws a groupcell on the DC
  void DrawGroupCell(wxDC &dc, wxDC &adc, GroupCell &cell);
  /*! Draws a groupcell in a bitmap and then blits it onto the DC

    Drawing to a DC is only allowed to one thread at once. But doing the lengthy
    stuff with bitmaps is possible to do in multiple threads at the same time so
    as long as there is a mutex watching that we do the blit when no-one else
    accesses the DC should be fine.
  */
  void DrawGroupCell_UsingBitmap(wxDC *dc, GroupCell *cell);

  //! All that has need to be done before drawing a GroupCell in a DC
  void PrepareDrawGC(wxDC &dc) const;

  void OnSize(wxSizeEvent &event);

  void OnMouseRightDown(wxMouseEvent &event);
  /*! Opens the right-click menu for the selection from the keyboard (GH #2382)

    For the context-menu key and Shift+F10, which have no mouse position: the
    menu opens on the selected cells, as a right click into them would.
  */
  void OnContextMenuKey(wxContextMenuEvent &event);

  void OnSidebarKey(wxCommandEvent &event);
  //! Types a symbol from a sidebar button or a symbol's keyboard shortcut
  void InsertSymbol(const wxString &symbol);

  void OnMouseLeftUp(wxMouseEvent &event);

  //! Is called if we loose the mouse connection whilst selecting text/cells
  void OnMouseCaptureLost(wxMouseCaptureLostEvent &event);

  void OnMouseLeftDown(wxMouseEvent &event);

  void OnMouseLeftInGcCell(wxMouseEvent &event, GroupCell *clickedInGC);

  void OnMouseLeftInGcLeft(wxMouseEvent &event, GroupCell *clickedInGC);

  void OnMouseLeftInGc(wxMouseEvent &event, GroupCell *clickedInGC);

  void OnMouseMotion(wxMouseEvent &event);

  //! Is called on double click on a cell.
  void OnDoubleClick(wxMouseEvent &event);
  /*! Opens a MatrixViewer if there is a partially shown matrix at this point

    \param position A point in window (scrolled) coordinates, as a mouse event
                    reports it.
    Returns true if a viewer was opened. See
    MatrixViewer::PartiallyShownMatrixAt() for which matrices qualify.
  */
  bool OpenMatrixViewerAt(wxPoint position);
  /*! Opens the attached file at this point, if there is one

    \param position A point in window (scrolled) coordinates
    \return true if there was an attachment there
  */
  bool OpenAttachmentAt(wxPoint position);
  /*! Opens a PlotViewer if there is a plot or other image at this point

    \param position A point in window (scrolled) coordinates
    \return true if a viewer was opened
  */
  bool OpenPlotViewerAt(wxPoint position);
  //! Opens a PlotViewer showing this image (for an animation: its current frame)
  void OpenPlotViewer(const ImgCellBase &image);

  //! Key pressed inside a cell
  void OnCharInActive(wxKeyEvent &event);

  //! Key pressed and no cell was active
  void OnCharNoActive(wxKeyEvent &event);

  //! Is called when a hCursor is active and we have a WXK_UP/WXK_DOWN event
  void SelectEditable(EditorCell *editor, bool up);

  /*! Handle selecting text using the keyboard
    Is called when the all of the following is true:
    - We have a wxKeyEvent with no active editor,
    - shift is down and
    - keycode (ccode) is WXK_UP/WXK_DOWN
  */
  void SelectWithChar(int ccode);
  /*! Shift+Up/Down with something inside a cell's output selected

    Selects the cell the output belongs to together with its visible
    neighbour above (Up) or below (Down), just as Shift+Up/Down at the edge
    of the cell's input does, and sets the horizontal cursor's selection
    anchors so that further presses extend the selection from there. Returns
    false, having done nothing, if the selection isn't inside an output.
  */
  bool SelectWholeCellsFromOutput(int ccode);

  /*!
   * Select the rectangle surrounded by down and up. Called from OnMouseMotion.
   *
   * The method decides what to do, based on the value of m_clickType which
   * was set previously in OnMouseLeftDown. This enables different selection behaviours
   * depending on where we first clicked. If m_clickType equals
   * CLICK_TYPE_NONE - click-dragging does not result in a selection (we clicked in hideRect for instance)
   * CLICK_TYPE_GROUP_SELECTION - we are selecting full groupcells only. Only y-coordinate matters.
   * CLICK_TYPE_INPUT_SELECTION - we clicked in an editor (GroupCell::GetEditable()) and dragging
   *   results in selecting text in EditorCell
   * CLICK_TYPE_OUTPUT_SELECTION - we clicked in an output, we want selection to be confined to that
   *   GroupCell's output. GC we first clicked in was stored in OnMouseMotion method
   *   into m_clickInGC pointer.
   */
  void ClickNDrag(wxPoint down, wxPoint up);

  // Select all group cells inside the given rectangle;
  void SelectGroupCells(wxPoint down, wxPoint up);

public:
  /*! Opens a link from a text cell in the user's web browser (GH #2396).

    Refuses anything wxm::IsLaunchableUrl() doesn't allow, so a worksheet
    from elsewhere can't make a click start a local program.
    \return true if the browser was asked to open it.
  */
  static bool OpenLink(const wxString &url);

  //! The link a text cell or the output draws under the mouse pointer, or "".
  wxString LinkUnderPointer();
  /*! The link drawn at a point in worksheet coordinates, or "".

    Walks the cells from the top, so it is for a single click, not for
    tracking the pointer: LinkUnderPointer() starts from the cell the pointer
    is already known to be over.
  */
  wxString GetLinkAt(wxPoint point);

  //! The link the last context menu was opened on, or an empty string.
  const wxString &GetContextMenuLink() const { return m_contextMenuLink; }
  //! Remembers the link the context menu is being opened on.
  void SetContextMenuLink(const wxString &link) { m_contextMenuLink = link; }

  //! Adjust the virtual size and scrollbars; see WorksheetLayout::AdjustSize().
  void AdjustSize() { m_layout.AdjustSize(); }

  //! Cannot be static as it is called using a function pointer to an object
  void OnEraseBackground(wxEraseEvent& WXUNUSED(event))
    {}

  void CheckUnixCopy();

  void OnMouseMiddleUp(wxMouseEvent &event);

  static bool IsLesserGCType(int type, int comparedTo);

  //! Finds the start of the current chapter/section/...
  static GroupCell *StartOfSectioningUnit(GroupCell *start);

  //! Finds the end of the current chapter/section/...
  GroupCell *EndOfSectioningUnit(GroupCell *start);

  //! Is called if an action from the autocomplete menu is selected
  void OnComplete(wxCommandEvent &event);

  /*! Is called if wxWidgets wants to erase the worksheet's background

    We don't want to erase the worksheet's background.
  */
  void EraseBackground(wxEraseEvent &event);

private:
  //! The position the left mouse key was pressed at.
  wxPoint m_leftDownPosition;
  wxPoint m_down;
  wxPoint m_up;
  wxPoint m_mousePoint;
  /*! The cursor that sits between two group cells (the horizontal caret).

    Holds its active flag, its position (the group above it; null = document
    start) and the anchors of a select-with-the-caret gesture. The text cursor
    inside a cell is EditorCell::GetActiveCell(); at most one of the two is
    active at a time, which Worksheet's SetHCaret/SetActiveCell enforce.
  */
  //! The between-cells cursor lives in m_document; these forward to it.
  WorksheetCursor &GetHCaretCursor() { return m_document.GetCursor(); }
  const WorksheetCursor &GetHCaretCursor() const { return m_document.GetCursor(); }
  bool m_leftDown = false;
  //! Collects Ctrl+wheel rotation into whole zoom steps.
  wxm::WheelSteps m_zoomWheelSteps;
  //! Collects wheel rotation over the selected animation into whole frames.
  wxm::WheelSteps m_animationWheelSteps;
  /*! The animation m_animationWheelSteps collected its partial step over.

    Only ever compared against the current selection, never dereferenced, so
    it may dangle.
  */
  const AnimationCell *m_wheelAnimation = nullptr;
  //! Do we want to automatically scroll to a cell as soon as it is being evaluated?
  bool m_followEvaluation = true;
  bool m_mouseDrag = false;
  bool m_mouseOutside = false;

public:
  //! Returns a pointer to the last cell of this worksheet
  GroupCell *GetLastCellInWorksheet() const;
private:
  int m_clickType = CLICK_TYPE_NONE;
  CellPtr<GroupCell> m_clickInGC;
  /*! Non-null only while one background job's output is being appended.

    A CellPtr, not a raw pointer, for the ordinary reason everything in
    this codebase that outlives a single call is: the cell a background
    job named can have been deleted in the meantime, and a CellPtr reads
    back as nullptr instead of dangling. */
  CellPtr<GroupCell> m_asyncOutputTarget;
  //! How many OutputBatch scopes are open
  int m_outputBatchDepth = 0;
  /*! The groups output was appended to while an OutputBatch was open

    Each with whether it was appended as a background job's output, as
    InsertLine() treats that differently. In order of the first append;
    consecutive appends to the same group are recorded once. */
  std::vector<std::pair<CellPtr<GroupCell>, bool>> m_outputBatchGroups;
  /*! Lays out a group that got new output and follows the evaluation to it

    \param async Whether the output was a background job's (InsertLine()
    doesn't follow those). */
  void LayOutAppendedOutput(GroupCell *cell, bool async);
  //! Lays out what was appended while OutputBatch scopes were open
  void FinishBatchedOutput();
  /*! Where Shift+Left/Right started growing an output selection (GH #2382)

    The first cell of the part that was selected when the first Shift+arrow
    was pressed: that end of the selection stays put while the other one
    moves. Only trusted while it still is one end of the selection.
  */
  CellPtr<Cell> m_outputRunAnchor;
  //! true = blink the cursor
  bool m_blinkDisplayCaret = true;
  //! true = never hide the cursor for blinking; see SetSteadyCaret()
  bool m_steadyCaret = false;
  //! Is the blinking vertically-drawn cursor currently visible?
  bool m_hCaretBlinkVisible = true;
  //! Time step for autoscrolll when the mouse is outside the window
  wxTimer m_timer;
  //! The cursor blink rate. Also the timeout for redrawing the worksheet
  wxTimer m_caretTimer;
  std::vector<wxString> m_completions;
  bool m_autocompleteTemplates = true;
  AutocompletePopup *m_autocompletePopup;

public:
  //! Is this worksheet empty?
  bool IsEmpty() const
    { return !GetTree() || (!GetTree()->GetNext() && GetTree()->GetEditable()->GetValue().Length() <= 1); }
  //! Close the autocompletion pop-up if it is currently open.
  void CloseAutoCompletePopup()
    {
      if(m_autocompletePopup != nullptr)
        m_autocompletePopup->Destroy();
    }

  /*! Key for a printable character pressed.

    Can call OnCharInActive or OnCharNoActive, if appropriate. See OnKeyDown for
    non-printable characters like "up" or "right".
  */
  void OnChar(wxKeyEvent &event);

  /*! A special key has been pressed

    Printable characters are handled by OnChar instead.
  */
  void OnKeyDown(wxKeyEvent &event);
  //! Change the style of a cell
  void SetCellStyle(GroupCell *group, GroupType style);

  //! Renumber all sections
  void NumberSections() const;

  //! Make this chapter/section/... a section/subsection/... changing its subheadings, too.
  bool SectioningMoveIn(GroupCell *parent);
  //! Make this section/subsection/... a chapter/section/... changing its subheadings, too.
  bool SectioningMoveOut(GroupCell *parent);
  //! The error notification message, if any.
  std::optional<Notification> &GetNotification() { return m_notificationMessage; }
private:
//! A error notification message
  std::optional<Notification> m_notificationMessage;
  //! Informed about m_notificationMessage coming and going
  std::function<void(bool)> m_attentionCallback;
public:
  //! Is this window active?
  void WindowActive(bool active){m_windowActive = active;}
  //! Clears the notification message from SetNotification
  void ClearNotification();
  /*! Inform the user that something happened in a non-active window

    This command will be ignored if the wxMaxima window is currently active
  */
  void SetNotification(const wxString &message, int flags = wxICON_INFORMATION);
  /*! Is called with true when a notification is raised and with false once it
    is cleared, i.e. once the user has seen it.

    The tray icon hangs off this (see TrayIcon::SetAttentionNeeded()): it is
    only shown while there is something the user hasn't seen yet. Not called
    from the destructor.
  */
  void SetAttentionCallback(std::function<void(bool)> callback)
    { m_attentionCallback = std::move(callback); }

  //! Is called if this element looses or gets the focus
  void OnActivate(wxActivateEvent &event);
private:
  //! The cell tree and its last-cell cache live in m_document; these forward
  //! to it. TreeOwner() gives the surgery code the owning pointer it reseats.
  std::unique_ptr<GroupCell> &TreeOwner() { return m_document.TreeOwner(); }
  CellPtr<GroupCell> &LastCache() const { return m_document.LastCache(); }
//  std::vector<std::jthread> m_drawThreads;
  static std::mutex m_drawDCLock;
  /*! The pointer to thesettings storage
   */
  Configuration *m_configuration = nullptr;
  /*! What this worksheet's last copy put on the clipboard (GH #2030)

    Most of its formats render only when another program pastes them, using
    this worksheet's configuration. The data objects on the clipboard share
    ownership of it, so this expires as soon as something else is copied,
    and while it is still alive this worksheet's data is on the clipboard --
    which RenderClipboardContents() must deal with before the worksheet, or
    its configuration, goes away.
  */
  mutable std::weak_ptr<ClipboardContents> m_clipboardContents;
  /*! The layout/recalculation engine.

    Owns the layout scheduling state (resume point, cached widths, virtual-size
    dedupe, scroll unit) and performs the recalculation walk; talks back to
    this window only through the WorksheetView interface. See WorksheetLayout.
  */
  WorksheetLayout m_layout;
  /*! The native scrollbars of matrices shown in a scrolling viewport

    Installed as this worksheet's configuration's MatrixScrollHost; see
    MatrixScrollbars.
  */
  MatrixScrollbars m_matrixScrollbars{this};
public:
  //! The native scrollbars of matrices shown in a scrolling viewport
  MatrixScrollbars &GetMatrixScrollbars() { return m_matrixScrollbars; }
  void FocusFindDialogue()
    {
      if(FindReplacePane *pane = GetActiveFindPane())
        pane->SetFocus();
    }
  //! Whichever find/replace UI is actually in use right now: the dockable
  //! sidebar (GH #2249) if Configuration::FindDialogDockable() is set and
  //! it exists, otherwise the floating dialog's own pane, if one is open.
  //! Returns nullptr if neither is currently available.
  FindReplacePane *GetActiveFindPane() const;
  //! The storage for the autocompletion feature
  AutoComplete &GetAutocomplete() { return m_autocomplete; }
private:
  AutoComplete m_autocomplete;
public:

  Configuration *GetConfig() const { return m_configuration; }

  //! Get the currently active EditorCell
  EditorCell *GetActiveCell() const { return GetDocumentCellPointers().GetActiveCell(); }

  //! Tells us which cell the keyboard selection has started in
  EditorCell *KeyboardSelectionStart() const
    { return GetViewCellPointers().KeyboardSelectionStart(); }

  EditorCell *MouseSelectionStart() const
    { return GetViewCellPointers().MouseSelectionStart(); }

  EditorCell *SearchStart() const
    { return GetViewCellPointers().SearchStart(); }

  int IndexSearchStartedAt() const
    { return GetViewCellPointers().IndexSearchStartedAt(); }

  //! The document-model half of the cell-pointer registry (owned by m_document).
  DocumentCellPointers &GetDocumentCellPointers() { return m_document.GetCellPointers(); }
  const DocumentCellPointers &GetDocumentCellPointers() const { return m_document.GetCellPointers(); }
  //! The transient view-state half of the cell-pointer registry (owned here).
  ViewCellPointers &GetViewCellPointers() { return m_viewCellPointers; }
  const ViewCellPointers &GetViewCellPointers() const { return m_viewCellPointers; }

  DocumentCellPointers::ErrorList &GetErrorList() { return GetDocumentCellPointers().GetErrorList(); }
  TextCell *GetCurrentTextCell() const { return GetDocumentCellPointers().GetCurrentTextCell(); }
  void SetCurrentTextCell(TextCell *cell) { GetDocumentCellPointers().SetCurrentTextCell(cell); }
  /*! Sets the cell Maxima works on; nullptr if it works on none.

    Repaints the cell that stops being the working group: it may show the
    tint of the statement Maxima was evaluating (TS_EVALUATING_STATEMENT),
    which is only drawn while its cell is the working group. Not every caller
    asks for a repaint itself -- KillMaxima() and the status bar update that
    resets the working group once Maxima is idle don't -- and the tint then
    stayed on screen with Maxima idle.
  */
  void SetWorkingGroup(GroupCell *group);
  /*! Has a repaint been requested that RedrawIfRequested() hasn't done yet?

    For the unit tests.
  */
  bool RedrawRequested() const { return m_fullRedrawRequested; }

  /*! Update the table of contents

    This function actually only schedules the update of the table-of-contents-tab.
    The actual update is done when wxMaxima is idle.
  */
  void UpdateTableOfContents();

  /*! Handle redrawing the worksheet or of parts of it

    This functionality is important for scrolling, if we have changed anything
    that needs updating or if part of the screen memory containing a window was
    overwritten by a window that was in front of it and now needs to be redrawn
    for this reason.

    We don't redraw the window immediately if this seems necessary but wait
    for the idle loop instead - which is called when all selected gui events
    have been processed. This allows us to handle events as fast as the user
    can type and (if the user types faster than we can display the text)
    enables us to update the display as often as the typing speed allows, but
    not more often.
    @{
  */
  //! Request the worksheet to be redrawn
  void MarkRefreshAsDone()
    {
      m_redrawStart = nullptr;
      m_fullRedrawRequested = false;
    }

  /*! Redraw the worksheet if RequestRedraw() has been called.

    Also handles setting tooltips and redrawing the brackets on mouse movements.
  */
  bool RedrawIfRequested();

  /*! Request the worksheet to be redrawn

    \param start Which cell do we need to start the redraw in? Subsequent calls to
    this function with different cells start the redraw at the upmost of the cells
    that were passed to it.

    The actual redraw is done in the idle loop which means that as many redraw
    actions are merged as is necessary to allow wxMaxima to process things in
    real time.

    \return true, if we did redraw a workscreet portion.
  */
  void RequestRedraw(GroupCell *start = nullptr);
  /*! Request a part of the worksheet to be redrawn

    \param rect The rectangle that is to be requested to be redrawn. If this
    function is called multiple times the rectangles are automatically merged.

    The actual redraw is done in the idle loop which means that as many redraw
    actions are merged as is necessary to allow wxMaxima to process things in
    real time.
  */
  void RequestRedraw(wxRect rect);

  //! Redraw the window now and mark any pending redraw request as "handled".
  void ForceRedraw()
    {
      RequestRedraw();
      RedrawIfRequested();
    }

  //! To be called after enabling or disabling the visibility of code cells
  void CodeCellVisibilityChanged();

  //! Re-read the configuration
  void UpdateConfig() {
    m_configuration->ReadConfig();
    ApplyOverlayScrollbarsSetting();
    RequestRecalculation();
    Refresh();
  }

  /*! Apply the configuration's OverlayScrollbars() choice to this window

    On wxGTK switches the worksheet between GTK's fading overlay scrollbars
    and classic ones; a no-op on all other platforms. Classic is the default
    because the overlay indicator makes GTK repaint the whole worksheet on
    every frame of its fade animation (see the implementation for details).
    Called from the constructor and whenever the configuration changes.
  */
  void ApplyOverlayScrollbarsSetting();

  //! The name of the currently-opened file
  const wxString &GetCurrentFile() const { return m_document.GetCurrentFile(); }
  //! Set the name of the currently-opened file
  void SetCurrentFile(const wxString &file) { m_document.SetCurrentFile(file); }

  /*! Make a few unicode characters interpretable by maxima.

    Does convert the not equal sign to a '#' and similar.

    Symbols that stand for a single Maxima name (the greek letter pi, the
    sum and square root signs, the logical operators, ...) are no longer
    replaced here: wxMathML.lisp makes them Maxima aliases of that name
    (see wx-define-unicode-aliases there), so they also work in files
    loaded via batch() or load(), and Maxima's aliases variable lists
    the names they stand for. They are only surrounded by spaces here, since Maxima treats
    them as letters, which would glue "a⋀b" into one name. Only what
    an alias cannot express stays here: the fractions and superscripts,
    which become several tokens, the operators Maxima writes with
    punctuation, and wrapping a square root's simple argument in
    parenthesis, which makes "√x" mean sqrt(x).
  */
  const wxString UnicodeToMaxima(wxString s) const
    { return UnicodeToMaxima(std::move(s), m_configuration); }
  //! The same, for a configuration that belongs to no worksheet
  static wxString UnicodeToMaxima(wxString s, const Configuration *configuration);

  //! Scroll to the start of the worksheet.
  void ScrollToStart() { Scroll(0, 0); }

  //! Unfold the cell that produced the error, if necessary and, if requested, scroll to it
  void ScrollToError();

  /*! Where the window this worksheet is shown in keeps its floating
      find-and-replace dialog

    One dialog serves all the worksheets of a window, as the dockable find
    pane does: it acts on the one in front (GH #2883). The window owns it
    (wxMaximaFrame::m_findDialog) and points this at its own pointer to it,
    which the dialog clears when it goes away, so this never points to a
    dialog that is gone. nullptr while the worksheet is in no window.

    Until 2026-12 each worksheet had a dialog of its own, which was only
    deleted after the worksheet, and then cleared its pointer in the deleted
    worksheet.
  */
  FindReplaceDialog **m_windowFindDialog = nullptr;
  //! The floating find-and-replace dialog of this worksheet's window, if open
  FindReplaceDialog *GetFindDialog() const
    { return m_windowFindDialog ? *m_windowFindDialog : nullptr; }
  //! The dockable find-and-replace sidebar (GH #2249), set once by
  //! wxMaximaFrame at startup and never destroyed -- unlike the floating
  //! dialog (GetFindDialog()), which is created/destroyed on demand.
  FindReplacePane *m_findPane = nullptr;

  //! Is the vertically-drawn cursor active?
  bool HCaretActive() const { return GetHCaretCursor().IsActive(); }
  //! Hides the horizontal cursor, e.g. in a worksheet nothing can be inserted into
  void DeactivateHCaret() { GetHCaretCursor().Deactivate(); }

  /*! Can we merge the selected cells into one?

    \todo Does it make sense to make to allow the text of sections and image cells
    with math cells?
  */
  bool CanMergeSelection() const { return m_document.CanMergeSelection(); }

  bool CanUndo() const;

  bool CanRedo() const;

  void Undo();

  void Redo();

  /*! Clear the undo and the redo buffer

    \addtogroup UndoBufferFill
  */
  void TreeUndo_ClearBuffers();

  /*! The constructor

    \param parent The parent window
    \param id The window ID. Often wxID_ANY
    \param The worksheet's initial location
    \param The worksheet's initial size
    \param reactToEvents Can be set to false for creating an example panel, for example
    for the config dialogue.
  */
  Worksheet(wxWindow *parent, int id, Configuration *config,
            wxPoint pos = wxDefaultPosition, wxSize size = wxDefaultSize,
            bool reactToEvents = true);

  //! The destructor
  ~Worksheet() override;

  //! The timer that tells us when the keyboard is inactive so an autosave isn't disrupting
  wxTimer &KeyboardInactiveTimer() { return m_keyboardInactiveTimer; }
private:
  wxTimer m_keyboardInactiveTimer;
public:

  //! Clear the whole worksheet
  void DestroyTree();

  //! Copies the worksheet's entire contents
  std::unique_ptr<GroupCell> CopyTree() const;

  /*! Insert group cells into the worksheet

    \param cells The list of cells that has to be inserted
    \param where The cell the cells have to be inserted after. nullptr means:
    Insert the cells at the beginning of the worksheet.
    \param undoBuffer The buffer the undo information for this action has
    to be kept in. Might be
    - GetTreeUndo().UndoStack() for normal deletes,
    - GetTreeUndo().RedoStack() for deletions while executing an undo or
    - nullptr for: Don't keep any copy of the cells.
  */
  GroupCell *InsertGroupCells(std::unique_ptr<GroupCell> &&cells, GroupCell *where,
                              UndoActions *undoBuffer);

  /*! Insert group cells into the worksheet

    \param cells The list of cells that has to be inserted
    \param where The cell the cells have to be inserted after
  */
  GroupCell *InsertGroupCells(std::unique_ptr<GroupCell> &&cells, GroupCell *where = nullptr);

  /*! Add a new line to the output cell of the working group.

    If maxima isn't currently evaluating and therefore there is no working group
    the line is appended to the last cell of the worksheet, instead.
  */
  void InsertLine(std::unique_ptr<Cell> &&newCell, bool forceNewLine = false);

  /*! Lays out the output of all lines appended in this scope once, at its end.

    InsertLine() lays out the whole output of the cell it appends to, so a
    command that prints thousands of lines one by one costs time quadratic in
    their number -- 59 ms per line once 2000 lines were there, which, at the
    pace disp() in a loop prints, was enough to freeze wxMaxima (GH #2594).
    MaximaProcessManager opens one of these around each run of output items
    it hands to the worksheet. Nothing reads the layout of a cell while its
    output is still arriving, which is what makes deferring it safe; the scope
    ends before anything else Maxima sends (a prompt, a question) is handled.
    Scopes nest; only the outermost one lays out.
  */
  class OutputBatch {
  public:
    explicit OutputBatch(Worksheet *worksheet) : m_worksheet(worksheet) {
      if (m_worksheet)
        m_worksheet->m_outputBatchDepth++;
    }
    ~OutputBatch() {
      if (m_worksheet && (--m_worksheet->m_outputBatchDepth == 0))
        m_worksheet->FinishBatchedOutput();
    }
    OutputBatch(const OutputBatch &) = delete;
    OutputBatch &operator=(const OutputBatch &) = delete;
  private:
    Worksheet *m_worksheet;
  };

  /*! Where the cursor is, as the layout engine's scroll compensation needs it

    The group cell the cursor is in, or the one the horizontal cursor sits
    below. See WorksheetLayout::SetScrollAnchorCallback().
  */
  WorksheetLayout::ScrollAnchor GetScrollAnchor() const;

  /*! Is the cursor on screen?

    Unlike CaretVisibleIs() this never triggers a layout pass: it is asked
    right before output is appended, when the positions on screen are the ones
    that matter, not the ones a pass would compute. (At most it lays out the
    cursor's own cell, if that cell's size has been reset - see
    WorksheetLayout::AnchorY().)
  */
  bool ScrollAnchorVisible();

  /*! Keep the cursor where it is on screen while a cell's output changes.

    To be called right before output is added to or removed from a cell: if
    that cell is above the cursor, the cursor would otherwise move with
    everything below it. If the cursor isn't on screen, what is kept still is
    the topmost group cell in view instead - unless the worksheet is following
    the evaluation, which scrolls anyway. See
    WorksheetLayout::ArmScrollCompensation().
  */
  void KeepCursorStillOnScreen();

  //! The group that the line's cells will belong to - used by InsertLine
  GroupCell *GetInsertGroup() const;

  /*! Finds a GroupCell by its UUID, or nullptr if no cell has that UUID.

    Generates a UUID for any cell that doesn't have one yet, since
    Cell::GetUUID() is lazy -- the same (documented, and shared with the
    MCP tools) side effect of a cell's UUID being written out on the next
    save once anything has asked for it. */
  GroupCell *FindGroupCellByUUID(const wxString &uuid) const;

  /*! Routes output to one specific cell instead of the one being evaluated.

    Set for exactly as long as it takes to append one background job's
    output (see AsyncOutputTarget below and Doxygen/AsyncMaximaOutput.md).
    Everything else in this worksheet decides which cell an output belongs
    to by *when* it arrives; this is the one case where the output says so
    itself, because it arrives long after its own cell stopped being
    current. Use AsyncOutputTarget rather than calling this directly. */
  void SetAsyncOutputTarget(GroupCell *cell) { m_asyncOutputTarget = cell; }
  //! The cell async output is currently being routed to, if any.
  GroupCell *GetAsyncOutputTarget() const { return m_asyncOutputTarget; }

  /*! Scoped SetAsyncOutputTarget(), so an early return or a throw while
    appending can't leave every subsequent ordinary output misrouted to a
    cell that stopped being relevant long ago. */
  class AsyncOutputTarget {
  public:
    AsyncOutputTarget(Worksheet *worksheet, GroupCell *cell)
      : m_worksheet(worksheet) {
      if (m_worksheet)
        m_worksheet->SetAsyncOutputTarget(cell);
    }
    ~AsyncOutputTarget() {
      if (m_worksheet)
        m_worksheet->SetAsyncOutputTarget(nullptr);
    }
    AsyncOutputTarget(const AsyncOutputTarget &) = delete;
    AsyncOutputTarget &operator=(const AsyncOutputTarget &) = delete;
  private:
    Worksheet *m_worksheet;
  };

  /*! Actually recalculate the worksheet.

    \param timeout     If true the walk is time-sliced: after \p timeSliceMs it
                       yields (returning true so the idle handler asks for
                       another tick) and resumes from where it left off next
                       time. If false the whole scheduled range is laid out in
                       one call.
    \param timeSliceMs How long (ms) a time-sliced pass may run before yielding.
                       Only used when \p timeout is true; exposed mainly so tests
                       can force a yield after every cell (a value < 0 does that).

    \return Whether there may be more work to do (the caller should call again).

    See WorksheetLayout::RecalculateIfNeeded(), which does the actual work.
   */
  bool RecalculateIfNeeded(bool timeout = false, long timeSliceMs = 50)
    {
      const bool laidOut = m_layout.RecalculateIfNeeded(timeout, timeSliceMs);
      if (laidOut)
        ForgetSelectionNoLongerShown();
      return laidOut;
    }

  /*! Clears a selection of output cells that the layout no longer shows

    A selection made in output that is broken into lines can start in one
    piece of a cell that is broken into lines and end after that cell. Once
    the window is wide enough to show that cell in 2D, its pieces aren't drawn
    in that order any more, and the walk from the selection's first cell to
    its last one, which highlighting and copying it make, never gets there:
    the highlight was left where the pieces had been, and copying copied part
    of the selection. A selection of a single piece that isn't drawn any more
    isn't recognised.
  */
  void ForgetSelectionNoLongerShown();

  /*! Schedule a recalculation of the worksheet starting with the cell start.

    This only *records* where the next layout pass has to start (it marks the
    group dirty and moves the engine's resume point); it does not size or
    position any cell. The actual work - and, crucially, AdjustSize() once the
    cell positions are correct - happens in RecalculateIfNeeded(). Calling
    AdjustSize() (or otherwise reading cell geometry) right after this, without
    a RecalculateIfNeeded() in between, reads stale positions. Was named
    Recalculate(), which wrongly implied it does the layout itself.
   */
  void RequestRecalculation(Cell *start) { m_layout.RequestRecalculation(start); }

  /*! Schedule a recalculation of the whole worksheet. See RequestRecalculation(Cell*).

    Only for operations that change the geometry of cells at unknown or
    document-wide positions (zoom, font or window-width changes, unfolding).
    An operation that changes one known cell must request
    RequestRecalculation(cell) instead: a targeted request keeps the dirty
    range bounded, so the layout pass neither visits the cells above the
    change nor scans past the cells below it.
   */
  void RequestRecalculation() { m_layout.RequestFullRecalculation(); }

  //! How many cells the last layout pass visited. See WorksheetLayout.
  int GetLastCellsVisited() const { return m_layout.GetLastCellsVisited(); }
  //! How many cells the last layout pass truly recalculated. See WorksheetLayout.
  int GetLastCellsRecalculated() const { return m_layout.GetLastCellsRecalculated(); }

  /*! Empties the current document

    Used before opening a new file or when the "new" button is pressed.
  */
  void ClearDocument();

  void ResetInputPrompts();

  bool CanCopy() const
    {
      return GetDocumentCellPointers().GetSelectionStart() ||
        (GetDocumentCellPointers().GetActiveCell() &&
         GetDocumentCellPointers().GetActiveCell()->CanCopy());
    }

  /*! Would "Copy as MathML" of the current selection produce actual math?

    True only when the selection would serialize to MathML that contains a
    real math element (a variable, number, fraction, ...). A selection of
    plain text, comments, labels or strings serializes to <mtext>/<ms>/<mo>
    only, so offering "Copy as MathML" for it is pointless (and used to yield
    prose wrapped as MathML operators that word processors render oddly).
   */
  bool CanCopyAsMathML() const;

  //! Is the selection a matrix, or a block of one, that "Copy as CSV" can copy?
  bool CanCopyCSV() const;
  /*! The selected matrix, or selected block of one, as CSV (GH #2364)

    Empty if CanCopyCSV() is false. See MatrCell::ToCSV() and CSVDelimiter().
  */
  wxString SelectionToCSV() const;
  /*! What separates the values "Copy as CSV" writes

    A comma, unless the locale writes numbers with a decimal comma: a
    spreadsheet in such a locale expects ";" in a CSV file, and a comma would
    split its numbers apart. There, a tab, which every spreadsheet reads as
    a column break when text is pasted, whatever its locale.
  */
  static wxString CSVDelimiter();

  bool CanPaste() const
    { return GetDocumentCellPointers().GetActiveCell() || GetHCaretCursor().IsActive(); }

  /*! Can the selection be cut?

    Selected cells only if they can be deleted, too: a cell Maxima is
    evaluating can't, and cutting it would only copy it.
  */
  bool CanCut() const
    {
      return (GetDocumentCellPointers().GetActiveCell() && GetDocumentCellPointers().GetActiveCell()->CanCopy()) ||
        (GetDocumentCellPointers().GetSelectionStart() &&
         GetDocumentCellPointers().GetSelectionStart()->GetType() == MC_TYPE_GROUP &&
         CanDeleteSelection());
    }

  //! Select the whole document
  void SelectAll();

  //! Is at least one entire cell selected?
  bool HasCellsSelected() const { return GetDocumentCellPointers().HasCellsSelected(); }

  /*! Delete a range of cells

    \param start The first cell to delete
    \param end The last cell to delete
    \param undoBuffer The buffer the undo information has to be kept in. Might be
    - GetTreeUndo().UndoStack() for normal deletes,
    - GetTreeUndo().RedoStack() for deletions while executing an undo or
    - nullptr for: Don't keep any copy of the cells.
    \addtogroup UndoBufferFill
  */
  void DeleteRegion(
    GroupCell *start,
    GroupCell *end,
    UndoActions *undoBuffer
    );

  /*! Move a range of cells from the document to the undo buffer

    \param start The first cell to delete
    \param end The last cell to delete
    \addtogroup UndoBufferFill
  */
  void DeleteRegion(
    GroupCell *start,
    GroupCell *end
    );

  /*! Delete the currently selected cells

    Actually moves them to the undo buffer so this action can be undone.
    \addtogroup UndoBufferFill
  */
  void DeleteSelection();

  void TOCdnd(GroupCell *dndStart, GroupCell *dndEnd);

  //! Is it possible to delete the cells between start and end?
  bool CanDeleteRegion(GroupCell *start, const GroupCell *end) const;

  //! Is it possible to delete the currently selected cells?
  bool CanDeleteSelection() const { return m_document.CanDeleteSelection(); }

  /*! Delete the currently active cell - or the cell above this one.

    Used for the "delete current cell" shortcut.
  */
  void DeleteCurrentCell();

  //! Returns the selected cell - or nullptr, if the selection isn't an animation 
  AnimationCell *GetSelectedAnimation() const
    {
      if(GetDocumentCellPointers().GetSelectionStart() != GetDocumentCellPointers().GetSelectionEnd())
        return nullptr;
      return dynamic_cast<AnimationCell *>(GetSelectionStart());
    }

  /*! The scrolling matrix the selection lies in, or nullptr (GH #2479)

    That is a matrix shown in a viewport with scrollbars of its own
    (Configuration::OversizedMatrices::scroll) that is selected as a whole,
    has a block of its entries selected, or contains everything that is
    selected. While there is one, the mouse wheel scrolls it instead of the
    worksheet.
  */
  MatrCell *GetSelectedScrollingMatrix() const;
  /*! Lets a mouse wheel event scroll the selected scrolling matrix (GH #2479)

    Handles vertical and horizontal wheels, Shift+wheel (sideways) and the
    finer-grained events touchpads send. A matrix that only scrolls sideways
    is scrolled sideways by a vertical wheel, too. Returns false, leaving
    the event to the worksheet, if no scrolling matrix is selected;
    otherwise the event is consumed even if the matrix is already at its
    edge, so the worksheet doesn't jump away from what is selected.
  */
  bool ScrollSelectedMatrix(const wxMouseEvent &event);
private:
  //! What ScrollSelectedMatrix() has yet to scroll, in pixels times the wheel delta
  wxPoint m_matrixWheelRemainder;
public:

  /*! The attached file the selection is about, or nullptr

    The selection is about an attachment if it is the attachment itself, or
    the one attachment cell whose bracket was clicked.
  */
  AttachmentCell *GetSelectedAttachment() const;

  /*! Attaches a file to the worksheet, as a new cell after the cursor

    \return false, after telling the user why, if the file couldn't be read.
  */
  bool InsertAttachment(const wxString &path);

  /*! The cell after which something dropped at \p point is inserted

    \p point is in document coordinates (see CalcUnscrolledPosition()).
    Between two cells it is the upper one; on a cell it is the cell itself
    if the point is on its lower half, else the cell above it; below the
    last cell, the last cell. nullptr means "at the top of the worksheet".
    Reads the cells' positions, so the layout has to be up to date.
  */
  GroupCell *GroupBeforePoint(wxPoint point) const;

  /*! Puts the horizontal cursor where a file was dropped

    \p point is in window coordinates, as wxDropTarget reports it. Things
    inserted at the cursor afterwards -- InsertAttachment(), OpenHCaret() --
    then land where the user dropped them, not wherever the cursor was.
  */
  void MoveHCaretToDropPoint(wxPoint point);

  //! Returns the selected cell - or nullptr, if the selection isn't an image 
  ImgCell *GetSelectedImgCell() const
    {
      if(GetDocumentCellPointers().GetSelectionStart() != GetDocumentCellPointers().GetSelectionEnd())
        return nullptr;
      return dynamic_cast<ImgCell *>(GetSelectionStart());
    }
  
  //! Returns the selected cell - or nullptr, if the selection isn't image nor animation
  ImgCellBase *GetSelectedImgCellBase() const
    {
      if(GetDocumentCellPointers().GetSelectionStart() != GetDocumentCellPointers().GetSelectionEnd())
        return nullptr;
      return dynamic_cast<ImgCellBase *>(GetSelectionStart());
    }

  //! Returns the selected cell - or nullptr, if the selection isn't a text cell
  TextCell *GetSelectedTextCell() const
    {
      if(GetDocumentCellPointers().GetSelectionStart() != GetDocumentCellPointers().GetSelectionEnd())
        return nullptr;
      return dynamic_cast<TextCell *>(GetSelectionStart());
    }

  //! Does it make sense to enable the "Play" button and the slider now?
  bool CanAnimate() const
    {
      return GetDocumentCellPointers().GetSelectionStart() && GetDocumentCellPointers().GetSelectionStart() == GetDocumentCellPointers().GetSelectionEnd() &&
        (dynamic_cast<AnimationCell *>(GetSelectionStart()) != nullptr);
    }

  /*! Animate the current slide show

    \param run
    - false: Stop the animation
    - true: Run the animation
  */
  void Animate(bool run = true) const;

  void DivideCell();

  void MergeCells();

  void SetLastQuestion(const wxString &lastQuestion){m_document.SetLastQuestion(lastQuestion);}
  wxString GetLastQuestion() const {return m_document.GetLastQuestion();}

  //! Add the currently selected cells to the clipboard and delete them.
  bool CutToClipboard();

  /*! Paste into the worksheet

    \param primary true = paste X11's primary selection (what a middle-click
    pastes), false = the ordinary Ctrl+V clipboard. Only pass true where
    HasPrimarySelection() is true.
  */
  void PasteFromClipboard(bool primary = false);

  /*! Paste LaTeX or MathML maths from the clipboard as a Maxima command

    Converts the formula with wxm::MathToMaxima() (GH #932, GH #760) and puts
    the result where the cursor is if that is in a code cell, or into a new
    code cell otherwise. A formula that has no unambiguous Maxima reading is
    not pasted; the user is told why instead.

    \return true if something was pasted.
  */
  bool PasteMathAsMaxima();

  /*! Does this platform have a primary selection?

    X11 (and Wayland, through GTK and Qt) keeps the last selected text in a
    clipboard of its own that a middle-click pastes. Windows and macOS have
    no such thing, and wxWidgets can't tell: UsePrimarySelection(true) is
    accepted everywhere, IsUsingPrimarySelection() then answers true, and on
    MSW every later clipboard operation silently does nothing. So this is
    decided at compile time.
  */
  static constexpr bool HasPrimarySelection() {
#if defined(__UNIX__) && !defined(__APPLE__)
    return true;
#else
    return false;
#endif
  }

  /*! Copy the current selection to the clipboard

    \param astext
    - true:  Copy the current selection as text
    - false: Copy the current selection as they would appear in a .wxm file
  */
  bool Copy(bool astext = false) const;

  /*! Build the multi-format clipboard object for a non-cell selection.

    The counterpart of Copy() that produces the data (the wxm/MathML/RTF/text/
    bitmap flavors) without touching the actual clipboard, so its formats and
    payloads can be inspected in a unit test. Requires a selection; the caller
    handles the active-cell / image / whole-cell cases before calling this.
   */
  std::unique_ptr<wxDataObject> CreateSelectionDataObject() const;

  //! Copy the selection to the clipboard as it would appear in a .wxm file
  bool CopyCells() const;

  /*! Build the multi-format clipboard object for a whole-cell selection.

    The counterpart of CopyCells() that produces the data (the RTF/text/wxm/
    bitmap/EMF/SVG flavors) without touching the actual clipboard. Returns
    nullptr when nothing is selected.
   */
  std::unique_ptr<wxDataObject> CreateCellsDataObject() const;

  //! Copy a Matlab representation of the current selection to the clipboard
  bool CopyMatlab() const;
  /*! Copy the selection as FriCAS code (wxm::MaximaToFriCAS())

    The simple things only: see MaximaToFriCAS.h for what is translated.
  */
  bool CopyFriCAS() const;
  //! The FriCAS code CopyFriCAS() puts on the clipboard
  wxString SelectionToFriCAS() const;

  //! Copy the selected matrix, or block of one, to the clipboard as CSV
  bool CopyCSV() const;

  //! Copy a textual representation of the current selection to the clipboard
  bool CopyText() const;

  //! Copy the TeX representation of the current selection to the clipboard
  bool CopyTeX() const;

  /*! The Typst markup of the current selection (GH #2687)

    Whole cells become what the Typst export makes of them, without images;
    part of an output becomes one equation, $ ... $.
  */
  wxString SelectionToTypst() const;
  //! Copy the Typst representation of the current selection to the clipboard
  bool CopyTypst() const;

  //! Convert the current selection to MathML
  wxString ConvertSelectionToMathML() const;

  //! A MathML document showing a list of cells, nicely indented
  static wxString CellsToMathML(const Cell *cells);

  /*! Replace this worksheet's lazily rendered clipboard data by data that
    no longer needs the worksheet (GH #2030)

    The formats Copy() and CopyCells() put on the clipboard are rendered when
    another program asks for them, which a closed worksheet cannot do: its
    configuration -- which the copied cells are drawn with -- is gone, and
    once wxMaxima has exited there is nobody left to ask at all. So if the
    clipboard still holds this worksheet's data, this renders the formats
    worth keeping (.wxm, text, RTF, MathML and the bitmap -- not SVG or EMF),
    puts them on the clipboard instead, and asks the system to keep them
    after wxMaxima exits (wxClipboard::Flush()). Called by the destructor;
    does nothing if something else has been copied since.

    \return true if there was data to hand over.
  */
  bool RenderClipboardContents();

  /*! The data RenderClipboardContents() puts on the clipboard

    Everything in it is rendered by the time this returns, and none of it
    refers to the cells or the configuration any more.
  */
  static std::unique_ptr<wxDataObject>
  CreateIndependentDataObject(const ClipboardContents &contents);

  //! Convert the current selection to a bitmap
  wxBitmap ConvertSelectionToBitmap() const;

  //! Copy the MathML representation of the current selection to the clipboard
  bool CopyMathML() const;

  //! Copy a bitmap of the current selection to the clipboard
  bool CopyBitmap() const;

  //! Copy the current animation to the clipboard
  bool CopyAnimation() const;

  //! Copy a svg of the current selection to the clipboard
  bool CopySVG() const;

#if wxUSE_ENH_METAFILE
  //! Copy a svg of the current selection to the clipboard
  bool CopyEMF() const;
#endif

  //! Copy a rtf version of the current selection to the clipboard
  bool CopyRTF() const;

  /*! Copy a self-contained HTML version (inline CSS, base64-embedded images
    -- see WorksheetExport::SelectionToSelfContainedHTML()) of the current
    selection to the clipboard (GH #2265/#2266/#2267). */
  bool CopyHTML() const;

  /*! What CopyHTML() puts on the clipboard, without touching the clipboard

    A selection of whole cells becomes those cells, exported the way "Export
    as HTML" exports them. A selection inside a cell's output -- a result, a
    sub-expression, a block of a matrix's entries -- becomes just that part,
    as CopySelection() returns it (GH #2369). Empty if nothing is selected.
  */
  wxString SelectionToSelfContainedHTML() const;

  wxSize CopyToFile(const wxString &file) const;

  wxSize CopyToFile(const wxString &file, Cell *start, Cell *end, bool asData = false, double scale = 1) const;

  /*! Write each selected group cell's output to an image file in a folder.

    One file per selected cell that has output, named after the cell's output
    label (e.g. "o12.svg"), rendered with the same Svgout/BitmapOut path the
    HTML export uses. This is the direct alternative to harvesting the images
    an HTML export drops into its _htmlimg/ folder.

    \param dir The target directory (must exist).
    \param svg true for .svg files, false for .png files.
    \return the number of image files written.
  */
  int ExportSelectionOutputToDir(const wxString &dir, bool svg);

  /*! Write the output of a cell into a file (wxoutputtofile())

    See WorksheetExport::OutputToFile(); this adds what the worksheet has to
    do around it, as ExportSelectionOutputToDir() does.

    \param group The cell whose output is written.
    \param file  The file; its extension decides the format.
    \param scale The scale of a bitmap or an SVG, 0 for the default: the
                 bitmap scale of the configuration (Export tab) for bitmaps,
                 1 for SVG.
    \param labels Whether the output's labels are written, too.
    \param width  If > 0, the width in pixels of a bitmap or SVG, in place
                  of scale (see WorksheetExport::OutputToFile()).
  */
  WorksheetExport::OutputFileResult ExportOutputToFile(GroupCell *group,
                                                       const wxString &file,
                                                       double scale,
                                                       bool labels = true,
                                                       int width = 0);

  /*! Export the file to an html document

    \todo Worksheet and text cell background work fine, but their names might be interchanged.
  */
  bool ExportToHTML(const wxString &file);

  //! Export the file to a text file maxima's load command can read
  bool ExportToMAC(const wxString &file);

  //! The start of a RTF document
  wxString RTFStart() const;

  //! The end of a RTF document
  wxString RTFEnd() const;

  //! export to a LaTeX file
  bool ExportToTeX(const wxString &file);
  //! export to a Typst file (GH #2687)
  bool ExportToTypst(const wxString &file);

  /*! Export to a tagged PDF file, see PdfExport

    An empty title in options is replaced by the worksheet's title.
    Fails if wxMaxima was built without the PDF export
    (PdfExport::Available()).
  */
  bool ExportToPDF(const wxString &file,
                   const PdfExport::Options &options = PdfExport::Options());

  /*! Convert the current selection to a string
    \param lb
    - true:  Include linebreaks
    - false: Remove linebreaks from the converted string
  */
  wxString GetString(bool lb = false) const;

  GroupCell *GetTree() const { return m_document.GetTree(); }
  std::unique_ptr<GroupCell> *GetTreeAddress() { return &m_document.TreeOwner(); }

  /*! Return the first of the currently selected cells.

    nullptr means: No cell is selected.
  */
  Cell *GetSelectionStart() const
    { return GetDocumentCellPointers().GetSelectionStart(); }

  /*! Return the last of the currently selected cells.

    nullptr means: No cell is selected.
  */
  Cell *GetSelectionEnd() const
    { return GetDocumentCellPointers().GetSelectionEnd(); }

  //! Clear the selection - make it empty, i.e. no selection
  void ClearSelection() { SetSelection(nullptr, nullptr); }

  //! Select the cell sel
  void SetSelection(Cell *sel) { SetSelection(sel, sel); }

  //! Select the cell range start-end
  void SetSelection(Cell *start, Cell *end);

  /*! Find a cell by its UUID

    Looks into folded sections, too: before showing what it finds, call
    RevealCell().
  */
  Cell *FindCellByUUID(const wxString &uuid);

  /*! Unfolds the sections a cell is folded into, so it can be shown

    The unfolding can't be undone: like the cell a question comes from, the
    cell is shown because wxMaxima was asked to show it.
    \return whether anything was unfolded.
  */
  bool RevealCell(const Cell *cell);

  /*! Drops the UUIDs of cells about to be inserted that this worksheet uses

    A copy keeps its cell's UUID, which only a cell that moved should keep: a
    UUID names one cell, the one a link to it means. So cells pasted while
    the original is still in the worksheet get none (one is made when it is
    needed). Also drops all but the first of a UUID the cells contain twice.
  */
  void ForgetUUIDsInUse(GroupCell *cells) const;

  //! Inform the configuration about the current client size.
  void UpdateConfigurationClientSize() { m_layout.UpdateConfigurationClientSize(); }

  /*! We can edit the input if the we have the whole input in selection!
   */
  bool CanEdit() const { return m_document.CanEdit(); }

  bool ActivatePrevInput() { return ActivateInput(-1); }
  bool ActivateNextInput() { return ActivateInput(+1); }
  wxString GetStatusText() const {return m_statusText;}
  bool StatusTextChangedHas() {
    bool retval = (m_statusTextHas != m_statusTextHas_old) ||
      (m_statusText != m_statusText_old);
    m_statusText_old = m_statusText;
    m_statusTextHas_old = m_statusTextHas;
    return retval;
  }
  bool StatusTextHas() const {return m_statusTextHas;}
private:
  /*! Sets the selection string to the text of the selected output

    The block of a matrix's entries, if only a block is selected, else every
    selected cell from GetSelectionStart() to GetSelectionEnd().
  */
  void UpdateOutputSelectionString();
  /* ! A timer that tells us to urgently update the display

     Normally we prioritize tasks: If there are GUI actions to process we do so.
     If not we look if there is data from maxima to process. If not we
     If not we recalculate the worksheet element sizes and positions and if
     there still is no pressing task we update the display. This way we
     respond quickly to the most important inputs.

     This timer, if expired, tells us that if we don't update the screen now
     maxima feels like not being responsive.
  */
  wxTimer m_displayTimeoutTimer;

  template <class T_SRC, class T_DEST>
  inline std::unique_ptr<T_DEST> unique_cast(std::unique_ptr<T_SRC> &&src)
    {
      if (!src) return std::unique_ptr<T_DEST>();

      T_DEST *dest_ptr = &dynamic_cast<T_DEST &>(*src.get());

      (void) src.release();
      return std::unique_ptr<T_DEST>(dest_ptr);
    }
  wxString m_statusText;
  wxString m_statusText_old;
  bool m_statusTextHas = false;
  bool m_statusTextHas_old = false;
  void StatusText(const wxString &text){m_statusText = text; m_statusTextHas = true;}
  void UnsetStatusText(){m_statusTextHas = false;}
  bool ActivateInput(int direction);

public:
  //! Request to scroll to the cursor as soon as wxMaxima is idle
  void ScrollToCaret()
    {
      GetViewCellPointers().SetScrollToCellScheduled(false);
      m_scrollToCaret = true;
    }

  //! Scrolls to the cursor, if requested.
  bool ScrollToCaretIfNeeded();

  //! Scrolls to the cell given by ScheduleScrollToCell; Is called once we have time to do so.
  void ScrollToCellIfNeeded();

  //! Schedules scrolling to a given cell
  void ScheduleScrollToCell(Cell *cell, bool scrollToTop = true)
    {
      GetViewCellPointers().ScrollToCell(cell);
      m_scrollToTopOfCell = scrollToTop;
      m_scrollToCaret = false;

      GetViewCellPointers().SetScrollToCellScheduled(true);
    }

  //! Is the point currently visible on the worksheet?
  bool PointVisibleIs(wxPoint point);

  //! Is the caret (hcaret or vcaret) currently visible on the worksheet?
  bool CaretVisibleIs();

  //! The first groupCell that is currently visible.
  GroupCell *FirstVisibleGC();

  /*! Scrolls to a point on the worksheet

    \todo I have deactivated this assert for the release as it scares the users
    in a case we don't seem to have a problem. But we perhaps should try to find
    out why it is triggered.

    Test case:
    - Create a code cell
    - Press the "hide all code cells" button.
    - click between 2 worksheet cells which makes the cursor appear as a horizontal
    line
    - press any letter.
  */
  void ShowPoint(wxPoint point);

  //! What to do if the worksheet is in the input focus
  void OnSetFocus(wxFocusEvent &event);

  //! What to do if the worksheet looses the input focus
  void OnKillFocus(wxFocusEvent &event);

  //! Does the selection start with a cell of the type "type"
  bool IsSelected(CellType type) const { return m_document.IsSelected(type); }

  /*! Set the slide of the currently selected animation or advance it by one step

    \param change
    - >=0: The slide the animation has to be set to
    - <0:  Advance the animation by one step.
  */
  void StepAnimation(int change = 1);

  //! Is the editor active in the last cell of the worksheet?
  bool IsActiveInLast() const
    { return GetDocumentCellPointers().GetActiveCell() && GetDocumentCellPointers().GetActiveCell()->GetGroup() == GetLastCellInWorksheet(); }

  //! Returns the last cell of the worksheet
  GroupCell *GetLastCell()
    {
      return GetLastCellInWorksheet();
    }

  //! Is the selection in the current working group?
  bool IsSelectionInWorkingGroup() const { return m_document.IsSelectionInWorkingGroup(); }

  void SetActiveCell(EditorCell *cell);

/*!
  Set the HCaret to its default location, at the end of the document.
*/
  void SetDefaultHCaret();

  /*! Set the HCaret at the location of the given Cell.

    @param where   The cell to place the cursor before.
  */
  void SetHCaret(GroupCell *where); // call with false, when manually refreshing
  //! The cell the horizontal cursor is above. nullptr means at the start of the document.
  GroupCell *GetHCaret();

  //! Place the cursor into a new cell where the horizontal cursor is
  void OpenHCaret(const wxString &txt = {})
    {
      if(m_mainToolBar == nullptr)
        OpenHCaret(txt, GC_TYPE_CODE);
      else
        OpenHCaret(txt, m_mainToolBar->GetCellType());
    }

  //! Place the cursor into a new cell where the horizontal cursor is
  void OpenHCaret(const wxString &txt, GroupType type);

  //! Activates the horizontal cursor
  void ShowHCaret();

  /*! Is it possible to issue an undo in the currently selected cell?

    \return false if no cell is selected or there is no further undo information
  */
  bool CanUndoInsideCell() const { return m_document.CanUndoInsideCell(); }

  /*! Switch a character format (bold, ...) of the active text cell on or off.

    What the toolbar's formatting buttons do (GH #492); see
    EditorCell::ToggleFormat(). Does nothing outside a text cell.
  */
  void ToggleTextFormat(TextFormat::Format flag);
  //! Is this character format on where the cursor is? (For the toolbar.)
  bool HasTextFormat(TextFormat::Format flag) const;
  /*! Give the selected text of the active text cell (or what is typed next)
    a colour, or with nothing the colour of its style back.

    What the toolbar's text colour button does; see
    EditorCell::SetTextColor(). Does nothing outside a text cell.
    \param rgb The colour as 0xRRGGBB.
  */
  void SetTextColor(std::optional<std::uint32_t> rgb);
  //! Is the cursor in a cell whose text can be formatted?
  bool CanFormatText() const;

  void UndoInsideCell();

  /*! Is it possible to issue an undo in the currently selected cell?

    \return false if no cell is selected or no redo can be executed.
  */
  bool CanRedoInsideCell() const { return m_document.CanRedoInsideCell(); }

  void RedoInsideCell();

  /*! Do we want to follow the evaluation process?

    Maxima can automagically scroll to the cell that is currently evaluated.
    If it does do so can be queried by FollowEvaluation(). Changing the
    behavior (for example because the user has scrolled away from the
    cell being evaluated and now clearly wants the cursor to stay where
    it is) can be achieved by FollowEvaluation(true) or
    FollowEvaluation(false).
  */
  void FollowEvaluation(bool followEvaluation);

  //! Query if we want to automatically scroll to the cell that is currently evaluated
  bool FollowEvaluation() const
    { return m_followEvaluation; }

  /*! Set or get the "Scrolled away from evaluation" status

    Sets FollowEvaluation() to false and enables the toolbar button to follow the
    evaluation process again.
  */
  void ScrolledAwayFromEvaluation(bool ScrolledAway);

  bool ScrolledAwayFromEvaluation() const
    { return m_scrolledAwayFromEvaluation; }

  void SaveValue();

  bool IsSaved() const
    { return m_document.IsSaved(); }

  /*! Stop the cursor from blinking (animated screenshots, --screenshot)

    A cursor that blinks would make each frame of an animation differ from
    the one before at random; a steady one is shown in every frame.
  */
  void SetSteadyCaret(bool steady)
    {
      m_steadyCaret = steady;
      m_hCaretBlinkVisible = true;
    }

  void SetSaved(bool saved)
    { m_document.SetSaved(saved); }

  void OutputChanged()
    { m_document.OutputChanged(); }

  //! Remove all output cells from the whole worksheet
  void RemoveAllOutput();

  /*! Remove all output cells from the list of cells that starts at \p cell

    Schedules a recalculation starting at \p cell - unless \p cell is part of
    a hidden (folded) subtree: hidden cells are detached from the worksheet
    tree, so they must not become the layout engine's resume point; they get
    laid out when their fold parent is unfolded.
  */
  void RemoveAllOutput(GroupCell *cell);
  // methods related to evaluation queue

  /*! Trigger the evaluation of the current cell(s)

    Internally this function simulates a click on the "Cell/Evaluate Cell(s)"
    button.
  */
  void Evaluate();

  //! Adds a group cell to the evaluation queue marking its contents as "outdated".
  void AddToEvaluationQueue(GroupCell *cell);

  void AddDocumentToEvaluationQueue();

  //! Schedule all cells in the document for evaluation
  void AddEntireDocumentToEvaluationQueue();

  //! Schedule all cells stopping with the one the caret is in for evaluation
  void AddDocumentTillHereToEvaluationQueue();

  //! Add all cells below the cursor to the evaluation queue.
  void AddRestToEvaluationQueue();

  //! Adds a chapter, a section or a subsection to the evaluation queue
  void AddSectionToEvaluationQueue(GroupCell *start);

  //! Schedule all cells in the selection to be evaluated
  void AddSelectionToEvaluationQueue();

  //! Schedule all cells in a region to be evaluated
  void AddSelectionToEvaluationQueue(GroupCell *start, GroupCell *end);

  //! Schedule this cell for evaluation
  void AddCellToEvaluationQueue(GroupCell *gc);

  //! The list of cells that have to be evaluated
  EvaluationQueue &GetEvaluationQueue() { return m_document.GetEvaluationQueue(); }

  void FoldOccurred();

  // methods for folding
  //! Fold a cell (see WorksheetDocument::Fold())
  GroupCell *Fold(GroupCell *which) { return m_document.Fold(which); }

  //! Unfold a cell (see WorksheetDocument::Unfold())
  GroupCell *Unfold(GroupCell *which) { return m_document.Unfold(which); }

  //! Fold or unfold a cell
  GroupCell *ToggleFold(GroupCell *which) { return m_document.ToggleFold(which); }

  GroupCell *ToggleFoldAll(GroupCell *which) { return m_document.ToggleFoldAll(which); }

  void FoldAll() { m_document.FoldAll(); }

  void UnfoldAll() { m_document.UnfoldAll(); }

  // methods for zooming the document in and out
  void SetZoomFactor(double newzoom);

  /*! Shows the worksheet as it would be printed, or as wide as the window again

    See Configuration::PageView(): the worksheet becomes as wide as a page,
    matrices and images are laid out as on paper and a dashed line marks
    where each page ends.
  */
  void SetPageView(bool pageView);
  //! Is the worksheet shown as it would be printed? See SetPageView()
  bool PageView() const { return m_configuration->PageView(); }
  /*! Lays the worksheet out anew after the page settings have changed

    Only needed in the page view: nothing else on screen depends on them.
  */
  void PageSettingsChanged();

  void CommentSelection();

  /*! Called if the user is using the scrollbar for scrolling through the document

    See also OnThumbtrack and OnMouseWheel
  */
  void OnScrollChanged(wxScrollEvent &ev);
  void OnScrollEvent(wxScrollWinEvent &ev);
  void CheckIfActiveCellScrolledOut();
  /*! Called if the mouse wheel sents events

    The virtual mouse wheel touchpads provide are handled by OnThumbtrack instead.
  */
  void OnMouseWheel(wxMouseEvent &event);

  /*! Do an incremental search from the cursor or the point the last search started at

    Used by the find dialog.
    \todo Keep a list of positions the last few letters were found at?
  */
  bool FindIncremental(const wxString &str, bool down, bool ignoreCase, bool searchInInput = true, bool searchInOutput = true);
  bool FindIncremental_RegEx(const wxString &str, bool down, bool searchInInput = true, bool searchInOutput = true);

private:
  /*! Where a search starts: the first fully or partially visible group,
    overridden by the active cursor, the selection or the h-caret.
  */
  WorksheetSearch::SearchStart FindStart(bool down);
  /*! Show a search match in the worksheet: activate the matched editor or
    select the matched cell, scroll to it and warn about a wrapped search.

    \returns true if the target holds a match.
  */
  bool ApplyFindResult(const WorksheetSearch::SearchTarget &target, bool warn);
public:
  /*! Find the next occurrence of a string

    Used by the find dialog. The group-cell iteration lives in
    WorksheetSearch::FindNextTarget; this method derives the start position,
    handles searching for a cell by its UUID and shows the match.
  */
  bool FindNext(const wxString &str, bool down, bool ignoreCase, bool searchInInput = true, bool searchInOutput = true, bool warn = true);
  bool FindNext_Regex(const wxString &str, const bool &down, bool searchInInput = true, bool searchInOutput = true, bool warn = true);

  /*! Replace the current occurrence of a string

    Used by the find dialog.
  */
  void Replace(const wxString &oldString, const wxString &newString, bool ignoreCase);
  void Replace_RegEx(const wxString &oldString, const wxString &newString);

  /*! Replace all occurrences of a string

    Used by the find dialog.
  */
  int ReplaceAll(const wxString &oldString, const wxString &newString, bool ignoreCase, bool searchInInput = true, bool searchInOutput = true);
  int ReplaceAll_RegEx(const wxString &oldString, const wxString &newString, bool searchInInput = true, bool searchInOutput = true);
private:
  /*! What ReplaceAll() and ReplaceAll_RegEx() share

    Runs \p replace on every editor of the worksheet's visible cells, which
    returns how many replacements it made there. No cell gets the cursor for
    that: putting it into each cell in turn, as was done until 2026-12,
    unhid every hidden cell, showed hidden code cells and left the cursor in
    the last cell. All changed cells are one undo step. If anything was
    replaced, the cursor leaves the cell it was in, as an undo inside that
    cell would undo only what changed there; the caret is put below it.
    \return The number of replacements
  */
  int ReplaceInEveryEditor(const std::function<size_t(EditorCell &)> &replace);
public:

  /*! Anonymize the code cells in the current selection for a bug report (GH #1339).

    Replaces every variable/function name that isn't built into Maxima (see
    AutoComplete::GetSymbolList()) with a random, collision-free name, the
    same replacement everywhere the original name occurs within the scanned
    cells. Only code cells (GC_TYPE_CODE) are touched; text/heading cells are
    left alone. If nothing is selected, asks the user whether to anonymize
    the whole document instead of silently doing nothing or silently doing
    everything. All edits are grouped into a single document-level undo step.
  */
  void AnonymizeCodeCells();

  /*! Forget the answers to Maxima's questions remembered by some cells (GH #1018)

    Acts on the code cells in the selection or, if no cells are selected, on
    the cell the cursor is in -- the same cells "Automatically send known
    answers" acts on. Not undoable: the answers aren't part of the undo
    history, and a forgotten answer is learned again the next time the
    question is answered.

    \return the number of cells that actually forgot an answer
  */
  std::size_t ForgetKnownAnswers();

  wxString GetInputAboveCaret();

  wxString GetOutputAboveCaret();

  //! Compile a list of known autocompletion symbols
  void LoadSymbols();

  bool Autocomplete(AutoComplete::autoCompletionType type = AutoComplete::command);

  //! Add a symbol to the autocompletion list
  void AddSymbol(const wxString &fun, AutoComplete::autoCompletionType type = AutoComplete::command)
    { m_autocomplete.AddSymbol(fun, type); }

  //! Add a xml-encoded list of symbols to the autocompletion list
  void AddSymbols(const wxString &xml)
    { m_autocomplete.AddSymbols(xml); }
  //! Add a xml-encoded list of symbols to the autocompletion list
  void AddSymbols(const wxXmlDocument& xml)
    { m_autocomplete.AddSymbols(xml); }

  void SetActiveCellText(const wxString &text);

  bool InsertText(const wxString &text);

  void OpenNextOrCreateCell();

  //! Called when the "Scroll to currently evaluated" button is pressed.
  void OnFollow();

  //! The toolbar of the main window: We need to access it and therefore have it defined here.
  ToolBar *m_mainToolBar = nullptr;

  //! Set this cell as the currently selected one
  void SelectGroupCell(GroupCell *cell);

  /*! Handling questions from and answers for maxima
    @{
  */
  //! Remember the answer to the LastQuestion().
  void SetAnswer(const wxString &answer);
  //! Mark the current question from maxima as "answered"..
  void QuestionAnswered();

  /*! Does maxima wait for the answer of a question?

    \retval true = maxima waits for the answer of a question.
  */
  bool QuestionPending() const
    { return m_document.QuestionPending(); }
  //!@}

  /*! Does maxima currently wait for the answer of a question?

   */
  void QuestionPending(bool pending)
    { m_document.SetQuestionPending(pending); }

  void SetMaximaDocDir(const wxString &dir)
    {
      m_maximaDocDir = dir;
    }
  const wxString &GetMaximaDocDir() const { return m_maximaDocDir; }

  //! Does the GroupCell cell points to contain the question currently asked by maxima?
  bool GCContainsCurrentQuestion(const GroupCell *cell);

  /*! Move the cursor to the question maxima currently asks and if needed add a cell for user input
    */
  bool OpenQuestionCaret(const wxString &txt = {});  //! Execute all collected scroll events in one go.

  /*! Will the question maxima just asked be answered automatically?

    True iff the working group has a stored answer for the current question
    (GetLastQuestion()) and auto-answering is enabled for it. This is the same
    decision OpenQuestionCaret() makes (it calls this), split out so callers
    can know it BEFORE opening the answer cell: the question label has to be
    appended to the output first, or it ends up below the answer editor.
  */
  bool WillAutoAnswer() const;
  void UpdateScrollPos();

  /*! Returns the cell maxima currently works on. nullptr if there isn't such a cell.

    \param resortToLast true = if we already have set the cell maxima works on to nullptr
    use the last cell maxima was known to work on.
  */
  GroupCell *GetWorkingGroup(bool resortToLast = false) const;
  //! Tries to parse maxima's manual in order to find out which anchors it contains
  void LoadHelpFileAnchors(const wxString &docdir, const wxString &maximaVersion)
    {m_maximaManual.LoadHelpFileAnchors(docdir, maximaVersion);}
  wxString GetHelpfileAnchorName(const wxString &keyword)
    {return m_maximaManual.GetHelpfileAnchorName(keyword);}
  wxString GetHelpfileURL(const wxString &keyword)
    {return m_maximaManual.GetHelpfileURL(keyword);}

  //! Suggestions for how the word that was right-clicked on could continue
  std::vector<wxString> m_replacementsForCurrentWord;
#if wxUSE_ACCESSIBILITY
  int GetAccessibilityId(Cell *cell) const;
#endif

#if wxUSE_ACCESSIBILITY
  class AccessibilityInfo: public wxAccessible
  {
  public:
    AccessibilityInfo(wxWindow *parent, Worksheet *worksheet);
    wxAccStatus GetName (int childId, wxString *name);
    wxAccStatus GetChildCount (int *childCount);
    wxAccStatus GetChild (int childId, wxAccessible **child);
    wxAccStatus GetDefaultAction(int childId, wxString *actionName);
    wxAccStatus GetParent (wxAccessible ** parent);
    wxAccStatus GetFocus (int *childId, wxAccessible **child);
    wxAccStatus GetLocation (wxRect &rect, int elementId);
    wxAccStatus HitTest         (const wxPoint &pt,
                                 int *childId, wxAccessible **childObject);
    wxAccStatus GetDescription(int childId, wxString *description);
    wxAccStatus GetRole(int childId, wxAccRole *role);
    wxAccStatus GetState(int childId, long *state);
  private:
    wxWindow *m_parent = nullptr;
    Worksheet *m_worksheet = nullptr;

    class CaretAccessibilityInfo : public wxAccessible {
    public:
      CaretAccessibilityInfo(AccessibilityInfo* parent, Worksheet* worksheet)
        : wxAccessible(worksheet->GetTargetWindow()), m_parent(parent), m_worksheet(worksheet) {}

      wxAccStatus GetName(int childId, wxString *name) override;
      wxAccStatus GetDescription(int WXUNUSED(childId), wxString *description) override;
      wxAccStatus GetParent(wxAccessible **parent) override;
      wxAccStatus GetChildCount(int *childCount) override;
      wxAccStatus GetChild(int childId, wxAccessible **child) override;
      wxAccStatus GetRole(int childId, wxAccRole *role) override;
    private:
      AccessibilityInfo* m_parent;
      Worksheet* m_worksheet;
    };
    CaretAccessibilityInfo* m_caretAccessible = nullptr;

    /*! The selected part of the output, as a screen reader sees it (GH #2382)

      Named after the selection's text, so moving the selection with the
      keyboard reads the newly selected result out. The worksheet's last
      child, after the caret.
    */
    class SelectionAccessibilityInfo : public wxAccessible {
    public:
      SelectionAccessibilityInfo(AccessibilityInfo* parent, Worksheet* worksheet)
        : wxAccessible(worksheet->GetTargetWindow()), m_parent(parent), m_worksheet(worksheet) {}

      wxAccStatus GetName(int childId, wxString *name) override;
      wxAccStatus GetParent(wxAccessible **parent) override;
      wxAccStatus GetChildCount(int *childCount) override;
      wxAccStatus GetChild(int childId, wxAccessible **child) override;
      wxAccStatus GetRole(int childId, wxAccRole *role) override;
      wxAccStatus GetState(int childId, long *state) override;
    private:
      AccessibilityInfo* m_parent;
      Worksheet* m_worksheet;
    };
    SelectionAccessibilityInfo* m_selectionAccessible = nullptr;
    //! The child id of SelectionAccessibilityInfo; the caret's is one less
    int SelectionChildId() const;
  public:
    //! Is output (not whole cells) selected, so the selection has a child?
    static bool HasOutputSelection(const Worksheet *worksheet);
  };
#endif
  MaximaManual m_maximaManual;
  MaximaManual *GetMaximaManual() {return &m_maximaManual;}
protected:
  void FocusTextControl();
  //! The view-independent document state (file, current question, ...) that
  //! Worksheet's document accessors delegate to. Grows as the document/view
  //! split migrates more state off Worksheet.
  WorksheetDocument m_document;
  //! The transient view-state half of the cell-pointer registry (hover,
  //! selection anchors, scroll target, animation timers). Owned here; the
  //! document-model half is owned by m_document.
  ViewCellPointers m_viewCellPointers{this};
  //! A memory we can manually buffer the contents of the area that is to be redrawn in
  wxBitmap m_memory;
  wxSize DoGetBestClientSize() const override;
#if wxUSE_ACCESSIBILITY
  AccessibilityInfo *m_accessibilityInfo = nullptr;
#endif
  //! The x position of the mouse pointer
  int m_pointer_x = -1;
  //! The y position of the mouse pointer
  int m_pointer_y = -1;
  //! Was there a mouse motion we didn't react to until now?
  bool m_mouseMotionWas = false;
  //! Was Ctrl (Cmd on macOS) held during the last mouse motion?
  bool m_pointerCmdDown = false;
  //! Does the worksheet currently show the hand cursor for a link?
  bool m_linkCursorShown = false;
  //! The tooltip for the pointer being over link: its address and how to open it.
  static wxString LinkToolTip(const wxString &link);
  //! Shows the hand cursor while the pointer is over a link and Ctrl is held.
  void UpdateLinkCursor(bool overLink);
  //! The link the last context menu was opened on, see GetContextMenuLink().
  wxString m_contextMenuLink;
  //! Is there an active popup menu?
  bool m_inPopupMenu = false;
};

wxDECLARE_EVENT(TOC_UPDATE_NEEDED_EVENT, wxCommandEvent);

#endif // WORKSHEET_H
