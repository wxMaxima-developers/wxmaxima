// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2009-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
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

  This file contains the definition of the class TableOfContents that handles the
  table of contents pane.
*/
#include <memory>
#include <wx/wx.h>
#include <wx/timer.h>
#include <wx/listctrl.h>
#include <wx/dragimag.h>
#include <vector>
#include "precomp.h"
#include "CurrentTarget.h"
#include "Configuration.h"
#include "RegexCtrl.h"
#include "cells/GroupCell.h"

#ifndef TABLEOFCONTENTS_H
#define TABLEOFCONTENTS_H

enum
{
  structure_ctrl_id = 4,
  structure_regex_id
};

/*! This class generates a pane containing the table of contents.

 */
class TableOfContents : public wxPanel
{
public:
  //! \param tree The tree listed: the window's current worksheet's, asked on
  //!        every use
  TableOfContents(wxWindow *parent, int id, wxm::CurrentTarget<Configuration> config,
                  wxm::CurrentTarget<std::unique_ptr<GroupCell>> tree);

  /* The destructor
   */
  ~TableOfContents() override;

  void OnMouseRightDown(wxListEvent &event);

  //! What happens if someone changes the search box contents
  void OnRegExEvent(wxCommandEvent &ev);

  /*! Update the structure information from the tree

    Since this function traverses the tree and we don't want it
    to impact the performance too much
    - we call it only on creation of a cell and on leaving it again
    - and we only traverse the tree if the pane is actually shown.
  */
  void UpdateTableOfContents(GroupCell *pos);

  //! Get the nth Cell in the table of contents.
  GroupCell *GetCell(std::size_t index);

  //! Returns the cell that was last right-clicked on.
  GroupCell *RightClickedOn()
    { return m_cellRightClickedOn; }

  GroupCell *DNDStart() {return m_dndStartCell;}
  GroupCell *DNDEnd() {return m_dndEndCell;}

  /*! Clamp a hit-tested drop position to a valid target.

    hitIndex is tested against the *pre-drop* item count: once the dragged
    block of numberOfCaptionsDragged items is removed, only
    itemCount - numberOfCaptionsDragged "other" items are left, so dropping
    at or past that many means "move to the end of the list" -- clamp to
    that boundary itself. (A negative hitIndex, meaning HitTest() found no
    item there, passes through unchanged.) Shared by OnMouseMotion() and
    OnMouseUp(), and exposed as a pure function so it can be unit-tested
    without needing to synthesize real mouse events -- see
    test_TableOfContentsDnD.cpp.
  */
  static long ClampDropIndex(long hitIndex, int itemCount,
                             std::size_t numberOfCaptionsDragged);
protected:
  void OnSize(wxSizeEvent &event);
  void OnDragStart(wxListEvent &evt);
  void OnMouseUp(wxMouseEvent &evt);
  void OnMouseCaptureLost(wxMouseCaptureLostEvent &event);
  void OnMouseMotion(wxMouseEvent &event);
  void OnTimer(wxTimerEvent &event);

  wxString TocEntryString(GroupCell *cell);
private:
  void UpdateStruct();
  wxm::CurrentTarget<std::unique_ptr<GroupCell>> m_tree;
  // CellPtrs, not raw pointers: the TOC is rebuilt asynchronously, so a cell
  // recorded during a drag/right-click can be destroyed before the resulting
  // menu/drop command reads it back via the getters below. Auto-nulling means a
  // stale reference reads as nullptr (see "Long-lived cell references" in
  // CellPtr.h); the consumers in wxMaxima.cpp null-check / GetTree()->Contains().
  CellPtr<GroupCell> m_dndStartCell;
  CellPtr<GroupCell> m_dndEndCell;
  wxTimer m_scrollUpTimer;
  wxTimer m_scrollDownTimer;
  wxDragImage *m_dragImage = nullptr;
  // CellPtrs, not raw pointers: these caches can lag the worksheet tree, so an
  // entry may refer to a cell that has since been deleted. Auto-nulling turns a
  // stale entry into nullptr rather than a dangling pointer (see "Long-lived
  // cell references" in CellPtr.h). Callers must therefore null-check entries.
  std::vector<CellPtr<GroupCell>> m_displayedGroupCells;
  //! How many toc items did the user drag at the same time?
  std::size_t m_numberOfCaptionsDragged = 0;
  CellPtr<GroupCell> m_cellRightClickedOn;
  //! The item that was dragged away at the start of the current drag-and-drop
  long m_dragStart = -1;
  long m_dragStop = -1;
  signed long m_dragCurrentPos = -1;
  //! The position the dragged item was when we last displayed the reordered toc
  int m_dragFeedback_Last = -1;
  //! The last selected item
  long m_lastSelection;

  //! Remove the image that follows the mouse during a drag, if there is one
  void EndDragImage();

  //! Update the displayed contents.
  void UpdateDisplay();

  wxListCtrl *m_displayedItems;
  RegexCtrl *m_regex;
  //! The items we displayed the last time update() was called
  wxArrayString m_items_old;
  //! Which of these items were shown as folded
  std::vector<bool> m_folded_old;
  wxm::CurrentTarget<Configuration> m_configuration;

  // CellPtrs for the same reason as m_displayedGroupCells above.
  std::vector<CellPtr<GroupCell>> m_structure;
};

#endif // TABLEOFCONTENTS_H
