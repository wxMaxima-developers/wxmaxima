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
  The "Attachments and Plots" sidebar.
*/

#ifndef ATTACHMENTSSIDEBAR_H
#define ATTACHMENTSSIDEBAR_H

#include "precomp.h"
#include "CurrentTarget.h"
#include "cells/CellPtr.h"
#include <wx/listctrl.h>
#include <wx/panel.h>
#include <wx/sizer.h>
#include <wx/stattext.h>
#include <wx/timer.h>
#include <cstddef>
#include <memory>
#include <vector>

class Cell;
class Configuration;
class GroupCell;
class Image;
class Worksheet;
class ThumbnailGrid;

/*! A sidebar listing the worksheet's attached files, with thumbnails of its
    plots and images below them

  A click on an entry selects that cell in the worksheet and scrolls to it
  (unfolding it if it was folded away), a double-click opens the attached
  file or shows the plot in the plot viewer, and a right-click on an entry
  (or the menu key) opens a context menu: see ContextMenuActions().

  **It costs nothing while it is hidden**, which is a requirement, not a
  nicety: it hooks into nothing the worksheet does. Instead, while it is
  active (SetActive(), which wxMaximaFrame::AuiManagerUpdate() calls whenever
  the sidebar layout changes, and a wxEVT_SHOW the pane gets) a timer
  compares the worksheet's attachments and images with what it shows, about
  once a second. A hidden sidebar has no timer running, so it does no work
  at all -- no scanning, no thumbnail rendering, no event handling.
  test_AttachmentsSidebar checks that with GetScanCount().

  Change detection doesn't trust addresses: each entry is held by a CellPtr,
  which becomes null when its cell is deleted, so a new cell that happens to
  be allocated where a deleted one was is still seen as new.

  Thumbnails are rendered a few at a time (Image::BitmapAt(), which renders
  an SVG plot at the thumbnail's size), with a time budget per step, so a
  worksheet with hundreds of plots doesn't freeze the program when the
  sidebar is opened. A thumbnail that is still there after a rescan is kept,
  not rendered again.

  The thumbnails fill the sidebar's width, in as many columns as it takes to
  keep each of them at most maxThumbnailWidth wide (FitThumbnails()); after a
  resize the old ones are shown scaled until new ones are rendered. A pane
  much wider than tall -- docked above or below the worksheet -- puts the
  two sections side by side, and its thumbnails are as tall as fits, so it
  needs no layout setting of its own.
*/
class AttachmentsSidebar : public wxPanel
{
public:
  //! What one entry of the sidebar shows
  enum class Kind { Attachment, Image };

  //! One attachment or image of the worksheet, as Collect() finds it
  struct Item
  {
    Kind kind;
    GroupCell *group;
    Cell *cell;
  };

  AttachmentsSidebar(wxWindow *parent, wxm::CurrentTarget<Worksheet> worksheet,
                     int id = wxID_ANY);
  ~AttachmentsSidebar() override;

  /*! Every attachment and image of a worksheet, in document order

    Includes the contents of folded sections. An image is any ImgCellBase in
    a group's output (plots, animations, inserted images) that has an image
    to show.
  */
  static std::vector<Item> Collect(GroupCell *tree);

  /*! Start or stop watching the worksheet

    Activating rescans at once; deactivating stops every timer, so that a
    hidden sidebar does no work at all.
  */
  void SetActive(bool active);
  bool IsActive() const { return m_active; }

  /*! Compare the worksheet with what is shown, and rebuild the lists if they differ

    \return true if the lists were rebuilt.
  */
  bool UpdateIfChanged();

  /*! Render thumbnails that are still missing, for at most budgetMs milliseconds

    \return true if some are still missing afterwards.
  */
  bool RenderPendingThumbnails(long budgetMs);

  //! How often the worksheet was scanned for attachments and images
  std::size_t GetScanCount() const { return m_scanCount; }
  //! How many attachments are listed
  std::size_t GetAttachmentCount() const { return m_attachments.size(); }
  //! How many plots and images are listed
  std::size_t GetImageCount() const { return m_images.size(); }
  //! The label shown below the thumbnail of image number n
  wxString GetImageLabel(long n) const;
  //! The text shown for attachment number n
  wxString GetAttachmentText(long n) const;
  //! Is the thumbnail of image number n rendered yet?
  bool HasThumbnail(long n) const;

  //! Is the attachments section shown? (Hidden while there are none.)
  bool AttachmentSectionShown() const;
  //! Is the plots section shown? (Hidden while there are none.)
  bool ImageSectionShown() const;
  //! Is the "nothing here" hint shown instead of both sections?
  bool EmptyHintShown() const;

  //! The size of a thumbnail, in pixels
  wxSize ThumbnailSize() const { return m_thumbSize; }
  //! How many thumbnails are shown side by side
  int GetColumns() const { return m_columns; }
  //! Are the attachments shown beside the plots, rather than above them?
  bool IsHorizontal() const;
  //! The size the sidebar opens at; its minimum size is smaller
  wxSize PreferredSize() const { return FromDIP(wxSize(200, 400)); }

  //! How many thumbnails fit beside each other, and how big they are
  struct ThumbnailLayout
  {
    wxSize thumbnail;
    int columns;
  };
  /*! Fits thumbnails into an area

    \param area        The space the thumbnails are shown in
    \param labelHeight The height of the label below each thumbnail
    \param margin      The space around each thumbnail
    \param maxWidth    The widest a thumbnail may be: wider areas get more columns
    \param minWidth    The narrowest a thumbnail should be, if the area is wide enough

    A thumbnail is 4:3. It fills its column, unless the area is too low for
    that, which happens when the sidebar is docked above or below the
    worksheet: then one row of thumbnails is as tall as fits, and as many
    of them are shown side by side as fit.
  */
  static ThumbnailLayout FitThumbnails(wxSize area, int labelHeight, int margin,
                                       int maxWidth, int minWidth);

  /*! Select the cell of an entry in the worksheet and scroll to it

    Unfolds it if it was folded away. Does nothing if the cell has been
    deleted since the list was made.
  */
  void GoTo(Kind kind, long n);

  //! What an entry of the context menu does
  enum class Action {
    //! Open an attachment with the program the system uses for its type
    Open,
    //! Save an attachment under a name the user picks
    SaveAs,
    //! Copy an image (or the displayed frame of an animation)
    CopyImage,
    //! Copy an animation as an animation
    CopyAnimation,
    //! Save an image to a file, as the worksheet's "Save Image..." does
    SaveImage,
    //! Show an image in the plot viewer
    ShowEnlarged,
    //! Copy the name of the file the entry came from (FileNameOf())
    CopyFileName,
    //! Copy the full path of the file the entry came from (PathOf())
    CopyPath,
    //! Copy the UUID that names the entry's position in the worksheet
    CopyUuid
  };

  /*! The entries of the context menu of entry n, in menu order

    Attachments get Open, Save As; images Copy, Copy Animation (animations
    only), Save Image, Show Enlarged. Then, for both, Copy File Name if the
    file name is known, Copy File Path if the path is known and may be saved
    with the worksheet, and Copy position (UUID). Empty if there is no such
    entry or its cell has been deleted.

    No "Copy Label": the label of a plot is a variable that usually holds
    an empty string, which is of no use on the clipboard.
  */
  std::vector<Action> ContextMenuActions(Kind kind, long n) const;

  /*! Does what a context menu entry does, for entry n

    \return false if it couldn't, for example because the entry's cell has
            been deleted since the menu was opened.
  */
  bool DoAction(Kind kind, long n, Action action);

  /*! The text the Copy File Name, Copy File Path and Copy position (UUID)
      entries put on the clipboard; empty for other actions

    Asking for the UUID of a cell that has none yet gives it one, which marks
    the worksheet as changed: the UUID is only of use if it is saved.
  */
  wxString TextToCopy(Kind kind, long n, Action action);

  /*! The name, without a directory, of the file an attachment or image came from

    An attachment's file name, or the image's (ImgCellBase::GetFileName());
    empty if it isn't known (a plot made into a temporary file).
  */
  static wxString FileNameOf(const Cell *cell);
  /*! The full path of the file an image was loaded from

    Only if the worksheet saves it (Configuration::SaveImgFileName()): with
    that option off, the user doesn't want the worksheet to reveal where on
    their disk an image was, so we don't offer it either. Empty for
    attachments, which carry their file, not a path.
  */
  static wxString PathOf(const Cell *cell, const Configuration &config);

  /*! The text a list shows for an attachment: its name and size

    Static so that it can be tested without a sidebar.
  */
  static wxString AttachmentText(const Cell *attachment);
  /*! The label below an image's thumbnail

    The name of the file it was made from, if that is known (draw()'s
    file_name, show_image(), an image inserted from a file). Else the output label ("%o5", or a user-defined one) of the image's group, or
    else the first line of its input, shortened. "Image" if neither exists.
  */
  static wxString ImageLabel(const GroupCell *group, const Cell *image);

private:
  //! An entry of one of the two lists
  struct Entry
  {
    CellPtr<GroupCell> group;
    CellPtr<Cell> cell;
    /*! What the cell showed when it was listed (still images only)

      "Reload Image" and "Change Image" give the same cell another image. */
    std::weak_ptr<Image> image;
    //! The thumbnail, if rendered (images only)
    wxBitmap thumbnail;
    //! The label below the thumbnail (images only)
    wxString label;
    //! The thumbnail size the thumbnail was rendered for
    wxSize renderedFor;
  };

  //! Shows only the sections that have entries, or the hint if none has
  void ShowSections();
  //! Recompute the thumbnails' size and columns from the list's size
  void UpdateThumbnailLayout();
  //! Put the sections beside each other, or one above the other
  void UpdateOrientation();
  //! Have any of the cells we show been deleted, or are there others now?
  bool Differs(const std::vector<Item> &items) const;
  //! Rebuild both lists from items, keeping thumbnails that are still valid
  void Rebuild(const std::vector<Item> &items);
  /*! Renders the image of an image cell to fit into a thumbnail

    At the screen's physical resolution, so that it is sharp on a HiDPI
    screen too.
  */
  wxBitmap RenderThumbnail(const Cell *image) const;
  //! (Re)arm the timers, according to m_active and pending thumbnails
  void ScheduleWork();

  void OnTimer(wxTimerEvent &event);
  void OnShow(wxShowEvent &event);
  void OnAttachmentSelected(wxListEvent &event);
  void OnAttachmentActivated(wxListEvent &event);
  void OnAttachmentRightClick(wxListEvent &event);
  void OnImageSelected(wxCommandEvent &event);
  void OnImageActivated(wxCommandEvent &event);
  //! Shows the context menu of entry n where the mouse is
  void ShowContextMenu(Kind kind, long n);
  //! The cell of entry n, or nullptr if there is none or it was deleted
  Cell *EntryCell(Kind kind, long n) const;

  friend class ThumbnailGrid;

  //! The worksheet listed: the window's current one, asked on every use
  wxm::CurrentTarget<Worksheet> m_worksheet;
  wxListCtrl *m_attachmentList = nullptr;
  wxStaticText *m_emptyHint = nullptr;
  //! The width m_emptyHint was last wrapped to
  int m_emptyHintWidth = -1;
  //! The text of m_emptyHint
  static wxString EmptyHintText();
  wxStaticText *m_attachmentHeading = nullptr;
  wxStaticText *m_imageHeading = nullptr;
  //! The plots' thumbnails, each with its label
  ThumbnailGrid *m_imageList = nullptr;
  //! Holds the two sections, one above the other or side by side
  wxBoxSizer *m_sectionsSizer = nullptr;
  //! The size of a thumbnail, in logical pixels
  wxSize m_thumbSize;
  //! How many thumbnails are shown side by side
  int m_columns = 1;
  std::vector<Entry> m_attachments;
  std::vector<Entry> m_images;
  //! The first image whose thumbnail may still be missing
  std::size_t m_nextThumbnail = 0;
  //! The periodic rescan; only running while active
  wxTimer m_pollTimer;
  //! Renders the next few thumbnails; only running while some are missing
  wxTimer m_thumbnailTimer;
  bool m_active = false;
  std::size_t m_scanCount = 0;
  //! True while we change a list's selection ourselves
  bool m_ignoreSelection = false;

  //! How often the worksheet is rescanned while the sidebar is shown
  static constexpr int pollIntervalMs = 1000;
  //! How long one step of thumbnail rendering may take
  static constexpr long thumbnailBudgetMs = 40;
  /*! How long after a resize thumbnails are rendered again at the new size

    Dragging a sash resizes the sidebar many times a second; until it stops,
    the old thumbnails are shown scaled.
  */
  static constexpr int resizeDelayMs = 250;
  //! The widest a thumbnail gets, in DIPs: a wider sidebar gets more columns
  static constexpr int maxThumbnailWidth = 256;
  //! The narrowest a thumbnail gets, in DIPs, if there is room for it
  static constexpr int minThumbnailWidth = 96;
};

#endif // ATTACHMENTSSIDEBAR_H
