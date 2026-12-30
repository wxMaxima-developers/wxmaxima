// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2008-2009 Ziga Lenarcic <zigalenarcic@users.sourceforge.net>
//            (C) 2012-2013 Doug Ilijev <doug.ilijev@gmail.com>
//            (C) 2015-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file defines the class Worksheet

  Worksheet represents the worksheet.
*/

#include "Worksheet.h"
#include "MaximaToFriCAS.h"
#include "UnicodeOperators.h"
#include "ClipboardText.h"
#include "TypstMarkup.h"
#include "graphical_io/PdfExport.h"
#include "BTextCtrl.h"
#include "WorksheetSizeMath.h"
#include "cells/AnimationCell.h"
#include "cells/AttachmentCell.h"
#include "graphical_io/BitmapOut.h"
#include "cells/CellList.h"
#include "CompositeDataObject.h"
#include "graphical_io/EMFout.h"
#include "cells/ImgCell.h"
#include "MarkDown.h"
#include "MathImport.h"
#include "dialogs/LoggingMessageDialog.h"
#include "UrlDetection.h"
#include "dialogs/MaxSizeChooser.h"
#include "dialogs/ResolutionChooser.h"
#include "dialogs/MatrixViewer.h"
#include "dialogs/PlotViewer.h"
#include "cells/MatrCell.h"
#include <wx/numformatter.h>
#include "graphical_io/PageBreaks.h"
#include "graphical_io/PDFout.h"
#include "graphical_io/SVGout.h"
#include "Version.h"
#include "Compat.h"
#include "WorksheetContextMenu.h"
#include "OutputTextSelection.h"
#include "cells/TextCell.h"
#include "WorksheetEvalQueue.h"
#include "WorksheetExport.h"
#include "WXMformat.h"
#include "WXMXformat.h"
#include "levenshtein/levenshtein.h"
#include "wxMaxima.h"
#include "wxMaximaFrame.h"
#include "ArtProvider.h"
#include <algorithm>
#include <cstdlib>
#include <memory>
#include <random>
#include <set>
#include <unordered_map>
#include <unordered_set>
#include <vector>
#include <utility>
#include <cstdlib>
#ifdef __WXGTK__
#include <dlfcn.h>
#endif
#include <wx/caret.h>
#include <wx/clipbrd.h>
#include <wx/utils.h>
#include <wx/config.h>
#include <wx/dcbuffer.h>
#include <wx/dcclient.h>
#include <wx/dcgraph.h>
#include <wx/dcmemory.h>
#include <wx/event.h>
#include <wx/fileconf.h>
#include <wx/ffile.h>
#include <wx/filefn.h>
#include <wx/filename.h>
#include <wx/filesys.h>
#include <wx/fs_mem.h>
#include <wx/mstream.h>
#include <wx/region.h>
#include <wx/richtext/richtextbuffer.h>
#include <wx/settings.h>
#include <wx/stopwatch.h>
#include <wx/tokenzr.h>
#include <wx/tooltip.h>
#include <wx/txtstrm.h>
#include <wx/uri.h>
#include <wx/wfstream.h>
#include <wx/wupdlock.h>
#include <wx/xml/xml.h>
#include <wx/zipstrm.h>
#include <cmath>
#include <wx/bmpbndl.h>

//! This class represents the worksheet shown in the middle of the wxMaxima
//! window.
Worksheet::Worksheet(wxWindow *parent, int id,
                     Configuration *config, wxPoint pos, wxSize size, bool reactToEvents)
: wxScrolled<wxWindow>(parent, id, pos, size,
                       wxVSCROLL | wxHSCROLL | wxWANTS_CHARS
#if defined __WXMSW__
                       | wxBORDER_SUNKEN
#endif
                       ),
  m_unsavedDocuments(wxS("unsaved")),
  m_dc(this), m_configuration(config),
  m_layout(config, *this, [this]{ return GetTree(); },
           [this]{ return GetLastCellInWorksheet(); }),
  m_autocomplete(config),
  m_maximaManual(m_configuration) {
  m_autocompletePopup = nullptr;
#ifdef __WXGTK__
  wxString gtk_input_method;
  if (wxGetEnv(wxS("GTK_IM_MODULE"), &gtk_input_method)) {
    if (gtk_input_method == wxS("xim")) {
      wxLogError(_("GTK_IM_MODULE is set to \"xim\". Expect the program to "
                   "hideously flicker and hotkeys to be broken, see for "
                   "example https://github.com/wxWidgets/wxWidgets/issues/18462."));
    }
  }
#endif
  SetMinClientSize(wxSize(100, 100));
  // This is somehow needed for wxAutoBufferedPaintDC
  SetBackgroundStyle(wxBG_STYLE_PAINT);
  GetTargetWindow()->SetBackgroundStyle(wxBG_STYLE_PAINT);

#if wxUSE_ACCESSIBILITY
  m_accessibilityInfo = nullptr;
#endif
  EnableTouchEvents(wxTOUCH_ZOOM_GESTURE);
  m_configuration->SetWorkSheet(this);
  m_configuration->SetDocumentCellPointers(&m_document.GetCellPointers());
  m_configuration->SetViewCellPointers(&m_viewCellPointers);
  m_configuration->SetRecalculateRequestCallback(
    [this](GroupCell *group){ RequestRecalculation(group); });
  m_configuration->SetRecalculateAllRequestCallback(
    [this]{ m_layout.RequestFullRecalculation(); });
  m_configuration->SetAdjustWorksheetSizeRequestCallback(
    [this]{ m_layout.RequestAdjustSize(); });
  m_layout.SetScrollAnchorCallback([this]{ return GetScrollAnchor(); });
  m_configuration->ReadConfig();
  ApplyOverlayScrollbarsSetting();
  SetBackgroundColour(m_configuration->DefaultBackgroundColor());

  m_configuration->SetBackgroundBrush(*(wxTheBrushList->FindOrCreateBrush(
                                                                          m_configuration->DefaultBackgroundColor(), wxBRUSHSTYLE_SOLID)));
  m_autocompletePopup = nullptr;
  m_wxmFormat = wxDataFormat(wxS("text/x-wxmaxima-batch"));
  m_xmlFormat = wxDataFormat(wxS("application/x-wxmaxima-xml"));
  m_mathmlFormat = wxDataFormat(wxS("MathML"));
  m_mathmlFormat2 = wxDataFormat(wxS("application/mathml-presentation+xml"));
  m_rtfFormat = wxDataFormat(wxS("application/rtf"));
  m_rtfFormat2 = wxDataFormat(wxS("text/rtf"));
  // The literal name Windows registers CF_RTF under -- see GH #2264: MS Word
  // looks up the clipboard format by this exact string, not by the
  // MIME-style names above (which is what GTK/Linux word processors expect
  // instead), so without this format Word silently finds no RTF data at all.
  m_rtfFormat3 = wxDataFormat(wxS("Rich Text Format"));
  m_document.SetDocumentView(this);
  GetTreeUndo().ForgetActiveCell();
  m_clickInGC = nullptr;
  LastCache() = nullptr;
  m_timer.SetOwner(this, TIMER_ID);
  m_caretTimer.SetOwner(this, CARET_TIMER_ID);
  m_displayTimeoutTimer.SetOwner(this, DISPLAY_TIMEOUT_ID);

  SetSaved(false);
  AdjustSize();
  m_autocompleteTemplates = true;
  int blinktime = wxCaret::GetBlinkTime();
  if (blinktime < 200)
    blinktime = 200;
  m_caretTimer.Start(blinktime);
  DisableKeyboardScrolling();

  // Pin the worksheet's own layout direction to left-to-right.
  //
  // This is the 2009 workaround for
  // https://bugzilla.redhat.com/show_bug.cgi?id=455863, filed against wxMaxima:
  // in a right-to-left locale the worksheet showed *nothing at all*, because the
  // content was positioned outside the visible rectangle. Forcing LTR keeps the
  // worksheet readable there, at the price of left-aligning text in a language
  // that should be right-aligned -- so it is a band-aid over a real defect, and
  // the defect is still unfixed.
  //
  // The pin stays even for a right-to-left document, and that is deliberate
  // rather than lazy. Letting wxWidgets mirror the window DC does give correct
  // right-to-left prose for free, but it mirrors *only* a window DC, and
  // Cell::Draw is shared with the export and print contexts (BitmapOut, Svgout,
  // Printout), which are never mirrored. Every drawing primitive would then have
  // to know which kind of context it is drawing into, and right-to-left would
  // work on screen but not on paper or in an exported image. Mirroring is
  // therefore done where the positions are computed instead -- see
  // Configuration::RightToLeftDocument().
  SetLayoutDirection(wxLayout_LeftToRight);

  // Which way the *document* reads. It follows the user interface language:
  // wxApp::GetLayoutDirection() asks wxUILocale, which falls back to
  // wxWidgets' own language table, so Hebrew, Arabic, Farsi and Urdu are
  // recognised as right-to-left without the toolkit's translations having to be
  // installed and without wxMaxima needing a translation of its own yet.
  //
  // WXM_LAYOUT_DIRECTION=rtl|ltr overrides that, which is how the right-to-left
  // layout is exercised from a test or from CI without setting a locale at all.
  {
    bool rightToLeft = wxTheApp && (wxTheApp->GetLayoutDirection() ==
                                    wxLayout_RightToLeft);
    const wxStringCharType *source = wxS("the UI language");

    wxString layoutDir;
    if (wxGetEnv(wxS("WXM_LAYOUT_DIRECTION"), &layoutDir)) {
      layoutDir.MakeLower();
      if ((layoutDir == wxS("rtl")) || (layoutDir == wxS("ltr"))) {
        rightToLeft = (layoutDir == wxS("rtl"));
        source = wxS("WXM_LAYOUT_DIRECTION");
      }
    }
    m_configuration->RightToLeftDocument(rightToLeft);

    wxLogMessage(wxS("Document reads %s (from %s); the worksheet window itself "
                     "stays left-to-right."),
                 rightToLeft ? wxS("right-to-left") : wxS("left-to-right"),
                 source);
  }

  // If the following option is missing a size change might cause the scrollbar
  // to be shown causing a size change causing a relayout causing the scrollbar
  // to disappear causing a size change... ...which might be an endless loop.
  ShowScrollbars(wxSHOW_SB_ALWAYS, wxSHOW_SB_ALWAYS);
  ClearDocument();
#if wxUSE_ACCESSIBILITY
  m_accessibilityInfo = new AccessibilityInfo(GetTargetWindow(), this);
  // Actually hand this accessible to the window, so screen readers use it
  // instead of the default wxWindowAccessible (which only exposes a generic
  // "panel" with the raw scrollbars and a null thumb). The window takes
  // ownership and deletes it on destruction.
  GetTargetWindow()->SetAccessible(m_accessibilityInfo);
#endif
  //  Disabled, as it resets the zoom to 1:1 on right-click (GTK) or closes the
  //  right-click dialogue (wxMSW)
  //  Connect(wxEVT_GESTURE_ZOOM, wxZoomGestureEventHandler(Worksheet::OnZoom),
  //        nullptr, this);
  Bind(SIDEBARKEYEVENT, &Worksheet::OnSidebarKey, this);
  Bind(wxEVT_ERASE_BACKGROUND, &Worksheet::EraseBackground, this);
  Bind(wxEVT_MENU, &Worksheet::OnComplete, this,
       EventIDs::popid_autocomplete_keyword1,
       EventIDs::popid_autocomplete_keyword1 + EventIDs::NumberOfAutocompleteKeywords - 1);
  Bind(wxEVT_SIZE, &Worksheet::OnSize, this);
  Bind(wxEVT_PAINT, &Worksheet::OnPaint, this);
  Bind(wxEVT_MOUSE_CAPTURE_LOST, &Worksheet::OnMouseCaptureLost, this);
  if(reactToEvents)
    {
      // Only a worksheet that is really interacted with gets scrolling
      // matrices; a sample worksheet (the style preview) shows them elided.
      m_configuration->SetMatrixScrollHost(&m_matrixScrollbars);
      Bind(wxEVT_LEFT_UP, &Worksheet::OnMouseLeftUp, this);
      Bind(wxEVT_LEFT_DOWN, &Worksheet::OnMouseLeftDown, this);
      Bind(wxEVT_RIGHT_DOWN, &Worksheet::OnMouseRightDown, this);
      Bind(wxEVT_CONTEXT_MENU, &Worksheet::OnContextMenuKey, this);
      Bind(wxEVT_LEFT_DCLICK, &Worksheet::OnDoubleClick, this);
      Bind(wxEVT_MIDDLE_UP, &Worksheet::OnMouseMiddleUp, this);
      Bind(wxEVT_KEY_DOWN, &Worksheet::OnKeyDown, this);
      Bind(wxEVT_CHAR, &Worksheet::OnChar, this);
    }
  Bind(wxEVT_MOTION, &Worksheet::OnMouseMotion, this);
  Bind(wxEVT_ENTER_WINDOW, &Worksheet::OnMouseEnter, this);
  Bind(wxEVT_LEAVE_WINDOW, &Worksheet::OnMouseExit, this);
  Bind(wxEVT_MOUSEWHEEL, &Worksheet::OnMouseWheel, this);
  Bind(wxEVT_TIMER, &Worksheet::OnTimer, this);
  Bind(wxEVT_ERASE_BACKGROUND, &Worksheet::OnEraseBackground, this);
  Bind(wxEVT_KILL_FOCUS, &Worksheet::OnKillFocus, this);
  Bind(wxEVT_SET_FOCUS, &Worksheet::OnSetFocus, this);
  Bind(wxEVT_SCROLL_CHANGED, &Worksheet::OnScrollChanged, this);
  Bind(wxEVT_SCROLLWIN_LINEUP, &Worksheet::OnScrollEvent, this);
  Bind(wxEVT_SCROLLWIN_LINEDOWN, &Worksheet::OnScrollEvent, this);
  Bind(wxEVT_SCROLLWIN_PAGEUP, &Worksheet::OnScrollEvent, this);
  Bind(wxEVT_SCROLLWIN_PAGEDOWN, &Worksheet::OnScrollEvent, this);
  Bind(wxEVT_SCROLLWIN_THUMBRELEASE, &Worksheet::OnScrollEvent, this);
  Bind(wxEVT_SCROLLWIN_THUMBTRACK, &Worksheet::OnScrollEvent, this);
  CallAfter([this] {
    m_configuration->SetCanvasSize(m_configuration->WorksheetCanvasSize(GetClientSize()));
  });
}

void Worksheet::OnSidebarKey(wxCommandEvent &event) {
  // A sidebar button sends its whole symbol as the string, which can be more
  // than one character (t̄ = t + combining macron); the Unicode sidebar only
  // sends the character code as the event's id.
  const wxString symbol = event.GetString().IsEmpty() ?
    wxString(wxUniChar(event.GetId())) : event.GetString();
  if (BTextCtrl::LastActive() == nullptr)
    InsertSymbol(symbol);
  else {
    // Send the char to the last active text control
    wxTextCtrl *textCtrl = BTextCtrl::LastActive();
    long pos = textCtrl->GetInsertionPoint();
    textCtrl->WriteText(symbol);
    textCtrl->SetInsertionPoint(pos + static_cast<long>(symbol.Length()));
    CallAfter(&Worksheet::FocusTextControl);
  }
}

void Worksheet::InsertSymbol(const wxString &symbol) {
  SetFocus();
  // Send the symbol to the active cell or a new cell on the worksheet
  if (GetActiveCell()) {
    GetActiveCell()->InsertText(symbol);
    GroupCell *parent = GetActiveCell()->GetGroup();
    RequestRecalculation(parent);
    RequestRedraw(parent);
  } else
    OpenHCaret(symbol);
}

void Worksheet::FocusTextControl() {
  wxTextCtrl *textCtrl = BTextCtrl::LastActive();
  if (textCtrl) {
    wxLogMessage(_("Forwarding the keyboard focus to a text control"));
    long pos = textCtrl->GetInsertionPoint();
    textCtrl->SetFocus();
    textCtrl->SetInsertionPoint(pos);
  }
}

void Worksheet::EraseBackground(wxEraseEvent &WXUNUSED(event)) {}

wxSize Worksheet::DoGetBestClientSize() const {
  wxSize size(wxSystemSettings::GetMetric(wxSYS_SCREEN_X) * .6,
              wxSystemSettings::GetMetric(wxSYS_SCREEN_Y) * .6);
  if (size.x < 800)
    size.x = 800;
  if (size.y < 600)
    size.y = 600;
  return size;
}

bool Worksheet::RedrawIfRequested() {
  m_displayTimeoutTimer.Start(1000);
  bool redrawIssued = false;
  RecalculateIfNeeded();

  if (m_mouseMotionWas) {
    UnsetStatusText();
    if (!GetViewCellPointers().GetGroupCellUnderPointer() ||
        (m_pointer_y <
         GetViewCellPointers().GetGroupCellUnderPointer()->GetRect().GetTop()) ||
        (m_pointer_y >
         GetViewCellPointers().GetGroupCellUnderPointer()->GetRect().GetBottom())) {
      const GroupCell *oldGroupCellUnderPointer =
        GetViewCellPointers().GetGroupCellUnderPointer();

      // Find out which group cell lies under the pointer. If the pointer is in
      // the gap *between* two cells (below one cell's bottom and above the next
      // cell's top) it lies in neither, so the result stays null and no bracket
      // is shown. (Previously the search snapped to the nearest cell in the
      // walk direction, which made the result flip between the cell above and
      // the cell below on every mouse event while hovering in such a gap.)
      GroupCell *startSearch = GetViewCellPointers().GetGroupCellUnderPointer();
      if (!startSearch) startSearch = GetTree();

      GroupCell *found = nullptr;
      if (startSearch && m_pointer_y > startSearch->GetRect().GetBottom()) {
          // Walk downwards.
          for (auto &tmp : OnList(startSearch)) {
              if (m_pointer_y < tmp.GetRect().GetTop())
                  break; // reached a cell that starts below the pointer: it's in a gap
              if (m_pointer_y <= tmp.GetRect().GetBottom()) {
                  found = &tmp;
                  break;
              }
          }
      } else if (startSearch && m_pointer_y < startSearch->GetRect().GetTop()) {
          // Walk upwards.
          for (Cell *tmp = startSearch; tmp; tmp = tmp->GetPrevious()) {
              if (m_pointer_y > tmp->GetRect().GetBottom())
                  break; // reached a cell that ends above the pointer: it's in a gap
              if (m_pointer_y >= tmp->GetRect().GetTop()) {
                  found = dynamic_cast<GroupCell *>(tmp);
                  break;
              }
          }
      } else if (!GetViewCellPointers().GetGroupCellUnderPointer()) {
          found = startSearch; // pointer is within startSearch's vertical extent
      }
      // GetTree() is null on an empty worksheet (e.g. right after startup);
      // only then is there no cell to point at and nothing to update.
      if (GetTree())
          GetTree()->CellUnderPointer(found);

      // Make the right brackets autohide
      if ((m_configuration->HideBrackets()) &&
          (oldGroupCellUnderPointer !=
           GetViewCellPointers().GetGroupCellUnderPointer())) {
        if (oldGroupCellUnderPointer) {
          RequestRedraw(
                        wxRect(0, oldGroupCellUnderPointer->GetRect().GetTop(),
                               m_configuration->GetIndent(),
                               oldGroupCellUnderPointer->GetRect().GetHeight()));
        }
        if (GetViewCellPointers().GetGroupCellUnderPointer()) {
          RequestRedraw(wxRect(
                               0, GetViewCellPointers().GetGroupCellUnderPointer()->GetRect().GetTop(),
                               m_configuration->GetIndent(),
                               GetViewCellPointers().GetGroupCellUnderPointer()->GetRect().GetHeight()));
        }
      }
    }

    if (GetViewCellPointers().GetGroupCellUnderPointer()) {
      // Update the worksheet's ToolTip: wxWidgets doesn't allow us to specify a
      // separate tooltip for every worksheet element, but it does allow us to
      // set the worksheet's tooltip to the appropriate one for the worksheet
      // element the pointer points to.
      if (GetViewCellPointers().GetGroupCellUnderPointer()->GetOutputRect().Contains(
                                                                           wxPoint(m_pointer_x, m_pointer_y))) {
        GetViewCellPointers().ClearCellUnderPointer();
        wxString toolTip = GetViewCellPointers().GetGroupCellUnderPointer()->GetToolTip(
                                                                              wxPoint(m_pointer_x, m_pointer_y));

        // A link in the output says where it leads instead (GH #2396).
        const wxString link = LinkUnderPointer();
        if (!link.empty())
          toolTip = LinkToolTip(link);
        UpdateLinkCursor(!link.empty());
        if (!toolTip.empty()) {
          if (!GetToolTipText().empty()) {
            if (toolTip != GetToolTipText()) {
              // Disabling and re-enabling tooltips resets the tooltip poput
              // delay timer. We need to do that since we don't have a individual
              // per-cell popout delay timer in the cell the cursor currently is in,
              // but only the per-worksheet one.
              wxToolTip::Enable(false);
              wxToolTip::Enable(true);
              SetToolTip(toolTip);
            }
          } else
            SetToolTip(toolTip);
        } else
          UnsetToolTip();

        if (GetViewCellPointers().GetCellUnderPointer()) {
          const ImgCellBase * const image = GetSelectedImgCellBase();
          if (image != nullptr) {
            StatusText(wxString::Format(
                                        _("%s image, %li×%li, %li ppi"),
                                        image->GetExtension().ToUTF8().data(),
                                        static_cast<long>(image->GetOriginalWidth()),
                                        static_cast<long>(image->GetOriginalHeight()),
                                        static_cast<long>(image->GetPPI())));
          }
        }
      } else {
        // Over a text cell's link the tooltip says where it leads and how to
        // follow it, and while Ctrl is held the pointer turns into a hand.
        const wxString link = LinkUnderPointer();
        if (!link.empty()) {
          const wxString toolTip = LinkToolTip(link);
          if (toolTip != GetToolTipText())
            SetToolTip(toolTip);
        } else
          UnsetToolTip();
        UpdateLinkCursor(!link.empty());
      }
    } else {
      UnsetToolTip();
      GetViewCellPointers().ClearCellUnderPointer();
    }
    if (!GetViewCellPointers().GetGroupCellUnderPointer())
      UpdateLinkCursor(false);
    m_mouseMotionWas = false;
    redrawIssued = true;
  }

  // A change that starts below the bottom of the window changes nothing on
  // screen -- typically output Maxima appends to a cell far below what the
  // user is reading. The layout pass above has already updated the positions
  // and the scrollbar, so there is nothing to repaint but the regions that
  // were asked for separately.
  if (m_fullRedrawRequested && RedrawStartBelowView()) {
    m_fullRedrawRequested = false;
    m_redrawStart = nullptr;
  }

  if (m_fullRedrawRequested) {
    // A redraw of the whole worksheet beginning with a specific cell was requested

    // TODO: Only redraw the region that actually needs refreshing: Currently we
    // refresh the whole screen even if m_redrawStart is set.
    Refresh();
    m_fullRedrawRequested = false;
    m_redrawStart = nullptr;
    redrawIssued = true;
  } else {
    // Ignore regions that we marked for redrawing, but that are outside the
    // current window
    m_regionToRefresh.Intersect(m_configuration->GetVisibleRegion());

    // Only try to draw a region if said region still exists
    if(m_regionToRefresh.IsOk())
      {
        // A redraw of a worksheet region was requested
        wxRegionIterator region(m_regionToRefresh);
        while (region.HaveRects()) {
          wxRect rect = region.GetRect();

          // Don't draw rectangles with zero size or height
          if ((rect.GetWidth() >= 1) && (rect.GetHeight() >= 1)) {
            CalcScrolledPosition(rect.x, rect.y, &rect.x, &rect.y);
            RefreshRect(rect);
          }
          redrawIssued = true;
          region++;
        }
      }
  }
  m_regionToRefresh.Clear();

  return redrawIssued;
}

bool Worksheet::RedrawStartBelowView() const {
  // No cell to start at means "everything": RequestRedraw() without a cell.
  if (!m_redrawStart || m_layout.RecalculationPending())
    return false;
  if (m_redrawStart->GetCurrentPoint().y < 0)
    return false;
  int width, height;
  GetClientSize(&width, &height);
  int viewLeft, viewBottom;
  CalcUnscrolledPosition(0, height, &viewLeft, &viewBottom);
  return m_redrawStart->GetRect().GetTop() > viewBottom;
}

void Worksheet::RequestRedraw(GroupCell *start) {
  m_fullRedrawRequested = true;

  if (start == nullptr)
    m_redrawStart = GetTree();
  else {
    if (m_redrawStart) {
      // No need to waste time avoiding to waste time in a refresh when we don't
      // know our cell's position.
      if ((start->GetCurrentPoint().y < 0) ||
          (m_redrawStart->GetCurrentPoint().y < 0)) {
        m_redrawStart = GetTree();
      } else if (start->GetCurrentPoint().y <
                 m_redrawStart->GetCurrentPoint().y)
        m_redrawStart = start;
    } else
      m_redrawStart = start;
  }

  // Make sure there is a timeout for the redraw
  if (!m_caretTimer.IsRunning()) {
    int blinktime = wxCaret::GetBlinkTime();
    if (blinktime < 200)
      blinktime = 200;
    m_caretTimer.Start(blinktime);
  }
}

void Worksheet::ApplyOverlayScrollbarsSetting() {
#ifdef __WXGTK__
  // GTK3's overlay scrollbar indicator is a composited child window, and
  // compositing makes GTK repaint the whole worksheet on every frame of the
  // indicator's fade-in/fade-out animation - which runs after every pointer
  // or wheel event. Each of those repaints re-renders every visible cell's
  // text, so merely moving the mouse across the worksheet caused
  // full-viewport redraws at frame rate (visible as a stream of font-cache
  // hits in the performance monitor). Classic scrollbars don't have that
  // cost, so they are the default; the configuration lets the user choose
  // the overlay look regardless. The functions are resolved at runtime so
  // this compiles - and degrades to a no-op - with any GTK version wxWidgets
  // might be linked against.
  auto setOverlayScrolling = reinterpret_cast<void (*)(void *, int)>(
    dlsym(RTLD_DEFAULT, "gtk_scrolled_window_set_overlay_scrolling"));
  auto scrolledWindowType = reinterpret_cast<unsigned long (*)()>(
    dlsym(RTLD_DEFAULT, "gtk_scrolled_window_get_type"));
  auto instanceIsA = reinterpret_cast<int (*)(void *, unsigned long)>(
    dlsym(RTLD_DEFAULT, "g_type_check_instance_is_a"));
  if (setOverlayScrolling && scrolledWindowType && instanceIsA &&
      GetHandle() && instanceIsA(GetHandle(), scrolledWindowType()))
    setOverlayScrolling(GetHandle(), m_configuration->OverlayScrollbars());
#endif
}

Worksheet::~Worksheet() {
  // Data this worksheet copied is still rendered on request, from cells that
  // use m_configuration: replace it by data that doesn't, while the
  // configuration still exists (GH #2030). First thing, while this object is
  // still whole: on GTK, wxClipboard::Flush() runs the event loop until the
  // clipboard manager has fetched the data.
  RenderClipboardContents();
  // From here on this object can't handle any events. Its members and
  // m_configuration go away before the wxWindow base class destructor runs,
  // and that destructor can still send us events: on wxGTK4 detaching the
  // widget from its parent unmaps it, and GTK then emits a leave event that
  // reached OnMouseExit() with m_configuration already null, crashing
  // wxMaxima on close. Disabling the handler stops every event, including
  // ones bound to this window from elsewhere, from reaching the dynamic
  // event table, which is what the next platform quirk would hit, too.
  SetEvtHandlerEnabled(false);
  // The view is dying: cells may no longer schedule recalculations on it.
  m_configuration->SetRecalculateRequestCallback({});
  m_configuration->SetRecalculateAllRequestCallback({});
  m_configuration->SetAdjustWorksheetSizeRequestCallback({});
  // Nor may they ask it for scrollbars.
  if (m_configuration->GetMatrixScrollHost() == &m_matrixScrollbars)
    m_configuration->SetMatrixScrollHost(nullptr);
  TreeUndo_ClearRedoActionList();
  TreeUndo_ClearUndoActionList();

  if (wxConfig::Get() != nullptr)
    wxConfig::Get()->Flush();
  if (HasCapture())
    ReleaseMouse();

  m_mainToolBar = nullptr;

  ClearDocument();
  if (m_configuration->GetViewCellPointers() == &m_viewCellPointers) {
    m_configuration->SetDocumentCellPointers(nullptr);
    m_configuration->SetViewCellPointers(nullptr);
  }
  // Detach from the configuration; its destructor asserts that no worksheet
  // is attached any more, which catches owners that destroy their
  // Configuration before the Worksheet that uses it.
  if (m_configuration->GetWorkSheet() == this)
    m_configuration->SetWorkSheet(nullptr);
  m_configuration = nullptr;
}

void Worksheet::DrawPageBreaks(wxDC &dc, const std::vector<wxCoord> &pageStarts,
                               wxCoord top, wxCoord bottom) {
  if (pageStarts.size() < 2)
    return;
  // As wide as the page: this is also what shows where the page ends to the
  // right, if the window is wider.
  const wxCoord left = m_configuration->PageViewLeftEdge();
  const wxCoord right = left + m_configuration->PageSizeInWorksheet().x;
  dc.SetPen(*(wxThePenList->FindOrCreatePen(wxColour(128, 128, 128),
                                            m_configuration->Scale_Px(1),
                                            wxPENSTYLE_SHORT_DASH)));
  // The first page starts at the top of the worksheet: no line there. A page
  // starts at the top of the block that begins it; the line goes just above
  // it, into the gap that separates that block from the one before.
  for (std::size_t i = 1; i < pageStarts.size(); i++) {
    const wxCoord y = pageStarts.at(i) - m_configuration->Scale_Px(2);
    if (y < top)
      continue;
    if (y > bottom)
      break;
    dc.DrawLine(left, y, right, y);
  }
}

void Worksheet::OnPaint(wxPaintEvent &WXUNUSED(event)) {
  wxAutoBufferedPaintDC dc(this);
  if (!dc.IsOk())
    return;
  Paint(dc, GetUpdateRegion());
}

void Worksheet::PaintVisiblePartInto(wxDC &dc) {
  Paint(dc, wxRegion(wxRect(wxPoint(0, 0), GetClientSize())));
}

void Worksheet::Paint(wxDC &dc, const wxRegion &updateRegion) {
  m_configuration->ClearAndEnableRedrawTracing();
  m_configuration->SetBackgroundBrush(*(wxTheBrushList->FindOrCreateBrush(
                                                                          m_configuration->DefaultBackgroundColor(), wxBRUSHSTYLE_SOLID)));

  // Don't attempt to draw in a window of the size 0.
  if ((GetClientSize().x < 1) || (GetClientSize().y < 1))
    return;

  // It is possible that the redraw starts before the idle task attempts
  // to recalculate the worksheet.
  RecalculateIfNeeded();

  // Only now tell the DC where the view starts: the layout pass above may just
  // have scrolled, to keep the cursor or the cells in view still while output
  // above them grew or shrank (WorksheetLayout::ApplyScrollCompensation()).
  // Prepared before it, this paint drew the new layout at the old scroll
  // position -- one frame of everything shifted by the height of the change,
  // corrected by the next paint.
  PrepareDC(dc);

  // Create a graphics context that supports antialiasing, but on MSW
  // only supports fonts that come in the Right Format. Made after PrepareDC(),
  // as it takes over the DC's origin, and through the constructor for the DC's
  // own type, as it was when dc was always the paint DC (a wxBufferedPaintDC,
  // i.e. a wxMemoryDC, on MSW; a wxPaintDC on GTK). dynamic_cast, not
  // wxDynamicCast(): the latter static_casts first and only then checks the
  // class, which UBSan reports as an invalid downcast whenever it fails.
  std::optional<wxGCDC> gcdc;
  if (auto *memoryDC = dynamic_cast<wxMemoryDC *>(&dc))
    gcdc.emplace(*memoryDC);
  else if (auto *windowDC = dynamic_cast<wxWindowDC *>(&dc))
    gcdc.emplace(*windowDC);
  else
    gcdc.emplace(wxGraphicsContext::CreateFromUnknownDC(dc));
  wxGCDC &antiAliassingDC = *gcdc;

  // Don't fill the text background with the background color
  // No need to do the same for the antialiassing DC: We won't use that
  // one for drawing text as on MS Windows it doesn't support all fonts
  dc.SetMapMode(wxMM_TEXT);

  // Now iterate over all single parts of the region we need to redraw and
  // redraw the worksheet. Drawing each part separately (instead of their
  // bounding box) matters: the update region routinely consists of small
  // rectangles in opposite corners of the viewport - the cell bracket that
  // appears under the mouse pointer at the left edge, the full-width but
  // 3-pixel-high horizontal cursor, GTK's overlay scrollbar fading in at the
  // right edge. The bounding box of two such rectangles spans essentially
  // the whole viewport, which made every visible cell re-render its text on
  // every bracket toggle or cursor blink; the individual rectangles are tiny
  // and let the per-cell update-region test skip nearly everything.
  wxRect totalRect = updateRegion.GetBox();
  if ((totalRect.GetWidth() >= 1) && (totalRect.GetHeight() >= 1)) {
    // Feed the performance monitor: count every repaint, and separately the
    // (nearly) full-viewport ones - those re-render every visible cell, so
    // this counter rising during plain mouse movement or a blinking cursor
    // is the signature of a full-redraw feedback loop.
    Configuration::g_stats.worksheetRepaints++;
    if (totalRect.GetWidth() * 10 >= GetClientSize().x * 9 &&
        totalRect.GetHeight() * 10 >= GetClientSize().y * 9)
      Configuration::g_stats.worksheetFullRepaints++;

    // Set line pen and fill brushes
    SetBackgroundColour(m_configuration->DefaultBackgroundColor());
    PrepareDrawGC(dc);
    PrepareDrawGC(antiAliassingDC);

    int width;
    int height;
    GetClientSize(&width, &height);

    wxPoint upperLeftScreenCorner;
    CalcUnscrolledPosition(0, 0, &upperLeftScreenCorner.x,
                           &upperLeftScreenCorner.y);
    wxRect visibleRegion = wxRect(upperLeftScreenCorner,
                                  upperLeftScreenCorner + wxPoint(width, height));

    m_configuration->SetVisibleRegion(visibleRegion);
    m_configuration->SetWorksheetPosition(GetPosition());

    // In the page view: where the pages a printout would have start. This
    // walks the whole worksheet, but only once per paint and only by the
    // groups' and lines' positions, which is cheap compared to drawing.
    std::vector<wxCoord> pageStarts;
    if (m_configuration->PageView() && GetTree())
      pageStarts = wxm::BreakIntoPages(GetTree(), m_configuration->PageSizeInWorksheet().y);

    // Matrices that scroll report in as they are drawn; see MatrixScrollbars.
    m_matrixScrollbars.BeginPaint();
    for (wxRegionIterator regionPart(updateRegion); regionPart; ++regionPart) {
      const wxRect partRect = regionPart.GetRect();
      if ((partRect.GetWidth() < 1) || (partRect.GetHeight() < 1))
        continue;

      // Tell the configuration where to crop in this region
      int xstart, xend, top, bottom;
      CalcUnscrolledPosition(partRect.GetLeft(), partRect.GetTop(), &xstart, &top);
      CalcUnscrolledPosition(partRect.GetRight(), partRect.GetBottom(), &xend, &bottom);
      wxRect unscrolledRect;
      unscrolledRect.SetLeft(xstart);
      unscrolledRect.SetRight(xend);
      unscrolledRect.SetTop(top);
      unscrolledRect.SetBottom(bottom);
      m_configuration->SetUpdateRegion(unscrolledRect);

      // Clear the drawing area (Clear() doesn't work on some wx3.0 installs)
      dc.SetPen(*wxTRANSPARENT_PEN);
      dc.SetBrush(m_configuration->GetBackgroundBrush());
      dc.DrawRectangle(unscrolledRect);

      // In the page view, shade what lies right of the page's printable width,
      // so it is visible where the page ends. Drawn before the cells, so that
      // output too wide for the page still shows, and shows as overflowing.
      if (m_configuration->PageView()) {
        const wxCoord pageRight = m_configuration->PageViewLeftEdge() +
          m_configuration->PageSizeInWorksheet().x;
        if (unscrolledRect.GetRight() >= pageRight) {
          dc.SetBrush(*wxTheBrushList->FindOrCreateBrush(
            Configuration::OutsidePageColour(
              m_configuration->GetBackgroundBrush().GetColour()),
            wxBRUSHSTYLE_SOLID));
          dc.DrawRectangle(wxRect(wxPoint(std::max(pageRight, unscrolledRect.GetLeft()),
                                          unscrolledRect.GetTop()),
                                  unscrolledRect.GetBottomRight()));
        }
      }

      //
      // Draw the cell contents
      //
      if (GetTree()) {
        dc.SetPen(*(wxThePenList->FindOrCreatePen(
                                                  m_configuration->GetColor(TS_MATH), 1, wxPENSTYLE_SOLID)));
        dc.SetBrush(*(wxTheBrushList->FindOrCreateBrush(
                                                        m_configuration->GetColor(TS_MATH))));
        for (auto &cell : OnList(GetTree())) {
          if (cell.GetCurrentPoint().y + (cell.GetHeight() - cell.GetCenter()) < top) continue;
          if (cell.GetCurrentPoint().y - cell.GetCenter() > bottom) break;

          wxRect cellRect = cell.GetRect();

          // Clear the image cache of all cells above or below the viewport.
          if (cellRect.GetTop() >= bottom || cellRect.GetBottom() <= top) {
            // Only actually clear the image cache if there is a screen's height
            // between us and the image's position: Else the chance is too high
            // that we will very soon have to generated a scaled image again.
            if ((cellRect.GetBottom() <= m_lastBottom - 2 * height) ||
                (cellRect.GetTop() >= m_lastTop + 2 * height)) {
              if (cell.GetOutput())
                cell.GetOutput()->ClearCacheList();
            }
          }
          //      m_drawThreads.push_back(std::jthread(&Worksheet::DrawGroupCell_UsingBitmap,
          //                                  this,
          //                                  &dc, &cell, unscrolledRect));
          DrawGroupCell(dc, antiAliassingDC, cell);
        }
      }

      DrawPageBreaks(dc, pageStarts, top, bottom);

      {
        std::lock_guard<std::mutex> guard(m_drawDCLock);

        //
        // Draw the horizontal caret
        //
        if ((GetHCaretCursor().IsActive()) && (!GetHCaretCursor().SelectionStart()) &&
            (m_hCaretBlinkVisible) && (m_hasFocus) && (GetHCaretCursor().Position())) {
          dc.SetPen(*(wxThePenList->FindOrCreatePen(
                                                    m_configuration->GetColor(TS_CURSOR), 1, wxPENSTYLE_SOLID)));
          dc.SetBrush(*(wxTheBrushList->FindOrCreateBrush(
                                                          m_configuration->GetColor(TS_CURSOR), wxBRUSHSTYLE_SOLID)));
          wxRect currentGCRect = GetHCaretCursor().Position()->GetRect();
          int caretY = (static_cast<int>(m_configuration->GetGroupSkip())) / 2 +
            currentGCRect.GetBottom() + 1;
          dc.DrawRectangle(
                           upperLeftScreenCorner.x + m_configuration->GetBaseIndent(),
                           caretY - m_configuration->GetCursorWidth() / 2, MC_HCARET_WIDTH,
                           m_configuration->GetCursorWidth());
        }

        if ((GetHCaretCursor().IsActive()) && (!GetHCaretCursor().SelectionStart()) && (m_hasFocus) &&
            (!GetHCaretCursor().Position())) {
          if (!m_hCaretBlinkVisible) {
            dc.SetBrush(
                        m_configuration->GetBackgroundBrush());
            dc.SetPen(*wxThePenList->FindOrCreatePen(
                                                     GetBackgroundColour(), m_configuration->Scale_Px(1)));
          } else {
            dc.SetPen(*(wxThePenList->FindOrCreatePen(
                                                      m_configuration->GetColor(TS_CURSOR), m_configuration->Scale_Px(1),
                                                      wxPENSTYLE_SOLID)));
            dc.SetBrush(*(wxTheBrushList->FindOrCreateBrush(
                                                            m_configuration->GetColor(TS_CURSOR), wxBRUSHSTYLE_SOLID)));
          }

          wxRect cursor =
            wxRect(upperLeftScreenCorner.x + m_configuration->GetCellBracketWidth(),
                   (m_configuration->GetBaseIndent() -
                    m_configuration->GetCursorWidth()) /
                   2 + m_configuration->GetWorksheetTopOffset(),
                   MC_HCARET_WIDTH, m_configuration->GetCursorWidth());
          dc.DrawRectangle(cursor);
        }
      }
    } // end of the update-region-part loop
    m_matrixScrollbars.EndPaint(updateRegion);

    // Track the viewport for the image-cache eviction check above.
    m_lastTop = upperLeftScreenCorner.y;
    m_lastBottom = upperLeftScreenCorner.y + height;

    // Count paints whose drawing no longer matches the scroll position: each
    // one showed the user a wrongly placed frame. See GetStalePaintCount().
    int viewX, viewY;
    GetViewStart(&viewX, &viewY);
    if (dc.GetDeviceOrigin().y != -viewY * m_layout.GetScrollUnit())
      m_stalePaints++;
  }

  m_configuration->ReportMultipleRedraws();
}

void Worksheet::PrepareDrawGC(wxDC &dc) const
{
  dc.SetMapMode(wxMM_TEXT);
  dc.SetBackgroundMode(wxTRANSPARENT);
  dc.SetBackground(m_configuration->GetBackgroundBrush());
  dc.SetBrush(m_configuration->GetBackgroundBrush());
  // Transparent pen so the area-clearing DrawRectangle()s fill only (no perimeter
  // stroke). The old default was *wxWHITE_PEN, whose 1px border was invisible only
  // on a white background -- on a dark background it showed as a 1px ring, and on
  // DCs where the pen over-strokes by a pixel it would even clear one pixel too
  // many. Filling without a border avoids both.
  dc.SetPen(*wxTRANSPARENT_PEN);
  dc.SetLogicalFunction(wxCOPY);
}

void Worksheet::DrawGroupCell_UsingBitmap(wxDC *dc, GroupCell *cell)
{
  // Determine which rectangle we need to draw, effectively:
  // The part of the GroupCell that is in the region to be drawn.
  wxRect drawRect = cell->GetRect();
  if(drawRect.GetHeight() < 1)
    return;
  if(drawRect.GetWidth() < 1)
    return;
  wxSize sz(drawRect.GetWidth(), drawRect.GetHeight());

  // Create a bitmap of the size of our drawRect
#ifdef __WXMAC__
  wxBitmap bmp =
    wxBitmap(sz * wxWindow::GetContentScaleFactor(), wxBITMAP_SCREEN_DEPTH,
             wxWindow::GetContentScaleFactor());
#else
  wxBitmap bmp =
    wxBitmap(sz * wxWindow::GetContentScaleFactor(), wxBITMAP_SCREEN_DEPTH);
#endif
  wxASSERT(bmp.IsOk());
  {
    // Create a DrawContext that draws on a bitmap the size of our drawRect
    std::unique_lock<std::mutex> lock(m_drawDCLock);
    wxMemoryDC dcm(bmp);
    lock.unlock();
    dcm.SetUserScale(wxWindow::GetContentScaleFactor(),
                     wxWindow::GetContentScaleFactor());
    dcm.SetDeviceOrigin(-drawRect.GetLeft(), -drawRect.GetTop());
    //dcm.SetLogicalOrigin(-drawRect.GetLeft(), -drawRect.GetTop());
    PrepareDrawGC(dcm);
    wxASSERT(dcm.IsOk());
    // Create an antialiassing DrawContext that draws on dcm
    wxGCDC antiAliassingDC(dcm);
    PrepareDrawGC(antiAliassingDC);
    wxASSERT(antiAliassingDC.IsOk());

    // Clear the drawing area. Clear() doesn't work in some wx3.0 installs
    dcm.DrawRectangle(drawRect);

    // Fill the bitmap with contents
    DrawGroupCell(dcm, antiAliassingDC, *cell);

    // This lock does guard the destruction of the memory DC, as well as the blit
    lock.lock();
    // Blit the bitmap onto the destination dc
    dc->Blit(drawRect.GetLeft(), drawRect.GetTop(), drawRect.GetWidth(), drawRect.GetHeight(),
             &dcm, drawRect.GetLeft(), drawRect.GetTop());
  }
}

void Worksheet::DrawGroupCell(wxDC &dc, wxDC &adc, GroupCell &cell)
{
  const bool drawContents = cell.DrawThisCell();
  // The bracket lives in the indentation to the left of the cell's contents, so
  // it has to be (re)drawn even when only that strip - and not the contents -
  // lies in the update region. This is what lets a bracket appearing/vanishing
  // under the mouse repaint just the narrow bracket column instead of the whole
  // cell. (cell.Draw() draws the bracket and then gates its contents on
  // DrawThisCell() itself, so passing through here with only the bracket in the
  // update region paints the bracket and skips the contents.)
  const bool drawBracket =
      m_configuration->ShowBrackets() &&
      m_configuration->InUpdateRegion(cell.GetBracketRect());

  if (!drawContents && !drawBracket)
    return;

  // DrawBracket() reflects these flags, so set them whenever we draw the cell.
  cell.InEvaluationQueue(GetEvaluationQueue().IsInQueue(&cell));
  cell.LastInEvaluationQueue(GetEvaluationQueue().GetCell() == &cell);

  if (drawContents) {
    //
    // Draw the selection marks for an eventual selection inside this cell
    //
    if (HasCellsSelected() &&
        (GetDocumentCellPointers().GetSelectionStart()->GetType() != MC_TYPE_GROUP) &&
        (&cell == GetDocumentCellPointers().GetSelectionStart()->GetGroup())) {
      // Draw the marker that tells us which output cells are selected -
      // if output cells are selected, that is.
      dc.SetPen(*(wxThePenList->FindOrCreatePen(m_configuration->GetColor(TS_SELECTION),
                                                1, wxPENSTYLE_SOLID)));
      dc.SetBrush(*(wxTheBrushList->FindOrCreateBrush(m_configuration->GetColor(TS_SELECTION))));
      const auto block = GetDocumentCellPointers().GetSelectedMatrixBlock();
      auto *blockMatrix = GetDocumentCellPointers().GetSelectionStart().CastAs<MatrCell *>();
      if (const auto text = GetDocumentCellPointers().GetSelectedText()) {
        // Only some characters of a run of text cells are selected (GH #825)
        for (Cell &c : OnDrawListFrom(text->first)) {
          if (auto *textCell = dynamic_cast<TextCell *>(&c)) {
            const std::size_t from = (&c == text->first) ? text->from : 0;
            const std::size_t to = (&c == text->last) ? text->to :
              textCell->DisplayedLength();
            const wxRect rect = textCell->CharacterRect(from, to);
            if (!rect.IsEmpty() && m_configuration->InUpdateRegion(rect))
              dc.DrawRectangle(rect);
          }
          if (&c == text->last)
            break;
        }
      } else if (block && blockMatrix) {
        // Only a block of this matrix's entries is selected (GH #2345)
        const wxRect rect = blockMatrix->BlockRect(*block);
        if (!rect.IsEmpty())
          dc.DrawRectangle(rect);
      } else {
        // A cell that is broken into lines is drawn as its pieces, which the
        // draw list visits after it, so they are what is highlighted.
        const Cell *const last =
          GetDocumentCellPointers().GetSelectionEnd()->GetLastDrawnPart();
        for (Cell &c : OnDrawListFrom(GetDocumentCellPointers().GetSelectionStart().get())) {
          if (!c.IsBrokenIntoLines() && !c.IsHidden() &&
              &c != GetActiveCell())
            c.DrawBoundingBox(dc, false);
          if (&c == last)
            break;
        }
      }
      dc.SetBrush(m_configuration->GetBackgroundBrush());
      dc.SetPen(*wxTRANSPARENT_PEN);
    }
  }
  cell.Draw(&dc, &adc);
}

GroupCell *Worksheet::InsertGroupCells(std::unique_ptr<GroupCell> &&cells,
                                       GroupCell *where) {
  // What has been undone before refers to the worksheet as it was then.
  TreeUndo_ClearRedoActionList();
  return InsertGroupCells(std::move(cells), where, &GetTreeUndo().UndoStack());
}

// InsertGroupCells
// inserts groupcells after position "where" (nullptr = top of the document)
// Multiple groupcells can be inserted when cells->m_next != nullptr
// Returns the pointer to the last inserted group cell to have fun with
GroupCell *Worksheet::InsertGroupCells(std::unique_ptr<GroupCell> &&cells,
                                       GroupCell *where,
                                       UndoActions *undoBuffer) {
  if (!cells)
    return nullptr; // nothing to insert

  // The document owns the cell tree, so it does the actual splice and notifies
  // this window (recalc/redraw/adjust size/modified) through the
  // WorksheetDocumentView interface.
  GroupCell *firstOfCellsToInsert = cells.get();
  GroupCell *lastOfCellsToInsert = m_document.InsertCells(std::move(cells), where);

  // Recording the undo action needs the undo-buffer size limit from the
  // Configuration, which is a view concern, so it stays here.
  if (undoBuffer)
    TreeUndo_MarkCellsAsAdded(firstOfCellsToInsert, lastOfCellsToInsert,
                              undoBuffer);
  return lastOfCellsToInsert;
}

void Worksheet::ScrollToError() {
  GroupCell *errorCell = GetDocumentCellPointers().GetErrorList().LastError();

  if (!errorCell)
    errorCell = GetWorkingGroup(true);

  if (!errorCell)
    return;

  // If the cell that errored is folded away, don't force it open just to
  // point at it (GH #1952): folding a time-consuming calculation down to
  // one line so the worksheet stays readable is defeated if a single error
  // deep inside unconditionally unfurls the whole thing. Land on the
  // outermost fold header that is actually part of the visible tree
  // instead, leaving the fold itself untouched.
  GroupCell *target = errorCell;
  while (GroupCell *parent = target->GetHiddenTreeParent())
    target = parent;
  if (target != errorCell) {
    SetHCaret(target);
    ScrollToCaret();
    return;
  }

  // Try to scroll to a place from which the full error message is visible
  ScrollToCaret();

  // Set the cursor as close to the error as possible.
  if (errorCell->GetEditable() && errorCell->GetEditable()->ErrorIndexSet()) {
    ClearSelection();
    GetHCaretCursor().SetSelectionAnchors(nullptr, nullptr);
    SetActiveCell(errorCell->GetEditable());
    errorCell->GetEditable()->GotoError();
    ScrollToCaret();
  } else
    SetHCaret(errorCell);
}

void Worksheet::SetWorkingGroup(GroupCell *group) {
  GroupCell *const previous = GetDocumentCellPointers().GetWorkingGroup();
  GetDocumentCellPointers().SetWorkingGroup(group);
  if (previous && (previous != group))
    RequestRedraw(previous);
}

GroupCell *Worksheet::GetWorkingGroup(bool resortToLast) const {
  GroupCell *cell = GetDocumentCellPointers().GetWorkingGroup(resortToLast);

  if (!resortToLast)
    return cell;

  // The last group maxima was working on no more exists or has been deleted.
  if (!cell && GetHCaretCursor().IsActive())
    cell = GetHCaretCursor().Position();

  // No such cursor? Perhaps there is a vertically drawn one.
  if (!cell && GetActiveCell())
    cell = GetActiveCell()->GetGroup();

  // If there is no such cell, neither, we append the line to the end of the
  // worksheet.
  if (!cell)
    cell = GetLastCellInWorksheet();

  return cell;
}

GroupCell *Worksheet::FindGroupCellByUUID(const wxString &uuid) const {
  if (uuid.IsEmpty() || !GetTree())
    return nullptr;
  // Deliberately does NOT generate a UUID for cells that lack one, unlike
  // the MCP tools' otherwise-identical lookup. Cell::GetUUID() is lazy, and
  // only a cell wxMaxima has actually sent to Maxima can be named here --
  // those already had one forced on them by
  // MaximaEvaluator::CellIdConfigCommand(). Generating one for every other
  // cell in the document would mean a single background result silently
  // adding a UUID to every cell of the worksheet, all of which then get
  // written out on the next save. An empty UUID cannot match the non-empty
  // string rejected above, so there is nothing to gain by it either.
  for (GroupCell &cell : OnList(GetTree()))
    if (cell.GetUUID() == uuid)
      return &cell;
  return nullptr;
}

GroupCell *Worksheet::GetInsertGroup() const {
  // A background job's output names the cell it belongs to, so it wins over
  // "whichever cell happens to be current" -- that is the entire point: by
  // the time it arrives, the cell that started it stopped being current
  // long ago. Only ever set for the duration of one append, via
  // Worksheet::AsyncOutputTarget.
  if (m_asyncOutputTarget)
    return m_asyncOutputTarget;

  GroupCell *cell = GetWorkingGroup(true);

  if (!cell && GetActiveCell())
    cell = GetActiveCell()->GetGroup();

  return cell;
}

void Worksheet::InsertLine(std::unique_ptr<Cell> &&newCell, bool forceNewLine) {
  if (!newCell)
    return;

  GroupCell *cell = GetInsertGroup();
  if (!cell)
    return;

  // The append is about to push everything below this cell down, including
  // the cursor if it sits there. If the user can see the cursor, keep it where
  // it is on screen: that is where they are reading or typing.
  // Within a batch only before its first append: that is when the layout
  // still shows where the cursor is. Later appends would only make this lay
  // out the output again -- once per line (GH #2594).
  if ((m_outputBatchDepth == 0) || m_outputBatchGroups.empty())
    KeepCursorStillOnScreen();

  newCell->ForceBreakLine(forceNewLine);
  cell->AppendOutput(std::move(newCell));
  m_layout.RequestAdjustSize();

  const bool async = m_asyncOutputTarget;
  if (m_outputBatchDepth > 0) {
    // Laid out once the batch ends (GH #2594).
    if (m_outputBatchGroups.empty() ||
        (m_outputBatchGroups.back().first.get() != cell) ||
        (m_outputBatchGroups.back().second != async))
      m_outputBatchGroups.emplace_back(cell, async);
    return;
  }
  LayOutAppendedOutput(cell, async);
}

void Worksheet::FinishBatchedOutput() {
  // Taken out of the member first, so the list starts empty for the next
  // batch whatever laying out does.
  auto groups = std::move(m_outputBatchGroups);
  m_outputBatchGroups.clear();
  for (const auto &[group, async] : groups) {
    // The cell may have been deleted while its output was arriving.
    if (group)
      LayOutAppendedOutput(group, async);
  }
}

void Worksheet::LayOutAppendedOutput(GroupCell *cell, bool async) {
  cell->OutputHeightChanged();
  AdjustSize();
  OutputChanged();
  RequestRedraw(cell);
  RedrawIfRequested();

  // Deliberately not for async output: "follow evaluation" means following
  // what the user asked Maxima to do now, and a background job's result
  // arriving is not that. Yanking the view back to a cell the user
  // deliberately scrolled away from -- possibly minutes ago, possibly while
  // they are typing somewhere else -- would make background jobs hostile to
  // use rather than useful.
  if (FollowEvaluation() && !async) {
    ClearSelection();
    if (GCContainsCurrentQuestion(cell))
      OpenQuestionCaret();
    else
      ScrollToCaret();
  }
}

WorksheetLayout::ScrollAnchor Worksheet::GetScrollAnchor() const {
  if (GetHCaretCursor().IsActive())
    return {GetHCaretCursor().Position(), true};
  if (GetActiveCell())
    return {GetActiveCell()->GetGroup(), false};
  return {};
}

void Worksheet::KeepCursorStillOnScreen() {
  if (m_layout.ScrollCompensationArmed())
    return;
  if (ScrollAnchorVisible()) {
    m_layout.ArmScrollCompensation();
    return;
  }
  // The user is reading something else than the cursor's surroundings, for
  // example output further up while a long file is evaluated: keep that still.
  if (FollowEvaluation())
    return;
  int view_x, view_y;
  GetViewStart(&view_x, &view_y);
  m_layout.ArmScrollCompensation(WorksheetLayout::FirstGroupReachingBelow(
    GetTree(), view_y * m_layout.GetScrollUnit()));
}

bool Worksheet::ScrollAnchorVisible() {
  const WorksheetLayout::ScrollAnchor anchor = GetScrollAnchor();
  if (!anchor.cell || anchor.cell->GetCurrentPoint().y < 0)
    return false;
  int y;
  if (!anchor.atBottom && GetActiveCell())
    // Inside a cell only the line the caret is on has to be visible: a tall
    // cell's top may well be scrolled away while the user types at its bottom.
    y = GetActiveCell()->PositionToPoint().y;
  else
    y = WorksheetLayout::AnchorY(anchor);
  if (y < 0)
    return false;

  int view_x, view_y;
  GetViewStart(&view_x, &view_y);
  view_y *= m_layout.GetScrollUnit();
  int width, height;
  GetClientSize(&width, &height);
  return (y >= view_y) && (y <= view_y + height);
}

void Worksheet::SetPageView(bool pageView) {
  if (m_configuration->PageView() == pageView)
    return;
  m_configuration->PageView(pageView);
  PageSettingsChanged();
}

void Worksheet::PageSettingsChanged() {
  // The width the layout has to work with
  UpdateConfigurationClientSize();
  if (!GetTree())
    return;
  // Matrices, images and line breaks depend on the page.
  GetTree()->ResetSizeList();
  RequestRecalculation();
  RequestRedraw();
  if (GetActiveCell())
    ScheduleScrollToCell(GetActiveCell());
}

void Worksheet::SetZoomFactor(double newzoom) {
  // Restrict zoom factors to tenths: If we allow arbitrary floats we sometimes
  // recalculate on requests to change the zoom factor by amounts that are too small to
  // make any effect.
  newzoom = round(newzoom * 10) / 10.0;

  if (newzoom < m_configuration->GetMinZoomFactor())
    newzoom = m_configuration->GetMinZoomFactor();
  if (newzoom > m_configuration->GetMaxZoomFactor())
    newzoom = m_configuration->GetMaxZoomFactor();

  // If the zoom factor hasn't changed return. We don't test for equality with
  // zero since in this case that might probably work. But testing floats for
  // equality is a bad habit.
  if (fabs(m_configuration->GetZoomFactor() - newzoom) < .00005)
    return;

  m_configuration->SetZoomFactor(newzoom);
  // In the page view a page's width on screen grows with the zoom.
  UpdateConfigurationClientSize();
  // Determine if we have a sane thing we can scroll to.
  Cell *cellToScrollTo = nullptr;
  if (CaretVisibleIs())
    cellToScrollTo = GetHCaret();
  if (!cellToScrollTo)
    cellToScrollTo = GetActiveCell();
  if (!cellToScrollTo)
    cellToScrollTo = GetWorkingGroup(true);
  if (!cellToScrollTo) {
    wxPoint topleft;
    CalcUnscrolledPosition(0, 0, &topleft.x, &topleft.y);
    cellToScrollTo = GetTree();
    while (cellToScrollTo != nullptr) {
      wxRect rect = cellToScrollTo->GetRect();
      if (rect.GetBottom() > topleft.y)
        break;
      cellToScrollTo = cellToScrollTo->GetNext();
    }
  }
  if(GetTree())
    {
      GetTree()->FontsChangedList();
      GetTree()->ResetSizeList();
      GetTree()->ClearCacheList();
      RequestRecalculation();
      RequestRedraw();
      ScheduleScrollToCell(cellToScrollTo);
    }
}

// RecalculateIfNeeded() and RequestRecalculation() moved to WorksheetLayout
// (WorksheetLayout.cpp); Worksheet.h keeps inline forwarders.

/***
 * Resize the control
 */
void Worksheet::OnSize(wxSizeEvent &event) {
  event.Skip();
  // Inform all cells how wide our display is now
  UpdateConfigurationClientSize();

  // Determine if we have a sane thing we can scroll to.
  Cell *CellToScrollTo = {};
  if (CaretVisibleIs()) {
    CellToScrollTo = GetHCaretCursor().Position();
    if (!CellToScrollTo)
      CellToScrollTo = GetActiveCell();
  }
  if (!CellToScrollTo)
    CellToScrollTo = GetWorkingGroup(true);

  if (!CellToScrollTo) {
    wxPoint topleft;
    CalcUnscrolledPosition(0, 0, &topleft.x, &topleft.y);
    CellToScrollTo = GetTree();
    for (; CellToScrollTo; CellToScrollTo = CellToScrollTo->GetNext()) {
      wxRect rect = CellToScrollTo->GetRect();
      if (rect.GetBottom() > topleft.y)
        break;
    }
  }
  RequestRecalculation();

  m_layout.RequestAdjustSize();
  RequestRedraw();
  if (CellToScrollTo)
    ScheduleScrollToCell(CellToScrollTo, false);
}

/***
 * Clear document
 * Basically set everything to the state as if Worksheet
 * was just created, so there is a blank document.
 * Called when opening a new file into existing Worksheet.
 */
void Worksheet::ClearDocument() {
  CloseAutoCompletePopup();
  ClearSelection();
  SetActiveCell(nullptr);
  m_clickType = CLICK_TYPE_NONE;
  m_clickInGC = nullptr;
  GetHCaretCursor().Deactivate();
  SetHCaret(nullptr); // horizontal caret at the top of document
  GetHCaretCursor().SetSelectionAnchors(nullptr, nullptr);
  m_layout.CancelPendingRecalculation();
  GetEvaluationQueue().Clear();
  TreeUndo_ClearBuffers();
  // A new document is printed on the default paper until it says otherwise.
  m_configuration->DocumentPageSettings(std::nullopt);

  m_blinkDisplayCaret = true;
  SetSaved(false);
  UpdateTableOfContents();
  DestroyTree();

  Scroll(0, 0);
}

/***
 * Reset all input prompts to "-->  "
 * Called when Restart Maxima is called from Maxima menu
 */
void Worksheet::ResetInputPrompts() {
  if (GetTree())
    GetTree()->ResetInputLabelList(); // recursively reset prompts
}

//
// support for numbered sections with hiding
//
void Worksheet::NumberSections() const { m_document.NumberSections(); }

bool Worksheet::IsLesserGCType(int type, int comparedTo) {
  switch (type) {
  case GC_TYPE_CODE:
  case GC_TYPE_TEXT:
  case GC_TYPE_IMAGE:
  case GC_TYPE_ATTACHMENT:
    if ((comparedTo == GC_TYPE_TITLE) || (comparedTo == GC_TYPE_SECTION) ||
        (comparedTo == GC_TYPE_SUBSECTION) ||
        (comparedTo == GC_TYPE_SUBSUBSECTION) ||
        (comparedTo == GC_TYPE_HEADING5) || (comparedTo == GC_TYPE_HEADING6))
      return true;
    else
      return false;
  case GC_TYPE_HEADING6:
    if ((comparedTo == GC_TYPE_TITLE) || (comparedTo == GC_TYPE_SECTION) ||
        (comparedTo == GC_TYPE_SUBSECTION) ||
        (comparedTo == GC_TYPE_HEADING5) ||
        (comparedTo == GC_TYPE_SUBSUBSECTION))
      return true;
    else
      return false;
  case GC_TYPE_HEADING5:
    if ((comparedTo == GC_TYPE_TITLE) || (comparedTo == GC_TYPE_SECTION) ||
        (comparedTo == GC_TYPE_SUBSECTION) ||
        (comparedTo == GC_TYPE_SUBSUBSECTION))
      return true;
    else
      return false;
  case GC_TYPE_SUBSUBSECTION:
    if ((comparedTo == GC_TYPE_TITLE) || (comparedTo == GC_TYPE_SECTION) ||
        (comparedTo == GC_TYPE_SUBSECTION))
      return true;
    else
      return false;
  case GC_TYPE_SUBSECTION:
    if ((comparedTo == GC_TYPE_TITLE) || (comparedTo == GC_TYPE_SECTION))
      return true;
    else
      return false;
  case GC_TYPE_SECTION:
    if (comparedTo == GC_TYPE_TITLE)
      return true;
    else
      return false;
  case GC_TYPE_TITLE:
  default:
    return false;
  }
}

/**
 * Call when a fold action was detected, to update the state in response
 * to a fold occurring.
 */
void Worksheet::FoldOccurred() {
  OutputChanged();
}

/***
 * Right mouse - popup-menu
 */
void Worksheet::OnMouseRightDown(wxMouseEvent &event) {
  event.Skip();
  BTextCtrl::ForgetLastActive();
  m_updateControls = true;
  RecalculateIfNeeded();
  RedrawIfRequested();
  ClearNotification();
  GetViewCellPointers().ResetSearchStart();

  wxMenu popupMenu;
  int downx, downy;

  // find out if clicked into existing selection, if not, reselect with leftdown
  //
  bool clickInSelection = false;
  CalcUnscrolledPosition(event.GetX(), event.GetY(), &downx, &downy);
  if (GetDocumentCellPointers().GetSelectionStart()) {
    // SELECTION OF GROUPCELLS
    if (GetDocumentCellPointers().GetSelectionStart()->GetType() ==
        MC_TYPE_GROUP) { // a selection of groups
      if (downx <= m_configuration->GetCellBracketWidth() + 3) {
        wxRect rectStart = GetDocumentCellPointers().GetSelectionStart()->GetRect();
        wxRect rectEnd = GetDocumentCellPointers().GetSelectionEnd()->GetRect();
        if (((downy >= rectStart.GetTop()) && (downy <= rectEnd.GetBottom())) ||
            ((downy >= rectEnd.GetTop()) && (downy <= rectStart.GetBottom())))
          clickInSelection = true;
      }
    }
    // SELECTION OF OUTPUT
    else {
      const Cell *const end = GetDocumentCellPointers().GetSelectionEnd();
      const Cell *const last = end ? end->GetLastDrawnPart() : nullptr;
      for (const Cell &cell : OnDrawListFrom(GetDocumentCellPointers().GetSelectionStart().get())) {
        auto rect = cell.GetRect();
        if (rect.Contains(downx, downy))
          clickInSelection = true;

        if (&cell == last)
          break;
      }
    }
  }
  // SELECTION IN EDITORCELL
  else if (GetActiveCell()) {
    if (GetActiveCell()->IsPointInSelection(wxPoint(downx, downy)))
      clickInSelection = true;
  }

  // emulate a left click to set the cursor
  if (!clickInSelection) {
    wxMouseEvent dummy = event;
    dummy.SetShiftDown(false);
    OnMouseLeftDown(dummy);
    m_leftDown = false;
    m_clickType = CLICK_TYPE_NONE;
    if (HasCapture())
      ReleaseMouse();
  }

  PopulateWorksheetContextMenu(*this, popupMenu, downx, downy,
                               clickInSelection);
  // Shows the shortcuts the user gave these entries (GH #490)
  wxm::ApplyMenuShortcuts(&popupMenu, m_configuration->MenuShortcuts());

  // create menu if we have any items
  if (popupMenu.GetMenuItemCount() > 0) {
    m_inPopupMenu = true;
    // Popping up the menu causes us to loose the mouse capture
    // which causes an assert if we captured the mouse and didn't
    // request to un-capture it.
    if(HasCapture())
      ReleaseMouse();
    // A link's tooltip would otherwise sit on top of the menu's first entries.
    UnsetToolTip();
    PopupMenu(&popupMenu);
    m_inPopupMenu = false;
  }
}

void Worksheet::OnContextMenuKey(wxContextMenuEvent &event) {
  // A right click opens its menu in OnMouseRightDown(); only the keyboard's
  // context-menu key and Shift+F10 arrive here without a position.
  const auto &start = GetDocumentCellPointers().GetSelectionStart();
  if ((event.GetPosition() != wxDefaultPosition) || GetActiveCell() || !start) {
    event.Skip();
    return;
  }
  RecalculateIfNeeded();
  const wxRect rect = start->GetRect();
  wxPoint where(rect.x + rect.width / 2, rect.y + rect.height / 2);
  // Whole cells are selected by their brackets, so that's where their menu is
  if (start->GetType() == MC_TYPE_GROUP)
    where.x = m_configuration->GetCellBracketWidth() / 2;

  wxMenu popupMenu;
  PopulateWorksheetContextMenu(*this, popupMenu, where.x, where.y, true);
  wxm::ApplyMenuShortcuts(&popupMenu, m_configuration->MenuShortcuts());
  if (popupMenu.GetMenuItemCount() > 0) {
    m_inPopupMenu = true;
    if (HasCapture())
      ReleaseMouse();
    PopupMenu(&popupMenu, CalcScrolledPosition(where));
    m_inPopupMenu = false;
  }
}

/***
 * We have a mouse click to the left of a GroupCel.
 */
void Worksheet::OnMouseLeftInGcLeft(wxMouseEvent &event,
                                    GroupCell *clickedInGC) {
  if ((clickedInGC->HideRect())
      .Contains(m_down)) // did we hit the hide rectancle
    {
      if (clickedInGC->IsFoldable()) {
        if (event.ShiftDown())
          ToggleFoldAll(clickedInGC);
        else
          ToggleFold(clickedInGC);
        RequestRecalculation(clickedInGC);
      } else {
        clickedInGC->SwitchHide();
        clickedInGC->ResetSize();
        RequestRecalculation(clickedInGC);
        m_clickType = CLICK_TYPE_NONE; // ignore drag-select
      }
    } else {
    m_clickType = CLICK_TYPE_GROUP_SELECTION;
    SetSelection(clickedInGC);
  }
}

/***
 * We have a mouse click in the GroupCell.
 */
void Worksheet::OnMouseLeftInGcCell(wxMouseEvent &event,
                                    GroupCell *clickedInGC) {
  // Ctrl+click (Cmd+click on macOS) follows a link in a text cell or in the
  // output. A plain click has to keep placing the caret, since text cells are
  // always editable, and selecting output, so it can be copied. The link
  // opens instead of the cell becoming active, so nothing is dragged or
  // selected by the button being held afterwards.
  if (event.CmdDown()) {
    const wxString link = clickedInGC->GetLinkAt(m_down);
    if (!link.empty()) {
      m_clickType = CLICK_TYPE_NONE;
      // Let the mouse go before a browser window can take the focus.
      CallAfter([link] { OpenLink(link); });
      return;
    }
  }

  if (GCContainsCurrentQuestion(clickedInGC)) {
    // The user clicked at the cell maxima has asked a question in.
    FollowEvaluation(true);
    OpenQuestionCaret();
    return;
  }

  // The user clicked at an ordinary cell
  if ((clickedInGC->GetPrompt()) &&
      (clickedInGC->GetPrompt()->GetRect()).Contains(m_down)) {
    GetDocumentCellPointers().SetSelectionEnd(clickedInGC->GetPrompt());
    GetDocumentCellPointers().SetSelectionStart(GetDocumentCellPointers().GetSelectionEnd());
    m_clickType = CLICK_TYPE_INPUT_LABEL_SELECTION;
  }

  // Let's see if the user clicked at the cell's input label

  // Let's see if the user clicked at the cell's input
  EditorCell *editor = clickedInGC->GetEditable();
  if (editor) {
    wxRect rect = editor->GetRect();
    if ((m_down.y >= rect.GetTop() && m_down.y <= rect.GetBottom()) &&
        (m_configuration->ShowCodeCells() ||
         editor->GetType() != MC_TYPE_INPUT || !clickedInGC->GetOutput())) {
      editor->MouseSelectionStartedHere();
      SetActiveCell(editor);
      editor->SelectPointText(m_down);
      m_blinkDisplayCaret = true;
      m_clickType = CLICK_TYPE_INPUT_SELECTION;
      if (editor->GetWidth() == -1)
        RequestRecalculation(clickedInGC);
      ScrollToCaret();
      // Here we tend to get unacceptably long delays before the display is
      // refreshed by the idle loop => Trigger the refresh manually.
      ForceRedraw();
      return;
    }
  }

  // what if we tried to select something in output, select it (or if editor,
  // activate it)
  if ((clickedInGC->GetOutputRect()).Contains(m_down)) {
    wxRect rect2(m_down.x, m_down.y, 1, 1);
    wxPoint mmm(m_down.x + 1, m_down.y + 1);
    auto const [first, last] = clickedInGC->GetCellsInOutputRect(rect2, m_down, mmm);
    GetDocumentCellPointers().SetSelectionStart(first);
    GetDocumentCellPointers().SetSelectionEnd(last);
    if (GetDocumentCellPointers().GetSelectionStart()) {
      m_clickType = CLICK_TYPE_OUTPUT_SELECTION;
      m_clickInGC = clickedInGC;
    }
  }
}

void Worksheet::OnMouseLeftInGc(wxMouseEvent &event, GroupCell *clickedInGC) {
  // The click has changed the cell which means the user works here and
  // doesn't want the evaluation mechanism to automatically follow the
  // evaluation any more.
  ScrolledAwayFromEvaluation(true);

  if (m_down.x <= m_configuration->GetIndent())
    OnMouseLeftInGcLeft(event, clickedInGC);
  else
    OnMouseLeftInGcCell(event, clickedInGC);
}

/***
 * Left mouse button down - selection handling
 *
 * Sets m_clickType and m_clickInGC according to what we clicked,
 * and selects appropriately.
 * m_clickType is used in ClickNDrag when click-draging to determine what kind
 * of selection behaviour we want.
 *
 * - check in which GroupCell it falls
 * - if it falls between groupCells activate caret and
 * CLICK_TYPE_GROUP_SELECTION
 * - if it falls within a groupcell investigate where did it fall (input or
 * output)
 */
void Worksheet::OnMouseLeftDown(wxMouseEvent &event) {
  event.Skip();
  BTextCtrl::ForgetLastActive();
  m_updateControls = true;
  RecalculateIfNeeded();
  RedrawIfRequested();
  CloseAutoCompletePopup();
  m_leftDownPosition = wxPoint(event.GetX(), event.GetY());
  ClearNotification();

  // During drag-and-drop We want to track the mouse position.
  if (event.LeftDown()) {
    if (!HasCapture())
      CaptureMouse();
    m_leftDown = true;
  }

  GetViewCellPointers().ResetSearchStart();

  CalcUnscrolledPosition(event.GetX(), event.GetY(), &m_down.x, &m_down.y);

  if (!GetTree())
    return;

  // Handle a shift-click when GroupCells were selected.
  if (GetHCaretCursor().SelectionStart() && event.ShiftDown()) {
    // We were selecting group cells when the shift-click happened.
    m_clickType = CLICK_TYPE_GROUP_SELECTION;
    // Set a fake starting point for the selection that is inside the cell the
    // selection started in.
    m_down = wxPoint(GetHCaretCursor().SelectionStart()->GetRect().GetLeft(),
                     GetHCaretCursor().SelectionStart()->GetRect().GetTop());
    // Handle the mouse pointer position
    OnMouseMotion(event);
    return;
  }

  // Handle a shift-click when the text editor is active.
  if (GetActiveCell() && event.ShiftDown()) {
    // We were within an input cell when the selection has started.
    m_clickType = CLICK_TYPE_INPUT_SELECTION;

    // The mouse selection was started in the currently active EditorCell
    GetActiveCell()->MouseSelectionStartedHere();

    // Set a fake starting point for the selection that is inside the cell the
    // selection started in.
    int startingChar = GetActiveCell()->GetCaretPosition();
    if (GetActiveCell()->SelectionActive())
      startingChar = GetActiveCell()->GetSelectionStart();
    m_down = wxPoint(GetActiveCell()->PositionToPoint(startingChar));
    GetActiveCell()->SelectNone();
    // Handle the mouse pointer position
    OnMouseMotion(event);

    // Did we shift-click in the currently active cell?

    return;
  }

  // Handle a shift-click when the hCaret is active
  if (GetHCaretCursor().Position() && event.ShiftDown()) {
    // We were selecting group cells when the shift-click happened.
    m_clickType = CLICK_TYPE_GROUP_SELECTION;
    // Set a fake starting point for the selection that is inside the cell the
    // selection started in.
    m_down = wxPoint(GetHCaretCursor().Position()->GetRect().GetLeft(),
                     GetHCaretCursor().Position()->GetRect().GetBottom() + 1);
    // Handle the mouse pointer position
    OnMouseMotion(event);
    return;
  }

  // default when clicking
  m_clickType = CLICK_TYPE_NONE;
  ClearSelection();
  GetHCaretCursor().SetSelectionAnchors(nullptr, nullptr);
  GetHCaretCursor().SetPosition(nullptr);
  GetHCaretCursor().Deactivate();
  SetActiveCell(nullptr);

  wxRect rect;
  GroupCell *previous = nullptr;
  const GroupCell *clickedBeforeGC = nullptr;
  GroupCell *clickedInGC = nullptr;
  for (GroupCell &cell : OnList(GetTree())) { // go through all groupcells
    rect = cell.GetRect();
    if (m_down.y < rect.GetTop()) {
      clickedBeforeGC = &cell;
      break;
    } else if (m_down.y <= rect.GetBottom()) {
      clickedInGC = &cell;
      break;
    }
    previous = &cell;
  }

  if (clickedBeforeGC) { // we clicked between groupcells, set hCaret
    SetHCaret(previous);
    m_clickType = CLICK_TYPE_GROUP_SELECTION;

    // The click will has changed the position that is in focus so we assume
    // the user wants to work here and doesn't want the evaluation mechanism
    // to automatically follow the evaluation any more.
    ScrolledAwayFromEvaluation(true);
  } else if (clickedInGC) {
    ScrolledAwayFromEvaluation(true);
    OnMouseLeftInGc(event, clickedInGC);
  }

  else { // we clicked below last groupcell (both clickedInGC and
    // clickedBeforeGC == nullptr)
    // set hCaret (or activate last cell?)
    SetHCaret(GetLastCellInWorksheet());
    m_clickType = CLICK_TYPE_GROUP_SELECTION;
    ScrolledAwayFromEvaluation(true);
  }
  RequestRedraw(clickedInGC);
  // Re-calculate the table of contents
  UpdateTableOfContents();
}

GroupCell *Worksheet::FirstVisibleGC() {
  wxPoint point;
  CalcUnscrolledPosition(0, 0, &point.x, &point.y);

  for (auto &cell : OnList(GetTree())) { // go through all groupcells
    wxRect rect = cell.GetRect();

    if (point.y < rect.GetBottom())
      return &cell;
  }
  return {};
}

void Worksheet::OnMouseLeftUp(wxMouseEvent &event) {
  event.Skip();
  GetViewCellPointers().ResetSearchStart();
  // No more track the mouse when it is outside the worksheet
  if (HasCapture())
    ReleaseMouse();

  AnimationCell * const animCell = GetSelectedAnimation();
  if (animCell != nullptr)
    animCell->ToggleAnimationRunning();

  m_leftDown = false;
  m_mouseDrag = false;
  m_clickInGC =
    nullptr; // pointer to nullptr to prevent crashes if the cell is deleted
  m_clickType = CLICK_TYPE_NONE;
  CheckUnixCopy();
  SetFocus();
  GetViewCellPointers().ResetMouseSelectionStart();
}

void Worksheet::OnMouseWheel(wxMouseEvent &event) {
  // Zoom and animation frames change in whole steps, but a touchpad or a
  // high-resolution wheel (wxGTK on Wayland, for one) sends a stream of events
  // worth a fraction of a notch each: count only complete notches.
  if (event.GetModifiers() & wxMOD_CONTROL) {
    const int steps = m_zoomWheelSteps.Add(event.GetWheelRotation(),
                                           event.GetWheelDelta());
    for (int i = 0; i < std::abs(steps); ++i) {
      wxCommandEvent *zoomEvent = new wxCommandEvent;
      zoomEvent->SetEventType(wxEVT_MENU);
      zoomEvent->SetId((steps > 0) ? wxID_ZOOM_IN : wxID_ZOOM_OUT);
      wxGetTopLevelParent(this)->GetEventHandler()->QueueEvent(zoomEvent);
    }
    return;
  }
  if(CanAnimate())
    {
      auto *animation = GetDocumentCellPointers().GetSelectionStart().CastAs<AnimationCell *>();
      // A partial notch collected over another animation doesn't count here.
      // The pointer is only compared, never dereferenced.
      if (animation != m_wheelAnimation) {
        m_animationWheelSteps.Reset();
        m_wheelAnimation = animation;
      }
      const int steps = m_animationWheelSteps.Add(event.GetWheelRotation(),
                                                  event.GetWheelDelta());
      if (steps == 0)
        return;
      animation->AnimationRunning(false);
      const int lastIndex = animation->Length() - 1;
      const int displayedIndex = animation->GetDisplayedIndex();
      const int newIndex = std::clamp(displayedIndex + steps, 0,
                                      std::max(lastIndex, 0));
      if (newIndex != displayedIndex)
        animation->SetDisplayedIndex(newIndex);
      wxRect rect = animation->GetRect();
      RequestRedraw(rect);
    }
  else if (!ScrollSelectedMatrix(event))
    {
      event.Skip();
      // The wheel scrolls the document, but (unlike the scrollbar) does not emit
      // a wxEVT_SCROLLWIN_*/wxEVT_SCROLL_CHANGED event, so without this the
      // "follow evaluation" button would only light up minutes later, when some
      // unrelated scroll event finally fired. Run the same check the scrollbar
      // handlers do so scrolling the running evaluation out of view enables the
      // button right away.
      CallAfter(&Worksheet::CheckIfActiveCellScrolledOut);
    }
}

namespace {
//! Is cell somewhere in the list starting at head, or inside one of its cells?
bool ListContains(const Cell *head, const Cell *cell) {
  for (const Cell &listCell : OnList(head)) {
    if (&listCell == cell)
      return true;
    for (const Cell &inner : OnInner(&listCell))
      if (ListContains(&inner, cell))
        return true;
  }
  return false;
}

/*! The outermost scrolling matrix in the list starting at head that contains
  both start and end, or nullptr. Only an outermost matrix ever scrolls, so
  the search doesn't descend into a matrix that doesn't.
*/
MatrCell *ScrollingMatrixContaining(Cell *head, const Cell *start,
                                    const Cell *end) {
  for (Cell &listCell : OnList(head)) {
    auto *matrix = dynamic_cast<MatrCell *>(&listCell);
    if (matrix && (matrix->HasHorizontalScrollbar() ||
                   matrix->HasVerticalScrollbar())) {
      bool hasStart = false;
      bool hasEnd = false;
      for (const Cell &inner : OnInner(matrix)) {
        hasStart = hasStart || ListContains(&inner, start);
        hasEnd = hasEnd || ListContains(&inner, end);
      }
      if (hasStart && hasEnd)
        return matrix;
      continue;
    }
    if (matrix)
      continue;
    for (Cell &inner : OnInner(&listCell))
      if (auto *found = ScrollingMatrixContaining(&inner, start, end))
        return found;
  }
  return nullptr;
}
} // namespace

MatrCell *Worksheet::GetSelectedScrollingMatrix() const {
  Cell *start = GetDocumentCellPointers().GetSelectionStart();
  Cell *end = GetDocumentCellPointers().GetSelectionEnd();
  if (!start || !end || (start->GetType() == MC_TYPE_GROUP))
    return nullptr;
  // The matrix itself is selected, or a block of its entries is: then the
  // selection's start and end are the matrix.
  if (start == end)
    if (auto *matrix = dynamic_cast<MatrCell *>(start))
      return (matrix->HasHorizontalScrollbar() || matrix->HasVerticalScrollbar())
        ? matrix : nullptr;
  // Something inside an entry is selected. Cells don't know their parents,
  // so look for the matrix from the output's top.
  GroupCell *group = start->GetGroup();
  if (!group || (end->GetGroup() != group))
    return nullptr;
  // GetLabel(), not GetOutput(): output without a label keeps its first
  // cell in the label slot, which GetOutput() skips.
  return ScrollingMatrixContaining(group->GetLabel(), start, end);
}

bool Worksheet::ScrollSelectedMatrix(const wxMouseEvent &event) {
  MatrCell *matrix = GetSelectedScrollingMatrix();
  if (!matrix)
    return false;
  const int wheelDelta = event.GetWheelDelta();
  if (wheelDelta == 0)
    return true;

  // wx counts a vertical wheel turned up (towards the start) as positive,
  // but a horizontal one turned right (towards the end).
  bool sideways = (event.GetWheelAxis() == wxMOUSE_WHEEL_HORIZONTAL);
  int towardsEnd = -event.GetWheelRotation();
  if (sideways)
    towardsEnd = -towardsEnd;
  // Shift+wheel scrolls sideways, as it does almost everywhere else, and so
  // does any wheel the matrix can't follow the other way.
  if (!sideways && (event.ShiftDown() || !matrix->HasVerticalScrollbar()))
    sideways = true;
  else if (sideways && !matrix->HasHorizontalScrollbar())
    sideways = false;

  const wxSize viewport = matrix->ViewportSize();
  int pixels;
  if (event.IsPageScroll())
    pixels = towardsEnd * (sideways ? viewport.x : viewport.y) / wheelDelta;
  else {
    // A touchpad sends many steps much smaller than the wheel delta. What
    // each one would lose to rounding is kept for the next, so they add up
    // to what one notch of a wheel does.
    int &remainder = sideways ? m_matrixWheelRemainder.x : m_matrixWheelRemainder.y;
    remainder += towardsEnd * event.GetLinesPerAction() *
      std::max(m_layout.GetScrollUnit(), 1);
    pixels = remainder / wheelDelta;
    remainder -= pixels * wheelDelta;
  }

  wxPoint position = matrix->ScrollPosition();
  if (sideways)
    position.x += pixels;
  else
    position.y += pixels;
  if (matrix->ScrollTo(position)) {
    // Repainting the matrix makes it report in to its MatrixScrollbars,
    // which then move the scrollbars' thumbs along.
    RequestRedraw(matrix->GetRect());
  }
  return true;
}

bool Worksheet::OpenLink(const wxString &url) {
  if (!wxm::IsLaunchableUrl(url)) {
    wxLogMessage(_("Not opening \"%s\": only http, https and mailto links are opened."),
                 url);
    return false;
  }
  return wxLaunchDefaultBrowser(url);
}

wxString Worksheet::LinkToolTip(const wxString &link) {
#ifdef __WXOSX__
  return wxString::Format(_("%s\nCmd+click to open the link"), link);
#else
  return wxString::Format(_("%s\nCtrl+click to open the link"), link);
#endif
}

void Worksheet::UpdateLinkCursor(bool overLink) {
  const bool showHand = overLink && m_pointerCmdDown;
  if (showHand != m_linkCursorShown) {
    SetCursor(showHand ? wxCursor(wxCURSOR_HAND) : wxNullCursor);
    m_linkCursorShown = showHand;
  }
}

wxString Worksheet::GetLinkAt(wxPoint point) {
  for (GroupCell &group : OnList(GetTree())) {
    if (group.GetRect().GetTop() > point.y)
      break;
    const wxString link = group.GetLinkAt(point);
    if (!link.empty())
      return link;
  }
  return {};
}

wxString Worksheet::LinkUnderPointer() {
  GroupCell *group = GetViewCellPointers().GetGroupCellUnderPointer();
  if (!group)
    return {};
  return group->GetLinkAt(wxPoint(m_pointer_x, m_pointer_y));
}

void Worksheet::OnMouseMotion(wxMouseEvent &event) {
  event.Skip();
  CalcUnscrolledPosition(event.GetX(), event.GetY(), &m_pointer_x,
                         &m_pointer_y);
  m_mouseMotionWas = true;
  m_pointerCmdDown = event.CmdDown();
  m_updateControls = true;
  if (!GetTree() || !m_leftDown)
    return;

  m_mouseDrag = true;
  m_up.x = m_pointer_x;
  m_up.y = m_pointer_y;
  if (m_mouseOutside) {
    m_mousePoint.x = event.GetX();
    m_mousePoint.y = event.GetY();
  }
  ClickNDrag(m_down, m_up);
}

void Worksheet::SelectGroupCells(wxPoint down, wxPoint up) {
  // Calculate the rectangle that has been selected
  int ytop = std::min(down.y, up.y);
  int ybottom = std::max(down.y, up.y);
  GetDocumentCellPointers().SetSelectionStart(nullptr);
  GetDocumentCellPointers().SetSelectionEnd(nullptr);

  wxRect rect;

  // find out the group cell the selection begins in
  GroupCell *startSearch = GetTree();
  for (auto &cell : OnList(startSearch)) {
    if (ytop <= cell.GetRect().GetBottom()) {
      GetDocumentCellPointers().SetSelectionStart(&cell);
      break;
    }
  }

  // find out the group cell the selection ends in
  GroupCell *endSearch = GetDocumentCellPointers().GetSelectionStart().CastAs<GroupCell *>();
  if (!endSearch) endSearch = GetTree();
  for (auto &cell : OnList(endSearch)) {
    rect = cell.GetRect();
    if (ybottom < rect.GetTop()) {
      GetDocumentCellPointers().SetSelectionEnd(cell.GetPrevious());
      break;
    }
  }
  if (GetDocumentCellPointers().GetSelectionStart() && !GetDocumentCellPointers().GetSelectionEnd())
    GetDocumentCellPointers().SetSelectionEnd(GetLastCellInWorksheet());

  if (GetDocumentCellPointers().GetSelectionStart()) {
    if (GetDocumentCellPointers().GetSelectionEnd()->GetNext() ==
        GetDocumentCellPointers().GetSelectionStart()) {
      SetHCaret(GetDocumentCellPointers().GetSelectionEnd().CastAs<GroupCell *>());
    } else {
      GetHCaretCursor().Deactivate();
      GetHCaretCursor().SetPosition(nullptr);
    }
  } else {
    GetHCaretCursor().Activate();
    GetHCaretCursor().SetPosition(GetLastCellInWorksheet());
  }

  if (down.y > up.y) {
    GetHCaretCursor().SetSelectionStart(GetDocumentCellPointers().GetSelectionStart().CastAs<GroupCell *>());
    GetHCaretCursor().SetSelectionEnd(GetDocumentCellPointers().GetSelectionEnd().CastAs<GroupCell *>());
  } else {
    GetHCaretCursor().SetSelectionStart(GetDocumentCellPointers().GetSelectionEnd().CastAs<GroupCell *>());
    GetHCaretCursor().SetSelectionEnd(GetDocumentCellPointers().GetSelectionStart().CastAs<GroupCell *>());
  }
  SetSelection(GetDocumentCellPointers().GetSelectionStart(), GetDocumentCellPointers().GetSelectionEnd());
}

GroupCell *Worksheet::GetLastCellInWorksheet() const
{
  return m_document.GetLastCell();
}

void Worksheet::ClickNDrag(wxPoint down, wxPoint up) {
  const Cell *selectionStartOld = GetDocumentCellPointers().GetSelectionStart(),
    *selectionEndOld = GetDocumentCellPointers().GetSelectionEnd();
  // Selected characters can change while the cells they are in stay the same
  auto selectedTextOld = GetDocumentCellPointers().GetSelectedText();
  wxRect rect;

  switch (m_clickType) {
  case CLICK_TYPE_NONE:
    return;

  case CLICK_TYPE_INPUT_SELECTION:
    if (!GetViewCellPointers().MouseSelectionStart())
      return;

    {
      rect = GetViewCellPointers().MouseSelectionStart()->GetRect();

      // Let's see if we are still inside the cell we started selecting in.
      if (!rect.Inflate(m_configuration->GetGroupSkip(),
                        m_configuration->GetGroupSkip()).Contains(up)) {
        // If we have just started selecting GroupCells we have to unselect
        // the already-selected text in the cell we have started selecting in.
        if (GetActiveCell()) {
          GetActiveCell()->SelectNone();
          SetActiveCell(nullptr);
        }

        // we have left the cell we started to select in =>
        // select all group cells between start and end of the selection.
        SelectGroupCells(up, down);
      } else {
        // Clean up in case that we have re-entered the cell we started
        // selecting in.
        GetHCaretCursor().Deactivate();
        ClearSelection();
        SetActiveCell(GetViewCellPointers().MouseSelectionStart());
        // We are still inside the cell => select inside the current cell.
        GetActiveCell()->SelectRectText(down, up);
        m_blinkDisplayCaret = true;
        RequestRedraw();

        // Remove the marker that we need to refresh
        selectionStartOld = GetDocumentCellPointers().GetSelectionStart();
        selectionEndOld = GetDocumentCellPointers().GetSelectionEnd();
      }
      break;
    }
  case CLICK_TYPE_GROUP_SELECTION:
    SelectGroupCells(up, down);
    break;

  case CLICK_TYPE_OUTPUT_SELECTION:
      SelectOutputRect(m_clickInGC, down, up);
      break;

    default:
      break;
    } // end switch

  // Refresh only if the selection has changed
  if ((selectionStartOld != GetDocumentCellPointers().GetSelectionStart()) ||
      (selectionEndOld != GetDocumentCellPointers().GetSelectionEnd()) ||
      (selectedTextOld != GetDocumentCellPointers().GetSelectedText()))
    RequestRedraw();
}

void Worksheet::SelectOutputRect(GroupCell *group, wxPoint down, wxPoint up) {
  GetDocumentCellPointers().ClearSelectionString();
  ClearSelection();
  if (!group)
    return;

  // A drag inside text Maxima printed selects characters (GH #825). Decided
  // afresh on every move, so leaving the text and coming back works.
  if (auto range = wxm::OutputTextRange(group->GetLabel(), down, up)) {
    GetDocumentCellPointers().SetSelectedText(*range);
    UpdateOutputSelectionString();
    return;
  }

  wxRect rect;
  rect.x = std::min(down.x, up.x);
  rect.y = std::min(down.y, up.y);
  rect.width = std::max(abs(down.x - up.x), 1);
  rect.height = std::max(abs(down.y - up.y), 1);

  auto const [first, last] = group->GetCellsInOutputRect(rect, down, up);
  GetDocumentCellPointers().SetSelectionStart(first);
  GetDocumentCellPointers().SetSelectionEnd(last);

  // A rectangle that lies within one matrix but spans several of its entries
  // comes back as the whole matrix. Narrow that to the block of entries the
  // rectangle actually touches, so a sub-matrix can be copied (GH #2345).
  // The block's corners are remembered even if it is the whole matrix, so
  // Shift+arrow keys can go on from there (GH #2370). The anchor is the
  // corner the drag started at.
  if (first && (first == last))
    if (auto *matrix = dynamic_cast<MatrCell *>(first))
      if (auto block = matrix->BlockInRect(rect)) {
        const MatrixEntry downCorner{
          (down.y <= up.y) ? block->firstRow : block->lastRow,
          (down.x <= up.x) ? block->firstCol : block->lastCol};
        const MatrixEntry upCorner{
          (down.y <= up.y) ? block->lastRow : block->firstRow,
          (down.x <= up.x) ? block->lastCol : block->firstCol};
        GetDocumentCellPointers().SetSelectedMatrixBlock(
          matrix, downCorner, upCorner, matrix->IsWholeMatrix(*block));
      }

  UpdateOutputSelectionString();
}

void Worksheet::UpdateOutputSelectionString() {
  wxString selectionString;
  if (auto range = GetDocumentCellPointers().GetSelectedText())
    selectionString = wxm::TextRangeToString(*range);
  else if (auto block = CopySelectedMatrixBlock())
    selectionString = block->ToString();
  else {
    const Cell *last = GetDocumentCellPointers().GetSelectionEnd();
    const Cell *cell = GetDocumentCellPointers().GetSelectionStart();
    while(cell)
      {
        selectionString.Append(cell->ToString());
        if(cell == last)
          break;
        cell = cell->GetNext();
      }
  }
  GetDocumentCellPointers().SetSelectionString(selectionString);
}

std::optional<std::size_t> Worksheet::SelectedOutputResult() const {
  const Cell *start = GetDocumentCellPointers().GetSelectionStart();
  const Cell *end = GetDocumentCellPointers().GetSelectionEnd();
  if (!start || !end || (start->GetType() == MC_TYPE_GROUP) || !start->GetGroup())
    return std::nullopt;
  const auto results = start->GetGroup()->GetOutputResults();
  for (std::size_t i = 0; i < results.size(); i++)
    if ((results[i].first == start) && (results[i].last == end))
      return i;
  return std::nullopt;
}

void Worksheet::SelectOutputResult(GroupCell *group, std::size_t index) {
  const auto results = group->GetOutputResults();
  if (index >= results.size())
    return;
  SelectOutputItem(OutputNavigation::Run(results[index].first,
                                         results[index].last));
}

std::optional<OutputNavigation::Item> Worksheet::SelectedOutputItem() const {
  Cell *start = GetDocumentCellPointers().GetSelectionStart();
  Cell *end = GetDocumentCellPointers().GetSelectionEnd();
  if (!start || !end || (start->GetType() == MC_TYPE_GROUP) || !start->GetGroup())
    return std::nullopt;
  if (const auto corners = GetDocumentCellPointers().GetSelectedMatrixBlockCorners())
    if ((corners->anchor.row == corners->corner.row) &&
        (corners->anchor.col == corners->corner.col))
      if (auto *matrix = dynamic_cast<MatrCell *>(start))
        return OutputNavigation::Entry(matrix, corners->anchor);
  return OutputNavigation::Run(start, end);
}

void Worksheet::SelectOutputItem(const OutputNavigation::Item &item) {
  if (!item.first)
    return;
  SetActiveCell(nullptr);
  GetHCaretCursor().Deactivate();
  GetHCaretCursor().SetSelectionAnchors(nullptr, nullptr);
  if (item.IsMatrixEntry()) {
    RequestRedraw();
    GetDocumentCellPointers().SetSelectedMatrixBlock(
      item.matrix, item.entry, item.entry,
      item.matrix->IsWholeMatrix(MatrixBlock::Spanning(item.entry, item.entry)));
    item.matrix->ScrollEntryIntoView(item.entry.row, item.entry.col);
    UpdateOutputSelectionString();
  } else {
    SetSelection(item.first, item.last);
    GetDocumentCellPointers().SetSelectionString(GetString());
  }
  ScheduleScrollToCell(item.first, false);
  RequestRedraw();
#if wxUSE_ACCESSIBILITY
  if (m_accessibilityInfo != nullptr) {
    int count = 0;
    for ([[maybe_unused]] const auto &c : OnList(GetTree()))
      count++;
    wxAccessible::NotifyEvent(wxACC_EVENT_OBJECT_FOCUS, GetTargetWindow(),
                              wxOBJID_CLIENT, count + 2);
  }
#endif
}

bool Worksheet::StepOutputResult(int keyCode) {
  if ((keyCode != WXK_UP) && (keyCode != WXK_DOWN))
    return false;
  // The user asked for the old behaviour, which never stops at the output
  if (m_configuration->ArrowKeysSkipOutput())
    return false;

  if (const auto index = SelectedOutputResult()) {
    GroupCell *group = GetDocumentCellPointers().GetSelectionStart()->GetGroup();
    const std::size_t count = group->GetOutputResults().size();
    if (keyCode == WXK_DOWN) {
      if (*index + 1 < count)
        SelectOutputResult(group, *index + 1);
      else
        SetHCaret(group);
    } else {
      if (*index > 0)
        SelectOutputResult(group, *index - 1);
      else if (EditorCell *input = group->GetEditable();
               input && (m_configuration->ShowCodeCells() ||
                         (input->GetType() != MC_TYPE_INPUT))) {
        SetSelection(nullptr);
        SelectEditable(input, false);
      } else
        SetHCaret(group->GetPrevious());
    }
    return true;
  }

  // Up from the horizontal cursor right below a cell goes into its output.
  if ((keyCode == WXK_UP) && GetHCaretCursor().IsActive() &&
      !GetDocumentCellPointers().GetSelectionStart()) {
    GroupCell *group = GetHCaretCursor().Position();
    if (!group || GCContainsCurrentQuestion(group))
      return false;
    const std::size_t count = group->GetOutputResults().size();
    if (count == 0)
      return false;
    SelectOutputResult(group, count - 1);
    return true;
  }
  return false;
}

bool Worksheet::EnterOutputFromInput() {
  if (m_configuration->ArrowKeysSkipOutput())
    return false;
  EditorCell *active = GetActiveCell();
  if (!active)
    return false;
  GroupCell *group = active->GetGroup();
  if (!group || (group->GetEditable() != active) ||
      GCContainsCurrentQuestion(group) || group->GetOutputResults().empty())
    return false;
  SelectOutputResult(group, 0);
  return true;
}

bool Worksheet::NavigateOutput(int keyCode, bool shift) {
  using namespace OutputNavigation;
  if (keyCode == WXK_NUMPAD_ENTER)
    keyCode = WXK_RETURN;
  const bool vertical = (keyCode == WXK_UP) || (keyCode == WXK_DOWN);
  const bool horizontal = (keyCode == WXK_LEFT) || (keyCode == WXK_RIGHT);
  if ((keyCode != WXK_RETURN) && (keyCode != WXK_ESCAPE) && !vertical &&
      !horizontal)
    return false;
  // Shift only means something together with Left and Right; Shift+Up/Down
  // keep selecting whole cells.
  if (shift && !horizontal)
    return false;

  const auto item = SelectedOutputItem();
  if (!item)
    return false;
  GroupCell *group = item->first->GetGroup();
  if (!group)
    return false;

  // Enter goes into the selected expression. Where there is nothing to go
  // into, it keeps its old meaning: a new cell holding the selection's text.
  if (keyCode == WXK_RETURN) {
    const auto children = Children(*item);
    if (children.empty())
      return false;
    SelectOutputItem(children.front());
    return true;
  }

  // In a matrix the arrow keys step from entry to entry, skipping any that
  // are elided. At the matrix's edge the entry stays where it is.
  if (item->IsMatrixEntry() && !shift && (vertical || horizontal)) {
    const int rowStep = (keyCode == WXK_UP) ? -1 : (keyCode == WXK_DOWN) ? 1 : 0;
    const int colStep = (keyCode == WXK_LEFT) ? -1 : (keyCode == WXK_RIGHT) ? 1 : 0;
    SelectOutputItem(Entry(item->matrix,
                           item->matrix->StepEntry(item->entry, rowStep, colStep)));
    return true;
  }

  // Where is the selection? Either it is a node of the tree, or -- after
  // Shift+Left/Right -- a run of neighbouring nodes.
  const auto location = Locate(group, *item);
  std::vector<Item> path;     // from the top-level result to the parent
  std::vector<Item> siblings; // the level the selection is part of
  std::size_t firstIndex = 0, lastIndex = 0;
  if (location.found) {
    path.assign(location.path.begin(), location.path.end() - 1);
    siblings = location.siblings;
    firstIndex = lastIndex = location.index;
  } else if (!item->IsMatrixEntry()) {
    const auto run = LocateRun(group, item->first, item->last);
    if (!run.found)
      return false;
    path = run.path;
    siblings = run.siblings;
    firstIndex = run.firstIndex;
    lastIndex = run.lastIndex;
  } else
    return false;
  const bool topLevel = path.empty();

  if (keyCode == WXK_ESCAPE) {
    if (!topLevel) {
      SelectOutputItem(path.back());
      return true;
    }
    // From a whole result back into the cell's input
    if (EditorCell *input = group->GetEditable();
        input && (m_configuration->ShowCodeCells() ||
                  (input->GetType() != MC_TYPE_INPUT))) {
      SetSelection(nullptr);
      SelectEditable(input, false);
    } else
      SetHCaret(group);
    return true;
  }

  // What Up and Down do to whole results is StepOutputResult()'s business,
  // and Left/Right on a result stay what they were.
  if (topLevel)
    return false;

  // Below the level of whole results, Up and Down keep leaving the cell,
  // as they always did for a part of a result selected with the mouse.
  if (vertical)
    return false;

  if (!shift) {
    m_outputRunAnchor = nullptr;
    std::size_t target;
    if (keyCode == WXK_LEFT)
      target = (firstIndex > 0) ? firstIndex - 1 : firstIndex;
    else
      target = (lastIndex + 1 < siblings.size()) ? lastIndex + 1 : lastIndex;
    SelectOutputItem(siblings[target]);
    return true;
  }

  // Shift+Left/Right: one end of the run stays put, the other one moves.
  std::size_t anchor = firstIndex;
  std::size_t moving = lastIndex;
  if ((firstIndex != lastIndex) && m_outputRunAnchor &&
      (siblings[lastIndex].first == m_outputRunAnchor)) {
    anchor = lastIndex;
    moving = firstIndex;
  }
  if (keyCode == WXK_LEFT) {
    if (moving > 0)
      moving--;
  } else if (moving + 1 < siblings.size())
    moving++;
  const std::size_t first = std::min(anchor, moving);
  const std::size_t last = std::max(anchor, moving);
  if (siblings[first].IsMatrixEntry() || siblings[last].IsMatrixEntry())
    return false;
  // A selection is a run of cells in one list. A fraction's numerator and
  // its denominator are neighbours at the same level, but each is a list of
  // its own, so no selection can span both: leave the selection as it is.
  bool sameList = false;
  for (const Cell *cell = siblings[first].first; cell; cell = cell->GetNext())
    if (cell == siblings[last].last) {
      sameList = true;
      break;
    }
  if (!sameList)
    return true;
  SelectOutputItem(Run(siblings[first].first, siblings[last].last));
  m_outputRunAnchor = siblings[anchor].first;
  return true;
}

bool Worksheet::StepSelectedMatrixBlock(int keyCode) {
  const auto corners = GetDocumentCellPointers().GetSelectedMatrixBlockCorners();
  if (!corners)
    return false;
  auto *matrix = GetDocumentCellPointers().GetSelectionStart().CastAs<MatrCell *>();
  if (!matrix)
    return false;

  int rowStep = 0;
  int colStep = 0;
  switch (keyCode) {
  case WXK_UP:
    rowStep = -1;
    break;
  case WXK_DOWN:
    rowStep = 1;
    break;
  case WXK_LEFT:
    colStep = -1;
    break;
  case WXK_RIGHT:
    colStep = 1;
    break;
  default:
    return false;
  }

  const MatrixEntry corner = matrix->StepEntry(corners->corner, rowStep, colStep);
  // Grown to cover everything, the block becomes an ordinary whole-matrix
  // selection, just as a drag across the whole matrix makes one.
  GetDocumentCellPointers().SetSelectedMatrixBlock(
    matrix, corners->anchor, corner,
    matrix->IsWholeMatrix(MatrixBlock::Spanning(corners->anchor, corner)));
  // In a scrolling matrix the corner may have moved into the part that is
  // scrolled out of view. The redraw below makes the matrix report in to its
  // MatrixScrollbars, which then move the scrollbars' thumbs along.
  matrix->ScrollEntryIntoView(corner.row, corner.col);
  UpdateOutputSelectionString();
  RequestRedraw();
  return true;
}

std::unique_ptr<MatrCell> Worksheet::CopySelectedMatrixBlock() const {
  const auto block = GetDocumentCellPointers().GetSelectedMatrixBlock();
  if (!block)
    return {};
  auto *matrix = GetDocumentCellPointers().GetSelectionStart().CastAs<MatrCell *>();
  if (!matrix)
    return {};
  return matrix->CopyBlock(*block, matrix->GetGroup());
}

bool Worksheet::MatrixEntriesSelected() const {
  return GetDocumentCellPointers().GetSelectedMatrixBlockCorners().has_value();
}

wxString Worksheet::SelectionRTFBody(const Cell *cells, bool matrixEntries) {
  return WorksheetExport::CellsRTFBody(cells, matrixEntries);
}

/***
 * Get the string representation of the selection
 */
wxString Worksheet::GetString(bool lb) const {
  if (!GetDocumentCellPointers().GetSelectionStart())
    return GetActiveCell() ? GetActiveCell()->ToString() : wxString{};

  if (auto range = GetDocumentCellPointers().GetSelectedText())
    return wxm::TextRangeToString(*range);

  if (auto block = CopySelectedMatrixBlock())
    return block->ToString();

  wxString s;
  // In the order the cells are shown: a cell that is broken into lines reads
  // as its pieces, which follow it in the draw list (its own ToString() is
  // empty then).
  const Cell *const end = GetDocumentCellPointers().GetSelectionEnd();
  const Cell *const last = end ? end->GetLastDrawnPart() : nullptr;
  for (const Cell &cell : OnDrawListFrom(GetDocumentCellPointers().GetSelectionStart().get())) {
    if (lb && cell.BreakLineHere() && !cell.IsTextContinuation() && !s.empty())
      s += wxS('\n');
    s += cell.ToString();
    if (&cell == last)
      break;
  }
  return s;
}

/***
 * Copy selection to clipboard.
 */
bool Worksheet::Copy(bool astext) const {
  if (GetActiveCell())
    return GetActiveCell()->CopyToClipboard();

  if (!GetDocumentCellPointers().GetSelectionStart())
    return false;

  if (!astext && GetDocumentCellPointers().GetSelectionStart()->GetType() == MC_TYPE_GROUP)
    return CopyCells();

  // Some characters of a text: they are only text, in whatever format
  if (GetDocumentCellPointers().GetSelectedText()) {
    wxASSERT_MSG(!wxTheClipboard->IsOpened(),
                 _("Bug: The clipboard is already opened"));
    if (!wxTheClipboard->Open())
      return false;
    wxTheClipboard->SetData(new wxm::ClipboardTextDataObject(GetString()));
    wxTheClipboard->Close();
    return true;
  }

  // If the selection is IMAGE or ANIMATION, copy it to clipboard
  // as image.
  if (GetDocumentCellPointers().GetSelectionStart() == GetDocumentCellPointers().GetSelectionEnd() &&
      (GetDocumentCellPointers().GetSelectionStart()->GetType() == MC_TYPE_IMAGE ||
       GetDocumentCellPointers().GetSelectionStart()->GetType() == MC_TYPE_SLIDE)) {
    GetDocumentCellPointers().GetSelectionStart()->CopyToClipboard();
    return true;
  }

  wxASSERT_MSG(!wxTheClipboard->IsOpened(),
               _("Bug: The clipboard is already opened"));
  if (wxTheClipboard->Open()) {
    wxTheClipboard->SetData(CreateSelectionDataObject().release());
    wxTheClipboard->Close();
    return true;
  }
  return false;
}

namespace {
//! The SVG of a clipboard snapshot, drawn only when a program asks for it
LazyValue<std::string>
SvgForClipboard(const std::shared_ptr<const ClipboardSnapshot> &snapshot) {
  return LazyValue<std::string>([snapshot] {
    Svgout svg(snapshot->GetConfigurationPointer(), snapshot->CopyCells());
    if (!svg.IsOk())
      return std::string();
    auto obj = svg.GetDataObject();
    if (!obj)
      return std::string();
    std::string bytes(obj->GetDataSize(), '\0');
    if (bytes.empty() || !obj->GetDataHere(bytes.data()))
      return std::string();
    return bytes;
  });
}

//! A PDF of a clipboard snapshot, drawn only when a program asks for it
LazyValue<std::string>
PdfForClipboard(const std::shared_ptr<const ClipboardSnapshot> &snapshot) {
  return LazyValue<std::string>([snapshot] {
    return Pdfout(snapshot->GetConfigurationPointer(), snapshot->CopyCells())
      .GetData();
  });
}

#if wxUSE_ENH_METAFILE
//! The enhanced metafile of a clipboard snapshot, drawn only when asked for
LazyValue<wxEnhMetaFile>
EmfForClipboard(const std::shared_ptr<const ClipboardSnapshot> &snapshot) {
  return LazyValue<wxEnhMetaFile>([snapshot] {
    Emfout emf(snapshot->GetConfigurationPointer(), snapshot->CopyCells());
    if (!emf.IsOk())
      return wxEnhMetaFile();
    auto obj = emf.GetDataObject();
    return obj ? obj->GetMetafile() : wxEnhMetaFile();
  });
}
#endif
} // namespace

std::unique_ptr<wxDataObject> Worksheet::CreateSelectionDataObject() const {
  // Only the .wxm code and the plain text are made right away: they are cheap
  // and nearly every paste wants one of them. Every other format is rendered
  // from a private copy of the selection, and only once a program actually
  // asks for it (GH #2030) -- see ClipboardContents.h.
  auto contents = std::make_shared<ClipboardContents>();
  contents->wxm = GetString(true);

  std::unique_ptr<Cell> cell(CopySelection());
  contents->text = cell->ListToString();

  auto snapshot = std::make_shared<const ClipboardSnapshot>(m_configuration,
                                                            cell.get());
  // MathML describes the maths, not the way it happens to be broken into
  // lines on the screen, so it is made from the cells, not their draw list.
  {
    std::unique_ptr<Cell> data(CopySelection(true));
    auto dataSnapshot =
      std::make_shared<const ClipboardSnapshot>(m_configuration, data.get());
    contents->mathML = LazyValue<std::string>([dataSnapshot] {
      return std::string(CellsToMathML(dataSnapshot->GetCells()).utf8_str());
    });
  }
  // For some reason LibreOffice likes RTF more than it likes the MathML -
  // which is standardized.
  // A block of a matrix's entries becomes a table, as which a spreadsheet can
  // paste it (GH #959).
  contents->rtf = LazyValue<std::string>(
    [snapshot, matrixEntries = MatrixEntriesSelected()] {
      Configuration *configuration = snapshot->GetConfiguration();
      return std::string(
        (WorksheetExport::RTFStart(configuration) +
         SelectionRTFBody(snapshot->GetCells(), matrixEntries) +
         WorksheetExport::RTFEnd()).utf8_str());
    });
  contents->bitmap = LazyValue<wxBitmap>([snapshot] {
    return BitmapOut::RenderForClipboard(
      snapshot->GetConfigurationPointer(),
      [&snapshot] { return snapshot->CopyCells(); },
      snapshot->GetConfiguration()->BitmapScale());
  });
  // The vector formats cost nothing until a program pastes them, so they are
  // offered here as well as for whole cells (GH #2472).
  contents->svg = SvgForClipboard(snapshot);
  contents->pdf = PdfForClipboard(snapshot);
#if wxUSE_ENH_METAFILE
  contents->emf = EmfForClipboard(snapshot);
#endif

  // The data objects point into contents and share its ownership: it lives
  // as long as any of them is on the clipboard.
  const std::shared_ptr<const LazyValue<std::string>> mathML(contents,
                                                             &contents->mathML);
  const std::shared_ptr<const LazyValue<std::string>> rtf(contents,
                                                          &contents->rtf);
  const std::shared_ptr<const LazyValue<wxBitmap>> bitmap(contents,
                                                          &contents->bitmap);
  const std::shared_ptr<const LazyValue<std::string>> svg(contents,
                                                          &contents->svg);

#if wxUSE_ENH_METAFILE
  // wxEnhMetaFileDataObject isn't a wxDataObjectSimple, which is all
  // wxDataObjectComposite accepts.
  auto *data = new CompositeDataObject;
#else
  wxDataObjectComposite *data = new wxDataObjectComposite;
#endif
  data->Add(new wxmDataObject(contents->wxm));
  // We mark the MathML version of the data on the clipboard as "preferred" as
  // if an application supports MathML neither bitmaps nor plain text makes
  // much sense. (The RTF that is added last overrides that, though, see
  // test_WorksheetClipboard.cpp.)
  //
  // wxMathML is a HTML5 flavour, as well. See
  // https://github.com/fred-wang/Mathzilla/blob/master/mathml-copy/lib/copy-mathml.js#L21
  // But MS Word and Libreoffice Writer don't like this idea, so it isn't
  // offered as HTML here; "Copy as MathML" does that.
  data->Add(new LazyDataObject(m_mathmlFormat, mathML), true);
  data->Add(new LazyDataObject(m_mathmlFormat2, mathML), true);
  data->Add(new LazyDataObject(m_rtfFormat, rtf));
  data->Add(new LazyDataObject(m_rtfFormat2, rtf));
  data->Add(new LazyDataObject(m_rtfFormat3, rtf), true);
  data->Add(new wxm::ClipboardTextDataObject(contents->text));
  data->Add(new LazyBitmapDataObject(bitmap));
#ifdef __WXQT__
  // On wxQt the bitmap above reaches nobody -- see LazyPngDataObject.
  data->Add(new LazyPngDataObject(bitmap));
#endif
#if wxUSE_ENH_METAFILE
  data->Add(new LazyEnhMetaFileDataObject(
              std::shared_ptr<const LazyValue<wxEnhMetaFile>>(contents,
                                                              &contents->emf)));
#endif
  data->Add(new LazyDataObject(Svgout::GetDataFormat(), svg));
  // What macOS programs take vector graphics as (Keynote, Pages, ...)
  if (Pdfout::OfferedOnClipboard())
    data->Add(new LazyDataObject(
                Pdfout::GetDataFormat(),
                std::shared_ptr<const LazyValue<std::string>>(contents,
                                                              &contents->pdf)));

  m_clipboardContents = std::move(contents);
  return std::unique_ptr<wxDataObject>(data);
}

wxString Worksheet::ConvertSelectionToMathML() const {
  if (GetActiveCell())
    return {};

  if (!GetDocumentCellPointers().GetSelectionStart() || !GetDocumentCellPointers().GetSelectionEnd())
    return {};

  std::unique_ptr<Cell> tmp(CopySelection(true));
  return CellsToMathML(tmp.get());
}

wxString Worksheet::CellsToMathML(const Cell *cells) {
  return WorksheetExport::CellsToMathML(cells);
}

bool Worksheet::CanCopyCSV() const {
  if (GetActiveCell())
    return false;
  const auto &start = GetDocumentCellPointers().GetSelectionStart();
  return start && (start == GetDocumentCellPointers().GetSelectionEnd()) &&
    start.CastAs<MatrCell *>();
}

wxString Worksheet::CSVDelimiter() {
  return WorksheetExport::CSVDelimiter();
}

wxString Worksheet::SelectionToCSV() const {
  if (!CanCopyCSV())
    return {};
  if (auto block = CopySelectedMatrixBlock())
    return block->ToCSV(CSVDelimiter());
  return GetDocumentCellPointers().GetSelectionStart().CastAs<MatrCell *>()
    ->ToCSV(CSVDelimiter());
}

bool Worksheet::CopyCSV() const {
  const wxString csv = SelectionToCSV();
  if (csv.IsEmpty())
    return false;

  wxASSERT_MSG(!wxTheClipboard->IsOpened(),
               _("Bug: The clipboard is already opened"));
  if (wxTheClipboard->Open()) {
    wxTheClipboard->SetData(new wxm::ClipboardTextDataObject(csv));
    wxTheClipboard->Close();
    return true;
  }
  return false;
}

bool Worksheet::CanCopyAsMathML() const {
  // Judge the offer by exactly what the copy would produce, so the menu item
  // never promises MathML the copy can't deliver. Prose (text/comments/
  // strings/labels) serializes to <mtext>/<ms>/<mo> only; the presence of any
  // genuine math *content* element is what makes "Copy as MathML" worthwhile.
  // Note: <mtable> is deliberately NOT in this list -- ListToMathML also wraps
  // multi-line or labelled *text* in a table, so it isn't a math signal (a
  // matrix's entries are caught by <mn>/<mi> instead).
  const wxString mathml = ConvertSelectionToMathML();
  static const wxStringCharType *const mathTags[] = {
    wxS("<mi"),    wxS("<mn"),      wxS("<mfrac"), wxS("<msup"),
    wxS("<msub"),  wxS("<msubsup"), wxS("<msqrt"), wxS("<mroot"),
    wxS("<munder"), wxS("<mover"),  wxS("<munderover")};
  for (const wxStringCharType *const tag : mathTags)
    if (mathml.Contains(tag))
      return true;
  return false;
}

bool Worksheet::CopyMathML() const {
  wxString s = ConvertSelectionToMathML();

  wxASSERT_MSG(!wxTheClipboard->IsOpened(),
               _("Bug: The clipboard is already opened"));

  if (wxTheClipboard->Open()) {
    wxDataObjectComposite *data = new wxDataObjectComposite;
    // The default clipboard slot for MathML
    data->Add(new MathMLDataObject(s), true);
    data->Add(new MathMLDataObject2(s), true);
    // A fallback for communicating with non-mathML-aware programs
    data->Add(new wxm::ClipboardTextDataObject(s));
    // wxMathML is a HTML5 flavour, as well.
    // See
    // https://github.com/fred-wang/Mathzilla/blob/master/mathml-copy/lib/copy-mathml.js#L21
    //
    // The \0 tries to work around a strange bug in wxWidgets that sometimes
    // makes string endings disappear
    data->Add(new wxHTMLDataObject(s + wxS('\0')));
    wxTheClipboard->SetData(data);
    wxTheClipboard->Close();
    return true;
  }
  return false;
}

bool Worksheet::CopyMatlab() const {
  if (GetActiveCell())
    return false;

  if (!GetDocumentCellPointers().GetSelectionStart())
    return false;

  wxString result;
  if (auto block = CopySelectedMatrixBlock())
    result = block->ToMatlab();
  else
    result = WorksheetExport::CellsToMatlab(
      GetDocumentCellPointers().GetSelectionStart().get(),
      GetDocumentCellPointers().GetSelectionEnd().get());

  wxASSERT_MSG(!wxTheClipboard->IsOpened(),
               _("Bug: The clipboard is already opened"));
  if (wxTheClipboard->Open()) {
    wxTheClipboard->SetData(new wxm::ClipboardTextDataObject(result));
    wxTheClipboard->Close();
    return true;
  }
  return false;
}

wxString Worksheet::SelectionToFriCAS() const {
  if (!GetDocumentCellPointers().GetSelectionStart())
    return {};
  // Some entries of a matrix: a matrix of their own
  if (auto block = CopySelectedMatrixBlock())
    return wxm::MaximaToFriCAS(block->ToString());
  return WorksheetExport::CellsToFriCAS(
    GetDocumentCellPointers().GetSelectionStart().get(),
    GetDocumentCellPointers().GetSelectionEnd().get());
}

bool Worksheet::CopyFriCAS() const {
  if (GetActiveCell())
    return false;
  if (!GetDocumentCellPointers().GetSelectionStart())
    return false;
  const wxString result = SelectionToFriCAS();
  wxASSERT_MSG(!wxTheClipboard->IsOpened(),
               _("Bug: The clipboard is already opened"));
  if (wxTheClipboard->Open()) {
    wxTheClipboard->SetData(new wxm::ClipboardTextDataObject(result));
    wxTheClipboard->Close();
    return true;
  }
  return false;
}

wxString Worksheet::SelectionToTypst() const {
  Cell *const start = GetDocumentCellPointers().GetSelectionStart();
  if (start == nullptr)
    return {};
  // Whole cells: their input, their output and the text cells in between
  if (start->GetType() == MC_TYPE_GROUP) {
    wxString s;
    for (const Cell &tmp : OnList(start)) {
      s += tmp.ToTypst() + wxS("\n");
      if (&tmp == GetDocumentCellPointers().GetSelectionEnd())
        break;
    }
    return s;
  }
  // Part of an output: an equation. Unlike TeX's \tag{}, a label may share
  // it with what comes before, on a line of its own.
  if (auto block = CopySelectedMatrixBlock()) {
    const wxString math = block->ToTypst();
    if (math.IsEmpty())
      return {};
    return wxS("$ ") + math + wxS(" $");
  }
  return WorksheetExport::CellsToTypst(start,
                                       GetDocumentCellPointers().GetSelectionEnd().get());
}

bool Worksheet::CopyTypst() const {
  if (GetActiveCell())
    return false;
  const wxString s = SelectionToTypst();
  if (s.IsEmpty())
    return false;
  wxASSERT_MSG(!wxTheClipboard->IsOpened(),
               _("Bug: The clipboard is already opened"));
  if (wxTheClipboard->Open()) {
    wxTheClipboard->SetData(new wxm::ClipboardTextDataObject(s));
    wxTheClipboard->Close();
    return true;
  }
  return false;
}

bool Worksheet::CopyTeX() const {
  if (GetActiveCell())
    return false;

  if (!GetDocumentCellPointers().GetSelectionStart())
    return false;

  Cell *const start = GetDocumentCellPointers().GetSelectionStart();
  bool inMath = false;
  wxString s;

  if (start->GetType() != MC_TYPE_GROUP) {
    inMath = m_configuration->WrapLatexMath();
    if (inMath)
      s = wxS("\\[");
  }
  if (auto block = CopySelectedMatrixBlock())
    s += block->ToTeX();
  else
    s += WorksheetExport::CellsToTeX(start,
                                     GetDocumentCellPointers().GetSelectionEnd().get(),
                                     start->GetType() != MC_TYPE_GROUP, false);
  if (inMath)
    s += wxS("\\]");

  wxASSERT_MSG(!wxTheClipboard->IsOpened(),
               _("Bug: The clipboard is already opened"));
  if (wxTheClipboard->Open()) {
    wxTheClipboard->SetData(new wxm::ClipboardTextDataObject(s));
    wxTheClipboard->Close();
    return true;
  }

  return false;
}

bool Worksheet::CopyText() const {
  if (GetActiveCell())
    return false;

  if (!GetDocumentCellPointers().GetSelectionStart())
    return false;

  wxString result;
  if (auto block = CopySelectedMatrixBlock())
    result = block->ToString();
  else
    result = WorksheetExport::CellsToText(
      GetDocumentCellPointers().GetSelectionStart().get(),
      GetDocumentCellPointers().GetSelectionEnd().get());

  wxASSERT_MSG(!wxTheClipboard->IsOpened(),
               _("Bug: The clipboard is already opened"));
  if (wxTheClipboard->Open()) {
    wxTheClipboard->SetData(new wxm::ClipboardTextDataObject(result));
    wxTheClipboard->Close();
    return true;
  }

  return false;
}

bool Worksheet::CopyCells() const {
  wxASSERT_MSG(!wxTheClipboard->IsOpened(),
               _("Bug: The clipboard is already opened"));
  std::unique_ptr<wxDataObject> data = CreateCellsDataObject();
  if (!data)
    return false;

  if (wxTheClipboard->Open()) {
    wxTheClipboard->SetData(data.release());
    wxTheClipboard->Close();
    return true;
  }

  return false;
}

std::unique_ptr<wxDataObject> Worksheet::CreateCellsDataObject() const {
  if (!GetDocumentCellPointers().GetSelectionStart())
    return nullptr;

  // As in CreateSelectionDataObject(): the .wxm code and the text right away,
  // everything else only when a program asks for it (GH #2030).
  auto contents = std::make_shared<ClipboardContents>();

  const GroupCell *const end = GetDocumentCellPointers().GetSelectionEnd()->GetGroup();
  bool firstcell = true;
  for (auto &tmp : OnList(GetDocumentCellPointers().GetSelectionStart()->GetGroup())) {
    if (!firstcell)
      contents->text += wxS("\n");
    contents->text += tmp.ToString();
    firstcell = false;

    contents->wxm += Format::TreeToWXM(&tmp);

    if (&tmp == end)
      break;
  }

  // A list of copies of the selected GroupCells
  auto snapshot =
    std::make_shared<const ClipboardSnapshot>(m_configuration,
                                              CopySelection().get());
  // The cells wxMaxima pastes back. Code cells come without their output,
  // plots included: what Maxima answered here isn't necessarily what it
  // answers where the cells are pasted. Image cells keep their image. The
  // other formats are for other programs, which want to see the results.
  contents->xml = LazyValue<std::string>([snapshot] {
    std::unique_ptr<Cell> cells = snapshot->CopyCells();
    for (Cell &cell : OnList(cells.get()))
      if (auto *group = dynamic_cast<GroupCell *>(&cell))
        group->RemoveCodeOutput();
    return std::string(Format::CellsToXMLDocument(
                         dynamic_cast<const GroupCell *>(cells.get()),
                         snapshot->GetConfiguration()).utf8_str());
  });
  contents->rtf = LazyValue<std::string>([snapshot] {
    Configuration *configuration = snapshot->GetConfiguration();
    wxString rtf = WorksheetExport::RTFStart(configuration);
    for (const Cell &tmp : OnList(snapshot->GetCells()))
      rtf += tmp.ToRTF();
    rtf += wxS("\\par") + WorksheetExport::RTFEnd();
    return std::string(rtf.utf8_str());
  });
  contents->bitmap = LazyValue<wxBitmap>([snapshot] {
    return BitmapOut::RenderForClipboard(
      snapshot->GetConfigurationPointer(),
      [&snapshot] { return snapshot->CopyCells(); },
      snapshot->GetConfiguration()->BitmapScale());
  });
  contents->svg = SvgForClipboard(snapshot);
  contents->pdf = PdfForClipboard(snapshot);
#if wxUSE_ENH_METAFILE
  contents->emf = EmfForClipboard(snapshot);
#endif

  const std::shared_ptr<const LazyValue<std::string>> rtf(contents,
                                                          &contents->rtf);
  const std::shared_ptr<const LazyValue<wxBitmap>> bitmap(contents,
                                                          &contents->bitmap);
  const std::shared_ptr<const LazyValue<std::string>> svg(contents,
                                                          &contents->svg);

#if wxUSE_ENH_METAFILE
  // wxEnhMetaFileDataObject isn't a wxDataObjectSimple, which is all
  // wxDataObjectComposite accepts.
  auto *data = new CompositeDataObject;
#else
  wxDataObjectComposite *data = new wxDataObjectComposite;
#endif
  data->Add(new LazyDataObject(m_rtfFormat, rtf));
  data->Add(new LazyDataObject(m_rtfFormat2, rtf));
  data->Add(new LazyDataObject(m_rtfFormat3, rtf), true);
  data->Add(new wxm::ClipboardTextDataObject(contents->text));
  data->Add(new wxmDataObject(contents->wxm));
  data->Add(new LazyDataObject(
              m_xmlFormat,
              std::shared_ptr<const LazyValue<std::string>>(contents,
                                                            &contents->xml)));
  data->Add(new LazyBitmapDataObject(bitmap));
#ifdef __WXQT__
  // On wxQt the bitmap above reaches nobody -- see LazyPngDataObject.
  data->Add(new LazyPngDataObject(bitmap));
#endif
#if wxUSE_ENH_METAFILE
  data->Add(new LazyEnhMetaFileDataObject(
              std::shared_ptr<const LazyValue<wxEnhMetaFile>>(contents,
                                                              &contents->emf)));
#endif
  data->Add(new LazyDataObject(Svgout::GetDataFormat(), svg));
  // What macOS programs take vector graphics as (Keynote, Pages, ...)
  if (Pdfout::OfferedOnClipboard())
    data->Add(new LazyDataObject(
                Pdfout::GetDataFormat(),
                std::shared_ptr<const LazyValue<std::string>>(contents,
                                                              &contents->pdf)));

  m_clipboardContents = contents;
  return std::unique_ptr<wxDataObject>(data);
}

std::unique_ptr<wxDataObject>
Worksheet::CreateIndependentDataObject(const ClipboardContents &contents) {
  wxDataObjectComposite *data = new wxDataObjectComposite;
  data->Add(new wxmDataObject(contents.wxm));
  if (contents.xml.IsOffered()) {
    const std::string &xml = contents.xml.Get();
    if (!xml.empty()) {
      auto *xmlData = new wxCustomDataObject(m_xmlFormat);
      xmlData->SetData(xml.size(), xml.data());
      data->Add(xmlData);
    }
  }
  if (contents.mathML.IsOffered()) {
    const wxString mathML = wxString::FromUTF8(contents.mathML.Get());
    if (!mathML.IsEmpty()) {
      data->Add(new MathMLDataObject(mathML), true);
      data->Add(new MathMLDataObject2(mathML), true);
    }
  }
  if (contents.rtf.IsOffered()) {
    const wxString rtf = wxString::FromUTF8(contents.rtf.Get());
    if (!rtf.IsEmpty()) {
      data->Add(new RtfDataObject(rtf));
      data->Add(new RtfDataObject2(rtf));
      data->Add(new RtfDataObject3(rtf), true);
    }
  }
  data->Add(new wxm::ClipboardTextDataObject(contents.text));
  // An invalid bitmap means it could not be drawn.
  if (contents.bitmap.IsOffered() && contents.bitmap.Get().IsOk())
    data->Add(new wxBitmapDataObject(contents.bitmap.Get()));
  return std::unique_ptr<wxDataObject>(data);
}

bool Worksheet::RenderClipboardContents() {
  std::shared_ptr<ClipboardContents> contents = m_clipboardContents.lock();
  m_clipboardContents.reset();
  if (!contents)
    return false;

  // Rendered before the clipboard is touched: replacing the clipboard's data
  // deletes the data objects, which may be the last owners of contents.
  std::unique_ptr<wxDataObject> data = CreateIndependentDataObject(*contents);
  contents.reset();

  if (wxTheClipboard->IsOpened() || !wxTheClipboard->Open())
    return false;
  wxTheClipboard->SetData(data.release());
  wxTheClipboard->Close();
  // Ask the system to keep the data after we exit. GTK hands it to the
  // clipboard manager, if there is one; Windows takes a copy of every format.
  wxTheClipboard->Flush();
  return true;
}

void Worksheet::DeleteSelection() {
  DeleteRegion(GetDocumentCellPointers().GetSelectionStart()->GetGroup(),
               GetDocumentCellPointers().GetSelectionEnd()->GetGroup());
  TreeUndo_ClearRedoActionList();
  GetDocumentCellPointers().SetSelectionStart(nullptr);
  GetDocumentCellPointers().SetSelectionEnd(nullptr);
  RequestRedraw();
}

void Worksheet::DeleteCurrentCell() {
  GroupCell *cellToDelete = nullptr;
  if (GetHCaretCursor().IsActive())
    cellToDelete = GetHCaretCursor().Position();
  if (GetActiveCell())
    cellToDelete = GetActiveCell()->GetGroup();

  if ((!cellToDelete) && (GetSelectionStart()) && (GetSelectionEnd()) &&
      (GetSelectionStart()->GetGroup() == GetSelectionEnd()->GetGroup())) {
    cellToDelete = GetSelectionStart()->GetGroup();
  }
  if (cellToDelete)
    DeleteRegion(cellToDelete, cellToDelete);
}

bool Worksheet::CanDeleteRegion(GroupCell *start, const GroupCell *end) const {
  return m_document.CanRemoveCells(start, end);
}

void Worksheet::TreeUndo_MarkCellsAsAdded(GroupCell *parentOfStart,
                                          GroupCell *end) {
  TreeUndo_MarkCellsAsAdded(parentOfStart, end, &GetTreeUndo().UndoStack());
}

void Worksheet::TreeUndo_MarkCellsAsAdded(GroupCell *start, GroupCell *end,
                                          UndoActions *undoBuffer) {
  undoBuffer->emplace_front(start, end);
}

void Worksheet::TreeUndo_ClearBuffers() {
  GetTreeUndo().ClearBuffers();
}

void Worksheet::TreeUndo_CellLeft() {
  // If no cell is active we didn't leave a cell and return from this function.
  if (!GetActiveCell())
    return;

  GroupCell *activeCell = GetActiveCell()->GetGroup();
  if (!activeCell)
    return;

  if (!activeCell->GetEditable())
    return;

  GetTreeUndo().CellLeft(activeCell, activeCell->GetEditable()->GetValue());
}

void Worksheet::TreeUndo_CellEntered() {
  if (!GetActiveCell() || !GetActiveCell()->GetGroup())
    return;

  GetTreeUndo().CellEntered(GetActiveCell()->GetGroup(), GetActiveCell()->GetValue(),
                         static_cast<long long>(GetActiveCell()->SelectionStart()),
                         static_cast<long long>(GetActiveCell()->SelectionEnd()));
}

void Worksheet::SetCellStyle(GroupCell *group, GroupType style) {
  if (!group)
    return;

  // An image/animation cell's content is a drag-and-dropped image, held as the
  // group's output, and an attachment cell's is the attached file. Rebuilding
  // it as another cell type copies only the editable text, so it would
  // silently discard the image or the file - refuse to convert it.
  if (group->OutputIsContent())
    return;

  // Maxima is working on this cell, so it can't be replaced. Going on would
  // leave the old one where it is and add a copy.
  if (!m_document.CanRemoveCells(group, group))
    return;

  // The cells folded away below a heading belong to the cell object that is
  // about to be replaced: bring them back into the worksheet, or they would
  // vanish with it.
  if (group->GetHiddenTree()) {
    group->Unfold();
    FoldOccurred();
  }

  wxString cellContents;
  if (group->GetEditable())
    cellContents = group->GetEditable()->GetValue();
  auto newGroupCell = std::make_unique<GroupCell>(m_configuration, style);
  newGroupCell->GetEditable()->SetValue(cellContents);
  // Bold stays bold when a text cell becomes a heading (GH #492). A code
  // cell drops the formatting, as it has syntax highlighting instead.
  if (group->GetEditable())
    newGroupCell->GetEditable()->CopyFormatsFrom(*group->GetEditable());
  GroupCell *prev = group->GetPrevious();
  DeleteRegion(group, group);
  TreeUndo_AppendAction();
  auto *editable = newGroupCell->GetEditable();
  // DeleteRegion and InsertGroupCells have both already scheduled a
  // recalculation targeted at the changed position.
  InsertGroupCells(std::move(newGroupCell), prev);
  SetActiveCell(editable);
  SetSaved(false);
  RequestRedraw();
}

void Worksheet::DeleteRegion(GroupCell *start, GroupCell *end) {
  // What has been undone before refers to the worksheet as it was then.
  TreeUndo_ClearRedoActionList();
  DeleteRegion(start, end, &GetTreeUndo().UndoStack());
}

void Worksheet::DeleteRegion(GroupCell *start, GroupCell *end,
                             UndoActions *undoBuffer) {
  GetViewCellPointers().ResetSearchStart();
  if (!end)
    return;

  // Abort deletion if there is no valid selection or if we cannot
  // delete it.
  if (!m_document.CanRemoveCells(start, end))
    return;

  GetHCaretCursor().SetSelectionAnchors(nullptr, nullptr);

  //! Set the cursor to a sane place
  SetActiveCell(nullptr);
  ClearSelection();
  SetHCaret(start->GetPrevious());

  GroupCell *cellBeforeStart = start->GetPrevious();

  // The document owns the cell tree, so it does the actual splice and
  // notifies this window (recalc/redraw/modified) through the
  // WorksheetDocumentView interface.
  auto removedCells = m_document.RemoveCells(start, end);

  // Do we have an undo buffer for this action?
  if (undoBuffer)
    undoBuffer->emplace_front(cellBeforeStart, nullptr, removedCells.release());

  UpdateTableOfContents();
  // Cell positions are layout results (view state), so refreshing them after
  // the deletion stays here rather than in WorksheetDocument.
  if (GetTree())
    GetTree()->UpdateYPositionList();
}

void Worksheet::SetAnswer(const wxString &answer) {
  GroupCell *answerCell = GetWorkingGroup();
  if (!answerCell || answer.empty() || GetLastQuestion().empty())
    return;

  answerCell->SetAnswer(GetLastQuestion(), answer);
}

bool Worksheet::WillAutoAnswer() const {
  const GroupCell *group = GetWorkingGroup(true);
  if (!group)
    return false;
  return group->AutoAnswer() && !group->GetAnswer(GetLastQuestion()).empty();
}

bool Worksheet::OpenQuestionCaret(const wxString &txt) {
  GroupCell *group = GetWorkingGroup(true);
  wxASSERT_MSG(group, _("Bug: Got a question but no cell to answer it in"));
  if (!group)
    return false;

  // We are leaving the input part of the current cell in this step.
  TreeUndo_CellLeft();

  // We don't need an undo action for the thing we will do now.
  GetTreeUndo().ForgetActiveCell();

  // Make sure that the cell containing the question is visible
  if (group->RevealHidden()) {
    FoldOccurred();
    RequestRecalculation(group);
  }

  bool autoEvaluate = false;
  // If we still haven't a cell to put the answer in we now create one.
  if (!GetDocumentCellPointers().GetAnswerCell()) {
    auto answerCell =
      EditorCell::Create(group, m_configuration, MC_TYPE_INPUT);
    GetDocumentCellPointers().SetAnswerCell(answerCell.get());
    answerCell->SetType(MC_TYPE_INPUT);

    if (!txt.empty())
      answerCell->SetValue(txt);
    else {
      // Single source of truth: WillAutoAnswer() is this same decision,
      // pre-computable by callers that need it before the cell exists.
      autoEvaluate = WillAutoAnswer();
      answerCell->SetValue(group->GetAnswer(GetLastQuestion()));
    }
    answerCell->CaretToEnd();

    group->AppendOutput(std::move(answerCell));
    m_layout.RequestAdjustSize();
    RequestRecalculation(group);
  } else if (!txt.empty()) {
    // Typed, pasted or dropped where the answer goes: it continues the answer.
    // Until 2026-12 it was dropped here, and the answer field exists from the
    // moment Maxima asks.
    GetDocumentCellPointers().GetAnswerCell()->InsertText(txt);
    RequestRecalculation(group);
  }

  // If we filled in an answer and "AutoAnswer" is true we issue an evaluation
  // event here.
  if (autoEvaluate) {
    wxMenuEvent *EvaluateEvent =
      new wxMenuEvent(wxEVT_MENU, EventIDs::menu_evaluate);
    wxGetTopLevelParent(this)->GetEventHandler()->QueueEvent(EvaluateEvent);
  }

  // If the user wants to be automatically scrolled to the cell evaluation takes
  // place we scroll to this cell.
  if (FollowEvaluation() || autoEvaluate)
    SetActiveCell(GetDocumentCellPointers().GetAnswerCell());

  RequestRedraw();
  return autoEvaluate;
}

void Worksheet::OpenHCaret(const wxString &txt, GroupType type) {
  CloseAutoCompletePopup();

  // While Maxima waits for an answer, what is typed here answers it: it goes
  // into the answer field in the output of the cell Maxima works on. Only
  // code, though: an image, a text cell or a heading is no answer.
  if ((type == GC_TYPE_CODE) && GetWorkingGroup() && QuestionPending()) {
    if ((GetActiveCell() && GetActiveCell()->GetGroup() == GetWorkingGroup()) ||
        (GetHCaretCursor().Position() &&
         GetHCaretCursor().Position() == GetWorkingGroup()->GetNext())) {
      // The user typed there, so the answer field gets the cursor, as on
      // every other way of going to the question. Without this the field
      // didn't get it once a click elsewhere had stopped the worksheet from
      // following the evaluation, so every further key was lost, too.
      FollowEvaluation(true);
      OpenQuestionCaret(txt);
      return;
    }
  }
  // set GetHCaretCursor().Position() to a sensible value
  if (GetActiveCell()) {
    SetHCaret(GetActiveCell()->GetGroup());
  } else if (GetDocumentCellPointers().GetSelectionStart())
    SetHCaret(GetDocumentCellPointers().GetSelectionStart()->GetGroup());

  // In an empty worksheet that puts the new cell at its start: never return
  // without a cell here, as the callers go on with the cell that has the cursor.
  if (!GetHCaretCursor().IsActive())
    SetHCaret(GetLastCellInWorksheet());

  // insert a new group cell
  auto group = std::make_unique<GroupCell>(m_configuration, type, txt);
  // check how much to unfold for this type
  if (GetHCaretCursor().Position()) {
    while (IsLesserGCType(type, GetHCaretCursor().Position()->GetGroupType())) {
      GroupCell *result = GetHCaretCursor().Position()->Unfold();
      if (!result) // assumes that unfold sets hcaret to the end of unfolded
        // cells
        break;     // unfold returns nullptr when it cannot unfold
      SetHCaret(result);
    }
  }
  if (type == GC_TYPE_CODE && !m_configuration->ShowCodeCells()) {
    m_configuration->ShowCodeCells(true);
    CodeCellVisibilityChanged();
  }

  auto *editable = group->GetEditable();
  InsertGroupCells(std::move(group), GetHCaretCursor().Position());
  // activate the editor
  SetActiveCell(editable);
  RequestRecalculation(editable->GetGroup());
  RequestRedraw();
  // If we just have started typing inside a new cell we don't want the screen
  // to scroll away.
  ScrolledAwayFromEvaluation();

  // Here we tend to get unacceptably long delays before the display is
  // refreshed by the idle loop => Trigger the refresh manually.
  ForceRedraw();
}

void Worksheet::Evaluate() {
  wxMenuEvent *EvaluateEvent =
    new wxMenuEvent(wxEVT_MENU, EventIDs::menu_evaluate);
  wxGetTopLevelParent(this)->GetEventHandler()->QueueEvent(EvaluateEvent);
}

/***
 * Support for copying and deleting with keyboard
 */
void Worksheet::OnKeyDown(wxKeyEvent &event) {
  BTextCtrl::ForgetLastActive();
  m_updateControls = true;
  m_layout.RequestAdjustSize();
  ClearNotification();
  // Track the activity of the keyboard. Setting the keyboard
  // to inactive again is done in wxMaxima.cpp
  m_keyboardInactiveTimer.StartOnce(10000);

  // If Alt and Ctrl are down at the same time we are almost entirely sure that
  // this is a hotkey we need to pass to the main application. One exception is
  // curly brackets in - I think it was france.
  if (event.ControlDown() && event.AltDown()) {
    if ((event.GetUnicodeKey() == wxS('{')) ||
        (event.GetUnicodeKey() == wxS('}'))) {
      event.Skip();
      return;
    }
  }

  if (m_autocompletePopup) {
    // The popup decides whether the key goes on, as for a key it gets itself.
    // A key it has handled mustn't reach the cell, too: Enter would put a new
    // line after the completed word, Escape start an Esc command.
    m_autocompletePopup->OnKeyDown(event);
    return;
  }

  // Alt+Up and Alt+Down are hotkeys, too.
  if (event.AltDown() &&
      (event.GetKeyCode() == WXK_UP || event.GetKeyCode() == WXK_DOWN)) {
    event.Skip();
    return;
  }

  // The keyboard shortcuts the user gave symbols (GH #2578)
  if (const wxString symbol =
      wxm::SymbolForKeyEvent(m_configuration->SymbolShortcuts(), event);
      !symbol.IsEmpty()) {
    InsertSymbol(symbol);
    return;
  }

  // Handling of the keys this class has to handle
  switch (event.GetKeyCode()) {
  case WXK_DELETE:
  case WXK_NUMPAD_DELETE:
    if (event.ShiftDown()) {
      wxCommandEvent ev(wxEVT_COMMAND_MENU_SELECTED, wxID_CUT);
      wxGetTopLevelParent(this)->ProcessWindowEvent(ev);
    } else if (CanDeleteSelection()) {
      wxCommandEvent ev(wxEVT_COMMAND_MENU_SELECTED, EventIDs::popid_delete);
      wxGetTopLevelParent(this)->ProcessWindowEvent(ev);
    } else
      event.Skip();
    break;

  case WXK_INSERT:
    if (event.ControlDown()) {
      wxCommandEvent ev(wxEVT_COMMAND_MENU_SELECTED, wxID_COPY);
      wxGetTopLevelParent(this)->ProcessWindowEvent(ev);
    } else if (event.ShiftDown()) {
      wxCommandEvent ev(wxEVT_COMMAND_MENU_SELECTED, wxID_PASTE);
      wxGetTopLevelParent(this)->ProcessWindowEvent(ev);
    } else
      event.Skip();
    break;

  case WXK_BACK:
    if ((event.ControlDown()) && (event.ShiftDown()))
      DeleteCurrentCell();
    else {
      if (CanDeleteSelection()) {
        wxCommandEvent ev(wxEVT_COMMAND_MENU_SELECTED, EventIDs::popid_delete);
        wxGetTopLevelParent(this)->ProcessWindowEvent(ev);
      } else
        event.Skip();
    }
    break;

  case WXK_NUMPAD_ENTER:
    if (m_configuration->NumpadEnterEvaluates()) {
      Evaluate();
      break;
    }
    [[fallthrough]];
  case WXK_RETURN:
    // If Ctrl+Shift are pressed at the same time this is an evaluate event.
    if (event.ControlDown() && event.ShiftDown()) {
      // Queue an evaluate event for the window containing this worksheet.
      wxCommandEvent *evaluateEvent = new wxCommandEvent;
      evaluateEvent->SetEventType(wxEVT_MENU);
      evaluateEvent->SetId(EventIDs::popid_evaluate_section);
      wxGetTopLevelParent(this)->GetEventHandler()->QueueEvent(evaluateEvent);
    } else {
      bool enterEvaluates = false;
      bool controlOrShift = event.ControlDown() || event.ShiftDown();
      wxConfig::Get()->Read(wxS("enterEvaluates"), &enterEvaluates);
      if (enterEvaluates !=
          controlOrShift) { // shift-enter pressed === EventIDs::menu_evaluate event
        Evaluate();
      } else
        event.Skip();
    }
    break;

  case WXK_ESCAPE:
    event.Skip();
    break;

  default:
    event.Skip();
  }
}

bool Worksheet::GCContainsCurrentQuestion(const GroupCell *cell) {
  return GetWorkingGroup() && cell == GetWorkingGroup() && QuestionPending();
}

void Worksheet::QuestionAnswered() {
  if (GetDocumentCellPointers().GetAnswerCell() || QuestionPending()) {
    SetActiveCell(nullptr);
    GroupCell *wg = GetWorkingGroup(true);
    if (wg) {
      SetHCaret(wg);
      ScrollToCaret();
    }
  }
  GetDocumentCellPointers().ClearAnswerCell();
  QuestionPending(false);
}

void Worksheet::UpdateScrollPos() {
  if (m_newxPosition > 0) {
    SetScrollPos(wxHORIZONTAL, m_newxPosition);
  }
  if (m_newyPosition > 0) {
    SetScrollPos(wxVERTICAL, m_newyPosition);
  }
  m_newyPosition = -1;
  m_newxPosition = -1;
}

GroupCell *Worksheet::StartOfSectioningUnit(GroupCell *start) {
  wxASSERT(start);
  if(start == nullptr)
    return start;
  // If the current cell is a sectioning cell we return this cell
  if (IsLesserGCType(GC_TYPE_TEXT, start->GetGroupType()))
    return start;

  GroupCell *end = start;
  while (end && !IsLesserGCType(GC_TYPE_TEXT, end->GetGroupType()))
    end = end->GetPrevious();

  // Return the sectioning cell we found - or the current cell which is the
  // next equivalent to a sectioning cell.
  return end ? end : start;
}

GroupCell *Worksheet::EndOfSectioningUnit(GroupCell *start) {
  wxASSERT(start);
  const GroupCell *sectionbegin = StartOfSectioningUnit(start);

  // Begin with the cell after the start cell - that might contain a section
  // start of any sorts.
  GroupCell *end = start;
  if((end) && (end->GetNext()))
    end = end->GetNext();

  // Find the end of the chapter/section/...
  if(end)
    {
      int endgrouptype = sectionbegin->GetGroupType();
      while (end->GetNext() && IsLesserGCType(end->GetGroupType(), endgrouptype))
        end = end->GetNext();
    }
  return end;
}

/****
 * OnCharInActive is called when we have a wxKeyEvent and
 * an EditorCell is active.
 *
 * OnCharInActive sends the event to the active EditorCell
 * and then updates the window.
 */
void Worksheet::OnCharInActive(wxKeyEvent &event) {
  bool needRecalculate = false;
  // Set once the IsDirty() path below has issued a full redraw of the active
  // group, so the per-cell refresh further down can skip a redundant second
  // repaint (see the note there).
  bool fullyRedrawn = false;

  if ((event.GetKeyCode() == WXK_UP || event.GetKeyCode() == WXK_PAGEUP) &&
      GetActiveCell()->CaretAtStart()) {
    // Get the first previous cell that isn't hidden
    GroupCell *previous = GetActiveCell()->GetGroup()->GetPrevious();
    while (previous && (previous->GetMaxDrop() == 0))
      previous = dynamic_cast<GroupCell *>(previous->GetPrevious());

    if (event.ShiftDown()) {
      GroupCell *group = GetActiveCell()->GetGroup();
      // Above the first cell there is nothing to extend the selection to: it
      // selects this cell, as Shift+Down does at the end of the last one.
      GroupCell *top = previous ? previous : group;
      SetSelection(top, group);
      GetHCaretCursor().SetPosition(previous);
      GetHCaretCursor().SetSelectionEnd(top);
      GetHCaretCursor().SetSelectionStart(group);

      GetActiveCell()->KeyboardSelectionStartedHere();
      GetActiveCell()->SelectNone();
      SetActiveCell(nullptr);
      RequestRedraw(GetHCaretCursor().Position());
    } else {
      if (GCContainsCurrentQuestion(previous)) {
        // The user moved into the cell maxima has asked a question in.
        FollowEvaluation(true);
        OpenQuestionCaret();
        return;
      } else
        SetHCaret(previous);
    }

    // Re-calculate the table of contents as we possibly leave a cell that is
    // to be found here.
    UpdateTableOfContents();

    // If we scrolled away from the cell that is currently being evaluated
    // we need to enable the button that brings us back
    ScrolledAwayFromEvaluation();

    return;
  }

  if ((event.GetKeyCode() == WXK_DOWN || event.GetKeyCode() == WXK_PAGEDOWN) &&
      GetActiveCell()->CaretAtEnd()) {
    // Down (not PageDown) goes on into the cell's own output first (GH #2382)
    if ((event.GetKeyCode() == WXK_DOWN) && !event.ShiftDown() &&
        !event.CmdDown() && !event.AltDown() && EnterOutputFromInput()) {
      ScrolledAwayFromEvaluation();
      return;
    }
    // Get the first next cell that isn't hidden
    GroupCell *start = GetActiveCell()->GetGroup();
    while (start && start->GetNext() && start->GetNext()->GetMaxDrop() == 0)
      start = start->GetNext();

    if (event.ShiftDown()) {
      GroupCell *end = start;
      if (end->GetNext())
        end = end->GetNext();

      SetSelection(start, end);
      GetHCaretCursor().SetPosition(start);
      GetHCaretCursor().SetSelectionStart(start);
      GetHCaretCursor().SetSelectionEnd(end);

      GetActiveCell()->KeyboardSelectionStartedHere();
      GetActiveCell()->SelectNone();
      SetActiveCell(nullptr);
      ScrolledAwayFromEvaluation();
      RequestRedraw();
    } else {
      if (GCContainsCurrentQuestion(start)) {
        // The user moved into the cell maxima has asked a question in.
        FollowEvaluation(true);
        OpenQuestionCaret();
        return;
      } else
        SetHCaret(start);
    }
    // Re-calculate the table of contents as we possibly leave a cell that is
    // to be found here.
    UpdateTableOfContents();
    ScrolledAwayFromEvaluation();

    return;
  }

  GetViewCellPointers().ResetKeyboardSelectionStart();

  // CTRL+"s deactivates on MAC
  if (!GetActiveCell())
    return;

  // an empty cell is removed on backspace/delete
  if ((event.GetKeyCode() == WXK_BACK || event.GetKeyCode() == WXK_DELETE ||
       event.GetKeyCode() == WXK_NUMPAD_DELETE) &&
      GetActiveCell()->GetValue() == wxEmptyString) {
    SetSelection(GetActiveCell()->GetGroup());
    DeleteSelection();
    return;
  }

  ///
  /// send event to active cell
  ///
  const EditorCell *activeCell = GetActiveCell();
  wxString oldValue = activeCell->GetValue();
  int oldHeight = activeCell->GetHeight();

  switch (event.GetKeyCode()) {
  case WXK_LEFT:
    if (GetActiveCell()->CaretAtStart()) {
      GroupCell *newGroup = GetActiveCell()->GetGroup()->GetPrevious();
      while (newGroup && newGroup->GetMaxDrop() == 0)
        newGroup = newGroup->GetPrevious();
      SetHCaret(newGroup);
      return;
    } else
      GetActiveCell()->ProcessEvent(event);
    break;
  case WXK_RIGHT:
    if (GetActiveCell()->CaretAtEnd()) {
      GroupCell *newGroup = GetActiveCell()->GetGroup();
      while (newGroup && newGroup->GetNext() &&
             newGroup->GetNext()->GetMaxDrop() == 0)
        newGroup = newGroup->GetNext();
      SetHCaret(newGroup);
      return;
    } else
      GetActiveCell()->ProcessEvent(event);
    break;
  default: {
    GetActiveCell()->ProcessEvent(event);
  }
  }

  // Update title and toolbar in order to reflect the "unsaved" state of the
  // worksheet.
  // cppcheck-suppress knownConditionTrueFalse
  if (IsSaved() && activeCell->GetValue() != oldValue) {
    SetSaved(false);
    RequestRedraw();
  }
  // The keypress might have moved the cursor off-screen.
  ScrollToCaret();

  m_blinkDisplayCaret = true;

  if (activeCell->IsDirty()) {
    SetSaved(false);

    //   int fontsize = m_configuration->GetDefaultFontSize();
    auto fontsize = m_configuration->GetDefaultFontSize();

    GetActiveCell()->RecalculateTracked(std::max(fontsize, MC_MIN_SIZE));

    if (oldHeight != GetActiveCell()->GetHeight()) {
      GetActiveCell()->GetGroup()->InputHeightChanged();
      AdjustSize();
      ScrollToCaret();
    }

    RequestRedraw(GetActiveCell()->GetGroup());
    RedrawIfRequested();
    fullyRedrawn = true;

    if (GetActiveCell()->GetWidth() + GetActiveCell()->GetCurrentPoint().x >=
        GetClientSize().GetWidth() - m_configuration->GetCellBracketWidth() -
            m_configuration->GetBaseIndent())
      needRecalculate = true;
  }

  /// If we need to recalculate then refresh the window
  if (needRecalculate) {
    GroupCell *group = GetActiveCell()->GetGroup();
    group->ResetSize_Recursively();
    if (GetActiveCell()->CheckChanges() &&
        (group->GetGroupType() == GC_TYPE_CODE) &&
        (GetActiveCell() == group->GetEditable()))
      group->ResetInputLabel();
    //    RequestRecalculation(group, false);
    RequestRedraw(group);
    RedrawIfRequested();
  } else {
    if (GetActiveCell()->IsSelectionChanged()) {
      RequestRedraw(GetActiveCell()->GetGroup());
    }
    /// Otherwise refresh only the active cell
    else {
      wxRect rect;
      bool labelReset = false;
      if (GetActiveCell()->CheckChanges()) {
        GroupCell *group = GetActiveCell()->GetGroup();
        if ((group->GetGroupType() == GC_TYPE_CODE) &&
            (GetActiveCell() == group->GetEditable())) {
          group->ResetInputLabel();
          labelReset = true;
        }
        rect = group->GetRect();
        rect.width = GetVirtualSize().x;
      } else {
        rect = GetActiveCell()->GetRect();
        rect.width = GetVirtualSize().x;
      }
      rect.x -= m_configuration->GetCursorWidth() / 2;
      // A content keypress already triggered a full redraw of the group in the
      // IsDirty() path above. Repeating this partial row repaint then produced a
      // second, separate paint frame -- and when it was deferred (no immediate
      // RedrawIfRequested) it fired on a later event such as the caret-blink
      // timer, clearing and re-drawing the row out of step with the keypress.
      // That detached frame is what made short Text/Title cells' text blink in
      // sync with the cursor. So skip this repaint when the group was already
      // fully redrawn, unless a code cell's input label was just reset here
      // (which changed after that redraw and must be repainted).
      if (!fullyRedrawn || labelReset) {
        RequestRedraw(rect);
        RedrawIfRequested();
      }
    }
  }

  if (GetActiveCell()) {
    if (IsLesserGCType(GC_TYPE_TEXT,
                       GetActiveCell()->GetGroup()->GetGroupType()))
      UpdateTableOfContents();
  }
}

void Worksheet::SelectWithChar(int ccode) {
  ScrolledAwayFromEvaluation();
  // start making a selection
  // GetHCaretCursor().SelectionStart() is the first group selected
  // GetHCaretCursor().SelectionEnd() is tle last group selected
  // we always move GetHCaretCursor().Position()

  // Something inside a cell's output is selected: neither cursor is active,
  // and the horizontal cursor's position is whatever it was before, often
  // nothing, which used to make the selection start at the top of the
  // worksheet. Start from the cell the output belongs to instead, as
  // Shift+Up/Down at the edge of its input would (GH #2382).
  if ((!GetHCaretCursor().SelectionStart() || !GetHCaretCursor().SelectionEnd()) &&
      SelectWholeCellsFromOutput(ccode)) {
    RequestRedraw();
    return;
  }

  if (!GetHCaretCursor().SelectionStart() || !GetHCaretCursor().SelectionEnd()) {
    if (GetHCaretCursor().Position())
      GetHCaretCursor().SetSelectionAnchors(GetHCaretCursor().Position(), GetHCaretCursor().Position());
    else
      GetHCaretCursor().SetSelectionAnchors(GetTree(), GetTree());

    if (!GetHCaretCursor().SelectionStart())
      return;

    if (ccode == WXK_DOWN && GetHCaretCursor().Position() &&
        GetHCaretCursor().SelectionStart()->GetNext()) {
      GetHCaretCursor().SetSelectionAnchors(GetHCaretCursor().SelectionStart()->GetNext(), GetHCaretCursor().SelectionStart()->GetNext());
      while (GetHCaretCursor().SelectionStart() &&
             GetHCaretCursor().SelectionStart()->GetMaxDrop() == 0 &&
             GetHCaretCursor().SelectionStart()->GetNext())
        GetHCaretCursor().SetSelectionAnchors(GetHCaretCursor().SelectionStart()->GetNext(), GetHCaretCursor().SelectionStart()->GetNext());
    }
  } else if (ccode == WXK_UP) {
    if (KeyboardSelectionStart() &&
        GetHCaretCursor().SelectionEnd() ==
        KeyboardSelectionStart()->GetGroup()->GetNext()) {
      // We are in the cell the selection started in
      SetActiveCell(KeyboardSelectionStart());
      ClearSelection();
      KeyboardSelectionStart()->ReturnToSelectionFromBot();
      GetHCaretCursor().SetSelectionAnchors(nullptr, nullptr);
    } else {
      // extend / shorten up selection
      GroupCell *prev = GetHCaretCursor().SelectionEnd()->GetPrevious();
      while (prev && prev->GetMaxDrop() == 0)
        prev = prev->GetPrevious();

      if (prev) {
        if ((GetHCaretCursor().Position()) &&
            GetHCaretCursor().Position()->GetNext() == GetHCaretCursor().SelectionEnd())
          GetHCaretCursor().SetSelectionStart(prev);
        GetHCaretCursor().SetSelectionEnd(prev);
      }
      if (GetHCaretCursor().SelectionEnd())
        ScheduleScrollToCell(GetHCaretCursor().SelectionEnd(), false);
    }
  } else {
    // We arrive here on WXK_DOWN.
    if (KeyboardSelectionStart() &&
        GetHCaretCursor().SelectionEnd() ==
        KeyboardSelectionStart()->GetGroup()->GetPrevious()) {
      // We are in the cell the selection started in
      SetActiveCell(KeyboardSelectionStart());
      ClearSelection();
      GetHCaretCursor().SetSelectionAnchors(nullptr, nullptr);
      KeyboardSelectionStart()->ReturnToSelectionFromTop();
    } else {
      // extend/shorten down selection
      GroupCell *nxt = GetHCaretCursor().SelectionEnd()->GetNext();
      while (nxt && nxt->GetMaxDrop() == 0)
        nxt = nxt->GetNext();

      if (nxt) {
        if (GetHCaretCursor().Position() == GetHCaretCursor().SelectionEnd())
          GetHCaretCursor().SetSelectionStart(nxt);
        GetHCaretCursor().SetSelectionEnd(nxt);
      }
      if (GetHCaretCursor().SelectionEnd())
        ScheduleScrollToCell(GetHCaretCursor().SelectionEnd(), false);
    }
  }

  if (GetHCaretCursor().SelectionStart() && GetHCaretCursor().SelectionEnd()) {
    // GetHCaretCursor().SelectionStart() can be above or below GetHCaretCursor().SelectionEnd()
    if (GetHCaretCursor().SelectionStart()->GetCurrentY() <
        GetHCaretCursor().SelectionEnd()->GetCurrentY()) {
      SetSelection(GetHCaretCursor().SelectionStart(), GetHCaretCursor().SelectionEnd());
    } else {
      SetSelection(GetHCaretCursor().SelectionEnd(), GetHCaretCursor().SelectionStart());
    }
  }
  RequestRedraw();
}

bool Worksheet::SelectWholeCellsFromOutput(int ccode) {
  if ((ccode != WXK_UP) && (ccode != WXK_DOWN))
    return false;
  const Cell *start = GetDocumentCellPointers().GetSelectionStart();
  if (!start || (start->GetType() == MC_TYPE_GROUP))
    return false;
  GroupCell *group = start->GetGroup();
  if (!group || !GetTree() || !GetTree()->Contains(group))
    return false;

  // Like from the input: the cell itself and its visible neighbour
  GroupCell *neighbour = group;
  if (ccode == WXK_DOWN) {
    for (GroupCell *next = group->GetNext(); next; next = next->GetNext())
      if (next->GetMaxDrop() != 0) {
        neighbour = next;
        break;
      }
  } else {
    for (GroupCell *prev = group->GetPrevious(); prev; prev = prev->GetPrevious())
      if (prev->GetMaxDrop() != 0) {
        neighbour = prev;
        break;
      }
  }

  GetViewCellPointers().ResetKeyboardSelectionStart();
  m_outputRunAnchor = nullptr;
  // SelectionStart() is where the gesture began, SelectionEnd() the end that
  // further Shift+Up/Down presses move.
  GetHCaretCursor().SetPosition((ccode == WXK_DOWN) ? group : neighbour);
  GetHCaretCursor().SetSelectionAnchors(group, neighbour);
  if (ccode == WXK_DOWN)
    SetSelection(group, neighbour);
  else
    SetSelection(neighbour, group);
  ScheduleScrollToCell(neighbour, false);
  return true;
}

void Worksheet::SelectEditable(EditorCell *editor, bool up) {
  if (editor && (m_configuration->ShowCodeCells() ||
                 editor->GetType() != MC_TYPE_INPUT)) {
    SetActiveCell(editor);
    GetHCaretCursor().Deactivate();

    if (up)
      editor->CaretToStart();
    else
      editor->CaretToEnd();

    if (editor->GetWidth() == -1)
      RequestRecalculation(editor->GetGroup());

    ScrollToCaret();
  } else { // can't get editor... jump over to the next cell..
    if (up) {
      if (!GetHCaretCursor().Position())
        SetHCaret(GetTree());
      else {
        if (GetHCaretCursor().Position()->GetNext())
          SetHCaret(GetHCaretCursor().Position()->GetNext());
        else
          SetHCaret(GetLastCellInWorksheet());
      }
    } else if (GetHCaretCursor().Position())
      SetHCaret(GetHCaretCursor().Position()->GetPrevious());
  }
  RequestRedraw();
}

void Worksheet::OnCharNoActive(wxKeyEvent &event) {
  int ccode = event.GetKeyCode();

  // Up and Down step through the results of a cell's output (GH #2382)
  if (!event.ShiftDown() && !event.CmdDown() && !event.AltDown() &&
      StepOutputResult(ccode)) {
    ScrolledAwayFromEvaluation();
    return;
  }

  // With a block of a matrix's entries selected, Shift+arrow keys grow or
  // shrink the block instead (GH #2370).
  if (event.ShiftDown() && !event.CmdDown() && !event.AltDown() &&
      StepSelectedMatrixBlock(ccode))
    return;

  // Enter, Escape and the arrow keys walk through the parts of a selected
  // expression (GH #2382)
  if (!event.CmdDown() && !event.AltDown() &&
      NavigateOutput(ccode, event.ShiftDown())) {
    ScrolledAwayFromEvaluation();
    return;
  }

  // If Shift is down we are selecting with WXK_UP and WXK_DOWN
  if (event.ShiftDown() && (ccode == WXK_UP || ccode == WXK_DOWN)) {
    SelectWithChar(ccode);
    return;
  }

  GetViewCellPointers().ResetKeyboardSelectionStart();

  if (GetDocumentCellPointers().GetSelectionStart() &&
      GetDocumentCellPointers().GetSelectionStart()->GetType() == MC_TYPE_SLIDE &&
      ccode == WXK_SPACE) {
    GetDocumentCellPointers().GetSelectionStart().CastAs<AnimationCell *>()->AnimationRunning(
                                                                                !GetDocumentCellPointers().GetSelectionStart().CastAs<AnimationCell *>()
                                                                                ->AnimationRunning());
    return;
  }

  // Remove selection with shift+WXK_UP/WXK_DOWN
  GetHCaretCursor().SetSelectionAnchors(nullptr, nullptr);

  switch (ccode) {
  case WXK_PAGEUP:
    {
      wxPoint topleft;
      int width;
      int height;
      CalcUnscrolledPosition(0, 0, &topleft.x, &topleft.y);
      GroupCell *CellToScrollTo = GetLastCellInWorksheet();

      GetClientSize(&width, &height);

      // Scroll as many cells as are needed to make sure that
      // the new cell is the upmost cell that begins on the new page.
      while (CellToScrollTo) {
        CellToScrollTo = CellToScrollTo->GetPrevious();

        if (CellToScrollTo &&
            CellToScrollTo->GetRect().GetTop() < (topleft.y - height))
          break;
      }
      // We want to put the cursor in the space above the cell we found.
      if (CellToScrollTo)
        CellToScrollTo = CellToScrollTo->GetPrevious();

      ScrolledAwayFromEvaluation();
      SetHCaret(CellToScrollTo);
      break;
    }
  case WXK_PAGEDOWN: {
    wxPoint topleft;
    int width;
    int height;
    CalcUnscrolledPosition(0, 0, &topleft.x, &topleft.y);
    GroupCell *CellToScrollTo = GetTree();
    GetClientSize(&width, &height);

    // Make sure we scroll at least one cell
    if (CellToScrollTo)
      CellToScrollTo = CellToScrollTo->GetNext();

    // Now scroll far enough that the bottom of the cell we reach is the last
    // bottom of a cell on the new page.
    while (CellToScrollTo && CellToScrollTo != GetLastCellInWorksheet()) {
      if (CellToScrollTo->GetRect().GetBottom() > topleft.y + 2 * height)
        break;
      else
        CellToScrollTo = CellToScrollTo->GetNext();
    }
    SetHCaret(CellToScrollTo);
    ScrollToCaret();
    ScrolledAwayFromEvaluation();
    break;
  }
    // These are ignored
  case WXK_WINDOWS_LEFT:
  case WXK_WINDOWS_RIGHT:
  case WXK_WINDOWS_MENU:
  case WXK_COMMAND:
  case WXK_START:
    event.Skip();
    break;

  case WXK_HOME:
    // Returning to the beginning of the worksheet on pressing POS1 isn't what
    // one would expect from an ordinary editor so we ignore the key if it is.
    // pressed alone. But on pressing Ctrl+POS1 one would expect to end up at
    // the beginning of the document...

    if (event.CmdDown()) {
      GroupCell *oldCell = GetHCaret();
      SetHCaret(nullptr);
      if (GetTree())
        ScheduleScrollToCell(GetTree(), true);
      // Above the first cell there is nothing above to select.
      if (event.ShiftDown() && oldCell) {
        SetSelection(GetTree(), oldCell);
        GetHCaretCursor().SetSelectionStart(oldCell);
        GetHCaretCursor().SetSelectionEnd(GetTree());
      }
      ScrolledAwayFromEvaluation();
    }
    break;

  case WXK_END:
    // Jumping to the end of the worksheet on pressing End isn't what one
    // would expect from an ordinary editor so we ignore the key if it is.
    // pressed alone. But on pressing Ctrl+End one would expect to end up at the
    // end of the document...

    if (event.CmdDown()) {
      GroupCell *oldCell = GetHCaret();
      SetHCaret(GetLastCellInWorksheet());
      if (event.ShiftDown()) {
        // The first cell below the cursor. Above the first cell that is the
        // first one, and below the last one there is none.
        GroupCell *first = oldCell ? oldCell->GetNext() : GetTree();
        if (first) {
          SetSelection(first, GetLastCellInWorksheet());
          GetHCaretCursor().SetSelectionStart(first);
          GetHCaretCursor().SetSelectionEnd(GetLastCellInWorksheet());
        }
      }
      ScrolledAwayFromEvaluation();
    }
    break;

  case WXK_BACK:
    if (GetHCaretCursor().Position()) {
      SetSelection(GetHCaretCursor().Position());
      RequestRedraw();
      GetHCaretCursor().Deactivate();
      return;
    }
    break;

  case WXK_DELETE:
  case WXK_NUMPAD_DELETE:
    if (!GetHCaretCursor().Position()) {
      if (GetTree()) {
        SetSelection(GetTree());
        GetHCaretCursor().Deactivate();
        return;
      }
      ScrolledAwayFromEvaluation();
    } else if (GetHCaretCursor().Position()->GetNext()) {
      SetSelection(GetHCaretCursor().Position()->GetNext());
      GetHCaretCursor().Deactivate();
      return;
    }
    break;

  case WXK_UP:
  case WXK_LEFT:
    {
      AnimationCell * const animCell = GetSelectedAnimation();
      if (animCell != nullptr) {
        animCell->AnimationRunning(false);
        StepAnimation(-1);
        break;
      }
    }

    ScrolledAwayFromEvaluation(true);
    if (GetHCaretCursor().IsActive()) {
      if (GetDocumentCellPointers().GetSelectionStart()) {
        if (event.CmdDown()) {
          GroupCell *tmp =
            GetDocumentCellPointers().GetSelectionStart().CastAs<GroupCell *>();
          if (tmp->GetPrevious()) {
            do
              {
                tmp = tmp->GetPrevious();
              }
            while ((tmp->GetPrevious()) &&
                   ((tmp->GetGroupType() != GC_TYPE_TITLE) &&
                    (tmp->GetGroupType() != GC_TYPE_SECTION) &&
                    (tmp->GetGroupType() != GC_TYPE_SUBSECTION)));

            if (tmp->GetEditable())
              SetHCaret(tmp);
          } else {
            if (GetHCaretCursor().Position() && GetHCaretCursor().Position()->GetEditable())
              SelectEditable(tmp->GetEditable(), false);
          }
        } else
          SetHCaret(GetDocumentCellPointers().GetSelectionStart()->GetGroup()->GetPrevious());
      } else if (GetHCaretCursor().Position()) {
        if (event.CmdDown()) {
          GroupCell *tmp = GetHCaretCursor().Position();
          if (tmp->GetPrevious()) {
            do
              {
                tmp = tmp->GetPrevious();
              }
            while ((tmp->GetPrevious()) &&
                   ((tmp->GetGroupType() != GC_TYPE_TITLE) &&
                    (tmp->GetGroupType() != GC_TYPE_SECTION) &&
                    (tmp->GetGroupType() != GC_TYPE_SUBSECTION)));
            SetHCaret(tmp);
          } else if (tmp->GetEditable())
            SelectEditable(tmp->GetEditable(), false);
        } else {
          if (GetHCaretCursor().Position()->GetEditable())
            SelectEditable(GetHCaretCursor().Position()->GetEditable(), false);
        }
      }
      //      This allows to use WXK_UP in order to move the cursorup from the
      //      worksheet to the toolbar. But a down key doesn't go back from the
      //      toolbar to the worksheet this is more a nuisance than a feature.
      //        else
      //          event.Skip();
    } else if (GetDocumentCellPointers().GetSelectionStart())
      SetHCaret(GetDocumentCellPointers().GetSelectionStart()->GetGroup()->GetPrevious());
    else if (!ActivatePrevInput())
      event.Skip();
    break;

  case WXK_DOWN:
  case WXK_RIGHT:
    {
      AnimationCell * const animation = GetSelectedAnimation();
      if (animation != nullptr) {
        animation->AnimationRunning(false);
        StepAnimation(1);
        break;
      }
    }
    ScrolledAwayFromEvaluation(true);
    if (GetHCaretCursor().IsActive()) {
      if (GetDocumentCellPointers().GetSelectionEnd()) {
        if (event.CmdDown()) {
          GroupCell *tmp = GetDocumentCellPointers().GetSelectionEnd().CastAs<GroupCell *>();
          if (tmp->GetNext()) {
            do
              {
                tmp = tmp->GetNext();
              }
            while (tmp->GetNext() &&
                   (((tmp->GetGroupType() != GC_TYPE_TITLE) &&
                     (tmp->GetGroupType() != GC_TYPE_SECTION) &&
                     (tmp->GetGroupType() != GC_TYPE_SUBSECTION)) ||
                    (tmp->GetNext()->GetMaxDrop() == 0)));
            SetHCaret(tmp);
          } else {
            SelectEditable(tmp->GetEditable(), false);
          }
        } else
          SetHCaret(GetDocumentCellPointers().GetSelectionEnd().CastAs<GroupCell *>());

      } else if (GetHCaretCursor().Position() && GetHCaretCursor().Position()->GetNext()) {
        if (event.CmdDown()) {
          GroupCell *tmp = GetHCaretCursor().Position();
          if (tmp->GetNext()) {
            do
              {
                tmp = tmp->GetNext();
              }
            while (tmp->GetNext() &&
                   ((tmp->GetGroupType() != GC_TYPE_TITLE) &&
                    (tmp->GetGroupType() != GC_TYPE_SECTION) &&
                    (tmp->GetGroupType() != GC_TYPE_SUBSECTION) &&
                    (tmp->GetGroupType() != GC_TYPE_SUBSUBSECTION) &&
                    (tmp->GetGroupType() != GC_TYPE_HEADING5) &&
                    (tmp->GetGroupType() != GC_TYPE_HEADING6)));
            SetHCaret(tmp);
          } else
            SelectEditable(tmp->GetEditable(), false);
        } else
          SelectEditable(GetHCaretCursor().Position()->GetNext()->GetEditable(), true);
      } else if (GetTree() && !GetHCaretCursor().Position()) {
        SelectEditable(GetTree()->GetEditable(), true);
      }

    } else if (GetDocumentCellPointers().GetSelectionEnd())
      SetHCaret(GetDocumentCellPointers().GetSelectionEnd()->GetGroup());
    else if (!ActivateNextInput())
      event.Skip();
    break;

  case WXK_RETURN:
    ScrolledAwayFromEvaluation();
    if (!GetDocumentCellPointers().GetSelectionStart() || !GetDocumentCellPointers().GetSelectionEnd())
      OpenHCaret(wxEmptyString);
    else if (GetDocumentCellPointers().GetSelectionStart()->GetType() == MC_TYPE_GROUP) {
      // Whole cells are selected: their text, prompts and results included,
      // is no input for a new cell. Open an empty one below them instead.
      SetHCaret(GetDocumentCellPointers().GetSelectionEnd().CastAs<GroupCell *>());
      OpenHCaret(wxEmptyString);
    } else
      // Part of an output is selected: it becomes the new cell's input
      OpenHCaret(GetString());
    break;

    // ESCAPE is handled by the new cell
  case WXK_ESCAPE:
    OpenHCaret(wxEmptyString); // schedules a recalculation of the new cell
    RecalculateIfNeeded();
    RedrawIfRequested();
    if (GetActiveCell())
      Autocomplete(AutoComplete::esccommand);
    break;

    // keycodes which open hCaret with initial content
  default:
    wxChar tx(event.GetUnicodeKey());
    if ((tx == WXK_NONE) || (!wxIsprint(tx))) {
      event.Skip();
      return;
    } else {
      if (wxIsprint(tx))
        OpenHCaret(tx);
    }
  }

  RequestRedraw();
}

void Worksheet::ClearNotification() {
  // Called on every key press and mouse click, so only tell anyone if there
  // actually was a notification to clear.
  if (!m_notificationMessage)
    return;
  m_notificationMessage.reset();
  if (m_attentionCallback)
    m_attentionCallback(false);
}

void Worksheet::SetNotification(const wxString &message, int flags) {
  // In a --batch run nobody is there to be told, and on Windows a desktop
  // notification leaves a hidden window behind that outlives the worksheet
  // (see LastWindowExit.h).
  if (m_windowActive || LoggingMessageDialog::IsNonInteractive())
    return;

  m_notificationMessage.emplace(wxS("wxMaxima"), message, wxGetTopLevelParent(this), flags);
  m_notificationMessage->Show();
  if (m_attentionCallback)
    m_attentionCallback(true);
}
/*****
 * OnChar handles key events. If we have an active cell, sends the
 * event to the active cell, else moves the cursor between groups.
 */
void Worksheet::OnChar(wxKeyEvent &event) {
  /* Doing an unconditional event.Skip() here means that on any key that
     looks like navigation (up, down,...) the worksheet looses focus */
  UpdateControlsNeeded(true);
  BTextCtrl::ForgetLastActive();
  m_layout.RequestAdjustSize();
  // Alt+Up and Alt+Down are hotkeys. In order for the main application to
  // realize them they need to be passed to it using the event's Skip()
  // function.
  if (event.AltDown())
    event.Skip();

  if (m_autocompletePopup) {
    // We don't want autocompletion to be able to trigger another
    // autocompletion: On keypress Autocompletion processes the keypress and
    // issues another autocompletion that otherwise would result in an endless
    // loop.
    if (!((event.GetKeyCode() == WXK_TAB) && (event.AltDown())) &&
        !((event.GetKeyCode() == 'k') && (event.AltDown())) &&
        !((event.GetKeyCode() == 'K') && (event.AltDown())))
      m_autocompletePopup->OnChar(event);
    return;
  }

  GetViewCellPointers().ResetSearchStart();
#if defined __WXMSW__
  if (event.GetKeyCode() == WXK_NUMPAD_DECIMAL) {
    event.Skip();
    return;
  }
#endif

  // Skip all events that look like they might be hotkey invocations so they
  // are processed by the other recipients
  if (event.CmdDown() && !event.AltDown()) {
    if (!(event.GetKeyCode() == WXK_LEFT) &&
        !(event.GetKeyCode() == WXK_RIGHT) && !(event.GetKeyCode() == WXK_UP) &&
        !(event.GetKeyCode() == WXK_DOWN) &&
        !(event.GetKeyCode() == WXK_BACK) &&
        !(event.GetKeyCode() == WXK_NUMPAD_DELETE) &&
        !(event.GetKeyCode() == WXK_DELETE) &&
        !(event.GetKeyCode() == WXK_HOME) && !(event.GetKeyCode() == WXK_END))
      event.Skip();
  }

  // Forward cell creation hotkeys to the class wxMaxima
  if (event.CmdDown() && !event.AltDown()) {
    if ((event.GetKeyCode() == WXK_ESCAPE) ||
        (event.GetKeyCode() == wxS('1')) || (event.GetKeyCode() == wxS('2')) ||
        (event.GetKeyCode() == wxS('3')) || (event.GetKeyCode() == wxS('4')) ||
        (event.GetKeyCode() == wxS('5')) || (event.GetKeyCode() == wxS('+')) ||
        (event.GetKeyCode() == wxS('-')) || (event.GetKeyCode() == wxS('m')) ||
        (event.GetKeyCode() == wxS('\n')) ||
        (event.GetKeyCode() == WXK_RETURN)) {
      event.Skip();
      return;
    }
  }

  // If the find dialogue is open we use the ESC key as a hotkey that closes
  // the dialogue. If it isn't it is used as part of the shortcuts for
  // entering unicode characters instead.
  if (FindReplaceDialog *dialog = GetFindDialog();
      dialog && (event.GetKeyCode() == WXK_ESCAPE)) {
    dialog->Destroy();
    return;
  }

  if (GetActiveCell()) {
    if (event.GetKeyCode() != WXK_ESCAPE)
      OnCharInActive(event);
    else
      Autocomplete(AutoComplete::esccommand);
  } else
    OnCharNoActive(event);
}

// GroupCellWidthWithMargins(), GetMaxPoint() and AdjustSize() moved to
// WorksheetLayout (WorksheetLayout.cpp); Worksheet.h keeps inline forwarders.

/***
 * Support for selecting cells outside display
 */
void Worksheet::OnMouseExit(wxMouseEvent &event) {
  event.Skip();
  m_mouseOutside = true;
  if (m_leftDown) {
    m_mousePoint.x = event.GetX();
    m_mousePoint.y = event.GetY();
    m_timer.Start(200, true);
  }

  // If only the bracket of the cell under the mouse pointer is shown perhaps it
  // is logical to stop displaying it if the mouse pointer is outside the
  // window. If this isn't the case I'm not against the following block being
  // deleted.
  if (m_configuration->HideBrackets()) {
    if (GetTree())
      GetTree()->CellUnderPointer(nullptr);
    RequestRedraw();
  }
}

void Worksheet::OnZoom(wxZoomGestureEvent &event) {
  if (event.IsGestureStart())
    m_zoomAtGestureStart = m_configuration->GetZoomFactor();

  SetZoomFactor(m_zoomAtGestureStart * pow(event.GetZoomFactor(), .2));
}

void Worksheet::OnMouseEnter(wxMouseEvent &WXUNUSED(event)) {
  m_mouseOutside = false;
}

void Worksheet::StepAnimation(int change) {
  if (GetSelectionStart() && GetSelectionStart() == GetSelectionEnd() &&
      GetSelectionStart()->GetType() == MC_TYPE_SLIDE) {
    AnimationCell *tmp =
      GetDocumentCellPointers().GetSelectionStart().CastAs<AnimationCell *>();
    int pos = tmp->GetDisplayedIndex() + change;

    if (change != 0) {
      // Change the bitmap
      if (pos < 0)
        pos = tmp->Length() - 1;
      if (pos >= tmp->Length())
        pos = 0;
      tmp->SetDisplayedIndex(pos);

      // Refresh the displayed bitmap
      wxRect rect = GetDocumentCellPointers().GetSelectionStart()->GetRect();
      RequestRedraw(rect);

      // Set the slider to its new value
      if (m_mainToolBar && m_mainToolBar->m_plotSlider)
        m_mainToolBar->m_plotSlider->SetValue(tmp->GetDisplayedIndex());
    }
  }
}

void Worksheet::OnTimer(wxTimerEvent &event) {
  switch (event.GetId()) {
  case DISPLAY_TIMEOUT_ID: {
    RedrawIfRequested();
    break;
  }
  case TIMER_ID: {
    if (!m_leftDown || !m_mouseOutside)
      return;
    int dx = 0, dy = 0;
    int currX, currY;

    wxSize size = GetClientSize();
    CalcUnscrolledPosition(0, 0, &currX, &currY);

    const int scrollUnit = m_layout.GetScrollUnit();
    if (m_mousePoint.x <= 0)
      dx = -scrollUnit;
    else if (m_mousePoint.x >= size.GetWidth())
      dx = scrollUnit;
    if (m_mousePoint.y <= 0)
      dy = -scrollUnit;
    else if (m_mousePoint.y >= size.GetHeight())
      dy = scrollUnit;
    Scroll((currX + dx * 2) / scrollUnit, (currY + dy * 2) / scrollUnit);
    m_timer.Start(50, true);
  } break;
  case CARET_TIMER_ID: {
    int virtualsize_x;
    int virtualsize_y;
    GetVirtualSize(&virtualsize_x, &virtualsize_y);

    if (m_blinkDisplayCaret && !m_steadyCaret) {
      wxRect rect;

      if (GetActiveCell()) {
        rect = GetActiveCell()->GetRect();
        GetActiveCell()->SwitchCaretDisplay();
      } else {
        m_hCaretBlinkVisible = !m_hCaretBlinkVisible;
        if (!GetHCaretCursor().Position()) {
          rect.SetTop(0);
          rect.SetBottom(m_configuration->GetGroupSkip());
        } else {
          rect = GetHCaretCursor().Position()->GetRect();
          int caretY =
            static_cast<int>(m_configuration->GetGroupSkip()) / 2 + rect.GetBottom() + 1;
          rect.SetTop(caretY - m_configuration->GetCursorWidth() / 2);
          rect.SetBottom(caretY + (m_configuration->GetCursorWidth() + 1) / 2);
        }
      }
      rect.SetLeft(0);
      rect.SetRight(virtualsize_x + m_configuration->Scale_Px(10));
      RequestRedraw(rect);
    }

    // We only blink the cursor if we have the focus => If we loose the focus
    // we can save batteries by not waking up the CPU unnecessarily.
    if (m_hasFocus) {
      int blinktime = wxCaret::GetBlinkTime();
      if (blinktime < 200)
        blinktime = 200;
      m_caretTimer.StartOnce(blinktime);
    }
  } break;
  default: {
    // Determine if the timer that has expired belongs to a slide show cell.
    Cell *const cell = GetViewCellPointers().GetCellForTimerId(event.GetId());
    AnimationCell *const animation = dynamic_cast<AnimationCell * const>(cell);
    if (animation) {
      int pos = animation->GetDisplayedIndex() + 1;

      if (pos >= animation->Length())
        pos = 0;
      animation->SetDisplayedIndex(pos);

      // Refresh the displayed bitmap
      if (!m_configuration->ClipToDrawRegion())
        animation->ReloadTimer();
      else {
        wxRect rect = animation->GetRect();
        RequestRedraw(rect);
      }

      if (m_mainToolBar && GetSelectionStart() == animation) {
        m_mainToolBar->UpdateSlider(animation);
      }
    }
    break;
  }
  }
}

void Worksheet::RequestRedraw(wxRect rect) {
  // If a cell has been wider the last time it was drawn we need to clear the screen to the right end of the viewport
  if(rect.GetRight() > m_configuration->GetIndent() + m_configuration->GetCellBracketWidth())
    rect.SetRight(std::max(rect.GetRight(), m_configuration->GetVisibleRegion().GetRight()));
  if (!m_regionToRefresh.Union(rect))
    m_regionToRefresh = wxRegion(rect);
}

/***
 * Destroy the tree
 */
void Worksheet::DestroyTree() {
  GetHCaretCursor().Deactivate();
  SetHCaret(nullptr);
  TreeUndo_ClearUndoActionList();
  TreeUndo_ClearRedoActionList();
  TreeOwner().reset();
  LastCache() = nullptr;
}

std::unique_ptr<GroupCell> Worksheet::CopyTree() const {
  return GetTree() ? GetTree()->CopyList() : nullptr;
}

bool Worksheet::CopyBitmap() const {
  BitmapOut bitmap(&m_configuration, CopySelection());
  bool retval = bitmap.ToClipboard();
  return retval;
}

bool Worksheet::CopyAnimation() const {
  AnimationCell * const animation = GetSelectedAnimation();
  if (animation != nullptr)
    return animation->CopyAnimationToClipboard();
  else
    return false;
}

bool Worksheet::CopySVG() const {
  Svgout svg(&m_configuration, CopySelection());
  bool retval = svg.ToClipboard();
  return retval;
}

#if wxUSE_ENH_METAFILE
bool Worksheet::CopyEMF() const {
  Emfout emf(&m_configuration, CopySelection());
  bool retval = emf.ToClipboard();
  return retval;
}
#endif

bool Worksheet::CopyRTF() const {
  if (!HasCellsSelected())
    return false;

  wxASSERT_MSG(!wxTheClipboard->IsOpened(),
               _("Bug: The clipboard is already opened"));
  if (!wxTheClipboard->Open())
    return false;

  wxDataObjectComposite *data = new wxDataObjectComposite;

  wxString rtf = RTFStart();
  if (MatrixEntriesSelected())
    // The entries of a matrix are selected: copy them, or the selected block
    // of them, the same way Copy() puts them into its RTF flavour.
    rtf += SelectionRTFBody(CopySelection().get(), true);
  else {
    const GroupCell *end = GetDocumentCellPointers().GetSelectionEnd()->GetGroup();

    for (auto &tmp : OnList(GetDocumentCellPointers().GetSelectionStart()->GetGroup())) {
      rtf += tmp.ToRTF();
      if (&tmp == end)
        break;
    }
    rtf += wxS("\\par");
  }

  rtf += RTFEnd();

  data->Add(new RtfDataObject(rtf));
  data->Add(new RtfDataObject2(rtf));
  data->Add(new RtfDataObject3(rtf), true);

  wxTheClipboard->SetData(data);
  wxTheClipboard->Close();
  return true;
}

wxString Worksheet::SelectionToSelfContainedHTML() const {
  const Cell *selStart = GetDocumentCellPointers().GetSelectionStart();
  if (!selStart)
    return {};
  // Part of a cell's output -- a sub-expression, a result, a block of a
  // matrix's entries -- is copied as just that, the way the image and SVG
  // flavours copy it. Only a selection of whole cells copies whole cells.
  if (selStart->GetType() != MC_TYPE_GROUP) {
    auto cells = CopySelection();
    return WorksheetExport::OutputToSelfContainedHTML(cells.get(),
                                                      m_configuration);
  }
  GroupCell *start = GetDocumentCellPointers().GetSelectionStart()->GetGroup();
  GroupCell *end = GetDocumentCellPointers().GetSelectionEnd()->GetGroup();
  return WorksheetExport::SelectionToSelfContainedHTML(start, end,
                                                       m_configuration);
}

bool Worksheet::CopyHTML() const {
  if (!HasCellsSelected())
    return false;

  wxASSERT_MSG(!wxTheClipboard->IsOpened(),
               _("Bug: The clipboard is already opened"));
  if (!wxTheClipboard->Open())
    return false;

  const wxString html = SelectionToSelfContainedHTML();

  wxDataObjectComposite *data = new wxDataObjectComposite;
  // The \0 tries to work around a strange bug in wxWidgets that sometimes
  // makes string endings disappear -- see the identical workaround for
  // wxHTMLDataObject in CopyMathML().
  data->Add(new wxHTMLDataObject(html + wxS('\0')), true);
  data->Add(new wxm::ClipboardTextDataObject(html));

  wxTheClipboard->SetData(data);
  wxTheClipboard->Close();
  return true;
}

wxSize Worksheet::CopyToFile(const wxString &file) const {
  if (GetDocumentCellPointers().GetSelectionStart() &&
      GetDocumentCellPointers().GetSelectionStart() == GetDocumentCellPointers().GetSelectionEnd() &&
      (GetDocumentCellPointers().GetSelectionStart()->GetType() == MC_TYPE_IMAGE ||
       GetDocumentCellPointers().GetSelectionStart()->GetType() == MC_TYPE_SLIDE)) {
    return GetDocumentCellPointers().GetSelectionStart().CastAs<ImgCellBase *>()->ToImageFile(
                                                                                file);
  } else {
    BitmapOut output(&m_configuration, CopySelection());
    wxSize retval = output.ToFile(file);
    return retval;
  }
}

wxSize Worksheet::CopyToFile(const wxString &file, Cell *start, Cell *end,
                             bool asData, double scale) const {
  return WorksheetExport::CopyToFile(file, start, end, asData, scale,
                                     &m_configuration);
}

//! Turn an output label like "(%o12)" into a file stem like "o12".
static wxString OutputFileStem(const wxString &label) {
  wxString stem;
  for (size_t i = 0; i < label.length(); ++i) {
    const wxChar c = label[i];
    if (wxIsalnum(c) || (c == wxS('_')) || (c == wxS('-')))
      stem += c;
  }
  // Keep the file name well within every filesystem's length limit even for a
  // pathologically long "label".
  if (stem.length() > 64)
    stem = stem.Left(64);
  return stem;
}

int Worksheet::ExportSelectionOutputToDir(const wxString &dir, bool svg) {
  Cell *const selStart = GetDocumentCellPointers().GetSelectionStart();
  Cell *const selEnd = GetDocumentCellPointers().GetSelectionEnd();
  if ((selStart == nullptr) || (selEnd == nullptr))
    return 0;

  // Render the cells at full size, exactly like the HTML exporter does.
  wxBusyCursor busy;
  m_configuration->ClipToDrawRegion(false);

  const wxString ext = svg ? wxS(".svg") : wxS(".png");
  std::vector<wxString> usedNames;
  int count = 0;
  int index = 0;

  const GroupCell *const lastGroup = selEnd->GetGroup();
  for (auto &group : OnList(selStart->GetGroup())) {
    Cell *const output = group.GetLabel();
    if (output != nullptr) {
      ++index;
      // Name the file after the (%oN)/(%iN) label when the output has one;
      // otherwise (a warning, an error, a bare string, an image) use a running
      // index. De-duplicate collisions below.
      wxString base;
      if ((output->GetTextStyle() == TS_LABEL) ||
          (output->GetTextStyle() == TS_USERLABEL))
        base = OutputFileStem(output->ToString());
      if (base.IsEmpty())
        base = wxString::Format(wxS("output_%d"), index);
      wxString name = base;
      for (int n = 2;
           std::ranges::find(usedNames, name) !=
             usedNames.end();
           ++n)
        name = base + wxString::Format(wxS("_%d"), n);
      usedNames.push_back(name);

      const wxString path = dir + wxS("/") + name + ext;
      if (svg) {
        Svgout out(&m_configuration, CopySelection(output, nullptr, false), path);
      } else {
        CopyToFile(path, output, nullptr, /*asData=*/true,
                   m_configuration->BitmapScale());
      }
      ++count;
    }
    if (&group == lastGroup)
      break;
  }

  m_configuration->ClipToDrawRegion(true);
  RequestRecalculation();
  return count;
}

WorksheetExport::OutputFileResult
Worksheet::ExportOutputToFile(GroupCell *group, const wxString &file,
                              double scale, bool labels, int width) {
  if ((group == nullptr) || !GetTree() || !GetTree()->Contains(group))
    return WorksheetExport::OutputFileResult::noOutput;
  if (scale <= 0) {
    switch (WorksheetExport::OutputFileFormatFor(file)) {
    case WorksheetExport::OutputFileFormat::png:
    case WorksheetExport::OutputFileFormat::jpeg:
    case WorksheetExport::OutputFileFormat::bmp:
    case WorksheetExport::OutputFileFormat::xpm:
      scale = m_configuration->BitmapScale();
      break;
    default:
      scale = 1;
    }
  }
  wxBusyCursor busy;
  // Render all of it, not only what is on screen, as the HTML export does.
  m_configuration->ClipToDrawRegion(false);
  const auto result =
    WorksheetExport::OutputToFile(group, file, scale, &m_configuration,
                                  labels, width);
  m_configuration->ClipToDrawRegion(true);
  RequestRecalculation();
  return result;
}

std::unique_ptr<Cell> Worksheet::CopySelection(bool asData) const {
  if (auto block = CopySelectedMatrixBlock())
    return block;
  return CopySelection(GetDocumentCellPointers().GetSelectionStart(),
                       GetDocumentCellPointers().GetSelectionEnd(), asData);
}

void Worksheet::TOCdnd(GroupCell *dndStart, GroupCell *dndEnd) {
  // GH #1524: this used to also require a pre-existing worksheet selection
  // (GetSelectionStart()/GetSelectionEnd() both non-null) before doing
  // anything -- but nothing above builds that selection; it's this function
  // itself that establishes one a few lines below, from dndStart. Since a
  // TOC-driven drag is normally started with no unrelated selection active
  // in the worksheet, that guard made the entire feature a silent no-op in
  // ordinary use.
  if (!dndStart)
    return;

  // We only update the table of contents when there is time => no guarantee
  // that the cell that was clicked at actually still is part of the tree.
  if (!GetTree() || !GetTree()->Contains(dndStart))
    return;
  if (dndEnd && !GetTree()->Contains(dndEnd))
    return;

  // Select the region that is to be moved: the dragged heading plus
  // everything "lesser" than it -- sub-headings and their own content --
  // stopping at the next heading of equal or higher rank (see
  // GroupCell::IsLesserGCType()). Always compare against dndStart's own
  // type, never a shifting one: comparing against whatever cell
  // SelectionEnd currently sits on (as this used to) meant that once
  // SelectionEnd had advanced onto dndStart's own plain-content cell, a
  // sub-heading right after it got compared against that content cell's
  // type instead of dndStart's -- IsLesserGCType() has no ordering relation
  // to a non-heading type, so the comparison always came out false and
  // silently cut the sub-heading (and its own content) loose from the
  // chapter being moved (GH #1524). This mirrors the (correct) reference
  // TableOfContents::OnDragStart() already uses for its own, separate
  // "how many TOC entries are being dragged" count.
  const GroupType dndStartType = dndStart->GetGroupType();
  GetDocumentCellPointers().SetSelectionStart(dndStart);
  GetDocumentCellPointers().SetSelectionEnd(GetDocumentCellPointers().GetSelectionStart());
  for (auto *next = dynamic_cast<GroupCell *>(GetDocumentCellPointers().GetSelectionEnd()->GetNext());
       next && next->IsLesserGCType(dndStartType);
       next = dynamic_cast<GroupCell *>(next->GetNext()))
    GetDocumentCellPointers().SetSelectionEnd(next);

  // Moving the region into itself would only delete it, and if Maxima is
  // working on one of its cells it can't be deleted from its old place.
  bool dropInsideRegion = false;
  for (const auto &cell : OnList(dndStart)) {
    if (&cell == dndEnd)
      dropInsideRegion = true;
    // get(): MSVC finds no operator== for a pointer and a CellPtr here
    if (&cell == GetDocumentCellPointers().GetSelectionEnd().get())
      break;
  }
  if (dropInsideRegion || !CanDeleteSelection())
    return;

  // Copy the region we want to move
  CellListBuilder<> copy;
  for (auto &src : OnList(GetDocumentCellPointers().GetSelectionStart().get())) {
    copy.Append(src.Copy(dynamic_cast<GroupCell *>(&src)));
    if (&src == GetDocumentCellPointers().GetSelectionEnd())
      break;
  }

  // Delete the region we just copied and tell the undo buffer that this
  // is only half of the action we want to perform
  DeleteSelection();
  TreeUndo_AppendAction();

  std::unique_ptr<Cell> copiedCells = std::move(copy);
  std::unique_ptr<GroupCell> copiedGroupCells =
    unique_cast<Cell, GroupCell>(std::move(copiedCells));
  // DeleteSelection and InsertGroupCells have both already scheduled a
  // recalculation targeted at their respective positions; the layout engine
  // merges them to the topmost one.
  InsertGroupCells(std::move(copiedGroupCells), dndEnd);
  RequestRedraw();
  UpdateTableOfContents();
  NumberSections();
}

std::unique_ptr<Cell> Worksheet::CopySelection(Cell *start, Cell *end,
                                               bool asData) const {
  return WorksheetExport::CopySelection(start, end, asData);
}

/***
 * Export content to a HTML file.
 */
bool Worksheet::ExportToHTML(const wxString &file) {
  // Show a busy cursor as long as we export.
  wxBusyCursor crs;
  bool ok = WorksheetExport::ExportToHTML(GetTree(), m_configuration, file,
                                          &GetViewCellPointers(), GetHCaret());
  // The exporter toggles the clip region; re-layout now that it is restored.
  RequestRecalculation();
  return ok;
}

void Worksheet::CodeCellVisibilityChanged() {
  // Move the cursor out of the currently active cell if we are about to
  // hide it
  if (GetActiveCell() && GetActiveCell()->GetType() == MC_TYPE_INPUT &&
      !m_configuration->ShowCodeCells())
    SetHCaret(GetActiveCell()->GetGroup());
  RequestRecalculation();
  ScrollToCaret();
}

/*! Export the file as TeX code
 */
bool Worksheet::ExportToTypst(const wxString &file) {
  wxBusyCursor crs;
  return WorksheetExport::ExportToTypst(GetTree(), m_configuration, file);
}

bool Worksheet::ExportToTeX(const wxString &file) {
  // Show a busy cursor as long as we export.
  wxBusyCursor crs;
  return WorksheetExport::ExportToTeX(GetTree(), m_configuration, file,
                                      &GetViewCellPointers(), GetHCaret());
}

bool Worksheet::ExportToPDF(const wxString &file, const PdfExport::Options &options) {
  wxBusyCursor crs;
  // Only copy the options (four strings' worth) if the title has to be filled in.
  if (!options.title.IsEmpty())
    return PdfExport(GetTree(), m_configuration, options).Write(file);
  PdfExport::Options titled = options;
  titled.title = PdfExport::DocumentTitle(GetTree(), wxFileName(file).GetName());
  return PdfExport(GetTree(), m_configuration, titled).Write(file);
}

void Worksheet::LoadSymbols() { m_autocomplete.LoadSymbols(); }

namespace {
/*! The unicode symbols wxMathML.lisp defines as Maxima aliases.

  Must match the list in wx-define-unicode-aliases (wxMathML.lisp): a
  symbol that is listed here but not there reaches Maxima untranslated.
*/
bool IsMaximaAlias(const wxString &token) {
  static const wxString aliases[] = {
    wxS("\u03C0"), // pi -> %pi
    wxS("\u2148"), // double-struck italic i -> %i
    wxS("\u2147"), // double-struck italic e -> %e
    wxS("\u221E"), // infinity -> inf
    wxS("\u2211"), // n-ary summation -> sum
    wxS("\u220F"), // n-ary product -> product
    wxS("\u222B"), // integral -> integrate
    wxS("\u221A"), // square root -> sqrt
    wxS("\u22C0"), // n-ary logical and -> and
    wxS("\u22C1"), // n-ary logical or -> or
    wxS("\u22BB"), // xor -> xor
    wxS("\u22BC"), // nand -> nand
    wxS("\u22BD"), // nor -> nor
    wxS("\u21D2"), // rightwards double arrow -> implies
    wxS("\u21D4"), // left right double arrow -> equiv
    wxS("\u00AC")  // not sign -> not
  };
  for (const auto &alias : aliases)
    if (token == alias)
      return true;
  return false;
}

bool IsWhitespaceToken(const MaximaTokenizer::Token &token) {
  wxString text = token.GetText();
  return text.Trim(true).Trim(false).IsEmpty();
}

/*! If a square root sign at tokens[sqrtPos] is followed by a simple argument,
  returns how many tokens (whitespace included) that argument occupies.

  A simple argument is a number (2, 2.5, 1e-3, ½, ∞) or a variable that is
  neither a function call nor subscripted by brackets. Anything else --
  an opening parenthesis in particular -- is left to Maxima, which treats
  the square root sign as the name of the sqrt function.
*/
std::size_t SimpleSqrtArgumentLength(const MaximaTokenizer::TokenList &tokens,
                                     std::size_t sqrtPos) {
  std::size_t pos = sqrtPos + 1;
  while ((pos < tokens.size()) && IsWhitespaceToken(tokens[pos]))
    pos++;
  if (pos >= tokens.size())
    return 0;
  const auto &first = tokens[pos];
  if (first.GetTextStyle() == TS_CODE_NUMBER) {
    // The superscripts are "number-like" to the tokenizer, but mean "^2"
    if ((first.GetText() == wxS("\u00B2")) || (first.GetText() == wxS("\u00B3")))
      return 0;
    pos++;
    // The tokenizer splits a decimal number at its point: 2.5 is "2" "." "5"
    while ((pos + 1 < tokens.size()) && (tokens[pos].GetText() == wxS(".")) &&
           (tokens[pos + 1].GetTextStyle() == TS_CODE_NUMBER))
      pos += 2;
    return pos - sqrtPos - 1;
  }
  if (first.GetTextStyle() == TS_CODE_VARIABLE) {
    std::size_t next = pos + 1;
    while ((next < tokens.size()) && IsWhitespaceToken(tokens[next]))
      next++;
    // a[1] is a subscripted variable, which a single token doesn't cover
    if ((next < tokens.size()) && (tokens[next].GetText() == wxS("[")))
      return 0;
    return pos - sqrtPos;
  }
  return 0;
}
} // namespace

wxString Worksheet::UnicodeToMaxima(wxString s, const Configuration *configuration) {
  s.Replace(wxS("\u2052"), "-"); // commercial minus sign
  s.Replace(wxS("\uFE63"), "-"); // unicode small minus sign
  s.Replace(wxS("\uFF0D"), "-"); // unicode big minus sign
  s.Replace(wxS("\uFF0B"), "+"); // unicode big plus
  s.Replace(wxS("\uFB29"), "+"); // hebrew alternate plus

  wxString retval;

  const auto tokens = MaximaTokenizer(s, configuration).PopTokens();
  for (std::size_t i = 0; i < tokens.size(); i++) {
    const auto &tokenString = tokens[i].GetText();
    switch (tokens[i].GetTextStyle()) {
    case TS_CODE_DEFAULT:
    case TS_CODE_OPERATOR:
    case TS_CODE_VARIABLE:
    case TS_CODE_FUNCTION:
    case TS_CODE_NUMBER:
      if (tokenString == wxS("\u221A")) {
        // Maxima knows the square root sign as an alias of sqrt, which makes
        // "√(x)" work. Wrap a simple argument in parenthesis, so "√x" and
        // "√2" work, too.
        std::size_t argLength = SimpleSqrtArgumentLength(tokens, i);
        if (argLength > 0) {
          retval += wxS(" \u221A(");
          for (std::size_t arg = i + 1; arg <= i + argLength; arg++)
            if (!IsWhitespaceToken(tokens[arg]))
              retval += tokens[arg].GetText();
          retval += wxS(") ");
          i += argLength;
          continue;
        }
      }
      // Maxima reads these symbols as letters, so they must not touch the
      // neighbouring names: "a⋀b" would be one name, "a ⋀ b" is "a and b".
      if (IsMaximaAlias(tokenString)) {
        retval += wxS(" ") + tokenString + wxS(" ");
        continue;
      }
      retval += tokenString;
      break;
    default:
      retval += tokenString;
    }
  }

  // Unlike UnicodeOperatorsToAscii() this also replaces them in strings, as
  // it always has.
  for (const auto &[from, to] : wxm::UnicodeOperatorReplacements())
    retval.Replace(from, to);
  return retval;
}

bool Worksheet::ExportToMAC(const wxString &file) {
  bool wasSaved = IsSaved();

  // Show a busy cursor as long as we export or save.
  wxBusyCursor crs;
  // Don't update the worksheet whilst exporting
  //  wxWindowUpdateLocker noUpdates(this);

  bool wxm;

  if (file.Lower().EndsWith(wxS(".wxm")))
    wxm = true;
  else
    wxm = false;

  wxTextFile backupfile(file + wxS("~"));
  if (backupfile.Exists()) {
    if (!backupfile.Open())
      return false;
    backupfile.Clear();
  } else if (!backupfile.Create())
    return false;

  if (wxm) {
    WorksheetExport::AddLineToFile(backupfile, Format::WXMFirstLine);
    WorksheetExport::AddLineToFile(backupfile, Format::CreatedWithLine);
  }

  bool fixReorderedIndices = m_configuration->FixReorderedIndices();
  std::vector<int> cellMap;
  if (fixReorderedIndices) {
    int cellIndex = 1;
    WorksheetExport::CalculateReorderedCellIndices(GetTree(), cellIndex, cellMap);
  }
  WorksheetExport::ExportToMAC(backupfile, GetTree(), wxm, cellMap, fixReorderedIndices);

  WorksheetExport::AddLineToFile(backupfile, wxEmptyString);
  if (wxm) {
    WorksheetExport::AddLineToFile(backupfile, Format::EndOfFileComment);
    WorksheetExport::AddLineToFile(backupfile, Format::EndOfFileString);
  }

  // Try to save the file.
  bool done = backupfile.Write(wxTextFileType_None);
  // Even if that failed we should perhaps still issue a Close() .
  if (!backupfile.Close())
    return false;
  if (!done)
    return false;

  {
    // If we succeeded in saving the backup file we now can overwrite the Real
    // Thing.
    done = wxRenameFile(file + wxS("~"), file, true);
    if (!done) {
      wxSleep(1);
      done = wxRenameFile(file + wxS("~"), file, true);
    }
  }
  if (!done) {
    wxSleep(1);
    if (!wxRenameFile(file + wxS("~"), file, true))
      {
        m_unsavedDocuments.AddDocument(file + wxS("~"));
        return false;
      }
  }

  if (wxm)
    SetSaved(true);
  else
    SetSaved(wasSaved);
  return true;
}

void Worksheet::OnDoubleClick(wxMouseEvent &event) {
  event.Skip();
  BTextCtrl::ForgetLastActive();
  m_updateControls = true;
  // No more track the mouse when it is outside the worksheet
  if (HasCapture())
    ReleaseMouse();

  // Double-clicking a matrix the worksheet only shows part of opens a viewer
  // showing all of it (GH #2344).
  if (!GetActiveCell() && OpenMatrixViewerAt(event.GetPosition()))
    return;
  // Double-clicking an attached file opens it.
  if (!GetActiveCell() && OpenAttachmentAt(event.GetPosition()))
    return;
  // Double-clicking a plot or image shows it as large as the screen allows.
  if (!GetActiveCell() && OpenPlotViewerAt(event.GetPosition()))
    return;

  if (GetActiveCell())
    GetActiveCell()->SelectWordUnderCaret();
  else if (GetDocumentCellPointers().GetSelectionStart()) {
    // FIXME This code path can never get activated, because
    // OnMouseLeftDown clears the selection.
    const GroupCell *parent = GetDocumentCellPointers().GetSelectionStart()->GetGroup();
    auto const [first, last] = parent->GetCellsInOutput();
    GetDocumentCellPointers().SetSelectionStart(first);
    GetDocumentCellPointers().SetSelectionEnd(last);
  }

  RequestRedraw();
  // Re-calculate the table of contents
  UpdateTableOfContents();
}

bool Worksheet::OpenMatrixViewerAt(wxPoint position) {
  wxPoint point;
  CalcUnscrolledPosition(position.x, position.y, &point.x, &point.y);
  for (GroupCell &group : OnList(GetTree())) {
    if (point.y < group.GetRect().GetTop())
      break;
    if (point.y > group.GetRect().GetBottom())
      continue;
    MatrCell *matrix = MatrixViewer::PartiallyShownMatrixAt(&group, point);
    if (!matrix)
      return false;
    // A top-level window of its own, so it can be moved next to the worksheet
    // and kept open; it closes with the main window.
    auto *viewer = new MatrixViewer(wxGetTopLevelParent(this), *matrix,
                                    m_configuration);
    viewer->Show();
    return true;
  }
  return false;
}

bool Worksheet::OpenPlotViewerAt(wxPoint position) {
  wxPoint point;
  CalcUnscrolledPosition(position.x, position.y, &point.x, &point.y);
  for (GroupCell &group : OnList(GetTree())) {
    if (point.y < group.GetRect().GetTop())
      break;
    if (point.y > group.GetRect().GetBottom())
      continue;
    const ImgCellBase *image = PlotViewer::ImageAt(&group, point);
    if (!image)
      return false;
    OpenPlotViewer(*image);
    return true;
  }
  return false;
}

void Worksheet::OpenPlotViewer(const ImgCellBase &image) {
  // A top-level window of its own, as the matrix viewer is: it can be kept
  // open next to the worksheet, and closes with the main window.
  auto *viewer = new PlotViewer(wxGetTopLevelParent(this), image, m_configuration);
  viewer->Show();
}

bool Worksheet::OpenAttachmentAt(wxPoint position) {
  wxPoint point;
  CalcUnscrolledPosition(position.x, position.y, &point.x, &point.y);
  for (const GroupCell &group : OnList(GetTree())) {
    if (point.y < group.GetRect().GetTop())
      break;
    const AttachmentCell *attachment = group.GetAttachment();
    if (attachment && attachment->ContainsPoint(point)) {
      attachment->Open(GetCurrentFile());
      return true;
    }
  }
  return false;
}

AttachmentCell *Worksheet::GetSelectedAttachment() const {
  Cell *start = GetDocumentCellPointers().GetSelectionStart();
  if (!start || (start != GetDocumentCellPointers().GetSelectionEnd()))
    return nullptr;
  if (auto *attachment = dynamic_cast<AttachmentCell *>(start))
    return attachment;
  if (auto *group = dynamic_cast<GroupCell *>(start))
    return group->GetAttachment();
  return nullptr;
}

bool Worksheet::InsertAttachment(const wxString &path) {
  wxMemoryBuffer data;
  {
    wxFFile file(path, wxS("rb"));
    const wxFileOffset length = file.IsOpened() ? file.Length() : -1;
    bool ok = length >= 0;
    if (ok && (length > 0)) {
      const size_t size = static_cast<size_t>(length);
      ok = file.Read(data.GetWriteBuf(size), size) == size;
      data.UngetWriteBuf(ok ? size : 0);
    }
    // An empty attachment would look like a missing one when the file is
    // read again (see MathParser::GroupCellFromTextTag()).
    if (!ok || (data.GetDataLen() == 0)) {
      LoggingMessageBox(
        wxString::Format(_("Could not attach \"%s\": the file couldn't be read, "
                           "or is empty."), path),
        _("Error"), wxOK | wxICON_ERROR);
      return false;
    }
  }
  auto group = std::make_unique<GroupCell>(m_configuration, GC_TYPE_ATTACHMENT);
  group->AppendOutput(std::make_unique<AttachmentCell>(
                        group.get(), m_configuration,
                        wxFileName(path).GetFullName(), data));
  GroupCell *where = GetHCaret();
  if (!where && GetActiveCell())
    where = GetActiveCell()->GetGroup();
  // InsertGroupCells() records the undo action and schedules the
  // recalculation.
  GroupCell *inserted = group.get();
  InsertGroupCells(std::move(group), where);
  SetHCaret(inserted);
  SetSaved(false);
  return true;
}

GroupCell *Worksheet::GroupBeforePoint(wxPoint point) const {
  GroupCell *previous = nullptr;
  for (GroupCell &cell : OnList(GetTree())) {
    const wxRect rect = cell.GetRect();
    if (point.y < rect.GetTop())
      return previous;
    if (point.y <= rect.GetBottom())
      return (point.y >= rect.GetTop() + rect.GetHeight() / 2) ? &cell : previous;
    previous = &cell;
  }
  return previous;
}

void Worksheet::MoveHCaretToDropPoint(wxPoint point) {
  // The positions GroupBeforePoint() reads are only valid after this.
  RecalculateIfNeeded();
  wxPoint document;
  CalcUnscrolledPosition(point.x, point.y, &document.x, &document.y);
  SetHCaret(GroupBeforePoint(document));
}

bool Worksheet::ActivateInput(int direction) {
  auto const advance =
    (direction >= 0) ? +[](const GroupCell *cell) { return cell->GetNext(); }
    : +[](const GroupCell *cell) { return cell->GetPrevious(); };

  GroupCell *tmp = {};
  if (GetDocumentCellPointers().GetSelectionStart())
    tmp = GetDocumentCellPointers().GetSelectionStart()->GetGroup();
  else if (GetActiveCell()) {
    tmp = GetActiveCell()->GetGroup();
    SetActiveCell(nullptr);
  }
  if (!tmp)
    return false;

  tmp = advance(tmp);
  if (!tmp)
    return false;

  while (tmp) {
    auto *const succ = advance(tmp);
    if (succ && succ->GetMaxDrop() == 0)
      tmp = succ;
    else
      break;
  }

  for (; tmp; tmp = advance(tmp)) {
    auto *const input = tmp->GetEditable();
    if (input) {
      SetActiveCell(input);
      if (direction >= 0)
        GetActiveCell()->CaretToStart();
      else
        GetActiveCell()->CaretToEnd();
      RequestRedraw();
      return true;
    }
  }

  return false;
}

/////////////////////////////////////////////////////////////
// methods related to evaluation queue
//
void Worksheet::AddDocumentToEvaluationQueue() {
  FollowEvaluation(true);
  WorksheetEvalQueue::EnqueueRange(GetTree(), nullptr, GetEvaluationQueue());
  SetHCaret(GetLastCellInWorksheet());
}

void Worksheet::AddToEvaluationQueue(GroupCell *cell) {
  WorksheetEvalQueue::Enqueue(*cell, GetEvaluationQueue());
}

/**
 * Add the entire document, including hidden cells, to the evaluation queue.
 */
void Worksheet::AddEntireDocumentToEvaluationQueue() {
  FollowEvaluation(true);
  for (auto &tmp : OnList(GetTree())) {
    WorksheetEvalQueue::Enqueue(tmp, GetEvaluationQueue());
    GetEvaluationQueue().AddHiddenTreeToQueue(&tmp);
  }
  SetHCaret(GetLastCellInWorksheet());
}

void Worksheet::AddSectionToEvaluationQueue(GroupCell *start) {
  // Find the begin of the current section
  start = StartOfSectioningUnit(start);

  // Find the end of the current section
  GroupCell *end = EndOfSectioningUnit(start);
  AddSelectionToEvaluationQueue(start, end);
}

void Worksheet::AddRestToEvaluationQueue() {
  GroupCell *start = {};
  if (GetActiveCell())
    // The cell the cursor is in counts as part of the rest
    start = GetActiveCell()->GetGroup();
  else {
    if (HasCellsSelected())
      start = GetDocumentCellPointers().GetSelectionStart()->GetGroup();
    else
      start = GetHCaret();
    // No cell above the cursor: it is at the top of the document
    start = start ? start->GetNext() : GetTree();
  }

  if (!start)
    return;

  AddSelectionToEvaluationQueue(start, GetLastCellInWorksheet());
}

void Worksheet::AddSelectionToEvaluationQueue() {
  AddSelectionToEvaluationQueue(
                                GetDocumentCellPointers().GetSelectionStart().CastAs<GroupCell *>(),
                                GetDocumentCellPointers().GetSelectionEnd().CastAs<GroupCell *>());
}

void Worksheet::AddSelectionToEvaluationQueue(GroupCell *start,
                                              GroupCell *end) {
  FollowEvaluation(true);
  if (!start || !end)
    return;
  wxASSERT(start->GetType() == MC_TYPE_GROUP);
  WorksheetEvalQueue::EnqueueRange(start, end, GetEvaluationQueue());
  SetHCaret(end);
}

void Worksheet::AddDocumentTillHereToEvaluationQueue() {
  FollowEvaluation(true);
  const GroupCell *stop = GetHCaretCursor().Position();
  if(!GetHCaretCursor().IsActive()) stop = nullptr;
  if (!stop) {
    if (!GetActiveCell())
      return;
    // Nothing (a nullptr) if the cursor is in the first cell
    stop = GetActiveCell()->GetGroup()->GetPrevious();
  }

  if (!stop)
    return;

  WorksheetEvalQueue::EnqueueRange(GetTree(), stop, GetEvaluationQueue());
}

void Worksheet::AddCellToEvaluationQueue(GroupCell *gc) {
  AddToEvaluationQueue(gc);
  SetHCaret(gc);
}

//////// end of EvaluationQueue related stuff ////////////////
void Worksheet::ScrolledAwayFromEvaluation(bool ScrolledAway) {
  if (ScrolledAway != m_scrolledAwayFromEvaluation) {
    m_scrolledAwayFromEvaluation = ScrolledAway;
    if (FollowEvaluation() && ScrolledAway) {
      FollowEvaluation(false);
      // Enable the button whenever there is a cell to return to. OnFollow()
      // scrolls to the working group, so gate on that (not on the active cell,
      // which is often null while an evaluation the user did not click into is
      // running - the case that left the button dead).
      if (m_mainToolBar && GetWorkingGroup())
        m_mainToolBar->EnableTool(ToolBar::tb_follow, true);
    } else {
      if (m_mainToolBar)
        m_mainToolBar->EnableTool(ToolBar::tb_follow, false);
    }
  }
}

void Worksheet::FollowEvaluation(bool followEvaluation) {
  m_followEvaluation = followEvaluation;
  if (followEvaluation)
    ScrolledAwayFromEvaluation(false);
}

namespace {
/*! Calls visit(cell) for every cell of a list, the cells inside them and the
    cells of folded sections included, until visit() returns true.

    Recurses into cells, but not along the list: a long worksheet would need a
    stack frame for every cell.

    \return whether visit() returned true for a cell.
*/
template <typename Visit> bool VisitCellsOfTree(Cell *list, Visit &&visit) {
  for (Cell *cell = list; cell; cell = cell->GetNext()) {
    if (visit(*cell))
      return true;
    for (Cell &inner : OnInner(cell))
      if (VisitCellsOfTree(&inner, visit))
        return true;
    // A folded section's cells aren't inner cells of its heading.
    if (cell->GetType() == MC_TYPE_GROUP)
      if (VisitCellsOfTree(static_cast<GroupCell *>(cell)->GetHiddenTree(),
                           visit))
        return true;
  }
  return false;
}
} // namespace

Cell *Worksheet::FindCellByUUID(const wxString &uuid) {
  // Most cells have no UUID: an empty one would find the first of them.
  if (!GetTree() || uuid.IsEmpty())
    return nullptr;

  Cell *found = nullptr;
  VisitCellsOfTree(GetTree(), [&](Cell &cell) {
    if (cell.GetUUID() != uuid)
      return false;
    found = &cell;
    return true;
  });
  return found;
}

bool Worksheet::RevealCell(const Cell *cell) {
  if (!cell)
    return false;
  // The cells of a folded section belong to a group of their own, too, which
  // knows the heading it is folded into.
  GroupCell *const group = cell->GetGroup();
  if (!group || !group->RevealHidden())
    return false;
  FoldOccurred();
  RequestRecalculation(group);
  return true;
}

void Worksheet::ForgetUUIDsInUse(GroupCell *cells) const {
  if (!cells)
    return;
  std::set<wxString> inUse;
  VisitCellsOfTree(GetTree(), [&inUse](Cell &cell) {
    if (!cell.GetUUID().IsEmpty())
      inUse.insert(cell.GetUUID());
    return false;
  });
  // A UUID the cells to be inserted contain twice names only the first of
  // them, too.
  VisitCellsOfTree(cells, [&inUse](Cell &cell) {
    const wxString uuid = cell.GetUUID();
    if (!uuid.IsEmpty() && !inUse.insert(uuid).second)
      cell.SetUUID(wxEmptyString);
    return false;
  });
}

void Worksheet::ScrollToCellIfNeeded() {
  if (!GetViewCellPointers().ScrollToCellScheduled())
    return;
  GetViewCellPointers().SetScrollToCellScheduled(false);

  RecalculateIfNeeded();

  const Cell *cell = GetViewCellPointers().CellToScrollTo();

  if (!cell) {
    int view_x, view_y;
    GetViewStart(&view_x, &view_y);
    Scroll(view_x, 0);
    return;
  }

  if (cell == GetActiveCell()) {
    ScrollToCaret();
    return;
  }

  int cellY = cell->GetCurrentY();

  if (cellY < 0) {
    // The cell has no valid position yet. A request targeted at its group is
    // enough: the layout pass positions the group from its (already laid-out)
    // predecessor and propagates downwards. Scheduling has to be followed by
    // RecalculateIfNeeded() to actually run the pass - otherwise the re-read
    // below sees the same stale value.
    RequestRecalculation(cell->GetGroup());
    RecalculateIfNeeded();
    cellY = cell->GetCurrentY();
  }

  // Cells inside a group's output only get their absolute position assigned
  // when the group is drawn (see UpdateOutputPositions()). A "Find" match deep
  // inside a tall output that has not been drawn yet therefore still reads
  // y < 0 after the recalc above; without this the scroll would fall back to
  // the group's top (line below) and stop at the start of the output instead
  // of at the match. Compute the output positions explicitly so we can scroll
  // to the matching cell itself. (Same fix ScrollToCaretIfNeeded() applies for
  // carets in output cells.)
  if (cellY < 0 && cell->GetGroup()) {
    cell->GetGroup()->UpdateOutputPositions();
    cellY = cell->GetCurrentY();
  }

  if (cellY < 0)
    cellY = cell->GetGroup()->GetCurrentY();

  wxASSERT_MSG(cellY >= 0, _("Bug: Cell with negative y position!"));

  if (cellY < 0)
    return;

  const int cellTop = cellY - cell->GetCenter();
  const int cellBottom = cellY + cell->GetDrop();

  int view_x, view_y;
  GetViewStart(&view_x, &view_y);
  // The client size: the window's size would count a horizontal scrollbar as
  // room to show the cell in.
  int width, height;
  GetClientSize(&width, &height);
  const int scrollUnit = m_layout.GetScrollUnit();

  const int scrollTo = ScrollUnitsToShowCell(
    cellTop, cellBottom, m_scrollToTopOfCell, view_y * scrollUnit, height,
    scrollUnit);
  if (scrollTo >= 0)
    Scroll(-1, scrollTo);
  RequestRedraw();
}

bool Worksheet::CanUndo() const {
  return CanTreeUndo() || CanUndoInsideCell();
}

bool Worksheet::CanRedo() const {
  return CanTreeRedo() || CanRedoInsideCell();
}

void Worksheet::Undo() {
  if (CanUndoInsideCell()) {
    wxLogMessage(_("Issuing the active cell's undo function"));
    UndoInsideCell(); // schedules a recalculation of the active cell's group
  } else {
    if (CanTreeUndo()) {
      wxLogMessage(_("Issuing the worksheet's undo function"));
      TreeUndo();
      UpdateTableOfContents();
    }
  }
}

bool Worksheet::CanTreeUndo() const {
  return m_document.CanApplyTreeAction(GetTreeUndo().UndoStack());
}

bool Worksheet::CanTreeRedo() const {
  return m_document.CanApplyTreeAction(GetTreeUndo().RedoStack());
}

void Worksheet::Redo() {
  if (CanRedoInsideCell()) {
    RedoInsideCell();
  } else {
    if (CanTreeRedo()) {
      TreeRedo();
      UpdateTableOfContents();
    }
  }
}

bool Worksheet::TreeUndoCellDeletion(UndoActions *sourcelist,
                                     UndoActions *undoForThisOperation) {
  TreeUndoAction &action = sourcelist->front();
  GroupCell *newCursorPos = action.m_oldCells.get();
  if (newCursorPos)
    newCursorPos = newCursorPos->last();

  InsertGroupCells(std::move(action.m_oldCells), action.m_start,
                   undoForThisOperation);
  SetHCaret(newCursorPos);
  return true;
}

bool Worksheet::TreeUndoCellAddition(UndoActions *sourcelist,
                                     UndoActions *undoForThisOperation) {
  const TreeUndoAction &action = sourcelist->front();
  wxASSERT_MSG(action.m_start, _("Bug: Got a request to delete the cell above "
                                 "the beginning of the worksheet."));

  // We make the cell we want to end the deletion with visible.
  if ((action.m_newCellsEnd) && (action.m_newCellsEnd->RevealHidden())) {
    FoldOccurred();
    // Unfolding splices hidden cells back in above the region DeleteRegion
    // will remove (and schedule a targeted recalculation for), so schedule
    // a recalculation of the whole worksheet.
    RequestRecalculation();
  }

  wxASSERT_MSG(CanDeleteRegion(action.m_start, action.m_newCellsEnd),
               _("Got a request to undo an action that involves a delete which "
                 "isn't possible at this moment."));

  // Set the cursor to a sane position.
  if ((action.m_newCellsEnd) && (action.m_newCellsEnd->GetNext()))
    {
      SetHCaret(action.m_newCellsEnd->GetNext());
    }
  else
    {
      if((action.m_start) && (action.m_start->GetPrevious()))
        SetHCaret(action.m_start->GetPrevious());
    }

  // Actually delete the cells we want to remove.
  DeleteRegion(action.m_start, action.m_newCellsEnd, undoForThisOperation);
  return true;
}

bool Worksheet::TreeUndoFold(UndoActions *sourcelist,
                             UndoActions *undoForThisOperation) {
  const TreeUndoAction &action = sourcelist->front();
  GroupCell *cell = action.m_start.get();
  if (!cell)
    // The cell this action folded/unfolded no longer exists (e.g. it was
    // later deleted) -- nothing to undo.
    return false;

  if (!action.m_fold)
    return false;
  TreeUndoAction::FoldDirection direction = *action.m_fold;

  // Record the opposite direction, so this undo step can itself be redone.
  undoForThisOperation->emplace_front(
    cell, direction == TreeUndoAction::FoldDirection::Folded
            ? TreeUndoAction::FoldDirection::Unfolded
            : TreeUndoAction::FoldDirection::Folded);

  if (direction == TreeUndoAction::FoldDirection::Folded)
    cell->Unfold();
  else
    cell->Fold();

  FoldOccurred();
  UpdateTableOfContents();
  RequestRecalculation();
  RequestRedraw();
  return true;
}

bool Worksheet::TreeUndoTextChange(UndoActions *sourcelist,
                                   UndoActions *undoForThisOperation) {
  const TreeUndoAction &action = sourcelist->front();

  // m_start is a CellPtr, so it auto-nulls if the cell whose text this action
  // changed was destroyed after the action was recorded. A destroyed (or
  // otherwise no-longer-present) cell cannot have its text change undone; the
  // document reverts the cell state and tells us which case we're in.
  switch (m_document.UndoTextChange(action, undoForThisOperation)) {
  case WorksheetDocument::TextUndoResult::CellGone:
    wxLogMessage(
      wxS("Skipping the undo of a text change: the cell it refers to is no "
          "longer part of the worksheet."));
    return false;
  case WorksheetDocument::TextUndoResult::NoOpSkipped:
    // This action actually does nothing: TreeUndo() goes on to the next one.
    return false;
  case WorksheetDocument::TextUndoResult::Applied:
    break;
  }

  // Make sure that the cell we have to work on is in the visible part of the
  // tree.
  if (action.m_start->RevealHidden()) {
    FoldOccurred();
    // Unfolding splices hidden cells back in above m_start, so a
    // recalculation targeted at m_start wouldn't reach them.
    RequestRecalculation();
  } else
    RequestRecalculation(action.m_start);

  SetHCaret(action.m_start);

  RequestRedraw();

  return true;
}

bool Worksheet::TreeUndo(UndoActions *sourcelist,
                         UndoActions *undoForThisOperation) {
  if (sourcelist->empty())
    return false;

  SetSaved(false);

  // Seems like saving the current value of the currently active cell
  // in the tree undo buffer makes the behavior of TreeUndo feel
  // more predictable to the user.
  if (GetActiveCell())
    TreeUndo_CellLeft();

  // If that has recorded a change there is nothing left to redo.
  if (sourcelist->empty())
    return false;

  // Cells Maxima is evaluating can't be deleted.
  if (!m_document.CanApplyTreeAction(*sourcelist))
    return false;

  const TreeUndoAction &action = sourcelist->front();

  if (action.m_start) {
    // Make sure that the cell we work on is in the visible part of the tree.
    if (action.m_start->RevealHidden()) {
      FoldOccurred();
      // Unfolding splices hidden cells back in above m_start; the targeted
      // recalculations the individual undo actions below schedule don't
      // reach them, so schedule a recalculation of the whole worksheet.
      RequestRecalculation();
    }
  }

  bool actionContinues;
  // Undoing an action that turns out to do nothing would look as if the undo
  // didn't work, so in that case the next one is undone, too.
  bool changedSomething = false;
  do {
    const TreeUndoAction &actn = sourcelist->front();
    // CanApplyTreeAction() has checked the steps that belong together. The one
    // that follows a step that changed nothing may delete cells that can't be:
    // it stays for later.
    if (actn.m_newCellsEnd && !CanDeleteRegion(actn.m_start, actn.m_newCellsEnd))
      break;
    if (actn.m_newCellsEnd)
      changedSomething |= TreeUndoCellAddition(sourcelist, undoForThisOperation);
    else if (actn.m_fold)
      changedSomething |= TreeUndoFold(sourcelist, undoForThisOperation);
    else {
      if (actn.m_oldCells)
        changedSomething |= TreeUndoCellDeletion(sourcelist, undoForThisOperation);
      else
        changedSomething |= TreeUndoTextChange(sourcelist, undoForThisOperation);
    }
    TreeUndoManager::AppendAction(undoForThisOperation);
    sourcelist->pop_front();
    actionContinues =
      !sourcelist->empty() &&
      (sourcelist->front().m_partOfAtomicAction || !changedSomething);
  } while (actionContinues);
  if (!undoForThisOperation->empty())
    undoForThisOperation->front().m_partOfAtomicAction = false;
  // Each undo action above has already scheduled a recalculation targeted at
  // the cells it changed; the layout engine merges them to the topmost one.
  RequestRedraw();
  return true;
}

/*! Mark an editor cell as the active one

 */
void Worksheet::SetActiveCell(EditorCell *cell) {
  if (GetActiveCell() == cell)
    return;

  if (GetActiveCell())
    TreeUndo_CellLeft();

  if (m_mainToolBar) {
    if (!cell || !cell->GetGroup())
      m_mainToolBar->UnsetCellStyle();
    else
      m_mainToolBar->SetCellStyle(cell->GetGroup()->GetGroupType());
  }

  bool scrollneeded = GetActiveCell() && GetActiveCell() != cell;

  if (cell) {
    GetDocumentCellPointers().SetSelectionStart(nullptr);
    GetDocumentCellPointers().SetSelectionEnd(nullptr);
    if(cell->ActivateCursor())
      RequestRecalculation(cell->GetGroup());
  } else if (GetActiveCell())
    GetActiveCell()->DeactivateCursor();

#if wxUSE_ACCESSIBILITY
  if (m_accessibilityInfo != nullptr) {
    int childId = GetAccessibilityId(cell);
    // Notify on GetTargetWindow() because that's where the AccessibilityInfo is attached
    wxAccessible::NotifyEvent(wxACC_EVENT_OBJECT_FOCUS, GetTargetWindow(), wxOBJID_CLIENT, childId);
  }
#endif

  TreeUndo_CellEntered();

  if (cell) {
    m_blinkDisplayCaret = true;

    int blinktime = wxCaret::GetBlinkTime();
    if (blinktime < 200)
      blinktime = 200;
    m_caretTimer.StartOnce(blinktime);
    GetHCaretCursor().Deactivate(); // we have activated a cell .. disable caret
    GetHCaretCursor().SetPosition(nullptr);
  }

  RequestRedraw();

  if (cell && !m_configuration->ShowCodeCells() && GetActiveCell() &&
      GetActiveCell()->GetType() == MC_TYPE_INPUT) {
    m_configuration->ShowCodeCells(true);
    CodeCellVisibilityChanged();
  }
  if (scrollneeded && cell)
    ScrollToCaret();
}

void Worksheet::ForgetSelectionNoLongerShown() {
  const Cell *const start = GetDocumentCellPointers().GetSelectionStart();
  const Cell *const end = GetDocumentCellPointers().GetSelectionEnd();
  if (!start || !end || (start->GetType() == MC_TYPE_GROUP))
    return;
  const Cell *const last = end->GetLastDrawnPart();
  for (const Cell &cell : OnDrawListFrom(start))
    if (&cell == last)
      return;
  ClearSelection();
}

void Worksheet::SetSelection(Cell *start, Cell *end) {
  if (GetDocumentCellPointers().GetSelectionStart() != start ||
      GetDocumentCellPointers().GetSelectionEnd() != end)
    RequestRedraw();
  GetDocumentCellPointers().SetSelectionStart(start);
  GetDocumentCellPointers().SetSelectionEnd(end);

  if (!GetDocumentCellPointers().GetSelectionStart()) {
    GetHCaretCursor().SetSelectionStart(nullptr);
    GetHCaretCursor().SetSelectionEnd(nullptr);
  }

  if (m_mainToolBar) {
    if (!start && !end) {
      if (!GetActiveCell())
        m_mainToolBar->UnsetCellStyle();
    } else {
      if (start != end && !GetActiveCell())
        m_mainToolBar->UnsetCellStyle();
      else
        {
          if(start && start->GetGroup())
            m_mainToolBar->SetCellStyle(start->GetGroup()->GetGroupType());
        }
    }
  }
}

bool Worksheet::PointVisibleIs(wxPoint point) {
  int view_x, view_y;
  int height, width;

  CalcUnscrolledPosition(0, 0, &view_x, &view_y);

  GetSize(&width, &height);

  if ((point.y < view_y) ||
      (point.y >
       view_y + height - wxSystemSettings::GetMetric(wxSYS_HTHUMB_X) - 20))
    return false;

  if ((point.x < view_x) ||
      (point.x >
       view_x + width - wxSystemSettings::GetMetric(wxSYS_HTHUMB_X) - 20))
    return false;

  return true;
}

void Worksheet::ShowPoint(wxPoint point) {
  wxASSERT((point.x >= 0) && (point.y >= 0));
  if (point.x < 0 || point.y < 0)
    return;

  int view_x, view_y;
  int height, width;
  bool sc = false;

  int scrollToX = -1, scrollToY = -1;

  // Get the position [in pixels] the visible portion of the worksheet starts at
  GetViewStart(&view_x, &view_y);
  const int scrollUnit = m_layout.GetScrollUnit();
  view_x *= scrollUnit;
  view_y *= scrollUnit;

  // Get the size of the worksheet window that is usable for text: the client
  // size already excludes the scrollbars.
  GetClientSize(&width, &height);

  const Configuration *configuration = m_configuration;
  int fontsize_px =
    configuration->GetZoomFactor() * configuration->GetDefaultFontSize();
  if ((point.y - fontsize_px < view_y) ||
      (point.y + fontsize_px > view_y + height - 20)) {
    sc = true;
    scrollToY = point.y - height / 2;
  } else
    scrollToY = view_y;

  // Horizontally we only scroll when the point actually leaves the visible
  // area. The threshold must lie at (or beyond) the right window border:
  // auto-wrapped lines break a few pixels before that border (GetLineWidth
  // leaves a Scale_Px(5) margin), and with the old early threshold
  // (20px + a scrollbar width before the border) the caret crossed the
  // scroll zone right before every wrap - so typing at the right edge of a
  // wrapping text cell scrolled the view sideways for no reason.
  if ((point.x - fontsize_px < view_x) || (point.x + 2 > view_x + width)) {
    sc = true;
    scrollToX = point.x - width / 2;
  } else
    scrollToX = view_x;

  if (sc) {
    Scroll(scrollToX / scrollUnit, scrollToY / scrollUnit);
  }
}

bool Worksheet::CutToClipboard() {
  if (GetActiveCell()) {
    GetActiveCell()->CutToClipboard();
    GroupCell *group = GetActiveCell()->GetGroup();
    RequestRecalculation(group);
    RequestRedraw();
    return true;
  } else if (GetDocumentCellPointers().GetSelectionStart() &&
             GetDocumentCellPointers().GetSelectionStart()->GetType() == MC_TYPE_GROUP) {
    // Cells that can't be deleted aren't copied either: the cut would look
    // as if it had worked and leave them where they are.
    if (!CanDeleteSelection())
      return false;
    if (CopyCells()) {
      GroupCell *group = nullptr;
      if (GetActiveCell())
        group = GetActiveCell()->GetGroup();
      if (group && (group->GetPrevious()))
        group = group->GetPrevious();
      if (group)
        RequestRecalculation(group);
      else
        RequestRecalculation();
      DeleteSelection();
      return true;
    } else
      return false;
  }
  return false;
}

bool Worksheet::PasteMathAsMaxima() {
  wxString formula;
  wxASSERT_MSG(!wxTheClipboard->IsOpened(),
               _("Bug: The clipboard is already opened"));
  if (!wxTheClipboard->Open())
    return false;
  // A program that offers MathML may offer something else than the MathML
  // as text, for example a picture's alt text: prefer the MathML.
  for (const wxDataFormat &format : {m_mathmlFormat, m_mathmlFormat2}) {
    if (!formula.IsEmpty() || !wxTheClipboard->IsSupported(format))
      continue;
    wxCustomDataObject data(format);
    if (wxTheClipboard->GetData(data) && (data.GetSize() > 0))
      formula = wxString::FromUTF8(static_cast<const char *>(data.GetData()),
                                   data.GetSize());
  }
  if (formula.IsEmpty() && (wxTheClipboard->IsSupported(wxDF_TEXT) ||
                            wxTheClipboard->IsSupported(wxDF_UNICODETEXT))) {
    wxTextDataObject data;
    if (wxTheClipboard->GetData(data))
      formula = data.GetText();
  }
  wxTheClipboard->Close();

  if (formula.Trim(true).Trim(false).IsEmpty()) {
    LoggingMessageBox(_("The clipboard holds no LaTeX or MathML formula."),
                      _("Paste as Maxima code"), wxOK | wxICON_INFORMATION, this);
    return false;
  }
  const auto converted = wxm::MathToMaxima(formula);
  if (!converted.Ok()) {
    LoggingMessageBox(wxString::Format(_("The formula can't be converted to Maxima:\n%s"),
                                       converted.error),
                      _("Paste as Maxima code"), wxOK | wxICON_WARNING, this);
    return false;
  }
  wxLogMessage(_("Converted a formula from the clipboard to Maxima: %s"),
               converted.maxima);

  EditorCell *active = GetActiveCell();
  if (active && EditorCell::IsCodeType(active->GetType())) {
    active->InsertText(converted.maxima);
    active->ResetSize();
    active->GetGroup()->ResetSize();
    RequestRecalculation(active->GetGroup());
    RequestRedraw();
    ScrollToCaret();
    return true;
  }
  // Anywhere else the command gets a code cell of its own
  if (active)
    SetHCaret(active->GetGroup());
  OpenHCaret(converted.maxima, GC_TYPE_CODE);
  return true;
}

/****
 * PasteFromClipboard
 * Checks if we have cell structure in the clipboard.
 * If not, then pastes text into activeCell or opens a new cell
 * if hCaretActive == true. If yes, copies the cell structure.
 */
void Worksheet::PasteFromClipboard(const bool primary) {
  bool cells = false;

  // Check for cell structure
  wxASSERT_MSG(!wxTheClipboard->IsOpened(),
               _("Bug: The clipboard is already opened"));
  wxTheClipboard->UsePrimarySelection(primary);
  if (!wxTheClipboard->Open()) {
    wxTheClipboard->UsePrimarySelection(false);
    return;
  }

  // Cells copied by wxMaxima come as a self-contained XML document, too,
  // which keeps everything the .wxm loses (GH #2474).
  std::unique_ptr<GroupCell> contents;
  if (wxTheClipboard->IsSupported(m_xmlFormat)) {
    wxCustomDataObject data(m_xmlFormat);
    if (wxTheClipboard->GetData(data) && (data.GetSize() > 0))
      contents = Format::TreeFromXMLDocument(
        wxString::FromUTF8(static_cast<const char *>(data.GetData()),
                           data.GetSize()),
        m_configuration);
    if (contents)
      wxLogMessage(_("Read cells as XML from the clipboard"));
  }

  // Check if the clipboard contains text. Text that isn't cells is pasted
  // into a cell further down, rather than any image that comes with it.
  const bool hasText = (wxTheClipboard->IsSupported(wxDF_TEXT)) ||
    (wxTheClipboard->IsSupported(wxDF_UNICODETEXT)) ||
    (wxTheClipboard->IsSupported(m_wxmFormat));
  if (!contents && hasText) {
    wxString inputs;

    {
      if (wxTheClipboard->IsSupported(m_wxmFormat)) {
        wxmDataObject data;
        wxTheClipboard->GetData(data);
        inputs = wxString::FromUTF8(reinterpret_cast<char *>(data.GetData()), data.GetDataSize());
        if (!inputs.StartsWith(wxS("/* [wxMaxima: ")))
          wxLogMessage(_(".wxm clipboard data with unusual header"));
        else
          wxLogMessage(_("Read .wxm data from clipboard"));
      } else {
        wxTextDataObject data;
        wxTheClipboard->GetData(data);
        inputs = data.GetText();
      }
    }

    // Normalize external line endings (Windows "\r\n" / classic-macOS lone '\r')
    // to '\n' before parsing: the line tokenizer below splits on '\n' only, so a
    // stray carriage return from another application must become a real newline.
    inputs.Replace(wxS("\r\n"), wxS("\n"));
    inputs.Replace(wxS("\r"), wxS("\n"));

    if (inputs.StartsWith(wxS("/* [wxMaxima: "))) {
      // Convert the text from the clipboard into an array of lines
      wxStringTokenizer lines(inputs, wxS("\n"), wxTOKEN_RET_EMPTY);
      std::vector <wxString> lines_array;
      while (lines.HasMoreTokens())
        lines_array.push_back(lines.GetNextToken());

      // Load the array like we would do with a .wxm file
      contents = Format::TreeFromWXM(lines_array, m_configuration);
    }
  }

  // Add the cells we found to the worksheet.
  if (contents) {
    contents->SetConfigurationList(m_configuration);
    // ! Tell the rest of this function that we have found cells
    cells = true;

    // Search for the last cell we want to paste
    GroupCell *end = contents->last();

    // Now paste the cells
    if (!GetActiveCell() && CanDeleteSelection() &&
        (GetSelectionStart()->GetType() == MC_TYPE_GROUP)) {
      DeleteSelection();
      TreeUndo_AppendAction();
    }
    // Only now, as the cursor may have been in one of the deleted cells.
    // DeleteSelection and InsertGroupCells schedule recalculations targeted
    // at the changed positions.
    GroupCell *const target =
      GetActiveCell() ? GetActiveCell()->GetGroup() : GetHCaret();
    // After deleting the selection: cells pasted over their own originals
    // take their place, UUID included.
    ForgetUUIDsInUse(contents.get());
    InsertGroupCells(std::move(contents), target);
    NumberSections();
    RequestRedraw();
    RedrawIfRequested();
    SetHCaret(end);
  }
  // Check if the clipboard contains an image.
  else if (!hasText && wxTheClipboard->IsSupported(wxDF_BITMAP)) {
    OpenHCaret(wxEmptyString, GC_TYPE_IMAGE);
    // OpenHCaret() gives the new image cell's caption the cursor.
    GroupCell *group = GetActiveCell() ? GetActiveCell()->GetGroup() : nullptr;

    if (group) {
      wxBitmapDataObject bitmap;
      wxTheClipboard->GetData(bitmap);
      auto ic =
        std::make_unique<ImgCell>(group, m_configuration, bitmap.GetBitmap());
      group->AppendOutput(std::move(ic));
      m_layout.RequestAdjustSize();
      RequestRecalculation(group);
    }
  }

  // Clipboard does not have the cell structure.
  if (!cells) {
    if (GetActiveCell()) {
      // The cell selects the clipboard itself, so it has to be told which one:
      // without the flag a middle-click into a cell pasted the Ctrl+C
      // clipboard instead of the primary selection (GH #794).
      GetActiveCell()->PasteFromClipboard(primary);
      GetActiveCell()->ResetSize();
      GetActiveCell()->GetGroup()->ResetSize();
      RequestRecalculation(GetActiveCell()->GetGroup());
      RequestRedraw();
      // Like typing, a paste brings the cursor into view. In a long document
      // the cell with the cursor may be scrolled away; without this the text
      // landed out of sight, so the user pasted a second time where they
      // wanted it -- and found the text in two places later (GH #2478).
      ScrollToCaret();
    } else {
      if (GetHCaretCursor().IsActive() && (wxTheClipboard->IsSupported(wxDF_TEXT) ||
                             wxTheClipboard->IsSupported(wxDF_UNICODETEXT))) {
        wxTextDataObject obj;
        wxTheClipboard->GetData(obj);
        wxString txt = obj.GetText();

        OpenHCaret(txt);
        RequestRedraw();
      }
    }
  }

  // Make sure the clipboard is closed!
  wxTheClipboard->Close();
  wxTheClipboard->UsePrimarySelection(false);

  UpdateTableOfContents();
  ScrolledAwayFromEvaluation();
}

void Worksheet::SelectAll() {
  if (!GetActiveCell() && GetTree()) {
    SetSelection(GetTree(), GetLastCellInWorksheet());
    m_clickType = CLICK_TYPE_GROUP_SELECTION;
    GetHCaretCursor().Deactivate();
  } else if (GetActiveCell()) {
    if (!GetActiveCell()->AllSelected())
      GetActiveCell()->SelectAll();
    else {
      SetActiveCell(nullptr);
      SetSelection(GetTree(), GetLastCellInWorksheet());
      m_clickType = CLICK_TYPE_GROUP_SELECTION;
      GetHCaretCursor().Deactivate();
    }
  }
  ScrolledAwayFromEvaluation();
  RequestRedraw();
}

void Worksheet::DivideCell() {
  if (!GetActiveCell())
    return;

  GroupCell *parent = GetActiveCell()->GetGroup();
  if (parent->GetEditable() != GetActiveCell())
    return;

  GroupType gctype = parent->GetGroupType();
  // The second half would be an image or attachment cell without an image
  // or a file.
  if (parent->OutputIsContent())
    return;

  if (GetActiveCell()->CaretAtStart() || GetActiveCell()->CaretAtEnd())
    return;

  // What is folded away below a heading belongs below its second half: the new
  // cell would otherwise end up below the cells of the section, not above them.
  if (parent->GetHiddenTree()) {
    parent->Unfold();
    FoldOccurred();
  }

  // What was typed into the cell before is an undo step of its own; the
  // division is undone in one step (both halves recorded below).
  TreeUndo_CellLeft();
  TreeUndo_CellEntered();

  parent->RemoveOutput();
  wxString newcellstring = GetActiveCell()->DivideAtCaret();
  parent->InputHeightChanged();

  // Leaving the cell records that it lost its second half...
  const size_t undoSteps = GetTreeUndo().UndoStack().size();
  SetHCaret(parent);
  // ...which comes back when the cell holding it is removed again. Until
  // 2026-12 that took a Ctrl+Z of its own, so that the first one seemed to
  // have deleted the second half.
  if (GetTreeUndo().UndoStack().size() > undoSteps)
    TreeUndo_AppendAction();

  // Not OpenHCaret(): below the cell Maxima asks a question in, that sends what
  // is typed to the question.
  auto secondHalf = std::make_unique<GroupCell>(m_configuration, gctype,
                                                newcellstring);
  EditorCell *editor = secondHalf->GetEditable();
  InsertGroupCells(std::move(secondHalf), parent);
  SetActiveCell(editor);
  editor->CaretToStart();
  ScrolledAwayFromEvaluation();
  RequestRecalculation(parent);
}

void Worksheet::MergeCells() {
  // At least two cells, none of which Maxima is working on
  if (!CanMergeSelection())
    return;
  const Cell *const firstCell = GetDocumentCellPointers().GetSelectionStart().get();
  const Cell *const lastCell = GetDocumentCellPointers().GetSelectionEnd().get();
  if (!firstCell || !lastCell)
    return;

  // Merging keeps only the first cell's output: refuse if that would delete
  // an image or an attached file of one of the others.
  for (auto &tmp :
         OnList(GetDocumentCellPointers().GetSelectionStart().CastAs<GroupCell *>())) {
    if ((&tmp != firstCell) && tmp.OutputIsContent())
      return;
    if (&tmp == lastCell) {
      // What is folded away below the last heading stays below the merged one
      if (tmp.GetHiddenTree()) {
        tmp.Unfold();
        FoldOccurred();
      }
      break;
    }
    // Between the cells to merge there are others that merging would delete
    if (tmp.GetHiddenTree())
      return;
  }

  wxString newcell;

  for (auto &tmp :
         OnList(GetDocumentCellPointers().GetSelectionStart().CastAs<GroupCell *>())) {
    if (newcell.Length() > 0)
      newcell += wxS("\n");
    if (tmp.GetEditable())
      newcell += tmp.GetEditable()->GetValue();

    if (&tmp == GetDocumentCellPointers().GetSelectionEnd())
      break;
  }

  GroupCell *selStart = GetDocumentCellPointers().GetSelectionStart().CastAs<GroupCell *>();
  EditorCell *editor = selStart->GetEditable();
  if (!editor)
    return;

  GroupCell *const selEnd = GetDocumentCellPointers().GetSelectionEnd()->GetGroup();
  // Undoing the merge undoes both the text change and the deletion.
  TreeUndo_ClearRedoActionList();
  GetTreeUndo().UndoStack().emplace_front(selStart, editor->GetValue());
  TreeUndo_AppendAction();
  editor->SetValue(newcell);
  DeleteRegion(selStart->GetNext(), selEnd);
  editor->GetGroup()->ResetInputLabel();
  editor->GetGroup()->RemoveOutput();
  editor->ResetSize();
  editor->GetGroup()->ResetSize();
  RequestRecalculation(editor->GetGroup());
  SetActiveCell(editor);
  ScrolledAwayFromEvaluation();
}

void Worksheet::OnSetFocus(wxFocusEvent &event) {
  wxLogMessage(_("Worksheet got the mouse focus"));
  m_hasFocus = true;

  // We want the cursor to blink and to start doing so soon
  m_caretTimer.StartOnce(1);
  if (GetActiveCell())
    GetActiveCell()->SetFocus(true);

  event.Skip();
}

void Worksheet::OnKillFocus(wxFocusEvent &event) {
  m_hasFocus = false;
  if (GetActiveCell())
    GetActiveCell()->SetFocus(false);
  event.Skip();
}

void Worksheet::CheckUnixCopy() {
  if (HasPrimarySelection() && CanCopy()) {
    wxTheClipboard->UsePrimarySelection(true);
    wxASSERT_MSG(!wxTheClipboard->IsOpened(),
                 _("Bug: The clipboard is already opened"));
    if (wxTheClipboard->Open()) {
      wxString data = GetString();
      wxLogMessage(_("Middle-click clipboard data: %s"),
                   data);
      wxTheClipboard->SetData(new wxm::ClipboardTextDataObject(data));
      wxTheClipboard->Close();
    }
    wxTheClipboard->UsePrimarySelection(false);
  }
}

//! Is this cell selected?
//! Starts playing the animation of a cell generated with the with_slider_*
//! commands
void Worksheet::Animate(bool run) const {
  AnimationCell * const animation = GetSelectedAnimation();
  if(animation != nullptr)
    animation->AnimationRunning(run);
}

GroupCell *Worksheet::GetHCaret() {
  if (GetHCaretCursor().IsActive())
    return GetHCaretCursor().Position();

  if (GetActiveCell())
    return GetActiveCell()->GetGroup();

  if (GetDocumentCellPointers().GetSelectionStart())
    return GetDocumentCellPointers().GetSelectionStart()->GetGroup();

  if (MouseSelectionStart())
    return MouseSelectionStart()->GetGroup();

  // A fallback value that is returned if nothing else seems to work
  return GetLastCellInWorksheet();
}

void Worksheet::SetDefaultHCaret() { SetHCaret(GetLastCellInWorksheet()); }

void Worksheet::OnActivate(wxActivateEvent &event) {
  // If the focus changes we might want to refresh the menu.
  RequestRedraw();
  if (event.GetActive())
    wxLogMessage(_("Worksheet got activated"));
  event.Skip();
}

void Worksheet::SetHCaret(GroupCell *where) {
  ClearSelection();
  if (m_mainToolBar) {
    m_mainToolBar->UnsetCellStyle();
  }

  GetHCaretCursor().SetSelectionAnchors(nullptr, nullptr);
  SetActiveCell(nullptr);
  if (where)
    wxASSERT_MSG(where->GetType() == MC_TYPE_GROUP,
                 _("Bug: Trying to move the horizontally-drawn cursor to a "
                   "place inside a GroupCell."));

  GetHCaretCursor().Activate();
  if (GetHCaretCursor().Position() != where) {
    GetHCaretCursor().SetPosition(where);

    RequestRedraw();
    if (where)
      ScheduleScrollToCell(where, false);

    // Tell the cursor to blink, but to be visible right now.
    m_blinkDisplayCaret = true;
    m_hCaretBlinkVisible = true;

    int blinktime = wxCaret::GetBlinkTime();
    if (blinktime < 200)
      blinktime = 200;
    m_caretTimer.Start(blinktime);
  }
}

void Worksheet::ShowHCaret() {
  if (!GetHCaretCursor().Position())
    SetHCaret(GetLastCellInWorksheet());

  GetHCaretCursor().Activate();
}

void Worksheet::UndoInsideCell() {
  if (GetActiveCell()) {
    GetActiveCell()->Undo();
    GetActiveCell()->GetGroup()->ResetSize();
    GetActiveCell()->ResetSize();
    RequestRecalculation(GetActiveCell()->GetGroup());
    RequestRedraw();
  }
}

void Worksheet::ToggleTextFormat(TextFormat::Format flag) {
  EditorCell *editor = GetActiveCell();
  if (!editor || !editor->CanFormat())
    return;
  if (editor->ToggleFormat(flag)) {
    // Bold and italic text is wider, and a superscript can make its line
    // taller: the cell has to be laid out anew.
    if (editor->GetGroup()) {
      editor->GetGroup()->ResetSize();
      RequestRecalculation(editor->GetGroup());
    }
    SetSaved(false);
  }
  UpdateControlsNeeded(true);
  RequestRedraw();
}

void Worksheet::SetTextColor(std::optional<std::uint32_t> rgb) {
  EditorCell *editor = GetActiveCell();
  if (!editor || !editor->CanFormat())
    return;
  if (editor->SetTextColor(rgb)) {
    // A colour changes no size, but splits the text into more pieces.
    if (editor->GetGroup()) {
      editor->GetGroup()->ResetSize();
      RequestRecalculation(editor->GetGroup());
    }
    SetSaved(false);
  }
  UpdateControlsNeeded(true);
  RequestRedraw();
}

bool Worksheet::HasTextFormat(TextFormat::Format flag) const {
  const EditorCell *editor = GetActiveCell();
  return editor && editor->HasFormat(flag);
}

bool Worksheet::CanFormatText() const {
  const EditorCell *editor = GetActiveCell();
  return editor && editor->CanFormat();
}

void Worksheet::RedoInsideCell() {
  if (GetActiveCell()) {
    GetActiveCell()->Redo();
    GetActiveCell()->GetGroup()->ResetSize();
    RequestRecalculation(GetActiveCell()->GetGroup());
    RequestRedraw();
  }
}

void Worksheet::SaveValue() {
  if (GetActiveCell())
    GetActiveCell()->SaveValue();
}

void Worksheet::RemoveAllOutput() {
  if (HasCellsSelected()) {
    // If the selection is in the output we want to remove the selection.
    if (GetDocumentCellPointers().GetSelectionStart()->GetType() != MC_TYPE_GROUP)
      ClearSelection();
  }

  RemoveAllOutput(GetTree()); // schedules the recalculation, too
  OutputChanged();

  RequestRedraw();
}

void Worksheet::RemoveAllOutput(GroupCell *cell) {
  if (!cell)
    cell = GetTree();

  for (auto &tmp : OnList(cell)) {
    // If this function actually does do something we
    // should enable the "save" button.
    if(GetWorkingGroup() != &tmp)
      tmp.RemoveOutput();

    GroupCell *sub = tmp.GetHiddenTree();
    if (sub)
      // Cells in a hidden tree are detached from the worksheet, so they must
      // not be passed to RequestRecalculation(); they get laid out when their
      // fold parent is unfolded.
      RemoveAllOutput(sub);
  }
  m_layout.RequestAdjustSize();
  OutputChanged();
  if (cell && !cell->GetHiddenTreeParent())
    RequestRecalculation(cell);
}

void Worksheet::OnMouseMiddleUp(wxMouseEvent &event) {
  if (m_inPopupMenu)
    // Pasting with an active popup menu makes no sense,
    // and additionally the ReleaseMouse() will fail an assertion if the
    // PopupMenu event loop is active.
    return;
  GetViewCellPointers().ResetSearchStart();

  // Without a primary selection a middle-click doesn't paste anything, as
  // elsewhere on that platform.
  if (HasPrimarySelection()) {
    OnMouseLeftDown(event);
    m_leftDown = false;
    if (m_clickType != CLICK_TYPE_NONE)
      PasteFromClipboard(true);
    m_clickType = CLICK_TYPE_NONE;
    if (HasCapture())
      ReleaseMouse();
  }
  event.Skip();
}

void Worksheet::CommentSelection() {
  if (GetActiveCell()) {
    EditorCell *active = GetActiveCell();
    active->CommentSelection();
    active->ResetSize();
    active->GetGroup()->ResetSize();
    RequestRecalculation(active->GetGroup());
  }
}

void Worksheet::OnScrollChanged(wxScrollEvent &ev) {
  // Did we scroll away from the cell that is being currently evaluated?
  // If yes we want to no more follow the evaluation with the scroll and
  // want to enable the button that brings us back.
  CallAfter(&Worksheet::CheckIfActiveCellScrolledOut);

  // We don't want to start the autosave while the user is scrolling through
  // the document since this will shortly halt the scroll
  m_keyboardInactiveTimer.StartOnce(10000);
  ev.Skip();
}

void Worksheet::OnScrollEvent(wxScrollWinEvent &ev) {
  m_keyboardInactiveTimer.StartOnce(10000);
  // If we don't Skip() that event we effectively veto it.
  if (!CanAnimate()) {
    ev.Skip();
    CallAfter(&Worksheet::CheckIfActiveCellScrolledOut);
  }
}

void Worksheet::CheckIfActiveCellScrolledOut() {
  // The "return to the cell that is being evaluated" button follows the
  // *working group* (the cell maxima is currently evaluating) - see OnFollow(),
  // which scrolls there and does nothing when there is no working group. That
  // cell is not necessarily the one the cursor sits in: keying off the active
  // cell alone missed the common case of scrolling the evaluated cell out of
  // view while its input carries no text cursor. So test the working group
  // first, and fall back to the active editor.
  Cell *cell = GetWorkingGroup();
  if (!cell)
    cell = GetActiveCell();
  if (!cell)
    return;

  int width;
  int height;
  GetClientSize(&width, &height);

  wxPoint upperLeftScreenCorner;
  CalcUnscrolledPosition(0, 0, &upperLeftScreenCorner.x,
                         &upperLeftScreenCorner.y);
  wxRect visibleRegion = wxRect(upperLeftScreenCorner,
                                upperLeftScreenCorner + wxPoint(width, height));

  if (!visibleRegion.Intersects(cell->GetRect())) {
    ScrolledAwayFromEvaluation(true);
  }
}

wxString Worksheet::GetInputAboveCaret() {
  if (!GetHCaretCursor().IsActive() || !GetHCaretCursor().Position())
    return {};

  const EditorCell *editor = GetHCaretCursor().Position()->GetEditable();
  return editor ? editor->ToString() : wxString{};
}

wxString Worksheet::GetOutputAboveCaret() {
  if (!GetHCaretCursor().IsActive() || !GetHCaretCursor().Position())
    return {};

  auto const [first, last] = GetHCaretCursor().Position()->GetCellsInOutput();
  GetDocumentCellPointers().SetSelectionStart(first);
  GetDocumentCellPointers().SetSelectionEnd(last);

  wxString output = GetString();

  ClearSelection();
  RequestRedraw();

  return output;
}

bool Worksheet::FindIncremental(const wxString &str, bool down,
                                bool ignoreCase, bool searchInInput,
                                bool searchInOutput) {
  if (SearchStart()) {
    SetActiveCell(SearchStart());
    SearchStart()->CaretToPosition(IndexSearchStartedAt());
  }

  return (!str.empty()) ? FindNext(str, down, ignoreCase, searchInInput, searchInOutput, false) : true;
}


bool Worksheet::FindIncremental_RegEx(const wxString &str, bool down,
                                      bool searchInInput, bool searchInOutput) {
  if (SearchStart()) {
    SetActiveCell(SearchStart());
    SearchStart()->CaretToPosition(IndexSearchStartedAt());
  }

  return (!str.empty()) ? FindNext_Regex(str, down, searchInInput, searchInOutput, false) : true;
}

WorksheetSearch::SearchStart Worksheet::FindStart(bool down) {
  int starty;
  if (down)
    starty = 0;
  else {
    wxSize canvasSize = GetClientSize();
    starty = canvasSize.y;
  }

  // Default the start of the search at the top or the bottom of the screen
  wxPoint topleft;
  CalcUnscrolledPosition(0, starty, &topleft.x, &topleft.y);
  GroupCell *pos = GetTree();
  for (; pos; pos = pos->GetNext()) {
    wxRect rect = pos->GetRect();
    if (rect.GetBottom() > topleft.y)
      break;
  }

  if (!pos)
    pos = down ? GetTree() : GetLastCellInWorksheet();

  // If a cursor is active we start the search there instead
  WorksheetSearch::SearchStart start;
  if (GetActiveCell()) {
    pos = GetActiveCell()->GetGroup();
    start.m_inEditor = true;
  } else if (GetSelectionStart()) {
    pos = GetSelectionStart()->GetGroup();
    start.m_atCell = GetSelectionStart();
  } else if (GetHCaretCursor().IsActive()) {
    pos = (down && GetHCaretCursor().Position() && GetHCaretCursor().Position()->GetNext())
      ? GetHCaretCursor().Position()->GetNext()
      : GetHCaretCursor().Position();
    if(pos == nullptr)
      pos = GetTree();
  }
  start.m_group = pos;
  return start;
}

FindReplacePane *Worksheet::GetActiveFindPane() const {
  if (m_configuration->FindDialogDockable())
    return m_findPane;
  FindReplaceDialog *dialog = GetFindDialog();
  return dialog ? dialog->GetPane() : nullptr;
}

bool Worksheet::ApplyFindResult(const WorksheetSearch::SearchTarget &target,
                                bool warn) {
  if (!target.Found())
    return false;

  if (target.m_part == WorksheetSearch::MatchPart::Editor) {
    SetActiveCell(target.m_group->GetEditable());
    ScrollToCaret();
  } else {
    SetActiveCell(nullptr);
    SetSelection(target.m_cell);
    ScheduleScrollToCell(GetSelectionStart(), false);
  }

  UpdateTableOfContents();
  RequestRedraw();
  if (target.m_wrapped && warn) {
    LoggingMessageDialog dialog(GetActiveFindPane(), _("Wrapped search"),
                                wxEmptyString, wxCENTER | wxOK);
    dialog.ShowModal();
  }
  return true;
}

bool Worksheet::FindNext(const wxString &str, bool down, bool ignoreCase,
                         bool searchInInput, bool searchInOutput,
                         bool warn) {
  if (!GetTree())
    return false;

  const WorksheetSearch::SearchStart start = FindStart(down);

  // If we still don't have a place to start searching we have definitively
  // tried to search in any empty worksheet and know we won't get any result.
  if (!start.m_group)
    return false;

  // If the search string is a UUID, try to find the cell with that UUID
  if (str.Length() >= 32) {
    Cell *uuidCell = FindCellByUUID(str);
    if (uuidCell) {
      RevealCell(uuidCell);
      GroupCell *group = uuidCell->GetGroup();
      if (group) {
        if (auto *editor = dynamic_cast<EditorCell *>(uuidCell)) {
          SetActiveCell(editor);
          ScrollToCaret();
        } else {
          SetSelection(uuidCell);
          ScheduleScrollToCell(uuidCell);
        }
        UpdateTableOfContents();
        RequestRedraw();
        return true;
      }
    }
  }

  const WorksheetSearch::StringMatcher matcher(str, ignoreCase);
  return ApplyFindResult(
    WorksheetSearch::FindNextTarget(GetTree(), GetLastCellInWorksheet(),
                                    start, down, matcher, searchInInput,
                                    searchInOutput),
    warn);
}

bool Worksheet::FindNext_Regex(const wxString &str, const bool &down,
                               bool searchInInput, bool searchInOutput,
                               bool warn) {
  if (!GetTree())
    return false;

  const WorksheetSearch::SearchStart start = FindStart(down);
  if (!start.m_group)
    return false;

  if (start.m_group->GetEditable())
    start.m_group->GetEditable()->SearchStartedHere(
      start.m_group->GetEditable()->GetCaretPosition());

  const WorksheetSearch::RegexMatcher matcher(str);
  if (!matcher.IsValid())
    return false;

  return ApplyFindResult(
    WorksheetSearch::FindNextTarget(GetTree(), GetLastCellInWorksheet(),
                                    start, down, matcher, searchInInput,
                                    searchInOutput),
    warn);
}

bool Worksheet::CaretVisibleIs() {
  if (GetHCaretCursor().IsActive()) {
    int y = -1;
    if (GetHCaretCursor().Position())
      y = GetHCaretCursor().Position()->GetCurrentY();

    int view_x, view_y;
    int height, width;

    GetViewStart(&view_x, &view_y);
    GetSize(&width, &height);

    view_y *= m_layout.GetScrollUnit();
    return ((y >= view_y) && (y <= view_y + height));
  } else {
    if (GetActiveCell()) {
      wxPoint point = GetActiveCell()->PositionToPoint();
      if (point.y < 1) {
        // The active cell has no valid position yet. A request targeted at
        // its group suffices (see ScrollToCellIfNeeded()) and, unlike a
        // whole-worksheet request, doesn't turn a bounded pending layout
        // range into a full-document walk. Scheduling has to be followed by
        // RecalculateIfNeeded() to actually run the pass - otherwise the
        // re-read below sees the same stale position.
        RequestRecalculation(GetActiveCell()->GetGroup());
        RecalculateIfNeeded();
        point = GetActiveCell()->PositionToPoint();
      }
      return PointVisibleIs(point);
    } else
      return false;
  }
}

bool Worksheet::ScrollToCaretIfNeeded() {
  if (!m_scrollToCaret)
    return false;

  m_scrollToCaret = false;

  RecalculateIfNeeded();
  if (GetHCaretCursor().IsActive()) {
    ScheduleScrollToCell(GetHCaretCursor().Position(), false);
  } else {
    if (GetActiveCell()) {
      wxPoint point = GetActiveCell()->PositionToPoint();

      // Carets in output cells [maxima questions] get assigned a position
      // only when they are drawn --- or if we update the position manually.
      if (point.y < 0) {
        GetActiveCell()->GetGroup()->UpdateOutputPositions();
        wxASSERT(GetActiveCell()->GetGroup()->GetCurrentPoint().x >= 0);
        wxASSERT(GetActiveCell()->GetGroup()->GetCurrentPoint().y >= 0);
        point = GetActiveCell()->PositionToPoint();
      }
      wxASSERT(point.y >= 0);
      ShowPoint(point);
    } else if (GetSelectionStart()) {
      ScheduleScrollToCell(GetSelectionStart(), false);
    }
  }
  return true;
}

void Worksheet::Replace(const wxString &oldString, const wxString &newString,
                        bool ignoreCase) {
  if (!GetActiveCell())
    return;

  // Without a match selected there is nothing to replace yet, while
  // ReplaceSelection() would insert the new text at the cursor.
  if (GetActiveCell()->SelectionActive() &&
      GetActiveCell()->ReplaceSelection(oldString, newString, false,
                                        ignoreCase)) {
    SetSaved(false);
    GroupCell *group = GetActiveCell()->GetGroup();
    group->ResetInputLabel();
    group->ResetSize();
    GetActiveCell()->ResetSize();
    RequestRecalculation(group);
    RequestRedraw();
  }
  GetActiveCell()->SearchStartedHere();
}

void Worksheet::Replace_RegEx(const wxString &oldString, const wxString &newString) {
  if (!GetActiveCell())
    return;

  if (GetActiveCell()->ReplaceSelection_RegEx(oldString, newString)) {
    SetSaved(false);
    GroupCell *group = GetActiveCell()->GetGroup();
    group->ResetInputLabel();
    group->ResetSize();
    GetActiveCell()->ResetSize();
    RequestRecalculation(group);
    RequestRedraw();
  }
  GetActiveCell()->SearchStartedHere();
}

int Worksheet::ReplaceAll(const wxString &oldString, const wxString &newString,
                          bool ignoreCase, bool searchInInput, bool WXUNUSED(searchInOutput)) {
  GetViewCellPointers().ResetSearchStart();
  if (!searchInInput)
    return 0;
  return ReplaceInEveryEditor([&](EditorCell &editor) {
    return editor.ReplaceAll(oldString, newString, ignoreCase);
  });
}

int Worksheet::ReplaceAll_RegEx(const wxString &oldString, const wxString &newString,
                                bool searchInInput, bool WXUNUSED(searchInOutput)) {
  GetViewCellPointers().ResetSearchStart();
  if (!searchInInput)
    return 0;
  return ReplaceInEveryEditor([&](EditorCell &editor) {
    return editor.ReplaceAll_RegEx(oldString, newString);
  });
}

int Worksheet::ReplaceInEveryEditor(const std::function<size_t(EditorCell &)> &replace) {
  if (!GetTree())
    return 0;

  // The cursor leaves its cell first, so what was typed there is recorded as
  // an undo step of its own, before the replacements.
  EditorCell *const activeBefore = GetActiveCell();
  const size_t selStartBefore = activeBefore ? activeBefore->SelectionStart() : 0;
  const size_t selEndBefore = activeBefore ? activeBefore->SelectionEnd() : 0;
  if (activeBefore)
    SetActiveCell(nullptr);

  int count = 0;
  for (auto &group : OnList(GetTree())) {
    EditorCell *editor = group.GetEditable();
    if (!editor)
      continue;
    const wxString oldText = editor->GetValue();
    const auto oldSelStart = static_cast<long long>(editor->SelectionStart());
    const auto oldSelEnd = static_cast<long long>(editor->SelectionEnd());
    const size_t replaced = replace(*editor);
    if (replaced == 0)
      continue;
    GetTreeUndo().TextChanged(&group, oldText, oldSelStart, oldSelEnd, count > 0);
    count += static_cast<int>(replaced);
    group.ResetInputLabel();
    // ResetSize() routes through GroupCell::MarkNeedsRecalculate(), which
    // notifies the layout engine about this specific group - the scheduled
    // range therefore covers exactly the cells that changed, no
    // whole-document RequestRecalculation() needed here.
    group.ResetSize();
  }

  if (count > 0) {
    SetSaved(false);
    if (activeBefore && activeBefore->GetGroup())
      SetHCaret(activeBefore->GetGroup());
    RequestRedraw();
  } else if (activeBefore) {
    SetActiveCell(activeBefore);
    activeBefore->SetSelection(selStartBefore, selEndBefore);
  }
  return count;
}

namespace {
//! Generates a random, not-yet-used, always-valid Maxima identifier and
//! reserves it in \p usedNames so a later call can't return it again.
wxString GenerateAnonymousName(Configuration *configuration,
                               std::unordered_set<wxString, wxStringHash> &usedNames) {
  static const wxString letters = wxS("abcdefghijklmnopqrstuvwxyz");
  static const wxString alnum = wxS("abcdefghijklmnopqrstuvwxyz0123456789");
  std::uniform_int_distribution<size_t> letterDist(0, letters.Length() - 1);
  std::uniform_int_distribution<size_t> alnumDist(0, alnum.Length() - 1);
  for (;;) {
    wxString candidate = wxS("anon_");
    candidate += letters[letterDist(configuration->RandomEngine())];
    for (int i = 0; i < 7; ++i)
      candidate += alnum[alnumDist(configuration->RandomEngine())];
    if (usedNames.insert(candidate).second)
      return candidate;
  }
}

//! Calls visit() for \p group and every group folded away inside it
template <typename Visit> void VisitWithFolded(GroupCell &group, Visit &visit) {
  visit(group);
  for (auto &folded : OnList(group.GetHiddenTree()))
    VisitWithFolded(folded, visit);
}

/*! Calls visit() for every group from \p start to \p end, and for every group
  folded away inside them

  A folded heading's cells belong to it: they are saved with the document,
  and they move, get copied and get deleted together with the heading. So
  whatever is done to the selected cells is done to them, too.
*/
template <typename Visit>
void ForEachGroupWithFolded(GroupCell *start, const GroupCell *end,
                            Visit &&visit) {
  for (auto &group : OnList(start)) {
    VisitWithFolded(group, visit);
    if (&group == end)
      break;
  }
}
} // namespace

std::size_t Worksheet::ForgetKnownAnswers() {
  GroupCell *startGroup = nullptr;
  GroupCell *endGroup = nullptr;
  if (GetActiveCell()) {
    startGroup = endGroup = GetActiveCell()->GetGroup();
  } else if (HasCellsSelected()) {
    startGroup = GetDocumentCellPointers().GetSelectionStart()->GetGroup();
    endGroup = GetDocumentCellPointers().GetSelectionEnd()->GetGroup();
  }
  if (!startGroup || !endGroup)
    return 0;

  std::size_t forgotten = 0;
  ForEachGroupWithFolded(startGroup, endGroup, [&forgotten](GroupCell &group) {
    if (group.ContainsSavedAnswers()) {
      group.ForgetAnswers();
      forgotten++;
    }
  });
  return forgotten;
}

void Worksheet::AnonymizeCodeCells() {
  if (!GetTree())
    return;

  GroupCell *startGroup;
  GroupCell *endGroup;
  if (HasCellsSelected()) {
    startGroup = GetDocumentCellPointers().GetSelectionStart()->GetGroup();
    endGroup = GetDocumentCellPointers().GetSelectionEnd()->GetGroup();
  } else {
    int answer = wxMessageBox(
        _("No cells are selected. Anonymize the code in the whole document?"),
        _("Anonymize Code for Bug Report"),
        wxYES_NO | wxICON_QUESTION | wxCENTRE, this);
    if (answer != wxYES)
      return;
    startGroup = GetTree();
    endGroup = GetLastCellInWorksheet();
  }
  if (!startGroup || !endGroup)
    return;

  // Pass 1: walk the selected code cells once to collect every candidate
  // name (TS_CODE_VARIABLE/TS_CODE_FUNCTION token text) that isn't Maxima
  // syntax (MaximaTokenizer::IsHardcodedKeyword(), e.g. "for"/"then"/"do" --
  // these are tokenized with the same style as a real function call, but
  // aren't identifiers a user could have defined).
  // The cells folded away under a selected heading are anonymized, too: they
  // are part of the file a bug report shares.
  std::vector<GroupCell *> codeGroups;
  std::unordered_set<wxString, wxStringHash> candidateNames;
  ForEachGroupWithFolded(startGroup, endGroup, [&](GroupCell &tmp) {
    if (tmp.GetGroupType() != GC_TYPE_CODE)
      return;
    EditorCell *editor = tmp.GetEditable();
    if (!editor || !editor->IsCodeEditor())
      return;
    codeGroups.push_back(&tmp);
    for (auto const &tok : editor->GetAllTokens()) {
      TextStyle style = tok.GetTextStyle();
      if ((style == TS_CODE_VARIABLE || style == TS_CODE_FUNCTION) &&
          !MaximaTokenizer::IsHardcodedKeyword(tok.GetText()))
        candidateNames.insert(tok.GetText());
    }
  });
  if (codeGroups.empty())
    return;

  // Names Maxima itself already knows (builtins, plus anything a loaded
  // package has defined this session) must never be renamed.
  std::unordered_set<wxString, wxStringHash> knownToMaxima;
  for (auto const &symbol : GetAutocomplete().GetSymbolList())
    knownToMaxima.insert(symbol);

  // Every name actually appearing in the scanned cells (whether it ends up
  // renamed or not) plus every name Maxima knows about is off-limits for a
  // freshly generated replacement -- otherwise a "random" replacement could
  // collide with a real, distinct name and silently merge two variables.
  std::unordered_set<wxString, wxStringHash> usedNames = knownToMaxima;
  usedNames.insert(candidateNames.begin(), candidateNames.end());

  std::unordered_map<wxString, wxString, wxStringHash> renameMap;
  for (auto const &name : candidateNames)
    if (!knownToMaxima.contains(name))
      renameMap[name] = GenerateAnonymousName(m_configuration, usedNames);

  if (renameMap.empty())
    return;

  // Pass 2: rebuild each affected cell's text, substituting renamed tokens.
  // Concatenating every token's text reproduces the original text exactly
  // (MaximaTokenizer's tokens are contiguous and non-overlapping, including
  // whitespace/newline tokens -- the same invariant Worksheet::UnicodeToMaxima()
  // above already relies on), so only the renamed identifiers change.
  struct PendingEdit {
    GroupCell *group;
    EditorCell *editor;
    wxString oldText;
    wxString newText;
  };
  std::vector<PendingEdit> edits;
  for (GroupCell *group : codeGroups) {
    EditorCell *editor = group->GetEditable();
    wxString newText;
    bool changed = false;
    for (auto const &tok : editor->GetAllTokens()) {
      TextStyle style = tok.GetTextStyle();
      if (style == TS_CODE_VARIABLE || style == TS_CODE_FUNCTION) {
        auto it = renameMap.find(tok.GetText());
        if (it != renameMap.end()) {
          newText += it->second;
          changed = true;
          continue;
        }
      }
      newText += tok.GetText();
    }
    if (changed)
      edits.push_back({group, editor, editor->GetValue(), std::move(newText)});
  }
  if (edits.empty())
    return;

  // Record one undo action per edited cell, chaining all but the last one
  // via TreeUndo_AppendAction() so the whole batch undoes as a single step
  // (see TOCdnd()/SetCellStyle() for the same chaining pattern).
  GetTreeUndo().ClearRedoActionList();
  for (size_t i = 0; i < edits.size(); ++i) {
    const PendingEdit &edit = edits[i];
    GetTreeUndo().UndoStack().emplace_front(
        edit.group, edit.oldText,
        static_cast<long long>(edit.editor->SelectionStart()),
        static_cast<long long>(edit.editor->SelectionEnd()));
    if (i + 1 < edits.size())
      TreeUndo_AppendAction();
    edit.editor->SetValue(edit.newText);
    edit.group->ResetInputLabel();
    edit.group->ResetSize();
  }

  SetSaved(false);
  RequestRedraw();
}

bool Worksheet::Autocomplete(AutoComplete::autoCompletionType type) {
  EditorCell *editor = GetActiveCell();

  if (!editor)
    return false;

  // The directory relative file names are completed against: the worksheet
  // file's directory - or, for a still-unsaved worksheet, the user's home
  // directory (where a freshly started maxima resolves relative names).
  wxString fileBaseDir = wxFileName(GetCurrentFile()).GetPath(wxPATH_GET_VOLUME);
  if (fileBaseDir.IsEmpty())
    fileBaseDir = wxGetHomeDir();

  wxString partial;
  if (type != AutoComplete::esccommand) {
    editor->SelectWordUnderCaret(false, false, true);
    partial = editor->GetSelectionString();

    // If the word we are autocompleting is a placeholder for a file name
    // we want to autocomplete file names, instead.
    if ((type == AutoComplete::command) &&
        ((partial == wxS("file_name")) || (partial == wxS("filename")) ||
         (partial == wxS("file")) || (partial == wxS("S")) ||
         (partial == wxS("imagename")) || (partial == wxS("path")) ||
         (partial == wxS("compiled_filename")) ||
         (partial == wxS("lisp_filename")))) {
      size_t left = editor->SelectionLeft();
      size_t right = editor->SelectionRight();
      wxString text = editor->GetValue();
      if ((left > 0) && (right < text.Length()) && (text[left - 1] == wxS('<')) &&
          (text[right] == wxS('>'))) {
        editor->SetSelection(left - 1, right + 1);
        partial = wxS("\"");
        type = AutoComplete::generalfile;
      }
    }
  }

  if (type == AutoComplete::command) {
    // Let's look if we want to complete a unit instead of a command.
    bool inEzUnit = true;
    wxString frontOfSelection = editor->TextInFrontOfSelection();
    int positionOfEzunitStart = frontOfSelection.rfind(wxS('`'));

    if (positionOfEzunitStart != wxNOT_FOUND) {
      frontOfSelection = frontOfSelection.Mid(static_cast<std::size_t>(positionOfEzunitStart) + 1);
      int numberOfParenthesis = 0;

      for (const wxChar ch : frontOfSelection) {
        if ((!wxIsalnum(ch)) && (ch != wxS('(')) && (ch != wxS(')')) &&
            (ch != wxS('*')) && (ch != wxS('/')))
          inEzUnit = false;

        if (ch == wxS('('))
          numberOfParenthesis++;
        if (ch == wxS(')')) {
          numberOfParenthesis--;
          if (numberOfParenthesis < 0)
            inEzUnit = false;
        }
      }
    } else
      inEzUnit = false;
    if (inEzUnit)
      type = AutoComplete::unit;

    // If we don't have a unit to complete we perhaps want to autocomplete a
    // package name or the name of a demo file
    if (!inEzUnit) {
      wxString currentCommand = editor->GetCurrentCommand();
      if ((currentCommand == wxS("load")) ||
          (currentCommand == wxS("batchload")) ||
          (currentCommand == wxS("batch")) ||
          (currentCommand == wxS("opena")) ||
          (currentCommand == wxS("opena_binary")) ||
          (currentCommand == wxS("openr")) ||
          (currentCommand == wxS("openr_binary")) ||
          (currentCommand == wxS("openw")) ||
          (currentCommand == wxS("openw_binary")) ||
          (currentCommand == wxS("show_image")) ||
          (currentCommand == wxS("read_array")) ||
          (currentCommand == wxS("read_list")) ||
          (currentCommand == wxS("read_matrix")) ||
          (currentCommand == wxS("read_binary_array")) ||
          (currentCommand == wxS("read_binary_list")) ||
          (currentCommand == wxS("read_binary_matrix")) ||
          (currentCommand == wxS("read_hashed_array")) ||
          (currentCommand == wxS("read_nested_list")) ||
          (currentCommand == wxS("write_data")) ||
          (currentCommand == wxS("write_binary_data"))) {
        type = AutoComplete::generalfile;
        if ((currentCommand == wxS("load")) ||
            (currentCommand == wxS("batchload")) ||
            (currentCommand == wxS("batch")))
          type = AutoComplete::loadfile;

        if (partial.empty())
          partial = wxString("\"");
      }

      if (currentCommand == wxS("demo")) {
        type = AutoComplete::demofile;
        if (partial.empty())
          partial = wxString("\"");
      }

      if ((type == AutoComplete::demofile) ||
          (type == AutoComplete::loadfile) ||
          (type == AutoComplete::generalfile)) {
        if (partial.at(0) != wxS('\"')) {
          partial = wxS("\"") + partial;
          // If the editor auto-adds a closing quote this causes auto-completion
          // to fail
          editor->ReplaceSelection(editor->GetSelectionString(), partial, true,
                                   false, true);
        }
        // Strip a closing quote (e.g. the editor's auto-added one) - but only
        // if there is more than the opening quote: a partial consisting of
        // just "\"" ends with a quote too, and stripping it would eat the
        // opening quote on every further completion attempt.
        if ((partial.Length() > 1) && (partial.EndsWith("\"")) &&
            (!(partial.EndsWith("\\\"")))) {
          partial = partial.Left(partial.Length() - 1);
          editor->ReplaceSelection(editor->GetSelectionString(), partial, true);
        }
      }

      if ((type == AutoComplete::command) && (partial.at(0) == wxS('\"')))
        type = AutoComplete::generalfile;

      if (type == AutoComplete::demofile)
        m_autocomplete.UpdateDemoFiles(
                                       partial, fileBaseDir);

      if (type == AutoComplete::loadfile)
        m_autocomplete.UpdateLoadFiles(
                                       partial, fileBaseDir);

      if (type == AutoComplete::generalfile)
        m_autocomplete.UpdateGeneralFiles(
                                          partial, fileBaseDir);
    }
  }

  if (type == AutoComplete::command) {
    // Update the list of words that might not be defined as maxima function or
    // variable but that still appear on the workSheet.
    m_autocomplete.ClearWorksheetWords();
    for (auto &tmp : OnList(GetTree())) {
      // Don't collect the current word as possible autocompletion.
      if (&tmp != GetActiveCell()->GetGroup()) {
        // Only collect words from Code Cells.
        if ((tmp.GetGroupType() == GC_TYPE_CODE) && tmp.GetEditable())
          m_autocomplete.AddWorksheetWords(tmp.GetEditable()->GetWordList());
      } else {
        if ((tmp.GetGroupType() == GC_TYPE_CODE) && tmp.GetEditable()) {
          auto const &wordList = tmp.GetEditable()->GetWordList();

          // The current unfinished word is no valid autocompletion, if there is
          // such a thing.
          if (!partial.empty()) {
            // Don't remove the current word from autocompletion if it never has
            // been added (which happens if autocompletion is called when the
            // cursor is directly followed by the next command without a space
            // or similar inbetween)
            auto partialAt =
              std::ranges::find(wordList, partial);
            m_autocomplete.AddWorksheetWords(wordList.begin(), partialAt);
            if (partialAt != wordList.end())
              m_autocomplete.AddWorksheetWords(std::next(partialAt),
                                               wordList.end());
          } else
            m_autocomplete.AddWorksheetWords(wordList);
        }
      }
    }
  }

  m_completions = m_autocomplete.CompleteSymbol(std::move(partial), type);
  std::ranges::sort(m_completions);
  m_autocompleteTemplates = (type == AutoComplete::tmplte);

  /// No completions - clear the selection and return false
  if (m_completions.size() == 0) {
    editor->ClearSelection();
    return false;
  }

  /// If there is only one completion, use it
  if ((m_completions.size() == 1) && (type != AutoComplete::esccommand)) {
    std::size_t start, end;
    editor->GetSelection(&start, &end);

    editor->ReplaceSelection(editor->GetSelectionString(), m_completions.at(0),
                             true, false, true);
    editor->ClearSelection();
    editor->CaretToPosition(start);

    if (type != AutoComplete::tmplte || !editor->FindNextTemplate())
      editor->CaretToPosition(start + m_completions.at(0).Length());

    editor->ResetSize();
    editor->GetGroup()->ResetSize();
    RequestRecalculation(editor->GetGroup());

    RequestRedraw();
  }

  /// If there are more than one completions, popup a menu
  else {
    // Find the position for the popup menu
    RecalculateIfNeeded();
    wxPoint pos = editor->PositionToPoint();
    // There might be no current point yet in this EditorCell.
    if ((pos.x < 0) || (pos.y < 0))
      pos = editor->GetGroup()->GetCurrentPoint();
    wxASSERT((pos.x >= 0) && (pos.y >= 0));
    CalcScrolledPosition(pos.x, pos.y, &pos.x, &pos.y);
    // The popup menu appears half a character too high.
    pos.y +=
      m_configuration->Scale_Px(m_configuration->GetFontSize(TS_TEXT)).Get();
    wxASSERT(!m_autocompletePopup);
    m_autocompletePopup = new AutocompletePopup(this, editor, &m_autocomplete,
                                                type, &m_autocompletePopup,
                                                fileBaseDir);

    // If necessary: Scroll right or down so that the pop-up is visible as a
    // whole.
    wxPoint topleft;
    CalcUnscrolledPosition(0, 0, &topleft.x, &topleft.y);
    int width;
    int height;
    GetClientSize(&width, &height);
    if ((pos.x >= 0) && (pos.y >= 0))
      m_autocompletePopup->SetPosition(pos);
    m_autocompletePopup->Create(this);
    // Create() filters the completions again, which can already end the
    // completion and destroy the popup.
    if (!m_autocompletePopup)
      return true;
    m_autocompletePopup->SetFocus();
    wxRect popupRect = m_autocompletePopup->GetRect();
    wxRect screenRect = wxRect(topleft, topleft + wxPoint(width, height));
    if (screenRect.GetRight() < popupRect.GetRight())
      screenRect.SetLeft(screenRect.GetLeft() + popupRect.GetRight() -
                         screenRect.GetRight());
    if (screenRect.GetBottom() < popupRect.GetBottom())
      screenRect.SetTop(screenRect.GetTop() + popupRect.GetBottom() -
                        screenRect.GetBottom());
    if (screenRect.GetTopLeft() != topleft) {
      Scroll(screenRect.GetTopLeft());
      RequestRedraw();
    }
  }
  return true;
}

void Worksheet::OnComplete(wxCommandEvent &event) {
  if (!GetActiveCell())
    return;

  EditorCell *editor = GetActiveCell();
  int caret = editor->GetCaretPosition();

  int item = event.GetId() - EventIDs::popid_autocomplete_keyword1;
  wxASSERT(item >= 0);
  wxASSERT(item < EventIDs::NumberOfAutocompleteKeywords);

  if (!editor->GetSelectionString().empty())
    editor->ReplaceSelection(editor->GetSelectionString(),
                             m_completions.at(item),
                             true, false, true);
  else
    editor->InsertText(m_completions.at(item));

  if (m_autocompleteTemplates) {
    std::size_t sel_start, sel_end;
    editor->GetSelection(&sel_start, &sel_end);
    editor->ClearSelection();

    editor->CaretToPosition(caret);
    if (!editor->FindNextTemplate())
      editor->CaretToPosition(
                              sel_start +
                              m_completions.at(item).Length());
  }

  editor->ResetSize();
  editor->GetGroup()->ResetSize();
  RequestRecalculation(editor->GetGroup());

  RequestRedraw();
}

bool Worksheet::SectioningMoveIn(GroupCell *parent) {
  if (!parent)
    return false;

  std::list<GroupCell *> sections;
  GroupType type = parent->GetGroupType();
  for (auto &tmp : OnList(parent)) {
    if ((&tmp != parent) &&
        (!tmp.IsLesserGCType(type)))
      break;
    // The headings folded away in here have to move along
    if (tmp.GetHiddenTree()) {
      tmp.Unfold();
      FoldOccurred();
    }
    if (tmp.IsHeading())
      sections.push_back(&tmp);
  }

  for (auto &tmp : sections) {
    switch (tmp->GetGroupType()) {
    case GC_TYPE_HEADING6:
      break;
    case GC_TYPE_HEADING5:
      SetCellStyle(tmp, GC_TYPE_HEADING6);
      break;
    case GC_TYPE_SUBSUBSECTION:
      SetCellStyle(tmp, GC_TYPE_HEADING5);
      break;
    case GC_TYPE_SUBSECTION:
      SetCellStyle(tmp, GC_TYPE_SUBSUBSECTION);
      break;
    case GC_TYPE_SECTION:
      SetCellStyle(tmp, GC_TYPE_SUBSECTION);
      break;
    case GC_TYPE_TITLE:
      SetCellStyle(tmp, GC_TYPE_SECTION);
      break;
    default:
      wxASSERT_MSG(false, _("Bug: Encountered a heading I don't know how to "
                            "move in one sectioning unit"));
      return false;
    }
  }
  return true;
}

bool Worksheet::SectioningMoveOut(GroupCell *parent) {
  // parent may be null: it comes from the TOC's "right-clicked" cell, which can
  // be destroyed before this menu command runs (matches SectioningMoveIn).
  if (!parent)
    return false;
  if (!parent->SectioningCanMoveOut())
    return false;

  GroupType type = parent->GetGroupType();
  std::list<GroupCell *> sections;
  for (auto &tmp : OnList(parent)) {
    if ((&tmp != parent) &&
        (!tmp.IsLesserGCType(type)))
      break;
    // The headings folded away in here have to move along
    if (tmp.GetHiddenTree()) {
      tmp.Unfold();
      FoldOccurred();
    }
    if (tmp.IsHeading())
      sections.push_back(&tmp);
  }
  for (auto &tmp : sections) {
    switch (tmp->GetGroupType()) {
    case GC_TYPE_HEADING6:
      SetCellStyle(tmp, GC_TYPE_HEADING5);
      break;
    case GC_TYPE_HEADING5:
      SetCellStyle(tmp, GC_TYPE_SUBSUBSECTION);
      break;
    case GC_TYPE_SUBSUBSECTION:
      SetCellStyle(tmp, GC_TYPE_SUBSECTION);
      break;
    case GC_TYPE_SUBSECTION:
      SetCellStyle(tmp, GC_TYPE_SECTION);
      break;
    case GC_TYPE_SECTION:
      SetCellStyle(tmp, GC_TYPE_TITLE);
      break;
    case GC_TYPE_TITLE:
      wxASSERT_MSG(false,
                   _("Bug: Trying to move a title out by one sectioning unit"));
      break;
    default:
      wxASSERT_MSG(false, _("Bug: Encountered a heading I don't know how to "
                            "move out one sectioning unit"));
      return false;
    }
  }
  return true;
}

void Worksheet::SetActiveCellText(const wxString &text) {
  EditorCell *active = GetActiveCell();
  if (active) {
    GroupCell *parent = active->GetGroup();
    if (parent->GetGroupType() == GC_TYPE_CODE && parent->IsMainInput(active)) {
      active->SaveValue();
      active->SetValue(text);
      active->ResetSize();
      active->ResetSize_Recursively();
      parent->ResetSize();
      parent->ResetSize_Recursively();
      parent->ResetInputLabel();
      RequestRecalculation(parent);
      RequestRedraw(parent);
    }
  } else
    OpenHCaret(text);
}

bool Worksheet::InsertText(const wxString &text) {
  CloseAutoCompletePopup();

  if (GetActiveCell()) {
    if (GCContainsCurrentQuestion(GetActiveCell()->GetGroup())) {
      m_followEvaluation = true;
      OpenQuestionCaret(text);
    } else {
      GetActiveCell()->InsertText(text);
      RequestRecalculation(GetActiveCell()->GetGroup());
      RequestRedraw(GetActiveCell()->GetGroup());
    }
  } else
    OpenHCaret(text);
  return true;
}

void Worksheet::OpenNextOrCreateCell() {
  if (GetHCaretCursor().Position() && GetHCaretCursor().Position()->GetNext()) {
    SetSelection(GetHCaretCursor().Position());
    ActivateNextInput();
  } else
    OpenHCaret();
}

void Worksheet::SelectGroupCell(GroupCell *cell) {
  SetSelection(cell);
  GetHCaretCursor().Deactivate();
  SetActiveCell(nullptr);
  if (cell) {
    if (GCContainsCurrentQuestion(cell)) {
      FollowEvaluation(true);
      OpenQuestionCaret();
    }
    GetHCaretCursor().SetSelectionEnd(cell);
    GetHCaretCursor().SetSelectionStart(cell);
  }
}

void Worksheet::OnFollow() {
  if (!GetWorkingGroup())
    return;

  FollowEvaluation(true);
  if (GCContainsCurrentQuestion(GetWorkingGroup())) {
    OpenQuestionCaret();
    ScheduleScrollToCell(GetWorkingGroup(), false);
  } else {
    if (GetWorkingGroup()->RevealHidden()) {
      FoldOccurred();
      RequestRecalculation();
    }
    SetSelection(GetWorkingGroup());
    SetHCaret(GetWorkingGroup());
    ScheduleScrollToCell(GetWorkingGroup(), false);
  }
}

Worksheet::MathMLDataObject::MathMLDataObject()
  : wxCustomDataObject(m_mathmlFormat) {}

Worksheet::MathMLDataObject::MathMLDataObject(const wxString &data)
  : wxCustomDataObject(m_mathmlFormat), m_databuf(data.utf8_str())

{
  SetData(m_databuf.length(), m_databuf.data());
}

Worksheet::wxmDataObject::wxmDataObject() : wxCustomDataObject(m_wxmFormat) {}

Worksheet::wxmDataObject::wxmDataObject(const wxString &data) :
  wxCustomDataObject(m_wxmFormat),
  m_databuf(data.utf8_str()){
  SetData(m_databuf.length(), m_databuf.data());
}

Worksheet::MathMLDataObject2::MathMLDataObject2()
  : wxCustomDataObject(m_mathmlFormat2) {}

Worksheet::MathMLDataObject2::MathMLDataObject2(const wxString &data)
  : wxCustomDataObject(m_mathmlFormat2),
    m_databuf(data.utf8_str())
{
  SetData(m_databuf.length(), m_databuf.data());
}

Worksheet::RtfDataObject::RtfDataObject() : wxCustomDataObject(m_rtfFormat) {}

Worksheet::RtfDataObject::RtfDataObject(const wxString &data)
  : wxCustomDataObject(m_rtfFormat),
    m_databuf(data.utf8_str())
{
  SetData(m_databuf.length(), m_databuf.data());
}

Worksheet::RtfDataObject2::RtfDataObject2()
  : wxCustomDataObject(m_rtfFormat2) {}

Worksheet::RtfDataObject2::RtfDataObject2(const wxString &data)
  : wxCustomDataObject(m_rtfFormat2),
    m_databuf(data.utf8_str())
{
  SetData(m_databuf.length(), m_databuf.data());
}

Worksheet::RtfDataObject3::RtfDataObject3()
  : wxCustomDataObject(m_rtfFormat3) {}

Worksheet::RtfDataObject3::RtfDataObject3(const wxString &data)
  : wxCustomDataObject(m_rtfFormat3),
    m_databuf(data.utf8_str())
{
  SetData(m_databuf.length(), m_databuf.data());
}

wxString Worksheet::RTFStart() const {
  return WorksheetExport::RTFStart(m_configuration);
}

wxString Worksheet::RTFEnd() const {
  return WorksheetExport::RTFEnd();
}

void Worksheet::OnMouseCaptureLost(wxMouseCaptureLostEvent &) {
  m_leftDown = false;
}

#if wxUSE_ACCESSIBILITY
int Worksheet::GetAccessibilityId(Cell *cell) const {
  if (!cell)
    return 0;

  // Find the top-most group containing this cell
  GroupCell *targetGroup = cell->GetGroup();
  while (targetGroup && targetGroup->GetGroup() != targetGroup) {
    targetGroup = targetGroup->GetGroup();
  }

  int id = 0;
  for (GroupCell *tmp = GetTree(); tmp; tmp = tmp->GetNext()) {
    id++;
    if (tmp == targetGroup)
      return id;
  }
  return 0;
}

Worksheet::AccessibilityInfo::AccessibilityInfo(wxWindow *parent,
                                                Worksheet *worksheet)
  : wxAccessible(worksheet->GetTargetWindow()) {
  m_worksheet = worksheet;
  m_parent = parent;
}

wxAccStatus Worksheet::AccessibilityInfo::CaretAccessibilityInfo::GetName(int WXUNUSED(childId), wxString *name) {
  if (name)
    return (*name = _("Cursor")), wxACC_OK;
  return wxACC_FAIL;
}

wxAccStatus Worksheet::AccessibilityInfo::CaretAccessibilityInfo::GetDescription(int WXUNUSED(childId), wxString *description) {
  if (description)
    return (*description = _("Insertion point between cells")), wxACC_OK;
  return wxACC_FAIL;
}

wxAccStatus Worksheet::AccessibilityInfo::CaretAccessibilityInfo::GetParent(wxAccessible **parent) {
  if (parent)
    return (*parent = m_parent), wxACC_OK;
  return wxACC_FAIL;
}

wxAccStatus Worksheet::AccessibilityInfo::CaretAccessibilityInfo::GetChildCount(int *childCount) {
  if (childCount)
    return (*childCount = 0), wxACC_OK;
  return wxACC_FAIL;
}

wxAccStatus Worksheet::AccessibilityInfo::CaretAccessibilityInfo::GetChild(int childId, wxAccessible **child) {
  if (childId == 0 && child)
    return (*child = this), wxACC_OK;
  return wxACC_FAIL;
}

wxAccStatus Worksheet::AccessibilityInfo::CaretAccessibilityInfo::GetRole(int childId, wxAccRole *role) {
  if (childId == 0 && role)
    return (*role = wxROLE_SYSTEM_CARET), wxACC_OK;
  return wxACC_FAIL;
}

int Worksheet::AccessibilityInfo::SelectionChildId() const {
  int count = 0;
  for ([[maybe_unused]] const auto &c : OnList(m_worksheet->GetTree()))
    count++;
  return count + 2;
}

bool Worksheet::AccessibilityInfo::HasOutputSelection(const Worksheet *worksheet) {
  const auto &start = worksheet->GetDocumentCellPointers().GetSelectionStart();
  return start && (start->GetType() != MC_TYPE_GROUP);
}

wxAccStatus Worksheet::AccessibilityInfo::SelectionAccessibilityInfo::GetName(int WXUNUSED(childId), wxString *name) {
  if (!name)
    return wxACC_FAIL;
  *name = OutCommon::AccessibleText(m_worksheet->CopySelection().get());
  return wxACC_OK;
}

wxAccStatus Worksheet::AccessibilityInfo::SelectionAccessibilityInfo::GetParent(wxAccessible **parent) {
  if (parent)
    return (*parent = m_parent), wxACC_OK;
  return wxACC_FAIL;
}

wxAccStatus Worksheet::AccessibilityInfo::SelectionAccessibilityInfo::GetChildCount(int *childCount) {
  if (childCount)
    return (*childCount = 0), wxACC_OK;
  return wxACC_FAIL;
}

wxAccStatus Worksheet::AccessibilityInfo::SelectionAccessibilityInfo::GetChild(int childId, wxAccessible **child) {
  if (childId == 0 && child)
    return (*child = this), wxACC_OK;
  return wxACC_FAIL;
}

wxAccStatus Worksheet::AccessibilityInfo::SelectionAccessibilityInfo::GetRole(int childId, wxAccRole *role) {
  if (childId == 0 && role)
    return (*role = wxROLE_SYSTEM_EQUATION), wxACC_OK;
  return wxACC_FAIL;
}

wxAccStatus Worksheet::AccessibilityInfo::SelectionAccessibilityInfo::GetState(int childId, long *state) {
  if (childId != 0 || !state)
    return wxACC_FAIL;
  *state = wxACC_STATE_SYSTEM_READONLY | wxACC_STATE_SYSTEM_SELECTABLE;
  if (HasOutputSelection(m_worksheet))
    *state |= wxACC_STATE_SYSTEM_SELECTED | wxACC_STATE_SYSTEM_FOCUSED;
  else
    *state |= wxACC_STATE_SYSTEM_INVISIBLE;
  return wxACC_OK;
}

wxAccStatus Worksheet::AccessibilityInfo::GetName(int childId, wxString *name) {
  if (!name)
    return wxACC_FAIL;

  if (childId == 0) {
    *name = _("wxMaxima worksheet");
    return wxACC_OK;
  }

  wxAccessible *child = nullptr;
  if (GetChild(childId, &child) == wxACC_OK && child)
    return child->GetName(0, name);

  return wxACC_FAIL;
}

wxAccStatus Worksheet::AccessibilityInfo::GetState(int childId, long *state) {
  if (!state)
    return wxACC_FAIL;

  if (childId == 0) {
    *state = wxACC_STATE_SYSTEM_FOCUSABLE;
    if (m_worksheet->HasFocus())
      *state |= wxACC_STATE_SYSTEM_FOCUSED;
    return wxACC_OK;
  }

  wxAccessible *child = nullptr;
  if (GetChild(childId, &child) == wxACC_OK && child)
    return child->GetState(0, state);

  return wxACC_FAIL;
}

wxAccStatus Worksheet::AccessibilityInfo::GetChildCount(int *childCount) {
  if (!childCount)
    return wxACC_FAIL;

  *childCount = 0;
  for ([[maybe_unused]] const auto &cell : OnList(m_worksheet->GetTree()))
    (*childCount)++;

  (*childCount)++; // The caret
  (*childCount)++; // The selected output, see SelectionAccessibilityInfo

  return wxACC_OK;
}

wxAccStatus Worksheet::AccessibilityInfo::GetChild(int childId,
                                                   wxAccessible **child) {
  if (!child)
    return wxACC_FAIL;

  if (childId == 0) {
    *child = this;
    return wxACC_OK;
  }

  int count = 0;
  GroupCell *cell = m_worksheet->GetTree();
  for (int i = 1; cell && i < childId; ++i) {
    cell = cell->GetNext();
    count++;
  }

  if (cell) {
    *child = cell->GetAccessible();
    return wxACC_OK;
  } else {
    // If it's the caret
    int totalCount = 0;
    for ([[maybe_unused]] const auto &c : OnList(m_worksheet->GetTree())) totalCount++;
    if (childId == totalCount + 1) {
      if (!m_caretAccessible) {
         m_caretAccessible = new CaretAccessibilityInfo(this, m_worksheet);
      }
      *child = m_caretAccessible;
      return wxACC_OK;
    }
    if (childId == SelectionChildId()) {
      if (!m_selectionAccessible)
        m_selectionAccessible = new SelectionAccessibilityInfo(this, m_worksheet);
      *child = m_selectionAccessible;
      return wxACC_OK;
    }
  }

  return wxACC_FAIL;
}

wxAccStatus
Worksheet::AccessibilityInfo::GetDefaultAction(int childId,
                                               wxString *actionName) {
  if (!actionName)
    return wxACC_FAIL;

  if (childId == 0) {
    *actionName = _("Type");
    return wxACC_OK;
  }

  wxAccessible *acc = nullptr;
  if (GetChild(childId, &acc) == wxACC_OK && acc)
    return acc->GetDefaultAction(0, actionName);

  return wxACC_FAIL;
}

wxAccStatus Worksheet::AccessibilityInfo::GetParent(wxAccessible **parent) {
  if (!parent)
    return wxACC_FAIL;

  // This object IS the worksheet window's accessible (it is attached via
  // SetAccessible), so its parent is the parent *window's* accessible -- NOT
  // itself. Returning m_worksheet->GetAccessible() here returned `this`, so a
  // screen reader walking up the parent chain looped self->self forever and
  // hung. Let wxWidgets derive the real parent from the window hierarchy.
  *parent = nullptr;
  return wxACC_NOT_IMPLEMENTED;
}

wxAccStatus Worksheet::AccessibilityInfo::GetFocus(int *childId,
                                                  wxAccessible **child) {
  if (!m_worksheet->HasFocus()) {
    if (childId)
      *childId = 0;
    if (child)
      *child = nullptr;
    return wxACC_FALSE;
  }

  if (m_worksheet->HCaretActive()) {
    int totalCount = 0;
    for ([[maybe_unused]] const auto &c : OnList(m_worksheet->GetTree())) totalCount++;
    if (childId)
      *childId = totalCount + 1;
    if (child) {
      if (!m_caretAccessible) {
         m_caretAccessible = new CaretAccessibilityInfo(this, m_worksheet);
      }
      *child = m_caretAccessible;
    }
    return wxACC_OK;
  }

  if (HasOutputSelection(m_worksheet)) {
    if (childId)
      *childId = SelectionChildId();
    if (child) {
      if (!m_selectionAccessible)
        m_selectionAccessible = new SelectionAccessibilityInfo(this, m_worksheet);
      *child = m_selectionAccessible;
    }
    return wxACC_OK;
  }

  Cell *activeCell = m_worksheet->GetActiveCell();
  int id = m_worksheet->GetAccessibilityId(activeCell);

  if (id > 0) {
    if (childId)
      *childId = id;
    if (child) {
      GroupCell *cell = m_worksheet->GetTree();
      for (int i = 1; cell && i < id; ++i)
        cell = cell->GetNext();
      *child = cell ? cell->GetAccessible() : nullptr;
    }
    return wxACC_OK;
  }

  if (childId)
    *childId = 0;
  if (child)
    *child = this;

  return wxACC_OK;
}

wxAccStatus Worksheet::AccessibilityInfo::GetLocation(wxRect &rect,
                                                      int elementId) {
  if (elementId == 0) {
    rect = m_worksheet->GetScreenRect();
    return wxACC_OK;
  }

  wxAccessible *acc = nullptr;
  GetChild(elementId, &acc);
  return (acc && acc != this) ? acc->GetLocation(rect, 0) : wxACC_FAIL;
}

wxAccStatus Worksheet::AccessibilityInfo::HitTest(const wxPoint &pt,
                                                  int *childId,
                                                  wxAccessible **childObject) {
  wxRect currentRect = m_worksheet->GetScreenRect();
  if (!currentRect.Contains(pt)) {
    if (childId)
      *childId = 0;
    if (childObject)
      *childObject = nullptr;
    return wxACC_FALSE;
  }

  int id = 0;
  for (Cell *cell = m_worksheet->GetTree(); cell; cell = cell->GetNext()) {
    id++;
    Cell *childCell = nullptr;
    if (cell->HitTest(pt, childId, &childCell) == wxACC_OK) {
      if (childId)
        *childId = id;
      if (childObject)
        *childObject = cell->GetAccessible();
      return wxACC_OK;
    }
  }

  if (childId)
    *childId = 0;
  if (childObject)
    *childObject = this;
  return wxACC_OK;
}

wxAccStatus
Worksheet::AccessibilityInfo::GetDescription(int childId,
                                             wxString *description) {
  if (!description)
    return wxACC_FAIL;

  if (childId == 0) {
    *description = _("The worksheet containing maxima's input and output");
    return wxACC_OK;
  }

  wxAccessible *child;
  if (GetChild(childId, &child) == wxACC_OK && child)
    return child->GetDescription(0, description);

  *description = wxString{};
  return wxACC_FAIL;
}

wxAccStatus Worksheet::AccessibilityInfo::GetRole(int childId,
                                                  wxAccRole *role) {
  if (!role)
    return wxACC_FAIL;

  if (childId == 0) {
    // A worksheet is a document (a sequence of cells), not a bare panel: a
    // document role lets screen readers treat it as readable content.
    *role = wxROLE_SYSTEM_DOCUMENT;
    return wxACC_OK;
  }

  wxAccessible *child;
  if (GetChild(childId, &child) == wxACC_OK && child)
    return child->GetRole(0, role);

  return wxACC_FAIL;
}

#endif

// Define the static variable that contains the format info for placing MathMl
// on the clip board
wxDataFormat Worksheet::m_mathmlFormat;
wxDataFormat Worksheet::m_mathmlFormat2;
wxDataFormat Worksheet::m_rtfFormat;
wxDataFormat Worksheet::m_rtfFormat2;
wxDataFormat Worksheet::m_rtfFormat3;
wxDataFormat Worksheet::m_wxmFormat;
wxDataFormat Worksheet::m_xmlFormat;
std::mutex Worksheet::m_drawDCLock;

void Worksheet::UpdateTableOfContents()
{
  wxWindow *topLevelWindow = this;
  while(topLevelWindow->GetParent())
    topLevelWindow = topLevelWindow->GetParent();
  wxCommandEvent *event = new wxCommandEvent(TOC_UPDATE_NEEDED_EVENT);
  topLevelWindow->GetEventHandler()->QueueEvent(event);
}

wxDEFINE_EVENT(TOC_UPDATE_NEEDED_EVENT, wxCommandEvent);
