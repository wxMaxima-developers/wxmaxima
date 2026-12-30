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
  Closing a worksheet tab from the tab bar (GH #2883)
*/

#ifndef WXM_TABCLOSEREQUEST_H
#define WXM_TABCLOSEREQUEST_H

#include <functional>
#include <utility>
#include <wx/aui/auibook.h>

namespace wxm {
/*! Hands closing a tab from the tab bar to \p closePage

  wxAuiNotebook's default style gives the tab in front a close button and
  closes a tab on a middle click (wxAUI_NB_CLOSE_ON_ACTIVE_TAB,
  wxAUI_NB_MIDDLE_CLICK_CLOSE), and it does so by deleting the page itself.
  wxMaxima's pages are worksheets that their session still uses: the
  session's Maxima kept running, nothing asked whether to save the
  worksheet, and the next thing that looked at the session (closing the
  window, for example) used the deleted worksheet.

  So the notebook's own closing is vetoed, and \p closePage is called with
  the page instead, once the tab bar has finished handling the mouse. It is
  only called if that window still is one of the notebook's pages then.
*/
inline void RouteTabCloseRequests(wxAuiNotebook &notebook,
                                  std::function<void(wxWindow &page)> closePage) {
  notebook.Bind(wxEVT_AUINOTEBOOK_PAGE_CLOSE,
                [&notebook, closePage = std::move(closePage)](wxAuiNotebookEvent &event) {
    event.Veto();
    const int index = event.GetSelection();
    if ((index < 0) || (static_cast<size_t>(index) >= notebook.GetPageCount()))
      return;
    wxWindow *page = notebook.GetPage(index);
    // Not now: the tab bar is still handling the click, and closing the
    // tab can show a dialog, end a process and remove the page.
    notebook.CallAfter([&notebook, closePage, page] {
      if (notebook.GetPageIndex(page) != wxNOT_FOUND)
        closePage(*page);
    });
  });
}
} // namespace wxm

#endif // WXM_TABCLOSEREQUEST_H
