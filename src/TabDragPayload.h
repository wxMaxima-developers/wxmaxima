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
  What a worksheet tab carries while it is dragged to another window (GH #2883)

  A tab can only move to another window of the same wxMaxima process, as its
  Maxima and its cells live in that process. So the drag carries the
  process id and which session it is, and a drop target only takes a tab
  whose process id is its own, and then only a session it can find among the
  windows' tabs: the session's address is a name to look up, never a pointer
  that is followed.
*/

#ifndef WXM_TABDRAGPAYLOAD_H
#define WXM_TABDRAGPAYLOAD_H

#include <cstdint>
#include <optional>
#include <wx/string.h>

namespace wxm {
//! The drag-and-drop format a worksheet tab is offered in
inline const wxString &TabDragFormatName() {
  static const wxString name(wxS("application/x-wxmaxima-worksheet-tab"));
  return name;
}

//! What a dragged tab carries: "wxmaxima-tab <process id> <session>"
inline wxString TabDragPayload(unsigned long processId, const void *session) {
  return wxString::Format(wxS("wxmaxima-tab %lu %llx"), processId,
                          static_cast<unsigned long long>(
                            reinterpret_cast<std::uintptr_t>(session)));
}

/*! The session a dragged tab names, if it comes from process \p processId

  \return nothing for anything else: another process's tab, or text that
  isn't a tab at all.
*/
inline std::optional<std::uintptr_t> SessionFromTabDragPayload(const wxString &payload,
                                                               unsigned long processId) {
  wxString rest;
  if (!payload.StartsWith(wxS("wxmaxima-tab "), &rest))
    return std::nullopt;
  const wxString pid = rest.BeforeFirst(wxS(' '));
  const wxString session = rest.AfterFirst(wxS(' '));
  unsigned long long pidValue = 0;
  unsigned long long sessionValue = 0;
  if (pid.IsEmpty() || session.IsEmpty() || !pid.ToULongLong(&pidValue) ||
      !session.ToULongLong(&sessionValue, 16) || (pidValue != processId) ||
      (sessionValue == 0))
    return std::nullopt;
  return static_cast<std::uintptr_t>(sessionValue);
}
} // namespace wxm

#endif // WXM_TABDRAGPAYLOAD_H
