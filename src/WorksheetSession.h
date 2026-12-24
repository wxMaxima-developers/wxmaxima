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
  The state of one worksheet's session: its Maxima, its evaluation, its file.

  See WorksheetSession and Doxygen/WorksheetSession.md (GH #2883).
*/

#ifndef WORKSHEETSESSION_H
#define WORKSHEETSESSION_H

/*! Everything a window holds once per worksheet

  Today a wxMaxima window holds exactly one worksheet, and the state that
  belongs to it -- the Maxima process and its sockets, the evaluation queue,
  what Maxima told us about itself, the file and its autosave -- lives in
  wxMaxima and wxMaximaFrame, mixed with what belongs to the window (menus,
  status bar, sidebars). This class is where the per-worksheet part is being
  moved, one cluster at a time and without changing behaviour, so that a
  window can later hold more than one worksheet (tabs) and a session can be
  tested without a frame.

  Doxygen/WorksheetSession.md lists every member of wxMaxima and
  wxMaximaFrame and says which of them end up here. Until the clusters have
  moved, this class is empty; the frame owns exactly one (wxMaximaFrame::Session()).

  A session will not stay a friend-accessible bag of state: once its members
  are here it gets a narrow interface back to its window (title, status bar,
  notifications, questions), which is what lets it run without one in a test.
*/
class WorksheetSession
{
public:
  WorksheetSession() = default;
  WorksheetSession(const WorksheetSession &) = delete;
  WorksheetSession &operator=(const WorksheetSession &) = delete;
  ~WorksheetSession() = default;
};

#endif // WORKSHEETSESSION_H
