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
  Decides whether closing the last wxMaxima window has to end the program
  explicitly.

  wxWidgets ends the main loop when the last top-level window that "prevents
  the app from exiting" is destroyed -- and by default every top-level window
  does, visible or not. Some of them are invisible helpers that can outlive
  every window the user sees. The one found on Windows: a desktop notification
  ("Maxima has finished calculating.") is shown through a wxTaskBarIcon whose
  hidden wxTaskBarIconWindow wxWidgets keeps until the balloon times out or is
  clicked. On a machine nobody uses Windows doesn't count that timeout down,
  so a --batch run that happened to end while its window wasn't active never
  exited, and ctest killed it after 380 s. It hit about every second minGW CI
  job; an interactive user closing wxMaxima right after such a notification
  would have kept an invisible wxmaxima.exe running the same way.
*/

#ifndef WXM_LASTWINDOWEXIT_H
#define WXM_LASTWINDOWEXIT_H

class wxWindow;

namespace wxm {
/*! True if no top-level window other than \p closing is shown

  A window being deleted counts as gone. Hidden windows don't count: nobody
  can use them, so they are no reason to keep the program running once the
  last window the user sees has been closed.
*/
bool OnlyHiddenWindowsRemain(const wxWindow *closing);
} // namespace wxm

#endif // WXM_LASTWINDOWEXIT_H
