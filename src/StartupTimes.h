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
  Where the time goes while wxMaxima starts up.

  wxMaxima's start-up does many unrelated things one after another -- loading
  translations, reading the configuration, building the menus, the toolbar and
  about twenty sidebars, starting Maxima and waiting for its first prompt -- and
  none of them is slow enough on its own to stand out while debugging. So the
  start-up writes a time stamp to the log at each of these steps
  (View > Toggle log window, or --logtostderr): the time since the process was
  created, and how long the step since the previous mark took.

  The clock starts when the *process* was created, as far as the operating
  system tells us (MS Windows, Linux), so the time the loader spends mapping
  wxWidgets' and the C++ runtime's DLLs -- which a virus scanner may inspect
  one by one -- shows up as the first mark's step. Elsewhere the clock starts
  with this file's static initialisation.

  If the environment variable WXM_STARTUP_TIMES_FILE names a file, every mark
  is also appended to it. That is how CI measures the start-up on MS Windows,
  where the log window is hidden and a GUI program's stdout may never reach the
  console that started it.

  Marks stop being logged once Finished() has been called, which happens when
  Maxima's first prompt has arrived: a window opened later (File > New) would
  otherwise log time stamps that only measure how long the user waited.
*/

#ifndef WXM_STARTUPTIMES_H
#define WXM_STARTUPTIMES_H

#include <wx/string.h>

namespace wxm::startup {

/*! Logs a time stamp named \p what, see the file's description.

  Cheap enough to call anywhere: once Finished() has been called it does
  nothing but test a flag.
*/
void Mark(const wxString &what);

/*! Logs the last time stamp (\p what) and stops logging any more.

  Only the first call does anything, so every window may call it once its
  Maxima is ready.
*/
void Finish(const wxString &what);

//! Whether Finish() has been called
bool Finished();

/*! How long the process had existed when this file was initialised, in ms

  -1 if the operating system can't tell us.
*/
long ProcessAgeAtStaticInitMs();

/*! The text of one log line

  \param sinceStartMs    Time since the process was created
  \param sincePreviousMs Time since the previous mark
  \param what            The name of the mark
*/
wxString FormatMark(long sinceStartMs, long sincePreviousMs, const wxString &what);

} // namespace wxm::startup

#endif // WXM_STARTUPTIMES_H
