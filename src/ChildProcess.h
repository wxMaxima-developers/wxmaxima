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
  Declares wxm::ChildHasEnded() and wxm::WaitForChildToEnd(), which tell when
  a process wxMaxima started has ended.
*/

#ifndef CHILDPROCESS_H
#define CHILDPROCESS_H

#include <chrono>

namespace wxm {

/*! Whether a process wxMaxima started (with wxExecute()) has ended

  wxProcess::Exists() can't tell, on Unix: a child that has ended stays in
  the process table, as a "zombie", until its parent collects its exit
  status, and until then kill(pid, 0) -- all Exists() asks -- succeeds.
  wxWidgets collects that status from its event loop, so code waiting for a
  child to end without returning to the event loop saw it exist for as long
  as it waited.

  This asks the operating system whether the child has ended instead, and
  leaves its exit status where it is (WNOWAIT): wxWidgets still has to
  collect it in order to report the process's end to its wxProcess.

  A \p pid that isn't positive names no process, so there is nothing to
  wait for: the answer is true. Passed on to wxProcess::Exists() it would
  ask something else entirely, as kill() reads 0 as "my own process group"
  and -1 as "every process I may signal" -- and the latter always exists.
  For a process that isn't a child of ours the answer is whether a process
  of that id still exists at all.
*/
bool ChildHasEnded(long pid);

/*! Waits for a process wxMaxima started to end; false if it is still running

  Blocks without running the event loop, polling ChildHasEnded() every 50 ms
  for at most \p timeout. Returns at once if the process has ended already,
  or if \p pid isn't positive.
*/
bool WaitForChildToEnd(long pid, std::chrono::milliseconds timeout);

} // namespace wxm

#endif // CHILDPROCESS_H
