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
  Implements wxm::ChildHasEnded() and wxm::WaitForChildToEnd().
*/

#include "ChildProcess.h"
#include <wx/process.h>
#include <wx/utils.h>

#ifndef __WXMSW__
#include <sys/types.h>
#include <sys/wait.h>
#include <csignal>
#endif

bool wxm::ChildHasEnded(long pid) {
  // No process has such an id; passed on to kill() it would mean a whole
  // process group, or every process (see the header).
  if (pid <= 0)
    return true;
#if !defined(__WXMSW__) && defined(WNOWAIT)
  // Zeroed, as POSIX asks: with WNOHANG and no child to report, waitid()
  // returns 0 without telling whether it filled in anything.
  siginfo_t info{};
  if (waitid(P_PID, static_cast<id_t>(pid), &info, WEXITED | WNOHANG | WNOWAIT) == 0)
    return info.si_pid == static_cast<pid_t>(pid);
  // Not a child of ours (any more): wxWidgets may have collected its exit
  // status already. Then nothing keeps an ended process in the process table.
#endif
  return !wxProcess::Exists(static_cast<int>(pid));
}

bool wxm::WaitForChildToEnd(long pid, std::chrono::milliseconds timeout) {
  constexpr std::chrono::milliseconds pollInterval(50);
  for (std::chrono::milliseconds waited(0); !ChildHasEnded(pid); waited += pollInterval) {
    if (waited >= timeout)
      return false;
    wxMilliSleep(static_cast<unsigned long>(pollInterval.count()));
  }
  return true;
}
