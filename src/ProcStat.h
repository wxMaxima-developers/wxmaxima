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
  Reads the CPU time of a process from the text Linux keeps in /proc/<pid>/stat.

  Without any GUI or file access, so a unit test can check it.
*/

#ifndef PROCSTAT_H
#define PROCSTAT_H

#include <optional>
#include <wx/string.h>
#include <wx/tokenzr.h>

namespace wxm {

//! What wxMaxima needs from a line of /proc/<pid>/stat
struct ProcStat {
  long parentPid = 0;
  long processGroup = 0;
  //! User plus system time, in clock ticks (sysconf(_SC_CLK_TCK) per second)
  long long cpuTicks = 0;
};

/*! Parses the contents of /proc/<pid>/stat (see "man 5 proc")

  The line is "pid (command) state ppid pgrp ... utime stime ...". The command
  may contain blanks and parentheses itself, so only what follows the last ")"
  can be split at the blanks.
*/
inline std::optional<ProcStat> ParseProcStat(const wxString &line) {
  const int commandEnd = line.Find(wxS(')'), true);
  if (commandEnd == wxNOT_FOUND)
    return {};
  wxStringTokenizer tokens(line.Mid(commandEnd + 1), wxS(" "));
  ProcStat result;
  tokens.GetNextToken(); // The state: A letter
  if (!tokens.GetNextToken().ToLong(&result.parentPid) ||
      !tokens.GetNextToken().ToLong(&result.processGroup))
    return {};
  // session, tty_nr, tpgid, flags, minflt, cminflt, majflt, cmajflt
  for (int i = 0; i < 8; i++)
    tokens.GetNextToken();
  wxLongLong_t userTicks = 0, systemTicks = 0;
  if (!tokens.GetNextToken().ToLongLong(&userTicks) ||
      !tokens.GetNextToken().ToLongLong(&systemTicks))
    return {};
  result.cpuTicks = userTicks + systemTicks;
  return result;
}

} // namespace wxm

#endif // PROCSTAT_H
