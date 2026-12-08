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
  A log target that holds on to everything logged before the log window exists.

  wxMaxima's log window can only be created once the appearance (light/dark)
  has been set, because on MS Windows that has to happen before the first
  top-level window exists (GH #2274). Anything logged before then used to go to
  wxWidgets' default target, wxLogGui -- which wxWidgets creates on demand and
  which shows every message it has collected in a *modal* message box as soon
  as it is flushed. Creating the log window flushes it. In a --batch run on a
  machine nobody looks at, that box waits forever: on the Windows CI the very
  first wxMaxima of a job re-registers the .wxmx file association and logs
  that it did, so that run sat in "Re-pointed the .wxmx file association" until
  ctest killed it, every time.

  EarlyLog is installed as the active log target first thing in OnInit(), so
  wxLogGui is never created. It flushes to nowhere; Replay() hands what it has
  collected to whatever target is active by then -- the log window.
*/

#ifndef WXM_EARLYLOG_H
#define WXM_EARLYLOG_H

#include <wx/log.h>
#include <wx/string.h>
#include <vector>

namespace wxm {

class EarlyLog : public wxLog {
public:
  //! The number of messages collected and not yet replayed.
  std::size_t Pending() const { return m_records.size(); }

  /*! Logs every collected message again, to the current active log target.

    Call it once the real log target is active. Does nothing if this object
    still is the active target, which would only collect them again.
  */
  void Replay() {
    if (wxLog::GetActiveTarget() == this)
      return;
    std::vector<Record> records;
    records.swap(m_records);
    for (const auto &record : records)
      wxLog::OnLog(record.level, record.msg, record.info);
  }

  //! Never shows anything: there is nothing to show it in yet.
  void Flush() override {}

protected:
  void DoLogRecord(wxLogLevel level, const wxString &msg,
                   const wxLogRecordInfo &info) override {
    m_records.push_back({level, msg, info});
  }

private:
  struct Record {
    wxLogLevel level;
    wxString msg;
    wxLogRecordInfo info;
  };
  std::vector<Record> m_records;
};

} // namespace wxm

#endif // WXM_EARLYLOG_H
