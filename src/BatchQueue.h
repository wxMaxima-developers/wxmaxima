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
  Decides which files of a --batch run may be evaluated now.

  Every file of a batch run gets a window and a Maxima of its own. Until
  2026-12 they were all started at once, so a batch run over a directory of
  worksheets started a Maxima for every file -- each taking a few hundred
  megabytes, SBCL's about a gigabyte -- and had them all fight for the
  processor. Now only a few of them run at a time, and the next file starts
  when one of them is done.
*/

#ifndef WXM_BATCHQUEUE_H
#define WXM_BATCHQUEUE_H

#include <wx/string.h>
#include <cstddef>
#include <deque>
#include <vector>

namespace wxm {

/*! The files of a --batch run that haven't been started yet

  A file counts as running from the moment TakeStartable() hands it out until
  JobEnded() is called for it. Whoever runs the files calls JobEnded() once a
  file's job no longer uses the processor: when its window closes (the file
  was evaluated and saved, or the run stopped with --exit-on-error), or when
  an error turns the window into one that waits for the user.
*/
class BatchQueue {
public:
  /*! \param files The files to evaluate, in the order they are started in
      \param maxRunning How many may run at a time. 0 counts as 1, as a
             queue that runs nothing would never end.
  */
  BatchQueue(std::vector<wxString> files, std::size_t maxRunning);

  /*! The waiting files that may start now, in the order they were given

    That is as many as are needed to have MaxRunning() of them running. Each
    of them counts as running from now on.
  */
  std::vector<wxString> TakeStartable();

  /*! One of the running files is done

    Called more often than files were handed out, it does nothing.
  */
  void JobEnded();

  //! How many of the files handed out haven't ended yet
  std::size_t Running() const { return m_running; }
  //! How many of the files haven't been handed out yet
  std::size_t Waiting() const { return m_waiting.size(); }
  //! How many files may run at a time
  std::size_t MaxRunning() const { return m_maxRunning; }

private:
  //! The files that haven't been handed out yet, the next one first
  std::deque<wxString> m_waiting;
  //! How many files may run at a time; at least 1
  std::size_t m_maxRunning;
  //! How many of the files handed out haven't ended yet
  std::size_t m_running = 0;
};

/*! How many files of a batch run may be evaluated at a time by default

  One per processor core (at least one): each file's Maxima is a process of
  its own, and most of a batch run's work is done there. --jobs overrides it.
*/
std::size_t DefaultBatchJobs();

} // namespace wxm

#endif // WXM_BATCHQUEUE_H
