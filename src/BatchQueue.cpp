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
  The files of a --batch run that haven't been started yet; see BatchQueue.h.
*/

#include "BatchQueue.h"

#include <algorithm>
#include <thread>
#include <utility>

namespace wxm {

BatchQueue::BatchQueue(std::vector<wxString> files, std::size_t maxRunning)
  : m_waiting(std::make_move_iterator(files.begin()),
              std::make_move_iterator(files.end())),
    m_maxRunning(std::max<std::size_t>(maxRunning, 1)) {}

std::vector<wxString> BatchQueue::TakeStartable() {
  std::vector<wxString> startable;
  while (!m_waiting.empty() && (m_running < m_maxRunning)) {
    startable.push_back(std::move(m_waiting.front()));
    m_waiting.pop_front();
    ++m_running;
  }
  return startable;
}

void BatchQueue::JobEnded() {
  if (m_running > 0)
    --m_running;
}

std::size_t DefaultBatchJobs() {
  // 0 if the number of cores can't be found out
  return std::max(1U, std::thread::hardware_concurrency());
}

} // namespace wxm
