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
  wxm::CurrentTarget, how a sidebar finds the worksheet it acts on.

  See Doxygen/WorksheetSession.md (GH #2883, step 5).
*/

#ifndef CURRENTTARGET_H
#define CURRENTTARGET_H

#include <concepts>
#include <functional>
#include <utility>

namespace wxm {

/*! Which object -- usually which worksheet -- a sidebar acts on, asked anew each time.

  A window will be able to hold several worksheets (GH #2883), while the
  sidebars exist once per window and must act on the worksheet in front.
  So a sidebar does not keep the pointer it was constructed with: it keeps
  this, which the window builds from a function returning its current
  worksheet, and every use asks that function again. Keep it that way --
  copying the result into a member of the sidebar brings back exactly the
  stale pointer this replaces.

  A plain pointer converts to a target that always answers with it, which is
  what the unit tests and any sidebar with a fixed worksheet use.

  The target converts to `T *` and has `operator->`, so code written for a
  plain pointer (`if (!m_worksheet)`, `m_worksheet->Foo()`,
  `*m_worksheet`) stays as it was. Each of these asks again; that is cheap,
  and within one event handler the answer cannot change, since the
  worksheet in front only changes from the event loop.

  The function may answer nullptr (no worksheet at all, or the window is
  being destroyed), so check before dereferencing.
*/
template <class T> class CurrentTarget {
public:
  //! A target that always is \p fixed.
  CurrentTarget(T *fixed = nullptr) // NOLINT(google-explicit-constructor): stands in for a pointer
    : m_find([fixed] { return fixed; }) {}
  //! A target that asks \p find, each time it is used.
  template <class F>
    requires std::invocable<F &> &&
               std::convertible_to<std::invoke_result_t<F &>, T *>
  CurrentTarget(F find) // NOLINT(google-explicit-constructor): accepts a lambda in place of a pointer
    : m_find(std::move(find)) {}

  //! The target as it is now, or nullptr.
  T *Get() const { return m_find ? m_find() : nullptr; }
  operator T *() const { return Get(); } // NOLINT(google-explicit-constructor): stands in for a pointer
  T *operator->() const { return Get(); }

private:
  std::function<T *()> m_find;
};

} // namespace wxm

#endif // CURRENTTARGET_H
