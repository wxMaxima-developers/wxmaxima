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
  Remembering a top-level window's size and position without handing
  wxConfig an uninitialised int.

  Use wxm::RegisterAndRestore(this) instead of
  wxPersistenceManager::Get().RegisterAndRestore(this); the ctest
  check-persistent-dialogs fails on the latter.

  Why: wxWidgets' generic geometry restore (wxTLWGeometryGeneric::Restore()
  in wx/private/tlwgeom.h, still so in wxWidgets master in 2026-11) reads the
  "Maximized" and "Iconized" fields into a local `int tmp;` that it never
  initialises. wxPersistentTLW passes that pointer on to
  wxConfigBase::Read(const wxString &, int *), which starts with
  `long l = *pi;` and, when the key isn't there yet (every fresh
  configuration), keeps that value and then asserts `l < INT_MAX`. So
  whenever the stack happened to hold 0x7fffffff at that spot, startup died
  with "int overflow in wxConfig::Read" -- an intermittent CI failure of
  random batch tests (wxmaxima_batch_emptyFile, subsupCells) in 2026-11,
  found with valgrind. Reading through a long we initialise ourselves avoids
  that code path altogether.
*/

#ifndef WXM_PERSISTENTTLW_H
#define WXM_PERSISTENTTLW_H

#include <wx/persist.h>
#include <wx/persist/toplevel.h>
#include <climits>

namespace wxm {

//! A wxPersistentTLW that never reads a field into an uninitialised int
class PersistentTLW : public wxPersistentTLW
{
public:
  explicit PersistentTLW(wxTopLevelWindow *tlw) : wxPersistentTLW(tlw) {}

  /*! Restores one geometry field via a long we initialise ourselves.

    Leaves *value alone if the field isn't stored, as wxWidgets' own
    implementation would, and clamps a stored value to the range of an int
    instead of asserting.
  */
  bool RestoreField(const wxString &name, int *value) override
  {
    long stored = 0;
    if (!RestoreValue(name, &stored))
      return false;
    if (stored > INT_MAX)
      stored = INT_MAX;
    if (stored < INT_MIN)
      stored = INT_MIN;
    *value = static_cast<int>(stored);
    return true;
  }
};

/*! Registers a top-level window with wxPersistenceManager and restores its
  geometry, like wxPersistenceManager::RegisterAndRestore() does.

  \return true if a stored geometry was found and applied.
*/
inline bool RegisterAndRestore(wxTopLevelWindow *tlw)
{
  wxPersistenceManager &manager = wxPersistenceManager::Get();
  manager.Register(tlw, new PersistentTLW(tlw));
  return manager.Restore(tlw);
}

} // namespace wxm

#endif // WXM_PERSISTENTTLW_H
