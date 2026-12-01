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

/*! Remembers a top-level window's geometry, like wxPersistentTLW does.

  It cannot simply derive from wxPersistentTLW and override how one field is
  read: up to wxWidgets 3.3.2 that is the private virtual RestoreField() of
  wxTopLevelWindow::GeometrySerializer, but from 3.3.3 on wxPersistentTLW
  reads through a GeometryStore that is a private member of its own. So this
  class does what wxPersistentTLW does, with a store of its own for either
  interface, under the same kind and therefore the same config keys.
*/
class PersistentTLW : public wxPersistentWindow<wxTopLevelWindow>
{
public:
  explicit PersistentTLW(wxTopLevelWindow *tlw)
    : wxPersistentWindow<wxTopLevelWindow>(tlw), m_store(this) {}

  void Save() const override { Get()->SaveGeometry(m_store); }
  bool Restore() override { return Get()->RestoreToGeometry(m_store); }
  wxString GetKind() const override { return wxASCII_STR(wxPERSIST_TLW_KIND); }

  /*! Restores one geometry field via a long we initialise ourselves.

    Leaves *value alone if the field isn't stored, as wxWidgets' own
    implementation would, and clamps a stored value to the range of an int
    instead of asserting.
  */
  bool RestoreInt(const wxString &name, int *value)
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

private:
#if wxCHECK_VERSION(3, 3, 3)
  //! Hands wxWidgets' geometry code the values, wxWidgets >= 3.3.3
  class Store : public wxTopLevelWindow::GeometryStore
  {
  public:
    explicit Store(PersistentTLW *pers) : m_pers(pers) {}
    bool SaveValue(const wxString &name, int value) override
      { return m_pers->SaveValue(name, value); }
    bool SaveString(const wxString &name, const wxString &value) override
      { return m_pers->SaveValue(name, value); }
    bool RestoreValue(const wxString &name, int *value) const override
      { return m_pers->RestoreInt(name, value); }
    bool RestoreString(const wxString &name, wxString *value) const override
      { return m_pers->RestoreValue(name, value); }
  private:
    PersistentTLW *const m_pers;
  };
#else
  //! Hands wxWidgets' geometry code the values, wxWidgets < 3.3.3
  class Store : public wxTopLevelWindow::GeometrySerializer
  {
  public:
    explicit Store(PersistentTLW *pers) : m_pers(pers) {}
    bool SaveField(const wxString &name, int value) const override
      { return m_pers->SaveValue(name, value); }
    bool RestoreField(const wxString &name, int *value) override
      { return m_pers->RestoreInt(name, value); }
  private:
    PersistentTLW *const m_pers;
  };
#endif
  // Mutable since Save() is const and SaveGeometry() wants a non-const store
  // from 3.3.3 on; the store has no state of its own.
  mutable Store m_store;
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
