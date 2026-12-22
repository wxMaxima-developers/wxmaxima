// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2012-2013 Doug Ilijev <doug.ilijev@gmail.com>
//            (C) 2015      Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file defines the class FindReplacePane

  This dialog represents the insides of the "find" and "replace" sidebar/dialog.
*/

#ifndef FINDREPLACEPANE_H
#define FINDREPLACEPANE_H

#include "precomp.h"
#include <wx/fdrepdlg.h>
#include <wx/event.h>
#include <wx/panel.h>
#include <wx/radiobut.h>
#include <wx/checkbox.h>
#include <wx/stattext.h>
#include <wx/textctrl.h>
#include <wx/combobox.h>
#include <wx/config.h>

/*! The find+replace pane
 */
class FindReplacePane : public wxPanel
{
public:
  class FindReplaceData: public wxFindReplaceData
  {
  public:
    FindReplaceData();
    bool GetRegexSearch() const {return m_regexSearch;}
    void SetRegexSearch(bool regexSearch) {m_regexSearch = regexSearch;}
    //! Seed the find flags from wxConfig, with the same defaults regardless
    //! of whether the resulting object backs the floating dialog or the
    //! dockable sidebar (GH #2249).
    void LoadFromConfig();
  private:
    bool m_regexSearch;
  };

private:
  //! The storage the search strings and settings are kept in
  FindReplaceData *m_findReplaceData;
  //! How many past search/replace terms the dropdowns remember.
  static constexpr int m_historyLength = 15;
  //! Editable combo boxes: a text field plus a drop-down of recent terms.
  wxComboBox *m_searchText;
  wxComboBox *m_replaceText;
  //! Fill a combo box's drop-down from the persisted history under
  //! wxConfig key "Find/<key>".
  void LoadHistory(wxComboBox *combo, const wxString &key);
  //! Add a term to the front of a combo box's history (de-duplicated, capped at
  //! m_historyLength) and persist it under wxConfig key "Find/<key>".
  void AddToHistory(wxComboBox *combo, const wxString &key, const wxString &value);
  wxButton *m_searchButton;
  wxButton *m_replaceButton;
  wxButton *m_replaceAllButton;
  wxRadioButton *m_forward;
  wxRadioButton *m_backwards;
  wxRadioButton *m_regexSearch;
  wxRadioButton *m_simpleSearch;
  wxCheckBox *m_matchCase;
  wxCheckBox *m_searchInInput;
  wxCheckBox *m_searchInOutput;
  wxStaticText *m_replaceLabel;
  //! Where the search events go; nullptr = the outermost window, see QueueSearchEvent()
  wxEvtHandler *m_eventTarget = nullptr;
  //! Shows the search text in orange if it is meant to be a regex, but isn't a valid one
  void MarkInvalidRegex();
  //! Sends a search or replace event to whoever carries out the search
  void QueueSearchEvent(wxFindDialogEvent *event) const;
public:
  /*! \param parent     The window the pane is shown in
      \param data       Where the search string and the settings are kept
      \param searchOnly Hide everything that is about replacing, and the
                        choice of searching in input or output: for a
                        read-only view like the matrix viewer, which has no
                        input and nothing that could be replaced.
  */
  FindReplacePane(wxWindow *parent, FindReplaceData *data, bool searchOnly = false);

  /*! Send the search events to this handler instead of the outermost window

    By default the events go to the window at the top of the parent chain,
    which is wxMaxima's main window -- also for the dockable pane after it
    was undocked into a floating frame of its own. A window that isn't the
    main window, but whose find dialog nevertheless ends up with the main
    window as its outermost parent (the matrix viewer), has to say that it
    wants the events itself.
  */
  void SetEventTarget(wxEvtHandler *target) { m_eventTarget = target; }

  void SetFocus() override;

  bool GetRegexSearch() const {return m_findReplaceData->GetRegexSearch();}

  wxString GetFindString() const
    { return m_findReplaceData->GetFindString(); }

  void SetFindString(const wxString& strng);

  wxFindReplaceData *GetData() const
    { return m_findReplaceData; }

  enum {
    wxFR_SEARCH_IN_INPUT = 0x10,
    wxFR_SEARCH_IN_OUTPUT = 0x20
  };

protected:
  void OnSearch(wxCommandEvent &event);

  void OnReplace(wxCommandEvent &event);

  void OnReplaceAll(wxCommandEvent &event);

  void OnReplaceStringChange(wxCommandEvent &event);

  void OnFindStringChange(wxCommandEvent &event);

  void OnDirectionChange(wxCommandEvent &event);

  void OnRegexSimpleChange(wxCommandEvent &event);

  void OnMatchCase(wxCommandEvent &event);

  void OnSearchIn(wxCommandEvent &event);

  void OnKeyDown(wxKeyEvent &event);
};

#endif // FINDREPLACEPANE_H
