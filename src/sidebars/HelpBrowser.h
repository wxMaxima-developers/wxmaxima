// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2009-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//  Copyright (C) 2015 Gunter Königsmann     <wxMaxima@physikbuch.de>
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
  This file declares the class HelpBrowser.

  HelpBrowser creates the list of autocompletions for a string and allows
  dynamically appending maxima commands to this list as soon as they are defined.
*/

#ifndef HELPBROWSER_H
#define HELPBROWSER_H

#include "BuildConfig.h"
#include <wx/dir.h>
#include "precomp.h"
#include "CurrentTarget.h"
#include <wx/wx.h>
#ifdef USE_WEBVIEW
#include <wx/webview.h>
#endif
#include <wx/panel.h>
#include <vector>
#include <wx/sizer.h>
#include "Configuration.h"
#include "MaximaManual.h"

/* The help browser sidebar
 */
class HelpBrowser : public wxPanel
{
public:
  //! Ask the user if we are allowed to access an online manual
  static bool AllowOnlineManualP(Configuration *configuration, wxWindow *parent);
  //! Ask the user if we are allowed to access an online manual
  explicit HelpBrowser(wxWindow *parent, wxm::CurrentTarget<Configuration> configuration, wxm::CurrentTarget<MaximaManual> manual,
                       const wxString &url);
#ifdef USE_WEBVIEW
  void SetURL(const wxString &url);
  void JumpToKeyword(const wxString &keyword);
  void SelectKeywords(const std::vector<wxString> &keywords);
  wxString GetKeyword(wxWindowID id) const;
  /*! Whether anything has been loaded into the sidebar yet.

    The browser itself is only created on first use, so until something
    asks for help the sidebar is an empty panel.
  */
  bool HasContent() const { return m_webView != nullptr || !m_keywords.empty(); }
  //! Show the start page (the manual) if nothing else has been loaded yet
  void ShowStartPageIfEmpty();
  /*! The size a newly docked or floated help sidebar starts out with.

    Deliberately not the minimum size: wxAUI never lets a dock get smaller
    than the largest minimum size of the panes in it, and a minimum of this
    size made the help sidebar impossible to shrink once it was docked at
    the top or bottom of the window (GH #2711). wxMaximaFrame therefore
    uses this as the pane's best and floating size only.
  */
  wxSize PreferredSize() const { return FromDIP(wxSize(300, 400)); }

private:
  void CreateIfNeeded();
  void OnTextEnter(wxCommandEvent& event);
  void OnSearchUp(wxCommandEvent& event);
  void OnSearchDown(wxCommandEvent& event);
  void OnSearchboxKeyDown(wxKeyEvent &event);
  void OnWebviewKeyDown(wxKeyEvent &event);
  void OnActivate(wxActivateEvent &event);
  void OnTopicButton(wxCommandEvent& event);
  bool AllowOnlineManualP(){return AllowOnlineManualP(m_configuration, this);}

  wxWindowIDRef m_topicButtonID0;
  std::vector<wxWindowIDRef> m_topicButtonIDs;
  wxm::CurrentTarget<MaximaManual> m_maximaManual = nullptr;
  wxWebView *m_webView = nullptr;
  wxTextCtrl *m_searchText = nullptr;
  wxm::CurrentTarget<Configuration> m_configuration;
  wxString m_startUrl;
  bool m_findDown = true;
  wxBoxSizer *m_vbox;
  wxPanel *m_browserPanel;
  wxPanel *m_topicPanel;
  wxBoxSizer *m_topicSizer;
  std::vector<wxString> m_keywords;
#endif
};

#endif // HELPBROWSER_H
