// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C) 2009-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//  Copyright (C) 2015-2019 Gunter Königsmann     <wxMaxima@physikbuch.de>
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
  This file defines the class HelpBrowser.

  HelpBrowser creates the list of maxima's manual anchors.
*/

#include "BuildConfig.h"
#include "StringUtils.h"
#include "HelpBrowser.h"
#include "WrappingStaticText.h"
#include <wx/button.h>
#include <wx/sizer.h>
#include <wx/textctrl.h>
#ifdef USE_WEBVIEW
#include <wx/wupdlock.h>
#ifdef __WXMSW__
#include <wx/msw/webview_ie.h>
#endif
#endif

bool HelpBrowser::AllowOnlineManualP(Configuration *configuration, wxWindow *parent) {
  if (configuration->AllowNetworkHelp())
    return true;

  LoggingMessageDialog dialog(parent,
                              _("Allow access to an online manual?"),
                              "Manual", wxCENTER | wxYES_NO | wxCANCEL);

  dialog.SetExtendedMessage(_("Didn't find an installed offline manual."));

  int result = dialog.ShowModal();

  if (result == wxID_CANCEL)
    return false;

  if (result == wxID_YES) {
    configuration->AllowNetworkHelp(true);
    return true;
  }

  configuration->AllowNetworkHelp(false);
  return false;
}

#ifdef USE_WEBVIEW
HelpBrowser::HelpBrowser(wxWindow *parent, wxm::CurrentTarget<Configuration> configuration,
                         wxm::CurrentTarget<MaximaManual> manual, const wxString &url)
  : wxPanel(parent, wxID_ANY), m_maximaManual(std::move(manual)),
    m_configuration(std::move(configuration)), m_startUrl(url) {
  wxBoxSizer *vbox = new wxBoxSizer(wxVERTICAL);
  m_vbox = new wxBoxSizer(wxVERTICAL);
  m_browserPanel = new wxPanel(this, wxID_ANY);
  m_browserPanel->SetSizer(m_vbox);
  vbox->Add(m_browserPanel, wxSizerFlags(1).Expand());
  m_topicSizer = new wxBoxSizer(wxVERTICAL);
  m_topicPanel = new wxPanel(this, wxID_ANY);
  m_topicPanel->SetSizer(m_topicSizer);
  vbox->Add(m_topicPanel, wxSizerFlags(1).Expand());

  Bind(wxEVT_ACTIVATE, &HelpBrowser::OnActivate, this);
  // Not in CreateIfNeeded(): the first thing the sidebar shows may be a list
  // of topics to choose from, which comes before there is a browser.
  Bind(wxEVT_BUTTON, &HelpBrowser::OnTopicButton, this);
  SetSizer(vbox);
  FitInside();
  // Only a small minimum: wxMaximaFrame hands it to wxAUI as the pane's
  // minimum size, and wxAUI never makes a dock smaller than that. 300x400
  // here (the size the sidebar should *start* with, see PreferredSize())
  // meant that docked at the top or bottom of the window the sidebar took
  // half the screen and its sash could not be dragged towards the edge
  // (GH #2711). FromDIP() rather than GetContentScaleFactor(): on GTK window
  // sizes are already in logical pixels, so multiplying by the scale factor
  // counted HiDPI scaling twice.
  SetMinSize(FromDIP(wxSize(150, 150)));
}

wxString HelpBrowser::GetKeyword(wxWindowID id) const {
  if (id < m_topicButtonID0)
    return wxEmptyString;
  id -= m_topicButtonID0;
  if (static_cast<unsigned>(id) >= m_keywords.size())
    return wxEmptyString;
  return m_keywords.at(id);
}

void HelpBrowser::OnActivate(wxActivateEvent &WXUNUSED(event)) {
  CreateIfNeeded();
}

void HelpBrowser::OnTopicButton(wxCommandEvent &event) {
  wxString keyword = GetKeyword(event.GetId());
  if (!keyword.IsEmpty())
    JumpToKeyword(keyword);
  else
    event.Skip();
}

void HelpBrowser::CreateIfNeeded() {
  if (m_webView == nullptr) {
    wxLogMessage(_("Instantiating the HTML manual browser"));
#ifdef __WXMSW__
    // Tell MSW not to emulate all bugs of Internet Explorer 7
    // (which hinder MathJaX from working)
    wxWebViewIE::MSWSetEmulationLevel();
#endif
    m_webView = wxWebView::New(m_browserPanel, wxID_ANY, m_startUrl);
    // The handler is a HelpBrowser method (it touches m_searchText), so the event
    // sink must be this HelpBrowser -- the old Connect() passed m_browserPanel (a
    // plain wxPanel) as the sink, which reinterpreted it as a HelpBrowser*.
    m_webView->Bind(wxEVT_KEY_DOWN, &HelpBrowser::OnWebviewKeyDown, this);

    m_webView->SetMinSize(
                          wxSize(GetContentScaleFactor() * 100, GetContentScaleFactor() * 100));
#ifdef __WXMSW__
    // Don't emulate bugs in IE7
#endif

    m_vbox->Add(m_webView, wxSizerFlags(1).Expand());

    auto *searchbox = new wxBoxSizer(wxHORIZONTAL);
    m_searchText =
      new wxTextCtrl(m_browserPanel, wxID_ANY, wxEmptyString,
                     wxDefaultPosition, wxDefaultSize, wxTE_PROCESS_ENTER);
    searchbox->Add(m_searchText, wxSizerFlags(1).Expand());
    m_searchText->Bind(wxEVT_KEY_DOWN, &HelpBrowser::OnSearchboxKeyDown, this);

    m_searchText->Bind(wxEVT_TEXT_ENTER, &HelpBrowser::OnTextEnter, this);
    Bind(wxEVT_MENU, &HelpBrowser::OnTextEnter, this, wxID_FIND);
    m_webView->Bind(wxEVT_MENU, &HelpBrowser::OnTextEnter, this, wxID_FIND);

    wxButton *upbutton = new wxButton(m_browserPanel, wxID_UP);
    upbutton->Bind(wxEVT_BUTTON, &HelpBrowser::OnSearchUp, this);
    searchbox->Add(upbutton, wxSizerFlags());
    wxButton *downbutton = new wxButton(m_browserPanel, wxID_DOWN);
    downbutton->Bind(wxEVT_BUTTON, &HelpBrowser::OnSearchDown, this);
    searchbox->Add(downbutton, wxSizerFlags());
    m_vbox->Add(searchbox, wxSizerFlags().Expand());
  }
}

void HelpBrowser::OnSearchboxKeyDown(wxKeyEvent &event) {
  if (event.ControlDown() && (event.GetUnicodeKey() == wxS('F'))) {
    wxCommandEvent dummy;
    OnTextEnter(dummy);
  } else
    event.Skip();
}

void HelpBrowser::OnWebviewKeyDown(wxKeyEvent &event) {
  if (event.ControlDown() && (event.GetUnicodeKey() == wxS('F')))
    m_searchText->SetFocus();
  else
    event.Skip();
}

void HelpBrowser::JumpToKeyword(const wxString &keyword) {
  //  wxWindowUpdateLocker speedUp(this);
  wxString maximaHelpURL = m_maximaManual->GetHelpfileURL(keyword);
  m_topicPanel->Show(false);

  wxBusyCursor crs;
  if (!maximaHelpURL.IsEmpty()) {
    wxLogMessage(_("Opening help file %s"), maximaHelpURL.mb_str());
    SetURL(maximaHelpURL);
  } else {
    if (AllowOnlineManualP()) {
      wxLogMessage(_("No offline manual found => Redirecting to the Maxima homepage"));
      SetURL(
             "https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#" +
             keyword);
    }
  }
  m_browserPanel->Show(true);
  Layout();
}

void HelpBrowser::SelectKeywords(const std::vector<wxString> &keywords) {
  //  wxWindowUpdateLocker speedUp(this);
  if (keywords.size() == 0)
    return;

  if (keywords.size() == 1) {
    JumpToKeyword(keywords.at(0));
    return;
  }

  m_browserPanel->Show(false);
  m_topicPanel->DestroyChildren();
  m_topicButtonIDs.clear();
  m_topicSizer->Add(
                    new WrappingStaticText(m_topicPanel, wxID_ANY,
                                           _("Choose between the following help topics:")),
                    wxSizerFlags());

  m_keywords = keywords;
  m_topicButtonID0 = wxWindow::NewControlId(keywords.size());
  int id = m_topicButtonID0;
  for (const auto &i : keywords) {
    m_topicButtonIDs.emplace_back(id);
    m_topicSizer->Add(new wxButton(m_topicPanel, id++, i),
                      wxSizerFlags().Expand());
  }
  m_topicPanel->Show(true);
  Layout();
}

void HelpBrowser::ShowStartPageIfEmpty() {
  if (HasContent())
    return;
  CreateIfNeeded();
  m_browserPanel->Show(true);
  m_topicPanel->Show(false);
  Layout();
}

void HelpBrowser::SetURL(const wxString &url) {
  CreateIfNeeded();
  m_browserPanel->Show(true);
  m_topicPanel->Show(false);
  m_webView->LoadURL(url);
}

void HelpBrowser::OnTextEnter(wxCommandEvent &event) {
  wxWebViewFindFlags flags = wxWEBVIEW_FIND_DEFAULT;
  if (!m_findDown)
    flags = wxWEBVIEW_FIND_BACKWARDS;
  wxString searchString = m_searchText->GetValue();
  m_webView->Find(searchString, flags);
  event.Skip();
}

void HelpBrowser::OnSearchUp(wxCommandEvent &WXUNUSED(event)) {
  m_findDown = false;
  m_webView->Find(m_searchText->GetValue(),
                  wxWEBVIEW_FIND_DEFAULT | wxWEBVIEW_FIND_BACKWARDS);
}
void HelpBrowser::OnSearchDown(wxCommandEvent &WXUNUSED(event)) {
  m_findDown = true;
  m_webView->Find(m_searchText->GetValue(), wxWEBVIEW_FIND_DEFAULT);
}
#endif
