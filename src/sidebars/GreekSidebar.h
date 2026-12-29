// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2012 Doug Ilijev <doug.ilijev@gmail.com>
//            (C) 2014-2015 Gunter Königsmann <wxMaxima@physikbuch.de>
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

/*!\file
  This file declares the class wxMaximaFrame

  wxMaximaFrame draws everything which can be seen
  surrounding the worksheet.
*/
#ifndef GREEKSIDEBAR_H_
#define GREEKSIDEBAR_H_

#include "precomp.h"
#include "CurrentTarget.h"
#include <array>
#include <wx/wx.h>
#include "EventIDs.h"
#include <wx/sizer.h>
#include <wx/panel.h>
#include "CharButton.h"
#include "ButtonWrapSizer.h"
#include <list>
#include <vector>

class GreekSidebar : public wxScrolled<wxPanel>
{
 public:
  //! When a letter is shown
  enum class Condition { None, Show_mu, ShowLatinLookalikes };
  //! A letter of the sidebar
  struct Definition : CharButton::Definition {
    Condition condition;
    Definition(wchar_t sym, const wxString &descr,
               Condition cond = Condition::None)
      : CharButton::Definition{sym, descr}, condition(cond) {}
  };
  //! The lowercase letters, whether they are currently shown or not
  static const std::vector<Definition> &LowercaseDefinitions();
  //! The uppercase letters, whether they are currently shown or not
  static const std::vector<Definition> &UppercaseDefinitions();

  GreekSidebar(wxWindow *parent, wxm::CurrentTarget<Configuration> configuration,
               wxm::CurrentTarget<wxWindow> worksheet,
               int ID = wxID_ANY);
  /*! Re-wrap the buttons and grow the virtual height to fit the wrapped rows.

    Called on every resize; exposed so it can be driven directly (e.g. from a
    test) without pumping the event loop.
  */
  void UpdateVirtualSize();
 protected:
  void UpdateSymbols();
  void OnMouseRightDown(wxMouseEvent &event);
  void OnMenu(wxCommandEvent &event);
  void OnSize(wxSizeEvent &event);
 private:
  wxPanel *m_upperCasePanel;
  wxPanel *m_lowerCasePanel;
  wxm::CurrentTarget<Configuration> m_configuration;
  Buttonwrapsizer *m_lowercaseSizer;
  Buttonwrapsizer *m_uppercaseSizer;
  //! The worksheet the buttons type into: asked on every click
  wxm::CurrentTarget<wxWindow> m_worksheet;
  //! The virtual size UpdateVirtualSize() last applied, so it can skip
  //! re-layouting when nothing changed (see the comment in its body).
  wxSize m_lastVirtualSize = wxDefaultSize;
  //! The symbol of the button the context menu was opened on, if any
  wxString m_contextMenuSymbol;
};


#endif // GREEKSIDEBAR_H_
