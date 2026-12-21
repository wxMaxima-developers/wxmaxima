// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2008-2009 Ziga Lenarcic <zigalenarcic@users.sourceforge.net>
//            (C) 2012-2013 Doug Ilijev <doug.ilijev@gmail.com>
//            (C) 2015-2016 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file declares the class ToolBar that represents wxMaxima's main tool bar.
*/

#include <cstdint>
#include <memory>
#include <optional>
#include <wx/wx.h>
#include <wx/aui/aui.h>
#include <wx/choice.h>
#include "precomp.h"
#include "cells/AnimationCell.h"
#include "cells/GroupCell.h"
#include "cells/TextFormat.h"
#include "ToolBarSections.h"
#include <vector>

#ifndef WXMAXIMA_TOOLBAR_H
#define WXMAXIMA_TOOLBAR_H

class ToolBar : public wxAuiToolBar
{
public:
  explicit ToolBar(wxWindow *parent);
  /*! All states the "start/stop animation" toolbar button can be in
   */
  enum AnimationStartStopState
  {
    Running, //!< The animation is running
    Stopped, //!< The animation is stopped
    Inactive //!< No animation is currently running
  };

  /*! The id of a section's entry in the toolbar's context menu

    The ids are only used in that menu, so they needn't be distinct from the
    tools' own ids.
  */
  static int SectionMenuId(ToolBarSections::Section section)
    { return section_menu_first + static_cast<int>(section); }

  ~ToolBar() override;

  /*! Enable or disable a tool, and repaint the toolbar if that changed anything

    wxAuiToolBar::EnableTool() only flips a flag in the tool's state: unlike
    wxToolBar it neither refreshes nor repaints, so the button kept showing
    its old state until something else happened to repaint the toolbar -
    typically the mouse pointer entering it and triggering the hover
    highlight. This was most visible on the "return to the cell being
    evaluated" button, which is enabled from a scroll handler while the
    pointer is over the worksheet. The base class' method isn't virtual, so
    this hides it rather than overriding it: every caller in wxMaxima goes
    through a ToolBar pointer and therefore reaches this one.
   */
  void EnableTool(int toolId, bool state)
    {
      if (GetToolEnabled(toolId) == state)
        return;
      wxAuiToolBar::EnableTool(toolId, state);
      Refresh();
    }

  //! Change a tool's icon, and repaint the toolbar so the change shows at once
  //! (wxAuiToolBar::SetToolBitmap() doesn't repaint either, see EnableTool())
  void SetToolBitmap(int toolId, const wxBitmapBundle &bitmap)
    {
      wxAuiToolBar::SetToolBitmap(toolId, bitmap);
      Refresh();
    }

  //! Show that user input is needed for maxima to continue
  void ShowUserInputBitmap()
    {
      if (!m_needsInformation)
      {
        SetToolBitmap(tb_follow, m_needsInformationIcon);
        m_needsInformation = true;
      }
    }

  //! Stop showing that user input is needed for maxima to continue
  void ShowFollowBitmap()
    {
      if (m_needsInformation)
      {
        SetToolBitmap(tb_follow, m_followIcon);
        m_needsInformation = false;
      }
    }

  void AnimationButtonState(AnimationStartStopState state);

  /*! A list of all events the Toolbar can receive
   */
  enum Event
  {
    plot_slider_id = 5500,
    tb_interrupt,
    tb_follow,
    tb_eval,
    tb_eval_all,
    tb_evaltillhere,
    tb_evaluate_rest,
    tb_animation_startStop,
    tb_animation_start,
    tb_animation_stop,
    tb_hideCode,
    tb_changeStyle,
    menu_restart_id,
    //! The character formatting buttons for text cells (GH #492)
    tb_bold,
    tb_italic,
    tb_underline,
    tb_strikethrough,
    tb_superscript,
    tb_subscript,
    /*! The text colour button: gives the text the colour TextColor() says.
      Its drop-down arrow chooses that colour first. */
    tb_textcolor
  };

  //! The slider for animations
  wxSlider *m_plotSlider = nullptr;

  wxBitmap  m_undoIcon;
  wxBitmap  m_redoIcon;
  wxBitmap  m_followIcon;
  wxBitmap  m_needsInformationIcon;
  wxBitmap  m_PlayButton;
  wxBitmap  m_StopButton;

  void CanUndo(bool value)
    {
      if (value != m_canUndo_old)
      {
        EnableTool(wxID_UNDO, value);
        m_canUndo_old = value;
      }
    }

  void CanRedo(bool value)
    {
      if (value != m_canRedo_old)
      {
        EnableTool(wxID_REDO, value);
        m_canRedo_old = value;
      }
    }

  void CanCopy(bool value)
    {
      if (value != m_canCopy_old)
      {
        EnableTool(wxID_COPY, value);
        m_canCopy_old = value;
      }
    }

  void CanCut(bool value)
    {
      if (value != m_canCut_old)
      {
        EnableTool(wxID_CUT, value);
        m_canCut_old = value;
      }
    }

  void CanSave(bool value)
    {
      if (value != m_canSave_old)
      {
        EnableTool(wxID_SAVE, value);
        m_canSave_old = value;
      }
    }

  void CanPrint(bool value)
    {
      if (value != m_canPrint_old)
      {
        EnableTool(wxID_PRINT, value);
        m_canPrint_old = value;
      }
    }

  void CanEvalTillHere(bool value)
    {
      if (value != m_canEvalTillHere_old)
      {
        EnableTool(tb_evaltillhere, value);
        EnableTool(tb_evaluate_rest, value);
        m_canEvalTillHere_old = value;
      }
    }

  void CanEvalThisCell(bool value)
    {
      if (value != m_canEvalThisCell_old)
      {
        EnableTool(tb_eval, value);
        m_canEvalThisCell_old = value;
      }
    }

  /*! Enable the character formatting buttons (only in a text cell)

    \param value       Can the text the cursor is in be formatted?
    \param active      The formats that are on where the cursor is
                        (TextFormat::Bold, ...). Shown as the buttons being
                        pressed.
  */
  void TextFormatState(bool value, TextFormat::Format active);

  /*! The colour the text colour button gives text, as 0xRRGGBB.

    Nothing means "the colour of the cell's style". The last colour chosen
    from the button's drop-down menu, remembered across sessions.
  */
  std::optional<std::uint32_t> TextColor() const { return m_textColor; }
  //! The preset colours the text colour button's menu offers, as 0xRRGGBB
  static std::vector<std::pair<std::uint32_t, wxString>> PresetTextColors();
  /*! The text colour button's icon: an "A" above a bar in the colour.

    \param rgb The colour as 0xRRGGBB; nothing draws an empty bar, for the
           style's colour.
    \param size The size of the icon in pixels.
  */
  static wxBitmapBundle TextColorIcon(std::optional<std::uint32_t> rgb, wxSize size);

  void WorksheetEmpty(bool value)
    {
      if (value != m_worksheetEmpty_old)
      {
        EnableTool(tb_eval_all, !value);
        m_worksheetEmpty_old = value;
      }
    }

  //! Updates the slider to match the Slide Show cell.
  void UpdateSlider(AnimationCell *cell);

  int GetIdealHeight(){
    return m_needsInformationIcon.GetSize().y;
  }

  //! Remove all ools and then add all tools that are requested/fit in the toolbar/...
  void AddTools();

  //! Get the cell style for new cells
  GroupType GetCellType();
  //! Set the cell style to show for the current cell
  void SetCellStyle(GroupType style);
  //! Called if there is no cell to show the style for
  void UnsetCellStyle(){SetCellStyle(GC_TYPE_INVALID);}
  //! Set the default cell style for new cells
  void SetDefaultCellStyle(GroupType style) { m_defaultCellStyle = style; }
  //! The current style is the new style for new cells
  void SetDefaultCellStyle();
  //! Update the bitmaps on ppi changes.
  void UpdateBitmaps();

  wxBitmap GetEvalAllBitmap(wxSize siz);
  wxBitmap GetEvalBitmap(wxSize siz);
  wxBitmap GetPreferencesBitmap(wxSize siz);
  wxBitmap GetSelectAllBitmap(wxSize siz);
  wxBitmap GetRestartBitmap(wxSize siz);
  wxBitmap GetInterruptBitmap(wxSize siz);
  wxBitmap GetEvalTillHereBitmap(wxSize siz);
  wxBitmap GetEvalRestBitmap(wxSize siz);

  wxSize GetOptimalBitmapSize();
  wxSize GetPPI();
  //! Is a toolbar section shown? See ToolBarSections.
  static bool ShowSection(ToolBarSections::Section section);
  //! Show or hide a toolbar section. Takes effect on the next AddTools().
  static void ShowSection(ToolBarSections::Section section, bool show);
  //! The order the toolbar sections are shown in, from the config
  static std::vector<ToolBarSections::Section> SectionOrder();
  //! Store the order of the toolbar sections. Takes effect on the next AddTools().
  static void SectionOrder(const std::vector<ToolBarSections::Section> &order);
  //! The (translated) name of a toolbar section, as the user sees it
  static wxString SectionName(ToolBarSections::Section section);

protected:
  //! The first id of the sections' entries in the context menu
  static constexpr int section_menu_first = 6000;
  //! Add the tools of one section of the toolbar
  void AddSection(ToolBarSections::Section section);
  void OnSize(wxSizeEvent &event);
  void OnMouseRightDown(wxMouseEvent &event);
  void OnMenu(wxCommandEvent &event);
  /*! The text colour button's drop-down arrow was clicked: choose a colour.

    Choosing one makes it the colour the button gives text (TextColor())
    and then acts as if the button was clicked, so that the chosen colour
    is applied right away.
  */
  void OnTextColorDropDown(wxAuiToolBarEvent &event);
  //! Make the text colour from now on, remember it and show it on the button
  void SetTextColor(std::optional<std::uint32_t> rgb);
private:
  //! See TextColor()
  std::optional<std::uint32_t> m_textColor;
  //! The ppi rate.
  wxSize m_ppi;
  //! The default style for new cells.
  GroupType m_defaultCellStyle = GC_TYPE_CODE;
  //! The drop-down-box for text styles
  wxChoice *m_textStyle = nullptr;
  //! The position in the current animation at the last call of UpdateSlider()
  std::size_t m_animationDisplayedIndex = 0;
  //! The length of the current animation at the last call of UpdateSlider()
  std::size_t m_animationMaxIndex;
  bool m_canRedo_old = true;
  bool m_canUndo_old = true;
  bool m_canCopy_old = true;
  bool m_canCut_old  = true;
  bool m_canSave_old = true;
  bool m_canPrint_old = true;
  bool m_canEvalTillHere_old = true;
  bool m_canEvalThisCell_old = true;
  //! The state TextFormatState() last showed, to avoid needless repaints
  bool m_canFormatText_old = true;
  bool m_worksheetEmpty_old  = false;
  AnimationStartStopState m_AnimationStartStopState = Inactive;
  //! True if we show the "needs information" button.
  bool m_needsInformation = false;
};

#endif
