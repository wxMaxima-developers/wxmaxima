// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2012 Doug Ilijev <doug.ilijev@gmail.com>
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

/*!
  \file
  The configuration dialog.

  This file contains the code for ConfigDialogue, the class that handles the preferences
  dialog. The preferences themself will be read directly using
  <code> config->Read </code>, instead, where needed or from Configuration.
*/

extern unsigned int view_refresh_svg_gz_len;
extern unsigned char view_refresh_svg_gz[];

#include "precomp.h"
#include <wx/wx.h>
#include "BinaryNameCtrl.h"
#include <wx/image.h>
#include <wx/grid.h>
#include <wx/hashmap.h>
#include <wx/clrpicker.h>
#include <array>
#include <memory>
#include <wx/propdlg.h>
#include <wx/generic/propdlg.h>
#include <wx/spinctrl.h>
#include <wx/notebook.h>

#include <wx/imaglist.h>
#include <wx/bookctrl.h>
#include <wx/artprov.h>
#include <unordered_map>
#include <vector>
#include <wx/hyperlink.h>
#include <wx/scrolwin.h>

#ifndef CONFIGDIALOGUE_H
#define CONFIGDIALOGUE_H

#include "BuildConfig.h"

#include "cells/TextStyle.h"
#include "worksheet/Worksheet.h"
#include "../Configuration.h"
#include "ToolBarSectionsPanel.h"
#include "SymbolShortcutsPanel.h"
#include "MenuShortcutsPanel.h"
#include "UiLanguages.h"
#include "WorksheetPreview.h"
#ifdef WXM_USE_AI_TOOLS
#include "ai/AiProvider.h"
#endif

enum
{
  color_id,
  listbox_styleFor,
  checkbox_bold,
  checkbox_italic,
  checkbox_underlined,
  checkbox_slanted,
  checkbox_strikethrough,
  button_defaultFont,
  button_mathFont,
  style_font_family,
  language_id,
  save_id,
  load_id
};

/*! The configuration dialog

  This class draws and handles the configuration dialog.

  Code that needs to know the value of the preferences that are set here reads
  them directly using <code> config->Read </code>, instead.
*/
class PageSettingsPanel;

class ConfigDialogue : public wxPropertySheetDialog
{
public:
  /*! The constructor

    \param worksheetConfiguration The configuration of the worksheet the
           dialog was opened from, if any: the "Page settings" tab then also
           edits that document's own page settings (see
           DocumentPageSettings()). Only read.
  */
  explicit ConfigDialogue(wxWindow *parent,
                          const Configuration *worksheetConfiguration = nullptr);

  /*! Does the dialog edit a document's page settings?

    Only if it was given the worksheet's configuration.
  */
  bool EditsDocumentPageSettings() const { return m_documentPageSettings != nullptr; }
  /*! The page settings the "This document" tab says the document has

    std::nullopt if it uses the default ones. Only meaningful if
    EditsDocumentPageSettings(); the caller applies it to the worksheet, as
    it isn't part of the user's configuration.
  */
  std::optional<wxm::PageSettings> DocumentPageSettings() const;

  //! The destructor
  ~ConfigDialogue() override;

  /*! Shows the settings a file written by "Export all settings" contains

    They are only stored if the user leaves the dialog with "OK". Settings the
    file doesn't contain stay as they are.*/
  void ImportSettings(const wxString &file);

  //! The export formats we support for HTML equations
  enum htmlExportFormats
  {
    mathJaX_TeX = 0,
    bitmap = 1,
    mathML_mathJaX = 2,
    svg = 3
  };

  /*! Called if the color of an item has been changed */
  void OnChangeColor(wxColourPickerEvent& event);

  /*! Stores the settings from the configuration dialog.

    wxWidgets knows how to store the settings to gconf, the registry or wherever the current
    system expects settings to be saved to.
  */
  void WriteSettings();

private:
  const int mMinPanelWidth = 500;
  const int mMinPanelHeight = 500;

private:
  enum newVariables
  {
    MAXIMA_DEFAULT_LISP,
    MAXIMA_IMAGESDIR,
    MAXIMA_USERDIR,
    MAXIMA_DIRECTORY,
    MAXIMA_TEMPDIR,
    MAXIMA_OBJDIR,
    MAXIMA_DOC_PREFIX,
    GCL_GC_PAGE_THRESH,
    GCL_GC_ALLOC_MIN,
    GCL_GC_PAGE_MAX,
    GCL_MEM_MULTIPLE,
    GCL_MULTIPROCESS_MEMORY_POOL,
    LANG,
    HOME,
    VAR_DELETE
  };
  //! The configuration storage
  std::unique_ptr<Configuration> m_configuration;
  Worksheet *m_sampleWorksheet = nullptr;
  /*! The Worksheet tab's sample worksheet

    Shows what the tab's display settings (labels, multiplication signs,
    special symbols, long numbers, oversized matrices) do as soon as they
    are changed, scrolled to the cells the changed setting affects. See
    wxm::WorksheetPreview.
  */
  Worksheet *m_worksheetPreview = nullptr;
  /*! The Worksheet tab preview's own configuration

    A copy of m_configuration, made temporary, so that the settings can be
    applied to it before OK is pressed, and so that it can be the one with
    matrix scrollbars (see Configuration::GetMatrixScrollHost()), without
    affecting the Style tab's sample worksheet.
  */
  std::unique_ptr<Configuration> m_worksheetPreviewConfiguration;
  //! The text cell each topic of the preview starts with
  std::array<CellPtr<GroupCell>,
             static_cast<size_t>(wxm::WorksheetPreview::Topic::count)> m_worksheetPreviewHeadings;
  //! The topic the preview was last scrolled to, to return to after a resize
  wxm::WorksheetPreview::Topic m_worksheetPreviewTopic =
    wxm::WorksheetPreview::Topic::labels;
  //! Applies the controls' settings to the preview
  void ApplySettingsToPreview();
  /*! Applies the controls' settings to the preview and shows the cells a topic is about

    \param topic What the setting just changed affects; the preview scrolls
                 that topic's heading to its top.
  */
  void UpdateWorksheetPreview(wxm::WorksheetPreview::Topic topic);

  using StringHash = std::unordered_map<wxString, wxString, wxStringHash>;
  //! The languages m_language offers, in the order it lists them
  std::vector<wxm::UiLanguage> m_languages;
  /*! TheSample text that is shown by the style selector.

    This is a piece of text that shows the user how the selected style will look.
  */
  class ExamplePanel : public wxPanel
  {
  public:
    //! The constructor
    ExamplePanel(wxWindow *parent, int id) : wxPanel(parent, id)
      { Bind(wxEVT_PAINT, &ConfigDialogue::ExamplePanel::OnPaint, this); };

    //! Sets the text style of the example
    void SetStyle(const Style &style)
      {
        m_style = style;
        Refresh();
      }

  private:
    /*! Actually updates the formatting example

      This function is called after ConfigDialogue::UpdateExample() changes the example's style.
    */
    void OnPaint(wxPaintEvent &event);

    //! The text style of this example
    Style m_style;
  };


  /*! begin wxGlade: ConfigDialogue::methods

    This method sets the window title, the tool tips etc.
  */
  void SetCheckboxValues();

  //! Calculates the size of the images for a configuration tab
  int GetImageSize();

  /*! The panel for everything AI-related, in two boxes.

    "Contacting AIs" (the AI Chat sidebar's providers and API keys) only
    exists if the AI tools were compiled in, and only has controls if a
    secret store is available. The MCP server box needs neither, so it
    is always there.
  */
  wxWindow *CreateAiPanel();
#ifdef WXM_USE_AI_TOOLS
  //! Adds the AI Chat provider/API-key controls to the "Contacting AIs" box
  void AddAiProviderControls(wxStaticBoxSizer *box);
#endif

  //! The panel that allows to change the print settings
  //! The "Page settings" tab: the default paper and the document's own
  wxWindow *CreatePageSettingsPanel();
  //! See the constructor
  const Configuration *m_worksheetConfiguration = nullptr;
  //! The default page settings
  PageSettingsPanel *m_defaultPageSettings = nullptr;
  //! The current document's page settings; nullptr without a document
  PageSettingsPanel *m_documentPageSettings = nullptr;

  //! The panel that allows to choose which formats to put on the clipboard
  wxWindow *CreateRevertToDefaultsPanel();

  //! The "Toolbar" tab: the order of the toolbar's sections and which are shown
  ToolBarSectionsPanel *m_toolBarSections = nullptr;

#if wxUSE_ACCESSIBILITY
  //! The panel with the screen reader settings
  wxWindow *CreateAccessibilityPanel();

  //! Announce maxima's output as MathML instead of linear maths text?
  wxCheckBox *m_screenReaderMathML;
#endif


  //! The panel that allows to set the editing options
  wxWindow *CreateWorksheetPanel();

  //! A panel that allows to set general options
  wxWindow *CreateOptionsPanel();

  //! The panel that allows to set options affecting the export functionality
  wxWindow *CreateExportPanel();

  //! The panel that allows to change styles
  wxWindow *CreateStylePanel();

  //! The panel that allows to change maxima-specific configurations.
  wxWindow *CreateMaximaPanel();

  //! The panel that allows to specify startup commands
  wxWindow *CreateStartupPanel();

protected:
  wxGrid *m_maximaEnvVariables;
  void OnImport(wxCommandEvent& event);
  /*! Appends a row to the environment variables if the last one isn't empty

    The empty row is where the user enters a new variable.*/
  void EnsureEmptyEnvRow();
  void OnReloadAll(wxCommandEvent& event);
  void OnReloadStyles(wxCommandEvent& event);
  void OnResetAllToDefaults(wxCommandEvent& event);
  void OnExportAll(wxCommandEvent& event);
  void OnResetStyles(wxCommandEvent& event);
  void OnChangeMaximaEnvVar(wxGridEvent& event);
  void OnMaximaEnvRightClick(wxGridEvent& event);
  void OnMouseMotion_MaximaEnv(wxMouseEvent &event);
  void OnNewEnvMenu(wxCommandEvent &event);
  void OnClickMaximaEnvVal(int row);
  void OnChangeMaximaCellClick(wxGridEvent& event);

//! The name of maxima's startup file.
  wxString m_startupFileName;
  //! The name of wxMaxima's startup file.
  wxString m_wxStartupFileName;
  //! The text "Maxima Program" that can change color.
  wxStaticText *m_mp;
  StringHash m_maximaEnvDoc;
  //! Autodetect the maxima location?
  wxRadioButton *m_autodetectMaxima;
  //! The radio button that is set if m_autodetectMaxima is unset
  wxRadioButton *m_noAutodetectMaxima;
  wxRadioButton *m_autodetectHelpBrowser;
  wxRadioButton *m_noAutodetectHelpBrowser;
  wxRadioButton *m_internalHelpBrowser;
  wxCheckBox *m_singlePageManual;
  //! Does Maxima answer ?, ?? and describe() on the console?
  wxCheckBox *m_maximaHelpInConsole;
  //! Autodetect the mathJaX location?
  wxRadioButton *m_autodetectMathJaX;
  //! The radio button that is set if m_autodetectMathJaX is unset
  wxRadioButton *m_noAutodetectMathJaX;
  wxRadioButton *m_useGnuplot;
  wxRadioButton *m_useWgnuplot;
  //! Called if the currently active dialogue sheet is changed.
  void OnTabChange(wxBookCtrlEvent &event);

  //! Called if the user changes the style that is to be edited.
  void OnStyleToEditChanged(wxCommandEvent &event);
  //! Light / Dark / Follow-system appearance changed: re-point the style editor.
  void OnAppearanceChanged(wxCommandEvent &event);

  // begin wxGlade: ConfigDialogue::attributes
  //! A textbox containing maxima's startup commands
  wxTextCtrl *m_startupCommands;
  //! A textbox containing wxMaxima's startup commands
  wxTextCtrl *m_wxStartupCommands;
  BinaryNameCtrl *m_maximaUserLocation;
  BinaryNameCtrl *m_helpBrowserUserLocation;
  wxTextCtrl *m_documentclass;
  wxTextCtrl *m_documentclassOptions;
  wxTextCtrl *m_texPreamble;
  wxCheckBox *m_autoSave;
  //! New and Open put the worksheet into a tab, not a window
  wxCheckBox *m_tabbedWorksheets;
  wxButton *m_wxMathMLBrowse;
  wxTextCtrl *m_additionalParameters;
  wxTextCtrl *m_mathJaxURL;
  wxChoice *m_language;
  //! The extra symbols and every symbol's keyboard shortcut
  SymbolShortcutsPanel *m_symbolShortcuts = nullptr;
  //! The menu entries' keyboard shortcuts; nullptr without a main window
  MenuShortcutsPanel *m_menuShortcuts = nullptr;
  wxCheckBox *m_abortOnError;
  wxCheckBox *m_offerKnownAnswers;
  wxCheckBox *m_restartOnReEvaluation;
  wxCheckBox *m_wrapLatexMath;
  wxCheckBox *m_usesvg;
  wxCheckBox *m_antialiasLines;
  wxSpinCtrlDouble *m_defaultFramerate;
  wxSpinCtrl *m_defaultPlotWidth;
  wxSpinCtrl *m_defaultPlotHeight;
  wxSpinCtrl *m_displayedDigits;
  wxRadioButton *m_displayNDigits;
  wxRadioButton *m_displayAllDigits;
  wxRadioButton *m_linebreaksInLongNums;
  //! Separate the digit groups of numbers by a small gap? (GH #192)
  wxCheckBox *m_digitGrouping;
  //! How many digits a number needs before its digits are grouped
  wxSpinCtrl *m_digitGroupingMinDigits;
  //! A checkbox that asks if TeX should put the exponents above or after the subscripts.
  wxCheckBox *m_TeXExponentsAfterSubscript;
  //! A checkbox that asks if TeX should use the \\partial symbol for representing diff()
  wxCheckBox *m_usePartialForDiff;
  //! A checkbox that asks if all newlines in text cells have to be passed to HTML.
  wxCheckBox *m_exportContainsWXMX;
  //! Embed images and the .wxmx into the exported .html file
  wxCheckBox *m_htmlExportSelfContained;
  wxCheckBox *m_printBrackets;
  wxChoice *m_exportWithMathJAX;
  wxCheckBox *m_matchParens;
  wxCheckBox *m_showMatchingParens;
  wxChoice *m_showLength;
  wxChoice *m_autosubscript;
  wxRadioBox *m_layoutStrategy;
  //! How to show a matrix too large for the window
  wxRadioBox *m_oversizedMatrices;
  //! What is drawn behind transparent parts of images
  wxRadioBox *m_imageBackdrop;
  wxRadioButton *m_enterEvaluates;
  wxRadioButton *m_ctrlEnterEvaluates;
  wxCheckBox *m_numpadEnterEvaluates;
  wxCheckBox *m_saveImgFileName;
  wxCheckBox *m_saveUntitled;
  wxCheckBox *m_openHCaret;
  wxCheckBox *m_insertAns;
  wxCheckBox *m_autoIndent;
  wxCheckBox *m_cursorJump;
  //! Up/Down skip over a cell's output instead of selecting it (GH #2382)
  wxCheckBox *m_arrowKeysSkipOutput;
  wxCheckBox *m_hideBrackets;
#ifdef __WXGTK__
  //! Use GTK's fading overlay scrollbars on the worksheet (slow: see
  //! Worksheet::ApplyOverlayScrollbarsSetting())?
  wxCheckBox *m_overlayScrollbars;
#endif
  wxCheckBox *m_indentMaths;
  wxChoice *m_autoWrap;
  wxSpinCtrl *m_labelWidth;
  wxSpinCtrl *m_recentItems;
  wxSpinCtrl *m_bitmapScale;
  wxCheckBox *m_fixReorderedIndices;
  wxCheckBox *m_incrementalSearch;
  wxCheckBox *m_notifyIfIdle;
  wxCheckBox *m_findDialogDockable;
  wxCheckBox *m_mcpServerEnabled;
  wxSpinCtrl *m_mcpServerPort;
  //! What to paste into an MCP client: URL and this run's token, for the
  //! port currently entered (see wxm::mcp::ClientConfiguration()).
  wxTextCtrl *m_mcpClientConfig = nullptr;
  //! Shows the client configuration for the port the spin control holds.
  void UpdateMcpClientConfig();
#ifdef WXM_USE_AI_TOOLS
  //! One entry per configurable provider -- the four built-ins (in fixed
  //! order) plus any custom ones -- kept in memory only for the dialog's
  //! lifetime. "None (disabled)" is not one of these; it's a separate,
  //! always-first item in m_aiChatProviderChoice with no detail box.
  struct AiProviderUiRecord {
    AiProviderKind kind = AiProviderKind::None;
    //! Only set when kind == AiProviderKind::Custom; matches
    //! AiCustomProviderConfig::id.
    wxString customId;
    //! Shown in m_aiChatProviderChoice; AiProviderKindName(kind) for a
    //! built-in, user-chosen for a custom one.
    wxString displayName;
    //! Meaningful only when kind == Custom -- a built-in's shape/URL are
    //! implied by its kind and never shown as editable.
    AiProviderShape shape = AiProviderShape::OpenAiCompatible;
    wxString baseUrl;
    /*! A key typed in this session; empty means "keep what is stored".

      The dialog never reads a stored key: the field is masked anyway, and
      reading one from a locked keyring makes the desktop ask for its
      password -- which nobody opening Options to change a font should be
      asked for. So this field is write-only, and OK stores what was typed.
    */
    wxString apiKey;
    //! Delete the stored key on OK (set by m_aiForgetKeyButton).
    bool forgetApiKey = false;
    wxString model;
    //! Basic-auth username; empty means this entry authenticates by API
    //! key (or not at all). Meaningful only when kind == Custom.
    wxString username;
  };
  std::vector<AiProviderUiRecord> m_aiProviderRecords;
  //! Index into m_aiProviderRecords of whichever one m_aiKeyCtrl/
  //! m_aiModelCtrl/... currently display, or -1 while "None (disabled)" is
  //! selected. Needed because switching the choice has to flush the
  //! outgoing record's edits before loading the incoming one.
  int m_aiActiveProviderRecordIndex = -1;
  /*! The AI Chat tab's own scrolled panel.

    Kept because LoadAiProviderRecordIntoUi() shows and hides controls on
    it, and what has to be re-laid-out afterwards is *this* panel -- not
    the dialog. A bare Layout() lays out the dialog's own sizer, which is
    not guaranteed to reach a sizer nested inside a notebook page whose
    own size did not change, so the shown controls keep whatever position
    they had while hidden: none. See the comment at the end of
    LoadAiProviderRecordIntoUi(). */
  wxScrolled<wxPanel> *m_aiChatPanel = nullptr;
  wxChoice *m_aiChatProviderChoice;
  //! One reusable box showing whichever provider is currently selected,
  //! rather than all of them stacked at once -- repopulated by
  //! OnAiProviderChoice() every time the selection changes.
  wxStaticBoxSizer *m_aiProviderDetailBox;
  wxStaticText *m_aiBaseUrlLabel;
  //! Editable only for a Custom record; shows (read-only, via Disable())
  //! the fixed URL for a built-in one, so its value is still visible.
  wxTextCtrl *m_aiBaseUrlCtrl;
  wxStaticText *m_aiShapeLabel;
  wxChoice *m_aiShapeChoice;
  //! Basic-auth username, shown only for a Custom entry. Non-empty here
  //! turns m_aiKeyCtrl from an API key into a Basic password, which is
  //! what m_aiKeyLabel says out loud -- see UpdateAiCredentialLabel().
  wxStaticText *m_aiUsernameLabel;
  wxTextCtrl *m_aiUsernameCtrl;
  //! "API key:" or "Password:", per UpdateAiCredentialLabel().
  wxStaticText *m_aiKeyLabel;
  wxTextCtrl *m_aiKeyCtrl;
  /*! Deliberately a wxComboBox, not a wxChoice: the fetched list is a
    convenience, never an authority on what the user may type. A provider
    can offer a model its list endpoint doesn't mention (a fine-tune, a
    preview id, anything a local server was started with), the fetch can
    fail, and some providers have no list endpoint at all -- in every one
    of those cases this still has to behave exactly like the plain text
    field it replaced. */
  wxComboBox *m_aiModelCtrl;
  wxButton *m_aiRefreshModelsButton;
  //! One line of feedback for the model fetch ("Fetching...", how many
  //! arrived, or why none did). Starts empty and hidden.
  wxStaticText *m_aiModelFetchStatus;
  /*! Cleared in ~ConfigDialogue(). An in-flight model fetch's completion
    lambda captures a copy and gives up if it reads false, because Options
    is a dialog the user can close long before a slow or hung HTTP request
    finishes -- at which point every control the callback would otherwise
    touch is gone. (The request itself is owned by wxTheApp for the same
    reason: wxWebRequest delivers its events to a raw wxEvtHandler pointer
    and cannot be told that the dialog it was given has since died.) */
  std::shared_ptr<bool> m_aiUiAlive;
  wxHyperlinkCtrl *m_aiApiKeyLink;
  wxHyperlinkCtrl *m_aiModelListLink;
  //! Shown only for a Custom record; deletes it (and its stored API key)
  //! outright rather than just clearing its fields.
  wxButton *m_aiRemoveCustomProviderButton;
  //! Marks the stored key of the provider on display for deletion on OK.
  wxButton *m_aiForgetKeyButton;
  void OnAiForgetKey(wxCommandEvent &event);
  //! Says in the key field's hint what OK will do with the stored key.
  void UpdateAiKeyHint(const AiProviderUiRecord &rec);
  //! The key to use for rec right now: the one typed, or else the stored one.
  static wxString AiApiKeyToUse(const AiProviderUiRecord &rec);
  //! Re-lays-out the AI Chat tab after controls on it were shown or
  //! hidden -- see the implementation's comment for why a bare Layout()
  //! is not enough.
  void RelayoutAiChatPanel();
  void OnAiProviderChoice(wxCommandEvent &event);
  //! Relabels the credential field as the username is typed or cleared.
  void OnAiUsernameChanged(wxCommandEvent &event);
  //! Makes m_aiKeyLabel say whether the field below it is currently an API
  //! key or a Basic-auth password.
  void UpdateAiCredentialLabel();
  void OnAiRemoveCustomProvider(wxCommandEvent &event);
  void OnAiRefreshModels(wxCommandEvent &event);
  /*! Asks the currently-shown provider for its model ids and fills the
    model combobox's dropdown with whatever comes back.

    Only ever reached from the button beside that combobox, never from
    selecting a provider: most of these list endpoints want an API key,
    and a settings dialog should not hand one to a third party as a side
    effect of a dropdown selection. Because every call is therefore a
    deliberate press, every outcome is reported -- including "this
    provider has no list to offer". Never disturbs the typed value, only
    the dropdown's contents. */
  void StartAiModelFetch();
  //! Copies the on-screen key/model/(baseUrl/shape for Custom) fields back
  //! into m_aiProviderRecords[m_aiActiveProviderRecordIndex], if any --
  //! called before switching the displayed record and before saving.
  void StashAiProviderUiIntoRecord();
  //! The inverse: populates the shared detail box from
  //! m_aiProviderRecords[index], showing/hiding the Custom-only controls
  //! as needed. index == -1 hides the whole detail box ("None (disabled)").
  void LoadAiProviderRecordIntoUi(int index);
  //! Opens a small modal to create a new custom provider (name/shape/
  //! baseUrl/model); on success appends it to m_aiProviderRecords,
  //! rebuilds m_aiChatProviderChoice and selects it. Returns false (and
  //! changes nothing) if the user cancels.
  bool AddCustomAiProviderDialog();
  //! Rebuilds m_aiChatProviderChoice's items from m_aiProviderRecords (plus
  //! the fixed "None (disabled)" and "Add custom provider..." entries) and
  //! selects `selectIndex` (-1 for "None").
  void RebuildAiProviderChoice(int selectIndex);
#endif
  wxChoice *m_showUserDefinedLabels;
  wxButton *m_getStyleFont;
  //! Light / Dark / Follow-system selector (also picks which set the editor edits).
  wxChoice *m_appearanceChoice;
  wxListBox *m_styleFor;
  //! An example rectangle with the font color
  wxColourPickerCtrl *m_styleColor;
  wxCheckBox *m_boldCB;
  wxCheckBox *m_italicCB;
  wxCheckBox *m_slantedCB;
  wxCheckBox *m_strikethroughCB;
  wxCheckBox *m_underlinedCB;
  wxCheckBox *m_fixedFontInTC;
  wxCheckBox *m_unixCopy;
  wxCheckBox *m_changeAsterisk;
  wxCheckBox *m_hidemultiplicationSign;
  wxCheckBox *m_latin2Greek;
  wxCheckBox *m_keepPercentWithSpecials;
  wxBookCtrlBase *m_notebook;
  wxButton *m_saveStyle, *m_loadStyle;
  wxSpinCtrl *m_defaultPort;
  ExamplePanel *m_examplePanel;
  wxSpinCtrl *m_maxGnuplotMegabytes;
  wxSpinCtrl *m_autosaveMinutes;
  wxSpinCtrl *m_maxLayoutTime;
  wxTextCtrl *m_autoMathJaxURL;
  int m_maximaEmvRightClickRow = 0;

  //! Is called when the path to the maxima binary was changed.
  void UsesvgChanged(wxCommandEvent &event);

  //! Is called when the configuration dialog is closed.
  void OnClose(wxCloseEvent &event);

  void OnwxMathMLBrowse(wxCommandEvent &event);

  void OnIdle(wxIdleEvent &event);

  //! Called if a new item type that is to be styled is selected
  void OnChangeStyle(wxCommandEvent &event);

  //! A message dialog that appears if a change cannot be applied now.
  void OnChangeWarning(wxCommandEvent &event);

  //! Called if one of the checkboxes for bold, italic or underlined is toggled
  void OnCheckbox(wxCommandEvent &event);

  //! Sets the style example's style on style changes.
  void UpdateExample();

  //! Called if the font family is changed.
  void OnChangeFontFamily(wxCommandEvent &event);

  //! A "export the configuration" dialog
  void LoadSave(wxCommandEvent &event);

  //! Get the style currently being edited (see m_selectedStyle)
  TextStyle GetSelectedStyle() const;

  /*! The style the style editor's controls currently show and edit.

    Remembered from the wxEVT_LISTBOX event rather than asked from m_styleFor:
    wxQt sends that event from QListWidget::currentItemChanged, which Qt emits
    on a mouse click *before* it moves the selection, so m_styleFor->GetSelection()
    still names the previously selected style inside the handler. Using it made
    every click load (and every following edit write to) the previous style
    (GH #2527).
  */
  TextStyle m_selectedStyle = TS_CODE_DEFAULT;

  //! The size of the text font
  int m_fontSize;
  //! The size of the maths font.
  int m_mathFontSize;

  //! A list containing the pictograms for the tabs.
  wxVector<wxBitmapBundle> m_imageList;
};

#ifndef __WXMSW__

#endif // __WXMSW__

#endif // CONFIG_H
