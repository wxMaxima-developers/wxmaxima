// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2016-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file defines the class Configuration which serves as a fast configuration
  storage.
*/

#include "BuildConfig.h"
#include "Configuration.h"
#include "Bidi.h"
#ifdef WXM_USE_AI_TOOLS
#include "ai/AiProvider.h"
#endif

#include "cells/Cell.h"
#include "cells/TextStyle.h"
#include "Dirstructure.h"
#include "StringUtils.h"
#include <wx/filename.h>
#include <wx/config.h>
#include <wx/fileconf.h>
#include <wx/scrolwin.h>
#include <wx/font.h>
#include <wx/settings.h>
#include <wx/mimetype.h>
#include <wx/mstream.h>
#include <wx/string.h>
#include <wx/txtstrm.h>
#include <wx/wfstream.h>
#include <wx/wx.h>
#include <wx/xml/xml.h>
#include <algorithm>
#include <limits>
#include <wx/webview.h>

Configuration::Configuration(wxDC *dc, InitOpt options) :
  m_initOpts(options),
  m_eng{m_rd()}
{
  m_renderContext.SetRecalcDC(dc);
  wxConfigBase *config = wxConfig::Get();
  std::uniform_int_distribution<long> urd(std::numeric_limits<long>::min(), std::numeric_limits<long>::max());
  m_configId = urd(m_eng);
  if(!config->Read(wxS("configID"), &m_configId))
    config->Write(wxS("configID"), m_configId);

  // We want to read the zoom factor, but don't want it to be updated on each ReadConfig()
  config->Read(wxS("ZoomFactor"), &m_zoomFactor);

  m_maximaHelpInConsole = false;
  m_outdated = false;
  m_lineWidth_em = 88;
  m_workSheet = nullptr;
  SetBackgroundBrush(*wxWHITE_BRUSH);
  ResetAllToDefaults();
  ReadConfig();
}

Configuration::Configuration(const Configuration &o) :
  m_maximaSession(o.m_maximaSession),
  m_initOpts(o.m_initOpts),
  m_configId(o.m_configId),
  m_rd(),
  m_eng(m_rd()),
  m_maximaEnvVars(o.m_maximaEnvVars),
  m_filesToSave(o.m_filesToSave),
  m_fontRenderability(o.m_fontRenderability),
  m_displayMode(o.m_displayMode),
  m_showInputLabels(o.m_showInputLabels),
  m_wizardTab(o.m_wizardTab),
  m_display2d_Unicode(o.m_display2d_Unicode),
  m_usePartialForDiff(o.m_usePartialForDiff),
  m_autoSaveAsTempFile(o.m_autoSaveAsTempFile),
  m_language(o.m_language),
  m_autodetectMaxima(o.m_autodetectMaxima),
  m_autodetectHelpBrowser(o.m_autodetectHelpBrowser),
  m_useInternalHelpBrowser(o.m_useInternalHelpBrowser),
  m_singlePageManual(o.m_singlePageManual),
  m_incrementalSearch(o.m_incrementalSearch),
  m_autoSubscript(o.m_autoSubscript),
  m_workSheet(nullptr),
  m_renderContext(o.m_renderContext),
  m_wrapLatexMath(o.m_wrapLatexMath),
  m_allowNetworkHelp(o.m_allowNetworkHelp),
  m_exportContainsWXMX(o.m_exportContainsWXMX),
  m_htmlExportSelfContained(o.m_htmlExportSelfContained),
  m_tabbedWorksheets(o.m_tabbedWorksheets),
  m_texPreamble(o.m_texPreamble),
  m_parenthesisDrawMode(o.m_parenthesisDrawMode),
  m_TeXExponentsAfterSubscript(o.m_TeXExponentsAfterSubscript),
  m_helpBrowserUserLocation(o.m_helpBrowserUserLocation),
  m_maximaUserLocation(o.m_maximaUserLocation),
  m_hideBrackets(o.m_hideBrackets),
  m_overlayScrollbars(o.m_overlayScrollbars),
  m_printScale(o.m_printScale),
  m_printMargin_Top(o.m_printMargin_Top),
  m_printMargin_Bot(o.m_printMargin_Bot),
  m_printMargin_Left(o.m_printMargin_Left),
  m_printMargin_Right(o.m_printMargin_Right),
  m_printPaper(o.m_printPaper),
  m_printOrientation(o.m_printOrientation),
  m_printLayoutDpi(o.m_printLayoutDpi),
  m_documentPageSettings(o.m_documentPageSettings),
  m_rightToLeftDocument(o.m_rightToLeftDocument),
  m_showBrackets(o.m_showBrackets),
  m_printBrackets(o.m_printBrackets),
  m_changeAsterisk(o.m_changeAsterisk),
  m_notifyIfIdle(o.m_notifyIfIdle),
  m_findDialogDockable(o.m_findDialogDockable),
  m_mcpServerEnabled(o.m_mcpServerEnabled),
  m_mcpServerPort(o.m_mcpServerPort),
  m_aiChatProvider(o.m_aiChatProvider),
  m_aiModelAnthropic(o.m_aiModelAnthropic),
  m_aiModelOpenAI(o.m_aiModelOpenAI),
  m_aiModelGoogle(o.m_aiModelGoogle),
  m_aiModelQwen(o.m_aiModelQwen),
  m_aiModelGitHubModels(o.m_aiModelGitHubModels),
  m_aiModelDeepSeek(o.m_aiModelDeepSeek),
  m_aiModelOpenRouter(o.m_aiModelOpenRouter),
  m_aiModelHetzner(o.m_aiModelHetzner),
  m_aiCustomProvidersJson(o.m_aiCustomProvidersJson),
  m_aiActiveCustomProviderId(o.m_aiActiveCustomProviderId),
  m_displayedDigits(o.m_displayedDigits),
  m_autoWrap(o.m_autoWrap),
  m_autoIndent(o.m_autoIndent),
  m_showAllDigits(o.m_showAllDigits),
  m_lineBreaksInLongNums(o.m_lineBreaksInLongNums),
  m_digitGrouping(o.m_digitGrouping),
  m_digitGroupingMinDigits(o.m_digitGroupingMinDigits),
  m_matchParens(o.m_matchParens),
  m_insertAns(o.m_insertAns),
  m_openHCaret(o.m_openHCaret),
  m_labelWidth(o.m_labelWidth),
  m_indent(o.m_indent),
  m_latin2greek(o.m_latin2greek),
  m_zoomFactor(o.m_zoomFactor),
  m_outdated(o.m_outdated),
  m_maximaParameters(o.m_maximaParameters),
  m_keepPercent(o.m_keepPercent),
  m_restartOnReEvaluation(o.m_restartOnReEvaluation),
  m_fontCMRI(o.m_fontCMRI),
  m_fontCMSY(o.m_fontCMSY),
  m_fontCMEX(o.m_fontCMEX),
  m_fontCMMI(o.m_fontCMMI),
  m_fontCMTI(o.m_fontCMTI),
  m_lineWidth_em(o.m_lineWidth_em),
  m_showLabelChoice(o.m_showLabelChoice),
  m_fixReorderedIndices(o.m_fixReorderedIndices),
  m_mathJaxURL(o.m_mathJaxURL),
  m_mathJaxURL_UseUser(o.m_mathJaxURL_UseUser),
  m_showCodeCells(o.m_showCodeCells),
  m_showLength(o.m_showLength),
  m_usepngCairo(o.m_usepngCairo),
  m_enterEvaluates(o.m_enterEvaluates),
  m_useSVG(o.m_useSVG),
  m_fixedFontTC(o.m_fixedFontTC),
  m_TOCshowsSectionNumbers(o.m_TOCshowsSectionNumbers),
  m_indentMaths(o.m_indentMaths),
  m_abortOnError(o.m_abortOnError),
  m_showMatchingParens(o.m_showMatchingParens),
  m_hidemultiplicationsign(o.m_hidemultiplicationsign),
  m_offerKnownAnswers(o.m_offerKnownAnswers),
  m_screenReaderAnnouncesMathML(o.m_screenReaderAnnouncesMathML),
  m_defaultPort(o.m_defaultPort),
  m_maxGnuplotMegabytes(o.m_maxGnuplotMegabytes),
  m_defaultPlotHeight(o.m_defaultPlotHeight),
  m_defaultPlotWidth(o.m_defaultPlotWidth),
  m_saveUntitled(o.m_saveUntitled),
  m_cursorJump(o.m_cursorJump),
  m_arrowKeysSkipOutput(o.m_arrowKeysSkipOutput),
  m_numpadEnterEvaluates(o.m_numpadEnterEvaluates),
  m_saveImgFileName(o.m_saveImgFileName),
  m_documentclass(o.m_documentclass),
  m_documentclassOptions(o.m_documentclassOptions),
  m_htmlEquationFormat(o.m_htmlEquationFormat),
  m_defaultBackgroundColor(o.m_defaultBackgroundColor),
  m_greekSidebar_ShowLatinLookalikes(o.m_greekSidebar_ShowLatinLookalikes),
  m_greekSidebar_Show_mu(o.m_greekSidebar_Show_mu),
  m_symbolPaneAdditionalChars(o.m_symbolPaneAdditionalChars),
  m_symbolShortcuts(o.m_symbolShortcuts),
  m_menuShortcuts(o.m_menuShortcuts),
  m_appearance(o.m_appearance),
  m_recentItems(o.m_recentItems),
  m_bitmapScale(o.m_bitmapScale),
  m_defaultFramerate(o.m_defaultFramerate),
  m_tocDepth(o.m_tocDepth),
  m_autoSaveMinutes(o.m_autoSaveMinutes),
  m_maxLayoutTime(o.m_maxLayoutTime),
  m_layoutStrategy(o.m_layoutStrategy),
  m_oversizedMatrices(o.m_oversizedMatrices),
  m_oversizedMatricesOverridable(o.m_oversizedMatricesOverridable),
  m_imageBackdrop(o.m_imageBackdrop),
  m_wxMathML_Filename(o.m_wxMathML_Filename),
  m_maximaHelpInConsole(o.m_maximaHelpInConsole),
  m_cellCfgCnt(o.m_cellCfgCnt.load())
{
#ifdef __WXMSW__
  m_useWgnuplot = o.m_useWgnuplot;
#endif
  m_styleStore = o.m_styleStore;
}


void Configuration::SetWorkSheet(wxScrolledCanvas *workSheet)
{
  m_workSheet = workSheet;
  if(workSheet)
    m_renderContext.AttachWorksheetDC(workSheet);
  else
    m_renderContext.DetachWorksheetDC();
}

wxSize Configuration::GetPPI() const {
  wxSize ppi;
  if(GetRecalcDC())
    {
      if(GetRecalcDC()->IsOk())
        ppi = GetRecalcDC()->GetPPI();
    }
  if((ppi.x < 10 ) || (ppi.y < 10 ))
    {
      if (GetWorkSheet()) {
        int display_idx = wxDisplay::GetFromWindow(GetWorkSheet());
        if (display_idx >= 0)
          ppi = wxDisplay(display_idx).GetPPI();
      }
    }
  if((ppi.x < 10 ) || (ppi.y < 10 ))
    ppi = wxSize(96, 96);
  return ppi;
}

void Configuration::ResetAllToDefaults() {
  RecalculateForce();
  m_display2d_Unicode = true;
  m_printMargin_Top = 10;
  m_printMargin_Bot = 10;
  m_printMargin_Left = 10;
  m_printMargin_Right = 10;
  m_printPaper = wxPAPER_A4;
  m_printOrientation = wxPORTRAIT;
  m_printLayoutDpi = wxm::PageSettings::DefaultLayoutDpi;

  m_wizardTab = 0;
  m_fontRenderability.ClearValues();
  m_showAllDigits = false;
  m_lineBreaksInLongNums = false;
  // Opt-out: on unless switched off in the configuration dialogue. 5 digits
  // leaves 4-digit numbers like years alone, as SI's style guide does.
  m_digitGrouping = true;
  m_digitGroupingMinDigits = 5;
  m_autoSaveMinutes = 3;
  m_maxLayoutTime = 5;
  m_numpadEnterEvaluates = true;
  m_saveImgFileName = false;
  m_maximaEnvVars.clear();
  // Tell gnuplot not to wait for <enter> every few lines
#ifndef __WXMSW__
  m_maximaEnvVars[wxS("PAGER")] = wxS("cat");
#endif
  m_wrapLatexMath = true;
  m_allowNetworkHelp = false;
  m_exportContainsWXMX = true;
  m_htmlExportSelfContained = false;
  m_tabbedWorksheets = true;
  m_bitmapScale = 3;
  m_defaultFramerate = 12;
  m_tocDepth = 255;
  m_fixedFontTC = false;
  m_hideMarkerForThisMessage.clear();
#ifdef __WXOSX__
  m_usepngCairo = false;
#else
  m_usepngCairo = true;
#endif
  m_wxMathML_Filename.Clear();

  m_mathJaxURL =
    wxS("https://cdn.jsdelivr.net/npm/mathjax@4/tex-mml-chtml.js");
  m_usePartialForDiff = false, m_documentclass = wxS("article");
  m_documentclassOptions = wxS("fleqn");
  m_incrementalSearch = true;
  m_symbolPaneAdditionalChars = wxS("Øü§");
  m_symbolShortcuts.clear();
  m_menuShortcuts.clear();
  m_hidemultiplicationsign = true;
  m_autodetectHelpBrowser = true;
  m_singlePageManual = false;
  m_useInternalHelpBrowser = OfferInternalHelpBrowser();
#ifdef __WXGTK__
  m_helpBrowserUserLocation = wxS("xdg-open");
#else
  // see https://docs.wxwidgets.org/3.0/classwx_mime_types_manager.html
  auto *manager = wxTheMimeTypesManager;
  // Null if no program is registered for HTML files.
  const std::unique_ptr<wxFileType> filetype(manager->GetFileTypeFromExtension("html"));
  if (filetype)
    m_helpBrowserUserLocation = filetype->GetOpenCommand({});
#endif

  m_TeXExponentsAfterSubscript = false;
  m_saveUntitled = true;
  m_cursorJump = true;
  m_arrowKeysSkipOutput = false;
  m_autoSaveAsTempFile = false;
  m_htmlEquationFormat = mathML;
  m_autodetectMaxima = true;
  m_mathJaxURL_UseUser = false;
  m_TOCshowsSectionNumbers = false;
  m_appearance = Appearance::followSystem;
  m_recentItems = 10;
  m_parenthesisDrawMode = ascii;
  m_zoomFactor = 1.0; // affects returned fontsizes
  // Scalable (SVG) plots are opt-in: LunaSVG, the only renderer that draws
  // their text, refuses some gnuplot SVGs entirely, which leaves an empty
  // plot. Even when switched on, wxMaxima::ConfigChanged() falls back to PNG
  // if the renderer can't draw text (SvgBitmap::RendersText()). The Plot
  // menu's "Scalable plots" item switches wxplot_usesvg for the session.
  m_useSVG = false;
  m_changeAsterisk = true;
  m_latin2greek = false;
  m_enterEvaluates = false;
  m_printScale = 1.0;
  m_notifyIfIdle = true;
  m_findDialogDockable = false;
  m_mcpServerEnabled = false;
  m_mcpServerPort = 8765;
  // Outside the #ifdef: ScalarConfigSettings() reads and writes this one in
  // every build, so a build without the AI tools handed wxConfig::Read() an
  // uninitialised int (an intermittent "int overflow in wxConfig::Read"
  // assert) and wrote that garbage into the user's configuration.
  m_aiChatProvider = 0; // AiProviderKind::None
#ifdef WXM_USE_AI_TOOLS
  // A single source of truth for these, via AiProviderDefaultModel(), not a
  // second hardcoded copy here: found live while updating Anthropic's own
  // default to its rolling "-latest" alias -- this file's own copy was the
  // one Options actually displayed, and it was untouched by that edit,
  // exactly the kind of silent drift a duplicated constant invites.
  m_aiModelAnthropic = AiProviderDefaultModel(AiProviderKind::Anthropic);
  m_aiModelOpenAI = AiProviderDefaultModel(AiProviderKind::OpenAI);
  m_aiModelGoogle = AiProviderDefaultModel(AiProviderKind::Google);
  m_aiModelQwen = AiProviderDefaultModel(AiProviderKind::Qwen);
  m_aiModelGitHubModels = AiProviderDefaultModel(AiProviderKind::GitHubModels);
  m_aiModelDeepSeek = AiProviderDefaultModel(AiProviderKind::DeepSeek);
  m_aiModelOpenRouter = AiProviderDefaultModel(AiProviderKind::OpenRouter);
  m_aiModelHetzner = AiProviderDefaultModel(AiProviderKind::Hetzner);
#endif
  m_fixReorderedIndices = true;
  m_rightToLeftDocument = false;
  m_showBrackets = true;
  m_printBrackets = false;
  m_hideBrackets = true;
  m_overlayScrollbars = false;
  m_defaultPlotWidth = 1200;
  m_defaultPlotHeight = 900;
  SetLanguage(wxLANGUAGE_DEFAULT);
  m_showLabelChoice = labels_prefer_user;
  m_abortOnError = true;
  m_defaultPort = 49152;
  m_maxGnuplotMegabytes = 4;
  m_indentMaths = true;
  m_indent = -1;
  m_autoSubscript = 2;
  m_showCodeCells = true;
  m_greekSidebar_ShowLatinLookalikes = false;
  m_greekSidebar_Show_mu = false;
  m_showLength = 2;
  m_layoutStrategy = LayoutStrategy::layout2DIfFits;
  m_oversizedMatrices = OversizedMatrices::elide;
  m_imageBackdrop = ImageBackdrop::onDarkBackground;
  m_offerKnownAnswers = true;
  m_screenReaderAnnouncesMathML = false;
  m_parenthesisDrawMode = ascii;
  // Text AND code cells wrap by default. Existing installations have an
  // autoWrapMode key in their config, which overrides this; the pre-tri-state
  // legacy value 3 that old installations persist is clamped to "text only"
  // in ReadConfig, so for those users code wrapping stays opt-in.
  m_autoWrap = 2;
  m_displayedDigits = 100;
  m_autoIndent = true;
  m_restartOnReEvaluation = true;
  m_matchParens = true;
  m_showMatchingParens = true;
  m_insertAns = false;
  m_openHCaret = false;
  m_labelWidth = 4;
  m_zoomFactor = 1.0;
  m_keepPercent = true;
  InitStyles();
}

static const Configuration::EscCodeContainer &EscCodes() {
  static const Configuration::EscCodeContainer escCodes{
    {wxS("pm"), wxS("\u00B1")},
    {wxS("+/-"), wxS("\u00B1")},
    {wxS("alpha"), wxS("\u03B1")},
    {wxS("beta"), wxS("\u03B2")},
    {wxS("gamma"), wxS("\u03B3")},
    {wxS("delta"), wxS("\u03B4")},
    {wxS("epsilon"), wxS("\u03B5")},
    {wxS("zeta"), wxS("\u03B6")},
    {wxS("eta"), wxS("\u03B7")},
    {wxS("theta"), wxS("\u03B8")},
    {wxS("iota"), wxS("\u03B9")},
    {wxS("kappa"), wxS("\u03BA")},
    {wxS("lambda"), wxS("\u03BB")},
    {wxS("mu"), wxS("\u03BC")},
    {wxS("nu"), wxS("\u03BD")},
    {wxS("xi"), wxS("\u03BE")},
    {wxS("om"), wxS("\u03BF")},
    {wxS("omicron"), wxS("\u03BF")},
    {wxS("nabla"), wxS("\u2207")},
    {wxS("pi"), wxS("\u03C0")},
    {wxS("rho"), wxS("\u03C1")},
    {wxS("sigma"), wxS("\u03C3")},
    {wxS("tau"), wxS("\u03C4")},
    {wxS("upsilon"), wxS("\u03C5")},
    {wxS("phi"), wxS("\u03C6")},
    {wxS("chi"), wxS("\u03C7")},
    {wxS("psi"), wxS("\u03C8")},
    {wxS("omega"), wxS("\u03C9")},
    {wxS("Alpha"), wxS("\u0391")},
    {wxS("Beta"), wxS("\u0392")},
    {wxS("Gamma"), wxS("\u0393")},
    {wxS("Delta"), wxS("\u0394")},
    {wxS("Epsilon"), wxS("\u0395")},
    {wxS("Zeta"), wxS("\u0396")},
    {wxS("Eta"), wxS("\u0397")},
    {wxS("Theta"), wxS("\u0398")},
    {wxS("Iota"), wxS("\u0399")},
    {wxS("Kappa"), wxS("\u039A")},
    {wxS("Lambda"), wxS("\u039B")},
    {wxS("Mu"), wxS("\u039C")},
    {wxS("Nu"), wxS("\u039D")},
    {wxS("Xi"), wxS("\u039E")},
    {wxS("Omicron"), wxS("\u039F")},
    {wxS("Pi"), wxS("\u03A0")},
    {wxS("Rho"), wxS("\u03A1")},
    {wxS("Sigma"), wxS("\u03A3")},
    {wxS("Tau"), wxS("\u03A4")},
    {wxS("Upsilon"), wxS("\u03A5")},
    {wxS("Phi"), wxS("\u03A6")},
    {wxS("Chi"), wxS("\u03A7")},
    {wxS("Psi"), wxS("\u03A8")},
    {wxS("Omega"), wxS("\u03A9")},
    {wxS("Ohm"), wxS("\u03A9")},
    //////////////////////////
    {wxS("^2"), wxS("\u00B2")},
    {wxS("^3"), wxS("\u00B3")},
    {wxS("/2"), wxS("\u00BD")},
    {wxS("sq"), wxS("\u221A")},
    {wxS("ii"), wxS("\u2148")},
    {wxS("ee"), wxS("\u2147")},
    {wxS("hb"), wxS("\u210F")},
    {wxS("in"), wxS("\u2208")},
    {wxS("impl"), wxS("\u21D2")},
    {wxS("inf"), wxS("\u221e")},
    {wxS("empty"), wxS("\u2205")},
    {wxS("TB"), wxS("\u25b6")},
    {wxS("tb"), wxS("\u25b8")},
    {wxS("and"), wxS("\u22C0")},
    {wxS("or"), wxS("\u22C1")},
    {wxS("xor"), wxS("\u22BB")},
    {wxS("nand"), wxS("\u22BC")},
    {wxS("nor"), wxS("\u22BD")},
    {wxS("implies"), wxS("\u21D2")},
    {wxS("=>"), wxS("\u21D2")},
    {wxS("<=>"), wxS("\u21D4")},
    {wxS("not"), wxS("\u00AC")},
    {wxS("union"), wxS("\u22C3")},
    {wxS("inter"), wxS("\u22C2")},
    {wxS("subseteq"), wxS("\u2286")},
    {wxS("subset"), wxS("\u2282")},
    {wxS("notsubseteq"), wxS("\u2288")},
    {wxS("notsubset"), wxS("\u2284")},
    {wxS("hbar"), wxS("\u0127")},
    {wxS("Hbar"), wxS("\u0126")},
    {wxS("partial"), wxS("\u2202")},
    {wxS("integral"), wxS("\u222b")},
    {wxS("approx"), wxS("\u2245")},
    {wxS("prop"), wxS("\u221d")},
    {wxS("propto"), wxS("\u221d")},
    {wxS("neq"), wxS("\u2260")},
    {wxS("!="), wxS("\u2260")},
    {wxS("/="), wxS("\u2260")},
    {wxS("#"), wxS("\u2260")},
    {wxS("<="), wxS("\u2264")},
    {wxS("leq"), wxS("\u2264")},
    {wxS(">="), wxS("\u2265")},
    {wxS("geq"), wxS("\u2265")},
    {wxS("ll"), wxS("\u226A")},
    {wxS("<<"), wxS("\u226A")},
    {wxS("gg"), wxS("\u226B")},
    {wxS(">>"), wxS("\u226B")},
    {wxS("qed"), wxS("\u220E")},
    {wxS("equiv"), wxS("\u2263")},
    {wxS("sum"), wxS("\u2211")},
    {wxS("prod"), wxS("\u220F")},
    {wxS("product"), wxS("\u220F")},
    {wxS("exists"), wxS("\u2203")},
    {wxS("nexists"), wxS("\u2204")},
    {wxS("parallel"), wxS("\u2225")},
    {wxS("perp"), wxS("\u27C2")},
    {wxS("perpendicular"), wxS("\u27C2")},
    {wxS("bot"), wxS("\u27C2")},
    {wxS("leadsto"), wxS("\u219D")},
    {wxS("->"), wxS("\u2192")},
    {wxS("-->"), wxS("\u27F6")},
    {wxS(" --> "), wxS("\u27F6")},
  };
  return escCodes;
}

void Configuration::InitStyles() {
  m_showInputLabels = true;
  m_styleStore.SetDefaults();
  m_styleStore.SetDarkDefaults();
  m_styleStore.SetUseDark(UseDarkMode());
}

bool Configuration::SystemIsDark() {
  return wxSystemSettings::GetAppearance().IsDark();
}

bool Configuration::FollowSystemAppearance(bool systemIsDark) {
  if (m_appearance != Appearance::followSystem)
    return false;
  if (m_styleStore.UsingDark() == systemIsDark)
    return false;
  m_styleStore.SetUseDark(systemIsDark);
  UpdateBackgroundBrush();
  // The two sets may use different fonts, not just different colours.
  RecalculateForce();
  return true;
}

const wxString &Configuration::GetEscCode(const wxString &key) {
  auto &escCodes = EscCodes();
  auto it = escCodes.find(key);
  if (it != escCodes.end())
    return it->second;
  return wxm::emptyString;
}

Configuration::EscCodeIterator Configuration::EscCodesBegin() {
  return EscCodes().cbegin();
}
Configuration::EscCodeIterator Configuration::EscCodesEnd() {
  return EscCodes().cend();
}

wxString Configuration::GetAutosubscript_string() const {
  switch (m_autoSubscript) {
  case 0:
    return "nil";
  case 1:
    return "t";
  default:
    // The Maxima symbol is $all: 'all would be a Lisp symbol of the same
    // name, which no comparison in wxMathML.lisp matches (#1653).
    return "'$all";
  }
}

void Configuration::ShowCodeCells(bool show) {
  if(m_showCodeCells != show)
    RecalculateForce();
  m_showCodeCells = show;
}

void Configuration::UpdateBackgroundBrush() {
  m_renderContext.SetBackgroundBrush(*wxTheBrushList->FindOrCreateBrush(
    m_styleStore[TS_DOCUMENT_BACKGROUND].GetColor(), wxBRUSHSTYLE_SOLID));
}

void Configuration::SetBackgroundBrush(const wxBrush &brush) {
  m_renderContext.SetBackgroundBrush(brush);
}

wxBrush Configuration::GetTooltipBrush() const {
  return *wxTheBrushList->FindOrCreateBrush(
    TooltipMarkerColour(GetBackgroundBrush().GetColour()), wxBRUSHSTYLE_SOLID);
}

wxColour Configuration::TooltipMarkerColour(const wxColour &background) {
  wxColour bg = background.IsOk() ? background : *wxWHITE;
  // Rec. 601 luma: good enough to tell a light from a dark background.
  const double luma = 0.299 * bg.Red() + 0.587 * bg.Green() + 0.114 * bg.Blue();
  // Light: what the old half-transparent pale yellow looked like on white.
  // Dark: a quarter of the way to amber, which keeps light text readable.
  const wxColour tint = (luma >= 128) ? wxColour(255, 255, 192) : wxColour(255, 200, 0);
  const double amount = (luma >= 128) ? 0.5 : 0.25;
  auto mix = [amount](unsigned char from, unsigned char to) {
    return static_cast<unsigned char>(from + (to - from) * amount + 0.5);
  };
  return wxColour(mix(bg.Red(), tint.Red()), mix(bg.Green(), tint.Green()),
                  mix(bg.Blue(), tint.Blue()));
}

wxColour Configuration::OutsidePageColour(const wxColour &background) {
  const wxColour bg = background.IsOk() ? background : *wxWHITE;
  constexpr double amount = 0.25;
  constexpr double gray = 128;
  auto mix = [](unsigned char from) {
    return static_cast<unsigned char>(std::lround(from + (gray - from) * amount));
  };
  return wxColour(mix(bg.Red()), mix(bg.Green()), mix(bg.Blue()));
}

wxString Configuration::FindProgram(const wxString &location) {
  if (location.IsEmpty())
    return location;

  // A path is taken as it is; a bare program name ("maxima", the default on
  // Linux) is only looked for next to wxMaxima and in the PATH -- never in
  // the current directory, which is wherever wxMaxima was started from, e.g.
  // the folder of a worksheet that was double-clicked. A program planted
  // there under the name "maxima" would otherwise run instead of Maxima.
  const wxFileName locationName(location);
  const bool isBareName = locationName.GetPath().IsEmpty();
  if (!isBareName && wxFileExists(location))
    return location;

  wxString exePath;
  #if defined __WXOSX__
  // Find the program within our application bundle (it used to look in
  // <executable>/Contents/Resources/, below the executable file itself).
  if (isBareName) {
    exePath = wxStandardPaths::Get().GetResourcesDir() + wxS("/") + location;
    if (wxFileExists(exePath))
      return exePath;
  }
  #endif

  // Next to the wxMaxima executable. (This used to append the name to the
  // executable's own path, giving e.g. /usr/bin/wxmaximamaxima, so it never
  // found anything.)
  if (isBareName) {
    exePath = wxFileName(wxStandardPaths::Get().GetExecutablePath()).GetPathWithSep() +
      location;
    if (wxFileExists(exePath))
      return exePath;
  }

  if (!(location.EndsWith("/") || location.EndsWith("\\"))) {
    wxPathList pathlist;
    pathlist.AddEnvList(wxS("PATH"));
    wxString path = pathlist.FindAbsoluteValidPath(location);
    if (!path.empty())
      return path;
    #if defined __WXMSW__
    // NB: the result must be assigned back to `path` -- otherwise these
    // extension-qualified PATH lookups are no-ops and e.g. maxima.bat on PATH is
    // never found (which left wxMaxima unable to locate Maxima on Windows when it
    // was not installed next to wxmaxima.exe).
    path = pathlist.FindAbsoluteValidPath(location + wxS(".exe"));
    if (!path.empty())
      return path;
    path = pathlist.FindAbsoluteValidPath(location + wxS(".bat"));
    if (!path.empty())
      return path;
    #endif
    #if defined __WXOSX__
    path = pathlist.FindAbsoluteValidPath(location + wxS(".app"));
    if (!path.empty())
      return path;
    #endif
  }
  return wxEmptyString;
}

wxEnvVariableHashMap Configuration::MaximaEnvironment() const {
  // wxGetEnvMap() overwrites what already is in the map, so it has to be first.
  wxEnvVariableHashMap environment;
  if (!wxGetEnvMap(&environment))
    wxLogMessage(wxS("Could not read wxMaxima's own environment variables."));
  if (!GetMaximaLang().IsEmpty())
    environment[wxS("LANG")] = GetMaximaLang();
  for (const auto &[name, value] : m_maximaEnvVars)
    environment[name] = value;
  return environment;
}

void Configuration::ReadConfig() {
  RecalculateForce();
  wxConfigBase *config = wxConfig::Get();

  // All mechanical scalar settings share one key<->member table with
  // WriteStyles(), so the read and the write side cannot disagree on a key.
  // Keys that need extra logic (migrations, clamping, randomization) are
  // handled individually below.
  for (const auto &setting : ScalarConfigSettings())
    std::visit([&](auto member) { config->Read(setting.key, &(this->*member)); },
               setting.member);

  // autoWrapMode migration: before code wrapping became selectable the
  // compiled-in default 3 was persisted by every installation. Clamp it (and
  // any other out-of-range value) to "text only", so code wrapping stays
  // opt-in for existing users.
  SetAutoWrap(m_autoWrap);

#ifdef WXM_USE_AI_TOOLS
  // AI API key migration: these four used to be plain strings in this same
  // scalar-settings table (aiApiKeyAnthropic/OpenAI/Google/Qwen), stored in
  // clear text in wxConfig's own backing file same as everything else here.
  // They now live only in the OS secret store (AiProvider::SaveApiKey()) --
  // move any value a pre-upgrade install already wrote here into the
  // secret store, then delete it from this file immediately (not just from
  // the in-memory Configuration object) so the plain-text copy doesn't
  // linger on disk until some unrelated setting change happens to trigger a
  // save. If no secret store is available on this system, deliberately
  // leave the old value exactly where it is rather than either migrating
  // it somewhere unsafe or silently discarding a key the user may still
  // want once a keyring becomes available -- AiProvider::SecretStoreAvailable()
  // being false already hides the whole AI Chat feature from the UI, so
  // this dormant value is simply unreachable until then, not lost.
  if (AiProvider::SecretStoreAvailable()) {
    static const struct { const wxStringCharType *configKey; AiProviderKind kind; }
    legacyAiKeys[] = {
      {wxS("aiApiKeyAnthropic"), AiProviderKind::Anthropic},
      {wxS("aiApiKeyOpenAI"), AiProviderKind::OpenAI},
      {wxS("aiApiKeyGoogle"), AiProviderKind::Google},
      {wxS("aiApiKeyQwen"), AiProviderKind::Qwen},
    };
    for (const auto &legacy : legacyAiKeys) {
      wxString oldValue;
      if (config->Read(legacy.configKey, &oldValue) && !oldValue.IsEmpty()) {
        AiProvider::SaveApiKey(AiProvider::BuiltinProviderSecretService(legacy.kind), oldValue);
        config->DeleteEntry(legacy.configKey);
      }
    }
  }
#endif

  config->Read(wxS("configID"), &m_configId);

  m_fontRenderability.ReadFrom(config);

  // autoSaveMinutes and MaxLayoutTime are read by the table loop above; clamp
  // them here, same as displayedDigits/showLength/tocDepth below.
  if (m_autoSaveMinutes <= 0)
    m_autoSaveMinutes = 3;
  if (m_maxLayoutTime <= 0)
    m_maxLayoutTime = 5;

  {
    wxString hideMessagesConfigString;
    {
      config->Read(wxS("suppressYellowMarkerMessages"),
                   &hideMessagesConfigString);
      // Write the string into a memory buffer
      wxMemoryOutputStream ostream;
      wxTextOutputStream txtstrm(ostream);
      txtstrm.WriteString(hideMessagesConfigString);
      wxMemoryInputStream istream(
                                  ostream.GetOutputStreamBuffer()->GetBufferStart(),
                                  ostream.GetOutputStreamBuffer()->GetBufferSize());
      wxXmlDocument xmlDocument;
      if ((!hideMessagesConfigString.IsEmpty()) &&
          (xmlDocument.Load(istream))) {
        wxXmlNode *headNode = xmlDocument.GetDocumentNode();
        if (headNode) {
          headNode = headNode->GetChildren();
          while ((headNode) && (headNode->GetName() != wxS("markers")))
            headNode = headNode->GetNext();
          if(headNode)
            {
              wxXmlNode *entry = headNode->GetChildren();
              while (entry) {
                if (entry->GetName() == wxS("hide")) {
                  wxXmlNode *node = entry->GetChildren();
                  if (node) {
                    HideMarkerForThisMessage(node->GetContent(), true);
                  }
                }
                entry = entry->GetNext();
              }
            }
        }
      }
    }
    {
      wxString maximaEnvironmentString;
      config->Read(wxS("maximaEnvironment"), &maximaEnvironmentString);
      // Write the string into a memory buffer
      wxMemoryOutputStream ostream;
      wxTextOutputStream txtstrm(ostream);
      txtstrm.WriteString(maximaEnvironmentString);
      wxMemoryInputStream istream(
                                  ostream.GetOutputStreamBuffer()->GetBufferStart(),
                                  ostream.GetOutputStreamBuffer()->GetBufferSize());
      wxXmlDocument xmlDocument;
      if ((!maximaEnvironmentString.IsEmpty()) && (xmlDocument.Load(istream))) {
        wxXmlNode *headNode = xmlDocument.GetDocumentNode();
        if (headNode) {
          headNode = headNode->GetChildren();
          while (headNode) {
            if (headNode->GetName() == wxS("entries")) {
              m_maximaEnvVars.clear();
              wxXmlNode *entryNode = headNode->GetChildren();
              while (entryNode) {
                if (entryNode->GetName() == wxS("entry")) {
                  wxXmlNode *entry = entryNode->GetChildren();
                  wxString var;
                  wxString value;
                  while (entry) {
                    if (entry->GetName() == wxS("var")) {
                      wxXmlNode *node = entry->GetChildren();
                      while (node) {
                        if (node->GetType() == wxXML_TEXT_NODE)
                          var = node->GetContent();
                        node = node->GetNext();
                      }
                    }
                    if (entry->GetName() == wxS("value")) {
                      wxXmlNode *node = entry->GetChildren();
                      while (node) {
                        if (node->GetType() == wxXML_TEXT_NODE)
                          value = node->GetContent();
                        node = node->GetNext();
                      }
                    }
                    entry = entry->GetNext();
                  }
                  if (!var.IsEmpty())
                    m_maximaEnvVars[std::move(var)] = std::move(value);
                }
                entryNode = entryNode->GetNext();
              }
            }
            headNode = headNode->GetNext();
          }
        }
      }
    }
  }
  #ifdef __WXMSW__
  config->Read("usewgnuplot", &m_useWgnuplot);
  #endif
  if (!config->Read(wxS("AutoSaveAsTempFile"), &m_autoSaveAsTempFile)) {
    long autoSaveMinutes = 3;
    config->Read(wxS("autoSaveMinutes"), &autoSaveMinutes);
    m_autoSaveAsTempFile = (autoSaveMinutes == 0);
  }
  // language stays hand-written (out of ScalarConfigSettings()): a stored
  // "unknown" language is normalized to the system default, so the value does
  // not survive a blind round-trip and it needs this fix-up after the read.
  config->Read("language", &m_language);
  if (m_language == wxLANGUAGE_UNKNOWN)
    m_language = wxLANGUAGE_DEFAULT;
  // Migration: before there was one setting for where help is shown, this
  // key said where Maxima showed its own help: 0 = console, 1 = sidebar,
  // 2 = browser. Only "console" has an equivalent now.
  if (!config->HasEntry(wxS("maximaHelpInConsole"))) {
    long format;
    if (config->Read(wxS("maximaHelpFormat"), &format))
      m_maximaHelpInConsole = (format == 0);
  }
  // Appearance: read the explicit setting if present; otherwise this is a config
  // from before the dark/light style sets existed -> migrate the old "invert
  // brightness" toggle once the styles are loaded (see after ReadStyles()).
  const bool haveAppearanceSetting = config->HasEntry(wxS("appearance"));
  bool legacyInvertBackground = false;
  if (haveAppearanceSetting) {
    long appearance = static_cast<long>(Appearance::followSystem);
    config->Read(wxS("appearance"), &appearance);
    if (appearance < 0 || appearance > static_cast<long>(Appearance::followSystem))
      appearance = static_cast<long>(Appearance::followSystem);
    m_appearance = static_cast<Appearance>(appearance);
  } else {
    config->Read(wxS("invertBackground"), &legacyInvertBackground);
    m_appearance = Appearance::followSystem;
  }
  config->Read("helpBrowser", &m_helpBrowserUserLocation);
  if (config->HasEntry(wxS("showHelpInSidebar")))
    config->Read(wxS("showHelpInSidebar"), &m_useInternalHelpBrowser);
  else {
    bool stored;
    if (config->Read(wxS("useInternalHelpBrowser"), &stored)) {
#ifdef __WINDOWS__
      constexpr bool storedOnWindows = true;
#else
      constexpr bool storedOnWindows = false;
#endif
      m_useInternalHelpBrowser = ShowHelpInSidebarFromOldKey(
        stored, storedOnWindows, m_useInternalHelpBrowser);
    }
  }
  {
    int tmp = static_cast<int>(m_htmlEquationFormat);
    config->Read("HTMLequationFormat", &tmp);
    // The TeX-via-MathJaX HTML export was removed; migrate saved configs (whose
    // old default was mathJaX_TeX) to native MathML. Also clamp anything out of
    // range to the default.
    if ((tmp < 0) || (tmp >= html_export_invalidChoice) || (tmp == mathJaX_TeX))
      tmp = mathML;
    m_htmlEquationFormat = static_cast<Configuration::htmlExportFormat>(tmp);
  }

  config->Read(wxS("autosubscript"), &m_autoSubscript);
  if(m_autoSubscript < 0)
    m_autoSubscript = 0;
  if(m_autoSubscript > 2)
    m_autoSubscript = 2;
  {
    int ls = static_cast<int>(m_layoutStrategy);
    config->Read(wxS("layoutStrategy"), &ls);
    if (ls < 0 || ls > 2) ls = 1;
    m_layoutStrategy = static_cast<LayoutStrategy>(ls);
  }
  {
    int om = static_cast<int>(m_oversizedMatrices);
    config->Read(wxS("oversizedMatrices"), &om);
    // An out-of-range value (a newer wxMaxima's mode, or a hand-edited file)
    // falls back to the default.
    if (om < 0 || om > static_cast<int>(OversizedMatrices::scroll))
      om = static_cast<int>(OversizedMatrices::elide);
    m_oversizedMatrices = static_cast<OversizedMatrices>(om);
  }
  {
    int ib = static_cast<int>(m_imageBackdrop);
    config->Read(wxS("imageBackdrop"), &ib);
    if (ib < 0 || ib > static_cast<int>(ImageBackdrop::always))
      ib = static_cast<int>(ImageBackdrop::onDarkBackground);
    m_imageBackdrop = static_cast<ImageBackdrop>(ib);
  }
  if(m_showLength < 0)
    m_showLength = 0;
  if(m_showLength > 3)
    m_showLength = 3;
  if (m_tocDepth < 1)
    m_tocDepth = 1;
  // Fix wrong" maxima=1" parameter in ~/.wxMaxima if upgrading from 0.7.0a
  if (m_maximaUserLocation.IsSameAs(wxS("1")))
    m_maximaUserLocation = Dirstructure::Get()->MaximaDefaultLocation();


  // Clamped after reading it: the file may hold anything.
  long showLabelChoice = static_cast<long>(m_showLabelChoice);
  config->Read(wxS("showLabelChoice"), &showLabelChoice);
  if (showLabelChoice < labels_automatic)
    showLabelChoice = labels_automatic;
  if (showLabelChoice >= labels_invalidSelection)
    showLabelChoice = labels_none;
  m_showLabelChoice = static_cast<showLabels>(showLabelChoice);




  if (m_displayedDigits <= 20)
    m_displayedDigits = 20;
  if (m_digitGroupingMinDigits < DigitGroupingMinDigits_Min)
    m_digitGroupingMinDigits = DigitGroupingMinDigits_Min;

  ReadStyles();
  if (!haveAppearanceSetting) {
    // Migrate a pre-dark-mode config. The appearance the user actually saw is the
    // XOR of whether their own style set is dark (document background darker than
    // its text) and whether the old "invert brightness" toggle was on -- inverting
    // a dark set yields a bright look and vice versa. Preserve that look.
    m_styleStore.SetUseDark(false); // inspect the user's (light-slot) loaded set
    const auto brightness = [](const wxColour &c) {
      return static_cast<int>(c.Red()) + c.Green() + c.Blue();
    };
    const bool styleSetIsDark =
      brightness(GetStyle(TS_DOCUMENT_BACKGROUND)->GetColor()) <
      brightness(GetStyle(TS_TEXT)->GetColor());
    m_appearance = (styleSetIsDark != legacyInvertBackground) ? Appearance::dark
                                                              : Appearance::light;
  }
  // Both the appearance setting and the style sets are loaded now; point the
  // active set at the one the appearance selects and refresh the cached
  // background brush (ReadStyles() set it from whatever set was active before).
  m_styleStore.SetUseDark(UseDarkMode());
  UpdateBackgroundBrush();
}

wxString Configuration::MaximaHelpFormatName() const {
  if (m_maximaHelpInConsole)
    return wxS("text");
  return wxS("frontend");
}

wxString Configuration::MaximaHelpFormatCommand() const {
  return wxS(":lisp-quiet (msetq $output_format_for_help '$") +
    MaximaHelpFormatName() + wxS(")\n");
}

bool Configuration::HideMarkerForThisMessage(const wxString& message) {
  auto it = m_hideMarkerForThisMessage.find(message);
  if (it == m_hideMarkerForThisMessage.end())
    return false;
  else
    return it->second;
}

#ifdef WXM_USE_AI_TOOLS
wxString Configuration::AiApiKeyAnthropic() const {
  return AiProvider::LoadApiKey(AiProvider::BuiltinProviderSecretService(AiProviderKind::Anthropic));
}
void Configuration::AiApiKeyAnthropic(const wxString &key) {
  AiProvider::SaveApiKey(AiProvider::BuiltinProviderSecretService(AiProviderKind::Anthropic), key);
}
wxString Configuration::AiApiKeyOpenAI() const {
  return AiProvider::LoadApiKey(AiProvider::BuiltinProviderSecretService(AiProviderKind::OpenAI));
}
void Configuration::AiApiKeyOpenAI(const wxString &key) {
  AiProvider::SaveApiKey(AiProvider::BuiltinProviderSecretService(AiProviderKind::OpenAI), key);
}
wxString Configuration::AiApiKeyGoogle() const {
  return AiProvider::LoadApiKey(AiProvider::BuiltinProviderSecretService(AiProviderKind::Google));
}
void Configuration::AiApiKeyGoogle(const wxString &key) {
  AiProvider::SaveApiKey(AiProvider::BuiltinProviderSecretService(AiProviderKind::Google), key);
}
wxString Configuration::AiApiKeyQwen() const {
  return AiProvider::LoadApiKey(AiProvider::BuiltinProviderSecretService(AiProviderKind::Qwen));
}
void Configuration::AiApiKeyQwen(const wxString &key) {
  AiProvider::SaveApiKey(AiProvider::BuiltinProviderSecretService(AiProviderKind::Qwen), key);
}
wxString Configuration::AiApiKeyGitHubModels() const {
  return AiProvider::LoadApiKey(
    AiProvider::BuiltinProviderSecretService(AiProviderKind::GitHubModels));
}
void Configuration::AiApiKeyGitHubModels(const wxString &key) {
  AiProvider::SaveApiKey(
    AiProvider::BuiltinProviderSecretService(AiProviderKind::GitHubModels), key);
}
wxString Configuration::AiApiKeyDeepSeek() const {
  return AiProvider::LoadApiKey(
    AiProvider::BuiltinProviderSecretService(AiProviderKind::DeepSeek));
}
void Configuration::AiApiKeyDeepSeek(const wxString &key) {
  AiProvider::SaveApiKey(
    AiProvider::BuiltinProviderSecretService(AiProviderKind::DeepSeek), key);
}
wxString Configuration::AiApiKeyOpenRouter() const {
  return AiProvider::LoadApiKey(
    AiProvider::BuiltinProviderSecretService(AiProviderKind::OpenRouter));
}
void Configuration::AiApiKeyOpenRouter(const wxString &key) {
  AiProvider::SaveApiKey(
    AiProvider::BuiltinProviderSecretService(AiProviderKind::OpenRouter), key);
}
wxString Configuration::AiApiKeyHetzner() const {
  return AiProvider::LoadApiKey(
    AiProvider::BuiltinProviderSecretService(AiProviderKind::Hetzner));
}
void Configuration::AiApiKeyHetzner(const wxString &key) {
  AiProvider::SaveApiKey(
    AiProvider::BuiltinProviderSecretService(AiProviderKind::Hetzner), key);
}
#endif

//TODO: Don't underline the section number of titles
void Configuration::MakeStylesConsistent() { m_styleStore.MakeConsistent(); }

bool Configuration::StyleAffectsCode(TextStyle style) const {
  return m_styleStore.AffectsCode(style);
}

bool Configuration::StyleAffectsMathOut(TextStyle style) const {
  return m_styleStore.AffectsMathOut(style);
}

bool Configuration::StyleAffectsColorOnly(TextStyle style) const {
  return m_styleStore.AffectsColorOnly(style);
}

wxColor Configuration::DefaultBackgroundColor() {
  return m_styleStore[TS_DOCUMENT_BACKGROUND].GetColor();
}

wxColor Configuration::EditorBackgroundColor() {
  return m_styleStore[TS_TEXT_BACKGROUND].GetColor();
}

void Configuration::NotifyOfCellRedraw(const Cell *cell) {
  if(!GetDebugmode())
    return;
  m_renderContext.NotifyOfCellRedraw(cell);
}

void Configuration::ClearAndEnableRedrawTracing() {
  if(!GetDebugmode())
    return;
  m_renderContext.ClearAndEnableRedrawTracing();
}

void Configuration::ReportMultipleRedraws() {
  if(!GetDebugmode())
    return;

  m_renderContext.ReportMultipleRedraws([](size_t counter, const Cell *cell) {
    wxASSERT(counter <= 1);
    wxLogMessage(
                 "Bug: %li redraws in one screen refresh for a cell reading \"%s\"",
                 static_cast<long>(counter), cell->ToString().mb_str());
  });
}

void Configuration::SetPrinting(bool printing) {
  m_renderContext.SetPrinting(printing);
  // Always print against the light style set (white paper), regardless of the
  // on-screen appearance.
  m_styleStore.SetUseDark(printing ? false : UseDarkMode());
  if (printing)
    ClipToDrawRegion(!printing);
}

long Configuration::GetLineWidth() const {
  // The default line width is the width of the viewport minus everything that
  // sits to the left of an input/text cell's text (the cell bracket plus its
  // indentation, GetIndent(), and the label column, GetLabelWidth()) and minus
  // a small right-hand margin so the text doesn't run right up to the border.
  //
  // This mirrors where GroupCell actually places the editor
  // (m_currentPoint.x = GetIndent(); text starts GetInputIndent() further
  // right, which is ~Scale_Px(GetLabelWidth())) and the margin the math
  // line-breaker uses in Cell::BreakLines_List(). The historic formula instead
  // *added* a bracket width and one char here, so text wrapped roughly 2.5
  // bracket-widths + one char past the right window border.
  wxCoord lineWidth =
    GetCanvasSize().x - GetIndent() -
    Scale_Px(GetLabelWidth()) - Scale_Px(5);

  // If that was suspiciously wide we reduce the default line width again.
  if ((lineWidth >= Scale_Px(GetDefaultFontSize().Get()) * LineWidth_em()) &&
      (!PaperLayout()))
    lineWidth = Scale_Px(GetDefaultFontSize().Get()) * LineWidth_em();
  return lineWidth;
}

long Configuration::GetAsciiArtColumns() const {
  // Maxima's own ASCII-art 2D printer (wx-ascii-displa in wxMathML.lisp,
  // reached through set_display('ascii), and the plain 1D printer reached
  // through set_display('none)) wraps a result at $linel columns of
  // whatever font the result is later displayed in. wxMaxima always shows
  // that output (TS_ASCIIMATHS) in a monospace font (see Styles.cpp), so -
  // unlike proportional text - a single character's pixel width here is
  // every character's pixel width, and dividing the available line width by
  // it tells Maxima how many columns actually fit before wxMaxima's own
  // line-breaking would otherwise misalign the ASCII art.
  const Style *style = GetStyle(TS_ASCIIMATHS);
  const wxFont &font = style->GetFont(Scale_Px(style->GetFontSize()));
  wxBitmap measuringBitmap(1, 1);
  wxMemoryDC measuringDC(measuringBitmap);
  measuringDC.SetFont(font);
  wxCoord charWidth, charHeight;
  measuringDC.GetTextExtent(wxS("0"), &charWidth, &charHeight);
  if (charWidth < 1)
    return 79; // Maxima's own factory default, in case the font can't be measured.

  // Keep the result in a sane range: a near-closed window shouldn't make
  // Maxima wrap every fraction bar into unreadable one-character fragments.
  return std::clamp<long>(GetLineWidth() / charWidth, 20, 2000);
}

//! A comparison operator for wxImage
// static bool operator==(const wxImage &a, const wxImage &b) {
//   if (a.GetSize() != b.GetSize())
//     return false;

//   long bytes = (long)a.GetWidth() * b.GetHeight() * 3;
//   if (bytes < 0)
//     return false;

//   return memcmp(a.GetData(), b.GetData(), bytes) == 0;
// }

wxm::PageSettings Configuration::DefaultPageSettings() const {
  wxm::PageSettings settings;
  // Whatever the configuration file says: not cast directly, see
  // PaperFromNumber().
  settings.paper = wxm::PageSettings::PaperFromNumber(m_printPaper);
  settings.orientation =
    wxm::PageSettings::OrientationFromNumber(m_printOrientation);
  settings.marginTop = m_printMargin_Top;
  settings.marginBottom = m_printMargin_Bot;
  settings.marginLeft = m_printMargin_Left;
  settings.marginRight = m_printMargin_Right;
  settings.scale = m_printScale;
  settings.layoutDpi = m_printLayoutDpi;
  return settings.Sanitize();
}

void Configuration::DefaultPageSettings(const wxm::PageSettings &settings) {
  if (m_pageView && !m_documentPageSettings && (settings != DefaultPageSettings()))
    RecalculateForce();
  m_printPaper = settings.paper;
  m_printOrientation = settings.orientation;
  m_printMargin_Top = settings.marginTop;
  m_printMargin_Bot = settings.marginBottom;
  m_printMargin_Left = settings.marginLeft;
  m_printMargin_Right = settings.marginRight;
  m_printScale = settings.scale;
  m_printLayoutDpi = settings.layoutDpi;
}

void Configuration::DocumentPageSettings(const std::optional<wxm::PageSettings> &settings) {
  if (m_pageView && (PageSettingsInUse() != (settings ? *settings : DefaultPageSettings())))
    RecalculateForce();
  m_documentPageSettings = settings;
}

void Configuration::PageView(bool pageView) {
  if (m_pageView == pageView)
    return;
  m_pageView = pageView;
  RecalculateForce();
}

namespace {
/*! The DC Configuration::TextExtent() measures paper text on

  The same one for the page view, printing and the PDF export, whatever DC
  each of them draws on: that is what makes all three break lines in the
  same places. Created on first use and never destroyed, since destroying a
  DC after wxWidgets has shut down at program exit isn't safe.
*/
wxMemoryDC &PaperMeasuringDC() {
  static wxMemoryDC *const dc = [] {
    auto *memoryDC = new wxMemoryDC;
    memoryDC->SelectObject(*new wxBitmap(1, 1));
    return memoryDC;
  }();
  return *dc;
}
} // namespace

wxSize Configuration::TextExtent(wxDC *dc, const wxString &text, wxCoord *descent) const {
  return TextExtent(dc, dc->GetFont(), text, descent);
}

wxSize Configuration::TextExtent(wxDC *dc, const wxFont &font,
                                 const wxString &text, wxCoord *descent) const {
  // Every new cell measures its text, and freshly parsed output is nothing
  // but new cells measuring the same few strings ("+", "x", "2") in the same
  // few fonts: a cache shared by all cells halves the layout time of a large
  // output. See wxm::TextExtentCache for what makes a hit correct.
  const bool paper = PaperLayout();
  std::optional<wxm::PageSettings> page;
  if (paper)
    page = PageSettingsInUse();
  const auto context = paper
    ? wxm::TextExtentCache::Context::ForPaper(GetZoomFactor(), page->scale,
                                             page->layoutDpi)
    : ScreenContext(*dc);
  if (const auto cached = m_textExtentCache.Find(font, text, context)) {
    if (descent)
      *descent = cached->descent;
    return {cached->width, cached->height};
  }
  // Only now does the DC need the font: selecting one into a wxGCDC creates
  // a Cairo font each time, which cost as much as the measurement it saves.
  if (!dc->GetFont().IsSameAs(font))
    dc->SetFont(font);
  wxCoord desc = 0;
  const wxSize extent = paper ? MeasurePaperText(dc, text, *page, &desc)
                              : MeasureScreenText(dc, text, &desc);
  m_textExtentCache.Insert(font, text, context, {extent.x, extent.y, desc});
  if (descent)
    *descent = desc;
  return extent;
}

wxm::TextExtentCache::Context Configuration::ScreenContext(const wxDC &dc) const {
  // A DC's resolution is asked of the display, which is slow (a wxDisplay
  // each time on GTK): it is asked again only for another DC, a new drawing
  // context or a changed configuration.
  if ((&dc != m_screenContextDC) || (dc.GetClassInfo() != m_screenContextClass) ||
      (m_screenContextCfgCnt != CellCfgCnt())) {
    m_screenContextDC = &dc;
    m_screenContextClass = dc.GetClassInfo();
    m_screenContextCfgCnt = CellCfgCnt();
    m_screenPPI = dc.GetPPI();
    m_screenContentScale = dc.GetContentScaleFactor();
  }
  return wxm::TextExtentCache::Context::ForScreen(dc, m_screenPPI,
                                                 m_screenContentScale);
}

wxSize Configuration::MeasureScreenText(wxDC *dc, const wxString &text,
                                        wxCoord *descent) {
  wxCoord width = 0, height = 0;
  dc->GetTextExtent(text, &width, &height, descent);
  return {width, height};
}

wxSize Configuration::MeasurePaperText(wxDC *dc, const wxString &text,
                                       const wxm::PageSettings &page,
                                       wxCoord *descent) const {
  wxCoord width = 0, height = 0, desc = 0;
  // The cell's font is its style's size times the zoom factor; on paper
  // that size is enlarged once more by the print scale. On the measuring
  // DC, whose pixels are 1/ppi inch, a font dpi/ppi times that size is
  // measured in 1/dpi inch, rounded as a printer of that resolution rounds.
  wxMemoryDC &measuringDC = PaperMeasuringDC();
  const double zoom = GetZoomFactor();
  const double scale = page.scale;
  const double dpi = static_cast<double>(page.layoutDpi);
  const double measuringPpi = std::max(1, measuringDC.GetPPI().y);
  const wxFont font = dc->GetFont();
  const double size = font.GetFractionalPointSize() / zoom * scale *
    dpi / measuringPpi;
  if (!m_printMetricsFont.IsOk() || !m_printMetricsFontFor.IsSameAs(font) ||
      (m_printMetricsSize != size)) {
    m_printMetricsFontFor = font;
    m_printMetricsSize = size;
    m_printMetricsFont = font;
    m_printMetricsFont.SetFractionalPointSize(size);
  }
  measuringDC.SetFont(m_printMetricsFont);
  measuringDC.GetTextExtent(text, &width, &height, &desc);
  // The layout has 96 * zoom / scale units per inch of paper: the printer's
  // resolution while printing, 720 in the PDF export, the screen's in the
  // page view.
  const double unitsPerDot = 96.0 * zoom / scale / dpi;
  const auto toLayout = [unitsPerDot](wxCoord v) {
    return static_cast<wxCoord>(std::lround(v * unitsPerDot));
  };
  if (descent)
    *descent = toLayout(desc);
  return {toLayout(width), toLayout(height)};
}

void Configuration::TextExtent(wxDC *dc, const wxString &text, wxCoord *width,
                               wxCoord *height, wxCoord *descent) const {
  const wxSize extent = TextExtent(dc, text, descent);
  if (width)
    *width = extent.x;
  if (height)
    *height = extent.y;
}

void Configuration::DrawText(wxDC *dc, const wxString &text, wxCoord x,
                             wxCoord y) const {
  if (!PaperLayout()) {
    dc->DrawText(text, x, y);
    return;
  }
  for (const auto &run : Bidi::GetRuns(text, false))
    if (run.rightToLeft) {
      dc->DrawText(text, x, y);
      return;
    }
  // Each word starts where the paper measurement of everything in front of
  // it ends. The whitespace between the words isn't drawn at all.
  const auto isSpace = [](wxUniChar ch) {
    return (ch == wxS(' ')) || (ch == wxS('\t')) || (ch == wxUniChar(0x00A0));
  };
  const size_t length = text.Length();
  size_t pos = 0;
  while (pos < length) {
    while ((pos < length) && isSpace(text[pos]))
      ++pos;
    if (pos >= length)
      break;
    size_t end = pos;
    while ((end < length) && !isSpace(text[end]))
      ++end;
    const wxCoord wordX = (pos == 0) ? x : x + TextExtent(dc, text.Left(pos)).GetWidth();
    dc->DrawText(text.Mid(pos, end - pos), wordX, y);
    pos = end;
  }
}

wxSize Configuration::PageSizeInWorksheet() const {
  const wxRealPoint size = PageSettingsInUse().PrintableSizeAt96Dpi();
  return wxSize(static_cast<wxCoord>(std::lround(size.x * GetZoomFactor())),
                static_cast<wxCoord>(std::lround(size.y * GetZoomFactor())));
}

wxCoord Configuration::PageViewLeftEdge() const {
  // Printout sets the indentation to 0 if the brackets are printed and
  // leaves it at its default (3/2 of a bracket's width) if they aren't.
  const wxCoord indentOnPaper = PrintBrackets() ? 0 : 3 * GetCellBracketWidth() / 2;
  return std::max<wxCoord>(0, GetIndent() - indentOnPaper);
}

wxSize Configuration::WorksheetCanvasSize(wxSize clientSize) const {
  if (!m_pageView)
    return clientSize;
  return wxSize(PageViewLeftEdge() + PageSizeInWorksheet().x, clientSize.y);
}

wxSize Configuration::GetLayoutCanvasSize() const {
  const wxSize canvas = GetCanvasSize();
  if (!m_pageView || GetPrinting())
    return canvas;
  return wxSize(canvas.x, PageSizeInWorksheet().y);
}

void Configuration::SetZoomFactor(double newzoom) {
  if(m_zoomFactor == newzoom)
    return;

  RecalculateForce();

  m_styleStore.ClearCaches();
  if (newzoom > GetMaxZoomFactor())
    newzoom = GetMaxZoomFactor();
  if (newzoom < GetMinZoomFactor())
    newzoom = GetMinZoomFactor();

  m_zoomFactor = newzoom;
}

Configuration::~Configuration() {
  // Teardown-order tripwire: the worksheet dereferences its configuration in
  // its destructor (and so do the destructors of the cells it owns), so the
  // worksheet must be destroyed FIRST. Since child windows are destroyed
  // after their owner's members, every owner of a Configuration + Worksheet
  // pair destroys the worksheet deterministically in its own destructor body
  // (wxMaximaFrame, DiffFrame, ConfigDialogue). A worksheet still attached
  // here means an owner got that order wrong.
  //
  // A "temporary" configuration is exempt: the off-screen exporters
  // (BitmapOut/SVGout/EMFout via OutCommon) build one to lay a *copy* of the
  // selected cells out for rendering, and borrow the live worksheet pointer
  // for that layout. Such a config never owns the worksheet and is destroyed
  // (harmlessly) while the worksheet is still alive - e.g. on every Ctrl+X /
  // copy-as-bitmap - so it is not subject to the ownership-order invariant.
  wxASSERT_MSG(m_workSheet == nullptr || m_initOpts == temporary,
               wxS("Bug: a Configuration was destroyed before the Worksheet "
                   "that still uses it"));
  if(m_initOpts != temporary)
    {
      // An exception leaving a destructor calls std::terminate(). Losing
      // the settings is the lesser evil.
      try {
        WriteStyles();
        WriteSettings();
      } catch (...) {
        wxLogMessage(wxS("Could not save the configuration."));
      }
    }
}

wxString Configuration::GetFontName(TextStyle const ts) const {
  wxString retval;
  retval = m_styleStore[ts].GetFontName();
  return retval;
}

wxString Configuration::MaximaLocation() const {
  if (m_autodetectMaxima)
    return MaximaDefaultLocation();
  else
    return m_maximaUserLocation;
}

wxString Configuration::MaximaDefaultLocation() {
  return Dirstructure::Get()->MaximaDefaultLocation();
}

void Configuration::ReadStyles(const wxString &file) {
  RecalculateForce();
  std::unique_ptr<wxConfigBase> fileConfig;
  wxConfigBase *config = nullptr;
  if (file == wxEmptyString)
    config = wxConfig::Get();
  else {
    wxFileInputStream str(file);
    fileConfig = std::make_unique<wxFileConfig>(str);
    config = fileConfig.get();
  }


  // Read legacy defaults for the math font name and size
  long tmpLong;
  if (config->Read(wxS("mathfontsize"), &tmpLong) && tmpLong > 1)
    m_styleStore[TS_MATH].SetFontSize(AFontSize(tmpLong));
  config->Read(wxS("showInputLabels"), &m_showInputLabels);
  wxString tmpString;
  if (config->Read(wxS("Style/Math/fontname"), &tmpString) &&
      tmpString.size() > 1)
    m_styleStore[TS_MATH].SetFontName(std::move(tmpString));

  m_styleStore.Read(config);
  m_renderContext.SetBackgroundBrush(*wxTheBrushList->FindOrCreateBrush(
                                                         m_styleStore[TS_DOCUMENT_BACKGROUND].GetColor(), wxBRUSHSTYLE_SOLID));
  MakeStylesConsistent();
}

//! Saves the settings to a file.
void Configuration::WriteSettings(const wxString &file) {
  wxConfigBase *config = nullptr;
  if (file == wxEmptyString)
    config = wxConfig::Get();
  else
    config = new wxFileConfig(wxS("wxMaxima"), wxEmptyString, file);

  {
    wxXmlNode *topNode =
      new wxXmlNode(nullptr, wxXML_DOCUMENT_NODE, wxEmptyString, wxEmptyString);
    wxXmlNode *entriesNode =
      new wxXmlNode(topNode, wxXML_ELEMENT_NODE, "entries");
    wxEnvVariableHashMap::const_iterator it;
    for (it = m_maximaEnvVars.begin(); it != m_maximaEnvVars.end(); ++it) {
      if (!it->first.IsEmpty()) {
        wxXmlNode *entryNode =
          new wxXmlNode(entriesNode, wxXML_ELEMENT_NODE, "entry");
        wxXmlNode *varNode =
          new wxXmlNode(entryNode, wxXML_ELEMENT_NODE, "var");
        wxXmlNode *valueNode =
          new wxXmlNode(entryNode, wxXML_ELEMENT_NODE, "value");
        new wxXmlNode(varNode, wxXML_TEXT_NODE, wxEmptyString, it->first);
        new wxXmlNode(valueNode, wxXML_TEXT_NODE, wxEmptyString, it->second);
      }
    }
    wxXmlDocument xmlDoc;
    xmlDoc.SetDocumentNode(topNode);
    // Write the string into a memory buffer
    wxMemoryOutputStream ostream;
    xmlDoc.Save(ostream);
    wxMemoryInputStream istream(
                                ostream.GetOutputStreamBuffer()->GetBufferStart(),
                                ostream.GetOutputStreamBuffer()->GetBufferSize());
    wxTextInputStream text(istream);
    wxString maximaEnvConfigString;
    while (!istream.Eof())
      maximaEnvConfigString += text.ReadLine() + wxS("\n");
    config->Write(wxS("maximaEnvironment"), maximaEnvConfigString);
  }
  {
    wxXmlNode *topNode =
      new wxXmlNode(nullptr, wxXML_DOCUMENT_NODE, wxEmptyString, wxEmptyString);
    wxXmlNode *headNode = new wxXmlNode(topNode, wxXML_ELEMENT_NODE,
                                        wxS("markers"), wxEmptyString);
    StringBoolHash::const_iterator it;
    for (it = m_hideMarkerForThisMessage.begin();
         it != m_hideMarkerForThisMessage.end(); ++it) {
      if (it->second) {
        wxXmlNode *hideNode =
          new wxXmlNode(headNode, wxXML_ELEMENT_NODE, "hide");
        new wxXmlNode(hideNode, wxXML_TEXT_NODE, wxEmptyString, it->first);
      }
    }
    wxXmlDocument xmlDoc;
    xmlDoc.SetDocumentNode(topNode);
    // Write the string into a memory buffer
    wxMemoryOutputStream ostream;
    xmlDoc.Save(ostream);
    wxMemoryInputStream istream(
                                ostream.GetOutputStreamBuffer()->GetBufferStart(),
                                ostream.GetOutputStreamBuffer()->GetBufferSize());
    wxTextInputStream text(istream);
    wxString hideMessagesConfigString;
    while (!istream.Eof())
      hideMessagesConfigString += text.ReadLine() + wxS("\n");
    config->Write(wxS("suppressYellowMarkerMessages"),
                  hideMessagesConfigString);
  }
#ifdef __WXMSW__
  config->Write("usewgnuplot", m_useWgnuplot);
#endif

  // Print margins, showAllDigits, lineBreaksInLongNums, keepPercent,
  // labelWidth, saveUntitled, cursorJump, autoSaveMinutes and MaxLayoutTime
  // are all in ScalarConfigSettings() now, so
  // WriteStyles() below writes them.

  WriteStyles(config);
  m_fontRenderability.WriteTo(config);
  if (file != wxEmptyString) {
    config->Flush();
    delete config;
  }
}

wxFontWeight Configuration::IsBold(long st) const {
  if (m_styleStore[st].IsBold())
    return wxFONTWEIGHT_BOLD;
  return wxFONTWEIGHT_NORMAL;
}

wxFontStyle Configuration::IsItalic(long st) const {
  if (m_styleStore[st].IsItalic())
    return wxFONTSTYLE_ITALIC;
  return wxFONTSTYLE_NORMAL;
}

wxString Configuration::GetSymbolFontName() const {
  return m_styleStore[TS_CODE_DEFAULT].GetFontName();
}

wxColour Configuration::GetColor(TextStyle style) {
  wxColour col = m_styleStore[style].GetColor();
  if (m_outdated)
    col = m_styleStore[TS_OUTDATED].GetColor();
  return col;
}

wxCoord Configuration::Scale_Px(double px) const {
  wxCoord retval = lround(px * GetZoomFactor());
  if(retval < 1)
    retval = 1;
  return retval;
}

AFontSize Configuration::Scale_Px(AFontSize size) const {
  auto retval = size.Get() * GetZoomFactor();
  return AFontSize(retval);
}

bool Configuration::InUpdateRegion(wxRect const rect) const {
  if (!ClipToDrawRegion())
    return true;

  wxRect const updateRegion = GetUpdateRegion();

  return updateRegion.Intersects(rect);
}

bool Configuration::ShowHelpInSidebarFromOldKey(bool stored, bool storedOnWindows,
                                                bool defaultValue) {
  if (storedOnWindows && !stored)
    return defaultValue;
  return stored;
}

bool Configuration::OfferInternalHelpBrowser() const {
#ifdef USE_WEBVIEW
#ifdef __WINDOWS__
  return wxWebView::IsBackendAvailable(wxWebViewBackendEdge);
#else
  return true;
#endif
#else
  return false;
#endif
}

bool Configuration::UpdateNeeded() const
{
  long configId = m_configId;
  wxConfig::Get()->Read(wxS("configID"), &configId);

  return m_configId != configId;
}

void Configuration::WriteStyles(wxConfigBase *config) {
  // The mechanical scalar settings come from the same key<->member table
  // ReadConfig() reads them from, so both sides always agree on the keys.
  for (const auto &setting : ScalarConfigSettings())
    std::visit([&](auto member) { config->Write(setting.key, this->*member); },
               setting.member);

  std::uniform_int_distribution<long> urd(std::numeric_limits<long>::min(), std::numeric_limits<long>::max());
  m_configId = urd(m_eng);
  config->Write(wxS("configID"), m_configId);
  config->Write(wxS("showInputLabels"), m_showInputLabels);
  config->Write(wxS("AutoSaveAsTempFile"), m_autoSaveAsTempFile);
  config->Write(wxS("appearance"), static_cast<long>(m_appearance));
  config->Write(wxS("showLabelChoice"), static_cast<int>(m_showLabelChoice));
  config->Write(wxS("helpBrowser"), m_helpBrowserUserLocation);
  // Only a choice the user could make is stored: where the sidebar isn't
  // offered, m_useInternalHelpBrowser is just the default "no", and storing
  // it would keep the sidebar off once a later build can offer it.
  if (OfferInternalHelpBrowser())
    config->Write(wxS("showHelpInSidebar"), m_useInternalHelpBrowser);
  config->Write(wxS("layoutStrategy"), static_cast<int>(m_layoutStrategy));
  config->Write(wxS("oversizedMatrices"), static_cast<int>(m_oversizedMatrices));
  config->Write(wxS("imageBackdrop"), static_cast<int>(m_imageBackdrop));
  config->Write("HTMLequationFormat", static_cast<int>(m_htmlEquationFormat));
  config->Write("autosubscript", m_autoSubscript);
  config->Write("language", m_language);
  config->Write(wxS("ZoomFactor"), m_zoomFactor);
  // Fonts
  m_styleStore.Write(config);
}

const std::vector<Configuration::ScalarSetting> &
Configuration::ScalarConfigSettings() {
  static const std::vector<ScalarSetting> settings = {
    {wxS("abortOnError"), &Configuration::m_abortOnError},
    {wxS("allowNetworkHelp"), &Configuration::m_allowNetworkHelp},
    {wxS("autodetectHelpBrowser"), &Configuration::m_autodetectHelpBrowser},
    {wxS("autodetectMaxima"), &Configuration::m_autodetectMaxima},
    {wxS("arrowKeysSkipOutput"), &Configuration::m_arrowKeysSkipOutput},
    {wxS("autoIndent"), &Configuration::m_autoIndent},
    // Read a second time, raw, further down: a stored 0 means "autosave as a
    // temp file", a state this clamped copy can no longer represent once
    // clamped up to 3.
    {wxS("autoSaveMinutes"), &Configuration::m_autoSaveMinutes},
    {wxS("autoWrapMode"), &Configuration::m_autoWrap},
    {wxS("bitmapScale"), &Configuration::m_bitmapScale},
    {wxS("changeAsterisk"), &Configuration::m_changeAsterisk},
    {wxS("cursorJump"), &Configuration::m_cursorJump},
    // Key renamed (was "DefaultFramerate") when the value changed from int to
    // double: reading an existing integer-typed registry/plist value back as a
    // double asserts in wxRegConfig (Windows) / the macOS backend. A fresh key
    // avoids the type clash; the old key is simply left orphaned.
    {wxS("defaultFramerateFPS"), &Configuration::m_defaultFramerate},
    {wxS("defaultPlotHeight"), &Configuration::m_defaultPlotHeight},
    {wxS("defaultPlotWidth"), &Configuration::m_defaultPlotWidth},
    {wxS("defaultPort"), &Configuration::m_defaultPort},
    {wxS("digitGrouping"), &Configuration::m_digitGrouping},
    {wxS("digitGroupingMinDigits"), &Configuration::m_digitGroupingMinDigits},
    {wxS("displayedDigits"), &Configuration::m_displayedDigits},
    {wxS("documentclass"), &Configuration::m_documentclass},
    {wxS("documentclassoptions"), &Configuration::m_documentclassOptions},
    {wxS("enterEvaluates"), &Configuration::m_enterEvaluates},
    {wxS("exportContainsWXMX"), &Configuration::m_exportContainsWXMX},
    {wxS("htmlExportSelfContained"), &Configuration::m_htmlExportSelfContained},
    {wxS("tabbedWorksheets"), &Configuration::m_tabbedWorksheets},
    {wxS("fixedFontTC"), &Configuration::m_fixedFontTC},
    {wxS("fixReorderedIndices"), &Configuration::m_fixReorderedIndices},
    {wxS("greekSidebar_ShowLatinLookalikes"),
     &Configuration::m_greekSidebar_ShowLatinLookalikes},
    {wxS("greekSidebar_Show_mu"), &Configuration::m_greekSidebar_Show_mu},
    {wxS("hideBrackets"), &Configuration::m_hideBrackets},
    {wxS("overlayScrollbars"), &Configuration::m_overlayScrollbars},
    {wxS("hidemultiplicationsign"), &Configuration::m_hidemultiplicationsign},
    {wxS("incrementalSearch"), &Configuration::m_incrementalSearch},
    {wxS("indentMaths"), &Configuration::m_indentMaths},
    {wxS("insertAns"), &Configuration::m_insertAns},
    {wxS("keepPercent"), &Configuration::m_keepPercent},
    {wxS("labelWidth"), &Configuration::m_labelWidth},
    {wxS("latin2greek"), &Configuration::m_latin2greek},
    {wxS("lineBreaksInLongNums"), &Configuration::m_lineBreaksInLongNums},
    {wxS("matchParens"), &Configuration::m_matchParens},
    {wxS("mathJaxURL"), &Configuration::m_mathJaxURL},
    {wxS("mathJaxURL_UseUser"), &Configuration::m_mathJaxURL_UseUser},
    {wxS("maxGnuplotMegabytesPerPlot"), &Configuration::m_maxGnuplotMegabytes},
    {wxS("maxima"), &Configuration::m_maximaUserLocation},
    {wxS("maximaHelpInConsole"), &Configuration::m_maximaHelpInConsole},
    {wxS("MaxLayoutTime"), &Configuration::m_maxLayoutTime},
    {wxS("notifyIfIdle"), &Configuration::m_notifyIfIdle},
    {wxS("findDialogDockable"), &Configuration::m_findDialogDockable},
    {wxS("mcpServerEnabled"), &Configuration::m_mcpServerEnabled},
    {wxS("mcpServerPort"), &Configuration::m_mcpServerPort},
    {wxS("menuShortcuts"), &Configuration::m_menuShortcuts},
    {wxS("aiChatProvider"), &Configuration::m_aiChatProvider},
    {wxS("aiModelAnthropic"), &Configuration::m_aiModelAnthropic},
    {wxS("aiModelOpenAI"), &Configuration::m_aiModelOpenAI},
    {wxS("aiModelGoogle"), &Configuration::m_aiModelGoogle},
    {wxS("aiModelQwen"), &Configuration::m_aiModelQwen},
    {wxS("aiModelGitHubModels"), &Configuration::m_aiModelGitHubModels},
    {wxS("aiModelDeepSeek"), &Configuration::m_aiModelDeepSeek},
    {wxS("aiModelOpenRouter"), &Configuration::m_aiModelOpenRouter},
    {wxS("aiModelHetzner"), &Configuration::m_aiModelHetzner},
    {wxS("aiCustomProviders"), &Configuration::m_aiCustomProvidersJson},
    {wxS("aiActiveCustomProvider"), &Configuration::m_aiActiveCustomProviderId},
    {wxS("numpadEnterEvaluates"), &Configuration::m_numpadEnterEvaluates},
    {wxS("offerKnownAnswers"), &Configuration::m_offerKnownAnswers},
    {wxS("openHCaret"), &Configuration::m_openHCaret},
    {wxS("parameters"), &Configuration::m_maximaParameters},
    {wxS("Print/Margin/Top"), &Configuration::m_printMargin_Top},
    {wxS("Print/Margin/Bot"), &Configuration::m_printMargin_Bot},
    {wxS("Print/Margin/Left"), &Configuration::m_printMargin_Left},
    {wxS("Print/Margin/Right"), &Configuration::m_printMargin_Right},
    {wxS("Print/Paper"), &Configuration::m_printPaper},
    {wxS("Print/Orientation"), &Configuration::m_printOrientation},
    {wxS("Print/LayoutDpi"), &Configuration::m_printLayoutDpi},
    {wxS("printBrackets"), &Configuration::m_printBrackets},
    {wxS("printScale"), &Configuration::m_printScale},
    {wxS("recentItems"), &Configuration::m_recentItems},
    {wxS("restartOnReEvaluation"), &Configuration::m_restartOnReEvaluation},
    {wxS("saveImgFileName"), &Configuration::m_saveImgFileName},
    {wxS("saveUntitled"), &Configuration::m_saveUntitled},
    {wxS("screenReaderAnnouncesMathML"),
     &Configuration::m_screenReaderAnnouncesMathML},
    {wxS("showAllDigits"), &Configuration::m_showAllDigits},
    {wxS("showLength"), &Configuration::m_showLength},
    {wxS("showMatchingParens"), &Configuration::m_showMatchingParens},
    {wxS("singlePageManual"), &Configuration::m_singlePageManual},
    {wxS("symbolPaneAdditionalChars"),
     &Configuration::m_symbolPaneAdditionalChars},
    {wxS("symbolShortcuts"), &Configuration::m_symbolShortcuts},
    {wxS("TeXExponentsAfterSubscript"),
     &Configuration::m_TeXExponentsAfterSubscript},
    {wxS("texPreamble"), &Configuration::m_texPreamble},
    {wxS("tocDepth"), &Configuration::m_tocDepth},
    {wxS("TOCshowsSectionNumbers"), &Configuration::m_TOCshowsSectionNumbers},
    {wxS("usePartialForDiff"), &Configuration::m_usePartialForDiff},
    {wxS("usepngCairo"), &Configuration::m_usepngCairo},
    // Neither "useSVG", which every configuration since 2019 contains as
    // false (the option was hidden all that time), nor "useSVGPlots", which
    // every configuration written while SVG plots were the default (26.10 to
    // 26.12) contains as true: a configuration writes every setting back, so
    // both only record the default of their time, not a choice.
    {wxS("scalablePlots"), &Configuration::m_useSVG},
    {wxS("wizardTab"), &Configuration::m_wizardTab},
    {wxS("wrapLatexMath"), &Configuration::m_wrapLatexMath},
  };
  return settings;
}

wxString Configuration::ShortcutForSymbol(const wxString &symbol) const {
  for (const auto &entry : SymbolShortcuts())
    if (entry.symbol == symbol)
      return entry.shortcut;
  return {};
}

void Configuration::SetShortcutForSymbol(const wxString &symbol,
                                         const wxString &shortcut) {
  auto shortcuts = SymbolShortcuts();
  std::erase_if(shortcuts, [&](const wxm::SymbolShortcut &entry) {
    return (entry.symbol == symbol) ||
      (!shortcut.IsEmpty() && wxm::SameShortcut(entry.shortcut, shortcut));
  });
  if (!shortcut.IsEmpty())
    shortcuts.push_back({symbol, shortcut});
  SymbolShortcuts(shortcuts);
}

void Configuration::WriteSymbolShortcuts() const {
  if (m_initOpts == temporary)
    return;
  wxConfig::Get()->Write(wxS("symbolShortcuts"), m_symbolShortcuts);
}

const std::vector<std::pair<TextStyle, wxString>> &
Configuration::StyleConfigKeys() {
  // The table now lives in Styles; keep this forwarding wrapper so existing
  // callers (and the round-trip test) need not change.
  return Styles::ConfigKeys();
}

//! Saves the style settings to a file.
void Configuration::WriteStyles(const wxString &file) {
  MakeStylesConsistent();
  wxConfigBase *config = nullptr;
  if (file == wxEmptyString)
    config = wxConfig::Get();
  else
    config = new wxFileConfig(wxS("wxMaxima"), wxEmptyString, file);

  WriteStyles(config);
  if (file != wxEmptyString) {
    config->Flush();
    delete config;
  }
}
const wxString &Configuration::GetStyleName(TextStyle textStyle) {
  return Styles::Name(textStyle);
}

std::size_t Configuration::ShowLength_Bytes() const
{
  std::size_t showLength;
  switch (ShowLength()) {
  case 0:
    showLength = 6000;
    break;
  case 1:
    showLength = 20000;
    break;
  case 2:
    showLength = 100000;
    break;
  case 3:
    showLength = 0;
    break;
  default:
    showLength = 6000;
  }
  return showLength;
}
wxString Configuration::m_configfileLocation_override;
long Configuration::m_languageOverride = wxLANGUAGE_UNKNOWN;
bool Configuration::m_debugMode = false;
bool Configuration::m_use_threads = true;
Configuration::PerformanceStats Configuration::g_stats;
void Configuration::PerformanceStats::Report() const {
  static bool reported = false;
  if (reported)
    return;
  reported = true;

  wxLog::EnableLogging(true);
  
  // Ensure we have a log target that doesn't use GUI dialogs.
  // We don't restore the old target as we are shutting down.
  wxLog::SetActiveTarget(new wxLogStderr);

  wxLogMessage(_("Performance Statistics:"));
  wxLogMessage(_("  Manual anchors from built-in: %ld"), manualAnchorsFromBuiltin.load());
  wxLogMessage(_("  Manual anchors from cache: %ld"), manualAnchorsFromCache.load());
  wxLogMessage(_("  Manual anchors self-compiled: %ld"), manualAnchorsCompiled.load());
  wxLogMessage(_("  Maxima processes spawned: %ld"), maximaProcessesSpawned.load());
  wxLogMessage(_("  Font cache hits: %ld"), fontCacheHits.load());
  wxLogMessage(_("  Font cache misses: %ld"), fontCacheMisses.load());
  wxLogMessage(_("  Recalculation needed - Font invalid: %ld"), recalculationNeeded_FontInvalid.load());
  wxLogMessage(_("  Recalculation needed - Size invalid: %ld"), recalculationNeeded_SizeInvalid.load());
  wxLogMessage(_("  Recalculation needed - Font mismatch: %ld"), recalculationNeeded_FontMismatch.load());
  wxLogMessage(_("  Recalculation needed - Config changed: %ld"), recalculationNeeded_ConfigChanged.load());
  wxLogMessage(_("  Recalculation needed - Cells appended: %ld"), recalculationNeeded_CellsAppended.load());
  wxLogMessage(_("  Recalculation needed - Editor dirty: %ld"), recalculationNeeded_EditorDirty.load());
  wxLogMessage(_("  Cells converted to linear: %ld"), cellsConvertedToLinear.load());
  wxLogMessage(_("  Cells converted to 2D: %ld"), cellsConvertedTo2D.load());
  wxLogMessage(_("  Cells drawn at the wrong font size: %ld"), cellsDrawnAtWrongFontSize.load());
  wxLogMessage(_("  Worksheet repaints: %ld"), worksheetRepaints.load());
  wxLogMessage(_("  Full-window worksheet repaints: %ld"), worksheetFullRepaints.load());

  wxLog::FlushActive();
}

wxString Configuration::m_maxima_LANG;
