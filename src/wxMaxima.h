// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2013 Doug Ilijev <doug.ilijev@gmail.com>
//            (C) 2014-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file declares the class wxMaxima that contains most of the program's logic.

  The worksheet is defined in the class MathCtrl instead and
  everything surrounding it in wxMaximaFrame.
*/


#ifndef WXMAXIMA_H
#define WXMAXIMA_H

#include "graphical_io/PdfExport.h"
#include "BuildConfig.h"
#include <vector>
#include "wxMaximaFrame.h"
#include "WXMXformat.h"
#include "Configuration.h"
#include "MathParser.h"
#include "MaximaIPC.h"
#include "MaximaCommandMenus.h"
#include "MaximaResponseReader.h"
#include "MaximaProcessManager.h"
#include "MaximaEvaluator.h"
#include "MaximaFileIO.h"
#include "MaximaOutputAppender.h"
#include "MaximaInterruptChannel.h"
#include "Dirstructure.h"
#include "FileOpenKind.h"
#include "BatchQueue.h"
#include <functional>
#include <wx/socket.h>
#include <wx/config.h>
#include <wx/process.h>
#include <wx/regex.h>
#include <wx/dnd.h>
#include <wx/txtstrm.h>
#include <wx/sckstrm.h>
#include <wx/buffer.h>
#include <wx/power.h>
#ifdef USE_QA
#include <wx/debugrpt.h>
#endif
#include <memory>
#include "Screenshot.h"
#include "ScreenshotRecorder.h"
#ifdef __WXMSW__
#include <windows.h>
#endif
#include <unordered_map>

//! How many milliseconds should we wait between polling for stdout+cpu power?
#define MAXIMAPOLLMSECS 2000

class Maxima; // The Maxima process interface

namespace wxm { struct WizardSpec; }

/* The top-level window and the main application logic

 */

class wxMaxima : public wxMaximaFrame
{
public:
  wxMaxima(wxWindow *parent, int id, const wxString &title,
           const wxString &filename = wxEmptyString,
           const wxString &initialWorksheetContents = wxEmptyString,
           const wxPoint pos = wxDefaultPosition, const wxSize size = wxDefaultSize,
           bool startMaxima = true);

  ~wxMaxima() override;
  wxString EscapeFilenameForShell(wxString name);
  //! Exit if we encounter an error
  static void ExitOnError(){m_exitOnError = true;}
  //! Do we exit if we encounter an error?
  static bool GetExitOnError(){return m_exitOnError;}
  /*! Is THIS worksheet still set to exit on a Maxima error?

    m_exitOnError records the process-wide --exit-on-error command line switch
    and must never be cleared, or one window clearing it would disable
    exit-on-error for every other window of a --single_process run (the
    multithreadtest CI hang: the first worksheet to finish its evaluation queue
    reset the shared flag, so a later error in a second worksheet dropped it
    into an interactive session that never exits). Whether exit-on-error is
    still armed once a worksheet has drained its own queue is therefore tracked
    per worksheet, here. */
  bool ExitOnErrorArmed() const override { return m_exitOnError && m_session->m_exitOnErrorArmed; }

#ifdef __WXMSW__
  /*! Re-point the .wxmx/.wxm/.mac file association at the running wxMaxima.

    After an update the association often still references the previous install
    path (the ProgID's shell\open\command is stale), so Windows "forgets" which
    program opens .wxmx files. Called once at startup; writes per-user
    (HKCU\Software\Classes, no admin) and only when actually stale, and never
    hijacks an extension the user deliberately gave to another program.
  */
  static void RepairFileAssociations();
#endif
  /*! Allow maxima to click buttons in wxMaxima

    Disabled by default for security reasons
  */
  static void EnableIPC(){ MaximaIPC::EnableIPC(); }
  //! Do we allow maxima to click buttons in wxMaxima?
  static bool GetEnableIPC(){ return MaximaIPC::GetEnableIPC(); }
  //! Additional maxima arguments from the command line
  static void ExtraMaximaArgs(const wxString &args){m_extraMaximaArgs = args;}
  //! Which additional maxima arguments did we get from the command line?
  static wxString ExtraMaximaArgs(){return m_extraMaximaArgs;}

#ifdef wxHAS_POWER_EVENTS
  void OnPowerEvent(wxPowerEvent &event);
#endif
  //! The OS switched between light and dark: let a worksheet that follows it
  //! follow (GH #2826).
  void OnSysColourChanged(wxSysColourChangedEvent &event);

  //! Read what Maxima wrote to stderr and show its CPU load, while it works
  void OnMaximaStdoutPoll();
  //! Maxima was started a few seconds ago: warn if it hasn't connected yet
  void OnMaximaConnectWatchdog();
  /*! The autosave interval or the keyboard-inactivity time has passed

    Autosaves once both have.
  */
  void OnAutoSaveTimer();


  void ShowTip(bool force);
  //! Do we want to evaluate the document on startup?
  void EvalOnStartup(bool eval)
    {
      m_session->m_evalOnStartup = eval;
    }

  //! Do we want to exit the program after evaluation?
  void ExitAfterEval(bool exitaftereval) override;
  /*! This window evaluates one of the files of a --batch run (wxm::BatchQueue)

    Until its job ends -- the window closes, or an error turns it into one
    that waits for the user -- the next file of the run waits.
  */
  void HoldBatchSlot() { m_holdsBatchSlot = true; }
  /*! Is this an interactive session (as opposed to a batch run that will exit)?

    Returns false while we are batch-processing a file and will exit afterwards,
    true once we are (or have become) interactive. Use this to gate interactive-
    only work -- help-anchor compilation, autocomplete symbol loading, the recent-
    documents list -- so it is skipped in batch runs. AbortOnError() keeps
    m_exitAfterEval accurate: a Maxima error only turns a batch session
    interactive when we are not going to --exit-on-error.
  */
  bool IsInteractive() const { return m_session->IsInteractive(); }

  /*! Does this window run without anybody watching it (--batch or --export)?

    Such a window is shown without being activated, and nothing gives its
    worksheet the keyboard focus, so a batch run started in the background
    doesn't take the keyboard away from whatever the user is typing into.
    Only if the run stops for the user (a Maxima error without
    --exit-on-error) is the window brought to the front.
  */
  bool RunsUnattended() const { return m_session->m_exitAfterEval || !m_exportFiles.empty(); }

  /*! Gives the worksheet the keyboard focus, unless RunsUnattended()

    On MSW, focusing a child of an inactive top-level window activates that
    window, which is exactly what an unattended run must not do.
  */
  void FocusWorksheet() override;

  //! Launches the help browser on the uri passed as an argument.
  void LaunchHelpBrowser(const wxString& uri);


  //! Does this document need saving?
  bool DocumentSaved()
    { return m_session->m_fileSaved; }

  //! Load an image from a file into the worksheet.
  void LoadImage(const wxString &file)
    { GetWorksheet()->OpenHCaret(file, GC_TYPE_IMAGE); }

  //! A version number that can be compared using "<" and ">"
  class VersionNumber
  {
  public:
    explicit VersionNumber(const wxString &version);
    long Major() const {return m_major;}
    long Minor() const {return m_minor;}
    long Patchlevel() const {return m_patchlevel;}
    auto operator<=>(const VersionNumber&) const = default;
  private:
    long m_major = -1;
    long m_minor = -1;
    long m_patchlevel = -1;
  };

  //! Use this maxima command (from a command line option) instead of the configured path
  static void Set_Maxima_Commandline_Filename(const wxString &filename)
    {maxima_command_line_filename = filename;}
  //! The maxima command, if we use the --maxima=<str> command. If empty we use the configured path, not a command line option --maxima=<str>.
  static const wxString Get_Maxima_Commandline_Filename() {return maxima_command_line_filename;}

  /*! Dedicated exit codes for a --batch/--exit-on-error run that aborted
    (GH #2276): every reason used to share the same generic 1, which left an
    end user with no way to tell *why* a batch run failed without re-reading
    its log. Picked from the 90-99 range the issue itself suggested, clear of
    both the shell's own reserved 126-165 range and Maxima's own process exit
    codes (which this process's exit code is otherwise independent of, since
    wxMaxima -- not Maxima -- is what a caller's shell actually waits on).
    A successful run, batch or interactive, always exits 0 -- these values
    are only ever assigned on a failure path.
  */
  enum ExitCode : int {
    //! A cell reported a Maxima error and --exit-on-error is active.
    EXIT_MAXIMA_ERROR = 90,
    //! Maxima asked an interactive question with no scripted answer available
    //! ("Halts on questions", as --batch's own --help text documents).
    EXIT_UNANSWERED_QUESTION = 91,
    //! The file named on the command line could not be opened.
    EXIT_FILE_OPEN_FAILED = 92,
    //! Saving the worksheet (on exit, or a --batch run's own final save)
    //! failed.
    EXIT_FILE_SAVE_FAILED = 93,
    //! An embedded image's data could not be loaded at all (GH #2178).
    EXIT_IMAGE_LOAD_FAILED = 94,
    //! An embedded image failed to decode/render (GH #2178, --debug only).
    EXIT_IMAGE_DECODE_FAILED = 95,
    //! --screenshot could not show or save what it was asked for
    EXIT_SCREENSHOT_FAILED = 96,
    //! An --export file could not be written, or its format is unknown
    EXIT_EXPORT_FAILED = 97,
  };

  static int GetExitCode(){return m_exitCode;}

  /*! Make this session's window save a screenshot and exit (--screenshot)

    Once the document has been evaluated and Maxima is idle, the target is
    shown, saved as a PNG to file, and the window closes without asking
    whether to save the worksheet. See Screenshot.h.
  */
  static void RequestScreenshot(const wxString &file,
                                const wxm::ScreenshotScene &scene)
    {
      m_screenshotFile = file;
      m_screenshotScene = scene;
    }

  /*! Make this session's window export its worksheet and exit (--export)

    Once the document has been loaded -- and, with --batch or --eval,
    evaluated -- it is exported to each of files, the format following the
    extension (wxm::ExportFormatFromFileName()), and the window closes. A
    --batch run still saves the worksheet as it always does; otherwise the
    window closes without saving. A failed export sets EXIT_EXPORT_FAILED.
  */
  static void RequestExports(const std::vector<wxString> &files)
    {
      m_exportFiles = files;
    }

  /*! Exports the whole worksheet to file, the format following its extension

    Used by --export. Returns false, and logs why, if the extension names no
    format this build can export to or writing failed; telling the user is
    the caller's business. (File > Export dispatches on its own, since it
    shows a message naming the format that failed.)
  */
  bool ExportWorksheet(const wxString &file);

private:
  //! The files --export writes; empty if none were asked for
  static std::vector<wxString> m_exportFiles;
  //! True once this window has written its --export files
  bool m_exportsDone = false;
  //! Does this window evaluate one of the files of a --batch run? See HoldBatchSlot().
  bool m_holdsBatchSlot = false;
  /*! This window is done with its file of the --batch run, if it has one

    Lets the run's next file start (MyApp::BatchJobEnded()); does nothing the
    second time.
  */
  void EndBatchJob(bool startNext);
  //! Writes every --export file; false if any of them failed
  bool RunCommandLineExports();
  //! Where --screenshot saves its picture; empty if none was asked for
  static wxString m_screenshotFile;
  //! What the scene's [Screenshot] group asked for
  static wxm::ScreenshotScene m_screenshotScene;
  //! True once this window has started making its screenshot
  bool m_screenshotStarted = false;
  //! Gives what the screenshot shows a moment to be drawn
  std::unique_ptr<wxTimer> m_screenshotTimer;
  //! Shows what the scene asked for, then waits for it to be drawn
  void StartScreenshot();
  //! Saves the screenshot and closes the window
  void TakeScreenshot(wxWindow *window, wxDialog *dialog);
  //! What the screenshot of window shows right now; see Screenshot.h
  wxImage CaptureScreenshot(wxWindow *window);
  //! True if Maxima and the evaluation queue have nothing left to do
  bool ScreenshotSceneIdle();
  /*! Records the scene's [Animation] steps, then saves an animated PNG

    The default image of the file -- what a program without APNG support
    shows, the PDF manual for one -- is the last frame. See Apng.h.
  */
  void RecordAnimation(wxWindow *window);
  //! Saves the recorded frames (cropped for show=cells) and closes the window
  void SaveAnimation(std::vector<wxm::ApngFrame> frames);
  //! Carries out the animation's steps, while it is recorded
  std::unique_ptr<wxm::ScreenshotRecorder> m_screenshotRecorder;
  //! If we use the command line option --maxima=<str>, this variable is not-empty and contains its name
  static wxString maxima_command_line_filename;
  //! The object that allows maxima to send us GUI events for testing purposes
  //! True if we want to exit if we encounter an error (process-wide command
  //! line switch; never cleared once set -- see ExitOnErrorArmed()).
  static bool m_exitOnError;
  //! Extra arguments wxMaxima's command line told us to pass to maxima
  static wxString m_extraMaximaArgs;

  //! This string allows us to detect when the string we search for has changed.
  wxString m_oldFindString;
  //! This string allows us to detect when the string we search for has changed.
  int m_oldFindFlags = 0;
  //! Was the last incremental search one for a regular expression?
  bool m_oldFindRegex = false;

  /*! A human-readable presentation of eventual unmatched-parenthesis type errors

    If text doesn't contain any error this function returns wxEmptyString
  */
  wxString GetUnmatchedParenthesisState(wxString text, std::size_t &index) override;

protected:
  //! Invoke our standard wizard that generates maxima commands
  void CommandWiz(const wxString &title,
                  const wxString &description, const wxString &description_tooltip,
                  const wxString &commandRule,
                  const wxString& label1, const wxString& defaultval1, const wxString& tooltip1 = {},
                  const wxString& label2 = {}, const wxString& defaultval2 = {}, const wxString& tooltip2 = {},
                  const wxString& label3 = {}, const wxString& defaultval3 = {}, const wxString& tooltip3 = {},
                  const wxString& label4 = {}, const wxString& defaultval4 = {}, const wxString& tooltip4 = {},
                  const wxString& label5 = {}, const wxString& defaultval5 = {}, const wxString& tooltip5 = {},
                  const wxString& label6 = {}, const wxString& defaultval6 = {}, const wxString& tooltip6 = {},
                  const wxString& label7 = {}, const wxString& defaultval7 = {}, const wxString& tooltip7 = {},
                  const wxString& label8 = {}, const wxString& defaultval8 = {}, const wxString& tooltip8 = {},
                  const wxString& label9 = {}, const wxString& defaultval9 = {}, const wxString& tooltip9 = {},
                  const wxString& label10 = {}, const wxString& defaultval10 = {}, const wxString& tooltip10 = {}
    );
  /*! Invoke our standard wizard as \p spec describes it

    \param selection what the fields that take the selection start with
  */
  void CommandWiz(const wxm::WizardSpec &spec, const wxString &selection);
  //! Finds the name of an opening tag
  static wxRegEx m_xmlOpeningTagName;
  //! Looks if this opening tag is actually complete.
  static wxRegEx m_xmlOpeningTag;
  //! Called when this window is focussed or defocussed.
  void OnFocus(wxFocusEvent &event);
  //! Called when this window is activated or deactivated
  void OnActivate(wxActivateEvent &event);

  //! Forwards the keyboard focus to a text control that might need it
  void PassKeyboardFocus();
  //! Called when this window is minimized.
  void OnMinimize(wxIconizeEvent &event);
  //! Is called on start and whenever the configuration changes
  void ConfigChanged() override;
  /*! Applies settings that were just read from the config storage, in full

    ReadConfig() only refreshes the Configuration's members. What else a
    change of the user's settings involves -- the fonts the cells use, the
    paper the page view and printing use, the toolbar, the menu shortcuts,
    what Maxima is told (ConfigChanged()) -- happens here. It runs both in
    the window whose configuration dialog changed the settings and in every
    other window, once it notices the change (ReloadSettingsIfChanged()),
    so that a setting is a preference of the user, the same in every open
    worksheet, rather than one of the window it was made in.

    \param pageSettingsBefore The paper in use before the settings were read
  */
  void ApplyReadSettings(const wxm::PageSettings &pageSettingsBefore);
  /*! Reads and applies the user's settings if another window has changed them

    Every window has its own Configuration; one that writes the settings
    marks them changed in the config storage (Configuration::UpdateNeeded()).
    Called on idle. Until 2026-12 this only read them, so a font, toolbar,
    shortcut or plot setting changed in one window reached the others only
    in part, or after a restart.
  */
  void ReloadSettingsIfChanged();
  //! Called when the "Scroll to last error" button is pressed.
  void OnJumpToError(wxCommandEvent &event);
  //! Sends a new char to the symbols sidebar
  void OnSymbolAdd(wxCommandEvent &event);
  //! Called when the "Scroll to currently evaluated" button is pressed.
  void OnFollow(wxCommandEvent &event);
  void OnWizardAbort(wxCommandEvent &event);
  void OnWizardOK(wxCommandEvent &event);
  void OnWizardInsert(wxCommandEvent &event);
  void OnWizardHelpButton(wxCommandEvent &event);

  //! Show the help for Maxima
  void ShowMaximaHelp(wxString = {});

  //! Show the help for Maxima (without handling of anchors).
  void ShowMaximaHelpWithoutAnchor();

  /*! Show the help for wxMaxima

    \param anchor The anchor in wxMaxima's manual to scroll to, if any (see
    WxMaximaManualAnchors). If the manual in the user's language is too old
    to have it, the English manual is shown instead.
  */
  void ShowWxMaximaHelp(const wxString &anchor = wxEmptyString);

  //! Try to determine if help is needed for maxima or wxMaxima and show this help
  void ShowHelp(const wxString &keyword);

  void CheckForUpdates(bool reportUpToDate = false);

  void OnRecentDocument(wxCommandEvent &event);
  void OnRecentPackage (wxCommandEvent &event);
  void OnUnsavedDocument(wxCommandEvent &event);

  void OnChar(wxKeyEvent &event);
  void OnKeyDown(wxKeyEvent &event);

  /*! The idle task that refreshes the gui (worksheet, menus, title line,...)

    In GUIs normally all events (mouse events, key presses,...) are
    put into a queue and then are executed one by one. This makes
    sure that they will be processed in order - but makes a gui a
    more or less single-processor-task.

    This function now is called once every time the event queue is
    empty (which means: wxMaxima has caught up with all events
    from the GUI). An event.RequestMore() inside that function tells
    the OS to call OnIdle immediately again when OnIdl finishes while
    the event queue is still empty.

    Moving things to the OnIdle() function makes them nearly feel like
    they were in a low-priority background thread without the
    disadvantage that background threads cannot access the GUI.

    Moving the screen update to this function, as well, makes sure that
    if we get events faster than we can update the screen that doesn't
    cause lag, but causes screen updates for old events to be dropped
    if we already have new ones.
    This normally makes programs feel way more responsive.

    The worksheet is additionally refreshed by a timer task in case
    that th computer is too busy to ever reach the idle task at all.
  */
  void OnIdle(wxIdleEvent &event);

  void MenuCommand(const wxString &cmd);           //!< Inserts command cmd into the worksheet

  /*! Export the current worksheet to an HTML file (driven by wxworksheettohtml).

    \param filename The (absolute) target file.
    \param flavor   The equation flavor: "mathml", "mathjax", "svg" or "bitmap".
    \param embedWxmx Whether to embed a downloadable .wxmx copy of the session.
  */
  void ExportWorksheetToHtml(const wxString &filename, const wxString &flavor,
                             bool embedWxmx) override;

  /*! Export the current worksheet to a LaTeX file (driven by wxworksheettotex).

    \param filename The (absolute) target file.
    \param documentclass Overrides the LaTeX document class (empty = keep the
                         configured one).
    \param documentclassOptions Overrides the document-class options (empty =
                         keep the configured ones).
  */
  void ExportWorksheetToTex(const wxString &filename,
                            const wxString &documentclass,
                            const wxString &documentclassOptions,
                            bool embedWorksheet) override;
  /*! Export the worksheet to a tagged PDF file, for wxworksheettopdf()

    \param filename The (absolute) target file.
    \param options  Title, language and paper, see PdfExport::Options
  */
  void ExportWorksheetToPdf(const wxString &filename,
                            const PdfExport::Options &options) override;
  /*! Write the output the cell being evaluated has so far into a file,
      for wxoutputtofile()

    \param filename The (absolute) target file; its extension decides the
                    format (see WorksheetExport::OutputFileFormatFor()).
    \param scale    The scale of a bitmap or SVG, 0 for the default.
    \param labels   Whether the output's labels are written, too.
    \param width    If > 0, the width in pixels of a bitmap or SVG, in place
                    of scale.
  */
  void ExportCellOutputToFile(const wxString &filename, double scale,
                              bool labels = true, int width = 0) override;
  //! SessionWindow: updates the menus and the toolbar
  void UpdateMenusAndToolBar() override {UpdateToolBar(); UpdateMenus();}
  //! SessionWindow: shows the manual's topics in the help sidebar or a browser
  void ShowManualTopics(const std::vector<wxString> &topics) override;
#ifdef __WXMSW__
  //! Register wxMaxima's own path as the .wxmx diff tool for TortoiseSVN/Git.
  void RegisterWxmxDiffTool();
#endif
  void ReplaceSuggestion(wxCommandEvent &event);   //!< Processes clicks on suggestions
  //! Make the menu item, toolbars and panes visible that should be visible right now.
  void UpdateMenus();        //!< Enables and disables the Right menu buttons
  /*! Gives the document page settings of its own, or (std::nullopt) makes
      it use the default ones: marks the document as changed and lays the
      page view out anew. See Configuration::DocumentPageSettings(). */
  void SetDocumentPageSettings(const std::optional<wxm::PageSettings> &settings);
  void UpdateToolBar();      //!< Enables and disables the Right toolbar buttons
  void UpdateSlider();       //!< Updates the slider to show the right frame
  /*! Toggle the visibility of a pane
    \param event The event that triggered calling this function.
  */
  void ShowPane(wxCommandEvent &event);            //<! Makes a sidebar visible

  //! Is triggered when the textstyle drop-down box's value is changed.
  void ChangeCellStyle(wxCommandEvent &event);
  //! A character formatting button of the toolbar (bold, ...) was pressed
  void OnTextFormat(wxCommandEvent &event);

  //! Is triggered when the "Find" button in the search dialog is pressed
  void OnFind(wxFindDialogEvent &event);

  //! Is triggered when the "Replace" button in the search dialog is pressed
  void OnReplace(wxFindDialogEvent &event);

  //! Is triggered when the "Replace All" button in the search dialog is pressed
  void OnReplaceAll(wxFindDialogEvent &event);

  /*! Add a parameter to a draw command

    \param cmd The parameter to  add to the draw command
    \param dimensionsOfNewDrawCommand The number of dimensions the new draw command needs to
    have if we need to create one..
  */
  void AddDrawParameter(wxString cmd, int dimensionsOfNewDrawCommand = 2);

  // The console output appenders (ConsoleAppend / DoConsoleAppend /
  // DoRawConsoleAppend) and their AppendOpt options now live in
  // MaximaOutputAppender (m_outputAppender).

  /*! Spawn the "configure" menu.

    \todo Inform maxima about the new default plot window size.
  */
  //! Trigger reading all variables from Maxima that are shown in the Variables sidebar
  //! Menu/toolbar "Interrupt": interrupts the Maxima of CurrentSession()
  void OnInterruptCurrentSession(wxCommandEvent &event);
  //! Menu "Evaluate": evaluates in CurrentSession()
  void OnEvaluateCurrentSession(wxCommandEvent &event);
  void VarReadEvent(wxCommandEvent &event);
  //! Trigger adding all variables to the variables sidebar
  void VarAddAllEvent(wxCommandEvent &event);

  void SliderEvent(wxScrollEvent &event);

  //! Issued on double click on the network status
  void NetworkDClick(wxMouseEvent &ev);
  //! Issued on double click on the Maxima status icon
  void MaximaDClick(wxMouseEvent &ev);
  //! Issued on double click on the status message in the status bar
  void StatusMsgDClick(wxMouseEvent &ev);

#ifdef WXM_USE_AI_TOOLS
  //! Issued on a single click on the AI status icon: brings the AI Chat
  //! sidebar to the foreground and focuses its input box.
  void AiStatusClick(wxMouseEvent &ev);
  //! Issued on double click on the AI status icon: toggles the AI
  //! connection monitor sidebar, mirroring NetworkDClick()'s XML inspector.
  void AiStatusDClick(wxMouseEvent &ev);
  //! Issued on right click on the AI status icon: shows a small context
  //! menu (open the AI chat, open Options, clear the conversation).
  void AiStatusRightClick(wxMouseEvent &ev);
#endif

  //! Issued on double click on a history item
  void HistoryDClick(wxCommandEvent &event);

  //! Issued on double click on a table of contents item
  void TableOfContentsSelection(wxListEvent &event);

  void OnInspectorEvent(wxCommandEvent &ev);

  void DumpProcessOutput();


  void TryUpdateInspector();

  bool UpdateDrawPane();

  wxString GetDefaultEntry();

  void OnClose(wxCloseEvent &event);               //!< close wxMaxima window
public:
  /*! Opens a new, empty worksheet in a tab of its own and brings it to the front

    \param startMaxima false: the tab's Maxima waits until something in it
    is evaluated (WorksheetSession::m_startMaximaOnFirstEvaluation).
  */
  WorksheetSession &NewTab(bool startMaxima = true);
  /*! Opens a file in a tab

    In the tab in front if that is an untouched, empty worksheet, as opening
    a file always did; else in a new tab.
    \return false if the file couldn't be opened.
  */
  bool OpenInTab(const wxString &file, bool startMaxima = true);
  /*! Opens a file the user asked for: File > Open, the recent files, a drop

    Into a tab (OpenInTab()) if Configuration::TabbedWorksheets() is set or
    the worksheet in front is untouched and empty, else into a new window.
    \return false if the file couldn't be opened here; a new window reports
    its own errors.
  */
  bool OpenDocument(const wxString &file);
  /*! Opens several files, a tab each, the last one in front

    Only that last one gets its Maxima right away (GH #2883).
  */
  void OpenFilesInTabs(const std::vector<wxString> &files);
  //! Closes a tab, asking whether to save it first. Closing the last one closes the window.
  bool CloseTab(WorksheetSession &session) override;
  /*! Moves a tab, with its running Maxima, into a window of its own (GH #2883)

    For View > Move Tab to New Window and for a tab dragged out of the
    window. Nothing happens to a window's only tab.
    \param position Where the new window goes; wxDefaultPosition lets the
    window manager choose.
  */
  void MoveTabToNewWindow(WorksheetSession &session,
                          const wxPoint &position = wxDefaultPosition);
protected:
  //! Another tab came to the front: show its title, menus and table of contents
  void FrontSessionChanged() override;
private:
  /*! Sets up the session acting now: its helpers, timers and events

    For the first tab from the constructor, for each further one from NewTab().
  */
  void InitSession();
  //! Undoes the event bindings InitSession() made for a session
  void UnbindSession(WorksheetSession &session);
  /*! Ties a session to this window: IPC, autocompletion's demo files, drops

    The rest of what a session does reaches its window through
    WorksheetSession::Window(), and its sockets and processes report to
    WorksheetSession::Events(), so this and UnbindSession() are all there is
    to moving a session between windows.
  */
  void AttachSession(WorksheetSession &session);
  /*! Takes over a session moved here from another window

    \param replaceBlank Close the empty first tab a window made by
    MoveTabToNewWindow() starts with.
  */
  void AdoptMovedSession(SessionTab released, bool replaceBlank = true);
  /*! Moves a session from another window of this process into this one

    For a tab dragged here. A source window left without a worksheet
    closes.
  */
  void TakeTabFrom(wxMaxima &source, WorksheetSession &session);
  /*! Starts a real drag and drop of a tab that left the window (GH #2883)

    wxAuiNotebook can't drag a tab out of its window, and on Wayland no
    window can tell whether it was dropped onto another one. Drag and drop
    can: the window it is dropped on takes it (TabDropped()). A tab dropped
    where nothing takes it gets a window of its own.
  */
  void DragTabOut(WorksheetSession &session, wxWindow *tabCtrl);
public:
  /*! A tab was dropped on this window: \p payload is a wxm::TabDragPayload()

    Takes it over if it is a tab of another window of this process.
    \return true if it is a tab of this process, even one already here.
  */
  bool TabDropped(const wxString &payload);
private:
  //! Set by TabDropped() for DragTabOut(): a window took care of the drop
  static bool m_tabDropHandled;
  //! Stops the acting session's Maxima and gnuplot
  void StopSessionProcesses();
  //! Is the tab in front an untouched, empty worksheet a file can be opened in?
  bool CurrentTabIsUnused();
protected:
  wxString GetCommand(bool params = true) override;         //!< returns the command to start maxima
  //! The Maxima program GetCommand() runs, without asking the user anything if it is missing
  wxString MaximaExecutable() const;
  //! What GetCommand() puts after the Maxima program: parameters and extra arguments
  wxString MaximaCommandArguments(bool params = true) const;
  //! Opens Help > Troubleshooting (GH #2559)
  void ShowTroubleshootingDialog();
  //    (uses guessConfiguration)

  void ReadMaximaIPC(const wxString &data){m_session->m_ipc->ReadInputData(data);}

  /*! How much CPU time has been used by the system until now? Used by GetMaximaCPUPercentage.

    \return The CPU time elapsed in the same unit as GetMaximaCpuTime(); -1 means: Unable to determine this value.
  */
  long long GetTotalCpuTime();

  /*! How much CPU time has maxima used till now? Used by GetMaximaCPUPercentage.

    \return The CPU time maxima has used in the same unit as GetTotalCpuTime(); -1 means: Unable to determine this value.

  */
  long long GetMaximaCpuTime();

  /*! How much CPU horsepower is maxima using currently?

    \return The percentage of the CPU horsepower maxima is using or -1, if this value is unknown.
  */
  double GetMaximaCPUPercentage();
  //! SessionWindow: starts measuring Maxima's CPU use anew
  void ResetMaximaCPUMeasurement() override {GetMaximaCPUPercentage();}

  //! Does this file contain anything worth saving?
  bool SaveNecessary();


  /*! Update the title

    Updates the "saved" status, as well, but does only do anything if saved has
    changed or force is true.
    \param saved The new "saved" status
    \param force Force update if the "saved" status hasn't changed.
  */
  void ResetTitle(bool saved, bool force = false);

  //! Loads a wxmx description
  std::unique_ptr<GroupCell> CreateTreeFromXMLNode(wxXmlNode *xmlcells, const wxString &wxmxfilename = {});

  //! Try to save the file before closing it - or return false
  bool SaveOnClose();

  /*! Tries or offers to save the document

    If auto-save is on the document is automatically saved.

    \return
    * wxID_NO: No saving is necessary, currently
    */
  int SaveDocumentP();

  //! Set the current working directory file I/O from maxima is relative to.
  void SetCWD(wxString file);

  //! Get the current working directory file I/O from maxima is relative to.
  wxString GetCWD()
    {
      return m_session->m_CWD;
    }

  /*! True = schedule an update of the table of contents

    used by UpdateTableOfContents() and the idle task.
  */
  bool m_scheduleUpdateToc = false;
  void QuestionAnswered(){if(GetWorksheet()) GetWorksheet()->QuestionAnswered();}
    //! Is called when we get a new list of demo files
  //! Is called when we get a new list of demo files
  void OnNewDemoFiles(wxCommandEvent &event);
  //! Is called when something requests an update of the table of contents
  void OnUpdateTOCEvent(wxCommandEvent &event);

  //! Whether OnIdle() has run once, for the start-up time stamps (StartupTimes.h)
  bool m_startupIdleSeen = false;
  wxString m_lastPath;
  std::unique_ptr<wxPrintData> m_printData;
  static int m_exitCode;
  FindReplacePane::FindReplaceData m_findData;
private:

#if wxUSE_DRAG_AND_DROP

  friend class MyDropTarget;

#endif
  friend class MaximaIPC;
  //! The extracted menu-command handlers reach wxMaxima's services (MenuCommand,
  //! the wizards, m_configuration) through this friendship.
  friend class MaximaCommandMenus;
  //! The extracted Maxima-response (Read*) handlers reach wxMaxima's services
  //! (the worksheet, the sidebars, the status bar, the configuration) through
  //! this friendship.
  friend class MaximaResponseReader;
  //! The extracted Maxima process/socket lifecycle reaches wxMaxima's services
  //! (the status bar, worksheet, configuration, process/socket members)
  //! through this friendship.
  friend class MaximaProcessManager;
  //! The extracted evaluation-queue driver reaches wxMaxima's services (the
  //! worksheet, the socket, the status bar, the configuration) through this
  //! friendship.
  friend class MaximaEvaluator;
  //! The extracted worksheet file loaders/savers reach wxMaxima's services (the
  //! worksheet, the status bar, the title, the Maxima process) through this
  //! friendship.
  friend class MaximaFileIO;
  //! The extracted console output appenders reach wxMaxima's services (the
  //! worksheet, the parser, the status bar, the evaluator) through this
  //! friendship.
  friend class MaximaOutputAppender;


  //! Starts a single-shot of m_autoSaveTimer.
  void StartAutoSaveTimer();
  //! The menu-command handlers peeled off this god class; bound directly to the
  //! relevant menu/button events. Holds a reference back to this frame
  //! (initialised in the constructor, where *this is unambiguously complete).
  MaximaCommandMenus m_menuCommands;
  //! The worksheet file loaders/savers peeled off this god class. Holds a
  //! reference back to this frame (initialised in the constructor, where *this
  //! is unambiguously complete).
  MaximaFileIO m_fileIO;
  // The response reader, process manager, evaluator, output appender, parser
  // and IPC handler belong to the worksheet's session (WorksheetSession's
  // "Helpers"); each worksheet needs its own.
};

//! Apply the chosen light/dark appearance to the native application chrome
//! (menus, toolbars, sidebars, dialogs) via wxApp::SetAppearance(). This
//! call itself is never deferred -- only whether it logs its result
//! immediately is (see logImmediately below); the appearance change has to
//! happen synchronously, before the first top-level window is created.
//!
//! No-op before wxWidgets 3.3. On Windows the native chrome only picks up the
//! appearance when this is called during startup, before the first top-level
//! window is created -- so it must run early in MyApp::OnInit() and not only
//! from wxMaxima::ConfigChanged() at runtime.
//!
//! Returns a plain description of the result, suitable for wxLogMessage(),
//! or an empty string if there's nothing to report. If logImmediately is
//! true (the default), also logs it via wxLogMessage() before returning --
//! pass false when called before any custom log target has been installed
//! yet (as MyApp::OnInit() must, since it runs before m_logWindow exists),
//! since wxLogMessage() with no custom target falls back to wx's own
//! wxLogGui, which pops up a modal dialog for every message. The caller is
//! then responsible for logging the returned message itself, once a real
//! log target exists.
wxString ApplyAppearanceToApp(Configuration::Appearance appearance,
                              bool logImmediately = true);

#if wxUSE_DRAG_AND_DROP

// cppcheck-suppress noConstructor
class MyApp : public wxApp
{
public:
  bool OnInit() override;
  int OnRun() override;
  int OnExit() override;
  // Both guards are needed, and in this order: the definition in main.cpp
  // carries exactly the same pair, and GenerateDebugReport() -- the QA-only
  // method this one calls -- is already declared under both further down.
  // Declaring an override that no translation unit defines does not merely
  // waste a line: it is emitted into MyApp's vtable, so the link fails with
  // "undefined reference to MyApp::OnFatalException()" pointing at
  // _ZTV5MyApp rather than at any call site. That is what a
  // -DWXM_DISABLE_QA=YES build hit.
  // The macro is USE_QA, not WXM_USE_QA: WXM_USE_QA is the *CMake option*,
  // and src/BuildConfig.h.cin turns it into #cmakedefine USE_QA. Guarding on
  // the option name instead compiles to "never", which removes the
  // declaration from the default build too, where main.cpp still defines the
  // member.
#ifdef USE_QA
#if wxUSE_ON_FATAL_EXCEPTION && wxUSE_DEBUGREPORT
  void	OnFatalException () override;
#endif
#endif
  /*! Handle a failed wxASSERT.

    In interactive use this defers to wxWidgets' default behaviour (a modal
    "assertion failed" dialog). In non-interactive mode (--batch /
    --exit-on-error, i.e. the test suite) that dialog would pop up on a
    headless CI runner with nobody to dismiss it, wedging the process until
    the CI job's wall-clock limit. Instead we print the assertion's location
    and message to stderr - so the CI log shows exactly which assert fired -
    and abort, turning the hang into a fast, diagnosable test failure.
  */
  void OnAssertFailure(const wxChar *file, int line, const wxChar *func,
                       const wxChar *cond, const wxChar *msg) override;
  /*! Create a new window

    The mac platform insists in making all windows of an application
    share the same process. On the other platforms we create a separate
    process for every wxMaxima session instead which means that each
    process uses the NewWindow() function only once.

    \param file The file name
    \param evalOnStartup Do we want to execute the file automatically, but halt on error?
    \param exitAfterEval Do we want to close the window after the file has been evaluated?
    \param wxmData A .wxm file containing the initial worksheet contents
    \param wxmLen  The length of wxmData
    \return The new window
  */
  static wxMaxima *NewWindow(const wxString &file = {}, bool evalOnStartup = false, bool exitAfterEval = false, unsigned char *wxmData = nullptr, std::size_t wxmLen = 0);
  /*! Creates a window with a tab for each of these files, the last in front

    Only the last file's Maxima starts right away; see
    wxMaxima::OpenFilesInTabs().
  */
  static void NewWindowWithTabs(const std::vector<wxString> &files);

  /*! Opens a window for each file of the --batch run that may start now

    A batch run's files are evaluated a few at a time (wxm::BatchQueue): when
    a window is done with its file, it calls BatchJobEnded(), which starts
    the next one. Does nothing outside of a batch run.
  */
  static void StartQueuedBatchFiles();
  /*! A window of the --batch run is done with its file

    \param startNext Start the next file right away. Not from a window's
    destructor: the next file's window has to exist before the last running
    one is deleted, or the program ends with files still waiting.
  */
  static void BatchJobEnded(bool startNext);

  void OnFileMenu(wxCommandEvent &ev);

  /*! The files wxMaxima can open, out of the ones it was asked to open

    Every file from the command line, the desktop or the Finder gets a window
    and a Maxima process of its own, so the ones that would only produce an
    error are dropped first (see FileOpenKind.h); the user is told about all
    of them in a single message. Opening wxmaxima.exe and its DLLs used to
    start a window and a Maxima for each of them.
  */
  static std::vector<wxString> OpenableFiles(const std::vector<wxString> &files);

#ifdef __WXMSW__
  /*! Clear the attached console's QuickEdit mode for an unattended batch run.

    A click into a QuickEdit console (the Windows default) puts it into
    selection mode, and every write to that console then blocks the writer -
    at zero CPU, before the main window even exists - until the selection is
    dismissed. Users watching a batch run click into its console all the
    time, so \--batch runs appeared to hang for seconds to minutes on
    startup. Launches without an attached console are unaffected (the
    console handle cannot be opened, and this method does nothing).

    The previous mode is restored in OnExit().
  */
  void DisableConsoleQuickEdit();
  //! Undo DisableConsoleQuickEdit(), if it changed anything.
  void RestoreConsoleMode();
#endif // __WXMSW__

#ifdef __WXMAC__
  void MacNewFile() override;
  void MacOpenFile(const wxString &file) override;
#endif // __WXMAC__

public:
  static wxLogWindow *m_logWindow; // The wxWidgets log window, we use.

  /*! Shows or hides the log window

    In a --batch or --export run (m_unattended) the window is shown without
    being activated, so that it doesn't take the keyboard focus.
  */
  static void ShowLogWindow(bool show);

  //! Is this a --batch or --export run? Known before any window is created.
  static bool m_unattended;

  /*! The --logtostderr log chain (static, like m_logWindow beneath it).

    Static also so ~wxMaxima can reset it without an instance member access
    through MyApp*: UBSan's vptr check would turn such an access into a
    reference to MyApp's typeinfo, which the wxmTestApp-based test builds
    (that exclude main.cpp, where MyApp's vtable lives) cannot resolve.
  */
  static std::unique_ptr<wxLogChain> m_logChain;
  static std::vector<wxProcess *> m_wxMaximaProcesses;
#ifdef USE_QA
#if wxUSE_ON_FATAL_EXCEPTION && wxUSE_DEBUGREPORT
  void GenerateDebugReport(wxDebugReport::Context ctx);
#endif
#endif
  std::unique_ptr<wxLocale> m_locale;
  std::unique_ptr<wxTranslations> m_translations;
#ifdef __WXMSW__
  //! The console input mode DisableConsoleQuickEdit() found, for RestoreConsoleMode().
  unsigned long m_consoleModeToRestore = 0;
  //! True if DisableConsoleQuickEdit() actually changed the console mode.
  bool m_consoleModeChanged = false;
#endif
  //! The name of the config file. Empty = Use the default one.
  wxString m_configFileName;
  Dirstructure m_dirstruct;
  static bool m_allWindowsInOneProcess;
  std::unique_ptr<Configuration> m_configuration;

private:
  /*! The files of a --batch run and which of them run now

    nullptr outside of a batch run. Defined in wxMaxima.cpp, like
    m_logWindow, as the unit tests link that without main.cpp.
  */
  static std::unique_ptr<wxm::BatchQueue> m_batchQueue;
};

/*! What a worksheet takes when something is dropped on it

  Files (inserted, opened, attached, ...: OnDropFiles()), and a worksheet tab
  dragged here from another window of this process (GH #2883), which
  wxMaxima::TabDropped() moves into this window. Also set on the notebook,
  whose tab bar has no target of its own.
*/
class MyDropTarget : public wxDropTarget
{
public:
  explicit MyDropTarget(wxMaxima *wxmax);

  //! Hands the drop to OnDropFiles() or wxMaxima::TabDropped()
  wxDragResult OnData(wxCoord x, wxCoord y, wxDragResult def) override;

  bool OnDropFiles(wxCoord x, wxCoord y, const wxArrayString &files);

  //! Forgets which button the previous drag used
  wxDragResult OnEnter(wxCoord x, wxCoord y, wxDragResult def) override;

  //! Notes whether the right mouse button drags the files
  wxDragResult OnDragOver(wxCoord x, wxCoord y, wxDragResult def) override;

private:
  /*! Does \p action with \p files, inserting at \p point (window coordinates)

    \return false if a file couldn't be handled.
  */
  static bool HandleDroppedFiles(wxMaxima *wxmax, const wxArrayString &files,
                                 wxPoint point,
                                 const std::function<wxm::FileDropAction(const wxString &)> &action);

  /*! Asks what to do with files dropped by a right-button drag, then does it

    Runs after the drop has finished: a menu shown while the drag source
    still waits for the drop to be answered would hold up both programs.
  */
  static void AskWhatToDoWithDroppedFiles(wxMaxima *wxmax,
                                          const wxArrayString &files,
                                          wxPoint point);

  wxMaxima *m_wxmax = nullptr;
  //! The files of a drop; owned by the wxDataObjectComposite set as our data
  wxFileDataObject *m_files = nullptr;
  //! A dropped tab's wxm::TabDragPayload(); owned like m_files
  wxCustomDataObject *m_tab = nullptr;

  /*! Was the right mouse button held while the files were dragged here?

    wxDropTarget doesn't say which button drags, so OnDragOver() asks the
    mouse. When the files are dropped the button is already released.
  */
  bool m_rightButtonDrag = false;
};

#endif


// cppcheck-suppress noConstructor

#endif // WXMAXIMA_H
