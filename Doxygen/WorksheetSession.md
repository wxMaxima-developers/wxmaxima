# One session per worksheet {#WorksheetSession}

Today one window is one of everything: `wxMaxima` (a `wxMaximaFrame`) owns
exactly one `Worksheet`, one Maxima process with its own `wxSocketServer`, the
evaluation queue, the file name and its saved/changed state, autosave, the
known answers and the variables. GH #2883 pulls the per-worksheet part out into
a class of its own, `WorksheetSession`, so that a window could later hold more
than one worksheet (tabs) and a session can be tested without a frame.

The plan, one behaviour-preserving pull request per step:

1. **Inventory** (this file): every member of `wxMaxima` and `wxMaximaFrame`,
   classified as *per process*, *per window* or *per worksheet*.
2. **Introduce `WorksheetSession`**, owned by the frame through a
   `std::unique_ptr`, at first empty.
3. **Move the per-worksheet state into it**, one cluster per pull request (the
   clusters are the tables below), so that `MaximaProcessManager`,
   `MaximaEvaluator`, `MaximaResponseReader`, `MaximaOutputAppender` and
   `MaximaFileIO` talk to the session instead of the frame.
4. **Give the session a narrow interface back to its window** (title, status
   bar, busy state, notifications, questions, menu items) instead of friend
   access, so a test can drive a session against a fake window and
   `TroubleshootingRunner` can share its Maxima startup.
5. **Sidebars and menus ask for the current worksheet** instead of keeping the
   pointer they were constructed with.
6. **Decide what `Configuration` belongs to** (most likely: one per window,
   shared by its sessions).

Keep this file up to date as members move: it is the map the later steps work
from.

## How the members were classified

- **Per process**: the same for every window of a `--single_process` run.
  These are either constants (the prompt markers, the regular expressions) or
  command-line options, and are `static` today, which is correct and stays so.
  Whether they belong in `wxMaxima` at all (rather than in `MyApp` or a
  command-line settings object) is a separate question, not part of GH #2883.
- **Per window**: the frame, its menus, toolbar, status bar, AUI manager and
  sidebars. A sidebar *shows* the current worksheet, but is not part of it.
- **Per worksheet**: everything that would have to exist once per tab: the
  Maxima process and its connection, the evaluation queue, what Maxima has told
  us about itself, the file and its autosave.

Reference counts in brackets are `grep -rw` hits in `src/` (December 2026);
they say roughly how much a move touches.

## Per process (stays `static`)

| Member | What it is |
|---|---|
| `m_exitOnError` | `--exit-on-error`; never cleared (see `ExitOnErrorArmed()`) |
| `m_extraMaximaArgs` | `--lisp`, `--extra-args`, `--use-version` (`-l`, `-X`, `-u`) |
| `maxima_command_line_filename` | `--maxima` |
| `m_exportFiles` | `--export` |
| `m_screenshotFile`, `m_screenshotScene` | `--screenshot` |
| `m_exitCode` | the process's exit code (15) |
| `m_firstPrompt`, `m_promptPrefix`, `m_promptSuffix`, `m_mathPrefix1`, `m_mathPrefix2` | markers in Maxima's output, constants |
| `m_gnuplotErrorRegex`, `m_xmlOpeningTag`, `m_xmlOpeningTagName`, `m_funRegEx`, `m_varRegEx`, `m_sbclCompilationRegEx` | regular expressions, constants |

Note: `--export` and `--screenshot` are process-wide but acted on per window
(`m_exportsDone`, `m_screenshotStarted`). With one window per process that is
the same thing; it only matters if a batch run ever opens several worksheets
in one process.

## Per window

| Members | What they are |
|---|---|
| `m_manager` (85) | the AUI manager |
| `m_MenuBar` (62) and every `wxMenu *` (`m_FileMenu`, `m_EditMenu`, `m_CellMenu`, `m_MaximaMenu`, `m_EquationsMenu`, `m_CalculusMenu`, `m_SimplifyMenu`, `m_PlotMenu`, `m_NumericMenu`, `m_listMenu`, `m_matrix_menu`, `m_HelpMenu`, `m_viewMenu`, `m_gentranMenu`, `m_debugTypeMenu`, the `*_Sub` menus, `m_recentDocumentsMenu`, `m_recentPackagesMenu`, `m_unsavedDocumentsMenu`, `m_autoSubscriptMenu`, `m_equationTypeMenuMenu`, `m_roundedMatrixParensMenu`, `m_demo_sub`), `m_demoFilesIDs` | the menus |
| `m_defaultMenuShortcuts`, `m_menuShortcuts`, `m_extraAccelerators` | menu shortcuts |
| `m_statusBar` (56), `m_StatusSaving`, `m_StatusMaximaBusy`, `m_StatusMaximaBusy_next`, `m_newStatusText`, `m_leftStatusText`, `m_forceStatusbarUpdate`, `m_statusTextHistory`, `m_bytesFromMaxima_last`, `m_bytesReadDisplayTimer` | the status bar and what it currently displays |
| `m_EvaluationQueueLength`, `m_commandsLeftInCurrentCell`, `m_updateEvaluationQueueLengthDisplay` | what the status bar shows of the queue: a copy of the current session's numbers, refreshed from it |
| `m_trayIcon` | the tray icon |
| `m_variablesPane` (41), `m_tableOfContents` (22), `m_history` (72), `m_xmlInspector` (18), `m_performanceSidebar`, `m_attachmentsSidebar`, `m_symbolsSidebar`, `m_drawPane`, `m_helpPane`, `m_wizard`, `m_aiChatSidebar`, `m_aiConnectionMonitor`, `m_sidebarNames`, `m_sidebarCaption`, `m_placeFloatingWizard`, `m_drawDimensions_last`, `m_scheduleUpdateToc` | sidebars; since step 5 those acting on a worksheet ask for the current one each time |
| `m_findData`, `m_findPaneData`, `m_oldFindString`, `m_oldFindFlags`, `m_oldFindRegex` | the find dialog/pane and its incremental search |
| `m_mcpServer` | the MCP server; with tabs it has to pick a worksheet (decision for later) |
| `m_configuration` (1268) | since step 6 a reference to the session's own configuration, see below |
| `m_recentDocuments`, `m_recentPackages` | really per user (stored in the config), held per window |
| `m_printData`, `m_lastPath` | print setup, the directory file dialogs start in |
| `m_startupIdleSeen` | start-up time stamps |
| `m_screenshotStarted`, `m_screenshotTimer`, `m_screenshotRecorder`, `m_exportsDone` | `--screenshot`/`--export` run per window (see above) |
| `m_menuCommands` (532) | the menu handlers |
| `m_worksheet` (149) | the worksheet the frame creates; the sidebars use `CurrentWorksheet()` instead (step 5) |

## Per worksheet

### Maxima process and connection (`MaximaProcessManager`)

**Moved into `WorksheetSession`** (step 3, first cluster; the timers, the
event ids and `m_processManager` itself followed in step 4). `MaximaProcessManager`, `MaximaEvaluator`,
`MaximaResponseReader` and `MaximaCommandMenus` reach these members as
`m_session.<member>`, the frame as `m_session-><member>`.

| Member | What it is |
|---|---|
| `m_client` (27), `m_server` (39), `m_interruptChannel` | the sockets |
| `m_maximaProcess` (28), `m_maximaStdout`, `m_maximaStderr`, `m_maximaStdin`, `m_maximaProcessId`, `m_serverSocketId` | the process and its pipes |
| `m_pid` (48), `m_maximaPid` (19), `m_port` (19) | process ids, port |
| `m_maximaAuthenticated`, `m_discardAllData`, `m_maximaAuthString` | authentication |
| `m_unsuccessfulConnectionAttempts`, `m_closing`, `m_first`, `m_firstPromptBuffer`, `m_hasEvaluatedCells` | connection state and restarts |
| `m_maximaStdoutPollTimer`, `m_maximaConnectWatchdogTimer`, `m_maximaConnectWatchdogWarningShown` | timers (in the session since step 4, see below) |
| `m_inLDB` | sbcl's low-level debugger |
| `m_maximaTempDir`, `m_maximaHtmlDir`, `m_CWD` | directories Maxima uses |
| `m_maximaJiffies_old`, `m_cpuTotalJiffies_old`, `m_bytesFromMaxima` | CPU and traffic statistics of this Maxima |
| `m_processManager` (29) | the helper object itself (step 4, see "Helpers" below) |

### Evaluation (`MaximaEvaluator`)

**Moved into `WorksheetSession`** (step 3, second cluster; `m_fastResponseTimer`
and `m_evaluator` itself followed in step 4). `MaximaOutputAppender` now gets the session as well.

| Member | What it is |
|---|---|
| `m_configCommands` (30) | commands still to send |
| `m_evalOnStartup`, `m_exitAfterEval`, `m_exitOnErrorArmed` | batch behaviour of this worksheet |
| `m_ready`, `m_maximaBusy`, `m_maximaError`, `m_lastPrompt`, `m_commandIndex` | where the queue stands |
| `m_outputCellsFromCurrentCommand`, `m_maxOutputCellsPerCommand`, `m_dispReadOut` | output of the current command |
| `m_varNamesToQuery`, `m_readMaximaVariables`, `m_updateAutocompletion` | variables to ask Maxima for |
| `m_fastResponseTimer` | delays redraws while Maxima evaluates |
| `m_evaluator` (40) | the helper object itself (step 4) |

### What Maxima told us (`MaximaResponseReader`, `MaximaOutputAppender`)

**Moved into `WorksheetSession`** (step 3, third cluster; `m_parser`, `m_ipc`
and the helper objects followed in step 4).

| Member | What it is |
|---|---|
| `m_maximaVariable_display2d`, `m_maximaVariable_altdisplay2d`, `m_maximaVariable_engineeringFormat`, `m_fourierLoaded` | Maxima's variables |
| `m_gnuplotcommand` (38), `m_gnuplotcommand_commandline`, `m_gnuplotProbedCommand` | which gnuplot this Maxima uses |
| `m_parser` | turns Maxima's XML into cells for this worksheet |
| `m_ipc` | Maxima driving the GUI in tests |
| `m_responseReader` (23), `m_outputAppender` (38) | the helper objects themselves (step 4) |

### Gnuplot helpers

**Moved into `WorksheetSession`** together with the cluster above; their
event ids followed in step 4.

| Member | What it is |
|---|---|
| `m_gnuplotProcess`, `m_gnuplotTerminalQueryProcess`, `m_gnuplotPopoutCheckProcess`, `m_gnuplotPopoutCheckFile`, `m_gnuplotProcessId`, `m_gnuplotQueryTerminalsId`, `m_gnuplotPopoutCheckId` | plots popped out of this worksheet, and the terminal probe of its gnuplot |

### File and autosave (`MaximaFileIO`)

**Moved into `WorksheetSession`** (step 3, last cluster; `m_autoSaveTimer`
followed in step 4), except `m_fileIO` itself, which stays with the window (see "Helpers" below).
With this, step 3 is done: what was left per worksheet on the frame were the
event ids and the helper objects, both moved in step 4.

| Member | What it is |
|---|---|
| `m_fileSaved` (18), `m_fileToOpen`, `m_openInitialFileError` | the file and its state |
| `m_tempfileName`, `m_autoSaveTimer` | autosave |
| `m_fileIO` (23) | the helper object itself |

## Removed while making this list

Declared and never used: `m_blankStatementRegEx` (not even defined),
`m_dataFromMaximaIs`, `m_uncompletedChars`, `m_demoSubs`, `m_isActive`.

## Things to settle along the way

- **Settled in step 4: the timers.** They were `wxTimer`s owned by the frame,
  told apart by ids that are only unique per frame. Now the session holds them
  without an owner, so each sends `wxEVT_TIMER` to itself, and wxMaxima's
  constructor binds a handler to each timer object (`OnMaximaStdoutPoll()`,
  `OnMaximaConnectWatchdog()`, `OnAutoSaveTimer()`). The worksheet's
  keyboard-inactivity timer is bound the same way. The handlers still reach
  the session through `m_session`; once a window holds several sessions, the
  lambda binding a session's timers is the place that names the session.
- **Settled in step 4: the event ids.** The end-of-process events of Maxima
  and the gnuplot helpers, and the server socket's connection event, were
  sent to the frame under ids held by the frame or by `EventIDs`, one set
  per window. The session now reserves its own (`m_maximaProcessId`,
  `m_serverSocketId`, ...), and the frame binds its handlers to those. The
  processes keep the frame as their parent instead of being bound to
  directly, on purpose: `wxProcess::Detach()` only cuts the link to the
  parent, so a detached process that outlives the window would otherwise
  still call a handler of the destroyed frame.
- **Settled in step 4: the helpers.** `m_parser`, `m_ipc`,
  `m_responseReader`, `m_processManager`, `m_evaluator` and `m_outputAppender`
  run one worksheet's Maxima, so each worksheet needs its own; the session
  holds them now (`std::unique_ptr`s, made by `CreateHelpers()` at the start of
  wxMaxima's constructor, since they need the window, and destroyed by
  `DestroyHelpers()` at the end of its destructor, where they went before).
  They still hold a reference to the window, which is fine: a session is shown
  in one window. `m_menuCommands` and `m_fileIO` stay with the window: the
  menus act on whichever worksheet is current, and opening a file will be
  what makes a new one.
- **Settled in step 4: commands look up the current session.** Interrupt
  (menu, toolbar, tray icon) and Evaluate used to be bound to this session's
  process manager and evaluator. They now go through
  `wxMaxima::OnInterruptCurrentSession()`/`OnEvaluateCurrentSession()`, which
  ask `wxMaximaFrame::CurrentSession()` when the command arrives, and the
  Interrupt menu entry is enabled by that session's Maxima. Today
  `CurrentSession()` is `Session()`; with tabs it becomes the one in front.
  `m_menuCommands` and `m_fileIO` no longer hold a session either: their
  `Session()` asks `CurrentSession()` on every use. Still open: the toolbar's
  busy state follows the session that reports its status, not the one in
  front; and a file being opened has to stay with the session it was opened
  for even if the user switches worksheets while it loads.
- **Step 4, the worksheet.** The session holds a pointer to the worksheet it
  runs (`GetWorksheet()`, set by the frame right after creating the worksheet
  and cleared before destroying it). The helpers -- process manager,
  evaluator, response reader, output appender -- use it instead of asking the
  window, which was about 240 of their uses of the window. The window still
  creates, lays out and destroys the worksheet. Next in step 4: what the
  helpers still take from the window (the status bar, the busy state, the
  configuration, the variables sidebar, the prompt texts), behind a narrow
  interface.
- **Step 4, `SessionWindow`** (`src/SessionWindow.h`): the interface a
  session reaches its window through, implemented by `wxMaximaFrame` and
  handed to the session with `SetWindow()`. It starts with what the session
  reports: Maxima's state, the evaluation queue's length, network activity,
  Maxima's CPU use and status-bar messages. The helpers call
  `m_session.Window()` for those instead of the frame's members.
- **Step 4, settings and sidebars.** The session holds a pointer to the
  configuration it uses (`GetConfiguration()`, the window's one for now;
  who owns it is step 6). The watched variables of the Variables sidebar and
  what the XML inspector shows go through `SessionWindow`, so that with tabs
  the window decides which session's variables and traffic it shows (step 5).
- **Step 4, prompts and history.** The prompt and maths markers and the
  regular expressions that read Maxima's output are the same for every
  session and moved from `wxMaxima` into `WorksheetSession` as static
  members. The History sidebar is reached through `SessionWindow`.
- **Step 4, menus, help and exports.** What Maxima's state changes in the
  menus and the toolbar (Interrupt, View > Display equations, the menu items
  mirroring Maxima variables, the Help menu's checks, recently loaded
  packages), showing the manual topics Maxima's `?` asks for, and the exports
  `wxworksheettohtml()` and friends ask for all go through `SessionWindow`;
  `wxMaxima` implements the parts that need its own state.
- **Step 4, the rest.** Batch mode (`ExitAfterEval()`, `ExitOnErrorArmed()`),
  closing, `ConfigChanged()`, `FocusWorksheet()`, the Maxima command line and
  the parenthesis check go through `SessionWindow`, and `AsWindow()` gives
  the wxWidgets window that receives the session's events, runs its
  `CallAfter()`s and parents its dialogs. `IsInteractive()` and
  `QuestionAnswered()` only need the session itself. With that, the process
  manager, evaluator, response reader and output appender no longer hold a
  reference to `wxMaxima` at all: they see the window only as a
  `SessionWindow`. Left for later: `MaximaIPC` still takes the `wxMaxima`
  it clicks buttons in.
- **Step 5, sidebars follow the worksheet in front.** The sidebars that act
  on a worksheet -- the table of contents, attachments, the Greek, symbols
  and Unicode sidebars and their buttons -- and the MCP server and AI chat
  (through `McpTools`) no longer keep the `Worksheet *` they were built
  with. They hold a `wxm::CurrentTarget` (`src/CurrentTarget.h`), built
  from `wxMaximaFrame::CurrentWorksheet()`, which asks the window again on
  every use and may answer nullptr. Keep it that way: copying the answer
  into a member brings back the stale pointer this replaced. Sidebars that
  show a list (table of contents, attachments) still have to be told to
  refresh when the worksheet in front changes; that comes with the tabs.
  The Variables, History and XML inspector sidebars are reached the other
  way round, from the session through `SessionWindow` (step 4).
- **Step 6, who owns the settings: each session its own.** The
  `Configuration` moved from the frame into `WorksheetSession`
  (`GetConfiguration()`); the frame's `m_configuration` is now a reference
  to the session's, so its code reads as before. Sharing one configuration
  between the worksheets of a window, which this plan first expected, does
  not work without emptying `Configuration` first: much of it belongs to
  one worksheet -- the canvas and cell registry its cells draw with, the
  render context, the zoom and page view, the files saved with the
  document, what is known about its Maxima -- and every cell holds a
  pointer to the configuration it is laid out with.
  The page settings show how the split works out. The **default** page
  settings are the user's: stored in the config storage, read by every
  configuration, and kept in step between them by the same mechanism that
  keeps two windows' settings in step (`Configuration::UpdateNeeded()`,
  which `wxMaxima::OnIdle()` checks). The **document's** page settings
  (`DocumentPageSettings()`) are saved in its .wxmx and live only in its
  own session's configuration, so one tab's paper never changes another's.
  `test_WorksheetSessionConfig` checks both halves.
  Open for the tabs: `OnIdle()`'s `UpdateNeeded()` check, and what the
  configuration dialog applies, have to reach every session of the window,
  not just the current one; and the sidebars that take the window's
  configuration (`&GetConfiguration()`) should take the current session's,
  as they took its worksheet in step 5.
- **Moving a tab to another window** (`wxMaxima::MoveTabToNewWindow()`:
  View > Move Tab to New Window, or a tab dropped outside the window). The
  session keeps its running Maxima, so nothing it owns may report to a
  particular window: its server socket and processes send to the
  session's own `WorksheetSession::Events()` (a wxProcess can't be given a
  new parent), and its timer handlers ask `Window()` for the frame each
  time. What is tied to a window is set up by `wxMaxima::AttachSession()`
  and undone by `UnbindSession()`: the IPC target, autocompletion's demo
  files event and the drop target. `wxMaximaFrame::ReleaseSession()` takes
  the tab out without destroying its worksheet and hands back the old
  proxy too, which must live until `AdoptSession()` in the new window has
  given the session its own; the new window is made with an empty first
  tab, which `wxMaxima::AdoptMovedSession()` then closes.
- **Dragging a tab between windows** is a real drag and drop
  (`wxMaxima::DragTabOut()`), started once the tab leaves its window:
  wxAuiNotebook can't move a tab out of its window, and on Wayland no
  window knows where it or another window is on screen. The tab travels
  as `wxm::TabDragPayload()` (process id and the session's address); the
  window it lands on (`MyDropTarget`, also set on the notebook) looks the
  address up among the tabs of `wxMaximaFrame::m_frames` and never
  dereferences it otherwise, then moves the session with
  `wxMaxima::TakeTabFrom()`, closing a source window it left empty. A drop
  nowhere gives the tab a window of its own; wxGTK reports that as
  wxDragCancel like an Escape, so Escape is told apart by the key still
  being down. While more than one window exists every window shows its
  tab bar, even for one worksheet (`UpdateTabBarVisibility()`).
- **Tabs, first version.** The window owns one `SessionTab` per worksheet
  (`wxMaximaFrame::m_tabs`): the session and a `SessionWindowProxy`, the
  `SessionWindow` that session talks to. The worksheets are the pages of a
  `wxAuiNotebook`, the centre pane, whose tab bar is hidden while there is
  only one. Two pointers say which session is meant:
  - `m_frontSession`, the tab the user looks at. Menus, the toolbar and
    the sidebars act on it (`CurrentWorksheet()`, `CurrentConfiguration()`,
    `CurrentManualTarget()`).
  - `m_session`, the session *acting now*, which is what `Session()`,
    `GetWorksheet()` and `GetConfiguration()` return. Outside a
    `wxMaximaFrame::SessionScope` it is the front one. Everything a session
    reaches the window through opens a scope first: its proxy forwards each
    call inside one, and its timer handlers (`wxMaxima::InitSession()`) do
    too. So when a background tab's Maxima connects, `ConfigChanged()`
    configures that Maxima, not the front tab's.
  The proxy does not forward what only shows the front tab's state (status
  bar, Variables sidebar, XML inspector, menu check marks); it remembers
  enough to replay it in `ShowInFront()` when its tab comes to the front.
  That includes the status texts the window shows about a tab itself
  ("Maxima is ready for input.", from `wxMaxima::OnIdle()`):
  `wxMaximaFrame::StatusText()` hands them to the acting tab's proxy, and
  shows them only if that tab is in front. `OnIdle()` works out the text
  anew when the window is asked to (`RequestEvaluationQueueLengthDisplay()`,
  which every first prompt of a Maxima does) or the queue length it stores
  changes -- the front tab's; a background tab's proxy remembers either and
  asks the window in `ShowInFront()`. A tab moved to another window
  keeps all of it: `AdoptSession()` lets the new proxy take it over from
  the old one (`SessionWindowProxy::TakeOver()`).
  The command history stays shared by the window's tabs, and so do the
  toolbar and the find pane, which each worksheet only points to. The
  floating find dialog is the window's too (`wxMaximaFrame::m_findDialog`):
  each worksheet points to that pointer (`Worksheet::m_windowFindDialog`),
  which the dialog clears in its `Destroy()`. Until 2026-12-30 each
  worksheet had a dialog of its own, which outlived a closed tab's
  worksheet and then wrote to it, and with another tab in front "Replace"
  used a find pane that wasn't there.
  A tab's worksheet is laid out only while it is in front: `OnIdle()` lays
  out `GetWorksheet()`. The exports Maxima can ask for lay their copy out
  themselves, so they work from a background tab.
  Opening several files (command line, not batch) makes one window with a
  tab each (`wxMaxima::OpenFilesInTabs()`). Only the last, the one in front,
  starts its Maxima; the others have
  `WorksheetSession::m_startMaximaOnFirstEvaluation` set, which makes
  `StartMaxima()` do nothing until `TriggerEvaluation()` finds something
  to evaluate. Each session remembers the directory its Maxima was started
  in (`m_maximaInitialFolder`), as `MAXIMA_INITIAL_FOLDER` in the
  environment is rewritten by every tab's start.
  Worksheets used to send their events to `GetParent()`, the frame; they
  now use `wxGetTopLevelParent()`, as their parent is the notebook.
  A tab is only ever closed by `wxMaxima::CloseTab()`, which asks whether
  to save, stops the session's processes and only then removes the page.
  The notebook's close button and middle click would delete the worksheet
  under the session still using it (they did, until 2026-12-30), so
  `wxm::RouteTabCloseRequests()` vetoes them and calls `CloseTab()`.
  Removing the page in front makes the notebook bring another page to the
  front and send `wxEVT_AUINOTEBOOK_PAGE_CHANGED`. `~wxMaximaFrame()`
  removes every page, after `~wxMaxima()` has run, so it unbinds
  `OnNotebookPageChanged()` first: handling that event there reached
  `SessionWindow` functions only wxMaxima implements, and closing a window
  whose tab in front wasn't its last one aborted with "pure virtual method
  called" (found 2026-12-30). `test_WindowTabs` builds real windows with
  tabs, without a Maxima, to test such things.
- What a session defers (`CallAfter()`) waits in the session's own event
  handler, `WorksheetSession::CallAfter()`, never in the window's: a tab can
  close while a call it queued is pending, which then used a deleted helper,
  and a window a tab was dragged out of closes with its pending calls. The
  ctest `check-session-callafter` keeps `Window().AsWindow()->CallAfter()`
  out of the sources. A window's own deferred calls that look a session up
  (moving a tab to another window, ...) check that it still exists.
- `History` collects the commands typed into the window. With tabs it could
  stay shared or follow the worksheet.
- The status-bar copies of the queue length (`m_EvaluationQueueLength`, ...)
  must be refreshed when the current worksheet changes.
