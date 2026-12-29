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

#ifndef MCPTOOLS_H
#define MCPTOOLS_H

#include "CurrentTarget.h"
#include <nlohmann/json.hpp>
#include <wx/string.h>
#include <functional>
#include <stdexcept>
#include <string>
#include <vector>

class Worksheet;
class Variablespane;
class GroupCell;

/*! One dockable sidebar, as list_sidebars reports it.

  \attention `name` is the stable, untranslated key wxMaximaFrame stores a
  pane under (m_sidebarNames -- "structure", "variables", ...), and is the
  only thing show_sidebar/hide_sidebar accept. `caption` is what the user
  actually sees, and is passed through _(), so it changes with the UI
  language -- an AI that keyed off it would stop working the moment wxMaxima
  runs in anything but English.
*/
struct McpSidebarInfo {
  //! The stable, untranslated identifier show_sidebar/hide_sidebar take.
  wxString name;
  //! The translated, human-readable caption the user sees on the pane.
  wxString caption;
  //! Is this sidebar visible right now?
  bool visible = false;
  /*! Can this pane be hidden at all? False for the worksheet itself, which
    is wxAUI's centre pane: wxMaximaFrame::ShowPane() refuses to hide it and
    asserts if asked to, so hide_sidebar has to reject it before that point
    rather than tripping an assert inside what is, from the caller's point
    of view, an ordinary tool call.
  */
  bool canHide = true;
};

/*! Thrown by McpTools::CallTool() for an unknown tool name or invalid/missing
  arguments. The transport layer (McpServer) catches this and turns it into a
  JSON-RPC error response -- McpTools itself knows nothing about JSON-RPC.
*/
class McpToolError : public std::runtime_error {
public:
  explicit McpToolError(const std::string &msg) : std::runtime_error(msg) {}
};

/*! Implements the read-only "worksheet context" tools the MCP server exposes
  to an external AI tool (GH request: "a de facto standard [MCP] AI sidebar
  that ... gives it access to a worksheet").

  Every tool here only *reads* the worksheet, with two narrow exceptions that
  the maintainer explicitly scoped in as safe: watch_variable/unwatch_variable
  only change what the Variables sidebar happens to be tracking for display,
  the same as a user typing a name into that sidebar by hand -- they never
  touch worksheet content, insert/edit/evaluate anything, or have any
  side effect Maxima itself would notice beyond the pre-existing "query this
  variable's value" flow the sidebar already triggers on its own schedule.
  Every other tool cannot mutate anything even in principle: turning a
  worksheet or a cell into text is all they do. This split is deliberate
  product scope (confirmed with the maintainer), not an oversight -- a
  write-capable "insert/edit/evaluate" tool surface is a different, far
  higher-stakes feature this first pass does not implement.

  Deliberately free of any networking/JSON-RPC framing (that's McpServer's
  job) so this can be unit-tested directly against a real, headless
  Worksheet/Variablespane -- see test/unit_tests/test_McpTools.cpp.

  Thread safety: none of this is thread-safe, same as every other class that
  touches a Worksheet/GroupCell/Variablespane. McpServer only ever calls into
  this from the GUI thread's own event loop (its wxSocketServer runs
  event-driven on that thread, not on a worker thread), so no locking is
  needed here -- keep it that way if McpServer's transport ever changes.
*/
class McpTools {
public:
  //! \param worksheet The worksheet the tools read: the window's current one,
  //!        asked on every request
  McpTools(wxm::CurrentTarget<Worksheet> worksheet, Variablespane *variablesPane);

  /*! Lets the owner (McpServer, wired up from wxMaxima -- see
    McpServer::SetConnectionCheck()) plug in a live "is the Maxima process
    actually connected right now" query. McpTools has no way to know this on
    its own: that state lives on Maxima/MaximaProcessManager, owned by
    wxMaxima, which a Worksheet/Variablespane pointer alone can't reach --
    see IsMaximaConnected()'s own comment for why this matters. Left unset
    (as every existing test in test_McpTools.cpp does, with no live Maxima
    to ask about) means "assume connected"; only production wiring should
    ever pass a real check.
  */
  void SetConnectionCheck(std::function<bool()> isConnected)
    {
      m_isMaximaConnected = std::move(isConnected);
    }

  /*! Lets the owner plug in access to wxMaximaFrame's dockable sidebars, for
    the same reason SetConnectionCheck() exists: which panes there are and
    whether each is shown lives on wxMaximaFrame, which a Worksheet or
    Variablespane pointer cannot reach.

    Both halves are set together on purpose. A build that could enumerate
    sidebars but not toggle them (or the reverse) would advertise tools that
    are only half-functional, and nothing at the tool layer could tell that
    apart from a genuine failure. Left unset -- which is the default, and
    what every test that doesn't care about sidebars does -- all three
    sidebar tools throw McpToolError saying so, rather than silently
    reporting an empty list that reads like "this wxMaxima has no sidebars."
  */
  void SetSidebarAccess(std::function<std::vector<McpSidebarInfo>()> list,
                        std::function<bool(const wxString &, bool)> setVisible)
    {
      m_listSidebars = std::move(list);
      m_setSidebarVisible = std::move(setVisible);
    }

  //! The tools/list result: name/description/inputSchema for every tool below.
  nlohmann::json ListTools() const;

  //! Dispatches one tools/call request by tool name. Throws McpToolError.
  nlohmann::json CallTool(const wxString &name,
                          const nlohmann::json &arguments) const;

  nlohmann::json ListCells() const;
  nlohmann::json ReadCell(const nlohmann::json &arguments) const;
  nlohmann::json ReadWorksheet() const;
  nlohmann::json ReadToc() const;
  nlohmann::json ReadSection(const nlohmann::json &arguments) const;
  nlohmann::json ReadVariables() const;
  //! Is Maxima actively evaluating a command right now, and if so: which
  //! cell, which exact statement within that (possibly multi-statement)
  //! cell, and how long has that specific statement been running? Raised by
  //! the maintainer directly: "A way to query if Maxima is evaluating, what
  //! cell it works on, what command within that cell and for how long this
  //! command already is being evaluated."
  nlohmann::json EvaluationStatus() const;
  nlohmann::json WatchVariable(const nlohmann::json &arguments) const;
  nlohmann::json UnwatchVariable(const nlohmann::json &arguments) const;
  //! Finds every cell whose input and/or output contains `pattern` (a plain
  //! substring by default, or a regular expression with "regex":true), so an
  //! AI can jump straight to the relevant cell(s) of a large worksheet
  //! instead of reading everything via read_worksheet/list_cells. Read-only,
  //! same as every other tool here -- it never touches worksheet content.
  nlohmann::json SearchCells(const nlohmann::json &arguments) const;
  /*! Which dockable sidebars exist and which are visible right now.

    Requested by the maintainer alongside show_sidebar/hide_sidebar. Purely
    a read, like every tool above it: it reports what the window currently
    looks like and changes nothing.
  */
  nlohmann::json ListSidebars() const;
  /*! Show a sidebar, the same as ticking its View -> Sidebars menu entry.

    This is a write, and only the third one here (after watch_variable/
    unwatch_variable). It is in the same category as those two rather than
    in the category the "no write/evaluate tools" rule exists to keep out:
    it changes which of wxMaxima's own panes are on screen and nothing
    else. It cannot touch worksheet content, cannot insert or edit a cell,
    and cannot cause Maxima to evaluate anything -- the blast radius is
    exactly "the window looks different," which the user can undo with one
    click and can see has happened.
  */
  nlohmann::json ShowSidebar(const nlohmann::json &arguments) const;
  //! Hide a sidebar. See ShowSidebar() for why this counts as a safe write.
  //! Refuses to hide the worksheet itself -- see McpSidebarInfo::canHide.
  nlohmann::json HideSidebar(const nlohmann::json &arguments) const;

  //! A cap on how much text a single response ever carries (read_worksheet/
  //! read_section), so a huge worksheet can't produce an unbounded reply.
  static constexpr std::size_t MAX_TEXT_LENGTH = 200000;
  //! search_cells stops collecting further matches once it hits this many,
  //! reporting "truncated" instead -- a pathological pattern matching most
  //! of a huge worksheet must not turn into an unbounded response either.
  static constexpr std::size_t MAX_SEARCH_MATCHES = 50;
  //! The cap applied to each individual cell's own output when it's one of
  //! many being concatenated (ReadWorksheet/ReadSection) -- keeps one cell
  //! with a huge output (a large matrix, a long list, ...) from crowding
  //! out every other cell's info in the same response. read_cell, which
  //! targets exactly one cell the caller already chose, is not limited to
  //! this -- see its output_length/output_from_end arguments.
  static constexpr std::size_t OUTPUT_PREVIEW_LENGTH = 2000;

private:
  wxm::CurrentTarget<Worksheet> m_worksheet;
  Variablespane *m_variablesPane;
  //! See SetConnectionCheck(). Empty (never set) means "assume connected."
  std::function<bool()> m_isMaximaConnected;
  //! See SetSidebarAccess(). Both empty unless production wiring set them.
  std::function<std::vector<McpSidebarInfo>()> m_listSidebars;
  std::function<bool(const wxString &, bool)> m_setSidebarVisible;

  /*! The shared body of ShowSidebar()/HideSidebar().

    One function rather than two so the "does this sidebar exist", "may it
    be hidden" and "did the toggle actually take" checks cannot drift apart
    between showing and hiding -- the same reasoning CellText() already
    exists for on the read side.
  */
  nlohmann::json SetSidebarVisible(const nlohmann::json &arguments,
                                   bool show) const;
  //! Throws McpToolError unless SetSidebarAccess() has been called.
  void RequireSidebarAccess() const;

  //! Finds the (still tree-attached) GroupCell with this UUID, or nullptr.
  GroupCell *FindGroupByUUID(const wxString &uuid) const;
  //! Human-readable name for a GroupType ("code", "section", ...).
  static wxString GroupTypeName(int groupType);
  //! This cell's input, as plain text (empty if it has none, e.g. an image).
  static wxString InputText(GroupCell &cell);
  //! This cell's output, as plain text (empty if it has none/isn't evaluated).
  static wxString OutputText(GroupCell &cell);
  //! {uuid, group_type, index} plus a short input preview -- used by ListCells().
  nlohmann::json CellSummary(GroupCell &cell, int index) const;
  //! One cell's "--- type (markers) ---\ninput\nOutput: ...\n\n" block, with
  //! the is_current/has_error markers and OUTPUT_PREVIEW_LENGTH capping on
  //! its own output -- shared by ReadWorksheet() and ReadSection() so a
  //! marker or the capping can't accidentally end up in only one of them.
  wxString CellText(GroupCell &cell) const;
  //! The cell the user's cursor/h-caret is currently at or after (the same
  //! cell Worksheet itself treats as the insertion point) -- or nullptr if
  //! there is no worksheet at all. Falls back to the last cell in the
  //! worksheet if nothing more specific is active, same as
  //! Worksheet::GetHCaret() itself does for its own callers.
  GroupCell *CurrentCell() const;
  //! Is this cell the one Maxima has reported an error in? (DocumentCellPointers::
  //! ErrorList, populated live by MaximaEvaluator/MaximaResponseReader --
  //! the same mechanism Worksheet::ScrollToError() already relies on.)
  bool HasError(GroupCell &cell) const;
  //! Is Maxima currently evaluating something, or does it still have queued
  //! work? A newly-watched (or already-watched) variable's value in
  //! ReadVariables() only updates once Maxima actually answers the query
  //! read_variables/watch_variable causes -- while this is true, an empty
  //! or unchanged value there may just mean "not answered yet," not "this
  //! variable is undefined."
  bool MaximaIsBusy() const;
  //! Is the Maxima process actually running and connected right now? A user
  //! asked directly: "if Maxima isn't running at all and that causes a
  //! variable query to fail, is the AI informed about that?" -- it wasn't:
  //! MaximaIsBusy() (and, before this, EvaluationStatus()'s "evaluating")
  //! reads Worksheet::GetWorkingGroup()/GetEvaluationQueue(), which are both
  //! about evaluation-QUEUE content, not process/socket state -- when
  //! Maxima was never started, crashed, or was killed, they report exactly
  //! the same "false"/"nothing queued" as a genuinely idle, fully-answered
  //! Maxima, with no way to tell the two apart. See SetConnectionCheck().
  bool IsMaximaConnected() const
    {
      return !m_isMaximaConnected || m_isMaximaConnected();
    }
  //! Truncates to MAX_TEXT_LENGTH, appending a note if it had to.
  static wxString CapLength(wxString text);
  //! Truncates text to at most maxLen characters -- the end if fromEnd,
  //! otherwise the start -- and reports via wasTruncated whether it had to.
  //! Shared by read_cell's output_length/output_from_end arguments and the
  //! per-cell OUTPUT_PREVIEW_LENGTH capping in ReadWorksheet()/ReadSection().
  static wxString TruncateText(const wxString &text, std::size_t maxLen,
                               bool fromEnd, bool &wasTruncated);
  //! Extracts a required string argument, or throws McpToolError.
  static wxString RequireString(const nlohmann::json &arguments,
                                const char *name);
};

#endif // MCPTOOLS_H
