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

/*! \file
  Command-level behavior of the EvaluationQueue: how a GroupCell's input is
  broken into the individual commands that are sent to maxima one at a time, and
  how the queue advances from cell to cell.

  This is the GUI-free safety net for the "lazy, purely prompt-driven" queue:
  each command is tokenized in the lisp/maxima mode current when its turn comes;
  only the last command of a cell is terminated, and only in maxima mode; and in
  lisp mode each top-level form is sent as its own command (maxima's lisp REPL
  prints a prompt per form). Scenarios tagged "[redesign]" pin the behaviors that
  motivated that rewrite (a lone to_lisp() terminated by the queue itself; a
  to_lisp() followed by lisp forms split into per-command sends).

  The queue is driven exactly the way the live code drives it: read the current
  command with GetCommand(), let a "prompt" possibly flip lisp mode, then
  RemoveFirst() to advance - so a future prompt-driven queue can be exercised
  here without a Worksheet, a socket, or maxima.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/frame.h>
#include <wx/log.h>

#include <functional>
#include <vector>

#include "Configuration.h"
#include "EvaluationQueue.h"
#include "worksheet/Worksheet.h"
#include "cells/EditorCell.h"
#include "cells/GroupCell.h"
#include "cells/TextCell.h"

#include <cstdlib>
#ifndef _WIN32
#include <unistd.h>
#endif

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;
Worksheet *g_ws = nullptr;
wxFrame *g_frame = nullptr;
} // namespace

//! Owns the code cells a scenario builds (kept alive for the queue's CellPtrs).
static GroupCell *MakeCodeCell(const wxString &code) {
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, code);
  return g_ws->InsertGroupCells(std::move(group),
                                g_ws->GetLastCellInWorksheet());
}

//! A "prompt" reaction: given the command just read, update lisp mode the way
//! maxima's prompt would (MAXIMA> after to_lisp(), %-prompt after (to-maxima)).
using PromptReaction = std::function<void(const wxString &)>;

//! Drive the queue to exhaustion, returning every command it hands out in
//! order. After reading each command, \p onPrompt may flip g_cfg's lisp mode
//! (mimicking the prompt maxima prints for that command) before the queue
//! advances - which is what a prompt-driven queue must react to.
static std::vector<wxString> DriveQueue(EvaluationQueue &q,
                                        const PromptReaction &onPrompt = {}) {
  std::vector<wxString> out;
  int guard = 0;
  while (!q.Empty() && (guard++ < 1000)) {
    wxString cmd = q.GetCommand();
    if (!cmd.IsEmpty())
      out.push_back(cmd);
    if (onPrompt)
      onPrompt(cmd);
    q.RemoveFirst();
  }
  return out;
}

//! Reset for a fresh scenario.
static void Reset() {
  g_ws->ClearDocument();
  g_cfg->InLispMode(false);
}

// ---------------------------------------------------------------------------
// Current behavior - these must stay green through the rewrite.
// ---------------------------------------------------------------------------

SCENARIO("A single maxima statement is one command") {
  Reset();
  EvaluationQueue q;
  q.AddToQueue(MakeCodeCell(wxS("1+1;")));
  auto cmds = DriveQueue(q);
  THEN("it is handed out unchanged as one command") {
    REQUIRE(cmds.size() == 1);
    REQUIRE(cmds[0] == wxS("1+1;"));
  }
}

SCENARIO("Several ;/$-terminated statements in one cell are separate commands") {
  Reset();
  EvaluationQueue q;
  q.AddToQueue(MakeCodeCell(wxS("a:1$ b:2; c:3$")));
  auto cmds = DriveQueue(q);
  THEN("each statement is its own command, terminator kept") {
    REQUIRE(cmds.size() == 3);
    REQUIRE(cmds[0] == wxS("a:1$"));
    REQUIRE(cmds[1] == wxS("b:2;"));
    REQUIRE(cmds[2] == wxS("c:3$"));
  }
}

SCENARIO("In lisp mode a cell is split where Lisp's reader ends a form") {
  struct Case { wxString cell; std::vector<wxString> commands; };
  const std::vector<Case> cases = {
    {wxS("; a comment (here\n(foo 1)"), {wxS("(foo 1)")}},
    {wxS("#| a #| nested |# comment |# (foo 1)"), {wxS("(foo 1)")}},
    {wxS("(foo 1) ; only a comment left"), {wxS("(foo 1)")}},
    {wxS("'(a b c) `(a ,b ,@c)"), {wxS("'(a b c)"), wxS("`(a ,b ,@c)")}},
    {wxS("#'(lambda (x) x) #(1 2) #2A((1) (2))"),
     {wxS("#'(lambda (x) x)"), wxS("#(1 2)"), wxS("#2A((1) (2))")}},
    {wxS("\"two words\" |a symbol| x"),
     {wxS("\"two words\""), wxS("|a symbol|"), wxS("x")}},
    {wxS("(foo |a)| #\\) #\\Space \")\" #| ) |# ; )\n 1) y"),
     {wxS("(foo |a)| #\\) #\\Space \")\" #| ) |# ; )\n 1)"), wxS("y")}},
    {wxS("#+sbcl (foo) #-(or a b) bar 2"),
     {wxS("#+sbcl (foo)"), wxS("#-(or a b) bar"), wxS("2")}},
    {wxS("x(foo)"), {wxS("x"), wxS("(foo)")}},
    {wxS("(foo"), {wxS("(foo")}},
    {wxS("(foo) )"), {wxS("(foo)"), wxS(")")}},
  };
  for (const auto &c : cases) {
    Reset();
    g_cfg->InLispMode(true);
    EvaluationQueue q;
    q.AddToQueue(MakeCodeCell(c.cell));
    INFO(c.cell.ToStdString());
    CHECK(DriveQueue(q) == c.commands);
  }
  Reset();
}

SCENARIO("Commands are drawn from the cells in queue order") {
  Reset();
  EvaluationQueue q;
  GroupCell *c0 = MakeCodeCell(wxS("first;"));
  GroupCell *c1 = MakeCodeCell(wxS("second;"));
  q.AddToQueue(c0);
  q.AddToQueue(c1);
  THEN("the queue size counts cells and GetCell tracks the current one") {
    REQUIRE(q.Size() == 2);
    REQUIRE(q.GetCell() == c0);
  }
  auto cmds = DriveQueue(q);
  THEN("both cells' commands come out in order") {
    REQUIRE(cmds.size() == 2);
    REQUIRE(cmds[0] == wxS("first;"));
    REQUIRE(cmds[1] == wxS("second;"));
  }
}

SCENARIO("The first statement of a multi-statement cell survives a queue "
         "advance from the previous cell") {
  // GH #2196: every existing multi-statement scenario above only exercises a
  // cell reached via AddToQueue() (which calls AddTokens() directly). A cell
  // reached instead via RemoveFirst()'s "current cell drained, advance to the
  // next one" path takes a different code path to populate its first command
  // (the do-while loop in RemoveFirst() itself, not AddTokens() called
  // directly) - this pins that path also correctly produces every statement,
  // in particular the first one, instead of silently skipping it.
  Reset();
  EvaluationQueue q;
  GroupCell *c0 = MakeCodeCell(wxS("first;"));
  GroupCell *c1 = MakeCodeCell(wxS("assume(a > 0)$ integrate(1/(x^2+a),x); forget(a > 0)$"));
  q.AddToQueue(c0);
  q.AddToQueue(c1);
  auto cmds = DriveQueue(q);
  THEN("every statement of the second cell arrives, in order, none dropped") {
    REQUIRE(cmds.size() == 4);
    REQUIRE(cmds[0] == wxS("first;"));
    REQUIRE(cmds[1] == wxS("assume(a > 0)$"));
    REQUIRE(cmds[2] == wxS("integrate(1/(x^2+a),x);"));
    REQUIRE(cmds[3] == wxS("forget(a > 0)$"));
  }
}

SCENARIO("The first statement of a multi-statement cell survives advancing "
         "through an empty-command cell") {
  // Same GH #2196 concern, but via RemoveFirst()'s do-while loop actually
  // iterating more than once (skipping the commented-out cell) before it
  // finds a runnable command - a different path through the same function
  // than a plain one-hop advance.
  Reset();
  EvaluationQueue q;
  GroupCell *c0 = MakeCodeCell(wxS("first;"));
  GroupCell *commented = MakeCodeCell(wxS("/* nothing to do */"));
  GroupCell *c2 = MakeCodeCell(wxS("assume(a > 0)$ integrate(1/(x^2+a),x); forget(a > 0)$"));
  q.AddToQueue(c0);
  q.AddToQueue(commented);
  q.AddToQueue(c2);
  auto cmds = DriveQueue(q);
  THEN("every statement of the third cell arrives, in order, none dropped") {
    REQUIRE(cmds.size() == 4);
    REQUIRE(cmds[0] == wxS("first;"));
    REQUIRE(cmds[1] == wxS("assume(a > 0)$"));
    REQUIRE(cmds[2] == wxS("integrate(1/(x^2+a),x);"));
    REQUIRE(cmds[3] == wxS("forget(a > 0)$"));
  }
}

SCENARIO("A cell without a runnable command still becomes the working cell once") {
  // A cell whose input is commented out entirely produces no command, but it
  // must not be skipped silently while the queue advances: the evaluator has
  // to see it as the working cell for one round so it can remove the cell's
  // now-stale output. (Being the FRONT cell, added via AddToQueue, already
  // worked - the silent skip happened when such a cell was reached while
  // advancing from an earlier cell.)
  Reset();
  EvaluationQueue q;
  GroupCell *c0 = MakeCodeCell(wxS("first;"));
  GroupCell *commented = MakeCodeCell(wxS("/* nothing to do */"));
  GroupCell *c2 = MakeCodeCell(wxS("last;"));
  q.AddToQueue(c0);
  q.AddToQueue(commented);
  q.AddToQueue(c2);

  std::vector<const GroupCell *> frontCells;
  std::vector<wxString> cmds;
  int guard = 0;
  while (!q.Empty() && (guard++ < 100)) {
    if (frontCells.empty() || frontCells.back() != q.GetCell())
      frontCells.push_back(q.GetCell());
    wxString cmd = q.GetCommand();
    if (!cmd.IsEmpty())
      cmds.push_back(cmd);
    q.RemoveFirst();
  }

  THEN("the commented cell yields no command") {
    REQUIRE(cmds.size() == 2);
    REQUIRE(cmds[0] == wxS("first;"));
    REQUIRE(cmds[1] == wxS("last;"));
  }
  THEN("but it does become the working cell between its neighbors") {
    REQUIRE(frontCells.size() == 3);
    REQUIRE(frontCells[0] == c0);
    REQUIRE(frontCells[1] == commented);
    REQUIRE(frontCells[2] == c2);
  }
}

SCENARIO("A :lisp reader-macro line is a single lisp command") {
  Reset();
  EvaluationQueue q;
  q.AddToQueue(MakeCodeCell(wxS(":lisp (setq $x 7)")));
  auto cmds = DriveQueue(q);
  THEN("the whole :lisp line is one command (its $ is not a terminator)") {
    REQUIRE(cmds.size() == 1);
    REQUIRE(cmds[0].StartsWith(wxS(":lisp")));
    REQUIRE(cmds[0].Contains(wxS("$x")));
  }
}

SCENARIO("While maxima is already in lisp mode, a form stays one command") {
  Reset();
  g_cfg->InLispMode(true);
  EvaluationQueue q;
  q.AddToQueue(MakeCodeCell(wxS("(setq $x 3)")));
  auto cmds = DriveQueue(q);
  THEN("the $ inside the lisp form is not split off") {
    REQUIRE(cmds.size() == 1);
    REQUIRE(cmds[0].Contains(wxS("$x")));
  }
}

SCENARIO("CommandsLeftInCell counts down as commands are consumed") {
  Reset();
  EvaluationQueue q;
  q.AddToQueue(MakeCodeCell(wxS("a:1$ b:2$ c:3$")));
  THEN("all three are pending at the start") {
    REQUIRE(q.CommandsLeftInCell() == 3);
  }
  q.RemoveFirst();
  THEN("one fewer after the first is removed") {
    REQUIRE(q.CommandsLeftInCell() == 2);
  }
}

// ---------------------------------------------------------------------------
// The behaviors that motivated the prompt-driven rewrite (tagged [redesign]).
// ---------------------------------------------------------------------------

SCENARIO("A lone to_lisp() is terminated and sent by itself", "[redesign]") {
  Reset();
  EvaluationQueue q;
  q.AddToQueue(MakeCodeCell(wxS("to_lisp()")));
  auto cmds = DriveQueue(q);
  THEN("it becomes exactly one terminated maxima command") {
    REQUIRE(cmds.size() == 1);
    REQUIRE(cmds[0] == wxS("to_lisp();"));
  }
}

SCENARIO("to_lisp() then lisp forms in one cell is driven per-command by the "
         "prompt",
         "[redesign]") {
  Reset();
  EvaluationQueue q;
  q.AddToQueue(MakeCodeCell(wxS("to_lisp();\n(setq $x 3)\n(to-maxima)")));
  // Mimic maxima's prompts: to_lisp() switches to lisp; (to-maxima) switches back.
  PromptReaction prompt = [](const wxString &cmd) {
    if (cmd.Contains(wxS("to_lisp")))
      g_cfg->InLispMode(true);
    if (cmd.Contains(wxS("to-maxima")))
      g_cfg->InLispMode(false);
  };
  auto cmds = DriveQueue(q, prompt);
  THEN("to_lisp() is its own maxima command, the lisp forms follow as lisp") {
    REQUIRE(cmds.size() >= 2);
    REQUIRE(cmds[0] == wxS("to_lisp();"));
    REQUIRE(cmds[1].Contains(wxS("(setq $x 3)")));
  }
}

SCENARIO("to_lisp() as a lone cell's only command still gets terminated when "
         "the PREVIOUS cell ended in lisp mode and switched back",
         "[redesign]") {
  // A specific, remembered detail about GH #2196: the one thing ever seen to
  // be lost was possibly just a to_lisp() command's own trailing ";", not
  // the whole statement. Auto-terminating the last command of a cell only
  // happens "if not in lisp mode" (ProduceNextCommand()'s !haveBoundary
  // branch) - if that check ever saw a stale InLispMode()==true for a
  // command that is actually still a plain maxima statement (to_lisp()
  // itself hasn't run yet, so tokenizing it should always happen in maxima
  // mode), the ";" would silently never be appended. Cell 0 ends with
  // (to-maxima) (leaves lisp mode); cell 1 starts with a bare to_lisp() (no
  // ";" typed) as its ONLY command - by the time cell 1 is tokenized,
  // InLispMode() must already be back to false.
  Reset();
  EvaluationQueue q;
  GroupCell *c0 = MakeCodeCell(wxS("to_lisp();\n(setq $x 3)\n(to-maxima)"));
  GroupCell *c1 = MakeCodeCell(wxS("to_lisp()"));
  q.AddToQueue(c0);
  q.AddToQueue(c1);
  PromptReaction prompt = [](const wxString &cmd) {
    if (cmd.Contains(wxS("to_lisp")))
      g_cfg->InLispMode(true);
    if (cmd.Contains(wxS("to-maxima")))
      g_cfg->InLispMode(false);
  };
  auto cmds = DriveQueue(q, prompt);
  THEN("cell 1's to_lisp() still arrives, terminated") {
    REQUIRE(cmds.size() >= 4);
    REQUIRE(cmds.back() == wxS("to_lisp();"));
  }
}

SCENARIO("to_lisp() as the FIRST of two commands in a cell reached by "
         "advancing from the previous cell",
         "[redesign]") {
  // Same concern as above, but via RemoveFirst()'s cell-to-cell advance path
  // (AddTokens() called from inside RemoveFirst(), not from AddToQueue())
  // rather than being the queue's initial cell - the exact boundary GH #2196
  // was actually observed at.
  Reset();
  EvaluationQueue q;
  GroupCell *c0 = MakeCodeCell(wxS("first;"));
  GroupCell *c1 = MakeCodeCell(wxS("to_lisp();\n(setq $x 3)\n(to-maxima)"));
  q.AddToQueue(c0);
  q.AddToQueue(c1);
  PromptReaction prompt = [](const wxString &cmd) {
    if (cmd.Contains(wxS("to_lisp")))
      g_cfg->InLispMode(true);
    if (cmd.Contains(wxS("to-maxima")))
      g_cfg->InLispMode(false);
  };
  auto cmds = DriveQueue(q, prompt);
  THEN("to_lisp() survives the cell-boundary advance, terminated") {
    REQUIRE(cmds.size() >= 4);
    REQUIRE(cmds[0] == wxS("first;"));
    REQUIRE(cmds[1] == wxS("to_lisp();"));
  }
}

class TestApp : public wxApp {
public:
  bool OnInit() override { return true; }
};
wxDECLARE_APP(TestApp);

//! The part of the cell text the queue says its current command covers
static wxString CurrentCommandSpan(const EvaluationQueue &q, const wxString &cell) {
  const long start = q.GetCommandStart();
  const long end = q.GetIndex();
  if ((start < 0) || (end <= start))
    return wxS("<none>");
  return cell.Mid(static_cast<size_t>(start), static_cast<size_t>(end - start));
}

SCENARIO("Each command knows which part of its cell it came from (GH #289)") {
  // An error Maxima reports is marked on the statement it belongs to, so the
  // statement has to be found again in the cell's text: from its first
  // visible character to its terminator, leaving out leading whitespace and
  // comments.
  Reset();
  const wxString code =
    wxS("a: 1$\n  /* a comment */ f(x):=block(\n  [b],\n  b:x)$\n;  c: 3;\nd: 4");
  EvaluationQueue q;
  q.AddToQueue(MakeCodeCell(code));
  std::vector<wxString> spans;
  int guard = 0;
  while (!q.Empty() && (guard++ < 100)) {
    if (!q.GetCommand().IsEmpty())
      spans.push_back(CurrentCommandSpan(q, code));
    q.RemoveFirst();
  }
  THEN("every statement's span is exactly its text") {
    REQUIRE(spans.size() == 4);
    REQUIRE(spans[0] == wxS("a: 1$"));
    REQUIRE(spans[1] == wxS("f(x):=block(\n  [b],\n  b:x)$"));
    REQUIRE(spans[2] == wxS("c: 3;"));
    // The queue adds the last statement's missing ";" to what it sends, not
    // to the cell.
    REQUIRE(spans[3] == wxS("d: 4"));
  }
}

SCENARIO("A lisp form knows which part of its cell it came from (GH #289)") {
  Reset();
  g_cfg->InLispMode(true);
  const wxString code = wxS("  (setq x 1)\n(print \"a)\")");
  EvaluationQueue q;
  q.AddToQueue(MakeCodeCell(code));
  std::vector<wxString> spans;
  int guard = 0;
  while (!q.Empty() && (guard++ < 100)) {
    if (!q.GetCommand().IsEmpty())
      spans.push_back(CurrentCommandSpan(q, code));
    q.RemoveFirst();
  }
  g_cfg->InLispMode(false);
  THEN("each form's span is exactly its text") {
    REQUIRE(spans.size() == 2);
    REQUIRE(spans[0] == wxS("(setq x 1)"));
    REQUIRE(spans[1] == wxS("(print \"a)\")"));
  }
}

SCENARIO("A position in a command is found again in its cell (GH #289)") {
  // The parenthesis check counts characters of the command it is about to
  // send. Comments are left out of that command, so its positions are not
  // the cell's.
  Reset();
  const wxString code =
    wxS("p: 1$ /* note */\nq: [1, /* in between */ 2,\n    3,)$\nr: 2;");
  EvaluationQueue q;
  q.AddToQueue(MakeCodeCell(code));
  REQUIRE(q.GetCommand() == wxS("p: 1$"));
  q.RemoveFirst();
  const wxString command = q.GetCommand();
  REQUIRE(command.StartsWith(wxS("q: [1,")));
  const long start = q.GetCommandStart();
  const long end = q.GetIndex();

  THEN("the closing parenthesis maps to the one in the cell") {
    const size_t inCommand = static_cast<size_t>(command.Find(wxS(")")));
    REQUIRE(EvaluationQueue::CommandPositionInCell(code, start, end, inCommand, g_cfg) ==
            code.Find(wxS(")")));
  }
  THEN("the start of the command maps to the start of the statement") {
    REQUIRE(EvaluationQueue::CommandPositionInCell(code, start, end, 0, g_cfg) ==
            code.Find(wxS("q:")));
  }
  THEN("a position beyond the command maps to the statement's end") {
    REQUIRE(EvaluationQueue::CommandPositionInCell(code, start, end, 1000, g_cfg) == end);
  }
}

int main(int argc, char **argv) {
  wxLog::EnableLogging(false);
  wxApp::SetInstance(new TestApp());
  wxEntryStart(argc, argv);
  wxTheApp->CallOnInit();

  g_bmp = new wxBitmap(800, 600);
  g_dc = new wxMemoryDC();
  g_dc->SelectObject(*g_bmp);
  g_cfg = new Configuration(g_dc);
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(800, 600));
  g_frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  g_ws = new Worksheet(g_frame, wxID_ANY, g_cfg, wxDefaultPosition,
                       wxDefaultSize, /*reactToEvents=*/false);
  g_cfg->SetWorkSheet(g_ws);

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
