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
  Implements the evaluation-queue driver extracted from the wxMaxima god class.
*/

#include "MaximaEvaluator.h"
#include "wxMaxima.h"
#include "Maxima.h"
#include "cells/TextCell.h"
#include "cells/EditorCell.h"
#include "cells/GroupCell.h"
#include "wxMathml.h"
#include "MaximaProtocol.h"
#include "SyntaxErrorLocation.h"
#include "Version.h"
#include "FileOpenKind.h"
#include "StderrReport.h"
#include <wx/tokenzr.h>
#include <memory>

void MaximaEvaluator::FirstOutput() {
  m_session.m_lastPrompt = wxS("(%i1) ");
  if(m_session.GetWorksheet())
    m_session.Window().AsWindow()->CallAfter([this]{m_session.Window().FocusWorksheet();});
}

void MaximaEvaluator::SendMaxima(wxString s, bool addToHistory, bool background) {
  // Normally we catch parenthesis errors before adding cells to the
  // evaluation queue. But if the error is introduced only after the
  // cell is placed in the evaluation queue we need to catch it here.
  std::size_t index;
  wxString parenthesisError = m_session.Window().GetUnmatchedParenthesisState(s, index);
  if (parenthesisError.IsEmpty()) {
    if(m_session.GetWorksheet())
      s = m_session.GetWorksheet()->UnicodeToMaxima(s);

    m_session.Window().XmlInspectorToMaxima(s);

    m_session.m_dispReadOut = false;

    if (addToHistory)
      m_session.Window().AddToHistory(s);

    if (s.StartsWith(wxS(":lisp ")) || s.StartsWith(wxS(":lisp\n")))
      s.Replace(wxS("\n"), wxS(" "));

    s.Trim(true);
    s.Append(wxS("\n"));
    /// Check for function/variable definitions
    wxStringTokenizer commands(s, wxS(";$"));
    while (commands.HasMoreTokens()) {
      wxString line = commands.GetNextToken();
      if(m_session.GetWorksheet())
        {
          if (m_session.m_varRegEx.Matches(line))
            m_session.GetWorksheet()->AddSymbol(m_session.m_varRegEx.GetMatch(line, 1));

          if (m_session.m_funRegEx.Matches(line)) {
            wxString funName = m_session.m_funRegEx.GetMatch(line, 1);
            m_session.GetWorksheet()->AddSymbol(funName);
        /// Create a template from the input
        wxString args = m_session.m_funRegEx.GetMatch(line, 2);
        wxStringTokenizer argTokens(args, wxS(","));
        funName << wxS("(");
        int count = 0;
        while (argTokens.HasMoreTokens()) {
          if (count > 0)
            funName << wxS(",");
          wxString a = argTokens.GetNextToken().Trim().Trim(false);
          if (a != wxEmptyString) {
            if (a.at(0) == '[')
              funName << wxS("[<") << a.SubString(1, a.Length() - 2)
                      << wxS(">]");
            else
              funName << wxS("<") << a << wxS(">");
            count++;
          }
        }
        funName << wxS(")");
          m_session.GetWorksheet()->AddSymbol(funName, AutoComplete::tmplte);
}
      }
    }

    if ((m_session.m_client) && (m_session.m_client->IsConnected()) && (s.Length() >= 1)) {
      // If there is no working group and we still are trying to send something
      // we are trying to change maxima's settings from the background and might
      // never get an answer that changes the status again.
      if (m_session.GetWorksheet() && (m_session.GetWorksheet()->GetWorkingGroup())) {
        if (!background)
          m_session.m_maximaError = false;
        m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::calculating);
      } else {
        if (m_session.m_maximaError && background)
          m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::maximaerror);
        else
          m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::waiting);
      }

      wxScopedCharBuffer const data_raw = s.utf8_str();
      m_session.m_client->Write(data_raw.data(), data_raw.length());
      m_session.Window().NetworkStatus(StatusBar::transmit);
    }
  } else {
    m_session.m_outputAppender->DoRawConsoleAppend(_("Refusing to send cell to maxima: ") +
                       parenthesisError + wxS("\n"),
                       MC_TYPE_ERROR);
    if(m_session.GetWorksheet())
      {
        m_session.GetWorksheet()->SetWorkingGroup(nullptr);
        m_session.GetWorksheet()->GetEvaluationQueue().Clear();
      }
  }
  if (!m_session.m_maximaStdoutPollTimer.IsRunning())
    m_session.Window().MaximaCPUPercentage(-1);
  m_session.m_maximaStdoutPollTimer.StartOnce(MAXIMAPOLLMSECS);
}

bool MaximaEvaluator::QueryVariableValue() {
  if (m_session.GetWorksheet() && (!m_session.GetWorksheet()->GetEvaluationQueue().Empty()))
    return false;

  if (m_session.m_maximaBusy)
    return false;

  if (m_session.GetConfiguration().InLispMode())
    return false;

  if (m_session.GetWorksheet() && (m_session.GetWorksheet()->QuestionPending()))
    return false;

  if (m_session.m_varNamesToQuery.size() > 0) {
    SendMaxima(wxS(":lisp-quiet (wx-query-variable ") +
               // The name may come from the worksheet file or an AI client.
               wxm::LispStringExpression(m_session.m_varNamesToQuery.back()) +
               wxS(")\n"), false, true);
    m_session.m_varNamesToQuery.pop_back();
    return true;
  } else {
    if (m_session.m_readMaximaVariables) {
      SendMaxima(wxS(":lisp-quiet (wx-print-gui-variables)\n"), false, true);
      m_session.m_readMaximaVariables = false;
    } else
      {
        if(m_session.m_updateAutocompletion)
          SendMaxima(wxS(":lisp-quiet (wxPrint_autocompletesymbols)\n"), false, true);
        m_session.m_updateAutocompletion = false;
      }
    if (m_session.GetWorksheet())
      m_session.Window().UpdateWatchedVariablesSize();

    return false;
  }
}

bool MaximaEvaluator::AbortOnError() {
  // Maxima encountered an error.
  // The question is now if we want to try to send it something new to evaluate.
  m_session.m_maximaError = true;
  // Whether this is a --batch run, asked before the code below leaves batch
  // mode.
  const bool batchRun = m_session.m_exitAfterEval;

  // An error normally drops a batch session into interactive use, so we leave
  // batch mode (m_session.Window().ExitAfterEval(false)) to re-enable the interactive-only work
  // (help anchors, autocomplete, ...). But with --exit-on-error we close instead
  // of becoming interactive (see below), so leaving batch mode would only flip
  // m_session.m_exitAfterEval to false and wrongly re-enable all that work -- whose
  // background tasks then wedge the shutdown join (the multithreadtest CI hang).
  if (!m_session.Window().ExitOnErrorArmed())
    m_session.Window().ExitAfterEval(false);
  m_session.m_evalOnStartup = false;

  {
    Worksheet *worksheet = m_session.GetWorksheet();
    GroupCell *workingGroup = worksheet->GetWorkingGroup(true);
    auto &notification = worksheet->GetNotification();
    if (notification) {
      if (workingGroup != notification->m_errorNotificationCell)
        // Replaces the notification object
        worksheet->SetNotification(_("Maxima has issued an error!"),
                                   wxICON_ERROR);
      if (notification)
        notification->m_errorNotificationCell = workingGroup;
    }
  }

  if (batchRun || m_session.Window().ExitOnErrorArmed())
    ReportErrorOnStderr(batchRun);

  if (m_session.Window().ExitOnErrorArmed()) {
    // Without this, a CI log for a --exit-on-error run that aborted here
    // shows nothing but a normal-looking shutdown sequence (Kill Maxima,
    // Performance Statistics, ...) with no indication an error happened at
    // all or which cell caused it -- the failing cell's actual error text
    // lives only in a TextCell in the worksheet, which nothing prints to
    // --logtostderr/stderr. Log the cell that was current when we aborted
    // (its input, and its output if the error already produced one) so the
    // reason survives into the CI log instead of only the exit code.
    GroupCell *const errorGroup = m_session.GetWorksheet()->GetWorkingGroup(true);
    wxString errorText;
    if (errorGroup) {
      if (errorGroup->GetEditable())
        errorText = errorGroup->GetEditable()->ToString(true);
      if (errorGroup->GetLabel())
        errorText += wxS(" -> ") + errorGroup->GetLabel()->ToString();
    }
    wxLogMessage(_("Aborting due to --exit-on-error (exit code %d). Cell: %s"),
                static_cast<int>(wxMaxima::EXIT_MAXIMA_ERROR), errorText);
    wxMaxima::m_exitCode = wxMaxima::EXIT_MAXIMA_ERROR;
    m_session.Window().CloseWindow();
  }
  if (m_session.GetConfiguration().GetAbortOnError()) {
    m_session.GetWorksheet()->GetEvaluationQueue().Clear();
    // Inform the user that the evaluation queue is empty.
    m_session.Window().EvaluationQueueLength(0);
    m_session.GetWorksheet()->ScrollToError();
    return true;
  } else
    return false;
}

void MaximaEvaluator::ReportErrorOnStderr(bool batchRun) {
  // The cell Maxima was working on, and what it said: its output starts with
  // the label slot (an error usually has no label, so that is the message).
  wxString input;
  wxString message;
  if (GroupCell *const group = m_session.GetWorksheet()->GetWorkingGroup(true)) {
    if (group->GetEditable())
      input = group->GetEditable()->ToString(true);
    if (group->GetLabel())
      message = group->GetLabel()->ListToString();
  }
  input.Trim(true).Trim(false);
  message.Trim(true).Trim(false);
  if (input.IsEmpty())
    // E.g. a warning Maxima printed while starting up: that counts as an
    // error, too, see wxMaxima::OnIdle().
    wxm::ReportOnStderr(_("Maxima reported an error."));
  else if (message.IsEmpty())
    wxm::ReportOnStderr(wxString::Format(_("Maxima reported an error evaluating \"%s\"."),
                                         std::move(input)));
  else
    wxm::ReportOnStderr(wxString::Format(_("Maxima reported an error evaluating \"%s\":\n%s"),
                                         std::move(input), std::move(message)));
  if (m_session.Window().ExitOnErrorArmed())
    wxm::ReportOnStderr(wxString::Format(_("Exiting because of --exit-on-error (exit status %d)."),
                                         static_cast<int>(wxMaxima::EXIT_MAXIMA_ERROR)));
  else if (batchRun)
    wxm::ReportOnStderr(_("The --batch run stops here, and wxMaxima stays open "
                          "so that the error can be looked at. Use "
                          "--exit-on-error to make it exit instead."));
}

void MaximaEvaluator::EvaluateEvent(wxCommandEvent &WXUNUSED(event)) {
  if (m_session.GetWorksheet() == nullptr)
    return;
  m_session.GetWorksheet()->CloseAutoCompletePopup();

  // While sbcl is stopped in its low-level debugger the user's input is an LDB
  // command, not Maxima code: send it to the process's stdin (the channel LDB
  // reads) rather than the control socket, and do not queue it for evaluation.
  if (m_session.m_inLDB) {
    EditorCell *ldbEditor = m_session.GetWorksheet()->GetActiveCell();
    // The cursor may have wandered off the answer line; the LDB command is
    // then whatever the answer cell holds.
    if (!ldbEditor)
      ldbEditor =
        m_session.GetWorksheet()->GetDocumentCellPointers().GetAnswerCell();
    if (ldbEditor) {
      const wxString cmd = ldbEditor->ToString(true);
      m_session.m_processManager->WriteToMaximaStdin(cmd);
      // Consume the input caret; LDB's reply (and its next "ldb>" prompt) will
      // arrive on stderr and open a fresh input line.
      m_session.GetWorksheet()->QuestionAnswered();
      m_session.GetWorksheet()->SetHCaret(ldbEditor->GetGroup());
    }
    return;
  }

  bool evaluating = !m_session.GetWorksheet()->GetEvaluationQueue().Empty();
  if (!evaluating)
    m_session.GetWorksheet()->FollowEvaluation(true);

  EditorCell *editor = m_session.GetWorksheet()->GetActiveCell();
  if (m_session.GetWorksheet()->QuestionPending() && m_session.GetWorksheet()->GetDocumentCellPointers().GetAnswerCell())
    editor = m_session.GetWorksheet()->GetDocumentCellPointers().GetAnswerCell();

  if (editor == nullptr) {
    GroupCell *group = nullptr;
    if (m_session.GetWorksheet()->HasCellsSelected()) {
      // More than one cell is selected
      m_session.GetWorksheet()->AddSelectionToEvaluationQueue();
    }
    else
      {
        if (m_session.GetWorksheet()->HCaretActive()) {
          group = m_session.GetWorksheet()->GetHCaret();
          if (group == nullptr)
            // If the cursor is before the 1st cell of the worksheet hcaret reads nullptr.
            group = m_session.GetWorksheet()->GetTree();
          else
            // The HCaret points to the cell before the horizontal cursor.
            group = group->GetNext();

          // Now we search for the first cell below the cursor that actually contains code.
          while ((group != nullptr) &&
                 (!((group->GetEditable() != nullptr) &&
                    (group->GetEditable()->GetType() == MC_TYPE_INPUT)) &&
                  (!m_session.GetWorksheet()->GetEvaluationQueue().IsLastInQueue(group))))
            group = group->GetNext();
        }
        if ((group != nullptr) && (group->GetEditable() != nullptr) &&
            (group->GetEditable()->GetType() == MC_TYPE_INPUT))
          editor = group->GetEditable();
      }
  }

  if (editor != nullptr) // The cursor is in an active cell
    {
      if (editor->GetType() == MC_TYPE_INPUT && (!m_session.GetConfiguration().InLispMode()))
        editor->AddEnding();
      // if active cell is part of a working group, we have a special
      // case - answering a question. Manually send answer to Maxima.
      GroupCell *cell = editor->GetGroup();
      if (m_session.GetWorksheet()->GCContainsCurrentQuestion(cell)) {
        wxString answer = editor->ToString(true);
        // Add the answer to the current working cell or update the answer
        // that is stored within it.
        cell->SetAnswer(m_session.GetWorksheet()->GetLastQuestion(), answer);
        SendMaxima(std::move(answer), true);
        // Maxima works on the statement again. Until its next prompt every
        // evaluation request is only queued -- and the question counts as
        // answered: as long as it was still pending, pressing "Evaluate" on
        // any cell sent this answer a second time instead of queuing that
        // cell. Maxima then read the repeated answer as a statement of its
        // own, whose prompt made the queue skip a statement that was never
        // sent.
        m_session.m_maximaBusy = true;
        m_session.GetWorksheet()->QuestionAnswered();
        m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::calculating);
        m_session.GetWorksheet()->SetHCaret(cell);
        m_session.GetWorksheet()->ScrollToCaret();
      } else { // normally just add to queue (and mark the cell as no more
        // containing an error message)
        m_session.GetWorksheet()->GetErrorList().Remove(cell);
        m_session.GetWorksheet()->AddCellToEvaluationQueue(cell);
      }
    } else { // no evaluate has been called on no active cell?
    m_session.GetWorksheet()->AddSelectionToEvaluationQueue();
  }
  // Inform the user about the length of the evaluation queue.
  m_session.Window().EvaluationQueueLength(m_session.GetWorksheet()->GetEvaluationQueue().Size(),
                        m_session.GetWorksheet()->GetEvaluationQueue().CommandsLeftInCell());
  TriggerEvaluation();
}

void MaximaEvaluator::TriggerEvaluation() {
  if(!m_session.GetWorksheet())
    return;
  // A tab opened in the background waits with starting its Maxima until
  // now (see WorksheetSession::m_startMaximaOnFirstEvaluation). The
  // evaluation starts once that Maxima has connected.
  if (m_session.m_startMaximaOnFirstEvaluation &&
      !m_session.GetWorksheet()->GetEvaluationQueue().Empty()) {
    m_session.m_startMaximaOnFirstEvaluation = false;
    wxLogMessage(_("Starting Maxima for this worksheet, as it now has something to evaluate"));
    m_session.m_processManager->StartMaxima();
    return;
  }
  // If evaluation is already running we don't have anything to do
  if (m_session.m_maximaBusy)
    {
      wxLogMessage(_("Not triggering evaluation as maxima is still busy!"));
      return;
    }

  // While we wait for an answer we cannot send new commands.
  if (m_session.GetWorksheet()->QuestionPending())
    {
      wxLogMessage(_("Not triggering evaluation as maxima still asks a question!"));
      return;
    }

  // If we aren't connected yet this function will be triggered as soon as
  // maxima connects to wxMaxima
  if (!m_session.m_client || (!m_session.m_client->IsConnected()))
    {
      wxLogMessage(_("Not triggering evaluation as there is no working maxima process"));
      return;
    }

  // Maxima is connected. Let's test if the evaluation queue is empty.
  GroupCell *const tmp = m_session.GetWorksheet()->GetEvaluationQueue().GetCell();
  if (!tmp) {
    wxLogMessage(_("Evaluation ended, since evaluation queue is empty."));
    // Maxima is no more busy.
    if (m_session.m_maximaError)
      m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::maximaerror);
    else
      m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::waiting);
    // Inform the user that the evaluation queue length now is 0.
    m_session.Window().EvaluationQueueLength(0);
    // Now we want to start to display things immediately again
    m_session.m_fastResponseTimer.Stop();
    // The cell from the last evaluation might still be shown in it's
    // "evaluating" state so let's refresh the console to update the display of
    // this.
    m_session.GetWorksheet()->RequestRedraw();

    // If the window isn't active we can inform the user that maxima in the
    // meantime has finished working.
    if ((m_session.GetConfiguration().NotifyIfIdle()) && (m_session.GetWorksheet()->GetTree() != nullptr))
      m_session.GetWorksheet()->SetNotification(_("Maxima has finished calculating."));

    if (m_session.m_configCommands != wxEmptyString)
      SendMaxima(m_session.m_configCommands, false, true);
    m_session.m_configCommands.Clear();
    QueryVariableValue();
    return; // empty queue
  }

  // Until Maxima has proven it is the process we started (see
  // MaximaResponseReader::ReadSuppressedOutput()), whatever is at the other
  // end of the socket might be somebody else on this machine who connected
  // first; the user's cells mustn't go there. Authentication triggers the
  // evaluation again.
  if (!m_session.m_maximaAuthenticated) {
    wxLogMessage(_("Not triggering evaluation as Maxima hasn't authenticated yet"));
    m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::waitingForAuth);
    return;
  }

  // GH #2196: the cell that just became current has different text now than
  // when it was queued -- the signature of a statement being silently
  // dropped (seen once, from a batch startup race that has since been
  // fixed; kept as a guard, see EvaluationQueue::AddTokens()). Only treated as a hard
  // error in --batch mode: there, nothing legitimate could have changed a
  // not-yet-reached queued cell's text (no interactive user to edit it), so
  // a mismatch there can only be this bug. In interactive use the same
  // mismatch is ordinary and expected -- a user editing a cell before its
  // turn comes up -- so it is intentionally not checked there; whatever the
  // cell now reads is simply what gets evaluated, same as always.
  if (m_session.m_exitAfterEval &&
      m_session.GetWorksheet()->GetEvaluationQueue().HasIntegrityFailure()) {
    auto &evaluationQueue = m_session.GetWorksheet()->GetEvaluationQueue();
    m_session.GetWorksheet()->GetErrorList().Add(tmp);
    m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::maximaerror);
    auto cell = std::make_unique<TextCell>(
        tmp, &m_session.GetConfiguration(),
        _("Refusing to evaluate cell: its text changed between being "
          "queued and being evaluated (see GH #2196).\nQueued as: ") +
            evaluationQueue.GetIntegrityFailureEnqueuedText() +
            _("\nNow reads: ") +
            evaluationQueue.GetIntegrityFailureCurrentText() + wxS("\n"));
    cell->SetType(MC_TYPE_ERROR);
    tmp->SetOutput(std::move(cell));
    evaluationQueue.Clear();
    m_session.GetWorksheet()->SetWorkingGroup(nullptr);
    m_session.GetWorksheet()->RequestRedraw();
    AbortOnError();
    return;
  }

  // Add a semicolon at the end of the cell, if needed.
  if (tmp->AddEnding())
    m_session.GetWorksheet()->GetEvaluationQueue().AddEnding();

  // Display the evaluation queue's status.
  m_session.Window().EvaluationQueueLength(m_session.GetWorksheet()->GetEvaluationQueue().Size(),
                        m_session.GetWorksheet()->GetEvaluationQueue().CommandsLeftInCell());


  // Maxima is connected, not asking a question and the queue contains an item.

  // From now on we look every second if we got some output from a crashing
  // maxima: Is maxima is working correctly the stdout and stderr descriptors we
  // poll don't offer any data.
  m_session.m_responseReader->ReadStdErr();
  m_session.m_maximaStdoutPollTimer.StartOnce(MAXIMAPOLLMSECS);

  if (m_session.GetWorksheet()->GetEvaluationQueue().m_workingGroupChanged) {
    // Clear the monitor that shows the xml representation of the output of the
    // current maxima command.
    m_session.Window().XmlInspectorClear();

    // If the cell's output that we are about to remove contains the currently
    // selected cells we undo the selection.
    if (m_session.GetWorksheet()->GetSelectionStart()) {
      if (m_session.GetWorksheet()->GetSelectionStart()->GetGroup() == tmp)
        m_session.GetWorksheet()->ClearSelection();
    }
    if (m_session.GetWorksheet()->GetSelectionEnd()) {
      if (m_session.GetWorksheet()->GetSelectionEnd()->GetGroup() == tmp)
        m_session.GetWorksheet()->ClearSelection();
    }
    // Removing the old output pulls everything below this cell up, the cursor
    // too if the user is reading or typing further down.
    m_session.GetWorksheet()->KeepCursorStillOnScreen();
    tmp->RemoveOutput();
    // The errors the last evaluation found may be fixed now.
    if (tmp->GetEditable())
      tmp->GetEditable()->ClearErrorMarks();
    m_session.GetWorksheet()->RequestRecalculation(tmp);
    // Only from this cell on: if it is below the view nothing visible changed.
    m_session.GetWorksheet()->RequestRedraw(tmp);
  }
  wxString text = m_session.GetWorksheet()->GetEvaluationQueue().GetCommand();
  m_session.m_commandIndex = m_session.GetWorksheet()->GetEvaluationQueue().GetIndex();
  StartCommand(m_session.GetWorksheet()->GetEvaluationQueue().GetCommandStart());
  if ((text != wxEmptyString) && (text != wxS(";")) && (text != wxS("$"))) {
    std::size_t index;
    // Validate the SINGLE command we are about to send, in the lisp/maxima mode
    // that is current now - NOT the whole cell. A cell that switches to lisp mode
    // (to_lisp() ... (to-maxima)) contains lisp forms whose "$" would look like a
    // maxima statement terminator sitting inside an open "(" if the whole cell
    // were checked in maxima mode, giving a false "un-closed parenthesis" error.
    // Each command is already tokenized in its own mode by the evaluation queue.
    wxString parenthesisError =
      m_session.Window().GetUnmatchedParenthesisState(text, index);
    if (parenthesisError.IsEmpty()) {
      if (m_session.GetWorksheet()->FollowEvaluation()) {
        m_session.GetWorksheet()->SetSelection(tmp);
        if (!m_session.GetWorksheet()->GetWorkingGroup()) {
          m_session.GetWorksheet()->SetHCaret(tmp);
          m_session.GetWorksheet()->ScrollToCaret();
        }
      }

      m_session.GetWorksheet()->SetWorkingGroup(tmp);
      // Highlight the statement that is about to be evaluated. The mark
      // disappears by itself once the working group is reset.
      if (tmp->GetEditable() && (m_commandStart >= 0) &&
          (m_session.m_commandIndex > m_commandStart))
        m_session.GetWorksheet()->GetDocumentCellPointers().SetEvaluatingStatement(
          tmp->GetEditable(), static_cast<std::size_t>(m_commandStart),
          static_cast<std::size_t>(m_session.m_commandIndex),
          tmp->GetEditable()->GetValue());
      tmp->GetPrompt()->SetValue(m_session.m_lastPrompt);
      tmp->ResetSize();

      wxLogMessage(_("Sending a new command to Maxima."));
      // Freshly computed right before every command, not just cached in
      // ConfigChanged(): the worksheet may have been resized, or its font
      // size changed, since the last cell was evaluated.
      m_session.m_configCommands += LinelConfigCommand();
      // Tell Maxima which cell these commands come from, so that a
      // background job started by them can name this cell when its output
      // eventually arrives -- by which time this cell will no longer be the
      // current one. No-op (an empty string) whenever Maxima already knows.
      m_session.m_configCommands += CellIdConfigCommand(tmp);
      // Only send the config commands if they are not blank: an all-whitespace
      // (or empty) send results in a bare newline being transmitted, which a
      // normal maxima prompt ignores - but the maxima debugger prompt (dbm:N)
      // interprets an empty line as "repeat the last command", which e.g.
      // makes ":h" followed by ":continue" show the help text twice.
      if (!MaximaProtocol::CommandIsBlank(m_session.m_configCommands))
        SendMaxima(m_session.m_configCommands);
      SendMaxima(text, true);
      // Starts the "how long has Maxima been working on this specific
      // command" clock the MCP evaluation_status tool reports -- right here,
      // not any earlier, since this is the moment the command actually
      // leaves for Maxima (see EvaluationQueue::MarkCommandSent()'s own
      // comment for why it isn't started when the command is merely
      // tokenized).
      m_session.GetWorksheet()->GetEvaluationQueue().MarkCommandSent();
      m_session.m_maximaBusy = true;
      // Now that we have sent a command we need to query all variable values
      // anew
      m_session.m_varNamesToQuery = m_session.Window().WatchedVariableNames();
      // And the gui is interested in a few variable names
      m_session.m_readMaximaVariables = true;
      m_session.m_configCommands.Clear();

      m_session.Window().EvaluationQueueLength(
                            m_session.GetWorksheet()->GetEvaluationQueue().Size(),
                            m_session.GetWorksheet()->GetEvaluationQueue().CommandsLeftInCell());

      text.Trim(false);
      if (!m_session.m_hasEvaluatedCells) {
        if (text.StartsWith(wxS(":lisp")))
          m_session.Window().StatusText(_("A \":lisp\" as the first command might fail to "
                       "send a \"finished\" signal."));
      }

      // Mark the current maxima process as "no more in its initial condition".
      m_session.m_hasEvaluatedCells = true;
    } else {
      // Manually mark the current cell as the one that has caused an error.
      m_session.GetWorksheet()->GetErrorList().Add(tmp);
      // Inform the status bar about the error
      m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::maximaerror);
      // Inform the user about the error (which automatically causes the
      // worksheet to the cell we marked as erroneous a few seconds ago.
      auto cell =
        std::make_unique<TextCell>(tmp, &m_session.GetConfiguration(),
                                   _("Refusing to send cell to maxima: ") +
                                   parenthesisError + wxS("\n"));
      cell->SetType(MC_TYPE_ERROR);
      // Appended, so the output of the cell's earlier statements stays.
      tmp->AppendOutput(std::move(cell));
      m_session.GetWorksheet()->RequestRecalculation(tmp);
      m_session.GetWorksheet()->SetWorkingGroup(nullptr);
      // index counts the characters of the command, which needn't start
      // where the cell does (GH #289): convert it to a position in the cell.
      const wxString cellText = tmp->GetEditable()->ToString(true);
      const long statementEnd = m_session.m_commandIndex;
      const long errorPos = EvaluationQueue::CommandPositionInCell(
        cellText, m_commandStart, statementEnd, index,
        &m_session.GetConfiguration());
      if ((m_commandStart >= 0) && (statementEnd > m_commandStart)) {
        tmp->GetEditable()->AddErrorStatement(
          static_cast<std::size_t>(m_commandStart),
          static_cast<std::size_t>(statementEnd));
        // The token the check stopped at.
        if (errorPos > m_commandStart)
          tmp->GetEditable()->AddErrorSpot(static_cast<std::size_t>(errorPos - 1),
                                           static_cast<std::size_t>(errorPos));
      }
      tmp->GetEditable()->SetCaretPosition(errorPos);
      tmp->GetEditable()->SetErrorIndex((m_session.m_commandIndex = errorPos) - 1);

      if (m_session.GetWorksheet()->FollowEvaluation())
        m_session.GetWorksheet()->SetSelection(nullptr);

      m_session.GetWorksheet()->SetWorkingGroup(nullptr);
      m_session.GetWorksheet()->RequestRedraw();
      // AbortOnError() empties the evaluation queue if that is what the user
      // wants. If it isn't, only the command that can't be sent is skipped.
      if (!AbortOnError()) {
        m_session.m_outputCellsFromCurrentCommand = 0;
        m_session.GetWorksheet()->GetEvaluationQueue().RemoveFirst();
        TriggerEvaluation();
      }
      m_session.GetWorksheet()->SetActiveCell(tmp->GetEditable());
    }
  } else {
    wxLogMessage(_("Empty command => re-triggering evaluation"));
    m_session.m_outputCellsFromCurrentCommand = 0;
    m_session.GetWorksheet()->GetEvaluationQueue().RemoveFirst();
    TriggerEvaluation();
  }
}

void MaximaEvaluator::StartCommand(long start) {
  m_commandStart = start;
  m_commandOutput.Clear();
  m_errorGroup = nullptr;
  m_errorSpotMarked = false;
}

void MaximaEvaluator::AddCommandOutput(const wxString &text) {
  // Bounded, should a command print a lot: the start of the output is
  // where an error message would be.
  if (m_commandOutput.Length() < 100000)
    m_commandOutput += text;
}

void MaximaEvaluator::MarkErrorStatement(GroupCell *cell) {
  if ((cell == nullptr) || (cell->GetEditable() == nullptr))
    return;
  if (cell != m_session.GetWorksheet()->GetWorkingGroup())
    return;
  if (m_errorGroup.get() == cell)
    return;
  const long end = m_session.m_commandIndex;
  if ((m_commandStart < 0) || (end <= m_commandStart))
    return;
  m_errorGroup = cell;
  cell->GetEditable()->AddErrorStatement(static_cast<std::size_t>(m_commandStart),
                                         static_cast<std::size_t>(end));
  MarkSyntaxErrorSpot();
  m_session.GetWorksheet()->RequestRedraw(cell);
}

void MaximaEvaluator::MarkSyntaxErrorSpot() {
  if (m_errorSpotMarked || !m_errorGroup)
    return;
  EditorCell *editor = m_errorGroup->GetEditable();
  if (editor == nullptr)
    return;
  const long end = m_session.m_commandIndex;
  const auto spot = wxm::LocateSyntaxError(
    m_commandOutput, editor->ToString(true),
    wxm::TextRange{static_cast<std::size_t>(m_commandStart),
                   static_cast<std::size_t>(end)});
  if (!spot)
    return;
  m_errorSpotMarked = true;
  editor->AddErrorSpot(spot->start, spot->end);

  // Move the cursor from the end of the statement to the error -- but only
  // if it is still where the error handling put it: the user may have moved
  // it since.
  if (editor->ErrorIndexSet())
    editor->SetErrorIndex(spot->start);
  else if ((m_session.GetWorksheet()->GetActiveCell() == editor) &&
           (editor->GetCaretPosition() == static_cast<std::size_t>(end - 1))) {
    editor->SetCaretPosition(spot->start);
    m_session.GetWorksheet()->ScrollToCaret();
  }
  m_session.GetWorksheet()->RequestRedraw(m_errorGroup.get());
}

wxString MaximaEvaluator::CellIdConfigCommand(GroupCell *cell) {
  if (!cell)
    return wxEmptyString;

  // Same reason LinelConfigCommand() right above skips it: ":lisp-quiet"
  // is a Maxima top-level reader escape, not a Lisp reader macro, and
  // to_lisp()'s raw Lisp REPL chokes on the leading ":" -- corrupting the
  // rest of the exchange. Confirmed the hard way: adding this command
  // without the guard reproduced lisp_mode.wxm's failure exactly
  // ("incorrect syntax: Illegal use of delimiter then", the next Lisp form
  // having been mangled).
  //
  // Deliberately checked BEFORE m_lastSentCellId is touched below, so that
  // skipping here doesn't record the id as sent: it has to go out again
  // once evaluation returns to plain Maxima commands, and a background job
  // started from a Lisp-mode cell simply inherits the id of the last cell
  // that could announce itself -- which is the closest thing to correct
  // that is available while Maxima cannot be told anything at all.
  if (m_session.GetConfiguration().InLispMode())
    return wxEmptyString;

  // Cell::GetUUID() is lazy: a cell that has never been asked for one has
  // none. Forcing it here means every cell wxMaxima evaluates ends up with
  // a UUID that gets written out on the next save -- the same, already
  // accepted, side effect the MCP tools have (see McpTools' own note), and
  // unavoidable if an output is ever to name its cell.
  if (cell->GetUUID().IsEmpty())
    cell->GenerateUUID();

  // Only when it changes: a cell containing several statements sends each
  // of them separately, and they all belong to the same cell.
  if (cell->GetUUID() == m_lastSentCellId)
    return wxEmptyString;
  m_lastSentCellId = cell->GetUUID();

  // A UUID we made contains nothing that needs escaping, but this one may
  // have been read from the worksheet file, which can say anything.
  return wxS(":lisp-quiet (setq *wx-cell-id* ") +
    wxm::LispStringExpression(m_lastSentCellId) + wxS(")\n");
}

wxString MaximaEvaluator::LinelConfigCommand() const {
  // ":lisp-quiet" is a Maxima top-level reader escape, not a Lisp reader
  // macro: to_lisp()'s raw Lisp REPL doesn't understand a leading ":" at
  // all and chokes on it ("incorrect syntax: : is not a prefix operator"),
  // corrupting the rest of the exchange - confirmed live via lisp_mode.wxm.
  // Skip it while wxMaxima believes Maxima is in that raw Lisp mode; the
  // worksheet's width hasn't gone stale in the meantime, so it will simply
  // be sent again once evaluation returns to plain Maxima commands.
  if (m_session.GetConfiguration().InLispMode())
    return wxEmptyString;
  return wxString::Format(wxS(":lisp-quiet (setq $linel %ld)\n"),
                          m_session.GetConfiguration().GetAsciiArtColumns());
}

void MaximaEvaluator::SetupVariables() {
  wxLogMessage(_("Sending maxima the info how to express 2d maths as XML"));
  if (m_session.m_exitAfterEval) {
    SendMaxima(":lisp-quiet (defvar *wx-defer-queries* t)\n");
  }
  wxMathML wxmathml(&m_session.GetConfiguration());
  SendMaxima(wxmathml.GetCmd());

#if defined(__WXOSX__)
  // The path goes into a Lisp string, so a quote or backslash in it has to be
  // escaped. It used to be inserted raw (the escaped copy was never used), and
  // a later pass turned every backslash into a slash, so a gnuplot path
  // containing a quote produced a broken :lisp-quiet form.
  if (wxFileExists(m_session.m_gnuplotcommand)) {
    SendMaxima(wxS("\n:lisp-quiet (setf $gnuplot_command ") +
               wxm::LispStringExpression(m_session.m_gnuplotcommand) + wxS(")\n"));
    wxLogMessage(_("Setting gnuplot_binary to %s"),
                 m_session.m_gnuplotcommand);
  }
#endif

  SendMaxima(m_session.GetConfiguration().MaximaHelpFormatCommand());
  // Ask a Lisp that has threads to open a second connection we can interrupt
  // it through; see MaximaInterruptChannel. Guarded by fboundp, since
  // --wxmathml-lisp may load an older wxMathML.lisp that doesn't define it.
  //
  // The channel's token is deliberately not part of this command: Maxima
  // reads it from MAXIMA_AUTH_CODE itself. This is sent to whoever connected
  // to our server, before we know that it is the Maxima we started -- an
  // impostor that got the token here could replay it as <wxxml-key> and
  // pass for Maxima. ignore-errors: an older wxMathML.lisp's version wants
  // the token as a third argument.
  SendMaxima(wxString::Format(
               ":lisp-quiet (when (fboundp 'wx-open-interrupt-channel) "
               "(ignore-errors (wx-open-interrupt-channel \"127.0.0.1\" %i)))",
               m_session.m_port));
  wxString wxmaximaversion_lisp(WXMAXIMA_VERSION);

#ifdef __WXMSW__
  wxmaximaversion_lisp += "_MSW";
#endif
#ifdef __WXMOTIF__
  wxmaximaversion_lisp += "_MOTIF";
#endif
#ifdef __WXDFB__
  wxmaximaversion_lisp += "_DIRECTFB";
#endif
#ifdef __WXUNIVERSAL__
  wxmaximaversion_lisp += "_WXUNIVERSAL";
#endif
#ifdef __WXOSX__
  wxmaximaversion_lisp += "_MAC";
#endif

#ifdef __WXGTK__
#ifdef __WXGTK3__
  wxmaximaversion_lisp += "_GTK3";
#else
#ifdef __WXGTK2__
  wxmaximaversion_lisp += "_GTK2";
#else
  wxmaximaversion_lisp += "_GTKX";
#endif
#endif
#endif

  wxmaximaversion_lisp.Replace("\\", "\\\\");
  wxmaximaversion_lisp.Replace("\"", "\\\"");
  wxLogMessage(_("Updating maxima's configuration"));
  SendMaxima(wxString(wxS(":lisp-quiet (setq $wxmaximaversion \"")) +
             wxString(wxmaximaversion_lisp) +
             wxS("\") ($put \'$wxmaxima (read-wxmaxima-version \"" +
                 wxString(wxmaximaversion_lisp) +
                 wxS("\") '$version) (setq $wxwidgetsversion \"")) +
             wxString(wxVERSION_STRING) +
             wxS("\")   (if (boundp '$maxima_frontend_version) (setq "
                 "$maxima_frontend_version \"" +
                 wxmaximaversion_lisp +
                 "\")) (ignore-errors (setf (symbol-value "
                 "'*lisp-quiet-suppressed-prompt*) \"" +
                 m_session.m_promptPrefix + "(%i1)" + m_session.m_promptSuffix + "\"))\n"));
  wxLogMessage(_("Setting prompt and help format"));
  SendMaxima(wxS(":lisp-quiet (setf *prompt-suffix* \"") +
             m_session.m_promptSuffix + wxS("\") (setf *prompt-prefix* \"") +
             m_session.m_promptPrefix +
             wxS("\") (setf $in_netmath nil) (setf $show_openplot t) ") +
             wxS("\n"));

  m_session.Window().ConfigChanged();
}
