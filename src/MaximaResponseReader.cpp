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
  Implements the Maxima-response handlers extracted from the wxMaxima god class.
*/

#include "MaximaResponseReader.h"
#include "StartupTimes.h"
#include "GnuplotProgram.h"
#include <wx/config.h>
#include "graphical_io/PdfExport.h"
#include "MaximaAuthLine.h"
#include "wxMaxima.h"
#include "Maxima.h"
#include "MaximaVariableUpdates.h"
#include "MaximaMenuSync.h"
#include "LdbSupport.h"
#include "MaximaProtocol.h"
#include "EventIDs.h"
#include "cells/GroupCell.h"
#include "cells/LabelCell.h"
#include <wx/sstream.h>
#include "MaximaConsole.h"
#include "StderrReport.h"
#include <functional>

void MaximaResponseReader::ReadStatusBar(const wxXmlDocument &xmldoc) {
  if(m_session.GetWorksheet())
    m_session.GetWorksheet()->SetCurrentTextCell(nullptr);
  if(!xmldoc.IsOk())
    {
      m_session.m_outputAppender->DoRawConsoleAppend(_("There was an error in the XML that should describe the status bar message.\n"
                           "Please report this as a bug to the wxMaxima project."),
                         MC_TYPE_ERROR);
      m_session.m_evaluator->AbortOnError();
    }
  else
    {
      wxXmlNode *node = xmldoc.GetRoot();
      if (node != nullptr) {
        wxXmlNode *contents = node->GetChildren();
        if (contents)
          m_session.Window().StatusText(contents->GetContent(), false);
      }
    }
}

void MaximaResponseReader::ReadWorksheetExport(const wxXmlDocument &xmldoc) {
  if (m_session.GetWorksheet())
    m_session.GetWorksheet()->SetCurrentTextCell(nullptr);
  if (!xmldoc.IsOk()) {
    m_session.m_outputAppender->DoRawConsoleAppend(
      _("There was an error in the XML describing a worksheet-export request.\n"
        "Please report this as a bug to the wxMaxima project."),
      MC_TYPE_ERROR);
    m_session.m_evaluator->AbortOnError();
    return;
  }

  wxXmlNode *const root = xmldoc.GetRoot();
  if (root == nullptr)
    return;

  wxString type = wxS("html");
  wxString file;
  wxString flavor = wxS("mathml");
  bool wxmx = false;
  wxString documentclass;
  wxString documentclassOptions;
  double scale = 0;
  bool labels = true;
  long width = 0;
  PdfExport::Options pdfOptions;
  for (wxXmlNode *child = root->GetChildren(); child != nullptr;
       child = child->GetNext()) {
    const wxString name = child->GetName();
    wxString content = child->GetNodeContent();
    content.Trim(true).Trim(false);
    if (name == wxS("type"))
      type = std::move(content);
    else if (name == wxS("file"))
      file = std::move(content);
    else if (name == wxS("option")) {
      const wxString key = child->GetAttribute(wxS("name"));
      if (key == wxS("flavor"))
        flavor = std::move(content);
      else if (key == wxS("wxmx"))
        wxmx = (content == wxS("true"));
      else if (key == wxS("documentclass"))
        documentclass = std::move(content);
      else if (key == wxS("documentclassoptions"))
        documentclassOptions = std::move(content);
      else if (key == wxS("language"))
        pdfOptions.language = content;
      else if (key == wxS("title"))
        pdfOptions.title = content;
      else if (key == wxS("paper")) {
        const wxPaperSize paper = PdfExport::PaperFromName(content);
        if (paper == wxPAPER_NONE)
          m_session.m_outputAppender->DoRawConsoleAppend(
            wxString::Format(
              _("wxworksheettopdf: unknown paper \"%s\"; using the document's "
                "page settings. Known papers: a3, a4, a5, letter, legal."),
              content),
            MC_TYPE_WARNING);
        else
          pdfOptions.paper = paper;
      }
      else if (key == wxS("scale")) {
        double value = 0;
        if (content.ToCDouble(&value) && (value > 0) && (value <= 16))
          scale = value;
        else
          m_session.m_outputAppender->DoRawConsoleAppend(
            wxString::Format(
              _("wxoutputtofile: the scale must be a number above 0 and up "
                "to 16, not \"%s\"; using the default."),
              content),
            MC_TYPE_WARNING);
      }
      else if (key == wxS("width")) {
        long value = 0;
        if (content.ToLong(&value) && (value > 0) && (value <= 20000))
          width = value;
        else
          m_session.m_outputAppender->DoRawConsoleAppend(
            wxString::Format(
              _("wxoutputtofile: the width must be a whole number of pixels "
                "from 1 to 20000, not \"%s\"; ignoring it."),
              content),
            MC_TYPE_WARNING);
      }
      else if (key == wxS("showlabels")) {
        if ((content == wxS("true")) || (content == wxS("false")))
          labels = (content == wxS("true"));
        else
          m_session.m_outputAppender->DoRawConsoleAppend(
            wxString::Format(
              _("wxoutputtofile: showlabels must be true or false, not \"%s\"; "
                "writing the labels."),
              content),
            MC_TYPE_WARNING);
      }
      else if (key == wxS("landscape"))
        pdfOptions.orientation = (content == wxS("true")) ? wxLANDSCAPE : wxPORTRAIT;
    }
  }

  if (file.IsEmpty()) {
    m_session.m_outputAppender->DoRawConsoleAppend(
      _("wxworksheettohtml/totex/topdf: no target file name was given."),
      MC_TYPE_WARNING);
    return;
  }

  if (type == wxS("html"))
    m_wxMaxima.ExportWorksheetToHtml(file, flavor, wxmx);
  else if (type == wxS("tex"))
    m_wxMaxima.ExportWorksheetToTex(file, documentclass, documentclassOptions,
                                    wxmx);
  else if (type == wxS("pdf"))
    m_wxMaxima.ExportWorksheetToPdf(file, pdfOptions);
  else if (type == wxS("output"))
    m_wxMaxima.ExportCellOutputToFile(file, scale, labels,
                                      static_cast<int>(width));
  else
    m_session.m_outputAppender->DoRawConsoleAppend(
      wxString::Format(
        _("Worksheet export of type \"%s\" is not supported yet."), type),
      MC_TYPE_WARNING);
}

void MaximaResponseReader::ReadManualTopicNames(const wxXmlDocument &xmldoc) {
  if(xmldoc.IsOk())
    {
      std::vector<wxString> topics;
      wxXmlNode *node = xmldoc.GetRoot();
      while ((node) && (node->GetName() != wxS("html-manual-keywords")))
        node = node->GetNext();

      if (node == nullptr) {
        wxLogMessage(_("No topics found in topic tag"));
      } else {
        for (wxXmlNode *entry = node->GetChildren(); entry != nullptr;
             entry = entry->GetNext())
          {
            if (entry->GetName() == wxS("keyword")) {
              wxXmlNode *topic = entry->GetChildren();
              if (topic) {
                wxLogMessage(_("Received manual topic request: %s"),
                             topic->GetContent().ToUTF8().data());
                topics.push_back(topic->GetContent());
              }
            }
          }
        if (topics.empty())
          wxLogMessage(_("No topics found in topic flag"));
        else
          {
            // Maxima's ? goes where all other help goes: the sidebar, or
            // else a browser (which can only show one of the topics).
#ifdef USE_WEBVIEW
            if (m_wxMaxima.m_configuration.InternalHelpBrowser()) {
              m_wxMaxima.m_helpPane->SelectKeywords(topics);
              // wxMaxima hides the base wxMaximaFrame::ShowPane(int, bool) overload
              // with its own ShowPane(wxCommandEvent&); qualify to reach the base
              // one (as the menu handlers do) - a bare call fails to compile in the
              // USE_WEBVIEW build.
              m_wxMaxima.wxMaximaFrame::ShowPane(EventIDs::menu_pane_help);
            } else
#endif
              m_wxMaxima.ShowMaximaHelp(topics.front());
          }
      }
    }
  else
    {
      m_session.m_outputAppender->DoRawConsoleAppend(_("There was an error in the XML that should describe the manual topics.\n"
                           "Please report this as a bug to the wxMaxima project."),
                         MC_TYPE_ERROR);
      m_session.m_evaluator->AbortOnError();
    }
}


/***
 * Checks if maxima displayed a new chunk of math
 */
void MaximaResponseReader::ReadMath(const wxXmlDocument &xml) {
  if(!m_session.GetWorksheet())
    return;

  m_session.GetWorksheet()->SetCurrentTextCell(nullptr);

  // Append everything from the "beginning of math" to the "end of math" marker
  // to the console
  if (m_wxMaxima.m_configuration.UseUserLabels()) {
    m_session.m_outputAppender->ConsoleAppend(xml, MC_TYPE_DEFAULT,
                  m_session.GetWorksheet()->GetEvaluationQueue().GetUserLabel());
  } else {
    m_session.m_outputAppender->ConsoleAppend(xml, MC_TYPE_DEFAULT);
  }
}

void MaximaResponseReader::ReadLoadSymbols(const wxXmlDocument &data) {
  if(m_session.GetWorksheet())
    m_session.GetWorksheet()->AddSymbols(data);
}

void MaximaResponseReader::ReadFirstPrompt(const wxString &data) {
  m_session.m_firstPromptBuffer += data;
  auto end = m_session.m_firstPromptBuffer.Find(m_wxMaxima.m_firstPrompt);
  if (end  == wxNOT_FOUND)
    return;

  // A Maxima that knows MAXIMA_AUTH_CODE starts with an auth= line. Check
  // it before believing anything else it sent so far, pid= included, and
  // remove it, so the secret doesn't end up in the log below.
  {
    std::string buffer(m_session.m_firstPromptBuffer.utf8_str());
    const MaximaAuthLine authLine =
      TakeMaximaAuthLine(buffer, std::string(m_session.m_maximaAuthString.utf8_str()));
    m_session.m_firstPromptBuffer = wxString::FromUTF8(buffer);
    switch (authLine) {
    case MaximaAuthLine::accepted:
      MaximaAuthenticated();
      break;
    case MaximaAuthLine::rejected:
      wxLogMessage(_("Cannot authenticate Maxima!"));
      m_session.m_firstPromptBuffer.Clear();
      DistrustMaxima();
      return;
    case MaximaAuthLine::absent:
      // A Maxima from before the auth= line: the key wxMathML.lisp prints
      // (see ReadSuppressedOutput()) is what authenticates it.
      break;
    }
    end = m_session.m_firstPromptBuffer.Find(m_wxMaxima.m_firstPrompt);
    if (end == wxNOT_FOUND)
      return;
  }

  m_session.m_bytesFromMaxima = 0;

  int start = 0;
  start = m_session.m_firstPromptBuffer.Find(wxS("Maxima "));
  if (start == wxNOT_FOUND)
    start = 0;
  m_session.m_evaluator->FirstOutput();

  m_session.m_maximaBusy = false;

  // Wait for a line maxima informs us about it's process id in.
  int s = m_session.m_firstPromptBuffer.Find(wxS("pid="));
  if (s != wxNOT_FOUND) {
    s += 4;
    int t =
        s + m_session.m_firstPromptBuffer.SubString(s, m_session.m_firstPromptBuffer.Length()).Find(wxS("\n")) - 1;

    // Read this pid
    if (s < t)
      if (!m_session.m_firstPromptBuffer.SubString(s, t).ToLong(&m_session.m_maximaPid))
        wxLogMessage(_("Cannot interpret the numeric value of pid %s"),
                     m_session.m_firstPromptBuffer.SubString(s, t));
  }

  if (m_session.m_pid > 0)
    m_wxMaxima.m_MenuBar->EnableItem(EventIDs::menu_interrupt_id, true);

  m_session.m_client->ClearFirstPrompt();
  m_session.m_first = false;
  wxm::startup::Finish(wxS("Maxima's first prompt arrived: start-up complete"));
  m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::waiting);
  m_session.m_closing = false; // when restarting maxima this is temporarily true

  wxString prompt_compact = m_session.m_firstPromptBuffer.Left(
      start + static_cast<std::size_t>(end) + m_wxMaxima.m_firstPrompt.Length() - 1);
  prompt_compact.Replace(wxS("\n"), wxS("\u21b2"));

  wxLogMessage(_("Received maxima's first prompt: %s"), prompt_compact);

  if (m_session.m_maximaPid > 0)
    wxLogMessage(_("Maxima's PID is %li"), m_session.m_maximaPid);
  else
    wxLogMessage(_("Maxima's PID is %li"), m_session.m_pid);

  m_session.m_firstPromptBuffer.Clear();

  if (m_session.m_evalOnStartup)
    // A batch run is waiting for exactly this prompt before it hands Maxima
    // the document: wxMaxima::OnIdle() declined to do so while m_first was
    // still set. That code only runs while the queue-length display flag is
    // set, and the flag is not re-armed by anything else as long as the
    // queue length stays unchanged -- so re-arm it here, or the document
    // never gets started at all.
    m_session.Window().RequestEvaluationQueueLengthDisplay();

  if (m_session.GetWorksheet() && (m_session.GetWorksheet()->GetEvaluationQueue().Empty())) {
    // Inform the user that the evaluation queue is empty.
    m_session.Window().EvaluationQueueLength(0);
    if (m_session.GetWorksheet() && (m_wxMaxima.m_configuration.GetOpenHCaret()) &&
        (m_session.GetWorksheet()->GetActiveCell() == nullptr))
      m_session.GetWorksheet()->OpenNextOrCreateCell();
  } else
    m_session.m_evaluator->TriggerEvaluation();
}

void MaximaResponseReader::ReadMiscText(const wxString &data) {
  if(!m_session.m_maximaAuthenticated)
    return;

  auto style = MC_TYPE_ASCIIMATHS;

  if (data.StartsWith(wxS("(%")))
    style = MC_TYPE_TEXT;

  if (data.IsEmpty())
    return;

  if (data == "\r")
    return;

  if (m_session.GetWorksheet() && (data.StartsWith("\n")))
    m_session.GetWorksheet()->SetCurrentTextCell(nullptr);

  // A version of the text where each line begins with non-whitespace and
  // whitespace characters are merged.
  wxString mergedWhitespace = wxS("\n");
  bool whitespace = true;
  for (const auto ch : data) {
    if ((ch == wxS(' ')) || (ch == wxS('\t'))) {
      // Merge non-newline whitespace to a space.
      if (!whitespace)
        mergedWhitespace += wxS(' ');
    } else
      mergedWhitespace += ch;

    if ((ch == wxS(' ')) || (ch == wxS('\t')) || (ch == wxS('\n')))
      whitespace = true;
    else
      whitespace = false;
  }

  if ((mergedWhitespace.Contains(wxS("\n-- an error."))) ||
      (mergedWhitespace.Contains(wxS(":incorrect syntax:"))) ||
      (mergedWhitespace.Contains(wxS("\nincorrect syntax"))) ||
      (mergedWhitespace.Contains(wxS("\nMaxima encountered a Lisp error"))) ||
      (mergedWhitespace.Contains(wxS("\nkillcontext: no such context"))) ||
      (mergedWhitespace.Contains(
                                 wxS("\ndbl:MAXIMA>>"))) || // a gcl error message
      (mergedWhitespace.Contains(
                                 wxS("\nTo enable the Lisp debugger set *debugger-hook* to "
                                     "nil."))) // a scbl error message
      )
    style = MC_TYPE_ERROR;

  if ((mergedWhitespace.StartsWith(wxS("Warning:"))) ||
      (mergedWhitespace.StartsWith(wxS("warning:"))) ||
      (mergedWhitespace.StartsWith(wxS("WARNING:"))) ||
      (mergedWhitespace.Contains(wxS("\nWarning:"))) ||
      (mergedWhitespace.Contains(wxS("\nWARNING:"))) ||
      (mergedWhitespace.Contains(wxS("\nwarning:"))) ||
      (mergedWhitespace.Contains(wxS(": Warning:"))) ||
      (mergedWhitespace.Contains(wxS(": warning:"))))
    style = MC_TYPE_WARNING;
  else {
    // Gnuplot errors differ from gnuplot warnings by not containing a
    // "warning:"
    if (m_wxMaxima.m_gnuplotErrorRegex.Matches(mergedWhitespace))
      style = MC_TYPE_ERROR;
  }

  // Add the text line to the console
  if (m_session.GetWorksheet() && (!data.empty())) {
    // A syntax error's report may arrive in several pieces, and only all of
    // them together tell where the error is (GH #289).
    m_session.m_evaluator->AddCommandOutput(data);
    // Text Maxima didn't mark as 2D ASCII-art maths may be broken into lines
    // (warnings, errors, status messages,...).
    m_session.GetWorksheet()->SetCurrentTextCell(
      m_session.m_outputAppender->ConsoleAppend(
        data, style, MaximaOutputAppender::BreakableText));
    m_session.m_evaluator->MarkSyntaxErrorSpot();
    if (style == MC_TYPE_ERROR)
      m_session.m_evaluator->AbortOnError();
  }
  if (m_session.GetWorksheet() && (data.EndsWith("\n")))
    m_session.GetWorksheet()->SetCurrentTextCell(nullptr);
}

void MaximaResponseReader::ReadSuppressedOutput(const wxString &data) {
  if(m_session.m_maximaAuthenticated)
    return;

  // Note the "!= wxNOT_FOUND": wxNOT_FOUND is -1 and therefore truthy,
  // so testing Find()'s result as a bool accepts any key.
  if(data.Find("<wxxml-key>" + m_session.m_maximaAuthString + "</wxxml-key>") != wxNOT_FOUND) {
    MaximaAuthenticated();
    // Cells the user queued while we waited for this weren't sent; see
    // MaximaEvaluator::TriggerEvaluation(). Before the first prompt
    // ReadFirstPrompt() starts them instead.
    if (!m_session.m_first && m_session.GetWorksheet() &&
        !m_session.GetWorksheet()->GetEvaluationQueue().Empty())
      m_session.m_evaluator->TriggerEvaluation();
    return;
  }

  if(data.Find("</wxxml-key>") != wxNOT_FOUND)
    wxLogMessage(_("Cannot authenticate Maxima!"));
  else
    wxLogMessage(_("Maxima didn't attempt to authenticate!"));
  DistrustMaxima();
}

void MaximaResponseReader::MaximaAuthenticated() {
  wxLogMessage(_("Maxima has authenticated!"));
  m_session.m_maximaAuthenticated = true;
}

void MaximaResponseReader::DistrustMaxima() {
  // Order matters here, twice: the discard flag must be armed BEFORE the user
  // is told about it, and the dialog must not be shown from within this event
  // handler. A modal box spins a nested event loop, so anything the untrusted
  // process sends while the box is open would be interpreted with this
  // handler still on the stack. Arming the flag first means the MaximaEvent
  // gate is already discarding by the time the (CallAfter-deferred) box
  // appears - which also keeps a second suppressOutput chunk from stacking a
  // second box.
  m_session.m_discardAllData = true;
  m_wxMaxima.CallAfter([]{
    LoggingMessageBox(
                      _("Could not make sure that we talk to the maxima we started => "
                        "discarding all data it sends."),
                      _("Warning"), wxOK | wxICON_EXCLAMATION);
  });
}

void MaximaResponseReader::ReadAsciiMath(const wxString &data) {
  if(!m_session.GetWorksheet())
    return;

  // Maxima::ProcessData only fires this event once it has a complete
  // <wxxml-asciimath>...</wxxml-asciimath> tag (see the class comment
  // there), so the whole block - however many socket reads it took to
  // arrive - is always classified and rendered as one uniform monospace
  // unit here, unlike ReadMiscText()'s per-chunk "does this text start with
  // (%" guess.
  static const wxString startTag = wxS("<wxxml-asciimath>");
  static const wxString endTag = wxS("</wxxml-asciimath>");
  wxASSERT(data.StartsWith(startTag) && data.EndsWith(endTag));
  wxString content = data.SubString(startTag.Length(),
                                    data.Length() - endTag.Length() - 1);

  m_session.GetWorksheet()->SetCurrentTextCell(nullptr);
  m_session.m_outputAppender->DoRawConsoleAppend(std::move(content), MC_TYPE_ASCIIMATHS);
}

void MaximaResponseReader::ReadAsyncOutput(const wxString &data) {
  if(!m_session.GetWorksheet())
    return;

  // Maxima::ProcessData() only fires this event once it holds a complete
  // <wxasync>...</wxasync> block, so the id and the payload always arrive
  // together however many socket reads that took.
  static const wxString startTag = wxS("<wxasync>");
  static const wxString endTag = wxS("</wxasync>");
  wxASSERT(data.StartsWith(startTag) && data.EndsWith(endTag));
  wxString content = data.SubString(startTag.Length(),
                                    data.Length() - endTag.Length() - 1);

  static const wxString idStart = wxS("<id>");
  static const wxString idEnd = wxS("</id>");
  int idEndPos = content.Find(idEnd);
  if (!content.StartsWith(idStart) || (idEndPos == wxNOT_FOUND)) {
    // Without an id there is no cell this could belong to, and guessing
    // "the current one" is exactly the wrong answer this whole mechanism
    // exists to avoid -- report it rather than misfiling it silently.
    wxLogMessage(_("Ignoring asynchronous output from Maxima that names no cell."));
    return;
  }
  wxString uuid = content.SubString(idStart.Length(), idEndPos - 1);
  wxString payload = content.Mid(idEndPos + idEnd.Length());

  GroupCell *target = m_session.GetWorksheet()->FindGroupCellByUUID(uuid);
  if (!target) {
    // Entirely expected, not an error: the cell may have been deleted, or
    // the worksheet replaced, while the background job was still running.
    // Maxima has no way of knowing that, so it is this side's job to drop
    // the output rather than to file it somewhere arbitrary.
    wxLogMessage(_("Discarding asynchronous output for a worksheet cell that "
                   "no longer exists."));
    return;
  }

  m_session.GetWorksheet()->SetCurrentTextCell(nullptr);

  // A GroupCell's first output cell is its *label* slot, not output --
  // GroupCell::AppendOutput() assigns the first cell it is ever given to
  // m_output, which GetLabel() returns and GetOutput() deliberately skips.
  // Every ordinary Maxima response begins with a "(%oN)" label, so that
  // slot is always already filled by the time real output arrives; a
  // background job's output has no label of its own, so on a cell that has
  // produced no output yet -- one ending in "$", or one whose output the
  // user cleared -- it would silently become the label and never render as
  // output at all (observed exactly that: a correct append to the correct
  // cell, and nothing on screen). Give it an empty label to occupy that
  // slot first.
  if (!target->GetLabel())
    target->AppendOutput(std::make_unique<LabelCell>(
                           target, &m_wxMaxima.m_configuration, wxEmptyString));

  // Everything below this point is the ordinary append path -- the parser,
  // InsertLine(), the recalculation -- with only the destination changed.
  // Scoped, so an early return or a parse failure inside cannot leave every
  // subsequent ordinary output routed to this cell.
  Worksheet::AsyncOutputTarget targetGuard(m_session.GetWorksheet(), target);

  wxXmlDocument xmldoc;
  wxStringInputStream xmlStream(wxS("<span>") + payload + wxS("</span>"));
  if (!xmldoc.Load(xmlStream)) {
    m_session.m_outputAppender->DoRawConsoleAppend(
      _("Asynchronous output from Maxima that could not be parsed."),
      MC_TYPE_ERROR);
    return;
  }
  m_session.m_outputAppender->ConsoleAppend(xmldoc, MC_TYPE_DEFAULT);

  // Explicitly, because nothing else will. InsertLine() only asks for a
  // redraw and an AdjustSize(); the *recalculation* of a cell that gained
  // output normally comes from that cell being the one under evaluation.
  // The whole point of a background job's output is that its cell is not
  // that cell -- so without this the output really is appended to the
  // right cell and then never laid out, which looks exactly like the
  // output having been lost (observed: the trace showed a correct append
  // to the correct cell, and the cell rendered unchanged).
  m_session.GetWorksheet()->RequestRecalculation(target);
  m_session.GetWorksheet()->RequestRedraw(target);
}

void MaximaResponseReader::ReadPrompt(const wxString &data) {
  m_session.m_evalOnStartup = false;
  if(!m_session.GetWorksheet())
    return;

  m_session.GetWorksheet()->SetCurrentTextCell(nullptr);

  // Assume we don't have a question prompt
  m_session.GetWorksheet()->QuestionPending(false);
  m_session.m_ready = true;

  wxLogMessage(_("Got a new input prompt!"));
  m_session.m_maximaBusy = false;
  m_session.m_bytesFromMaxima = 0;

  // Maxima::ProcessData only fires an XML_PROMPT event once it has a complete
  // <PROMPT>...</PROMPT> tag, so the label extraction below may rely on data
  // carrying both the prefix and the suffix. (If the invariant is ever broken
  // SubString clamps, so release builds get a garbled label, not a crash.)
  wxASSERT(data.StartsWith(m_wxMaxima.m_promptPrefix) &&
           data.EndsWith(m_wxMaxima.m_promptSuffix));
  wxString label = data.SubString(m_wxMaxima.m_promptPrefix.Length(),
                                  data.Length() - m_wxMaxima.m_promptSuffix.Length() - 1);

  // If we got a prompt our connection to maxima was successful.
  if (m_session.m_unsuccessfulConnectionAttempts > 0)
    m_session.m_unsuccessfulConnectionAttempts--;
  label.Trim(true);
  label.Trim(false);

  // Record the lisp-mode transition from this prompt BEFORE the queue is
  // advanced below. RemoveFirst() lazily tokenizes the NEXT cell, and the
  // tokenizer must already know the mode: in Maxima mode "$" ends a statement,
  // but in Lisp mode "$" is an ordinary character (e.g. the "$x" that names a
  // Maxima variable from Lisp, as in (setq $x 3)). Setting the flag only at
  // the end of this function - after RemoveFirst() had already tokenized the
  // next cell - split the first Lisp form after to_lisp() at its "$" (and,
  // symmetrically, treated the first Maxima form after (to-maxima) as one Lisp
  // blob), desyncing the REPL into a prompt flood / hang. The sbcl high-level
  // debugger "(dbm:" prompt keeps its existing handling at the end of this
  // function, so its question-vs-main-prompt classification is unchanged.
  if (label.StartsWith(wxS("MAXIMA>"))) {
    if (!m_wxMaxima.m_configuration.InLispMode())
      wxLogMessage(_("Switched to lisp mode after receiving a lisp prompt!"));
    m_wxMaxima.m_configuration.InLispMode(true);
  } else if (!label.StartsWith(wxS("(dbm:"))) {
    if (m_wxMaxima.m_configuration.InLispMode())
      wxLogMessage(_("Ended lisp mode after receiving a maxima prompt!"));
    m_wxMaxima.m_configuration.InLispMode(false);
  }

  // Is this a new main prompt (advance the evaluation queue) or a question we
  // must stop and answer? See MaximaProtocol::IsMainInputPrompt. Note the
  // debugger prompt "(dbm:N)" is always a question, so debugger commands are
  // answered rather than recorded as worksheet input.
  if (MaximaProtocol::IsMainInputPrompt(label,
                                        m_wxMaxima.m_configuration.InLispMode())) {
    // Maxima displayed a new main prompt => We don't have a question
    m_session.GetWorksheet()->QuestionAnswered();
    // And we can remove one command from the evaluation queue.
    m_session.GetWorksheet()->GetEvaluationQueue().RemoveFirst();

    m_session.m_lastPrompt = label;
    // remove the event maxima has just processed from the evaluation queue
    // if we remove a command from the evaluation queue the next output line
    // will be the first from the next command.
    m_session.m_outputCellsFromCurrentCommand = 0;
    if (m_session.GetWorksheet()->GetEvaluationQueue().Empty()) { // queue empty.
      // NOTE: exit-on-error is deliberately NOT disarmed here. The queue can
      // legitimately go empty more than once during a single, uninterrupted
      // batch run -- e.g. a cell with an auto-answered question empties the
      // queue, and only afterwards does OpenQuestionCaret()'s queued
      // menu_evaluate event refill it with the next cell. Disarming on the
      // first such transient emptying left --exit-on-error permanently
      // toothless for the rest of the file: a later, real Maxima error would
      // then call ExitAfterEval(false) instead of exiting, leaving the
      // process idling forever with nobody left to interact with it (see
      // #2183's rememberingAnswers regression -- confirmed live in gdb: by
      // the time a "the process hangs" report was traced,
      // m_exitOnErrorArmed and m_exitAfterEval had both already gone false
      // well before the point that actually hung). The real "clean batch run
      // is done" disarm point is wxMaxima::OnIdle(), which additionally
      // requires m_fileToOpen and m_evalOnStartup to have settled.
      if (m_session.m_maximaError)
        m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::maximaerror);
      else
        m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::waiting);
      // If we have selected a cell in order to show we are evaluating it
      // we should now remove this marker.
      if (m_session.GetWorksheet()->FollowEvaluation()) {
        if (m_session.GetWorksheet()->GetActiveCell())
          m_session.GetWorksheet()->GetActiveCell()->SelectNone();
        m_session.GetWorksheet()->ClearSelection();
      }
      m_session.GetWorksheet()->FollowEvaluation(false);
      // Inform the user that the evaluation queue is empty.
      m_session.Window().EvaluationQueueLength(0);
      m_session.GetWorksheet()->SetWorkingGroup(nullptr);
      m_session.GetWorksheet()->GetEvaluationQueue().RemoveFirst();
      m_session.GetWorksheet()->RequestRedraw();
      // Now that maxima is idle we can ask for the contents of its variables
      m_session.m_evaluator->QueryVariableValue();
    } else { // we don't have an empty queue
      m_session.m_ready = false;
      m_session.GetWorksheet()->RequestRedraw();
      m_session.GetWorksheet()->SetWorkingGroup(nullptr);
      m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::sending);
      m_session.m_evaluator->TriggerEvaluation();
    }

    if (m_session.GetWorksheet()->GetEvaluationQueue().Empty()) {
      if ((m_wxMaxima.m_configuration.GetOpenHCaret()) &&
          (m_session.GetWorksheet()->GetActiveCell() == nullptr))
        m_session.GetWorksheet()->OpenNextOrCreateCell();
    }
  } else { // We have a question
    m_session.GetWorksheet()->SetLastQuestion(label);
    m_session.GetWorksheet()->QuestionAnswered();
    m_session.GetWorksheet()->QuestionPending(true);
    // If the user answers a question additional output might be required even
    // if the question has been preceded by many lines.
    m_session.m_outputCellsFromCurrentCommand = 0;

    // The question label must reach the output list BEFORE OpenQuestionCaret
    // appends the answer EditorCell to the same list - the other way around
    // the answer editor shows up ABOVE the question it answers. The label's
    // tooltip depends on whether the question will be auto-answered, which
    // WillAutoAnswer() can tell without creating the answer cell.
    bool autoAnswer = m_session.GetWorksheet()->WillAutoAnswer();

    // --batch's own --help text promises "Halts on questions": with no
    // interactive user to type an answer and no scripted one to fall back on
    // (autoAnswer==false), waiting on OpenQuestionCaret()'s answer editor
    // would instead hang forever -- confirmed via gdb to be exactly the CI
    // hang in #2183 (openMacFiles/tutorial_10Minutes/testbench_simple.wxmx
    // all provoke a Maxima question deep in a large worksheet). Log clearly
    // and exit with an error status instead of stalling.
    if (m_session.m_exitAfterEval && !autoAnswer) {
      wxLogMessage(_("Batch mode: Maxima asked a question with no scripted "
                     "answer available (\"%s\"). Halting, as documented for "
                     "--batch (exit code %d)."),
                   label, static_cast<int>(wxMaxima::EXIT_UNANSWERED_QUESTION));
      wxMaxima::m_exitCode = wxMaxima::EXIT_UNANSWERED_QUESTION;
      wxm::ReportOnStderr(wxString::Format(
        _("Maxima asked a question nobody can answer in a --batch run: "
          "\"%s\". Exiting with status %d."),
        std::move(label), static_cast<int>(wxMaxima::EXIT_UNANSWERED_QUESTION)));
      // Maxima repeats an unanswered question's prompt on its own timer (see
      // #2183) -- kill it now, rather than waiting for Close()'s eventual
      // Destroy(), so those repeats can't re-enter this branch and spam the
      // log before the window actually closes. KillMaxima() sets
      // m_discardAllData, which gates out exactly that further input.
      m_session.m_processManager->KillMaxima();
      m_wxMaxima.Close();
      return;
    }

    if (!label.IsEmpty()) {
      int options = MaximaOutputAppender::AppendOpt::NewLine | MaximaOutputAppender::AppendOpt::BigSkip;
      if (!autoAnswer)
        options |= MaximaOutputAppender::AppendOpt::PromptToolTip;

      if (std::max(label.Find(m_wxMaxima.m_mathPrefix1), label.Find(m_wxMaxima.m_mathPrefix2)) >= 0)
        m_session.m_outputAppender->DoConsoleAppend(label, MC_TYPE_PROMPT, MaximaOutputAppender::AppendOpt(options));
      else
        m_session.m_outputAppender->DoRawConsoleAppend(label, MC_TYPE_PROMPT, MaximaOutputAppender::AppendOpt(options));
    }

    m_session.GetWorksheet()->OpenQuestionCaret();

    if (m_session.GetWorksheet()->ScrolledAwayFromEvaluation()) {
      if (m_session.GetWorksheet()->m_mainToolBar)
        m_session.GetWorksheet()->m_mainToolBar->EnableTool(ToolBar::tb_follow, true);
    }

    if (!autoAnswer) {
      if ((m_session.GetWorksheet()->GetWorkingGroup() == nullptr) ||
          ((m_session.GetWorksheet()->GetWorkingGroup()->m_knownAnswers.empty()) &&
           m_session.GetWorksheet()->GetWorkingGroup()->AutoAnswer()))
        m_session.GetWorksheet()->SetNotification(_("Maxima asks a question!"),
                                        wxICON_INFORMATION);
      m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::userinput);
    }
  }
  label.Trim(false);
  if (label.StartsWith(wxS("MAXIMA>")) || label.StartsWith("(dbm:")) {
    if (!m_wxMaxima.m_configuration.InLispMode()) {
      if (label.StartsWith("(dbm:"))
        wxLogMessage(_("Switched to lisp mode after receiving a lisp debug prompt!"));
      else
        wxLogMessage(_("Switched to lisp mode after receiving a lisp prompt!"));
    }
    m_wxMaxima.m_configuration.InLispMode(true);
    // Status-bar pictogram for these special REPL modes. Set it LAST so it
    // wins over the userinput / main-prompt status the branches above set for
    // this prompt; a subsequent normal "(%iN)" prompt (e.g. after :top /
    // :continue leaves the debugger, or (to-maxima) leaves Lisp mode) sets a
    // non-special status and clears it. The debugger (dbm) wins over plain
    // Lisp mode (MAXIMA>).
    if (label.StartsWith(wxS("(dbm:"))) {
      m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::debugging);
      // The calculation stopped and waits for the user, just like a
      // question does. Only raised if the window isn't active, and then
      // also shows the tray icon.
      m_session.GetWorksheet()->SetNotification(
        _("Maxima has stopped in the debugger!"), wxICON_ERROR);
    } else
      m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::lispmode);
  } else {
    if (m_wxMaxima.m_configuration.InLispMode())
      wxLogMessage(_("Ended lisp mode after receiving a maxima prompt!"));
    m_wxMaxima.m_configuration.InLispMode(false);
  }
}

void MaximaResponseReader::EnterLdbMode() {
  if (m_session.m_inLDB)
    return;
  m_session.m_inLDB = true;
  // Show the "stopped in a debugger" pictogram in the status bar.
  m_session.Window().StatusMaximaBusy(StatusBar::MaximaStatus::debugging);
  m_session.GetWorksheet()->SetNotification(
    _("Maxima has stopped in the debugger!"), wxICON_ERROR);
  wxLogMessage(_("Maxima's Lisp entered sbcl's low-level debugger (LDB)."));
  m_session.m_outputAppender->DoRawConsoleAppend(
    _("Maxima's Lisp (sbcl) has stopped in its low-level debugger (LDB). "
      "The Lisp cannot continue; you can enter LDB commands - for example "
      "\"backtrace\" for a stack trace, or \"exit\" to quit it."),
    MC_TYPE_ERROR);
}

void MaximaResponseReader::ReadStdErr() {
  // Maxima sends us its actual results over the network socket, not via its
  // stdout/stderr. But those streams are not silent after startup: in
  // particular Maxima forwards the stdout and stderr of the gnuplot process it
  // launches, so plotting errors and warnings (and the "End of animation
  // sequence" / Fontconfig / QSocketNotifier chatter filtered below) arrive
  // here. We also want to surface anything that turns up if something is
  // severely broken. Hence we keep reading and reporting both streams.

  if (m_session.m_maximaProcess == nullptr)
    return;

  if (m_session.m_maximaProcess->IsInputAvailable()) {
    wxASSERT_MSG(
                 m_session.m_maximaStdout != nullptr,
                 wxS("Bug: Trying to read from maxima but don't have an input stream"));
    if(m_session.m_maximaStdout == nullptr)
      return;
    wxTextInputStream istrm(*m_session.m_maximaStdout, wxS('\t'),
                            wxConvAuto(wxFONTENCODING_UTF8));
    wxString o = wxm::ReadWhatIsThere(istrm, *m_session.m_maximaStdout);

    wxString o_trimmed = o;
    o_trimmed.Trim();

    // sbcl prints the LDB banner on stdout when the Lisp runtime drops into
    // its low-level debugger. (Note: stdout is block-buffered, so the banner is
    // often stuck in sbcl's buffer and never reaches us - the stderr prompt
    // below is the reliable trigger. We still key on the banner when it does
    // arrive.)
    if (LdbSupport::ContainsLdbBanner(o))
      EnterLdbMode();

    o = _("Message from the stdout of Maxima: ") + o;
    if ((o_trimmed != wxEmptyString) &&
        (!o_trimmed.StartsWith("Connecting Maxima to server on port")) && (!m_session.m_first)) {
      m_session.m_outputAppender->DoRawConsoleAppend(o, MC_TYPE_DEFAULT);
      if (Maxima::GetPipeToStdErr())
        std::cerr << o;
    }
  }
  if (m_session.m_maximaProcess->IsErrorAvailable()) {
    wxASSERT_MSG(m_session.m_maximaStderr != nullptr,
                 wxS("Bug: Trying to read from maxima but don't have a error "
                     "input stream"));
    if(m_session.m_maximaStderr == nullptr)
      return;
    wxTextInputStream istrm(*m_session.m_maximaStderr, wxS('\t'),
                            wxConvAuto(wxFONTENCODING_UTF8));
    wxString o = wxm::ReadWhatIsThere(istrm, *m_session.m_maximaStderr);

    wxString o_trimmed = o;
    o_trimmed.Trim();

    // While sbcl is in LDB it writes its prompt ("ldb> ") and the output of
    // LDB commands to stderr. Show it as-is, but do NOT run it through the
    // normal error handling: AbortOnError / TriggerEvaluation drive the
    // control socket, which is dead while the Lisp is stopped in LDB.
    if (m_session.m_inLDB || LdbSupport::LooksLikeLdb(o)) {
      EnterLdbMode();
      if (o_trimmed != wxEmptyString)
        m_session.m_outputAppender->DoRawConsoleAppend(o, MC_TYPE_ERROR);
      if (Maxima::GetPipeToStdErr())
        std::cerr << o;
      // A trailing "ldb> " means LDB is waiting for a command. Give the user an
      // input line (reusing the question-answer caret); MaximaEvaluator routes
      // what they type there to Maxima's stdin while m_inLDB is set. Only open
      // one at a time - answering it clears the answer cell, and the next
      // prompt opens a fresh one.
      if (LdbSupport::EndsWithLdbPrompt(o) && m_session.GetWorksheet() &&
          !m_session.GetWorksheet()->GetDocumentCellPointers().GetAnswerCell()) {
        // Engage the full question machinery, not just the caret: without
        // QuestionPending a click into the (empty, easily deactivated) answer
        // editor is treated as an ordinary output click, and there is no way
        // to get back into it to answer the prompt.
        m_session.GetWorksheet()->QuestionPending(true);
        m_session.GetWorksheet()->OpenQuestionCaret();
        if (EditorCell *answerCell =
              m_session.GetWorksheet()->GetDocumentCellPointers().GetAnswerCell())
          m_session.GetWorksheet()->SetActiveCell(answerCell);
      }
      return;
    }

    const bool isError = wxm::ContainsErrorMessage(o);
    o = wxS("Message from maxima's stderr stream: ") + o;

    if (isError) {
      m_session.m_outputAppender->DoRawConsoleAppend(o, MC_TYPE_ERROR);
      m_session.m_evaluator->AbortOnError();
      m_session.m_evaluator->TriggerEvaluation();
      if(m_session.GetWorksheet())
        m_session.GetWorksheet()->GetErrorList().Add(m_session.GetWorksheet()->GetWorkingGroup(true));

      if (Maxima::GetPipeToStdErr())
        std::cerr << o;
    } else
      m_session.m_outputAppender->DoRawConsoleAppend(std::move(o), MC_TYPE_DEFAULT);
  }
}


void MaximaResponseReader::ReadVariables(const wxXmlDocument &xmldoc) {
  if(!xmldoc.IsOk())
    {
      m_session.m_outputAppender->DoRawConsoleAppend(_("There was an error in the XML that should describe the contents of some variables.\n"
                           "Please report this as a bug to the wxMaxima project."),
                         MC_TYPE_ERROR);
      m_session.m_evaluator->AbortOnError();
    }
  else
    {
      const std::vector<MaximaVariableUpdate> updates =
        ParseMaximaVariableUpdates(xmldoc);

      for (const MaximaVariableUpdate &update : updates) {
        if (update.m_bound) {
          if(m_session.GetWorksheet() && (m_wxMaxima.m_variablesPane))
            m_wxMaxima.m_variablesPane->VariableValue(update.m_name, update.m_value);

          // A gcl-compiled maxima reports values with a trailing newline,
          // which ended up verbatim in anything treating the value as a
          // path (most prominently: a maxima_userdir named "...\n").
          // Trim before the quote-strip so a newline after the closing
          // quote cannot defeat it, either.
          wxString value = update.m_value;
          value.Trim(true).Trim(false);
          // Undo an eventual stringdisp:true adding quoting marks to strings
          if (value.StartsWith("\"") && value.EndsWith("\""))
            value = value.SubString(1, value.Length() - 2);

          SyncMenusToMaximaVariable(m_wxMaxima.GetMenuBar(), update.m_name, value);
          auto varFunc = m_variableReadActions.find(update.m_name);
          if (varFunc != m_variableReadActions.end())
            std::invoke(varFunc->second, this, value);
        } else {
          if(m_session.GetWorksheet() && (m_wxMaxima.m_variablesPane))
            m_wxMaxima.m_variablesPane->VariableUndefined(update.m_name);
          auto varFunc = m_variableUndefinedActions.find(update.m_name);
          if (varFunc != m_variableUndefinedActions.end())
            std::invoke(varFunc->second, this);
        }
      }

      if (updates.size() > 1)
        wxLogMessage(_("Maxima sends a new set of auto-completable symbols."));
      else
        wxLogMessage(_("Maxima has sent a new variable value."));
    }
  m_session.m_evaluator->TriggerEvaluation();
  m_session.m_evaluator->QueryVariableValue();
}

void MaximaResponseReader::VariableActionSinnpiflag(const wxString &WXUNUSED(value)) {
  m_session.m_fourierLoaded = true;
}

void MaximaResponseReader::VariableActionSinnpiflagUndefined() { m_session.m_fourierLoaded = false; }

void MaximaResponseReader::VariableActionUserDir(const wxString &value) {
  Dirstructure::Get()->UserConfDir(value);
  m_wxMaxima.m_history->SetSavePlace(value);
  wxLogMessage(_("Maxima user configuration is located in directory %s"), value);
}

void MaximaResponseReader::VariableActionDisplay2d_Unicode(const wxString &value) {
 if (value == wxS("true"))
   m_wxMaxima.m_configuration.Display2d_Unicode(true);
 if (value == wxS("false"))
   m_wxMaxima.m_configuration.Display2d_Unicode(false);
 UpdateDisplayMode();
}

void MaximaResponseReader::VariableActionTempDir(const wxString &value) {
  m_session.m_maximaTempDir = value;
  wxLogMessage(_("Maxima uses temp directory %s"), value);
  if (!wxDirExists(value)) {
    // Sometimes people delete their temp dir
    // and gnuplot won't create a new one for them.
    wxMkdir(value, wxS_DIR_DEFAULT);
  }
  // Maxima's draw package (draw2d, drawdf, with_slider_draw, ...) writes
  // the temp dir's files into its gnuplot script inside single quotes, and
  // into the shell command that runs gnuplot inside double quotes, without
  // escaping either. So a temp dir under a user name like "Jay's" breaks
  // every draw plot with nothing but a cryptic gnuplot or shell syntax error,
  // after which wxMaxima can only report the image as missing (GH #1106).
  // plot2d quotes correctly, so only draw is affected. The fix belongs in
  // Maxima; until it is there, tell the user how to work around it, once
  // per directory rather than on every restart of Maxima.
  if ((value.Find('\'') != wxNOT_FOUND || value.Find('"') != wxNOT_FOUND) &&
      value != m_tempDirQuoteWarningShownFor) {
    m_tempDirQuoteWarningShownFor = value;
    m_wxMaxima.CallAfter([value]{
      LoggingMessageBox(
        wxString::Format(
          _("Maxima's temp directory, %s, contains a quote character.\n\n"
            "Plots made with Maxima's draw package (wxdraw2d, wxdraw3d, "
            "wxdrawdf, with_slider_draw, ...) cannot be created in such a "
            "directory.\n\n"
            "To work around this, set the environment variable "
            "MAXIMA_TEMPDIR to a directory whose path contains no quotes, "
            "in Edit > Configure > Maxima > Environment variables for maxima."),
          value),
        _("Warning"), wxOK | wxICON_EXCLAMATION);
    });
  }
}

void MaximaResponseReader::VariableActionAutoconfVersion(const wxString &value) {
  if(m_session.GetWorksheet())
    m_wxMaxima.m_configuration.SetMaximaVersion(value);
  wxLogMessage(_("Maxima version: %s"), value);
}
void MaximaResponseReader::VariableActionAutoconfHost(const wxString &value) {
  m_wxMaxima.m_configuration.SetMaximaArch(value);
  wxLogMessage(_("Maxima architecture: %s"), value);
}
void MaximaResponseReader::VariableActionMaximaInfodir(const wxString &value) {
  // Make sure that we get out all ".." and "~" of the path as they seem to
  // confuse the help browser logic
  wxLogMessage(_("Maxima's manual is located in directory %s"),
               value);
}

void MaximaResponseReader::VariableActionMaximaHtmldir(const wxString &value) {
  m_session.m_maximaHtmlDir = value;
  wxFileName dir(value);
  dir.MakeAbsolute();
  wxString dir_canonical = dir.GetPath();
  wxLogMessage(_("Maxima's HTML manuals are in directory %s"),
               dir_canonical);
  if(m_session.GetWorksheet())
    {
      m_session.GetWorksheet()->SetMaximaDocDir(dir_canonical);
      // Interactive-only: don't spend a background thread parsing the whole HTML
      // manual to cache its anchors during a batch run (pointless, and its
      // shutdown join wedged the multithreadtest CI run). Deferred to
      // ExitAfterEval() if/when the session turns interactive.
      if (m_wxMaxima.IsInteractive())
        m_session.GetWorksheet()->LoadHelpFileAnchors(dir_canonical,
                                            m_wxMaxima.m_configuration.GetMaximaVersion());
    }
}

void MaximaResponseReader::VariableActionGnuplotCommand(const wxString &value) {
  m_session.m_processManager->GnuplotCommandName(value);

  // A Maxima restart re-sends gnuplot_command. If it resolves to the same
  // gnuplot we already probed, its capabilities haven't changed: skip the
  // probe process. ConfigChanged() pushes the cached UsePngCairo() answer to
  // the new Maxima regardless.
  if (!m_session.m_gnuplotProbedCommand.IsEmpty() &&
      (m_session.m_gnuplotcommand == m_session.m_gnuplotProbedCommand)) {
    wxLogMessage(_("Not re-querying gnuplot's graphics drivers: same gnuplot as before."));
    return;
  }

#ifdef __WINDOWS__
  const wxString queried = m_session.m_gnuplotcommand_commandline;
#else
  const wxString queried = m_session.m_gnuplotcommand;
#endif
  // A program that isn't gnuplot runs only once the user allowed it. Asked
  // later: this runs inside the handler for Maxima's data, where no modal
  // dialog belongs.
  if (!queried.IsEmpty() && !wxm::IsKnownGnuplotProgram(queried) &&
      !wxm::GnuplotProgramApproved(wxConfig::Get(), queried)) {
    m_wxMaxima.CallAfter([this, queried] {
      // Maxima may have named another gnuplot in the meantime.
#ifdef __WINDOWS__
      const wxString current = m_session.m_gnuplotcommand_commandline;
#else
      const wxString current = m_session.m_gnuplotcommand;
#endif
      if ((current == queried) && m_session.m_processManager->MayRunGnuplot(queried))
        StartGnuplotTerminalQuery();
    });
    return;
  }
  StartGnuplotTerminalQuery();
}

void MaximaResponseReader::StartGnuplotTerminalQuery() {
  wxLogMessage(_("Querying gnuplot which graphics drivers it supports."));
  wxEnvVariableHashMap environment;
  // First, as it overwrites what already is in the map
  wxGetEnvMap(&environment);
  // gnuplot uses the PAGER variable only on un*x - and on un*x there is cat.
  environment["PAGER"] = "cat";
  environment["LINES"] = "10000";
  environment["LESS_LINES"] = "10000";
  if(!Configuration::GetMaximaLang().IsEmpty())
    environment["LANG"] = Configuration::GetMaximaLang();

  // A Maxima restart re-sends gnuplot_command, so a previous terminal query
  // may still be in flight. Detach it (it then deletes itself when its child
  // exits) instead of overwriting the pointer: its termination event would
  // otherwise be handled against the NEW process - reading the wrong streams
  // and deleting a wxProcess whose child is still running.
  if (m_session.m_gnuplotTerminalQueryProcess)
    m_session.m_gnuplotTerminalQueryProcess->Detach();
  m_session.m_gnuplotTerminalQueryProcess =
    new wxProcess(&m_wxMaxima, m_session.m_gnuplotQueryTerminalsId);
  m_session.m_gnuplotTerminalQueryProcess->Redirect();
  std::unique_ptr<wxExecuteEnv> env(new wxExecuteEnv);
  env->env = std::move(environment);
#ifdef __WINDOWS__
  // On Windows the terminal-query uses the command-line gnuplot.exe
  // (m_session.m_gnuplotcommand_commandline, populated by GnuplotCommandName) rather than
  // the possibly-GUI "wgnuplot" so the query process exits on its own instead of
  // staying around until someone closes its terminal window.
  const wxString gnuplotBinary = m_session.m_gnuplotcommand_commandline;
#else
  const wxString gnuplotBinary = m_session.m_gnuplotcommand;
#endif
  // The path is quoted: gnuplot is typically installed below
  // "C:\Program Files", and wxExecute() splits an unquoted command line at the
  // first blank -- which made the query fail and, since Windows tries
  // "C:\Program.exe" for such a line, could have run that file instead.
  // GnuplotCommandName() already quotes m_gnuplotcommand if it contains a
  // blank, so a quoted path is taken as it is.
  const wxString quotedBinary =
    (gnuplotBinary.StartsWith(wxS("\"")) || gnuplotBinary.StartsWith(wxS("'"))) ?
    gnuplotBinary : wxS("\"") + gnuplotBinary + wxS("\"");
  const wxString gnuplot_query =
    quotedBinary + wxS(" -e \"print GPVAL_TERMINALS\"");
  if (wxExecute(gnuplot_query,
                wxEXEC_ASYNC | wxEXEC_HIDE_CONSOLE | wxEXEC_MAKE_GROUP_LEADER,
                m_session.m_gnuplotTerminalQueryProcess, env.get()) < 0)
    wxLogMessage(_("Cannot start gnuplot"));
}

void MaximaResponseReader::VariableActionMaximaSharedir(const wxString &value) {
  wxString dir = value;
  dir.Trim(true);
  m_wxMaxima.m_configuration.MaximaShareDir(dir);
  wxLogMessage(_("Maxima's share files are located in directory %s"),
               dir);
  /// READ FUNCTIONS FOR AUTOCOMPLETION
  if(m_session.GetWorksheet() && m_wxMaxima.IsInteractive())
    m_session.GetWorksheet()->LoadSymbols();
}

void MaximaResponseReader::VariableActionMaximaDemodir(const wxString &value) {
  wxString dir = value;
  dir.Trim(true);
  m_wxMaxima.m_configuration.MaximaDemoDir(dir);
  wxLogMessage(_("Maxima's demo files are located in directory %s"),
               dir);
}

void MaximaResponseReader::VariableActionLispName(const wxString &value) {
  m_wxMaxima.m_configuration.SetLispType(value);
  wxLogMessage(_("Maxima was compiled using %s"), value);
}
void MaximaResponseReader::VariableActionLispVersion(const wxString &value) {
  m_wxMaxima.m_configuration.SetLispVersion(value);
  wxLogMessage(_("Lisp version: %s"), value);
}
void MaximaResponseReader::VariableActionInterruptChannelAvailable(const wxString &value) {
  // Without threads the Lisp cannot open the channel MaximaInterruptChannel
  // interrupts it through, and interrupting falls back to what the operating
  // system offers: a signal on POSIX, which works; on MS Windows only the
  // shared-memory segment GCL provides.
  if (value != wxS("true"))
    wxLogMessage(_("The Lisp Maxima runs on has no thread support: wxMaxima can "
                   "interrupt a computation only by the means the operating "
                   "system provides, which on MS Windows may fail."));
}
void MaximaResponseReader::VariableActionWxLoadFileName(const wxString &value) {
  m_wxMaxima.m_recentPackages.AddDocument(value);
  m_wxMaxima.UpdateRecentDocuments();
  wxLogMessage(_("Maxima has loaded the file %s."), value);
  m_session.m_updateAutocompletion = true;
}

void MaximaResponseReader::VariableActionEngineeringFormat(const wxString &value) {
  // The menu check mark is table-synced (MaximaMenuSync); the value is
  // additionally mirrored here so the menu handler can toggle it correctly.
  m_session.m_maximaVariable_engineeringFormat = value;
}
void MaximaResponseReader::VariableActionHtmlHelp(const wxString &value) {
  // Someone may have set output_format_for_help by hand: make whether it
  // answers on the console the preference, too. Where else help goes is
  // wxMaxima's own setting, so "html" and "frontend" both just mean "not on
  // the console" here.
  if (value == wxS("text"))
    m_wxMaxima.m_configuration.MaximaHelpInConsole(true);
  else if ((value == wxS("frontend")) || (value == wxS("html")) ||
           (value == wxS("wxmaxima")))
    m_wxMaxima.m_configuration.MaximaHelpInConsole(false);
  else
    return;
  m_wxMaxima.UpdateHelpMenuChecks();
}

void MaximaResponseReader::VariableActionDisplay2D(const wxString &value) {
  if (m_session.m_maximaVariable_display2d != value) {
    m_session.m_maximaVariable_display2d = value;
    UpdateDisplayMode();
  }
}
void MaximaResponseReader::VariableActionAltDisplay2D(const wxString &value) {
  if (m_session.m_maximaVariable_altdisplay2d != value) {
    m_session.m_maximaVariable_altdisplay2d = value;
    UpdateDisplayMode();
  }
}

void MaximaResponseReader::UpdateDisplayMode() {
  if (m_session.m_maximaVariable_display2d == wxS("false")) {
    m_wxMaxima.m_configuration.DisplayMode(Configuration::display_1dASCII);
    m_wxMaxima.m_equationTypeMenuMenu->Check(EventIDs::menu_math_as_1D_ASCII, true);
  } else {
    if (m_session.m_maximaVariable_altdisplay2d == wxS("false")) {
      if(m_wxMaxima.m_configuration.Display2d_Unicode())
        {
          m_wxMaxima.m_configuration.DisplayMode(Configuration::display_2dUNICODE);
          m_wxMaxima.m_equationTypeMenuMenu->Check(EventIDs::menu_math_as_2D_UNICODE, true);
        } else {
        m_wxMaxima.m_configuration.DisplayMode(Configuration::display_2dASCII);
        m_wxMaxima.m_equationTypeMenuMenu->Check(EventIDs::menu_math_as_2D_ASCII, true);
      }
    } else {
      m_wxMaxima.m_configuration.DisplayMode(Configuration::display_2d);
      m_wxMaxima.m_equationTypeMenuMenu->Check(EventIDs::menu_math_as_graphics, true);
    }
  }
}

void MaximaResponseReader::VariableActionOperators(const wxString &value) {
  wxXmlDocument xmldoc;
  wxString newOperators;
  wxStringInputStream xmlStream(value);
  {
    xmldoc.Load(xmlStream);
  }
  if(!xmldoc.IsOk())
    {
      m_session.m_outputAppender->DoRawConsoleAppend(_("There was an error in the XML that should contain the list of operators.\n"
                           "Please report this as a bug to the wxMaxima project."),
                         MC_TYPE_ERROR);
      m_session.m_evaluator->AbortOnError();
    }
  else
    {
      wxXmlNode *node = xmldoc.GetRoot();
      if (node != nullptr) {
        wxXmlNode *contents = node->GetChildren();
        while (contents) {
          if (contents->GetName() == wxS("operator")) {
            wxXmlNode *innernode = contents->GetChildren();
            if (innernode) {
              wxString content = innernode->GetContent();
              if ((!content.IsEmpty()) &&
                  (!m_wxMaxima.m_configuration.IsOperator(content))) {
                if ((content.at(0) > '9') || (content.at(0) < '0')) {
                  m_wxMaxima.m_configuration.AddMaximaOperator(content);
                  if (!newOperators.IsEmpty())
                    newOperators += wxS(", ");
                  newOperators += content;
                }
              }
            }
          }
          contents = contents->GetNext();
        }
        if (!newOperators.IsEmpty()) {
          wxLogMessage(_("New maxima Operators detected: %s"), newOperators);
          if(m_session.GetWorksheet())
            m_session.GetWorksheet()->RequestRecalculation();
        }
      }
    }
}

void MaximaResponseReader::ReadAddVariables(const wxXmlDocument &xmldoc) {
  wxLogMessage(_("Maxima sends us a new set of variables for the watch list."));
  if(!xmldoc.IsOk())
    {
      m_session.m_outputAppender->DoRawConsoleAppend(_("There was an error in the XML that should contain a list of watch variables.\n"
                           "Please report this as a bug to the wxMaxima project."),
                         MC_TYPE_ERROR);
      m_session.m_evaluator->AbortOnError();
    }
  else
    {
      for (const wxString &name : ParseWatchVariableAdditions(xmldoc)) {
        if(m_session.GetWorksheet() && (m_wxMaxima.m_variablesPane))
          m_wxMaxima.m_variablesPane->AddWatch(name);
      }
  }
}


// The variable-action dispatch tables. Static: they map a Maxima variable name
// to the handler above and never change once populated, so one copy is shared
// by every wxMaxima frame.
MaximaResponseReader::VarReadFunctionHash
  MaximaResponseReader::m_variableReadActions;
MaximaResponseReader::VarUndefinedFunctionHash
  MaximaResponseReader::m_variableUndefinedActions;

void MaximaResponseReader::RegisterVariableActions() {
  // Variables whose value only toggles menu check marks are not listed here:
  // they are handled by the declarative table in MaximaMenuSync.cpp.
  if (m_variableReadActions.empty()) {
    m_variableReadActions[wxS("display2d_unicode")] =
      &MaximaResponseReader::VariableActionDisplay2d_Unicode;
    m_variableReadActions[wxS("maxima_userdir")] =
      &MaximaResponseReader::VariableActionUserDir;
    m_variableReadActions[wxS("sinnpiflag")] =
      &MaximaResponseReader::VariableActionSinnpiflag;
    m_variableReadActions[wxS("maxima_tempdir")] =
      &MaximaResponseReader::VariableActionTempDir;
    m_variableReadActions[wxS("*autoconf-version*")] =
      &MaximaResponseReader::VariableActionAutoconfVersion;
    m_variableReadActions[wxS("*autoconf-host*")] =
      &MaximaResponseReader::VariableActionAutoconfHost;
    m_variableReadActions[wxS("*maxima-infodir*")] =
      &MaximaResponseReader::VariableActionMaximaInfodir;
    m_variableReadActions[wxS("*maxima-htmldir*")] =
      &MaximaResponseReader::VariableActionMaximaHtmldir;
    m_variableReadActions[wxS("gnuplot_command")] =
      &MaximaResponseReader::VariableActionGnuplotCommand;
    m_variableReadActions[wxS("*maxima-sharedir*")] =
      &MaximaResponseReader::VariableActionMaximaSharedir;
    m_variableReadActions[wxS("*maxima-demodir*")] =
      &MaximaResponseReader::VariableActionMaximaDemodir;
    m_variableReadActions[wxS("*lisp-name*")] =
      &MaximaResponseReader::VariableActionLispName;
    m_variableReadActions[wxS("*lisp-version*")] =
      &MaximaResponseReader::VariableActionLispVersion;
    m_variableReadActions[wxS("*wx-interrupt-channel-available*")] =
      &MaximaResponseReader::VariableActionInterruptChannelAvailable;
    m_variableReadActions[wxS("*wx-load-file-name*")] =
      &MaximaResponseReader::VariableActionWxLoadFileName;
    m_variableReadActions[wxS("output_format_for_help")] =
      &MaximaResponseReader::VariableActionHtmlHelp;
    m_variableReadActions[wxS("engineering_format_floats")] =
      &MaximaResponseReader::VariableActionEngineeringFormat;
    m_variableReadActions[wxS("display2d")] =
      &MaximaResponseReader::VariableActionDisplay2D;
    m_variableReadActions[wxS("*alt-display2d*")] =
      &MaximaResponseReader::VariableActionAltDisplay2D;
    m_variableReadActions[wxS("*maxima-operators*")] =
      &MaximaResponseReader::VariableActionOperators;
  }

  if (m_variableUndefinedActions.empty()) {
    m_variableUndefinedActions[wxS("sinnpiflag")] =
      &MaximaResponseReader::VariableActionSinnpiflagUndefined;
  }
}
