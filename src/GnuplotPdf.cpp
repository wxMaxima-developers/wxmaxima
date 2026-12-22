// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2026 The wxMaxima developers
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
//  Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA  02111-1307  USA
//
//  SPDX-License-Identifier: GPL-2.0+

/*! \file
  Re-renders a plot as a vector PDF from its gnuplot script; see GnuplotPdf.h.
*/

#include "GnuplotPdf.h"

#include <utility>
#include <vector>
#include <wx/filename.h>
#include <wx/regex.h>
#include <wx/ffile.h>
#include <wx/tokenzr.h>
#include <wx/utils.h>
#include <wx/wfstream.h>
#include <wx/txtstrm.h>
#ifndef __WXMSW__
#include <cerrno>
#include <csignal>
#include <fcntl.h>
#include <spawn.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>
#include <wx/stopwatch.h>

// POSIX leaves declaring this to the program.
extern char **environ;
#endif

namespace {
//! Splits a line of gnuplot commands at the semicolons outside quotes
std::vector<wxString> SplitStatements(const wxString &line) {
  std::vector<wxString> statements;
  wxString current;
  wxUniChar quote = 0;
  for (auto it = line.begin(); it != line.end(); ++it) {
    const wxUniChar ch = *it;
    if (quote != 0) {
      current += ch;
      // In double quotes a backslash escapes the next character.
      if ((ch == wxS('\\')) && (quote == wxS('"'))) {
        auto next = it;
        ++next;
        if (next != line.end()) {
          current += *next;
          it = next;
        }
      } else if (ch == quote)
        quote = 0;
      continue;
    }
    if ((ch == wxS('"')) || (ch == wxS('\''))) {
      quote = ch;
      current += ch;
    } else if (ch == wxS(';')) {
      statements.push_back(current);
      current.Clear();
    } else
      current += ch;
  }
  statements.push_back(std::move(current));
  return statements;
}

//! Whether a gnuplot statement selects a terminal
bool SelectsTerminal(const wxString &statement) {
  static const wxRegEx terminal(wxS("^[[:space:]]*set[[:space:]]+term[a-z]*([[:space:]]|$)"));
  return terminal.Matches(statement);
}

//! Whether a gnuplot statement sets or unsets the output file
bool SelectsOutput(const wxString &statement) {
  // "set o" and "set ou" would be ambiguous (origin, offsets), so gnuplot
  // needs at least "set out".
  static const wxRegEx output(wxS("^[[:space:]]*(un)?set[[:space:]]+out[a-z]*([[:space:]]|$)"));
  return output.Matches(statement);
}

//! A gnuplot string with the file name, in single quotes (no escapes there)
wxString GnuplotFileName(wxString file) {
  // gnuplot accepts forward slashes on every platform, and in single quotes
  // a backslash would be taken literally anyway, but a quote can't occur.
  file.Replace(wxS("\\"), wxS("/"));
  file.Replace(wxS("'"), wxS("''"));
  return wxS("'") + file + wxS("'");
}

/*! Runs gnuplot on this script and waits for it, without processing events

  No events are processed so that the worksheet being exported can't change
  under the export. Returns true if gnuplot has succeeded.
*/
bool RunGnuplot(const wxString &gnuplot, const wxString &script, int timeoutSeconds) {
  const wxCharBuffer commandBuffer = gnuplot.mb_str();
  const wxCharBuffer scriptBuffer = script.mb_str();
  std::vector<char *> argv{const_cast<char *>(commandBuffer.data()),
                           const_cast<char *>(scriptBuffer.data()), nullptr};
#ifdef __WXMSW__
  wxUnusedVar(timeoutSeconds);
  return wxExecute(argv.data(), wxEXEC_BLOCK | wxEXEC_HIDE_CONSOLE) == 0;
#else
  // Not wxExecute(): with wxEXEC_BLOCK it waits forever for a script that
  // doesn't end. It also never returns under ThreadSanitizer, which holds back
  // the signal wxWidgets waits for.
  posix_spawn_file_actions_t actions;
  if (posix_spawn_file_actions_init(&actions) != 0)
    return false;
  // A "pause -1" waits for a key otherwise.
  posix_spawn_file_actions_addopen(&actions, STDIN_FILENO, "/dev/null", O_RDONLY, 0);
  pid_t pid = 0;
  const int error =
    posix_spawnp(&pid, argv.front(), &actions, nullptr, argv.data(), environ);
  posix_spawn_file_actions_destroy(&actions);
  if (error != 0)
    return false;

  const wxStopWatch elapsed;
  int status = 0;
  while (true) {
    const pid_t ended = waitpid(pid, &status, WNOHANG);
    if (ended == pid)
      return WIFEXITED(status) && (WEXITSTATUS(status) == 0);
    if ((ended < 0) && (errno != EINTR))
      return false;
    if (elapsed.Time() > timeoutSeconds * 1000L) {
      kill(pid, SIGKILL);
      while ((waitpid(pid, &status, 0) < 0) && (errno == EINTR)) {
      }
      return false;
    }
    wxMilliSleep(5);
  }
#endif
}
} // namespace

wxString wxm::GnuplotPdfScript(const wxString &script, const wxString &pdfFile) {
  static const wxRegEx sizeRegex(
    wxS("[[:space:]]size[[:space:]]+([0-9.]+)[[:space:]]*(cm|in)?[[:space:]]*,"
        "[[:space:]]*([0-9.]+)[[:space:]]*(cm|in)?"));
  static const wxRegEx fontRegex(
    wxS("[[:space:]](font[[:space:]]+(\"[^\"]*\"|'[^']*'))"));
  static const wxRegEx fontscaleRegex(
    wxS("[[:space:]](fontscale[[:space:]]+[0-9.]+)"));

  wxString size;
  wxString font;
  wxString fontscale;
  wxString body;
  wxStringTokenizer lines(script, wxS("\n"), wxTOKEN_RET_EMPTY_ALL);
  while (lines.HasMoreTokens()) {
    wxString line = lines.GetNextToken();
    line.Replace(wxS("\r"), wxEmptyString);
    wxString kept;
    for (const auto &statement : SplitStatements(line)) {
      if (SelectsTerminal(statement)) {
        if (sizeRegex.Matches(statement)) {
          const wxString width = sizeRegex.GetMatch(statement, 1);
          const wxString height = sizeRegex.GetMatch(statement, 3);
          const wxString unit = sizeRegex.GetMatch(statement, 2);
          if (!unit.IsEmpty())
            size = width + unit + wxS(",") + height + unit;
          else {
            // Pixels: the cairo terminals draw text at 72 dpi.
            double w = 0;
            double h = 0;
            if (width.ToCDouble(&w) && height.ToCDouble(&h) && (w > 0) && (h > 0))
              size = wxString::FromCDouble(w / 72.0, 3) + wxS("in,") +
                wxString::FromCDouble(h / 72.0, 3) + wxS("in");
          }
          font.Clear();
          fontscale.Clear();
          if (fontRegex.Matches(statement))
            font = fontRegex.GetMatch(statement, 1);
          if (fontscaleRegex.Matches(statement))
            fontscale = fontscaleRegex.GetMatch(statement, 1);
        }
        continue;
      }
      if (SelectsOutput(statement))
        continue;
      if (!kept.IsEmpty())
        kept += wxS(";");
      kept += statement;
    }
    body += kept + wxS("\n");
  }

  wxString terminal = wxS("set terminal pdfcairo enhanced");
  if (!font.IsEmpty())
    terminal += wxS(" ") + font;
  if (!fontscale.IsEmpty())
    terminal += wxS(" ") + fontscale;
  if (!size.IsEmpty())
    terminal += wxS(" size ") + size;
  // The terminal and output come first: "reset" leaves both alone.
  return terminal + wxS("\nset output ") + GnuplotFileName(pdfFile) +
    wxS("\n") + body + wxS("unset output\n");
}

bool wxm::RenderGnuplotPdf(const wxString &gnuplot, const wxString &scriptFile,
                           const wxString &pdfFile, int timeoutSeconds) {
  wxString command = gnuplot;
  // The command may be quoted for a shell, which wxExecute's argv isn't.
  if ((command.Length() > 1) &&
      (((command.StartsWith(wxS("\""))) && command.EndsWith(wxS("\""))) ||
       ((command.StartsWith(wxS("'"))) && command.EndsWith(wxS("'")))))
    command = command.Mid(1, command.Length() - 2);
  if (command.IsEmpty() || !wxFileExists(scriptFile))
    return false;

  wxString script;
  {
    wxFFile file(scriptFile, wxS("rb"));
    if (!file.IsOpened() || !file.ReadAll(&script, wxConvUTF8))
      return false;
  }

  const wxString pdfScript = wxFileName::CreateTempFileName(wxS("wxmaxima_gnuplot_pdf_"));
  if (pdfScript.IsEmpty())
    return false;
  {
    wxFileOutputStream output(pdfScript);
    if (!output.IsOk()) {
      wxRemoveFile(pdfScript);
      return false;
    }
    wxTextOutputStream textOut(output);
    textOut << GnuplotPdfScript(script, pdfFile);
    textOut.Flush();
  }

  const bool succeeded = RunGnuplot(command, pdfScript, timeoutSeconds);
  wxRemoveFile(pdfScript);

  if (!succeeded || !wxFileExists(pdfFile) ||
      (wxFileName::GetSize(pdfFile) == 0)) {
    if (wxFileExists(pdfFile))
      wxRemoveFile(pdfFile);
    return false;
  }
  return true;
}
