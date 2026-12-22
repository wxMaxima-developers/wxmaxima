// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C) 2009      Ziga Lenarcic <zigalenarcic@users.sourceforge.net>
//            (C) 2012      Doug Ilijev <doug.ilijev@gmail.com>
//            (C) 2015-2018 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file defines the class EvaluationQueue

  This queue contains all code cells that still have to be passed to maxima.
*/

#include "EvaluationQueue.h"
#include "MaximaTokenizer.h"
#include <algorithm>

namespace {
//! The position behind the "|"- or "\""-delimited text that starts at pos.
std::size_t SkipLispQuoted(const wxString &text, std::size_t pos) {
  const wxUniChar delimiter = text[pos];
  for (++pos; pos < text.Length(); ++pos) {
    if (text[pos] == wxS('\\'))
      ++pos;
    else if (text[pos] == delimiter)
      return pos + 1;
  }
  return text.Length();
}

//! Skips whitespace and comments: "; ..." and the nestable "#| ... |#".
std::size_t SkipLispWhitespace(const wxString &text, std::size_t pos) {
  const std::size_t len = text.Length();
  while (pos < len) {
    if (wxIsspace(text[pos]))
      ++pos;
    else if (text[pos] == wxS(';')) {
      while ((pos < len) && (text[pos] != wxS('\n')))
        ++pos;
    } else if ((text[pos] == wxS('#')) && (pos + 1 < len) &&
               (text[pos + 1] == wxS('|'))) {
      int depth = 1;
      pos += 2;
      while ((pos < len) && (depth > 0)) {
        const wxUniChar next = (pos + 1 < len) ? text[pos + 1] : wxUniChar(' ');
        if ((text[pos] == wxS('|')) && (next == wxS('#'))) {
          --depth;
          pos += 2;
        } else if ((text[pos] == wxS('#')) && (next == wxS('|'))) {
          ++depth;
          pos += 2;
        } else
          ++pos;
      }
    } else
      break;
  }
  return std::min(pos, len);
}

/*! Where the Lisp form that starts at pos ends.

  Follows Lisp's reader as far as finding the end needs it: parentheses inside
  of strings, |symbols|, comments and character literals like "#\(" don't
  count, and what a prefix (', `, ",", ",@", "#'", "#+feature") is applied to
  belongs to the prefix's form.

  \param pos The first character of the form, see SkipLispWhitespace().
  \return The position behind the form, or the text's length if the form is
  incomplete. Always bigger than pos.
*/
std::size_t LispFormEnd(const wxString &text, std::size_t pos) {
  const std::size_t len = text.Length();
  int depth = 0;
  // How many more forms a prefix we have seen outside of any list needs.
  int formsNeeded = 1;
  while (pos < len) {
    pos = SkipLispWhitespace(text, pos);
    if (pos >= len)
      break;
    const wxUniChar c = text[pos];
    const wxUniChar next = (pos + 1 < len) ? text[pos + 1] : wxUniChar(' ');

    // Prefixes: they don't complete a form.
    if ((c == wxS('\'')) || (c == wxS('`')) || (c == wxS(','))) {
      pos += ((c == wxS(',')) && (next == wxS('@'))) ? 2 : 1;
      continue;
    }
    if ((c == wxS('#')) && (next == wxS('\''))) {
      pos += 2;
      continue;
    }
    if ((c == wxS('#')) && ((next == wxS('+')) || (next == wxS('-')))) {
      if (depth == 0)
        ++formsNeeded; // the feature and the form that depends on it
      pos += 2;
      continue;
    }

    if (c == wxS('(')) {
      ++depth;
      ++pos;
      continue;
    }
    if (c == wxS(')')) {
      ++pos;
      --depth;
    } else if (c == wxS('"'))
      pos = SkipLispQuoted(text, pos);
    else {
      // A number, a symbol, a character literal, or the "#" of a "#(...)".
      if ((c == wxS('#')) && (next == wxS('\\')))
        pos = std::min(pos + 3, len);
      while ((pos < len) && !wxIsspace(text[pos]) &&
             (wxString(wxS("()\"';`,")).Find(text[pos]) == wxNOT_FOUND)) {
        if (text[pos] == wxS('|'))
          pos = SkipLispQuoted(text, pos);
        else
          pos = std::min(pos + ((text[pos] == wxS('\\')) ? 2 : 1), len);
      }
      // "#(1 2)", "#S(...)", "#2A(...)", "#p\"...\"": what follows belongs to
      // the "#"
      if ((c == wxS('#')) && (next != wxS('\\')) && (pos < len) &&
          ((text[pos] == wxS('(')) || (text[pos] == wxS('"'))))
        continue;
    }
    if ((depth <= 0) && (--formsNeeded <= 0))
      return pos;
  }
  return len;
}
} // namespace

bool EvaluationQueue::Empty() const {
  return (m_queue.empty()) && (m_commands.empty());
}

EvaluationQueue::EvaluationQueue() {
  m_size = 0;
  m_workingGroupChanged = false;
}

void EvaluationQueue::Clear() {
  m_queue.clear();
  m_size = 0;
  m_commands.clear();
  m_pendingText.Clear();
  m_pendingConfig = nullptr;
  m_cellConsumedChars = 0;
  m_workingGroupChanged = false;
  m_integrityFailure = false;
  m_integrityFailureEnqueuedText.Clear();
  m_integrityFailureCurrentText.Clear();
  m_commandTimerRunning = false;
}

bool EvaluationQueue::IsInQueue(GroupCell *gr) const {
  return std::ranges::find_if(m_queue,
                               [gr](const QueuedCell &qc) { return qc.cell == gr; }) !=
         m_queue.end();
}

void EvaluationQueue::Remove(GroupCell *gr) {
  bool removeFirst = IsLastInQueue(gr);
  // A cell can have been queued more than once.
  std::erase_if(m_queue, [gr](const QueuedCell &qc) { return qc.cell == gr; });
  m_size = m_queue.size();
  if (removeFirst) {
    m_commands.clear();
    m_pendingText.Clear();
    m_pendingConfig = nullptr;
    m_cellConsumedChars = 0;
    if (!m_queue.empty())
      AddTokens();
  }
}

void EvaluationQueue::AddToQueue(GroupCell *gr) {
  if (gr == nullptr)
    return;

  if (gr->GetGroupType() != GC_TYPE_CODE ||
      gr->GetEditable() == nullptr) // don't add cells which can't be evaluated
    return;

  const bool wasEmpty = m_queue.empty();
  m_size++;
  // Snapshot the cell's text now, at the moment it's queued -- AddTokens()
  // re-reads it once this cell becomes current and compares the two (see
  // GH #2196 and m_integrityFailure).
  m_queue.push_back({CellPtr<GroupCell>(gr), gr->GetEditable()->ToString(true)});
  if (wasEmpty) {
    AddTokens();
    m_workingGroupChanged = true;
  }
}

/**
 * Add the tree of hidden cells to the EQ by recursively adding cells'
 * hidden branches to the EQ.
 */
void EvaluationQueue::AddHiddenTreeToQueue(const GroupCell *gr) {
  if (!gr)
    return; // caller should check, but just in case

  for (auto &cell : OnList(gr->GetHiddenTree())) {
    AddToQueue(&cell);
    AddHiddenTreeToQueue(&cell);
  }
}

void EvaluationQueue::RemoveFirst() {
  if (!m_commands.empty()) {
    m_workingGroupChanged = false;
    // The command whose elapsed time was being timed just finished (its
    // result/prompt arrived) -- MarkCommandSent() will start a fresh timer
    // once (if) the next command is actually sent.
    m_commandTimerRunning = false;
    m_commands.erase(m_commands.begin());
    // The prompt for the command we just finished may have switched lisp mode on
    // or off, so tokenize the next command of THIS cell in the mode current now.
    ProduceNextCommand();
    if (!m_commands.empty())
      return;
  }
  // The current cell is drained: advance to the next cell. A cell that turns
  // out to contain no runnable command (e.g. an input that is commented out
  // entirely) still becomes the working group for one round instead of being
  // skipped silently: the evaluator has to see it so it can remove its
  // now-stale output; it then advances past it via its empty-command path.
  if (m_queue.empty())
    return;

  m_queue.erase(m_queue.begin());
  m_size--;
  AddTokens();
  m_workingGroupChanged = true;
}

void EvaluationQueue::AddTokens() {
  m_commands.clear();
  m_pendingText.Clear();
  m_pendingConfig = nullptr;
  m_cellConsumedChars = 0;
  m_integrityFailure = false;
  m_integrityFailureEnqueuedText.Clear();
  m_integrityFailureCurrentText.Clear();
  if (m_queue.empty())
    return;
  GroupCell *const cell = m_queue.front().cell;
  if (cell == nullptr || cell->GetEditable() == nullptr)
    return;
  m_pendingConfig = cell->GetEditable()->GetConfiguration();
  m_pendingText = cell->GetEditable()->ToString(true);
  // GH #2196: the first statement of a multi-statement cell was once
  // observed to silently vanish, with nothing sent to Maxima. That turned
  // out to be the queue running one prompt ahead of Maxima after a batch
  // startup race (fixed in MaximaResponseReader::ReadFirstPrompt() and
  // wxMaxima::OnIdle(); see the wxmaxima-maxima-protocol skill). This
  // comparison stays as a cheap guard against a drop with any other cause:
  // if the cell's text now differs from what was captured when it was
  // queued, that mismatch itself is the bug signature. Recorded here regardless of caller; MaximaEvaluator decides
  // whether it matters (batch mode has no interactive user who could have
  // legitimately edited a not-yet-reached queued cell in the meantime, so
  // there a mismatch can only be this bug).
  if (m_pendingText != m_queue.front().textAtEnqueue) {
    m_integrityFailure = true;
    m_integrityFailureEnqueuedText = m_queue.front().textAtEnqueue;
    m_integrityFailureCurrentText = m_pendingText;
  }
  ProduceNextCommand();
}

void EvaluationQueue::ProduceNextCommand() {
  if (!m_commands.empty() || (m_pendingConfig == nullptr))
    return;

  // Peel one command off the front of m_pendingText, re-tokenizing in the mode
  // that is current NOW. A command ends at the first ";"/"$" (TS_CODE_ENDOFLINE)
  // or at a whole lisp form (TS_CODE_LISP). If the text ends without such a
  // boundary, whatever is left is the cell's LAST command and, when we are in
  // maxima (not lisp) mode, needs a ";" appended so maxima evaluates it instead
  // of waiting for a line ending.
  while (!m_pendingText.IsEmpty()) {
    // In lisp mode each top-level form is its OWN command: maxima's lisp REPL
    // prints a prompt after EVERY form, so bundling several forms into one send
    // would make the queue over-advance (one RemoveFirst per prompt) and desync
    // the lisp/maxima mode for the cells that follow. LispFormEnd() finds where
    // Lisp's reader would end the first of them.
    if (m_pendingConfig->InLispMode()) {
      const wxString &text = m_pendingText;
      const std::size_t len = text.Length();
      const std::size_t i = SkipLispWhitespace(text, 0);
      if (i >= len) { // only whitespace and comments left
        m_cellConsumedChars += static_cast<long>(len);
        m_pendingText.Clear();
        return;
      }
      const std::size_t j = LispFormEnd(text, i);
      wxString form = m_pendingText.SubString(i, j - 1);
      form.Trim(true).Trim(false);
      const long start = m_cellConsumedChars + static_cast<long>(i);
      const long index = m_cellConsumedChars + static_cast<long>(j);
      m_cellConsumedChars += static_cast<long>(j);
      m_pendingText = m_pendingText.Mid(j);
      if (!form.IsEmpty()) {
        m_commands.emplace_back(form, start, index);
        return;
      }
      continue;
    }

    auto tokens = MaximaTokenizer(m_pendingText, m_pendingConfig).PopTokens();
    wxString command;
    int scanned = 0;   // raw chars walked so far (incl. skipped comments)
    int consumed = 0;  // raw chars this command takes out of m_pendingText
    // Where in m_pendingText the command's first visible character is. Only
    // used to tell which part of the cell to mark if Maxima reports an error
    // (GH #289), so comments and whitespace in front don't count.
    long firstChar = -1;
    bool haveBoundary = false;

    for (auto const &tok : tokens) {
      const TextStyle itemStyle = tok.GetTextStyle();
      wxString itemText = tok.GetText();
      itemText.Replace(wxS("\u00a0"), " ");
      if ((firstChar < 0) && (itemStyle != TS_CODE_COMMENT)) {
        for (size_t k = 0; k < itemText.Length(); k++)
          if (!wxIsspace(itemText[k])) {
            firstChar = scanned + static_cast<long>(k);
            break;
          }
      }
      scanned += itemText.Length();
      if (itemStyle != TS_CODE_COMMENT)
        command += itemText;

      if (itemStyle == TS_CODE_LISP) {
        wxString trimmed = command;
        trimmed.Trim(true).Trim(false);
        if (!trimmed.IsEmpty()) {
          consumed = scanned;
          haveBoundary = true;
          break;
        }
        command.Clear();
        firstChar = -1;
        continue;
      }
      if (itemStyle == TS_CODE_ENDOFLINE) {
        wxString stripped = command;
        stripped.Replace(wxS(";"), wxEmptyString);
        stripped.Replace(wxS("$"), wxEmptyString);
        stripped.Trim(true).Trim(false);
        if (!stripped.IsEmpty()) {
          consumed = scanned;
          haveBoundary = true;
          break;
        }
        command.Clear();
        firstChar = -1;
        continue;
      }
    }

    if (!haveBoundary) {
      // Reached the end of the cell without a terminator.
      consumed = scanned;
      wxString stripped = command;
      stripped.Replace(wxS(";"), wxEmptyString);
      stripped.Replace(wxS("$"), wxEmptyString);
      stripped.Trim(true).Trim(false);
      if (stripped.IsEmpty()) {
        // Only whitespace/comments were left: no more commands in this cell.
        m_cellConsumedChars += consumed;
        m_pendingText.Clear();
        return;
      }
      if (!m_pendingConfig->InLispMode()) {
        wxString trimmed = command;
        trimmed.Trim(true);
        if (!trimmed.EndsWith(wxS(";")) && !trimmed.EndsWith(wxS("$")))
          command += wxS(";");
      }
    }

    const long start = m_cellConsumedChars + std::max(firstChar, 0L);
    const long index = m_cellConsumedChars + consumed;
    m_cellConsumedChars += consumed;
    m_pendingText = m_pendingText.Mid(consumed);

    command.Trim(true);
    command.Trim(false);
    if (!command.IsEmpty()) {
      m_commands.emplace_back(command, start, index);
      return;
    }
    // command was empty (e.g. a stray ";"): loop and try the next one.
  }
}

long EvaluationQueue::CommandPositionInCell(const wxString &cellText,
                                            long start, long end,
                                            std::size_t offset,
                                            Configuration *configuration) {
  if ((start < 0) || (end < start))
    return std::max(end, 0L);
  // A lisp form is sent exactly as it is in the cell.
  if (configuration->InLispMode())
    return std::min(start + static_cast<long>(offset), end);

  // Walk the statement the way ProduceNextCommand() built the command from it:
  // comments are in the cell, but not in the command.
  long pos = start;
  const wxString statement = cellText.Mid(static_cast<std::size_t>(start),
                                          static_cast<std::size_t>(end - start));
  for (auto const &tok : MaximaTokenizer(statement, configuration).PopTokens()) {
    const std::size_t length = tok.GetText().Length();
    if (tok.GetTextStyle() != TS_CODE_COMMENT) {
      if (offset <= length)
        return std::min(pos + static_cast<long>(offset), end);
      offset -= length;
    }
    pos += static_cast<long>(length);
  }
  return end;
}

int EvaluationQueue::CommandsLeftInCell() const {
  // Best-effort progress hint (see the header): the current command plus a rough
  // count of what is still pending. The exact split depends on the future
  // lisp/maxima mode, so we count statement terminators plus any unterminated
  // tail rather than re-running the mode-sensitive tokenizer.
  int left = static_cast<int>(m_commands.size());
  bool tailHasContent = false;
  for (const wxUniChar c : m_pendingText) {
    if ((c == wxS(';')) || (c == wxS('$'))) {
      left++;
      tailHasContent = false;
    } else if (!wxIsspace(c)) {
      tailHasContent = true;
    }
  }
  if (tailHasContent)
    left++;
  return left;
}

GroupCell *EvaluationQueue::GetCell() {
  if (m_queue.empty())
    return nullptr;
  else
    return m_queue.front().cell;
}

wxString EvaluationQueue::GetCommand() {
  if (m_commands.empty())
    return {};

  const auto &retval = m_commands.front().GetString();

  m_userLabel.Clear();
  wxString userLabel;

  int colonPos = retval.find(wxS(":"));
  if (colonPos != wxNOT_FOUND && !retval.StartsWith(wxS(":lisp"))) {
    userLabel = retval.Left(colonPos);
    userLabel.Trim(true);
    userLabel.Trim(false);
    if (!userLabel.empty() &&
        (wxIsalpha(userLabel[0]) || (userLabel[0] == wxS('\\')) ||
         (userLabel[0] > 127) || (userLabel[0] == wxS('_')))) {
      for (std::size_t i = 0; i < userLabel.Length(); i++) {
        if (userLabel[i] == wxS('\\'))
          i++;
        else {
          if ((!wxIsalnum(userLabel[i])) && (userLabel[i] != '_') &&
              (userLabel[i] < 128) && (userLabel[i] != '[') &&
              (userLabel[i] != ']')) {
            userLabel.Clear();
            break;
          }
        }
      }
      m_userLabel = std::move(userLabel);
    }
  }
  return retval;
}
