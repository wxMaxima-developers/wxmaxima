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
//  You should have received a copy of the GNU General Public License
//  along with this program; if not, write to the Free Software
//  Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA
//
//  SPDX-License-Identifier: GPL-2.0+

/*! \file
  Records an animated screenshot; see ScreenshotRecorder.h.
*/

#include "ScreenshotRecorder.h"
#include <wx/log.h>
#include <wx/uiaction.h>
#include <array>
#include <utility>

namespace {
//! How long the program gets to react to a key before the frame is taken
constexpr int keySettleMs = 300;
//! How often a "wait" step asks whether the program is idle
constexpr int pollMs = 100;
//! A "wait" step gives up after this many polls (two minutes)
constexpr int maxPolls = 1200;
} // namespace

wxm::ScreenshotRecorder::ScreenshotRecorder(ScreenshotAnimation animation,
                                            Capture capture, IsIdle isIdle,
                                            Hold hold, Done done)
  : m_animation(std::move(animation)), m_capture(std::move(capture)),
    m_isIdle(std::move(isIdle)), m_hold(std::move(hold)),
    m_done(std::move(done)), m_timer(this) {
  Bind(wxEVT_TIMER, &ScreenshotRecorder::OnTimer, this);
}

void wxm::ScreenshotRecorder::Start() {
  TakeFrame(m_animation.firstMs);
  m_step = 0;
  m_next = Next::Step;
  m_timer.StartOnce(1);
}

void wxm::ScreenshotRecorder::TakeFrame(int ms) {
  wxImage image = m_capture();
  if (!image.IsOk()) {
    wxLogMessage(wxS("Animation: could not capture a frame"));
    m_frames.clear();
    Finish();
    return;
  }
  m_frames.push_back({std::move(image), ms});
}

void wxm::ScreenshotRecorder::NextStep() {
  if (m_step >= m_animation.steps.size()) {
    Finish();
    return;
  }
  const AnimationStep &step = m_animation.steps[m_step];
  wxUIActionSimulator input;
  switch (step.kind) {
  case AnimationStep::Kind::Type:
    m_typed = 0;
    m_next = Next::TypeFrame;
    m_timer.StartOnce(1);
    return;
  case AnimationStep::Kind::Key:
    // Released once the key's frame is taken.
    if (m_hold)
      m_hold(true);
    input.Char(step.keyCode, step.modifiers);
    m_next = Next::KeyFrame;
    m_timer.StartOnce(keySettleMs);
    return;
  case AnimationStep::Kind::Wait:
    m_polls = 0;
    m_next = Next::PollIdle;
    // Give the step before the chance to have started something.
    m_timer.StartOnce(keySettleMs);
    return;
  case AnimationStep::Kind::Pause:
    if (!m_frames.empty())
      m_frames.back().delayMs += step.ms;
    ++m_step;
    m_next = Next::Step;
    m_timer.StartOnce(1);
    return;
  }
}

void wxm::ScreenshotRecorder::OnTimer(wxTimerEvent &) {
  switch (m_next) {
  case Next::Step:
    NextStep();
    return;
  case Next::TypeFrame: {
    const AnimationStep &step = m_animation.steps[m_step];
    // The frame of the character typed last time (none before the first).
    if (m_typed > 0)
      TakeFrame(m_animation.typingMs);
    if (m_frames.empty())
      return;
    if (m_typed >= step.text.Length()) {
      ++m_step;
      m_next = Next::Step;
      m_timer.StartOnce(1);
      return;
    }
    const wxChar ch = step.text[m_typed++];
    wxUIActionSimulator input;
    // Text() presses Shift for the characters that need it on a US
    // keyboard, which is how the X server's keymap is set up by Xvfb.
    const std::array<char, 2> text = {static_cast<char>(ch), '\0'};
    if ((ch >= 128) || !input.Text(text.data()))
      wxLogMessage(wxS("Animation: cannot type \"%c\""), ch);
    m_timer.StartOnce(m_animation.typingMs);
    return;
  }
  case Next::KeyFrame:
    TakeFrame(m_animation.stepMs);
    if (m_hold)
      m_hold(false);
    if (m_frames.empty())
      return;
    ++m_step;
    m_next = Next::Step;
    m_timer.StartOnce(1);
    return;
  case Next::PollIdle:
    if (!m_isIdle() && (++m_polls < maxPolls)) {
      m_timer.StartOnce(pollMs);
      return;
    }
    if (m_polls >= maxPolls)
      wxLogMessage(wxS("Animation: still busy after two minutes"));
    // Idle: give what was output a moment to be laid out and drawn.
    m_next = Next::KeyFrame;
    m_timer.StartOnce(keySettleMs);
    return;
  }
}

void wxm::ScreenshotRecorder::Finish() {
  m_timer.Stop();
  if (m_hold)
    m_hold(false);
  if (!m_frames.empty())
    m_frames.back().delayMs += m_animation.lastMs;
  if (m_done) {
    auto done = std::move(m_done);
    m_done = nullptr;
    done(std::move(m_frames));
  }
}
