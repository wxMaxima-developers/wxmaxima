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
  Records an animated screenshot: carries out a scene's [Animation] steps
  with real keyboard input and takes a frame after each of them.
*/
#ifndef WXM_SCREENSHOTRECORDER_H
#define WXM_SCREENSHOTRECORDER_H

#include "Apng.h"
#include "Screenshot.h"
#include <wx/event.h>
#include <wx/timer.h>
#include <functional>
#include <vector>

namespace wxm {

/*! Carries out an animation's steps and collects its frames

  Everything is driven by a timer, so that the program handles the
  simulated keystrokes, evaluates and redraws between two frames just as it
  would for a user: a frame is only taken once the event loop has run for a
  while (typingMs, or 300 ms after a key), and a "wait" step polls until the
  program says it is idle. Between a key and its frame Maxima's answers are
  held back (see Hold), so that a frame never depends on how fast Maxima
  was.

  The keystrokes are real X11 (or Windows/macOS) input from
  wxUIActionSimulator, not wxKeyEvents sent to a window: menu shortcuts such
  as Shift+Return only work through the toolkit's own accelerator handling,
  which a synthetic event doesn't reach.
*/
class ScreenshotRecorder : public wxEvtHandler {
public:
  //! Takes a picture of what the screenshot shows
  using Capture = std::function<wxImage()>;
  //! Says whether the program has finished what the last step started
  using IsIdle = std::function<bool()>;
  /*! Holds back (true) or lets through (false) what Maxima sends

    Held from a key until its frame is taken: Maxima's answer to a key that
    started a calculation arrives some time later, and whether it was there
    when the frame was taken depended on how fast the machine was. Held, the
    frame always shows the calculation running, and the result appears in
    the frame of the "wait" step that follows.
  */
  using Hold = std::function<void(bool hold)>;
  //! Gets the frames once the last step is done; empty if recording failed
  using Done = std::function<void(std::vector<ApngFrame> frames)>;

  ScreenshotRecorder(ScreenshotAnimation animation, Capture capture,
                     IsIdle isIdle, Hold hold, Done done);
  //! Takes the first frame and starts the steps
  void Start();

private:
  //! The next thing to do: carry out a step, or take the frame it waits for
  void OnTimer(wxTimerEvent &event);
  //! Starts the step m_step, or finishes if there is none left
  void NextStep();
  //! Takes a frame that is shown for ms milliseconds
  void TakeFrame(int ms);
  //! Hands the frames over; called once
  void Finish();

  ScreenshotAnimation m_animation;
  Capture m_capture;
  IsIdle m_isIdle;
  Hold m_hold;
  Done m_done;
  wxTimer m_timer;
  std::vector<ApngFrame> m_frames;
  //! The step being carried out
  std::size_t m_step = 0;
  //! For a "type" step: how many characters have been typed
  std::size_t m_typed = 0;
  //! What the timer does when it fires next
  enum class Next { Step, TypeFrame, KeyFrame, PollIdle };
  Next m_next = Next::Step;
  //! For a "wait" step: how many times idleness was polled
  int m_polls = 0;
};

} // namespace wxm

#endif // WXM_SCREENSHOTRECORDER_H
