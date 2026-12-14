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
  Screenshots for the manual, made by wxMaxima itself (--screenshot).
*/

#include "Screenshot.h"
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/dcclient.h>
#include <wx/dcscreen.h>
#include <wx/image.h>
#include <wx/defs.h>
#include <wx/tokenzr.h>
#include <algorithm>
#include <utility>

std::optional<wxm::ScreenshotTarget>
wxm::ParseScreenshotTarget(const wxString &text) {
  ScreenshotTarget target;
  wxString rest;
  if (text.IsEmpty() || (text == wxS("window")))
    return target;
  if (text == wxS("worksheet")) {
    target.kind = ScreenshotTarget::Kind::Worksheet;
    return target;
  }
  if (text == wxS("cells")) {
    target.kind = ScreenshotTarget::Kind::Cells;
    return target;
  }
  if (text.StartsWith(wxS("pane:"), &rest)) {
    if (rest.IsEmpty())
      return std::nullopt;
    target.kind = ScreenshotTarget::Kind::Pane;
    target.pane = rest;
    return target;
  }
  if (text.StartsWith(wxS("config:"), &rest)) {
    long page = 0;
    if (!rest.ToLong(&page) || (page < 0))
      return std::nullopt;
    target.kind = ScreenshotTarget::Kind::Config;
    target.page = static_cast<int>(page);
    return target;
  }
  return std::nullopt;
}

wxImage wxm::ScreenRect(const wxRect &rect) {
  if ((rect.GetWidth() <= 0) || (rect.GetHeight() <= 0))
    return wxImage();
  wxBitmap bitmap(rect.GetSize());
  {
    wxScreenDC screen;
    wxMemoryDC memory(bitmap);
    if (!memory.Blit(0, 0, rect.GetWidth(), rect.GetHeight(), &screen,
                     rect.GetX(), rect.GetY()))
      return wxImage();
  }
  return bitmap.ConvertToImage();
}

wxImage wxm::ClientAreaImage(wxWindow *window) {
  if (!window)
    return wxImage();
  const wxSize size = window->GetClientSize();
  if ((size.GetWidth() <= 0) || (size.GetHeight() <= 0))
    return wxImage();
  wxBitmap bitmap(size);
  {
    wxClientDC source(window);
    wxMemoryDC memory(bitmap);
    if (!memory.Blit(0, 0, size.GetWidth(), size.GetHeight(), &source, 0, 0))
      return wxImage();
  }
  return bitmap.ConvertToImage();
}

wxRect wxm::ContentRect(const wxImage &image) {
  if (!image.IsOk())
    return wxRect();
  const int width = image.GetWidth();
  const int height = image.GetHeight();
  const unsigned char red = image.GetRed(0, 0);
  const unsigned char green = image.GetGreen(0, 0);
  const unsigned char blue = image.GetBlue(0, 0);
  int left = width;
  int right = -1;
  int top = height;
  int bottom = -1;
  for (int y = 0; y < height; ++y)
    for (int x = 0; x < width; ++x)
      if ((image.GetRed(x, y) != red) || (image.GetGreen(x, y) != green) ||
          (image.GetBlue(x, y) != blue)) {
        left = std::min(left, x);
        right = std::max(right, x);
        top = std::min(top, y);
        bottom = std::max(bottom, y);
      }
  if (right < 0)
    return wxRect();
  return wxRect(left, top, right - left + 1, bottom - top + 1);
}

wxImage wxm::TrimToContent(const wxImage &image, int padding) {
  wxRect content = ContentRect(image);
  if (content.IsEmpty())
    return image;
  content.Inflate(padding);
  content.Intersect(wxRect(image.GetSize()));
  return image.GetSubImage(content);
}

bool wxm::ParseKey(const wxString &text, int &keyCode, int &modifiers) {
  modifiers = wxMOD_NONE;
  keyCode = 0;
  wxString rest = text.Lower();
  rest.Trim(true).Trim(false);
  // The key itself may be "+", so only split off what precedes a "+" that
  // isn't the last character.
  for (;;) {
    const int plus = rest.Find('+');
    if ((plus == wxNOT_FOUND) || (static_cast<std::size_t>(plus) + 1 >= rest.Length()))
      break;
    const wxString modifier = rest.Left(static_cast<std::size_t>(plus));
    if ((modifier == wxS("ctrl")) || (modifier == wxS("control")))
      modifiers |= wxMOD_CONTROL;
    else if (modifier == wxS("shift"))
      modifiers |= wxMOD_SHIFT;
    else if (modifier == wxS("alt"))
      modifiers |= wxMOD_ALT;
    else
      return false;
    rest = rest.Mid(static_cast<std::size_t>(plus) + 1);
  }
  static const struct {
    const wxStringCharType *name;
    int code;
  } names[] = {
    {wxS("return"), WXK_RETURN},  {wxS("enter"), WXK_RETURN},
    {wxS("space"), WXK_SPACE},    {wxS("tab"), WXK_TAB},
    {wxS("escape"), WXK_ESCAPE},  {wxS("esc"), WXK_ESCAPE},
    {wxS("backspace"), WXK_BACK}, {wxS("delete"), WXK_DELETE},
    {wxS("insert"), WXK_INSERT},  {wxS("up"), WXK_UP},
    {wxS("down"), WXK_DOWN},      {wxS("left"), WXK_LEFT},
    {wxS("right"), WXK_RIGHT},    {wxS("home"), WXK_HOME},
    {wxS("end"), WXK_END},        {wxS("pageup"), WXK_PAGEUP},
    {wxS("pagedown"), WXK_PAGEDOWN}};
  for (const auto &name : names)
    if (rest == name.name) {
      keyCode = name.code;
      return true;
    }
  long function = 0;
  if (rest.StartsWith(wxS("f")) && (rest.Length() > 1) &&
      rest.Mid(1).ToLong(&function) && (function >= 1) && (function <= 12)) {
    keyCode = WXK_F1 + static_cast<int>(function) - 1;
    return true;
  }
  // A single character. Letters as upper case, as key codes are.
  if ((rest.Length() == 1) && (rest[0] < 128) && wxIsprint(rest[0])) {
    keyCode = static_cast<int>(wxToupper(rest[0]));
    return true;
  }
  return false;
}

std::optional<wxm::AnimationStep> wxm::ParseAnimationStep(const wxString &text) {
  AnimationStep step;
  wxString rest;
  if (text.StartsWith(wxS("type:"), &rest)) {
    if (rest.IsEmpty())
      return std::nullopt;
    step.kind = AnimationStep::Kind::Type;
    step.text = std::move(rest);
    return step;
  }
  if (text.StartsWith(wxS("key:"), &rest)) {
    step.kind = AnimationStep::Kind::Key;
    if (!ParseKey(rest, step.keyCode, step.modifiers))
      return std::nullopt;
    return step;
  }
  if (text.Strip(wxString::both) == wxS("wait")) {
    step.kind = AnimationStep::Kind::Wait;
    return step;
  }
  if (text.StartsWith(wxS("pause:"), &rest)) {
    long ms = 0;
    if (!rest.ToLong(&ms) || (ms < 0) || (ms > 60000))
      return std::nullopt;
    step.kind = AnimationStep::Kind::Pause;
    step.ms = static_cast<int>(ms);
    return step;
  }
  return std::nullopt;
}

namespace {
//! Reads a frame time in milliseconds; keeps value if there is none.
void ReadMs(const wxConfigBase &config, const wxString &key, int &value) {
  long ms = 0;
  if (config.Read(key, &ms) && (ms >= 0) && (ms <= 60000))
    value = static_cast<int>(ms);
}
} // namespace

std::optional<wxm::ScreenshotScene>
wxm::ReadScreenshotScene(const wxConfigBase &config, wxString *error) {
  ScreenshotScene scene;
  const auto target =
    ParseScreenshotTarget(config.Read(wxS("Screenshot/show"), wxEmptyString));
  if (!target)
    return std::nullopt;
  scene.target = *target;
  wxString sidebars;
  if (config.Read(wxS("Screenshot/sidebars"), &sidebars)) {
    scene.setSidebars = true;
    wxStringTokenizer names(sidebars, wxS(","));
    while (names.HasMoreTokens()) {
      wxString name = names.GetNextToken();
      name.Trim(true).Trim(false);
      if (!name.IsEmpty())
        scene.sidebars.Add(name);
    }
  }
  long sidebarWidth = 0;
  if (config.Read(wxS("Screenshot/sidebarWidth"), &sidebarWidth) &&
      (sidebarWidth > 0))
    scene.sidebarWidth = static_cast<int>(sidebarWidth);
  long width = -1;
  long height = -1;
  config.Read(wxS("Screenshot/width"), &width);
  config.Read(wxS("Screenshot/height"), &height);
  if ((width > 0) && (height > 0))
    scene.size = wxSize(static_cast<int>(width), static_cast<int>(height));

  if (config.HasGroup(wxS("Animation"))) {
    ScreenshotAnimation animation;
    for (int i = 1;; ++i) {
      wxString text;
      const wxString key = wxString::Format(wxS("Animation/step%i"), i);
      if (!config.Read(key, &text))
        break;
      const auto step = ParseAnimationStep(text);
      if (!step) {
        if (error)
          *error = wxString::Format(wxS("%s: \"%s\" is no step."), key, std::move(text));
        return std::nullopt;
      }
      animation.steps.push_back(*step);
    }
    ReadMs(config, wxS("Animation/typingMs"), animation.typingMs);
    ReadMs(config, wxS("Animation/stepMs"), animation.stepMs);
    ReadMs(config, wxS("Animation/firstMs"), animation.firstMs);
    ReadMs(config, wxS("Animation/lastMs"), animation.lastMs);
    // Frames are read from the worksheet's client area, see
    // ClientAreaImage().
    if ((scene.target.kind != ScreenshotTarget::Kind::Worksheet) &&
        (scene.target.kind != ScreenshotTarget::Kind::Cells)) {
      if (error)
        *error = wxS("An animation needs show=worksheet or show=cells.");
      return std::nullopt;
    }
    scene.animation = std::move(animation);
  }
  return scene;
}
