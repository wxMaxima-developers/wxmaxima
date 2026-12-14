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
  Implements FontRenderabilityCache: which chars can each font render?
*/

#include "FontRenderabilityCache.h"
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/image.h>
#include <wx/log.h>
#include <algorithm>

bool FontRenderabilityCache::FontRendersChar(wxUniChar ch, const wxFont &font) {
  wxString fontName = font.GetNativeFontInfoDesc();
  fontName.Replace("/", "_");
  if (m_renderableChars[fontName].Contains(ch))
    return true;
  if (m_nonRenderableChars[fontName].Contains(ch))
    return false;

  const GlyphProbe::Rendering character = m_probe.Render(wxString(ch), font);
  bool retval =
    (character != m_probe.Reference(wxEmptyString, font)) &&
    (character != m_probe.Reference(wxString(wxS('\1')), font)) &&
    (character != m_probe.Reference(wxString(L'\uF299'), font)) &&
    (character != m_probe.Reference(wxString(L'\uF000'), font));
  if (!retval)
    wxLogMessage(wxS("Char '%s' seems not to be displayed."), wxString(ch));

  if (retval)
    m_renderableChars[fontName] += ch;
  else
    m_nonRenderableChars[fontName] += ch;

  return retval;
}

void FontRenderabilityCache::ClearValues() {
  for (auto &i : m_renderableChars)
    i.second.Clear();
  for (auto &i : m_nonRenderableChars)
    i.second.Clear();
}

void FontRenderabilityCache::ReadFrom(wxConfigBase *config) {
  wxString str;
  long dummy;
  config->SetPath("/renderability/good");
  bool bCont = config->GetFirstEntry(str, dummy);
  while (bCont) {
    wxString chars;
    config->Read(str, &chars);
    m_renderableChars[str] = chars;
    bCont = config->GetNextEntry(str, dummy);
  }
  config->SetPath("/renderability/bad");
  bCont = config->GetFirstEntry(str, dummy);
  while (bCont) {
    wxString chars;
    config->Read(str, &chars);
    m_nonRenderableChars[str] = std::move(chars);
    bCont = config->GetNextEntry(str, dummy);
  }
  config->SetPath("/");
}

void FontRenderabilityCache::WriteTo(wxConfigBase *config) const {
  for (const auto &[fontName, chars] : m_renderableChars)
    config->Write(wxS("renderability/good/") + fontName, chars);
  for (const auto &[fontName, chars] : m_nonRenderableChars)
    config->Write(wxS("renderability/bad/") + fontName, chars);
}

GlyphProbe::Rendering GlyphProbe::Render(const wxString &text,
                                         const wxFont &font) {
  // Big enough for one glyph of this font, with room around it: what matters
  // is only whether any pixel differs. A 200x200 bitmap, as used until
  // 2026-12, made each probe rasterize and convert 40000 pixels.
  wxMemoryDC dc;
  dc.SetFont(font);
  const int charHeight = std::max(dc.GetCharHeight(), 8);
  const int side = 3 * charHeight;
  wxBitmap bitmap(wxSize(side, side), wxBITMAP_SCREEN_DEPTH);
  dc.SelectObject(bitmap);
  dc.SetBackground(*wxWHITE_BRUSH);
  dc.Clear();
  dc.SetTextForeground(*wxBLACK);
  if (!text.IsEmpty())
    dc.DrawText(text, charHeight, charHeight);
  dc.SelectObject(wxNullBitmap);
  const wxImage image = bitmap.ConvertToImage();
  Rendering rendering;
  if (image.IsOk())
    rendering.assign(image.GetData(),
                     image.GetData() + 3 * static_cast<std::size_t>(image.GetWidth()) *
                     static_cast<std::size_t>(image.GetHeight()));
  return rendering;
}

const GlyphProbe::Rendering &GlyphProbe::Reference(const wxString &text,
                                                   const wxFont &font) {
  const wxString key = font.GetNativeFontInfoDesc() + wxS('\n') + text;
  const auto known = m_references.find(key);
  if (known != m_references.end())
    return known->second;
  return m_references.emplace(key, Render(text, font)).first->second;
}
