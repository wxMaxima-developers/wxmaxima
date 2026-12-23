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
  The cache of measured text sizes, see TextExtentCache.h.
*/

#include "TextExtentCache.h"

#include <wx/dc.h>
#include <wx/hashmap.h>
#include <functional>

namespace wxm {

namespace {
//! Mixes one more value into a hash (the boost::hash_combine recipe)
void CombineTextExtentHash(std::size_t &seed, std::size_t value) {
  seed ^= value + 0x9e3779b97f4a7c15ULL + (seed << 6) + (seed >> 2);
}

std::size_t TextExtentKeyHash(const TextExtentCache::FontKey &font,
                              const wxString &text,
                              const TextExtentCache::Context &context) {
  std::size_t seed = wxStringHash()(text);
  // The face is the same for almost every text: its size and weight are
  // what tell most fonts apart.
  CombineTextExtentHash(seed, std::hash<double>()(font.pointSize));
  CombineTextExtentHash(seed, std::hash<int>()(font.weight));
  CombineTextExtentHash(seed, std::hash<int>()(font.style));
  // The context only tells measurements of the same font and text apart,
  // which is rare; its cheapest distinguishing parts are enough here.
  CombineTextExtentHash(seed, std::hash<bool>()(context.paper));
  CombineTextExtentHash(seed, std::hash<const void *>()(context.dcClass));
  CombineTextExtentHash(seed, std::hash<double>()(context.zoom));
  return seed;
}

bool TextExtentKeysEqual(const TextExtentCache::FontKey &fontA, const wxString &textA,
                         const TextExtentCache::Context &contextA,
                         const TextExtentCache::FontKey &fontB,
                         const wxString &textB, const TextExtentCache::Context &contextB) {
  return (textA == textB) && (fontA == fontB) && (contextA == contextB);
}
} // namespace

TextExtentFontKey TextExtentFontKey::Of(const wxFont &font) {
  TextExtentFontKey key;
  key.face = font.GetFaceName();
  key.pointSize = font.GetFractionalPointSize();
  key.weight = font.GetNumericWeight();
  key.style = font.GetStyle();
  key.family = font.GetFamily();
  key.encoding = font.GetEncoding();
  key.underlined = font.GetUnderlined();
  key.strikethrough = font.GetStrikethrough();
#ifdef __WXMSW__
  // There a font is adjusted to the resolution of the window it is used in,
  // which changes its size in pixels but not in points. Elsewhere asking for
  // the pixel size would measure the font on a screen DC each time.
  key.pixelHeight = font.GetPixelSize().GetHeight();
#endif
  return key;
}

TextExtentCache::Context TextExtentCache::Context::ForScreen(const wxDC &dc) {
  return ForScreen(dc, dc.GetPPI(), dc.GetContentScaleFactor());
}

TextExtentCache::Context TextExtentCache::Context::ForScreen(const wxDC &dc,
                                                             wxSize ppi,
                                                             double contentScale) {
  Context context;
  context.paper = false;
  context.dcClass = dc.GetClassInfo();
  context.ppi = ppi;
  dc.GetUserScale(&context.userScaleX, &context.userScaleY);
  dc.GetLogicalScale(&context.logicalScaleX, &context.logicalScaleY);
  context.contentScale = contentScale;
  return context;
}

TextExtentCache::Context TextExtentCache::Context::ForPaper(double zoom,
                                                            double pageScale,
                                                            long layoutDpi) {
  Context context;
  context.paper = true;
  context.zoom = zoom;
  context.pageScale = pageScale;
  context.layoutDpi = layoutDpi;
  return context;
}

const TextExtentCache::FontKey &TextExtentCache::KeyOf(const wxFont &font) const {
  for (const auto &[recent, key] : m_recentFonts)
    if (recent.GetRefData() == font.GetRefData())
      return key;
  auto &slot = m_recentFonts.at(m_nextRecentFont);
  m_nextRecentFont = (m_nextRecentFont + 1) % RecentFonts;
  slot = {font, FontKey::Of(font)};
  return slot.second;
}

TextExtentCache &TextExtentCache::operator=(const TextExtentCache &other) {
  if (this != &other)
    Clear();
  return *this;
}

std::size_t TextExtentCache::KeyHash::operator()(const Key &key) const {
  return TextExtentKeyHash(key.font, key.text, key.context);
}

std::size_t TextExtentCache::KeyHash::operator()(const Probe &probe) const {
  return TextExtentKeyHash(probe.font, probe.text, probe.context);
}

bool TextExtentCache::KeyEqual::operator()(const Key &a, const Key &b) const {
  return TextExtentKeysEqual(a.font, a.text, a.context, b.font, b.text, b.context);
}

bool TextExtentCache::KeyEqual::operator()(const Probe &a, const Key &b) const {
  return TextExtentKeysEqual(a.font, a.text, a.context, b.font, b.text, b.context);
}

bool TextExtentCache::KeyEqual::operator()(const Key &a, const Probe &b) const {
  return TextExtentKeysEqual(a.font, a.text, a.context, b.font, b.text, b.context);
}

std::optional<TextExtentCache::Extent>
TextExtentCache::Find(const wxFont &font, const wxString &text,
                      const Context &context) const {
  if (!font.IsOk())
    return std::nullopt;
  const std::lock_guard<std::mutex> lock(m_mutex);
  const auto found = m_extents.find(Probe{KeyOf(font), text, context});
  if (found == m_extents.end()) {
    ++m_misses;
    return std::nullopt;
  }
  ++m_hits;
  return found->second;
}

void TextExtentCache::Insert(const wxFont &font, const wxString &text,
                             const Context &context, const Extent &extent) {
  if (!font.IsOk())
    return;
  const std::lock_guard<std::mutex> lock(m_mutex);
  if (m_extents.size() >= MaxEntries)
    m_extents.clear();
  m_extents.insert_or_assign(Key{KeyOf(font), text, context}, extent);
}

void TextExtentCache::Clear() {
  const std::lock_guard<std::mutex> lock(m_mutex);
  m_extents.clear();
  m_recentFonts = {};
}

std::size_t TextExtentCache::Size() const {
  const std::lock_guard<std::mutex> lock(m_mutex);
  return m_extents.size();
}

std::uint64_t TextExtentCache::Hits() const {
  const std::lock_guard<std::mutex> lock(m_mutex);
  return m_hits;
}

std::uint64_t TextExtentCache::Misses() const {
  const std::lock_guard<std::mutex> lock(m_mutex);
  return m_misses;
}

} // namespace wxm
