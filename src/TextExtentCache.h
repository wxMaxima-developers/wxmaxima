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
  A cache of measured text sizes, shared by all cells of a worksheet.

  Measuring a string (wxDC::GetTextExtent(), which on GTK is a Pango layout)
  was more than half of the time it took to lay out a large maths output:
  every new TextCell measured its "+", "*", "x" or "15" again, although the
  cell next to it had just measured the very same string in the very same
  font. A TextCell only caches its own sizes, which doesn't help a cell that
  was just created -- and freshly parsed output consists of nothing else.
*/

#ifndef WXM_TEXTEXTENTCACHE_H
#define WXM_TEXTEXTENTCACHE_H

#include <wx/font.h>
#include <wx/gdicmn.h>
#include <wx/string.h>
#include <array>
#include <cstddef>
#include <cstdint>
#include <mutex>
#include <optional>
#include <utility>
#include <unordered_map>

class wxDC;
class wxClassInfo;

namespace wxm {

//! What tells fonts apart for measuring, see TextExtentCache
struct TextExtentFontKey
{
  wxString face;
  double pointSize = 0;
  int weight = 0;
  int style = 0;
  int family = 0;
  int encoding = 0;
  bool underlined = false;
  bool strikethrough = false;
  //! MS Windows only: the font's height in pixels; zero elsewhere
  int pixelHeight = 0;
  bool operator==(const TextExtentFontKey &o) const = default;
  //! The key of a font that is ok
  static TextExtentFontKey Of(const wxFont &font);
};

/*! Remembers the size of each (font, text, measuring context) measured.

  **What makes a hit correct**: a size depends on the font, the text and on
  how the measurement is done. The key therefore holds all three:

  - The font is identified by its attributes (FontKey): face, size,
    weight, style, family, encoding, underline and strike-through, and on
    MS Windows the size in pixels, which there also depends on the
    resolution a font was adjusted to. Not by its shared reference data, and
    the key holds no wxFont: on MS Windows every wxFont that has been used
    holds a GDI font handle, and a window's DC gives every font it is given
    data of its own (wxMSWDCImpl::SetFont() adjusts a copy to the window's
    resolution), so what wxDC::GetFont() returns is a new font after every
    SetFont(). A key holding that font kept one GDI handle alive per entry,
    up to Windows' limit of 10000 a process -- after which nothing could be
    drawn any more, menus included -- and never matched again anyway.
  - The measuring context is what can change the result for one font: on
    screen the DC's class (a wxGCDC measures through Cairo, a plain DC
    through GDK), its resolution, its user and logical scale and its content
    scale factor; on paper (Configuration::PaperLayout()) the zoom factor,
    the print scale and the layout resolution, which is all
    Configuration::TextExtent() uses there.

  The cache is bounded: once it holds MaxEntries sizes it starts over.
  Copying it yields an empty cache, since a copied Configuration may measure
  on a different DC. Access is serialised by a mutex, as Configuration is
  shared by everything that lays out cells.
*/
class TextExtentCache
{
public:
  //! What GetTextExtent() reports for a string
  struct Extent
  {
    wxCoord width = 0;
    wxCoord height = 0;
    wxCoord descent = 0;
    bool operator==(const Extent &o) const = default;
  };

  //! How a measurement was made, apart from the font and the text
  struct Context
  {
    //! true = measured as on paper, see Configuration::PaperLayout()
    bool paper = false;
    //! Screen only: the DC's class
    const wxClassInfo *dcClass = nullptr;
    //! Screen only: the DC's resolution
    wxSize ppi;
    //! Screen only: the DC's user scale
    double userScaleX = 1, userScaleY = 1;
    //! Screen only: the DC's logical scale
    double logicalScaleX = 1, logicalScaleY = 1;
    //! Screen only: the DC's content scale factor
    double contentScale = 1;
    //! Paper only: the zoom factor
    double zoom = 1;
    //! Paper only: the print scale
    double pageScale = 1;
    //! Paper only: the resolution text is laid out for
    long layoutDpi = 0;
    bool operator==(const Context &o) const = default;

    //! The context a screen DC measures in
    static Context ForScreen(const wxDC &dc);
    /*! The context a screen DC measures in, with its resolution and content
      scale factor already known (asking the DC for them is slow) */
    static Context ForScreen(const wxDC &dc, wxSize ppi, double contentScale);
    //! The context Configuration::TextExtent() measures paper text in
    static Context ForPaper(double zoom, double pageScale, long layoutDpi);
  };

  //! The most sizes the cache holds before it starts over
  static constexpr std::size_t MaxEntries = 20000;

  TextExtentCache() = default;
  //! A copy starts empty, see the class description
  TextExtentCache(const TextExtentCache &) {}
  //! Assigning empties the cache, see the class description
  TextExtentCache &operator=(const TextExtentCache &other);

  /*! The size remembered for this measurement, if any

    A font that isn't ok is never found: it has no attributes to tell it
    apart from another font that isn't ok.
  */
  std::optional<Extent> Find(const wxFont &font, const wxString &text,
                             const Context &context) const;
  //! Remember a size. Does nothing for a font that isn't ok.
  void Insert(const wxFont &font, const wxString &text, const Context &context,
              const Extent &extent);
  //! Forget everything
  void Clear();
  //! How many sizes are remembered
  std::size_t Size() const;
  //! How many Find() calls found a size
  std::uint64_t Hits() const;
  //! How many Find() calls found none
  std::uint64_t Misses() const;

private:
public:
  //! What tells fonts apart for measuring, see TextExtentFontKey
  using FontKey = TextExtentFontKey;

private:
  //! What an entry is stored under. Holds no wxFont, see the class description.
  struct Key
  {
    FontKey font;
    wxString text;
    Context context;
  };
  //! What Find() looks for: refers to the caller's font key and text, copies neither
  struct Probe
  {
    const FontKey &font;
    const wxString &text;
    const Context &context;
  };
  //! Hashes a Key and a Probe alike, so Find() needs no Key (C++20 lookup)
  struct KeyHash
  {
    using is_transparent = void;
    std::size_t operator()(const Key &key) const;
    std::size_t operator()(const Probe &probe) const;
  };
  //! Compares Keys and Probes by font identity, text and context
  struct KeyEqual
  {
    using is_transparent = void;
    bool operator()(const Key &a, const Key &b) const;
    bool operator()(const Probe &a, const Key &b) const;
    bool operator()(const Key &a, const Probe &b) const;
  };
  /*! FontKey::Of() of a font, remembered for the last few fonts

    Asking a font for its attributes costs about half as much as measuring
    a text, and nearly every lookup is in one of a handful of fonts. Those
    are recognised by their reference data, which the copies held here keep
    alive, so its address can't be reused by another font meanwhile. Only
    RecentFonts are held, so on MS Windows (see the class description) this
    keeps no more than that many GDI handles. Call with m_mutex locked.
  */
  const FontKey &KeyOf(const wxFont &font) const;
  //! How many fonts KeyOf() remembers
  static constexpr std::size_t RecentFonts = 8;
  mutable std::array<std::pair<wxFont, FontKey>, RecentFonts> m_recentFonts;
  //! Where KeyOf() remembers the next font
  mutable std::size_t m_nextRecentFont = 0;
  mutable std::mutex m_mutex;
  std::unordered_map<Key, Extent, KeyHash, KeyEqual> m_extents;
  mutable std::uint64_t m_hits = 0;
  mutable std::uint64_t m_misses = 0;
};

} // namespace wxm

#endif // WXM_TEXTEXTENTCACHE_H
