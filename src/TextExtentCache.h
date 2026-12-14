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
#include <cstddef>
#include <cstdint>
#include <mutex>
#include <optional>
#include <unordered_map>

class wxDC;
class wxClassInfo;

namespace wxm {

/*! Remembers the size of each (font, text, measuring context) measured.

  **What makes a hit correct**: a size depends on the font, the text and on
  how the measurement is done. The key therefore holds all three:

  - The font is identified by its shared reference data (wxFont is
    copy-on-write: two wxFonts sharing one wxObjectRefData are the same font,
    and changing either one first gives it data of its own). The key keeps a
    copy of the wxFont, which keeps that data alive, so its address can't be
    reused by a different font while the entry exists. Two equal fonts with
    separate data merely miss; wxMaxima's fonts come from
    FontVariantCache, so the same style and size is the same wxFont.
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

    A font that isn't ok is never found: it has no reference data to tell it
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
  //! What an entry is stored under: it owns a copy of the font and the text
  struct Key
  {
    wxFont font;
    wxString text;
    Context context;
  };
  //! What Find() looks for: refers to the caller's font and text, copies neither
  struct Probe
  {
    const wxFont &font;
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
  mutable std::mutex m_mutex;
  std::unordered_map<Key, Extent, KeyHash, KeyEqual> m_extents;
  mutable std::uint64_t m_hits = 0;
  mutable std::uint64_t m_misses = 0;
};

} // namespace wxm

#endif // WXM_TEXTEXTENTCACHE_H
