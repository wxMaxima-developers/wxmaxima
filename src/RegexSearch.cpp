// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C)      2016 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file defines the class RegexSearch

  RegexSearch is the find/replace dialog
*/

#include "RegexSearch.h"
#include <algorithm>
#include <iostream>
#include <string>
#include <wx/log.h>

RegexSearch::RegexSearch(const wxString &regex)
  : wxRegEx(regex) {}

RegexSearch::~RegexSearch() = default;

RegexSearch::Match RegexSearch::FindNext(const wxString &string, std::size_t start)
{
  wxLogNull suppress;
  Match retval;
  if(start >= string.Length())
    return retval;
  // "^" is the start of the whole text, not the place the search starts at.
  if(!Matches(string.Mid(start), (start > 0) ? wxRE_NOTBOL : 0))
    return retval;
  std::size_t matchstart;
  std::size_t length;
  GetMatch(&matchstart, &length, 0);
  retval.SetStart(start + matchstart);
  retval.SetLength (length);
  return retval;
}

RegexSearch::Match RegexSearch::Replace(wxString *string, std::size_t start, const wxString &replacement)
{
  wxLogNull suppress;
  Match retval;
  if(start >= string->Length())
    return retval;
  wxString src = string->Mid(start);
  if(!Matches(src, (start > 0) ? wxRE_NOTBOL : 0))
    return retval;
  std::size_t matchstart;
  std::size_t length;
  GetMatch(&matchstart, &length, 0);
  if(matchstart != 0)
    return retval;
  const std::size_t behindMatch = src.Length() - length;
  wxRegEx::Replace(&src, replacement, 1);
  *string = string->Left(start) + src;
  retval.SetStart(start);
  retval.SetLength(src.Length() - behindMatch);
  return retval;
}

RegexSearch::Match RegexSearch::Replace_Reverse(wxString *string, std::size_t start,
                                                const wxString &replacement)
{
  return Replace(string, start, replacement);
}

RegexSearch::Match RegexSearch::FindNext_Reverse(const wxString &string, std::size_t start)
{
  wxLogNull suppress;
  Match retval;
  start = std::min(start, string.Length());
  // "$" is the end of the whole text, not the place the search starts at.
  const int endFlag = (start < string.Length()) ? wxRE_NOTEOL : 0;
  std::size_t offset = 0;
  // We want to find the last match before start.
  while((offset < start) &&
        Matches(string.Mid(offset, start - offset),
                ((offset > 0) ? wxRE_NOTBOL : 0) | endFlag))
    {
      std::size_t matchstart;
      std::size_t length;
      GetMatch(&matchstart, &length, 0);
      retval.SetStart(offset + matchstart);
      retval.SetLength(length);
      // A regex like "x*" matches the empty string: go on nevertheless.
      offset += matchstart + std::max<std::size_t>(length, 1);
    }
  return retval;
}
