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
  Freeing an XML tree of any depth without overflowing the stack.
*/

#ifndef WXM_XMLTREE_H
#define WXM_XMLTREE_H

#include <vector>
#include <wx/xml/xml.h>

namespace wxm {

/*! Deletes an XML node and everything below it, without recursing

  wxXmlNode's destructor deletes its children recursively, so destroying a
  document that is nested deeply enough overflows the stack: measured with
  wxWidgets 3.2, about 13000 levels on a 1 MB stack (Windows' default), which
  an XML file of under 200 kB reaches. The XML wxMaxima reads comes from
  worksheet files and from the clipboard, that is: from anybody. This takes
  every node's children away before deleting it, so each delete only frees
  the node itself.

  \param node The node to delete. Must not be part of a document or of
  another node's children any more.
*/
inline void FreeXmlTree(wxXmlNode *node) {
  std::vector<wxXmlNode *> todo;
  if (node)
    todo.push_back(node);
  while (!todo.empty()) {
    wxXmlNode *n = todo.back();
    todo.pop_back();
    for (wxXmlNode *child = n->GetChildren(); child; child = child->GetNext())
      todo.push_back(child);
    // The children are on the list now: the destructor mustn't free them.
    n->SetChildren(nullptr);
    delete n;
  }
}

//! Empties a document with FreeXmlTree(), so that destroying it can't recurse
inline void FreeXmlTree(wxXmlDocument &doc) {
  FreeXmlTree(doc.DetachRoot());
}

/*! Empties a document with FreeXmlTree() when it goes out of scope

  Declare it right after the document, so it runs before the document's own
  destructor -- also when an exception leaves the scope.
*/
class FreeXmlTreeOnExit {
public:
  explicit FreeXmlTreeOnExit(wxXmlDocument &doc) : m_doc(doc) {}
  ~FreeXmlTreeOnExit() { FreeXmlTree(m_doc); }
  FreeXmlTreeOnExit(const FreeXmlTreeOnExit &) = delete;
  FreeXmlTreeOnExit &operator=(const FreeXmlTreeOnExit &) = delete;

private:
  wxXmlDocument &m_doc;
};

} // namespace wxm

#endif // WXM_XMLTREE_H
