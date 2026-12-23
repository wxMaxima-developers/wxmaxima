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
  Advice for AIs on writing good Maxima and wxMaxima code.

  The text itself is data/MaximaSkill.md, compiled into the binary. It
  teaches the style Maxima is best used in -- numeric inputs in a list of
  equations, variables holding whole equations, numbers substituted in only
  as the last step, with subst() rather than ev() -- which the tutorials an
  AI learned from mostly don't show, plus the .wxm format and the command
  line. Two ways hand it out:
  - `wxmaxima --print-skill` prints it as an agent skill (SKILL.md, with its
    front matter), see RunPrintSkillIfRequested();
  - the MCP server offers the body as the tool maxima_style_guide, and points
    to it in its instructions (McpServer, McpTools).

  The ctest maxima_skill_examples runs every ```maxima block of the text in a
  real Maxima and checks what the text says they print.

  Everything here is plain C++ without wxWidgets, as --print-skill is
  handled before the GUI is initialised, so it works without a display.
*/
#ifndef WXM_MAXIMASKILL_H
#define WXM_MAXIMASKILL_H

#include <string>
#include <string_view>
#include <vector>

namespace wxm {

//! The whole skill file, front matter included: what --print-skill prints
std::string_view MaximaSkill();

/*! The skill without its YAML front matter

  For places that aren't a skill file, like the MCP tool.
*/
std::string_view MaximaSkillBody();

/*! Prints the skill and returns 0 if the arguments ask for --print-skill

  \param args The command-line arguments, without the program name.
  \return The exit code, or -1 if --print-skill wasn't asked for and the
  program should start as usual.

  Only arguments before a "--" count, like everywhere else on the command
  line.
*/
int RunPrintSkillIfRequested(const std::vector<std::string> &args);

} // namespace wxm

#endif // WXM_MAXIMASKILL_H
