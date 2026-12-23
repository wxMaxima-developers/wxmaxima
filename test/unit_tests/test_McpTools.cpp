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
  Pins McpTools (the MCP server's read-only "worksheet context" tools,
  src/mcp/McpTools.h) against a real, headless Worksheet/Variablespane -- no
  live Maxima, no sockets, no JSON-RPC framing (that's McpServer's job, and
  it was instead verified live in a real Xvfb session with curl, see
  AGENTS.md's MCP server entry).
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/frame.h>
#include <wx/log.h>
#include <algorithm>
#include <memory>
#include <vector>

#include "Configuration.h"
#include "mcp/McpTools.h"
#include "sidebars/VariablesPane.h"
#include "worksheet/Worksheet.h"
#include "cells/EditorCell.h"
#include "cells/GroupCell.h"
#include "cells/TextCell.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;
Worksheet *g_ws = nullptr;
wxFrame *g_frame = nullptr;
Variablespane *g_vars = nullptr;

//! A code group with the given input and, optionally, an output -- a real
//! Maxima response's output always starts with a label cell ("(%o1)")
//! GroupCell::GetOutput() deliberately skips (see its own doc comment); to
//! exercise that same "skip the label" path, chain a label cell ahead of the
//! actual output text the same way, via SetOutput() then AppendOutput().
GroupCell *AppendCodeGroup(const wxString &code, GroupCell *after,
                          const wxString &outputText = wxEmptyString) {
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, code);
  if (!outputText.IsEmpty()) {
    group->SetOutput(std::make_unique<TextCell>(group.get(), g_cfg, wxS("(%o1)")));
    group->AppendOutput(std::make_unique<TextCell>(group.get(), g_cfg, outputText));
  }
  return g_ws->InsertGroupCells(std::move(group), after);
}

//! A heading group of the given type (title/section/.../heading6).
GroupCell *AppendHeadingGroup(GroupType type, const wxString &text,
                             GroupCell *after) {
  auto group = std::make_unique<GroupCell>(g_cfg, type, text);
  return g_ws->InsertGroupCells(std::move(group), after);
}

//! A JSON object argument, e.g. Args({"uuid", uuid.ToStdString()}).
nlohmann::json Args(std::string key, const std::string &value) {
  nlohmann::json j;
  j[key] = value;
  return j;
}
} // namespace

SCENARIO("McpTools::ListCells() and ReadCell() reflect the real worksheet") {
  g_ws->ClearDocument();
  g_vars->Clear();

  GIVEN("A worksheet with a title, a section and two code cells") {
    GroupCell *title = AppendHeadingGroup(GC_TYPE_TITLE, wxS("My Title"), nullptr);
    GroupCell *section =
      AppendHeadingGroup(GC_TYPE_SECTION, wxS("My Section"), title);
    GroupCell *codeNoOutput = AppendCodeGroup(wxS("1+1;"), section);
    GroupCell *codeWithOutput =
      AppendCodeGroup(wxS("2+2;"), codeNoOutput, wxS("4"));

    McpTools tools(g_ws, g_vars);

    WHEN("ListCells() is called") {
      nlohmann::json result = tools.ListCells();
      THEN("it lists every cell, in document order, with a real UUID") {
        REQUIRE(result["cells"].size() == 4);
        CHECK(result["cells"][0]["group_type"] == "title");
        CHECK(result["cells"][0]["input_preview"] == "My Title");
        CHECK(result["cells"][1]["group_type"] == "section");
        CHECK(result["cells"][2]["group_type"] == "code");
        CHECK(result["cells"][2]["has_output"] == false);
        CHECK(result["cells"][3]["has_output"] == true);
        // Every listed cell must have gotten a real, non-empty UUID.
        for (const auto &cell : result["cells"])
          CHECK(!cell["uuid"].get<std::string>().empty());
      }
    }

    WHEN("ReadCell() is called with a real cell's UUID") {
      wxString uuid = codeWithOutput->GetUUID();
      if (uuid.IsEmpty()) {
        codeWithOutput->GenerateUUID();
        uuid = codeWithOutput->GetUUID();
      }
      nlohmann::json result =
        tools.ReadCell(Args("uuid", uuid.ToStdString()));
      THEN("it returns that cell's full input and output") {
        CHECK(result["group_type"] == "code");
        CHECK(result["input"] == "2+2;");
        CHECK(result["output"] == "4");
      }
    }

    WHEN("ReadCell() is called with an unknown UUID") {
      THEN("it throws McpToolError, not a crash or a silent wrong answer") {
        CHECK_THROWS_AS(tools.ReadCell(Args("uuid", "not-a-real-uuid")),
                        McpToolError);
      }
    }

    WHEN("ReadCell() is called with a missing uuid argument") {
      THEN("it throws McpToolError") {
        CHECK_THROWS_AS(tools.ReadCell(nlohmann::json::object()), McpToolError);
      }
    }
  }
}

SCENARIO("McpTools caps a cell's output so one huge cell can't crowd out "
        "everything else, while still letting an AI read it in full or "
        "just its tail via read_cell") {
  g_ws->ClearDocument();
  g_vars->Clear();

  GIVEN("A cell whose output is longer than the per-cell preview cap") {
    wxString hugeOutput;
    for (int i = 0; i < 500; ++i)
      hugeOutput += wxString::Format(wxS("line %d "), i); // well over 2000 chars
    REQUIRE(hugeOutput.Length() > McpTools::OUTPUT_PREVIEW_LENGTH);
    GroupCell *small = AppendCodeGroup(wxS("1+1;"), nullptr, wxS("2"));
    GroupCell *huge = AppendCodeGroup(wxS("big();"), small, hugeOutput);

    McpTools tools(g_ws, g_vars);

    WHEN("ReadCell() is called on it with no output_length") {
      huge->GenerateUUID();
      nlohmann::json result = tools.ReadCell(Args("uuid", huge->GetUUID().ToStdString()));
      THEN("it returns the full output, uncapped, since the caller named "
          "this one cell specifically") {
        CHECK(result["output"] == hugeOutput.ToStdString());
        CHECK(result["output_truncated"] == false);
      }
    }

    WHEN("ReadCell() is called with a small output_length") {
      huge->GenerateUUID();
      nlohmann::json args = {{"uuid", huge->GetUUID().ToStdString()},
                             {"output_length", 50}};
      nlohmann::json result = tools.ReadCell(args);
      THEN("it returns only the first 50 characters and reports truncation") {
        std::string output = result["output"].get<std::string>();
        CHECK(output.size() == 50);
        CHECK(output == hugeOutput.Left(50).ToStdString());
        CHECK(result["output_truncated"] == true);
      }
    }

    WHEN("ReadCell() is called with a small output_length and output_from_end") {
      huge->GenerateUUID();
      nlohmann::json args = {{"uuid", huge->GetUUID().ToStdString()},
                             {"output_length", 50},
                             {"output_from_end", true}};
      nlohmann::json result = tools.ReadCell(args);
      THEN("it returns the LAST 50 characters instead of the first") {
        std::string output = result["output"].get<std::string>();
        CHECK(output.size() == 50);
        CHECK(output == hugeOutput.Right(50).ToStdString());
        CHECK(result["output_truncated"] == true);
      }
    }

    WHEN("ReadWorksheet() is called") {
      wxString text = wxString::FromUTF8(
        tools.ReadWorksheet()["text"].get<std::string>().c_str());
      THEN("the huge cell's own output is capped to the preview length, but "
          "the small cell right after it is still fully present -- proving "
          "the huge cell didn't crowd it out") {
        CHECK(text.Contains(wxS("[truncated -- use read_cell")));
        CHECK(text.Contains(wxS("1+1;")));
        CHECK(text.Contains(wxS("Output: 2")));
      }
    }
  }
}

SCENARIO("McpTools flags the current cell and any cell with an error, so an "
        "AI reading the worksheet can answer \"what's wrong with the "
        "current cell\" / \"the cell above the cursor\"") {
  g_ws->ClearDocument();
  g_vars->Clear();

  GIVEN("Three code cells, the cursor at the second, and an error flagged "
       "on the third") {
    GroupCell *first = AppendCodeGroup(wxS("1+1;"), nullptr, wxS("2"));
    GroupCell *second = AppendCodeGroup(wxS("2+2;"), first, wxS("4"));
    GroupCell *third = AppendCodeGroup(wxS("1/0;"), second, wxS("Error"));
    g_ws->SetHCaret(second);
    g_ws->GetErrorList().Add(third);

    McpTools tools(g_ws, g_vars);

    WHEN("ListCells() is called") {
      nlohmann::json result = tools.ListCells();
      THEN("only the cursor's cell is_current, and only the erroring cell "
          "has_error") {
        REQUIRE(result["cells"].size() == 3);
        CHECK(result["cells"][0]["is_current"] == false);
        CHECK(result["cells"][0]["has_error"] == false);
        CHECK(result["cells"][1]["is_current"] == true);
        CHECK(result["cells"][1]["has_error"] == false);
        CHECK(result["cells"][2]["is_current"] == false);
        CHECK(result["cells"][2]["has_error"] == true);
      }
    }

    WHEN("ReadCell() is called on the current cell and on the erroring cell") {
      // GetUUID() is lazy -- empty until something first asks for it (see
      // McpTools::FindGroupByUUID()'s own on-demand generation) -- so
      // generate it explicitly here rather than capturing an empty string.
      second->GenerateUUID();
      third->GenerateUUID();
      nlohmann::json current = tools.ReadCell(Args("uuid", second->GetUUID().ToStdString()));
      nlohmann::json errored = tools.ReadCell(Args("uuid", third->GetUUID().ToStdString()));
      THEN("each reports its own flags correctly") {
        CHECK(current["is_current"] == true);
        CHECK(current["has_error"] == false);
        CHECK(errored["is_current"] == false);
        CHECK(errored["has_error"] == true);
      }
    }

    WHEN("ReadWorksheet() is called") {
      wxString text = wxString::FromUTF8(
        tools.ReadWorksheet()["text"].get<std::string>().c_str());
      THEN("the plain-text dump marks both inline, since that is the only "
          "context the AI chat sidebar actually sends") {
        CHECK(text.Contains(wxS("(CURRENT CELL -- the user's cursor is here)")));
        CHECK(text.Contains(wxS("(THIS CELL HAS AN ERROR)")));
        // The marked-current cell's own input is "2+2;" -- confirm the
        // marker landed on the right cell's line, not just anywhere.
        int currentMarkerPos = text.Find(wxS("(CURRENT CELL"));
        int secondInputPos = text.Find(wxS("2+2;"));
        REQUIRE(currentMarkerPos != wxNOT_FOUND);
        REQUIRE(secondInputPos != wxNOT_FOUND);
        CHECK(currentMarkerPos < secondInputPos);
      }
    }
  }
}

SCENARIO("McpTools::ReadToc() and ReadSection() follow the same section "
        "boundaries GroupCell::Fold() does") {
  g_ws->ClearDocument();
  g_vars->Clear();

  GIVEN("Two sections, the first with a subsection nested inside it") {
    GroupCell *section1 =
      AppendHeadingGroup(GC_TYPE_SECTION, wxS("Section 1"), nullptr);
    GroupCell *sub1 =
      AppendHeadingGroup(GC_TYPE_SUBSECTION, wxS("Sub 1.1"), section1);
    GroupCell *codeInSub = AppendCodeGroup(wxS("a: 1;"), sub1);
    GroupCell *section2 =
      AppendHeadingGroup(GC_TYPE_SECTION, wxS("Section 2"), codeInSub);
    AppendCodeGroup(wxS("b: 2;"), section2);

    McpTools tools(g_ws, g_vars);

    WHEN("ReadToc() is called") {
      nlohmann::json result = tools.ReadToc();
      THEN("it lists only the heading cells, with their nesting level") {
        REQUIRE(result["entries"].size() == 3);
        CHECK(result["entries"][0]["text"] == "Section 1");
        CHECK(result["entries"][0]["level"] == static_cast<int>(GC_TYPE_SECTION));
        CHECK(result["entries"][1]["text"] == "Sub 1.1");
        CHECK(result["entries"][1]["level"] ==
             static_cast<int>(GC_TYPE_SUBSECTION));
        CHECK(result["entries"][2]["text"] == "Section 2");
      }
    }

    WHEN("ReadSection() is called on the outer section (Section 1)") {
      if (section1->GetUUID().IsEmpty())
        section1->GenerateUUID();
      nlohmann::json result =
        tools.ReadSection(Args("uuid", section1->GetUUID().ToStdString()));
      THEN("it includes the nested subsection and its code, but stops "
          "before Section 2") {
        std::string text = result["text"].get<std::string>();
        CHECK(text.find("Section 1") != std::string::npos);
        CHECK(text.find("Sub 1.1") != std::string::npos);
        CHECK(text.find("a: 1;") != std::string::npos);
        CHECK(text.find("Section 2") == std::string::npos);
        CHECK(text.find("b: 2;") == std::string::npos);
      }
    }

    WHEN("ReadSection() is called on a non-heading cell") {
      if (codeInSub->GetUUID().IsEmpty())
        codeInSub->GenerateUUID();
      THEN("it throws McpToolError") {
        CHECK_THROWS_AS(
          tools.ReadSection(Args("uuid", codeInSub->GetUUID().ToStdString())),
          McpToolError);
      }
    }
  }
}

SCENARIO("McpTools' variable watchlist tools only ever touch the sidebar, "
        "never worksheet content") {
  g_ws->ClearDocument();
  g_vars->Clear();
  McpTools tools(g_ws, g_vars);

  GIVEN("An empty watchlist") {
    WHEN("ReadVariables() is called") {
      THEN("it reports no variables, and maxima_busy is false (nothing is "
          "queued or being evaluated)") {
        nlohmann::json result = tools.ReadVariables();
        CHECK(result["variables"].empty());
        CHECK(result["maxima_busy"] == false);
      }
    }

    WHEN("Maxima is set as currently working on a cell") {
      GroupCell *working = AppendCodeGroup(wxS("1+1;"), nullptr);
      g_ws->SetWorkingGroup(working);
      THEN("ReadVariables() reports maxima_busy true, so a tool-calling AI "
          "knows an empty/stale value might just not have arrived yet") {
        CHECK(tools.ReadVariables()["maxima_busy"] == true);
      }
      g_ws->SetWorkingGroup(nullptr); // don't leak state into later SCENARIOs
    }

    WHEN("WatchVariable() adds a valid variable name") {
      nlohmann::json result = tools.WatchVariable(Args("name", "myvar"));
      THEN("it reports success, the sidebar now tracks it, and it reports "
          "maxima_busy itself (no separate read_variables round trip "
          "needed just to learn that)") {
        CHECK(result["ok"] == true);
        CHECK(result["maxima_busy"] == false);
        std::vector<wxString> names = g_vars->GetVarnames();
        CHECK(std::find(names.begin(), names.end(), wxS("myvar")) !=
             names.end());
      }
      AND_THEN("ReadVariables() reports it (Maxima isn't running, so its "
              "value is whatever the sidebar currently shows)") {
        nlohmann::json vars = tools.ReadVariables();
        REQUIRE(vars["variables"].size() == 1);
        CHECK(vars["variables"][0]["name"] == "myvar");
      }
      AND_THEN("UnwatchVariable() removes it again") {
        tools.UnwatchVariable(Args("name", "myvar"));
        CHECK(tools.ReadVariables()["variables"].empty());
      }
    }

    WHEN("WatchVariable() is given an invalid variable name") {
      THEN("it throws McpToolError rather than silently adding garbage") {
        CHECK_THROWS_AS(tools.WatchVariable(Args("name", "1bad:name")),
                        McpToolError);
      }
    }

    WHEN("WatchVariable() is called while Maxima is busy") {
      GroupCell *working = AppendCodeGroup(wxS("1+1;"), nullptr);
      g_ws->SetWorkingGroup(working);
      nlohmann::json result = tools.WatchVariable(Args("name", "myvar"));
      THEN("its own response already reports maxima_busy -- an AI doesn't "
          "have to call read_variables separately just to learn its new "
          "watch won't have a value yet") {
        CHECK(result["ok"] == true);
        CHECK(result["maxima_busy"] == true);
      }
      g_ws->SetWorkingGroup(nullptr); // don't leak state into later SCENARIOs
    }
  }
}

SCENARIO("McpTools::EvaluationStatus() reports whether Maxima is actually "
        "evaluating, and which cell/command/elapsed-time if so") {
  g_ws->ClearDocument();
  g_vars->Clear();
  McpTools tools(g_ws, g_vars);

  GIVEN("Nothing is queued or being evaluated") {
    THEN("it reports evaluating=false, maxima_connected=true (the default "
        "with no SetConnectionCheck() wired up), and none of the "
        "per-command fields") {
      nlohmann::json status = tools.EvaluationStatus();
      CHECK(status["evaluating"] == false);
      CHECK(status["maxima_connected"] == true);
      CHECK(status["queue_length"] == 0);
      CHECK_FALSE(status.contains("cell_uuid"));
      CHECK_FALSE(status.contains("command"));
      CHECK_FALSE(status.contains("elapsed_ms"));
    }
  }

  GIVEN("A code cell whose command has actually been sent to Maxima") {
    GroupCell *working = AppendCodeGroup(wxS("1+1;"), nullptr);
    g_ws->GetEvaluationQueue().AddToQueue(working);
    g_ws->GetEvaluationQueue().MarkCommandSent();
    g_ws->SetWorkingGroup(working);

    THEN("EvaluationStatus() reports evaluating=true with that cell's uuid, "
        "the exact command text, and a non-negative elapsed time") {
      nlohmann::json status = tools.EvaluationStatus();
      CHECK(status["evaluating"] == true);
      CHECK(status["cell_uuid"] == working->GetUUID().ToStdString());
      CHECK(status["is_current"] == false);
      CHECK(status["has_error"] == false);
      CHECK(status["command"] == "1+1;");
      REQUIRE(status.contains("elapsed_ms"));
      CHECK(status["elapsed_ms"].get<long>() >= 0);
      CHECK(status["queue_length"] == 1);
    }

    g_ws->GetEvaluationQueue().Clear(); // don't leak state into later SCENARIOs
    g_ws->SetWorkingGroup(nullptr);
  }

  GIVEN("A cell is queued but Maxima hasn't actually sent its command yet") {
    GroupCell *queued = AppendCodeGroup(wxS("2+2;"), nullptr);
    g_ws->GetEvaluationQueue().AddToQueue(queued);
    // Deliberately no MarkCommandSent()/SetWorkingGroup() call: this is the
    // "tokenized but not yet dispatched" state EvaluationQueue.h's own
    // m_commandStopwatch comment distinguishes from "actually sent."

    THEN("evaluating is still false -- queuing alone isn't evaluating") {
      nlohmann::json status = tools.EvaluationStatus();
      CHECK(status["evaluating"] == false);
      CHECK(status["queue_length"] == 1);
    }

    g_ws->GetEvaluationQueue().Clear();
  }
}

SCENARIO("McpTools reports maxima_connected=false when Maxima isn't running "
        "at all, not just maxima_busy/evaluating=false -- raised directly "
        "by the maintainer: \"if Maxima isn't running at all and that "
        "causes a variable query to fail, is the AI informed about that?\"") {
  g_ws->ClearDocument();
  g_vars->Clear();
  McpTools tools(g_ws, g_vars);
  tools.SetConnectionCheck([] { return false; });

  GIVEN("Maxima is reported as not connected, and genuinely idle (nothing "
        "queued or evaluating)") {
    THEN("EvaluationStatus() reports evaluating=false AND "
        "maxima_connected=false -- the two are independent, so an AI can "
        "tell \"nothing to report\" apart from \"nothing ever will "
        "answer\"") {
      nlohmann::json status = tools.EvaluationStatus();
      CHECK(status["evaluating"] == false);
      CHECK(status["maxima_connected"] == false);
    }
    AND_THEN("ReadVariables() reports maxima_busy=false and "
            "maxima_connected=false at the same time") {
      nlohmann::json vars = tools.ReadVariables();
      CHECK(vars["maxima_busy"] == false);
      CHECK(vars["maxima_connected"] == false);
    }
    AND_THEN("WatchVariable() reports maxima_connected=false in its own "
            "response too, not only via a separate ReadVariables() call") {
      nlohmann::json result = tools.WatchVariable(Args("name", "myvar"));
      CHECK(result["ok"] == true);
      CHECK(result["maxima_busy"] == false);
      CHECK(result["maxima_connected"] == false);
    }
  }
}

SCENARIO("McpTools::SearchCells() finds cells by plain substring or regex, "
        "in input and/or output, so an AI can jump straight to a match "
        "instead of reading every cell") {
  g_ws->ClearDocument();
  g_vars->Clear();

  GIVEN("Three code cells, only one of which mentions \"integrate\"") {
    GroupCell *first = AppendCodeGroup(wxS("x: 1+1;"), nullptr, wxS("2"));
    GroupCell *second =
      AppendCodeGroup(wxS("integrate(sin(x), x);"), first, wxS("-cos(x)"));
    AppendCodeGroup(wxS("y: 3;"), second, wxS("3"));

    McpTools tools(g_ws, g_vars);

    WHEN("SearchCells() is called with a plain substring in the input") {
      nlohmann::json result = tools.SearchCells(Args("pattern", "integrate"));
      THEN("it finds only that cell, and reports where it matched") {
        REQUIRE(result["matches"].size() == 1);
        CHECK(result["matches"][0]["matched_in"] == "input");
        CHECK(result["matches"][0]["group_type"] == "code");
        CHECK(result["truncated"] == false);
        std::string snippet = result["matches"][0]["match_snippet"].get<std::string>();
        CHECK(snippet.find("integrate") != std::string::npos);
      }
    }

    WHEN("SearchCells() is called with a substring only present in output") {
      nlohmann::json result = tools.SearchCells(Args("pattern", "-cos"));
      THEN("it still finds the cell, flagged as matched in output") {
        REQUIRE(result["matches"].size() == 1);
        CHECK(result["matches"][0]["matched_in"] == "output");
      }
    }

    WHEN("SearchCells() is called with different case than the text") {
      nlohmann::json result = tools.SearchCells(Args("pattern", "INTEGRATE"));
      THEN("it still matches, since case_sensitive defaults to false") {
        REQUIRE(result["matches"].size() == 1);
      }
    }

    WHEN("SearchCells() is called with case_sensitive true and wrong case") {
      nlohmann::json args = {{"pattern", "INTEGRATE"}, {"case_sensitive", true}};
      nlohmann::json result = tools.SearchCells(args);
      THEN("it finds nothing") {
        CHECK(result["matches"].empty());
      }
    }

    WHEN("SearchCells() is called with scope=\"output\" for a pattern only "
        "in that cell's input") {
      nlohmann::json args = {{"pattern", "integrate"}, {"scope", "output"}};
      nlohmann::json result = tools.SearchCells(args);
      THEN("it finds nothing, since the match was excluded by scope") {
        CHECK(result["matches"].empty());
      }
    }

    WHEN("SearchCells() is called with a regular expression") {
      nlohmann::json args = {{"pattern", "y: [0-9]+"}, {"regex", true}};
      nlohmann::json result = tools.SearchCells(args);
      THEN("it matches using regex semantics, not literal substring") {
        REQUIRE(result["matches"].size() == 1);
        CHECK(result["matches"][0]["matched_in"] == "input");
      }
    }

    WHEN("SearchCells() is given an invalid regular expression") {
      nlohmann::json args = {{"pattern", "("}, {"regex", true}};
      THEN("it throws McpToolError instead of crashing") {
        CHECK_THROWS_AS(tools.SearchCells(args), McpToolError);
      }
    }

    WHEN("SearchCells() finds no matches at all") {
      nlohmann::json result = tools.SearchCells(Args("pattern", "nonexistent_xyz"));
      THEN("it returns an empty, non-truncated match list") {
        CHECK(result["matches"].empty());
        CHECK(result["truncated"] == false);
      }
    }

    WHEN("SearchCells() is called with a missing pattern argument") {
      THEN("it throws McpToolError") {
        CHECK_THROWS_AS(tools.SearchCells(nlohmann::json::object()), McpToolError);
      }
    }
  }

  GIVEN("More cells than MAX_SEARCH_MATCHES that all match") {
    GroupCell *last = nullptr;
    for (std::size_t i = 0; i < McpTools::MAX_SEARCH_MATCHES + 5; ++i)
      last = AppendCodeGroup(wxS("needle: 1;"), last);

    McpTools tools(g_ws, g_vars);

    WHEN("SearchCells() is called") {
      nlohmann::json result = tools.SearchCells(Args("pattern", "needle"));
      THEN("it caps the result and reports truncation") {
        CHECK(result["matches"].size() == McpTools::MAX_SEARCH_MATCHES);
        CHECK(result["truncated"] == true);
      }
    }
  }
}

SCENARIO("McpTools' sidebar tools report and change which sidebars are "
        "visible, and nothing else -- requested by the maintainer: let an "
        "AI query which sidebars are currently visible, and show/hide "
        "them") {
  g_ws->ClearDocument();
  McpTools tools(g_ws, g_vars);

  GIVEN("no sidebar access wired up (the default -- McpTools holds only a "
        "Worksheet and a Variablespane, neither of which knows about "
        "panes)") {
    THEN("all three sidebar tools throw rather than reporting an empty "
        "list, which would read like \"this wxMaxima has no sidebars\"") {
      CHECK_THROWS_AS(tools.ListSidebars(), McpToolError);
      CHECK_THROWS_AS(tools.ShowSidebar(Args("name", "variables")),
                      McpToolError);
      CHECK_THROWS_AS(tools.HideSidebar(Args("name", "variables")),
                      McpToolError);
    }
  }

  GIVEN("a stand-in for wxMaximaFrame's panes: the worksheet (which cannot "
        "be hidden), one visible sidebar and one hidden one") {
    // A real wxMaximaFrame is far too heavy to build here, and the whole
    // point of SetSidebarAccess() taking callbacks is that it doesn't need
    // one -- this pins McpTools' own half of the contract (name lookup, the
    // can_hide refusal, reading the state back) against a model of the
    // frame that behaves the way wxMaximaFrame::McpSidebarList()/
    // McpSetSidebarVisible() do.
    auto panes = std::make_shared<std::vector<McpSidebarInfo>>();
    panes->push_back({wxS("console"), wxS("The worksheet"), true, false});
    panes->push_back({wxS("structure"), wxS("Table of Contents"), true, true});
    panes->push_back({wxS("variables"), wxS("Variables"), false, true});

    tools.SetSidebarAccess(
      [panes] { return *panes; },
      [panes](const wxString &name, bool show) {
        for (auto &pane : *panes) {
          if (pane.name != name)
            continue;
          if (!show && !pane.canHide)
            return false;
          pane.visible = show;
          return true;
        }
        return false;
      });

    WHEN("ListSidebars() is called") {
      nlohmann::json result = tools.ListSidebars();
      THEN("it reports every pane's stable name, its human-readable "
          "caption, whether it is visible, and whether it may be hidden") {
        REQUIRE(result["sidebars"].size() == 3);
        CHECK(result["sidebars"][0]["name"] == "console");
        CHECK(result["sidebars"][0]["caption"] == "The worksheet");
        CHECK(result["sidebars"][0]["visible"] == true);
        // The one pane that is not hideable, flagged as such up front so an
        // AI never has to discover it by having a call fail.
        CHECK(result["sidebars"][0]["can_hide"] == false);
        CHECK(result["sidebars"][2]["name"] == "variables");
        CHECK(result["sidebars"][2]["visible"] == false);
        CHECK(result["sidebars"][2]["can_hide"] == true);
      }
    }

    WHEN("ShowSidebar() is called for a hidden sidebar") {
      nlohmann::json result = tools.ShowSidebar(Args("name", "variables"));
      THEN("it succeeds and reports the sidebar as visible") {
        CHECK(result["ok"] == true);
        CHECK(result["name"] == "variables");
        CHECK(result["visible"] == true);
      }
      AND_THEN("ListSidebars() agrees, and no other sidebar moved") {
        nlohmann::json listed = tools.ListSidebars();
        CHECK(listed["sidebars"][2]["visible"] == true);
        CHECK(listed["sidebars"][0]["visible"] == true);
        CHECK(listed["sidebars"][1]["visible"] == true);
      }
    }

    WHEN("ShowSidebar() is called for a sidebar that is already visible") {
      nlohmann::json result = tools.ShowSidebar(Args("name", "structure"));
      THEN("it succeeds and changes nothing, rather than toggling it off") {
        CHECK(result["ok"] == true);
        CHECK(result["visible"] == true);
      }
    }

    WHEN("HideSidebar() is called for a visible sidebar") {
      nlohmann::json result = tools.HideSidebar(Args("name", "structure"));
      THEN("it succeeds and reports the sidebar as no longer visible") {
        CHECK(result["ok"] == true);
        CHECK(result["visible"] == false);
      }
    }

    WHEN("HideSidebar() is asked to hide the worksheet itself") {
      THEN("it throws instead of trying -- wxMaximaFrame::ShowPane() "
          "refuses to hide the centre pane and asserts if asked to, so this "
          "has to be caught here, before that point") {
        CHECK_THROWS_AS(tools.HideSidebar(Args("name", "console")),
                        McpToolError);
      }
      AND_THEN("the worksheet is still visible") {
        CHECK(tools.ListSidebars()["sidebars"][0]["visible"] == true);
      }
    }

    WHEN("a sidebar name that does not exist is used") {
      THEN("both tools throw rather than silently doing nothing -- "
          "wxMaximaFrame::ShowPane() ignores an unknown name, which would "
          "otherwise have us report success for a typo") {
        CHECK_THROWS_AS(tools.ShowSidebar(Args("name", "no_such_sidebar")),
                        McpToolError);
        CHECK_THROWS_AS(tools.HideSidebar(Args("name", "no_such_sidebar")),
                        McpToolError);
      }
      AND_THEN("the human-readable caption is not accepted as a name "
              "either: it is translated, so an AI keying off it would stop "
              "working the moment wxMaxima runs in another language") {
        CHECK_THROWS_AS(tools.ShowSidebar(Args("name", "Variables")),
                        McpToolError);
      }
    }

    WHEN("the name argument is missing entirely") {
      THEN("both tools throw McpToolError") {
        CHECK_THROWS_AS(tools.ShowSidebar(nlohmann::json::object()),
                        McpToolError);
        CHECK_THROWS_AS(tools.HideSidebar(nlohmann::json::object()),
                        McpToolError);
      }
    }
  }
}

SCENARIO("McpTools::ListTools() advertises the sidebar tools, and CallTool() "
        "dispatches them by name") {
  McpTools tools(g_ws, g_vars);
  auto panes = std::make_shared<std::vector<McpSidebarInfo>>();
  panes->push_back({wxS("variables"), wxS("Variables"), false, true});
  tools.SetSidebarAccess([panes] { return *panes; },
                         [panes](const wxString &, bool show) {
                           (*panes)[0].visible = show;
                           return true;
                         });

  GIVEN("the advertised tool list") {
    // The temporary ListTools() returns must be held in a named local: a
    // range-for over `tools.ListTools()["tools"]` iterates a json that has
    // already been destroyed, because operator[] yields a reference *into*
    // the temporary rather than the temporary itself, and only the latter
    // would have its lifetime extended before C++23.
    const nlohmann::json toolList = tools.ListTools();
    std::vector<std::string> names;
    for (const auto &tool : toolList["tools"])
      names.push_back(tool["name"].get<std::string>());

    THEN("it contains all three sidebar tools") {
      CHECK(std::find(names.begin(), names.end(), "list_sidebars") !=
            names.end());
      CHECK(std::find(names.begin(), names.end(), "show_sidebar") !=
            names.end());
      CHECK(std::find(names.begin(), names.end(), "hide_sidebar") !=
            names.end());
    }
  }

  GIVEN("a tools/call by name, the way a real MCP client reaches these") {
    THEN("show_sidebar dispatches and actually takes effect") {
      nlohmann::json result =
        tools.CallTool(wxS("show_sidebar"), Args("name", "variables"));
      // CallTool() wraps its payload as an MCP text content block; what
      // matters here is that it reached ShowSidebar() at all.
      REQUIRE(result.contains("content"));
      CHECK((*panes)[0].visible == true);
    }
    AND_THEN("list_sidebars dispatches too") {
      CHECK_NOTHROW(
        tools.CallTool(wxS("list_sidebars"), nlohmann::json::object()));
    }
  }
}

SCENARIO("McpTools offers the Maxima style guide, without touching the "
         "worksheet") {
  McpTools tools(g_ws, g_vars);
  const nlohmann::json toolList = tools.ListTools();
  bool advertised = false;
  for (const auto &tool : toolList["tools"])
    if (tool["name"] == "maxima_style_guide")
      advertised = true;
  CHECK(advertised);

  const nlohmann::json result =
    tools.CallTool(wxS("maxima_style_guide"), nlohmann::json::object());
  REQUIRE(result.contains("content"));
  const std::string text = result["content"][0]["text"].get<std::string>();
  // The guide itself, as Markdown, not a JSON dump of it ...
  CHECK(text.find("# Writing Maxima the way it is meant to be used") == 0);
  // ... with the advice the guide exists for ...
  CHECK(text.find("subst") != std::string::npos);
  // ... and without the skill file's front matter, which is no use here.
  CHECK(text.find("name: maxima") == std::string::npos);
}

class TestApp : public wxApp {
public:
  bool OnInit() override { return true; }
};
wxDECLARE_APP(TestApp);

int main(int argc, char **argv) {
  wxLog::EnableLogging(false);
  wxApp::SetInstance(new TestApp());
  wxEntryStart(argc, argv);
  wxTheApp->CallOnInit();

  g_bmp = new wxBitmap(800, 600);
  g_dc = new wxMemoryDC();
  g_dc->SelectObject(*g_bmp);
  g_cfg = new Configuration(g_dc);
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(800, 600));
  g_frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  g_ws = new Worksheet(g_frame, wxID_ANY, g_cfg, wxDefaultPosition, wxDefaultSize,
                       /*reactToEvents=*/false);
  g_cfg->SetWorkSheet(g_ws);
  g_vars = new Variablespane(g_frame, wxID_ANY);

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
