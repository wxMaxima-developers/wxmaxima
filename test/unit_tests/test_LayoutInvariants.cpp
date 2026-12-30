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
  Layout idempotency invariants.

  Guards against the recurring "cell marked valid with stale geometry" family
  of layout bugs (matrix column widths after a cancelled layout, ParenCell /
  ListCell spacing after zoom changes): after ANY sequence of configuration
  changes (zoom, canvas size), letting the layout converge must yield exactly
  the same geometry as laying out a freshly parsed copy of the same content
  under the final configuration. If any cell in the tree reports
  NeedsRecalculation()==false while holding geometry from an older
  configuration, the comparison fails and names the divergent cell.

  The math content is parsed through the real MathParser from output captured
  from a live Maxima session (a list with subscripted variables, strings and
  hidden multiplications - the constructs from the 2026-07 layout bug
  reports), so the test exercises genuine nested ParenCell/ListCell trees.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/frame.h>
#include <wx/log.h>
#include <wx/filename.h>

#include "Configuration.h"
#include "MathParser.h"
#include "worksheet/Worksheet.h"
#include "cells/Cell.h"
#include "cells/GroupCell.h"
#include "cells/MatrCell.h"
#include "cells/LongNumberCell.h"
#include "cells/ProductCell.h"
#include "cells/SetCell.h"
#include "cells/TextCell.h"
#include "cells/ImgCellBase.h"
#include "cells/MatrixScrollHost.h"
#include "worksheet/MatrixScrollbars.h"
#include "graphical_io/OutCommon.h"

#include <wx/region.h>
#include <wx/scrolwin.h>
#include <wx/dcgraph.h>
#include <wx/graphics.h>

#include <cstdlib>
#include <limits>
#include <vector>
#ifndef _WIN32
#endif

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;
Worksheet *g_ws = nullptr;
} // namespace

// Maxima output (via wxMathML.lisp) for
//   f_aa\,bb\+cc[ff]=[min=11.1111*10^3,...,Fail=0.00111*10^3*"ppm"];
//   E_Oooooo\,Dddddd*R_1000;
// - a ListCell of equations with subscripted names, a string and hidden
// multiplications, i.e. the constructs from the 2026-07 layout bug reports.
static const char *const richMathXml =
  R"(<mth><lbl altCopy="%o1">(%o1) </lbl><munder><mrow><munder altCopy="f_aa\,bb\+cc"><mrow><mi>f</mi></mrow><mrow><mi>aa,bb+cc</mi></mrow></munder></mrow><mrow><mi>ff</mi></mrow></munder><mo>=</mo><mrow list="true"><t listdelim="true">[</t><mrow><mi>min</mi><mo>=</mo><mn>11111.1</mn></mrow><mo>,</mo><mrow><mi>typ</mi><mo>=</mo><mn>22222.2</mn></mrow><mo>,</mo><mrow><mi>max</mi><mo>=</mo><mn>33333.3</mn></mrow><mo>,</mo><mrow><mi>Fail</mi><mo>=</mo><mn>1.11</mn><h>*</h><st>ppm</st></mrow><t listdelim="true">]</t></mrow><lbl altCopy="%o2">(%o2) </lbl><munder altCopy="E_Oooooo\,Dddddd"><mrow><mi>E</mi></mrow><mrow><mi>Oooooo,Dddddd</mi></mrow></munder><h>*</h><munder altCopy="R_1000"><mrow><mi>R</mi></mrow><mrow><mi>1000</mi></mrow></munder></mth>)";

// Builds a code group whose output is the rich math tree above.
static std::unique_ptr<GroupCell> MakeRichGroup() {
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE,
                                           wxS("f_aa\\,bb\\+cc[ff];"));
  MathParser parser(g_cfg);
  auto output = parser.ParseLine(wxString::FromUTF8(richMathXml));
  REQUIRE(output != nullptr);
  group->AppendOutput(std::move(output));
  return group;
}

// One cell's geometry plus where it sits in the tree walk, for failure output.
struct CellGeometry {
  wxString description;
  int width, height, center;
  bool operator==(const CellGeometry &o) const {
    return width == o.width && height == o.height && center == o.center;
  }
};

// Records the geometry of every cell reachable from "list" (following both the
// sibling chain and all inner cells, i.e. the full tree).
static void CollectGeometry(Cell *list, const wxString &path,
                            std::vector<CellGeometry> &out) {
  int idx = 0;
  for (Cell *c = list; c != nullptr; c = c->GetNext(), ++idx) {
    wxString here = wxString::Format(wxS("%s/%d:%s"), path, idx,
                                     c->GetInfo().GetName());
    out.push_back({here, c->GetWidth(), c->GetHeight(), c->GetCenter()});
    int innerIdx = 0;
    for (Cell &inner : OnInner(c))
      CollectGeometry(&inner, here + wxString::Format(wxS("(%d)"), innerIdx++),
                      out);
  }
}

static std::vector<CellGeometry> GroupGeometry(GroupCell *group) {
  std::vector<CellGeometry> out;
  out.push_back({wxS("group"), group->GetWidth(), group->GetHeight(),
                 group->GetCenter()});
  CollectGeometry(group->GetOutput(), wxS("out"), out);
  return out;
}

// REQUIREs that both trees have identical geometry, naming the first cell that
// differs (the cell whose stale size survived the configuration change).
static void RequireSameGeometry(const std::vector<CellGeometry> &converged,
                                const std::vector<CellGeometry> &fresh) {
  REQUIRE(converged.size() == fresh.size());
  for (size_t i = 0; i < converged.size(); i++) {
    INFO("divergent cell: " << converged[i].description.utf8_str()
         << " converged " << converged[i].width << "x" << converged[i].height
         << " center " << converged[i].center << " vs fresh "
         << fresh[i].width << "x" << fresh[i].height << " center "
         << fresh[i].center);
    CHECK(converged[i] == fresh[i]);
  }
}

// RecalculateList() invalidates the list caches (GetLineWidth(),
// GetCenterList(), GetMaxDrop()) once for the whole list rather than after
// each cell; this checks that none is left stale, including those of cells in
// the middle of the line and those whose own size didn't change.
SCENARIO("A line recalculated at another font size has no stale list caches") {
  GIVEN("a long line of cells, laid out at 10 points, its caches filled") {
    MathParser parser(g_cfg);
    wxString xml = wxS("<mth>");
    for (int i = 0; i < 40; ++i)
      xml += wxString::Format(wxS("<mi>a%d</mi><mo>+</mo>"), i);
    xml += wxS("<mn>1</mn></mth>");
    auto list = parser.ParseLine(xml);
    REQUIRE(list != nullptr);
    list->RecalculateList(AFontSize(10));
    std::vector<const Cell *> cells;
    for (const Cell *cell = list.get(); cell; cell = cell->GetNext())
      cells.push_back(cell);
    REQUIRE(cells.size() > 40);
    for (const Cell *cell : cells)
      (void)cell->GetLineWidth();
    WHEN("it is recalculated at 20 points") {
      list->RecalculateList(AFontSize(20));
      THEN("every cell's line width is the sum of the widths from it on") {
        wxCoord rest = 0;
        for (auto cell = cells.rbegin(); cell != cells.rend(); ++cell) {
          rest += (*cell)->GetWidth();
          CHECK((*cell)->GetLineWidth() == rest);
        }
      }
      THEN("the line's height is that of its tallest cell") {
        wxCoord center = 0, drop = 0;
        for (const Cell *cell : cells) {
          center = std::max(center, cell->GetCenter());
          drop = std::max(drop, cell->GetHeight() - cell->GetCenter());
        }
        CHECK(list->GetCenterList() == center);
        CHECK(list->GetMaxDrop() == drop);
      }
    }
  }
}

SCENARIO("Zoom change detected only via the config counter relayouts every nested cell") {
  // This is the path production code takes whenever a zoom / print scale
  // change is applied WITHOUT manually resetting the whole tree (e.g.
  // Configuration::SetZoomFactor_temporarily used by the print/copy-as-bitmap
  // code): every cell must notice via ConfigChanged() and recompute. A cell
  // that re-marks itself valid without recomputing its inner list keeps its
  // stale size and diverges from the freshly laid out reference.
  g_cfg->SetCanvasSize(wxSize(900, 600));

  GIVEN("a rich math group laid out at zoom 1.0") {
    g_cfg->SetZoomFactor(1.0);
    auto group = MakeRichGroup();
    group->Recalculate();

    WHEN("the zoom changes to 1.5 and the layout re-converges") {
      g_cfg->SetZoomFactor(1.5);
      group->Recalculate();

      THEN("its geometry equals that of a fresh layout at zoom 1.5") {
        auto fresh = MakeRichGroup();
        fresh->Recalculate();
        RequireSameGeometry(GroupGeometry(group.get()),
                            GroupGeometry(fresh.get()));
      }
    }
    g_cfg->SetZoomFactor(1.0);
  }
}

SCENARIO("An app-style zoom (full tree reset) relayouts every nested cell") {
  // The Worksheet::SetZoomFactor path: fonts changed + sizes reset + caches
  // cleared, then recalculate.
  g_cfg->SetCanvasSize(wxSize(900, 600));

  GIVEN("a rich math group laid out at zoom 1.0") {
    g_cfg->SetZoomFactor(1.0);
    auto group = MakeRichGroup();
    group->Recalculate();

    WHEN("zoom 1.5 is applied the way Worksheet::SetZoomFactor does") {
      g_cfg->SetZoomFactor(1.5);
      group->FontsChangedList();
      group->ResetSizeList();
      group->ClearCacheList();
      group->Recalculate();

      THEN("its geometry equals that of a fresh layout at zoom 1.5") {
        auto fresh = MakeRichGroup();
        fresh->Recalculate();
        RequireSameGeometry(GroupGeometry(group.get()),
                            GroupGeometry(fresh.get()));
      }
    }
    g_cfg->SetZoomFactor(1.0);
  }
}

SCENARIO("A narrow-wide canvas round trip restores the original layout") {
  // Shrinking the canvas forces the break-up pipeline (2D cells linearized,
  // lines wrapped); widening it back must restore exactly the wide layout.
  // Leftover break-state or stale widths from the narrow pass diverge here.
  GIVEN("a rich math group laid out at a wide canvas, zoom 1.5") {
    g_cfg->SetZoomFactor(1.5);
    g_cfg->SetCanvasSize(wxSize(900, 600));
    auto group = MakeRichGroup();
    group->Recalculate();

    WHEN("the canvas narrows enough to break up cells, then widens again") {
      g_cfg->SetCanvasSize(wxSize(220, 600));
      group->Recalculate();
      g_cfg->SetCanvasSize(wxSize(900, 600));
      group->Recalculate();

      THEN("its geometry equals that of a fresh layout at the wide canvas") {
        auto fresh = MakeRichGroup();
        fresh->Recalculate();
        RequireSameGeometry(GroupGeometry(group.get()),
                            GroupGeometry(fresh.get()));
      }
    }
    g_cfg->SetZoomFactor(1.0);
  }
}

SCENARIO("A special matrix with row/column names but no entries does not crash on draw") {
  // MathParser sets a matrix's special / rownames / colnames flags purely from
  // the .wxmx XML attributes, independent of whether the matrix actually has
  // any rows or columns. A corrupt (or hand-crafted) document can thus yield a
  // "special" matrix carrying rownames/colnames but zero columns/rows, whose
  // per-column width / per-row drop-center vectors stay empty. MatrCell::Draw
  // used to index those empty vectors with .at(0) when drawing the row/column
  // separator lines - an out-of-range throw that, uncaught in the paint path,
  // terminated wxMaxima. Reproduce that exact state and require Draw to survive.
  GIVEN("a special 0x0 matrix that claims to have row and column names") {
    auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("m;"));
    auto matrOwned = std::make_unique<MatrCell>(group.get(), g_cfg);
    MatrCell *matr = matrOwned.get();
    matr->SetStyle(TS_VARIABLE);
    matr->SetSpecialFlag(true);
    matr->RowNames(true);
    matr->ColNames(true);
    matr->SetDimension(); // m_matHeight == 0 -> m_matWidth stays 0, vectors empty
    group->AppendOutput(std::move(matrOwned));
    group->Recalculate();
    matr->SetCurrentPoint(wxPoint(50, 50)); // give it a valid on-screen position

    WHEN("it is drawn") {
      NoClipToDrawRegion noClip(g_cfg); // force DrawThisCell() to actually draw
      THEN("drawing does not throw") {
        REQUIRE_NOTHROW(matr->Draw(g_dc, g_dc));
      }
    }
  }
}

// Maxima-style output for the nested construct from the 2026-07 "parenthesis
// narrower than its content" reports: a parenthesis containing a fraction
// whose numerator holds another parenthesized fraction with subscripted
// variables. The nesting means the inner cells must be laid out at reduced
// font sizes, and a narrow canvas breaks up the nesting levels in several
// waves - the outer cells first, then (at the font size that grew back to
// full in the linearized form) the inner ones. A cell whose break-up happens
// in a later wave sits below ancestors that already consider themselves laid
// out; if those ancestors skip the recursion, the cell is re-measured behind
// their back at whatever font size it happens to remember.
static const char *const nestedFracXml =
  R"(<mth><lbl altCopy="%o1">(%o1) </lbl><p><f><r><p><f><r><i><r><mi>x</mi></r><r><mn>1</mn></r></i><mo>+</mo><mi>aLongVariableName</mi></r><r><i><r><mi>y</mi></r><r><mn>2</mn></r></i><mo>+</mo><mi>anotherLongName</mi></r></f><mo>+</mo><mi>moreNumeratorContent</mi></p></r><r><mi>denominatorName</mi><mo>+</mo><mn>1234.5678</mn></r></f><mo>+</mo><mi>tailTerm</mi></p></mth>)";

// Builds a code group whose output is the nested fraction tree above.
static std::unique_ptr<GroupCell> MakeNestedFracGroup() {
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE,
                                           wxS("nested;"));
  MathParser parser(g_cfg);
  auto output = parser.ParseLine(wxString::FromUTF8(nestedFracXml));
  REQUIRE(output != nullptr);
  group->AppendOutput(std::move(output));
  return group;
}

// CHECKs, for every cell reachable from "list", that the cell would draw at
// the font size the surrounding layout was computed with - the invariant
// Cell::Draw() checks in debug mode. A violation is the "text inside a 2D
// fraction shown at full size / parenthesis narrower than its content" bug.
static void RequireExpectedFontSizes(Cell *list, const wxString &path) {
  int idx = 0;
  for (Cell *c = list; c != nullptr; c = c->GetNext(), ++idx) {
    wxString here = wxString::Format(wxS("%s/%d:%s"), path, idx,
                                     c->GetInfo().GetName());
    INFO("cell measured at a different font size than its owner dictated: "
         << here.utf8_str());
    CHECK(c->FontSizeMatchesExpectation());
    int innerIdx = 0;
    for (Cell &inner : OnInner(c))
      RequireExpectedFontSizes(
          &inner, here + wxString::Format(wxS("(%d)"), innerIdx++));
  }
}

SCENARIO("Nested fractions keep their reduced font sizes through partial break-ups") {
  GIVEN("nested parens/fractions/subscripts laid out at a wide canvas") {
    g_cfg->SetZoomFactor(1.0);
    g_cfg->SetCanvasSize(wxSize(900, 600));
    auto group = MakeNestedFracGroup();
    group->Recalculate();
    RequireExpectedFontSizes(group->GetOutput(), wxS("out"));

    // Different widths hit different partial break-up depths; each one must
    // leave a self-consistent layout.
    const int narrowWidth = GENERATE(400, 300, 240);

    WHEN("the canvas narrows, breaking up part of the nesting") {
      INFO("narrow canvas width: " << narrowWidth);
      g_cfg->SetCanvasSize(wxSize(narrowWidth, 600));
      group->Recalculate();

      THEN("every cell is sized at the font size its owner dictated") {
        RequireExpectedFontSizes(group->GetOutput(), wxS("out"));
      }

      THEN("after widening again, geometry equals a fresh wide layout") {
        g_cfg->SetCanvasSize(wxSize(900, 600));
        group->Recalculate();
        RequireExpectedFontSizes(group->GetOutput(), wxS("out"));
        auto fresh = MakeNestedFracGroup();
        fresh->Recalculate();
        RequireSameGeometry(GroupGeometry(group.get()),
                            GroupGeometry(fresh.get()));
      }
    }
  }
}

// A subscript whose base is a wide parenthesized fraction (with subscripted
// variables inside), followed by a subscript whose *index* is one - i.e.
// ((x_1+...)/(y_2+...))_k and a_((...)/(...)). A SubCell has no linear form:
// it is always drawn in 2D, and so is everything inside it.
static const char *const subscriptedFracXml =
  R"(<mth><lbl altCopy="%o1">(%o1) </lbl><i><r><p><f><r><i><r><mi>x</mi></r><r><mn>1</mn></r></i><mo>+</mo><mi>aLongVariableName</mi><mo>+</mo><mi>moreNumeratorContent</mi></r><r><i><r><mi>y</mi></r><r><mn>2</mn></r></i><mo>+</mo><mi>anotherLongName</mi><mo>+</mo><mi>denominatorName</mi></r></f></p></r><r><mi>k</mi></r></i><mo>+</mo><i><r><mi>a</mi></r><r><p><f><r><i><r><mi>x</mi></r><r><mn>1</mn></r></i><mo>+</mo><mi>aVeryLongVariableNameInTheIndex</mi><mo>+</mo><mi>moreIndexContent</mi></r><r><mi>anotherLongName</mi><mo>+</mo><mn>1234.5678</mn><mo>+</mo><mi>andSomeMore</mi></r></f></p></r></i></mth>)";

// CHECKs that no cell reachable from "list" is broken into lines unless every
// one of its ancestors is broken, too. Only a broken cell hands its contents
// to the flattened draw list (OnDrawList()), so a broken cell below a cell that
// is still drawn in 2D is neither positioned nor drawn by anyone, is never
// unbroken again by UnBreakUpCells() (which walks the same draw list), and its
// 2D owner still sizes itself for the linear form's zero width.
static void RequireBrokenOnlyBelowBroken(Cell *list, const wxString &path,
                                         bool ancestorsBroken) {
  int idx = 0;
  for (Cell *c = list; c != nullptr; c = c->GetNext(), ++idx) {
    wxString here = wxString::Format(wxS("%s/%d:%s"), path, idx,
                                     c->GetInfo().GetName());
    INFO("cell broken into lines inside a cell drawn in 2D: "
         << here.utf8_str());
    if (!ancestorsBroken)
      CHECK_FALSE(c->IsBrokenIntoLines());
    int innerIdx = 0;
    for (Cell &inner : OnInner(c))
      RequireBrokenOnlyBelowBroken(
          &inner, here + wxString::Format(wxS("(%d)"), innerIdx++),
          ancestorsBroken && c->IsBrokenIntoLines());
  }
}

SCENARIO("Nothing inside a subscript is broken into lines") {
  GIVEN("subscripts containing wide parenthesized fractions") {
    g_cfg->SetZoomFactor(1.0);
    g_cfg->SetCanvasSize(wxSize(900, 600));
    MathParser parser(g_cfg);
    auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE,
                                             wxS("subscripted;"));
    auto output = parser.ParseLine(wxString::FromUTF8(subscriptedFracXml));
    REQUIRE(output != nullptr);
    group->AppendOutput(std::move(output));
    group->Recalculate();

    const int narrowWidth = GENERATE(600, 400, 300, 200);

    WHEN("the canvas is too narrow for them") {
      INFO("narrow canvas width: " << narrowWidth);
      g_cfg->SetCanvasSize(wxSize(narrowWidth, 600));
      group->Recalculate();

      THEN("the subscripts' contents stay in 2D, like the subscripts") {
        RequireBrokenOnlyBelowBroken(group->GetOutput(), wxS("out"), true);
        RequireExpectedFontSizes(group->GetOutput(), wxS("out"));
      }
    }
  }
}

// Builds a worksheet of "count" one-line code groups in g_ws and lays it out.
// Returns the group at "index" (0-based) for the scenario to operate on.
static GroupCell *BuildWorksheet(int count, int index) {
  GroupCell *last = nullptr;
  for (int i = 0; i < count; i++)
    last = g_ws->InsertGroupCells(
      std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE,
                                  wxString::Format(wxS("x%d;"), i)),
      last);
  g_ws->RecalculateIfNeeded();
  REQUIRE(g_ws->GetLastCellsVisited() == count);
  GroupCell *cell = g_ws->GetTree();
  for (int i = 0; i < index; i++)
    cell = cell->GetNext();
  REQUIRE(cell != nullptr);
  return cell;
}

SCENARIO("Editing operations on one cell do not visit the cells above it") {
  // Guards the "stray whole-worksheet recalculation" regression: operations
  // that change the tree at one known position must schedule the layout pass
  // from that position (RequestRecalculation(cell)), not from the tree top
  // (the no-argument RequestRecalculation()). The layout pass counts the
  // cells it visited; a count spanning the whole document means some caller
  // fell back to a global recalculation.
  g_cfg->SetCanvasSize(wxSize(900, 600));

  GIVEN("a worksheet of 10 code groups, fully laid out") {
    GroupCell *sixth = BuildWorksheet(10, 5);

    WHEN("the 6th group is deleted") {
      g_ws->DeleteRegion(sixth, sixth);
      g_ws->RecalculateIfNeeded();

      THEN("the layout pass starts at the cell before it") {
        // 9 cells remain; the pass may only span the deletion point (the
        // 5th cell) to the end = 5 cells. The 4 cells above must not even
        // be visited.
        CHECK(g_ws->GetLastCellsVisited() <= 5);
        CHECK(g_ws->GetLastCellsVisited() >= 1);
      }
    }

    WHEN("a new group is inserted after the 6th group") {
      g_ws->InsertGroupCells(
        std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("new;")), sixth);
      g_ws->RecalculateIfNeeded();

      THEN("the layout pass starts at the new cell") {
        // 11 cells now; the pass may only span the new cell (7th) to the
        // end = 5 cells.
        CHECK(g_ws->GetLastCellsVisited() <= 5);
        CHECK(g_ws->GetLastCellsVisited() >= 1);
      }
    }

    WHEN("ReplaceAll changes only the 6th group's input") {
      // The cells are named x0; .. x9;, so this matches exactly one cell.
      // Each changed group's ResetSize() notifies the layout engine itself;
      // ReplaceAll must not fall back to a whole-worksheet recalculation.
      REQUIRE(g_ws->ReplaceAll(wxS("x5"), wxS("y5"), true, true, false) == 1);
      g_ws->RecalculateIfNeeded();

      THEN("the layout pass doesn't visit the cells above the change") {
        CHECK(g_ws->GetLastCellsVisited() <= 5);
        CHECK(g_ws->GetLastCellsVisited() >= 1);
      }
    }

    g_ws->DestroyTree();
  }
}

// Maxima output (via wxMathML.lisp's wxxml-matchfix handler for $set) for
//   {1,2,3};
// -- a SetCell wrapping three plain numbers, small enough to never need to be
// broken into lines.
static const char *const setMathXml =
  R"(<mth><lbl altCopy="%o1">(%o1) </lbl><mrow set="true"><t listdelim="true">{</t><mrow><n>1</n></mrow><mo>,</mo><mrow><n>2</n></mrow><mo>,</mo><mrow><n>3</n></mrow><t listdelim="true">}</t></mrow></mth>)";

SCENARIO("A SetCell positions its brace and content cells (GH #2270)") {
  // SetCell::SetCurrentPoint() used to shadow the inherited
  // ListCell::SetCurrentPoint() with an override that positioned only the
  // SetCell itself, never m_open/m_innerCell/m_close -- leaving those
  // children at their default, never-positioned {-1,-1} sentinel and
  // drawing them nowhere near the set's own bounding box (GH #2270: a set
  // rendering as completely blank output, despite computing the right
  // value). GetCurrentPoint() defaults to {-1,-1} (see Cell::m_currentPoint),
  // so a child cell left at that sentinel after layout is the direct,
  // reproducible symptom of the bug.
  g_cfg->SetCanvasSize(wxSize(900, 600));
  g_cfg->SetZoomFactor(1.0);

  GIVEN("a group whose output is a small set") {
    auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("{1,2,3};"));
    MathParser parser(g_cfg);
    auto output = parser.ParseLine(wxString::FromUTF8(setMathXml));
    REQUIRE(output != nullptr);
    group->AppendOutput(std::move(output));
    group->Recalculate();
    group->SetCurrentPoint(wxPoint(50, 50));

    Cell *setCell = group->GetOutput();
    REQUIRE(setCell != nullptr);
    REQUIRE(dynamic_cast<SetCell *>(setCell) != nullptr);

    THEN("the set is not broken into lines and has a real, positive size") {
      CHECK_FALSE(setCell->IsBrokenIntoLines());
      CHECK(setCell->GetWidth() > 0);
      CHECK(setCell->GetHeight() > 0);
    }

    THEN("its opening brace, content and closing brace are all positioned") {
      std::vector<Cell *> pieces;
      for (Cell &piece : OnInner(setCell))
        pieces.push_back(&piece);
      REQUIRE(pieces.size() == 3);
      Cell *open = pieces[0];
      Cell *inner = pieces[1];
      Cell *close = pieces[2];

      // None of the three may be left at the "never positioned" sentinel.
      CHECK(open->GetCurrentPoint() != wxPoint(-1, -1));
      CHECK(inner->GetCurrentPoint() != wxPoint(-1, -1));
      CHECK(close->GetCurrentPoint() != wxPoint(-1, -1));

      // The three pieces must be laid out left to right, inside the set's
      // own bounding box, in that order -- not off in some stale location.
      const int left = setCell->GetCurrentPoint().x;
      const int right = left + setCell->GetWidth();
      CHECK(open->GetCurrentPoint().x >= left);
      CHECK(open->GetCurrentPoint().x < inner->GetCurrentPoint().x);
      CHECK(inner->GetCurrentPoint().x < close->GetCurrentPoint().x);
      CHECK(close->GetCurrentPoint().x < right);
    }
  }
}

// Maxima output (via wxMathML.lisp's wxxml-matchfix handler for $set) for
//   {x, sqrt(x^2+1)};
// -- the odelin()-style set from GH #2282: at least one element (the sqrt)
// isn't a bare alphanumeric token, so SetCell::ToTeX() takes its
// \left/\right branch.
static const char *const setWithSqrtMathXml =
  R"(<mth><lbl altCopy="%o1">(%o1) </lbl><mrow set="true"><t listdelim="true">{</t><mrow><mi>x</mi></mrow><mo>,</mo><mrow><q><mrow><msup><mi>x</mi><mn>2</mn></msup><mo>+</mo><mn>1</mn></mrow></q></mrow><t listdelim="true">}</t></mrow></mth>)";

SCENARIO("A SetCell's LaTeX export escapes its braces (GH #2282)") {
  // SetCell::ToTeX() used to emit "\left{ ... \right} " for a set whose
  // content needs \left/\right sizing -- but LaTeX's \left/\right require
  // an escaped "\{"/"\}" to mean a literal brace; a bare "{" after \left is
  // TeX's own group-opening character instead, so the exported code failed
  // to compile. ListCell's analogous "\left[ ... \right] " is correct
  // as-is: "["/"]" are already literal delimiters in TeX, unlike "{"/"}",
  // so this bug is specific to SetCell.
  GIVEN("a group whose output is a set containing a sqrt") {
    auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE,
                                             wxS("{x, sqrt(x^2+1)};"));
    MathParser parser(g_cfg);
    auto output = parser.ParseLine(wxString::FromUTF8(setWithSqrtMathXml));
    REQUIRE(output != nullptr);
    group->AppendOutput(std::move(output));

    Cell *setCell = group->GetOutput();
    REQUIRE(dynamic_cast<SetCell *>(setCell) != nullptr);

    THEN("the exported LaTeX escapes both braces") {
      const wxString tex = setCell->ToTeX();
      CHECK(tex.Contains(wxS("\\left\\{")));
      CHECK(tex.Contains(wxS("\\right\\}")));
      CHECK_FALSE(tex.Contains(wxS("\\left{")));
      CHECK_FALSE(tex.Contains(wxS("\\right}")));
    }
  }
}

// Maxima output (via wxMathML.lisp's wxxml-sum handler for %product) for
//   product(k,k,1,n);
// -- a ProductCell with a non-empty upper limit ("n"), so
// GetMaximaCommandName() must return "product(", never SumCell's own
// "sum(".
// needsparen="true" so DisplayedBase() is m_paren itself (index 1 below) --
// with needsparen="false" DisplayedBase() would be m_paren's bare inner
// cell instead, which GetInnerCell(1) does not return.
static const char *const productMathXml =
  R"(<mth><lbl altCopy="%o1">(%o1) </lbl><sm type="prod" needsparen="true"><mrow><mi>k</mi><mo>=</mo><mn>1</mn></mrow><mrow><mi>n</mi></mrow><mrow><mi>k</mi></mrow></sm></mth>)";

SCENARIO("A limit places its name, its variable and its function") {
  // LimitCell::SetCurrentPoint() only positioned the cell itself and Draw()
  // computed the parts' places without using them, so a limit was a blank
  // space of the right size -- as SetCell (GH #2270) and ProductCell once were.
  g_cfg->SetCanvasSize(wxSize(900, 600));
  g_cfg->SetZoomFactor(1.0);
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE,
                                           wxS("'limit(f,x,0);"));
  MathParser parser(g_cfg);
  auto output = parser.ParseLine(
    wxS("<mth><lbl>(%o1) </lbl><lm><r><fnm>lim</fnm></r><r><v>x</v><fnm>-></fnm><n>0</n></r>"
        "<r><v>f</v></r></lm></mth>"));
  REQUIRE(output != nullptr);
  group->AppendOutput(std::move(output));
  group->Recalculate();
  group->SetCurrentPoint(wxPoint(50, 50));
  const Cell *limit = group->GetOutput();
  REQUIRE(limit != nullptr);
  REQUIRE(!limit->IsBrokenIntoLines());

  const Cell *base = nullptr, *under = nullptr, *name = nullptr;
  for (const Cell &inner : OnInner(limit)) {
    const wxString text = inner.ListToString();
    if (text == wxS("f"))
      base = &inner;
    else if (text == wxS("x->0"))
      under = &inner;
    else if (text == wxS("lim"))
      name = &inner;
  }
  REQUIRE(base != nullptr);
  REQUIRE(under != nullptr);
  REQUIRE(name != nullptr);

  const wxRect area = limit->GetRect();
  for (const Cell *part : {base, under, name}) {
    INFO(part->ListToString());
    for (const Cell &cell : OnList(part)) {
      const wxRect rect = cell.GetRect();
      CHECK(rect.GetLeft() >= area.GetLeft());
      CHECK(rect.GetRight() <= area.GetRight());
      CHECK(rect.GetTop() >= area.GetTop());
      CHECK(rect.GetBottom() <= area.GetBottom());
    }
  }
  CHECK(under->GetCurrentPoint().y > name->GetCurrentPoint().y);
  CHECK(base->GetCurrentPoint().x > name->GetCurrentPoint().x);
}

SCENARIO("A ProductCell positions its symbol/limits/base and breaks up with the right command name") {
  // Two independent bugs, both from calling a virtual function where it
  // can't reach ProductCell's override:
  //
  // 1. SumCell::MakeBreakUpCells() (then run from SumCell's own constructor;
  //    since 2026-12 only when the cell is first broken into lines)
  //    built m_open's text from GetMaximaCommandName() -- a virtual call
  //    made during a base class constructor, which can never dispatch to
  //    ProductCell::GetMaximaCommandName() since the derived part of the
  //    object doesn't exist yet. m_open ended up permanently reading
  //    "sum("/"lsum(", even for a product, no matter how the cell was
  //    later broken into lines.
  // 2. ProductCell::SetCurrentPoint()/Draw() only called
  //    Cell::SetCurrentPoint()/Cell::Draw(), skipping SumCell's own
  //    implementations entirely -- the ones that actually position/paint
  //    the operator glyph, the limits and the base. The exact same
  //    "override does strictly less than what it shadows" shape as the
  //    SetCell bug (GH #2270) right above this scenario: an unbroken
  //    ProductCell rendered as nothing at all.
  g_cfg->SetCanvasSize(wxSize(900, 600));
  g_cfg->SetZoomFactor(1.0);

  GIVEN("a group whose output is product(k,k,1,n)") {
    auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE,
                                             wxS("product(k,k,1,n);"));
    MathParser parser(g_cfg);
    auto output = parser.ParseLine(wxString::FromUTF8(productMathXml));
    REQUIRE(output != nullptr);
    group->AppendOutput(std::move(output));
    group->Recalculate();
    group->SetCurrentPoint(wxPoint(50, 50));

    ProductCell *prod = dynamic_cast<ProductCell *>(group->GetOutput());
    REQUIRE(prod != nullptr);

    THEN("unbroken, its symbol/limits/base are all positioned, not left at the sentinel") {
      CHECK_FALSE(prod->IsBrokenIntoLines());
      CHECK(prod->GetWidth() > 0);
      CHECK(prod->GetHeight() > 0);

      // Index 1 = m_paren (the base), 8 = m_over (upper limit),
      // 9 = m_under (lower limit) -- see SumCell::GetInnerCell().
      Cell *base = prod->GetInnerCell(1);
      Cell *over = prod->GetInnerCell(8);
      Cell *under = prod->GetInnerCell(9);
      REQUIRE(base != nullptr);
      REQUIRE(over != nullptr);
      REQUIRE(under != nullptr);
      CHECK(base->GetCurrentPoint() != wxPoint(-1, -1));
      CHECK(over->GetCurrentPoint() != wxPoint(-1, -1));
      CHECK(under->GetCurrentPoint() != wxPoint(-1, -1));
    }

    THEN("broken into lines, its command name is product(, never sum(") {
      REQUIRE(prod->BreakUp());
      Cell *open = prod->GetBrokenCell(0);
      REQUIRE(open != nullptr); // flawfinder: ignore -- "open" is a glyph cell, not a file open
      CHECK(open->ToString() == wxS("product("));
    }
  }
}

SCENARIO("A linear power has no gap between its caret and its exponent") {
  // ExptCell's linear form is x, ^, (, exponent, ) with the parentheses
  // hidden around a simple exponent. Hidden cells used to take a quarter
  // em, as a hidden multiplication sign should, so x^12 read as "x^ 12".
  g_cfg->SetCanvasSize(wxSize(900, 600));
  g_cfg->SetZoomFactor(1.0);
  const auto strategy = g_cfg->GetLayoutStrategy();
  g_cfg->SetLayoutStrategy(Configuration::LayoutStrategy::layoutPrefer1D);

  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("2*x^12;"));
  MathParser parser(g_cfg);
  parser.SetGroup(group.get());
  group->AppendOutput(parser.ParseLine(
    wxS("<mth><lbl altCopy=\"%o1\">(%o1) </lbl>"
        "<n>2</n><h>*</h><e><v>x</v><n>12</n></e></mth>")));
  group->Recalculate();
  group->SetCurrentPoint(wxPoint(50, 50));

  std::vector<const Cell *> cells;
  for (const Cell &cell : OnDrawList(group->GetOutput()))
    cells.push_back(&cell);
  auto find = [&cells](const wxString &text) -> size_t {
    for (size_t i = 0; i < cells.size(); i++)
      if (cells[i]->ToString() == text)
        return i;
    return cells.size();
  };
  const size_t caret = find(wxS("^"));
  const size_t exponent = find(wxS("12"));
  const size_t multSign = find(wxS("*"));
  REQUIRE(caret < cells.size());
  REQUIRE(exponent < cells.size());
  REQUIRE(multSign < cells.size());

  THEN("the exponent starts where the caret ends") {
    CHECK(cells[exponent]->GetCurrentPoint().x ==
          cells[caret]->GetCurrentPoint().x + cells[caret]->GetWidth());
  }
  THEN("a hidden multiplication sign still leaves a gap") {
    CHECK(cells[multSign]->GetWidth() > 0);
  }
  g_cfg->SetLayoutStrategy(strategy);
}

namespace {
//! A group whose output is just the number Maxima sent as \<mn\>number\</mn\>
std::unique_ptr<GroupCell> NumberOutput(const wxString &number) {
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("x;"));
  MathParser parser(g_cfg);
  parser.SetGroup(group.get());
  auto output = parser.ParseLine(
    wxS("<mth><lbl altCopy=\"%o1\">(%o1) </lbl><mn>") + number +
    wxS("</mn></mth>"));
  group->AppendOutput(std::move(output));
  group->Recalculate();
  return group;
}

//! The width of number's output cell(s), with digit grouping on or off
wxCoord NumberWidth(const wxString &number, bool grouping) {
  g_cfg->DigitGrouping(grouping);
  auto group = NumberOutput(number);
  Cell *cell = group->GetOutput();
  REQUIRE(cell != nullptr);
  return cell->GetWidth();
}
} // namespace

SCENARIO("Output numbers get gaps between their digit groups, on screen only (GH #192)") {
  g_cfg->SetCanvasSize(wxSize(900, 600));
  g_cfg->SetZoomFactor(1.0);
  const bool grouping = g_cfg->DigitGrouping();
  const long minDigits = g_cfg->DigitGroupingMinDigits();
  const bool showAllDigits = g_cfg->ShowAllDigits();
  const bool lineBreaks = g_cfg->LineBreaksInLongNums();
  g_cfg->DigitGroupingMinDigits(5);

  GIVEN("a 7-digit number") {
    THEN("grouping makes it wider") {
      CHECK(NumberWidth(wxS("1234567"), true) >
            NumberWidth(wxS("1234567"), false));
    }
    THEN("its text, which copying and exporting use, has no gaps") {
      g_cfg->DigitGrouping(true);
      auto group = NumberOutput(wxS("1234567"));
      CHECK(group->GetOutput()->ToString() == wxS("1234567"));
    }
  }
  GIVEN("a number shorter than the minimum length") {
    THEN("grouping changes nothing") {
      CHECK(NumberWidth(wxS("2026"), true) == NumberWidth(wxS("2026"), false));
    }
  }
  GIVEN("a number with more digits than are displayed") {
    // LongNumberCell shows only its first digits followed by an ellipsis;
    // those digits are grouped as they would be in the whole number.
    const wxString longNumber = wxS("123456789012345678901234567890123456789012");
    g_cfg->ShowAllDigits(false);
    g_cfg->LineBreaksInLongNums(false);
    THEN("its displayed start is grouped") {
      g_cfg->DigitGrouping(true);
      auto group = NumberOutput(longNumber);
      REQUIRE(dynamic_cast<LongNumberCell *>(group->GetOutput()) != nullptr);
      CHECK(NumberWidth(longNumber, true) > NumberWidth(longNumber, false));
    }
  }
  GIVEN("a number that is broken into lines") {
    const wxString longNumber = wxS("123456789012345678901234567890123456789012");
    g_cfg->ShowAllDigits(true);
    g_cfg->LineBreaksInLongNums(true);
    auto brokenWidth = [&](bool group) {
      g_cfg->DigitGrouping(group);
      auto groupCell = NumberOutput(longNumber);
      Cell *cell = groupCell->GetOutput();
      REQUIRE(cell != nullptr);
      REQUIRE(cell->BreakUp());
      wxCoord width = 0;
      for (Cell *digits = cell->GetBrokenCell(0); digits;
           digits = digits->GetNext()) {
        digits->Recalculate(AFontSize(12.0f));
        width += digits->GetWidth();
      }
      return width;
    };
    THEN("its digit groups are separated, too") {
      CHECK(brokenWidth(true) > brokenWidth(false));
    }
  }

  g_cfg->DigitGrouping(grouping);
  g_cfg->DigitGroupingMinDigits(minDigits);
  g_cfg->ShowAllDigits(showAllDigits);
  g_cfg->LineBreaksInLongNums(lineBreaks);
}

SCENARIO("A shortened long number keeps a bigfloat's exponent and counts what it leaves out") {
  const bool grouping = g_cfg->DigitGrouping();
  const bool showAllDigits = g_cfg->ShowAllDigits();
  const bool lineBreaks = g_cfg->LineBreaksInLongNums();
  const long displayedDigits = g_cfg->GetDisplayedDigits();
  g_cfg->DigitGrouping(false);
  g_cfg->SetDisplayedDigits(100);
  // 3 + 196 digits and an exponent, as Maxima sends %pi*10^-50 with fpprec:200
  wxString mantissa = wxS("3.");
  for (int i = 0; i < 196; i++)
    mantissa += wxString::Format(wxS("%d"), i % 10);
  // 200!: 375 digits
  wxString integer;
  for (int i = 0; i < 375; i++)
    integer += wxString::Format(wxS("%d"), (i + 1) % 10);
  const wxString bigfloat = mantissa + wxS("b-50");

  GIVEN("numbers with more digits than are displayed") {
    g_cfg->ShowAllDigits(false);
    g_cfg->LineBreaksInLongNums(false);
    THEN("a bigfloat shows its exponent: it tells the number's magnitude") {
      auto group = NumberOutput(bigfloat);
      auto *cell = dynamic_cast<LongNumberCell *>(group->GetOutput());
      REQUIRE(cell != nullptr);
      // The first 30 characters, then the 197 - 29 digits left out
      CHECK(cell->ShortenedText() ==
            mantissa.Left(30) + wxS("\u2026[168 digits]b\u221250"));
      AND_THEN("copying it still gives the whole number") {
        CHECK(cell->ToString() == mantissa + wxS("b-50"));
      }
    }
    THEN("an integer's count is the number of digits not shown") {
      auto group = NumberOutput(integer);
      auto *cell = dynamic_cast<LongNumberCell *>(group->GetOutput());
      REQUIRE(cell != nullptr);
      CHECK(cell->ShortenedText() == integer.Left(30) + wxS("\u2026[345 digits]"));
    }
  }
  GIVEN("all digits shown, broken into lines") {
    g_cfg->ShowAllDigits(true);
    g_cfg->LineBreaksInLongNums(true);
    auto group = NumberOutput(bigfloat);
    Cell *cell = group->GetOutput();
    REQUIRE(cell != nullptr);
    // Too wide for the canvas, the layout may have broken it up already.
    cell->BreakUp();
    REQUIRE(cell->IsBrokenIntoLines());
    THEN("the exponent stays whole, at the end of the last group") {
      const Cell *last = cell->GetBrokenCell(0);
      REQUIRE(last != nullptr);
      std::size_t groups = 1;
      while (last->GetNext()) {
        last = last->GetNext();
        groups++;
      }
      // The groups of 3: "3.", 65 groups of the fraction and the last digit
      CHECK(groups == 67);
      CHECK(last->ToString() == wxS("5b-50"));
      AND_THEN("no group but the last contains a part of it") {
        for (const Cell *digits = cell->GetBrokenCell(0); digits != last;
             digits = digits->GetNext())
          CHECK_FALSE(digits->ToString().Contains(wxS("b")));
      }
    }
  }

  g_cfg->DigitGrouping(grouping);
  g_cfg->ShowAllDigits(showAllDigits);
  g_cfg->LineBreaksInLongNums(lineBreaks);
  g_cfg->SetDisplayedDigits(displayedDigits);
}

// Maxima-style output for a rows x cols matrix whose entries are all
// different, so a test can tell from ToString() whether every one survived.
static wxString MatrixTableXml(size_t rows, size_t cols) {
  wxString xml = wxS("<tb roundedParens=\"true\">");
  for (size_t r = 0; r < rows; r++) {
    xml += wxS("<mtr>");
    for (size_t c = 0; c < cols; c++)
      xml += wxString::Format(wxS("<mtd><mn>%lu</mn></mtd>"),
                              static_cast<unsigned long>(100000 + r * 1000 + c));
    xml += wxS("</mtr>");
  }
  return xml + wxS("</tb>");
}

static wxString MatrixXml(size_t rows, size_t cols) {
  return wxS("<mth><lbl altCopy=\"%o1\">(%o1) </lbl>") +
    MatrixTableXml(rows, cols) + wxS("</mth>");
}

// matrix([<rows x cols matrix>, x], [y, z]): an oversized matrix nested in
// the first column of a small one.
static wxString NestedMatrixXml(size_t rows, size_t cols) {
  return wxS("<mth><lbl altCopy=\"%o1\">(%o1) </lbl><tb roundedParens=\"true\">"
             "<mtr><mtd>") + MatrixTableXml(rows, cols) +
    wxS("</mtd><mtd><mi>x</mi></mtd></mtr>"
        "<mtr><mtd><mi>y</mi></mtd><mtd><mi>z</mi></mtd></mtr></tb></mth>");
}

// Lays out a group whose output is this XML, and returns the (outer) matrix.
static MatrCell *LayOutMatrixXml(std::unique_ptr<GroupCell> &group,
                                 const wxString &xml) {
  group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE, wxS("m;"));
  MathParser parser(g_cfg);
  auto output = parser.ParseLine(xml);
  REQUIRE(output != nullptr);
  group->AppendOutput(std::move(output));
  group->Recalculate();
  group->SetCurrentPoint(wxPoint(50, 50));
  auto *matr = dynamic_cast<MatrCell *>(group->GetOutput());
  REQUIRE(matr != nullptr);
  return matr;
}

// Lays out a group whose output is a rows x cols matrix, and returns it.
static MatrCell *LayOutMatrix(std::unique_ptr<GroupCell> &group, size_t rows,
                              size_t cols) {
  return LayOutMatrixXml(group, MatrixXml(rows, cols));
}

// Sets how oversized matrices are shown for the scope of one test, so the
// shared configuration is back to the default for every other scenario.
class OversizedMatricesMode {
public:
  explicit OversizedMatricesMode(Configuration::OversizedMatrices mode)
    : m_old(g_cfg->GetOversizedMatrices()) { g_cfg->SetOversizedMatrices(mode); }
  ~OversizedMatricesMode() { g_cfg->SetOversizedMatrices(m_old); }
private:
  Configuration::OversizedMatrices m_old;
};

SCENARIO("A matrix too wide for the window is elided unless shown in full") {
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(600, 600));
  const size_t rows = 3, cols = 40;

  GIVEN("show-in-full mode") {
    OversizedMatricesMode mode(Configuration::OversizedMatrices::showInFull);
    std::unique_ptr<GroupCell> group;
    MatrCell *matr = LayOutMatrix(group, rows, cols);
    THEN("nothing is left out, and the matrix is wider than the window") {
      CHECK(matr->ElidedColumns() == 0);
      CHECK(matr->ElidedRows() == 0);
      CHECK(matr->GetWidth() > 600);
    }
  }

  GIVEN("elide mode") {
    OversizedMatricesMode mode(Configuration::OversizedMatrices::elide);
    std::unique_ptr<GroupCell> group;
    MatrCell *matr = LayOutMatrix(group, rows, cols);

    THEN("middle columns are left out and what is left fits the window") {
      CHECK(matr->ElidedColumns() > 0);
      CHECK(matr->ElidedColumns() < cols - 1);
      CHECK(matr->ElidedRows() == 0);
      CHECK(matr->GetWidth() < 600);
    }

    THEN("the columns that are shown use up the width there is") {
      // Every column is equally wide, so if one more of them would still
      // have fit, the elision gave away room it had. Choosing what to leave
      // out once counted the first and the last column twice, which left the
      // room for two columns unused.
      const wxCoord colSize = matr->GetInnerCell(0, 0)->GetWidth() + 10;
      const wxCoord budget = 600 - g_cfg->GetIndent() -
        g_cfg->GetLabelWidth() - 15;
      CHECK(matr->GetWidth() + colSize > budget);
    }

    THEN("the first and the last column are kept") {
      for (size_t row = 0; row < rows; row++) {
        CHECK_FALSE(matr->IsElided(row, 0));
        CHECK_FALSE(matr->IsElided(row, cols - 1));
      }
    }

    THEN("what is left out is one contiguous run in the middle") {
      size_t firstHidden = cols, lastHidden = 0;
      for (size_t col = 0; col < cols; col++)
        if (matr->IsElided(0, col)) {
          firstHidden = std::min(firstHidden, col);
          lastHidden = std::max(lastHidden, col);
        }
      REQUIRE(firstHidden < cols);
      CHECK(lastHidden - firstHidden + 1 == matr->ElidedColumns());
    }

    THEN("the shown entries are laid out left to right inside the matrix") {
      const int left = matr->GetCurrentPoint().x;
      const int right = left + matr->GetWidth();
      int previousX = left;
      for (size_t col = 0; col < cols; col++) {
        if (matr->IsElided(0, col))
          continue;
        Cell *entry = matr->GetInnerCell(0, static_cast<int>(col));
        CHECK(entry->GetCurrentPoint().x > previousX);
        CHECK(entry->GetCurrentPoint().x + entry->GetWidth() < right);
        previousX = entry->GetCurrentPoint().x;
      }
    }

    THEN("copying it as text still yields every entry") {
      const wxString text = matr->ToString();
      for (size_t row = 0; row < rows; row++)
        for (size_t col = 0; col < cols; col++)
          CHECK(text.Contains(wxString::Format(
            wxS("%lu"), static_cast<unsigned long>(100000 + row * 1000 + col))));
      CHECK(static_cast<size_t>(matr->ToTeX().Freq('&')) == rows * (cols - 1));
    }

    THEN("hovering over it says which columns are not shown") {
      const wxRect rect = matr->GetRect();
      const wxString toolTip =
        matr->GetToolTip(wxPoint(rect.x + rect.width / 2, rect.y + rect.height / 2));
      CHECK(toolTip.Contains(wxS("Columns")));
    }

    THEN("drawing it does not throw") {
      NoClipToDrawRegion noClip(g_cfg);
      REQUIRE_NOTHROW(matr->Draw(g_dc, g_dc));
    }

    WHEN("the window is made wide enough for all of it") {
      g_cfg->SetCanvasSize(wxSize(20000, 600));
      group->Recalculate();
      group->SetCurrentPoint(wxPoint(50, 50));
      THEN("nothing is left out any more, and it matches a fresh layout") {
        CHECK(matr->ElidedColumns() == 0);
        std::unique_ptr<GroupCell> freshGroup;
        LayOutMatrix(freshGroup, rows, cols);
        RequireSameGeometry(GroupGeometry(group.get()),
                            GroupGeometry(freshGroup.get()));
      }
      g_cfg->SetCanvasSize(wxSize(600, 600));
    }

    WHEN("the mode is switched back to showing matrices in full") {
      g_cfg->SetOversizedMatrices(Configuration::OversizedMatrices::showInFull);
      group->Recalculate();
      THEN("nothing is left out any more") {
        CHECK(matr->ElidedColumns() == 0);
        CHECK(matr->GetWidth() > 600);
      }
    }
  }
}

SCENARIO("A matrix whose first column alone is too wide shows only the dots (GH #2438)") {
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(600, 600));
  OversizedMatricesMode mode(Configuration::OversizedMatrices::elide);
  const size_t rows = 2, cols = 3;
  wxString wide;
  for (int i = 0; i < 200; i++)
    wide += wxS("x");
  wxString table = wxS("<tb roundedParens=\"true\">");
  for (size_t r = 0; r < rows; r++)
    table += wxS("<mtr><mtd><mi>") + wide +
      wxS("</mi></mtd><mtd><mn>1</mn></mtd><mtd><mn>2</mn></mtd></mtr>");
  table += wxS("</tb>");
  std::unique_ptr<GroupCell> group;
  MatrCell *matr = LayOutMatrixXml(
    group, wxS("<mth><lbl altCopy=\"%o1\">(%o1) </lbl>") + table + wxS("</mth>"));
  THEN("every column is left out, and what is left fits the window") {
    CHECK(matr->ElidedColumns() == cols);
    CHECK(matr->GetWidth() < 600);
  }
  THEN("drawing it does not throw") {
    NoClipToDrawRegion noClip(g_cfg);
    REQUIRE_NOTHROW(matr->Draw(g_dc, g_dc));
  }
}

SCENARIO("A matrix too tall for the window leaves out middle rows") {
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(900, 300));
  OversizedMatricesMode mode(Configuration::OversizedMatrices::elide);

  GIVEN("a matrix with many short rows") {
    const size_t rows = 60, cols = 3;
    std::unique_ptr<GroupCell> group;
    MatrCell *matr = LayOutMatrix(group, rows, cols);

    THEN("middle rows are left out and it fits in 80% of the window's height") {
      CHECK(matr->ElidedRows() > 0);
      CHECK(matr->ElidedColumns() == 0);
      CHECK(matr->GetHeight() <= 300 * 8 / 10);
      for (size_t col = 0; col < cols; col++) {
        CHECK_FALSE(matr->IsElided(0, col));
        CHECK_FALSE(matr->IsElided(rows - 1, col));
      }
    }

    THEN("the shown rows are laid out top to bottom inside the matrix") {
      const int top = matr->GetCurrentPoint().y - matr->GetCenter();
      const int bottom = top + matr->GetHeight();
      int previousY = top;
      for (size_t row = 0; row < rows; row++) {
        if (matr->IsElided(row, 0))
          continue;
        Cell *entry = matr->GetInnerCell(static_cast<int>(row), 0);
        CHECK(entry->GetCurrentPoint().y > previousY);
        CHECK(entry->GetCurrentPoint().y < bottom);
        previousY = entry->GetCurrentPoint().y;
      }
    }
  }

  GIVEN("a matrix too wide and too tall") {
    g_cfg->SetCanvasSize(wxSize(600, 300));
    std::unique_ptr<GroupCell> group;
    MatrCell *matr = LayOutMatrix(group, 60, 40);
    THEN("both rows and columns are left out, and it still draws") {
      CHECK(matr->ElidedRows() > 0);
      CHECK(matr->ElidedColumns() > 0);
      CHECK(matr->GetToolTip(matr->GetRect().GetPosition() + wxPoint(1, 1))
              .Contains(wxS("Rows")));
      NoClipToDrawRegion noClip(g_cfg);
      REQUIRE_NOTHROW(matr->Draw(g_dc, g_dc));
    }
  }

}

// Stands in for the worksheet's MatrixScrollbars: a fixed scrollbar thickness,
// and a record of which matrices reported in as drawn.
class FakeScrollHost final : public MatrixScrollHost {
public:
  wxCoord ScrollbarThickness() const override { return 15; }
  void MatrixDrawn(MatrCell *matrix) override { drawn.push_back(matrix); }
  std::vector<MatrCell *> drawn;
};

// Scroll mode with a scrollbar host installed, for the scope of one test.
class ScrollModeWithHost {
public:
  explicit ScrollModeWithHost(MatrixScrollHost *host)
    : m_mode(Configuration::OversizedMatrices::scroll),
      m_oldHost(g_cfg->GetMatrixScrollHost()) { g_cfg->SetMatrixScrollHost(host); }
  ~ScrollModeWithHost() { g_cfg->SetMatrixScrollHost(m_oldHost); }
private:
  OversizedMatricesMode m_mode;
  MatrixScrollHost *m_oldHost;
};

SCENARIO("A matrix too large for the window can scroll in a viewport") {
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(600, 300));
  FakeScrollHost host;
  ScrollModeWithHost scrollMode(&host);
  const size_t rows = 60, cols = 40;

  GIVEN("a matrix too wide and too tall") {
    std::unique_ptr<GroupCell> group;
    MatrCell *matr = LayOutMatrix(group, rows, cols);

    THEN("it gets both scrollbars, nothing is left out, and it fits") {
      CHECK(matr->HasHorizontalScrollbar());
      CHECK(matr->HasVerticalScrollbar());
      CHECK(matr->ElidedRows() == 0);
      CHECK(matr->ElidedColumns() == 0);
      CHECK(matr->GetWidth() < 600);
      CHECK(matr->ViewportSize().y == 300 * 8 / 10);
      CHECK(matr->ScrollableSize().x > matr->ViewportSize().x);
      CHECK(matr->ScrollableSize().y > matr->ViewportSize().y);
    }

    THEN("the scrollbars sit right of and below the viewport, outside it") {
      const wxRect viewport = matr->ViewportRect();
      const wxRect horizontal = matr->HorizontalScrollbarRect();
      const wxRect vertical = matr->VerticalScrollbarRect();
      CHECK(horizontal.GetHeight() == 15);
      CHECK(vertical.GetWidth() == 15);
      CHECK(horizontal.GetTop() > viewport.GetBottom());
      CHECK(vertical.GetLeft() > viewport.GetRight());
      CHECK_FALSE(horizontal.Intersects(vertical));
      // ...and inside the cell, so the layout makes room for them.
      CHECK(matr->GetRect().Contains(horizontal));
      CHECK(matr->GetRect().Contains(vertical));
    }

    THEN("it starts scrolled to the top left, where the first entry shows") {
      CHECK(matr->ScrollPosition() == wxPoint(0, 0));
      CHECK(matr->GetInnerCell(0, 0)->GetRect().Intersects(matr->ViewportRect()));
    }

    WHEN("it is scrolled") {
      const wxPoint before = matr->GetInnerCell(0, 0)->GetCurrentPoint();
      REQUIRE(matr->ScrollTo(wxPoint(50, 40)));
      THEN("its entries move by exactly that, without a relayout") {
        CHECK(matr->ScrollPosition() == wxPoint(50, 40));
        CHECK(matr->GetInnerCell(0, 0)->GetCurrentPoint() == before - wxPoint(50, 40));
      }
      THEN("scrolling to the same place again changes nothing") {
        CHECK_FALSE(matr->ScrollTo(wxPoint(50, 40)));
      }
      THEN("the scroll position survives a relayout") {
        g_cfg->SetCanvasSize(wxSize(700, 300));
        group->Recalculate();
        CHECK(matr->ScrollPosition() == wxPoint(50, 40));
        g_cfg->SetCanvasSize(wxSize(600, 300));
      }
    }

    WHEN("it is scrolled past its end") {
      matr->ScrollTo(wxPoint(1000000, 1000000));
      THEN("it stops where the last entries meet the viewport's far edges") {
        const wxSize range = matr->ScrollableSize() - matr->ViewportSize();
        CHECK(matr->ScrollPosition() == wxPoint(range.x, range.y));
        Cell *last = matr->GetInnerCell(static_cast<int>(rows - 1),
                                        static_cast<int>(cols - 1));
        CHECK(last->GetRect().Intersects(matr->ViewportRect()));
      }
      THEN("entries scrolled out of view can't be hit with the mouse") {
        Cell *first = matr->GetInnerCell(0, 0);
        REQUIRE_FALSE(first->GetRect().Intersects(matr->ViewportRect()));
        const Cell::Range hit = matr->GetInnerCellsInRect(first->GetRect());
        CHECK(hit.first != first);
      }
      THEN("a relayout that shrinks the scroll range pulls it back in range") {
        g_cfg->SetCanvasSize(wxSize(700, 300));
        group->Recalculate();
        const wxSize range = matr->ScrollableSize() - matr->ViewportSize();
        CHECK(matr->ScrollPosition() == wxPoint(range.x, range.y));
        g_cfg->SetCanvasSize(wxSize(600, 300));
      }
    }

    WHEN("it is drawn") {
      NoClipToDrawRegion noClip(g_cfg);
      REQUIRE_NOTHROW(matr->Draw(g_dc, g_dc));
      THEN("it asks the host for its scrollbars") {
        REQUIRE(host.drawn.size() == 1);
        CHECK(host.drawn.front() == matr);
      }
    }

    THEN("copying it as text still yields every entry") {
      CHECK(static_cast<size_t>(matr->ToTeX().Freq('&')) == rows * (cols - 1));
    }
  }

  GIVEN("a matrix that fits") {
    std::unique_ptr<GroupCell> group;
    MatrCell *matr = LayOutMatrix(group, 3, 3);
    THEN("it has no scrollbars, and drawing it doesn't ask for any") {
      CHECK_FALSE(matr->HasHorizontalScrollbar());
      CHECK_FALSE(matr->HasVerticalScrollbar());
      NoClipToDrawRegion noClip(g_cfg);
      matr->Draw(g_dc, g_dc);
      CHECK(host.drawn.empty());
    }
  }

  GIVEN("a matrix that is only too tall") {
    std::unique_ptr<GroupCell> group;
    MatrCell *matr = LayOutMatrix(group, rows, 3);
    THEN("it only gets a vertical scrollbar") {
      CHECK(matr->HasVerticalScrollbar());
      CHECK_FALSE(matr->HasHorizontalScrollbar());
      CHECK(matr->HorizontalScrollbarRect().IsEmpty());
    }
  }
}

// A rows x cols matrix whose every entry is a sum of a fraction and a
// parenthesis, wide enough that, once scrolled, one entry can start left of
// the worksheet's x == 0 while still reaching into the viewport.
static wxString WideSumMatrixXml(size_t rows, size_t cols) {
  wxString xml = wxS("<mth><lbl altCopy=\"%o1\">(%o1) </lbl><tb roundedParens=\"true\">");
  for (size_t r = 0; r < rows; r++) {
    xml += wxS("<mtr>");
    for (size_t c = 0; c < cols; c++)
      xml += wxS("<mtd><mrow><f><mi>aaaaaaaaaaaaaaaaaaaa</mi><mi>bbbbbbbbbbbbbbbbbbbb</mi></f>"
                 "<mo>+</mo><p><mi>cccccccccccccccccccc</mi><mo>+</mo>"
                 "<mi>dddddddddddddddddddd</mi></p></mrow></mtd>");
    xml += wxS("</mtr>");
  }
  return xml + wxS("</tb></mth>");
}

SCENARIO("A scrolled matrix draws an entry that starts left of the worksheet") {
  // The worksheet's x == 0 lies a label's width left of the viewport. Cells
  // used to count a negative position as "not positioned yet" and skipped
  // drawing themselves, so as an entry was scrolled to the left its leading
  // parts (here the fraction) vanished before they reached the viewport's
  // edge, while the rest of the sum was still drawn.
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(600, 300));
  FakeScrollHost host;
  ScrollModeWithHost scrollMode(&host);
  std::unique_ptr<GroupCell> group;
  MatrCell *matr = LayOutMatrixXml(group, WideSumMatrixXml(2, 8));
  REQUIRE(matr->HasHorizontalScrollbar());

  Cell *entry = matr->GetInnerCell(0, 2);
  const wxCoord viewportLeft = matr->ViewportRect().GetLeft();
  REQUIRE(viewportLeft > 0);
  REQUIRE(entry->SumOfWidths() > viewportLeft + 10);

  WHEN("it is scrolled so that an entry starts just left of x == 0") {
    REQUIRE(matr->ScrollTo(wxPoint(matr->ScrollPosition().x +
                                   entry->GetCurrentX() + 5, 0)));
    REQUIRE(entry->GetCurrentX() == -5);
    THEN("the entry still reaches into the viewport") {
      CHECK(entry->GetCurrentX() + entry->SumOfWidths() > viewportLeft);
    }
    THEN("its parts still count as positioned, so they are drawn") {
      NoClipToDrawRegion noClip(g_cfg);
      for (Cell &part : OnList(entry)) {
        CHECK(part.HasValidPosition());
        CHECK(part.DrawThisCell());
      }
    }
  }
}

SCENARIO("An oversized matrix nested in another one") {
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(600, 300));

  GIVEN("scroll mode") {
    FakeScrollHost host;
    ScrollModeWithHost scrollMode(&host);
    std::unique_ptr<GroupCell> group;
    MatrCell *outer = LayOutMatrixXml(group, NestedMatrixXml(60, 40));
    auto *inner = dynamic_cast<MatrCell *>(outer->GetInnerCell(0, 0));
    REQUIRE(inner != nullptr);

    THEN("only the outer one knows it is nested") {
      CHECK(inner->IsNestedInMatrix());
      CHECK_FALSE(outer->IsNestedInMatrix());
    }
    THEN("only the outer one scrolls: one viewport, one set of scrollbars") {
      CHECK_FALSE(inner->HasHorizontalScrollbar());
      CHECK_FALSE(inner->HasVerticalScrollbar());
      CHECK(inner->ElidedColumns() == 0);
      CHECK(outer->HasHorizontalScrollbar());
      CHECK(outer->HasVerticalScrollbar());
      CHECK(outer->GetWidth() < 600);
    }
    THEN("drawing asks the host for the outer matrix's scrollbars only") {
      NoClipToDrawRegion noClip(g_cfg);
      REQUIRE_NOTHROW(outer->Draw(g_dc, g_dc));
      REQUIRE(host.drawn.size() == 1);
      CHECK(host.drawn.front() == outer);
    }
    THEN("a copy of the outer matrix still knows its inner one is nested") {
      auto copy = outer->Copy(group.get());
      auto *copiedOuter = dynamic_cast<MatrCell *>(copy.get());
      REQUIRE(copiedOuter != nullptr);
      auto *copiedInner = dynamic_cast<MatrCell *>(copiedOuter->GetInnerCell(0, 0));
      REQUIRE(copiedInner != nullptr);
      CHECK(copiedInner->IsNestedInMatrix());
      CHECK_FALSE(copiedOuter->IsNestedInMatrix());
    }
  }

  GIVEN("elide mode") {
    OversizedMatricesMode mode(Configuration::OversizedMatrices::elide);
    std::unique_ptr<GroupCell> group;
    MatrCell *outer = LayOutMatrixXml(group, NestedMatrixXml(60, 40));
    auto *inner = dynamic_cast<MatrCell *>(outer->GetInnerCell(0, 0));
    REQUIRE(inner != nullptr);
    THEN("the inner one elides itself to the window and everything draws") {
      CHECK(inner->ElidedColumns() > 0);
      CHECK(inner->ElidedRows() > 0);
      // The outer one has only two columns and rows, both always kept.
      CHECK(outer->ElidedColumns() == 0);
      CHECK(outer->ElidedRows() == 0);
      NoClipToDrawRegion noClip(g_cfg);
      REQUIRE_NOTHROW(outer->Draw(g_dc, g_dc));
    }
  }
}

// The centre of the entry in this row and column, where a mouse over it sits.
static wxPoint EntryCentre(const MatrCell *matr, size_t row, size_t col) {
  const wxRect rect =
    matr->GetInnerCell(static_cast<int>(row), static_cast<int>(col))->GetRect();
  return wxPoint(rect.x + rect.width / 2, rect.y + rect.height / 2);
}

SCENARIO("Hovering over a matrix says which row and column the mouse is over") {
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(600, 300));

  GIVEN("a small matrix, shown in full") {
    std::unique_ptr<GroupCell> group;
    MatrCell *matr = LayOutMatrix(group, 3, 4);
    THEN("each entry is found, counted from 1 like M[row, column]") {
      for (size_t row = 0; row < 3; row++)
        for (size_t col = 0; col < 4; col++) {
          size_t foundRow = 99, foundCol = 99;
          REQUIRE(matr->EntryAt(EntryCentre(matr, row, col), foundRow, foundCol));
          CHECK(foundRow == row);
          CHECK(foundCol == col);
          CHECK(matr->GetToolTip(EntryCentre(matr, row, col)) ==
                wxString::Format(wxS("Row %lu, column %lu"),
                                 static_cast<unsigned long>(row + 1),
                                 static_cast<unsigned long>(col + 1)));
        }
    }
    THEN("the gap between two entries belongs to one of them") {
      // Halfway between the first two columns: no flicker to "nothing".
      const wxPoint left = EntryCentre(matr, 1, 0);
      const wxRect first = matr->GetInnerCell(1, 0)->GetRect();
      const wxRect second = matr->GetInnerCell(1, 1)->GetRect();
      size_t row = 99, col = 99;
      CHECK(matr->EntryAt(wxPoint((first.GetRight() + second.GetLeft()) / 2,
                                  left.y), row, col));
      CHECK(row == 1);
    }
    THEN("the brackets are no entry, and have no tooltip") {
      const wxPoint onBracket = matr->GetCurrentPoint() + wxPoint(1, 0);
      REQUIRE(matr->ContainsPoint(onBracket));
      size_t row = 99, col = 99;
      CHECK_FALSE(matr->EntryAt(onBracket, row, col));
      CHECK(matr->GetToolTip(onBracket).empty());
    }
  }

  GIVEN("a matrix whose middle rows are elided") {
    OversizedMatricesMode mode(Configuration::OversizedMatrices::elide);
    std::unique_ptr<GroupCell> group;
    MatrCell *matr = LayOutMatrix(group, 60, 3);
    REQUIRE(matr->ElidedRows() > 0);
    THEN("a row after the elided ones gets its real number, and the elision "
         "is still explained") {
      const wxString toolTip = matr->GetToolTip(EntryCentre(matr, 59, 2));
      CHECK(toolTip.StartsWith(wxS("Row 60, column 3\n")));
      CHECK(toolTip.Contains(wxS("Rows")));
    }
    THEN("the dots in place of the elided rows are no entry") {
      size_t firstHidden = 0;
      while (!matr->IsElided(firstHidden, 0))
        firstHidden++;
      const size_t firstAfter = firstHidden + matr->ElidedRows();
      const wxPoint onDots(EntryCentre(matr, 0, 0).x,
                           (matr->GetInnerCell(static_cast<int>(firstHidden - 1), 0)->GetRect().GetBottom() +
                            matr->GetInnerCell(static_cast<int>(firstAfter), 0)->GetRect().GetTop()) / 2);
      size_t row = 99, col = 99;
      CHECK_FALSE(matr->EntryAt(onDots, row, col));
      CHECK(matr->GetToolTip(onDots).StartsWith(wxS("Rows")));
    }
  }

  GIVEN("a scrolled matrix") {
    FakeScrollHost host;
    ScrollModeWithHost scrollMode(&host);
    std::unique_ptr<GroupCell> group;
    MatrCell *matr = LayOutMatrix(group, 60, 40);
    REQUIRE(matr->HasVerticalScrollbar());
    matr->ScrollTo(wxPoint(0, matr->ScrollableSize().y));
    THEN("the entry now under the mouse is the one reported") {
      const wxPoint lastRow = EntryCentre(matr, 59, 0);
      REQUIRE(matr->ViewportRect().Contains(lastRow));
      size_t row = 99, col = 99;
      REQUIRE(matr->EntryAt(lastRow, row, col));
      CHECK(row == 59);
      CHECK(col == 0);
    }
  }

  GIVEN("a matrix nested in another one") {
    std::unique_ptr<GroupCell> group;
    MatrCell *outer = LayOutMatrixXml(group, NestedMatrixXml(3, 3));
    THEN("only the outer matrix's position is given, once") {
      const wxString toolTip = outer->GetToolTip(EntryCentre(
        dynamic_cast<MatrCell *>(outer->GetInnerCell(0, 0)), 2, 2));
      CHECK(toolTip == wxS("Row 1, column 1"));
      CHECK(outer->GetToolTip(EntryCentre(outer, 1, 1)) == wxS("Row 2, column 2"));
    }
  }
}

SCENARIO("Without a scrollbar host, scroll mode elides instead") {
  // Printing has no window to put scrollbars in, and paper can't scroll.
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(600, 300));
  REQUIRE(g_cfg->GetMatrixScrollHost() == nullptr);
  OversizedMatricesMode mode(Configuration::OversizedMatrices::scroll);
  std::unique_ptr<GroupCell> group;
  MatrCell *matr = LayOutMatrix(group, 60, 40);
  CHECK_FALSE(matr->HasHorizontalScrollbar());
  CHECK_FALSE(matr->HasVerticalScrollbar());
  CHECK(matr->ElidedRows() > 0);
  CHECK(matr->ElidedColumns() > 0);
}

// A rows x cols matrix as wx_matrix(..., oversized=<mode>) sends it.
static wxString MatrixXmlWithOversizedMode(size_t rows, size_t cols,
                                           const wxString &mode) {
  wxString xml = MatrixXml(rows, cols);
  xml.Replace(wxS("<tb roundedParens=\"true\">"),
              wxS("<tb roundedParens=\"true\" oversized=\"") + mode + wxS("\">"));
  return xml;
}

SCENARIO("wx_matrix()'s oversized option overrides the configuration (GH #2343)") {
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(600, 300));
  const size_t rows = 60, cols = 40;

  GIVEN("the configuration elides, and a matrix asks to be shown in full") {
    OversizedMatricesMode mode(Configuration::OversizedMatrices::elide);
    std::unique_ptr<GroupCell> group;
    MatrCell *matr =
      LayOutMatrixXml(group, MatrixXmlWithOversizedMode(rows, cols, wxS("full")));
    THEN("that matrix is shown in full") {
      REQUIRE(matr->GetOversizedMode() ==
              Configuration::OversizedMatrices::showInFull);
      CHECK(matr->ElidedColumns() == 0);
      CHECK(matr->ElidedRows() == 0);
      CHECK(matr->GetWidth() > 600);
    }
    THEN("a plain matrix next to it is still elided") {
      std::unique_ptr<GroupCell> plainGroup;
      MatrCell *plain = LayOutMatrix(plainGroup, rows, cols);
      CHECK_FALSE(plain->GetOversizedMode().has_value());
      CHECK(plain->ElidedColumns() > 0);
    }
    THEN("the choice survives saving and a copy") {
      CHECK(matr->ToXML().Contains(wxS("oversized=\"full\"")));
      auto copy = matr->Copy(group.get());
      auto *copiedMatrix = dynamic_cast<MatrCell *>(copy.get());
      REQUIRE(copiedMatrix != nullptr);
      CHECK(copiedMatrix->GetOversizedMode() ==
            Configuration::OversizedMatrices::showInFull);
    }
    WHEN("the configuration forbids per-matrix modes, as the image exporters do") {
      g_cfg->SetOversizedMatrices(Configuration::OversizedMatrices::elide, false);
      group->Recalculate();
      THEN("the configuration wins") {
        CHECK(matr->ElidedColumns() > 0);
      }
    }
  }

  GIVEN("the configuration shows matrices in full, and a matrix asks to be elided") {
    OversizedMatricesMode mode(Configuration::OversizedMatrices::showInFull);
    std::unique_ptr<GroupCell> group;
    MatrCell *matr =
      LayOutMatrixXml(group, MatrixXmlWithOversizedMode(rows, cols, wxS("elide")));
    THEN("that matrix is elided") {
      CHECK(matr->ElidedColumns() > 0);
      CHECK(matr->ElidedRows() > 0);
      CHECK(matr->GetWidth() < 600);
    }
  }

  GIVEN("a matrix that asks to scroll, with a scrollbar host") {
    OversizedMatricesMode mode(Configuration::OversizedMatrices::elide);
    FakeScrollHost host;
    MatrixScrollHost *oldHost = g_cfg->GetMatrixScrollHost();
    g_cfg->SetMatrixScrollHost(&host);
    std::unique_ptr<GroupCell> group;
    MatrCell *matr =
      LayOutMatrixXml(group, MatrixXmlWithOversizedMode(rows, cols, wxS("scroll")));
    THEN("it gets scrollbars instead of being elided") {
      CHECK(matr->HasHorizontalScrollbar());
      CHECK(matr->HasVerticalScrollbar());
      CHECK(matr->ElidedColumns() == 0);
    }
    g_cfg->SetMatrixScrollHost(oldHost);
  }

  GIVEN("a matrix that asks to scroll, but no scrollbar host (printing)") {
    OversizedMatricesMode mode(Configuration::OversizedMatrices::showInFull);
    REQUIRE(g_cfg->GetMatrixScrollHost() == nullptr);
    std::unique_ptr<GroupCell> group;
    MatrCell *matr =
      LayOutMatrixXml(group, MatrixXmlWithOversizedMode(rows, cols, wxS("scroll")));
    THEN("it is elided, as paper can't scroll") {
      CHECK_FALSE(matr->HasHorizontalScrollbar());
      CHECK(matr->ElidedColumns() > 0);
    }
  }

  GIVEN("an oversized mode this version doesn't know") {
    std::unique_ptr<GroupCell> group;
    MatrCell *matr =
      LayOutMatrixXml(group, MatrixXmlWithOversizedMode(rows, cols, wxS("zoom")));
    THEN("the matrix follows the configuration") {
      CHECK_FALSE(matr->GetOversizedMode().has_value());
    }
  }
}

SCENARIO("The worksheet's matrix scrollbars follow the matrices they belong to") {
  // MatrixScrollbars is driven exactly as Worksheet::OnPaint() drives it --
  // BeginPaint(), the drawn matrices reporting in, EndPaint() with what was
  // repainted -- and Sync() is then called directly rather than waiting for
  // the CallAfter() a real paint would leave behind.
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(600, 300));
  auto *frame = new wxFrame(nullptr, wxID_ANY, wxS("scrollbars"));
  auto *canvas = new wxScrolled<wxWindow>(frame, wxID_ANY);
  canvas->SetScrollRate(10, 10);
  canvas->SetVirtualSize(4000, 4000);
  MatrixScrollbars scrollbars(canvas);
  ScrollModeWithHost scrollMode(&scrollbars);

  GIVEN("a scrolling matrix that has been drawn") {
    std::unique_ptr<GroupCell> group;
    MatrCell *matr = LayOutMatrix(group, 60, 40);
    const wxRegion everything(0, 0, 4000, 4000);
    scrollbars.BeginPaint();
    scrollbars.MatrixDrawn(matr);
    scrollbars.EndPaint(everything);
    scrollbars.Sync();

    THEN("both its scrollbars are shown") {
      CHECK(scrollbars.VisibleScrollbars() == 2);
    }

    WHEN("a paint covering it no longer draws it (folded, output hidden)") {
      scrollbars.BeginPaint();
      scrollbars.EndPaint(everything);
      scrollbars.Sync();
      THEN("its scrollbars are hidden") {
        CHECK(scrollbars.VisibleScrollbars() == 0);
      }
      AND_WHEN("it is drawn again") {
        scrollbars.BeginPaint();
        scrollbars.MatrixDrawn(matr);
        scrollbars.EndPaint(everything);
        scrollbars.Sync();
        THEN("they are back") {
          CHECK(scrollbars.VisibleScrollbars() == 2);
        }
      }
    }

    WHEN("a paint elsewhere doesn't draw it") {
      scrollbars.BeginPaint();
      scrollbars.EndPaint(wxRegion(3000, 3000, 10, 10));
      scrollbars.Sync();
      THEN("its scrollbars stay, since it was never asked to draw") {
        CHECK(scrollbars.VisibleScrollbars() == 2);
      }
    }

    WHEN("the matrix is deleted") {
      group.reset();
      scrollbars.BeginPaint();
      scrollbars.EndPaint(wxRegion(3000, 3000, 10, 10));
      scrollbars.Sync();
      THEN("its scrollbars are gone, wherever the paint was") {
        CHECK(scrollbars.VisibleScrollbars() == 0);
      }
    }
  }
  frame->Destroy();
}

SCENARIO("A repaint of just a scrolling matrix's vertical scrollbar still draws it") {
  // The matrix's line starts GetLineIndent() to the right of its group cell,
  // so its right end -- where the vertical scrollbar sits -- lies beyond the
  // group's own GetRect(). Hovering over the scrollbar repaints just its
  // strip (seen on Wayland), and if that repaint skips the group, the matrix
  // counts as gone: its scrollbars were hidden, which repainted it, which
  // showed them again -- they blinked, and could not be dragged.
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(600, 300));
  FakeScrollHost host;
  ScrollModeWithHost scrollMode(&host);
  std::unique_ptr<GroupCell> group;
  // A label of the usual width leaves room beside it for a matrix as wide as
  // the window allows; one too wide for its column moves the matrix to a line
  // of its own.
  wxString xml = MatrixXml(60, 40);
  REQUIRE(xml.Replace(wxS(">(%o1) </lbl>"),
                      wxS(">(%o123456789012345678901234567890) </lbl>")) == 1);
  MatrCell *matr = LayOutMatrixXml(group, xml);
  REQUIRE(matr->HasVerticalScrollbar());
  REQUIRE(matr->BreakLineHere());
  const wxRect scrollbar = matr->VerticalScrollbarRect();
  REQUIRE(matr->GetLineIndent() > 0);

  THEN("the group's output area reaches the matrix's right end") {
    CHECK(group->GetOutputRect().GetRight() >= matr->GetRect().GetRight());
  }
  WHEN("only the scrollbar's strip is repainted") {
    const wxRect oldRegion = g_cfg->GetUpdateRegion();
    const bool oldClip = g_cfg->ClipToDrawRegion();
    g_cfg->ClipToDrawRegion(true);
    g_cfg->SetUpdateRegion(scrollbar);
    THEN("it lies outside the group's own rect") {
      CHECK_FALSE(group->Cell::DrawThisCell());
    }
    THEN("the group is drawn all the same, and with it the matrix") {
      CHECK(group->DrawThisCell());
      CHECK(matr->DrawThisCell());
    }
    g_cfg->SetUpdateRegion(oldRegion);
    g_cfg->ClipToDrawRegion(oldClip);
  }
}

// Draws the matrix onto a white bitmap through a real graphics context, the
// way the worksheet does, and returns the colour just above the given entry:
// inside that entry's row band, but in the gap between two rows of text, so
// no glyph gets in the way.
static wxColour ColourAboveEntry(MatrCell *matr, int row, int col) {
  wxBitmap bitmap(2000, 1200);
  wxMemoryDC dc(bitmap);
  dc.SetBackground(*wxWHITE_BRUSH);
  dc.Clear();
  wxGCDC antialiassingDC(dc);
  NoClipToDrawRegion noClip(g_cfg);
  matr->Draw(&dc, &antialiassingDC);
  // wxGCDC may buffer; make sure everything has reached the bitmap.
  antialiassingDC.GetGraphicsContext()->Flush();
  const wxRect entry = matr->GetInnerCell(row, col)->GetRect();
  wxColour colour;
  dc.GetPixel(entry.x + entry.width / 2, entry.y - 2, &colour);
  return colour;
}

SCENARIO("Only a matrix too large for the window gets alternating bands") {
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(600, 300));
  OversizedMatricesMode mode(Configuration::OversizedMatrices::elide);

  GIVEN("an elided matrix") {
    std::unique_ptr<GroupCell> group;
    MatrCell *matr = LayOutMatrix(group, 60, 40);
    REQUIRE(matr->ElidedColumns() > 0);
    THEN("it is banded: odd rows are tinted, the first row isn't") {
      CHECK(matr->IsBanded());
      CHECK(ColourAboveEntry(matr, 0, 0) == *wxWHITE);
      CHECK(ColourAboveEntry(matr, 1, 0) != *wxWHITE);
    }
    THEN("where an odd row crosses an odd column the tint doubles") {
      const wxColour single = ColourAboveEntry(matr, 1, 0);
      const wxColour crossing = ColourAboveEntry(matr, 1, 1);
      CHECK(crossing.Red() < single.Red());
    }
    THEN("the tint stays faint, so it reads as shading, not as colour") {
      CHECK(ColourAboveEntry(matr, 1, 0).Red() > 220);
    }
  }

  GIVEN("a matrix that fits") {
    std::unique_ptr<GroupCell> group;
    MatrCell *matr = LayOutMatrix(group, 3, 3);
    THEN("it stays plain") {
      CHECK_FALSE(matr->IsBanded());
      CHECK(ColourAboveEntry(matr, 1, 0) == *wxWHITE);
      CHECK(ColourAboveEntry(matr, 1, 1) == *wxWHITE);
    }
  }

  GIVEN("a scrolling matrix") {
    FakeScrollHost host;
    ScrollModeWithHost scrollMode(&host);
    std::unique_ptr<GroupCell> group;
    MatrCell *matr = LayOutMatrix(group, 60, 40);
    THEN("it is banded too, and the bands move with the entries") {
      CHECK(matr->IsBanded());
      CHECK(ColourAboveEntry(matr, 1, 0) != *wxWHITE);
      matr->ScrollTo(wxPoint(0, 60));
      // Whatever row now sits at the top of the viewport, its band follows
      // its own index, not its position on screen.
      for (int row = 0; row < 12; row++) {
        const wxRect entry = matr->GetInnerCell(row, 0)->GetRect();
        if (!matr->ViewportRect().Contains(wxPoint(entry.x + 1, entry.y - 2)))
          continue;
        INFO("row " << row);
        CHECK((ColourAboveEntry(matr, row, 0) == *wxWHITE) == (row % 2 == 0));
      }
    }
  }
}

// A rows x cols matrix as wx_matrix(..., banding=<mode>) sends it.
static wxString MatrixXmlWithBanding(size_t rows, size_t cols,
                                     const wxString &banding) {
  wxString xml = MatrixXml(rows, cols);
  xml.Replace(wxS("<tb roundedParens=\"true\">"),
              wxS("<tb roundedParens=\"true\" banding=\"") + banding + wxS("\">"));
  return xml;
}

SCENARIO("wx_matrix()'s banding option forces bands on or off") {
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(600, 300));
  OversizedMatricesMode mode(Configuration::OversizedMatrices::elide);

  GIVEN("a matrix that fits, with banding=true") {
    std::unique_ptr<GroupCell> group;
    MatrCell *matr = LayOutMatrixXml(group, MatrixXmlWithBanding(3, 3, wxS("true")));
    REQUIRE_FALSE(matr->IsShownPartially());
    THEN("it is banded anyway") {
      CHECK(matr->GetBanding() == std::optional<bool>(true));
      CHECK(matr->IsBanded());
      CHECK(ColourAboveEntry(matr, 0, 0) == *wxWHITE);
      CHECK(ColourAboveEntry(matr, 1, 0) != *wxWHITE);
    }
    THEN("the option survives saving") {
      CHECK(matr->ToXML().Contains(wxS("banding=\"true\"")));
    }
  }

  GIVEN("an elided matrix, with banding=false") {
    std::unique_ptr<GroupCell> group;
    MatrCell *matr =
      LayOutMatrixXml(group, MatrixXmlWithBanding(60, 40, wxS("false")));
    REQUIRE(matr->ElidedColumns() > 0);
    THEN("it stays plain") {
      CHECK(matr->GetBanding() == std::optional<bool>(false));
      CHECK_FALSE(matr->IsBanded());
      CHECK(ColourAboveEntry(matr, 1, 0) == *wxWHITE);
      CHECK(ColourAboveEntry(matr, 1, 1) == *wxWHITE);
    }
    THEN("the option survives saving and copying a block") {
      CHECK(matr->ToXML().Contains(wxS("banding=\"false\"")));
      auto block = matr->CopyBlock(
        {.firstRow = 0, .lastRow = 2, .firstCol = 0, .lastCol = 2}, nullptr);
      REQUIRE(block != nullptr);
      CHECK(block->ToXML().Contains(wxS("banding=\"false\"")));
    }
  }

  GIVEN("banding=auto or a value this version doesn't know") {
    for (const wxString value : {wxS("auto"), wxS("sometimes")}) {
      std::unique_ptr<GroupCell> group;
      MatrCell *matr = LayOutMatrixXml(group, MatrixXmlWithBanding(3, 3, value));
      INFO(value);
      CHECK_FALSE(matr->GetBanding().has_value());
      CHECK_FALSE(matr->IsBanded());
      CHECK_FALSE(matr->ToXML().Contains(wxS("banding=")));
    }
  }
}

class TestApp : public wxApp {
public:
  bool OnInit() override { return true; }
};
wxDECLARE_APP(TestApp);

// a1*bb2*ccc3*... as Maxima sends it: a long product whose multiplication
// signs are hidable.
static wxString LongProductXml() {
  wxString xml = wxS("<mth><lbl altCopy=\"%o1\">(%o1) </lbl>");
  for (int i = 0; i < 40; i++) {
    if (i > 0)
      xml += wxS("<h>*</h>");
    xml += wxS("<mi>") + wxString(static_cast<wxChar>('a' + i % 26), 1 + i % 4) +
      wxString::Format(wxS("%d"), i) + wxS("</mi>");
  }
  return xml + wxS("</mth>");
}

// A table as matrix: a number, a name and a long comment in each row --
// the way people (and AIs) use matrices as spreadsheets.
static const wxString longComment =
  wxS("This is a rather long comment that explains in many words what the "
      "number in the first column of this row means and why it matters");

static wxString TableXml(size_t rows, const wxString &tbAttributes = {}) {
  wxString xml = wxS("<mth><lbl altCopy=\"%o1\">(%o1) </lbl><tb roundedParens=\"true\"") +
    tbAttributes + wxS(">");
  for (size_t row = 0; row < rows; row++)
    xml += wxString::Format(wxS("<mtr><mtd><mn>%lu</mn></mtd><mtd><mi>x%lu</mi></mtd>"
                                "<mtd><st>"),
                            static_cast<unsigned long>(row + 1),
                            static_cast<unsigned long>(row + 1)) +
      longComment + wxS("</st></mtd></mtr>");
  return xml + wxS("</tb></mth>");
}

// The width Cell::BreakLines_List() and MatrCell give a matrix on a canvas
// this wide.
static wxCoord MatrixWidthBudget(wxCoord canvasWidth) {
  return canvasWidth - g_cfg->GetIndent() - g_cfg->GetLabelWidth() - 15;
}

SCENARIO("Column widths are shared out the way a browser sizes table columns") {
  GIVEN("columns that fit as they are") {
    THEN("every column keeps its widest width") {
      CHECK(MatrCell::DistributeColumnWidths({10, 20}, {30, 40}, 100) ==
            std::vector<wxCoord>{30, 40});
    }
  }
  GIVEN("columns that don't fit even at their narrowest") {
    THEN("there is nothing to share out") {
      CHECK(MatrCell::DistributeColumnWidths({60, 50}, {60, 300}, 100).empty());
    }
  }
  GIVEN("a short column and a long one") {
    const auto widths = MatrCell::DistributeColumnWidths({40, 30}, {40, 330}, 200);
    REQUIRE(widths.size() == 2);
    THEN("the short one stays as it is and the long one gets the rest") {
      CHECK(widths.at(0) == 40);
      CHECK(widths.at(1) == 160);
    }
  }
  GIVEN("two long columns") {
    const auto widths = MatrCell::DistributeColumnWidths({10, 10}, {110, 310}, 220);
    REQUIRE(widths.size() == 2);
    THEN("the spare room is shared in proportion to how much more each wants") {
      CHECK(widths.at(0) == 10 + 50);
      CHECK(widths.at(1) == 10 + 150);
    }
    THEN("never more than there is") {
      CHECK(widths.at(0) + widths.at(1) <= 220);
    }
  }
}

SCENARIO("A table too wide for the window wraps its long strings") {
  g_cfg->SetZoomFactor(1.0);
  const wxCoord canvasWidth = 500;
  g_cfg->SetCanvasSize(wxSize(canvasWidth, 2000));
  OversizedMatricesMode mode(Configuration::OversizedMatrices::elide);
  const size_t rows = 3;

  std::unique_ptr<GroupCell> group;
  MatrCell *matr = LayOutMatrixXml(group, TableXml(rows));

  THEN("the comments are wrapped, and nothing is left out") {
    for (size_t row = 0; row < rows; row++) {
      CHECK(matr->WrappedLineCount(row, 2) > 1);
      CHECK(matr->WrappedLineCount(row, 0) == 0);
      CHECK(matr->WrappedLineCount(row, 1) == 0);
    }
    CHECK(matr->ElidedColumns() == 0);
    CHECK(matr->ElidedRows() == 0);
    CHECK_FALSE(matr->IsShownPartially());
  }
  THEN("the matrix fits the window") {
    CHECK(matr->GetWidth() <= MatrixWidthBudget(canvasWidth));
  }
  THEN("its rows are banded, so it is clear where one ends") {
    CHECK(matr->IsBanded());
  }
  THEN("the lines, put back together, are the whole comment") {
    wxString joined;
    for (size_t line = 0; line < matr->WrappedLineCount(0, 2); line++) {
      if (line > 0)
        joined += wxS(" ");
      joined += matr->WrappedLine(0, 2, line);
    }
    CHECK(joined == longComment);
  }
  THEN("no line ends in a space") {
    for (size_t line = 0; line < matr->WrappedLineCount(0, 2); line++)
      CHECK_FALSE(matr->WrappedLine(0, 2, line).EndsWith(wxS(" ")));
  }
  THEN("the rows grow to hold the lines") {
    const Cell *number = matr->GetInnerCell(0, 0);
    CHECK(matr->GetHeight() >
          static_cast<wxCoord>(rows * matr->WrappedLineCount(0, 2)) * number->GetHeight());
  }
  THEN("the entries keep their order left to right") {
    CHECK(matr->GetInnerCell(0, 0)->GetCurrentPoint().x <
          matr->GetInnerCell(0, 1)->GetCurrentPoint().x);
    CHECK(matr->GetInnerCell(0, 1)->GetCurrentPoint().x <
          matr->GetInnerCell(0, 2)->GetCurrentPoint().x);
    CHECK(matr->GetInnerCell(0, 2)->GetCurrentPoint().x <
          matr->GetCurrentPoint().x + matr->GetWidth());
  }
  THEN("the wrapped comments of a column start at the same left edge") {
    for (size_t row = 1; row < rows; row++)
      CHECK(matr->GetInnerCell(static_cast<int>(row), 2)->GetCurrentPoint().x ==
            matr->GetInnerCell(0, 2)->GetCurrentPoint().x);
  }
  THEN("copying it still gives every comment unbroken") {
    const wxString text = matr->ToString();
    CHECK(static_cast<size_t>(text.Freq('\n')) >= rows);
    size_t found = 0;
    for (size_t pos = text.find(longComment); pos != wxString::npos;
         pos = text.find(longComment, pos + 1))
      found++;
    CHECK(found == rows);
  }
  THEN("drawing it does not throw") {
    NoClipToDrawRegion noClip(g_cfg);
    REQUIRE_NOTHROW(matr->Draw(g_dc, g_dc));
  }

  WHEN("the window becomes wide enough") {
    g_cfg->SetCanvasSize(wxSize(5000, 2000));
    group->Recalculate();
    THEN("nothing is wrapped any more") {
      for (size_t row = 0; row < rows; row++)
        CHECK(matr->WrappedLineCount(row, 2) == 0);
    }
  }
  g_cfg->SetCanvasSize(wxSize(600, 600));
}

SCENARIO("A matrix that fits isn't wrapped") {
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(5000, 2000));
  std::unique_ptr<GroupCell> group;
  MatrCell *matr = LayOutMatrixXml(group, TableXml(2));
  CHECK(matr->WrappedLineCount(0, 2) == 0);
  CHECK(matr->WrappedLineCount(1, 2) == 0);
  CHECK_FALSE(matr->IsBanded());
  g_cfg->SetCanvasSize(wxSize(600, 600));
}

SCENARIO("wx_matrix(..., wrap=false) never wraps its strings") {
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(500, 2000));
  OversizedMatricesMode mode(Configuration::OversizedMatrices::elide);
  std::unique_ptr<GroupCell> group;
  MatrCell *matr = LayOutMatrixXml(group, TableXml(2, wxS(" wrapstrings=\"false\"")));
  CHECK_FALSE(matr->GetWrapStrings());
  THEN("it is elided instead") {
    CHECK(matr->WrappedLineCount(0, 2) == 0);
    CHECK(matr->IsShownPartially());
  }
  THEN("the option survives saving and loading") {
    CHECK(matr->ToXML().Contains(wxS("wrapstrings=\"false\"")));
    MathParser parser(g_cfg);
    auto copy = parser.ParseLine(wxS("<mth>") + matr->ToXML() + wxS("</mth>"));
    auto *copied = dynamic_cast<MatrCell *>(copy.get());
    REQUIRE(copied != nullptr);
    CHECK_FALSE(copied->GetWrapStrings());
    CHECK(copied->Copy(group.get())->ToXML().Contains(wxS("wrapstrings=\"false\"")));
  }
  THEN("a matrix that may wrap says nothing about it in its XML") {
    std::unique_ptr<GroupCell> other;
    CHECK_FALSE(LayOutMatrixXml(other, TableXml(1))->ToXML().Contains(wxS("wrapstrings")));
  }
  g_cfg->SetCanvasSize(wxSize(600, 600));
}

SCENARIO("A matrix too wide even with its strings wrapped is left as it was") {
  // 40 numbers per row don't fit 600 pixels however the strings are wrapped:
  // wrapping the one string there is would only make the rows taller.
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(600, 600));
  OversizedMatricesMode mode(Configuration::OversizedMatrices::elide);
  wxString xml = wxS("<mth><lbl altCopy=\"%o1\">(%o1) </lbl><tb roundedParens=\"true\"><mtr>");
  for (int col = 0; col < 40; col++)
    xml += wxString::Format(wxS("<mtd><mn>%i</mn></mtd>"), 100000 + col);
  xml += wxS("<mtd><st>") + longComment + wxS("</st></mtd></mtr></tb></mth>");
  std::unique_ptr<GroupCell> group;
  MatrCell *matr = LayOutMatrixXml(group, xml);
  CHECK(matr->WrappedLineCount(0, 40) == 0);
  CHECK(matr->ElidedColumns() > 0);
}

SCENARIO("A wrapped line is shown exactly as it is") {
  // A line of a wrapped string that reads "not" or "inf" must not turn into
  // a symbol the way a whole string reading so does.
  GroupCell group(g_cfg, GC_TYPE_CODE);
  TextCell cell(&group, g_cfg, wxS("a -> b"), TS_STRING);
  cell.ShowVerbatim();
  cell.RecalculateList(AFontSize(12));
  CHECK(cell.GetDisplayedString() == wxS("a -> b"));
  TextCell copy(&group, cell);
  copy.RecalculateList(AFontSize(12));
  CHECK(copy.GetDisplayedString() == wxS("a -> b"));
}

SCENARIO("A hidden multiplication sign at a line break is drawn (GH #2263)") {
  g_cfg->SetZoomFactor(1.0);
  const bool hideMultSignBefore = g_cfg->HidemultiplicationSign();
  g_cfg->HidemultiplicationSign(true);
  g_cfg->SetCanvasSize(wxSize(4000, 600));
  auto group = std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE,
                                           wxS("product;"));
  MathParser parser(g_cfg);
  auto output = parser.ParseLine(LongProductXml());
  REQUIRE(output != nullptr);
  group->AppendOutput(std::move(output));
  group->Recalculate();

  GIVEN("a product too long for one line") {
    const int narrowWidth = GENERATE(600, 400, 300, 200);
    INFO("narrow canvas width: " << narrowWidth);
    g_cfg->SetCanvasSize(wxSize(narrowWidth, 600));
    group->Recalculate();

    THEN("every soft line break has a visible multiplication sign next to it") {
      const Cell *prev = nullptr;
      int endingWithSign = 0, startingWithSign = 0;
      for (const Cell &cell : OnDrawList(group->GetOutput())) {
        if (prev && cell.BreakLineHere() && !cell.HasHardLineBreak()) {
          const Cell *sign = nullptr;
          if (prev->IsHiddenMultSign()) {
            endingWithSign++;
            sign = prev;
          }
          if (cell.IsHiddenMultSign()) {
            startingWithSign++;
            sign = &cell;
          }
          REQUIRE(sign != nullptr);
          CHECK(sign->IsAtLineBreak());
          CHECK_FALSE(sign->IsDrawnHidden());
          CHECK(sign->GetWidth() == sign->GetWidthAtLineBreak());
        }
        prev = &cell;
      }
      CHECK(endingWithSign > 0);
      THEN("the sign ends the line unless a factor fills a whole line") {
        if (narrowWidth >= 300)
          CHECK(startingWithSign == 0);
      }
    }

    THEN("every other multiplication sign stays hidden") {
      for (const Cell &cell : OnDrawList(group->GetOutput()))
        if (cell.IsHiddenMultSign() && !cell.IsAtLineBreak()) {
          CHECK(cell.IsDrawnHidden());
          CHECK(cell.GetWidth() < cell.GetWidthAtLineBreak());
        }
    }

    THEN("the visible signs still fit on their lines") {
      for (const Cell &cell : OnDrawList(group->GetOutput()))
        if (cell.BreakLineHere())
          CHECK(cell.GetLineWidth() < std::max(narrowWidth, 150));
    }

    WHEN("the canvas is wide enough again") {
      g_cfg->SetCanvasSize(wxSize(4000, 600));
      group->Recalculate();
      THEN("all multiplication signs are hidden again") {
        for (const Cell &cell : OnDrawList(group->GetOutput()))
          if (cell.IsHiddenMultSign()) {
            CHECK_FALSE(cell.IsAtLineBreak());
            CHECK(cell.IsDrawnHidden());
          }
      }
    }
  }
  g_cfg->HidemultiplicationSign(hideMultSignBefore);
}

SCENARIO("A cell warns about names that differ only in a lookalike character") {
  const wxString warning = _("Warning: Lookalike chars: ");
  const wxString greekKappa(wxUniChar(0x039A));
  auto toolTip = [](const wxString &code) {
    GroupCell group(g_cfg, GC_TYPE_CODE, code);
    group.Recalculate();
    group.UpdateConfusableCharWarnings();
    return group.GetLocalToolTip();
  };

  THEN("each pair of such names is reported, and only once") {
    const wxString tip = toolTip(wxS("Kx+") + greekKappa + wxS("x+Ky;"));
    CHECK(tip.StartsWith(warning));
    CHECK(tip.Contains(wxS("Kx \u2260 ") + greekKappa + wxS("x")));
    CHECK(tip.find(warning) == tip.rfind(warning));
  }
  THEN("names that differ otherwise are fine") {
    CHECK(toolTip(wxS("Kx+") + greekKappa + wxS("y+Kx;")).IsEmpty());
  }
}

// wxplot_scale (wxMathML.lisp) sends a plot as <img scale="...">. The factor
// has to reach the image, survive saving the worksheet and must be read the
// same whatever the locale's decimal separator is.
SCENARIO("A plot's scale attribute reaches the image and survives ToXML()") {
  if (!wxImage::FindHandler(wxBITMAP_TYPE_PNG))
    wxImage::AddHandler(new wxPNGHandler);
  const wxString pngFile = wxFileName::CreateTempFileName(wxS("wxplotscale")) +
    wxS(".png");
  {
    wxImage img(40, 20);
    img.SetRGB(wxRect(0, 0, 40, 20), 255, 0, 0);
    REQUIRE(img.SaveFile(pngFile, wxBITMAP_TYPE_PNG));
  }
  GIVEN("a plot sent with scale=\"2.5\"") {
    MathParser parser(g_cfg);
    auto output = parser.ParseLine(
      wxS("<mth><img del=\"no\" scale=\"2.5\">") + pngFile +
      wxS("</img></mth>"));
    REQUIRE(output != nullptr);
    ImgCellBase *img = nullptr;
    for (Cell &cell : OnList(output.get()))
      if (cell.GetType() == MC_TYPE_IMAGE)
        img = dynamic_cast<ImgCellBase *>(&cell);
    REQUIRE(img != nullptr);
    THEN("the image is shown 2.5 times as large") {
      CHECK(img->GetUserScale() == 2.5);
    }
    THEN("the worksheet file stores the factor") {
      CHECK(img->ToXML().Contains(wxS("scale=\"2.5\"")));
    }
  }
  GIVEN("a plot sent without a scale attribute") {
    MathParser parser(g_cfg);
    auto output = parser.ParseLine(
      wxS("<mth><img del=\"no\">") + pngFile + wxS("</img></mth>"));
    REQUIRE(output != nullptr);
    ImgCellBase *img = nullptr;
    for (Cell &cell : OnList(output.get()))
      if (cell.GetType() == MC_TYPE_IMAGE)
        img = dynamic_cast<ImgCellBase *>(&cell);
    REQUIRE(img != nullptr);
    THEN("it keeps its normal size and the file says nothing about it") {
      CHECK(img->GetUserScale() == 1.0);
      CHECK_FALSE(img->ToXML().Contains(wxS("scale=")));
    }
  }
  GIVEN("a plot sent with scale=\"native\"") {
    MathParser parser(g_cfg);
    auto output = parser.ParseLine(
      wxS("<mth><img del=\"no\" scale=\"native\">") + pngFile +
      wxS("</img></mth>"));
    REQUIRE(output != nullptr);
    ImgCellBase *img = nullptr;
    for (Cell &cell : OnList(output.get()))
      if (cell.GetType() == MC_TYPE_IMAGE)
        img = dynamic_cast<ImgCellBase *>(&cell);
    REQUIRE(img != nullptr);
    THEN("it isn't shrunk to fit the window, and the file says so") {
      CHECK_FALSE(img->GetFitToWindow());
      CHECK(img->GetUserScale() == 1.0);
      CHECK(img->ToXML().Contains(wxS("scale=\"native\"")));
    }
  }
  GIVEN("an animation sent with scale=\"0.5\"") {
    MathParser parser(g_cfg);
    auto output = parser.ParseLine(
      wxS("<mth><slide del=\"no\" scale=\"0.5\">") + pngFile + wxS(";") +
      pngFile + wxS(";</slide></mth>"));
    REQUIRE(output != nullptr);
    ImgCellBase *anim = nullptr;
    for (Cell &cell : OnList(output.get()))
      if (cell.GetType() == MC_TYPE_SLIDE)
        anim = dynamic_cast<ImgCellBase *>(&cell);
    REQUIRE(anim != nullptr);
    THEN("every frame is shown at half the size, and that is saved") {
      CHECK(anim->GetUserScale() == 0.5);
      CHECK(anim->ToXML().Contains(wxS("scale=\"0.5\"")));
    }
  }
  wxRemoveFile(pngFile);
}

// Maxima's output for expand((x+1)^12)/expand((x-1)^12): a fraction of two
// long polynomials, i.e. one with a power in nearly every term.
static wxString LongPolynomialFractionXml() {
  const int binomial[] = {1, 12, 66, 220, 495, 792, 924, 792, 495, 220, 66, 12, 1};
  auto polynomial = [&](bool alternating) {
    wxString xml;
    for (int power = 12; power >= 0; power--) {
      const int coefficient = binomial[12 - power];
      if (power < 12)
        xml += (alternating && (power % 2 == 1)) ? wxS("<mo>-</mo>")
          : wxS("<mo>+</mo>");
      if (coefficient != 1)
        xml += wxString::Format(wxS("<mn>%i</mn>"), coefficient) +
          ((power > 0) ? wxS("<h>*</h>") : wxS(""));
      else if (power == 0)
        xml += wxS("<mn>1</mn>");
      if (power > 1)
        xml += wxString::Format(
          wxS("<e><r><mi>x</mi></r><r><mn>%i</mn></r></e>"), power);
      else if (power == 1)
        xml += wxS("<mi>x</mi>");
    }
    return xml;
  };
  return wxS("<mth><lbl altCopy=\"%o1\">(%o1) </lbl><f><r>") +
    polynomial(false) + wxS("</r><r>") + polynomial(true) +
    wxS("</r></f></mth>");
}

// The vertical extent of a display line, from its cells' real positions.
struct LineExtent { wxCoord top, bottom; };

// The extents of the display lines of a laid-out draw list, each line starting
// at the list's first cell or at a cell that BreakLineHere().
static std::vector<LineExtent> LineExtents(Cell *list) {
  std::vector<LineExtent> lines;
  bool first = true;
  for (Cell &cell : OnDrawList(list)) {
    if (first || cell.BreakLineHere())
      lines.push_back({std::numeric_limits<wxCoord>::max(),
                       std::numeric_limits<wxCoord>::min()});
    first = false;
    if (cell.IsBrokenIntoLines() || (cell.GetHeight() <= 0))
      continue;
    const wxCoord top = cell.GetCurrentPoint().y - cell.GetCenter();
    lines.back().top = std::min(lines.back().top, top);
    lines.back().bottom = std::max(lines.back().bottom, top + cell.GetHeight());
  }
  // A line of nothing but zero-sized cells has no extent
  std::erase_if(lines, [](const LineExtent &line) { return line.top > line.bottom; });
  return lines;
}

static void CheckLinesDontOverlap(const std::vector<LineExtent> &lines) {
  for (std::size_t i = 1; i < lines.size(); i++) {
    INFO("line " << i << " starts at " << lines[i].top
         << ", the line above it ends at " << lines[i - 1].bottom);
    CHECK(lines[i].top >= lines[i - 1].bottom);
  }
}

SCENARIO("Lines of a fraction broken into lines don't overlap") {
  // A line's height used to be asked of the cell that starts it, which only
  // sees the cells that follow it in its own list. A line starting near the
  // end of a broken fraction's numerator therefore was spaced for "x+1)"
  // alone, and the powers of the denominator that follows it on the same line
  // were drawn over the line above. Seen in the configuration dialog's
  // preview and in the worksheet alike.
  g_cfg->SetZoomFactor(1.0);
  const int canvasWidth = GENERATE(range(250, 700, 10));
  INFO("canvas width: " << canvasWidth);
  g_cfg->SetCanvasSize(wxSize(canvasWidth, 600));

  auto group = std::make_unique<GroupCell>(
    g_cfg, GC_TYPE_CODE, wxS("expand((x+1)^12)/expand((x-1)^12);"));
  MathParser parser(g_cfg);
  auto output = parser.ParseLine(LongPolynomialFractionXml());
  REQUIRE(output != nullptr);
  group->AppendOutput(std::move(output));
  group->Recalculate();
  group->SetCurrentPoint(wxPoint(50, 50));

  const std::vector<LineExtent> lines = LineExtents(group->GetOutput());
  REQUIRE(lines.size() > 1);

  THEN("no line reaches into the one above it") {
    CheckLinesDontOverlap(lines);
  }
  THEN("the group's output rectangle holds all of its lines") {
    const wxRect rect = group->GetOutputRect();
    CHECK(rect.GetTop() <= lines.front().top);
    CHECK(rect.GetBottom() + 1 >= lines.back().bottom);
  }
}

SCENARIO("A fraction broken into lines doesn't overlap itself in a picture") {
  // The image, SVG and EMF exports lay out and place the lines themselves
  // (OutCommon), and had the same bug as the worksheet.
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(900, 600));
  const int fullWidth = GENERATE(range(250, 700, 30));
  INFO("width to break lines at: " << fullWidth);
  const Configuration *cfg = g_cfg;
  OutCommon out(&cfg, fullWidth, 1.0);
  out.SetRecalculationContext(g_dc);
  // What BitmapOut and Svgout do, too: the lines are broken at the canvas width
  out.GetConfiguration()->SetCanvasSize(wxSize(fullWidth, fullWidth));
  MathParser parser(g_cfg);
  auto output = parser.ParseLine(LongPolynomialFractionXml());
  REQUIRE(output != nullptr);
  // Copied output keeps the group it came from, too.
  auto group = std::make_unique<GroupCell>(
    g_cfg, GC_TYPE_CODE, wxS("expand((x+1)^12)/expand((x-1)^12);"));
  group->AppendOutput(std::move(output));
  Cell *const tree = group->GetOutput();
  REQUIRE(out.PrepareLayout(tree));
  out.Draw(tree);

  const std::vector<LineExtent> lines = LineExtents(tree);
  REQUIRE(lines.size() > 1);
  THEN("no line reaches into the one above it") {
    CheckLinesDontOverlap(lines);
  }
  THEN("the picture is high enough for all of its lines") {
    CHECK(lines.front().top >= 0);
    CHECK(out.GetSize().y >= lines.back().bottom);
  }
}

int main(int argc, char **argv) {
  wxLog::EnableLogging(false);
  wxApp::SetInstance(new TestApp());
  wxEntryStart(argc, argv);
  wxTheApp->CallOnInit();

  g_bmp = new wxBitmap(400, 400);
  g_dc = new wxMemoryDC();
  g_dc->SelectObject(*g_bmp);
  g_cfg = new Configuration(g_dc);
  g_cfg->SetZoomFactor(1.0);
  auto *frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  g_ws = new Worksheet(frame, wxID_ANY, g_cfg, wxDefaultPosition,
                       wxDefaultSize, /*reactToEvents=*/false);
  g_cfg->SetWorkSheet(g_ws);

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
