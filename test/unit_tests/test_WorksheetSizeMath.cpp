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
  Unit tests for the worksheet's virtual-size arithmetic
  (ComputeWorksheetVirtualSize). The math is GUI-free so it can be exercised
  directly, unlike Worksheet::AdjustSize() which reads the live window size.
  These pin the scroll-range contract that "the pane won't scroll" bugs violate.
*/

#define CATCH_CONFIG_RUNNER
#include "worksheet/WorksheetSizeMath.h"
#include <catch2/catch.hpp>

SCENARIO("A tall document gets a scroll range proportional to its height") {
  GIVEN("a document far taller than the window") {
    const int clientHeight = 800;
    const WorksheetVirtualSize vs =
      ComputeWorksheetVirtualSize(true, 500, 5000, clientHeight, 0, 30);
    THEN("the virtual height exceeds the client height, so there is room to "
         "scroll") {
      REQUIRE(vs.height > clientHeight);
      // document height + room for a horizontal cursor (the group skip) +
      // one scroll unit (800 / 30 = 26 px).
      REQUIRE(vs.height == 5000 + 30 + 26);
      REQUIRE(vs.width == 500);
    }
  }
}

SCENARIO("A short document still keeps a vertical scrollbar active") {
  GIVEN("a document shorter than the window") {
    const int clientHeight = 800;
    const WorksheetVirtualSize vs =
      ComputeWorksheetVirtualSize(true, 300, 50, clientHeight, 0, 30);
    THEN("the virtual height is at least clientHeight + 10") {
      REQUIRE(vs.height >= clientHeight + 10);
    }
  }
}

SCENARIO("The virtual size never shrinks below the current scroll position") {
  GIVEN("the view scrolled far down while the measured document is tiny "
        "(as happens with stale positions mid-recalculation)") {
    const int clientHeight = 800;
    const int scrollY = 4000;
    const WorksheetVirtualSize vs =
      ComputeWorksheetVirtualSize(true, 300, 0, clientHeight, scrollY, 30);
    THEN("the virtual height still covers the scrolled-to region, so the view "
         "does not get clamped and jump") {
      // Exactly the scrolled-to region and no extra margin: a margin here
      // would grow the worksheet every time it is laid out while scrolled to
      // the bottom (see "Scrolling past the end of the document is limited").
      REQUIRE(vs.height >= scrollY + clientHeight);
    }
  }
}

SCENARIO("An empty worksheet gets a small fixed size and a sane scroll unit") {
  GIVEN("no cell tree") {
    const WorksheetVirtualSize vs =
      ComputeWorksheetVirtualSize(false, 12345, 67890, 800, 0, 30);
    THEN("the measured extents are ignored") {
      REQUIRE(vs.width == 40);
      REQUIRE(vs.height == 40);
      REQUIRE(vs.scrollUnit == 10);
    }
  }
}

SCENARIO("The scroll unit scales with the window but never drops below 10") {
  THEN("a normal window scrolls by clientHeight/30") {
    REQUIRE(ComputeWorksheetVirtualSize(true, 100, 100, 900, 0, 30).scrollUnit == 30);
  }
  THEN("a tiny window is clamped to 10") {
    REQUIRE(ComputeWorksheetVirtualSize(true, 100, 100, 60, 0, 30).scrollUnit == 10);
  }
}

// ComputeWorksheetContentHeight() replays GetMaxPoint's backward walk over the
// trailing cells. `trailing` runs from the last cell backward; the anchor is the
// first entry with sizeIsStale && currentY >= 0.

SCENARIO("The content height is pinned to the anchor cell's top") {
  GIVEN("a single anchor cell (stale size but a valid position)") {
    const std::vector<TrailingGroupGeometry> trailing = {{true, 1000, 30}};
    THEN("the height is its top plus its drop, no extra") {
      REQUIRE(ComputeWorksheetContentHeight(trailing, 10, 5) == 1030);
    }
  }
  GIVEN("cells below the anchor that are stale-and-unpositioned") {
    // last cell (top), ..., anchor (bottom of the vector).
    const std::vector<TrailingGroupGeometry> trailing = {
      {true, -1, 40}, // stale, y<0: adds maxDrop + groupSkip = 50
      {true, -1, 20}, // stale, y<0: adds maxDrop + groupSkip = 30
      {true, 500, 15} // anchor: 500 + 15
    };
    THEN("their extents accumulate onto the anchor's top+drop") {
      REQUIRE(ComputeWorksheetContentHeight(trailing, 10, 5) ==
              500 + 15 + 50 + 30);
    }
  }
}

SCENARIO("Non-stale but unpositioned trailing cells reserve a nominal height") {
  GIVEN("a not-yet-positioned non-stale cell above the anchor") {
    const std::vector<TrailingGroupGeometry> trailing = {
      {false, -1, 999}, // not stale: adds groupSkip + 20 = 30 (maxDrop ignored)
      {true, 200, 10}   // anchor
    };
    THEN("it reserves groupSkip + 20 regardless of its drop") {
      REQUIRE(ComputeWorksheetContentHeight(trailing, 10, 5) == 200 + 10 + 30);
    }
  }
}

SCENARIO("Without an anchor the height falls back to the base indent") {
  GIVEN("a walk that ran off the top with no anchor found") {
    const std::vector<TrailingGroupGeometry> trailing = {
      {true, -1, 40}, // adds 40 + groupSkip(10) = 50
      {false, -1, 0}  // adds groupSkip(10) + 20 = 30
    };
    THEN("the height is baseIndent plus the accumulated extents") {
      REQUIRE(ComputeWorksheetContentHeight(trailing, 10, 7) == 7 + 50 + 30);
    }
  }
  GIVEN("no trailing cells at all") {
    THEN("the height is just the base indent") {
      REQUIRE(ComputeWorksheetContentHeight({}, 10, 42) == 42);
    }
  }
}

SCENARIO("The content width is the widest cell, floored at the base indent") {
  GIVEN("cells wider than the base indent") {
    THEN("the widest cell wins") {
      REQUIRE(ComputeWorksheetContentWidth({120, 300, 80}, 50) == 300);
    }
  }
  GIVEN("cells all narrower than the base indent") {
    THEN("the base indent is the floor") {
      REQUIRE(ComputeWorksheetContentWidth({10, 30, 20}, 50) == 50);
    }
  }
  GIVEN("no cells at all") {
    THEN("the width is just the base indent") {
      REQUIRE(ComputeWorksheetContentWidth({}, 50) == 50);
    }
  }
}

// ComputeScrollCompensation(): after a point moved down by `shift`, the new
// scroll position minus the new top offset has to equal the old one plus the
// shift - that is what keeps the point at the same place on screen.
namespace {
int ScreenY(int docYWithoutOffset, int scrollUnits, int unit, int offset) {
  return docYWithoutOffset + offset - scrollUnits * unit;
}
} // namespace

SCENARIO("Scroll compensation keeps a point still to the pixel") {
  const int unit = 26;
  const int scroll = GENERATE(0, 1, 7, 40);
  const int offset = GENERATE(0, 5, 25);
  const int shift = GENERATE(1, 13, 26, 27, 100, 523);
  GIVEN("a point at document y 1000 that moves down by some pixels") {
    const int before = ScreenY(1000, scroll, unit, offset);
    const ScrollCompensation c =
      ComputeScrollCompensation(scroll, unit, offset, shift);
    THEN("it is where it was on screen, and the offset stays below a unit") {
      REQUIRE(ScreenY(1000 + shift, c.scrollUnitsY, unit, c.topOffset) == before);
      REQUIRE(c.topOffset >= 0);
      REQUIRE(c.topOffset < unit);
      REQUIRE(c.scrollUnitsY >= scroll);
    }
  }
}

SCENARIO("Scroll compensation for a point that moved up") {
  GIVEN("a view scrolled far enough to follow it") {
    const ScrollCompensation c = ComputeScrollCompensation(10, 20, 3, -47);
    THEN("it is compensated exactly") {
      REQUIRE(ScreenY(500 - 47, c.scrollUnitsY, 20, c.topOffset) ==
              ScreenY(500, 10, 20, 3));
      REQUIRE(c.topOffset < 20);
    }
  }
  GIVEN("a view at the very top of the document") {
    const ScrollCompensation c = ComputeScrollCompensation(0, 20, 0, -47);
    THEN("it can't scroll above the top, but pads it by up to a unit") {
      REQUIRE(c.scrollUnitsY == 0);
      REQUIRE(c.topOffset == 19);
    }
  }
}

// ApplyWorksheetVirtualSize() is the view-facing half of Worksheet::AdjustSize().
// A mock WorksheetView lets us drive it headlessly - injecting a client size and
// scroll position and capturing what it pushes back to the scrollbars - which is
// exactly the dedup / scroll-preserving logic that used to need a live window.

namespace {
class MockView : public WorksheetView {
public:
  int clientW = 500, clientH = 800;
  int scrollUnitY = 0;

  int setVirtualCalls = 0;
  int lastSetW = -1, lastSetH = -1;
  int setScrollRateCalls = 0;
  int lastScrollRate = -1;
  mutable int scrollReads = 0;

  void GetViewClientSize(int *w, int *h) const override {
    *w = clientW;
    *h = clientH;
  }
  int GetViewScrollUnitY() const override {
    ++scrollReads;
    return scrollUnitY;
  }
  void SetViewVirtualSize(int w, int h) override {
    ++setVirtualCalls;
    lastSetW = w;
    lastSetH = h;
  }
  void SetViewScrollRate(int rate) override {
    ++setScrollRateCalls;
    lastScrollRate = rate;
  }
  void GetViewPosition(int *x, int *y) const override {
    *x = 0;
    *y = 0;
  }
  void ScrollViewToUnitY(int unitY) override { scrollUnitY = unitY; }
};
} // namespace

SCENARIO("Applying the virtual size pushes the computed extent to the view") {
  GIVEN("a tall document and a fresh cache") {
    MockView view;
    view.clientH = 800;
    WorksheetVirtualSizeCache cache;
    int scrollUnit = 10;
    ApplyWorksheetVirtualSize(view, true, 500, 5000, 30, cache, scrollUnit);
    THEN("the view receives exactly the numbers ComputeWorksheetVirtualSize gives") {
      const WorksheetVirtualSize vs =
        ComputeWorksheetVirtualSize(true, 500, 5000, 800, 0, 30);
      REQUIRE(view.setVirtualCalls == 1);
      REQUIRE(view.lastSetW == vs.width);
      REQUIRE(view.lastSetH == vs.height);
      REQUIRE(view.setScrollRateCalls == 1);
      REQUIRE(view.lastScrollRate == vs.scrollUnit);
      REQUIRE(scrollUnit == vs.scrollUnit);
      REQUIRE(cache.lastWidth == vs.width);
      REQUIRE(cache.lastHeight == vs.height);
    }
  }
}

SCENARIO("An unchanged virtual size is not re-applied") {
  GIVEN("a size already applied once") {
    MockView view;
    WorksheetVirtualSizeCache cache;
    int scrollUnit = 10;
    ApplyWorksheetVirtualSize(view, true, 500, 5000, 30, cache, scrollUnit);
    REQUIRE(view.setVirtualCalls == 1);
    WHEN("the same measurement is applied again") {
      ApplyWorksheetVirtualSize(view, true, 500, 5000, 30, cache, scrollUnit);
      THEN("the view is not touched a second time") {
        REQUIRE(view.setVirtualCalls == 1);
        REQUIRE(view.setScrollRateCalls == 1);
      }
    }
    WHEN("the document then grows") {
      ApplyWorksheetVirtualSize(view, true, 500, 9000, 30, cache, scrollUnit);
      THEN("the new size is applied") {
        REQUIRE(view.setVirtualCalls == 2);
        REQUIRE(view.lastSetH == ComputeWorksheetVirtualSize(true, 500, 9000,
                                                             800, 0, 30).height);
      }
    }
  }
}

SCENARIO("Without a tree the scroll position is not consulted") {
  GIVEN("an empty worksheet") {
    MockView view;
    WorksheetVirtualSizeCache cache;
    int scrollUnit = 10;
    ApplyWorksheetVirtualSize(view, false, 12345, 67890, 30, cache, scrollUnit);
    THEN("the fixed empty size is applied and the scroll position is untouched") {
      REQUIRE(view.scrollReads == 0);
      REQUIRE(view.setVirtualCalls == 1);
      REQUIRE(view.lastSetW == 40);
      REQUIRE(view.lastSetH == 40);
      REQUIRE(scrollUnit == 10);
    }
  }
}

SCENARIO("A tiny document scrolled far down keeps the scroll position valid") {
  GIVEN("the view scrolled well past a now-tiny document") {
    MockView view;
    view.clientH = 800;
    view.scrollUnitY = 200; // 200 units * 20 px = 4000 px down
    WorksheetVirtualSizeCache cache;
    int scrollUnit = 20;
    ApplyWorksheetVirtualSize(view, true, 300, 0, 30, cache, scrollUnit);
    THEN("the applied height still covers the scrolled-to region") {
      REQUIRE(view.scrollReads == 1);
      REQUIRE(view.lastSetH >= 200 * 20 + 800);
    }
  }
}

SCENARIO("Scrolling past the end of the document is limited") {
  GIVEN("a document taller than the window, scrolled fully down") {
    const int clientHeight = 800;
    const int groupSkip = 30;
    const WorksheetVirtualSize vs =
      ComputeWorksheetVirtualSize(true, 500, 5000, clientHeight, 0, groupSkip);
    const int bottomScroll = vs.height - clientHeight;
    THEN("below the last cell there is room for a horizontal cursor plus one "
         "scroll step, not a screenful") {
      REQUIRE(bottomScroll + clientHeight - 5000 == groupSkip + vs.scrollUnit);
      REQUIRE(groupSkip + vs.scrollUnit < clientHeight / 2);
    }
    WHEN("the size is re-computed repeatedly while scrolled to the bottom") {
      WorksheetVirtualSize again = vs;
      for (int i = 0; i < 20; ++i)
        again = ComputeWorksheetVirtualSize(true, 500, 5000, clientHeight,
                                            again.height - clientHeight,
                                            groupSkip);
      THEN("the over-scroll does not ratchet up") {
        REQUIRE(again.height == vs.height);
      }
    }
  }
}

// ScrollUnitsToShowCell(): the view moves as little as it takes.
SCENARIO("A cell's bottom below the view is brought in at the bottom edge") {
  const int unit = 20;
  const int viewHeight = 400;
  GIVEN("a view at 1000 px and a cell ending at 1600 px") {
    const int scrollTo =
      ScrollUnitsToShowCell(1500, 1600, false, 1000, viewHeight, unit);
    REQUIRE(scrollTo >= 0);
    const int newTop = scrollTo * unit;
    THEN("the bottom is in view, near the view's bottom edge") {
      CHECK(1600 + unit <= newTop + viewHeight);
      CHECK(1600 + 2 * unit > newTop + viewHeight);
    }
    THEN("what lies just above the bottom stays in view, too") {
      // It used to land at the view's top edge, which hid all of it.
      CHECK(newTop < 1500);
    }
  }
}

SCENARIO("A cell's bottom above the view is brought in at the top edge") {
  const int scrollTo = ScrollUnitsToShowCell(300, 500, false, 1000, 400, 20);
  CHECK(scrollTo * 20 <= 500 - 20);
  CHECK(scrollTo * 20 > 500 - 3 * 20);
}

SCENARIO("A cell's top is brought in at the top edge either way") {
  CHECK(ScrollUnitsToShowCell(2000, 2100, true, 1000, 400, 20) == 99);
  CHECK(ScrollUnitsToShowCell(300, 400, true, 1000, 400, 20) == 14);
}

SCENARIO("A cell already in view doesn't scroll") {
  CHECK(ScrollUnitsToShowCell(1100, 1200, false, 1000, 400, 20) == -1);
  CHECK(ScrollUnitsToShowCell(1100, 1200, true, 1000, 400, 20) == -1);
}

SCENARIO("Showing a cell never scrolls above the document's start") {
  CHECK(ScrollUnitsToShowCell(0, 5, true, 100, 400, 20) == 0);
  CHECK(ScrollUnitsToShowCell(0, 5, false, 100, 400, 20) == 0);
}

int main(int argc, char *argv[]) {
  return Catch::Session().run(argc, argv);
}
