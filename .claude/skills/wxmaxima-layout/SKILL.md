---
name: wxmaxima-layout
description: How wxMaxima lays the worksheet out - the schedule/recalculate/resize pipeline in WorksheetLayout, the invariants that layout bugs keep violating, and the recurring bug shapes (stale widths, parens too narrow, repaint storms, a group that won't grow). Use when touching Recalculate/Reposition/Draw, cell geometry, scrolling, or when something renders at the wrong size or the wrong time.
---

# The wxMaxima layout engine

Everything about how a worksheet turns into pixels. Read this before changing
anything that computes a size or a position: the same handful of mistakes have
caused most of the layout bugs in this codebase, and they are all invisible at
the call site.

## The pipeline

`WorksheetLayout` (`src/worksheet/WorksheetLayout.{h,cpp}`) owns the whole
thing, behind a narrow view interface so it can be driven with no `Worksheet`
window at all (which is what `test_WorksheetLayout` does).

| Phase | Entry point | What it does |
|---|---|---|
| SCHEDULE | `RequestRecalculation(start)` / `RequestFullRecalculation()` | Marks a group dirty and moves the resume point. **Lays nothing out.** |
| EXECUTE | `RecalculateIfNeeded(timeout, timeSliceMs)` | Walks from the resume point. Per group: dirty → `Recalculate()` (sizes), else `Reposition()` (positions). |
| SIZE | `AdjustSize()` → `GetMaxPoint()` | Reads the last cell's position, sets the virtual size and scroll rate. |
| SCROLL | `ScheduleScrollToCell` / `ScrollToCellIfNeeded` / `ScrollToCaretIfNeeded` | |
| CLIENT SIZE | `UpdateConfigurationClientSize()` → `Configuration::SetCanvasSize` | |

Inside a single group, sizing drops into the cell-layer break pipeline
(`Cell.cpp`): `UnBreakUpCells()` → `BreakUpCells()` → `BreakLines_List()`.

**One cell's width depends on where the lines break** (GH #2263): a hidden
multiplication sign at a soft line break is drawn (`Cell::IsAtLineBreak()`,
`IsDrawnHidden()`), so it takes the visible sign's width. `BreakLines_List()`
sets that flag (only ever on hidden multiplication signs) and fits such a sign
on a line by `GetWidthAtLineBreak()`, so the dot never pushes a line past the
window. `Unbreak()` clears it, as a cell that leaves the draw list (its parent
went back to 2D) is never visited by the line breaker again and would keep
drawing a stale dot.

The `timeout` path time-slices (50 ms by default) so a huge worksheet stays
responsive; a cell whose layout is cancelled mid-flight is the subject of one of
the traps below.

## The six invariants

**1. Scheduling is not doing.** `RequestRecalculation()` only marks work
pending; `RecalculateIfNeeded()` performs it. Never read a size or position on
the line after requesting a recalculation - you will read the *previous*
layout. `AdjustSize()` deliberately defers while positions are stale, and there
is a guard plus an assert to catch it. The name is the trap: this was called
`Recalculate()` until 2026-07-08, so older code reads as though it were
synchronous.

**2. A composite `Recalculate()` override must recurse unconditionally.**
About twenty composite cells (`FracCell`, `SqrtCell`, `ParenCell`, ...) once
skipped recursing into children when they judged *themselves* unchanged. A
child can be dirty for a reason the parent cannot see - typically a font-size
change during partial breakup - and the parent's guard then strands it at a
stale width. That is precisely how parentheses ended up drawn too narrow for
their contents. Recurse every time; let each child's own changed-flag decide.

**3. Cached list geometry must be stamped with the configuration counter.**
Per-list caches (`m_listCacheCfgCnt` and friends) otherwise survive a font,
zoom or style change and hand back widths computed under the old settings. This
is the "stale spacing" bug family.

The list caches (`GetCenterList()`, `GetMaxDrop()`, `GetLineWidth()`) describe
only the *first line* of the list starting at a cell, which is why
`InvalidateListCache()` may stop at the start of the changed cell's line.
Don't cache anything again that reaches past the end of a line:
`SumOfWidths()` used to be, so every change invalidated the caches of the whole
list before it, and a long output appended line by line took quadratic time to
lay out (GH #2594).

**4. Cancelled layout must invalidate what it did not compute.** When the
layout deadline fires mid-cell, the base `Cell::Recalculate()` has already
marked the cell as recalculated. If the override then returns early without
computing its widths, `NeedsRecalculation()` is false forever after and the
cell renders at a stale or first-pass size. `MatrCell::Recalculate()` shows the
fix: `m_width.Invalidate()` before the early return. Test-drive this with
`Configuration::SetLayoutDeadline(0)`, which makes `IsLayoutCancelled()` true
immediately - see the matrix scenario in `test_GroupCellLayout.cpp`.

**5. A cell may only be broken into lines if every cell around it is.** Only a
broken cell hands its contents to the flattened draw list (`OnDrawList()`);
a cell drawn in 2D positions and draws its contents itself, and cannot draw a
broken (zero-width, linear) child. `SubCell`, `SubSupCell`, `AtCell`,
`MatrCell` and a `diff()` `FracCell` never break up, yet `CollectWideCells()`
used to descend into them anyway, so a wide fraction inside a subscript was
linearized inside a 2D cell: invisible, or partly drawn, and never unbroken
again (`UnBreakUpCells()` walks the same draw list). `BreakUpCells()` now
breaks a nested cell only if the wide cell it was found in actually broke.
Debug builds assert this in `Cell::Draw()`; `test_LayoutInvariants`'
"Nothing inside a subscript is broken into lines" pins it.
The one deliberate exception is a long string in a matrix that is too wide
(`MatrCell::WrapStrings()`): it is shown on several lines, but as separate
`TextCell`s the matrix positions and draws itself (`m_wrappedLines`), not
by breaking the entry up, so the entry stays one unbroken cell on no draw
list and the invariant still holds.

**6. Widths don't add up: measure what you draw, as one piece.** The width
of a word is not the sum of its glyphs' widths, and the width of a sentence
is not the sum of its words' widths: kerning and ligatures act across the
seams, shaping (Arabic, Indic scripts) changes glyphs by their neighbours,
and a text engine rounds every glyph's advance to a whole device pixel, so
the rounding error grows with the number of glyphs. So the piece a layout
measures and the piece it draws must be the same string; where a caret or a
selection edge is needed inside it, measure the prefix up to there
(`TextCell::CharacterX()`, `EditorCell::SelectionLineSpan()`), never add up
per-character or per-word widths. The same holds across devices: a text
measured on one DC and drawn on another lands at a different width. On paper
(page view, printing, PDF) that is deliberate -- `Configuration::TextExtent()`
measures as a printer would, whatever DC draws -- so
`Configuration::DrawText()` places each word at the paper position of the
text in front of it and only one word's error remains. Measured: drawn in
one piece, "        respect " (DejaVu Sans 11pt) came out 4 px wider on
screen than on paper and covered most of the space before the next word
(Maxima's `? describe;` in the page view, 2026-12). Draw cell text on paper
through `Configuration::DrawText()`, not `wxDC::DrawText()`.

## Recurring bug shapes

Recognise these before starting a fresh investigation.

- **Something renders at the wrong width, and touching one cell fixes it.**
  Layout state surviving when it should not: invariant 2, 3 or 4. The "one cell
  heals when poked" signature specifically points at a cache or a
  never-cleared dirty flag, not at the width formula.
- **A `GroupCell` doesn't grow with its `EditorCell`.** Historically a stale
  list cache plus an input-height loop that ignored the second cell on a line.
- **A text cell's lines are not all equally high.** A line holding a
  superscript, a subscript or a character from a taller fallback font (an
  emoji) gets extra room above or below (`EditorCell::m_lineSlots`, filled by
  `Recalculate()`). Anything that needs a line's vertical position -- drawing,
  the caret, the selection, mouse clicks -- goes through `LineTop()`/`LineAt()`;
  `line * m_charHeight` is wrong as soon as one line is taller, and the error
  only shows below that line. Code cells keep the fixed grid (`m_lineSlots`
  stays empty), so a test that only uses code cells can't catch it.
- **Repaint storms on mouse motion.** The big one was GTK's composited overlay
  scrollbar, plus `OnPaint` collapsing the update box, a sidebar `OnSize` that
  re-triggered itself, and status-bar `SetLabel` churn. The performance monitor
  has repaint counters; use them before optimising anything.
- **An output line is too low, and the line below it is drawn over it.**
  A line's height asked of the cell that starts it (`GetCenterList()`,
  `GetMaxDrop()`, `GetLineWidth()`). Those walk `OnDrawList()` *from that
  cell*, and when it sits inside a cell broken into lines (a numerator's
  "·x+1)") the walk ends with that piece -- cells have no parent pointer, so
  it never sees the denominator that follows on the same line. Measure whole
  lines from the list's real start with `wxm::DrawListLines()`
  (`cells/DrawListLines.h`), as `GroupCell` and `OutCommon` do since
  2026-12; the lines' heights and positions then come from one measurement.
- **Geometry read too early.** Invariant 1. Symptom: correct after the next
  interaction, wrong on the first paint.

## Long lines of plain text

Output lines are only ever broken *between* cells, so a long line of text
Maxima sends outside its XML (warnings, errors, printf()) is split into one
`TextCell` per piece `wxm::SplitAtTextBreaks()` returns (`src/TextBreaks.h`),
every piece after the first marked `SetTextContinuation()`. Text that arrives
as `<wxxml-asciimath>` is never split: its columns line up only if each line
is one cell. A continuation must be invisible while the line fits, which is
what the flag is for: no padding between a cell and its continuation
(`TextCell::LeftPadding()`/`RightPadding()` -- the predecessor asks its
`GetNext()`, so appending a continuation to an existing cell needs that cell's
`ResetSize()`), no forced line break even in the ASCII-maths style (which
otherwise forces one on every cell), no newline in copied text or in the TeX
export at a soft break before it, and a `continuation="true"` attribute so a
saved worksheet doesn't come back one piece per line.
`test_TextContinuation` pins all of these.

## Keeping the cursor still while output arrives

`Worksheet::InsertLine()` calls `WorksheetLayout::ArmScrollCompensation()`
before appending, if the cursor is on screen. That remembers the cursor's
group cell (its top, or its bottom for the horizontal cursor) and where it is
now; once a layout pass has *finished* (both the one-shot tail and the
time-sliced "reached the end" early return), `ApplyScrollCompensation()`
scrolls by however far that point moved. Three things worth knowing:

- **The view scrolls in whole units (>= 10 px), so pixel exactness comes from
  `Configuration::GetWorksheetTopOffset()`**, an extra top margin in
  `[0, scrollUnit)` that only the first `GroupCell::Reposition()` adds. The
  arithmetic is `ComputeScrollCompensation()` in `WorksheetSizeMath.h`.
  Anything else that computes "the top of the document" by hand (the
  horizontal cursor above the first cell, in `Worksheet::OnPaint`) must add
  it too. It is not copied with the configuration, so printing and export
  never see it.
- **Changing the offset only needs repositioning, not recalculation**: every
  cell's size is still valid, so `ApplyScrollCompensation()` walks the list
  calling `Reposition()` and then `AdjustSize()` before scrolling, or
  wxWidgets would clamp the scroll position to the old virtual size.
- **The compensation is dropped if the cursor moved** between arming and the
  pass finishing (`SetScrollAnchorCallback()` is re-asked), and it arms only
  once per pass: a second append would measure positions not on screen yet.
- **Measure the cursor's cell with `GetHeight()`/`GetCenter()`, never
  `GroupCell::GetMaxDrop()`.** The latter reads the raw size and gives 0 once
  `ResetSize()` has run, and `MaximaEvaluator` resets the group of every
  command it sends. A quick answer is then appended before any pass has laid
  that cell out again, the drop counted as part of the shift, and the
  horizontal cursor below it jumped up by exactly that drop - which is how
  this still went wrong after the compensation first landed.
  `WorksheetLayout::AnchorY()` is the one place that measures it.
- **Removing output is compensated too**: `MaximaEvaluator` calls
  `Worksheet::KeepCursorStillOnScreen()` before `RemoveOutput()`, as
  `InsertLine()` does before appending.
- **No frame may show the new layout at the old scroll position.**
  `Worksheet::OnPaint()` runs a pending layout pass itself (a paint often
  comes before the idle task gets to it), and that pass may scroll, so the
  paint calls `PrepareDC()` only *after* `RecalculateIfNeeded()`; done before
  it, the paint drew everything shifted by the change's height for one frame.
  `Worksheet::GetStalePaintCount()` counts paints whose DC origin doesn't match
  the scroll position they ended with, and `test_OffscreenRedraw` checks that
  it stays put. The compensating scroll itself runs frozen
  (`Worksheet::ScrollViewToUnitY()`): the generic wxScrollHelper used on MSW
  and macOS first paints pending regions at the old position and then blits
  the window's pixels by the scrolled distance -- exactly what must not move
  here. GTK 3's scroll only invalidates the window (`gdk_window_scroll()`),
  so only the paint ordering mattered there.
- **A redraw that starts below the window is skipped**
  (`Worksheet::RedrawStartBelowView()`): nothing visible changed, and the
  layout pass has already updated the scroll range. A change above the window
  still repaints once, after the compensation, with identical pixels.

## Testing layout without a window

`test_WorksheetLayout` drives the pipeline with no `Worksheet` window.
`test_GroupCellLayout` and `test_LayoutInvariants` cover cell-level geometry and
the invariants above. A layout bug that can be expressed as "these sizes should
be equal" belongs in one of those rather than in a GUI test - several of the
bugs listed here were only pinned down once they had a windowless reproduction.

For the display/`xvfb` mechanics of running GUI tests on a developer machine,
see the `run-wxmaxima` skill; the environment traps are local, not project
knowledge.
