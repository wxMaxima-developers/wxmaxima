// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2014-2016 Gunter Königsmann <wxMaxima@physikbuch.de>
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

#ifndef MATRCELL_H
#define MATRCELL_H

#include "Cell.h"
#include "MatrixBlock.h"
#include <optional>

#include <vector>

/*! A Cell that displays a matrix.

  Matrices can be displayed with various bracket styles and optional internal 
  lines for row/column headings. While standard Maxima `matrix()` commands use 
  default formatting, wxMaxima provides a specialized `wx_matrix()` command for 
  advanced layout:

  **`wx_matrix(matrix, [options])`**
  - **`lines=true`**: Draws internal separator lines (required for headings).
  - **`rownames=true`**: Treats the first column as labels.
  - **`colnames=true`**: Treats the first row as labels.
  - **`parenstyle=style`**: Sets the bracket type. Supported styles:
    `round` (), `square` [], `angled` <>, `straight` ||, or `none`.
  - **`oversized=mode`**: How to show this matrix if it is too large for the
    window, overriding the configuration: `full`, `elide` or `scroll`. See
    SetOversizedMode().
  - **`banding=mode`**: Alternating row and column bands: `true`, `false`,
    or `auto` (the default: only if the matrix is too large). See
    SetBanding().
  - **`wrap=false`**: Never wrap long strings in this matrix. See
    SetWrapStrings().

  Example: `wx_matrix(matrix([1,2],[3,4]), lines=true, rownames=true, parenstyle=square);`

  **Matrices too large for the window.** A matrix has no linear form to fall
  back on the way a fraction does, so BreakUp() cannot help it. If
  Configuration::GetOversizedMatrices() asks for it, Recalculate() instead
  leaves out a contiguous run of middle columns (and/or rows) and draws the
  gap the way a mathematician would write it: ⋯ in each shown row, ⋮ in each
  shown column and ⋱ where the two gaps cross. The first and the last column
  and row are always kept, which also keeps the headings of a `table_form`
  or `wx_matrix(..., rownames=true, colnames=true)` in view.

  Elision is a matter of display only: it applies to the worksheet and to
  printing, whose pages are a real limit. Every To...() export and the
  clipboard still write the whole matrix, and the graphical exporters (see
  OutCommon) switch elision off, since their canvas size is only nominal.
  The left-out entries are simply not positioned or drawn, and are skipped
  when looking up what is under the mouse.

  **Or scrolling.** Configuration::OversizedMatrices::scroll instead shows a
  window-sized viewport onto the whole matrix, with a native scrollbar to
  its right and/or below it. The brackets frame the viewport (m_contentSize)
  and the scrollbars sit outside them, adding to m_width/m_height; the
  centre line stays the viewport's, so the matrix still lines up with its
  label. Every entry is positioned, offset by the scroll position; Draw()
  clips them to ViewportRect(), and IsEntryShown() keeps the ones outside it
  out of hit-testing. The cell owns no window: the scrollbars belong to a
  MatrixScrollHost, which only the worksheet provides, so a matrix laid out
  anywhere else -- for printing, say -- is elided instead.

  **Nesting.** Only the outermost matrix scrolls: one nested in another
  (MarkNestedMatrices() flags it as it is added) is shown in full, and the
  outer one scrolls over all of it. A viewport inside a viewport would mean
  two sets of scrollbars for one thing, and the inner ones -- real windows --
  couldn't even be clipped to the outer viewport. Elision does nest: each
  matrix elides itself to the window, so an outer one can still overshoot by
  the width of the columns it always keeps.

  **On paper.** Printing and the PDF export can't elide what the user asked
  to see in full, and can't scroll either, so there a matrix shown in full
  that doesn't fit the page is laid out for it: shrunk to the width of the
  page, but not below MinPaperScale of its size; if that isn't enough, split
  into blocks of columns that each fit, printed one below the other, each
  headed "Columns m to n"; and if it is taller than a page, continued on the
  next one between two rows, with the brackets closed at the bottom of the
  page and opened again at the top of the next (PageBreakCandidates()). Such
  a matrix lines up with its label by its first row. The worksheet itself,
  and every export but printing and PDF, are unaffected.

  **Long strings are wrapped first.** A matrix is often used as a table:
  short entries, and a column or two of long strings (comments, descriptions).
  If such a matrix is too wide, eliding or scrolling would hide the very
  columns that matter, so before either Recalculate() tries to make it fit by
  wrapping those strings, the way a web browser lays out an HTML table
  (WrapStrings()):
  - Each column has a widest width -- its widest entry as it is -- and a
    narrowest one: its widest *unbreakable* piece. Only an entry that is
    nothing but one string can be broken, between the pieces
    wxm::SplitAtTextBreaks() gives; numbers, names and formulas can't, so for
    a column without strings the two are the same.
  - If even the narrowest widths don't fit, nothing is wrapped and the
    matrix is elided, scrolled or split as before. Otherwise every column
    gets its narrowest width, and the room left over is shared out in
    proportion to how much wider each column would like to be
    (DistributeColumnWidths()): short columns stay as they are, long text
    wraps.
  - A wrapped string is shown as one TextCell per line (m_wrappedLines),
    which only the layout and Draw() know about. The entry itself, which is
    what is copied, saved, exported and searched, stays one unbroken string.
    Its first line lines up with the other entries of its row; the row grows
    downwards to hold the rest. Its lines start at the left edge of the
    column, so the wrapped strings of a column line up with each other.

  This is the one place where something inside a cell that never breaks up
  is broken into lines (layout skill, invariant 5). It is safe because the
  lines aren't the entry's cells broken up: they are separate cells the
  matrix positions and draws itself, so nothing on the draw list is ever left
  to a 2D cell that can't draw it. A nested matrix never wraps its strings:
  its outer matrix decides how wide it is. On paper strings are wrapped to the
  page before a matrix is shrunk or split.

  \image html MatrCellGeometry.svg
  \image html MatrCellVariations.svg
  \image html MatrCellElisionGeometry.svg
  \image html MatrCellScrollGeometry.svg
  \image html MatrCellPaperGeometry.svg
  \image html MatrCellWrapGeometry.svg
*/
class MatrCell final : public Cell
{
public:
  MatrCell(GroupCell *group, Configuration *config);
  MatrCell(GroupCell *group, const MatrCell &cell);
  std::unique_ptr<Cell> Copy(GroupCell *group) const override;
  const CellTypeInfo &GetInfo() override;

  size_t GetInnerCellCount() const override { return m_cells.size(); }
  Cell *GetInnerCell(size_t index) const override { return m_cells.at(index).get(); }
  Cell *GetInnerCell(int x, int y) const {
    return m_cells.at(static_cast<size_t>(x) * m_matWidth + y).get(); }

  void Recalculate(const AFontSize fontsize) const override;

  using Cell::SetCurrentPoint;
  void SetCurrentPoint(wxPoint point) const override;
  void Draw(wxDC *dc, wxDC *antialiassingDC) override;

  std::vector<wxCoord> PageBreakCandidates() const override;

  /*! \name On paper
    @{
  */
  //! The smallest a matrix is shrunk to on paper before its columns are split instead
  static constexpr double MinPaperScale = 0.6;
  /*! How much the matrix was shrunk to fit the width of the page

    1 if it wasn't, which is always the case off paper.
  */
  double GetPaperScale() const { return m_paperScale; }
  /*! How many blocks of columns the matrix was split into to fit the page

    1 if it is laid out for paper (it is taller than the page) but not split,
    0 if it isn't laid out for paper at all.
  */
  size_t GetPaperColumnBlocks() const { return m_paperBlocks.size(); }
  //! The heading of a block of columns, e.g. "Columns 1 to 8"; empty if there is none
  wxString GetPaperBlockCaption(size_t block) const {
    return (block < m_paperCaptions.size()) ? m_paperCaptions.at(block)->ToString()
                                            : wxString();
  }
  //! @}

  const wxString GetToolTip(wxPoint point) const override;
  Range GetInnerCellsInRect(const wxRect &rect) const override;

  /*! \name Sub-matrices (GH #2345)

    Dragging a rectangle across a matrix selects the block of entries it
    touches; copying then copies just that sub-matrix.
    @{
  */
  /*! The block of shown entries a rectangle touches

    An entry counts if the rectangle meets its slot: the entry's row and
    column, plus half the gap to its neighbours, so that dragging across the
    gaps between entries still counts. Entries that are elided or scrolled
    out of view can't be touched, but a block reaching across an elided run
    includes it. std::nullopt if the rectangle touches no entry.
  */
  std::optional<MatrixBlock> BlockInRect(const wxRect &rect) const;
  //! Is this block every entry of the matrix?
  bool IsWholeMatrix(const MatrixBlock &block) const;
  /*! Where the shown part of a block is drawn, e.g. to highlight it

    The union of the slots (see BlockInRect()) of its shown entries, cut to
    the viewport if the matrix scrolls. Empty if none of them is shown.
  */
  wxRect BlockRect(const MatrixBlock &block) const;
  /*! The entry one step away from this one, for Shift+arrow keys (GH #2370)

    \param rowStep, colStep -1, 0 or +1: the direction to step in.

    A run of elided rows or columns counts as one step: stepping into it
    lands on the first shown entry beyond it, so the corner of a block never
    rests on an entry that isn't drawn. At the edge of the matrix the entry
    stays where it is.
  */
  MatrixEntry StepEntry(const MatrixEntry &entry, int rowStep,
                        int colStep) const;
  /*! A new matrix holding only this block of entries

    Keeps the brackets and the other flags, but a heading row or column only
    if the block includes it: otherwise the block's first row or column would
    be shown, and exported, as if it were a heading. The block is clamped to
    the matrix.
  */
  std::unique_ptr<MatrCell> CopyBlock(const MatrixBlock &block,
                                      GroupCell *group) const;
  //! @}

  //! How many rows the matrix has
  size_t GetMatrixRows() const { return m_matHeight; }
  //! How many columns the matrix has
  size_t GetMatrixColumns() const { return m_matWidth; }

  //! Is the entry in this row and column left out of the display?
  bool IsElided(size_t row, size_t col) const
    { return m_rowElision.Hides(row) || m_colElision.Hides(col); }
  /*! Which entry's slot is at this point?

    Finds the row and the column whose band (see DrawBands()) the point lies
    in -- the whole slot, gaps included, not just the entry's own text, so the
    answer doesn't flicker between an entry and nothing as the mouse crosses
    the space between two entries. Counts from 0. False on the brackets, on
    the dots that mark elided rows or columns, and outside the viewport of a
    scrolling matrix.
  */
  bool EntryAt(wxPoint point, size_t &row, size_t &col) const;
  //! How many columns are left out of the display (0 = none)
  size_t ElidedColumns() const { return m_colElision.count; }
  //! How many rows are left out of the display (0 = none)
  size_t ElidedRows() const { return m_rowElision.count; }

  /*! \name Scrolling (Configuration::OversizedMatrices::scroll)

    A scrolling matrix shows a window-sized viewport onto the whole matrix,
    with a native scrollbar below it and/or to its right. Everything here is
    in worksheet (unscrolled) coordinates; the scrollbars themselves belong
    to the MatrixScrollHost.
    @{
  */
  //! Does this matrix show a horizontal scrollbar?
  bool HasHorizontalScrollbar() const { return m_hasHorizontalScrollbar; }
  //! Does this matrix show a vertical scrollbar?
  bool HasVerticalScrollbar() const { return m_hasVerticalScrollbar; }
  //! Where the horizontal scrollbar belongs; empty if there is none
  wxRect HorizontalScrollbarRect() const;
  //! Where the vertical scrollbar belongs; empty if there is none
  wxRect VerticalScrollbarRect() const;
  //! The part of the worksheet the matrix's entries are shown in
  wxRect ViewportRect() const;
  //! The size of the whole matrix, as it would be drawn without scrolling
  wxSize ScrollableSize() const { return m_scrollableSize; }
  //! The size of the viewport onto it, brackets' margins included
  wxSize ViewportSize() const { return m_contentSize; }
  //! How far the matrix is scrolled
  wxPoint ScrollPosition() const { return m_scroll; }
  /*! Scrolls the matrix, clamped to its scrollable range

    Repositions the entries at once, so the matrix can be redrawn without a
    new layout. Returns true if the position actually changed.
  */
  bool ScrollTo(wxPoint position);
  /*! Scrolls just far enough that an entry is inside the viewport (GH #2380)

    Used to keep the corner of a selected block in view while the keyboard
    moves it. An entry that is already fully visible, or a matrix that
    doesn't scroll, stays as it is; an entry larger than the viewport gets
    its top left corner shown. Returns true if the matrix actually scrolled.
  */
  bool ScrollEntryIntoView(size_t row, size_t col);
  //! Does this matrix sit inside another matrix? Only the outermost one scrolls.
  bool IsNestedInMatrix() const { return m_nestedInMatrix; }
  /*! @} */

  void AddNewCell(std::unique_ptr<Cell> &&cell);

  void NewRow() { m_matHeight++; m_dropCenters.emplace_back(-1, -1);}
  void NewColumn() { m_matWidth++; m_widths.emplace_back(-1);}

  void SetDimension();

  wxString ToMathML() const override;
  wxString ToMatlab() const override;
  /*! The matrix as comma- (or tab-, ...) separated values (GH #2364)

    One line per row, entries separated by delimiter, each entry being what
    ToString() would give for it. An entry that contains the delimiter, a
    double quote or a line break is quoted as RFC 4180 says: wrapped in
    double quotes, with every double quote inside it doubled. Heading rows
    and columns are ordinary rows and columns here.
  */
  wxString ToCSV(const wxString &delimiter) const;
  wxString ToOMML() const override;
  /*! The entries of the matrix as an RTF table (GH #959)

    One table row per matrix row, one table cell per entry, without the
    parentheses around the matrix: what a spreadsheet or word processor makes
    a table of on pasting it. Heading rows and columns are set in bold.

    Only possible if every entry can be written as plain RTF text (a number, a
    name, a string, ...): RTF can hold maths only as an equation object, and
    a table full of those is no use in a spreadsheet. If an entry needs one
    (a fraction, a power, ...), this returns an empty string, and the matrix
    is better copied as one equation, as ToOMML() does.

    RTF has no auto-sized columns, so each column is made as wide as the
    longest of its entries is, estimated from its number of characters.
  */
  wxString ToRTFTable() const;
  wxString ToString() const override;
  wxString ToTeX() const override;
  wxString ToTypst() const override;
  wxString ToXML() const override;

  void SetSpecialFlag(bool special) { m_specialMatrix = special; }

  void SetInferenceFlag(bool inference) { m_inferenceMatrix = inference; }

  void RowNames(bool rn) { m_rowNames = rn; }

  void ColNames(bool cn) { m_colNames = cn; }

  void RoundedParens()  { m_parenType = paren_rounded;}
  void BracketParens()  { m_parenType = paren_brackets;}
  void StraightParens() { m_parenType = paren_straight;}
  void AngledParens()   { m_parenType = paren_angled;}
  void NoParens()       { m_parenType = paren_none;}

  /*! How this matrix wants to be shown if it is too large for the window

    Set by wx_matrix()'s oversized option (GH #2343). std::nullopt, the
    default, follows Configuration::GetOversizedMatrices(); anything else
    overrides it for this one matrix, see
    Configuration::OversizedMatricesFor(). Saved with the matrix, so a
    reopened .wxmx shows it the same way.
  */
  void SetOversizedMode(std::optional<Configuration::OversizedMatrices> mode) {
    m_oversizedMode = mode ? static_cast<uint8_t>(*mode) : oversizedFollowConfig;
  }
  //! The mode SetOversizedMode() asked for, if any
  std::optional<Configuration::OversizedMatrices> GetOversizedMode() const {
    if (m_oversizedMode == oversizedFollowConfig)
      return std::nullopt;
    return static_cast<Configuration::OversizedMatrices>(m_oversizedMode);
  }
  //! The name wx_matrix() and the XML use for an oversized-matrix mode
  static wxString OversizedModeName(Configuration::OversizedMatrices mode);

  /*! May long strings be wrapped to make this matrix fit the window?

    True, the default, wraps the strings of a matrix that is too wide, see
    "Long strings are wrapped first" in the class description. wx_matrix()'s
    wrap=false option turns it off for one matrix. Saved with the matrix.
  */
  void SetWrapStrings(bool wrap) { m_wrapStrings = wrap; }
  //! See SetWrapStrings()
  bool GetWrapStrings() const { return m_wrapStrings; }
  //! How many lines this entry is shown as: 0 if it isn't wrapped
  size_t WrappedLineCount(size_t row, size_t col) const;
  //! The text of one line of a wrapped entry, empty if there is no such line
  wxString WrappedLine(size_t row, size_t col, size_t line) const;
  /*! How wide each column may be, the way a web browser sizes table columns

    \param narrowest The least each column can be made: its widest unbreakable
                     piece.
    \param widest    What each column would like to be: its widest entry.
    \param available The room the columns have, gaps not included.

    Returns widest if everything fits as it is, and an empty vector if even
    narrowest doesn't fit. Otherwise every column gets its narrowest width
    plus a share of the room left over that is proportional to how much
    wider it would like to be. The result never adds up to more than
    available.
  */
  static std::vector<wxCoord>
  DistributeColumnWidths(const std::vector<wxCoord> &narrowest,
                         const std::vector<wxCoord> &widest, wxCoord available);
  //! Parses OversizedModeName()'s output; std::nullopt if it isn't one
  static std::optional<Configuration::OversizedMatrices>
  OversizedModeFromName(const wxString &name);

private:
  struct DropCenter
  {
    int drop = {}, center = {};
    constexpr int Sum() const { return drop + center; }
    constexpr DropCenter() = default;
    constexpr DropCenter(int drop, int center) : drop(drop), center(center) {}
  };

  //! A contiguous run of rows or columns left out of the display
  struct Elision
  {
    //! The index of the first left-out row/column
    size_t first = 0;
    //! How many rows/columns are left out; 0 means none are
    size_t count = 0;
    constexpr bool Active() const { return count > 0; }
    constexpr bool Hides(size_t index) const
      { return (index >= first) && (index < first + count); }
  };

  /*! Chooses which of these rows/columns to leave out so the rest fit

    \param sizes   the extent of each row/column, gaps included
    \param gapSize the extent of the ⋯ or ⋮ that marks the left-out run,
                   gaps included
    \param budget  the space available

    Keeps rows/columns from both ends alternately, as long as they fit, and
    always keeps the first and the last one. Returns an inactive Elision if
    everything fits.
  */
  static Elision ChooseElision(const std::vector<wxCoord> &sizes,
                               wxCoord gapSize, wxCoord budget);

  //! The distance between the cell border and the cell contents
  wxCoord ElementSkip() const {return Scale_Px(5);}
  //! The distance between the cell border and the ellipsis dots
  wxCoord DotsSkip() const {return Scale_Px(20);}
  //! The distance between the centres of two neighbouring dots of ⋯ ⋮ ⋱
  wxCoord DotPitch() const;
  //! The radius of one dot of ⋯ ⋮ ⋱
  wxCoord DotRadius() const;
  //! The extent of a ⋯, ⋮ or ⋱ along the direction of its dots
  wxCoord DotsExtent() const { return 2 * DotPitch() + 2 * DotRadius(); }
  /*! The width of the ellipsis part of a elided matrix */
  wxCoord DotsGap() const {return DotsExtent() + DotsSkip() * 2;}
  /*! Draws the brackets (or, for a special matrix, the line) around a box

    box is the area between the brackets, which run from its top to its
    bottom: the whole matrix, or on paper the part of it a page shows.
  */
  void DrawBrackets(wxDC *dc, wxDC *antialiassingDC, wxRect box) const;
  /*! Draws a matrix laid out for paper (see m_paperBlocks)

    Only the rows whose middle lies on the page being printed
    (Configuration::GetPrintedPage()), with brackets around just them.
  */
  void DrawOnPaper(wxDC *dc, wxDC *antialiassingDC);
  //! The vertical gap between two blocks of columns on paper
  wxCoord PaperBlockGap() const { return 2 * ElementSkip(); }
  //! Draws three dots, starting at start and each step further along
  void DrawDots(wxDC *dc, wxPoint start, wxPoint step) const;
  //! Draws the ⋯ ⋮ ⋱ that mark where rows or columns are left out
  void DrawElisionMarks(wxDC *dc) const;
  /*! Tints every other row and every other column of an oversized matrix

    Only a matrix that is elided, scrolls or had its strings wrapped gets
    bands: that is where losing track of a row or column is a real risk. One that fits is left plain, as
    shading it would distract more than it helps -- except where
    AlwaysBanded() asks for bands anyway, as the MatrixViewer does.

    The bands are a translucent tint of the text colour, so they need a
    graphics context to blend on (the antialiassing DC): the worksheet has
    already painted any selection highlight underneath, and an opaque band
    would hide it. Where a row band crosses a column band the tint doubles.
    Rows and columns are counted from 0 and the odd ones are tinted, so the
    first row and column -- the headings of a table_form -- stay plain.
  */
  void DrawBands(wxDC *dc) const;
public:
  /*! Does the worksheet show only part of this matrix right now?

    True if rows or columns are elided or the matrix scrolls. Double-clicking
    such a matrix opens a MatrixViewer showing all of it (GH #2344).
  */
  bool IsShownPartially() const
    { return m_colElision.Active() || m_rowElision.Active() || IsScrolling(); }
  /*! Does this matrix get alternating row/column bands? See DrawBands().

    SetBanding() decides if it was called; otherwise only a matrix shown
    partially, one whose strings were wrapped to make it fit (its rows are
    several lines high, which makes it hard to see where one ends), or one
    AlwaysBanded() asks for, is banded.
  */
  bool IsBanded() const {
    if (const auto banding = GetBanding())
      return *banding;
    return m_alwaysBanded || IsShownPartially() || !m_wrappedLines.empty();
  }
  /*! Force alternating bands on (true) or off (false), or std::nullopt to decide by size

    Set by wx_matrix()'s banding option. Wins over AlwaysBanded(), so a
    matrix that asked for no bands doesn't get any in the MatrixViewer
    either. Saved with the matrix, like SetOversizedMode().
  */
  void SetBanding(std::optional<bool> banding) {
    m_banding = !banding ? bandingAuto : (*banding ? bandingOn : bandingOff);
  }
  //! What SetBanding() asked for, if anything
  std::optional<bool> GetBanding() const {
    if (m_banding == bandingAuto)
      return std::nullopt;
    return m_banding == bandingOn;
  }
  /*! Band this matrix even if it is shown in full

    For the MatrixViewer, which shows a matrix only because it is large, so
    the bands help there even though the viewer never elides or scrolls it.
  */
  void AlwaysBanded(bool banded) { m_alwaysBanded = banded; }
private:
  //! Is this matrix shown in a scrolling viewport right now?
  bool IsScrolling() const
    { return m_hasHorizontalScrollbar || m_hasVerticalScrollbar; }
  //! Is (any part of) this entry visible, i.e. neither elided nor scrolled out?
  bool IsEntryShown(size_t row, size_t col) const;
  //! The area an entry's row and column give it, plus half the gap around it
  wxRect EntrySlotRect(size_t row, size_t col) const;
  //! Clamps m_scroll to what m_scrollableSize and m_contentSize allow
  void ClampScrollPosition() const;
  //! Flags every matrix in this list, and anywhere inside it, as nested
  static void MarkNestedMatrices(Cell *list);

  /*! \name Wrapping long strings
    See "Long strings are wrapped first" in the class description.
    @{
  */
  /*! The string this entry is, if it is nothing else

    nullptr if the entry is anything but a single TS_STRING TextCell.
  */
  static const TextCell *WrappableString(const Cell *entry);
  /*! Wraps the strings of the entries so the columns fit into budget

    \param budget   The width the whole matrix may have, gaps included.
    \param fontsize The font size the entries are laid out in.

    Fills m_wrappedLines and returns true if any entry was wrapped; otherwise
    leaves it empty and returns false. The entries must have been laid out.
  */
  bool WrapStrings(wxCoord budget, AFontSize fontsize) const;
  //! The lines of a wrapped entry, or nullptr if it isn't wrapped
  const std::vector<std::unique_ptr<Cell>> *WrappedLines(size_t row, size_t col) const;
  //! The width of an entry as it is shown: wrapped or not
  wxCoord EntryWidth(size_t row, size_t col) const;
  //! How far an entry as it is shown reaches above its (first) centre line
  wxCoord EntryCenter(size_t row, size_t col) const;
  //! How far an entry as it is shown reaches below its first centre line
  wxCoord EntryDrop(size_t row, size_t col) const;
  /*! How far an entry starts right of the left edge of its column

    Entries are centred in their column, except for wrapped strings, which
    start at its left edge.
  */
  wxCoord EntryIndent(size_t row, size_t col) const;
  /*! Positions an entry, wrapped or not

    point is where its left edge meets the centre line of its first line.
  */
  void PlaceEntry(size_t row, size_t col, wxPoint point) const;
  //! Draws an entry, wrapped or not
  void DrawEntry(size_t row, size_t col, wxDC *dc, wxDC *antialiassingDC) const;
  //! @}

  //! Collection of pointers to inner cells.
  std::vector<std::unique_ptr<Cell>> m_cells;

  mutable std::vector<wxCoord> m_widths;
  mutable std::vector<DropCenter> m_dropCenters;
  /*! The lines each wrapped string is shown as, by the index of its entry

    Empty if nothing is wrapped; an entry that isn't wrapped has no lines.
    Made by WrapStrings() at every layout, and used only to lay out and draw
    the matrix: the entries themselves stay as they are.
  */
  mutable std::vector<std::vector<std::unique_ptr<Cell>>> m_wrappedLines;

  /*! The size of the box between the brackets, margins included

    The whole matrix when it is shown in full, what is left of it when it is
    elided, and the viewport when it scrolls. m_width and m_height add the
    scrollbars, if there are any, to the right of and below this.
  */
  mutable wxSize m_contentSize;
  //! The size of the whole matrix, as it would be drawn without scrolling
  mutable wxSize m_scrollableSize;
  //! How far the viewport is scrolled into the matrix; kept across layouts
  mutable wxPoint m_scroll;
  //! How thick the scrollbars are, as the MatrixScrollHost said at layout
  mutable wxCoord m_scrollbarThickness = 0;

  /*! A block of columns of a matrix laid out for paper

    See "On paper" in the class description. A matrix that is only too tall
    for the page is one block of all its columns, without a heading.
  */
  struct PaperBlock
  {
    //! The first of its columns
    size_t firstCol = 0;
    //! One after the last of its columns
    size_t endCol = 0;
    //! The top of its heading, relative to the top of the matrix
    wxCoord top = 0;
    //! The height of its heading and the gap below it; 0 if there is none
    wxCoord captionHeight = 0;
    //! The width of the box between its brackets
    wxCoord width = 0;
  };
  /*! The blocks a matrix laid out for paper is printed in, in order

    Empty unless the matrix is laid out for paper, which is also what tells
    Draw() and SetCurrentPoint() which layout to use.
  */
  mutable std::vector<PaperBlock> m_paperBlocks;
  //! The headings of m_paperBlocks, if it has more than one
  mutable std::vector<std::unique_ptr<Cell>> m_paperCaptions;
  //! See GetPaperScale()
  mutable double m_paperScale = 1;

  //! The columns left out of the display, if any
  mutable Elision m_colElision;
  //! The rows left out of the display, if any
  mutable Elision m_rowElision;

  size_t m_matWidth = 0;
  size_t m_matHeight = 0;

  enum parenType : int8_t
  {
    paren_rounded = 0,
    paren_brackets = 1,
    paren_angled = 2,
    paren_straight = 3,
    paren_none = 4
  };
//** Bitfield objects (1 bytes)
//**
  uint8_t m_parenType : 3 = paren_rounded;
  //! m_oversizedMode's value for "no preference of its own"
  static constexpr uint8_t oversizedFollowConfig = 3;
  static_assert(static_cast<uint8_t>(Configuration::OversizedMatrices::scroll) <
                oversizedFollowConfig,
                "m_oversizedMode is too narrow for OversizedMatrices");
  //! A Configuration::OversizedMatrices, or oversizedFollowConfig. See SetOversizedMode().
  uint8_t m_oversizedMode : 2 = oversizedFollowConfig;
  bool m_specialMatrix : 1 = false;
  bool m_inferenceMatrix : 1 = false;
  bool m_rowNames : 1 = false;
  bool m_colNames : 1 = false;
  //! Does this matrix sit inside another one? See MarkNestedMatrices().
  bool m_nestedInMatrix : 1 = false;
  //! Draw bands even if the matrix is shown in full? See AlwaysBanded().
  bool m_alwaysBanded : 1 = false;
  //! m_banding's values. See SetBanding().
  static constexpr uint8_t bandingAuto = 0, bandingOn = 1, bandingOff = 2;
  //! bandingAuto, bandingOn or bandingOff. See SetBanding().
  uint8_t m_banding : 2 = bandingAuto;
  //! May long strings be wrapped? See SetWrapStrings().
  bool m_wrapStrings : 1 = true;
  mutable bool m_hasHorizontalScrollbar : 1 = false;
  mutable bool m_hasVerticalScrollbar : 1 = false;
};

#endif // MATRCELL_H
