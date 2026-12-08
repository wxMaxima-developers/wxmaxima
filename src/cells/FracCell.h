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

/*! \file
  This file declares the class FracCell

  FracCell is the Cell type that represents fractions.
*/

#ifndef FRACCELL_H
#define FRACCELL_H

#include <memory>
#include "Cell.h"
#include "TextCell.h"
#include "ParenCell.h"

/* This class represents fractions.

   Fractions can be drawn in 2 ways:
   - As a 2D fraction (\f$ \frac{a}{b} \f$) if the fraction is narrow enough to fit
   on the screen, or
   - as a linear division (\f$ a/b \f$) if it doesn't.

   \image html FracCellGeometry.svg
   \image html FracCellLinearGeometry.svg
*/
class FracCell final : public Cell
{
public:
  FracCell(GroupCell *group, Configuration *config,
           std::unique_ptr<Cell> &&num, std::unique_ptr<Cell> &&denom);
  FracCell(GroupCell *group, const FracCell &cell);
  std::unique_ptr<Cell> Copy(GroupCell *group) const override;
  const CellTypeInfo &GetInfo() override;

  //! ORDER MATTERS: also used, via the default GetBrokenCellCount()/
  //! GetBrokenCell(), as this cell's broken/linear draw sequence -- unlike
  //! most compound cells, no separate override is needed here, because
  //! m_displayedNum/m_displayedDenom are ALREADY the dynamically-aliased
  //! "what's currently shown" slots (see SetupBreakUps()/BreakUp(): they
  //! point at the bare numerator/denominator, or at their ParenCell wrapper
  //! when one is needed), so this same sequence is correct whether the
  //! fraction IsBrokenIntoLines() or not.
  size_t GetInnerCellCount() const override { return 3; }
  Cell *GetInnerCell(size_t index) const override {
    switch (index) {
    case 0:
      return m_displayedNum;
    case 1:
      return m_divide;
    case 2:
      return m_displayedDenom;
    default:
      return nullptr;
    }
  }

  //! All types of fractions we support
  enum FracType : int8_t
  {
    FC_NORMAL,
    FC_CHOOSE,
    FC_DIFF
  };

  void Recalculate(const AFontSize fontsize) const override;

  void Draw(wxDC *dc, wxDC *antialiassingDC) override;

  using Cell::SetCurrentPoint;
  void SetCurrentPoint(wxPoint point) const override;

  void SetFracStyle(FracType style);

  //! Answers the question if this is an operator by returning "true".
  bool IsOperator() const override { return true; }

  wxString ToMathML() const override;
  wxString ToMatlab() const override;
  wxString ToOMML() const override;
  wxString ToString() const override;
  wxString ToTeX() const override;

  /*! How deeply \\frac{}s are nested in a piece of LaTeX

    A \\frac counts once for everything inside either of its two arguments;
    \\frac{1}{1+\\frac{1}{x}} is 2 deep, \\frac{a}{b}+\\frac{c}{d} 1 deep.
  */
  static int TeXFracNestingDepth(const wxString &tex);

  /*! The deepest nesting of fractions ToTeX() writes as \\frac{}{}

    Below that a fraction is written as (numerator)/(denominator). Each level
    of \\frac nests TeX boxes, and xdvipdfmx -- the backend of XeLaTeX --
    gives up at a DVI stack depth of 256, which a continued fraction like
    the 75 levels of 1/(1+1/(1+...)) in our test worksheets exceeds. Beyond
    a few levels the 2D form doesn't get more readable anyway: TeX sets
    everything below the second one in the same, smallest size.
  */
  static constexpr int maxTeXFracNesting = 8;
  wxString ToTypst() const override;
  wxString ToXML() const override;

  //! Fractions in exponents are shown in their linear form.
  void SetIsExponent() override;

  bool BreakUp() const override;

  //! Restores the 2D numerator/denominator display that BreakUp() switched
  //! to the parenthesized linear forms.
  void Unbreak() const override;

  void SetupBreakUps() const;

private:
  //! Makes the division sign cell, used in linear form - whether when broken
  //! into lines, or when the exponent flag is set.
  void MakeDivideCell();

  //! The numerator
  Cell *Num() const { return m_numParenthesis->GetInner(); }
  //! The denominator
  Cell *Denom() const { return m_denomParenthesis->GetInner(); }

  //! A parenthesis around the numerator, owns the numerator
  std::unique_ptr<ParenCell> const m_numParenthesis;
  //! A parenthesis around the denominator, owns the denominaotr
  std::unique_ptr<ParenCell> const m_denomParenthesis;
  //! The owner of the "/" sign
  std::unique_ptr<TextCell> m_divideOwner;

  // The pointers below point to inner cells and must be kept contiguous.
  // ** This is the draw list order. All pointers must be the same:
  // ** either Cell * or std::unique_ptr<Cell>. NO OTHER TYPES are allowed.
  //! The displayed version of the numerator, if needed with parenthesis
  mutable Cell* m_displayedNum = {};
  //! The "/" sign
  Cell* m_divide = {};
  //! The displayed version of the denominator, if needed with parenthesis
  mutable Cell* m_displayedDenom = {};
  // The pointers above point to inner cells and must be kept contiguous.

  //! How much wider should the horizontal line be on both ends than num or denom?
  mutable int m_protrusion = 0;
  /*! The horizontal gap between this frac and any minus before it

    This gap hinders avoids the horizontal rule of a fraction from building a straight
    nearly-uninterrupted horizontal line together with a minus. It is only introduced
    if there is an actual minus.
  */
  mutable int m_horizontalGapLeft = 0;
  /*! The horizontal gap between this frac and any minus that follows it

    This gap hinders avoids the horizontal rule of a fraction from building a straight
    nearly-uninterrupted horizontal line together with a minus. It is only introduced
    if there is an actual minus.
  */
  mutable int m_horizontalGapRight = 0;

  //! The way the fraction should be displayed
  FracType m_fracStyle = FC_NORMAL;

//** Bitfield objects (1 bytes)
//**
  //! Fractions in exponents are shown in their linear form.
  bool m_inExponent : 1 = false;
};

#endif // FRACCELL_H
