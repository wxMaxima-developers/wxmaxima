// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//  Copyright (C) 2014-2016 Gunter Königsmann <wxMaxima@physikbuch.de>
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
  This file declares the class IntCell

  IntCell is the Cell type that represents maxima's <code>integrate()</code> command.
*/

#ifndef INTCELL_H
#define INTCELL_H

#include "Cell.h"

/*! This class represents an integral

  This class represents an integral including the integral sign and its contents.
*/
// cppcheck-suppress ctuOneDefinitionRuleViolation
class IntCell final : public Cell
{
public:
  /*! \image html IntCellGeometry.svg */
  IntCell(GroupCell *group, Configuration *config,
          std::unique_ptr<Cell> &&base, std::unique_ptr<Cell> &&lowerLimit,
          std::unique_ptr<Cell> &&upperLimit, std::unique_ptr<Cell> &&var);
  IntCell(GroupCell *group, Configuration *config,
          std::unique_ptr<Cell> &&base, std::unique_ptr<Cell> &&var);
  IntCell(GroupCell *group, const IntCell &cell);
  std::unique_ptr<Cell> Copy(GroupCell *group) const override;
  const CellTypeInfo &GetInfo() override;

  size_t GetInnerCellCount() const override { return 9; }
  Cell *GetInnerCell(size_t index) const override {
    switch (index) {
    case 0:
      return m_open.get();
    case 1:
      return m_base.get();
    case 2:
      return m_comma1.get();
    case 3:
      return m_var.get();
    case 4:
      return m_comma2.get();
    case 5:
      return m_lowerLimit.get();
    case 6:
      return m_comma3.get();
    case 7:
      return m_upperLimit.get();
    case 8:
      return m_close.get();
    default:
      return nullptr;
    }
  }

  void Recalculate(const AFontSize fontsize) const override;

  using Cell::SetCurrentPoint;
  void SetCurrentPoint(wxPoint point) const override;
  void Draw(wxDC *dc, wxDC *antialiassingDC) override;

  enum IntegralType : int8_t
  {
    INT_DEF, //!< A definite integral, meaning an integral with limits.
    INT_IDEF //!> An indefinite integral, meaning an integral without limits
  };

  //! Choose between definite and indefinite integrals
  void SetIntStyle(IntegralType style) { m_intStyle = style; }

  wxString ToMathML() const override;
  wxString ToMatlab() const override;
  wxString ToOMML() const override;
  wxString ToString() const override;
  wxString ToTeX() const override;
  wxString ToTypst() const override;
  wxString ToXML() const override;

  bool BreakUp() const override;

  /*! ORDER MATTERS, and this is a runtime-conditional SUBSET of
    GetInnerCellCount()/GetInnerCell() above, not the same fixed 9 slots:
    when HasLimits(), the linear form omits the lower/upper limit entirely
    (just "integrate(base,var)"); otherwise it includes them (see BreakUp()
    for the exact rationale -- this mirrors it precisely, don't derive it
    independently). Also: if the integration variable cell m_var itself
    starts with a leading "d" sibling (the usual case), that leading piece
    is skipped and the chain starts at m_var->GetNext() instead -- returning
    that as the "head" is enough, since GetNext() from there still reaches
    the same tail.
  */
  size_t GetBrokenCellCount() const override { return HasLimits() ? 5 : 9; }
  Cell *GetBrokenCell(size_t index) const override {
    Cell *const varHead = m_var->GetNext() ? m_var->GetNext() : m_var.get();
    if (HasLimits()) {
      switch (index) {
      case 0:
        return m_open.get();
      case 1:
        return m_base.get();
      case 2:
        return m_comma1.get();
      case 3:
        return varHead;
      case 4:
        return m_close.get();
      default:
        return nullptr;
      }
    }
    switch (index) {
    case 0:
      return m_open.get();
    case 1:
      return m_base.get();
    case 2:
      return m_comma1.get();
    case 3:
      return varHead;
    case 4:
      return m_comma2.get();
    case 5:
      return m_lowerLimit.get();
    case 6:
      return m_comma3.get();
    case 7:
      return m_upperLimit.get();
    case 8:
      return m_close.get();
    default:
      return nullptr;
    }
  }

  //! Does this integral have limits?
  bool HasLimits() const {return (m_intStyle == INT_DEF) &&
      (m_upperLimit != nullptr) && (m_lowerLimit != nullptr); }
  
private:
  wxCoord IntSignLimitYoffset() const { return Scale_Px(8); }
  void MakeBreakUpCells() const override;
  const static wxString m_svgIntegralSign;
  // The pointers below point to inner cells and must be kept contiguous.
  // ** This is the draw list order. All pointers must be the same:
  // ** either Cell * or std::unique_ptr<Cell>. NO OTHER TYPES are allowed.
  //! A text cell reading "integrate("
  mutable std::unique_ptr<Cell> m_open;
  //! The part of the formula that is to be integrated.
  std::unique_ptr<Cell> m_base;
  mutable std::unique_ptr<Cell> m_comma1;
  //! The integration variable
  std::unique_ptr<Cell> m_var;
  mutable std::unique_ptr<Cell> m_comma2;
  //! The lower limit of the integral
  std::unique_ptr<Cell> m_lowerLimit;
  mutable std::unique_ptr<Cell> m_comma3;
  //! The upper limit of the integral
  std::unique_ptr<Cell> m_upperLimit;
  //! A text cell reading ")"
  mutable std::unique_ptr<Cell> m_close;
  // The pointers above point to inner cells and must be kept contiguous.

  //! The height of the integral sign
  mutable CachedInteger<wxCoord> m_signHeight;
  //! The width of the integral sign
  mutable CachedInteger<wxCoord> m_signWidth;
  //! How far is the integral sign's center from the top of this cell?
  mutable CachedInteger<wxCoord> m_signTop;
#if defined __WXMSW__
  wxCoord m_charHeight = 12;
  wxCoord m_charWidth = 12;
#endif

  //! Is this integral definitive?
  IntegralType m_intStyle = INT_IDEF;
};

#endif  // INTCELL_Hs.
