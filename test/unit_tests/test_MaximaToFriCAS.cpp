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
  Tests for wxm::MaximaToFriCAS(), the translation behind "Copy for FriCAS".
  GUI-free.

  Every expected FriCAS line below was run through a real FriCAS (1.3.10)
  and gave the same result Maxima gives for the input.
*/

#include "MaximaToFriCAS.h"

#include <wx/init.h>

// Not CATCH_CONFIG_MAIN: see test_SyntaxErrorLocation.cpp
#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

using wxm::MaximaToFriCAS;

SCENARIO("What both languages spell alike stays as it is") {
  CHECK(MaximaToFriCAS(wxS("%pi+%e^(%i*x)")) == wxS("%pi+%e^(%i*x)"));
  CHECK(MaximaToFriCAS(wxS("sqrt(2)*abs(-3)")) == wxS("sqrt(2)*abs(-3)"));
  CHECK(MaximaToFriCAS(wxS("[1,2,3]")) == wxS("[1,2,3]"));
  CHECK(MaximaToFriCAS(wxS("x = y")) == wxS("x = y"));
  CHECK(MaximaToFriCAS(wxS("integrate(sin(x)^2,x)")) == wxS("integrate(sin(x)^2, x)"));
  CHECK(MaximaToFriCAS(wxS("x^-1")) == wxS("x^-1"));
}

SCENARIO("Assignments and function definitions") {
  CHECK(MaximaToFriCAS(wxS("a:3")) == wxS("a := 3"));
  CHECK(MaximaToFriCAS(wxS("f(x):=x^2")) == wxS("f(x) == x^2"));
  CHECK(MaximaToFriCAS(wxS("x#y")) == wxS("x ~= y"));
}

SCENARIO("Statements end in a line break, or in a ; if Maxima didn't show them") {
  CHECK(MaximaToFriCAS(wxS("x:1$ y:x+2;")) == wxS("x := 1;\ny := x+2"));
  CHECK(MaximaToFriCAS(wxS("a;\n\nb;\n")) == wxS("a\nb"));
  // A statement continued on the next line stays on one: a line break would
  // end it in FriCAS
  CHECK(MaximaToFriCAS(wxS("x+\n  y;")) == wxS("x+ y"));
  // ";" in a string doesn't end anything
  CHECK(MaximaToFriCAS(wxS("\"a; b\"")) == wxS("\"a; b\""));
}

SCENARIO("Comments become FriCAS comments ahead of their statement") {
  CHECK(MaximaToFriCAS(wxS("/* area */ a:2*%pi /* r = 1 */;")) ==
        wxS("-- area\n-- r = 1\na := 2*%pi"));
  CHECK(MaximaToFriCAS(wxS("/* one\ntwo */")) == wxS("-- one\n-- two"));
  // Maxima's comments nest
  CHECK(MaximaToFriCAS(wxS("/* a /* b */ c */ x;")) == wxS("-- a /* b */ c\nx"));
}

SCENARIO("Constants FriCAS spells differently") {
  CHECK(MaximaToFriCAS(wxS("limit(1/x,x,inf)")) == wxS("limit(1/x, x = %plusInfinity)"));
  CHECK(MaximaToFriCAS(wxS("minf")) == wxS("%minusInfinity"));
  CHECK(MaximaToFriCAS(wxS("infinity")) == wxS("%infinity"));
  // Only the variable: a function of that name is someone else's
  CHECK(MaximaToFriCAS(wxS("inf(3)")) == wxS("inf(3)"));
  // A bigfloat
  CHECK(MaximaToFriCAS(wxS("1.5b10+2.0e-3")) == wxS("1.5e10+2.0e-3"));
}

SCENARIO("Functions with their arguments arranged differently") {
  CHECK(MaximaToFriCAS(wxS("integrate(x,x,0,n+1)")) == wxS("integrate(x, x = 0..n+1)"));
  CHECK(MaximaToFriCAS(wxS("'integrate(exp(-x^2),x,minf,inf)")) ==
        wxS("integrate(exp(-x^2), x = %minusInfinity..%plusInfinity)"));
  CHECK(MaximaToFriCAS(wxS("sum(k^2,k,1,n)")) == wxS("sum(k^2, k = 1..n)"));
  CHECK(MaximaToFriCAS(wxS("product(k,k,1,5)")) == wxS("product(k, k = 1..5)"));
  CHECK(MaximaToFriCAS(wxS("limit(sin(x)/x,x,0)")) == wxS("limit(sin(x)/x, x = 0)"));
  CHECK(MaximaToFriCAS(wxS("limit(1/x,x,0,plus)")) == wxS("limit(1/x, x = 0, \"right\")"));
  CHECK(MaximaToFriCAS(wxS("limit(1/x,x,0,minus)")) == wxS("limit(1/x, x = 0, \"left\")"));
}

SCENARIO("Derivatives") {
  CHECK(MaximaToFriCAS(wxS("diff(sin(x),x)")) == wxS("D(sin(x), x)"));
  CHECK(MaximaToFriCAS(wxS("'diff(f(x),x,2)")) == wxS("D(f(x), x, 2)"));
  CHECK(MaximaToFriCAS(wxS("diff(x^2*y^3,x,1,y,2)")) ==
        wxS("D(x^2*y^3, [x, y], [1, 2])"));
  // The total differential has no counterpart
  CHECK(MaximaToFriCAS(wxS("diff(f)")) == wxS("diff(f)"));
}

SCENARIO("Matrices, sets and operators") {
  CHECK(MaximaToFriCAS(wxS("matrix([1,2],[3,4])")) == wxS("matrix([[1,2], [3,4]])"));
  // The way a MatrCell copies itself
  CHECK(MaximaToFriCAS(wxS("matrix(\n\t\t[1,\t2],\n\t\t[3,\t4]\n\t)")) ==
        wxS("matrix([[1, 2], [3, 4]])"));
  CHECK(MaximaToFriCAS(wxS("A . B")) == wxS("A * B"));
  CHECK(MaximaToFriCAS(wxS("A^^2")) == wxS("A^2"));
  CHECK(MaximaToFriCAS(wxS("{1,2}")) == wxS("set([1,2])"));
  CHECK(MaximaToFriCAS(wxS("n!+(n+1)!")) == wxS("factorial(n)+factorial(n+1)"));
  // The double factorial has no counterpart
  CHECK(MaximaToFriCAS(wxS("n!!")) == wxS("n!!"));
}

SCENARIO("Functions FriCAS knows under another name") {
  CHECK(MaximaToFriCAS(wxS("gamma(5)+realpart(z)+atan2(y,x)")) ==
        wxS("Gamma(5)+real(z)+atan(y, x)"));
  CHECK(MaximaToFriCAS(wxS("bessel_j(0,x)")) == wxS("besselJ(0, x)"));
  CHECK(MaximaToFriCAS(wxS("float(%pi)")) == wxS("numeric(%pi)"));
  // A variable of that name is left alone
  CHECK(MaximaToFriCAS(wxS("gamma+1")) == wxS("gamma+1"));
}

SCENARIO("What there is no counterpart for keeps its Maxima name") {
  CHECK(MaximaToFriCAS(wxS("ratsimp(x)")) == wxS("ratsimp(x)"));
}

SCENARIO("The signs wxMaxima shows or Maxima accepts as an alias") {
  CHECK(MaximaToFriCAS(wxS("2\u00B7\u03C0")) == wxS("2*%pi"));
  CHECK(MaximaToFriCAS(wxS("x\u2264\u221E")) == wxS("x<=%plusInfinity"));
  CHECK(MaximaToFriCAS(wxS("a\u2212b")) == wxS("a-b"));
}

SCENARIO("Broken code doesn't break the translation") {
  CHECK(MaximaToFriCAS(wxS("")) == wxS(""));
  CHECK(MaximaToFriCAS(wxS("f(x")) == wxS("f(x"));
  CHECK(MaximaToFriCAS(wxS("integrate(x,x,0")) == wxS("integrate(x,x,0"));
  CHECK(MaximaToFriCAS(wxS("x)]")) == wxS("x)]"));
  CHECK(MaximaToFriCAS(wxS("\"open")) == wxS("\"open"));
  CHECK(MaximaToFriCAS(wxS("/* open")) == wxS("-- open"));
  CHECK(MaximaToFriCAS(wxS("x\\")) == wxS("x"));
}

int main(int argc, char *argv[]) {
  wxInitializer initializer;
  return Catch::Session().run(argc, argv);
}
