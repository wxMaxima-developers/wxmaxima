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
  The Maxima-to-FriCAS translation behind "Copy for FriCAS"; see
  MaximaToFriCAS.h for what it does and doesn't translate.

  It works in three steps: a small tokenizer (not MaximaTokenizer, which
  needs a Configuration and replaces "*" by "·" when the user asked for
  that), a tree of nested brackets, so that a function's arguments can be
  rearranged, and an emitter that walks that tree.
*/

#include "MaximaToFriCAS.h"

#include <wx/arrstr.h>
#include <wx/hashmap.h>

#include <unordered_map>
#include <utility>
#include <vector>

namespace wxm {
// A namespace of its own, as unity builds put this file together with
// others that have an IsDigit() or a Token in their anonymous namespace.
namespace fricas {
namespace {

struct Token {
  enum Kind { name, number, string, op, space, comment, terminator };
  Kind kind = op;
  wxString text;
};

bool IsNameStart(wxUniChar ch) {
  return ((ch >= 'a') && (ch <= 'z')) || ((ch >= 'A') && (ch <= 'Z')) ||
    (ch == '_') || (ch == '%') ||
    // A letter outside ASCII. The few signs above 127 we translate are
    // handled before this is asked.
    (ch.GetValue() > 127);
}

bool IsDigit(wxUniChar ch) { return (ch >= '0') && (ch <= '9'); }

bool IsSpace(wxUniChar ch) {
  return (ch == ' ') || (ch == '\t') || (ch == '\n') || (ch == '\r') ||
    (ch.GetValue() == 0xA0);
}

//! Signs Maxima accepts as an alias (wxMathML.lisp) or wxMaxima displays
const std::unordered_map<wxUniChar::value_type, Token> &UnicodeSigns() {
  static const std::unordered_map<wxUniChar::value_type, Token> signs = {
    {0x03C0, {Token::name, wxS("%pi")}},     // π
    {0x221E, {Token::name, wxS("inf")}},     // ∞
    {0x221A, {Token::name, wxS("sqrt")}},    // √
    {0x2264, {Token::op, wxS("<=")}},        // ≤
    {0x2265, {Token::op, wxS(">=")}},        // ≥
    {0x2260, {Token::op, wxS("#")}},         // ≠
    {0x00B7, {Token::op, wxS("*")}},         // ·
    {0x00D7, {Token::op, wxS("*")}},         // ×
    {0x2212, {Token::op, wxS("-")}},         // −
    {0x22C0, {Token::name, wxS("and")}},     // ⋀
    {0x22C1, {Token::name, wxS("or")}},      // ⋁
    {0x00AC, {Token::name, wxS("not")}},     // ¬
  };
  return signs;
}

std::vector<Token> Tokenize(const wxString &code) {
  std::vector<Token> tokens;
  const size_t len = code.Length();
  size_t pos = 0;
  while (pos < len) {
    const wxUniChar ch = code[pos];
    if (IsSpace(ch)) {
      while ((pos < len) && IsSpace(code[pos]))
        pos++;
      tokens.push_back({Token::space, wxS(" ")});
      continue;
    }
    // A comment. Maxima's nest.
    if ((ch == '/') && (pos + 1 < len) && (code[pos + 1] == '*')) {
      size_t depth = 0;
      const size_t start = pos + 2;
      size_t end = len;
      while (pos < len) {
        if ((code[pos] == '/') && (pos + 1 < len) && (code[pos + 1] == '*')) {
          depth++;
          pos += 2;
        } else if ((code[pos] == '*') && (pos + 1 < len) && (code[pos + 1] == '/')) {
          pos += 2;
          if (--depth == 0) {
            end = pos - 2;
            break;
          }
        } else
          pos++;
      }
      if (end < start)
        end = start;
      tokens.push_back({Token::comment, code.Mid(start, end - start)});
      continue;
    }
    if (ch == '"') {
      const size_t start = pos++;
      while (pos < len) {
        if (code[pos] == '\\')
          pos += 2;
        else if (code[pos++] == '"')
          break;
      }
      if (pos > len)
        pos = len;
      tokens.push_back({Token::string, code.Mid(start, pos - start)});
      continue;
    }
    if (const auto sign = UnicodeSigns().find(ch.GetValue());
        sign != UnicodeSigns().end()) {
      tokens.push_back(sign->second);
      pos++;
      continue;
    }
    if (IsDigit(ch) || ((ch == '.') && (pos + 1 < len) && IsDigit(code[pos + 1]))) {
      wxString number;
      while (pos < len) {
        const wxUniChar c = code[pos];
        const bool exponentSign =
          ((c == '+') || (c == '-')) && !number.IsEmpty() &&
          wxString(wxS("eEbBdDfF")).Contains(number.Last());
        if (!(IsDigit(c) || (c == '.') || exponentSign ||
              ((c >= 'a') && (c <= 'z')) || ((c >= 'A') && (c <= 'Z'))))
          break;
        number += c;
        pos++;
      }
      // A bigfloat (1.5b10) is a float with an exponent for FriCAS
      number.Replace(wxS("b"), wxS("e"));
      number.Replace(wxS("B"), wxS("e"));
      tokens.push_back({Token::number, std::move(number)});
      continue;
    }
    if (IsNameStart(ch) || (ch == '\\')) {
      wxString name;
      while (pos < len) {
        const wxUniChar c = code[pos];
        if (c == '\\') {
          // An escaped character is part of the name
          if (pos + 1 < len)
            name += code[pos + 1];
          pos += 2;
          continue;
        }
        if (!(IsNameStart(c) || IsDigit(c)) ||
            (UnicodeSigns().find(c.GetValue()) != UnicodeSigns().end()))
          break;
        name += c;
        pos++;
      }
      tokens.push_back({Token::name, std::move(name)});
      continue;
    }
    if ((ch == ';') || (ch == '$')) {
      tokens.push_back({Token::terminator, wxString(ch)});
      pos++;
      continue;
    }
    tokens.push_back({Token::op, wxString(ch)});
    pos++;
  }
  return tokens;
}

/*! A token, or a bracketed group of nodes

  A group's token is its opening bracket; m_close is empty if the code
  ended before the bracket was closed.
*/
struct Node {
  Token token;
  std::vector<Node> inner;
  wxString close;
  bool isGroup = false;
};

wxString ClosingBracket(const wxString &opening) {
  if (opening == wxS("("))
    return wxS(")");
  if (opening == wxS("["))
    return wxS("]");
  if (opening == wxS("{"))
    return wxS("}");
  return {};
}

//! Reads nodes up to the closing bracket `close` (or the end)
std::vector<Node> Parse(const std::vector<Token> &tokens, size_t &pos,
                        const wxString &close) {
  std::vector<Node> nodes;
  while (pos < tokens.size()) {
    const Token &token = tokens[pos++];
    if (token.kind == Token::op) {
      if (!close.IsEmpty() && (token.text == close))
        return nodes;
      const wxString closing = ClosingBracket(token.text);
      if (!closing.IsEmpty()) {
        Node group;
        group.token = token;
        group.isGroup = true;
        group.inner = Parse(tokens, pos, closing);
        // Parse() stops after the closing bracket, or at the end
        if ((pos > 0) && (pos <= tokens.size()) &&
            (tokens[pos - 1].kind == Token::op) && (tokens[pos - 1].text == closing))
          group.close = closing;
        nodes.push_back(std::move(group));
        continue;
      }
    }
    Node node;
    node.token = token;
    nodes.push_back(std::move(node));
  }
  return nodes;
}

bool IsOp(const Node &node, const wxString &text) {
  return !node.isGroup && (node.token.kind == Token::op) && (node.token.text == text);
}

bool IsSpaceNode(const Node &node) {
  return !node.isGroup &&
    ((node.token.kind == Token::space) || (node.token.kind == Token::comment));
}

//! Maxima functions FriCAS knows under another name, with the same arguments
const std::unordered_map<wxString, wxString, wxStringHash> &RenamedFunctions() {
  static const std::unordered_map<wxString, wxString, wxStringHash> renamed = {
    {wxS("atan2"), wxS("atan")},
    {wxS("realpart"), wxS("real")},
    {wxS("imagpart"), wxS("imag")},
    {wxS("gamma"), wxS("Gamma")},
    {wxS("beta"), wxS("Beta")},
    {wxS("bessel_j"), wxS("besselJ")},
    {wxS("bessel_y"), wxS("besselY")},
    {wxS("bessel_i"), wxS("besselI")},
    {wxS("bessel_k"), wxS("besselK")},
    {wxS("zeta"), wxS("riemannZeta")},
    {wxS("signum"), wxS("sign")},
    {wxS("invert"), wxS("inverse")},
    {wxS("float"), wxS("numeric")},
    {wxS("entier"), wxS("floor")},
  };
  return renamed;
}

//! Maxima variables FriCAS spells differently
const std::unordered_map<wxString, wxString, wxStringHash> &RenamedConstants() {
  static const std::unordered_map<wxString, wxString, wxStringHash> renamed = {
    {wxS("inf"), wxS("%plusInfinity")},
    {wxS("minf"), wxS("%minusInfinity")},
    {wxS("infinity"), wxS("%infinity")},
  };
  return renamed;
}

class Emitter {
public:
  //! The comments met since the last call of TakeComments()
  std::vector<wxString> TakeComments() {
    // swap() rather than std::move(): a moved-from vector is only "valid but
    // unspecified", and the next statement adds to this one again
    std::vector<wxString> comments;
    comments.swap(m_comments);
    return comments;
  }

  wxString Sequence(const std::vector<Node> &nodes) {
    wxString out;
    for (size_t i = 0; i < nodes.size(); i++) {
      const Node &node = nodes[i];
      if (node.isGroup) {
        out += Operand(Group(node), nodes, i);
        continue;
      }
      const Token &token = node.token;
      switch (token.kind) {
      case Token::space:
        out += wxS(" ");
        break;
      case Token::comment:
        m_comments.push_back(token.text);
        out += wxS(" ");
        break;
      case Token::string:
      case Token::number:
        out += Operand(token.text, nodes, i);
        break;
      case Token::terminator:
        // Only inside brackets; the top level splits statements at them
        out += token.text;
        break;
      case Token::name: {
        const size_t next = NextNonSpace(nodes, i + 1);
        if ((next < nodes.size()) && nodes[next].isGroup &&
            (nodes[next].token.text == wxS("("))) {
          i = next;
          out += Operand(Call(token.text, nodes[next]), nodes, i);
        } else {
          const auto constant = RenamedConstants().find(token.text);
          out += Operand(constant != RenamedConstants().end() ? constant->second
                         : token.text, nodes, i);
        }
        break;
      }
      case Token::op:
        out += Operator(nodes, i);
        break;
      }
    }
    return out;
  }

private:
  static size_t NextNonSpace(const std::vector<Node> &nodes, size_t i) {
    while ((i < nodes.size()) && IsSpaceNode(nodes[i]))
      i++;
    return i;
  }

  /*! An operand, which a following "!" turns into factorial()

    \param i The last node of the operand; moved past the "!" if there is one.
  */
  static wxString Operand(const wxString &text, const std::vector<Node> &nodes,
                          size_t &i) {
    if ((i + 1 < nodes.size()) && IsOp(nodes[i + 1], wxS("!")) &&
        !((i + 2 < nodes.size()) && IsOp(nodes[i + 2], wxS("!")))) {
      i++;
      wxString arg = text;
      if (arg.StartsWith(wxS("(")) && arg.EndsWith(wxS(")")))
        arg = arg.Mid(1, arg.Length() - 2);
      return wxS("factorial(") + arg + wxS(")");
    }
    return text;
  }

  wxString Operator(const std::vector<Node> &nodes, size_t &i) {
    const wxString &op = nodes[i].token.text;
    const bool hasNext = i + 1 < nodes.size();
    if (op == wxS(":")) {
      if (hasNext && IsOp(nodes[i + 1], wxS("="))) {
        i++;
        return wxS(" == ");
      }
      if (hasNext && IsOp(nodes[i + 1], wxS(":"))) {
        i++;
        return wxS("::");
      }
      return wxS(" := ");
    }
    if (op == wxS("#"))
      return wxS(" ~= ");
    if (op == wxS("."))
      return wxS("*");
    if ((op == wxS("^")) && hasNext && IsOp(nodes[i + 1], wxS("^"))) {
      i++;
      return wxS("^");
    }
    if (op == wxS("'")) {
      // A noun form ('diff(...)): FriCAS has none, and evaluates
      const size_t name = NextNonSpace(nodes, i + 1);
      if ((name < nodes.size()) && !nodes[name].isGroup &&
          (nodes[name].token.kind == Token::name)) {
        const size_t group = NextNonSpace(nodes, name + 1);
        if ((group < nodes.size()) && nodes[group].isGroup &&
            (nodes[group].token.text == wxS("(")))
          return {};
      }
    }
    return op;
  }

  wxString Group(const Node &group) {
    const wxString inner = Sequence(group.inner);
    if (group.token.text == wxS("{"))
      return wxS("set([") + inner + wxS("])");
    return group.token.text + inner + group.close;
  }

  //! The arguments of a call, translated and trimmed
  std::vector<wxString> Arguments(const Node &group) {
    std::vector<wxString> args;
    std::vector<Node> current;
    for (const Node &node : group.inner) {
      if (IsOp(node, wxS(","))) {
        args.push_back(Sequence(current).Trim().Trim(false));
        current.clear();
      } else
        current.push_back(node);
    }
    const wxString last = Sequence(current).Trim().Trim(false);
    if (!last.IsEmpty() || !args.empty())
      args.push_back(last);
    return args;
  }

  static wxString Join(const std::vector<wxString> &args, size_t first = 0) {
    wxString out;
    for (size_t i = first; i < args.size(); i++) {
      if (i > first)
        out += wxS(", ");
      out += args[i];
    }
    return out;
  }

  wxString Call(const wxString &name, const Node &group) {
    if (group.close.IsEmpty())
      // An unfinished call: nothing to rearrange
      return name + Group(group);
    const std::vector<wxString> args = Arguments(group);
    const size_t n = args.size();
    if (name == wxS("diff")) {
      // diff(f) is the total differential, which FriCAS doesn't have
      if ((n == 2) || (n == 3))
        return wxS("D(") + Join(args) + wxS(")");
      if ((n >= 5) && (n % 2 == 1)) {
        wxString vars, orders;
        for (size_t i = 1; i < n; i += 2) {
          if (i > 1) {
            vars += wxS(", ");
            orders += wxS(", ");
          }
          vars += args[i];
          orders += args[i + 1];
        }
        return wxS("D(") + args[0] + wxS(", [") + vars + wxS("], [") + orders + wxS("])");
      }
    }
    if (((name == wxS("integrate")) || (name == wxS("sum")) ||
         (name == wxS("product"))) && (n == 4))
      return name + wxS("(") + args[0] + wxS(", ") + args[1] + wxS(" = ") + args[2] +
        wxS("..") + args[3] + wxS(")");
    if (name == wxS("limit")) {
      if (n == 3)
        return wxS("limit(") + args[0] + wxS(", ") + args[1] + wxS(" = ") + args[2] +
          wxS(")");
      if ((n == 4) && ((args[3] == wxS("plus")) || (args[3] == wxS("minus"))))
        return wxS("limit(") + args[0] + wxS(", ") + args[1] + wxS(" = ") + args[2] +
          ((args[3] == wxS("plus")) ? wxS(", \"right\")") : wxS(", \"left\")"));
    }
    if (name == wxS("matrix")) {
      bool rows = n > 0;
      for (const auto &row : args)
        rows = rows && row.StartsWith(wxS("[")) && row.EndsWith(wxS("]"));
      if (rows)
        return wxS("matrix([") + Join(args) + wxS("])");
    }
    const auto renamed = RenamedFunctions().find(name);
    return ((renamed != RenamedFunctions().end()) ? renamed->second : name) +
      wxS("(") + Join(args) + wxS(")");
  }

  std::vector<wxString> m_comments;
};

//! Removes runs of spaces outside strings, and leading/trailing ones
wxString TidySpaces(const wxString &text) {
  wxString out;
  bool inString = false;
  bool escaped = false;
  for (const wxUniChar ch : text) {
    if (inString) {
      out += ch;
      if (escaped)
        escaped = false;
      else if (ch == '\\')
        escaped = true;
      else if (ch == '"')
        inString = false;
      continue;
    }
    if (ch == '"')
      inString = true;
    if ((ch == ' ') && (out.IsEmpty() || out.EndsWith(wxS(" "))))
      continue;
    // No space inside brackets
    if (((ch == ')') || (ch == ']')) && out.EndsWith(wxS(" ")))
      out.RemoveLast();
    if ((ch == ' ') && (out.EndsWith(wxS("(")) || out.EndsWith(wxS("["))))
      continue;
    out += ch;
  }
  return out.Trim();
}

} // namespace
} // namespace fricas

wxString MaximaToFriCAS(const wxString &maxima) {
  using namespace fricas;
  const std::vector<Token> tokens = Tokenize(maxima);
  size_t pos = 0;
  const std::vector<Node> tree = Parse(tokens, pos, wxEmptyString);

  Emitter emitter;
  wxString result;
  std::vector<Node> statement;
  const auto flush = [&](const wxString &terminator) {
    const wxString code = TidySpaces(emitter.Sequence(statement));
    statement.clear();
    for (const wxString &comment : emitter.TakeComments()) {
      wxString text = comment;
      text.Trim().Trim(false);
      // Each line of the comment gets a "--" of its own
      for (wxString line : wxSplit(text, '\n', '\0')) {
        line.Trim().Trim(false);
        result += wxS("--");
        if (!line.IsEmpty())
          result += wxS(" ") + line;
        result += wxS("\n");
      }
    }
    if (!code.IsEmpty())
      result += code + ((terminator == wxS("$")) ? wxS(";") : wxS("")) + wxS("\n");
  };
  for (const Node &node : tree) {
    if (!node.isGroup && (node.token.kind == Token::terminator))
      flush(node.token.text);
    else
      statement.push_back(node);
  }
  flush(wxS(";"));
  if (result.EndsWith(wxS("\n")))
    result.RemoveLast();
  return result;
}

} // namespace wxm
