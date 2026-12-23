---
name: maxima
description: How to write Maxima and wxMaxima code that derives results symbolically and puts numbers in only at the end, and how to write .wxm worksheets and run them from the command line. Use when writing, explaining or checking Maxima code, .mac or .wxm files, or anything to be run in wxMaxima.
---

# Writing Maxima the way it is meant to be used

Maxima is a computer algebra system. Used as a calculator, with a number
assigned to every variable before the first formula, it only prints numbers,
and the reader can't see where they came from. Used as an algebra system it
prints the formulas that lead to the numbers, so the worksheet explains its
own result and the same derivation works for every other set of inputs.

The tutorials found on the web mostly show the calculator style. Write the
algebra style instead:

1. **Collect the numeric inputs in one list of equations.** Never assign
   them with `:`.
2. **Let variables hold whole equations**, `v_eq: v = ...`, not just the
   right-hand side.
3. **Derive symbolically**: `solve`, `eliminate`, `diff`, `integrate`,
   `ratsimp` on the equations.
4. **Put the numbers in as the last step, with `subst`**, and only then
   `float()` the result.

## An example

```maxima
/* The inputs. Nothing is assigned, so m, h and g stay symbols. */
params: [m = 2, h = 10, g = 981/100];

/* The physics, as equations */
E_pot: E = m*g*h;
E_kin: E = m*v^2/2;

/* Derive the speed. solve() returns every solution; pick the physical one. */
sol: solve([E_pot, E_kin], [E, v]);
v_eq: sol[2][2];

/* Only now the numbers */
v_num: subst(params, v_eq);
float(v_num);
```

This prints `v = sqrt(2) sqrt(g h)` before it prints `v = 14.007...`, so the
reader sees *why* the speed is what it is, and that it doesn't depend on the
mass.

Rules that follow from this:

- **Keep numbers exact until the end.** Write `981/100`, not `9.81`, and
  `1/2`, not `0.5`; floats make `solve` and simplification less reliable and
  turn every intermediate formula into a wall of decimals. Use `float()` (or
  `bfloat()` with `fpprec` for more digits) on the final result.
- **Name every equation you will need again.** Don't build on `%` or on
  output labels like `%o5`: they change when cells are re-evaluated in a
  different order.
- **Pick solutions on purpose.** `solve` returns a list of lists of
  equations. Index into it after looking at it, or filter it, and say why:

```maxima
assume(g > 0, h > 0)$
sublist(sol, lambda([s], is(rhs(s[2]) > 0)));
forget(g > 0, h > 0)$
```

- **Use a solution with `subst`, too**, rather than copying numbers out of
  it:

```maxima
s2: solve([x + y = 3, x - y = 1], [x, y]);
subst(s2[1], x^2 + y);
```

- **To plot or tabulate over one input, leave just that one out of the
  list:**

```maxima
params_but_h: sublist(params, lambda([p], lhs(p) # h));
define(v_of(h), rhs(subst(params_but_h, v_eq)));
makelist([hh, float(v_of(hh))], hh, [1, 5, 10]);
```

  `define()` evaluates the right-hand side once, which is what you want here;
  `v_of(h) := rhs(...)` would re-derive it on every call.
  In wxMaxima the plot is then `wxplot2d(v_of(h), [h, 0, 20])`.

- **Physical units** can travel with the numbers, so a wrong formula shows up
  as wrong units:

```maxima
load(ezunits)$
units: [m = 2`kg, h = 10`m, g = 981/100`m/s^2];
float(subst(units, v_eq));
```

## Why `subst` and not `ev`

`ev(expr, x = 1)` looks like a substitution, but it *evaluates* the
expression again with those bindings, and evaluation sees every variable
that happens to have a value -- including ones assigned in some cell far
above. Nothing warns you. Suppose an earlier cell did `h: 5`:

```maxima
v_sym: v = sqrt(2*g*h);
h: 5$
subst([g = 10], v_sym);
ev(v_sym, g = 10);
kill(h)$
subst([a = b, b = 3], E = a*b);
ev(E = a*b, a = b, b = 3);
```

`subst` gives `v = sqrt(2) sqrt(10) sqrt(h)`, still showing that `h` is
missing; `ev` silently gives `v = 10`, using the stray `h`. `ev` also
substitutes one equation after the other, so `ev(E = a*b, a = b, b = 3)` gives
`E = 3 b` while `subst([a = b, b = 3], E = a*b)` gives `E = 9`.
Use `subst` (or `at`) for numbers, and `ev` only for its flags, such as
`ev(expr, nouns)` to carry out a `'diff` or `'integrate` you wrote as a noun.
The same goes for typing `expr, x = 1;`: that is `ev` too.

Don't `subst` a number for the variable of a `diff`, `integrate` or `sum`
that is still unevaluated: carry it out first (`ev(expr, nouns)`), then
substitute.

If a variable has a value it shouldn't have, `kill(h)` removes it;
`values;` lists every variable that has one.

## Maxima syntax that trips people up

- `:` assigns, `=` is an equation (which Maxima doesn't solve by itself),
  `:=` defines a function, `define(f(x), expr)` defines one from an
  expression that has to be evaluated first.
- `;` ends a statement and shows its result, `$` ends it silently.
- `%pi`, `%e`, `%i` are the constants; `pi`, `e` and `i` are ordinary
  symbols. `inf`, `minf` are the infinities.
- `log` is the natural logarithm. Trigonometric functions use radians.
- Lists are `[a, b]`, indexed from 1: `l[1]`.
- `ratsimp`, `factor`, `expand`, `trigsimp`, `radcan` simplify in different
  directions; try more than one.
- `is(a = b)` compares syntactically, `is(equal(a, b))` mathematically.

## wxMaxima

wxMaxima is a worksheet front end to Maxima: a document of cells, each
holding Maxima code, text or a heading, with the output shown as typeset
maths.

- **Plots go into the worksheet** with the `wx` variants: `wxplot2d`,
  `wxplot3d`, `wxdraw2d`, `wxdraw3d`, `wximplicit_plot`, `wxcontour_plot`;
  `wxanimate_draw` / `with_slider_draw` make animations. Without the `wx`,
  the plot opens in a separate gnuplot window.
- `table_form(list_of_lists)` shows a table.
- Write the explanation into text cells, and structure a long worksheet
  with section headings, so the worksheet reads as a document.

### The .wxm file format

A `.wxm` file is plain text that Maxima's `batch()` can run as it is, and
that wxMaxima opens as a worksheet. Each cell is delimited by marker comments:

```text
/* [wxMaxima batch file version 1] [ DO NOT EDIT BY HAND! ]*/

/* [wxMaxima: title   start ]
Free fall
   [wxMaxima: title   end   ] */

/* [wxMaxima: section start ]
The speed after falling a height h
   [wxMaxima: section end   ] */

/* [wxMaxima: comment start ]
Energy conservation gives the speed without knowing the mass.
   [wxMaxima: comment end   ] */

/* [wxMaxima: input   start ] */
params: [m = 2, h = 10, g = 981/100]$
v_eq: v = sqrt(2*g*h);
/* [wxMaxima: input   end   ] */
```

The other headings are `subsect`, `subsubsect`, `heading5` and `heading6`.
Copy the markers exactly, spaces included. Text cells sit inside a Maxima
comment, so their text must not contain `*/` or `/*`.
A `.wxmx` file is a zip archive (worksheet plus images); don't write one by
hand, write a `.wxm` and let wxMaxima convert it:
`wxmaxima --export=file.wxmx file.wxm` does that without a display and
without starting Maxima.

### Running wxMaxima from the command line

- `wxmaxima --batch file.wxm` evaluates the worksheet, saves it with its
  output and exits. Add `--exit-on-error` so a Maxima error ends the run with
  exit status 90 instead of leaving the window open.
- `wxmaxima --batch --export=file.html file.wxm` (also `.pdf`, `.tex`,
  `.typ`, `.mac`, `.wxm`, `.wxmx`) evaluates and exports. `--export` without
  `--batch` or `--eval` exports without evaluating.
- `wxmaxima --print-wxm file.wxmx` prints a worksheet as `.wxm` text, and
  `wxmaxima --textdiff old.wxmx new.wxmx` prints a unified diff of two
  worksheets' `.wxm` text. Neither needs a display or Maxima. Read and
  change a `.wxmx` through its `.wxm` text rather than unpacking the zip;
  converting it back drops its output, which re-evaluating restores.
- `maxima --batch=file.mac` runs plain Maxima code without wxMaxima.
- `wxmaxima --print-skill` prints this text.
