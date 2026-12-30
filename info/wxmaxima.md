# The wxMaxima user manual

WxMaxima is a graphical user interface (GUI) for the _Maxima_ computer algebra system (CAS). WxMaxima allows one to use all of _Maxima_’s functions. In addition, it provides convenient wizards for accessing the most commonly used features. This manual describes some of the features that make wxMaxima one of the most popular GUIs for _Maxima_.

![wxMaxima logo](./wxMaximaLogo.png){ id=img_wxMaximaLogo }

______________________________________________________________________

# Introduction to wxMaxima

## _Maxima_ and wxMaxima

In the open-source domain, big systems are normally split into smaller projects that are easier to handle for small groups of developers. For example a CD burner program will consist of a command-line tool that actually burns the CD and a graphical user interface that allows users to implement it without having to learn about all the command line switches and in fact without using the command line at all. One advantage of this approach is that the developing work that was invested into the command-line program can be shared by many programs: The same CD-burner command-line program can be used as a “send-to-CD”-plug-in for a file manager application, for the “burn to CD” function of a music player and as the CD writer for a DVD backup tool. Another advantage is that splitting one big task into smaller parts allows the developers to provide several user interfaces for the same program.

A computer algebra system (CAS) like _Maxima_ fits into this framework. A CAS can provide the logic behind an arbitrary precision calculator application or it can do automatic transforms of formulas in the background of a bigger system (e.g., [Sage](https://www.sagemath.org/)). Alternatively, it can be used directly as a free-standing system. _Maxima_ can be accessed via a command line. Often, however, an interface like _wxMaxima_ proves a more efficient way to access the software, especially for newcomers.

### _Maxima_

_Maxima_ is a full-featured computer algebra system (CAS). A CAS is a program that can solve mathematical problems by rearranging formulas and finding a formula that solves the problem as opposed to just outputting the numeric value of the result. In other words, _Maxima_ can serve as a calculator that gives numerical representations of variables, and it can also provide analytical solutions. Furthermore, it offers a range of numerical methods of analysis for equations or systems of equations that cannot be solved analytically.

![Maxima screenshot, command line](./maxima_screenshot.png){ id=img_maxima_screenshot }

Extensive documentation for _Maxima_ is  [available in the internet](https://maxima.sourceforge.io/documentation.html). Part of this documentation is also available in wxMaxima’s help menu. Pressing the Help key (on most systems the <kbd>F1</kbd> key) causes _wxMaxima_’s context-sensitive help feature to automatically jump to _Maxima_’s manual page for the command at the cursor.

### WxMaxima

_WxMaxima_ is a graphical user interface that provides the full functionality and flexibility of _Maxima_. WxMaxima offers users a graphical display and many features that make working with _Maxima_ easier. For example _wxMaxima_ allows one to export any cell’s contents (or, if that is needed, any part of a formula, as well) as text, as LaTeX or as MathML specification at a simple right-click. Indeed, an entire workbook can be exported, either as a HTML file, as a LaTeX file or as a Typst file. Documentation for _wxMaxima_, including workbooks to illustrate aspects of its use, is online at the _wxMaxima_ [help site](https://wxMaxima-developers.github.io/wxmaxima/help.html), as well as via the help menu.

![wxMaxima window](./wxMaximaWindow.png){ id=img_wxMaximaWindow }

The calculations that are entered in _wxMaxima_ are performed by the _Maxima_ command-line tool in the background.

## Workbook basics

Much of _wxMaxima_ is self-explaining, but some details require attention. [This site](https://wxMaxima-developers.github.io/wxmaxima/help.html) contains a number of workbooks that address various aspects of _wxMaxima_. Working through some of these (particularly the "10 minute _(wx)Maxima_ tutorial") will increase one’s familiarity with both the content of _Maxima_ and the use of _wxMaxima_ to interact with _Maxima_. This manual concentrates on describing aspects of _wxMaxima_ that are not likely to be self-evident and that might not be covered in the online material.

### The workbook approach

One of the very few things that are not standard in _wxMaxima_ is that it organizes the data for _Maxima_ into cells that are evaluated (which means: sent to _Maxima_) only when the user requests this. When a cell is evaluated, all commands in that cell, and only that cell, are evaluated as a batch. (The preceding statement is not quite accurate: One can select a set of adjacent cells and evaluate them together. Also, one can instruct _Maxima_ to evaluate all cells in a workbook in one pass.) _WxMaxima_’s approach to submitting commands for execution might feel unfamiliar at the first sight. It does, however, drastically ease work with big documents (where the user does not want every change to automatically trigger a full re-evaluation of the whole document). Also, this approach is very handy for debugging.

If text is typed into _wxMaxima_ it automatically creates a new worksheet cell. The type of this cell can be selected in the toolbar. If a code cell is created the cell can be sent to _Maxima_, which causes the result of the calculation to be displayed below the code. A pair of such commands is shown below.

![Input/output cell](./InputCell.png){ id=img_InputCell }

On evaluation of an input cell’s contents the input cell _Maxima_ assigns a label to the input (by default shown in red and recognizable by the `%i`) by which it can be referenced later in the _wxMaxima_ session. The output that _Maxima_ generates also gets a label that begins with `%o` and by default is hidden, except if the user assigns the output a name. In this case by default the user-defined label is displayed. The `%o`-style label _Maxima_ auto-generates will also be accessible, though.

Besides the input cells _wxMaxima_ allows for text cells for documentation, image cells, title cells, chapter cells and section cells. Every cell has its own undo buffer so debugging by changing the values of several cells and then gradually reverting the unneeded changes is rather easy. Furthermore the worksheet itself has a global undo buffer that can undo cell edits, adds and deletes.

The figure below shows different cell types (title cells, section cells, subsection cells, text cells, input/output cells and image cells).

![Example of different wxMaxima cells](./cell-example.png){ id=img_cell-example }

### Cells

The worksheet is organized in cells. WxMaxima knows the following cell types:

- Math cells, containing one or more lines of _Maxima_ input.
- Output of,  or a question from, _Maxima_.
- Image cells.
- Text cells, that can for example be used for documentation.
- A title, section or a subsection. 6 levels of different headings are possible.
- Page breaks.

The default behavior of _wxMaxima_ when text is entered is to automatically create a math cell. Cells of other types can be created using the Cell menu,  using the hot keys shown in the menu or using the drop-down list in the toolbar. Once the non-math cell is created, whatever is typed into the file is interpreted as text.

A (C-style) [comment text](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#Comments) can be part of a math cell as follows: `/* This comment will be ignored by Maxima */`

"`/*`" marks the start of the comment, "`*/`" the end.

### Horizontal and vertical cursors

If the user tries to select a complete sentence, a word processor will try to extend the selection to automatically begin and end with a word boundary. Likewise, if more than one cell is selected, _wxMaxima_ will extend the selection to whole cells.

What isn’t standard is that _wxMaxima_ provides drag-and-drop flexibility by defining two types of cursors. _WxMaxima_ will switch between them automatically when needed:

- The cursor is drawn horizontally if it is moved in the space between two cells or by clicking there.
- A vertical cursor that works inside a cell. This cursor is activated by moving the cursor inside a cell using the mouse pointer or the cursor keys and works much like the cursor in a text editor.

When you start wxMaxima, you will only see the blinking horizontal cursor. If you start typing, a math cell will be automatically created and the cursor will change to a regular vertical one (you will see a right arrow as "prompt", after the Math cell is evaluated (<kbd>CTRL</kbd>+<kbd>ENTER</kbd>), you will see the labels, e.g. `(%i1)`, `(%o1)`).

![(blinking) horizontal cursor after wxMaxima start](./horizontal-cursor-only.png){ id=img_horizontal_cursor_only }

You might want to create a different cell type (using the "Cell" menu), maybe a title cell or text cell, which describes, what will be done, when you start creating your worksheet.

The cell the cursor is in can be turned into another type with the keyboard: <kbd>CTRL</kbd>+<kbd>SHIFT</kbd>+<kbd>1</kbd> makes it a text cell, <kbd>2</kbd> to <kbd>7</kbd> make it a title, section, subsection, subsubsection, heading 5 or heading 6, the same numbers that insert these cells with <kbd>CTRL</kbd> alone, and <kbd>CTRL</kbd>+<kbd>SHIFT</kbd>+<kbd>ESC</kbd> makes it a code cell.

If you navigate between the different cells, you will also see the (blinking) horizontal cursor, where you can insert a cell into your worksheet (either a math cell, by just start typing your formula - or a different cell type using the menu).

![(blinking) horizontal cursor between cells](./horizontal-cursor-between-cells.png){ id=img_horizontal_cursor_between_cells }

### Sending cells to Maxima

The command in a code cell is executed once by pressing <kbd>CTRL</kbd>+<kbd>ENTER</kbd>, <kbd>SHIFT</kbd>+<kbd>ENTER</kbd> or the <kbd>ENTER</kbd> key on the keypad. The _wxMaxima_ default is to enter commands when either <kbd>CTRL</kbd>+<kbd>ENTER</kbd> or <kbd>SHIFT</kbd>+<kbd>ENTER</kbd> is entered, but _wxMaxima_ can be configured to execute commands in response to <kbd>ENTER</kbd>.

![Typing a command into a new cell and sending it to Maxima with SHIFT+ENTER](./EvaluateCell.png){ id=img_EvaluateCell }

### Command autocompletion

_WxMaxima_ contains an autocompletion feature that is triggered via the menu (Cell/Complete Word) or alternatively by pressing the key combination <kbd>CTRL</kbd>+<kbd>SPACE</kbd>. The autocompletion is context-sensitive. For example, if activated within a unit specification for ezUnits it will offer a list of applicable units.

![ezUnits](./ezUnits.png){ id=img_ezUnits }

Besides completing a file name, a unit name, or the current command or variable name, the autocompletion is able to show a template for most of the commands indicating the type (and meaning) of the parameters this program expects. To activate this feature press <kbd>SHIFT</kbd>+<kbd>CTRL</kbd>+<kbd>SPACE</kbd> or select the respective menu item (Cell/Show Template).

#### Greek characters

Computers traditionally stored characters in 8-bit values. This allows for a maximum of 256 different characters. All letters, numbers, and control symbols (end of transmission, end of string, lines and edges for drawing rectangles for menus _etc_.) of nearly any given language can fit within that limit.

For most countries, the codepage of 256 characters that has been chosen does not include things like Greek letters, though, that are frequently used in mathematics. To overcome this type of limitation [Unicode](https://home.unicode.org/) has been invented: An encoding that makes English text work like normal, but to use much more than 256 characters.

_Maxima_ allows Unicode if it was compiled using a Lisp compiler that either supports Unicode or that doesn’t care about the font encoding. As at least one of this pair of conditions is likely to be true. _WxMaxima_ provides a method of entering Greek characters using the keyboard:

- A Greek letter can be entered by pressing the <kbd>ESC</kbd> key and then starting to type the Greek character’s name.
- Alternatively it can be entered by pressing <kbd>ESC</kbd>, one letter (or two for the Greek letter omicron) and <kbd>ESC</kbd> again. In this case the following letters are supported:

| key | Greek letter | key | Greek letter | key | Greek letter |
| :-: | :----------: | :-: | :----------: | :-: | :----------: |
|  a  |    alpha     |  i  |     iota     |  r  |     rho      |
|  b  |     beta     |  k  |    kappa     |  s  |    sigma     |
|  g  |    gamma     |  l  |    lambda    |  t  |     tau      |
|  d  |    delta     |  m  |      mu      |  u  |   upsilon    |
|  e  |   epsilon    |  n  |      nu      |  f  |     phi      |
|  z  |     zeta     |  x  |      xi      |  c  |     chi      |
|  h  |     eta      | om  |   omicron    |  y  |     psi      |
|  q  |    theta     |  p  |      pi      |  o  |    omega     |
|  A  |    Alpha     |  I  |     Iota     |  R  |     Rho      |
|  B  |     Beta     |  K  |    Kappa     |  S  |    Sigma     |
|  G  |    Gamma     |  L  |    Lambda    |  T  |     Tau      |
|  D  |    Delta     |  M  |      Mu      |  U  |   Upsilon    |
|  E  |   Epsilon    |  N  |      Nu      |  P  |     Phi      |
|  Z  |     Zeta     |  X  |      Xi      |  C  |     Chi      |
|  H  |     Eta      | Om  |   Omicron    |  Y  |     Psi      |
|  T  |    Theta     |  P  |      Pi      |  O  |    Omega     |

You can also use the "Greek letters"-sidebar to enter the Greek letters.

##### Attention: Lookalike characters

Several Latin letters look like the Greek letters, e.g. the Latin letter "A"
and the Greek letter "Alpha". Although they look identical, they are two
different Unicode characters, represented by different Unicode code points (numbers).

This might be problematic, if you assign a value to the variable A and later
use the Greek letter Alpha to do something with this variable, especially on printouts.
For the Greek letter my (which is also used as prefix for micro) there are also two
different Unicode code points.

The "Greek letters"-sidebar therefore has the option, that lookalike characters
are not available (which can be changed using a right-click menu).

The same mechanism also allows to enter some miscellaneous mathematical symbols:

| keys to enter  | mathematical symbol                                   |
| -------------- | ----------------------------------------------------- |
| hbar           | Planck constant: a h with a horizontal bar above it   |
| Hbar           | a H with a horizontal bar above it                    |
| 2              | squared                                               |
| 3              | to the power of three                                 |
| /2             | 1/2                                                   |
| partial        | partial sign (the d of dx/dt)                         |
| integral       | integral sign                                         |
| sq             | square root                                           |
| ii             | imaginary                                             |
| ee             | element                                               |
| in             | in                                                    |
| impl implies   | implies                                               |
| inf            | infinity                                              |
| empty          | empty                                                 |
| TB             | big triangle right                                    |
| tb             | small triangle right                                  |
| and            | and                                                   |
| or             | or                                                    |
| xor            | xor                                                   |
| nand           | nand                                                  |
| nor            | nor                                                   |
| equiv          | equivalent to                                         |
| not            | not                                                   |
| union          | union                                                 |
| inter          | intersection                                          |
| subseteq       | subset or equal                                       |
| subset         | subset                                                |
| notsubseteq    | not subset or equal                                   |
| notsubset      | not subset                                            |
| approx         | approximately                                         |
| propto         | proportional to                                       |
| neq != /= or # | not equal to                                          |
| +/- or pm      | a plus/minus sign                                     |
| \<= or leq     | equal or less than                                    |
| >= or geq      | equal or greater than                                 |
| \<\< or ll     | much less than                                        |
| >> or gg       | much greater than                                     |
| qed            | end of proof                                          |
| nabla          | a nabla operator                                      |
| sum            | sum sign                                              |
| prod           | product sign                                          |
| exists         | there exists sign                                     |
| nexists        | there is no sign                                      |
| parallel       | a parallel sign                                       |
| perp           | a perpendicular sign                                  |
| leadsto        | a leads to sign                                       |
| ->             | a right arrow                                         |
| -->            | a long right arrow                                    |

You can also use the "Symbols"-sidebar to enter these Mathematical symbols.

If a special symbol isn’t in the list, it is possible to input arbitrary Unicode characters by pressing <kbd>ESC</kbd> \[number of the character (hexadecimal)\] <kbd>ESC</kbd>. Additionally the "symbols" sidebar has a right-click menu that allow to display a list of all available Unicode symbols one can add to this toolbar or to the worksheet.

<kbd>ESC</kbd><kbd>6</kbd><kbd>1</kbd><kbd>ESC</kbd> therefore results in an `a`. While you type the number, the list of symbols shows the character it stands for and its Unicode name.

If the number also is the beginning of a symbol's name (`be` could be the start of `beta`, or the character ¾ with the number `be`), the name wins. A leading `0` or `u+` makes it a number: <kbd>ESC</kbd>`u+be`<kbd>ESC</kbd> and <kbd>ESC</kbd>`00be`<kbd>ESC</kbd> both result in a `¾`.

A letter with an accent that Unicode has no character of its own for, like a t with a bar on top of it, is a letter followed by a "combining" accent: <kbd>t</kbd><kbd>ESC</kbd><kbd>3</kbd><kbd>0</kbd><kbd>4</kbd><kbd>ESC</kbd> results in `t̄`, which _Maxima_ treats as a variable name like any other.

Symbols one needs often can be added to the "Symbols" sidebar in the "Options" tab of the configuration dialog (Edit -> Configure), where they can also be given a keyboard shortcut. A letter with accents counts as one symbol there and gets one button. The Greek letters and the symbols the sidebars show anyway can be given a keyboard shortcut there, too, or by right-clicking their button in the sidebar. A shortcut has to contain <kbd>Ctrl</kbd> or <kbd>Alt</kbd> or be a function key, and types its symbol while the worksheet has the keyboard focus. The configuration dialog warns if a menu entry already uses the same keys.

Please note that most of these symbols (notable exceptions are the logic symbols) do not have a special meaning in _Maxima_ and therefore will be interpreted as ordinary characters. If  _Maxima_ is compiled using a Lisp that doesn’t support Unicode characters they might cause an error message.

It may be the case that e.g. Greek characters or mathematical symbols are not included in the selected font, then they can not be displayed.
To solve that problem, select other fonts (using: Edit -> Configure -> Style).

### Unicode replacement

wxMaxima will replace several Unicode characters with their respective Maxima expressions, e.g. `²` with `^2`, `³` with `^3`, `≠` with `#` or `≤` with `<=`.

Unicode characters that stand for a Maxima name are instead defined as _Maxima_ aliases of that name when wxMaxima starts _Maxima_: `π` for `%pi`, `ⅈ` for `%i`, `ⅇ` for `%e`, `∞` for `inf`, the (mathematical) Sigma sign (which is not the same Unicode character as the corresponding Greek letter) for `sum`, `∏` for `product`, `∫` for `integrate`, the square root sign for `sqrt` and `⋀`, `⋁`, `⊻`, `⊼`, `⊽`, `⇒`, `⇔` and `¬` for `and`, `or`, `xor`, `nand`, `nor`, `implies`, `equiv` and `not`. This means they work in files loaded by `batch()` or `load()`, too, and `aliases` lists the names they stand for. As _Maxima_ reads these characters as letters they need to be separated from neighbouring names by spaces in such a file: `a⋀b` is a variable name, `a ⋀ b` means `a and b`. In an input cell wxMaxima adds these spaces automatically. It also puts parenthesis around a number or a variable that directly follows the square root sign, so `√2` means `sqrt(2)`.

Unicode has several "common" fractions encoded as one Unicode code point:
`¼, ½, ¾, ⅐, ⅑, ⅒, ⅓, ⅔, ⅕, ⅖, ⅗, ⅘, ⅙, ⅚, ⅛, ⅜, ⅝, ⅞`

wxMaxima will replace them with their Maxima representations, e.g `(1/4)` before the input is sent do Maxima. There are also `⅟`, which will be replaced by `1/` and `↉` (used in baseball), which will be replaced by `(0/3)`.

It is recommended to use **Maxima code** (not these Unicode code points) in input cells (Rationale: (a) it might be possible, that the used font for math input does not contain them; (b) if you save the document as `wxm`-file, it is usually readable by (command line) Maxima, but these changes will of course not work in command line Maxima); but they may occur, if you cut&paste a formula from another document.

### Side Panes

Shortcuts to the most important _Maxima_ commands, things like a table of contents, windows with debug messages or a history of the last issued commands can be accessed using the side panes. They can be enabled using the "View" menu. They all can be moved to other locations inside or outside the _wxMaxima_ window. Other useful panes is the one that allows to input Greek letters using the mouse.

![Example of different side panes](./SidePanes.png){ id=img_SidePanes }

In the "table of contents" side pane, one can increase or decrease a heading by just clicking on the heading with the right mouse button
and select the next higher or lower heading type.

![Increase or decrease headings in the TOC side pane](./Sidepane-TOC-convert-headings.png){ id=Sidepane-TOC-convert-headings }

### MathML output

Several word processors and similar programs either recognize [MathML](https://www.w3.org/Math/) input and automatically insert it as an editable 2D equation - or (like LibreOffice) have an equation editor that offers an “import MathML from clipboard” feature. Others support RTF maths. _WxMaxima_, therefore, offers several entries in the right-click menu.

### Pasting LaTeX or MathML formulas

**Edit → Paste LaTeX/MathML as Maxima Code** (also in the right-click menu) converts a formula from the clipboard into a _Maxima_ command, for example one copied from a paper, a web page or an equation editor. LaTeX may come with or without `$…$`, `\(…\)` or `\[…\]` around it, so `\int_0^1 \frac{\sin x}{x}\,dx` becomes `integrate(sin(x)/x,x,0,1)`. The command goes where the cursor is, or into a new code cell. MathML pasted into a code cell with the ordinary **Paste** is converted the same way, since nobody wants the XML in a code cell. If MathML copied with **Copy as MathML** is pasted back, the result is the original command: _wxMaxima_ adds it to the MathML as an annotation.

LaTeX and MathML describe what a formula looks like, not what it means, so the conversion has to interpret it. Fractions, roots, powers, subscripts (`x_1` becomes the name `x_1`, `a_{n+1}` the array element `a[n+1]`), functions with or without parentheses (`\sin 2x`), `\frac{d}{dx}`, `f'(x)`, integrals ending in `dx`, sums and products with limits, `\lim_{x\to 0}`, `|x|` and matrices are understood. An `e` is Euler’s number, but an `i` is only the imaginary unit when set upright (`\mathrm{i}`), as it more often is an index. A product of a name and parentheses, like `x(y+1)`, is taken as a product unless the name is `f`, `g`, `h`, `\phi`, `\psi`, `\zeta`, `\Gamma` or longer than one letter. Anything without a single meaning, like `\pm`, `\dots` or text, isn’t guessed at: _wxMaxima_ says what it couldn’t convert instead. Check the command before evaluating it.

### Using Maxima from TeXstudio

For writing in LaTeX, Michel Gosse has written [macros for the TeXstudio editor](https://maxima-french-doc.fr/wp-content/uploads/2026/12/doc-macros-maxima-v2-en.pdf) that let _Maxima_ do the calculations without leaving the `.tex` file: select a _Maxima_ command and it is replaced by, or followed by, its result as LaTeX; select a plot command and it becomes a PNG image with the matching `\includegraphics`; select a LaTeX formula and it is calculated. Formulas are read by a port of the converter described in the previous section. The macros need TeXstudio and an installed _Maxima_, but not _wxMaxima_.

### Markdown support

_WxMaxima_ offers a set of standard [Markdown](https://en.wikipedia.org/wiki/Markdown) conventions that don’t collide with mathematical notation. One of these elements is bullet lists.

```text
Ordinary text
 * One item, indentation level 1
 * Another item at indentation level 1
   * An item at a second indentation level
   * A second item at the second indentation level
 * A third item at the first indentation level
Ordinary text
```

_WxMaxima_ will recognize text starting with `>` chars as block quotes:

```text
Ordinary text
> quote quote quote quote
> quote quote quote quote
> quote quote quote quote
Ordinary text
```

_WxMaxima_’s TeX and HTML output will also recognize `=>` and replace it by the corresponding Unicode sign:

```text
cogito => sum.
```

Other symbols the HTML and TeX export will recognize are `<=` and `>=` for comparisons, a double-pointed double arrow (`<=>`), single-headed arrows (`<->`, `->` and `<-`) and `+/-` as the respective sign. For TeX output also `<<` and `>>` are recognized.

### Links in text cells

A web address in a text cell that starts with `http://`, `https://` or `mailto:` is shown as a link. Since clicking into a text cell places the cursor there, a link is followed by <kbd>CTRL</kbd>+clicking it (<kbd>CMD</kbd>+clicking on macOS), or by right-clicking it and choosing "Open Link"; hovering over it shows where it leads. The HTML export turns it into a link, the TeX export into a `\url{}`. Links are always recognized from the text itself, so nothing about them is stored in the file.

Links in a code cell's comments (`/* ... */`) work the same way. Elsewhere in code, for example inside a string, an address is Maxima syntax and is not a link.

The same goes for web addresses in _Maxima_'s output, for example in a string printed by `print("See https://wxmaxima-developers.github.io/wxmaxima/")`: <kbd>CTRL</kbd>+clicking the address or choosing "Open Link" from its context menu opens it, while a plain click still selects the output.

### Bold, italic, underlined and struck-through text

Text in a text cell, a title or a section heading can be made bold, italic, underlined or struck through. Select the text and press the respective button in the toolbar; pressing the button again removes that formatting from the selection. With nothing selected the button switches the formatting on or off for what is typed next. The buttons are hidden by right-clicking the toolbar and unchecking "Text formatting buttons". Code cells cannot be formatted: their colors already show the syntax of the code.

Superscript and subscript buttons work the same way: they make the text smaller and raise it above or lower it below the line, as in E = mc² or H₂O. A character cannot be both, so switching one of them on switches the other off. A line that contains a superscript, a subscript or a character that is taller than the font's usual ones, for example an emoji, gets as much additional room as it needs.

The "Text color" button colors text the same way. Its arrow opens a menu of colors, "Other color..." for any color, and "Automatic", which gives the text the color of the cell's style back; the button itself then applies the color chosen last. Text in "Automatic" follows the switch between light and dark mode, while a chosen color stays as it is, so a dark color can be hard to read on a dark background. Older versions of wxMaxima show colored text in its normal color.

The formatting is saved in `.wxmx` files. Older versions of _wxMaxima_ open such a file without the formatting but keep all of the text. `.wxm` files, the exports and the clipboard contain the text without its formatting.

### Attached files

**Cell → Attach File...** attaches a file of any kind -- a PDF, a spreadsheet, measured data -- to the worksheet, as a cell of its own after the cursor. The file is saved inside the `.wxmx` file, so it travels with the worksheet. Double-clicking the attachment opens it with the program your system uses for its type; right-clicking it offers "Open Attachment" and "Save Attachment As...". Files that might be programs or scripts (`.exe`, `.sh`, `.js`, macro-enabled Office files, disk images, files without an extension, ...) are not opened, only saved, as a worksheet can come from anybody. On Windows, a file opened or saved from a downloaded worksheet keeps the mark that it came from the internet, so e.g. Office still opens it in Protected View. Text typed into the line below the attachment is its caption.

Dropping a file onto the worksheet attaches it, too, at the place it was dropped. Worksheets (`.wxm`, `.wxmx`, `.mac`) dropped there are opened instead, and images (`.png`, `.jpg`, `.gif`, `.svg`, ...) become image cells. An animated GIF or animated PNG (APNG) becomes an animation. An animation plays all its frames at one speed, so an APNG frame that is meant to show longer than the others is repeated. Holding <kbd>Ctrl</kbd> (<kbd>Cmd</kbd> on macOS) while dropping attaches every file, those included; holding <kbd>Shift</kbd> inserts the file's name as text, which is also what dropping a `.txt` file does.

Dragging files with the right mouse button instead shows a menu when they are dropped, which asks whether to attach them, insert their names, or -- if they all are worksheets or all images -- open them or insert them as images. Whether this works depends on the program the files are dragged from and on the system: Windows' Explorer drags with the right button, but on macOS and under Wayland the keys above are the way to choose.

The sidebar _View → Sidebars → Attachments and Plots_ lists every file attached to the worksheet, with its size, and below that thumbnails of all its plots and images, folded-away ones included. Clicking an entry selects it in the worksheet and scrolls there, unfolding its section if it was folded. Double-clicking an attached file opens it; double-clicking a thumbnail shows the plot enlarged. Right-clicking an entry offers "Open Attachment" and "Save Attachment As..." for a file, "Copy", "Save Image...", "Show Enlarged" (and "Copy Animation" for an animation) for a plot, and for both "Copy File Name" if the file name is known, "Copy File Path" if the full path of an image's file is known and the worksheet is set to save it, and "Copy position (UUID)". A section without entries is hidden. The sidebar only does any work while it is open.

Older versions of _wxMaxima_ (26.12 and before) open such a worksheet and show a text cell instead of the attachment, which names the file and says that it cannot be opened there. If such a version saves the worksheet, the file is lost and only that text remains; to warn about this, they say the worksheet "was saved using a newer version of wxMaxima" when opening it. `.wxm` and `.mac` files cannot contain the file at all: they get the same text, as a comment. The HTML export contains the file as a link that downloads it; the other exports only name it.

### Hotkeys

Most hotkeys can be found in the text of the respective menus. Since they are actually taken from the menu text and thus can be customized by the translations of _wxMaxima_ to match the needs of users of the local keyboard, we do not document them here. A few hotkeys or hotkey aliases, though, are not documented in the menus:

- <kbd>CTRL</kbd>+<kbd>SHIFT</kbd>+<kbd>DELETE</kbd> deletes a complete cell.
- <kbd>CTRL</kbd>+<kbd>TAB</kbd> or <kbd>CTRL</kbd>+<kbd>SHIFT</kbd>+<kbd>TAB</kbd> triggers the auto-completion mechanism.
- <kbd>SHIFT</kbd>+<kbd>SPACE</kbd> inserts a non-breaking space.

Any menu entry can be given a keyboard shortcut of your own, or have its shortcut taken away, in the "Keyboard shortcuts" tab of the configuration dialog (Edit -> Configure): double-click the entry and press the keys. A shortcut has to contain <kbd>Ctrl</kbd> or <kbd>Alt</kbd> or be a function key. Your shortcut wins over one another menu entry had by default, which then loses it, and the menus show it.

### Exploring output with the keyboard

A cell's output can be selected, and explored part by part, without a mouse:

- <kbd>DOWN</kbd> at the end of a cell's input selects the first result of its output. Further presses of <kbd>DOWN</kbd> and <kbd>UP</kbd> step through the results; past the last one the cursor leaves the cell. If you prefer <kbd>DOWN</kbd> to skip over the output, switch on "Up/Down keys skip over output" in the Worksheet tab of the configuration dialog.
- <kbd>ENTER</kbd> goes into the selected expression and selects its first part: the expression without its label, the numerator of a fraction, the name of a function, the first entry of a matrix, ... If the selection has no parts, <kbd>ENTER</kbd> opens a new input cell holding it, as it always did.
- <kbd>ESCAPE</kbd> selects what the selection is a part of. From a whole result it goes back into the cell's input.
- <kbd>LEFT</kbd> and <kbd>RIGHT</kbd> select the previous or next part at the same level. In a matrix all four arrow keys move from entry to entry.
- <kbd>SHIFT</kbd>+<kbd>LEFT</kbd> and <kbd>SHIFT</kbd>+<kbd>RIGHT</kbd> grow or shrink the selection over the neighbouring parts; in a matrix, <kbd>SHIFT</kbd> and any arrow key grow the selected entry into a block of entries.
- The context-menu key or <kbd>SHIFT</kbd>+<kbd>F10</kbd> opens the right-click menu for the selection, so it can be copied in any format.

### Raw TeX in the TeX export

If a text cell begins with `TeX:` the TeX export contains the literal text that follows the `TeX:` marker. Using this feature allows the entry of TeX markup within the _wxMaxima_ workbook.

### Copying for FriCAS

[FriCAS](https://fricas.github.io) is another free computer algebra system, which may solve an integral or a limit _Maxima_ can't, or the other way round. **Edit → Copy for FriCAS** (also in the right-click menu) copies the selection as FriCAS code, ready to be pasted into a FriCAS session: part of an output becomes one FriCAS expression per line, whole cells their input, their output and their text, as FriCAS comments. Much of the two languages is alike (`%pi`, `%e`, `%i`, `^`, `sqrt()`, lists, ...); what differs in simple ways is translated: `x:1` becomes `x := 1`, `f(x):=x^2` becomes `f(x) == x^2`, `inf` becomes `%plusInfinity`, `diff()` becomes `D()`, `integrate(f,x,0,1)` becomes `integrate(f, x = 0..1)`, `matrix([1,2],[3,4])` becomes `matrix([[1,2], [3,4]])`, and a statement ending in `$` ends in a `;`. This is not a translator for whole _Maxima_ programs: a function FriCAS doesn't know is copied under its _Maxima_ name, so that FriCAS complains about it instead of calculating something else, and loops, `block()` and the like are copied as they are.

### Typst export

[Typst](https://typst.app) is a typesetting system whose formula syntax is similar to LaTeX's, but shorter. **File → Export** can write a worksheet as a Typst (`.typ`) file, and **Edit → Copy as Typst** (also in the right-click menu) copies the selection: part of an output becomes a formula between `$ … $`, whole cells become what the export makes of them. The exported document defines two small functions, `wxinput` and `wxoutput`, that put the prompts and labels beside the input and the output; changing them changes the look of every cell. Plots and images are written into a folder named after the document, with `_img` appended; an animation shows its first frame.

Typst reads a name of several letters as one variable, so names like `abc` are exported as strings (`"abc"`), which Typst sets upright, and functions it doesn't know as `op("asinh")`.

## File Formats

The material that is developed in a _wxMaxima_ session can be stored for later use in any of three ways:

### .mac

`.mac` files are ordinary text files that contain _Maxima_ commands. They can be read using _Maxima_’s `batch()` or `load()` command or _wxMaxima_’s File/Batch File menu entry.

One example is shown below. `Quadratic.mac` defines a function and afterward generates a plot with `wxdraw2d()`.
Afterward the contents of the file `Quadratic.mac` are printed and newly defined function `f()` is evaluated.

![Loading a file with `batch()`](./BatchImage.png){ id=img_BatchImage }

Attention: Although the file `Quadratic.mac` has a usual _Maxima_ extension (`.mac`), it can only be read by _wxMaxima_, since the command `wxdraw2d()` is a wxMaxima-extension to _Maxima_. (Command line) Maxima will ignore the unknown command `wxdraw2d()` and print it as output again.

You can be use `.mac` files for writing your own library of macros. But since they don’t contain enough structural information they cannot be read back as a _wxMaxima_ session.

### .wxm

`.wxm` files contain the worksheet except for _Maxima_’s output. On Maxima versions >5.38 they can be read using _Maxima_’s `load()` function just as .mac files. Well - mostly. Questions (like `asksign(x)`) are problematic, as the answer is written in the `.wxm` file (so that it can be suggested after loading), but that can Maxima not evaluate.
You can prevent Maxima from asking questions by using `assume()` to declare some properties, Maxima wants to know.

With this plain-text format, it sometimes is unavoidable that worksheets that use new features are not downwards-compatible with older versions of _wxMaxima_.

#### File format of wxm files

This is just a plain text file (you can open it with a text editor), containing the cell contents as some special Maxima comments.

It starts with the following comment:

```maxima
/* [wxMaxima batch file version 1] [ DO NOT EDIT BY HAND! ]*/
/* [ Created with wxMaxima version 24.02.2_DevelopmentSnapshot ] */
```

And then the cells follow, encoded as Maxima comments, e.g. a section cell:

```maxima
/* [wxMaxima: section start ]
Title of the section
   [wxMaxima: section end   ] */
```

or (in a Math cell the input is of course *not* commented out (the output is not saved in a `wxm` file)):

```maxima
/* [wxMaxima: input   start ] */
f(x):=x^2+1$
f(2);
/* [wxMaxima: input   end   ] */
```

Images are [Base64 encoded](https://en.wikipedia.org/wiki/Base64) with the image type as first line):

```maxima
/* [wxMaxima: image   start ]
jpg
[very chaotic looking character sequence]
   [wxMaxima: image   end   ] */
```

A page break is just one line containing:

```maxima
/* [wxMaxima: page break    ] */
```

And folded cells marked by:

```maxima
/* [wxMaxima: fold    start ] */
...
/* [wxMaxima: fold    end   ] */
```

### .wxmx

This XML-based file format saves the complete worksheet including things like the zoom factor and the watchlist. It is the preferred file format.

#### File format of wxmx files

A `wxmx`-file seems to be a binary format, but one can handle it with tools, which are included in your OS. It is a zip file, one can decompress it with `unzip` (maybe rename it before, so that is recognized by the unzip program of your OS).
We do not use the compression function, just the possibility to merge several files into one file - images are already compressed and the rest is simple text (probably much smaller, than huge images, which are included).

It does contain the following files:

- `mimetype`: this file does contain the mimetype of wxMaxima files: `text/x-wxmathml`
- `format.txt`: a short description about wxMaxima and the wxmx file format
- Images (e.g. png, jpeg): inline plots which were produced in the wxMaxima session and included images.
- `attachments/`: files attached to the worksheet (see "Attached files"), each in a folder of its own, under its original name.
- `content.xml`: a XML document, which contains the various cells of your document in XML format.

So, if something goes wrong, you can unzip a wxMaxima document (maybe rename it before to a `zip`-file), maybe make changes in the `content.xml` file with a text editor, or replace an broken image, zip the files again, probably rename the `zip` to a `wxmx`-file - and you get another modified `wxmx`-file.

## Worksheets in version control

A `.wxmx` file is a zip archive, so version control systems like git only see that it has changed, not what. _wxMaxima_ can show what changed in two ways:

- **As text.** `wxmaxima --print-wxm sheet.wxmx` prints the worksheet as the text of a `.wxm` file: the contents of all cells, without _Maxima_'s output, the text formatting and attached files. `wxmaxima --textdiff old.wxmx new.wxmx` prints the differences between two worksheets as a unified diff. Neither opens a window or starts _Maxima_, so both also work over ssh or in a script.
- **Side by side.** `wxmxdiff old.wxmx new.wxmx`, or `wxmaxima --diff old.wxmx new.wxmx`, opens the diff viewer.

Those who prefer to keep the text in the repository instead can convert in both directions: `wxmaxima --export=sheet.wxm sheet.wxmx` writes the `.wxm` file, and `wxmaxima --export=sheet.wxmx sheet.wxm` turns a `.wxm` file back into a `.wxmx` file, again without a window or _Maxima_. That `.wxmx` file has no output until it is evaluated.

On Windows, use `wxmaxima-cli`, which is installed next to `wxmaxima.exe`, for `--print-wxm` and `--textdiff`: a version control system doesn't reliably receive what the graphical `wxmaxima.exe` prints. Give its full path if _wxMaxima_'s folder isn't in your `PATH`.

### git

For security reasons, git never runs a program just because a repository names one, so every user tells git once how to turn a `.wxmx` file into text:

```
git config --global diff.wxmx.textconv "wxmaxima --print-wxm"
```

The repository then says which files that applies to, in its `.gitattributes` file, which is committed along with the worksheets:

```
*.wxmx -text -merge diff=wxmx
```

From then on `git diff`, `git show` and `git log -p` show the cells of a changed worksheet as text. A user who hasn't run the `git config` line still sees "Binary files differ", as before. Such a diff is for reading only: it can't be applied to a `.wxmx` file with `git apply`, and git can't merge two changed `.wxmx` files, which is what `-merge` tells it.

To compare worksheets side by side instead:

```
git config --global difftool.wxmxdiff.cmd 'wxmxdiff "$LOCAL" "$REMOTE"'
git difftool -t wxmxdiff -- '*.wxmx'
```

### Mercurial

Mercurial's `extdiff` extension, which comes with it, can run both. Add to your `~/.hgrc`:

```
[extensions]
extdiff =

[extdiff]
cmd.wxmxdiff = wxmxdiff
cmd.wxmtextdiff = wxmaxima
opts.wxmtextdiff = --textdiff
```

Then `hg wxmtextdiff --per-file` prints what changed in the worksheets as text, and `hg wxmxdiff --per-file` shows them side by side. `--per-file` is needed when more than one file has changed: without it, `extdiff` hands the program two folders instead of two files.

### TortoiseSVN and TortoiseGit

On Windows, Help > Use as TortoiseSVN/Git diff tool makes _wxMaxima_ the program TortoiseSVN and TortoiseGit use for comparing `.wxmx` files.

## Configuration options

For some common configuration variables _wxMaxima_ offers two ways of configuring:

- The configuration dialog box below lets you change their default values for the current and subsequent sessions.
- Also, the values for most configuration variables can be changed for the current session only by overwriting their values from the worksheet, as shown below.

![wxMaxima configuration 1](./wxMaxima_configuration_001.png){ id=img_wxMaxima_configuration_001 }

### Show labels

The **Show labels** option in **Edit → Configure → Worksheet** controls the labels shown beside input and output lines. Maxima's automatic labels look like `(%i1)` and `(%o1)`. If a command starts with a descriptive name followed by `:`, for example `expr: a*x^2+b*x+c;`, wxMaxima can show that name as a user-defined label instead.

The available choices are:

- **Automatic labels (%i1, %o1,...):** always show Maxima's automatic labels.
- **User-defined labels if available:** show a descriptive name when the input provides one and an automatic label otherwise.
- **Only user-defined labels:** show labels derived from input variable names, not automatic labels.
- **Never:** hide input and output labels.

To restore the standard Maxima worksheet prompts after using user-defined labels, select **Automatic labels (%i1, %o1,...)**.

### Default animation framerate

The animation framerate that is used for new animations is kept in the variable `wxanimate_framerate`. The initial value this variable will contain in a new worksheet can be changed using the configuration dialogue.

### Default plot size for new _maxima_ sessions

After the next start, plots embedded into the worksheet will be created with this size if the value of `wxplot_size` isn’t changed by _maxima_.

In order to set the plot size of a single graph only use the following notation can be used that sets a variable’s value for one command only:

```maxima
wxdraw2d(
   explicit(
       x^2,
       x,-5,5
   )
), wxplot_size=[480,480]$
```

### Match parenthesis in text controls

This option enables two things:

- If an opening parenthesis, bracket, or double quote is entered _wxMaxima_ will insert a closing one after it.
- In a code cell a comment opened by `/*` is closed by an inserted `*/`. Typing `*/` in front of it moves the cursor past it instead.
- If text is selected if any of these keys is pressed the selected text will be put between the matched signs.

### Don’t save the worksheet automatically

If this option is set, the file where the worksheet is will be overwritten only the request of the user. In case of a crash/power loss/... a recent backup copy is still made available in the temp directory, though.

If this option isn’t set _wxMaxima_ behaves more like a modern cellphone app:

- Files are saved automatically on exit
- And the file will automatically be saved every 3 minutes.

### Arranging the toolbar

The toolbar is made of sections, like the "Open" and "Save" buttons, the evaluation buttons or the drop-down list that sets the type of a cell. The "Toolbar" tab of the configuration dialog lists them in the order the toolbar shows them in: drag a section to another place, or select it and press "Up" or "Down", to move it, and uncheck it to hide it. The flexible space pushes every section after it to the right edge of the window. "Default order" restores the original arrangement. Sections can also be shown or hidden by right-clicking the toolbar.

### Page settings and the page view

The "Page settings" tab of the configuration dialog sets the paper the worksheet is printed and exported to PDF on: its size and orientation, the margins (in millimetres) and the print scale, which makes everything on paper bigger or smaller. Its "Default" tab is what every document is printed with; its "This document" tab, which **Edit → Page Settings...** opens on its own, can give the current document settings of its own instead. These are saved in the document's `.wxmx` file, so the document is printed on the same paper wherever it is opened (a `.wxm` file doesn't keep them).

**View → Page View** shows the worksheet the way it will be printed: it becomes as wide as the printable part of the page, so lines break where they will on paper, a matrix too large for the page is shrunk or split as it will be when printed, images get the size they will have on paper, and a dashed line marks where each page ends. The page view can be switched on and off at any time; it stays on for the next window opened.

### Where is the configuration saved?

If you are using Unix/Linux, the configuration information will be saved in a file `.wxMaxima` in your home directory (if you are using wxWidgets \< 3.1.1), or `.config/wxMaxima.conf` ((XDG-Standard) if wxWidgets >= 3.1.1 is used). You can retrieve the wxWidgets version from the command `wxbuild_info();` or by using the menu option Help->About. [wxWidgets](https://www.wxwidgets.org/) is the cross-platform GUI library, which is the base for _wxMaxima_ (therefore the `wx` in the name).
(Since the filename starts with a dot, `.wxMaxima` or `.config` will be hidden).

If you are using Windows, the configuration will be stored in the registry. You will find the entries for _wxMaxima_ at the following position in the registry: `HKEY_CURRENT_USER\Software\wxMaxima`

______________________________________________________________________

# Extensions to _Maxima_

_WxMaxima_ is primarily a graphical user interface for _Maxima_. As such, its main purpose is to pass along commands to _Maxima_ and to report the results of executing those commands. In some cases, however, _wxMaxima_ adds functionality to _Maxima_. _WxMaxima_’s ability to generate reports by exporting a workbook’s contents to HTML and LaTeX files has been mentioned. This section considers some ways that _wxMaxima_ enhances the inclusion of graphics in a session.

## Subscripted variables

<div id="wxsubscripts"></div>

`wxsubscripts` specifies, if (and how) _wxMaxima_ will autosubscript variable names:

If it is `false`, the functionality is off, wxMaxima will not autosubscript part of variable names after an underscore.

If it is set to `'all`, everything after an underscore will be subscripted.

If it is set to `true` variable names of the format `x_y` are displayed using a subscript if

- Either `x` or `y` is a single letter or
- `y` is an integer (can include more than one character).

![How variables are autosubscripted using wxsubscripts](./wxsubscripts.png){ id=img_wxsubscripts }

<div id="wxdeclare_subscripted"></div>

A variable the rules above don’t cover can still be declared as "to be subscripted" using the command `wxdeclare_subscripted(variable_name);` or `wxdeclare_subscripted([variable_name1,variable_name2,...]);` Declaring a variable as subscripted can be reverted using the following command: `wxdeclare_subscripted(variable_name,false);`, which also keeps a variable the rules above do cover from being subscripted.

<div id="wxdeclare_subscript"></div>

`wxdeclare_subscript(text_snippet);` or `wxdeclare_subscript([text_snippet1,text_snippet2,...]);` instead declares a text snippet: every variable whose name ends in an underscore followed by that snippet is subscripted, however long the two parts are.

You can use the menu "View->Autosubscript" to set these values.

## User feedback in the status bar

<div id="wxstatusbar"></div>

Long-running commands can provide user feedback in the status bar. This user feedback is replaced by any new feedback that is placed there (allowing to use it as a progress indicator) and is deleted as soon as the current command sent to _Maxima_ is finished. It is safe to use `wxstatusbar()` even in libraries that might be used with plain _Maxima_ (as opposed to _wxMaxima_): If _wxMaxima_ isn’t present the `wxstatusbar()` command will just be left unevaluated.

```maxima
for i:1 thru 10 do (
    /* Tell the user how far we got */
    wxstatusbar(concat("Pass ",i)),
    /* (sleep n) is a Lisp function, which can be used */
    /* with the character "?" before. It delays the */
    /* program execution (here: for 3 seconds) */
    ?sleep(3)
)$
```

## Exporting the worksheet from within Maxima

<div id="wxworksheettohtml"></div>

The command `wxworksheettohtml()` exports the current worksheet to an HTML file from within a running _Maxima_ session, which is convenient for scripted or batch export. Like `wxstatusbar()` it is safe to use in code that might also run in plain (console) _Maxima_: if _wxMaxima_ isn’t present the command is simply left unevaluated.

```maxima
wxworksheettohtml("report.html")$
wxworksheettohtml("report.html", flavor="svg", wxmx=true)$
```

A relative file name is interpreted relative to _Maxima_’s working directory. The optional keyword options are:

| option   | values                                          | meaning                                             |
| -------- | ----------------------------------------------- | --------------------------------------------------- |
| `flavor` | `mathml` (default), `mathjax`, `svg`, `bitmap`  | how the equations are rendered in the exported page |
| `wxmx`   | `false` (default), `true`                       | embed a downloadable `.wxmx` copy of the session    |

The images and the `.wxmx` copy are written into a folder named after the HTML file, with `_htmlimg` appended. If "Embed images into the .html file" is checked in the Export tab of the configuration dialog, they are embedded into the HTML file instead, so it can be mailed as a single file. Animations are written as animated PNGs, which every current web browser plays.

The `flavor` values match the equation formats offered by the graphical **File → Export** dialog: `mathml` produces a self-contained page that needs no internet connection, `mathjax` adds a MathJaX fall-back for browsers that still lack MathML, and `svg`/`bitmap` render every equation to an image.

<div id="wxworksheettotex"></div>

The companion command `wxworksheettotex()` exports to a LaTeX (`.tex`) file the same way:

```maxima
wxworksheettotex("report.tex")$
wxworksheettotex("report.tex", documentclass="report", documentclassoptions="12pt,a4paper")$
```

| option                 | meaning                                                              |
| ---------------------- | -------------------------------------------------------------------- |
| `documentclass`        | overrides the LaTeX `\documentclass` (e.g. `"article"`, `"report"`)  |
| `documentclassoptions` | overrides its options (e.g. `"12pt,a4paper"`)                        |

<div id="wxworksheettopdf"></div>

`wxworksheettopdf()` exports the worksheet to a PDF file, as **File → Export** does when a `.pdf` file is chosen:

```maxima
wxworksheettopdf("report.pdf")$
wxworksheettopdf("report.pdf", language="de", paper="letter", landscape=true)$
```

| option      | meaning                                                                                  |
| ----------- | ---------------------------------------------------------------------------------------- |
| `title`     | the document title PDF viewers show (default: the worksheet's title cell, or the file name) |
| `language`  | the document's language, e.g. `"en"` or `"de-AT"` (default: the language of _wxMaxima_'s menus) |
| `paper`     | `a4`, `a3`, `a5`, `letter` or `legal` (default: the paper of the page settings)          |
| `landscape` | `false`, `true` (default: the orientation of the page settings)                          |

The PDF looks like a printout, on the paper, with the margins and the print scale, of the document's page settings (see "Page settings and the page view"). Unlike a printout to a PDF printer, it keeps the text as text, in the worksheet's fonts, all of which are embedded in the file; characters that the worksheet's fonts lack, Greek letters and mathematical symbols for example, are taken from another installed font that has them. The PDF is also *tagged*: screen readers and other assistive technology can tell headings, text, code and formulas apart and read them in the right order. Each formula carries _Maxima_'s linear notation of it as its spoken description and its MathML, which screen readers that understand MathML present as a formula, and each plot the command that created it. Screen readers need to know the document's language to pronounce it, which is what the `language` option is for.

<div id="wxoutputtofile"></div>

`wxoutputtofile()` writes the output of the cell it runs in into a file, as **Edit → Save Selection to Image** does with a selection. It is how to make a picture of a formula or a plot from within the worksheet, for a paper or a presentation, in a format _Maxima_ itself can't produce:

```maxima
integrate(1/(1+x^3), x);
wxoutputtofile("integral.svg")$
```

```maxima
wxdraw2d(explicit(sin(x), x, 0, 2*%pi))$
wxoutputtofile("sine.pdf")$
```

The file holds everything the cell has output before the command ran, labels included: a result that ends in `$` isn't shown and so isn't written, either. The file name's extension decides the format: `.png`, `.jpg`, `.bmp` and `.xpm` are bitmaps, `.svg` and, on Windows, `.emf` are scalable vector graphics, and `.pdf` is a PDF with a page as big as the output, whose fonts are embedded. A relative file name is interpreted relative to _Maxima_'s working directory, and a file that already exists is overwritten. The output is drawn in the light colours whatever the worksheet looks like, as when copying it. The optional `scale` option makes a bitmap or SVG bigger or smaller:

```maxima
wxoutputtofile("integral.png", scale=3)$
```

Without it, bitmaps get the bitmap scale set in the Export tab of the configuration dialog.

`showlabels=false` leaves out the labels such as `(%o1)`, so that the file shows only the results, each still starting a line of its own:

```maxima
wxoutputtofile("integral.svg", showlabels=false)$
```

`width` gives the width in pixels instead of a scale, which is easier when a web page or a document has room for a picture of a particular size. The height follows from the output. A bitmap is laid out for the size and then resampled by the last few pixels, so that it is exactly that wide; an SVG declares that width (at 96 pixels per inch, as web browsers count them) and stays scalable. EMF and PDF files ignore `width` and `scale`: a PDF is as big as the output on paper.

```maxima
wxoutputtofile("integral.png", width=800)$
```

The other formats the **Copy as** entries of the right-click menu offer can be written, too, as what that entry would copy:

- `.tex`: LaTeX, each result an equation of its own between `\[` and `\]`, ready for `\input{}`;
- `.typ`: Typst;
- `.txt`: plain text, as _Maxima_ would read it back;
- `.m`: Octave or Matlab code;
- `.csv`: the values of a matrix, for a spreadsheet. The output has to contain exactly one matrix, and its labels don't go into the file;
- `.mml`: MathML;
- `.rtf`: RTF, which word processors open with the maths as equations;
- `.html` or `.htm`: a web page that contains its pictures, so it works on its own;
- `.gif`: an animated GIF of an animation, made for example with `with_slider_draw()`. The output has to contain exactly one animation.

Text files are written as UTF-8.

```maxima
matrix([1,2],[3,4]);
wxoutputtofile("matrix.csv")$
```

## Plotting

Plotting (having fundamentally to do with graphics) is a place where a graphical user interface will have to provide some extensions to the original program.

### Embedding a plot into the worksheet

<div id="wxplot2d"></div>
<div id="wxplot3d"></div>
<div id="wximplicit_plot"></div>
<div id="wxcontour_plot"></div>

_Maxima_ normally instructs the external program _Gnuplot_ to open a separate window for every diagram it creates. Since many times it is convenient to embed graphs into the worksheet instead _wxMaxima_ provides its own set of plot functions that don’t differ from the corresponding _maxima_ functions save in their name: They are all prefixed by a “wx”.

The following plotting functions have wx-counterparts:

| wxMaxima’s plot function | Maxima’s plot function                                                                          |
| ------------------------ | ----------------------------------------------------------------------------------------------- |
| `wxplot2d()`             | [plot2d](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#plot2d)               |
| `wxplot3d()`             | [plot3d](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#plot3d)               |
| `wxdraw2d()`             | [draw2d](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#draw2d)               |
| `wxdraw3d()`             | [draw2d](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#draw3d)               |
| `wxdraw()`               | [draw](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#draw)                   |
| `wximplicit_plot()`      | [implicit_plot](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#implicit_plot) |
| `wxhistogram()`          | [histogram](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#histogram)         |
| `wxscatterplot()`        | [scatterplot](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#scatterplot)     |
| `wxbarsplot()`           | [barsplot](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#barsplot)           |
| `wxpiechart()`           | [piechart](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#piechart)           |
| `wxboxplot()`            | [boxplot](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#boxplot)             |

If a `wxm`-file is read by (console) Maxima, these functions are ignored (and printed as output, as other unknown functions in Maxima).

If you got problems with one of these functions, please check, if the problem exists in the the Maxima function too (e.g. you got an error with `wxplot2d()`, check the same plot in the Maxima command `plot2d()` (which opens the plot in a separate Window)). If the problem does not disappear, it is most likely a Maxima issue and should be reported in the [Maxima bugtracker](https://sourceforge.net/p/maxima/bugs/). Or maybe a Gnuplot issue.

### Making embedded plots bigger or smaller

<div id="wxplot_size"></div>

As noted above, the configure dialog provides a way to change the default size plots created which sets the starting value of `wxplot_size`. The plotting routines of _wxMaxima_ respect this variable that specifies the size of a plot in pixels. It can always be queried or used to set the size of the following plots:

```maxima
wxplot_size:[1200,800]$
wxdraw2d(
    explicit(
        sin(x),
        x,1,10
    )
)$
```

If the size of only one plot is to be changed _Maxima_ provides a canonical way to change an attribute only for the current cell. In this usage the specification `wxplot_size = [value1, value2]` is appended to the `wxdraw2d(  )` command, and is not part of the `wxdraw2d` command.

```maxima
wxdraw2d(
    explicit(
        sin(x),
        x,1,10
    )
),wxplot_size=[1600,800]$
```

Setting the size of embedded plot with `wxplot_size` works for embedded plots using e.g. `wxplot`, `wxdraw`, `wxcontour_plot` and `wximplicit_plot` commands and for embedded animations with `with_slider_draw` and `wxanimate` commands.

<div id="wxplot_scale"></div>

`wxplot_size` tells _Gnuplot_ how many pixels to draw. If a plot is wider than the window, _wxMaxima_ shrinks it until it fits. If one specific plot is meant to be shown larger, even if that means it no longer fits on the screen, or smaller than that, the variable `wxplot_scale` (default: `1`) tells _wxMaxima_ to show it that many times as large as it would otherwise:

```maxima
wxdraw2d(
    explicit(
        sin(x),
        x,1,10
    )
),wxplot_scale=2$
```

Unlike a bigger `wxplot_size`, which makes the text and lines of a plot smaller in relation to the plot, `wxplot_scale` makes everything larger, the text included. The factor is stored in the worksheet with the plot, so it survives saving and re-opening the file. It is respected by the same commands as `wxplot_size`. If _wxMaxima_ shows plots as scalable vector graphics (see "Create scalable plots" in the configuration dialog) they stay sharp at any scale; a bitmap plot gets blurry if it is enlarged a lot.

A plot that should be wide but not high, for example a waveform, is better made with `wxplot_size`: a wider `wxplot_size` gives more room for the data, at the same height and with text of the same size. As such a plot would normally be shrunk to fit into the window, which makes its text tiny again, `wxplot_scale='native` tells _wxMaxima_ to show it at exactly the size `wxplot_size` asks for, even if that is wider than the window:

```maxima
wxdraw2d(
    explicit(
        sin(10*x)*exp(-x/3),
        x,0,10
    )
),wxplot_size=[1600,300],wxplot_scale='native$
```

### Looking at a plot at full screen size

Double-clicking a plot -- or any other image, or an animation -- opens it in a window of its own that shows nothing but the plot, as large as the window allows, without the worksheet, its sidebars or toolbars; right-clicking it offers the same as "Show Enlarged". Resizing the window resizes the plot, keeping its proportions. The buttons above the plot choose how it fills the window: _Fit window_ (_F_) shows all of it, _Fit width_ (_W_) makes it as wide as the window, to be scrolled up and down, and _Fit height_ (_H_) as tall as the window, to be scrolled sideways -- which is what a plot much wider than high, like a long time series, needs; there the mouse wheel scrolls sideways, too. The status bar says how much the plot is enlarged. Enlarging a plot cannot show more than was computed: a curve consists of the points Maxima computed it at, which `nticks` and `adapt_depth` (for surfaces `grid`, or `xu_grid` and `yv_grid` with `draw`) decide, so a curve that looks jagged when enlarged needs to be plotted again with a larger value; the status bar says so when the plot is enlarged noticeably. _F11_ or a double-click into that window switch it to full screen and back; _Escape_ leaves full screen, and pressed again closes the window. If _wxMaxima_ shows plots as scalable vector graphics (see "Create scalable plots" in the configuration dialog) the plot is drawn anew at every size, so it stays sharp even at full screen; a bitmap plot is enlarged, which gets blurry. The window shows a copy of the plot -- for an animation, of the frame that was shown when it was opened --, so it is unaffected when the plot is re-evaluated or deleted, and several such windows can be open at once.

### Better quality plots

_Gnuplot_ doesn’t seem to provide a portable way of determining whether it supports the high-quality bitmap output that the Cairo library provides. On systems where _Gnuplot_ is compiled to use this library the pngCairo option from the configuration menu (that can be overridden by the variable `wxplot_pngcairo`) enables support for antialiasing and additional line styles. If `wxplot_pngCairo` is set without _Gnuplot_ supporting this the result will be error messages instead of graphics.

### Opening embedded plots in interactive _Gnuplot_ windows

If a plot was generated using the `wxdraw`-type commands (`wxplot2d` and `wxplot3d` isn’t supported by this feature) and the file size of the underlying _Gnuplot_ project isn’t way too high _wxMaxima_ offers a right-click menu that allows to open the plot in an interactive _Gnuplot_ window.

### Opening Gnuplot’s command console in `plot` windows

On MS Windows, there are two Gnuplot programs, `gnuplot.exe` and `wgnuplot.exe`.
You can configure, which command should be used using the configuration menu. `wgnuplot.exe` offers the possibility to open a console window, where _gnuplot_ commands can be entered into, `gnuplot.exe` does not offer this possibility. Unfortunately, `wgnuplot.exe` causes _Gnuplot_ to "steal" the keyboard focus for a short time every time a plot is prepared.

### Embedding animations into the spreadsheet

3D diagrams tend to make it hard to read quantitative data. A viable alternative might be to assign the 3rd parameter to the mouse wheel. The `with_slider_draw` command is a version of `wxdraw2d` that does prepare multiple plots and allows to switch between them by moving the slider on top of the screen. _WxMaxima_ allows to export this animation as an animated gif.

Right-clicking an animation and choosing "Save Animation..." saves it either as an animated PNG (APNG) or as an animated GIF, chosen by the file type in the dialog. An animated PNG keeps every colour and partial transparency, while a GIF is limited to 256 colours; every current web browser plays both. A program that doesn't know animated PNGs shows the frame the animation currently displays.

The first two arguments for `with_slider_draw` are the name of the variable that is stepped between the plots and a list of the values of these variable. The arguments that follow are the ordinary arguments for `wxdraw2d`:

```maxima
with_slider_draw(
    f,[1,2,3,4,5,6,7,10],
    title=concat("f=",f,"Hz"),
    explicit(
        sin(2*%pi*f*x),
        x,0,1
    ),grid=true
);
```

The same functionality for 3D plots is accessible as `with_slider_draw3d`, which allows for rotating 3d plots:

```maxima
wxanimate_autoplay:true;
wxanimate_framerate:20;
with_slider_draw3d(
    α,makelist(i,i,1,360,3),
    title=sconcat("α=",α),
    surface_hide=true,
    contour=both,
    view=[60,α],
    explicit(
        sin(x)*sin(y),
        x,-π,π,
        y,-π,π
    )
)$
```

If the general shape of the plot is what matters it might suffice to move the plot just a little bit in order to make its 3D nature available to the intuition:

```maxima
wxanimate_autoplay:true;
wxanimate_framerate:20;
with_slider_draw3d(
    t,makelist(i,i,0,2*π,.05*π),
    title=sconcat("α=",α),
    surface_hide=true,
    contour=both,
    view=[60,30+5*sin(t)],
    explicit(
        sin(x)*y^2,
        x,-2*π,2*π,
        y,-2*π,2*π
    )
)$
```

`with_slider_draw` and `with_slider_draw3d` make each frame out of a single 2D or 3D scene. `with_slider_draw_bare` instead hands the arguments that follow the variable and its values to a plain `draw` command. Each frame can therefore consist of several `gr2d` and `gr3d` scenes, and `draw`'s global options like `columns` or `dimensions` can be used as well:

```maxima
with_slider_draw_bare(
    f,[1,2,3,4,5],
    columns=2,
    gr2d(
        title=concat("f=",f),
        explicit(sin(f*x),x,0,2*π)
    ),
    gr3d(
        explicit(sin(f*x)*cos(y),x,0,2*π,y,0,2*π)
    )
);
```

Like `with_slider_draw`, `with_slider_draw_bare` accepts `file_name="name"`, which saves the animation as `name.gif` in Maxima's working directory. As `draw` cannot turn a frame of several scenes into a single frame of a gif, wxMaxima assembles that gif from the frames it shows, and the animation is still shown in the worksheet. The gif file is only written when the command is evaluated in wxMaxima.

<div id="with_slider"></div>
<div id="wxanimate"></div>

For those more familiar with `plot` than with `draw`, there is a second set of functions:

- `with_slider` and
- `wxanimate`.

<div id="wxanimate_framerate"></div>

Normally the animations are played back or exported with the frame rate chosen in the configuration of _wxMaxima_. To set the speed at an individual animation is played back the variable `wxanimate_framerate` can be used:

```maxima
wxanimate(a, 10,
    sin(a*x), [x,-5,5]), wxanimate_framerate=6$
```

The animation functions use _Maxima_’s `makelist` command and therefore share the pitfall that the slider variable’s value is substituted into the expression only if the variable is directly visible in the expression. Therefore the following example will fail:

```maxima
f:sin(a*x);
with_slider_draw(
    a,makelist(i/2,i,1,10),
    title=concat("a=",float(a)),
    grid=true,
    explicit(f,x,0,10)
)$
```

If _Maxima_ is explicitly asked to substitute the slider’s value plotting works fine instead:

```maxima
f:sin(a*x);
with_slider_draw(
    b,makelist(i/2,i,1,10),
    title=concat("a=",float(b)),
    grid=true,
    explicit(
        subst(a=b,f),
        x,0,10
    )
)$
```

### Opening multiple plots in contemporaneous windows

While not being provided by _wxMaxima_ this feature of _Maxima_ (on setups that support it) sometimes comes in handily. The following example comes from a post from Mario Rodriguez to the _Maxima_ mailing list:

```maxima
load(draw);

/* Parabola in window #1 */
draw2d(terminal=[wxt,1],explicit(x^2,x,-1,1));

/* Parabola in window #2 */
draw2d(terminal=[wxt,2],explicit(x^2,x,-1,1));

/* Paraboloid in window #3 */
draw3d(terminal=[wxt,3],explicit(x^2+y^2,x,-1,1,y,-1,1));
```

Plotting multiple plots in the same window is possible, too (the same is possible in command line Maxima with the standard `draw()` command):

```maxima
wxdraw(
  gr2d(
    key="sin (x)",grid=[2,2],
    explicit(sin(x),x,0,2*%pi)),
  gr2d(
    key="cos (x)",grid=[2,2],
    explicit(cos(x),x,0,2*%pi))
);
```

### The "Plot using draw" side pane

The "Plot using draw" sidebar hides a simple code generator that allows generating scenes that make use of some of the flexibility of the _draw_ package _maxima_ comes with.

#### 2D

Generates the skeleton of a `draw()` command that draws a 2D scene. This scene later has to be filled with commands that generate the scene’s contents, for example by using the buttons in the rows below the "2D" button.

One helpful feature of the 2D button is that it allows to set up the scene as an animation in which a variable (by default it is _t_) has a different value in each frame: Often a moving 2D plot allows easier interpretation than the same data in a non-moving 3D one.

#### 3D

Generates the skeleton of a `draw()` command that draws a 3D scene. If neither a 2D nor a 3D scene is set up, all of the other buttons set up a 2D scene that contains the command the button generates.

#### Expression

Appends a standard plot of an expression like `sin(x)`, `x*sin(x)` or `x^2+2*x-4` to the `draw()` command the cursor currently is in. If there is no draw command a 2D scene with the plot is generated. Each scene can be filled with any number of plots.

#### Implicit plot

Tries to find all points an expression like `y=sin(x)`, `y*sin(x)=3` or `x^2+y^2=4` is true at and plots the resulting curve in the `draw()` command the cursor currently is in. If there is no draw command a 2D scene with the plot is generated.

#### Parametric plot

Steps a variable from a lower limit to an upper limit and uses two expressions like `t*sin(t)` and `t*cos(t)` for generating the x, y (and in 3D plots also z) coordinates of a curve that is put into the current draw command.

#### Points

Draws many points that can optionally be joined. The coordinates of the points are taken from a list of lists, a 2D array or one list or array for each axis.

#### Diagram title

Draws a title on the upper end of the diagram,

#### Axis

Sets up the axis.

#### Contour

(Only for 3D plots): Adds contour lines similar to the ones one can find in a map of a mountain to the plot commands that follow in the current `draw()` command and/or to the ground plane of the diagram. Alternatively, this wizard allows skipping drawing the curves entirely only showing the contour plot.

#### Plot name

Adds a legend entry showing the next plot’s name to the legend of the diagram. An empty name disables generating legend entries for the following plots.

#### Line colour

Sets the line colour for the following plots the current draw command contains.

#### Fill colour

Sets the fill colour for the following plots the current draw command contains.

#### Grid

Pops up a wizard that allows to set up grid lines.

#### Accuracy

Allows to select an adequate point in the speed vs. accuracy tradeoff that is part of any plot program.

### Modify font and font size for plots

Especially when you use a high resolution display, the default font size might be very small. For the `draw`-based commands, you can set the font / font size using options like `font=...`, `font_size=...`, e.g.:

~~~maxima
wxdraw2d(
     font="Helvetica",
     font_size=30,
     explicit(sin(x),x,1,10));
~~~

For the `plot`-commands (e.g. `wxplot2d`, `wxplot3d`) font sizes and fonts can be set using the `gnuplot_preamble` command, e.g.:

~~~maxima
wxplot2d(sin(x),[x,1,10],
         [gnuplot_preamble, "set tics font \"Arial, 30\"; set xlabel font \",20\"; set ylabel font \",20\";"]);
~~~

This sets the font for the numbers to Arial with size 30, the size for the xlabel and ylabel font to 20 (with the default font).

Read the Maxima and Gnuplot documentation for further information.
Note: Gnuplot seems to have issues with larger font sizes, see [wxMaxima issue 1966](https://github.com/wxMaxima-developers/wxmaxima/issues/1966).

## Embedding graphics

If the `.wxmx` file format is being used embedding files in a _wxMaxima_ project can be done as easily as per drag-and-drop. But sometimes (for example if an image’s contents might change later on in a session) it is better to tell the file to load the image on evaluation:

```maxima
show_image("man.png");
```

## Startup files

The config dialogue of _wxMaxima_ offers to edit two files with commands that are executed on startup:

- A file that contains commands that are executed on starting up _Maxima_: `maxima-init.mac`
- one file of additional commands that are executed if _wxMaxima_ is starting _Maxima_: `wxmaxima-init.mac`

For example, if Gnuplot is installed in `/opt` (maybe on MacOS), you can add `gnuplot_command:"/opt/local/bin/gnuplot"$` (or `/opt/gnuplot/bin/gnuplot` or any other path) to these files.

These files are in the Maxima user directory (usually `%USERPROFILE%/maxima` in Windows, `$HOME/.maxima` otherwise). The location can be found out with the command: `maxima_userdir;`

## Special variables wx...

<div id="wxfilename"></div>
<div id="wxdirname"></div>
<div id="wxplot_pngcairo"></div>
<div id="wxchangedir"></div>
<div id="wxanimate_autoplay"></div>
<div id="wxmaximaversion"></div>
<div id="wxwidgetsversion"></div>
<div id="wxdirs"></div>
<div id="wxplot_usesvg"></div>

- `wxsubscripts` tells _Maxima_ if it should convert variable names that contain an underscore (`R_150` or the like) into subscripted variables. See `wxdeclare_subscript` for details which variable names are automatically converted.
- `wxfilename`: This variable contains the name of the file currently opened in _wxMaxima_.
- `wxdirname`: This variable contains the name the directory, in which the file currently opened in _wxMaxima_ is.
- `wxplot_pngcairo` tells whether _wxMaxima_ tries to use _Gnuplot_’s pngcairo terminal that provides more line styles and a better overall graphics quality.
- `wxplot_usesvg` tells whether new embedded plots are made as scalable vector graphics (SVG) instead of bitmaps. Its start value is the "Create scalable plots" option of the configuration dialog, which is off by default; _Plot/Scalable plots_ switches it for the current session. SVG plots stay sharp at any zoom factor, but the SVG renderer cannot draw every plot, and a build whose renderer cannot draw text offers neither the option nor the menu entry.
- `wxplot_size` defines the resolution of embedded plots.
- `wxchangedir`: On most operating systems _wxMaxima_ automatically sets _Maxima_’s working directory to the directory of the current file. This allows file I/O (e.g. by `read_matrix`) to work without specifying the whole path to the file that has to be read or written. On Windows this feature sometimes causes error messages and therefore can be set to `false` from the config dialogue.
- `wxanimate_framerate`: The number of frames per second the following animations have to be played back with.
- `wxanimate_autoplay`: Automatically play animations by default?
- `wxmaximaversion`: Returns the version number of _wxMaxima_.
- `wxwidgetsversion`: Returns the wxWidgets version _wxMaxima_ is using.
- `wxdirs`: A struct holding the paths _wxMaxima_ itself uses, since these differ by maintainer, distribution and operating system:
  - `wxdirs@userconfdir`: The directory the user's configuration is stored in. Same directory as `maxima_userdir` (see above) - both point at the same place, `wxdirs@userconfdir` is only useful if that is more convenient to reach from a `.mac` file than the Maxima-side variable.
  - `wxdirs@datadir`: The directory _wxMaxima_'s own data (icons, the built-in autocompletion list, ...) is installed in.
  - `wxdirs@helpdir`: The directory the offline copy of this manual is installed in.
  - `wxdirs@localedir`: The directory _wxMaxima_'s translation files are installed in.
  - `wxdirs@maximalocation`: The path to the _Maxima_ executable _wxMaxima_ is configured to start.

## Pretty-printing 2D output

<div id="table_form"></div>

The function `table_form()` displays a 2D list in a form that is more readable than the output from _Maxima_’s default output routine. The input is a list of one or more lists. Like the "print" command, this command displays output even when ended with a dollar sign. Ending the command with a semicolon results in the same table along with a "done" statement.

```maxima
table_form(
    [
        [1,2],
        [3,4]
    ]
)$
```

As the next example shows, the lists that are assembled by the `table_form` command can be created before the command is executed.

![A third table example](./MatrixTableExample.png){ id=img_MatrixTableExample }

Also, because a matrix is a list of lists, matrices can be converted to tables in a similar fashion.

![Another table_form example](./SecondTableExample.png){ id=img_SecondTableExample }

<div id="wx_matrix"></div>

The function `wx_matrix()` is a wrapper for Maxima's `matrix()` command that allows for more flexible formatting of matrices in wxMaxima:

**`wx_matrix( <matrix>, [options] )`**

- **`lines=true`**: Draws internal separator lines between the cells. This is required to visually separate headings from data.
- **`rownames=true`**: Tells wxMaxima that the first column of the matrix contains labels.
- **`colnames=true`**: Tells wxMaxima that the first row of the matrix contains labels.
- **`parenstyle=<style>`**: Sets the type of parenthesis or brackets to draw around the matrix. Supported styles are: `round` `()`, `square` `[]`, `angled` `<>`, `straight` `||`, or `none`.
- **`oversized=<mode>`**: Decides how this one matrix is shown if it is too large for the window, whatever the option _Matrices too large for the window_ (see below) says: `full` draws it in full, `elide` leaves out its middle rows and columns, and `scroll` shows it in a box the size of the window, with scrollbars of its own.
- **`banding=<mode>`**: Decides whether every other row and column of this matrix is faintly shaded (see below): `true` always shades them, even if the matrix fits the window, `false` never does, not even in the window double-clicking opens, and `auto`, the default, shades them only if the matrix is too large for the window.
- **`wrap=false`**: Keeps the strings of this matrix on one line even if the matrix is too wide for the window (see below).

Example:

```maxima
wx_matrix(matrix(["Name", "Value"], ["X", 10], ["Y", 20]),
          lines=true, rownames=true, colnames=true, parenstyle=square);
```

`wx_matrix()` doesn't display anything itself: it returns the matrix with the formatting attached, which is used whenever that value is displayed. So it can be stored in a variable and displayed later, formatted, and a matrix ended with `$` isn't displayed at all. A new matrix calculated from it, for example by adding to it or transposing it, is displayed the normal way again.

A matrix that is used as a table, with long strings (comments, descriptions) among its entries, is first made to fit the window by wrapping those strings onto several lines, the way a web browser lays out a table: each column gets at least the width of its longest word, and the remaining room goes to the columns with the most text, so short columns stay as they are. Numbers, names and formulas are never broken. Only if the matrix doesn't fit even then is it treated like any other matrix that is too large, as described below. The same happens on paper, where strings are wrapped to the width of the page before a matrix is shrunk or split. Every other row and column of such a matrix is faintly shaded, so it is easy to see where a row ends. Copying, saving and exporting the matrix always give the strings unbroken, and `wx_matrix()`'s `wrap=false` option turns the wrapping off for one matrix.

A matrix cannot be broken into lines the way a long sum can. So by default wxMaxima leaves out the middle rows and columns of a matrix that is too large for the window and marks the gap with `⋯`, `⋮` and `⋱`, the way a large matrix is written by hand. The first and last rows and columns always stay visible, and hovering the mouse over the matrix tells which rows and columns are not shown. The option _Matrices too large for the window_ in the _Worksheet_ tab of the configuration dialog can instead draw such a matrix in full, which makes the whole worksheet scroll sideways, or show it in a box the size of the window, with scrollbars of its own; there the mouse wheel scrolls the worksheet, unless that matrix or something inside it is selected, and such a matrix is printed with its middle rows and columns left out. Whether it is elided or shown in a scrolling box, every other row and column of such a matrix is faintly shaded, so that a row or a column is easy to follow across it; a matrix that fits the window stays plain, unless `wx_matrix()`'s `banding` option says otherwise. All of this affects only what is shown on screen and printed: copying, saving and exporting the matrix always include every entry. `wx_matrix()`'s `oversized` option overrides that option for a single matrix; a matrix it asks to scroll is still elided on paper, and exporting a matrix as an image still always shows all of it. On paper -- printing and the PDF export -- a matrix that is drawn in full but is too wide for the page is shrunk to fit it, though not below 60% of its size; one that would have to shrink further is split into blocks of columns printed one below the other, each headed with the numbers of its columns. A matrix taller than a page continues on the next page between two of its rows. Double-clicking a matrix that is elided or shown in a scrolling box opens a window of its own that shows all of it; the window can be resized and scrolled, and _Escape_ closes it. _Ctrl+F_ in that window searches the matrix: each match selects the entry it is in and scrolls it into view, and searching again steps on to the next matching entry.

## Bug reporting

<div id="wxbuild_info"></div>
<div id="wxbug_report"></div>

_WxMaxima_ provides a few functions that gather bug reporting information about the current system:

- `wxbuild_info()` gathers information about the currently running version of _wxMaxima_
- `wxbug_report()` tells how and where to file bugs

## Marking output being drawn in red

_Maxima_’s `box()` command causes _wxMaxima_ to print its argument with a red foreground, if
the second argument to the command is the text `highlight`.

<div id="wxcolor"></div>

`wxcolor(expr, color)` draws `expr` in a colour of your choice, which can be a colour name (`blue`), `"#rrggbb"` or `"rgb(r,g,b)"`; `wxcolor(expr)` uses the colour of the "Highlight" style. Like `box()`, the coloured expression stays in place when it is part of a bigger one, so `2*wxcolor(x+1, green) + 3` keeps `x+1` together and green. Inner colours win over outer ones.

To _Maxima_ a coloured expression is a unit of its own, as a boxed one is, so it isn't taken apart by commands like `expand()`. Without colours,

```maxima
expand(((x_1+x_1)+1)^2+((x_2+x_2)+1)^2);
```

returns `4*x_2^2+4*x_2+4*x_1^2+4*x_1+2`. With colours,

```maxima
e: expand((wxcolor(x_1+x_1, red)+1)^2+(wxcolor(x_2+x_2, blue)+1)^2);
```

keeps the coloured parts together: `wxcolor(2*x_2,"blue")^2+2*wxcolor(2*x_2,"blue")+wxcolor(2*x_1,"red")^2+2*wxcolor(2*x_1,"red")+2`, with `2*x_1` drawn in red and `2*x_2` in blue. `wxremcolor(e)` returns the result without colours again.

<div id="wxremcolor"></div>

`wxremcolor(expr)` removes all the colours `wxcolor()` added to `expr`, and `wxremcolor(expr, color)` only the ones in that colour, in the same way as `rembox()` removes the frames `box()` adds.

`wxcolor(expr, color, once=true)` and `wxcolor(expr, once=true)` show `expr` in colour just once: as soon as the output of the command has been shown, `%` and the output label hold the expression without these colours, so the next calculation works with the plain expression, and `wxremcolor()` isn't needed. A variable gets its value before anything is shown, though: after `a: wxcolor(x+1, red, once=true)$`, `a` keeps the colour.

<div id="wxtooltip"></div>

`wxtooltip(expr, text)` returns `expr` unchanged and gives the output of the command it is part of a tooltip: resting the mouse on that output shows `text`, which can contain line breaks. The tooltip is a one-off that belongs to this one output only: `%`, the output label and every later calculation see the plain expression. So `a: wxtooltip(x+1, "a line")$` gives `a` the value `x+1`, and as nothing is shown, no tooltip appears at all. Output that `disp()` or `print()` show while the command runs doesn't get the tooltip either. If a command calls `wxtooltip()` more than once, the last text wins.

## Output rendering.

With `set_display()` one can set, how wxMaxima will render the output.

`set_display('xml)` is the default value. Here Maxima speaks to wxMaxima using an (machine readable) XML-dialect (can be seen in the "Raw XML sidebar") and outputs the resulting formulas nicely rendered, e.g. pretty Matrices, Square root signs, fractions, etc.

<!--- Currently that does not work as it should, the line with the output label is shifted right (issue: #2006) -->
`set_display('ascii)` causes wxMaxima to output formulas as in command line Maxima - as ASCII-Art.

`set_display('none)` causes 'one-line' ASCII results - the same as the command line Maxima command `display2d:false;` does.

# Help menu

WxMaxima’s help menu provides access to the Maxima and wxMaxima manual, tips, some example worksheets and in command line Maxima included demos (the `demo()` command).

Please notice, that the demos write:

~~~text
At the ’_’ prompt, type ’;’ and <enter> to proceed with the demonstration.
~~~

That is valid for command-line Maxima, however in wxMaxima by default it is necessary to continue the demonstration with: <kbd>CTRL</kbd>+<kbd>ENTER</kbd>

(That can be configured in the Configure->Worksheet->"Hotkeys for sending commands to Maxima" menu.)

______________________________________________________________________

# Troubleshooting

## The troubleshooting dialog

_Help > Troubleshooting_ checks the things that most often keep _wxMaxima_ from working: whether it finds _Maxima_, whether _Maxima_ starts, connects to _wxMaxima_, sends its first prompt and proves that it is the _Maxima_ _wxMaxima_ started, whether it accepts _wxMaxima_'s Lisp code and can load packages and `draw`, whether its temp directory is usable for plots, whether _gnuplot_ can draw `png` and `pngcairo` plots, whether _wxMaxima_ can stop _Maxima_ again, and whether the manuals, the help sidebar, a web browser, the translations, text in SVG images and the AI sidebar are available. For that it starts a _Maxima_ of its own, so the worksheet's _Maxima_ and anything it is calculating are left alone. The checks are grouped into pages (_Maxima_, packages and plots, help and manuals, user interface), each marked with the symbol of its most important result: a green check mark if everything works, a red cross if something doesn't. Selecting a line tells what was found and, for a problem, what can be done about it; _Copy report_ puts all of it on the clipboard, ready to be pasted into a bug report.

## Cannot connect to _Maxima_

Since _Maxima_ (the program that does the actual mathematics) and _wxMaxima_ (providing the easy-to-use user interface) are separate programs that communicate by the means of a local network connection. Therefore the most probable cause is that this connection is somehow not working. For example, a firewall could be set up in a way that it doesn’t just prevent unauthorized connections from the internet (and perhaps intercept some connections to the internet, too), but also blocks inter-process-communication inside the same computer. Note that since _Maxima_ is being run by a Lisp processor the process communication that is blocked does not necessarily have to be named "maxima". Common names of the program that opens the network connection would be sbcl, gcl, ccl, lisp.exe, or similar names.

On Unix computers another possible reason would be that the loopback network that provides network connections between two programs in the same computer isn’t properly configured.

## How to save data from a broken .wxmx file

Internally most modern XML-based formats are ordinary zip files. _WxMaxima_ doesn’t turn on compression, so the contents of `.wxmx` files can be viewed in any text editor.

If the zip signature at the end of the file is still intact after renaming a broken `.wxmx` file to `.zip` most operating systems will provide a way to extract any portion of the information that is stored inside it. This can be done when there is a need of recovering the original image files from a text processor document. If the zip signature isn’t intact that does not need to be the end of the world: If _wxMaxima_ during saving detected that something went wrong there will be a `.wxmx~` file whose contents might help.

And even if there isn’t such a file: The `.wxmx` file is a container format and the XML portion is stored uncompressed. It it is possible to rename the `.wxmx` file to a `.txt` file and to use a text editor to recover the XML portion of the file’s contents (it starts with `<?xml version="1.0" encoding="UTF-8"?>` and ends with `</wxMaximaDocument>`. Before and after that text you will see some unreadable binary contents in the text editor).

If a text file containing only these contents (e.g. copy and paste this text into a new file) is saved as a file ending in `.xml`, _wxMaxima_ will know how to recover the text from the document.

## I want some debug info to be displayed on the screen before my command has finished

Normally _wxMaxima_ waits for the whole 2D formula to be transferred before it begins to typeset. This saves time for making many attempts to typeset a only partially completed equation. There is a `disp` command, though, that will provide debug output immediately and without waiting for the current _Maxima_ command to finish:

```maxima
for i:1 thru 10 do (
   disp(i),
   /* (sleep n) is a Lisp function, which can be used */
   /* with the character "?" before. It delays the */
   /* program execution (here: for 3 seconds) */
   ?sleep(3)
)$
```

Alternatively one can look for the `wxstatusbar()` command above.

## Plotting only shows a closed empty envelope with an error message

This means that _wxMaxima_ could not read the file _Maxima_ that was supposed to instruct _Gnuplot_ to create.

Possible reasons for this error are:

- The plotting command is part of a third-party package like `implicit_plot` but this package was not loaded by _Maxima_’s `load()` command before trying to plot.
- _Maxima_ tried to do something the currently installed version of _Gnuplot_ isn’t able to understand. In this case, a file ending in `.gnuplot` located in the directory, which  _Maxima_’s variable `maxima_userdir` is pointing, contains the instructions from _Maxima_ to _Gnuplot_. Most of the time, this file’s contents therefore are helpful when debugging the problem.
- Gnuplot was instructed to use the pngCairo library that provides antialiasing and additional line styles, but it was not compiled to support this possibility. Solution: Uncheck the "Use the Cairo terminal for the plot" checkbox in the configuration dialog and don’t set `wxplot_pngcairo` to true from _Maxima_.
- Gnuplot didn’t output a valid `.png` file.

## Plotting an animation results in “error: undefined variable”

The value of the slider variable by default is only substituted into the expression that is to be plotted if it is visible there. Using a `subst` command that substitutes the slider variable into the equation to plot resolves this problem. At the end of section [Embedding animations into the spreadsheet](#embedding-animations-into-the-spreadsheet), you can see an example.

## I lost cell content and undo doesn’t remember

There are separate undo functions for cell operations and for changes inside of cells so chances are low that this ever happens. If it does there are several methods to recover data:

- _WxMaxima_ actually has two undo features: The global undo buffer that is active if no cell is selected and a per-cell undo buffer that is active if the cursor is inside a cell. It is worth trying to use both undo options in order to see if an old value can still be accessed.
- If you still have a way to find out what label _Maxima_ has assigned to the cell just type in the cell’s label and its contents will reappear.
- If you don’t: Don’t panic. In the “View” menu there is a way to show a history pane that shows all _Maxima_ commands that have been issued recently.
- If nothing else helps _Maxima_ contains a replay feature:

```maxima
playback();
```

## _WxMaxima_ starts up with the message “Maxima process terminated.”

One possible reason is that _Maxima_ cannot be found in the location that is set in the “Maxima” tab of _wxMaxima_’s configuration dialog and therefore won’t run at all. Setting the path to a working _Maxima_ binary should fix this problem.

## Maxima is forever calculating and not responding to input

It is theoretically possible that _wxMaxima_ doesn’t realize that _Maxima_ has finished calculating and therefore never gets informed it can send new data to _Maxima_. If this is the case “Trigger evaluation” might resynchronize the two programs.

## My SBCL-based _Maxima_ runs out of memory

The Lisp compiler SBCL by default comes with a memory limit that allows it to run even on low-end computers. When compiling a big software package like Lapack or dealing with extremely big lists of equations this limit might be too low. In order to extend the limits, SBCL can be provided with the command line parameter `--dynamic-space-size` that tells SBCL how many megabytes it should reserve. A 32bit Windows-SBCL can reserve up to 999 Megabytes. A 64-bit SBCL version running on Windows can be instructed to use more than the about 1280 Megabytes compiling Lapack needs.

One way to provide _Maxima_ (and thus SBCL) with command line parameters is the "Additional parameters for Maxima" field of _wxMaxima_’s configuration dialogue.

![sbcl memory](./sbclMemory.png){ id=img_sbclMemory }

## Input sometimes is sluggish/ignoring keys on Ubuntu

Installing the package `ibus-gtk` should resolve this issue. See ([https://bugs.launchpad.net/ubuntu/+source/wxwidgets3.0/+bug/1421558](https://bugs.launchpad.net/ubuntu/+source/wxwidgets3.0/+bug/1421558)) for details.

## _WxMaxima_ halts when _Maxima_ processes Greek characters or Umlauts

If your _Maxima_ is based on SBCL the following lines have to be added to your `.sbclrc`:

```commonlisp
(setf sb-impl::*default-external-format* :utf-8)
```

The folder where this file has to be placed is system- and installation-specific. But any SBCL-based _Maxima_ that already has evaluated a cell in the current session will happily tell where it can be found after getting the following command:

```maxima
:lisp (sb-impl::userinit-pathname)
```

## Note concerning Wayland (recent Linux/BSD distributions)

There seem to be issues with the Wayland Display Server and wxWidgets.
WxMaxima may be affected, e.g. that sidebars are not moveable.

You can either disable Wayland and use X11 instead (globally)
or just tell, that wxMaxima should use the X Window System by setting:
`GDK_BACKEND=x11`

E.g. start wxMaxima with:

`GDK_BACKEND=x11 wxmaxima`

## The menu bar disappears on KDE Plasma

On some KDE Plasma installations the global menu bar disappears when clicked.
As this is a bug in the global menu proxy, the only way to avoid it is to
tell that wxMaxima should use its own menu bar instead of the global one.
This is done by setting: `UBUNTU_MENUPROXY=0`

Starting with version 26.05.0, wxMaxima attempts to set this variable
automatically if it detects an affected system (KDE, Unity, or Ubuntu with
older wxWidgets versions).

If the automatic fix fails, you can manually start wxMaxima with:

`UBUNTU_MENUPROXY=0 wxmaxima`

## Why is the integrated manual browser not offered on my Windows PC?

Either wxWidgets wasn’t compiled with support for Microsoft’s webview2 or
Microsoft’s webview2 isn’t installed.

_Help/About_ lists which of the things the integrated browser needs this
wxMaxima has and which it is missing; the log window (_View/Toggle log
window_) shows the same list.

## Why is the external manual browser not working on my Linux box?

The HTML browser might be a snap, flatpack or appimage version. All of these typically
cannot access files that are installed on your local system. Another reason might be
that maxima or wxMaxima is installed as a snap, flatpack or something else that doesn’t
give the host system access to its contents. A third reason might be that the maxima
HTML manual isn’t installed and the online one cannot be accessed.

## Can I make _wxMaxima_ output both image files and embedded plots at once?

The worksheet embeds `.png` files. _WxMaxima_ allows the user to specify where they should be generated:

```maxima
wxdraw2d(
    file_name="test",  /* extension .png automatically added */
    explicit(sin(x),x,1,10)
);
```

If a different format is to be used, it is easier to generate the images and then import them into the worksheet again:

```maxima
load("draw");
pngdraw(name,[contents]):=
(
    draw(
        append(
            [
                terminal=pngcairo,
                dimensions=wxplot_size,
                file_name=name
            ],
            contents
        )
    ),
    show_image(printf(false,"~a.png",name))
);
pngdraw2d(name,[contents]):=
    pngdraw(name,gr2d(contents));

pngdraw2d("Test",
        explicit(sin(x),x,1,10)
);
```

## Can I set the aspect ratio of an embedded plot?

Use the variable `wxplot_size`:

```maxima
wxdraw2d(
    explicit(sin(x),x,1,10)
),wxplot_size=[1000,1000];
```

## After upgrading to MacOS 13.1 plot and/or draw commands output error messages like

```text
1 HIToolbox 0x00007ff80cd91726 _ZN15MenuBarInstance22EnsureAutoShowObserverEv + 102
2 HIToolbox 0x00007ff80cd912b8 _ZN15MenuBarInstance14EnableAutoShowEv + 52
3 HIToolbox 0x00007ff80cd35908 SetMenuBarObscured + 408
...
```

This might be an issue with the operating system. Disable the hiding of the menu bar (SystemSettings => Desktop & Dock => Menu Bar) might solve the issue. See [wxMaxima issue #1746](https://github.com/wxMaxima-developers/wxmaxima/issues/1746) for more information.

## On MacOS `plot2d` or `draw` open no window, but print “Broken pipe”

A message like

```text
WARNING:
   Couldn't write to #<SB-SYS:FD-STREAM for "descriptor 9" {1002FC5EF3}>:
     Broken pipe
```

means that _Gnuplot_ stopped before _Maxima_ could send it the plot. On MacOS the usual reason is that MacOS blocks a _Gnuplot_ that was downloaded from the internet: since _Maxima_ starts _Gnuplot_ in the background, MacOS can't ask whether it may run. Starting _Gnuplot_ once from a Terminal, or allowing it in System Settings => Privacy & Security, tells MacOS that it may; `xattr -r -d com.apple.quarantine` followed by the path of _Gnuplot_ (for example `Gnuplot.app`) does the same. See [wxMaxima issue #1461](https://github.com/wxMaxima-developers/wxmaxima/issues/1461).

_XQuartz_ isn't needed for plots in separate windows: neither _wxMaxima_ nor _Maxima_ chooses a _Gnuplot_ terminal for them, so _Gnuplot_ uses its own default one. That is `qt` for a _Gnuplot_ from Homebrew and `aqua` (AquaTerm) for one from MacPorts, both of which draw without _XQuartz_. Only a _Gnuplot_ that offers nothing but its `x11` terminal, or `GNUTERM` set to `x11`, needs _XQuartz_. Embedded plots (`wxplot2d`, `wxdraw` and friends) never open a window and don't need any of this.

## Logging

Log messages might be helpful to debug problems. WxMaxima can log many events. Most log entries will be helpful for developers, especially in case of problems or bugs. If you run a "Release"-Build,
the log windows is not shown by default, if you run a development version, it is shown by default as a second window. You can enable and disable
this window using the "View->Toggle log window" menu entry.

Messages are not 'lost', if the log window is not shown, if you select to show the log window later, you will see past log messages (if you did not clear the messages).

Such messages may be helpful, when you create bug reports (or trying to find a bug by yourself).

Log messages can (additionally) be printed to STDERR, when using the command line option "--logtostderr". On Windows a separate
text console will be opened, as a Windows GUI application does not have the standard IO connected.

______________________________________________________________________

# FAQ

## Is there a way to make more text fit on a LaTeX page?

Yes. Use the [LaTeX package "geometry"](https://ctan.org/pkg/geometry) to specify the size of the borders.

You can add the following line to the LaTeX preamble (for example by using the respective field in the config dialogue ("Export"->"Additional lines for the TeX preamble"), to set borders of 1cm):

```latex
\usepackage[left=1cm,right=1cm,top=1cm,bottom=1cm]{geometry}
```

## Is there a dark mode?

If wxWidgets is new enough, _wxMaxima_ will automatically be in dark mode if the rest of the operating system is. The worksheet itself is by default equipped with a bright background. But it can be configured otherwise. Alternatively, there is a `View/Invert worksheet brightness` menu entry that allows to quickly convert the worksheet from dark to bright and vice versa.

Most images are drawn for a white background, and black line art with a transparent background would be invisible on a dark worksheet. So by default, if the worksheet background is dark, the transparent parts of images are filled with a backdrop color. Its color is the style _Backdrop of transparent images_ in the _Style_ tab of the configuration dialog, and the option _Behind transparent parts of images_ in its _Worksheet_ tab can switch the backdrop off, or draw it on a bright worksheet, too.

## _WxMaxima_ sometimes hangs for several seconds once in the first minute

_WxMaxima_ delegates some big tasks like parsing _Maxima_’s >1000-page-manual to background tasks, which normally goes totally unnoticed. At the moment the result of such a task is needed, though, it is possible that _wxMaxima_ needs to wait a couple of seconds before it can continue its work.

## Especially when testing new locale settings, a message box "locale ’xx_YY’ can not be set" occurs

![Locale warning](./locale-warning.png){ id=img_locale_warning}

(The same problem can occur with other applications too). The translations seem okay after
you click on ’OK’. WxMaxima does not only use its own translations but the translations
of the wxWidgets framework too.

These locales maybe not present in the system. On Ubuntu/Debian systems they can be generated
using: `dpkg-reconfigure locales`

## How can I use symbols for real numbers, natural numbers (ℝ, ℕ), etc.?

You can find these symbols in the Unicode sidebar (search for ’double-struck capital’). But the selected font must also support these symbols. If they do not display properly, select another font.

## How can a Maxima script determine, if it is running under wxMaxima or command line Maxima?

If wxMaxima is used, the Maxima variable `maxima_frontend` is set to `wxmaxima`. The Maxima variable `maxima_frontend_version` contains the wxMaxima version in this case.

If no frontend is used (you are using command line Maxima), these variables are `false`.

### Is wxMaxima new enough for this worksheet?

<div id="wx_version_min"></div>

`wx_version_min("26.09.0")` returns `true` if the running _wxMaxima_ is at least version 26.09.0, and `false` if it is older, or if the command runs in command line _Maxima_. The parts of the version number are compared as numbers, so 26.10.0 counts as newer than 26.9.0, and a part that is left out counts as 0: `wx_version_min("26.9")` is the same as `wx_version_min("26.09.0")`. A development version counts as the version it will be released as.

_wxMaxima_ 26.08.0 and older don't know `wx_version_min()` yet. There, as with any function _Maxima_ doesn't know, the call isn't an error: it just returns itself, unevaluated, as `wx_version_min("26.09.0")`, which is neither `true` nor `false`. So a plain `if wx_version_min("26.09.0") then ...` stays unevaluated on these versions, too. A worksheet that has to work with them as well can compare the result with `true`, which gives `false` there:

```maxima
if wx_version_min("26.09.0") = true then
    wx_matrix(M, oversized=scroll)
else
    M;
```

## Help! I can not save my document!

If saving as wxmx file does not work, try saving the document as wxm file (and vice versa). And you can also try to remove all output (Menu Cell->Remove all output) and save that file, maybe some unexpected output causes issues during the save process.

______________________________________________________________________

# Command-line arguments

Usually you can start programs with a graphical user interface just by clicking on a desktop icon or desktop menu entry. WxMaxima - if started from the command line -  still provides some command-line switches, though.

- `-v` or `--version`: Output the version information
- `-h` or `--help`: Output a short help text
- `-o` or `--open=<str>`: Open the filename given as an argument to this command-line switch
- `-e` or `--eval`: Evaluate the file after opening it.
- `-b` or `--batch`: If the command-line opens a file all cells in this file are evaluated and the file is saved afterward. This is for example useful if the session described in the file makes _Maxima_ generate output files. Batch-processing will be stopped if _wxMaxima_ detects that _Maxima_ has output an error and will exit if _Maxima_ asks a question no scripted answer exists for: Mathematics is somewhat interactive by nature so a completely interaction-free batch processing cannot always be guaranteed. After an error _wxMaxima_ stays open, so that the user can look at it; a script that runs _wxMaxima_ unattended should therefore also pass `--exit-on-error`. Both the error and the question are also written to stderr.
- `-d` or `--diff`: Compare 2 or 3 files side-by-side using the Diff viewer.
- `--single_process`: Open all worksheets from within the same process.
- `--single_thread`: Run all background tasks from within the main thread.
- `--logtostderr`:                 Log all "debug messages" sidebar messages to stderr, too.
- `--pipe`:                        Pipe messages from Maxima to stderr.
- `--debug`: Enable costly debug checks.
- `--exit-on-error`:               Close the program with exit status 90 on any maxima error.
- `--jobs=<n>`: With `--batch` and several files: evaluate at most `<n>` of them at a time. Each file gets a window and a _Maxima_ process of its own, and the next file starts when one of them is done. By default as many files are evaluated at a time as the computer has processor cores.
- `--language=<lang>`: Use this language for the user interface instead of the one configured in the settings, for example `de`, `pt_BR` or `zh_CN`. The setting is not saved. Useful for checking a translation, or for making screenshots for a translated manual.
- `-f` or `--ini=<str>`: Use the init file that was given as an argument to this command-line switch
- `-u`, `--use-version=<str>`:     Use maxima version `<str>`.
- `-l`, `--lisp=<str>`:              Use a Maxima compiled with Lisp compiler `<str>`.
- `-X`, `--extra-args=<str>`:        Allows to specify extra Maxima arguments
- `-m` or `--maxima=<str>`:    allows specifying the location of the _maxima_ binary
- `--enableipc`: Lets Maxima control wxMaxima via interprocess communications. Use this option with care.
- `--screenshot=<file>`: Evaluate the file that is opened, save a screenshot as `<file>` once _Maxima_ is idle and exit. What the screenshot shows is read from the `[Screenshot]` group of the configuration file given by `--ini`. Used for making the screenshots in this manual; see `info/screenshots/README.md` in wxMaxima's source code.
- `--export=<file>`: Export the opened file to `<file>` and exit without saving it. The extension picks the format: `.html`, `.tex`, `.typ`, `.pdf`, `.mac`, `.wxm` or `.wxmx`. Can be given more than once, for example `wxmaxima --batch --export=sheet.tex --export=sheet.html sheet.wxmx`. Together with `--batch` or `--eval` the file is evaluated before it is exported; `--batch` also saves it, as always. Without them, turning a `.wxm` into a `.wxmx` (`wxmaxima --export=sheet.wxmx sheet.wxm`) or a `.wxm`, or a `.wxmx` into a `.wxm`, opens no window and starts no Maxima, so it also works without a display. A relative `<file>` is relative to the current directory, not to the folder the worksheet is in.
- `--print-wxm`: Print the worksheets named on the command line as the text of a `.wxm` file and exit, without opening a window or starting _Maxima_, so this works without a display, too. Files that are text already (`.wxm`, `.mac`) are printed as they are. See "Worksheets in version control".
- `--textdiff`: Print the differences between the `.wxm` text of the two worksheets named on the command line as a unified diff, as `diff -u` prints it, and exit, without opening a window or starting _Maxima_. Exits with status 0 if there are no differences, 1 if there are some and 2 on trouble, as `diff` does.
- `--output=<file>`: With `--print-wxm` or `--textdiff`: write to `<file>` instead of the standard output.
- `--print-skill`: Print advice for AI assistants on writing good _Maxima_ and _wxMaxima_ code and exit. The output is an agent skill file, so `wxmaxima --print-skill > ~/.claude/skills/maxima/SKILL.md` (for example) teaches an AI tool that reads skills to derive results as equations and to put the numbers in only at the end, instead of using _Maxima_ as a calculator. Needs no display. An AI connected to _wxMaxima_'s MCP server gets the same advice from it.
- `--wxmathml-lisp=<str>`:   Location of wxMathML.lisp (if not the built-in should be used, mainly for developers).

Instead of a minus, some operating systems might use a dash in front of the command-line switches.

On Linux and other Unix-like systems wxMaxima installs completions for bash, zsh and fish, so the <kbd>Tab</kbd> key completes these options and the names of the files wxMaxima can open.

A successful run exits with status 0. A batch run that had to stop before finishing exits with one of the following statuses instead, so a script that calls _wxMaxima_ can tell why it stopped without reading its log:

- `90`: _Maxima_ reported an error and `--exit-on-error` was given.
- `91`: _Maxima_ asked a question no scripted answer exists for.
- `92`: The file named on the command line could not be opened.
- `93`: Saving the worksheet failed.
- `94`: The data of an image in the worksheet could not be loaded.
- `95`: An image in the worksheet could not be decoded (only checked with `--debug`).
- `96`: `--screenshot` could not show or save what it was asked for.
- `97`: `--export` could not write a file, or doesn't know the format its name asks for.

______________________________________________________________________

# About the program, contributing to wxMaxima

wxMaxima is mainly developed using the programming language C++ using the [wxWidgets framework](https://www.wxwidgets.org), as build system we use [CMake](https://www.cmake.org), a small part is written in Lisp. You can contribute to wxMaxima, join the wxMaxima project at <https://github.com/wxMaxima-developers/wxmaxima>, if you have knowledge of these programming languages and want to help and contribute to the open source project wxMaxima.

But not only programmers are necessary! You can also contribute to wxMaxima, if you help to improve the documentation, find and report bugs (and maybe bugfixes), suggest new features, help to translate wxMaxima or the manual to your language (read the README.md in the [locale subdirectory](https://github.com/wxMaxima-developers/wxmaxima/tree/main/locales) how wxMaxima and the manual can be translated).

Or answer questions of other users in the discussion forum.

The source code of wxMaxima is documented using Doxygen [here](https://wxmaxima-developers.github.io/wxmaxima/Doxygen-documentation/).

The program is nearly self-contained, so except for system libraries (and the wxWidgets library), no external dependencies (like graphic files or the Lisp part (the `wxmathML.lisp`-file) is needed, these files are included in the executable.

If you are a developer, you might want to try out a modified `wxmathML.lisp`-file without recompiling everything, one can use the command line option `--wxmathml-lisp=<str>` to use another Lisp file, not the included one.
