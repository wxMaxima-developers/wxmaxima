# Current development version

## Fixes

- A `--batch` or `--export` run no longer takes the keyboard focus: its window
  is shown without being activated, so typing elsewhere carries on. It comes
  to the front only if the run stops on a Maxima error and waits for the user.
- A plot made from a lot of data could freeze the worksheet for seconds: laying
  out a new plot waited until its gnuplot source and data had been compressed
  for saving. It no longer waits, compressing is several times faster, and
  re-evaluating a plot stops the compression of the old one at once.
- The "memory limit per plot" for the gnuplot files saved with a worksheet had
  been ignored since 2023, so every plot's data was kept however big it was.
  It is applied again, now to source and data together, and its default is
  4 MB instead of 12 (a setting saved by older versions isn't carried over).
- On MS Windows wxMaxima could stop drawing anything: the worksheet wasn't
  repainted any more, its scrollbars didn't react and the menus opened as
  narrow white boxes. Each click, and dragging a selection even more, used up
  more of the 10000 drawing resources Windows allows a program, as the cache
  of measured text sizes kept a font of its own in each of its entries.
- Cells copied from a dark worksheet and pasted into Inkscape had a black
  bar where the cell bracket is, and their text was light grey. Copied and
  exported cells (SVG, EMF, bitmap, the HTML export's equation images) are
  now drawn in the light colours, as printing is, and without the bar.
- The tint that marks the statement Maxima is evaluating could stay on a cell
  after Maxima had stopped working on it: after Maxima was restarted or had
  exited, or once the status bar had found Maxima idle, the cell wasn't
  repainted. A statement's tint also could come back when the same cell was
  evaluated again.
- Pressing "Evaluate" on a cell while Maxima was still working on a statement
  whose question had been answered sent that answer to Maxima once more
  instead of evaluating the cell. Maxima ran the answer as a statement of its
  own, its output went to the wrong cell, and the next queued statement was
  skipped without being run.
- Images in a .wxm file were shown 4/3 as large as the same images in a
  .wxmx file (on a 96 ppi screen), as they were read as 72 ppi instead of the
  screen's resolution.
- An image file's own resolution is respected: the code meant to read it
  looked for the wrong option and never ran. So an image that states, say,
  300 dpi (most photos and scans do) is now shown, printed and exported at
  that size, which is a third of its size so far on a 96 ppi screen; one that
  states 72 dpi becomes a third larger. This applies to images inserted into
  the worksheet, shown with show_image() or kept in a .wxm, and to old
  .wxmx files that didn't save a resolution. Plots keep their size, and so
  do images in a .wxmx, which stores their resolution.
- While the list of loadable packages and demos was being collected, the
  autocompletion could offer a half-finished list. It now keeps the old list
  until the new one is complete.
- If both of the old names of the file with user-defined autocompletion
  symbols existed, the older file replaced the newer one when they were
  renamed.
- A few leftovers of the search for bugs (GH #2864):
  - A limit that is too wide for the window is now shown, and copied as text,
    as `limit(f,x,0)` instead of `limit(f,x->0)`, which Maxima can't read.
  - Dividing a folded heading left the cells folded away below it between the
    two halves. They now follow the second half.
  - If the cursor doesn't jump to the indentation of new lines, adding an
    option to a draw command left the cursor in the wrong place, and could mix
    up the lines of an option that needs more than one.
  - Text copied from a selection within a cell can no longer contain
    non-breakable spaces, which Maxima doesn't accept.
  - Switching the incremental search between simple text and regular
    expressions repeats the search at once.
  - Formulas copied as RTF no longer nest text runs, which Word's file format
    doesn't allow.
- Security: a prepared .wxmx file could contain an animation that shows, and
  on saving includes, an image or gnuplot file from the user's disk instead
  of one from the .wxmx file.
- An animation consisting of a single frame is no longer lost when its
  worksheet is opened again, and an animation comes back showing the frame it
  was saved with.
- Opening a damaged or hostile worksheet no longer crashes on an empty
  user-defined label, or runs out of memory on images with absurd sizes.
- Exporting a worksheet with an image cell that contains no image to LaTeX
  no longer crashes.
- An image's maximum width and height are now respected, too, if the image is
  shown smaller than its original size.
- MCP server: a malformed request no longer makes wxMaxima exit, and a long
  answer is no longer cut off if the client reads it slowly.
- Autosaving a worksheet as a temporary file writes it to a directory only you
  can read, no longer leaves empty files behind, and keeps the previous
  autosave if a new one fails.
- A worksheet file claiming to contain many variables to watch no longer
  freezes wxMaxima.
- Exporting a worksheet to HTML no longer lets names and image types from the
  worksheet's file end up as code in the web page.
- The LaTeX export writes plots as vector PDFs again. For plots that were
  loaded with a worksheet it asks first, as this runs their gnuplot commands.
- The HTML export and "Copy as HTML" use the fonts, font sizes and colors
  the worksheet's styles have in the configuration (GH #2840). The export
  looked for the fonts in the wrong place, so every page came out in the
  browser's own font. On computers that don't have a font the page falls
  back to a similar kind.

- A worksheet containing a control character, for example in text copied
  from a terminal, could not be saved as .wxmx: wxMaxima only reported
  "Produced invalid XML". Output containing one, such as that of
  `ascii(1)`, was replaced by an error message. Such characters now appear
  as "�", since a .wxmx file has no way to store them.
- With automatic line breaks switched on for code, very long code cells, like
  a pasted matrix with 100000 characters, no longer freeze wxMaxima for
  seconds each time they are opened or edited.
- Cells with many different names are displayed faster: looking for names that
  differ only in lookalike characters, like a Latin and a Greek "K", took a
  second for 1000 names, each time the cell had changed.
- Menu entries and wizards that did something else than they say, or sent
  Maxima a command it rejects:
  - "Compile function..." opened the wizard for the `''` operator.
  - "Find Minimum..." didn't load the `lbfgs` package and passed the
    variables and estimates as something else than lists.
  - The `quad_qagi()` wizard started with a finite interval, the
    `quad_qawo()` ones used an option Maxima doesn't know, and "Integrate..."
    failed numerically if the lower limit was minf.
  - "Define parameter type..." and "Save as lisp..." ignored their second
    field; replacing a part of a string or a regex match never asked for
    the replacement; "Tokenize...", "Create empty string...", "printf..."
    and "Is a digit?..." sent a wrong command.
  - The maximum width entered for an image was ignored.
  - "Never offer known answers" also inserted an empty code cell, and
    adding a watch from a code cell added it twice.
  - An empty field in the lower half of a symmetric matrix gave a syntax
    error instead of a zero.
  - .svgz and .bmp files were missing from the image file dialogs.
- Fixes to editing cells:
  - Typing after an undo no longer loses what was typed at the next undo,
    skips a step or lets "Redo" overwrite the new text.
  - Ctrl+Delete deletes the word after the cursor, not the one before it,
    can be undone and respects a selection. Ctrl+Backspace at the start of
    a cell no longer duplicates its text.
  - Page Up and Page Down inside a long cell move by one page instead of to
    its start or end.
  - "Comment selection" works for a selection made from right to left, too.
  - Tab selects the next `<template>` of a command even if it isn't right at
    the cursor.
- Fixes to "Find and Replace":
  - After the last match in a cell the search goes on with the matches
    before the place it started at, instead of saying there are none.
  - Searching upwards for a regular expression that can match nothing at
    all, like `x*`, no longer hangs wxMaxima.
  - Repeated searches for a regular expression no longer find the rest of
    the match they just found, or miss a match right at the cursor; `^` and
    `$` only match at the start and the end of a cell.
  - Pressing "Replace" when no match is selected no longer inserts the new
    text at the cursor.
- Right-clicking into selected text behind a tab, or in a cell with
  right-to-left text, no longer drops the selection before the context menu
  opens.
- A cell containing one of the less common plus or minus signs, such as the
  full-width ones, no longer freezes wxMaxima.
- A comment that ends in `\*/` now ends there, as it does in Maxima, instead
  of hiding the commands behind it from wxMaxima.
- Lisp mode: comments between Lisp forms, quoted forms like `'(a b)`, strings
  and `#'(lambda ...)` are sent to Maxima as the units they are.
- "Evaluate Cells Below" works from the top of the document, and "Evaluate
  Cells Above" doesn't evaluate the first cell if the cursor is in it.
- If evaluation is to go on after an error, it now does so after a statement
  with unmatched parentheses, too, and the output of the statements before it
  is kept.
- Deleting a folded section takes the cells in it out of the evaluation queue,
  and is refused while Maxima works on one of them.
- Converting a folded heading into another cell type, moving it in or out in
  the table of contents or merging it with other cells no longer deletes the
  cells folded away below it, and the headings among them move along.
- Undo no longer skips a step, or crashes, after an action that has changed
  nothing, and Redo no longer crashes after typing something in between.
- Deleting or inserting cells ends what can be redone. Redoing an older step
  after that could make cells vanish.
- Pasting cells while others are selected replaces these. The pasted cells got
  lost if the cursor was in one of the selected ones. A paste into an empty
  worksheet can be undone and marks the worksheet as changed.
- Merging cells can be undone, and does nothing if only one cell or a part of
  the output is selected or Maxima is working on one of the cells.
- Dragging a section in the table of contents while Maxima works on one of its
  cells no longer duplicates it.
- The status bar tells an image's height, not its width twice.
- Saving a .wxm file that only succeeds on the second try is no longer reported
  as a failure.
- Autocompletion no longer offers units behind unbalanced parentheses.
- The Statistics menu's histogram, `wxhistogram()`, `wxboxplot()` and their
  siblings no longer need `load(descriptive)` first.
- `wxdraw_list()` shows its plots again instead of broken images.
- The operands of user-defined infix and prefix operators get parentheses
  where the operator's right binding power needs them, `nofix()` operators are
  no longer shown as `name()`, and `Alpha_1` is no longer shown as a lowercase
  alpha.
- Displaying a quoted loop like `'(for i:1 unless done do ...)` no longer ends
  in a Lisp error.
- With `derivabbrev:true` the copied text of a derivative names every variable
  with its order, and strings in it no longer break the output.
- `table_form(..., transpose=true)` no longer adds empty rows or fails if the
  table isn't square.
- `wxanimate_from_imgfiles()` honours `wxanimate_autoplay`, which it inverted,
  and copes with file names containing a `&`.
- **The settings of the Find and Replace dialog are kept.** Direction, regex
  search and where to search were overwritten when wxMaxima closed, by what
  they had been when it was started. An invalid regular expression is now
  marked as soon as "Regex" is selected, not only after the next keystroke.
- Out of the box, the output of a command was cut off after 600 instead of
  5000 parts, although "If not extremely long" was selected.
- An invalid label setting in the configuration file is corrected, and on
  Windows and macOS wxMaxima no longer crashes on resetting the configuration
  if no program is registered for HTML files.
- Limits (`'limit(f(x),x,0)`) are drawn again: since 26.06 there was only an
  empty space in their place.
- A definite integral that is too wide for the window shows its limits again
  when it is written in one line, and an indefinite one no longer shows two
  empty ones.
- Copying output that is broken into lines as text or for Octave/Matlab gives
  each part once. Some parts were missing (fractions, roots, lists, ...),
  others were there twice (sums, integrals, limits). Sums without an upper
  limit are copied as `lsum`, not `llsum`, one-sided limits with their
  direction, and "Copy for Octave/Matlab" no longer crashes on functions
  that bring a text of their own.
- Better formula export: limits have their "lim" in Word, sums keep the
  parentheses around the summand and binomials have no fraction bar, but
  parentheses, in Word and MathML; matrices keep their kind of brackets in
  LaTeX, intervals with an infinite end their outward bracket, and
  derivatives use the partial d in LaTeX if that is configured.
- Copied and printed output looks like the original: sums and binomials got
  parentheses they didn't have, and tensors lost the order of their indices.
- The plot wizards, opened on an existing command, only read the first letter of
  the function in "plot2d(sin(x),[x,-5,5])" and cut functions of more than one
  argument, like "plot3d(f(x,y),...)", off at the comma. "Plot 3D" also turned
  such a function into a list, and adding a parametric curve to other
  functions gave a command Maxima rejects.
- The environment variables for Maxima in the configuration dialog take
  effect even if a variable of the same name already was set when wxMaxima
  was started; its old value used to win.
- Appending cells to a worksheet whose last section is folded no longer hides
  them in that section.
- The entries of the last submenu of Help > Demos work.
- Text cells in the built-in tutorials, and headings in a .mac file, keep
  their blank lines.
- Messages gnuplot or Maxima write to stderr no longer lose their last
  character, and several harmless ones in a row aren't taken for an error
  that stops the evaluation.
- The plot wizards accept quotes and backslashes in axis labels, file names
  and gnuplot commands.
- The status bar's tool tip shows how much of the CPU Maxima uses on Linux
  again, and MS Windows' value takes the number of CPUs into account.
- "Check for Updates" no longer shows its answer several times when it is
  used repeatedly.
- Sidebars: "Previous Command" and "Next Command" were swapped, so the
  former never got past the newest command, and the history showed commands
  twice after its filter changed. A filter that isn't a valid regex is marked
  again, and switching between regex and text search filters anew. With a
  filter or a depth limit, a right-click in the table of contents worked on
  the wrong chapter and dragging one failed with an error. The variables
  sidebar offers the list of labels, is readable in dark mode, and can no longer
  lose its empty row. Symbols added to a symbols sidebar can be scrolled to.
  An image that is replaced gets a new thumbnail. Clearing the AI chat while
  an answer is on its way no longer breaks the next conversation.
- Autocompletion: functions defined in the worksheet are offered with their
  arguments again instead of a text full of backslashes, and symbols that
  arrive while the list is being sorted no longer get lost.
- The worksheet's context menu no longer lists the commands evaluating a
  chapter twice, and "Hide cell brackets" has its check mark the right way
  round.
- The diff viewer finds cells by their UUID again, its context menu's "Copy
  as Typst" and "Copy position (UUID)" work, it marks cells whose image,
  attached file or type differs, and an unchanged cell is no longer paired
  with a similar new one next to it. On Windows, scrolling by lines or pages
  no longer sends the other files' view back to the top.
- Configuration dialog: importing settings from a file works again. It used to
  replace every imported setting by "0" or "1". Imported settings are now stored
  only on "OK".
- Configuration dialog: "Display all digits" is no longer shown (and stored) as
  "Maximum number of digits" when the dialog is opened again.
- Configuration dialog: deleting an environment variable no longer deletes others
  as well if the context menu had been opened before, the menu now also works in
  the "Value" column, and changing the language says that a restart is needed.
- AI settings: "Fetch models" sends the user name of a provider that needs one,
  and its answer no longer ends up in another provider's settings.
- Pasting LaTeX and MathML: products and powers of matrices use Maxima's "."
  and "^^" instead of working element by element, `\alpha(x+1)` is a product and
  not a function call, `f^{(4)}(x)` is a derivative and not a power, and
  `\mathrm{sin}\,x` is understood. A decimal comma written as `3{,}14` is refused
  instead of becoming a list.
- Pasting a list from Google Docs or Word no longer puts each bullet on a line
  of its own.
- Clicking on a topic of a list of help topics did nothing if that list was the
  first thing the help sidebar showed, and Ctrl+F in the help page didn't put
  the cursor into the search field.
- Adding a character to the symbols sidebar from the Unicode sidebar's context
  menu added it several times after several right-clicks, and the Unicode
  sidebar's search only found names typed in lower case. Characters beyond
  U+FFFF (many mathematical letters, for example) now work there on Windows, too.
- The draw sidebar's "Contour" button stayed greyed out after the cursor had
  been in a 2D plot command.
- Output copied as RTF, for example into Word or LibreOffice, had every symbol of
  a formula in a paragraph of its own, or lacked its first symbol.
- Security: opening a prepared .wxmx file could run arbitrary code, without
  anything being evaluated. The names of the variables the file watches went
  to Maxima without their quotes being escaped, and so did the name of the
  file and its folder.

- A selection in text Maxima printed (for example the progress messages of
  `lsquares_estimates_approximate()`) is highlighted again. Such text named
  the worksheet's first cell as the cell it belonged to, so its highlight
  was only drawn while that cell was on screen; copying it always worked.
- A cell with many statements is evaluated about ten times faster again:
  each statement took ~116 ms even when Maxima answered at once, so ten
  `x;` appeared one by one over more than a second (GH #2828). A command
  waited up to 70 ms for the thread that talks to Maxima to look for it,
  and Maxima's prompt waited 40 ms (Linux; up to 200 ms on MS Windows) for
  a TCP acknowledgement. Now ~10 ms per statement.
- With the appearance set to "Follow system", the worksheet now switches
  between its light and dark colours when the system's appearance changes
  while wxMaxima is running. Only the menus and dialogs used to follow
  until wxMaxima was restarted (GH #2826).
- The LaTeX export keeps the indentation of code cells (GH #2817). TeX
  dropped the spaces at the start of every line but the first, and tabs
  were dropped altogether; tabs now indent to the next tab stop, as on
  screen.
- The weekly screenshot workflow no longer proposes copies of an English
  animation as translated ones, compares animations frame by frame instead
  of by their last frame only, and keeps what it made as an artifact. While
  an animation is recorded, Maxima's answer to a key is held back until that
  key's frame is taken, so the frame no longer depends on Maxima's speed.
- Test suite: the tests that load Maxima's draw package and the lualatex
  tests no longer fail at random on a parallel `ctest -j` run, such as a
  Debian package build (GH #2806, #2807, #2808). Each draw test compiled
  draw anew (up to 300 s on GCL 2.7), and every lualatex test built
  LuaTeX's font database at the same time as the others. Both are now
  built once, before the tests that need them.
- Pasting cells while the cursor is in a code cell no longer scrolls the
  pasted cells out of sight, showing only the end of the output above them.
  Bringing a cursor below the window into view now scrolls it to the
  window's bottom edge instead of its top, which also makes moving the
  horizontal cursor down past the window scroll a line, not a screenful.
- 32-bit builds no longer freeze as soon as something is selected while a
  code cell is on screen: the search for text equal to the selection, which
  gets a pale highlight, never ended there.
- Dismissing word completion (Ctrl+Tab, Ctrl+Space, Ctrl+K) with Escape,
  or asking for it where nothing matches, left the word selected, so the
  next key replaced the whole word: Backspace deleted it instead of its
  last letter. `EditorCell::ClearSelection()` never cleared anything.
- Scalable (SVG) plots are off by default again: the SVG renderer refuses
  to draw some plots at all. They can be switched on in the configuration
  dialog ("Create scalable plots") or for the current session by the new
  check box "Plot → Scalable plots", which sets `wxplot_usesvg`. The
  setting is stored under a new name, so the default that 26.10 to 26.12
  wrote into every configuration doesn't count as a choice.
- LaTeX export: a line of a code cell that starts with "[", such as the
  parallel assignment `[x,y]:[0,1]`, no longer stops LaTeX with "Missing
  number" (GH #2785).
- A command-line run (`--batch`, `--export`) tells its caller on stderr why
  it stopped: the cell a Maxima error happened in and Maxima's message, a
  question nobody can answer, a file that couldn't be opened or exported.
  Before, this was only in the log window. On Windows this needs
  `wxmaxima-cli.exe`. `--help` and the manual now say that after an error a
  `--batch` run stays open unless `--exit-on-error` is given, and that a
  relative `--export` file name is relative to the current directory.
- A `.mac` export (File → Save As, or `--export=file.mac`) writes the
  Unicode operators wxMaxima accepts in code (≥, ≤, ≠, ·, −, ², ½, ...) the
  way plain Maxima reads them (>=, <=, #, \*, -, ^2, (1/2)), so that
  `batch()` can run the file. Strings and comments are left alone.
- Windows: closing wxMaxima shortly after it showed a desktop notification
  ("Maxima has finished calculating.") could leave an invisible
  wxmaxima.exe running until the notification timed out, which on an
  unattended machine is never. That also hung about every second Windows
  CI run of the batch tests. `--batch` runs no longer show notifications
  at all.
- Copied code cells no longer bring their plots and animations along when
  pasted back into wxMaxima: like a formula, a plot shows what Maxima
  answered where the cell was evaluated, and evaluating the pasted cell
  draws it anew. A copied image cell still brings its image. Other programs
  (RTF, bitmap, SVG, ...) still get the results.

## New

- A matrix used as a table -- numbers, names and long strings -- that is too
  wide for the window or the page now wraps its long strings, the way a web
  browser lays out a table: every column gets at least its longest word, and
  the rest of the room goes to the columns with the most text. Only if even
  that doesn't fit are columns left out, scrolled or (on paper) shrunk as
  before. Copying, saving and exporting still give the unbroken strings.
  `wx_matrix(..., wrap=false)` keeps one matrix's strings on one line.

- Worksheets in version control: `wxmaxima --print-wxm sheet.wxmx` prints a
  worksheet as .wxm text, and `wxmaxima --textdiff a.wxmx b.wxmx` prints a
  unified diff of two worksheets. Neither needs a display or starts Maxima,
  so git can show what changed in a .wxmx file as text (`git config
  diff.wxmx.textconv "wxmaxima --print-wxm"`). The manual's new section
  "Worksheets in version control" covers git, Mercurial and TortoiseSVN.
  `--export` also writes .wxm and .wxmx files now, and
  `wxmaxima --export=sheet.wxmx sheet.wxm` turns a .wxm into a .wxmx without
  a display and without starting Maxima.
- Advice for AI assistants on writing good Maxima: keep the numeric inputs in
  a list of equations, derive with equations, and put the numbers in with
  `subst()` only as the last step, so the worksheet shows how its results
  come about (and why not `ev()`), plus Maxima's syntax traps, plotting into
  the worksheet and the .wxm format. `wxmaxima --print-skill` prints it as an
  agent skill file and needs no display; the MCP server offers it as the tool
  `maxima_style_guide` and points to it when a client connects, and the AI
  chat sidebar hands it to the AI with every question. Its Maxima examples
  are run in a real Maxima by the test suite.
- Copying a scalable (SVG) plot now offers the original SVG on the
  clipboard, next to the bitmap, so programs that take vector graphics get
  the plot that scales.
- Text cells, titles and headings can have colored text: the new "Text
  color" toolbar button colors the selection (or what is typed next); its
  arrow chooses a preset color, any other color, or "Automatic" (the color
  of the cell's style, which follows dark mode). The color is saved in the
  .wxmx file and copied along with the text, also to other programs as RTF
  and HTML; colors in HTML pasted from other programs are kept, except
  black, which nearly every program marks all its text with. Older versions
  show the text in its normal color.
- Every menu entry can be given a keyboard shortcut of one's own, or have
  its shortcut taken away, in the new "Keyboard shortcuts" tab of the
  configuration dialog -- "Merge Cells" and "Divide Cell", for example,
  which have none by default (GH #490). The menus show the chosen
  shortcuts, and a shortcut the user chose wins over a default one.
- A right-click on an entry of the "Attachments and Plots" sidebar (or the
  menu key) opens a context menu: a plot or image can be copied, saved or
  shown enlarged, an animation copied as an animation, and for every entry
  its file name (when known), the full path of the file an image was loaded
  from (only if the worksheet is set to save image file names) and its
  position in the worksheet (UUID) can be copied.
- The "Attachments and Plots" sidebar labels a plot with the name of the
  file it was drawn into, when draw()'s `file_name` named one (and an image
  shown with show_image() or inserted from a file with its file name). The
  thumbnails now fill the sidebar's width, in several columns if it is wide;
  docked above or below the worksheet it shows the attachments beside a row
  of thumbnails as tall as fits. Such a plot can now also be reloaded from
  its file with "Reload Image".
- "Save Animation..." in an animation's right-click menu can save it as an
  animated PNG (APNG), which is now the default. Unlike a GIF it keeps every
  colour and partial transparency; every current browser plays it, and a
  program that doesn't know APNG shows the frame that was displayed. GIF is
  still offered.
- The HTML export and "Copy as HTML" write animations as animated PNGs
  instead of GIFs, so they keep their colours and transparency.
- A sidebar "Attachments and Plots" (View → Sidebars) lists the files
  attached to the worksheet and shows thumbnails of its plots and images.
  Clicking an entry jumps to it (unfolding a folded section if needed),
  double-clicking opens the file or shows the plot enlarged. It costs
  nothing while it is closed: it then doesn't even look at the worksheet.
- The Windows builds speak the user's language again: their build machine
  lacked gettext, so 26.12.1 and earlier Windows releases contained no
  translations at all (GH discussion #2784).
- The window a double-click on a plot opens can fit the plot to its width or
  its height instead of showing all of it, so a plot much wider than high can
  be read by scrolling sideways (the mouse wheel then scrolls sideways, too).
  Its status bar says how much the plot is enlarged and, if that is a lot,
  why it may not show more detail: a bitmap plot only gets blurrier, and an
  SVG plot's curves still consist of the points Maxima computed (`nticks`,
  `adapt_depth`).
- An animated PNG (APNG) that is inserted as an image or dropped onto the
  worksheet becomes an animation, as an animated GIF already did; wxWidgets
  alone only showed one of its frames. The reader understands the APNG
  frame offsets, blending and disposal, palette images and transparency.

# 26.12.1

This release is mostly about safety and about the LaTeX export, and again
was developed with substantial help from the AI assistant **Claude**. A
worksheet from someone else can no longer make wxMaxima run programs or
overwrite files, the MCP server needs a password, and the builds are
hardened. The LaTeX export now compiles with every common TeX engine and is
tested against them. Files of any kind can be attached to a worksheet,
plots can be viewed enlarged, wxMaxima starts faster and shows large
outputs much faster, and the French translation is up to date again.

## Security

- A worksheet can no longer make wxMaxima run programs or write files: the
  gnuplot commands it brings along with its plots aren't trusted ("Pop out
  interactively" on a plot loaded from a file asks first), its gnuplot
  file names are no longer used as paths (the files are written under fresh
  names into a directory only the user can enter), and an animation's
  `gifFile` attribute, which could overwrite any file with a gif, is only
  honoured in Maxima's own output.
- wxMaxima runs the gnuplot Maxima names (to ask for its terminals, for
  "Pop out interactively", in Help > Troubleshooting) without asking only if
  it is called like gnuplot (`gnuplot`, `wgnuplot`, `gnuplot-qt`, ...).
  Another program has to be allowed once.
- A bare program name, such as the default `maxima` on Linux, is no longer
  looked for in the current directory first. Looking next to the wxMaxima
  executable works now. On Windows the current directory is no longer
  searched for DLLs or programs either.
- The MCP server (off by default) needs a password that is new every time
  wxMaxima starts; the configuration dialog shows the text to paste into
  the AI tool. It also rejected web pages from hosts like
  `localhost.attacker.example` only by the start of their name.
- Pasting or opening a formula nested a few thousand levels deep crashed
  wxMaxima; such formulas are now refused with a message.
- On Windows and macOS the translations and the HTML manual are compiled
  into wxMaxima (`-DWXM_EMBED_TRANSLATIONS=ON`, `-DWXM_EMBED_HELP=ON`
  elsewhere), so they can't go missing or be replaced by whoever can write
  where wxMaxima searches. The manual is unpacked into a directory only the
  user can read.
- On Linux and the BSDs wxMaxima is built with exploit mitigations (stack
  protector, `_FORTIFY_SOURCE=3`, full RELRO, ...), unless
  `-DWXM_HARDENING=OFF` is given.

## LaTeX export

- A fraction, root, list or long number too wide for a page is exported in
  its linear form, and a long equation is broken into several lines (a
  `multline*`), where wxMaxima would break it on a page about 30 em wide.
  The export no longer depends on the window's width: a wrapped fraction or
  root used to produce LaTeX (and Typst) that didn't compile. Long text
  output is wrapped, too.
- Plots gnuplot can redraw are also written as vector PDFs, so they stay
  sharp; SVG, GIF and WebP images are written as PNG, which TeX engines can
  include. A document with plots compiles with `latex` + dvipdfmx, too.
- Fixed documents that didn't compile: `box()` (#2709), `{`, `}`, `#`,
  `^` and `~` in text cells and headings, symbols from the symbols sidebar,
  fractions nested more than 8 deep, and the box-drawing characters Maxima
  5.49 uses for 2-D output. With LuaLaTeX and XeLaTeX, letters and signs
  Latin Modern lacks (Cyrillic, arrows, ...) come from a fallback font
  instead of going missing.
- The export is compiled with pdflatex, lualatex, xelatex and latex from
  several TeX Live versions, weekly and on pull requests that change it.
- New command-line option `--export=<file>`: exports the opened worksheet
  to HTML, LaTeX, Typst, PDF or a Maxima batch file and exits; with
  `--batch` or `--eval` it is evaluated first.

## New

- Cell > Attach File... attaches a file of any kind (a PDF, a spreadsheet,
  measured data, ...) to the worksheet. It is saved inside the .wxmx, opens
  with a double-click and can have a caption. A file dropped onto the
  worksheet is attached where it was dropped, unless it is a worksheet or an
  image; Ctrl (Cmd on macOS) attaches those too. Older versions show a note
  instead and warn that the worksheet comes from a newer version.
- Double-clicking a plot, an image or an animation opens it in a window of
  its own, as large as that window (F11: full screen); SVG plots are
  rendered anew at that size. Also in the context menu as "Show Enlarged".
- The AI chat sidebar can use Hetzner's EU-hosted Inference API.
- The manual can show animations, recorded by wxMaxima like its
  screenshots; the first one shows a command being typed and evaluated
  (#278).

## Speed

- Large outputs appear much faster: laying out the output of
  expand((x+y+z)^15) takes about a twentieth of the time it did, and
  building its cells from what Maxima sends about half. Text is measured
  once per font instead of once per cell (and survives resizing the
  window), a long line no longer takes time proportional to the square of
  its length, and the cells only the one-line form of a power, root, sum,
  ... needs are made only when that form is first needed.
- Faster start: the Greek and symbols sidebars' check of which characters
  the fonts can show is about ten times faster, and its result is saved
  again. The log window lists how long each step of the start-up took.

## Translations

- The French translation of the interface and the manual was updated for
  the current version (Michel Gosse).

## Fixes

- Opening or evaluating a worksheet with several SVG plots could crash
  wxMaxima at random (seen with GTK 4).
- A log message containing a "%", such as a file name, could crash
  wxMaxima.
- Help in the browser no longer crashes on a system without a program
  registered for `.html` files.
- Windows: the first start after an install or update no longer shows a
  message box about the .wxmx file association; with `--batch` it waited
  forever for a click.
- A `--batch` run whose file couldn't be opened no longer hangs if Maxima
  writes a warning to stderr while starting (#2727).
- Asking gnuplot for its terminals failed if its path contained a blank,
  as in `C:\Program Files`.
- An image that can't be loaded or inserted says why again.
- With wxWidgets 3.3.4 on Linux, copied non-ASCII text reached programs
  asking for the old `STRING` format empty in the "C" locale (#2748).
- Installing creates the `wxmaxima-en.html`/`.pdf`/`.epub` links only next
  to a manual that was built, also with `cmake --install --prefix`. The
  source tarball no longer contains a Python byte-code cache (#2715).

## Binary packages

- Many binary packages of wxMaxima now build with wxWidgets 3.4.0.

# 26.12.0

This release is about getting worksheets out of wxMaxima, and again was
developed with substantial help from the AI assistant **Claude**.
Worksheets can be exported to tagged, accessible PDF and to Typst; page
settings can be stored in the document, and a page view shows on screen
where printing will break lines and pages. LaTeX and MathML formulas can be
pasted as Maxima commands. wxMaxima stays responsive while a command floods
it with output, the manual is translated into many more languages, and
there are many smaller fixes.

## PDF, printing and page layout

- New: File > Export can write a PDF, and `wxworksheettopdf("file.pdf")`
  does the same from a batch file or a Maxima program. Unlike printing to
  PDF, the text stays text in the worksheet's own fonts, embedded in the
  file; characters those fonts lack (Greek letters, maths symbols) are taken
  from another installed font, as on screen. The PDF is tagged for screen
  readers (headings, paragraphs, code, figures and formulas, each formula
  with its linear form as alternate text and its MathML attached), and the
  headings become its bookmarks. It is made with wxPdfDocument, whose
  sources come with wxMaxima's (`thirdparty/wxpdfdoc`);
  `-DWXM_USE_WXPDFDOC=OFF` builds without it.
- New: on macOS and Linux, copied cells and output are also offered as a
  PDF, which is how macOS programs (Keynote, Pages, Preview, ...) take
  vector graphics.
- Page settings (discussion #2688): the configuration dialog's "Printout
  settings" tab is now "Page settings", with default settings and ones saved
  in the document's .wxmx (also under Edit > Page Settings...): paper size,
  orientation, margins and print scale. Printing and the PDF export use
  them; `wxworksheettopdf()`'s `paper` and `landscape` options still
  override them.
- New: View > Page View shows the worksheet as wide as the printed page,
  lays matrices and images out as on paper, marks each page break with a
  dashed line and shades the area beyond the page. The page view, the print
  preview, printing and the PDF export all measure text as a 600 dpi printer
  does ("Measure text for" in the page settings), so they break lines and
  pages in the same places.
- Printing took the margins as printer pixels, not millimetres: on a 600 dpi
  printer a 10 mm margin was less than half a millimetre wide. Images on
  paper now have the size they have on screen, compared to the text, instead
  of being stretched to the page width. A matrix shown in full that is too
  wide for the page is shrunk (to at most 60%) or split into blocks of
  columns; one taller than a page continues on the next page between two
  rows. Pages break like the PDF export's: a heading is no longer left alone
  at the bottom of a page, and what follows a page break cell is printed.
- Printing computed its scale with an integer division, which rounded the
  printer's resolution down to a multiple of 96 dpi.

## Export, copy and paste

- New: worksheets can be exported to Typst (`.typ`) via File > Export, and
  "Copy as Typst" copies a selection as Typst markup (#2687).
- New: **Edit > Paste LaTeX/MathML as Maxima Code** converts a formula from
  the clipboard into a Maxima command (#932, #760): `\frac{d}{dx}\sin 2x`
  becomes `diff(sin(2*x),x)`, `\int_0^1 x^2\,dx` becomes
  `integrate(x^2,x,0,1)`. Anything without a single meaning, such as `\pm`,
  is reported instead of guessed. MathML pasted into a code cell is
  converted, too, and **Copy as MathML** now carries the Maxima command, so
  pasting it back gives exactly the original command.
- LaTeX export and "Copy as LaTeX" produce much leaner markup (`x^2`
  instead of `{{x}^{2}}`, `\sin(x)` instead of `\sin{(x)}`, no `\mathop{}`
  around ordinary operators, no `\mbox{}` padding). Fixed along the way: an
  output label showed as "% o1", a set `{1}` lost its braces, `%xi` became
  the nonexistent `\ui`, and strings lost their spaces inside an equation;
  a string containing `#` or `\` no longer breaks the document (#2708).
- Copying entries of a matrix puts them on the clipboard as an RTF table
  (#959), so a spreadsheet or word processor pastes them into a table's
  cells, if every entry is text or a number.
- A copy of whole cells as an image (bitmap, SVG, EMF) no longer cuts off
  the end of the widest line. Copying an animation as RTF wrote the image
  into memory that had already been freed.
- A mouse drag in text Maxima printed (an error message, a warning, print()
  output, a string) now selects characters instead of whole cells (#825).
- A .wxm file can be loaded by Maxima's `batch()` again whatever its text
  cells contain, and old wxMaxima versions show the text as it is (#1907).
  Since 26.09 a `/*` or `*/` in a text cell was written with HTML entities,
  which also turned every `&` into `&amp;`; now an invisible word joiner
  (U+2060) goes between the `*` and the `/`. Files from 26.09 and 26.10 are
  still read correctly. Known answers to Maxima's questions are now saved
  inside a comment, too: `batch()` read them as code before.

## Working with Maxima

- A command that prints faster than wxMaxima can display the output, such
  as `for i thru i+1 do disp(i)`, no longer freezes wxMaxima (#2594). The
  output scrolls by while it arrives, the window keeps reacting and Ctrl+G
  stops the command; output Maxima had already sent when it was interrupted
  is skipped, with a note saying how much.
- "Forget known answers" in a code cell's context menu and in the Cell menu
  drops the answers wxMaxima remembers for Maxima's questions (#1018), so a
  worksheet can be run from scratch.
- A menu or toolbar command that works on the selection (Simplify, Factor,
  Plot, ...) no longer fails when the selection ends in `;` or `$` (#244).
- Questions like "Is n equal to m?" no longer end in a Lisp error with
  current Maxima from git (#2659), and wxdraw plots work with Maxima 5.49
  on GCL (Ubuntu 26.04's Maxima). wxMaxima is now tested daily against
  Maxima's development version, and `test/MaximaContract.cmake` lists what
  it assumes about Maxima beyond its documented interface.
- Opening a file wxMaxima doesn't know, from the command line, with "Open
  with" or from the Finder, is refused with one message instead of starting
  a window and a Maxima for each file (opening wxmaxima.exe with its DLLs
  used to start dozens). Lisp and Maxima packages and demos still run, but
  only after asking.
- File names wxMaxima hands to Maxima (`load`, `batch`, `demo`, CSV import
  and export, the search path) are escaped: a double quote in a file name
  could end Maxima's string early and run a command, and Windows paths lost
  their backslashes. The CSV wizards remember the field separator again.
- On macOS, wxMaxima looks for Maxima and gnuplot in its own installation
  prefix first, then in Homebrew's (including `/opt/homebrew`) and MacPorts'
  (#1347); the `OSX_MACPORTS_PREFIX`/`OSX_MACPORTS_PREFER` macros are gone.
- The AI chat sidebar retries a request the provider answered with "too
  many requests" or a temporary server error, instead of failing at once.

## Display and editing

- A matrix power `A^^n` is now shown as A^⟨n⟩, as in Maxima's own display
  (#1005); it used to look exactly like the elementwise power `A^n`.
- With `derivabbrev:true`, a derivative inside a product or after a minus
  sign is no longer put in parentheses (#640).
- Typing `/*` into a code cell inserts the matching `*/` (#1641), following
  the "Auto-insert closing parenthesis" option.
- Any symbol can get a keyboard shortcut that types it (#2578): right-click
  its button in the Greek or Symbols sidebar, or use the new table in the
  configuration dialog's "Options" tab. A letter with combining accents,
  like t̄, is now one symbol with one button (#2296).
- Ctrl+Z undoes the worksheet's last change even while the cursor sits in a
  cell that wasn't edited, so changing a cell's type can be undone. Undoing
  a change that altered a code cell's number of lines gives it the right
  height again.
- The keyboard shortcuts that turn the current cell into another type
  (Ctrl+Shift+Esc, Ctrl+Shift+1 to 7) and "Factor Expression" and "Find
  Root..." in the right-click menu did nothing; they work now.
- ESC no longer sometimes offers nothing for a whole session, depending on
  how fast Maxima started.
- Every maths cell needs 88 bytes less memory, which helps with huge
  results (#804).
- The help sidebar no longer opens empty at startup, and it can be resized
  again when docked at the top or bottom (#2711). The language chooser lists
  every language under its own name and is sorted (#849).
- The configuration dialog's AI tab separates the AI chat providers from
  the MCP server and explains what the latter makes readable; it stays
  available without a secret store.
- Fixed: an occasional "int overflow in wxConfig::Read" abort at startup;
  an "id should first be reserved" assertion on macOS after closing a window
  (#2660); a missing-output placeholder that was never drawn; labels showing
  the wrong text after a settings change; a race that could crash wxMaxima
  when Maxima was restarted right after startup.

## Wizards

- Matrix > Classic matrix operations (invert, determinant, eigenvalues, ...)
  ask which matrix to use, pre-filled with the selection, instead of
  sending the command at once (#647).
- Most menu wizards are now described in one table that a test checks
  entry by entry. Fixed with it: "Dito, and evaluate the result" in Calculus
  > Change Variable did nothing; the Cauchy principal value wizard passed
  `quad_qawc()` its arguments in the wrong places; the `quad_qawo()` cos()
  wizard left a `#10#` in the command; three string conversion menu entries
  ran their neighbour's command; the "Divide Polynomials" wizard was titled
  "GCD". More wizards start with the selection instead of `%`, and the
  right-click menu's "Solve", "Substitute" and "Differentiate" use the menus'
  wizards (its own "Substitute" produced a wrong command for several
  substitutions).

## Translations and documentation

- A complete Swedish translation of the interface and the manual. The
  manual is now largely translated into Arabic, Catalan, Chinese
  (simplified and traditional), Czech, Danish, Finnish, Galician, German,
  Greek, Hebrew, Hungarian, Italian, Japanese, Norwegian Bokmål, Polish,
  Portuguese (Brazil), Russian, Spanish, Turkish and Ukrainian.
- Several manuals show screenshots of a wxMaxima in their own language; the
  manual's screenshots are now made by wxMaxima itself
  (`--screenshot=<file>`, `ninja screenshots`). The new `--language=<lang>`
  option runs one session in another UI language.
- Thirteen texts marked for translation could never be translated, and
  several wizard texts weren't marked at all.
- wxMaxima no longer stops at startup with a dialog when the UI language's
  wxWidgets translation isn't installed.

## Building and packaging

- Building no longer changes any file in the source tree: the translated
  manuals are made in the build directory, and a weekly CI job refreshes the
  translation files. `WXM_PO4A_UPDATE_MANUAL_PO_POT_FILES` is gone.
- Configuring ends with a summary of the optional features (help sidebar,
  AI chat, scalable plots, right-to-left text, PDF export) saying why each
  missing one is missing. Help > Troubleshooting covers the same features,
  including which SVG renderer the loaded wxWidgets really uses.
- Shell completions for bash, zsh and fish are installed. They, the man
  page and `--help` are made from one table of options; `wxmxdiff` compares
  the two files given again.
- Languages whose manual is barely translated no longer install a copy of
  the English manual (2.5 MB saved). The snap is only built for amd64 and
  arm64.
- Help > About names wxWidgets and wxPdfDocument, and the third-party
  notices include wxPdfDocument's licence.
- clang-tidy, clang's static analyzer, Coverity, Flawfinder and a
  command-line fuzzer found a number of the bugs listed above; CI now keeps
  their checks clean. CI compiles through ccache.

# 26.10.0

This release is about making wxMaxima nicer to use, and again was developed
with substantial help from the AI assistant **Claude**. Text cells get bold,
italic, superscripts and more, which survive copy and paste; long numbers
are shown in digit groups; an error is marked in the code cell where it
happened; long messages wrap to fit the window; the toolbar can be
rearranged; and the configuration dialog previews its settings. Plus a
security fix for the connection to Maxima, and many smaller fixes.

## Text cells

- Text cells, titles and section headings can contain bold, italic,
  underlined, struck-through, superscript and subscript text, set using new
  toolbar buttons (#492). A line gets taller if something in it needs the
  room, an emoji for example. The formatting is saved in .wxmx files in a
  way older versions of wxMaxima can still read.
- The formatting survives copy and paste: within wxMaxima, into word
  processors, mail programs and web editors (as RTF and HTML), and from
  them into a text cell (#2475). RTF export keeps it, too.
- Web addresses in code cells' comments are links now, as they already
  were in text cells.
- Selecting text in a text cell that wraps over several lines no longer
  makes the selection's ends jump between lines (#2477).
- ESC, a hexadecimal number and ESC enter that Unicode character again, as
  the manual says (#2561): the list of symbols closed as soon as the number
  matched no symbol's name. The list now shows the character the number
  stands for and its Unicode name next to the names, and each name next to
  its symbol. A leading `0` or `u+` marks a number that also begins a name.

## Code cells and evaluation

- When Maxima reports an error, the statement that failed gets a light red
  background, and for a syntax error the place Maxima stopped at a stronger
  one, with the cursor there (#289). The statement being evaluated right
  now gets a faint yellow background. All three colours can be changed in
  the "Style" tab.
- Long numbers in output and in code cells are shown in groups of digits,
  2111230496 as 2 111 230 496 (#192). Only the display changes: copying,
  saving, exporting and what is sent to Maxima contain no gaps. This can be
  changed in the "Worksheet" tab.
- Long warnings, error messages, status messages and printf() output wrap
  to fit the window, without tearing numbers or web addresses apart.
- A hidden multiplication sign is drawn where output is broken into lines,
  and the line is broken after it wherever possible (#2263). A power in
  linear form no longer reads "x^ 12".
- A click on the right half of a line's last character puts the cursor at
  the end of the line.
- Pasting into a cell scrolls it into view. On Linux a middle-click pastes
  the last selected text, not the Ctrl+C clipboard (#794).
- The part of the worksheet you are reading no longer jumps while cells
  above it are evaluated again or output arrives above the cursor, and
  output that changes out of sight no longer makes the window flicker.
- The worksheet no longer scrolls a whole screen past its last cell.

## Copy and paste

- Cells copied and pasted inside wxMaxima keep their text formatting,
  plots and images, but leave Maxima's answers behind: what Maxima answered
  where they were evaluated isn't necessarily what it answers where they
  are pasted (#2474). Pasting into other programs still includes the
  results.
- Copying is fast even for large selections: every clipboard format is
  still offered, but each is only drawn when a program pastes it (#2030).
  The list of formats to copy and the bitmap size limit are gone from the
  configuration dialog. What was copied stays on the clipboard when the
  window is closed.
- Copying part of an output also offers it as SVG and, on Windows, as an
  enhanced metafile (#2472).
- The right-click menu is shorter: the "Copy as ..." formats moved into a
  "Copy in Another Format" submenu.

## Plots and images

- Plots are made as SVG where wxWidgets renders SVG with text (LunaSVG,
  which the Windows builds now have): they stay sharp at any zoom factor
  and in print. SVG images in .wxm files and copied SVG images are shown
  instead of "Cannot render the image" (#2087).
- New variable `wxplot_scale` shows the wx* plots and animations larger or
  smaller than they would otherwise be, text included, e.g.
  `wxdraw2d(...),wxplot_scale=2$`. `wxplot_scale:'native` shows a plot at
  the size `wxplot_size` asks for instead of shrinking it to fit the window.
- On a dark worksheet images are drawn on a white backdrop by default, so
  black line art stays visible. GIF and XPM images keep their transparency
  (#2227).
- `wximplicit_plot()` loads the package it needs, and wxMaxima explains how
  to fix a Maxima temp directory whose name contains a quote, where draw
  cannot plot (#1106).
- Scrolling over an animation with a touchpad no longer flicks through a
  frame per tiny movement.

## Matrices

- `wx_matrix(M, banding=true|false|auto)` chooses whether rows and columns
  are shaded, and autocompletion offers `wx_matrix()` with a template.
- A matrix with scrollbars of its own scrolls with the mouse wheel while it
  is selected (#2479), scrolls in the exported HTML, too, and no longer
  loses a fraction at the start of a partly scrolled-away entry.
- Shift+Up/Down with a cell's output selected selects whole cells starting
  there, not from the top of the worksheet.

## Help

- One setting decides whether help is shown in the sidebar or a browser,
  and F1, "Help on ...", the manuals and Maxima's ?, ?? and describe() all
  follow it. Next to it, an option prints ?, ?? and describe() into the
  worksheet instead.
- wxMaxima's own commands (`wx_matrix()`, `table_form()`, `wxplot2d()`, the
  `wx...` variables, ...) get a "Help on" entry, and F1 opens wxMaxima's
  manual at their description.
- The wizards' sidebar no longer hides its OK button: it starts in a window
  of its own and is only as high as it needs. The Solve ODE wizard offers
  help on ode2.
- `wxdeclare_subscripted()` works (#1653), "Always" autosubscripting really
  subscripts everything after an underscore, and the manual documents both
  subscript commands.

## Configuration and interface

- The configuration dialog's "Worksheet" tab shows a sample worksheet that
  follows its settings. In the "Style" tab a movable divider separates the
  settings from the sample, which moves beside them on wide screens.
- The toolbar's sections can be rearranged and hidden in a new "Toolbar"
  tab or by right-clicking the toolbar. "Evaluate all" has its own icon
  again, and "Select all" selects all cells.
- The tray icon only appears while something needs your attention and the
  window isn't active: a calculation finished, a question, an error, the
  debugger, or a failed autosave. Its menu works with AppIndicator trays.
- Closing an untitled document with unsaved changes asks first and opens
  "Save As" only if you choose "Save" (#1737). "Save As" of a .wxm file
  proposes a .wxm name on Linux (#2440).
- The tooltip tint is readable in dark mode, and the diff viewer can copy
  and has "Find previous"/"Find next" buttons.

## Security

- Another user on the same computer who connected to wxMaxima before
  Maxima did could pose as Maxima. wxMaxima now sends nothing secret over
  that connection and acts on nothing until Maxima has authenticated.

## Windows

- The Windows builds use wxWidgets 3.3.4, so they include the AI chat
  sidebar and the integrated help browser, and switching the appearance
  re-themes the whole window right away.
- The installer no longer needs administrator rights: without them it
  installs for the current user only.

## Other fixes

- wxWidgets' Qt ports: no more startup abort with 3.2 (#2483), no crashes
  when closing dialogs with 3.3, the style editor edits the clicked style
  (#2527), and the Greek and Symbols sidebars lay out and highlight
  correctly.
- wxMaxima no longer crashes on closing with wxWidgets' GTK4 port, and exits
  with a message instead of crashing when there is no display.
- On FreeBSD wxMaxima no longer hangs when it stops or restarts Maxima.
- A long number no longer collapses when line breaks in long numbers are
  switched on, and a wide output keeps its horizontal scrollbar (#2480).
- A floating find/replace sidebar no longer grows higher than its contents.
- The LaTeX export no longer depends on the window width (#408).
- The Hungarian manual PDF composes again with pandoc 3.2 or newer (#2271).

## Building

- The source tarball leaves out all dot files (#2272).
- On Windows, WebView2Loader.dll is installed next to wxmaxima.exe when it
  can be found (#2481), and the About dialog says why the help browser is
  or isn't offered.
- wxMaxima builds on Cygwin again.

# 26.09.0

Large matrices and keyboard access to output are the main topics of this
release, which again was developed with substantial help from the AI
assistant **Claude**. A matrix too large for the window no longer widens
the worksheet, output can be explored part by part with the keyboard, links
in text and output can be opened, and an optional MCP server lets AI tools
read the worksheet. Plus many fixes, among them a security fix
for .wxm files.

## Matrices

- A matrix too large for the window by default is displayed with an
  ellipsis( ⋯, ⋮ and/or ⋱)
- `wx_matrix(M, oversized=full|elide|scroll)` chooses this for one matrix.
  `wx_matrix()` now only returns the formatted matrix instead of also
  displaying it.
- Double-clicking such a matrix opens a resizable window showing all of it,
  also for a matrix printed by `disp()` in a reopened worksheet. Ctrl+F
  there searches the matrix entry by entry.
- Hovering over a matrix shows which entry the mouse is over ("Row 2,
  column 3"), and large matrices have faintly banded rows and columns.
- Dragging across a matrix selects a block of entries, which Shift+arrow
  keys can grow or shrink (#2345, #2370, #2380). Every "Copy ..." command,
  including "Copy as HTML", copies only that block (#2369), and a matrix or
  block can be copied as CSV for a spreadsheet (#2364).
- The highlight of selected text in a cell now ends exactly where the text
  cursor would be. With fonts that kern or join letters it used to be off by
  a few pixels (#2278).

## Keyboard and accessibility

- A cell's output can be reached with the keyboard: Down at the end of the
  input selects the first result, Enter goes into a selected expression
  (numerator, matrix entry, ...), Escape comes back out, and the arrow keys
  move between parts. The Menu key or Shift+F10 opens the context menu, and
  on Windows screen readers announce each selected part (#2382). The manual
  has a new section, "Exploring output with the keyboard". The old
  behaviour of Down can be switched back in the configuration dialog.
- Output arriving from Maxima no longer pushes the cursor down the screen.

## Editing, links and plots

- Web addresses in text cells and in Maxima's output are links: Ctrl+click
  (Cmd+click on macOS) or the context menu's "Open Link" opens them
  (#2396). The HTML and LaTeX exports keep them as links.
- Code cells treat a bracket or quote escaped by a backslash as part of a
  name or string (#528).
- The unicode symbols wxMaxima offers for Maxima names (π, ⅈ, ⅇ, ∞, ∑, ∏,
  ∫, √, and the logical operators ⋀ ⋁ ⊻ ⊼ ⊽ ⇒ ⇔ ¬) are now Maxima aliases,
  so they also work in files loaded by `batch()` or `load()` and in
  `eval_string()`. `√2` and `√x` mean `sqrt(2)` and `sqrt(x)`.
- New functions `with_slider_draw_bare` (animations made with plain
  `draw()`, so a frame can hold several scenes; `file_name` saves a gif,
  #2361) and `wx_version_min("26.09.0")`, which lets a worksheet check the
  wxMaxima version it runs in.
- `with_slider_draw(..., file_name="name")` no longer deletes the gif right
  after showing it (#2389).
- A system tray icon shows whether Maxima is busy and offers Interrupt and
  Exit (#2286).

## Export and files

- The HTML export can optionally write a single self-contained file with
  all images embedded (#2266), and "Copy as HTML" puts such a document on
  the clipboard (#2265, #2267).
- Security fix: a crafted .wxm file could run Maxima code when opened or
  loaded, as text containing `*/` ended its comment early (#1907).
- A .mac file saved by wxMaxima keeps its comments unchanged (#2353).
- "Copy as RTF" now pastes into MS Word (#2264); hidden multiplication
  signs get proper spacing in MathML/OMML export (#2263).
- The manual's PDF no longer needs CJK fonts for non-CJK languages (#2271).

## AI chat and MCP server (optional)

- An "AI Chat" sidebar chats about the current worksheet with Anthropic,
  OpenAI, Google Gemini, Qwen, GitHub Models, DeepSeek, OpenRouter or a
  custom provider, including local servers like Ollama, LM Studio or
  llama.cpp. It uses your own API key, stored in the operating system's
  secret store, and can read the worksheet but never change or evaluate
  it. A status bar icon and a connection monitor show what it is doing.
  The sidebar needs wxWidgets 3.3.4 or newer, the first version it works
  reliably with; a build against an older wxWidgets leaves it out. That
  includes this release's Windows installer and Linux .deb, which are built
  with wxWidgets 3.3.2 and 3.2.
- An optional MCP server lets an external AI tool read the worksheet, the
  Variables sidebar and the evaluation status, and show or hide sidebars.
  It listens only on this machine and cannot change the worksheet.

## Talking to Maxima

- Interrupting Maxima (Ctrl+G) goes through a second connection when the
  Lisp has threads (SBCL, CCL, ECL), which also makes it work reliably on
  Windows (#2289).
- Batch runs no longer occasionally lose or skip a statement (#2196), and
  exit with a status code saying why they stopped (#2276, listed in the
  manual and the man page).
- Opening a file starts Maxima only once, about two seconds faster.
- The "Maxima isn't connecting" warning no longer fires for large
  worksheets (#1182).

## Windows

- Releases also offer a portable .zip that runs without installation
  (#2298).
- New `wxmaxima-cli.exe` for command-line use: it waits for wxMaxima and
  shows `--version`, `--help` and `--batch` output in the console.
- Dark mode now also themes menus, toolbars and dialogs (#2274).
- `--logtostderr ... 2>&1` no longer loses the log.

## Other fixes

- Sets (`{1,2,3}`) and `product()` no longer render as blank output
  (#2270), and `product()` no longer turns into "sum(" when broken into
  lines.
- A fraction inside a subscript, matrix or `diff()` no longer vanishes in a
  narrow window.
- The "ASCII maths" style now uses a real monospace font, so Maxima's
  ASCII art lines up.
- The window layout stored by older versions is no longer discarded.
- Toolbar buttons (Redo, "return to the evaluating cell", ...) update their
  state immediately and correctly.
- Closing the diff viewer no longer resets settings changed meanwhile
  (#2356).
- The toolbar's height is recomputed at every start instead of being
  restored from the previous session, so it can no longer shrink by a pixel
  per session on MS Windows.

## Building

- wxWidgets 3.2 and a C++20 compiler (GCC 12 or newer) are now required
  (#2301). There is no longer a .deb for Ubuntu 22.04.
- Compiling is about a third faster: precompiled headers are on by default
  and actually work now.

# 26.08.0

Another large batch of improvements, many of them developed with substantial
help from the AI assistant **Claude**: sidebars can now be minimized, "Find
and Replace" can be docked like the other sidebars, right-to-left interface
languages and mixed-direction text are now properly supported, translation
losses across dozens of languages were found and restored, and a long list of
export, layout and stability fixes.

- Sidebars can now be minimized, not only closed (GH #2229).
- Right-to-left interface languages support. Full support requires libfribidi
- Restored translations that had quietly gone missing: (GH #2047).
- Equations exported as PNG (GH #2231) or SVG (GH #2230) now are accessible
  in 3.3.1/3.3.3, respectively.
- Many export improvements.
- Fixed scaled images losing their transparency (GH #2227).
- Evaluating a folded section no longer unfolds (GH #1952).
- "Pop out interactively" on a plot now tells you when gnuplot had trouble
  with it (GH #1973).
- macOS: fixed translation files not reaching the app bundle (GH #1711).
- `sum()`/`product()`/`lsum` no longer wrap a plain summand in spurious
  parentheses, matching Maxima's own terminal output (GH #1536); `box()` no
  longer gets spurious parentheses around it either (GH #1948).
- Folding/unfolding a section (or "Fold All"/"Unfold All") is now part of
  the undo history (GH #266).
- Fixed wxMaxima losing sync with Maxima's working directory for names
  containing wildcard-like characters or, on Windows, characters outside the
  system codepage; a persistently broken path no longer spams the warning
  on every command (GH #1672).
- Code cell syntax highlighting improvements (GH #898).
- Table of contents: dragging a chapter/section to reorder it now actually
  works (GH #1524).
- Fixed two 32-bit-only bugs(GH #2208); CI now actually runs the tests there too.
- Tagged releases now also attach a `.tar.xz` source archive with a
  checksum, built reproducibly from the tagged commit (GH #1192).
- Snap: gnuplot's license notice now travels with builds that bundle it.
- `--batch`/`--exit-on-error` now actually halts on an unanswerable
  interactive question instead of hanging forever (GH #2178).
- Real tab handling.
- Better ASCII Arts support (#1608).
- New Maxima variable `wxdirs` exposes wxMaxima's own configuration/data/
  help/locale paths to `.mac` scripts.
- Windows: the installer/ZIP now bundles the MinGW runtime DLLs it needs to
  start.
- Added "Anonymize Code for Bug Report" to the Help menu (#1339): replaces
  every non-builtin name in the selected code (or, after confirmation, the
  whole document) with a random name, consistently, so a worksheet can be
  shared in a bug report without revealing the original names.
- Reduced the memory footprint of every cell on the worksheet by computing
  line-wrap draw order on demand instead of storing it per cell (#1445).

# 26.07.1

This release contains an unusually large batch of improvements -- many of them
developed with substantial help from the AI assistants **Claude** and
**Fable**: dark mode for the whole Windows user interface, native
Windows-on-Arm builds, numerous speedups, and a large number of bug and
stability fixes.

- On Windows, switching to dark mode now also darkens the native user
  interface (menus, toolbars, sidebars, dialogs), not just the worksheet.
  wxWidgets can only enable this during application startup, so the saved
  appearance is now applied before the main window is created. (Toggling the
  appearance while wxMaxima is running may still need a restart to fully
  re-theme the native controls -- a Windows limitation.)
- Native Windows-on-Arm (ARM64) builds: each release now includes a
  self-contained portable ZIP for ARM64 Windows, built natively with the
  clang-aarch64 toolchain. Unzip it and run wxmaxima.exe -- no installer and
  no separate runtime needed.
- The worksheet diff viewer now shows changes inside a folded (collapsed)
  section instead of silently ignoring them: the cell alignment used to walk
  only the visible top-level cells, so two worksheets that differed solely
  inside a fold looked identical in the diff. Folded content is now expanded
  in the diff view and highlighted like any other change.
- Typing "(" at the horizontal cursor opens a new code cell containing "()"
  with the caret between the parens again, like "[", "{" and "\"" do. A
  refactor had left the caret in front of the opening paren instead.
- On builds with accessibility support (e.g. Windows) the configuration
  dialog gained an "Accessibility" tab: Maxima's output can now be announced
  to screen readers either as maths in linear text form (the default) or as
  MathML (wrapped in a complete namespaced <math> document), for screen
  readers that can speak MathML.
- Speedup: "Replace All" no longer schedules a re-layout of the whole
  worksheet - only the cells that actually contained the search text are
  re-laid-out.
- Speedup: scrolling to a cell whose position isn't known yet (and the
  caret-visibility check) now schedules a re-layout targeted at that cell
  instead of one spanning the whole worksheet.
- The statistics sidebar now grows its scrollable height to its wrapped
  button rows, like the other sidebars: when the sidebar was narrow, the
  buttons below the fold could neither be shown nor scrolled to.
- The POT file for translators now also includes the translatable strings
  from the source subdirectories (cells, sidebars, wizards, ...): the
  extraction glob was flat and silently dropped them.
- Evaluating a cell whose input is commented out entirely now removes the
  cell's stale output. Previously such a cell was skipped silently while a
  multi-cell evaluation advanced past it, keeping output that no longer
  matches the input.
- LDB mode: after answering an ldb> prompt (or clicking elsewhere), the next
  prompt's input line could no longer be reached - clicking into it did
  nothing and keystrokes opened a new worksheet cell instead. The LDB prompt
  now engages the full question machinery, so clicking into the cell that
  holds the prompt reopens its input line, and pressing Enter falls back to
  the prompt's answer even if the cursor wandered off it. The pending prompt
  is also cleaned up when the Lisp process ends.
- File name arguments (openr(), read_matrix(), load(), demo(), ...) now
  autocomplete bash-style: the popup lists the directory the partial name
  points into, typing narrows the list and Backspace widens it again, and
  choosing a directory descends into it and keeps completing there. Several
  edge cases (the editor's auto-added closing quote, a spurious leading "/" at
  the top level, and completion in a still-unsaved worksheet) were fixed too.
- Fixed a layout bug where the width of parenthesized content was
  underestimated: in partially-broken nested parenthesis/fraction/subscript
  constructs, cells inside a fraction could be drawn at the full font size
  while the surrounding parenthesis used the reduced-size extents. Composite
  cells now always re-lay-out their children at the right font size, and each
  cell remembers (and drawing verifies) the font size it was laid out with.
- Fixed a hang when a worksheet contained an image that could not be rendered
  (a broken or empty `<img>`): querying the size of the not-yet-rendered
  bitmap tripped a wxWidgets assertion. Found by the layout/paint fuzzer.
- Fixed an assertion/crash when cutting or copying cells while the bitmap or
  SVG clipboard flavor was enabled: the off-screen renderer that draws the
  copied cells no longer trips the configuration teardown check.
- Repaired the lisp mode.
- Repaired the maxima debugger mode
- Repaired the SBCL debugger (LDB) mode
- Status bar pictograms for lisp and debugger modes
- Many Speedups
- A complete stability review using a Fable-Class AI
- Speedup: merely moving the mouse across the worksheet no longer repaints the
  whole visible worksheet at up to full frame rate. On GTK the worksheet now
  uses classic scrollbars by default (the overlay ones forced full-window
  repaints; a configuration option brings them back), the paint routine
  redraws each damaged rectangle separately, and needless idle re-layouts of
  the sidebars, status bar and performance monitor were removed. New
  "Worksheet repaints" / "Full-window repaints" counters in the performance
  monitor make such regressions easy to spot.
- Refactored the code into smaller, individually testable classes
- Added automatic tests for most recurring bugs
- More counters in the performance monitor
- Corrupt or hostile .wxmx files now fail cleanly instead of hanging: a damaged
  archive no longer wedges a batch run in an endless "Save As" loop, absurd
  watch-variable or active-cell counts no longer drive near-endless loops, and
  an over-large content.xml is read only up to a sane limit (a
  decompression-bomb guard). Guarded by a new corrupt_wxmx_smoke test. The
  .wxmx document-version check is now parsed locale-independently.
- Fixed: when Maxima asks a question the input cell for the answer appeared
  above the question instead of below it.
- Restarting Maxima no longer spawns a new gnuplot process to probe which
  graphics terminals gnuplot supports: if the restarted Maxima reports the
  same gnuplot as before, the answer from the first probe is reused.

- Stability: a failing save no longer risks stacking one "Saving failed!"
  dialog per autosave interval (the autosave timer restarted before the modal
  dialog was dismissed); the message is now shown once, after the handler that
  detected it has finished.
- Reading gnuplot's terminal-list reply and cached
  gnuplot source/data files can no longer loop forever on a stream that
  reports a read error instead of an end-of-file.
- Better prevention of leaked maxima processes
- Automatic line wrapping is now enabled for code cells
- Fixed: typing near the right edge of a wrapping text cell scrolled the
  worksheet sideways for no reason: the caret entered the horizontal
  scroll-into-view zone just before every automatic line wrap.
- Better authentication of maxima
- Animation frame rates are now floating-point.
- Windows: on shutdown wxMaxima suppresses the OS hard-error message boxes ("this
  application could not be started"
- several configuration-dialog settings were silently not saved when pressing OK
- The diff viewer now highlights, inside each changed cell, the exact words
  the matching cell of the other file doesn't contain (word-level inline
  diff
- Changing a cell's type (Cell -> Convert to code/text/section/...) can now be
  undone.
- The Microsoft Edge WebView2 loader license is now included in the third-party
  notices only on Windows builds that actually use it, i.e. built with webview
  support - not on Linux/Mac, nor on a Windows build with webview disabled.
- Bugfix: the "how long did layout take" log message printed a meaningless
  near-zero duration, and the time-sliced layout of the off-screen part of a huge
  worksheet was not actually time-limited.
- Code deduplication.
- Corrected the line wrapping position
- The diff viewer's panes can be scrolled as soon as they open, instead of only
  after the window is resized.
- The "return to the cell that is being evaluated" toolbar button now lights up
  when the evaluated cell is scrolled out of view, even when the text cursor is
  not inside it (previously it only reacted to the cell that held the cursor).
- Windows: a batch-mode run (wxmaxima --batch, typically started from a
  script) could appear to hang for seconds to minutes before its window
  opened
- Fixed a mangled maxima user directory when maxima is compiled with GCL
  (as Debian's and Ubuntu's maxima packages are) match.
- Fixed find-next getting stuck when a match was found in an input prompt
- Fixed broken equation-image links in HTML exports using the "bitmap" equation
  format
- Added an export safety-net regression test (test_WorksheetExport) covering
  HTML (all equation formats), LaTeX, .mac and .wxm export.
- Fixed math cells with subscripts, parenthesis or lists keeping stale spacing
- Added a layout-idempotency regression test: after zoom and canvas-size changes the converged layout must be identical to laying the same content out from scratch.
- Configuration changes that alter how text is displayed (e.g. drawing a multiplication dot instead of an asterisk) take effect on the next redraw again instead of requiring the cells to be rebuilt.
- The build now autodetects whether the wxWidgets webview and qa components are actually usable instead of failing to configure on installations whose wx-config advertises components that were never built. WXM_DISABLE_WEBVIEW/WXM_DISABLE_QA are still honored to force-disable them.
- Fixed a crash in builds without webview support: requesting help on a topic (e.g. Maxima's ?? command) with exactly one matching topic name accessed the topic list out of bounds - and showed the wrong topic when there were several.
- The help pane is now opened once per help request instead of once per matching topic name.
- Accessibility: screen readers now actually see the worksheet's contents.
- Accessibility: the symbol/Greek-letter/math sidebar buttons are now announced as named push buttons (by their description, e.g. "Greek small letter alpha") instead of anonymous panels.
- The Unicode characters sidebar can now be used from the keyboard
- Fixed copying/cutting a freshly drag-and-dropped image turning it into an "Image data had zero length" error: the copy no longer reads the image before its background load has finished.
- Fixed copying/cutting a range of cells losing every cell that follows an image, a page break, or a code cell with the "send known answers" flag: those cells' clipboard data was missing a separator, so the following cells were swallowed on paste.
- Windows: wxMaxima now repairs its own .wxmx/.wxm/.mac file association on startup, so updating to a new install location no longer makes Windows "forget" which program opens .wxmx files.
- Windows: a new Help menu item registers wxMaxima as the tool TortoiseSVN and TortoiseGit use to compare .wxmx files.
- Added a regression test guarding the worksheet's line-wrapping (line-breaking) layout pass.
- Snap package: opening a link in the system web browser (the manual, "visit website", Maxima's online documentation) now works. The confined snap reaches the host's default browser through the XDG Desktop Portal instead of trying to launch a browser that is not visible inside the sandbox -- no browser is bundled and confinement stays strict.
- Find: a match found inside a cell's output now scrolls to the matching part of the output, even in a long output cell. Previously the view only scrolled to the top of the output because the matched item -- if it had not been drawn yet -- had no on-screen position, so the scroll fell back to the start of the output.

# 26.07.0

- Fixed a crash on loading a worksheet containing an empty `<img/>` or `<slideshow/>` tag (found by the parser fuzzer).
- No longer lose an embedded image on save if the current build cannot decode it.
- The license dialog now has a second tab listing third-party component notices (e.g. the Microsoft Edge WebView2 loader shipped with the Windows builds).
- Added a regression test guarding matrix column widths against being frozen by a layout-time deadline.
- The "follow evaluation" toolbar button now lights up immediately when needed.
- Fixed matrices keeping stale (too narrow or too wide) column widths when a layout-time deadline interrupted their recalculation.
- Fixed short Text and Title cells flickering.
- Fixed data loss when trying to embed .svg.gz files into .wxmx files.
- wxWidgets 3.3 compatibility.
- A proper Dark mode (dark sidebars, toolbars and menus require wxWidgets 3.3 and up)
- Many improvoements to the automatic tests
- Many batch mode improvements
- Many stability improvements
- Windows: pressing Ctrl+F now keeps the keyboard focus in the find dialog.
- Many diff viewer enhancements
- Corrected the find algorithm
- A correctness review for all wizards.
- EditorCells again grow and shrink when the user adds and removes lines

# 26.06.2

- A whole AI-driven safety review
- MSW only: .wxmx file contents were sometimes loaded twice
- Many diff viewer improvements
- Many find dialogue improvoements
- Corrected the table of contents showing only part of sections, sometimes.
- More responsivity when loading many images.
- Removed some visible glitches.
- Better implementation of the layout timeout.
- Fix layout of fractions inside exponents (e.g. `x^((a+b)/c)`).
- Don't leave orphaned Maxima processes behind when wxMaxima is killed by a
  signal or crashes.
- The crash dialogue now works on more systems.
- Another layout fix.
- Add a new command `wxmxdiff` (symlinked to `wxmaxima` on installation) which automatically opens in side-by-side diff comparison mode.
- More preparation for packaging
- Improve the randomness of the authentication token passed to Maxima.
- Add a "Math layout strategy" radio box to the config.
- Better undo handling.
- Another try to make accessibility work.

# 26.06.1

- Fix the Ctrl+F keyboard focus on MS Windows to correctly focus the find dialogue instead of leaving it on the worksheet.
- Fix syntax errors caused by sending duplicate/consecutive command delimiters to Maxima by filtering out delimiter-only commands and correctly handling unicode non-breaking space characters during ending checks.
- Fix a rare access violation (crash) when activating or clicking on an EditorCell that has a null or detached group cell pointer.
- Fix mouse capture lost warning messages by correctly marking mouse capture loss events as handled in the table of contents and worksheet.
- Fix the error status being immediately replaced by "awaiting input" on the status bar and taskbar when Maxima encounters an error.
- Fix layout recalculation of images and plots when window height changes (e.g. at startup or on vertical resizing).
- Fix duplicate evaluation triggers (sending known answers twice) when Maxima questions are received in multiple chunks.
- Fix scroll position tracking: call ScrolledAwayFromEvaluation(true) when the user manually scrolls so that the active cell is completely outside the visible portion of the worksheet.
- Fix inserting a new cell (via hCaret) on large worksheets causing the scroll range to shrink to the first screen and the view to jump to the top.

# 26.06.0

- Optimize drawing during mouse moves (bracket autohide): redraw only the actual height of the cell, rather than drawing all the way to the absolute bottom coordinate.
- Change the "Jump to first error" menu item to "Jump to last error" and fix its implementation to scroll to the most recent error cell.
- Fix handling of to_lisp() and (to-maxima).
- Fix redundant Maxima process spawns when opening worksheets and in batch mode.
- A Diff Viewer that compares two wxmx files from the same origin that were saved with this wxMaxima version or newer.
- Fix startup keyboard focus: The worksheet now correctly gains focus on application start.
- New `wx_matrix()` command for advanced matrix formatting (lines, headers, custom brackets).
- Persistent matrix formatting: Style flags are now saved within the matrix object.
- Major XML performance optimization: Faster worksheet loading via hash-based attribute filtering.
- Improved XML integrity: Automated validation tests to prevent duplicate attributes and malformed files.
- Windows Accessibility: Fixed several bugs in the `wxAccessible` implementation for better screen reader support.
- Script rendering: Fixed issues where complex subscripts/superscripts would flatten into standard subscripts.
- High-DPI: Optimized SVG rendering and resolved redundant resource requests.
- Editor performance: Optimized drawing by rendering only visible text tokens.
- Non-interactive mode: Automated tests now skip most blocking modal dialogues.
- The log now contains errors maxima encountered.
- Many improvements to the Doxygen documentation.
- Fix the cursor position after autocompletion (#2090).
- Fix XML for saving as wxmx, when Maxima warnings are displayed (#2092).
- Fix XML output for definite integrals. It was saved without the limits.
- Resolved a Crash on encountering some integrals (#2095)
- A complete overhaul of the worksheet's layout and display engine.
- Opening <file.wxmx>#UUID opens the file and scrolls to the Group with
  that UUID
- Many stability improvements, most of these AI-driven (#2072, #2061)
- The size of subscripts is now calculated correctly
- The table of contents can now show section numbers
- Massive improvement of the search within the worksheet
- Ctrl+G now interrupts the current command again on MS windows
- Reduced the time windows in which wxMaxima blocks because it is
  processing data
- Fixed a deadlock when closing the application while background
  autocompletion tasks were running.
- Fixed a bug where finding an item in an output cell didn't trigger a
  scroll to the found item.
- Fixed a bug where text from long output cells couldn't be selected
  if the beginning of the cell was scrolled out of view (#2069)
- MS Windows: The "maxima is running" indicator should now work correctly
- HI-DPI improvements
- A few Autocompletion fixes
- Better SVGZ support
- Some fixes for selection of output
- Improved MathML and RTF output
- Big find-and-replace functionality additions
- A compiler supporting C++20 is required now
- Files opened by double-clicking now have a consistent layout
- Added automatic tests and repaired others.

# 26.05.0

- Fix search and replace. Before in a longer string - e.g. "aaaaaaaaa"
  only every second occurrence was replaced, when (e.g.) one wanted to
  replace "a" by "b".
- Update Hungarian and Russian translations.
- Fix crashes at startup on MacOS 26.2 "Tahoe" (#2060).
- Improvements in Plot2dWiz and Plot3dWiz.
- Fix the "Hide all Sidebars" menu option, it did not work.
  (Changed from "Hide all Toolbars"), it hides sidebars, not the toolbar.
- Build system: Allow changing the C++ standard using CMAKE_CXX_STANDARD.
- Build system: Use C++20 by default, if the compiler supports it.
  C++14 still works.
- Build system: Fix compiling with C++20, C++23 and C++26.
- Fix webp support for wxWidgets >= 3.3.0.
- Fix 2nd 'Special constant' button in the integrate wizard.
- Fix many issues in the integrate numerically menu (#2069).
  Also mentioned "QUADPACK" in the menu, so that one knows, from what
  Maxima package these special functions come.
- Don't include dot files in the release archive (#2068).
- New compile option WXM_DISABLE_QA (#2064).
- Fix the 'Create a list from a list' menu (mentioned in the discussion forum).
- Fix the 'Extract nth element of a list' menu.
- Fix the 'Do for all list elements' menu.
- Fix the 'export list to csv file' and 'read list from csv file' menu.
  It was not working at all. Renamed to 'read nested list from csv file', the
  menu item is using read_nested_list(). Mentioned in the discussion forum.
- Fix the 'Apply a function to each list element' menu. Mentioned in the discussion forum.
- Fix the List/Push menu (wrong order of arguments). Mentioned in the discussion forum.
- Provide a relevant OSDescription in the top bar.
- Discard intermediate PNG plots from with_slider_draw (#2081).
- A better 'List sort' wizard. (Mentioned in the discussion forum).
- Fix the Help->Example and Help->Apropos menus.
- Fix the Matrix->Row and columns operations->Remove rows or columns menu.
  Change to one 'Remove rows' and one 'Remove columns' menu.
- Fix statistics sidebar
  (wxbarsplot, wxboxplot, wxpiechart, mean, median, std were not working)
- Fix inconsistent behavior in the list menu (mentioned in the discussion forum)
- Make toolbar icons HDPI (#2074).

# 26.01.0

- Keep the wxm/mac difference when saving wxm/exporting mac.
  This omits unneeded comments (/* [wxMaxima: input   start ] */
  (and input end) in a mac file (structural comments (section, ...)
  are still saved) and especially omits question/answer comments -
  they are unreadable by Maxima (see #2014, not only wxm files but
  also mac files were problematic). At least the issue with mac
  files is solved.
- Replace unicode fractions in math input.
- Use wxArtProvider images for the copy/print icons in the config dialogue.
  They were very small on Linux (Ubuntu).
- Support webp images if wxWidgets >= 3.3.0 is used.
- Fix the General Math sidebar resize issue (#2022).
- Fix the resizing of the 'Insert cell' sidebar (same problem as
  the 'General Math' sidebar).
- MacOS: Fix debug message boxes after closing a file (#2016).
- Fix build with current Mac XCode ('old'/new' build system).
  (reported in a comment in issue #2016).
- Fix a crash when copying a input cell (collapsed to only show the input).
- Fix a crash when closing the configuration menu on OpenBSD (#2027).
- Fix a problem with wxplot2d/wxplot3d on OpenBSD (#2027).
- Fix a crash when deleting a text cell (#2041).
- Fix subscripts of greek letters (#2045).
- Fix the "Numerical solutions of polynomial" (with and without bigfloats) wizards.
  The allroots() and bfallroots() functions use only one argument, not two.
- Save the chosen inversion status in the configuration. Fixes issue #2049.
- Try to highlight input text that coincides with selected output text.
- diff() now doesn't add a ",1" if only the 1st derivate is meant.
- A more consistent worksheet zoom feature.
- Maxima's state should now be displayed in the windows task bar.

# 25.04.0

- Use the (standard) wxWidgets log window instead of our own log pane.
  Less code to maintain, more features (e.g. clear log, save log).
  In "Release" builds the log window will be hidden (and can be enabled
  using View->Toggle log window, otherwise it is shown.
- Make the option "--logtostderr" work on Windows.
  (Windows GUI applications do not have STDIN, STDOUT and STDERR assigned,
  an extra 'text window' with the log messages will be opened at startup).
- Do not set lmxchar/rmxchar (used for displaying a matrix in text mode).
  It did not work at all. Maxima provides a reasonable default - and
  people probably expect the same, if they are using command line Maxima
  and wxMaxima. (#1926)
- Kill Lisp (e.g. sbcl.exe) when closing wxMaxima. (#1963, #1922, #1824, #1199)
- Correct heading colors (#2005)
- Repaired the Equations->Solve numerical->Find numerical solution" menu (#2010)
- Included examples (10MinuteTutorial.wxm, testbench_simple.wxmx) were affected
  by the Maxima/Gnuplot 6 problem. (see issue #1960)
- Support wxWidgets, if it was build with '--enable-utf8=yes' (#2012)
- Fix compiling with wxWidgets without webview.
- HTML export/Mathjax: Don't remove 1st/last label char (#2003)

# 25.01.0

- Remove the change label width popup menu (#1964).
  It was not working at all and caused crashes. And I think the
  label width is not changed so often, so that a (working)
  possibility in the configuration menu is enough.
- If an empty worksheet is saved as wxmx, allow it to be read again (#1978).
  The generated content.xml was empty, which was no valid XML.
- Fix compiling with clang++.
- CopyAsMathML: encode "<" and ">" as HTML entities (valid XML).
- CopyAsMathML: improvements (operators and identifiers)
- Fix the check for Gnuplot-Cairo on Windows.
- Fix the (Windows) crash in the suggestions menu (#1980).
- HTML export: print the output labels on the left side.

# 24.11.0

- A Spanish translation update by cyphra.
- Resolved a crash when inverting the worksheet (#1951)
- Do not strip Lisp comments before sending the input to Maxima (#1953)
- Correctly copy superscript when CopyAsMathML (#1945)
- Copy as MathML: Use a centered dot instead of *, if configured (#1956)
- Fix superfluous quote marks in text copied by "Copy as MathML" (#1946)
- Fix copy as MathML for boxes.
- Correct display/handling of minf.
- WxMaxima was not responsive in the 1st minute.
- Fix display of subscripts. (#1584, #1807)
- Allow Maxima strings with newlines. (#76)
- Support Maxima which uses ABCL.

# 24.08.0

- An advanced plotting tutorial
- Try harder to kill maxima on closing it
- Try harder to clean up maxima's temporary files on closing it
- Resolved a race condition on closing multiple windows
- Resolved a CMake error on configuration with -B switch (#1917)
- More menu icons
- A better dialogue if Maxima isn't found
- Better search for the Maxima binary
- Find Gnuplot on Windows if wxMaxima is packaged alone. This
  is needed for the 'Popout interactively' function of wxdraw().
- Security: Use a standard function (CreateTempFileName) for
  creating a temporary file for the 'popout interactively'
  function of wxdraw.
- Security: Add a random number to lisp generated temporary files.
- Fix the 'Gnuplot command window' (on Windows) (issues #771, #1680 and #1732).
- A Spanish translation update by cyphra
- Fix the greek letter replacement for 'beta' with newer Maxima versions (#1921).
- Fix a problem, when 'maxima-local' (a not installed version of Maxima)
  was chosen as Maxima. WxMaxima did not finish on File->Exit and used
  much CPU power.
- Size calculations for numbers that were broken into lines failed the first time
  (#1931)
- On MS Windows one can now choose between Gnuplot and wGnuplot (#1934)
- Fixed the error message about dual manifest files on MSVC

# 24.05.0

- Faster discarding of maths that is too long to read
- Resolved a crash on closing the last window (#1898)
- Now only wxWidgets builds with Unicode support (default) are allowed.
  Builds without Unicode support are strongly discouraged
  by the wxWidgets team.
- Update German and Italian translations
- Use po4a instead of po4a-translate for the generation of
  internationalized manuals. po4a-translate is deprecated (#1899)
- Allow compilation with the current wxWidgets development version
- Code reorganization to promote stability
- Security: Use a standard function (CreateTempFileName) for creating
  temporary filenames instead of using the process id as 'random' number.
- Security: (autosaved) temporary files now use secure permissions,
  are not readable by everyone.
- wxm files no more truncate text (#1908)
- Unicode sidebar: Allow searching for unicode numbers too, not only the
  character name.
- Unicode sidebar: Correct the search filter, the last char was always
  shown, even if there was no match.
- Improvements of the manual.
- Performance: Replaced many copy operations by references to const
- Correctly handle deletion of the last cell (#1911, #1840)
- A link from the help menu to maxima's help page
- Offer more maxima demos in the right-click menu
- Resolved a threading race condition (#1912)
- Printing integral, sum and product signs on MS Windows (#1909)
- Resolved literally hundreds of warnings from static analysis tools
- Support for the %catalan constant
- Better MSVC support
- On MSW wxWidgets >=3.2 now is mandatory for getting high-DPI support
- A backward-search fix (#1913)

# 24.02.2

- Set maxima's LANG variable, not wxMaxima's LANG (#1897)
- Sped up the communication between maxima and wxMaxima
- Sometimes newlines in misc text from maxima got lost (#1894)

# 24.02.1

- wxMaxima now correctly installs its icons (#1892)
- A race condition on closing Maxima
- Update the autocompletion only in idle state
- Fixed a race condition on dropping the log target
- Alt+Up at startup no more crashes (#1886)
- Resolved a compilation error on old wxWidgets versions
- Resolved GCC errors about too long functions
- Resolved an assert if no history file exists
- Ctrl+Alt+M now restarts maxima
- Added a Maxima/Memory menu

# 24.02.0

- Faster start-up
- Better performance directly after startup
- Faster loading of files
- Better button placement in sidebars
- Got rid of a crash on startup in fedora (#1862)
- Clear wxMaxima's input buffer on starting a new maxima process (#1856)
- A nicer ChangeLog dialogue
- Corrected for swapped row and columns in wizard enter matrix
- Fixed a few bugs in the XML saving code (#1867)
- Zooming did cause recalculation only for the 1st cell (#1870)
- Many config changes now have immediately effect on the worksheet
- Added the unicode-enhanced ASCII art from maxima to the menus
- Steamlined the cell size calculation stuff
- Completely overhauled the printing functionality
- Moved more of the help file indexing to the background (#1856)
- Better event handling in the unicode sidebars (#1875, #1863)
- Reading out the values of maxima variables for the GUI was broken
- Many checkmarks in menus had the wrong value
- Maxima's demos are now available in the menu and context menu
- Default the filter search boxes to text search, not regex
- Rescaling affected size calculations for code only with a delay
- Mac Os: way higher stability if multiple windows are open
- The context menu in the "greek letters" sidebar now works (#1878)
- Resolved an assert if the internal help browser was disabled,
  but requested (#1881)
- wxMaxima now preserves history entries between sessions
- Better LibreOffice compatibility with the MathML output
- Better HTML output
- Fix crash when exporting a worksheet with animations to TeX
- Resolved a crash on closing a window (#1889)

# 23.12.0

- Input text selection was cleared when right-clicking
  on it (#1845)
- Pressing both mouse buttons simultaneously caused an
  assert (#1844)
- Corrected the cursor position after unsuccessful autocompletes
- Corrected the handling of question prompts from maxima (#1827)
- Bug corrections in the search functionality
- RegEx search works again
- Clicking on the notification now is more likely to focus the worksheet
- Corrected the cell folding logic (#1853)
- Folded cells are no more evaluated (#1853)
- Now we try to generate a backtrace on crashes (#1802)
- Corrected the position of integral limits
- Nicer product, sum and integral signs
- Hidden cells weren't restored from wxm files (#1855)
- diff() no longer causes spurious multiplication dots (#1825)

# 23.11.0

- Correctly draw the bracket of the cell under the cursor (#1811)
- Maths display was corrupted if the window was temporarily not wide
  enough to display it in 2D (#1812)
- Added many range checks to the code
- Correct label scaling after changing the zoom factor (#1815)
- Repaired "copy as bitmap" (#1820)
- Repaired EMF and SVG output (#1838)
- Focus the search text on activating the search box (#1821)
- Correctly support dropping multiple files on the worksheet
- If the worksheet isn't empty dropping a file on the worksheet
  no more closes the currently open file
- Try harder to kill maxima on closing it (#1824)
- Menu items for displaying the internal representation
- Better display of diff(), if multiplication dots are enabled (#1825)
- Tried to resolve a few asserts (#1831)
- Resolved many warnings from several static analysis tools
- Fine-tuning of the "undo" function

# 23.10.0

- A big rewrite to make the static analysis tools happy
- Many stability improvements
- Maxima's help commands work again out-of-the-box.
- Corrected the worksheet size calculation
- Better support for loading .wxmx files from weird paths
- Finally resolved the "Right-click resets zoom" problem (#1810)
- A speed up
- Many right-click menu fixes (#1810)
- Display/Hide label fixes
- Many help browser improvements (#1802)
- The worksheet size no more is underestimated (#1802)
- Cell creation fixes
- Copy-and-paste improvements (#1809)
- Better error messages for bitmaps
- Many additional bug fixes

# 23.08.0

- Better print scaling
- More consistent page size handling for printing
- Many performance and stability fixes from coverity-scan
- Resolved many warnings from cppcheck
- A RegEx search

# 23.07.0

- Printing: Made the page margins configurable (#1787)
- Printing: We no more print page headers (#1791)
- Printing: Printing no more omits labels (#1507)
- Printing: A better pagebreak algorithm
- Printing: No more ghost lines around text cells
- Less ugly integral signs
- Many stability fixes
- More consistent worksheet scaling and sizes (#1780)
- Correctly save the color settings (#1789)
- Correctly check the numeric and other menu items
- The cursor no more disappears (#1788)
- Updated italian translation

# 23.05.1

- Updated the Russian and Italian translation.
- Process the command line option `--maxima=<str>`.
- Resolved several possibilities to crash the config dialogue
  (#1774, #1766)
- Correctly calculate the worksheet size in the background (#1766)
- Correctly restore parenthesis on load (#1779)
- Always revise the decision what to display as 2D equation on
  window width changes
- 2D display of integrals had zero size (#1780)

# 23.05.0

- Got rid of some compiler and cppcheck warnings
- Big performance improvements
- A "maxima versus typical programming languages" tutorial.
- Table of contents: Jump to the chapter the cursor is in.
- Resolved another crash in the config dialogue
- Updated the unicode character list
- Resolved more potential event ID clashes
- Use an external file as wxMathML.lisp is now selected using
  a command line option, not configured in the GUI.
  This is mostly needed for developers, no need to expose it
  to the end user.
- Better handling of paths to maxima when starting new
  wxMaxima processes
- new wxMaxima processes now get more of the command-line args
  of the parent process
- wxMaxima no more tries to install its own fonts.

# 23.04.1

- More config dialogue tweaks
- MacOs: No more create config icons that aren't needed
- Recent file list: Don't try to re-use no-more-used wxWidgets IDs
- Make sure that the help sidebar is shown when opening a help topic
- If maxima wants us to open a help browser and wxMaxima was compiled
  without one it now opens an external help browser
- Be aware that the MSW port recycles unused window IDs.
- The load() command now again works with symbols as package names.

# 23.04.0

- Made the GUI more responsive for functions with much output
- Handle errors in the XML from maxima more gracefully
- Rewrote parts of the lisp part of wxMaxima
- Resolved a few lisp warnings
- Resolved a few XML errors caused by not escaping special chars
- Automatic XML generation tests
- More MacOs fixes
- Correct display of operators
- A better style sample for the config dialogue
- Resolved several asserts
- Resolved a few small bugs in the autosave logic

# 23.03.0

- Make sure all bitmaps are valid on High-DPI MacOs (#1749)
- More styles consistency (#1753)
- Better configuration validation
- Depending on the wxWidgets version Unicode letters were
  interpreted inorrectly (#1754)
- The manual anchors cache now saves the file-per-chapter URLs, too.
- cmake -DWXM_DISABLE_WEBVIEW now allows to find wxWidgets, if
  wxWebView wasn't compiled.
- Completely rewrote the dockable-sidebars-stuff
- Many files are now build on demand, not at configure time

# 23.02.0

- Fix XML generation of wxmx documents (#1556)
- A faster font cache
- Faster communication between wxMaxima and Maxima
- Dropped the dependency on an \[internal\] ww898 library
- More consistent text style handling
- A try to improve locale management on the Mac platform
- A separate style for operators (#1002)
- A nicer ChangeLog

# 22.12.0

- A cleaner status bar with double-click actions
- Better display of labels
- box() now is displayed as a box, as the maxima manual states
- box(expr, "highlight") display expr in red, instead
- Resolved a few display glitches
- Resolved OS-dependant wrong actions on gui events
- A few system and compiler specific fixes
- Resolved a few compilation warnings
- Try harder to connect maxima if one communication port is blocked (#1717)
- Better display of help text in the console
- Faster saving of .wxmx files
- Better toolbar bitmap handling

# 22.11.1

- Repaired zooming the worksheet

# 22.11.0

- Resolved an ID collision (#1726)
- Faster restart of maxima (#1715)
- Make various dialogs window-modal (#1712)
- Proper handling of unicode in selection (#1726)
- An unicode conversion error (#1727)
- Repaired the "enter matrix" dialogue
- Jump to the correct anchor even if using online help
- Translation updates
- Many windows build improvements
- Resolved a crash on restarting maxima

# 22.09.0

- Support for wxWidgets 3.1.7
- The description field for wizards no more is a MouseOverToolTip
- Wizards now accept chars from the unicode buttons
- Wizards now can balance parenthesis
- Wizards for operatingsystem, basic programming and string operations
- More miscellaneous work on the wizards
- The watchlist was broken
- In MacOs the config dialogue crashed
- Better scalability of the config dialogue
- Folded multiline code cells are now sent to Maxima correctly (#1674)
- The output of the "?" command contained spurious "\<" (#1688)
- ?, ?? and describe() now use a browser window, by default
  (an up-to-date Maxima is required for that feature)
- Search harder for the Maxima manual
- Search harder for Maxima manual entries
- Now we find Maxima manual entries that have no explicit anchor
- On Linux, MacOs and, if wxWidgets was compiled with edge support
  the help browser can be obened in a dockable window
- wxMaxima can now compiled, even if wxWidgets was configured with
  the option "--enable-privatefonts=no".
  Use the option -DWXM_INCLUDE_FONTS=NO when compiling wxMaxima.
- Names that end in an underscore are now printed correctly (#1706)
- Made the tests work on more platforms (#1709)
- Resolved some asserts (#1574)
- Working MathJaX (#1702)
- A primitive integrated ChangeLog viewer
- Better documentation (#1693)
- Better unicode handling (#1691)
- Many additional bugfixes

# 22.05.0:

- Updated the Ukrainian translation
- Added `guess_exact_value` to the numeric menu.
- Added lapack to the matrix menu
- Added linpack to the numeric menu
- Added a "declare facts" right-click menu entry to variables
- We no more reserve space for hidden input
- A better logexpand section in the numeric menu
- Many wizards have a more modern look and feel, now
- The modern-style wizards are now dockable by default
- Undo and redo buttons for the toolbar
- A "construct fraction" wizard (#1664)
- Printing multiple-page documents now should work again on Linux (#1671)
- The selection should now no more overwrite test (#1665)
- Hidden code cells now are correctly sent to maxime (#1674)
- MacOs: The toolbar icons work now on retina screens (#1657)
- MacOs: The config dialogue works again (#1662)
- Many additional MacOs fixes
- The Cygwin build works again
- Support for wxWidgets 3.1.6

# 22.04.0:

- A Russian translation update from Olesya Gerasimenko
- Repaired drag-and-drop on MacOs (#1624)
- Resolved a bug in parenthesis matching (#1649)
- Faster startup logic

# 22.03.0:

- Add an compile option "WXM_INCLUDE_FONTS", which allows to
  specify, if additional fonts should be included.
  Current default: YES; use -DWXM_INCLUDE_FONTS=NO when calling
  CMake to disable that.
  Including fonts caused some issues on MacOS. (#1580)
- Rename command line option --logtostdout to --logtostderr.
  Because the option does print the log messages to STDERR, not STDOUT.
- A better heuristics for finding out what to style as 1D maths
- An updated french translation from Frédéric Chapoton
- Consistent image resolutions
- No more crashes on exporting multiple animations at once (#1616)
- Drag-and-Drop in the table of contents
- Table of contents: Convert sections to subsections and similar (#1629)
- Parenthesis and quote matching now uses the Maxima parser.
  This means it now both knows the details of the Maxima language
  and is much faster than before.
- A way of limiting the toc depth shown in the table of contents
- Now the problems after a kill(all) should be finally resolved
- Better support for the debugger (#1625)
- Machine-Float NaNs no more causes XML errors
- Labels with hexadecimal numbers no more cause crashes (#1633)
- wxMaxima no more skips chars in subscripted variables (#1632)
- Merging cells per keyboard shortcut works again (#1626)
- Symbols buttons whose symbols the GUI font lacks are now hidden

# 21.11.0:

- Allow seeing all files in the file save dialog. (#1557)
- Fix an error when using Alt up arrow (show previous command) (#1566)
- Rewrote a config dialogue
- Improvements in the manual
- Update Spanish translation of manual
- Update German, Russian, Hungarian and Ukrainian translation
- Fix a warning, which occurred, when starting wxMaxima the first time
- ww898 unnecessarily limited the list of supported platforms
- wxMaxima's properties to Maxima symbols can now no more be killed
- Allow single GroupCells to be converted to LaTeX
- Enable reloading and changing images inserted via "Cell" -> "Insert Image..." (#1597)
- Correctly set the document saved state when the size of an image is changed
- Use the AUTHORS file for the Credits page in the "About" dialogue
- Handle power events (#1607)
- Fix ugly buttons in the sidebars with recent wxWidgets

# 21.05.2:

- The integral signs disappeared or were misplaced on some MS Windows computers

# 21.05.1:

- Resolved a segfault on printing that could be triggered on some computers

# 21.05.0:

- Long numbers now can be broken into lines
- On Export long numbers sometimes got lost
- The height of folded cells now is calculated correctly, again (bug #1532)
- Printing now can insert pagebreaks within GroupCells (bug #970, #1528,
  #1241, #181, #573,#1082)
- A Russian translation update by OlesyaGerasimenko
- A Ukrainian translation update by Yuri Chornoivan
- Changed the font for the PDF manuals to free Google Noto fonts.
  Now all PDF manuals can be created without missing characters
  (before cyrillic, chinese and greek characters were missing).
- Solved a crash when printing.

# 21.04.0

- Fix visualization after "Evaluate all cells (Ctrl+Shift+R)" (bug #1512).
- Fix context sensitive help with F1 (bug #1508).
- Add an option for not showing matching parenthesis (bug #1509).
- Changed the weather icons in the toolbar to more meaningful ones (bug #1514).
- Many bugfixes with respect to correctly breaking lines (bugs #1528, #1471, #1512).
- Fix a bug in copy-paste of saved/loaded results (bug #1518).
- Fix a crash when pressing Ctrl-X while a math cell is selected (bug #1519).
- CMake 3.10 is now required for building wxMaxima.
- C++ 14 is required for building wxMaxima. Now CMake knows about that fact.
- Many external build scripts are now replaced by C++ and CMake commands.
- A menu entry for when to invoke the debugger.

# 21.02.0

- A Spanish translation update by cyphra
- Replaced openMP by c++11's built-in thread handling. This should improve
  stability at the cost of making loading files with lots of images slower.
- Language selection now works on Windows.
- Resolved a crash when deleting regions.
- The --ini switch should work again correctly.
- Fix an issue, where demos didn't re-center screen anymore, when screen
  is full and print was incomplete.
- Made the time between autosaves configurable.
- Fixed an issue with reproducible builds.

# 21.01.0

- Chinese translation updates by 刘荣.
- A Russian translation update by OlesyaGerasimenko
- Many small bugfixes including a crash on loading files with images.

# Changes in older wxMaxima versions you can find here

<https://github.com/wxMaxima-developers/wxmaxima/blob/Version-21.02.0/NEWS.md>
