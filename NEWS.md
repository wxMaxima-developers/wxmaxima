# Current development version

- Tabs: a window can hold several worksheets. File > New and File > Open
  put the worksheet into a tab of its own (Open uses the worksheet in front
  if that is still empty), File > Close closes the tab in front, and
  opening several files from the command line opens one window with a tab
  each. The tab bar only appears once there is more than one worksheet.
  View > Next Tab (Ctrl+PgDn) and View > Previous Tab (Ctrl+PgUp) switch
  between them.
  Dragging a tab out of the window, or View > Move Tab to New Window,
  gives that worksheet a window of its own; its Maxima keeps running.
  A tab dragged onto another wxMaxima window moves there, which also works
  on Wayland. While a second window is open, even a single worksheet
  shows its tab, so there is something to drag.
  A tab whose Maxima is calculating or waits for an answer shows the
  status bar's Maxima icon.
  Unchecking "Open new worksheets in tabs, not windows" (Options) brings
  back a window per worksheet.
  Each tab has a Maxima of its own, but when several files are opened at
  once only the last one starts it right away: the others start theirs
  when something in them is evaluated, as each Maxima can take a lot of
  memory. File > New used to start a separate wxMaxima process on Linux
  and Windows.
  A tab's close button and a middle click on a tab close it the way
  File > Close does, asking whether to save it first.
  A window has one Find and Replace dialog, which searches the tab in
  front.
- After Maxima > Restart Maxima the status bar kept saying "Server
  started" instead of "Maxima is ready for input.".
- Closing a window while the floating Find and Replace dialog was open
  wrote to memory that had already been freed, which could crash wxMaxima
  as the window closed.
- Stopping Maxima no longer freezes wxMaxima for two seconds. That
  happened on Linux and macOS every time Maxima was restarted or a window
  was closed, at the end of every `--batch` run, and when opening a file in
  another folder made a new Maxima necessary. Closing a worksheet whose
  Maxima wasn't running (any more) made wxMaxima, if run as root, send a
  kill signal to process 1, too.
- An attached program whose name ends in a blank and a dot ("setup.exe .")
  was opened instead of refused: the check saw the extension "exe ", while
  MS Windows drops the trailing blank and dot, saving and running the file
  as "setup.exe". Attachments came with 26.12.1.
- Saving a worksheet with an image wxMaxima can't show (a damaged file, or a
  WebP or TIFF image on a build without that decoder) replaced the image with
  the "Cannot render" picture, once it had been on screen. The image's data is
  now kept, so another wxMaxima can still show it. Printing, the PDF export
  and copying it as RTF show the "Cannot render" picture as the worksheet
  does; an SVG image like that used to be left out and trip error messages.
- A change made in the configuration dialog now takes full effect in every
  open wxMaxima window. The other windows used to pick up only part of it:
  fonts, the toolbar, menu shortcuts and what Maxima is told (plot format,
  where help is shown, ...) stayed as they were until a restart.
- Closing the configuration dialog with "Cancel" stored some of what had
  been changed in it anyway: style changes, imported settings, or "reset
  to defaults". Closing it also reset the zoom new windows open with to
  100%.
- "Copy for Octave/Matlab" on whole cells copied nothing; it now copies
  their output, and the text of text cells and headings as comments.
- Copying output that is broken into lines, as a result too wide for the
  window is, put it on the clipboard several times, once with a fraction's
  numerator or denominator missing its parentheses: (a+b)/c came out as
  a+b/c. The same mistake made the description of such output that a PDF
  export gives screen readers wrong.
- In output that is broken into lines, a drag that started in a fraction's
  numerator, or at a parenthesis, ended where the numerator or the
  parenthesis did; now it selects what it crosses. A fraction selected as a
  whole there was not highlighted, and copying it as .wxm code or for
  Octave/Matlab or FriCAS left it out.
- A selection that started inside a fraction or parentheses broken into
  lines stayed highlighted where it had been once a wider window showed them
  in 2D, and copying it copied part of it. Such a selection is now dropped.
- Moving a section in the table of contents, or cutting and pasting cells,
  gave the cells new UUIDs, so a link to one of them (file.wxmx#UUID, "Jump
  to UUID") stopped finding it. Copied cells also lost the attributes a newer
  wxMaxima had saved with them.
- "Jump to UUID", opening file.wxmx#UUID and searching for a UUID didn't find
  a cell in a folded section. Now they find it and unfold the section.
- "Copy Previous Output" (Ctrl+U) put the output's label, (%o1), into the new
  cell, which then didn't evaluate, and of output without a label, as disp()
  prints it, only the last part. Now it copies the result of the cell's last
  statement, which % names, or all of an output without a label.
- "Copy as plain text" left out every part of an output that was broken
  into lines: of a fraction too long for the window only what came after
  it was copied. Between two lines of output it put an empty line. The text
  `wxoutputtofile()` writes had both problems, too.
- "Copy for Octave/Matlab" put a newline where the window had wrapped a
  long output, which ends the statement there: the rest of the line was a
  statement of its own, one starting with "+a" even a valid one, computing
  something else. Now such a line goes on with "...". Between two lines of
  output there is no empty line any more, and a limit is copied as
  limit(f,x,0) rather than limit(f,x->0).
- With code cells hidden ("Hide Code" in the toolbar), a code cell that was
  opened, pasted or copied was read as text until code cells were shown
  again: evaluating one whose code ended in a comment added a ";" after the
  comment, and a copied one had no colours in RTF.
- A worksheet in which a page break was marked as hidden crashed wxMaxima
  as soon as it was opened, and so did a click on a page break where other
  cells have their fold triangle.
- Log messages showed a file name containing characters outside ASCII (a
  home directory like "Jürgen") as garbled characters on MS Windows, and as
  nothing or "(null)" where the locale is "C".
- A plot's right-click menu offers "Restrict Maximum size", "Set image
  resolution" and "Change Image...", but for a plot in a code cell's output
  they did nothing: they only worked for images inserted with Cell > Insert
  Image.
- A `--batch` run over several files no longer starts them all at once: each
  file gets a window and a Maxima of its own, and a run over a directory of
  worksheets started a Maxima for every one of them, which then fought for
  the processor and the memory. Now as many files are evaluated at a time as
  the computer has processor cores, and the next one starts when one of them
  is done. The new option `--jobs=<n>` sets how many.
- On MS Windows the cursor keys, Backspace and Delete treated an emoji and
  every other character outside the Basic Multilingual Plane (like the
  mathematical letter 𝑥) as two characters: Backspace deleted half of it,
  and a worksheet holding half a character could no longer be saved
  ("Produced invalid XML"); saving it as .wxm silently left out the line.
  Alt+X, which turns the hex number in front of the cursor into its
  character, could produce the same, made U+F600 of `1f600` on MS Windows,
  and now leaves numbers that name no character alone. It also didn't mark
  the cell as changed and couldn't be undone. Such half characters are now
  saved as U+FFFD, the replacement character.
- A repeated regex search for something that can be empty, like `^`,
  stayed at the start of the cell it had found first.
- Ctrl+Insert with the cursor at the start of a cell and nothing selected
  replaced what the clipboard held with the cell's first character.
- Tab with a selection inside a line of code deleted the selected text, except
  on a cell's last line, where it indented the line; Shift+Tab deleted it,
  too. Now Tab replaces such a selection by a tab and Shift+Tab dedents the
  line. Indenting a line that is wrapped to fit the window put the tab in the
  middle of its text.
- "Insert % before an operator at the beginning of a cell" did nothing while
  "Auto-insert closing parenthesis" was off, and put a "%" in front of an
  operator that began a text cell.
- Enter with whole cells selected opened a code cell holding their text,
  prompts and results included, after the first of them. It now opens an
  empty cell below them. With a part of an output selected, Enter still
  makes it the input of a new cell.
- Ctrl+Shift+End with the horizontal cursor above the first cell selected
  nothing, instead of every cell.
- Shift+Up at the start of the worksheet's first cell selected nothing and
  took the cursor away. It now selects that cell, as Shift+Down does at the
  end of the last one.
- Cutting cells that included the one Maxima was evaluating only copied them:
  that cell can't be deleted. Cut is now greyed out for such a selection.
- Redoing a merge of cells while Maxima evaluated one of them put their text
  into the first cell and left the cell, too, so its text was there twice.
  Undo and Redo now wait until Maxima is done with every cell they'd delete.
- The list of Maxima's demos, which the context menu uses to offer showing one,
  could be emptied just after it had been read: the thread reading the
  built-in commands at the same time emptied every list when it started.
- A change to a cell that held one character or none couldn't be undone once
  the cursor had left the cell: Ctrl+Z undid something older instead. Only a
  cell just made by typing its first character still skips that step.
- A key that the worksheet handed to an open completion popup went on to the
  cell afterwards, too, even if the popup had used it: Enter completed the word
  and then reached the cell as a key press of its own.
- Copied cells come without their code cells' output, which describes what
  Maxima answered where they were evaluated. The code cells a copied heading
  had folded away kept theirs, though, and pasted back with it.
- Help > Anonymize Code for Bug Report left the code alone that a selected
  heading had folded away, and so did anonymizing the whole document: the
  original names stayed in the file that was to be shared. Forget Known
  Answers skipped such cells, too.
- Choosing a directory in the file name completion, with Enter or a
  click, could crash wxMaxima if that directory held a single file or
  nothing. PageDown in the completion list moved 7 entries from the first
  one instead of 8.
- Undoing Divide Cell took two Ctrl+Z, and after the first the cell's
  second half seemed lost. In the cell below one in which Maxima asked a
  question, the second half became the answer instead of a cell.
- While Maxima asked a question, pasting an image where typing answers it
  crashed wxMaxima if a click elsewhere had stopped the worksheet from
  following the evaluation; otherwise the image ended up in the question's
  output. It now gets an image cell of its own, and so does a text cell or
  heading inserted there. Text typed, pasted or dropped there, or a symbol
  inserted from a sidebar, was lost instead of answering the question.
- Replace All put the cursor into every cell in turn to replace there. That
  unhid every hidden cell and showed hidden code cells, even if nothing was
  replaced, and left the cursor in the last cell of the worksheet. Undoing
  it took a Ctrl+Z per cell, the first of which only undid the last cell.
  Now one Ctrl+Z undoes it, and the cursor stays where it was, or, if
  something was replaced, the caret is put below the cell it was in.
- The PDF export's wxPdfDocument computed the checksum of every font it
  embeds with a signed integer overflow, which C++ leaves undefined (the
  sanitizer build reported it); it sums unsigned now.
- wxMaxima's memory use grew a little each time the worksheet was laid out
  again, which every change of the window's size or of the zoom does: every
  piece of text kept every size it was ever measured at, in a cache nothing
  read any more since 2020. 2000 numbers took 6 MB more per 200 such layouts.
- A number with more digits than are displayed showed no exponent: with
  fpprec:200, %pi*10^-50 looked like %pi ("3.141 592 …[170 digits]"). The
  exponent is shown after the digits left out now, and "[N digits]" counts
  those digits; it counted 30 too few (left over from when the last digits
  were shown, too). Broken into lines, a long bigfloat keeps its exponent
  whole now; it was split into digit groups ("b−5 0").
- Moving cells in the table of contents, cut and paste, printing and the
  exports work on copies of the cells, which lost a cell's hidden tooltip
  markers (right-click menu) and the missing frame of an image from an old
  worksheet: the markers and the frame came back, also after saving.
- Output lines were broken about a label's width (60 pixels at the
  normal zoom) before the window's right edge, wasting room on every line.
  A wide matrix therefore started on a line below its label, and on paper
  it was shrunk or split into blocks of columns more than the page needed.
- The LaTeX export and Copy as LaTeX wrote a product of a name of several
  letters, shown as "aa b", as "aab", which reads as one name: the thin
  space meant for it only appeared where a line was broken right after the
  hidden multiplication sign, and there also between names of one letter
  each.
- Opening a worksheet whose cell tags were damaged showed an assertion
  dialog ("Math Cell that claims to have no group Cell it belongs to").
- "Restrict Maximum size" now works in centimetres, as its fields said:
  it took the numbers as inches, its title said millimetres, its height field
  showed the image's height in pixels (and saved that as the limit), and a
  limit lost everything after the decimal point. A worksheet lost its limits
  when opened in a language with another decimal separator than the one it
  was saved in.
- A fraction too long for one line no longer draws the powers of one line
  over the line above it, in the worksheet and in copied or exported
  images alike.
- The "Cannot render" picture of an image wxMaxima can't show no longer
  puts a log time stamp and "Warning:" in front of the reason.
- New: "Copy for FriCAS" in the Edit menu and the right-click menu copies
  the selection as code for the FriCAS computer algebra system, translating
  what is easy to get right (assignments, `inf`, `diff()`, the limits of
  `integrate()`/`sum()`/`limit()`, matrices, ...).
- Building again after editing the manual now regenerates its HTML, PDF
  and EPUB versions; they used to stay as first built.
- New: `wxoutputtofile("file.svg")` writes the output of the cell it runs
  in into a file -- a formula or a plot as PNG, JPEG, BMP, XPM, SVG, EMF
  (on Windows) or PDF, chosen by the file's extension, with an optional
  `scale`. What Maxima can't do on its own: making a picture of its
  results for a paper or a presentation from within the worksheet.
  `showlabels=false` leaves out the `(%o1)` labels, and `width=800`
  makes a bitmap or SVG that many pixels wide. It also writes the other
  formats the "Copy as" menu offers: LaTeX (`.tex`), Typst (`.typ`),
  plain text (`.txt`), Octave/Matlab (`.m`), a matrix as CSV (`.csv`),
  MathML (`.mml`), RTF (`.rtf`), HTML (`.html`) and an animation as GIF
  (`.gif`).

- The manual points to Michel Gosse's TeXstudio macros, which run
  Maxima from inside a LaTeX document.
- A build with unit tests compiles wxMaxima's sources once instead of
  twice: the program and the tests now link the same objects.
- The right-click menu offers "Help on" for `wxworksheettopdf()` and
  `wxplot_usesvg`, too.
- New commands `wxcolor(expr, color)` and `wxremcolor(expr)`: like `box()`
  and `rembox()`, but `wxcolor()` draws an expression in a colour instead of
  framing it, and `wxremcolor()` takes the colours off again.
- New command `wxtooltip(expr, text)`: returns `expr` unchanged and gives
  the output of its command a tooltip showing `text`. The tooltip is a
  one-off: `%` and later calculations see the plain expression.
- `wxcolor(expr, color, once=true)` colours an expression for one display
  only: afterwards `%` and the output label hold it without that colour.
- The LuaLaTeX export tests no longer all fail with TeX Live 2025, whose
  LuaTeX refuses to let luaotfload write its font cache into the build
  directory unless that directory is TEXMFVAR (GH #2806).

# 26.12.2

This release comes out of a search for bugs across the whole program, again
done with substantial help from the AI assistant **Claude**: well over a
hundred fixes, two of them for security holes. Everybody should update:

- **Opening a prepared .wxmx file could run arbitrary code** in 26.12.1 and
  earlier, without anything being evaluated, and another one could show,
  and on saving include, a file from the user's disk.
- **The Windows builds speak the user's language again**: 26.12.1 and all
  earlier Windows releases contained no translations at all.
- On Windows wxMaxima could stop drawing anything after a while of
  selecting and clicking (since 26.12.1).

Beyond the fixes: worksheets can be put under version control as text,
text can be coloured, every menu entry can get a keyboard shortcut of its
own, a new sidebar lists the attachments and plots of a worksheet,
animations are saved as animated PNGs, tables with long strings wrap like
in a web browser, cells with many statements are evaluated about ten
times faster, and plots with a lot of data no longer freeze the worksheet.

## Security

- Opening a prepared .wxmx file could run arbitrary code: the names of the
  variables the file watches went to Maxima without their quotes being
  escaped, and so did the name of the file and its folder.
- A prepared .wxmx file could contain an animation that shows, and on
  saving includes, an image or gnuplot file from the user's disk instead of
  one from the .wxmx file.
- Opening a damaged or hostile worksheet no longer crashes on an empty
  user-defined label, runs out of memory on images with absurd sizes or
  freezes on a list of thousands of variables to watch. The HTML export no
  longer lets names and image types from the worksheet's file end up as
  code in the web page.
- Autosaving a worksheet as a temporary file writes it to a directory only
  the user can read, no longer leaves empty files behind, and keeps the
  previous autosave if a new one fails.
- MCP server: a malformed request no longer makes wxMaxima exit, and a long
  answer is no longer cut off if the client reads it slowly.

## Windows

- The Windows builds contain their translations again: the build machine
  lacked gettext, so 26.12.1 and earlier Windows releases had none at all
  (GH discussion #2784).
- wxMaxima could stop drawing anything: the worksheet wasn't repainted any
  more, its scrollbars didn't react and the menus opened as narrow white
  boxes. Every click, and dragging a selection even more, used up some of
  the 10000 drawing resources Windows allows a program.
- Closing wxMaxima shortly after it showed a desktop notification could
  leave an invisible wxmaxima.exe running until the notification timed
  out. `--batch` runs no longer show notifications at all.
- The diff viewer's scrolling by lines or pages no longer sends the other
  file's view back to the top, characters beyond U+FFFF work in the
  Unicode sidebar, and the status bar's CPU load takes the number of CPUs
  into account.

## New

- Worksheets in version control: `wxmaxima --print-wxm sheet.wxmx` prints a
  worksheet as .wxm text, and `wxmaxima --textdiff a.wxmx b.wxmx` prints a
  unified diff of two worksheets, without a display and without Maxima, so
  git can show what changed in a .wxmx file (`git config diff.wxmx.textconv
  "wxmaxima --print-wxm"`). The manual's new section "Worksheets in version
  control" covers git, Mercurial and TortoiseSVN. `--export` now also
  writes .wxm and .wxmx files.
- Text cells, titles and headings can have coloured text (the new "Text
  color" toolbar button). The colour is saved in the .wxmx file and copied
  along, also as RTF and HTML; "Automatic" follows the style and dark mode.
- Every menu entry can be given a keyboard shortcut of one's own, or have
  its shortcut taken away, in the new "Keyboard shortcuts" tab of the
  configuration dialog (GH #490).
- A sidebar "Attachments and Plots" (View → Sidebars) lists the files
  attached to the worksheet and shows thumbnails of its plots and images,
  labelled with the file they were drawn into. Clicking an entry jumps to
  it, double-clicking opens it, and its context menu copies, saves or
  enlarges it. It costs nothing while it is closed.
- Animations can be saved as animated PNGs (APNG), now the default, which
  keep every colour and transparency; the HTML export uses them too. An
  APNG inserted or dropped onto the worksheet becomes an animation.
- A matrix used as a table that is too wide for the window or the page
  wraps its long strings, the way a web browser lays out a table.
  `wx_matrix(..., wrap=false)` keeps one matrix's strings on one line.
- The window a double-click on a plot opens can fit the plot to its width
  or height, so a very wide plot can be read by scrolling sideways.
- Copying an SVG plot offers the original SVG on the clipboard, too.
- Advice for AI assistants on writing good Maxima: `wxmaxima
  --print-skill` prints it as an agent skill file, the MCP server offers it
  as `maxima_style_guide`, and the AI chat sidebar hands it to the AI.
- A command-line run (`--batch`, `--export`) says on stderr why it stopped:
  a Maxima error and the cell it happened in, a question nobody can
  answer, a file that couldn't be opened or exported. Such a run also no
  longer takes the keyboard focus; its window comes to the front only if
  it stops on an error and waits for the user.
- A `.mac` export writes the Unicode operators wxMaxima accepts in code
  (≥, ≠, ·, ², ...) the way plain Maxima reads them, so `batch()` can run
  it.
- With the appearance set to "Follow system", the worksheet switches
  between light and dark while wxMaxima is running (GH #2826).

## Speed

- A plot made from a lot of data could freeze the worksheet for seconds, as
  laying it out waited until its gnuplot data had been compressed for
  saving. It no longer waits, and compressing is several times faster.
- The "memory limit per plot" for the gnuplot files saved with a worksheet
  had been ignored since 2023. It applies again, to source and data
  together, with a default of 4 MB instead of 12 (a value saved by older
  versions isn't carried over).
- A cell with many statements is evaluated about ten times faster: each
  statement used to take ~116 ms even when Maxima answered at once, now
  ~10 ms (GH #2828).
- Very long code cells with automatic line breaks, like a pasted matrix with
  100000 characters, no longer freeze wxMaxima when opened or edited, and
  cells with many different names are displayed faster.
- 32-bit builds no longer freeze as soon as something is selected while a
  code cell is on screen.

## Display

- Limits (`'limit(f(x),x,0)`) are drawn again: since 26.06 there was only an
  empty space in their place. A definite integral too wide for the window
  shows its limits again.
- An image file's own resolution is respected, so a 300 dpi photo or scan
  is now shown, printed and exported at its real size; images in a .wxm
  file are no longer 4/3 as large as in a .wxmx. Plots keep their size.
- Scalable (SVG) plots are off by default again, as the SVG renderer
  refuses to draw some plots. They can be switched on in the configuration
  dialog or for the session with "Plot → Scalable plots".
- Operators defined with `infix()`/`prefix()` get the parentheses their
  binding power needs, `nofix()` operators no longer look like `name()`,
  `Alpha_1` is no longer a lowercase alpha, and a quoted loop no longer ends
  in a Lisp error.
- Out of the box, output was cut off after 600 instead of 5000 parts.
- A selection in text Maxima printed is highlighted again, and the tint of
  the statement being evaluated no longer stays on a cell.

## Copy, paste and export

- Copying output that is broken into lines as text or for Octave/Matlab
  gives each part once; some were missing, others there twice.
- Output copied as RTF, for example into Word or LibreOffice, had every
  symbol in a paragraph of its own. Formulas in Word have their "lim",
  binomials no fraction bar, and sums keep their parentheses.
- Cells copied from a dark worksheet are drawn in the light colours, as
  printing is: Inkscape showed a black bar and light grey text.
- Copied code cells no longer bring their plots along when pasted back:
  evaluating the pasted cell draws them anew.
- The HTML export and "Copy as HTML" use the fonts and colours of the
  worksheet's styles (GH #2840).
- The LaTeX export writes plots as vector PDFs again, keeps the indentation
  of code cells (GH #2817), and a code line starting with "[" no longer
  stops LaTeX (GH #2785). Exporting an empty image cell no longer crashes.
- A worksheet containing a control character can be saved as .wxmx again.
- Pasting LaTeX and MathML: products and powers of matrices use "." and
  "^^", `f^{(4)}(x)` is a derivative, and `\mathrm{sin}\,x` is understood.
  A list pasted from Google Docs or Word no longer puts each bullet on a
  line of its own.
- An animation consisting of a single frame is no longer lost when its
  worksheet is opened again.

## Editing and evaluation

- Undo: typing after an undo no longer loses text, skips a step or lets
  Redo overwrite the new text; undo after an action that changed nothing
  no longer crashes. Merging cells can be undone.
- Ctrl+Delete deletes the word after the cursor; Page Up/Down move by a
  page inside a long cell; Escape from word completion no longer leaves
  the word selected for the next key to replace.
- Folded sections: converting, moving, merging or dividing a folded heading
  no longer deletes or misplaces the cells folded away below it, deleting
  one takes its cells out of the evaluation queue, and appended cells no
  longer hide in it.
- Pressing "Evaluate" while Maxima worked on a statement whose question had
  been answered sent the answer again and skipped the next statement.
- "Evaluate Cells Below/Above" work at the document's edges, and
  continuing after an error also works after unmatched parentheses.
- Find and Replace: no more hang on regular expressions that match nothing,
  the search wraps around properly, "Replace" with nothing selected does
  nothing, and the dialog's settings are kept.
- Pasting cells while others are selected replaces them, and pasted cells
  no longer scroll out of sight.
- A cell containing a full-width plus or minus sign no longer freezes
  wxMaxima, and a comment ending in `\*/` ends there, as in Maxima.

## Menus, wizards and sidebars

- About twenty menu entries and wizards that did something else than they
  say or sent Maxima a command it rejects were fixed, among them "Compile
  function...", "Find Minimum...", the `quad_qagi()`/`quad_qawo()` wizards
  and the plot wizards opened on an existing command.
- The histogram and box plot commands no longer need `load(descriptive)`
  first, and `wxdraw_list()` shows its plots again.
- Sidebars: "Previous/Next Command" were swapped, the table of contents
  worked on the wrong chapter when filtered, and the variables sidebar is
  readable in dark mode.
- Configuration dialog: importing settings from a file works again (it
  stored every setting as "0" or "1"), "Display all digits" sticks, and
  environment variables for Maxima take effect even if already set.
- The entries of the last Help > Demos submenu work, and the diff viewer
  finds cells by their UUID again. Many smaller fixes are not listed here.

## Building and testing

- The draw and lualatex tests no longer fail at random in a parallel
  `ctest -j` run, such as a Debian package build (GH #2806, #2807, #2808).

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
