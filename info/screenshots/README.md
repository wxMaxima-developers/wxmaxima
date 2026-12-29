# The manual's screenshots

Most images in `info/*.png` are made by wxMaxima itself, from the scenes in
`scenes/`, so that they can be regenerated whenever the program's look
changes instead of being redone by hand.

## Regenerating them

```sh
cmake -S . -B build -G Ninja
ninja -C build screenshots
```

This needs Maxima, gnuplot and `xvfb-run`, and overwrites `info/<scene>.png`
in the source tree. Look at the result before committing it: a scene that
failed leaves its old image in place and makes the target fail.

To make a few scenes only, or to write them elsewhere, run the script
directly:

```sh
xvfb-run -a -s "-screen 0 2400x1600x24" \
    sh info/screenshots/make-screenshots.sh build/src/wxmaxima /tmp/shots InputCell SidePanes
```

`--language=<lang>`, as the script's first argument, makes them in that
language.

The virtual screen has to be larger than the biggest scene's window: parts of
a window outside the screen come out black.

## Screenshots in other languages

The translated manuals of the languages in `WXM_SCREENSHOT_LANGUAGES`
(`info/CMakeLists.txt`) show screenshots of a wxMaxima in that language,
kept in `info/<lang>/`. They are the same scenes, made with wxMaxima's
`--language` option:

```sh
ninja -C build screenshots-de          # one language, into info/de/
ninja -C build screenshots-localised   # all of them
```

The system needs the language's locale (`locale -a`; on Debian and Ubuntu
`sudo locale-gen de_DE.UTF-8`), and the build needs gettext for the
catalogue, which `screenshots-<lang>` builds first. Without either,
wxMaxima has no translation to show, and since 2026-12 it then refuses to
make a `--language` screenshot instead of making an English one: the
weekly workflow, which only built `wxmaxima`, had been proposing English
images as every language's for weeks. The `screenshots` GitHub workflow has every locale, makes the English images and
every set on one machine, so that they look alike, and opens a pull request
with them.

That workflow runs every Monday, and by hand (Actions > screenshots > Run
workflow). The scenes come out pixel for pixel the same from one run to the
next, so a week in which nothing changed proposes nothing, and an image
whose pixels are those on `main` is left out even if its file differs. The
weekly run reuses the branch `screenshots/weekly`: an unmerged proposal gets
updated, not joined by another pull request. A pull request a workflow opens
doesn't start the CI jobs; close and reopen it if they should run.

When the manual is built, a translated manual whose language has a set gets
its image references rewritten to `<lang>/<name>.png`
(`info/LocaliseManualImages.cmake`). An image the set lacks -- one of those
still made by hand, or a scene added later -- stays the English one, so a
set never has to be complete. A scene that shows no translated text (a
table, a plot) comes out byte for byte like the English image; the
`screenshots-<lang>` targets don't keep such a copy (`--english` of
`make-screenshots.sh`), since the manual would show the same picture anyway
and every package would carry it once per language (rpmlint fails the RPM
on that, `files-duplicated-waste`). The translated text of the manual itself is
untouched: `info/wxmaxima.<lang>.md` keeps pointing at `./<name>.png`.

The committed HTML manuals (`info/wxmaxima.<lang>.html`, for builds without
pandoc) are different: the weekly translation refresh bakes the paths into
them, and a picture this workflow adds or drops later would leave them
naming a file that isn't there. So the workflow's `sync_html_manuals` step
rewrites their references to match `info/<lang>/`
(`info/SyncManualPictures.cmake`) and commits them with the pictures, and
the ctest `manual-pictures-in-step` fails if the two ever disagree. After
adding or removing a picture by hand, run
`cmake -DINFO_DIR=info -P info/SyncManualPictures.cmake`.

A scene's worksheet is English unless there is a translated one in
`scenes/<lang>/<name>.wxm` (or `.wxmx`), which `--language=<lang>` then uses
instead. The settings (`<name>.ini`) are shared by all languages.

To add a language: add it to `WXM_SCREENSHOT_LANGUAGES` and to the
`generate_locales` step of `.github/workflows/screenshots.yml`, then make its
set.

## How a scene works

A scene is `scenes/<name>.ini`, plus `scenes/<name>.wxm` or `.wxmx` if it
shows a worksheet. The script runs

```sh
wxmaxima --ini=<common.ini + name.ini> --screenshot=<name>.png [<name>.wxm]
```

with a fresh `HOME` and `MAXIMA_USERDIR`, so that nobody's own settings end
up in the picture. wxMaxima evaluates the worksheet, waits until Maxima is
idle, captures the image and exits without asking to save.

- `common.ini` holds the settings every scene shares. Its keys are top-level
  keys, so they come before the scene's own groups.
- The scene's `[Screenshot]` group says what to capture:
  - `show=window` (the whole window), `worksheet`, `cells` (only the
    worksheet's content, trimmed to it), `pane:<name>` (one sidebar) or
    `config:<page>` (a page of the configuration dialog).
  - `sidebars=` a comma-separated list of the sidebars to open, and
    `sidebarWidth=` their width.
  - `width=` and `height=` the window size.
  Any other configuration key can be set in the scene's `.ini` too.
- An `[Animation]` group makes the screenshot an animated PNG; see below.
- `wxmaxima-init.mac` is loaded before the scene starts, so that loading
  packages (and the compiler notes some Lisps print meanwhile) doesn't show.
- Files a scene loads (`Quadratic.mac`, `wxMaximaLogo.png`) are copied into
  the directory the scene runs in, which has a short name because a scene
  like `BatchImage` shows the path.

## Animated screenshots

A scene with an `[Animation]` group shows the program in action, for
example a command being typed and evaluated (`EvaluateCell`):

```ini
[Screenshot]
show=cells
[Animation]
step1=type:integrate(x*sin(x), x);
step2=pause:600
step3=key:shift+return
step4=wait
```

Once the scene is ready, wxMaxima carries out the steps one after another
and takes a frame after each of them:

- `type:<text>` types the text, one frame per character. Only ASCII; the
  keystrokes are real input (wxUIActionSimulator), so autocompletion and
  the automatic closing of brackets happen as they do for a user.
- `key:<key>` presses a key, with modifiers: `shift+return`, `ctrl+space`,
  `escape`, `up`, `f1`, `a` ... (`wxm::ParseKey()` has the list). Menu
  shortcuts work, since the toolkit sees a real keystroke.
- `wait` waits until Maxima and the evaluation queue are idle.
- `pause:<ms>` shows the last frame that much longer.

`typingMs`, `stepMs`, `firstMs` and `lastMs` in the same group say how long
a typed character, the frame after a key or a wait, the first and the last
frame are shown.

The result is still `<name>.png`, but an *animated* PNG (APNG): browsers
play it, while everything that doesn't know APNG -- the PDF manual, wxHtml,
ImageMagick's `identify` that sizes the images in the HTML manual -- sees an
ordinary PNG of the last frame. So the manual's build needs no change for
an animation, and a translated manual falls back to the English one as for
any other image. Writing the file is `src/Apng.cpp`; GIF wasn't used because
the PDF can't show one and it has only 256 colours.

Animations need `show=worksheet` or `show=cells`: their frames are read
from the worksheet's window (`wxm::ClientAreaImage()`), because wxGTK's
screen DC, which a still uses, returns the same picture on every read after
the first. A scene with `show=cells` is cropped to what any frame shows. The
cursor doesn't blink while an animation is recorded, and the mouse pointer
is moved into a corner of the worksheet, since without a window manager
the X server sends keystrokes to the window under it.

Like the stills, an animation comes out byte for byte the same every time
(checked with three runs), which the weekly workflow relies on. A frame is
taken a fixed time after a key, so Maxima's answers are held back from a
key until its frame is taken: otherwise the frame after Shift+Return would
show the result on a fast machine and the running calculation on a slow
one. The workflow compares images with `same-pixels.py`, which looks at
every frame; ImageMagick's `compare` only reads an animation's last one.

## Still made by hand

`horizontal-cursor-only.png`, `horizontal-cursor-between-cells.png`,
`ezUnits.png` and `Sidepane-TOC-convert-headings.png` show the program in the
middle of an interaction. The first three could now be animations; the
last needs a context menu, which keystrokes into the worksheet can't open. The logo,
`maxima_screenshot.png` (plain Maxima in a terminal) and the locale warning
aren't wxMaxima windows at all.
