// Shared helper for the fuzz harnesses.
//
// wxGTK routes font/DC work through GTK, which needs an X display. Locally we run
// the fuzzers under `xvfb-run` (so DISPLAY is already set). In a headless
// environment such as OSS-Fuzz there is no display, so we start our own Xvfb
// once during initialization. No-op when a display is already available.
#ifndef WXM_FUZZ_INIT_H
#define WXM_FUZZ_INIT_H

#include <cstdio>
#include <cstdlib>
#include <unistd.h>
#include <wx/string.h>

static inline void EnsureDisplay() {
  // Only checks whether these are set, never uses their value.
  if (getenv("DISPLAY") || getenv("WAYLAND_DISPLAY")) // flawfinder: ignore
    return;
  // Best-effort: requires Xvfb to be installed (the OSS-Fuzz Dockerfile does).
  // Fixed literal command, no external input reaches it, and this only ever
  // runs inside the fuzzer's own sandboxed harness.
  if (system("Xvfb :99 -screen 0 1280x1024x24 >/dev/null 2>&1 &") == 0) { // flawfinder: ignore
    setenv("DISPLAY", ":99", 1);
    sleep(1);   // let Xvfb come up before GTK connects
  }
}

/*! A failed wxASSERT/wxCHECK is a finding: report it and abort

  libFuzzer then reports the input as a crash, with the assertion's place in
  the stack trace. Left to wxWidgets, an assertion in a GUI harness opened a
  modal dialog nobody could click, and libFuzzer reported the input as a
  timeout 25 seconds later (fuzz_mathparser, 2026-12). Install it with
  wxSetAssertHandler(AbortOnWxAssert) before wxWidgets is initialised.
*/
static inline void AbortOnWxAssert(const wxString &file, int line, const wxString &func,
                                   const wxString &cond, const wxString &msg) {
  fprintf(stderr, "wx assertion failed: %s:%d %s: %s %s\n", // flawfinder: ignore -- constant format string
          static_cast<const char *>(file.utf8_str()), line,
          static_cast<const char *>(func.utf8_str()),
          static_cast<const char *>(cond.utf8_str()),
          static_cast<const char *>(msg.utf8_str()));
  abort();
}

#endif
