// Coverage-guided libFuzzer harness for "Paste LaTeX/MathML as Maxima code"
// (src/MathImport.{h,cpp}). Its input comes from the clipboard -- that is,
// from any web page or document -- and MathML is converted on an ordinary
// paste into a code cell, so it is the parser of wxMaxima's that sees the
// least trustworthy input of all.
//
// Needs nothing but wxBase and wxXML: no display, and it builds in seconds.
//
// Input layout: the first byte selects the entry point, the rest is the text
// (UTF-8; anything that isn't valid UTF-8 is read as Latin-1, so that every
// byte sequence reaches the parsers).
//   0: MathToMaxima(), which tells MathML from LaTeX itself (what a paste does)
//   1: LaTeXToMaxima()
//   2: MathMLToMaxima()
//   3: MathMLToMaxima() of the text wrapped in <math>...</math>
//
// Besides crashes, ASan reports and wxWidgets assertions (which this harness
// turns into aborts) it checks that each conversion either succeeds or says
// why it didn't.
#include "MathImport.h"

#include <wx/init.h>
#include <wx/log.h>
#include <wx/msgout.h>
#include <wx/string.h>

#include <cstddef>
#include <cstdint>
#include <cstdio>
#include <cstdlib>

namespace {

class NullMessageOutput : public wxMessageOutput {
public:
  void Output(const wxString &) override {}
};

void Check(bool condition, const char *what) {
  if (!condition) {
    fprintf(stderr, "fuzz_mathimport: property violated: %s\n", what); // flawfinder: ignore -- constant format string
    abort();
  }
}

void AssertHandler(const wxString &file, int line, const wxString &func,
                   const wxString &cond, const wxString &msg) {
  fprintf(stderr, "fuzz_mathimport: wx assertion failed: %s:%d %s: %s %s\n", // flawfinder: ignore -- constant format string
          static_cast<const char *>(file.utf8_str()), line,
          static_cast<const char *>(func.utf8_str()),
          static_cast<const char *>(cond.utf8_str()),
          static_cast<const char *>(msg.utf8_str()));
  abort();
}

} // namespace

extern "C" int LLVMFuzzerInitialize(int *, char ***) {
  static wxInitializer init;
  if (!init.IsOk())
    abort();
  wxSetAssertHandler(AssertHandler);
  wxLog::EnableLogging(false);
  delete wxMessageOutput::Set(new NullMessageOutput);
  return 0;
}

extern "C" int LLVMFuzzerTestOneInput(const uint8_t *data, size_t size) {
  if (size == 0)
    return 0;
  const uint8_t mode = data[0] % 4;
  const char *text = reinterpret_cast<const char *>(data + 1);
  wxString input = wxString::FromUTF8(text, size - 1);
  if (input.IsEmpty() && (size > 1))
    input = wxString(text, wxConvISO8859_1, size - 1);

  wxm::MathImportResult result;
  switch (mode) {
  case 0:
    result = wxm::MathToMaxima(input);
    break;
  case 1:
    result = wxm::LaTeXToMaxima(input);
    break;
  case 2:
    result = wxm::MathMLToMaxima(input);
    break;
  default:
    result = wxm::MathMLToMaxima(wxS("<math>") + input + wxS("</math>"));
    break;
  }
  Check(result.Ok() || result.maxima.IsEmpty(),
        "a failed conversion returned Maxima code");
  Check(result.Ok() || !result.error.IsEmpty(),
        "a failed conversion has no message");
  return 0;
}
