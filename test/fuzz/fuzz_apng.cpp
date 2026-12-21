// Coverage-guided libFuzzer harness for the animated-PNG reader
// (src/ApngReader.{h,cpp}): an APNG inserted into or dropped onto a worksheet
// is a file from anywhere, and the reader takes it apart chunk by chunk,
// rebuilds every frame as a PNG of its own for wxImage, and composites the
// frames itself -- offsets, sizes and pixel loops that come from the file.
//
// Needs nothing but wxBase and wxCore's image code: no display, no Xvfb, and
// it builds from three source files in seconds.
//
// The input is the file. Besides crashes, ASan reports and wxWidgets
// assertions (which this harness turns into aborts) it checks properties of
// what the reader returns; a violated one aborts with a message saying which.
#include "Apng.h"
#include "ApngReader.h"

#include <wx/image.h>
#include <wx/init.h>
#include <wx/log.h>
#include <wx/mstream.h>

#include <cstddef>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <vector>

namespace {

[[noreturn]] void Fail(const char *what) {
  fprintf(stderr, "fuzz_apng: property violated: %s\n", what); // flawfinder: ignore -- constant format string
  abort();
}

void Check(bool condition, const char *what) {
  if (!condition)
    Fail(what);
}

//! A failed wxASSERT/wxCHECK is a finding, not something to log and go on
void AssertHandler(const wxString &file, int line, const wxString &func,
                   const wxString &cond, const wxString &msg) {
  fprintf(stderr, "fuzz_apng: wx assertion failed: %s:%d %s: %s %s\n", // flawfinder: ignore -- constant format string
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
  wxImage::AddHandler(new wxPNGHandler);
  return 0;
}

extern "C" int LLVMFuzzerTestOneInput(const uint8_t *data, size_t size) {
  {
    wxMemoryInputStream in(data, size);
    (void)wxm::IsApng(in);
  }
  wxMemoryInputStream in(data, size);
  const std::vector<wxm::ApngFrame> frames = wxm::ReadApng(in);
  if (frames.empty())
    return 0;

  Check(frames.size() <= wxm::apngMaxFrames, "more frames than the limit");
  const wxSize size0 = frames.front().image.GetSize();
  Check(size0.x > 0 && size0.y > 0, "an empty canvas");
  Check(static_cast<std::uint64_t>(size0.x) * static_cast<std::uint64_t>(size0.y) *
            frames.size() <= wxm::apngMaxTotalPixels,
        "more decoded pixels than the limit");
  const bool alpha = frames.front().image.HasAlpha();
  for (const auto &frame : frames) {
    Check(frame.image.IsOk(), "a frame that isn't an image");
    Check(frame.image.GetSize() == size0, "frames of different sizes");
    Check(frame.image.HasAlpha() == alpha, "some frames have alpha, some don't");
    Check(!frame.image.HasMask(), "a frame with a mask instead of alpha");
    Check(frame.delayMs >= 0, "a negative delay");
  }

  int delayMs = 0;
  const std::vector<wxImage> evened = wxm::EqualDelayFrames(frames, delayMs);
  Check(delayMs > 0, "EqualDelayFrames() returned no delay");
  Check(evened.size() >= frames.size() && evened.size() <= wxm::apngMaxFrames,
        "EqualDelayFrames() lost frames or made too many");

  // What our own writer makes of the frames reads back as the same
  // animation (alike frames merged, so maybe fewer of them).
  wxMemoryOutputStream out;
  Check(wxm::WriteApng(frames, frames.back().image, out),
        "the writer refused frames the reader returned");
  std::vector<unsigned char> written(out.GetSize());
  out.CopyTo(written.data(), written.size());
  wxMemoryInputStream again(written.data(), written.size());
  const std::vector<wxm::ApngFrame> reread = wxm::ReadApng(again);
  Check(!reread.empty() && reread.size() <= frames.size(),
        "what the writer made of the frames doesn't read back");
  Check(reread.front().image.GetSize() == size0,
        "the re-read animation has another size");
  return 0;
}
