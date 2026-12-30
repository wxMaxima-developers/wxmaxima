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
  What a worksheet file may claim about its images, animations and labels.

  A worksheet comes from anybody: it may be damaged, or made to do harm. So
  its images come from its own attachments and never from the user's disk, and
  no number in it may crash wxMaxima or make it ask for absurd amounts of
  memory.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/filename.h>
#include <wx/frame.h>
#include <wx/image.h>
#include <wx/log.h>
#include <wx/mstream.h>

#include "AttachmentSource.h"
#include "Configuration.h"
#include "Image.h"
#include "MathParser.h"
#include "SvgSize.h"
#include "cells/AnimationCell.h"
#include "cells/GroupCell.h"
#include "cells/ImgCell.h"
#include "dialogs/MaxSizeChooser.h"
#include "worksheet/Worksheet.h"

#include <limits>
#include <memory>
#include <string>

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;

//! A png of this size, as the bytes of its file
std::string Png(int width, int height) {
  wxImage image(width, height);
  wxMemoryOutputStream out;
  REQUIRE(image.SaveFile(out, wxBITMAP_TYPE_PNG));
  std::string bytes(out.GetLength(), '\0');
  out.CopyTo(bytes.data(), bytes.size());
  return bytes;
}

/*! Parses an output cell's XML as part of a worksheet with these attachments

  Returns the group, too: the cells need it as long as they live.
*/
struct Parsed {
  Parsed(const wxString &xml, AttachmentSource::Files files)
    : group(std::make_unique<GroupCell>(g_cfg, GC_TYPE_CODE)) {
    MathParser parser(g_cfg, AttachmentSource::FromMemory(std::move(files)));
    parser.SetGroup(group.get());
    cell = parser.ParseLine(wxS("<mth>") + xml + wxS("</mth>"));
  }
  std::unique_ptr<GroupCell> group;
  std::unique_ptr<Cell> cell;
};
} // namespace

SCENARIO("An animation's frames come from the worksheet's attachments") {
  GIVEN("an animation with a single frame") {
    Parsed parsed(wxS("<slide running=\"false\">a.png;</slide>"), {{wxS("a.png"), Png(12, 7)}});
    const auto *animation = dynamic_cast<AnimationCell *>(parsed.cell.get());
    REQUIRE(animation);
    THEN("the frame is there") {
      REQUIRE(animation->Length() == 1);
      CHECK(animation->GetOriginalWidth() == 12);
      CHECK(animation->GetOriginalHeight() == 7);
    }
  }
  GIVEN("an animation naming a file on disk") {
    const wxString file = wxFileName::CreateTempFileName(wxS("wxm_secret"));
    REQUIRE(wxImage(12, 7).SaveFile(file, wxBITMAP_TYPE_PNG));
    Parsed parsed(wxS("<slide running=\"false\">") + file + wxS(";</slide>"), {});
    const auto *animation = dynamic_cast<AnimationCell *>(parsed.cell.get());
    REQUIRE(animation);
    THEN("the file isn't read") {
      REQUIRE(animation->Length() == 1);
      CHECK(animation->GetOriginalWidth() != 12);
    }
    wxRemoveFile(file);
  }
  GIVEN("gnuplot files in the list of frames") {
    Parsed parsed(wxS("<slide running=\"false\">x.gnuplot;x.data;a.png;b.png;</slide>"),
                  {{wxS("a.png"), Png(12, 7)}, {wxS("b.png"), Png(12, 7)},
                   {wxS("x.gnuplot"), "plot 'x.data'"}, {wxS("x.data"), "1 2"}});
    const auto *animation = dynamic_cast<AnimationCell *>(parsed.cell.get());
    REQUIRE(animation);
    REQUIRE(animation->Length() == 2);
    THEN("running them needs the user's approval, as they come from a worksheet") {
      CHECK(animation->GnuplotSourceNeedsApproval());
    }
  }
}

SCENARIO("An animation shows the frame it was saved with") {
  const AttachmentSource::Files files{{wxS("a.png"), Png(5, 5)}, {wxS("b.png"), Png(5, 5)},
                                      {wxS("c.png"), Png(5, 5)}};
  const auto displayed = [&files](const wxString &frame) {
    Parsed parsed(wxS("<slide running=\"false\" frame=\"") + frame +
                  wxS("\">a.png;b.png;c.png;</slide>"), files);
    const auto *animation = dynamic_cast<AnimationCell *>(parsed.cell.get());
    REQUIRE(animation);
    REQUIRE(animation->IsOk());
    return animation->GetDisplayedIndex();
  };
  CHECK(displayed(wxS("0")) == 0);
  CHECK(displayed(wxS("2")) == 2);
  CHECK(displayed(wxS("3")) == 0);
  CHECK(displayed(wxS("-1")) == 0);
  CHECK(displayed(wxS("4294967297")) == 0);
}

SCENARIO("Asking an animation for a frame it doesn't have gives the last one") {
  Parsed parsed(wxS("<slide running=\"false\">a.png;b.png;</slide>"),
                {{wxS("a.png"), Png(5, 5)}, {wxS("b.png"), Png(5, 5)}});
  auto *animation = dynamic_cast<AnimationCell *>(parsed.cell.get());
  REQUIRE(animation);
  animation->SetDisplayedIndex(2);
  CHECK(animation->GetDisplayedIndex() == 1);
}

SCENARIO("An animation without frames can be asked about them") {
  Parsed parsed(wxS("<slide running=\"false\"></slide>"), {});
  auto *animation = dynamic_cast<AnimationCell *>(parsed.cell.get());
  REQUIRE(animation);
  CHECK(!animation->CanExportSVG());
  CHECK(!animation->CanPopOut());
  CHECK(animation->GnuplotSource().IsEmpty());
  CHECK(!animation->GnuplotSourceNeedsApproval());
  animation->ApproveGnuplotSource();
}

SCENARIO("Labels and character codes a worksheet can contain") {
  GIVEN("user-defined labels, as wxMaxima 17.04 saved them") {
    CHECK_NOTHROW(Parsed(wxS("<lbl userdefined=\"yes\"></lbl>"), {}));
    CHECK_NOTHROW(Parsed(wxS("<lbl userdefined=\"yes\">x</lbl>"), {}));
    CHECK(Parsed(wxS("<lbl userdefined=\"yes\">(abc)</lbl>"), {}).cell->ToXML()
          .Contains(wxS("userdefinedlabel=\"abc\"")));
  }
  GIVEN("character codes") {
    CHECK(Parsed(wxS("<ascii>65</ascii>"), {}).cell->GetValue() == wxS("A"));
    CHECK(Parsed(wxS("<ascii>960</ascii>"), {}).cell->GetValue() == wxString(wxUniChar(960)));
    for (const auto *code : {"0", "-5", "55296", "1114112", "99999999999"}) {
      INFO(code);
      CHECK(Parsed(wxS("<ascii>") + wxString(code) + wxS("</ascii>"), {}).cell->GetValue() ==
            wxString(wxUniChar(0xFFFD)));
    }
  }
}

SCENARIO("An image cell without an image can be exported to LaTeX") {
  const auto cell = std::make_unique<GroupCell>(g_cfg, GC_TYPE_IMAGE);
  REQUIRE(cell->GetLabel() == nullptr);
  const wxString dir = wxFileName::CreateTempFileName(wxS("wxmimg"));
  REQUIRE(wxRemoveFile(dir));
  std::size_t count = 0;
  CHECK_FALSE(cell->ToTeX(dir, wxS("image"), &count).Contains(wxS("includeimage")));
  wxFileName::Rmdir(dir);
}

SCENARIO("Images can't get absurdly big") {
  GIVEN("a size") {
    CHECK(Image::LimitedSize(640, 480.7, false) == wxSize(640, 480));
    CHECK(Image::LimitedSize(0, 480, false) == wxSize(1, 1));
    CHECK(Image::LimitedSize(std::numeric_limits<double>::quiet_NaN(), 5, false) ==
          wxSize(1, 1));
    CHECK(Image::LimitedSize(1e300, 1e300, true).x <= 32000);
    // The shape is kept
    const wxSize wide = Image::LimitedSize(2e6, 1e6, false);
    CHECK(wide.x * static_cast<double>(wide.y) <= 50e6);
    CHECK(wide.x / static_cast<double>(wide.y) == Approx(2).epsilon(0.001));
    // A page at 1200 dpi is fine on paper
    CHECK(Image::LimitedSize(9900, 14000, true) == wxSize(9900, 14000));
  }
  GIVEN("images whose attributes ask for it") {
    for (const auto *attributes : {"scale=\"1e6\"", "scale=\"1e300\"", "scale=\"inf\"",
                                   "scale=\"nan\"", "ppi=\"0\"", "ppi=\"-4\"",
                                   "ppi=\"2147483647\"", "maxWidth=\"1e99\"",
                                   "maxHeight=\"nan\""}) {
      INFO(attributes);
      Parsed parsed(wxS("<img ") + wxString(attributes) + wxS(">a.png</img>"),
                    {{wxS("a.png"), Png(20, 10)}});
      REQUIRE(parsed.cell);
      parsed.cell->Recalculate(AFontSize(12.0f));
      CHECK(parsed.cell->GetWidth() > 0);
      CHECK(parsed.cell->GetWidth() <= 33000);
      CHECK(parsed.cell->GetHeight() > 0);
    }
  }
  GIVEN("an SVG claiming a huge size") {
    CHECK(wxm::SvgIntrinsicSize(wxS("<svg width=\"1e30\" height=\"5\">"), 96) ==
          wxSize(1000000, 5));
  }
}

SCENARIO("An image's largest size is kept in inches, to the fraction") {
  GIVEN("an image a worksheet limits to 2.5 x 1.5 inches") {
    Parsed parsed(wxS("<img maxWidth=\"2.5\" maxHeight=\"1.5\">a.png</img>"),
                  {{wxS("a.png"), Png(2000, 1000)}});
    auto *image = dynamic_cast<ImgCell *>(parsed.cell.get());
    REQUIRE(image != nullptr);
    THEN("it has these limits") {
      // They were ints until 2026-12: 2.5 inches became 2.
      CHECK(image->GetMaxWidth() == 2.5);
      // Not its height in pixels, which "Restrict Maximum size" offered as
      // its largest height while the two had the same name.
      CHECK(image->GetMaxHeight() == 1.5);
    }
    THEN("it is shown no wider than that") {
      image->Recalculate(AFontSize(12.0f));
      // The width a limit of 2 inches gives (plus a border) is well below it
      CHECK(image->GetWidth() > 2.25 * g_cfg->GetPPI().x);
      CHECK(image->GetWidth() <= 2.5 * g_cfg->GetPPI().x + 2 * g_cfg->Scale_Px(1));
    }
    THEN("saving it keeps them, with a dot as the decimal separator") {
      const wxString xml = image->ToXML();
      CHECK(xml.Contains(wxS("maxWidth=\"2.5\"")));
      CHECK(xml.Contains(wxS("maxHeight=\"1.5\"")));
      Parsed reloaded(xml, {{wxS("a.png"), Png(2000, 1000)}});
      auto *again = dynamic_cast<ImgCell *>(reloaded.cell.get());
      REQUIRE(again != nullptr);
      CHECK(again->GetMaxWidth() == 2.5);
      CHECK(again->GetMaxHeight() == 1.5);
    }
  }
  GIVEN("a worksheet saved in a locale whose decimal separator is a comma") {
    Parsed parsed(wxS("<img maxWidth=\"2,500000\" maxHeight=\"3,000000\">a.png</img>"),
                  {{wxS("a.png"), Png(20, 10)}});
    auto *image = dynamic_cast<ImgCell *>(parsed.cell.get());
    REQUIRE(image != nullptr);
    THEN("its limits are read all the same") {
      CHECK(image->GetMaxWidth() == 2.5);
      CHECK(image->GetMaxHeight() == 3.0);
    }
  }
}

SCENARIO("A copy of an image saved without its frame has none either") {
  // rect="false": worksheets from wxMaxima versions that inserted images
  // without a frame. A copy -- cut and paste, the clipboard -- drew the
  // frame, and saved it so.
  Parsed parsed(wxS("<img rect=\"false\">a.png</img>"), {{wxS("a.png"), Png(20, 10)}});
  REQUIRE(parsed.cell != nullptr);
  REQUIRE(parsed.cell->ToXML().Contains(wxS("rect=\"false\"")));
  const auto copy = parsed.cell->Copy(parsed.group.get());
  CHECK(copy->ToXML().Contains(wxS("rect=\"false\"")));
}

SCENARIO("The maximum size dialog shows centimetres and returns inches") {
  GIVEN("the conversions") {
    CHECK(MaxSizeChooser::ToCentimetres(-1) == -1);
    CHECK(MaxSizeChooser::ToCentimetres(0) == -1);
    CHECK(MaxSizeChooser::ToCentimetres(1) == Approx(2.5));
    CHECK(MaxSizeChooser::ToCentimetres(10 / 2.54) == Approx(10.0));
    CHECK(MaxSizeChooser::ToInches(-1) == -1);
    CHECK(MaxSizeChooser::ToInches(0) == -1);
    CHECK(MaxSizeChooser::ToInches(12.7) == Approx(5.0));
  }
  GIVEN("an image limited to 10 cm in width and not in height") {
    const double width = 10 / 2.54;
    auto *dialog = new MaxSizeChooser(nullptr, wxID_ANY, width, -1);
    THEN("the dialog shows these limits") {
      CHECK(dialog->WidthField()->GetValue() == Approx(10.0));
      CHECK(dialog->HeightField()->GetValue() == Approx(-1.0));
    }
    THEN("fields that aren't changed return exactly what they were given") {
      // Else every OK, changing nothing, would mark the worksheet as changed
      CHECK(dialog->GetMaxWidthInches() == width);
      CHECK(dialog->GetMaxHeightInches() == -1);
    }
    WHEN("the user asks for 12.7 cm by 5 cm") {
      dialog->WidthField()->SetValue(12.7);
      dialog->HeightField()->SetValue(5);
      THEN("the image gets these limits in inches") {
        CHECK(dialog->GetMaxWidthInches() == Approx(5.0));
        CHECK(dialog->GetMaxHeightInches() == Approx(5 / 2.54));
      }
    }
    WHEN("the user sets a field to 0") {
      dialog->WidthField()->SetValue(0);
      THEN("that limit is gone") { CHECK(dialog->GetMaxWidthInches() == -1); }
    }
    dialog->Destroy();
  }
}

SCENARIO("A damaged compressed SVG can be saved uncompressed") {
  // This used to read the error over and over, using ever more memory.
  std::string svgz("\x1f\x8b\x08\x00\x00\x00\x00\x00\x00\x03", 10);
  svgz += "this is no deflated data";
  Parsed parsed(wxS("<img>a.svgz</img>"), {{wxS("a.svgz"), svgz}});
  auto *image = dynamic_cast<ImgCellBase *>(parsed.cell.get());
  REQUIRE(image);
  const wxString file = wxFileName::CreateTempFileName(wxS("wxm_svg"));
  image->ToImageFile(file + wxS(".svg"));
  wxRemoveFile(file);
  if (wxFileExists(file + wxS(".svg")))
    wxRemoveFile(file + wxS(".svg"));
}

class TestApp : public wxApp {
public:
  bool OnInit() override { return true; }
};
wxDECLARE_APP(TestApp);

int main(int argc, char **argv) {
  wxLog::EnableLogging(false);
  wxApp::SetInstance(new TestApp());
  wxEntryStart(argc, argv);
  wxTheApp->CallOnInit();
  wxInitAllImageHandlers();

  g_bmp = new wxBitmap(800, 600);
  g_dc = new wxMemoryDC();
  g_dc->SelectObject(*g_bmp);
  g_cfg = new Configuration(g_dc);
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(800, 600));
  // The cells ask the worksheet for the pointers to the active one.
  auto *frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  auto *worksheet = new Worksheet(frame, wxID_ANY, g_cfg, wxDefaultPosition, wxDefaultSize,
                                  /*reactToEvents=*/false);
  g_cfg->SetWorkSheet(worksheet);

  const int result = Catch::Session().run(argc, argv);
  wxEntryCleanup();
  return result;
}
