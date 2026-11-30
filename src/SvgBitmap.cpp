// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode:
// nil -*-
//
//  Copyright (C) 2019      Gunter Königsmann <wxMaxima@physikbuch.de>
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

/*\file

  Generates bitmaps from our embedded svg data
*/

#include <vector>
#include <wx/mstream.h>
#include <wx/zstream.h>
#include <wx/image.h>
#include <wx/log.h>
#include <wx/utils.h>
#include <wx/versioninfo.h>
#include "SvgBitmap.h"
#include "invalidImage.h"

SvgBitmap::SvgBitmap(wxWindow *WXUNUSED(window), const unsigned char *data,
                     const std::size_t len, int width, int height) {
  std::vector<char> svgContents;
  if (data && (len > 0) && (data[0] == '<'))
    svgContents.assign(data, data + len);
  else if (data && (len > 0)) {
    // Unzip the .svgz image
    wxMemoryInputStream istream(data, len);
    wxZlibInputStream zstream(istream);
    static constexpr auto chunkSize = 8192;
    while (!zstream.Eof()) {
      auto const baseSize = svgContents.size();
      svgContents.resize(baseSize + chunkSize);
      zstream.Read(svgContents.data() + baseSize, chunkSize);
      if (zstream.LastRead() < chunkSize)
        svgContents.resize(baseSize + zstream.LastRead());
    }
  }
  svgContents.push_back('\0');

  if (svgContents.size() > 1)
    m_svg = wxBitmapBundle::FromSVG(svgContents.data(), wxSize(width, height));
  SetSize(width, height);
}

const SvgBitmap &SvgBitmap::SetSize(int width, int height) {
  if (width < 1)
    width = 1;
  if (height < 1)
    height = 1;

  wxBitmap bitmap;
  if (m_svg.IsOk())
    bitmap = m_svg.GetBitmap(wxSize(width, height));
  // GetBitmap() gives a bitmap of any other than the bundle's default size a
  // scale factor, which would make a HiDPI screen draw it at the default
  // size. We want it drawn at the size we asked for.
  if (bitmap.IsOk())
    bitmap.SetScaleFactor(1);
  if (!bitmap.IsOk())
    bitmap = GetInvalidBitmap(width);
  wxBitmap::operator=(bitmap);
  return *this;
}

SvgBitmap::SvgBitmap(wxWindow *window, const unsigned char *data, const std::size_t len,
                     wxSize siz)
  : SvgBitmap(window, data, len, siz.x, siz.y) {}

SvgBitmap &SvgBitmap::operator=(SvgBitmap &&o) noexcept {
  wxBitmap::operator=(o);
  m_svg = std::move(o.m_svg);
  return *this;
}

namespace {
//! Renders a word as gnuplot's svg terminal would and checks that pixels got drawn.
bool ProbeTextRendering() {
  // Arial, as in every text element gnuplot's svg terminal writes
  char svg[] =
    "<svg width=\"64\" height=\"32\" xmlns=\"http://www.w3.org/2000/svg\">"
    "<text x=\"2\" y=\"24\" font-family=\"Arial\" font-size=\"24\" "
    "fill=\"black\">Wx</text></svg>";
  wxBitmapBundle bundle = wxBitmapBundle::FromSVG(svg, wxSize(64, 32));
  if (!bundle.IsOk())
    return false;
  wxBitmap bitmap = bundle.GetBitmap(wxSize(64, 32));
  if (!bitmap.IsOk())
    return false;
  wxImage image = bitmap.ConvertToImage();
  if (!image.IsOk() || !image.HasAlpha())
    return false;
  // The text is the only thing drawn: any pixel that isn't transparent is
  // text.
  const unsigned char *alpha = image.GetAlpha();
  const size_t pixels = static_cast<size_t>(image.GetWidth()) * image.GetHeight();
  for (size_t i = 0; i < pixels; i++)
    if (alpha[i] != 0)
      return true;
  return false;
}
} // namespace

namespace {
//! Is the pixel at (x, y) of a rendered bitmap drawn, i.e. not transparent?
bool PixelDrawn(const wxImage &image, int x, int y) {
  if (!image.HasAlpha())
    return true;
  return image.GetAlpha(x, y) != 0;
}

//! See SvgBitmap::RendererInUse()
SvgBitmap::Renderer ProbeRenderer() {
  // A black square of which a clip path keeps only the left half
  char svg[] =
    "<svg width=\"16\" height=\"16\" xmlns=\"http://www.w3.org/2000/svg\">"
    "<defs><clipPath id=\"left\"><rect x=\"0\" y=\"0\" width=\"8\" height=\"16\"/>"
    "</clipPath></defs>"
    "<rect x=\"0\" y=\"0\" width=\"16\" height=\"16\" fill=\"black\" "
    "clip-path=\"url(#left)\"/></svg>";
  wxBitmapBundle bundle = wxBitmapBundle::FromSVG(svg, wxSize(16, 16));
  if (!bundle.IsOk())
    return SvgBitmap::Renderer::none;
  wxBitmap bitmap = bundle.GetBitmap(wxSize(16, 16));
  if (!bitmap.IsOk())
    return SvgBitmap::Renderer::none;
  wxImage image = bitmap.ConvertToImage();
  if (!image.IsOk() || (image.GetWidth() != 16) || (image.GetHeight() != 16))
    return SvgBitmap::Renderer::none;
  // Nothing drawn where nothing is clipped: no working renderer
  if (!PixelDrawn(image, 3, 8))
    return SvgBitmap::Renderer::none;
  return PixelDrawn(image, 12, 8) ? SvgBitmap::Renderer::nanoSVG
                                  : SvgBitmap::Renderer::lunaSVG;
}

//! A renderer's name, as wxWidgets' build options spell it
wxString RendererName(SvgBitmap::Renderer renderer) {
  switch (renderer) {
  case SvgBitmap::Renderer::nanoSVG:
    return wxS("NanoSVG");
  case SvgBitmap::Renderer::lunaSVG:
    return wxS("LunaSVG");
  case SvgBitmap::Renderer::none:
    break;
  }
  return wxS("none");
}
} // namespace

SvgBitmap::Renderer SvgBitmap::RendererInUse() {
  static const Renderer renderer = ProbeRenderer();
  return renderer;
}

SvgBitmap::RendererFacts SvgBitmap::CurrentRendererFacts(bool rendersText) {
  RendererFacts facts;
  facts.rendersText = rendersText;
  facts.renderer = RendererInUse();
#if defined(wxUSE_NANOSVG) && wxUSE_NANOSVG
  facts.headersNanoSVG = true;
#endif
#if defined(wxUSE_LUNASVG) && wxUSE_LUNASVG
  facts.headersLunaSVG = true;
#endif
  facts.compiledVersion = wxString::Format(wxS("%d.%d.%d"), wxMAJOR_VERSION,
                                           wxMINOR_VERSION, wxRELEASE_NUMBER);
  const wxVersionInfo runtime = wxGetLibraryVersionInfo();
  facts.runtimeVersion = wxString::Format(wxS("%d.%d.%d"), runtime.GetMajor(),
                                          runtime.GetMinor(), runtime.GetMicro());
  return facts;
}

wxString SvgBitmap::TextRenderingDiagnosis(bool rendersText) {
  return TextRenderingDiagnosis(CurrentRendererFacts(rendersText));
}

wxString SvgBitmap::TextRenderingDiagnosis(const RendererFacts &facts) {
  const wxString wxName = wxS("wxWidgets ") + facts.runtimeVersion;
  // wxBitmapBundle::FromSVG() uses NanoSVG whenever it is compiled in, even
  // next to LunaSVG: still so in wxWidgets' master branch in 2026-11, although
  // setup_inc.h's comment claims LunaSVG overrides NanoSVG. Both of
  // wxWidgets' build systems' spellings, since packagers use either.
  const wxString howToGetLunaSVG =
    wxS(" Scalable plots need a wxWidgets >= 3.3.2 built with LunaSVG and "
        "without NanoSVG: CMake options -DwxUSE_LUNASVG=builtin "
        "-DwxUSE_NANOSVG=OFF, or configure options --with-lunasvg "
        "--without-nanosvg.");
  wxString text;
  if (facts.rendersText)
    text = wxS("SVG plots are available: ") + wxName +
      wxS(" renders SVG with LunaSVG, which draws text.");
  else {
    const wxString consequence =
      wxS(" Plots are made as PNG and the option for scalable plots is hidden.");
    switch (facts.renderer) {
    case Renderer::nanoSVG:
      text = wxName + wxS(" renders SVG with NanoSVG, which draws no text.");
      if (facts.headersLunaSVG)
        text += wxS(" It was built with LunaSVG as well, but uses NanoSVG "
                    "whenever both are compiled in.");
      text += consequence + howToGetLunaSVG;
      break;
    case Renderer::lunaSVG:
      text = wxName + wxS(" renders SVG with LunaSVG, but a test text came out "
                      "blank: LunaSVG found neither Arial nor DejaVu Sans in "
                      "the system font directories.") + consequence;
      break;
    case Renderer::none:
      text = wxName + wxS(" renders no SVG at all.") + consequence + howToGetLunaSVG;
      break;
    }
  }

  // The headers wxMaxima was compiled against describe a different
  // wxWidgets than the one that was loaded: that is the thing to fix first,
  // and the reason a rebuilt wxWidgets seemingly changes nothing.
  const bool headersSayNano = facts.headersNanoSVG;
  const bool headersSayLuna = facts.headersLunaSVG && !facts.headersNanoSVG;
  const bool rendererMismatch =
    ((facts.renderer == Renderer::nanoSVG) && !headersSayNano) ||
    ((facts.renderer == Renderer::lunaSVG) && !headersSayLuna);
  if (rendererMismatch || (facts.compiledVersion != facts.runtimeVersion)) {
    wxString headers;
    if (facts.headersNanoSVG && facts.headersLunaSVG)
      headers = wxS("NanoSVG and LunaSVG");
    else if (facts.headersNanoSVG)
      headers = wxS("NanoSVG");
    else if (facts.headersLunaSVG)
      headers = wxS("LunaSVG");
    else
      headers = wxS("no SVG renderer");
    text += wxS(" Note: wxMaxima was compiled against the headers of "
                "wxWidgets ") + facts.compiledVersion +
      wxS(", whose wx/setup.h names ") + headers +
      wxS(", but the wxWidgets library it runs with is ") +
      facts.runtimeVersion + wxS(" and uses ") + RendererName(facts.renderer) +
      wxS(". More than one wxWidgets is probably installed: check which "
          "wx-config wxMaxima was configured with and which library is "
          "loaded (ldd on Linux).");
  }
  return text;
}

bool SvgBitmap::RendersText() {
  static const bool rendersText = [] {
    const bool result = ProbeTextRendering();
    wxLogMessage(wxS("%s"), TextRenderingDiagnosis(result));
    return result;
  }();
  return rendersText;
}

wxBitmap SvgBitmap::GetInvalidBitmap(int targetSize) {
  wxImage img = wxImage(invalidImage_xpm);
  img.Rescale(targetSize, targetSize, wxIMAGE_QUALITY_HIGH);
  return wxBitmap(img, wxBITMAP_SCREEN_DEPTH);
}
