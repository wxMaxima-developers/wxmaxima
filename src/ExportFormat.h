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
//  You should have received a copy of the GNU General Public License
//  along with this program; if not, write to the Free Software
//  Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA
//
//  SPDX-License-Identifier: GPL-2.0+

/*! \file
  Which export format a file name asks for.

  File > Export and the --export command-line option both pick the format
  from the file's extension; this is the one place that knows which
  extension means what. GUI-free, so test_CommandLine can check it.
*/
#ifndef WXM_EXPORTFORMAT_H
#define WXM_EXPORTFORMAT_H

#include <wx/string.h>

#include <optional>

namespace wxm {

//! The formats a whole worksheet can be exported to
enum class ExportFormat { HTML, TeX, Typst, PDF, MAC, WXM, WXMX };

/*! The format the extension of file asks for, case ignored

  std::nullopt if wxMaxima has no exporter for that extension. Whether this
  build actually has the PDF exporter is for the caller to ask
  (PdfExport::Available()).
*/
inline std::optional<ExportFormat> ExportFormatFromFileName(const wxString &file) {
  const wxString lower = file.Lower();
  if (lower.EndsWith(wxS(".html")) || lower.EndsWith(wxS(".htm")))
    return ExportFormat::HTML;
  if (lower.EndsWith(wxS(".tex")))
    return ExportFormat::TeX;
  if (lower.EndsWith(wxS(".typ")))
    return ExportFormat::Typst;
  if (lower.EndsWith(wxS(".pdf")))
    return ExportFormat::PDF;
  if (lower.EndsWith(wxS(".mac")))
    return ExportFormat::MAC;
  if (lower.EndsWith(wxS(".wxm")))
    return ExportFormat::WXM;
  if (lower.EndsWith(wxS(".wxmx")))
    return ExportFormat::WXMX;
  return std::nullopt;
}

} // namespace wxm

#endif // WXM_EXPORTFORMAT_H
