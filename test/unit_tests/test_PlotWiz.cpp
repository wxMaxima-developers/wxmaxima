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
  The plot wizards put file names and gnuplot commands into Maxima strings, and
  read them back when they are opened on an existing plot command.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/config.h>
#include <wx/dcmemory.h>
#include <wx/fileconf.h>
#include <wx/frame.h>
#include <wx/log.h>

#include "Configuration.h"
#include "wizards/MaximaArguments.h"
#include "wizards/Plot2dWiz.h"
#include "wizards/Plot3dWiz.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;
wxFrame *g_frame = nullptr;
} // namespace

class TestApp : public wxApp {
public:
  bool OnInit() override { return true; }
};
wxDECLARE_APP(TestApp);

namespace {
//! What a wizard makes of a command it has read
template <typename Wizard> wxString ReadAndWrite(const wxString &command) {
  auto *wiz = new Wizard(g_frame, -1, g_cfg, wxS("Plot"));
  wiz->SetValue(command);
  const wxString result = wiz->GetValue();
  wiz->Destroy();
  return result;
}
} // namespace

SCENARIO("Quotes in a plot's strings survive the wizards") {
  const wxString postamble =
    wxS("[gnuplot_postamble, \"set title \\\"a\\\"\"]");
  const wxString file = wxS("[gnuplot_out_file, \"/tmp/a\\\"b.eps\"]");
  const wxString options = wxS(", ") + postamble + wxS(", ") + file + wxS(")$");
  const wxString plot2d =
    ReadAndWrite<Plot2DWiz>(wxS("plot2d([x], [x,-5,5]") + options);
  INFO(plot2d);
  CHECK(plot2d.Contains(postamble));
  CHECK(plot2d.Contains(file));
  const wxString plot3d =
    ReadAndWrite<Plot3DWiz>(wxS("plot3d(x*y, [x,-5,5], [y,-5,5]") + options);
  INFO(plot3d);
  CHECK(plot3d.Contains(postamble));
  CHECK(plot3d.Contains(file));
}

SCENARIO("The wizards read back the plot commands users write") {
  // No list around a single function, and commas inside of it
  CHECK(ReadAndWrite<Plot2DWiz>(wxS("plot2d(sin(x), [x,-1,1])$")) ==
        wxS("plot2d([sin(x)], [x,-1,1])$"));
  CHECK(ReadAndWrite<Plot2DWiz>(wxS("wxplot2d([f(x,1),x], [x,-1,max(1,2)], [y,0,3])$")) ==
        wxS("wxplot2d([f(x,1),x], [x,-1,max(1,2)], [y,0,3])$"));
  CHECK(ReadAndWrite<Plot2DWiz>(wxS("plot2d(x,[x,1,2],[logx],[nticks,20],[plot_format,gnuplot]);")) ==
        wxS("plot2d([x], [x,1,2],\n [plot_format, gnuplot],\n [nticks,20], [logx])$"));
  CHECK(ReadAndWrite<Plot3DWiz>(wxS("plot3d(f(x, y),[x,-1,1],[y,-2,2],[grid,40,50])$"))
        .StartsWith(wxS("plot3d(f(x, y), [x,-1,1], [y,-2,2],\n [grid,40,50]")));
  CHECK(ReadAndWrite<Plot3DWiz>(wxS("plot3d([x,y,x*y],[x,-1,1],[y,-2,2])$"))
        .StartsWith(wxS("plot3d([x,y,x*y], [x,-1,1], [y,-2,2]")));
}

SCENARIO("A parametric curve can be plotted along with other functions") {
  Plot2DPar curve(g_frame, -1, g_cfg, wxS("Curve"));
  Plot2DWiz wiz(g_frame, -1, g_cfg, wxS("Plot"));
  wiz.SetValue(wxS("plot2d(sin(x), [x,-1,1])$"));
  wiz.AddParametricPlot(curve);
  CHECK(wiz.GetValue() ==
        wxS("plot2d([sin(x), ['parametric, , , [t, -6, 6]]], [x,-1,1],\n [nticks,300])$"));
}

SCENARIO("Commands are split into their arguments") {
  using Parts = std::vector<wxString>;
  CHECK(wxm::CallArguments(wxS("f( a, g(b,[c,d]) ,\"x,)\\\",y\");")) ==
        Parts{wxS("a"), wxS("g(b,[c,d])"), wxS("\"x,)\\\",y\"")});
  CHECK(wxm::CallArguments(wxS("f()")).empty());
  CHECK(wxm::CallArguments(wxS("f")).empty());
  CHECK(wxm::IsMaximaList(wxS("[a,[b]]")));
  CHECK_FALSE(wxm::IsMaximaList(wxS("[a]+[b]")));
  CHECK_FALSE(wxm::IsMaximaList(wxS("[")));
  CHECK(wxm::ListElements(wxS(" [a,[b,c]] ")) == Parts{wxS("a"), wxS("[b,c]")});
  CHECK(wxm::UnquoteMaximaString(wxS("\"a\\\"b\\\\\"")) == wxS("a\"b\\"));
}

int main(int argc, char **argv) {
  wxLog::EnableLogging(false);
  wxApp::SetInstance(new TestApp());
  wxEntryStart(argc, argv);
  wxTheApp->CallOnInit();
  // In memory only (no file names, style 0): the test must neither read nor
  // change the user's settings.
  delete wxConfig::Set(new wxFileConfig(wxEmptyString, wxEmptyString,
                                        wxEmptyString, wxEmptyString, 0));

  g_bmp = new wxBitmap(400, 400);
  g_dc = new wxMemoryDC();
  g_dc->SelectObject(*g_bmp);
  g_cfg = new Configuration(g_dc);
  g_frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));

  const int result = Catch::Session().run(argc, argv);

  wxEntryCleanup();
  return result;
}
