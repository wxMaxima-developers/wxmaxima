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
  The MCP server's transport: JSON-RPC requests that aren't what they should
  be, and an answer too long for the socket's buffers.
*/

#include <wx/app.h>
#include <wx/bitmap.h>
#include <wx/dcmemory.h>
#include <wx/evtloop.h>
#include <wx/frame.h>
#include <wx/log.h>
#include <wx/socket.h>
#include <wx/stopwatch.h>
#include <memory>
#include <string>
#include <vector>

#include "Configuration.h"
#include "NativeRecv.h"
#include "mcp/McpRequestGuard.h"
#include "mcp/McpServer.h"
#include "sidebars/VariablesPane.h"
#include "worksheet/Worksheet.h"

#define CATCH_CONFIG_RUNNER
#include <catch2/catch.hpp>

namespace {
wxBitmap *g_bmp = nullptr;
wxMemoryDC *g_dc = nullptr;
Configuration *g_cfg = nullptr;
Worksheet *g_ws = nullptr;
wxFrame *g_frame = nullptr;
Variablespane *g_vars = nullptr;

//! The error code of a JSON-RPC response, or 0 if it isn't an error
int ErrorCode(const std::string &response) {
  const auto parsed = nlohmann::json::parse(response);
  return parsed.contains("error") ? parsed["error"]["code"].get<int>() : 0;
}
} // namespace

SCENARIO("Requests that aren't valid get an error instead of ending wxMaxima") {
  McpServer server(g_ws, g_vars);
  GIVEN("something that is no JSON") {
    CHECK(ErrorCode(server.HandleJsonRpc("")) == -32700);
    CHECK(ErrorCode(server.HandleJsonRpc("{\"id\":1")) == -32700);
    CHECK(ErrorCode(server.HandleJsonRpc("{\"id\":\"\xff\"}")) == -32700);
  }
  GIVEN("JSON that is no request") {
    for (const auto *request : {"[]", "1", "null", "\"tools/list\"", "{}", "{\"id\":1}",
                                "{\"id\":1,\"method\":1}", "{\"id\":1,\"method\":null}",
                                "{\"id\":{},\"method\":\"tools/list\"}",
                                "{\"id\":true,\"method\":\"tools/list\"}"}) {
      INFO(request);
      CHECK(ErrorCode(server.HandleJsonRpc(request)) == -32600);
    }
  }
  GIVEN("values nested deeply enough to overflow the stack when copied") {
    const std::string nested =
      std::string(1000000, '[') + std::string(1000000, ']');
    CHECK(ErrorCode(server.HandleJsonRpc("{\"method\":\"tools/list\",\"id\":" + nested + "}"))
          == -32600);
    CHECK(ErrorCode(server.HandleJsonRpc(
            "{\"method\":\"tools/list\",\"id\":1,\"params\":" + nested + "}")) == -32600);
  }
  GIVEN("parameters of the wrong type") {
    for (const auto *params : {"[]", "1", "null", "{\"name\":1}",
                               "{\"name\":\"read_cell\",\"arguments\":[]}",
                               "{\"name\":\"read_cell\",\"arguments\":{\"uuid\":1}}"}) {
      INFO(params);
      CHECK(ErrorCode(server.HandleJsonRpc(
              std::string("{\"id\":1,\"method\":\"tools/call\",\"params\":") + params + "}"))
            != 0);
    }
  }
}

SCENARIO("Valid requests are still answered") {
  McpServer server(g_ws, g_vars);
  for (const auto *id : {"7", "\"seven\""}) {
    const auto response = nlohmann::json::parse(server.HandleJsonRpc(
      std::string("{\"jsonrpc\":\"2.0\",\"method\":\"tools/list\",\"id\":") + id + "}"));
    CHECK(response["id"] == nlohmann::json::parse(id));
    CHECK(response.contains("result"));
  }
  CHECK(server.HandleJsonRpc("{\"method\":\"notifications/initialized\"}").empty());
  CHECK(server.HandleJsonRpc("{\"method\":\"unknown\"}").empty());
  CHECK(ErrorCode(server.HandleJsonRpc("{\"method\":\"unknown\",\"id\":1}")) == -32601);
}

SCENARIO("initialize tells the client to read the Maxima style guide") {
  McpServer server(g_ws, g_vars);
  const auto response = nlohmann::json::parse(server.HandleJsonRpc(
    "{\"jsonrpc\":\"2.0\",\"method\":\"initialize\",\"id\":1}"));
  REQUIRE(response["result"].contains("instructions"));
  const std::string instructions =
    response["result"]["instructions"].get<std::string>();
  // It has to name the tool, or a client has no reason to call it
  CHECK(instructions.find("maxima_style_guide") != std::string::npos);
}

SCENARIO("A long answer arrives in full at a client that is slow to read it") {
  McpServer server(g_ws, g_vars);
  // Find a free port: the server only takes a given one.
  wxIPV4address address;
  address.LocalHost();
  {
    address.Service(0);
    const wxSocketServer probe(address);
    REQUIRE(probe.IsOk());
    REQUIRE(probe.GetLocal(address));
  }
  g_cfg->McpServerEnabled(true);
  g_cfg->McpServerPort(address.Service());
  server.ReconcileWithConfig(*g_cfg);

  // An answer repeats the request's id, which makes it as long as we like.
  const std::string id(3500000, 'x');
  const std::string body = "{\"method\":\"tools/list\",\"id\":\"" + id + "\"}";
  const std::string request =
    "POST /mcp HTTP/1.1\r\nHost: 127.0.0.1\r\nAuthorization: Bearer " +
    wxm::mcp::SessionToken() + "\r\nContent-Length: " + std::to_string(body.size()) +
    "\r\n\r\n" + body;

  REQUIRE(wxEventLoopBase::GetActive() != nullptr);
  wxSocketClient client(wxSOCKET_NOWAIT);
  // Little room for the answer, so the server can't hand it over in one go
  client.SetInitialSocketBuffers(4096, -1);
  client.Connect(address, false);
  std::size_t sent = 0;
  std::string answer;
  std::vector<char> chunk(65536);
  wxStopWatch timeout;
  bool closed = false;
  while (!closed && (timeout.Time() < 60000)) {
    wxTheApp->Yield();
    if (!client.IsConnected() && (sent == 0)) {
      wxMilliSleep(1);
      continue;
    }
    if (sent < request.size()) {
      client.Write(request.data() + sent, static_cast<wxUint32>(request.size() - sent));
      sent += client.LastWriteCount();
      continue;
    }
    // Not client.Read(), which can lose the end of the answer on MS Windows.
    // Asked before reading: what arrived before the connection ended is there
    // by now.
    const bool connected = client.IsConnected();
    const long got = NativeRecv(static_cast<std::uintptr_t>(client.GetSocket()),
                                chunk.data(), chunk.size());
    if (got > 0)
      answer.append(chunk.data(), static_cast<std::size_t>(got));
    else {
      closed = (got == 0) || !connected;
      wxMilliSleep(1);
    }
  }
  INFO("Sent " << sent << " of " << request.size() << " bytes, got " << answer.size());
  const std::size_t bodyStart = answer.find("\r\n\r\n");
  REQUIRE(bodyStart != std::string::npos);
  CHECK(answer.find("HTTP/1.1 200") == 0);
  const auto response = nlohmann::json::parse(answer.substr(bodyStart + 4), nullptr, false);
  REQUIRE(!response.is_discarded());
  CHECK(response["id"].get<std::string>().size() == id.size());

  g_cfg->McpServerEnabled(false);
  server.ReconcileWithConfig(*g_cfg);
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
  wxSocketBase::Initialize();

  g_bmp = new wxBitmap(800, 600);
  g_dc = new wxMemoryDC();
  g_dc->SelectObject(*g_bmp);
  g_cfg = new Configuration(g_dc);
  g_cfg->SetZoomFactor(1.0);
  g_cfg->SetCanvasSize(wxSize(800, 600));
  g_frame = new wxFrame(nullptr, wxID_ANY, wxS("test"));
  g_ws = new Worksheet(g_frame, wxID_ANY, g_cfg, wxDefaultPosition, wxDefaultSize,
                       /*reactToEvents=*/false);
  g_cfg->SetWorkSheet(g_ws);
  g_vars = new Variablespane(g_frame, wxID_ANY);

  int result;
  {
    // Without an active event loop wxYield() delivers no socket event on MS
    // Windows: see test_InterruptChannel's main().
    wxEventLoop loop;
    const wxEventLoopActivator activate(&loop);
    result = Catch::Session().run(argc, argv);
  }

  wxEntryCleanup();
  return result;
}
