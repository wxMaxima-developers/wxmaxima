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
  The state of one worksheet's session; see WorksheetSession.h.
*/

#include "WorksheetSession.h"
#include <wx/process.h>
#include "worksheet/Worksheet.h"
#include "Configuration.h"
#include "Maxima.h"
#include "MaximaInterruptChannel.h"
#include "MathParser.h"
#include "MaximaEvaluator.h"
#include "MaximaIPC.h"
#include "MaximaOutputAppender.h"
#include "MaximaProcessManager.h"
#include "MaximaResponseReader.h"
#include <wx/socket.h>

wxRegEx WorksheetSession::m_funRegEx(
                             wxS("^ *([[:alnum:]%_]+) *\\(([[:alnum:]%_,[[.].] ]*)\\) *:="));
wxRegEx WorksheetSession::m_varRegEx(wxS("^ *([[:alnum:]%_]+) *:"));
wxRegEx WorksheetSession::m_sbclCompilationRegEx(wxS("; compiling (.* \\.*)"));
wxRegEx
WorksheetSession::m_gnuplotErrorRegex(wxS("\".*\\.gnuplot\", line [0-9][0-9]*: "));
const wxString WorksheetSession::m_promptPrefix(wxS("<PROMPT>"));
const wxString WorksheetSession::m_promptSuffix(wxS("</PROMPT>"));
const wxString WorksheetSession::m_mathPrefix1(wxS("<mth>"));
const wxString WorksheetSession::m_mathPrefix2(wxS("<math>"));
const wxString WorksheetSession::m_firstPrompt(wxS("(%i1) "));
#include <wx/window.h>

// Out of line, where Maxima and MaximaInterruptChannel are complete types,
// which std::unique_ptr needs to delete them.
WorksheetSession::WorksheetSession()
  : m_configuration(std::make_unique<Configuration>()),
    m_serverSocketId(wxWindow::NewControlId()),
    m_maximaProcessId(wxWindow::NewControlId()),
    m_gnuplotProcessId(wxWindow::NewControlId()),
    m_gnuplotQueryTerminalsId(wxWindow::NewControlId()),
    m_gnuplotPopoutCheckId(wxWindow::NewControlId()) {}
WorksheetSession::~WorksheetSession() { DestroyHelpers(); }

void WorksheetSession::CreateHelpers(wxMaxima &window,
                                     Configuration *configuration) {
  // The order they were declared in when they were members of wxMaxima.
  m_ipc = std::make_unique<MaximaIPC>(&window);
  m_parser = std::make_unique<MathParser>(configuration);
  m_responseReader = std::make_unique<MaximaResponseReader>(*this);
  m_processManager = std::make_unique<MaximaProcessManager>(*this);
  m_evaluator = std::make_unique<MaximaEvaluator>(*this);
  m_outputAppender = std::make_unique<MaximaOutputAppender>(*this);

  MaximaProcessManager *processManager = m_processManager.get();
  m_events.Bind(wxEVT_SOCKET, &MaximaProcessManager::ServerEvent, processManager,
                m_serverSocketId);
  m_events.Bind(wxEVT_END_PROCESS, &MaximaProcessManager::OnMaximaClose, processManager,
                m_maximaProcessId);
  m_events.Bind(wxEVT_END_PROCESS, &MaximaProcessManager::OnGnuplotQueryTerminals,
                processManager, m_gnuplotQueryTerminalsId);
  m_events.Bind(wxEVT_END_PROCESS, &MaximaProcessManager::OnGnuplotClose, processManager,
                m_gnuplotProcessId);
  m_events.Bind(wxEVT_END_PROCESS, &MaximaProcessManager::OnGnuplotPopoutCheckClose,
                processManager, m_gnuplotPopoutCheckId);
}

void WorksheetSession::DestroyHelpers() {
  if (MaximaProcessManager *processManager = m_processManager.get()) {
    m_events.Unbind(wxEVT_SOCKET, &MaximaProcessManager::ServerEvent, processManager,
                    m_serverSocketId);
    m_events.Unbind(wxEVT_END_PROCESS, &MaximaProcessManager::OnMaximaClose, processManager,
                    m_maximaProcessId);
    m_events.Unbind(wxEVT_END_PROCESS, &MaximaProcessManager::OnGnuplotQueryTerminals,
                    processManager, m_gnuplotQueryTerminalsId);
    m_events.Unbind(wxEVT_END_PROCESS, &MaximaProcessManager::OnGnuplotClose, processManager,
                    m_gnuplotProcessId);
    m_events.Unbind(wxEVT_END_PROCESS, &MaximaProcessManager::OnGnuplotPopoutCheckClose,
                    processManager, m_gnuplotPopoutCheckId);
  }
  m_outputAppender.reset();
  m_evaluator.reset();
  m_processManager.reset();
  m_responseReader.reset();
  m_parser.reset();
  m_ipc.reset();
}

void WorksheetSession::ServerDeleter::operator()(wxSocketServer *server) const {
  server->Destroy(); // Destroy() calls Close() automatically.
}

void WorksheetSession::QuestionAnswered() {
  if (m_worksheet)
    m_worksheet->QuestionAnswered();
}
