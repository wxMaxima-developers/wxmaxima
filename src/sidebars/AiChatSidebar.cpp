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

#include "AiChatSidebar.h"
#include "AiConnectionMonitor.h"
#include "Configuration.h"
#include "MaximaSkill.h"
#include "StatusBar.h"

using json = nlohmann::json;

AiChatSidebar::AiChatSidebar(wxWindow *parent, wxm::CurrentTarget<Configuration> configuration,
                             wxm::CurrentTarget<Worksheet> worksheet, Variablespane *variablesPane,
                             StatusBar *statusBar, AiConnectionMonitor *monitor,
                             wxWindowID id)
  : wxPanel(parent, id), m_configuration(configuration),
    m_tools(std::move(worksheet), variablesPane), m_statusBar(statusBar), m_monitor(monitor) {
  m_longWaitTimer.SetOwner(this, wxID_ANY);
  Bind(wxEVT_TIMER, &AiChatSidebar::OnLongWaitTimer, this);
  wxBoxSizer *vbox = new wxBoxSizer(wxVERTICAL);

  m_statusText = new wxStaticText(this, wxID_ANY, wxEmptyString);
  vbox->Add(m_statusText,
           wxSizerFlags().Expand().Border(wxALL, 5 * GetContentScaleFactor()));

  // Only shown while no provider is configured (see ReloadProviderFromConfig())
  // -- there is no "log in" button that could get an API key automatically
  // (AiProviderApiKeyUrl()'s own comment explains why), so this is the
  // closest equivalent: one click to the exact place that both explains the
  // options and links to where to actually get a key.
  m_openOptionsButton = new wxButton(this, wxID_ANY, _("Open Options..."));
  vbox->Add(m_openOptionsButton,
           wxSizerFlags().Expand().Border(wxALL, 5 * GetContentScaleFactor()));

  m_historyCtrl =
    new wxTextCtrl(this, wxID_ANY, wxEmptyString, wxDefaultPosition,
                   wxDefaultSize,
                   wxTE_MULTILINE | wxTE_READONLY | wxTE_RICH2);
  vbox->Add(m_historyCtrl,
           wxSizerFlags(1).Expand().Border(wxALL, 5 * GetContentScaleFactor()));

  // Stacked vertically -- input above, buttons in a row below -- rather than
  // input-beside-buttons: this sidebar docks into a narrow column (shared
  // with e.g. Table of Contents), and a horizontal layout let the
  // fixed-width button column crowd the input box down to an invisible
  // sliver there (confirmed live: swapping each control's background to a
  // distinct debug colour showed the "input" area was really only a few
  // pixels wide). A vertical stack has no such competition for width.
  m_inputCtrl = new wxTextCtrl(
    this, wxID_ANY, wxEmptyString, wxDefaultPosition,
    wxSize(-1, 60 * GetContentScaleFactor()), wxTE_MULTILINE);
  m_inputCtrl->SetToolTip(
    _("Enter sends; Shift+Enter inserts a newline."));
  vbox->Add(m_inputCtrl,
           wxSizerFlags().Expand().Border(wxALL, 5 * GetContentScaleFactor()));

  // Stacked vertically too, each full-width, rather than side by side: even
  // two buttons side by side don't reliably both fit a docked sidebar this
  // narrow without the same width-squeeze problem the input box just had
  // (confirmed live: side by side, "Clear" was pushed down to an invisible
  // sliver at the panel's edge).
  m_sendButton = new wxButton(this, wxID_ANY, _("Send"));
  m_interruptButton = new wxButton(this, wxID_ANY, _("Interrupt"));
  m_interruptButton->SetToolTip(
    _("Stop waiting for the current answer."));
  m_interruptButton->Enable(false);
  m_clearButton = new wxButton(this, wxID_ANY, _("Clear"));
  vbox->Add(m_sendButton,
           wxSizerFlags().Expand().Border(wxALL, 5 * GetContentScaleFactor()));
  vbox->Add(m_interruptButton,
           wxSizerFlags().Expand().Border(wxALL, 5 * GetContentScaleFactor()));
  vbox->Add(m_clearButton,
           wxSizerFlags().Expand().Border(wxALL, 5 * GetContentScaleFactor()));

  SetSizer(vbox);
  Layout();

  m_sendButton->Bind(wxEVT_BUTTON, &AiChatSidebar::OnSend, this);
  m_interruptButton->Bind(wxEVT_BUTTON,
                          [this](wxCommandEvent &) { InterruptRequest(); });
  m_clearButton->Bind(wxEVT_BUTTON,
                      [this](wxCommandEvent &) { ClearConversation(); });
  m_openOptionsButton->Bind(wxEVT_BUTTON, &AiChatSidebar::OnOpenOptions, this);
  m_inputCtrl->Bind(wxEVT_KEY_DOWN, &AiChatSidebar::OnInputKeyDown, this);

  ReloadProviderFromConfig();
}

void AiChatSidebar::ReloadProviderFromConfig() {
  auto kind = static_cast<AiProviderKind>(m_configuration->AiChatProvider());
  wxString apiKey, model;
  m_provider = nullptr;
  m_providerConfigProblem.Clear();
  if (kind == AiProviderKind::Custom) {
    // A Custom provider's URL/shape/model aren't implied by its kind alone
    // (unlike the four built-ins) -- look its own record up by id from the
    // list Options persists, same as ConfigDialogue does when populating
    // that tab. No matching record (e.g. it was since removed in Options)
    // just leaves m_provider null.
    wxString activeId = m_configuration->AiActiveCustomProviderId();
    for (const auto &custom : ParseAiCustomProviders(m_configuration->AiCustomProvidersJson()))
      if (custom.id == activeId) {
        apiKey = AiProvider::LoadApiKey(AiProvider::CustomProviderSecretService(custom.id));
        // Deliberately NOT gated on a non-empty API key, unlike the
        // built-in providers below: a custom entry is how a *local* AI
        // server is reached (Ollama, LM Studio, llama.cpp server -- see
        // AiKnownLocalServerPresets()), and those have no third party to
        // authenticate to and normally no key at all. Requiring one here
        // made a perfectly-configured local server report "No AI provider
        // configured" with no hint as to what was missing. What a custom
        // entry genuinely cannot work without is its URL -- Options' own
        // "Add custom provider" dialog already refuses to create an entry
        // without a name and a URL, so this should never be empty in
        // practice, but a hand-edited config file can still get here.
        // A URL that cannot work is reported as such, here, instead of
        // being handed to the HTTP backend to fail later as a bare
        // "network error" that says nothing about the real cause -- a
        // scheme-less "127.0.0.1:11434" is the one mistake that actually
        // happens here, and it is unrecognisable from the failure it
        // produces. An entry saved before this check existed still carries
        // one, so this has to be checked on load, not only in Options.
        m_providerConfigProblem = AiProviderRequestUrlProblem(custom.baseUrl);
        if (m_providerConfigProblem.IsEmpty())
          m_provider =
            MakeAiProviderForShape(custom.shape, custom.name, custom.baseUrl, apiKey,
                                   custom.model, custom.username);
        break;
      }
  } else {
    switch (kind) {
    case AiProviderKind::Anthropic:
      apiKey = m_configuration->AiApiKeyAnthropic();
      model = m_configuration->AiModelAnthropic();
      break;
    case AiProviderKind::OpenAI:
      apiKey = m_configuration->AiApiKeyOpenAI();
      model = m_configuration->AiModelOpenAI();
      break;
    case AiProviderKind::Google:
      apiKey = m_configuration->AiApiKeyGoogle();
      model = m_configuration->AiModelGoogle();
      break;
    case AiProviderKind::Qwen:
      apiKey = m_configuration->AiApiKeyQwen();
      model = m_configuration->AiModelQwen();
      break;
    case AiProviderKind::GitHubModels:
      apiKey = m_configuration->AiApiKeyGitHubModels();
      model = m_configuration->AiModelGitHubModels();
      break;
    case AiProviderKind::DeepSeek:
      apiKey = m_configuration->AiApiKeyDeepSeek();
      model = m_configuration->AiModelDeepSeek();
      break;
    case AiProviderKind::OpenRouter:
      apiKey = m_configuration->AiApiKeyOpenRouter();
      model = m_configuration->AiModelOpenRouter();
      break;
    case AiProviderKind::Hetzner:
      apiKey = m_configuration->AiApiKeyHetzner();
      model = m_configuration->AiModelHetzner();
      break;
    default:
      break;
    }
    if (!apiKey.IsEmpty())
      m_provider = MakeAiProvider(kind, apiKey, model);
  }
  // A freshly (re-)loaded provider's status is unknown, not "failed" --
  // don't carry a stale error over from whatever the previous provider (or
  // an earlier config) last did.
  m_lastRequestFailed = false;
  m_lastErrorDetail.Clear();
  UpdateStatusText();
  m_sendButton->Enable(!m_requestInFlight && (m_provider != nullptr));
  m_openOptionsButton->Show(m_provider == nullptr);
  UpdateAiStatusIcon();
  // Say what is wrong where the user is actually looking. The status label
  // only has room for "this needs fixing" in a sidebar this narrow, and a
  // tooltip is easy never to hover over -- but Send is disabled in this
  // state, so without this the full explanation has no way to reach the
  // user at all. Only on a *change* of problem, so re-reading the config
  // (which happens on every Options OK) can't pile up duplicates on top of
  // an ongoing conversation.
  if (!m_providerConfigProblem.IsEmpty() &&
      (m_providerConfigProblem != m_reportedConfigProblem)) {
    AppendToHistory(_("wxMaxima"), m_providerConfigProblem);
    m_reportedConfigProblem = m_providerConfigProblem;
  }
  Layout();
}

void AiChatSidebar::UpdateAiStatusIcon() {
  if (!m_statusBar)
    return;
  if (m_requestInFlight)
    m_statusBar->UpdateAiStatus(StatusBar::AiStatus::Busy);
  else if (!m_provider)
    m_statusBar->UpdateAiStatus(StatusBar::AiStatus::None);
  else if (m_lastRequestFailed)
    m_statusBar->UpdateAiStatus(StatusBar::AiStatus::Error, m_lastErrorDetail);
  else
    m_statusBar->UpdateAiStatus(StatusBar::AiStatus::Active);
}

void AiChatSidebar::OnLongWaitTimer(wxTimerEvent &WXUNUSED(event)) {
  if (!m_requestInFlight)
    return;
  // Mirrors how a long-running Maxima calculation still shows the same
  // "calculating" icon, but this at least tells the user the wait is
  // longer than usual rather than leaving an unchanging tooltip forever.
  m_statusText->SetLabel(wxString::Format(
    _("Still waiting for %s -- this is taking longer than usual..."),
    m_provider ? m_provider->Name() : wxString()));
  if (m_statusBar)
    m_statusBar->UpdateAiStatus(
      StatusBar::AiStatus::Busy,
      _("This request is taking longer than usual."));
}

void AiChatSidebar::OnOpenOptions(wxCommandEvent &WXUNUSED(event)) {
  wxCommandEvent openPreferences(wxEVT_MENU, wxID_PREFERENCES);
  GetParent()->GetEventHandler()->AddPendingEvent(openPreferences);
}

void AiChatSidebar::ClearConversation() {
  m_conversation++;
  InterruptRequest();
  m_history.clear();
  m_historyCtrl->Clear();
  // The transcript is what carries the "this provider's settings need
  // fixing" explanation, so clearing it has to allow that to be said again
  // -- otherwise clearing loses the only readable copy of it for good.
  m_reportedConfigProblem.Clear();
  if (!m_providerConfigProblem.IsEmpty())
    AppendToHistory(_("wxMaxima"), m_reportedConfigProblem = m_providerConfigProblem);
}

void AiChatSidebar::InterruptRequest() {
  if (!m_requestInFlight || !m_cancelRequest)
    return;
  // Remembered rather than acted on here, because cancelling is not
  // instantaneous: the request ends when wxWebRequest says it has, which
  // reaches us as an ordinary failed-request callback. This flag is what
  // lets that callback tell "the user asked me to stop" apart from "this
  // went wrong."
  m_interruptRequested = true;
  // The button has done its job; saying so beats leaving it inviting a
  // second click that would do nothing.
  m_interruptButton->Enable(false);
  m_statusText->SetLabel(_("Interrupting..."));
  // Nothing left to nag about: a request we have asked to stop is not one
  // that is "taking longer than usual", and letting the timer fire would
  // overwrite the label just set with exactly that.
  m_longWaitTimer.Stop();
  // Moved out, not called in place: nothing promises that cancelling
  // reports back later rather than right now, and our own completion
  // callback clears m_cancelRequest -- which, called in place, would
  // destroy this very std::function while it is still executing. The local
  // keeps it alive until the call returns.
  AiRequestCanceller cancel = std::move(m_cancelRequest);
  m_cancelRequest = nullptr;
  cancel();
}

void AiChatSidebar::ScrollHistoryToEnd() {
  m_historyCtrl->ShowPosition(m_historyCtrl->GetLastPosition());
}

void AiChatSidebar::OnInputKeyDown(wxKeyEvent &event) {
  if (((event.GetKeyCode() == WXK_RETURN) ||
      (event.GetKeyCode() == WXK_NUMPAD_ENTER)) &&
      !event.ShiftDown()) {
    wxCommandEvent dummy;
    OnSend(dummy);
    return; // Swallow the Enter -- don't Skip() -- so no newline is inserted.
  }
  event.Skip();
}

void AiChatSidebar::AppendToHistory(const wxString &speaker, const wxString &text) {
  m_historyCtrl->AppendText(speaker + wxS(":\n") + text + wxS("\n\n"));
  ScrollHistoryToEnd();
}

void AiChatSidebar::SetBusy(bool busy) {
  m_requestInFlight = busy;
  m_inputCtrl->Enable(!busy);
  m_sendButton->Enable(!busy && (m_provider != nullptr));
  // Only offer to interrupt what can actually be interrupted: a build
  // without wxWebRequest, or a request that never started, hands out no
  // canceller at all (see AiProvider::SendChat()).
  m_interruptButton->Enable(busy && (bool)m_cancelRequest);
  UpdateStatusText();
  UpdateAiStatusIcon();
  if (busy)
    m_longWaitTimer.StartOnce(LONG_WAIT_MS);
  else
    m_longWaitTimer.Stop();
}

void AiChatSidebar::UpdateStatusText() {
  // The label has to stay short -- this sidebar docks into a narrow column
  // -- so a long explanation goes in the tooltip instead. Reset every time
  // rather than only when there is something to say, or a tooltip outlives
  // the condition that set it (e.g. after the URL is fixed in Options).
  m_statusText->UnsetToolTip();
  if (m_requestInFlight)
    m_statusText->SetLabel(
      wxString::Format(_("Waiting for %s..."),
                       m_provider ? m_provider->Name() : wxString()));
  else if (!AiProvider::NetworkingAvailable())
    m_statusText->SetLabel(
      _("This build of wxMaxima cannot make network requests."));
  else if (!m_providerConfigProblem.IsEmpty()) {
    m_statusText->SetLabel(_("This provider's settings need fixing."));
    m_statusText->SetToolTip(m_providerConfigProblem);
  }
  else if (!m_provider)
    m_statusText->SetLabel(
      _("No AI provider configured -- add an API key in Options."));
  else
    m_statusText->SetLabel(
      wxString::Format(_("Chatting with %s"), m_provider->Name()));
}

wxString AiChatSidebar::BuildContextSnapshot() const {
  json worksheet = m_tools.ReadWorksheet();
  wxString text = wxString::FromUTF8(worksheet.value("text", std::string()).c_str());
  if (text.Length() > MAX_CONTEXT_LENGTH) {
    // A plain Left() truncation would silently cut off the "(CURRENT
    // CELL ...)" marker below for any worksheet long enough to need
    // truncating in the first place -- exactly the case where a user is
    // most likely to ask about "the current cell" or "the cell above the
    // cursor," since a short worksheet never needs truncating at all.
    // Center the kept window on that marker instead, when there is one.
    int markerPos = text.Find(wxS("(CURRENT CELL"));
    size_t start = 0;
    if (markerPos != wxNOT_FOUND) {
      size_t pos = static_cast<size_t>(markerPos);
      start = (pos > MAX_CONTEXT_LENGTH / 2) ? pos - MAX_CONTEXT_LENGTH / 2 : 0;
      if (start + MAX_CONTEXT_LENGTH > text.Length())
        start = text.Length() - MAX_CONTEXT_LENGTH;
    }
    text = text.Mid(start, MAX_CONTEXT_LENGTH);
    if (start > 0)
      text = wxS("[... earlier worksheet content omitted ...]\n") + text;
    text += wxS("\n... [truncated for the chat context]");
  }
  return _("You are an assistant embedded in wxMaxima, a GUI front-end for "
          "the Maxima computer algebra system. Below is a read-only "
          "snapshot of the user's current worksheet -- you cannot edit, "
          "evaluate or otherwise change it; only the user can do that "
          "through the wxMaxima UI. A cell marked \"(CURRENT CELL -- the "
          "user's cursor is here)\" is where the user's cursor currently "
          "is -- that is what they mean by \"this cell,\" \"the current "
          "cell,\" or \"the cell above/here.\" A cell marked \"(THIS CELL "
          "HAS AN ERROR)\" is one Maxima reported an error in. Use the "
          "snapshot only as context.\n\n"
          "--- Worksheet snapshot ---\n") +
    text +
    // Without it, the AI writes Maxima the way most tutorials do: as a
    // calculator, assigning numbers to every variable first.
    _("\n\n--- How to write Maxima code for the user ---\n") +
    wxString::FromUTF8(wxm::MaximaSkillBody().data(), wxm::MaximaSkillBody().size());
}

void AiChatSidebar::OnSend(wxCommandEvent &) {
  if (m_requestInFlight)
    return;
  wxString text = m_inputCtrl->GetValue();
  text.Trim();
  text.Trim(false);
  if (text.IsEmpty())
    return;
  if (!m_provider) {
    AppendToHistory(_("wxMaxima"),
                    m_providerConfigProblem.IsEmpty()
                    ? _("No AI provider is configured. Open Options to add an "
                        "API key for one.")
                    : m_providerConfigProblem);
    return;
  }
  if (!AiProvider::NetworkingAvailable()) {
    AppendToHistory(_("wxMaxima"),
                    _("This build of wxMaxima cannot make network requests."));
    return;
  }

  m_inputCtrl->Clear();
  AppendToHistory(_("You"), text);
  m_history.push_back({wxS("user"), text});
  m_interruptRequested = false;
  SetBusy(true);

  wxString context = BuildContextSnapshot();
  std::shared_ptr<AiProvider> provider = m_provider;
  AiConnectionMonitor *monitor = m_monitor;
  m_cancelRequest = AiProvider::SendChat(
    provider, this, context, m_history,
    [this, provider, conversation = m_conversation](bool ok, const wxString &replyOrError) {
      // Whatever happened, this request is over: the canceller it handed
      // out has nothing left to cancel, and the Interrupt button has
      // nothing left to offer.
      m_cancelRequest = nullptr;
      // A request the user stopped on purpose is not a failure, and must
      // not be recorded as one: m_lastRequestFailed is what turns the
      // status bar's AI icon red and keeps an error in its tooltip until
      // the next successful turn.
      const bool interrupted = m_interruptRequested && !ok;
      m_interruptRequested = false;
      m_lastRequestFailed = !ok && !interrupted;
      m_lastErrorDetail = m_lastRequestFailed ? replyOrError : wxString();
      SetBusy(false);
      if (conversation != m_conversation)
        return; // Cleared meanwhile: nobody is waiting for this any more.
      if (ok) {
        AppendToHistory(provider->Name(), replyOrError);
        m_history.push_back({wxS("assistant"), replyOrError});
      } else if (interrupted) {
        // Said in wxMaxima's own voice, not the provider's, and not as an
        // "Error:" -- nothing went wrong. It is worth saying at all
        // because the conversation otherwise just stops, with the question
        // in the transcript and no sign of what became of it.
        AppendToHistory(_("wxMaxima"),
                        _("The request was interrupted -- no answer was "
                          "received."));
      } else {
        AppendToHistory(_("Error"), replyOrError);
      }
    },
    [monitor, provider](const wxString &requestBody) {
      if (monitor)
        monitor->Add_Request(provider->Name(), requestBody);
    },
    [monitor](bool ok, const wxString &responseBodyOrDetail) {
      if (monitor)
        monitor->Add_Response(ok, responseBodyOrDetail);
    });
  // SetBusy() above ran before there was a canceller to enable the button
  // for -- and it had to, since SendChat() can report a failure before it
  // ever returns (no wxWebRequest in this build, or a request that could
  // not be created), in which case we are not busy any more and this
  // correctly leaves the button disabled.
  m_interruptButton->Enable(m_requestInFlight && (bool)m_cancelRequest);
}
