/** Generates the HTML shell for the ATC sidebar webview with strict CSP and per-load script nonce. */

export interface WebviewHtmlParams {
  cspSource: string;
  nonce: string;
  scriptUri: string;
  styleUri: string;
}

export function buildWebviewHtml({ cspSource, nonce, scriptUri, styleUri }: WebviewHtmlParams): string {
  return `<!DOCTYPE html>
<html lang="en">
<head>
  <meta charset="UTF-8" />
  <meta name="viewport" content="width=device-width, initial-scale=1.0" />
  <meta http-equiv="Content-Security-Policy"
    content="default-src 'none'; style-src ${cspSource}; script-src 'nonce-${nonce}'; img-src ${cspSource} data:;" />
  <link href="${styleUri}" rel="stylesheet" />
  <title>ATC Agent</title>
</head>
<body>
  <div id="app" class="app">
    <div id="setup-banner" class="alert-strip hidden">
      <div class="alert-strip-text">
        <strong>No workspace access</strong> — create <code class="inline-code">.atc/config.json</code> for scoped access here.
      </div>
      <div class="alert-strip-actions">
        <button id="init-project-btn" class="btn btn-primary btn-xs"
          data-tip="Create .atc/config.json and apply"
          data-tip-sub="Grants scoped access to this folder and reloads ATC">Enable access</button>
        <button id="restart-after-init-btn" class="btn btn-primary btn-xs hidden">Restart ATC</button>
      </div>
    </div>

    <div id="connection-banner" class="alert-strip hidden">
      <span id="connection-banner-text" class="alert-strip-text"></span>
      <div class="alert-strip-actions">
        <button id="conn-action-btn" class="btn btn-primary btn-xs">Start ATC</button>
        <button id="conn-settings-btn" class="btn btn-secondary btn-xs">Settings</button>
      </div>
    </div>

    <!-- Blocking Prompt Overlay (ensures trust/approval prompts remain visible even during onboarding) -->
    <div id="prompt-overlay" class="prompt-overlay hidden" aria-live="assertive"></div>

    <!-- Guided First-Run / Missing-Binary Onboarding Surface -->
    <section id="onboarding-view" class="onboarding-view hidden" aria-label="ATC Setup"></section>

    <main id="timeline" class="timeline" aria-live="polite">
      <div id="empty-state" class="empty-state">
        <div class="empty-emblem" aria-hidden="true">
          <svg width="24" height="24" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
            <path d="M12 2v3" />
            <path d="M7.5 6.5L16.5 6.5L15 11H9L7.5 6.5Z" />
            <path d="M10 11L8.5 21H15.5L14 11" />
            <path d="M6 21H18" />
            <path d="M5.2 4.2a9 9 0 0 0 0 8.6" />
            <path d="M18.8 4.2a9 9 0 0 1 0 8.6" />
          </svg>
        </div>
        <div class="empty-title">ATC</div>
        <p class="empty-desc">
          Scala 3 REPL with compile-time capability checks &amp; confidential data tracking.
        </p>
        <div class="quick-prompts">
          <button id="resume-last-card" class="quick-card quick-card-accent hidden" data-action="resume-last">
            <span class="quick-card-label">Resume last session</span>
            <span class="quick-card-meta">/resume</span>
          </button>
          <button class="quick-card" data-prompt="Summarize this repository's structure and key entry points.">
            <span class="quick-card-label">Summarize workspace</span>
            <span class="quick-card-arrow">→</span>
          </button>
          <button class="quick-card" data-prompt="/interface">
            <span class="quick-card-label">Inspect Sandbox API</span>
            <span class="quick-card-meta">/interface</span>
          </button>
          <button class="quick-card" data-action="open-perms">
            <span class="quick-card-label">Inspect Permissions</span>
            <span class="quick-card-meta">/perms</span>
          </button>
        </div>
      </div>
    </main>

    <section class="dock-wrap" id="dock-wrap">
      <!-- Floating Overlay Sheets (Config / Model / Effort / Cost / Mode / Tasks / Background — at most one open at a time) -->
      <section id="config-panel" class="overlay-sheet hidden" aria-label="ATC Configuration">
        <div class="sheet-header">
          <div class="sheet-tabs" role="tablist" aria-label="Configuration sections">
            <button type="button" class="sheet-tab active" role="tab" aria-selected="true" data-config-tab="general"
              data-tip="Session, project, and global ATC settings">General</button>
            <button type="button" class="sheet-tab" role="tab" aria-selected="false" data-config-tab="providers"
              data-tip="Add, authenticate, enable, and shortlist provider models">Providers</button>
            <button type="button" class="sheet-tab" role="tab" aria-selected="false" data-config-tab="models"
              data-tip="Switch active model, default effort, and per-model options">Models</button>
          </div>
          <button type="button" class="sheet-close-btn" data-close-sheet aria-label="Close configuration"
            data-tip="Close (Esc)">✕</button>
        </div>
        <div id="config-panel-body" class="sheet-body"></div>
        <div id="config-panel-footer" class="sheet-footer"></div>
      </section>

      <section id="model-panel" class="overlay-sheet hidden" aria-label="Switch Model">
        <div class="sheet-header">
          <span class="sheet-title">Model</span>
          <div class="sheet-header-right">
            <button type="button" class="code-action-btn" id="model-panel-manage-btn"
              data-tip="Configure providers, keys, and custom models">Providers…</button>
            <button type="button" class="sheet-close-btn" data-close-sheet aria-label="Close model picker"
              data-tip="Close (Esc)">✕</button>
          </div>
        </div>
        <div id="model-panel-body" class="sheet-body"></div>
      </section>

      <section id="effort-panel" class="overlay-sheet hidden" aria-label="Reasoning Effort">
        <div class="sheet-header">
          <span class="sheet-title">Reasoning Effort</span>
          <button type="button" class="sheet-close-btn" data-close-sheet aria-label="Close effort picker"
            data-tip="Close (Esc)">✕</button>
        </div>
        <div id="effort-panel-body" class="sheet-body"></div>
      </section>

      <section id="cost-panel" class="overlay-sheet hidden" aria-label="Usage and Context">
        <div class="sheet-header">
          <span class="sheet-title">Usage &amp; Context <span id="cost-model-tag" class="sheet-count"></span></span>
          <button type="button" class="sheet-close-btn" data-close-sheet aria-label="Close usage and context"
            data-tip="Close (Esc)">✕</button>
        </div>
        <div id="cost-panel-body" class="sheet-body"></div>
        <div id="cost-panel-footer" class="sheet-footer"></div>
      </section>

      <section id="mode-panel" class="overlay-sheet hidden" aria-label="Sandbox Mode">
        <div class="sheet-header">
          <span class="sheet-title">Sandbox Mode</span>
          <div class="sheet-header-right">
            <span class="sheet-kbd">Shift+Tab</span>
            <button type="button" class="sheet-close-btn" data-close-sheet aria-label="Close sandbox mode picker"
              data-tip="Close (Esc)">✕</button>
          </div>
        </div>
        <div id="mode-panel-body" class="sheet-body"></div>
      </section>

      <section id="perms-panel" class="overlay-sheet hidden" aria-label="Permissions and Session Grants">
        <div class="sheet-header">
          <span class="sheet-title">Permissions <span id="perms-mode-tag" class="sheet-count"></span></span>
          <button type="button" class="sheet-close-btn" data-close-sheet aria-label="Close permissions"
            data-tip="Close (Esc)">✕</button>
        </div>
        <div id="perms-panel-body" class="sheet-body"></div>
        <div id="perms-panel-footer" class="sheet-footer"></div>
      </section>

      <section id="skills-panel" class="overlay-sheet hidden" aria-label="Skills">
        <div class="sheet-header">
          <span class="sheet-title">Skills <span id="skills-count-tag" class="sheet-count"></span></span>
          <button type="button" class="sheet-close-btn" data-close-sheet aria-label="Close skills"
            data-tip="Close (Esc)">✕</button>
        </div>
        <div id="skills-panel-body" class="sheet-body"></div>
        <div id="skills-panel-footer" class="sheet-footer"></div>
      </section>

      <section id="todos-panel" class="overlay-sheet hidden" aria-label="Tasks">
        <div class="sheet-header">
          <span class="sheet-title">Tasks <span id="todos-progress" class="sheet-count"></span></span>
          <button type="button" class="sheet-close-btn" data-close-sheet aria-label="Close tasks"
            data-tip="Close (Esc)">✕</button>
        </div>
        <ul id="todos-list" class="todos-list sheet-body"></ul>
      </section>

      <section id="bg-panel" class="overlay-sheet hidden" aria-label="Background Processes and Monitors">
        <div class="sheet-header">
          <span class="sheet-title"><span class="bg-live-dot"></span> Background <span id="bg-summary" class="sheet-count"></span></span>
          <button type="button" class="sheet-close-btn" data-close-sheet aria-label="Close background panel"
            data-tip="Close (Esc)">✕</button>
        </div>
        <div id="bg-body" class="sheet-body bg-body"></div>
      </section>

      <!-- Autocomplete Popup (/ commands & @ files) and + Quick Actions Menu -->
      <div id="popup-menu" class="popup-menu hidden" role="listbox" aria-label="Completions"></div>
      <div id="plus-menu" class="plus-menu hidden" role="menu"></div>

      <!-- Ephemeral Live Tray (only visible when working or tasks/background/grants/queue are active) -->
      <div id="live-tray" class="live-tray hidden">
        <div class="tray-chips">
          <span id="status-chip" class="tray-chip tray-status hidden">
            <span class="spinner"></span>
            <span id="status-text">Working…</span>
          </span>
          <button type="button" id="todos-chip" class="tray-chip hidden"
            data-tip="Tracked session tasks"
            data-tip-sub="Click to view full task checklist"></button>
          <button type="button" id="bg-chip" class="tray-chip tray-bg hidden"
            data-tip="Live background processes & monitors"
            data-tip-sub="Click to inspect, kill processes, or stop monitors"></button>
          <button type="button" id="grants-badge" class="tray-chip hidden"
            data-tip="Active session permission grants"
            data-tip-sub="Click to inspect or revoke grants"></button>
          <span id="queued-badge" class="tray-chip tray-static hidden"
            data-tip="Queued steering messages"
            data-tip-sub="Delivered to ATC before the next tool call"></span>
        </div>
        <span id="stream-speed" class="hidden" data-tip="Estimated output tokens per second"></span>
      </div>

      <!-- Floating Composer -->
      <div class="composer" id="composer">
        <div id="composer-images" class="composer-images hidden" aria-label="Attached images"></div>
        <div class="composer-input-row">
          <textarea
            id="prompt-input"
            class="prompt-input"
            rows="1"
            placeholder="Ask ATC… (/ commands, @ files, paste or drop images)"
            aria-label="Prompt ATC"
            aria-autocomplete="list"
            aria-controls="popup-menu"
            aria-expanded="false"
          ></textarea>
          <button type="button" id="suggestion-tab-btn" class="tab-hint-btn hidden"
            data-tip="Accept suggested next prompt"
            data-tip-sub="Press Tab or → to fill the prompt">Tab</button>
        </div>
        <div class="composer-toolbar">
          <div class="composer-left">
            <button type="button" id="plus-btn" class="icon-btn" aria-label="Attach context, commands, or view options" aria-expanded="false"
              data-tip="Actions & context"
              data-tip-sub="Attach editor selection (@), browse /commands, or toggle expanded view">
              <svg width="14" height="14" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round">
                <path d="M8 3.2v9.6M3.2 8h9.6" />
              </svg>
            </button>
            <div class="model-effort-pill" id="model-effort-pill">
              <button type="button" id="model-btn" class="pill-seg-model"
                data-tip="Active agent model"
                data-tip-sub="Click to switch model (/model)">Connecting…</button>
              <button type="button" id="effort-btn" class="pill-seg-effort hidden"
                data-tip="Reasoning effort level"
                data-tip-sub="Click to change reasoning depth (/effort)"></button>
            </div>
          </div>
          <div class="composer-right">
            <button type="button" id="context-meter" class="ctx-btn hidden" aria-label="Usage and context" aria-expanded="false"
              data-tip="Context window usage"
              data-tip-sub="Click to open Usage &amp; Context breakdown">
              <svg class="ctx-ring" width="14" height="14" viewBox="0 0 16 16" aria-hidden="true">
                <circle class="ctx-ring-track" cx="8" cy="8" r="6" fill="none" stroke-width="2.1" />
                <circle id="ctx-ring-fill" class="ctx-ring-fill" cx="8" cy="8" r="6" fill="none" stroke-width="2.1"
                  stroke-linecap="round" stroke-dasharray="37.7" stroke-dashoffset="37.7" transform="rotate(-90 8 8)" />
              </svg>
              <span id="context-pct">0%</span>
            </button>
            <button type="button" id="mode-pill" class="mode-btn mode-full" aria-label="Switch sandbox mode" aria-expanded="false"
              data-tip="Sandbox capability mode"
              data-tip-sub="Click to choose · Shift+Tab to cycle">
              <span class="mode-dot"></span>
              <span id="mode-label">full</span>
            </button>
            <button type="button" id="config-btn" class="icon-btn" aria-label="View and edit ATC configuration" aria-expanded="false"
              data-tip="Configuration"
              data-tip-sub="View & edit session, project, or global ATC settings">
              <svg width="13" height="13" viewBox="0 0 16 16" fill="currentColor" aria-hidden="true">
                <path d="M9.1 4.4L8.6 2H7.4l-.5 2.4-.7.3-2-1.3-.9.8 1.3 2-.2.7-2.4.5v1.2l2.4.5.3.8-1.3 2 .8.8 2-1.3.8.3.4 2.3h1.2l.5-2.4.8-.3 2 1.3.8-.8-1.3-2 .3-.8 2.3-.4V7.4l-2.4-.5-.3-.8 1.3-2-.8-.8-2 1.3-.7-.2zM8 10a2 2 0 1 1 0-4 2 2 0 0 1 0 4z"/>
              </svg>
            </button>
            <button type="button" id="stop-btn" class="send-icon-btn is-stop hidden" aria-label="Stop current turn"
              data-tip="Stop current turn"
              data-tip-sub="Interrupts model stream & Scala execution (Esc)">
              <svg width="11" height="11" viewBox="0 0 12 12" fill="currentColor" aria-hidden="true">
                <rect x="2" y="2" width="8" height="8" rx="1.5" />
              </svg>
            </button>
            <button type="button" id="send-btn" class="send-icon-btn" aria-label="Send prompt"
              data-tip="Send prompt to ATC"
              data-tip-sub="Enter to send · Shift+Enter for newline">
              <svg width="14" height="14" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.9" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">
                <path d="M8 12.5V3.5M4 7.2L8 3.2l4 4" />
              </svg>
            </button>
          </div>
        </div>
      </div>
    </section>
  </div>
  <div id="atc-tooltip" class="atc-tooltip hidden" role="tooltip"></div>
  <script nonce="${nonce}" src="${scriptUri}"></script>
</body>
</html>`;
}
