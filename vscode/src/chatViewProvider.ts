import * as crypto from 'node:crypto';
import * as path from 'node:path';
import * as vscode from 'vscode';
import { AtcClient } from './atcClient';
import {
  ConnectionStatus,
  HostToWebviewMessage,
  ServerEvent,
  WebviewToHostMessage,
  WorkspaceFileMatch,
} from './protocol';

export interface BackendStarter {
  ensureStarted(): Promise<void>;
  restart(): Promise<void>;
  getWorkspaceRoot(): string;
}

/** WebviewViewProvider for the ATC sidebar chat, tool blocks, diffs, and interactive approvals. */
export class AtcChatViewProvider implements vscode.WebviewViewProvider, vscode.Disposable {
  public static readonly viewType = 'atc.chatView';

  private view: vscode.WebviewView | undefined;
  private webviewReady = false;
  private readonly pendingMessages: HostToWebviewMessage[] = [];
  private readonly pendingEvents: ServerEvent[] = [];
  private readonly disposables: vscode.Disposable[] = [];

  constructor(
    private readonly extensionUri: vscode.Uri,
    private readonly client: AtcClient,
    private readonly starter: BackendStarter
  ) {
    const onStatus = (status: ConnectionStatus, message?: string) => {
      this.postToWebview({
        type: 'connection',
        status,
        message,
        launchInfo: this.client.launchDescription,
      });
    };

    const onEvent = (event: ServerEvent) => {
      this.handleServerEvent(event);
    };

    client.on('status', onStatus);
    client.on('event', onEvent);
    this.disposables.push({
      dispose: () => {
        client.off('status', onStatus);
        client.off('event', onEvent);
      },
    });
  }

  resolveWebviewView(webviewView: vscode.WebviewView): void {
    this.view = webviewView;
    this.webviewReady = false;

    webviewView.webview.options = {
      enableScripts: true,
      localResourceRoots: [
        vscode.Uri.joinPath(this.extensionUri, 'dist', 'webview'),
        vscode.Uri.joinPath(this.extensionUri, 'media'),
      ],
    };

    webviewView.webview.html = this.buildHtml(webviewView.webview);

    webviewView.webview.onDidReceiveMessage(
      (msg: WebviewToHostMessage) => {
        void this.handleWebviewMessage(msg);
      },
      undefined,
      this.disposables
    );

    webviewView.onDidDispose(
      () => {
        if (this.view === webviewView) {
          this.view = undefined;
          this.webviewReady = false;
        }
      },
      undefined,
      this.disposables
    );

    const autoStart = vscode.workspace.getConfiguration('atc').get<boolean>('autoStart', true);
    if (autoStart && !this.client.isRunning && this.client.status === 'stopped') {
      void this.starter.ensureStarted();
    }
  }

  async reveal(): Promise<void> {
    await vscode.commands.executeCommand('atc.chatView.focus');
    this.view?.show?.(false);
  }

  insertInput(text: string, submit = false): void {
    this.postToWebview({ type: 'insert_input', text, submit });
  }

  openPanel(panel: 'general' | 'providers' | 'models' | 'cost' | 'permissions'): void {
    this.postToWebview({ type: 'open_panel', panel });
  }

  private openSafeExternalUrl(rawUrl: string): void {
    try {
      const parsed = new URL(rawUrl);
      if (parsed.protocol === 'https:' || parsed.protocol === 'http:') {
        void vscode.env.openExternal(vscode.Uri.parse(rawUrl));
      }
    } catch {
      // ignore invalid URLs
    }
  }

  private handleServerEvent(event: ServerEvent): void {
    // Update the view title badge when ATC sets a custom session title.
    if (event.type === 'title' && this.view) {
      this.view.title = event.title;
    }

    if (event.type === 'chatgpt_login_started') {
      this.openSafeExternalUrl(event.url);
    }

    // Notify the user when ATC blocks on an interactive prompt and the sidebar is hidden.
    const isBlockingPrompt =
      event.type === 'permission_request' ||
      event.type === 'ask_request' ||
      event.type === 'skill_request' ||
      event.type === 'continue_request' ||
      event.type === 'trust_request';

    if (isBlockingPrompt && (!this.view || !this.view.visible)) {
      const promptLabel =
        event.type === 'permission_request'
          ? `ATC permission request: ${event.title}`
          : event.type === 'ask_request'
            ? `ATC question: ${event.question}`
            : event.type === 'skill_request'
              ? `ATC skill approval: /${event.name}`
              : event.type === 'trust_request'
                ? `ATC needs project trust confirmation for ${event.configPath}`
                : `ATC reached ${event.used} tool calls — allow ${event.budget} more?`;
      void vscode.window.showInformationMessage(promptLabel, 'Focus ATC').then((choice) => {
        if (choice === 'Focus ATC') {
          void this.reveal();
        }
      });
    }

    if (!this.webviewReady) {
      // Queue critical early events (like trust_request or ready) until webview mounts.
      this.pendingEvents.push(event);
      if (this.pendingEvents.length > 200) {
        this.pendingEvents.shift();
      }
      return;
    }

    this.postToWebview({ type: 'atc_event', event });
  }

  private postToWebview(message: HostToWebviewMessage): void {
    if (this.view && this.webviewReady) {
      void this.view.webview.postMessage(message);
    } else {
      this.pendingMessages.push(message);
      if (this.pendingMessages.length > 50) {
        this.pendingMessages.shift();
      }
    }
  }

  private async handleWebviewMessage(msg: WebviewToHostMessage): Promise<void> {
    switch (msg.type) {
      case 'webview_ready': {
        this.webviewReady = true;
        this.postToWebview({
          type: 'connection',
          status: this.client.status,
          launchInfo: this.client.launchDescription,
        });
        if (this.client.state) {
          this.postToWebview({ type: 'atc_event', event: this.client.state });
        } else if (this.client.setupState) {
          this.postToWebview({ type: 'atc_event', event: this.client.setupState });
        }
        for (const event of this.pendingEvents.splice(0)) {
          this.postToWebview({ type: 'atc_event', event });
        }
        for (const queued of this.pendingMessages.splice(0)) {
          this.postToWebview(queued);
        }
        break;
      }
      case 'send_atc': {
        if (!this.client.isRunning) {
          await this.starter.ensureStarted();
        }
        this.client.send(msg.payload);
        break;
      }
      case 'open_file': {
        await this.openWorkspaceFile(msg.path, msg.line);
        break;
      }
      case 'open_diff': {
        await this.openFileDiff(msg.path);
        break;
      }
      case 'open_external_url': {
        this.openSafeExternalUrl(msg.url);
        break;
      }
      case 'browse_executable': {
        const picked = await vscode.window.showOpenDialog({
          title: 'Select ATC executable (atc, start.sh, start.ps1, or atc.jar)',
          canSelectFiles: true,
          canSelectFolders: false,
          canSelectMany: false,
        });
        if (picked && picked[0]) {
          await vscode.workspace
            .getConfiguration('atc')
            .update('executablePath', picked[0].fsPath, vscode.ConfigurationTarget.Global);
          await this.starter.restart();
        }
        break;
      }
      case 'search_files': {
        await this.searchWorkspaceFiles(msg.query);
        break;
      }
      case 'attach_active_editor': {
        this.attachActiveEditorContext();
        break;
      }
      case 'run_vscode_command': {
        await vscode.commands.executeCommand(msg.command);
        break;
      }
      case 'start_backend': {
        await this.starter.ensureStarted();
        break;
      }
      case 'restart_backend': {
        await this.starter.restart();
        break;
      }
    }
  }

  private resolveWorkspaceUri(filePath: string): vscode.Uri {
    const cleaned = filePath.trim();
    const root = this.starter.getWorkspaceRoot();
    const abs = path.isAbsolute(cleaned) ? cleaned : path.resolve(root, cleaned);
    return vscode.Uri.file(abs);
  }

  private async openWorkspaceFile(filePath: string, line?: number): Promise<void> {
    try {
      const uri = this.resolveWorkspaceUri(filePath);
      const doc = await vscode.workspace.openTextDocument(uri);
      const editor = await vscode.window.showTextDocument(doc, { preview: true });
      if (line && line > 0) {
        const target = Math.min(line - 1, Math.max(0, doc.lineCount - 1));
        const pos = new vscode.Position(target, 0);
        editor.selection = new vscode.Selection(pos, pos);
        editor.revealRange(new vscode.Range(pos, pos), vscode.TextEditorRevealType.InCenter);
      }
    } catch (err) {
      void vscode.window.showWarningMessage(`Could not open ${filePath}: ${String(err)}`);
    }
  }

  private async openFileDiff(filePath: string): Promise<void> {
    const uri = this.resolveWorkspaceUri(filePath);
    try {
      await vscode.commands.executeCommand('git.openChange', uri);
    } catch {
      await this.openWorkspaceFile(filePath);
    }
  }

  private async searchWorkspaceFiles(query: string): Promise<void> {
    const q = query.trim().toLowerCase();
    const uris = await vscode.workspace.findFiles(
      '**/*',
      '**/{node_modules,.git,out,target,dist,.bloop,.metals}/**',
      300
    );
    const root = this.starter.getWorkspaceRoot();
    const matches: WorkspaceFileMatch[] = [];
    for (const uri of uris) {
      const rel = path.relative(root, uri.fsPath).replace(/\\/g, '/');
      if (!q || rel.toLowerCase().includes(q)) {
        matches.push({ relativePath: rel, label: path.basename(rel) });
      }
      if (matches.length >= 20) {
        break;
      }
    }
    matches.sort((a, b) => a.relativePath.length - b.relativePath.length || a.relativePath.localeCompare(b.relativePath));
    this.postToWebview({ type: 'file_matches', query, files: matches });
  }

  private attachActiveEditorContext(): void {
    const editor = vscode.window.activeTextEditor;
    if (!editor) {
      void vscode.window.showInformationMessage('No active editor to attach.');
      return;
    }
    const root = this.starter.getWorkspaceRoot();
    const rel = path.relative(root, editor.document.uri.fsPath).replace(/\\/g, '/');
    const sel = editor.selection;
    if (!sel.isEmpty) {
      const startLine = sel.start.line + 1;
      const endLine = sel.end.line + 1;
      const lang = editor.document.languageId;
      const text = editor.document.getText(sel);
      const label = `${rel}:${startLine}-${endLine}`;
      const snippet = `Regarding \`${label}\`:\n\`\`\`${lang}\n${text}\n\`\`\`\n`;
      this.postToWebview({ type: 'active_editor_context', label, snippet });
    } else {
      const line = sel.active.line + 1;
      const label = `${rel}:${line}`;
      const snippet = `\`${rel}\` (line ${line}) `;
      this.postToWebview({ type: 'active_editor_context', label, snippet });
    }
  }

  private buildHtml(webview: vscode.Webview): string {
    const nonce = crypto.randomBytes(16).toString('base64');
    const scriptUri = webview.asWebviewUri(vscode.Uri.joinPath(this.extensionUri, 'dist', 'webview', 'main.js'));
    const styleUri = webview.asWebviewUri(vscode.Uri.joinPath(this.extensionUri, 'dist', 'webview', 'styles.css'));

    return `<!DOCTYPE html>
<html lang="en">
<head>
  <meta charset="UTF-8" />
  <meta name="viewport" content="width=device-width, initial-scale=1.0" />
  <meta http-equiv="Content-Security-Policy"
    content="default-src 'none'; style-src ${webview.cspSource}; script-src 'nonce-${nonce}'; img-src ${webview.cspSource} data:;" />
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
            <button type="button" class="sheet-tab active" role="tab" data-config-tab="general"
              data-tip="Session, project, and global ATC settings">General</button>
            <button type="button" class="sheet-tab" role="tab" data-config-tab="providers"
              data-tip="Add, authenticate, enable, and shortlist provider models">Providers</button>
            <button type="button" class="sheet-tab" role="tab" data-config-tab="models"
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
      <div id="popup-menu" class="popup-menu hidden" role="listbox"></div>
      <div id="plus-menu" class="plus-menu hidden" role="menu"></div>

      <!-- Ephemeral Live Tray (only visible when working or tasks/background/grants/queue are active) -->
      <div id="live-tray" class="live-tray hidden">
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

      <!-- Floating Composer -->
      <div class="composer">
        <div class="composer-input-row">
          <textarea
            id="prompt-input"
            class="prompt-input"
            rows="1"
            placeholder="Ask ATC… (/ commands, @ files)"
            aria-label="Prompt ATC"
          ></textarea>
          <button type="button" id="suggestion-tab-btn" class="tab-hint-btn hidden"
            data-tip="Accept suggested next prompt"
            data-tip-sub="Press Tab or click to fill input">Tab</button>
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
            <button type="button" id="context-meter" class="ctx-btn hidden" aria-label="Context usage and cost" aria-expanded="false"
              data-tip="Context window usage"
              data-tip-sub="Click to open Usage &amp; Cost breakdown">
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

  dispose(): void {
    for (const d of this.disposables) {
      d.dispose();
    }
  }
}
