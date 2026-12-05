import * as crypto from 'node:crypto';
import * as fs from 'node:fs/promises';
import * as path from 'node:path';
import * as vscode from 'vscode';
import { AtcClient } from './atcClient';
import {
  canonicalizePath,
  isAllowedChatGptLoginUrl,
  isAllowedWebviewCommand,
  isPathAllowedForOpen,
  sanitizeUiText,
} from './hostSecurity';
import { confirmEditorContentAccess } from './pathPolicyGuard';
import {
  AskRequestEvent,
  ConnectionStatus,
  ContinueRequestEvent,
  HostToWebviewMessage,
  ImageAttachmentInput,
  PermissionRequestEvent,
  SavedSessionSummary,
  ServerEvent,
  SkillRequestEvent,
  TrustRequestEvent,
  WebviewToHostMessage,
  WorkspaceFileMatch,
} from './protocol';

export interface BackendStarter {
  ensureStarted(): Promise<void>;
  restart(): Promise<void>;
  getWorkspaceRoot(): string | undefined;
}

export interface ChatViewCallbacks {
  onSessionsList?(sessions: SavedSessionSummary[]): void;
}

type BlockingPromptEvent =
  | PermissionRequestEvent
  | AskRequestEvent
  | SkillRequestEvent
  | ContinueRequestEvent
  | TrustRequestEvent;

function isBlockingPromptEvent(event: ServerEvent): event is BlockingPromptEvent {
  return (
    event.type === 'permission_request' ||
    event.type === 'ask_request' ||
    event.type === 'skill_request' ||
    event.type === 'continue_request' ||
    event.type === 'trust_request'
  );
}

/** Escape glob metacharacters so user `@` queries stay literal inside `RelativePattern`. */
function escapeGlobLiteral(input: string): string {
  return input.replace(/([*?{}[\]()\\!])/g, '[$1]');
}

/** WebviewViewProvider for the ATC sidebar chat, tool blocks, diffs, and interactive approvals. */
export class AtcChatViewProvider implements vscode.WebviewViewProvider, vscode.Disposable {
  public static readonly viewType = 'atc.chatView';

  private view: vscode.WebviewView | undefined;
  private webviewReady = false;
  private readonly pendingMessages: HostToWebviewMessage[] = [];
  private readonly pendingEvents: ServerEvent[] = [];
  private readonly openPrompts = new Map<string, BlockingPromptEvent>();
  private readonly approvedChangedFiles = new Set<string>();
  private awaitingChatGptLogin = false;
  private readonly disposables: vscode.Disposable[] = [];

  constructor(
    private readonly extensionUri: vscode.Uri,
    private readonly client: AtcClient,
    private readonly starter: BackendStarter,
    private readonly callbacks?: ChatViewCallbacks
  ) {
    const onStatus = (status: ConnectionStatus, message?: string) => {
      if (status === 'stopped' || status === 'error' || status === 'starting') {
        this.openPrompts.clear();
        this.pendingEvents.length = 0;
        this.approvedChangedFiles.clear();
        this.awaitingChatGptLogin = false;
      }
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
    if (autoStart && this.starter.getWorkspaceRoot() && !this.client.isRunning && this.client.status === 'stopped') {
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

  openPanel(panel: 'general' | 'providers' | 'models' | 'cost' | 'permissions' | 'skills'): void {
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
      this.view.title = sanitizeUiText(event.title, 80);
    }

    if (event.type === 'file_changed' && event.path) {
      const root = this.starter.getWorkspaceRoot();
      const abs = path.isAbsolute(event.path)
        ? event.path
        : root
          ? path.resolve(root, event.path)
          : undefined;
      if (abs) {
        this.approvedChangedFiles.add(canonicalizePath(abs));
      }
    }

    if (event.type === 'chatgpt_login_started') {
      if (this.awaitingChatGptLogin && isAllowedChatGptLoginUrl(event.url)) {
        this.openSafeExternalUrl(event.url);
      }
    } else if (event.type === 'chatgpt_login_result') {
      this.awaitingChatGptLogin = false;
    }

    if (event.type === 'sessions_list') {
      this.callbacks?.onSessionsList?.(event.sessions);
    }

    if (event.type === 'prompt_cancelled') {
      for (const id of event.ids) {
        this.openPrompts.delete(id);
      }
    } else if (event.type === 'turn_end') {
      for (const [id, prompt] of this.openPrompts) {
        if (prompt.type !== 'trust_request') {
          this.openPrompts.delete(id);
        }
      }
    }

    if (isBlockingPromptEvent(event)) {
      this.openPrompts.set(event.id, event);

      // Notify the user when ATC blocks on an interactive prompt and the sidebar is hidden.
      if (!this.view || !this.view.visible) {
        const promptLabel =
          event.type === 'permission_request'
            ? `ATC permission request: ${sanitizeUiText(event.title, 120)}`
            : event.type === 'ask_request'
              ? `ATC question: ${sanitizeUiText(event.question, 120)}`
              : event.type === 'skill_request'
                ? `ATC skill approval: /${sanitizeUiText(event.name, 80)}`
                : event.type === 'trust_request'
                  ? `ATC needs project trust confirmation for ${sanitizeUiText(event.configPath, 120)}`
                  : `ATC reached ${event.used} tool calls — allow ${event.budget} more?`;
        void vscode.window.showInformationMessage(promptLabel, 'Focus ATC').then((choice) => {
          if (choice === 'Focus ATC') {
            void this.reveal();
          }
        });
      }
    }

    if (!this.webviewReady) {
      // Blocking prompts live in `openPrompts` so high-volume streaming events can never evict them.
      if (!isBlockingPromptEvent(event)) {
        this.pendingEvents.push(event);
        if (this.pendingEvents.length > 200) {
          this.pendingEvents.shift();
        }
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
    if (!msg || typeof msg !== 'object' || typeof msg.type !== 'string') {
      return;
    }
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
        // Replay every unresolved blocking prompt after state/setup so the card is never lost.
        for (const prompt of this.openPrompts.values()) {
          this.postToWebview({ type: 'atc_event', event: prompt });
        }
        for (const queued of this.pendingMessages.splice(0)) {
          this.postToWebview(queued);
        }
        break;
      }
      case 'send_atc': {
        if (!msg.payload || typeof msg.payload !== 'object' || typeof msg.payload.type !== 'string') {
          return;
        }
        if (msg.payload.type === 'chatgpt_login_start') {
          this.awaitingChatGptLogin = true;
        } else if (msg.payload.type === 'chatgpt_login_cancel') {
          this.awaitingChatGptLogin = false;
        } else if (
          msg.payload.type === 'permission_response' ||
          msg.payload.type === 'ask_response' ||
          msg.payload.type === 'skill_response' ||
          msg.payload.type === 'continue_response' ||
          msg.payload.type === 'trust_response'
        ) {
          this.openPrompts.delete(msg.payload.id);
        }
        if (!this.client.isRunning) {
          try {
            await this.starter.ensureStarted();
          } catch {
            return;
          }
        }
        this.client.send(msg.payload);
        break;
      }
      case 'open_file': {
        if (typeof msg.path === 'string') {
          await this.openWorkspaceFile(msg.path, typeof msg.line === 'number' ? msg.line : undefined);
        }
        break;
      }
      case 'open_diff': {
        if (typeof msg.path === 'string') {
          await this.openFileDiff(msg.path);
        }
        break;
      }
      case 'open_external_url': {
        if (typeof msg.url === 'string') {
          this.openSafeExternalUrl(msg.url);
        }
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
        if (typeof msg.query === 'string') {
          await this.searchWorkspaceFiles(msg.query);
        }
        break;
      }
      case 'attach_active_editor': {
        await this.attachActiveEditorContext();
        break;
      }
      case 'pick_images': {
        await this.pickAndAttachImages();
        break;
      }
      case 'attach_image_uris': {
        if (Array.isArray(msg.uris)) {
          await this.attachImageUris(msg.uris);
        }
        break;
      }
      case 'run_vscode_command': {
        if (isAllowedWebviewCommand(msg.command)) {
          await vscode.commands.executeCommand(msg.command);
        }
        break;
      }
      case 'start_backend': {
        try {
          await this.starter.ensureStarted();
        } catch {
          // Error already surfaced via status & notification.
        }
        break;
      }
      case 'restart_backend': {
        try {
          await this.starter.restart();
        } catch {
          // Error already surfaced via status & notification.
        }
        break;
      }
    }
  }

  private getAllowedWorkspaceRoots(): string[] {
    const roots: string[] = [];
    const bound = this.starter.getWorkspaceRoot();
    if (bound) {
      roots.push(bound);
    }
    for (const folder of vscode.workspace.workspaceFolders ?? []) {
      if (!roots.includes(folder.uri.fsPath)) {
        roots.push(folder.uri.fsPath);
      }
    }
    return roots;
  }

  private resolveAllowedWorkspaceUri(filePath: string): vscode.Uri | undefined {
    const cleaned = filePath.trim();
    if (!cleaned) {
      return undefined;
    }
    const root = this.starter.getWorkspaceRoot();
    if (!path.isAbsolute(cleaned) && !root) {
      return undefined;
    }
    const abs = path.isAbsolute(cleaned) ? cleaned : path.resolve(root!, cleaned);
    const roots = this.getAllowedWorkspaceRoots();
    if (!isPathAllowedForOpen(abs, roots, this.approvedChangedFiles)) {
      return undefined;
    }
    return vscode.Uri.file(abs);
  }

  private async openWorkspaceFile(filePath: string, line?: number): Promise<void> {
    try {
      const uri = this.resolveAllowedWorkspaceUri(filePath);
      if (!uri) {
        void vscode.window.showWarningMessage(`Blocked opening path outside the active workspace: ${sanitizeUiText(filePath, 120)}`);
        return;
      }
      const doc = await vscode.workspace.openTextDocument(uri);
      const editor = await vscode.window.showTextDocument(doc, { preview: true });
      if (line && line > 0) {
        const target = Math.min(line - 1, Math.max(0, doc.lineCount - 1));
        const pos = new vscode.Position(target, 0);
        editor.selection = new vscode.Selection(pos, pos);
        editor.revealRange(new vscode.Range(pos, pos), vscode.TextEditorRevealType.InCenter);
      }
    } catch (err) {
      void vscode.window.showWarningMessage(`Could not open ${sanitizeUiText(filePath, 120)}: ${String(err)}`);
    }
  }

  private async openFileDiff(filePath: string): Promise<void> {
    const uri = this.resolveAllowedWorkspaceUri(filePath);
    if (!uri) {
      void vscode.window.showWarningMessage(`Blocked opening diff outside the active workspace: ${sanitizeUiText(filePath, 120)}`);
      return;
    }
    try {
      await vscode.commands.executeCommand('git.openChange', uri);
    } catch {
      await this.openWorkspaceFile(filePath);
    }
  }

  private async searchWorkspaceFiles(query: string): Promise<void> {
    const root = this.starter.getWorkspaceRoot();
    if (!root) {
      this.postToWebview({ type: 'file_matches', query, files: [] });
      return;
    }
    const q = query.trim();
    const qLower = q.toLowerCase();
    const exclude = '**/{node_modules,.git,out,target,dist,.bloop,.metals}/**';

    // Scope searches strictly to the session's bound workspace root and filter during search
    // so large or multi-root workspaces do not drop exact matches or produce `../` paths.
    let uris: vscode.Uri[] = [];
    if (q.length > 0) {
      const safe = escapeGlobLiteral(q);
      uris = await vscode.workspace.findFiles(new vscode.RelativePattern(root, `**/*${safe}*`), exclude, 200);
    }
    if (uris.length < 20) {
      const broad = await vscode.workspace.findFiles(new vscode.RelativePattern(root, '**/*'), exclude, 500);
      const seen = new Set(uris.map((u) => u.fsPath));
      for (const u of broad) {
        if (!seen.has(u.fsPath)) {
          seen.add(u.fsPath);
          uris.push(u);
        }
      }
    }

    const matches: WorkspaceFileMatch[] = [];
    for (const uri of uris) {
      const rel = path.relative(root, uri.fsPath).replace(/\\/g, '/');
      if (rel.startsWith('..') || path.isAbsolute(rel)) {
        continue;
      }
      if (!qLower || rel.toLowerCase().includes(qLower)) {
        matches.push({ relativePath: rel, label: path.basename(rel) });
      }
    }
    matches.sort((a, b) => {
      if (qLower) {
        const aExact = a.label.toLowerCase() === qLower ? 0 : a.label.toLowerCase().startsWith(qLower) ? 1 : 2;
        const bExact = b.label.toLowerCase() === qLower ? 0 : b.label.toLowerCase().startsWith(qLower) ? 1 : 2;
        if (aExact !== bExact) {
          return aExact - bExact;
        }
      }
      return a.relativePath.length - b.relativePath.length || a.relativePath.localeCompare(b.relativePath);
    });
    this.postToWebview({ type: 'file_matches', query, files: matches.slice(0, 20) });
  }

  private async attachActiveEditorContext(): Promise<void> {
    const editor = vscode.window.activeTextEditor;
    if (!editor) {
      void vscode.window.showInformationMessage('No active editor to attach.');
      return;
    }
    const root = this.starter.getWorkspaceRoot();
    const sel = editor.selection;
    if (!sel.isEmpty) {
      const allowed = await confirmEditorContentAccess(
        this.client,
        root,
        editor.document.uri,
        'Attach Editor Selection'
      );
      if (!allowed) {
        return;
      }
    }
    const rel = root
      ? path.relative(root, editor.document.uri.fsPath).replace(/\\/g, '/')
      : editor.document.uri.fsPath;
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

  private async pickAndAttachImages(): Promise<void> {
    const root = this.starter.getWorkspaceRoot();
    const defaultUri = root ? vscode.Uri.file(root) : undefined;
    const picked = await vscode.window.showOpenDialog({
      canSelectMany: true,
      openLabel: 'Attach Image',
      defaultUri,
      filters: {
        Images: ['png', 'jpg', 'jpeg', 'gif', 'webp', 'bmp', 'tif', 'tiff'],
      },
    });
    if (!picked || picked.length === 0) {
      return;
    }
    await this.loadAndPostImages(picked);
  }

  private async attachImageUris(rawUris: string[]): Promise<void> {
    const uris: vscode.Uri[] = [];
    for (const raw of rawUris.slice(0, 10)) {
      if (typeof raw !== 'string' || !raw.trim()) {
        continue;
      }
      try {
        const uri = vscode.Uri.parse(raw.trim());
        if (uri.scheme === 'file') {
          uris.push(uri);
        }
      } catch {
        // Ignore malformed drop URIs.
      }
    }
    if (uris.length > 0) {
      await this.loadAndPostImages(uris);
    }
  }

  private async loadAndPostImages(uris: vscode.Uri[]): Promise<void> {
    const MAX_RAW_BYTES = 25 * 1024 * 1024;
    const EXT_MIME: Record<string, string> = {
      '.png': 'image/png',
      '.jpg': 'image/jpeg',
      '.jpeg': 'image/jpeg',
      '.gif': 'image/gif',
      '.webp': 'image/webp',
      '.bmp': 'image/bmp',
      '.tif': 'image/tiff',
      '.tiff': 'image/tiff',
    };
    const root = this.starter.getWorkspaceRoot();
    const attached: ImageAttachmentInput[] = [];
    for (const uri of uris.slice(0, 10)) {
      const ext = path.extname(uri.fsPath).toLowerCase();
      const mediaType = EXT_MIME[ext];
      if (!mediaType) {
        continue;
      }
      const allowed = await confirmEditorContentAccess(this.client, root, uri, 'Attach Image');
      if (!allowed) {
        continue;
      }
      try {
        const st = await fs.stat(uri.fsPath);
        if (!st.isFile()) {
          continue;
        }
        if (st.size > MAX_RAW_BYTES) {
          void vscode.window.showWarningMessage(
            `Skipped "${sanitizeUiText(path.basename(uri.fsPath), 80)}": image exceeds the 25 MB limit.`
          );
          continue;
        }
        const buf = await fs.readFile(uri.fsPath);
        const rel = root ? path.relative(root, uri.fsPath).replace(/\\/g, '/') : path.basename(uri.fsPath);
        const label = rel && !rel.startsWith('..') && !path.isAbsolute(rel) ? rel : path.basename(uri.fsPath);
        attached.push({
          mediaType,
          data: buf.toString('base64'),
          label,
        });
      } catch (err) {
        void vscode.window.showWarningMessage(
          `Could not read image "${sanitizeUiText(path.basename(uri.fsPath), 80)}": ${err instanceof Error ? err.message : String(err)}`
        );
      }
    }
    if (attached.length > 0) {
      this.postToWebview({ type: 'attached_images', images: attached });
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
      <div class="composer" id="composer">
        <div id="composer-images" class="composer-images hidden" aria-label="Attached images"></div>
        <div class="composer-input-row">
          <textarea
            id="prompt-input"
            class="prompt-input"
            rows="1"
            placeholder="Ask ATC… (/ commands, @ files, paste or drop images)"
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
