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
  StateEvent,
  TrustRequestEvent,
  WebviewToHostMessage,
  WorkspaceFileMatch,
} from './protocol';
import { buildWebviewHtml } from './webviewHtml';

export interface BackendStarter {
  ensureStarted(): Promise<void>;
  restart(): Promise<void>;
  getWorkspaceRoot(): string | undefined;
}

export interface ChatViewCallbacks {
  onSessionsList?(sessions: SavedSessionSummary[], requestId?: string): void;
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

const ORPHANABLE_STREAM_TYPES: ReadonlySet<ServerEvent['type']> = new Set([
  'delta',
  'thinking',
  'tool_print',
  'command_output',
  'tool_end',
  'assistant_end',
]);

const MAX_PENDING_EVENTS = 200;
const FILE_CACHE_TTL_MS = 5000;
const WORKSPACE_EXCLUDE_GLOB = '**/{node_modules,.git,out,target,dist,.bloop,.metals}/**';
const MAX_SINGLE_IMAGE_BYTES = 25 * 1024 * 1024;
const MAX_TOTAL_IMAGE_BYTES = 45 * 1024 * 1024;

/** Escape glob metacharacters so user `@` queries stay literal inside `RelativePattern`. */
function escapeGlobLiteral(input: string): string {
  return input.replace(/([*?{}[\]()\\!])/g, '[$1]');
}

function isRelativeInsideRoot(rel: string): boolean {
  return rel !== '..' && !rel.startsWith('../') && !path.isAbsolute(rel);
}

/** WebviewViewProvider for the ATC sidebar chat, tool blocks, diffs, and interactive approvals. */
export class AtcChatViewProvider implements vscode.WebviewViewProvider, vscode.Disposable {
  public static readonly viewType = 'atc.chatView';

  private view: vscode.WebviewView | undefined;
  private webviewReady = false;
  private connectionMessage: string | undefined;
  private readonly pendingMessages: HostToWebviewMessage[] = [];
  private readonly pendingEvents: ServerEvent[] = [];
  private readonly openPrompts = new Map<string, BlockingPromptEvent>();
  private readonly approvedChangedFiles = new Set<string>();
  private awaitingChatGptLogin = false;
  private readonly disposables: vscode.Disposable[] = [];
  private viewDisposables: vscode.Disposable[] = [];

  private fileSearchCts: vscode.CancellationTokenSource | undefined;
  private workspaceFileCache: { root: string; files: WorkspaceFileMatch[]; fetchedAt: number } | undefined;
  private workspaceWatcher: vscode.FileSystemWatcher | undefined;
  private workspaceWatcherRoot: string | undefined;

  constructor(
    private readonly extensionUri: vscode.Uri,
    private readonly client: AtcClient,
    private readonly starter: BackendStarter,
    private readonly callbacks?: ChatViewCallbacks
  ) {
    const onStatus = (status: ConnectionStatus, message?: string) => {
      this.connectionMessage = message;
      if (status === 'stopped' || status === 'error' || status === 'starting') {
        this.openPrompts.clear();
        this.pendingEvents.length = 0;
        this.approvedChangedFiles.clear();
        this.awaitingChatGptLogin = false;
      }
      // Hydration sends the latest status first. Replaying an earlier 'starting' afterwards
      // would clear the restored conversation or the pending startup question.
      if (!this.webviewReady) return;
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

  private disposeViewListeners(): void {
    for (const d of this.viewDisposables) {
      d.dispose();
    }
    this.viewDisposables = [];
  }

  resolveWebviewView(webviewView: vscode.WebviewView): void {
    this.disposeViewListeners();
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
      this.viewDisposables
    );

    webviewView.onDidDispose(
      () => {
        if (this.view === webviewView) {
          this.view = undefined;
          this.webviewReady = false;
          this.disposeViewListeners();
        }
      },
      undefined,
      this.viewDisposables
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
        void vscode.env.openExternal(vscode.Uri.parse(parsed.href));
      }
    } catch {
      // ignore invalid URLs
    }
  }

  /**
   * Buffer pre-mount events compactly and coherently so high-volume streaming deltas never evict
   * the active turn's opening events or leave orphaned stream fragments on replay.
   */
  private enqueuePendingEvent(event: ServerEvent): void {
    // Latest state is replayed directly from `this.client.state` on `webview_ready`.
    if (event.type === 'state' || event.type === 'ready') {
      return;
    }
    if (event.type === 'session_cleared' || event.type === 'history_restored') {
      this.pendingEvents.length = 0;
      this.pendingEvents.push(event);
      return;
    }

    // Coalesce adjacent stream chunks and supersede volatile status snapshots.
    const last = this.pendingEvents[this.pendingEvents.length - 1];
    if (event.type === 'delta' && last?.type === 'delta') {
      this.pendingEvents[this.pendingEvents.length - 1] = { ...last, ...event, text: last.text + event.text };
      return;
    }
    if (event.type === 'thinking' && last?.type === 'thinking') {
      this.pendingEvents[this.pendingEvents.length - 1] = { ...last, ...event, delta: last.delta + event.delta };
      return;
    }
    if (event.type === 'command_output' && last?.type === 'command_output') {
      this.pendingEvents[this.pendingEvents.length - 1] = { type: 'command_output', text: last.text + event.text };
      return;
    }
    if (event.type === 'tool_print' && last?.type === 'tool_print' && last.classified === event.classified) {
      this.pendingEvents[this.pendingEvents.length - 1] = {
        type: 'tool_print',
        text: last.text + event.text,
        classified: last.classified,
      };
      return;
    }
    if (event.type === 'status' || event.type === 'todos' || event.type === 'suggestion') {
      const prevIdx = this.pendingEvents.findIndex((e) => e.type === event.type);
      if (prevIdx >= 0) {
        this.pendingEvents.splice(prevIdx, 1);
      }
    }

    this.pendingEvents.push(event);
    this.trimPendingEventsCoherently();
  }

  private trimPendingEventsCoherently(): void {
    while (this.pendingEvents.length > MAX_PENDING_EVENTS) {
      // Locate the start of an active (unfinished) turn, if any.
      let activeTurnStart = -1;
      for (let i = this.pendingEvents.length - 1; i >= 0; i--) {
        const t = this.pendingEvents[i]!.type;
        if (t === 'turn_end') {
          break;
        }
        if (t === 'turn_start') {
          activeTurnStart = i;
          break;
        }
      }

      if (activeTurnStart > 0) {
        // Evict the oldest complete turn (or oldest pre-turn event) before the active turn.
        if (this.pendingEvents[0]!.type === 'turn_start') {
          let endIdx = -1;
          for (let i = 1; i < activeTurnStart; i++) {
            if (this.pendingEvents[i]!.type === 'turn_end') {
              endIdx = i;
              break;
            }
          }
          if (endIdx > 0) {
            this.pendingEvents.splice(0, endIdx + 1);
          } else {
            this.pendingEvents.splice(0, activeTurnStart);
          }
        } else {
          this.pendingEvents.shift();
          this.dropLeadingOrphanedDeltas(activeTurnStart - 1);
        }
        continue;
      }

      if (activeTurnStart === 0) {
        // Active turn itself exceeds the cap: preserve `pendingEvents[0]` (`turn_start`) and drop
        // the earliest completed inner block (tool_start..tool_end or delta) after index 0.
        let removed = false;
        for (let i = 1; i < this.pendingEvents.length - 1; i++) {
          const item = this.pendingEvents[i]!;
          if (item.type === 'tool_start') {
            const endIdx = this.pendingEvents.findIndex(
              (e, idx) => idx > i && e.type === 'tool_end' && e.id === item.id
            );
            if (endIdx > i) {
              this.pendingEvents.splice(i, endIdx - i + 1);
              removed = true;
              break;
            }
          } else if (item.type === 'delta' || item.type === 'thinking' || item.type === 'assistant_end') {
            this.pendingEvents.splice(i, 1);
            removed = true;
            break;
          }
        }
        if (!removed) {
          this.pendingEvents.splice(1, 1);
        }
        continue;
      }

      // No active turn: drop oldest event and clean up any orphaned stream deltas.
      this.pendingEvents.shift();
      this.dropLeadingOrphanedDeltas(this.pendingEvents.length);
    }
  }

  private dropLeadingOrphanedDeltas(limit: number): void {
    let drop = 0;
    while (drop < limit && drop < this.pendingEvents.length && ORPHANABLE_STREAM_TYPES.has(this.pendingEvents[drop]!.type)) {
      drop++;
    }
    if (drop > 0) {
      this.pendingEvents.splice(0, drop);
    }
  }

  private handleServerEvent(event: ServerEvent): void {
    if (event.type === 'session_cleared' || event.type === 'history_restored') {
      this.approvedChangedFiles.clear();
    }
    if (this.view && (event.type === 'title' || event.type === 'ready')) {
      const title = event.type === 'title' ? event.title : event.state.title;
      this.view.title = title ? sanitizeUiText(title, 80) : undefined;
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
      this.callbacks?.onSessionsList?.(event.sessions, event.requestId);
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
        this.enqueuePendingEvent(event);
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
          message: this.connectionMessage,
          launchInfo: this.client.launchDescription,
        });
        if (this.client.state) {
          if (this.view && this.client.state.title) {
            this.view.title = sanitizeUiText(this.client.state.title, 80);
          }
          const caps = this.client.readyCapabilities;
          const hydratedState: StateEvent = caps
            ? {
                ...this.client.state,
                settingSpecs: this.client.state.settingSpecs ?? caps.settingSpecs,
                reasoningEfforts: this.client.state.reasoningEfforts ?? caps.reasoningEfforts,
                imageLimits: this.client.state.imageLimits ?? caps.imageLimits,
              }
            : this.client.state;
          this.postToWebview({ type: 'atc_event', event: hydratedState });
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

  private ensureWorkspaceFileWatcher(root: string): void {
    if (this.workspaceWatcherRoot === root && this.workspaceWatcher) {
      return;
    }
    this.workspaceWatcher?.dispose();
    this.workspaceWatcherRoot = root;
    this.workspaceFileCache = undefined;
    const watcher = vscode.workspace.createFileSystemWatcher(new vscode.RelativePattern(root, '**/*'));
    watcher.onDidCreate(() => {
      this.workspaceFileCache = undefined;
    });
    watcher.onDidDelete(() => {
      this.workspaceFileCache = undefined;
    });
    this.workspaceWatcher = watcher;
  }

  private async getCachedBroadWorkspaceFiles(
    root: string,
    token: vscode.CancellationToken
  ): Promise<WorkspaceFileMatch[] | undefined> {
    const now = Date.now();
    if (
      this.workspaceFileCache &&
      this.workspaceFileCache.root === root &&
      now - this.workspaceFileCache.fetchedAt < FILE_CACHE_TTL_MS
    ) {
      return this.workspaceFileCache.files;
    }
    const uris = await vscode.workspace.findFiles(
      new vscode.RelativePattern(root, '**/*'),
      WORKSPACE_EXCLUDE_GLOB,
      500,
      token
    );
    if (token.isCancellationRequested) {
      return undefined;
    }
    const files: WorkspaceFileMatch[] = [];
    for (const uri of uris) {
      const rel = path.relative(root, uri.fsPath).replace(/\\/g, '/');
      if (isRelativeInsideRoot(rel)) {
        files.push({ relativePath: rel, label: path.basename(rel) });
      }
    }
    this.workspaceFileCache = { root, files, fetchedAt: Date.now() };
    return files;
  }

  private async searchWorkspaceFiles(query: string): Promise<void> {
    const root = this.starter.getWorkspaceRoot();
    if (!root) {
      this.postToWebview({ type: 'file_matches', query, files: [] });
      return;
    }

    this.ensureWorkspaceFileWatcher(root);

    // Cancel any prior in-flight workspace search so rapid keystrokes do not pile up scans.
    if (this.fileSearchCts) {
      this.fileSearchCts.cancel();
      this.fileSearchCts.dispose();
    }
    const cts = new vscode.CancellationTokenSource();
    this.fileSearchCts = cts;
    const token = cts.token;

    const q = query.trim();
    const qLower = q.toLowerCase();

    try {
      let candidates: WorkspaceFileMatch[] = [];

      if (q.length > 0) {
        const safe = escapeGlobLiteral(q);
        const uris = await vscode.workspace.findFiles(
          new vscode.RelativePattern(root, `**/*${safe}*`),
          WORKSPACE_EXCLUDE_GLOB,
          200,
          token
        );
        if (token.isCancellationRequested) {
          return;
        }
        for (const uri of uris) {
          const rel = path.relative(root, uri.fsPath).replace(/\\/g, '/');
          if (isRelativeInsideRoot(rel)) {
            candidates.push({ relativePath: rel, label: path.basename(rel) });
          }
        }
        // Only fall back to the cached broad scan when the specific glob returned zero matches
        // (e.g., case-insensitive substring or cross-segment path queries).
        if (candidates.length === 0) {
          const broad = await this.getCachedBroadWorkspaceFiles(root, token);
          if (!broad || token.isCancellationRequested) {
            return;
          }
          candidates = broad;
        }
      } else {
        const broad = await this.getCachedBroadWorkspaceFiles(root, token);
        if (!broad || token.isCancellationRequested) {
          return;
        }
        candidates = broad;
      }

      const matches = qLower
        ? candidates.filter((item) => item.relativePath.toLowerCase().includes(qLower))
        : [...candidates];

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

      if (!token.isCancellationRequested) {
        this.postToWebview({ type: 'file_matches', query, files: matches.slice(0, 20) });
      }
    } finally {
      if (this.fileSearchCts === cts) {
        this.fileSearchCts = undefined;
      }
      cts.dispose();
    }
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
    const limits = this.client.state?.imageLimits ?? this.client.readyCapabilities?.imageLimits;
    const maxImages = limits?.maxImagesPerMessage ?? 10;
    const maxRawBytes = limits?.maxRawBytesPerImage ?? MAX_SINGLE_IMAGE_BYTES;
    const maxTotalRawBytes = limits?.maxTotalRawBytes ?? MAX_TOTAL_IMAGE_BYTES;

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
    let totalRawBytes = 0;

    for (const uri of uris.slice(0, maxImages)) {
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
        if (st.size > maxRawBytes) {
          void vscode.window.showWarningMessage(
            `Skipped "${sanitizeUiText(path.basename(uri.fsPath), 80)}": image exceeds the ${Math.round(maxRawBytes / (1024 * 1024))} MB per-image limit.`
          );
          continue;
        }
        if (totalRawBytes + st.size > maxTotalRawBytes) {
          void vscode.window.showWarningMessage(
            `Skipped "${sanitizeUiText(path.basename(uri.fsPath), 80)}": combined images would exceed the ${Math.round(maxTotalRawBytes / (1024 * 1024))} MB payload limit.`
          );
          continue;
        }
        const buf = await fs.readFile(uri.fsPath);
        totalRawBytes += buf.byteLength;
        const rel = root ? path.relative(root, uri.fsPath).replace(/\\/g, '/') : path.basename(uri.fsPath);
        const label = rel && isRelativeInsideRoot(rel) ? rel : path.basename(uri.fsPath);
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
    return buildWebviewHtml({
      cspSource: webview.cspSource,
      nonce,
      scriptUri: String(scriptUri),
      styleUri: String(styleUri),
    });
  }

  dispose(): void {
    this.disposeViewListeners();
    if (this.fileSearchCts) {
      this.fileSearchCts.cancel();
      this.fileSearchCts.dispose();
      this.fileSearchCts = undefined;
    }
    this.workspaceWatcher?.dispose();
    this.workspaceWatcher = undefined;
    for (const d of this.disposables) {
      d.dispose();
    }
  }
}
