import * as crypto from 'node:crypto';
import * as path from 'node:path';
import * as vscode from 'vscode';
import { AtcClient } from './atcClient';
import {
  canonicalizePath,
  isAllowedChatGptLoginUrl,
  isAllowedWebviewCommand,
  sanitizeUiText,
} from './hostSecurity';
import { isBlockingPromptEvent, PendingEventQueue } from './pendingEventQueue';
import {
  BlockingPromptEvent,
  ConnectionStatus,
  HostToWebviewMessage,
  SavedSessionSummary,
  ServerEvent,
  StateEvent,
  WebviewToHostMessage,
} from './protocol';
import { buildWebviewHtml } from './webviewHtml';
import { WorkspaceContextHelper } from './workspaceContext';

export interface BackendStarter {
  ensureStarted(): Promise<void>;
  restart(): Promise<void>;
  getWorkspaceRoot(): string | undefined;
}

export interface ChatViewCallbacks {
  onSessionsList?(sessions: SavedSessionSummary[], requestId?: string): void;
}

/** WebviewViewProvider for the ATC sidebar chat, tool blocks, diffs, and interactive approvals. */
export class AtcChatViewProvider implements vscode.WebviewViewProvider, vscode.Disposable {
  public static readonly viewType = 'atc.chatView';

  private view: vscode.WebviewView | undefined;
  private webviewReady = false;
  private connectionMessage: string | undefined;
  private readonly pendingMessages: HostToWebviewMessage[] = [];
  private readonly pendingEvents = new PendingEventQueue();
  private readonly openPrompts = new Map<string, BlockingPromptEvent>();
  private readonly approvedChangedFiles = new Set<string>();
  private awaitingChatGptLogin = false;
  private readonly disposables: vscode.Disposable[] = [];
  private viewDisposables: vscode.Disposable[] = [];
  private readonly workspaceContext: WorkspaceContextHelper;

  constructor(
    private readonly extensionUri: vscode.Uri,
    private readonly client: AtcClient,
    private readonly starter: BackendStarter,
    private readonly callbacks?: ChatViewCallbacks
  ) {
    this.workspaceContext = new WorkspaceContextHelper(
      client,
      () => starter.getWorkspaceRoot(),
      this.approvedChangedFiles,
      (message) => this.postToWebview(message)
    );

    const onStatus = (status: ConnectionStatus, message?: string) => {
      this.connectionMessage = message;
      if (status === 'stopped' || status === 'error' || status === 'starting') {
        this.openPrompts.clear();
        this.pendingEvents.clear();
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
        void this.handleWebviewMessage(msg).catch((err) => {
          void vscode.window.showErrorMessage(
            `ATC action failed: ${err instanceof Error ? err.message : String(err)}`
          );
        });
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
      void this.starter.ensureStarted().catch(() => {
        // Error already surfaced via status & notification.
      });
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
        this.pendingEvents.enqueue(event);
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
        for (const event of this.pendingEvents.drain()) {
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
          await this.workspaceContext.openWorkspaceFile(msg.path, typeof msg.line === 'number' ? msg.line : undefined);
        }
        break;
      }
      case 'open_diff': {
        if (typeof msg.path === 'string') {
          await this.workspaceContext.openFileDiff(msg.path);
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
          try {
            await this.starter.restart();
          } catch {
            // Error already surfaced via status & notification.
          }
        }
        break;
      }
      case 'search_files': {
        if (typeof msg.query === 'string') {
          await this.workspaceContext.searchWorkspaceFiles(msg.query);
        }
        break;
      }
      case 'attach_active_editor': {
        await this.workspaceContext.attachActiveEditorContext();
        break;
      }
      case 'pick_images': {
        await this.workspaceContext.pickAndAttachImages();
        break;
      }
      case 'attach_image_uris': {
        if (Array.isArray(msg.uris)) {
          await this.workspaceContext.attachImageUris(msg.uris);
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
    this.workspaceContext.dispose();
    for (const d of this.disposables) {
      d.dispose();
    }
  }
}
