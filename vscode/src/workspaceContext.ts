import * as fs from 'node:fs/promises';
import * as path from 'node:path';
import * as vscode from 'vscode';
import { AtcClient } from './atcClient';
import { isPathAllowedForOpen, sanitizeUiText } from './hostSecurity';
import { confirmEditorContentAccess } from './pathPolicyGuard';
import { HostToWebviewMessage, ImageAttachmentInput, WorkspaceFileMatch } from './protocol';

const FILE_CACHE_TTL_MS = 5000;
const WORKSPACE_EXCLUDE_GLOB = '**/{node_modules,.git,out,target,dist,.bloop,.metals}/**';
const MAX_SINGLE_IMAGE_BYTES = 25 * 1024 * 1024;
const MAX_TOTAL_IMAGE_BYTES = 45 * 1024 * 1024;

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

/** Escape glob metacharacters so user `@` queries stay literal inside `RelativePattern`. */
function escapeGlobLiteral(input: string): string {
  return input.replace(/([*?{}[\]()\\!])/g, '[$1]');
}

function isRelativeInsideRoot(rel: string): boolean {
  return rel !== '..' && !rel.startsWith('../') && !path.isAbsolute(rel);
}

export function formatEditorSelection(
  editor: vscode.TextEditor,
  root?: string
): { label: string; block: string; rawCode: string } {
  const rel = root
    ? path.relative(root, editor.document.uri.fsPath).replace(/\\/g, '/')
    : editor.document.uri.fsPath;
  const sel = editor.selection;
  const startLine = sel.start.line + 1;
  const endLine = sel.end.line + 1;
  const lang = editor.document.languageId;
  const rawCode = editor.document.getText(sel);
  const label = `${rel}:${startLine}-${endLine}`;
  const block = `\`${label}\`:\n\`\`\`${lang}\n${rawCode}\n\`\`\``;
  return { label, block, rawCode };
}

/** Handles workspace file opening, `@` file search/caching, active-editor attachment, and image file loading. */
export class WorkspaceContextHelper implements vscode.Disposable {
  private fileSearchCts: vscode.CancellationTokenSource | undefined;
  private workspaceFileCache: { root: string; files: WorkspaceFileMatch[]; fetchedAt: number } | undefined;
  private workspaceWatcher: vscode.FileSystemWatcher | undefined;
  private workspaceWatcherRoot: string | undefined;

  constructor(
    private readonly client: AtcClient,
    private readonly getWorkspaceRoot: () => string | undefined,
    private readonly approvedChangedFiles: ReadonlySet<string>,
    private readonly postToWebview: (message: HostToWebviewMessage) => void
  ) {}

  private getAllowedWorkspaceRoots(): string[] {
    const roots: string[] = [];
    const bound = this.getWorkspaceRoot();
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
    const root = this.getWorkspaceRoot();
    if (!path.isAbsolute(cleaned) && !root) {
      return undefined;
    }
    const abs = path.isAbsolute(cleaned) ? cleaned : path.resolve(root!, cleaned);
    if (!isPathAllowedForOpen(abs, this.getAllowedWorkspaceRoots(), this.approvedChangedFiles)) {
      return undefined;
    }
    return vscode.Uri.file(abs);
  }

  async openWorkspaceFile(filePath: string, line?: number): Promise<void> {
    try {
      const uri = this.resolveAllowedWorkspaceUri(filePath);
      if (!uri) {
        void vscode.window.showWarningMessage(
          `Blocked opening path outside the active workspace: ${sanitizeUiText(filePath, 120)}`
        );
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

  async openFileDiff(filePath: string): Promise<void> {
    const uri = this.resolveAllowedWorkspaceUri(filePath);
    if (!uri) {
      void vscode.window.showWarningMessage(
        `Blocked opening diff outside the active workspace: ${sanitizeUiText(filePath, 120)}`
      );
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

  async searchWorkspaceFiles(query: string): Promise<void> {
    const root = this.getWorkspaceRoot();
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
        // Fall back to the cached broad scan for case-insensitive or cross-segment queries.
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

  async attachActiveEditorContext(): Promise<void> {
    const editor = vscode.window.activeTextEditor;
    if (!editor) {
      void vscode.window.showInformationMessage('No active editor to attach.');
      return;
    }
    const root = this.getWorkspaceRoot();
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
    if (!sel.isEmpty) {
      const { label, block } = formatEditorSelection(editor, root);
      this.postToWebview({ type: 'active_editor_context', label, snippet: `Regarding ${block}\n` });
    } else {
      const rel = root
        ? path.relative(root, editor.document.uri.fsPath).replace(/\\/g, '/')
        : editor.document.uri.fsPath;
      const line = sel.active.line + 1;
      const label = `${rel}:${line}`;
      const snippet = `\`${rel}\` (line ${line}) `;
      this.postToWebview({ type: 'active_editor_context', label, snippet });
    }
  }

  async pickAndAttachImages(): Promise<void> {
    const root = this.getWorkspaceRoot();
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

  async attachImageUris(rawUris: string[]): Promise<void> {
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

    const root = this.getWorkspaceRoot();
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

  dispose(): void {
    if (this.fileSearchCts) {
      this.fileSearchCts.cancel();
      this.fileSearchCts.dispose();
      this.fileSearchCts = undefined;
    }
    this.workspaceWatcher?.dispose();
    this.workspaceWatcher = undefined;
  }
}
