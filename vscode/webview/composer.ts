import {
  ClientMessage,
  CommandEntry,
  ConnectionStatus,
  ImageAttachmentInput,
  ImageLimitsInfo,
  StateEvent,
  WebviewToHostMessage,
  WorkspaceFileMatch,
} from '../src/protocol';
import { ComposerImageAttachments } from './composer/images';
import { isImeComposing, WebviewDom } from './dom';
import { escapeHtml } from './highlight';
import { SheetKind } from './sheets';

const DEFAULT_PLACEHOLDER = 'Ask ATC… (/ commands, @ files, paste or drop images)';
const BUSY_PLACEHOLDER = 'Steer ATC mid-turn, or Esc to stop…';

type PopupKind = 'slash' | 'file' | null;

interface PopupCandidate {
  label: string;
  description: string;
  insert: string;
}

export interface ComposerHost {
  sendAtc(payload: ClientMessage): void;
  postHost(msg: WebviewToHostMessage): void;
  getState(): StateEvent | undefined;
  getConnectionStatus(): ConnectionStatus;
  getActiveSheet(): SheetKind;
  setActiveSheet(next: SheetKind): void;
  isExpandedView(): boolean;
  toggleExpandedView(): void;
  cycleSandboxMode(): void;
  appendNotice(kind: 'info' | 'success' | 'warn' | 'error', message: string): void;
}

/**
 * Manages the floating composer input, prompt history, predictions, pending image attachments,
 * `/` and `@` popups, and `+` quick menu.
 */
export class ComposerController {
  private readonly images: ComposerImageAttachments;
  private currentSuggestion: string | null = null;
  private isBusy = false;
  private streamSpeedTimer: number | undefined;

  private readonly promptHistory: string[] = [];
  private historyIndex = -1;
  private historyDraft = '';

  private popupKind: PopupKind = null;
  private popupCandidates: PopupCandidate[] = [];
  private popupIndex = 0;
  private fileSearchTimer: number | undefined;
  private lastFileSearchQuery: string | undefined;
  private popupRange: { start: number; end: number } | undefined;

  constructor(
    private readonly dom: WebviewDom,
    private readonly host: ComposerHost
  ) {
    this.images = new ComposerImageAttachments(
      this.dom.composerImagesEl,
      (message) => this.host.appendNotice('warn', message),
      () => this.syncComposerButtons()
    );
    this.wireEvents();
    this.syncComposerButtons();
    this.syncPlaceholderAndSuggestion();
  }

  get isPlusMenuOpen(): boolean {
    return !this.dom.plusMenu.classList.contains('hidden');
  }

  setImageLimits(limits?: ImageLimitsInfo): void {
    this.images.setLimits(limits);
  }

  setSuggestion(text: string | null): void {
    this.currentSuggestion = text && text.trim().length > 0 ? text.trim() : null;
    this.syncPlaceholderAndSuggestion();
  }

  setBusy(busy: boolean): void {
    this.isBusy = busy;
    if (busy) {
      this.setSuggestion(null);
    } else {
      this.setStreamSpeed();
    }
    this.syncPlaceholderAndSuggestion();
    this.syncComposerButtons();
  }

  setStreamSpeed(tokensPerSecond?: number): void {
    window.clearTimeout(this.streamSpeedTimer);
    const speed = this.dom.streamSpeed;
    if (tokensPerSecond === undefined) {
      speed.classList.add('hidden');
      speed.textContent = '';
      return;
    }
    speed.textContent = `${tokensPerSecond} tok/s`;
    speed.classList.remove('hidden');
    // Expire stalled streams with the backend's two-second sampling window.
    this.streamSpeedTimer = window.setTimeout(() => this.setStreamSpeed(), 2000);
  }

  clearPendingImages(): void {
    this.images.clear();
  }

  insertText(text: string, submit = false): void {
    const typed = this.dom.promptInput.value;
    this.replaceInput(typed ? `${typed}\n${text}` : text);
    if (submit) {
      this.submitComposer();
    }
  }

  replaceInput(text: string): void {
    this.hidePopup();
    this.historyIndex = -1;
    this.dom.promptInput.value = text;
    this.autoResizeInput();
    this.syncPlaceholderAndSuggestion();
    this.syncComposerButtons();
    this.dom.promptInput.focus();
  }

  /** Prepend unconsumed steering input ahead of any text typed since. */
  returnText(text: string): void {
    if (!text) return;
    const typed = this.dom.promptInput.value;
    this.replaceInput(typed ? `${text}\n${typed}` : text);
  }

  insertCodeForRun(code: string): void {
    this.replaceInput(code.includes('\n') ? `/run\n${code}` : `/run ${code}`);
  }

  closePlusMenu(): void {
    this.dom.plusMenu.classList.add('hidden');
    this.dom.plusBtn.classList.remove('active');
    this.dom.plusBtn.setAttribute('aria-expanded', 'false');
  }

  hidePopup(): void {
    this.popupKind = null;
    this.popupCandidates = [];
    this.popupIndex = 0;
    this.lastFileSearchQuery = undefined;
    this.popupRange = undefined;
    this.dom.promptInput.removeAttribute('aria-activedescendant');
    this.dom.promptInput.setAttribute('aria-expanded', 'false');
    if (this.fileSearchTimer !== undefined) {
      window.clearTimeout(this.fileSearchTimer);
      this.fileSearchTimer = undefined;
    }
    this.dom.popupMenu.classList.add('hidden');
    this.dom.popupMenu.innerHTML = '';
  }

  handleFileMatches(query: string, files: WorkspaceFileMatch[]): void {
    // Discard stale out-of-order responses for superseded `@` queries.
    if (
      this.popupKind !== 'file' ||
      query !== this.lastFileSearchQuery ||
      this.dom.promptInput.selectionStart !== this.popupRange?.end
    ) {
      return;
    }
    this.popupCandidates = files.map((f) => ({
      label: f.relativePath,
      description: f.label,
      insert: f.relativePath,
    }));
    this.popupIndex = 0;
    this.renderPopup();
  }

  addPendingImage(input: ImageAttachmentInput): void {
    this.images.add(input);
  }

  private autoResizeInput(): void {
    this.dom.promptInput.style.height = 'auto';
    this.dom.promptInput.style.height = `${Math.min(this.dom.promptInput.scrollHeight, 144)}px`;
  }

  private syncComposerButtons(): void {
    const hasContent = this.dom.promptInput.value.trim().length > 0 || this.images.count > 0;
    this.dom.stopBtn.classList.toggle('hidden', !this.isBusy);
    if (this.isBusy) {
      this.dom.sendBtn.classList.toggle('hidden', !hasContent);
      this.dom.sendBtn.classList.remove('is-idle');
      this.dom.sendBtn.setAttribute('aria-label', 'Queue steering note');
      this.dom.sendBtn.dataset.tip = 'Queue steering note';
      this.dom.sendBtn.dataset.tipSub = 'Redirects ATC before the next tool call (Enter)';
    } else {
      this.dom.sendBtn.classList.remove('hidden');
      this.dom.sendBtn.classList.toggle('is-idle', !hasContent);
      this.dom.sendBtn.setAttribute('aria-label', 'Send prompt');
      this.dom.sendBtn.dataset.tip = 'Send prompt to ATC';
      this.dom.sendBtn.dataset.tipSub = 'Enter to send · Shift+Enter for newline';
    }
  }

  private syncPlaceholderAndSuggestion(): void {
    const isEmpty = this.dom.promptInput.value.length === 0;
    if (this.isBusy) {
      this.dom.promptInput.placeholder = BUSY_PLACEHOLDER;
      this.dom.promptInput.classList.remove('has-prediction');
      this.dom.suggestionTabBtn.classList.add('hidden');
    } else if (this.currentSuggestion && isEmpty) {
      this.dom.promptInput.placeholder = this.currentSuggestion;
      this.dom.promptInput.classList.add('has-prediction');
      this.dom.suggestionTabBtn.classList.remove('hidden');
    } else {
      this.dom.promptInput.placeholder = DEFAULT_PLACEHOLDER;
      this.dom.promptInput.classList.remove('has-prediction');
      this.dom.suggestionTabBtn.classList.add('hidden');
    }
  }

  private renderPlusMenu(): void {
    const isMac = typeof navigator !== 'undefined' && /Mac|iPhone|iPad/i.test(navigator.platform || navigator.userAgent);
    const items = [
      { action: 'attach_image', label: 'Attach image…', key: isMac ? 'Cmd+V' : 'Ctrl+V' },
      { action: 'attach', label: 'Attach editor selection / file', key: '' },
      { action: 'files', label: 'Search workspace files', key: '@' },
      { action: 'slash', label: 'Slash commands & skills', key: '/' },
      {
        action: 'expand',
        label: this.host.isExpandedView() ? 'Compact view' : 'Expanded view',
        key: 'Ctrl+O',
      },
      { action: 'cost', label: 'Usage & context breakdown', key: '/cost' },
      { action: 'perms', label: 'Permissions & session grants', key: '/perms' },
      { action: 'skills', label: 'Manage skills', key: '/skills' },
    ];
    this.dom.plusMenu.innerHTML = items
      .map(
        (item) =>
          `<button type="button" class="plus-menu-item" role="menuitem" data-plus-action="${item.action}">
            <span>${escapeHtml(item.label)}</span>
            ${item.key ? `<span class="plus-menu-key">${escapeHtml(item.key)}</span>` : ''}
          </button>`
      )
      .join('');
  }

  private togglePlusMenu(): void {
    const willOpen = this.dom.plusMenu.classList.contains('hidden');
    if (willOpen) {
      this.host.setActiveSheet(null);
      this.hidePopup();
      this.renderPlusMenu();
      this.dom.plusMenu.classList.remove('hidden');
      this.dom.plusBtn.classList.add('active');
      this.dom.plusBtn.setAttribute('aria-expanded', 'true');
    } else {
      this.closePlusMenu();
    }
  }

  private renderPopup(): void {
    if (!this.popupKind || this.popupCandidates.length === 0) {
      this.hidePopup();
      return;
    }
    this.host.setActiveSheet(null);
    this.closePlusMenu();
    this.dom.popupMenu.innerHTML = this.popupCandidates
      .map(
        (item, idx) =>
          `<div class="popup-item" role="option" data-idx="${idx}" id="completion-${idx}" aria-selected="false">
            <span class="popup-item-name">${escapeHtml(item.label)}</span>
            <span class="popup-item-desc">${escapeHtml(item.description)}</span>
          </div>`
      )
      .join('');
    this.dom.popupMenu.classList.remove('hidden');
    this.dom.promptInput.setAttribute('aria-expanded', 'true');
    this.selectPopupItem(this.popupIndex);
  }

  private selectPopupItem(index: number): void {
    const { popupMenu, promptInput } = this.dom;
    const previous = popupMenu.children[this.popupIndex];
    previous?.classList.remove('active');
    previous?.setAttribute('aria-selected', 'false');
    this.popupIndex = index;
    const active = popupMenu.children[index];
    active?.classList.add('active');
    active?.setAttribute('aria-selected', 'true');
    promptInput.setAttribute('aria-activedescendant', `completion-${index}`);
    active?.scrollIntoView({ block: 'nearest' });
  }

  private acceptPopupCandidate(index: number): void {
    const item = this.popupCandidates[index];
    const range = this.popupRange;
    if (!item || !range) {
      return;
    }
    const input = this.dom.promptInput;
    const value = this.popupKind === 'file' ? `\`${item.insert}\`` : item.insert;
    const space = /\s/.test(input.value.charAt(range.end)) ? '' : ' ';
    input.setRangeText(value + space, range.start, range.end, 'end');
    this.hidePopup();
    this.autoResizeInput();
    this.syncPlaceholderAndSuggestion();
    this.syncComposerButtons();
    this.dom.promptInput.focus();
  }

  private updateSlashPopup(fromMenu = false): boolean {
    const val = fromMenu ? '/' : this.dom.promptInput.value;
    if (!val.startsWith('/') || /\s/.test(val)) {
      return false;
    }
    const commands: CommandEntry[] = this.host.getState()?.commands ?? [];
    const lower = val.toLowerCase();
    const filtered = commands.filter(
      (c) =>
        c.name.toLowerCase().startsWith(lower) ||
        c.aliases.some((a) => a.toLowerCase().startsWith(lower))
    );
    if (filtered.length === 0) {
      return false;
    }
    this.popupKind = 'slash';
    this.popupRange = { start: 0, end: fromMenu ? 0 : val.length };
    this.popupCandidates = filtered.map((c) => ({
      label: c.usage,
      description: c.isSkill ? `[skill] ${c.help}` : c.help,
      insert: c.name,
    }));
    // An exact name wins over a longer prefix match, e.g. /mode before /model.
    this.popupIndex = Math.max(0, filtered.findIndex((c) =>
      c.name.toLowerCase() === lower || c.aliases.some((a) => a.toLowerCase() === lower)
    ));
    this.renderPopup();
    return true;
  }

  private updateAtFilePopup(): boolean {
    const cursor = this.dom.promptInput.selectionStart ?? this.dom.promptInput.value.length;
    const before = this.dom.promptInput.value.slice(0, cursor);
    const match = before.match(/(^|\s)@([^\s@]*)$/);
    if (!match) {
      return false;
    }
    const query = match[2] ?? '';
    const start = cursor - query.length - 1;
    this.popupRange = { start, end: cursor };
    this.popupKind = 'file';
    this.lastFileSearchQuery = query;
    this.fileSearchTimer = window.setTimeout(() => {
      this.host.postHost({ type: 'search_files', query });
    }, 80);
    return true;
  }

  private acceptSuggestion(): void {
    if (!this.currentSuggestion || this.isBusy) {
      return;
    }
    this.dom.promptInput.value = this.currentSuggestion;
    this.setSuggestion(null);
    this.autoResizeInput();
    this.syncComposerButtons();
    this.dom.promptInput.focus();
  }

  submitComposer(): void {
    const text = this.dom.promptInput.value.trim();
    const images = this.images.toInputs();
    if (!text && images.length === 0) {
      return;
    }
    // The server only accepts slash commands between turns. Absolute paths are prompts.
    if (this.isBusy && images.length === 0 && /^\/[^/\s]*(?:\s|$)/.test(text)) {
      this.host.appendNotice('info', 'Commands run between turns. Wait for ATC to finish or press Esc to stop it.');
      return;
    }

    // Retain the user's draft and attached images when ATC is not connected yet.
    const connStatus = this.host.getConnectionStatus();
    if (connStatus !== 'ready') {
      if (connStatus === 'stopped') {
        this.host.postHost({ type: 'start_backend' });
      }
      this.host.appendNotice(
        'warn',
        connStatus === 'starting'
          ? 'ATC is still starting — your draft was kept. Send again once connected.'
          : 'ATC is not connected — your draft was kept. Start or restart ATC and send again.'
      );
      return;
    }

    if (text && this.promptHistory[this.promptHistory.length - 1] !== text) {
      this.promptHistory.push(text);
      if (this.promptHistory.length > 100) {
        this.promptHistory.shift();
      }
    }
    this.historyIndex = -1;
    this.historyDraft = '';
    this.hidePopup();
    this.closePlusMenu();
    this.host.setActiveSheet(null);
    this.dom.promptInput.value = '';
    this.images.clear();
    this.autoResizeInput();
    this.setSuggestion(null);
    this.syncComposerButtons();

    const payload = images.length > 0 ? { text, images } : { text };
    if (this.isBusy) {
      this.host.sendAtc({ type: 'steer', ...payload });
    } else {
      this.host.sendAtc({ type: 'prompt', ...payload });
    }
  }

  private wireEvents(): void {
    // Clipboard image paste into composer
    this.dom.promptInput.addEventListener('paste', (e) => {
      const items = e.clipboardData?.items;
      if (!items) {
        return;
      }
      let handled = false;
      for (const item of Array.from(items)) {
        if (item.kind === 'file' && item.type.startsWith('image/')) {
          const file = item.getAsFile();
          if (file) {
            handled = true;
            const ext = (file.type.split('/')[1] || 'png').replace(/[^a-z0-9]/gi, '');
            const label = file.name && file.name !== 'image.png' ? file.name : `clipboard.${ext}`;
            this.images.readBlob(file, label);
          }
        }
      }
      if (handled) {
        e.preventDefault();
      }
    });

    // Drag-and-drop images onto the composer
    this.dom.composerEl.addEventListener('dragover', (e) => {
      const dt = e.dataTransfer;
      if (!dt) {
        return;
      }
      const types = Array.from(dt.types);
      if (types.includes('Files') || types.includes('text/uri-list')) {
        e.preventDefault();
        dt.dropEffect = 'copy';
        this.dom.composerEl.classList.add('is-drag-over');
      }
    });

    this.dom.composerEl.addEventListener('dragleave', (e) => {
      if (!this.dom.composerEl.contains(e.relatedTarget as Node | null)) {
        this.dom.composerEl.classList.remove('is-drag-over');
      }
    });

    this.dom.composerEl.addEventListener('drop', (e) => {
      this.dom.composerEl.classList.remove('is-drag-over');
      const dt = e.dataTransfer;
      if (!dt) {
        return;
      }
      const files = Array.from(dt.files).filter((f) => f.type.startsWith('image/'));
      if (files.length > 0) {
        e.preventDefault();
        for (const file of files) {
          this.images.readBlob(file, file.name || 'dropped-image.png');
        }
        return;
      }
      const uriList = dt.getData('text/uri-list');
      if (uriList) {
        const uris = uriList
          .split(/\r?\n/)
          .map((line) => line.trim())
          .filter((line) => line.length > 0 && !line.startsWith('#'));
        const imageUris = uris.filter((u) => /\.(png|jpe?g|gif|webp|bmp|tiff?)(\?.*)?$/i.test(u));
        if (imageUris.length > 0) {
          e.preventDefault();
          this.host.postHost({ type: 'attach_image_uris', uris: imageUris });
        }
      }
    });

    this.dom.promptInput.addEventListener('click', () => this.hidePopup());
    this.dom.promptInput.addEventListener('input', () => {
      this.historyIndex = -1;
      // Invalidate the previous choices immediately, including during the file search debounce.
      this.hidePopup();
      this.autoResizeInput();
      this.syncPlaceholderAndSuggestion();
      this.syncComposerButtons();

      if (!this.updateSlashPopup()) this.updateAtFilePopup();
    });

    this.dom.promptInput.addEventListener('keydown', (e) => {
      if (isImeComposing(e)) {
        return;
      }

      if (this.popupKind && e.key === 'Escape') {
        e.preventDefault();
        this.hidePopup();
        return;
      }
      if (this.popupKind && ['ArrowLeft', 'ArrowRight', 'Home', 'End'].includes(e.key)) {
        this.hidePopup();
      }
      if (this.popupKind && this.popupCandidates.length > 0) {
        if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
          e.preventDefault();
          const count = this.popupCandidates.length;
          const step = e.key === 'ArrowUp' ? -1 : 1;
          this.selectPopupItem((this.popupIndex + step + count) % count);
          return;
        }
        if (e.key === 'Tab' || (e.key === 'Enter' && !e.shiftKey)) {
          e.preventDefault();
          this.acceptPopupCandidate(this.popupIndex);
          return;
        }
      }

      if (e.key === 'Tab' && e.shiftKey) {
        e.preventDefault();
        this.host.cycleSandboxMode();
        return;
      }

      if (
        (e.key === 'Tab' || e.key === 'ArrowRight') &&
        !this.dom.promptInput.value && this.currentSuggestion && !this.isBusy
      ) {
        e.preventDefault();
        this.acceptSuggestion();
        return;
      }

      // Prompt history navigation (Up on first line, Down on last line)
      if (e.key === 'ArrowUp' && this.promptHistory.length > 0) {
        const cursor = this.dom.promptInput.selectionStart ?? 0;
        const onFirstLine = !this.dom.promptInput.value.slice(0, cursor).includes('\n');
        if (onFirstLine) {
          e.preventDefault();
          if (this.historyIndex === -1) {
            this.historyDraft = this.dom.promptInput.value;
            this.historyIndex = this.promptHistory.length - 1;
          } else if (this.historyIndex > 0) {
            this.historyIndex--;
          }
          this.dom.promptInput.value = this.promptHistory[this.historyIndex] ?? '';
          this.autoResizeInput();
          this.syncPlaceholderAndSuggestion();
          this.syncComposerButtons();
          return;
        }
      }

      if (e.key === 'ArrowDown' && this.historyIndex !== -1) {
        const cursor = this.dom.promptInput.selectionStart ?? this.dom.promptInput.value.length;
        const onLastLine = !this.dom.promptInput.value.slice(cursor).includes('\n');
        if (onLastLine) {
          e.preventDefault();
          if (this.historyIndex < this.promptHistory.length - 1) {
            this.historyIndex++;
            this.dom.promptInput.value = this.promptHistory[this.historyIndex] ?? '';
          } else {
            this.historyIndex = -1;
            this.dom.promptInput.value = this.historyDraft;
          }
          this.autoResizeInput();
          this.syncPlaceholderAndSuggestion();
          this.syncComposerButtons();
          return;
        }
      }

      if (e.key === 'Enter' && !e.shiftKey) {
        e.preventDefault();
        this.submitComposer();
        return;
      }

      if (e.key === 'Escape') {
        if (this.host.getActiveSheet() !== null || this.isPlusMenuOpen) {
          e.preventDefault();
          this.host.setActiveSheet(null);
          this.closePlusMenu();
          return;
        }
        if (this.isBusy) {
          e.preventDefault();
          this.host.sendAtc({ type: 'cancel' });
        }
      }
    });

    this.dom.popupMenu.addEventListener('mousedown', (e) => {
      const target = (e.target as HTMLElement).closest<HTMLElement>('.popup-item');
      if (target && target.dataset.idx !== undefined) {
        e.preventDefault();
        this.acceptPopupCandidate(Number.parseInt(target.dataset.idx, 10));
      }
    });

    this.dom.plusBtn.addEventListener('click', () => this.togglePlusMenu());

    this.dom.plusMenu.addEventListener('click', (e) => {
      const btn = (e.target as HTMLElement).closest<HTMLButtonElement>('[data-plus-action]');
      if (!btn) {
        return;
      }
      const action = btn.dataset.plusAction;
      this.closePlusMenu();
      switch (action) {
        case 'attach_image':
          this.host.postHost({ type: 'pick_images' });
          break;
        case 'attach':
          this.host.postHost({ type: 'attach_active_editor' });
          break;
        case 'files': {
          const val = this.dom.promptInput.value;
          const prefix = val && !/\s$/.test(val) ? `${val} @` : `${val}@`;
          this.replaceInput(prefix);
          this.dom.promptInput.setSelectionRange(prefix.length, prefix.length);
          this.updateAtFilePopup();
          break;
        }
        case 'slash': {
          const val = this.dom.promptInput.value;
          const isSingleSlashToken = /^\/[^\s]*$/.test(val);
          if (val.length === 0) {
            this.replaceInput('/');
            this.updateSlashPopup(false);
          } else if (isSingleSlashToken) {
            this.dom.promptInput.focus();
            this.updateSlashPopup(false);
          } else {
            this.dom.promptInput.focus();
            this.updateSlashPopup(true);
          }
          break;
        }
        case 'expand':
          this.host.toggleExpandedView();
          break;
        case 'cost':
          this.host.setActiveSheet('cost');
          break;
        case 'perms':
          this.host.setActiveSheet('perms');
          break;
        case 'skills':
          this.host.setActiveSheet('skills');
          break;
      }
    });

    this.dom.suggestionTabBtn.addEventListener('click', () => this.acceptSuggestion());
    this.dom.sendBtn.addEventListener('click', () => this.submitComposer());
    this.dom.stopBtn.addEventListener('click', () => this.host.sendAtc({ type: 'cancel' }));
  }
}
