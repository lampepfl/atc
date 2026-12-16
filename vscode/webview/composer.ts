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
import { isImeComposing, WebviewDom } from './dom';
import { escapeHtml } from './highlight';
import { SheetKind } from './sheets';
import { isSafeImageDataUri } from './timeline';

const DEFAULT_PLACEHOLDER = 'Ask ATC… (/ commands, @ files, paste or drop images)';
const BUSY_PLACEHOLDER = 'Steer ATC mid-turn, or Esc to stop…';
const DEFAULT_MAX_PENDING_IMAGES = 10;
const DEFAULT_MAX_IMAGE_BYTES = 25 * 1024 * 1024;
const DEFAULT_MAX_TOTAL_RAW_BYTES = 45 * 1024 * 1024;
const DOWNSCALE_MAX_DIM = 2048;

interface PendingImage {
  id: string;
  mediaType: string;
  data: string;
  dataUri: string;
  label: string;
  rawBytes: number;
}

type PopupKind = 'slash' | 'file' | null;

interface PopupCandidate {
  label: string;
  description: string;
  insert: string;
}

function estimateBase64Bytes(base64: string): number {
  const trimmed = base64.replace(/\s+/g, '');
  const padding = trimmed.endsWith('==') ? 2 : trimmed.endsWith('=') ? 1 : 0;
  return Math.max(0, Math.floor((trimmed.length * 3) / 4) - padding);
}

/** Attempt to downscale an oversized raster image blob via `<canvas>` to fit within byte limits. */
async function tryDownscaleImageBlob(blob: Blob, maxBytes: number): Promise<{ mediaType: string; data: string } | undefined> {
  if (typeof createImageBitmap !== 'function' && typeof Image !== 'function') {
    return undefined;
  }
  const url = URL.createObjectURL(blob);
  try {
    const img = await new Promise<HTMLImageElement>((resolve, reject) => {
      const el = new Image();
      el.onload = () => resolve(el);
      el.onerror = () => reject(new Error('Image decode failed'));
      el.src = url;
    });
    const maxSide = Math.max(img.naturalWidth, img.naturalHeight);
    if (!maxSide) {
      return undefined;
    }
    const scale = Math.min(1, DOWNSCALE_MAX_DIM / maxSide);
    const width = Math.max(1, Math.round(img.naturalWidth * scale));
    const height = Math.max(1, Math.round(img.naturalHeight * scale));
    const canvas = document.createElement('canvas');
    canvas.width = width;
    canvas.height = height;
    const ctx = canvas.getContext('2d');
    if (!ctx) {
      return undefined;
    }
    ctx.drawImage(img, 0, 0, width, height);

    for (const quality of [0.85, 0.7, 0.55]) {
      const dataUrl = canvas.toDataURL('image/jpeg', quality);
      const match = /^data:(image\/jpeg);base64,(.+)$/i.exec(dataUrl);
      if (match && match[1] && match[2] && estimateBase64Bytes(match[2]) <= maxBytes) {
        return { mediaType: match[1], data: match[2] };
      }
    }
    return undefined;
  } catch {
    return undefined;
  } finally {
    URL.revokeObjectURL(url);
  }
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
 * Manages the floating composer input, prompt history, predictions, pending image attachments
 * (with aggregate payload budget and canvas downscaling), `/` and `@` popups, and `+` quick menu.
 */
export class ComposerController {
  private readonly pendingImages: PendingImage[] = [];
  private pendingImageSeq = 0;

  private maxPendingImages = DEFAULT_MAX_PENDING_IMAGES;
  private maxImageBytes = DEFAULT_MAX_IMAGE_BYTES;
  private maxTotalRawBytes = DEFAULT_MAX_TOTAL_RAW_BYTES;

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
  private activeAtTokenRange: { start: number; end: number } | undefined;

  constructor(
    private readonly dom: WebviewDom,
    private readonly host: ComposerHost
  ) {
    this.wireEvents();
    this.syncComposerButtons();
    this.syncPlaceholderAndSuggestion();
  }

  get busy(): boolean {
    return this.isBusy;
  }

  get isPlusMenuOpen(): boolean {
    return !this.dom.plusMenu.classList.contains('hidden');
  }

  setImageLimits(limits?: ImageLimitsInfo): void {
    if (!limits) {
      return;
    }
    if (limits.maxImagesPerMessage > 0) {
      this.maxPendingImages = limits.maxImagesPerMessage;
    }
    if (limits.maxRawBytesPerImage > 0) {
      this.maxImageBytes = limits.maxRawBytesPerImage;
    }
    if (limits.maxTotalRawBytes && limits.maxTotalRawBytes > 0) {
      this.maxTotalRawBytes = limits.maxTotalRawBytes;
    }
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
    speed.textContent = `${tokensPerSecond} T/s`;
    speed.classList.remove('hidden');
    // Expire stalled streams with the backend's two-second sampling window.
    this.streamSpeedTimer = window.setTimeout(() => this.setStreamSpeed(), 2000);
  }

  clearPendingImages(): void {
    if (this.pendingImages.length > 0) {
      this.pendingImages.length = 0;
      this.renderPendingImages();
      this.syncComposerButtons();
    }
  }

  insertText(text: string, submit = false): void {
    this.dom.promptInput.value = this.dom.promptInput.value ? `${this.dom.promptInput.value}\n${text}` : text;
    this.autoResizeInput();
    this.syncPlaceholderAndSuggestion();
    this.syncComposerButtons();
    this.dom.promptInput.focus();
    if (submit) {
      this.submitComposer();
    }
  }

  replaceInput(text: string): void {
    this.dom.promptInput.value = text;
    this.autoResizeInput();
    this.syncPlaceholderAndSuggestion();
    this.syncComposerButtons();
    this.dom.promptInput.focus();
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
    this.activeAtTokenRange = undefined;
    if (this.fileSearchTimer !== undefined) {
      window.clearTimeout(this.fileSearchTimer);
      this.fileSearchTimer = undefined;
    }
    this.dom.popupMenu.classList.add('hidden');
    this.dom.popupMenu.innerHTML = '';
  }

  handleFileMatches(query: string, files: WorkspaceFileMatch[]): void {
    // Discard stale out-of-order responses for superseded `@` queries.
    if (this.popupKind !== 'file' || query !== this.lastFileSearchQuery) {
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
    if (this.pendingImages.length >= this.maxPendingImages) {
      this.host.appendNotice('warn', `At most ${this.maxPendingImages} images may be attached to one message.`);
      return;
    }
    const cleanData = input.data.replace(/^data:[^;]+;base64,/i, '');
    const rawBytes = estimateBase64Bytes(cleanData);
    const label = input.label || `image-${this.pendingImageSeq + 1}.${(input.mediaType || 'image/png').split('/')[1] || 'png'}`;

    if (rawBytes > this.maxImageBytes) {
      this.host.appendNotice(
        'warn',
        `Image "${label}" exceeds the ${Math.round(this.maxImageBytes / (1024 * 1024))} MB limit.`
      );
      return;
    }
    const currentTotal = this.getTotalPendingRawBytes();
    if (currentTotal + rawBytes > this.maxTotalRawBytes) {
      this.host.appendNotice(
        'warn',
        `Could not attach "${label}": total images would exceed the ${Math.round(this.maxTotalRawBytes / (1024 * 1024))} MB payload limit.`
      );
      return;
    }

    const mediaType = input.mediaType || 'image/png';
    const dataUri = `data:${mediaType};base64,${cleanData}`;
    this.pendingImages.push({
      id: `img-${++this.pendingImageSeq}`,
      mediaType,
      data: cleanData,
      dataUri,
      label,
      rawBytes,
    });
    this.renderPendingImages();
    this.syncComposerButtons();
  }

  private getTotalPendingRawBytes(): number {
    let total = 0;
    for (const img of this.pendingImages) {
      total += img.rawBytes;
    }
    return total;
  }

  private autoResizeInput(): void {
    this.dom.promptInput.style.height = 'auto';
    this.dom.promptInput.style.height = `${Math.min(this.dom.promptInput.scrollHeight, 144)}px`;
  }

  private renderPendingImages(): void {
    this.dom.composerImagesEl.innerHTML = '';
    if (this.pendingImages.length === 0) {
      this.dom.composerImagesEl.classList.add('hidden');
      return;
    }
    this.dom.composerImagesEl.classList.remove('hidden');
    for (const img of this.pendingImages) {
      const chip = document.createElement('div');
      chip.className = 'composer-img-chip';
      chip.dataset.tip = img.label || 'Attached image';
      chip.dataset.tipSub = 'Included with your next message';

      const thumb = document.createElement('img');
      thumb.className = 'composer-img-thumb';
      thumb.alt = img.label || 'Attached image';
      if (isSafeImageDataUri(img.dataUri)) {
        thumb.src = img.dataUri;
      }
      chip.appendChild(thumb);

      const name = document.createElement('span');
      name.className = 'composer-img-name';
      name.textContent = img.label || 'image';
      chip.appendChild(name);

      const rm = document.createElement('button');
      rm.type = 'button';
      rm.className = 'composer-img-remove';
      rm.setAttribute('aria-label', `Remove ${img.label || 'image'}`);
      rm.textContent = '×';
      rm.addEventListener('click', () => {
        const idx = this.pendingImages.findIndex((item) => item.id === img.id);
        if (idx >= 0) {
          this.pendingImages.splice(idx, 1);
          this.renderPendingImages();
          this.syncComposerButtons();
        }
      });
      chip.appendChild(rm);
      this.dom.composerImagesEl.appendChild(chip);
    }
  }

  private readImageBlob(blob: Blob, label: string): void {
    const remainingBudget = Math.max(0, this.maxTotalRawBytes - this.getTotalPendingRawBytes());
    const allowedBytes = Math.min(this.maxImageBytes, remainingBudget);

    if (blob.size > allowedBytes) {
      if (allowedBytes <= 0) {
        this.host.appendNotice(
          'warn',
          `Total attached images already reached the ${Math.round(this.maxTotalRawBytes / (1024 * 1024))} MB payload limit.`
        );
        return;
      }
      void tryDownscaleImageBlob(blob, allowedBytes).then((scaled) => {
        if (scaled) {
          this.addPendingImage({ mediaType: scaled.mediaType, data: scaled.data, label });
        } else {
          this.host.appendNotice(
            'warn',
            `Image "${label}" exceeds the ${Math.round(allowedBytes / (1024 * 1024))} MB limit.`
          );
        }
      });
      return;
    }

    const reader = new FileReader();
    reader.onload = () => {
      const result = typeof reader.result === 'string' ? reader.result : '';
      const match = /^data:(image\/[^;]+);base64,(.+)$/i.exec(result);
      const mediaType = match?.[1];
      const data = match?.[2];
      if (!mediaType || !data) {
        this.host.appendNotice('warn', `Unsupported image format for "${label}".`);
        return;
      }
      this.addPendingImage({ mediaType: mediaType.toLowerCase(), data, label });
    };
    reader.readAsDataURL(blob);
  }

  private syncComposerButtons(): void {
    const hasContent = this.dom.promptInput.value.trim().length > 0 || this.pendingImages.length > 0;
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
    const items = [
      { action: 'attach_image', label: 'Attach image…', key: 'Ctrl+V' },
      { action: 'attach', label: 'Attach editor selection / file', key: '@' },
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
            <span class="plus-menu-key">${escapeHtml(item.key)}</span>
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
          `<div class="popup-item${idx === this.popupIndex ? ' active' : ''}" role="option" data-idx="${idx}">
            <span class="popup-item-name">${escapeHtml(item.label)}</span>
            <span class="popup-item-desc">${escapeHtml(item.description)}</span>
          </div>`
      )
      .join('');
    this.dom.popupMenu.classList.remove('hidden');

    const activeEl = this.dom.popupMenu.querySelector('.popup-item.active');
    activeEl?.scrollIntoView({ block: 'nearest' });
  }

  private acceptPopupCandidate(index: number): void {
    const item = this.popupCandidates[index];
    if (!item) {
      return;
    }
    if (this.popupKind === 'slash') {
      this.dom.promptInput.value = `${item.insert} `;
    } else if (this.popupKind === 'file' && this.activeAtTokenRange) {
      const before = this.dom.promptInput.value.slice(0, this.activeAtTokenRange.start);
      const after = this.dom.promptInput.value.slice(this.activeAtTokenRange.end);
      this.dom.promptInput.value = `${before}\`${item.insert}\` ${after}`;
    }
    this.hidePopup();
    this.autoResizeInput();
    this.syncPlaceholderAndSuggestion();
    this.syncComposerButtons();
    this.dom.promptInput.focus();
  }

  private updateSlashPopup(): boolean {
    const val = this.dom.promptInput.value;
    if (!val.startsWith('/') || val.includes('\n') || val.includes(' ')) {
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
    this.popupCandidates = filtered.slice(0, 14).map((c) => ({
      label: c.usage,
      description: c.isSkill ? `[skill] ${c.help}` : c.help,
      insert: c.name,
    }));
    this.popupIndex = 0;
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
    this.activeAtTokenRange = { start, end: cursor };
    this.popupKind = 'file';
    this.lastFileSearchQuery = query;
    if (this.fileSearchTimer !== undefined) {
      window.clearTimeout(this.fileSearchTimer);
    }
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
    const images: ImageAttachmentInput[] = this.pendingImages.map((img) => ({
      mediaType: img.mediaType,
      data: img.data,
      label: img.label,
    }));
    if (!text && images.length === 0) {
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
    this.pendingImages.length = 0;
    this.renderPendingImages();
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
            this.readImageBlob(file, label);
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
          this.readImageBlob(file, file.name || 'dropped-image.png');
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

    this.dom.promptInput.addEventListener('input', () => {
      this.autoResizeInput();
      this.syncPlaceholderAndSuggestion();
      this.syncComposerButtons();

      if (!this.updateSlashPopup() && !this.updateAtFilePopup()) {
        this.hidePopup();
      }
    });

    this.dom.promptInput.addEventListener('keydown', (e) => {
      if (isImeComposing(e)) {
        return;
      }

      if (this.popupKind && this.popupCandidates.length > 0) {
        if (e.key === 'ArrowDown') {
          e.preventDefault();
          this.popupIndex = (this.popupIndex + 1) % this.popupCandidates.length;
          this.renderPopup();
          return;
        }
        if (e.key === 'ArrowUp') {
          e.preventDefault();
          this.popupIndex = (this.popupIndex - 1 + this.popupCandidates.length) % this.popupCandidates.length;
          this.renderPopup();
          return;
        }
        if (e.key === 'Tab' || (e.key === 'Enter' && !e.shiftKey)) {
          e.preventDefault();
          this.acceptPopupCandidate(this.popupIndex);
          return;
        }
        if (e.key === 'Escape') {
          e.preventDefault();
          this.hidePopup();
          return;
        }
      }

      if (e.key === 'Tab' && e.shiftKey) {
        e.preventDefault();
        this.host.cycleSandboxMode();
        return;
      }

      if (e.key === 'Tab' && !this.dom.promptInput.value && this.currentSuggestion && !this.isBusy) {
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
          this.dom.promptInput.value = prefix;
          this.dom.promptInput.focus();
          this.dom.promptInput.setSelectionRange(prefix.length, prefix.length);
          this.autoResizeInput();
          this.syncComposerButtons();
          this.updateAtFilePopup();
          break;
        }
        case 'slash':
          this.dom.promptInput.value = '/';
          this.dom.promptInput.focus();
          this.autoResizeInput();
          this.syncComposerButtons();
          this.updateSlashPopup();
          break;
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
