import {
  ClientMessage,
  ImageAttachmentInfo,
  RestoredMessage,
  WebviewToHostMessage,
} from '../src/protocol';
import { mustQueryEl } from './dom';
import { escapeHtml, highlightScala, parseDiffStartLine, renderDiffHtml } from './highlight';
import { parseMonitorMessage, renderMarkdown, splitMarkdownTail } from './markdown';

export function isSafeImageDataUri(uri: string): boolean {
  return /^data:image\/(png|jpeg|gif|webp|bmp|tiff);base64,[A-Za-z0-9+/=\s]+$/i.test(uri);
}

function formatTime(date: Date): string {
  return date.toLocaleTimeString([], { hour: 'numeric', minute: '2-digit' });
}

function formatDiffSummaryHtml(summary: string): string {
  const m = summary.match(/\((\+\d+)\s+(-\d+)\)/);
  if (m && m[1] && m[2]) {
    return `<span class="diff-stat"><span class="diff-stat-add">${escapeHtml(m[1])}</span><span class="diff-stat-del">${escapeHtml(m[2])}</span></span>`;
  }
  return `<span class="diff-stat"><span class="diff-stat-plain">${escapeHtml(summary)}</span></span>`;
}

function summarizeOutputBlock(title: string, content: string): string {
  if (title === 'Usage & Context') {
    const tokMatch = content.match(/Tokens:\s*([^\s(]+)\s+total/i);
    const pctMatch = content.match(/\((\d+%)\)/);
    const parts: string[] = [];
    if (tokMatch?.[1]) {
      parts.push(`${tokMatch[1]} tok`);
    }
    if (pctMatch?.[1]) {
      parts.push(`${pctMatch[1]} ctx`);
    }
    if (parts.length > 0) {
      return parts.join(' · ');
    }
  }
  return (
    content
      .split('\n')
      .map((l) => l.trim())
      .find((l) => l.length > 0)
      ?.slice(0, 56) ?? ''
  );
}

function hasActiveSelectionInside(container: HTMLElement): boolean {
  const sel = window.getSelection();
  if (!sel || sel.isCollapsed || sel.rangeCount === 0) {
    return false;
  }
  const anchor = sel.anchorNode;
  const focus = sel.focusNode;
  return Boolean((anchor && container.contains(anchor)) || (focus && container.contains(focus)));
}

function createClassifiedBox(text: string): HTMLSpanElement {
  const box = document.createElement('span');
  box.className = text.includes('\n') ? 'classified-box is-multiline' : 'classified-box';
  box.dataset.tip = 'Classified — hidden from model';
  box.dataset.tipSub = 'This content is classified; only you can see it and the model cannot.';
  box.textContent = text;
  return box;
}

function createImageStrip(images: ImageAttachmentInfo[], extraClass = ''): HTMLDivElement {
  const strip = document.createElement('div');
  strip.className = extraClass ? `msg-images ${extraClass}` : 'msg-images';
  for (const img of images) {
    const card = document.createElement('div');
    card.className = 'msg-img-card';
    const dims = img.width > 0 && img.height > 0 ? `${img.width}×${img.height}` : img.mediaType;
    card.dataset.tip = img.label || 'Image';
    card.dataset.tipSub = `${img.mediaType} · ${dims}`;
    if (isSafeImageDataUri(img.dataUri)) {
      const el = document.createElement('img');
      el.className = 'msg-img-thumb';
      el.src = img.dataUri;
      el.alt = img.label || 'Attached image';
      card.appendChild(el);
    }
    const cap = document.createElement('div');
    cap.className = 'msg-img-caption';
    cap.textContent = img.label || img.mediaType;
    card.appendChild(cap);
    strip.appendChild(card);
  }
  return strip;
}

function createImagePlaceholderStrip(labels: string[]): HTMLDivElement {
  const strip = document.createElement('div');
  strip.className = 'msg-images';
  for (const label of labels) {
    const card = document.createElement('div');
    card.className = 'msg-img-card';
    const cap = document.createElement('div');
    cap.className = 'msg-img-caption';
    cap.textContent = `[image: ${label}]`;
    card.appendChild(cap);
    strip.appendChild(card);
  }
  return strip;
}

interface ActiveAssistantBlock {
  step: HTMLDivElement;
  container: HTMLDivElement;
  tailEl: HTMLDivElement;
  markdown: string;
  committedOffset: number;
  lastRenderedTail: string;
}

interface ActiveThinkingBlock {
  step: HTMLDivElement;
  dot: HTMLSpanElement;
  label: HTMLSpanElement;
  body: HTMLDivElement;
  pendingChunks: string[];
  startedAt: number;
  timerId: number;
}

type PendingToolChunk =
  | { kind: 'print'; text: string; classified: boolean }
  | { kind: 'cmd'; text: string };

interface ActiveToolStep {
  id: number;
  step: HTMLDivElement;
  dot: HTMLSpanElement;
  metaBadgeEl: HTMLSpanElement;
  timeEl: HTMLSpanElement;
  outRow: HTMLDivElement;
  outBox: HTMLDivElement;
  diffRow: HTMLDivElement;
  diffContainer: HTMLDivElement;
  code: string;
  diffCount: number;
  hasClassified: boolean;
  pendingChunks: PendingToolChunk[];
}

export interface TimelineHost {
  sendAtc(payload: ClientMessage): void;
  postHost(msg: WebviewToHostMessage): void;
  setLiveStatus(text: string): void;
  openPermissions(): void;
  insertCodeIntoComposer(code: string): void;
  expireTurnPrompts(label: string): void;
}

/**
 * Manages conversation timeline rendering, O(N) incremental Markdown streaming, rAF-batched
 * thinking/tool/command output streams, WeakMap-backed raw text storage, and history restoration.
 */
export class TimelineController {
  private activeTurnRail: HTMLDivElement | undefined;
  private activeAssistant: ActiveAssistantBlock | undefined;
  private pendingAssistantRenderTimer: number | undefined;
  private activeThinking: ActiveThinkingBlock | undefined;
  private activeTool: ActiveToolStep | undefined;
  private expandedView = false;

  // Batched animation-frame flushing for live text streams and auto-scrolling.
  private rafId: number | undefined;
  private pendingScroll = false;
  private pendingScrollForce = false;

  // WeakMap storage avoids duplicating large code/output payloads into DOM `data-*` attributes.
  private readonly rawOutputText = new WeakMap<HTMLElement, string>();
  private readonly trailingNlState = new WeakMap<HTMLElement, string>();
  private readonly copyableText = new WeakMap<HTMLElement, string>();

  constructor(
    private readonly timeline: HTMLElement,
    private readonly emptyState: HTMLDivElement,
    private readonly host: TimelineHost
  ) {
    this.wireDelegatedClicks();
  }

  get isExpandedView(): boolean {
    return this.expandedView;
  }

  get hasActiveTool(): boolean {
    return this.activeTool !== undefined;
  }

  get currentTurnRail(): HTMLDivElement | undefined {
    return this.activeTurnRail;
  }

  /** Only a conversation turn replaces the welcome page. Notices and prompts can accompany it. */
  private hideEmptyState(): void {
    this.emptyState.classList.add('hidden');
  }

  isNearBottom(): boolean {
    return this.timeline.scrollHeight - this.timeline.scrollTop - this.timeline.clientHeight < 90;
  }

  scheduleScroll(force = false): void {
    this.pendingScroll = true;
    if (force) {
      this.pendingScrollForce = true;
    }
    this.scheduleFrame();
  }

  scrollToBottomNow(force = false): void {
    if (force || this.isNearBottom()) {
      this.timeline.scrollTop = this.timeline.scrollHeight;
    }
  }

  private scheduleFrame(): void {
    if (this.rafId !== undefined) {
      return;
    }
    this.rafId = window.requestAnimationFrame(() => {
      this.rafId = undefined;
      this.flushLiveOutput();
    });
  }

  /** Synchronously flush all rAF-queued thinking, tool-print, command-output chunks and pending scroll. */
  flushLiveOutput(): void {
    if (this.rafId !== undefined) {
      window.cancelAnimationFrame(this.rafId);
      this.rafId = undefined;
    }

    if (this.activeThinking && this.activeThinking.pendingChunks.length > 0) {
      const joined = this.activeThinking.pendingChunks.join('');
      this.activeThinking.pendingChunks.length = 0;
      this.activeThinking.body.appendChild(document.createTextNode(joined));
    }

    if (this.activeTool && this.activeTool.pendingChunks.length > 0) {
      const tool = this.activeTool;
      const ops = tool.pendingChunks.splice(0);
      this.applyToolChunks(tool, ops);
    }

    if (this.pendingScroll) {
      const force = this.pendingScrollForce;
      this.pendingScroll = false;
      this.pendingScrollForce = false;
      this.scrollToBottomNow(force);
    }
  }

  private applyToolChunks(tool: ActiveToolStep, ops: PendingToolChunk[]): void {
    tool.outRow.classList.remove('hidden');

    let i = 0;
    while (i < ops.length) {
      const op = ops[i]!;
      if (op.kind === 'cmd') {
        const parts: string[] = [op.text];
        i++;
        while (i < ops.length && ops[i]!.kind === 'cmd') {
          parts.push((ops[i] as { kind: 'cmd'; text: string }).text);
          i++;
        }
        let pre = tool.outBox.lastElementChild;
        if (!pre || !pre.classList.contains('tool-cmd-pre')) {
          pre = document.createElement('pre');
          pre.className = 'tool-output tool-cmd-pre';
          tool.outBox.appendChild(pre);
        }
        pre.appendChild(document.createTextNode(parts.join('')));
        continue;
      }

      // `kind === 'print'`
      if (op.classified) {
        tool.hasClassified = true;
      }
      let pre = tool.outBox.lastElementChild as HTMLPreElement | null;
      if (!pre || !pre.classList.contains('tool-live-pre')) {
        pre = document.createElement('pre');
        pre.className = 'tool-output tool-live-pre';
        this.rawOutputText.set(pre, '');
        this.trailingNlState.set(pre, '');
        tool.outBox.appendChild(pre);
      }

      const prevNl = this.trailingNlState.get(pre) ?? '';
      if (prevNl) {
        pre.appendChild(document.createTextNode(prevNl));
        this.trailingNlState.set(pre, '');
      }

      // Coalesce consecutive plain prints into one TextNode append; coalesce consecutive classified prints into one span.
      if (!op.classified) {
        const plainChunks: string[] = [op.text];
        i++;
        while (i < ops.length && ops[i]!.kind === 'print' && !(ops[i] as { kind: 'print'; classified: boolean }).classified) {
          plainChunks.push(ops[i]!.text);
          i++;
        }
        const combined = plainChunks.join('');
        let body = combined;
        let trailingNl = '';
        if (body.endsWith('\r\n')) {
          body = body.slice(0, -2);
          trailingNl = '\n';
        } else if (body.endsWith('\n')) {
          body = body.slice(0, -1);
          trailingNl = '\n';
        }
        if (body.length > 0) {
          pre.appendChild(document.createTextNode(body));
        }
        this.trailingNlState.set(pre, trailingNl);
        this.rawOutputText.set(pre, (this.rawOutputText.get(pre) ?? '') + combined);
      } else {
        const clsChunks: string[] = [op.text];
        i++;
        while (i < ops.length && ops[i]!.kind === 'print' && (ops[i] as { kind: 'print'; classified: boolean }).classified) {
          clsChunks.push(ops[i]!.text);
          i++;
        }
        const combined = clsChunks.join('');
        let body = combined;
        let trailingNl = '';
        if (body.endsWith('\r\n')) {
          body = body.slice(0, -2);
          trailingNl = '\n';
        } else if (body.endsWith('\n')) {
          body = body.slice(0, -1);
          trailingNl = '\n';
        }
        const lastNode = pre.lastChild;
        if (lastNode instanceof HTMLSpanElement && lastNode.classList.contains('classified-box')) {
          const merged = (lastNode.textContent ?? '') + body;
          lastNode.textContent = merged;
          if (merged.includes('\n')) {
            lastNode.classList.add('is-multiline');
          }
        } else {
          pre.appendChild(createClassifiedBox(body));
        }
        this.trailingNlState.set(pre, trailingNl);
        this.rawOutputText.set(pre, (this.rawOutputText.get(pre) ?? '') + combined);
      }
    }
  }

  private ensureTurnRail(): HTMLDivElement {
    if (!this.activeTurnRail) {
      this.hideEmptyState();
      this.activeTurnRail = document.createElement('div');
      this.activeTurnRail.className = 'turn-rail';
      this.timeline.appendChild(this.activeTurnRail);
    }
    return this.activeTurnRail;
  }

  /** Commit completed top-level Markdown blocks as immutable DOM nodes and only re-render the open tail. */
  flushAssistantMarkdown(force = false): void {
    if (this.pendingAssistantRenderTimer !== undefined) {
      window.clearTimeout(this.pendingAssistantRenderTimer);
      this.pendingAssistantRenderTimer = undefined;
    }
    const block = this.activeAssistant;
    if (!block) {
      return;
    }
    if (!force && hasActiveSelectionInside(block.tailEl)) {
      // Preserve the user's active text selection in the streaming tail; retry shortly.
      this.pendingAssistantRenderTimer = window.setTimeout(() => this.flushAssistantMarkdown(false), 180);
      return;
    }

    const remaining = block.markdown.slice(block.committedOffset);
    if (force) {
      if (remaining.length > 0) {
        const html = renderMarkdown(remaining);
        if (html) {
          const tpl = document.createElement('template');
          tpl.innerHTML = html;
          block.container.insertBefore(tpl.content, block.tailEl);
        }
      }
      block.committedOffset = block.markdown.length;
      block.lastRenderedTail = '';
      block.tailEl.remove();
      this.scheduleScroll(false);
      return;
    }

    const { committedBlocks, tailStartOffset, tail } = splitMarkdownTail(remaining);
    if (committedBlocks.length > 0) {
      const tpl = document.createElement('template');
      for (const rawBlock of committedBlocks) {
        const html = renderMarkdown(rawBlock);
        if (html) {
          tpl.innerHTML = html;
          block.container.insertBefore(tpl.content, block.tailEl);
        }
      }
      block.committedOffset += tailStartOffset;
    }

    if (tail !== block.lastRenderedTail) {
      block.tailEl.innerHTML = tail ? renderMarkdown(tail) : '';
      block.lastRenderedTail = tail;
    }
    this.scheduleScroll(false);
  }

  finishAssistantStep(): void {
    this.finishThinking();
    this.flushAssistantMarkdown(true);
    this.activeAssistant = undefined;
  }

  appendUserMessage(
    text: string,
    tag?: 'monitor' | 'steer' | 'skill' | 'run',
    images?: ImageAttachmentInfo[],
    imagePlaceholders?: string[],
    timeStr = formatTime(new Date())
  ): void {
    const hasImages = Boolean(images && images.length > 0);
    const hasPlaceholders = Boolean(imagePlaceholders && imagePlaceholders.length > 0);
    if (!text.trim() && !hasImages && !hasPlaceholders) {
      return;
    }
    this.hideEmptyState();
    this.finishAssistantStep();
    this.activeTurnRail = undefined;

    const wrap = document.createElement('div');
    wrap.className = 'user-turn';

    const meta = document.createElement('div');
    if (tag === 'monitor') {
      meta.className = 'turn-meta-row';
      meta.innerHTML = `<span class="turn-tag is-monitor">Monitor update</span><span>${escapeHtml(timeStr)}</span>`;
    } else if (tag === 'steer') {
      meta.className = 'turn-meta-row';
      meta.innerHTML = `<span class="turn-tag is-steer">Steered</span><span>${escapeHtml(timeStr)}</span>`;
    } else {
      meta.className = 'turn-meta-row is-right';
      meta.textContent = timeStr;
    }
    if (timeStr || tag) wrap.appendChild(meta);

    const box = document.createElement('div');
    box.className = `msg-user-box${tag === 'monitor' ? ' is-monitor' : tag === 'steer' ? ' is-steer' : ''}`;
    if (hasImages && images) {
      box.appendChild(createImageStrip(images));
    } else if (hasPlaceholders && imagePlaceholders) {
      box.appendChild(createImagePlaceholderStrip(imagePlaceholders));
    }
    if (text.trim()) {
      const textEl = document.createElement('div');
      textEl.className = 'msg-user-text';
      textEl.textContent = text;
      box.appendChild(textEl);
    }
    wrap.appendChild(box);

    this.timeline.appendChild(wrap);
    this.scrollToBottomNow(true);
  }

  appendMonitorMessage(raw: string, timeStr = formatTime(new Date())): void {
    if (!raw.trim()) {
      return;
    }
    this.hideEmptyState();
    this.finishAssistantStep();
    this.activeTurnRail = undefined;

    const parsed = parseMonitorMessage(raw);
    const card = document.createElement('div');
    card.className = `monitor-card${this.expandedView ? '' : ' collapsed'}${parsed.isFailure ? ' is-failure' : ''}`;

    const header = document.createElement('button');
    header.type = 'button';
    header.className = 'monitor-card-header';
    header.setAttribute('aria-expanded', String(this.expandedView));
    header.dataset.tip = parsed.monitorName
      ? `Monitor ${parsed.monitorId ?? ''}: ${parsed.monitorName}`.trim()
      : 'Monitor update';
    header.dataset.tipSub = 'Click to expand or fold monitor output';

    const idHtml = parsed.monitorId
      ? `<span class="monitor-id-badge${parsed.isFailure ? ' is-failure' : ''}">${escapeHtml(parsed.monitorId)}</span>`
      : `<span class="monitor-id-badge${parsed.isFailure ? ' is-failure' : ''}">MON</span>`;
    const nameHtml = `<span class="monitor-name">${escapeHtml(parsed.monitorName ?? 'Monitor update')}</span>`;
    const previewHtml = parsed.preview ? `<span class="monitor-preview">${escapeHtml(parsed.preview)}</span>` : '';
    const metaParts: string[] = [];
    if (parsed.lineCount > 1) {
      metaParts.push(`${parsed.lineCount}L`);
    }
    if (timeStr) metaParts.push(timeStr);

    header.innerHTML = `
      <span class="monitor-header-left">
        ${idHtml}
        ${nameHtml}
        ${previewHtml}
      </span>
      <span class="monitor-header-right">
        <span class="monitor-meta">${escapeHtml(metaParts.join(' · '))}</span>
        <span class="monitor-chevron">▾</span>
      </span>
    `;

    header.addEventListener('click', () => {
      const nowCollapsed = card.classList.toggle('collapsed');
      header.setAttribute('aria-expanded', String(!nowCollapsed));
    });

    const bodyWrap = document.createElement('div');
    bodyWrap.className = 'monitor-card-body';

    const bodyBar = document.createElement('div');
    bodyBar.className = 'monitor-body-bar';
    bodyBar.innerHTML = `
      <span class="monitor-untrusted-note">${parsed.isFailure ? 'Monitor error report' : 'Untrusted monitor output'}</span>
      <button type="button" class="code-action-btn" data-copy-code data-tip="Copy monitor message">Copy</button>
    `;
    const copyBtn = bodyBar.querySelector<HTMLButtonElement>('[data-copy-code]');
    if (copyBtn) {
      this.copyableText.set(copyBtn, parsed.body);
    }
    bodyWrap.appendChild(bodyBar);

    const rendered = document.createElement('div');
    rendered.className = 'monitor-rendered msg-assistant';
    rendered.innerHTML = parsed.body
      ? renderMarkdown(parsed.body, { scalaCodeAction: 'none' })
      : '<p class="md-p"><em>(empty monitor message)</em></p>';
    bodyWrap.appendChild(rendered);

    card.appendChild(header);
    card.appendChild(bodyWrap);
    this.timeline.appendChild(card);
    this.scrollToBottomNow(true);
  }

  appendNotice(kind: 'info' | 'success' | 'warn' | 'error', message: string): void {
    const el = document.createElement('div');
    el.className = `notice notice-${kind}`;
    el.textContent = message;
    if (this.activeTurnRail) {
      const step = document.createElement('div');
      step.className = `rail-step notice-step notice-step-${kind}`;
      const dot = document.createElement('span');
      dot.className = 'rail-dot';
      step.appendChild(dot);
      step.appendChild(el);
      this.activeTurnRail.appendChild(step);
    } else {
      this.timeline.appendChild(el);
    }
    this.scheduleScroll(false);
  }

  appendNote(text: string): void {
    if (text === '') {
      if (this.activeAssistant) {
        this.appendAssistantDelta('\n\n');
      }
      return;
    }
    this.host.setLiveStatus(text);
    const noteEl = document.createElement('div');
    noteEl.className = 'msg-note';
    noteEl.textContent = `• ${text}`;
    (this.activeTurnRail ?? this.timeline).appendChild(noteEl);
    this.scheduleScroll(false);
  }

  appendProcessStrip(text: string): void {
    if (this.activeTool) {
      this.appendCommandRunning(text);
      return;
    }
    const strip = document.createElement('div');
    strip.className = 'process-strip';
    strip.textContent = text;
    this.timeline.appendChild(strip);
    this.scheduleScroll(false);
  }

  appendThinkingDelta(delta: string): void {
    if (!this.activeThinking) {
      const rail = this.ensureTurnRail();
      const step = document.createElement('div');
      step.className = `rail-step thinking-step${this.expandedView ? ' is-open' : ''}`;

      const dot = document.createElement('span');
      dot.className = 'rail-dot is-running';

      const toggle = document.createElement('button');
      toggle.type = 'button';
      toggle.className = 'thinking-toggle';
      toggle.innerHTML = '<span class="thinking-label">Thinking…</span><span class="thinking-chevron">›</span>';
      toggle.addEventListener('click', () => {
        step.classList.toggle('is-open');
      });

      const body = document.createElement('div');
      body.className = 'thinking-body';

      step.appendChild(dot);
      step.appendChild(toggle);
      step.appendChild(body);
      rail.appendChild(step);

      const startedAt = Date.now();
      const label = mustQueryEl<HTMLSpanElement>(toggle, '.thinking-label');
      const timerId = window.setInterval(() => {
        const secs = Math.max(1, Math.round((Date.now() - startedAt) / 1000));
        label.textContent = `Thinking… ${secs}s`;
      }, 1000);

      this.activeThinking = { step, dot, label, body, pendingChunks: [], startedAt, timerId };
    }
    this.activeThinking.pendingChunks.push(delta);
    this.scheduleScroll(false);
  }

  finishThinking(): void {
    if (this.activeThinking) {
      this.flushLiveOutput();
      window.clearInterval(this.activeThinking.timerId);
      const secs = Math.max(1, Math.round((Date.now() - this.activeThinking.startedAt) / 1000));
      this.activeThinking.dot.className = 'rail-dot';
      this.activeThinking.label.textContent = `Thought for ${secs}s`;
      this.activeThinking = undefined;
    }
  }

  appendAssistantDelta(text: string, timeStr?: string): void {
    if (!this.activeAssistant) {
      const rail = this.ensureTurnRail();
      const step = document.createElement('div');
      step.className = 'rail-step assistant-step';

      if (timeStr !== '') {
        const head = document.createElement('div');
        head.className = 'assistant-head';
        head.textContent = timeStr ?? formatTime(new Date());
        step.appendChild(head);
      }

      const bodyWrap = document.createElement('div');
      bodyWrap.className = 'assistant-body-wrap';

      const dot = document.createElement('span');
      dot.className = 'rail-dot';
      bodyWrap.appendChild(dot);

      const container = document.createElement('div');
      container.className = 'msg-assistant';
      const tailEl = document.createElement('div');
      tailEl.className = 'md-stream-tail';
      container.appendChild(tailEl);
      bodyWrap.appendChild(container);

      step.appendChild(bodyWrap);
      rail.appendChild(step);
      this.activeAssistant = {
        step,
        container,
        tailEl,
        markdown: '',
        committedOffset: 0,
        lastRenderedTail: '',
      };
    }

    const normalized = text.replace(/\r\n/g, '\n');
    if (this.activeAssistant.markdown.endsWith('\r') && normalized.startsWith('\n')) {
      this.activeAssistant.markdown = this.activeAssistant.markdown.slice(0, -1) + normalized;
    } else {
      this.activeAssistant.markdown += normalized;
    }

    if (this.pendingAssistantRenderTimer === undefined) {
      this.pendingAssistantRenderTimer = window.setTimeout(() => this.flushAssistantMarkdown(false), 60);
    }
  }

  startToolStep(
    id: number,
    title: string,
    code: string,
    texts: Array<{ name: string; chars: number }>
  ): void {
    this.finishAssistantStep();
    this.flushLiveOutput();

    const rail = this.ensureTurnRail();
    const step = document.createElement('div');
    step.className = 'rail-step tool-step';

    const dot = document.createElement('span');
    dot.className = 'rail-dot is-running';
    step.appendChild(dot);

    const firstLine =
      code
        .split('\n')
        .map((l) => l.trim())
        .find((l) => l.length > 0 && !l.startsWith('//')) ?? '';
    const displayKind = title === 'run_scala' || title === '/run' ? 'Run' : title;

    const header = document.createElement('div');
    header.className = 'tool-row-header';
    header.innerHTML = `
      <div class="tool-row-left">
        <span class="tool-kind-name">${escapeHtml(displayKind)}</span>
        <span class="tool-summary-text">${escapeHtml(firstLine.slice(0, 80))}</span>
      </div>
      <div class="tool-row-meta">
        <span class="tool-meta-badge hidden"></span>
        <span class="tool-time">running</span>
        <span class="tool-chevron">▾</span>
      </div>
    `;
    header.addEventListener('click', () => {
      step.classList.toggle('collapsed');
    });
    step.appendChild(header);

    const card = document.createElement('div');
    card.className = 'tool-io-card';

    // Code Row (WeakMap-backed code actions instead of double-encoded HTML attributes)
    const inRow = document.createElement('div');
    inRow.className = 'tool-io-row is-code';
    const textsHtml =
      texts.length > 0
        ? `<div class="tool-texts-pills">${texts
            .map((t) => `<span class="text-pill">texts("${escapeHtml(t.name)}") · ${t.chars}c</span>`)
            .join('')}</div>`
        : '';
    inRow.innerHTML = `
      <div class="tool-io-content">
        <pre class="tool-code">${highlightScala(code)}</pre>
        ${textsHtml}
      </div>
      <div class="tool-hover-actions">
        <button type="button" class="code-action-btn" data-rerun-code
          data-tip="Re-run in ATC Scala REPL"
          data-tip-sub="Evaluates this snippet in the shared sandbox (/run)">Run</button>
        <button type="button" class="code-action-btn" data-copy-code
          data-tip="Copy code to clipboard">Copy</button>
      </div>
    `;
    this.copyableText.set(inRow, code);
    card.appendChild(inRow);

    const outRow = document.createElement('div');
    outRow.className = 'tool-io-row is-out hidden';
    const outBox = document.createElement('div');
    outBox.className = 'tool-io-content tool-out-content';
    const outActions = document.createElement('div');
    outActions.className = 'tool-hover-actions';
    outActions.innerHTML = `<button type="button" class="code-action-btn" data-copy-output
      data-tip="Copy output to clipboard">Copy</button>`;
    outRow.appendChild(outBox);
    outRow.appendChild(outActions);
    card.appendChild(outRow);

    const diffRow = document.createElement('div');
    diffRow.className = 'tool-io-row is-diff hidden';
    const diffContainer = document.createElement('div');
    diffContainer.className = 'tool-io-content';
    diffRow.appendChild(diffContainer);
    card.appendChild(diffRow);

    step.appendChild(card);
    rail.appendChild(step);

    this.activeTool = {
      id,
      step,
      dot,
      metaBadgeEl: mustQueryEl<HTMLSpanElement>(header, '.tool-meta-badge'),
      timeEl: mustQueryEl<HTMLSpanElement>(header, '.tool-time'),
      outRow,
      outBox,
      diffRow,
      diffContainer,
      code,
      diffCount: 0,
      hasClassified: false,
      pendingChunks: [],
    };
    this.scheduleScroll(false);
  }

  appendToolPrint(text: string, classified: boolean): void {
    const tool = this.activeTool;
    if (!tool) {
      if (classified) {
        const pre = document.createElement('pre');
        pre.className = 'tool-output tool-live-pre';
        this.rawOutputText.set(pre, text);
        pre.appendChild(createClassifiedBox(text.replace(/\r?\n$/, '')));
        this.timeline.appendChild(pre);
        this.scheduleScroll(false);
      }
      return;
    }
    tool.pendingChunks.push({ kind: 'print', text, classified });
    this.scheduleScroll(false);
  }

  appendCommandRunning(command: string): void {
    const tool = this.activeTool;
    if (!tool) {
      this.host.setLiveStatus(`running ${command}`);
      return;
    }
    this.flushLiveOutput();
    tool.outRow.classList.remove('hidden');
    const el = document.createElement('div');
    el.className = 'cmd-live';
    el.textContent = `$ ${command}`;
    tool.outBox.appendChild(el);
    this.scheduleScroll(false);
  }

  appendCommandOutput(text: string): void {
    const tool = this.activeTool;
    if (!tool) {
      return;
    }
    tool.pendingChunks.push({ kind: 'cmd', text });
    this.scheduleScroll(false);
  }

  appendFileChange(filePath: string, summary: string, preview: string): void {
    const startLine = parseDiffStartLine(preview);

    const item = document.createElement('div');
    item.className = 'file-diff-item';

    const header = document.createElement('div');
    header.className = 'file-change-header';

    const linkBtn = document.createElement('button');
    linkBtn.type = 'button';
    linkBtn.className = 'file-link-btn';
    linkBtn.textContent = filePath;
    linkBtn.dataset.tip = `Open ${filePath}`;
    linkBtn.dataset.tipSub = startLine ? `Jumps to line ${startLine} in editor` : 'Opens file in editor';
    linkBtn.addEventListener('click', (e) => {
      e.stopPropagation();
      this.host.postHost({ type: 'open_file', path: filePath, line: startLine });
    });

    const right = document.createElement('div');
    right.className = 'file-change-right';
    right.innerHTML = formatDiffSummaryHtml(summary);

    const diffBtn = document.createElement('button');
    diffBtn.type = 'button';
    diffBtn.className = 'code-action-btn';
    diffBtn.textContent = 'Diff';
    diffBtn.dataset.tip = 'Open side-by-side Git diff';
    diffBtn.dataset.tipSub = `Compares ${filePath} in VS Code's diff viewer`;
    diffBtn.addEventListener('click', (e) => {
      e.stopPropagation();
      this.host.postHost({ type: 'open_diff', path: filePath });
    });

    right.appendChild(diffBtn);
    header.appendChild(linkBtn);
    header.appendChild(right);
    item.appendChild(header);

    if (preview.trim().length > 0) {
      const diffBody = document.createElement('div');
      diffBody.className = 'diff-body';
      diffBody.innerHTML = renderDiffHtml(preview);
      item.appendChild(diffBody);
    }

    if (this.activeTool) {
      this.activeTool.diffCount += 1;
      this.activeTool.diffRow.classList.remove('hidden');
      this.activeTool.diffContainer.appendChild(item);
    } else {
      const wrap = document.createElement('div');
      wrap.className = 'tool-io-card is-standalone-diff';
      wrap.appendChild(item);
      this.timeline.appendChild(wrap);
    }
    this.scheduleScroll(false);
  }

  finishToolStep(
    success: boolean,
    millis: number,
    output: string,
    error?: string,
    images?: ImageAttachmentInfo[]
  ): void {
    if (!this.activeTool) {
      return;
    }
    this.flushLiveOutput();
    const t = this.activeTool;
    t.step.classList.add(success ? 'tool-ok' : 'tool-fail');
    t.dot.className = `rail-dot ${success ? 'is-ok' : 'is-fail'}`;
    t.timeEl.textContent = millis > 0 ? `${millis}ms` : '';

    const hasImages = Boolean(images && images.length > 0);
    const badges: string[] = [];
    if (!success) {
      badges.push('error');
      t.metaBadgeEl.classList.add('is-err');
    } else if (t.hasClassified) {
      badges.push('🔒');
      t.metaBadgeEl.classList.add('is-classified');
      t.metaBadgeEl.dataset.tip = 'Contains classified output';
      t.metaBadgeEl.dataset.tipSub = 'Hidden from the model; only visible to you';
    }
    if (hasImages && images) {
      badges.push(`${images.length} image${images.length === 1 ? '' : 's'}`);
    }
    if (t.diffCount > 0) {
      badges.push(`${t.diffCount} file${t.diffCount === 1 ? '' : 's'}`);
    }
    if (badges.length > 0) {
      t.metaBadgeEl.textContent = badges.join(' · ');
      t.metaBadgeEl.classList.remove('hidden');
    }

    const displayText = error && error.trim().length > 0 ? error.trim() : output.trim();
    const livePres = Array.from(t.outBox.querySelectorAll<HTMLElement>('.tool-live-pre'));
    const liveText = livePres.map((el) => this.rawOutputText.get(el) ?? el.textContent ?? '').join('').trim();

    if (displayText.length > 0 && (!success || livePres.length === 0 || displayText !== liveText)) {
      t.outRow.classList.remove('hidden');
      if (!success) {
        t.outRow.classList.add('is-error');
      }
      const resPre = document.createElement('pre');
      resPre.className = `tool-output${success ? '' : ' is-error'}`;
      resPre.textContent = displayText;
      t.outBox.appendChild(resPre);
    }

    if (hasImages && images) {
      t.outRow.classList.remove('hidden');
      t.outBox.appendChild(createImageStrip(images, 'is-tool'));
    }

    // Fold finished executions by default unless expanded view (Ctrl+O) is active, the tool
    // printed classified content, or it inspected images.
    if (!this.expandedView && !t.hasClassified && !hasImages) {
      t.step.classList.add('collapsed');
    }

    this.activeTool = undefined;
    this.scheduleScroll(false);
  }

  finishTurn(outcome: string, label: string, durationSeconds: number): void {
    this.flushLiveOutput();
    this.finishAssistantStep();
    if (this.activeTool) {
      this.activeTool.dot.className = 'rail-dot is-fail';
      this.activeTool.timeEl.textContent = outcome === 'cancelled' ? 'stopped' : '';
      this.activeTool = undefined;
    }
    if (outcome !== 'finished') {
      const note = document.createElement('div');
      note.className = 'turn-outcome-note';
      note.textContent = `${label} · ${durationSeconds.toFixed(1)}s`;
      (this.activeTurnRail ?? this.timeline).appendChild(note);
      this.scheduleScroll(false);
    }
    this.activeTurnRail = undefined;
  }

  appendOutputBlock(title: string, content: string, language: 'text' | 'scala' | 'markdown'): void {
    const foldByDefault = title === 'Usage & Context';
    const summary = summarizeOutputBlock(title, content);

    const host = this.activeTurnRail ?? this.timeline;
    const inRail = host === this.activeTurnRail;

    const block = document.createElement('div');
    block.className = `${inRail ? 'rail-step ' : ''}disclosure-block${foldByDefault ? '' : ' is-open'}`;

    if (inRail) {
      const dot = document.createElement('span');
      dot.className = 'rail-dot';
      block.appendChild(dot);
    }

    const toggle = document.createElement('button');
    toggle.type = 'button';
    toggle.className = 'disclosure-toggle';
    toggle.setAttribute('aria-expanded', String(!foldByDefault));
    toggle.innerHTML = `
      <span class="disclosure-left">
        <span class="disclosure-title">${escapeHtml(title)}</span>
        <span class="disclosure-summary">${escapeHtml(summary)}</span>
      </span>
      <span class="disclosure-chevron">›</span>
    `;
    toggle.addEventListener('click', () => {
      const open = block.classList.toggle('is-open');
      toggle.setAttribute('aria-expanded', String(open));
    });
    block.appendChild(toggle);

    const body = document.createElement('div');
    body.className = 'disclosure-body';
    if (language === 'markdown') {
      const md = document.createElement('div');
      md.className = 'disclosure-body-md msg-assistant';
      md.innerHTML = renderMarkdown(content);
      body.appendChild(md);
    } else if (language === 'scala') {
      const pre = document.createElement('pre');
      pre.className = 'output-card-pre';
      pre.innerHTML = highlightScala(content);
      body.appendChild(pre);
    } else {
      const pre = document.createElement('pre');
      pre.className = 'output-card-pre';
      pre.textContent = content;
      body.appendChild(pre);
    }

    block.appendChild(body);
    host.appendChild(block);
    this.scrollToBottomNow(true);
  }

  mountPromptStepInRail(card: HTMLDivElement): boolean {
    if (!this.activeTurnRail) {
      return false;
    }
    this.finishAssistantStep();
    const kindCls = Array.from(card.classList).find((c) => c.startsWith('kind-')) ?? '';
    const step = document.createElement('div');
    step.className = `rail-step prompt-step is-pending${kindCls ? ` ${kindCls}` : ''}`;

    const dot = document.createElement('span');
    dot.className = 'rail-dot';
    step.appendChild(dot);
    step.appendChild(card);
    this.activeTurnRail.appendChild(step);
    this.scrollToBottomNow(true);
    return true;
  }

  appendCardToTimeline(card: HTMLDivElement): void {
    if (card.classList.contains('kind-startup') && !this.emptyState.classList.contains('hidden')) {
      this.emptyState.insertBefore(card, this.emptyState.querySelector('.quick-prompts'));
      card.scrollIntoView({ block: 'nearest' });
      return;
    }
    this.timeline.appendChild(card);
    this.scrollToBottomNow(true);
  }

  toggleExpandedView(): void {
    this.expandedView = !this.expandedView;
    this.timeline.classList.toggle('expanded-mode', this.expandedView);
    for (const step of Array.from(this.timeline.querySelectorAll<HTMLElement>('.tool-step'))) {
      step.classList.toggle('collapsed', !this.expandedView);
    }
    for (const mon of Array.from(this.timeline.querySelectorAll<HTMLElement>('.monitor-card'))) {
      mon.classList.toggle('collapsed', !this.expandedView);
      mon.querySelector('.monitor-card-header')?.setAttribute('aria-expanded', String(this.expandedView));
    }
    for (const think of Array.from(this.timeline.querySelectorAll<HTMLElement>('.thinking-step'))) {
      think.classList.toggle('is-open', this.expandedView);
    }
  }

  clearTimeline(): void {
    this.flushLiveOutput();
    this.finishAssistantStep();
    this.activeTool = undefined;
    this.activeTurnRail = undefined;
    this.host.expireTurnPrompts('Cleared');
    for (const child of Array.from(this.timeline.children)) {
      if (child !== this.emptyState) {
        child.remove();
      }
    }
    this.emptyState.classList.remove('hidden');
    this.timeline.scrollTop = 0;
  }

  renderRestoredHistory(messages: RestoredMessage[]): void {
    this.clearTimeline();
    if (messages.length === 0) {
      return;
    }
    // Snapshots don't store per-message timestamps. Omit the time and internal continuation prompts.
    const noTime = '';
    let syntheticId = 10000;
    for (const [index, m] of messages.entries()) {
      if (m.role === 'user') {
        const placeholders =
          !m.images?.length && m.imageLabels && m.imageLabels.length > 0
            ? m.imageLabels
            : !m.images?.length && m.imageCount && m.imageCount > 0
              ? Array.from({ length: m.imageCount }, (_, idx) => `attached image ${idx + 1}`)
              : undefined;
        if (m.text || m.images?.length || placeholders?.length) {
          this.appendUserMessage(m.text ?? '', undefined, m.images, placeholders, noTime);
        }
      } else if (m.role === 'monitor' && m.text) {
        this.appendMonitorMessage(m.text, noTime);
      } else if (m.role === 'assistant') {
        // Render assistant prose BEFORE its tool calls to preserve natural chronological order.
        if (m.text && m.text.trim().length > 0) {
          this.appendAssistantDelta(m.text, noTime);
          this.finishAssistantStep();
        }
        if (m.calls && m.calls.length > 0) {
          // IDs may recur on another turn. Only the immediately following batch answers these calls.
          const next = messages[index + 1];
          const results = next?.role === 'tools' ? next.results : undefined;
          const resultsByCallId = new Map(results?.map((r) => [r.callId, r]));
          for (const call of m.calls) {
            const id = syntheticId++;
            this.startToolStep(id, call.name, call.code, call.texts ?? []);
            const res = resultsByCallId.get(call.id);
            this.finishToolStep(!(res?.isError ?? false), 0, res?.output ?? '', res?.isError ? res.output : undefined);
          }
        }
      }
    }
    this.activeTurnRail = undefined;
    this.scrollToBottomNow(true);
  }

  private resolveCodeForAction(btn: HTMLButtonElement): string {
    const direct = this.copyableText.get(btn);
    if (direct !== undefined) {
      return direct;
    }
    const ioRow = btn.closest<HTMLElement>('.tool-io-row');
    if (ioRow) {
      const fromRow = this.copyableText.get(ioRow);
      if (fromRow !== undefined) {
        return fromRow;
      }
      const pre = ioRow.querySelector<HTMLElement>('.tool-code');
      if (pre?.textContent) {
        return pre.textContent;
      }
    }
    const codeBlock = btn.closest<HTMLElement>('.code-block');
    if (codeBlock) {
      const codeEl = codeBlock.querySelector<HTMLElement>('pre code');
      if (codeEl?.textContent !== null && codeEl?.textContent !== undefined) {
        return codeEl.textContent;
      }
    }
    return '';
  }

  private wireDelegatedClicks(): void {
    this.timeline.addEventListener('click', (e) => {
      const target = e.target as HTMLElement;

      const quick = target.closest<HTMLButtonElement>('.quick-card');
      if (quick) {
        if (quick.dataset.action === 'resume-last') {
          this.host.sendAtc({ type: 'resume_session', path: '' });
          return;
        }
        if (quick.dataset.action === 'open-perms') {
          this.host.openPermissions();
          return;
        }
        if (quick.dataset.prompt) {
          this.host.sendAtc({ type: 'prompt', text: quick.dataset.prompt });
          return;
        }
      }

      const copyBtn = target.closest<HTMLButtonElement>('[data-copy-code]');
      if (copyBtn) {
        e.stopPropagation();
        const raw = this.resolveCodeForAction(copyBtn);
        void navigator.clipboard.writeText(raw).then(() => {
          const prev = copyBtn.textContent;
          copyBtn.textContent = 'Copied';
          window.setTimeout(() => {
            copyBtn.textContent = prev;
          }, 1200);
        });
        return;
      }

      const copyOutBtn = target.closest<HTMLButtonElement>('[data-copy-output]');
      if (copyOutBtn) {
        e.stopPropagation();
        const outContent = copyOutBtn.closest('.tool-io-row')?.querySelector('.tool-out-content');
        if (outContent) {
          const chunks: string[] = [];
          for (const child of Array.from(outContent.children)) {
            const el = child as HTMLElement;
            const text = (this.rawOutputText.get(el) ?? el.textContent ?? '').replace(/\r?\n$/, '');
            if (text) {
              chunks.push(text);
            }
          }
          const raw = chunks.join('\n').trimEnd();
          void navigator.clipboard.writeText(raw).then(() => {
            const prev = copyOutBtn.textContent;
            copyOutBtn.textContent = 'Copied';
            window.setTimeout(() => {
              copyOutBtn.textContent = prev;
            }, 1200);
          });
        }
        return;
      }

      const insertBtn = target.closest<HTMLButtonElement>('[data-insert-code]');
      if (insertBtn) {
        e.stopPropagation();
        const code = this.resolveCodeForAction(insertBtn).trim();
        if (code) {
          this.host.insertCodeIntoComposer(code);
        }
        return;
      }

      const rerunBtn = target.closest<HTMLButtonElement>('[data-rerun-code]');
      if (rerunBtn) {
        e.stopPropagation();
        const code = this.resolveCodeForAction(rerunBtn);
        if (code) {
          this.host.sendAtc({ type: 'run_scala', code });
        }
        return;
      }

      const fileLink = target.closest<HTMLElement>('[data-open-file]');
      if (fileLink && fileLink.dataset.openFile) {
        e.stopPropagation();
        const line = fileLink.dataset.line ? Number.parseInt(fileLink.dataset.line, 10) : undefined;
        this.host.postHost({ type: 'open_file', path: fileLink.dataset.openFile, line });
      }
    });
  }
}
