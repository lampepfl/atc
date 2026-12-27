import {
  ClientMessage,
  ImageAttachmentInfo,
  RestoredMessage,
  WebviewToHostMessage,
} from '../src/protocol';
import { mustQueryEl } from './dom';
import { renderMarkdown, splitMarkdownTail } from './markdown';
import {
  createClassifiedBox,
  createFileDiffItemEl,
  createMonitorCardEl,
  createOutputBlockEl,
  createUserMessageEl,
  formatTime,
  hasActiveSelectionInside,
  isSafeImageDataUri,
} from './timeline/blocks';
import {
  ActiveToolStep,
  applyToolChunks,
  createToolStep,
  finishToolStepView,
  ToolTextStores,
} from './timeline/toolStep';

export { isSafeImageDataUri };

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
  private readonly stores: ToolTextStores = {
    rawOutputText: new WeakMap<HTMLElement, string>(),
    trailingNlState: new WeakMap<HTMLElement, string>(),
    copyableText: new WeakMap<HTMLElement, string>(),
  };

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
      applyToolChunks(tool, ops, this.stores);
    }

    if (this.pendingScroll) {
      const force = this.pendingScrollForce;
      this.pendingScroll = false;
      this.pendingScrollForce = false;
      this.scrollToBottomNow(force);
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

    this.timeline.appendChild(createUserMessageEl(text, tag, images, imagePlaceholders, timeStr));
    this.scrollToBottomNow(true);
  }

  appendMonitorMessage(raw: string, timeStr = formatTime(new Date())): void {
    if (!raw.trim()) {
      return;
    }
    this.hideEmptyState();
    this.finishAssistantStep();
    this.activeTurnRail = undefined;

    this.timeline.appendChild(createMonitorCardEl(raw, this.expandedView, timeStr, this.stores.copyableText));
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
      toggle.setAttribute('aria-expanded', String(this.expandedView));
      toggle.innerHTML = '<span class="thinking-label">Thinking…</span><span class="thinking-chevron">›</span>';
      toggle.addEventListener('click', () => {
        const isOpen = step.classList.toggle('is-open');
        toggle.setAttribute('aria-expanded', String(isOpen));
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
    const tool = createToolStep(id, title, code, texts, this.stores.copyableText);
    rail.appendChild(tool.step);
    this.activeTool = tool;
    this.scheduleScroll(false);
  }

  appendToolPrint(text: string, classified: boolean): void {
    const tool = this.activeTool;
    if (!tool) {
      if (classified) {
        const pre = document.createElement('pre');
        pre.className = 'tool-output tool-live-pre';
        this.stores.rawOutputText.set(pre, text);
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

  appendFileChange(filePath: string, summary: string, preview: string, hasDiff = true): void {
    const item = createFileDiffItemEl(filePath, summary, preview, (msg) => this.host.postHost(msg), hasDiff);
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
    finishToolStepView(
      this.activeTool,
      success,
      millis,
      output,
      error,
      images,
      this.expandedView,
      this.stores.rawOutputText
    );
    this.activeTool = undefined;
    this.scheduleScroll(false);
  }

  /** Finalize active streaming timers and running tool state when the backend disconnects. */
  handleDisconnect(label: string): void {
    this.flushLiveOutput();
    this.finishAssistantStep();
    if (this.activeTool) {
      this.activeTool.dot.className = 'rail-dot is-fail';
      this.activeTool.timeEl.textContent = label;
      this.activeTool = undefined;
    }
    this.activeTurnRail = undefined;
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
    const host = this.activeTurnRail ?? this.timeline;
    host.appendChild(createOutputBlockEl(title, content, language, host === this.activeTurnRail));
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
      step.querySelector('.tool-row-header')?.setAttribute('aria-expanded', String(this.expandedView));
    }
    for (const mon of Array.from(this.timeline.querySelectorAll<HTMLElement>('.monitor-card'))) {
      mon.classList.toggle('collapsed', !this.expandedView);
      mon.querySelector('.monitor-card-header')?.setAttribute('aria-expanded', String(this.expandedView));
    }
    for (const think of Array.from(this.timeline.querySelectorAll<HTMLElement>('.thinking-step'))) {
      think.classList.toggle('is-open', this.expandedView);
      think.querySelector('.thinking-toggle')?.setAttribute('aria-expanded', String(this.expandedView));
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
    const direct = this.stores.copyableText.get(btn);
    if (direct !== undefined) {
      return direct;
    }
    const ioRow = btn.closest<HTMLElement>('.tool-io-row');
    if (ioRow) {
      const fromRow = this.stores.copyableText.get(ioRow);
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

      const copyWithFeedback = (btn: HTMLButtonElement, text: string) => {
        void navigator.clipboard
          .writeText(text)
          .then(() => {
            const prev = btn.textContent;
            btn.textContent = 'Copied';
            window.setTimeout(() => {
              btn.textContent = prev;
            }, 1200);
          })
          .catch(() => {});
      };

      const copyBtn = target.closest<HTMLButtonElement>('[data-copy-code]');
      if (copyBtn) {
        e.stopPropagation();
        copyWithFeedback(copyBtn, this.resolveCodeForAction(copyBtn));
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
            const text = (this.stores.rawOutputText.get(el) ?? el.textContent ?? '').replace(/\r?\n$/, '');
            if (text) {
              chunks.push(text);
            }
          }
          copyWithFeedback(copyOutBtn, chunks.join('\n').trimEnd());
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
