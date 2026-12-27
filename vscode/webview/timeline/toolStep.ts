import { ImageAttachmentInfo } from '../../src/protocol';
import { mustQueryEl } from '../dom';
import { escapeHtml, highlightScala } from '../highlight';
import { createClassifiedBox, createImageStrip } from './blocks';

export type PendingToolChunk =
  | { kind: 'print'; text: string; classified: boolean }
  | { kind: 'cmd'; text: string };

export interface ActiveToolStep {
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

export interface ToolTextStores {
  rawOutputText: WeakMap<HTMLElement, string>;
  trailingNlState: WeakMap<HTMLElement, string>;
  copyableText: WeakMap<HTMLElement, string>;
}

export function createToolStep(
  id: number,
  title: string,
  code: string,
  texts: Array<{ name: string; chars: number }>,
  copyableText: WeakMap<HTMLElement, string>
): ActiveToolStep {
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
  header.setAttribute('role', 'button');
  header.tabIndex = 0;
  header.setAttribute('aria-expanded', 'true');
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
  const toggleCollapsed = () => {
    const collapsed = step.classList.toggle('collapsed');
    header.setAttribute('aria-expanded', String(!collapsed));
  };
  header.addEventListener('click', toggleCollapsed);
  header.addEventListener('keydown', (e) => {
    if (e.key === 'Enter' || e.key === ' ') {
      e.preventDefault();
      toggleCollapsed();
    }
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
  copyableText.set(inRow, code);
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

  return {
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
}

export function applyToolChunks(tool: ActiveToolStep, ops: PendingToolChunk[], stores: ToolTextStores): void {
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
      stores.rawOutputText.set(pre, '');
      stores.trailingNlState.set(pre, '');
      tool.outBox.appendChild(pre);
    }

    const prevNl = stores.trailingNlState.get(pre) ?? '';
    if (prevNl) {
      pre.appendChild(document.createTextNode(prevNl));
      stores.trailingNlState.set(pre, '');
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
      stores.trailingNlState.set(pre, trailingNl);
      stores.rawOutputText.set(pre, (stores.rawOutputText.get(pre) ?? '') + combined);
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
      stores.trailingNlState.set(pre, trailingNl);
      stores.rawOutputText.set(pre, (stores.rawOutputText.get(pre) ?? '') + combined);
    }
  }
}

export function finishToolStepView(
  t: ActiveToolStep,
  success: boolean,
  millis: number,
  output: string,
  error: string | undefined,
  images: ImageAttachmentInfo[] | undefined,
  expandedView: boolean,
  rawOutputText: WeakMap<HTMLElement, string>
): void {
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
  const liveText = livePres.map((el) => rawOutputText.get(el) ?? el.textContent ?? '').join('').trim();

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
  if (!expandedView && !t.hasClassified && !hasImages) {
    t.step.classList.add('collapsed');
    t.step.querySelector('.tool-row-header')?.setAttribute('aria-expanded', 'false');
  }
}
