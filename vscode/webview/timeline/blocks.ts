import { ImageAttachmentInfo, WebviewToHostMessage } from '../../src/protocol';
import { escapeHtml, highlightScala, parseDiffStartLine, renderDiffHtml } from '../highlight';
import { parseMonitorMessage, renderMarkdown } from '../markdown';

export function isSafeImageDataUri(uri: string): boolean {
  return /^data:image\/(png|jpeg|gif|webp|bmp|tiff);base64,[A-Za-z0-9+/=\s]+$/i.test(uri);
}

export function formatTime(date: Date): string {
  return date.toLocaleTimeString([], { hour: 'numeric', minute: '2-digit' });
}

export function formatDiffSummaryHtml(summary: string): string {
  const m = summary.match(/\((\+\d+)\s+(-\d+)\)/);
  if (m && m[1] && m[2]) {
    return `<span class="diff-stat"><span class="diff-stat-add">${escapeHtml(m[1])}</span><span class="diff-stat-del">${escapeHtml(m[2])}</span></span>`;
  }
  return `<span class="diff-stat"><span class="diff-stat-plain">${escapeHtml(summary)}</span></span>`;
}

export function summarizeOutputBlock(title: string, content: string): string {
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

export function hasActiveSelectionInside(container: HTMLElement): boolean {
  const sel = window.getSelection();
  if (!sel || sel.isCollapsed || sel.rangeCount === 0) {
    return false;
  }
  const anchor = sel.anchorNode;
  const focus = sel.focusNode;
  return Boolean((anchor && container.contains(anchor)) || (focus && container.contains(focus)));
}

export function createClassifiedBox(text: string): HTMLSpanElement {
  const box = document.createElement('span');
  box.className = text.includes('\n') ? 'classified-box is-multiline' : 'classified-box';
  box.dataset.tip = 'Classified — hidden from model';
  box.dataset.tipSub = 'This content is classified; only you can see it and the model cannot.';
  box.textContent = text;
  return box;
}

export function createImageStrip(images: ImageAttachmentInfo[], extraClass = ''): HTMLDivElement {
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

export function createImagePlaceholderStrip(labels: string[]): HTMLDivElement {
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

export function createUserMessageEl(
  text: string,
  tag?: 'monitor' | 'steer' | 'skill' | 'run',
  images?: ImageAttachmentInfo[],
  imagePlaceholders?: string[],
  timeStr = formatTime(new Date())
): HTMLDivElement {
  const hasImages = Boolean(images && images.length > 0);
  const hasPlaceholders = Boolean(imagePlaceholders && imagePlaceholders.length > 0);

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
  return wrap;
}

export function createMonitorCardEl(
  raw: string,
  expandedView: boolean,
  timeStr: string,
  copyableText: WeakMap<HTMLElement, string>
): HTMLDivElement {
  const parsed = parseMonitorMessage(raw);
  const card = document.createElement('div');
  card.className = `monitor-card${expandedView ? '' : ' collapsed'}${parsed.isFailure ? ' is-failure' : ''}`;

  const header = document.createElement('button');
  header.type = 'button';
  header.className = 'monitor-card-header';
  header.setAttribute('aria-expanded', String(expandedView));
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
    copyableText.set(copyBtn, parsed.body);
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
  return card;
}

export function createFileDiffItemEl(
  filePath: string,
  summary: string,
  preview: string,
  postHost: (msg: WebviewToHostMessage) => void,
  hasDiff = true
): HTMLDivElement {
  const startLine = hasDiff ? parseDiffStartLine(preview) : undefined;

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
    postHost({ type: 'open_file', path: filePath, line: startLine });
  });

  const right = document.createElement('div');
  right.className = 'file-change-right';
  right.innerHTML = formatDiffSummaryHtml(summary);

  if (hasDiff) {
    const diffBtn = document.createElement('button');
    diffBtn.type = 'button';
    diffBtn.className = 'code-action-btn';
    diffBtn.textContent = 'Diff';
    diffBtn.dataset.tip = 'Open side-by-side Git diff';
    diffBtn.dataset.tipSub = `Compares ${filePath} in VS Code's diff viewer`;
    diffBtn.addEventListener('click', (e) => {
      e.stopPropagation();
      postHost({ type: 'open_diff', path: filePath });
    });
    right.appendChild(diffBtn);
  }
  header.appendChild(linkBtn);
  header.appendChild(right);
  item.appendChild(header);

  if (hasDiff && preview.trim().length > 0) {
    const diffBody = document.createElement('div');
    diffBody.className = 'diff-body';
    diffBody.innerHTML = renderDiffHtml(preview);
    item.appendChild(diffBody);
  }

  return item;
}

export function createOutputBlockEl(
  title: string,
  content: string,
  language: 'text' | 'scala' | 'markdown',
  inRail: boolean
): HTMLDivElement {
  const foldByDefault = title === 'Usage & Context';
  const summary = summarizeOutputBlock(title, content);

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
  return block;
}
