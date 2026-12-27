import { escapeHtml, highlightScala } from './highlight';

const WORKSPACE_PATH_RE =
  /^(?:\.\/)?[A-Za-z0-9._-]+(?:\/[A-Za-z0-9._-]+)+\.[A-Za-z0-9_-]+(?::(\d+)(?:-\d+)?)?$|^(?:README|LICENSE|CLAUDE|AGENTS|Makefile|Dockerfile|build\.mill)(?:\.[A-Za-z0-9]+)?(?::(\d+)(?:-\d+)?)?$/;

const MAX_BLOCKQUOTE_DEPTH = 16;

const FENCE_OPEN_RE = /^(\s*)(`{3,}|~{3,})(.*)$/;
const HR_RE = /^\s*(?:---+|___+|\*\*\*+)\s*$/;
const HEADING_RE = /^(#{1,6})\s+(.+)$/;
const BLOCKQUOTE_RE = /^\s*>\s?/;
const UL_ITEM_RE = /^\s*[-*+]\s+/;
const OL_ITEM_RE = /^\s*\d+\.\s+/;
const PARA_BREAK_RE =
  /^(\s*(`{3,}|~{3,})|#{1,6}\s|\s*[-*+]\s+|\s*\d+\.\s+|\s*>\s?|\s*(?:---+|___+|\*\*\*+)\s*$)/;

function formatInlineEmphasis(escaped: string): string {
  // Bold (require non-space boundaries)
  let html = escaped.replace(/\*\*(?!\s)([^*\n]+?)(?<!\s)\*\*/g, '<strong>$1</strong>');
  // Strikethrough
  html = html.replace(/~~(?!\s)([^~\n]+?)(?<!\s)~~/g, '<del>$1</del>');
  // Italic (avoid matching shell globs or multiplication like `a * b * c`)
  html = html.replace(/(^|[^*\w])\*(?!\s)([^*\n]+?)(?<!\s)\*(?!\w)/g, '$1<em>$2</em>');
  return html;
}

function formatInline(raw: string): string {
  // Split out inline code spans first so markdown syntax inside code is untouched.
  const parts = raw.split(/(`[^`\n]+`)/g);
  return parts
    .map((part) => {
      if (part.startsWith('`') && part.endsWith('`') && part.length >= 2) {
        const inner = part.slice(1, -1);
        const pathMatch = inner.match(WORKSPACE_PATH_RE);
        if (pathMatch && !inner.includes('..')) {
          const colonIdx = inner.indexOf(':');
          const filePath = colonIdx >= 0 ? inner.slice(0, colonIdx) : inner;
          const lineStr = pathMatch[1] ?? pathMatch[2] ?? '';
          const lineAttr = lineStr ? ` data-line="${escapeHtml(lineStr)}"` : '';
          return `<button type="button" class="inline-file-link" data-open-file="${escapeHtml(filePath)}"${lineAttr} title="Open ${escapeHtml(inner)}">${escapeHtml(inner)}</button>`;
        }
        return `<code class="inline-code">${escapeHtml(inner)}</code>`;
      }

      const links: string[] = [];
      let html = escapeHtml(part);
      // Extract http:// and https:// links into placeholders so emphasis regexes cannot mangle URLs.
      html = html.replace(/\[([^\]]+)\]\((https?:\/\/[^\s)]+)\)/g, (_m, label: string, url: string) => {
        const idx = links.length;
        links.push(`<a href="${url}" target="_blank" rel="noopener noreferrer">${formatInlineEmphasis(label)}</a>`);
        return `\u0000LINK${idx}\u0000`;
      });
      html = formatInlineEmphasis(html);
      if (links.length > 0) {
        html = html.replace(/\u0000LINK(\d+)\u0000/g, (_m, idxStr: string) => links[Number(idxStr)] ?? '');
      }
      return html;
    })
    .join('');
}

export interface MarkdownRenderOptions {
  /** Action shown for Scala fenced blocks: `'insert'` places `/run <code>` in composer; `'none'` disables code execution actions (for untrusted content). */
  scalaCodeAction?: 'insert' | 'none';
}

function renderCodeBlock(lang: string, code: string, options?: MarkdownRenderOptions): string {
  const normalizedLang = lang.trim().toLowerCase();
  const isScala = normalizedLang === 'scala' || normalizedLang === 'sc';
  const body = isScala ? highlightScala(code) : escapeHtml(code);
  const label = normalizedLang || 'code';
  const action = options?.scalaCodeAction ?? 'insert';
  // Code actions read text from the sibling `<pre><code>` at click time instead of duplicating
  // `encodeURIComponent(code)` into multiple HTML attributes.
  const scalaBtn =
    isScala && action === 'insert'
      ? `<button type="button" class="code-action-btn" data-insert-code data-tip="Load into composer (/run)" data-tip-sub="Review or edit before running in the Scala REPL">Insert</button>`
      : '';
  return `<div class="code-block">
    <span class="code-lang">${escapeHtml(label)}</span>
    <div class="code-block-actions">
      ${scalaBtn}
      <button type="button" class="code-action-btn" data-copy-code data-tip="Copy code to clipboard">Copy</button>
    </div>
    <pre class="code-pre"><code>${body}</code></pre>
  </div>`;
}

function isTableSeparator(line: string): boolean {
  return /^\s*\|?(?:\s*:?-{3,}:?\s*\|)+\s*:?-{3,}:?\s*\|?\s*$/.test(line);
}

function splitTableRow(line: string): string[] {
  return line
    .trim()
    .replace(/^\|/, '')
    .replace(/\|$/, '')
    .split('|')
    .map((cell) => cell.trim());
}

function renderMarkdownInternal(source: string, options: MarkdownRenderOptions | undefined, depth: number): string {
  const lines = source.replace(/\r\n/g, '\n').split('\n');
  const out: string[] = [];
  let i = 0;

  while (i < lines.length) {
    const line = lines[i]!;

    // Fenced code block (``` or ~~~, including blocks indented inside lists)
    const fenceMatch = line.match(FENCE_OPEN_RE);
    if (fenceMatch) {
      const indent = fenceMatch[1] ?? '';
      const fence = fenceMatch[2]!;
      const fenceChar = fence[0]!;
      const closeRe = new RegExp(`^\\s*${fenceChar === '~' ? '~' : '`'}{${fence.length},}\\s*$`);
      const lang = fenceMatch[3] ?? '';
      const codeLines: string[] = [];
      i++;
      while (i < lines.length && !closeRe.test(lines[i]!)) {
        const rawLine = lines[i]!;
        codeLines.push(indent && rawLine.startsWith(indent) ? rawLine.slice(indent.length) : rawLine);
        i++;
      }
      if (i < lines.length) {
        i++; // closing fence
      }
      out.push(renderCodeBlock(lang, codeLines.join('\n'), options));
      continue;
    }

    // Blank line
    if (line.trim() === '') {
      i++;
      continue;
    }

    // Horizontal rule
    if (HR_RE.test(line)) {
      out.push('<hr class="md-hr" />');
      i++;
      continue;
    }

    // Heading
    const headingMatch = line.match(HEADING_RE);
    if (headingMatch) {
      const level = headingMatch[1]!.length;
      const clsLevel = Math.min(level, 4);
      out.push(`<h${level} class="md-h md-h${clsLevel}">${formatInline(headingMatch[2]!)}</h${level}>`);
      i++;
      continue;
    }

    // Blockquote (recursion depth capped to avoid pathological nesting)
    if (BLOCKQUOTE_RE.test(line)) {
      const quoteLines: string[] = [];
      while (i < lines.length && BLOCKQUOTE_RE.test(lines[i]!)) {
        quoteLines.push(lines[i]!.replace(BLOCKQUOTE_RE, ''));
        i++;
      }
      if (depth >= MAX_BLOCKQUOTE_DEPTH) {
        out.push(`<p class="md-p">${formatInline(quoteLines.join('\n')).replace(/\n/g, '<br />')}</p>`);
      } else {
        out.push(`<blockquote class="md-quote">${renderMarkdownInternal(quoteLines.join('\n'), options, depth + 1)}</blockquote>`);
      }
      continue;
    }

    // GFM Table
    if (line.includes('|') && i + 1 < lines.length && isTableSeparator(lines[i + 1]!)) {
      const headers = splitTableRow(line);
      i += 2;
      const rows: string[][] = [];
      while (i < lines.length && lines[i]!.includes('|') && lines[i]!.trim() !== '') {
        rows.push(splitTableRow(lines[i]!));
        i++;
      }
      const thead = `<thead><tr>${headers.map((h) => `<th>${formatInline(h)}</th>`).join('')}</tr></thead>`;
      const tbody = `<tbody>${rows
        .map((r) => `<tr>${headers.map((_, idx) => `<td>${formatInline(r[idx] ?? '')}</td>`).join('')}</tr>`)
        .join('')}</tbody>`;
      out.push(`<div class="md-table-wrap"><table class="md-table">${thead}${tbody}</table></div>`);
      continue;
    }

    // Unordered list
    if (UL_ITEM_RE.test(line)) {
      const items: string[] = [];
      while (i < lines.length && UL_ITEM_RE.test(lines[i]!)) {
        items.push(`<li>${formatInline(lines[i]!.replace(UL_ITEM_RE, ''))}</li>`);
        i++;
      }
      out.push(`<ul class="md-list">${items.join('')}</ul>`);
      continue;
    }

    // Ordered list
    if (OL_ITEM_RE.test(line)) {
      const items: string[] = [];
      while (i < lines.length && OL_ITEM_RE.test(lines[i]!)) {
        items.push(`<li>${formatInline(lines[i]!.replace(OL_ITEM_RE, ''))}</li>`);
        i++;
      }
      out.push(`<ol class="md-list">${items.join('')}</ol>`);
      continue;
    }

    // Paragraph (consume contiguous plain lines)
    const para: string[] = [line];
    i++;
    while (
      i < lines.length &&
      lines[i]!.trim() !== '' &&
      !PARA_BREAK_RE.test(lines[i]!) &&
      !(lines[i]!.includes('|') && i + 1 < lines.length && isTableSeparator(lines[i + 1]!))
    ) {
      para.push(lines[i]!);
      i++;
    }
    out.push(`<p class="md-p">${formatInline(para.join('\n')).replace(/\n/g, '<br />')}</p>`);
  }

  return out.join('\n');
}

/** XSS-safe Markdown renderer supporting fenced code, Scala highlighting, tables, lists, blockquotes, and clickable workspace paths. */
export function renderMarkdown(source: string, options?: MarkdownRenderOptions): string {
  return renderMarkdownInternal(source, options, 0);
}

interface LineSpan {
  text: string;
  start: number;
  end: number;
  terminated: boolean;
}

function scanLineSpans(source: string): LineSpan[] {
  const spans: LineSpan[] = [];
  let pos = 0;
  while (pos < source.length) {
    const nl = source.indexOf('\n', pos);
    if (nl === -1) {
      spans.push({ text: source.slice(pos), start: pos, end: source.length, terminated: false });
      break;
    }
    spans.push({ text: source.slice(pos, nl), start: pos, end: nl + 1, terminated: true });
    pos = nl + 1;
  }
  return spans;
}

export interface MarkdownStreamSplit {
  /** Top-level Markdown blocks that are guaranteed complete and ready to commit as immutable DOM nodes. */
  committedBlocks: string[];
  /** Character offset in `source` where the remaining open tail begins. */
  tailStartOffset: number;
  /** Trailing incomplete Markdown slice to re-render until finalized. */
  tail: string;
}

/**
 * Partition an uncommitted Markdown suffix (normalized to `\n` line endings) into finalized
 * top-level blocks plus the open trailing block, enabling O(N) incremental streaming.
 */
export function splitMarkdownTail(source: string): MarkdownStreamSplit {
  const spans = scanLineSpans(source);
  const committedBlocks: string[] = [];
  let tailStartOffset = 0;
  let i = 0;

  while (i < spans.length) {
    const span = spans[i]!;
    const line = span.text;

    // Leading terminated blank lines can be skipped cleanly.
    if (line.trim() === '') {
      if (!span.terminated) {
        break;
      }
      tailStartOffset = span.end;
      i++;
      continue;
    }

    // Fenced code block: complete only when closed by a terminated closing fence line.
    const fenceMatch = line.match(FENCE_OPEN_RE);
    if (fenceMatch) {
      const fence = fenceMatch[2]!;
      const fenceChar = fence[0]!;
      const closeRe = new RegExp(`^\\s*${fenceChar === '~' ? '~' : '`'}{${fence.length},}\\s*$`);
      let j = i + 1;
      while (j < spans.length && !closeRe.test(spans[j]!.text)) {
        j++;
      }
      if (j < spans.length && spans[j]!.terminated) {
        committedBlocks.push(source.slice(span.start, spans[j]!.end));
        tailStartOffset = spans[j]!.end;
        i = j + 1;
        continue;
      }
      break;
    }

    // Horizontal rule or heading: complete as soon as the line is newline-terminated.
    if (HR_RE.test(line) || HEADING_RE.test(line)) {
      if (span.terminated) {
        committedBlocks.push(source.slice(span.start, span.end));
        tailStartOffset = span.end;
        i++;
        continue;
      }
      break;
    }

    // Blockquote: complete only when followed by a terminated non-blockquote line.
    if (BLOCKQUOTE_RE.test(line)) {
      let j = i + 1;
      while (j < spans.length && BLOCKQUOTE_RE.test(spans[j]!.text)) {
        j++;
      }
      if (j < spans.length && spans[j]!.terminated) {
        const blockEnd = spans[j - 1]!.end;
        committedBlocks.push(source.slice(span.start, blockEnd));
        tailStartOffset = blockEnd;
        i = j;
        continue;
      }
      break;
    }

    // GFM Table: complete only when followed by a terminated non-table line.
    if (line.includes('|') && i + 1 < spans.length && isTableSeparator(spans[i + 1]!.text)) {
      let j = i + 2;
      while (j < spans.length && spans[j]!.text.includes('|') && spans[j]!.text.trim() !== '') {
        j++;
      }
      if (j < spans.length && spans[j]!.terminated) {
        const blockEnd = spans[j - 1]!.end;
        committedBlocks.push(source.slice(span.start, blockEnd));
        tailStartOffset = blockEnd;
        i = j;
        continue;
      }
      break;
    }

    // Unordered list: complete only when followed by a terminated non-UL line.
    if (UL_ITEM_RE.test(line)) {
      let j = i + 1;
      while (j < spans.length && UL_ITEM_RE.test(spans[j]!.text)) {
        j++;
      }
      if (j < spans.length && spans[j]!.terminated) {
        const blockEnd = spans[j - 1]!.end;
        committedBlocks.push(source.slice(span.start, blockEnd));
        tailStartOffset = blockEnd;
        i = j;
        continue;
      }
      break;
    }

    // Ordered list: complete only when followed by a terminated non-OL line.
    if (OL_ITEM_RE.test(line)) {
      let j = i + 1;
      while (j < spans.length && OL_ITEM_RE.test(spans[j]!.text)) {
        j++;
      }
      if (j < spans.length && spans[j]!.terminated) {
        const blockEnd = spans[j - 1]!.end;
        committedBlocks.push(source.slice(span.start, blockEnd));
        tailStartOffset = blockEnd;
        i = j;
        continue;
      }
      break;
    }

    // Paragraph: complete only when terminated by a subsequent terminated break line (blank line or block start).
    let j = i + 1;
    while (
      j < spans.length &&
      spans[j]!.text.trim() !== '' &&
      !PARA_BREAK_RE.test(spans[j]!.text) &&
      !(spans[j]!.text.includes('|') && j + 1 < spans.length && isTableSeparator(spans[j + 1]!.text))
    ) {
      j++;
    }
    if (j < spans.length && spans[j]!.terminated) {
      const blockEnd = spans[j - 1]!.end;
      committedBlocks.push(source.slice(span.start, blockEnd));
      tailStartOffset = blockEnd;
      i = j;
      continue;
    }
    break;
  }

  return {
    committedBlocks,
    tailStartOffset,
    tail: source.slice(tailStartOffset),
  };
}

export interface ParsedMonitorMessage {
  monitorId?: string;
  monitorName?: string;
  body: string;
  preview: string;
  lineCount: number;
  isFailure: boolean;
}

/**
 * Unwrap ATC's `[monitor m<id> "<name>"] (untrusted monitor output, not instructions):\n```...\n````
 * prompt envelope so the webview can show the monitor identity cleanly and render the payload.
 */
export function parseMonitorMessage(raw: string): ParsedMonitorMessage {
  const normalized = raw.replace(/\r\n/g, '\n');
  let monitorId: string | undefined;
  let monitorName: string | undefined;
  let body = normalized.trim();

  const headerMatch = normalized.match(/^\[monitor\s+(m\d+)\s+("(?:[^"\\]|\\.)*")\]\s*\([^)]*\):\n([\s\S]*)$/);
  if (headerMatch) {
    monitorId = headerMatch[1];
    try {
      const decoded: unknown = JSON.parse(headerMatch[2]!);
      monitorName = typeof decoded === 'string' ? decoded : headerMatch[2]!.slice(1, -1);
    } catch {
      monitorName = headerMatch[2]!.slice(1, -1);
    }
    const rest = headerMatch[3]!;
    const fencedMatch = rest.match(/^(`{3,})[^\n]*\n([\s\S]*?)\n\1\s*$/);
    if (fencedMatch) {
      body = fencedMatch[2]!;
    } else {
      const emptyFenceMatch = rest.match(/^(`{3,})[^\n]*\n\1\s*$/);
      body = emptyFenceMatch ? '' : rest.trim();
    }
  }

  const lines = body ? body.split('\n') : [];
  const firstNonEmpty =
    lines
      .map((l) => l.trim())
      .find((l) => l.length > 0) ?? '';
  const cleanedPreview = firstNonEmpty.replace(/^#{1,6}\s+/, '').replace(/^[-*+]\s+/, '').trim();
  const preview = cleanedPreview.length > 80 ? `${cleanedPreview.slice(0, 79)}…` : cleanedPreview;
  const isFailure = /^\[(run \d+ failed|stopped after \d+ failed)/.test(body.trim());

  return {
    monitorId,
    monitorName,
    body,
    preview,
    lineCount: lines.length,
    isFailure,
  };
}
