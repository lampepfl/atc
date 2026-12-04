import { escapeHtml, highlightScala } from './highlight';

const WORKSPACE_PATH_RE =
  /^(?:\.\/)?[A-Za-z0-9._-]+(?:\/[A-Za-z0-9._-]+)+\.[A-Za-z0-9_-]+(?::(\d+)(?:-\d+)?)?$|^(?:README|LICENSE|CLAUDE|AGENTS|Makefile|Dockerfile|build\.mill)(?:\.[A-Za-z0-9]+)?(?::(\d+)(?:-\d+)?)?$/;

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

      let html = escapeHtml(part);
      // Links: only allow http:// and https:// URLs.
      html = html.replace(/\[([^\]]+)\]\((https?:\/\/[^\s)]+)\)/g, (_m, label: string, url: string) => {
        return `<a href="${url}" target="_blank" rel="noopener noreferrer">${label}</a>`;
      });
      // Bold (require non-space boundaries)
      html = html.replace(/\*\*(?!\s)([^*\n]+?)(?<!\s)\*\*/g, '<strong>$1</strong>');
      // Strikethrough
      html = html.replace(/~~(?!\s)([^~\n]+?)(?<!\s)~~/g, '<del>$1</del>');
      // Italic (avoid matching shell globs or multiplication like `a * b * c`)
      html = html.replace(/(^|[^*\w])\*(?!\s)([^*\n]+?)(?<!\s)\*(?!\w)/g, '$1<em>$2</em>');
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
  const encoded = encodeURIComponent(code);
  const action = options?.scalaCodeAction ?? 'insert';
  const scalaBtn =
    isScala && action === 'insert'
      ? `<button type="button" class="code-action-btn" data-insert-code="${encoded}" data-tip="Load into composer (/run)" data-tip-sub="Review or edit before running in the Scala REPL">Insert</button>`
      : '';
  return `<div class="code-block">
    <span class="code-lang">${escapeHtml(label)}</span>
    <div class="code-block-actions">
      ${scalaBtn}
      <button type="button" class="code-action-btn" data-copy-code="${encoded}" data-tip="Copy code to clipboard">Copy</button>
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

/** XSS-safe Markdown renderer supporting fenced code, Scala highlighting, tables, lists, blockquotes, and clickable workspace paths. */
export function renderMarkdown(source: string, options?: MarkdownRenderOptions): string {
  const lines = source.replace(/\r\n/g, '\n').split('\n');
  const out: string[] = [];
  let i = 0;

  while (i < lines.length) {
    const line = lines[i]!;

    // Fenced code block (``` or ~~~, including blocks indented inside lists)
    const fenceMatch = line.match(/^(\s*)(`{3,}|~{3,})(.*)$/);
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
    if (/^\s*(?:---+|___+|\*\*\*+)\s*$/.test(line)) {
      out.push('<hr class="md-hr" />');
      i++;
      continue;
    }

    // Heading
    const headingMatch = line.match(/^(#{1,4})\s+(.+)$/);
    if (headingMatch) {
      const level = headingMatch[1]!.length;
      out.push(`<h${level} class="md-h md-h${level}">${formatInline(headingMatch[2]!)}</h${level}>`);
      i++;
      continue;
    }

    // Blockquote
    if (/^\s*>\s?/.test(line)) {
      const quoteLines: string[] = [];
      while (i < lines.length && /^\s*>\s?/.test(lines[i]!)) {
        quoteLines.push(lines[i]!.replace(/^\s*>\s?/, ''));
        i++;
      }
      out.push(`<blockquote class="md-quote">${renderMarkdown(quoteLines.join('\n'), options)}</blockquote>`);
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
    if (/^\s*[-*+]\s+/.test(line)) {
      const items: string[] = [];
      while (i < lines.length && /^\s*[-*+]\s+/.test(lines[i]!)) {
        items.push(`<li>${formatInline(lines[i]!.replace(/^\s*[-*+]\s+/, ''))}</li>`);
        i++;
      }
      out.push(`<ul class="md-list">${items.join('')}</ul>`);
      continue;
    }

    // Ordered list
    if (/^\s*\d+\.\s+/.test(line)) {
      const items: string[] = [];
      while (i < lines.length && /^\s*\d+\.\s+/.test(lines[i]!)) {
        items.push(`<li>${formatInline(lines[i]!.replace(/^\s*\d+\.\s+/, ''))}</li>`);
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
      !/^(\s*(`{3,}|~{3,})|#{1,4}\s|\s*[-*+]\s+|\s*\d+\.\s+|\s*>\s?|\s*(?:---+|\*\*\*+)\s*$)/.test(lines[i]!) &&
      !(lines[i]!.includes('|') && i + 1 < lines.length && isTableSeparator(lines[i + 1]!))
    ) {
      para.push(lines[i]!);
      i++;
    }
    out.push(`<p class="md-p">${formatInline(para.join('\n')).replace(/\n/g, '<br />')}</p>`);
  }

  return out.join('\n');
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
