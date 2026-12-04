/** HTML escaping, Scala 3 syntax highlighting, and diff rendering. */

export function escapeHtml(text: string): string {
  return text
    .replace(/&/g, '&amp;')
    .replace(/</g, '&lt;')
    .replace(/>/g, '&gt;')
    .replace(/"/g, '&quot;')
    .replace(/'/g, '&#39;');
}

const SCALA_CONTROL_KEYWORDS = new Set([
  'case',
  'catch',
  'do',
  'else',
  'finally',
  'for',
  'if',
  'match',
  'return',
  'then',
  'throw',
  'try',
  'while',
  'yield',
]);

const SCALA_DECL_KEYWORDS = new Set([
  'abstract',
  'class',
  'def',
  'end',
  'enum',
  'export',
  'extends',
  'extension',
  'false',
  'final',
  'given',
  'implicit',
  'import',
  'inline',
  'lazy',
  'new',
  'null',
  'object',
  'opaque',
  'open',
  'override',
  'package',
  'private',
  'protected',
  'sealed',
  'super',
  'this',
  'trait',
  'transparent',
  'true',
  'type',
  'update',
  'using',
  'val',
  'var',
  'with',
]);

const ATC_TYPES = new Set([
  'IOCap',
  'FileSystem',
  'FileEntry',
  'Exec',
  'Network',
  'UserIO',
  'Classified',
  'Access',
  'ProcessResult',
  'ExecOptions',
  'Todo',
  'TodoStatus',
  'TaskNotes',
  'Schedule',
  'Monitor',
  'MonitorInfo',
  'Skill',
  'String',
  'Int',
  'Long',
  'Double',
  'Float',
  'Boolean',
  'Byte',
  'Char',
  'Unit',
  'Any',
  'AnyRef',
  'AnyVal',
  'Nothing',
  'Option',
  'Some',
  'None',
  'Either',
  'Left',
  'Right',
  'List',
  'Seq',
  'Vector',
  'Set',
  'Map',
  'Array',
  'Try',
  'Success',
  'Failure',
]);

/** Highlight the body of an interpolated string (`s"..."`, `f"..."`, `raw"..."`), including `$ident` and `${expr}`. */
function highlightInterpolatedContent(content: string, isRaw: boolean): string {
  const out: string[] = [];
  let i = 0;
  const n = content.length;
  let bufStart = 0;

  const flushString = (end: number) => {
    if (end > bufStart) {
      out.push(`<span class="tok-string">${escapeHtml(content.slice(bufStart, end))}</span>`);
    }
  };

  while (i < n) {
    const ch = content[i]!;
    if (!isRaw && ch === '\\' && i + 1 < n) {
      i += 2;
      continue;
    }
    if (ch === '$') {
      if (content[i + 1] === '$') {
        i += 2;
        continue;
      }
      if (content[i + 1] === '{') {
        flushString(i);
        let depth = 1;
        let j = i + 2;
        while (j < n && depth > 0) {
          if (content[j] === '{') {
            depth++;
          } else if (content[j] === '}') {
            depth--;
          } else if (content[j] === '"') {
            j++;
            while (j < n && content[j] !== '"') {
              if (content[j] === '\\' && j + 1 < n) {
                j += 2;
              } else {
                j++;
              }
            }
          }
          j++;
        }
        const exprEnd = depth === 0 ? j - 1 : j;
        const innerExpr = content.slice(i + 2, exprEnd);
        out.push(`<span class="tok-interp">\${</span>${highlightScala(innerExpr)}${depth === 0 ? '<span class="tok-interp">}</span>' : ''}`);
        i = j;
        bufStart = i;
        continue;
      }
      if (/[A-Za-z_]/.test(content[i + 1] ?? '')) {
        flushString(i);
        let j = i + 1;
        while (j < n && /[A-Za-z0-9_]/.test(content[j]!)) {
          j++;
        }
        out.push(`<span class="tok-interp">${escapeHtml(content.slice(i, j))}</span>`);
        i = j;
        bufStart = i;
        continue;
      }
    }
    i++;
  }

  flushString(n);
  return out.join('');
}

/** Single-pass Scala 3 lexer returning HTML-escaped syntax-highlighted markup. */
export function highlightScala(code: string): string {
  const out: string[] = [];
  let i = 0;
  const n = code.length;

  while (i < n) {
    const ch = code[i]!;
    const next = i + 1 < n ? code[i + 1] : '';

    // Line comment
    if (ch === '/' && next === '/') {
      const end = code.indexOf('\n', i);
      const stop = end === -1 ? n : end;
      out.push(`<span class="tok-comment">${escapeHtml(code.slice(i, stop))}</span>`);
      i = stop;
      continue;
    }

    // Nested block comment
    if (ch === '/' && next === '*') {
      let depth = 1;
      let j = i + 2;
      while (j < n && depth > 0) {
        if (code[j] === '/' && code[j + 1] === '*') {
          depth++;
          j += 2;
        } else if (code[j] === '*' && code[j + 1] === '/') {
          depth--;
          j += 2;
        } else {
          j++;
        }
      }
      out.push(`<span class="tok-comment">${escapeHtml(code.slice(i, j))}</span>`);
      i = j;
      continue;
    }

    // String interpolator (`s"..."`, `f"..."`, `raw"..."`, triple-quoted variants)
    if (/[a-zA-Z_]/.test(ch)) {
      let idEnd = i + 1;
      while (idEnd < n && /[A-Za-z0-9_]/.test(code[idEnd]!)) {
        idEnd++;
      }
      const prefix = code.slice(i, idEnd);
      if (code[idEnd] === '"') {
        const isRaw = prefix === 'raw';
        if (code.startsWith('"""', idEnd)) {
          let j = idEnd + 3;
          while (j < n && !code.startsWith('"""', j)) {
            j++;
          }
          const bodyEnd = j;
          let closeQuotes = '';
          if (j < n) {
            let qEnd = j + 3;
            while (qEnd < n && code[qEnd] === '"') {
              qEnd++;
            }
            closeQuotes = code.slice(j, qEnd);
            j = qEnd;
          }
          out.push(
            `<span class="tok-string">${escapeHtml(prefix)}&quot;&quot;&quot;</span>${highlightInterpolatedContent(code.slice(idEnd + 3, bodyEnd), true)}${closeQuotes ? `<span class="tok-string">${escapeHtml(closeQuotes)}</span>` : ''}`
          );
          i = j;
          continue;
        } else {
          let j = idEnd + 1;
          while (j < n && code[j] !== '"' && code[j] !== '\n') {
            if (!isRaw && code[j] === '\\' && j + 1 < n) {
              j += 2;
            } else {
              j++;
            }
          }
          const bodyEnd = j;
          const closed = j < n && code[j] === '"';
          if (closed) {
            j++;
          }
          out.push(
            `<span class="tok-string">${escapeHtml(prefix)}&quot;</span>${highlightInterpolatedContent(code.slice(idEnd + 1, bodyEnd), isRaw)}${closed ? '<span class="tok-string">&quot;</span>' : ''}`
          );
          i = j;
          continue;
        }
      }
    }

    // Triple-quoted string
    if (ch === '"' && code.startsWith('"""', i)) {
      let j = i + 3;
      while (j < n && !code.startsWith('"""', j)) {
        j++;
      }
      if (j < n) {
        j += 3;
        while (j < n && code[j] === '"') {
          j++;
        }
      }
      out.push(`<span class="tok-string">${escapeHtml(code.slice(i, j))}</span>`);
      i = j;
      continue;
    }

    // Double-quoted string
    if (ch === '"') {
      let j = i + 1;
      while (j < n && code[j] !== '"' && code[j] !== '\n') {
        if (code[j] === '\\' && j + 1 < n) {
          j += 2;
        } else {
          j++;
        }
      }
      if (j < n && code[j] === '"') {
        j++;
      }
      out.push(`<span class="tok-string">${escapeHtml(code.slice(i, j))}</span>`);
      i = j;
      continue;
    }

    // Char literal ('a', '\n', '\u0041')
    if (ch === "'" && i + 1 < n) {
      let j = i + 1;
      if (code[j] === '\\' && j + 1 < n) {
        j += 2;
        while (j < n && code[j] !== "'" && code[j] !== '\n' && j - i < 8) {
          j++;
        }
      } else if (code[j] !== '\n') {
        j++;
      }
      if (j < n && code[j] === "'") {
        j++;
        out.push(`<span class="tok-string">${escapeHtml(code.slice(i, j))}</span>`);
        i = j;
        continue;
      }
    }

    // Backticked identifier
    if (ch === '`') {
      let j = i + 1;
      while (j < n && code[j] !== '`' && code[j] !== '\n') {
        j++;
      }
      if (j < n && code[j] === '`') {
        j++;
      }
      out.push(escapeHtml(code.slice(i, j)));
      i = j;
      continue;
    }

    // Annotation
    if (ch === '@' && /[A-Za-z_]/.test(next ?? '')) {
      let j = i + 1;
      while (j < n && /[A-Za-z0-9_]/.test(code[j]!)) {
        j++;
      }
      out.push(`<span class="tok-annot">${escapeHtml(code.slice(i, j))}</span>`);
      i = j;
      continue;
    }

    // Capture-checking sigil (`^`) and `.rd` read-only capability suffix
    if (ch === '^') {
      out.push('<span class="tok-cap">^</span>');
      i++;
      continue;
    }
    if (ch === '.' && code.startsWith('.rd', i) && !/[A-Za-z0-9_]/.test(code[i + 3] ?? '')) {
      out.push('.<span class="tok-cap">rd</span>');
      i += 3;
      continue;
    }

    // Number literal
    if (/[0-9]/.test(ch)) {
      let j = i + 1;
      while (j < n && /[0-9a-fA-FxX._LlDdFf]/.test(code[j]!)) {
        j++;
      }
      out.push(`<span class="tok-num">${escapeHtml(code.slice(i, j))}</span>`);
      i = j;
      continue;
    }

    // Identifier / keyword / type / function call
    if (/[A-Za-z_]/.test(ch)) {
      let j = i + 1;
      while (j < n && /[A-Za-z0-9_]/.test(code[j]!)) {
        j++;
      }
      const word = code.slice(i, j);
      if (SCALA_CONTROL_KEYWORDS.has(word)) {
        out.push(`<span class="tok-ctrl">${escapeHtml(word)}</span>`);
      } else if (SCALA_DECL_KEYWORDS.has(word)) {
        out.push(`<span class="tok-kw">${escapeHtml(word)}</span>`);
      } else if (ATC_TYPES.has(word) || /^[A-Z][A-Za-z0-9_]*$/.test(word)) {
        out.push(`<span class="tok-type">${escapeHtml(word)}</span>`);
      } else {
        // Peek ahead past optional whitespace for `(` or `[` to highlight method/function invocations
        let k = j;
        while (k < n && code[k] === ' ') {
          k++;
        }
        const isCall = code[k] === '(' || code[k] === '[';
        if (isCall) {
          out.push(`<span class="tok-fn">${escapeHtml(word)}</span>`);
        } else {
          out.push(escapeHtml(word));
        }
      }
      i = j;
      continue;
    }

    out.push(escapeHtml(ch));
    i++;
  }

  return out.join('');
}

/** Extract the 1-based line number from an ATC `FileChange.preview` header (`@@ line 42 @@`). */
export function parseDiffStartLine(preview: string): number | undefined {
  const match = preview.match(/@@\s+line\s+(\d+)\s+@@/);
  if (match && match[1]) {
    const n = Number.parseInt(match[1], 10);
    return Number.isFinite(n) && n > 0 ? n : undefined;
  }
  return undefined;
}

/** Render an ATC `FileChange.preview` unified diff snippet as colored HTML lines. */
export function renderDiffHtml(preview: string): string {
  const lines = preview.split('\n');
  return lines
    .map((line) => {
      const escaped = escapeHtml(line);
      if (line.startsWith('@@ ')) {
        return `<div class="diff-line diff-hunk">${escaped}</div>`;
      }
      if (line.startsWith('+ ')) {
        return `<div class="diff-line diff-added">${escaped}</div>`;
      }
      if (line.startsWith('- ')) {
        return `<div class="diff-line diff-removed">${escaped}</div>`;
      }
      return `<div class="diff-line diff-context">${escaped}</div>`;
    })
    .join('');
}
