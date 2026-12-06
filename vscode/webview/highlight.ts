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

function isIdentStart(ch: string | undefined): boolean {
  return ch !== undefined && /[A-Za-z_]/.test(ch);
}

function isIdentPart(ch: string | undefined): boolean {
  return ch !== undefined && /[A-Za-z0-9_]/.test(ch);
}

function isDigit(ch: string | undefined): boolean {
  return ch !== undefined && ch >= '0' && ch <= '9';
}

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
      if (isIdentStart(content[i + 1])) {
        flushString(i);
        let j = i + 1;
        while (j < n && isIdentPart(content[j])) {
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
    if (ch === '@' && isIdentStart(next)) {
      let j = i + 1;
      while (j < n && isIdentPart(code[j])) {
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
    if (ch === '.' && code.startsWith('.rd', i) && !isIdentPart(code[i + 3])) {
      out.push('.<span class="tok-cap">rd</span>');
      i += 3;
      continue;
    }

    // Number literal (hex, binary, decimal, float/exponent) — never consumes `.method` like `1.abs` or `1.flatMap`
    if (isDigit(ch)) {
      let j = i + 1;
      if (ch === '0' && (next === 'x' || next === 'X') && j + 1 < n && /[0-9a-fA-F]/.test(code[j + 1]!)) {
        j += 1;
        while (j < n && /[0-9a-fA-F_]/.test(code[j]!)) {
          j++;
        }
        if (j < n && (code[j] === 'l' || code[j] === 'L') && !isIdentPart(code[j + 1])) {
          j++;
        }
      } else if (ch === '0' && (next === 'b' || next === 'B') && j + 1 < n && /[01]/.test(code[j + 1]!)) {
        j += 1;
        while (j < n && /[01_]/.test(code[j]!)) {
          j++;
        }
        if (j < n && (code[j] === 'l' || code[j] === 'L') && !isIdentPart(code[j + 1])) {
          j++;
        }
      } else {
        while (j < n && (isDigit(code[j]) || code[j] === '_')) {
          j++;
        }
        let isFloat = false;
        if (code[j] === '.' && isDigit(code[j + 1])) {
          isFloat = true;
          j += 2;
          while (j < n && (isDigit(code[j]) || code[j] === '_')) {
            j++;
          }
        }
        if (code[j] === 'e' || code[j] === 'E') {
          let expEnd = j + 1;
          if (code[expEnd] === '+' || code[expEnd] === '-') {
            expEnd++;
          }
          if (isDigit(code[expEnd])) {
            isFloat = true;
            j = expEnd + 1;
            while (j < n && (isDigit(code[j]) || code[j] === '_')) {
              j++;
            }
          }
        }
        const suffix = code[j];
        if (
          suffix !== undefined &&
          !isIdentPart(code[j + 1]) &&
          (isFloat ? /[fFdD]/.test(suffix) : /[lLfFdD]/.test(suffix))
        ) {
          j++;
        }
      }
      out.push(`<span class="tok-num">${escapeHtml(code.slice(i, j))}</span>`);
      i = j;
      continue;
    }

    // Identifier, string interpolator (`s"..."`, `f"..."`, `raw"..."`), keyword, type, or function call — single pass
    if (isIdentStart(ch)) {
      let j = i + 1;
      while (j < n && isIdentPart(code[j])) {
        j++;
      }
      const word = code.slice(i, j);

      // String interpolator immediately followed by `"`
      if (code[j] === '"') {
        const isRaw = word === 'raw';
        if (code.startsWith('"""', j)) {
          let k = j + 3;
          while (k < n && !code.startsWith('"""', k)) {
            k++;
          }
          const bodyEnd = k;
          let closeQuotes = '';
          if (k < n) {
            let qEnd = k + 3;
            while (qEnd < n && code[qEnd] === '"') {
              qEnd++;
            }
            closeQuotes = code.slice(k, qEnd);
            k = qEnd;
          }
          out.push(
            `<span class="tok-string">${escapeHtml(word)}&quot;&quot;&quot;</span>${highlightInterpolatedContent(code.slice(j + 3, bodyEnd), true)}${closeQuotes ? `<span class="tok-string">${escapeHtml(closeQuotes)}</span>` : ''}`
          );
          i = k;
          continue;
        }
        let k = j + 1;
        while (k < n && code[k] !== '"' && code[k] !== '\n') {
          if (!isRaw && code[k] === '\\' && k + 1 < n) {
            k += 2;
          } else {
            k++;
          }
        }
        const bodyEnd = k;
        const closed = k < n && code[k] === '"';
        if (closed) {
          k++;
        }
        out.push(
          `<span class="tok-string">${escapeHtml(word)}&quot;</span>${highlightInterpolatedContent(code.slice(j + 1, bodyEnd), isRaw)}${closed ? '<span class="tok-string">&quot;</span>' : ''}`
        );
        i = k;
        continue;
      }

      if (SCALA_CONTROL_KEYWORDS.has(word)) {
        out.push(`<span class="tok-ctrl">${escapeHtml(word)}</span>`);
      } else if (SCALA_DECL_KEYWORDS.has(word)) {
        out.push(`<span class="tok-kw">${escapeHtml(word)}</span>`);
      } else if (word.charCodeAt(0) >= 65 && word.charCodeAt(0) <= 90) {
        out.push(`<span class="tok-type">${escapeHtml(word)}</span>`);
      } else {
        // Peek ahead past optional spaces for `(` or `[` to highlight method/function invocations
        let k = j;
        while (k < n && code[k] === ' ') {
          k++;
        }
        if (code[k] === '(' || code[k] === '[') {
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
