import * as fs from 'node:fs';
import * as path from 'node:path';

/** Strict allowlist of VS Code commands that the webview is permitted to invoke. */
export const ALLOWED_WEBVIEW_COMMANDS: ReadonlySet<string> = new Set([
  'workbench.action.openSettings',
  'atc.openConfig',
  'atc.switchClassifiedModel',
]);

const ALLOWED_CHATGPT_OAUTH_ORIGINS = new Set(['https://auth.openai.com', 'https://chatgpt.com']);

export function isAllowedWebviewCommand(command: unknown): command is string {
  return typeof command === 'string' && ALLOWED_WEBVIEW_COMMANDS.has(command);
}

/** Verify that a ChatGPT OAuth URL uses HTTPS on an expected OpenAI sign-in origin. */
export function isAllowedChatGptLoginUrl(rawUrl: unknown): boolean {
  if (typeof rawUrl !== 'string') {
    return false;
  }
  try {
    const parsed = new URL(rawUrl);
    return (
      parsed.protocol === 'https:' &&
      !parsed.username &&
      !parsed.password &&
      ALLOWED_CHATGPT_OAUTH_ORIGINS.has(parsed.origin)
    );
  } catch {
    return false;
  }
}

/** Resolve symlinks along `targetPath` or its nearest existing ancestor for canonical containment checks. */
export function canonicalizePath(targetPath: string): string {
  const resolved = path.resolve(targetPath);
  const tail: string[] = [];
  let cursor = resolved;
  while (true) {
    try {
      const real = fs.realpathSync(cursor);
      return tail.length === 0 ? real : path.join(real, ...tail.reverse());
    } catch {
      const parent = path.dirname(cursor);
      if (parent === cursor) {
        return resolved;
      }
      tail.push(path.basename(cursor));
      cursor = parent;
    }
  }
}

function isCanonicalWithinRoot(canonCandidate: string, canonRoot: string): boolean {
  const rel = path.relative(canonRoot, canonCandidate);
  return rel === '' || (rel !== '..' && !rel.startsWith(`..${path.sep}`) && !path.isAbsolute(rel));
}

/** True when `candidate` is equal to or strictly inside `root` after canonical path resolution. */
export function isWithinDirectory(candidate: string, root: string): boolean {
  return isCanonicalWithinRoot(canonicalizePath(candidate), canonicalizePath(root));
}

/**
 * True when `targetPath` resolves inside one of `workspaceRoots` or matches a canonical path
 * explicitly approved earlier in the session (such as an external `file_changed` diff).
 */
export function isPathAllowedForOpen(
  targetPath: string,
  workspaceRoots: readonly string[],
  allowedExactCanonicalPaths?: ReadonlySet<string>
): boolean {
  const canonical = canonicalizePath(targetPath);
  if (allowedExactCanonicalPaths?.has(canonical)) {
    return true;
  }
  return workspaceRoots.some((root) => isCanonicalWithinRoot(canonical, canonicalizePath(root)));
}

/** Strip ASCII controls, bidi overrides, and zero-width format characters from native UI strings. */
export function sanitizeUiText(text: string, maxLength = 200): string {
  const cleaned = text
    .replace(/[\u0000-\u001f\u007f-\u009f\u200b-\u200f\u2028-\u202f\u2060-\u206f\ufeff]/g, ' ')
    .replace(/\s+/g, ' ')
    .trim();
  if (cleaned.length <= maxLength) {
    return cleaned;
  }
  return `${cleaned.slice(0, maxLength - 1)}…`;
}

const SENSITIVE_NAME_PATTERNS: readonly RegExp[] = [
  /^\.env(?:\..+)?$/i,
  /^keys\.properties$/i,
  /^chatgpt-auth\.json$/i,
  /\.pem$/i,
  /\.key$/i,
  /\.p12$/i,
  /\.pfx$/i,
  /^id_(?:rsa|dsa|ecdsa|ed25519)$/i,
];

/** Conservative offline fallback when the ATC backend is not running yet to evaluate policy rules. */
export function isLikelySensitiveFile(filePath: string): boolean {
  const normalized = filePath.replace(/\\/g, '/');
  const parts = normalized.split('/').filter(Boolean);
  const base = parts[parts.length - 1] ?? '';
  if (SENSITIVE_NAME_PATTERNS.some((re) => re.test(base))) {
    return true;
  }
  return parts.some((seg) => /^(?:\.atc|\.ssh|\.aws|secrets)$/i.test(seg));
}
