import { BlockingPromptEvent, ClientMessage, ConnectionStatus } from '../../src/protocol';
import { isImeComposing } from '../dom';
import { escapeHtml } from '../highlight';

export type PromptOutcome =
  | 'allow'
  | 'allow-session'
  | 'allow-always'
  | 'deny'
  | 'revise'
  | 'caution'
  | 'muted';

export interface OpenPromptEntry {
  kind: 'trust' | 'turn';
  expire: (label: string) => void;
}

export interface PromptCardContext {
  openPromptCards: Map<string, OpenPromptEntry>;
  sendAtc(payload: ClientMessage): void;
  getConnectionStatus(): ConnectionStatus;
  mountPromptCard(card: HTMLDivElement): void;
  finishPromptOverlayCard(card: HTMLDivElement): void;
}

export function parseDetailRow(line: string): { key: string; value: string; isNote: boolean } {
  const match = line.match(/^([^:]+):\s*(.*)$/);
  if (match && match[1]) {
    const key = match[1].trim();
    return { key, value: match[2] ?? '', isNote: key.toLowerCase() === 'note' };
  }
  return { key: '', value: line, isNote: false };
}

interface PromptResult {
  label: string;
  outcome: PromptOutcome;
  icon?: string;
  note?: string;
  noteLabel?: string;
}

/** Each card owns its controls until the first reply or withdrawal. Trust prompts
 * may arrive during setup, before the server emits ready. */
export function createPromptCard(ctx: PromptCardContext, ev: BlockingPromptEvent, title: string, icon?: string) {
  const { id } = ev;
  const trust = ev.type === 'trust_request';
  const startup = ev.type === 'ask_request' && ev.startupRememberLabel;
  const budget = ev.type === 'continue_request';
  const kind = budget ? 'permission' : ev.type.replace('_request', '');
  const card = document.createElement('div');
  card.className = `prompt-card kind-${kind}`;
  const header = document.createElement('div');
  header.className = 'prompt-card-header';
  const text = escapeHtml(title);
  let heading = `<span>${text}</span>`;
  if (ev.type === 'ask_request') {
    heading = `<span class="prompt-card-title"><span class="ask-header-dot" aria-hidden="true">?</span>${text}</span>`;
  } else if (icon) {
    heading =
      `<span class="prompt-card-title"><span class="prompt-card-icon" aria-hidden="true">${escapeHtml(icon)}</span>` +
      `<span class="prompt-card-title-text">${text}</span></span>`;
  }
  header.innerHTML = heading + '<span class="prompt-resolved-badge"></span>';
  card.appendChild(header);
  const body = document.createElement('div');
  body.className = 'prompt-card-body';
  const controls = budget ? body : document.createElement('div');
  if (!budget) {
    controls.className = ev.type === 'ask_request' ? 'ask-controls' : 'prompt-controls';
  }

  function finish(result: PromptResult, expired = false) {
    ctx.openPromptCards.delete(id);
    if (startup) {
      ctx.finishPromptOverlayCard(card);
      card.remove();
      return;
    }
    if (expired) {
      card.classList.add('is-expired');
    }
    controls.remove();
    applyPromptOutcome(card, header, result.label, result.outcome, result.icon);
    if (result.note?.trim()) {
      appendPromptAnswerBox(body, result.noteLabel ?? 'Instructions', result.note);
    }
    ctx.finishPromptOverlayCard(card);
  }

  const entry: OpenPromptEntry = {
    kind: trust ? 'trust' : 'turn',
    expire: (label) => finish({ label, outcome: 'muted', icon: '–' }, true),
  };

  function mount() {
    if (!budget) {
      body.appendChild(controls);
    }
    card.appendChild(body);
    ctx.openPromptCards.set(id, entry);
    ctx.mountPromptCard(card);
  }

  function reply(message: Extract<ClientMessage, { id: string }>, result: PromptResult) {
    if (ctx.openPromptCards.get(id) !== entry || (!trust && ctx.getConnectionStatus() !== 'ready')) {
      return;
    }
    ctx.sendAtc(message);
    finish(result);
  }

  return { card, body, controls, mount, reply };
}

export function actionButton(parent: HTMLElement, label: string, className: string, click: () => void) {
  const button = document.createElement('button');
  button.type = 'button';
  button.className = className;
  button.textContent = label;
  button.addEventListener('click', click);
  parent.appendChild(button);
  return button;
}

function applyPromptOutcome(
  card: HTMLElement,
  header: HTMLElement,
  label: string,
  outcome: PromptOutcome,
  icon?: string
): void {
  card.classList.add('resolved');
  if (outcome !== 'muted') {
    card.classList.add(`outcome-${outcome}`);
  }
  const parentStep = card.parentElement;
  if (parentStep?.classList.contains('prompt-step')) {
    parentStep.classList.remove('is-pending');
    if (outcome !== 'muted') {
      parentStep.classList.add(`outcome-${outcome}`);
    }
  }
  const badge = header.querySelector<HTMLSpanElement>('.prompt-resolved-badge');
  if (badge) {
    badge.textContent = label;
    badge.title = label;
  }
  if (icon !== undefined) {
    const iconEl = header.querySelector<HTMLSpanElement>('.prompt-card-icon');
    if (iconEl) {
      iconEl.textContent = icon;
    }
  }
}

function appendPromptAnswerBox(body: HTMLElement, label: string, text: string): void {
  const answerBox = document.createElement('div');
  answerBox.className = 'ask-answer-box';
  const answerLabel = document.createElement('span');
  answerLabel.className = 'ask-answer-label';
  answerLabel.textContent = label;
  const answerVal = document.createElement('div');
  answerVal.className = 'ask-answer-text';
  answerVal.textContent = text;
  answerBox.appendChild(answerLabel);
  answerBox.appendChild(answerVal);
  body.appendChild(answerBox);
}

/** Shared toggle + inline revision input used by permission and skill approval cards. */
export function createReviseSection(
  toggleLabel: string,
  placeholder: string,
  onSubmit: (text: string) => void
): { linkRow: HTMLDivElement; reviseBox: HTMLDivElement } {
  const linkRow = document.createElement('div');
  linkRow.className = 'action-link-row';

  const reviseBox = document.createElement('div');
  reviseBox.className = 'revise-box hidden';
  const reviseInput = document.createElement('input');
  reviseInput.type = 'text';
  reviseInput.className = 'revise-input';
  reviseInput.placeholder = placeholder;
  const reviseSend = document.createElement('button');
  reviseSend.type = 'button';
  reviseSend.className = 'btn btn-primary btn-sm';
  reviseSend.textContent = 'Send';
  reviseBox.appendChild(reviseInput);
  reviseBox.appendChild(reviseSend);

  const toggle = document.createElement('button');
  toggle.type = 'button';
  toggle.className = 'text-link-btn';
  toggle.setAttribute('aria-expanded', 'false');
  toggle.textContent = toggleLabel;
  toggle.addEventListener('click', () => {
    const nowHidden = reviseBox.classList.toggle('hidden');
    toggle.setAttribute('aria-expanded', String(!nowHidden));
    if (!nowHidden) {
      reviseInput.focus();
    }
  });
  linkRow.appendChild(toggle);

  const submitRevision = () => {
    const txt = reviseInput.value.trim();
    if (txt) {
      onSubmit(txt);
    }
  };
  reviseSend.addEventListener('click', submitRevision);
  reviseInput.addEventListener('keydown', (e) => {
    if (isImeComposing(e)) {
      return;
    }
    if (e.key === 'Enter') {
      e.preventDefault();
      submitRevision();
    }
  });

  return { linkRow, reviseBox };
}

export interface NetworkPrefixSuggestion {
  label: string;
  value: string;
  focusEnd?: boolean;
}

/** Suggest useful URL scope adjustments for a requested host or URL entry. */
export function networkPrefixSuggestions(raw: string): NetworkPrefixSuggestion[] {
  const trimmed = raw.trim();
  if (!trimmed) {
    return [];
  }
  const schemeIdx = trimmed.indexOf('://');
  if (schemeIdx < 0 && !trimmed.includes('/')) {
    if (trimmed.includes('*') || trimmed.includes(':')) {
      return [];
    }
    return [{ label: `https://${trimmed}/…`, value: `https://${trimmed}/`, focusEnd: true }];
  }
  const prefix = schemeIdx >= 0 ? trimmed.slice(0, schemeIdx + 3) : '';
  const rest = schemeIdx >= 0 ? trimmed.slice(schemeIdx + 3) : trimmed;
  const slash = rest.indexOf('/');
  if (slash < 0) {
    return [];
  }
  const authority = rest.slice(0, slash);
  const pathPart = rest.slice(slash + 1).replace(/\/+$/, '');
  const segments = pathPart.split('/').filter((s) => s.length > 0);
  if (segments.length <= 1) {
    return [];
  }
  const out: NetworkPrefixSuggestion[] = [];
  const depths = [2, 1, 0].filter((d) => d < segments.length);
  for (const depth of depths) {
    const value =
      depth === 0 ? `${prefix}${authority}` : `${prefix}${authority}/${segments.slice(0, depth).join('/')}`;
    const label = depth === 0 ? authority : `/${segments.slice(0, depth).join('/')}`;
    out.push({ label, value });
  }
  return out;
}

/** Lightweight client-side syntax check before sending user-edited network patterns (server also validates). */
export function validateNetworkDraft(values: string[]): string | null {
  const cleaned = values.map((v) => v.trim()).filter((v) => v.length > 0);
  if (cleaned.length === 0) {
    return 'Enter at least one host or URL pattern.';
  }
  for (const item of cleaned) {
    if (/\s/.test(item)) {
      return `Whitespace is not allowed: "${item}"`;
    }
    if (item.includes('\\') || item.includes('?') || item.includes('#')) {
      return `Query strings, fragments, and backslashes are not allowed: "${item}"`;
    }
    const schemeIdx = item.indexOf('://');
    if (schemeIdx >= 0) {
      const scheme = item.slice(0, schemeIdx).toLowerCase();
      if (scheme !== 'http' && scheme !== 'https') {
        return `Only http:// and https:// URLs are supported: "${item}"`;
      }
      const after = item.slice(schemeIdx + 3);
      const slash = after.indexOf('/');
      const authority = slash < 0 ? after : after.slice(0, slash);
      if (!authority) {
        return `Missing host in "${item}"`;
      }
      if (authority.includes('@')) {
        return `Credentials ('@') are not allowed: "${item}"`;
      }
      if (slash >= 0) {
        const path = after.slice(slash);
        if (path.includes('//') || path.split('/').some((s) => s === '.' || s === '..')) {
          return `Invalid path segment in "${item}"`;
        }
      }
    } else if (item.includes('@')) {
      return `Credentials ('@') are not allowed: "${item}"`;
    } else if (item.includes('/')) {
      const slash = item.indexOf('/');
      const authority = item.slice(0, slash);
      const path = item.slice(slash);
      if (!authority) {
        return `Missing host before '/' in "${item}"`;
      }
      if (path.includes('//') || path.split('/').some((s) => s === '.' || s === '..')) {
        return `Invalid path segment in "${item}"`;
      }
    }
  }
  return null;
}
