import { ClientMessage, ConnectionStatus } from '../../src/protocol';
import { isImeComposing } from '../dom';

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

export function applyPromptOutcome(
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

export function appendPromptAnswerBox(body: HTMLElement, label: string, text: string): void {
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
  toggle.textContent = toggleLabel;
  toggle.addEventListener('click', () => {
    reviseBox.classList.toggle('hidden');
    if (!reviseBox.classList.contains('hidden')) {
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
