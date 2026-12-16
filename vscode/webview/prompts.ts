import {
  AskRequestEvent,
  ClientMessage,
  ConnectionStatus,
  ContinueRequestEvent,
  PermissionRequestEvent,
  SkillRequestEvent,
  TrustRequestEvent,
} from '../src/protocol';
import { isImeComposing, mustQueryEl } from './dom';
import { escapeHtml } from './highlight';

type PromptOutcome =
  | 'allow'
  | 'allow-session'
  | 'allow-always'
  | 'deny'
  | 'revise'
  | 'caution'
  | 'muted';

interface OpenPromptEntry {
  kind: 'trust' | 'turn';
  expire: (label: string) => void;
}

export interface PromptCardsHost {
  sendAtc(payload: ClientMessage): void;
  getConnectionStatus(): ConnectionStatus;
  isOnboardingVisible(): boolean;
  mountInRailOrTimeline(card: HTMLDivElement): void;
}

function parseDetailRow(line: string): { key: string; value: string; isNote: boolean } {
  const match = line.match(/^([^:]+):\s*(.*)$/);
  if (match && match[1]) {
    const key = match[1].trim();
    return { key, value: match[2] ?? '', isNote: key.toLowerCase() === 'note' };
  }
  return { key: '', value: line, isNote: false };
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

/** Manages interactive blocking prompt cards (permission, memory, askUser, skill, continue, project trust). */
export class PromptCardsController {
  private readonly openPromptCards = new Map<string, OpenPromptEntry>();

  constructor(
    private readonly promptOverlay: HTMLDivElement,
    private readonly host: PromptCardsHost
  ) {}

  private syncPromptOverlayVisibility(): void {
    this.promptOverlay.classList.toggle('hidden', this.promptOverlay.childElementCount === 0);
  }

  private mountPromptCard(card: HTMLDivElement): void {
    if (this.host.isOnboardingVisible()) {
      this.promptOverlay.appendChild(card);
      this.syncPromptOverlayVisibility();
      this.promptOverlay.scrollTop = this.promptOverlay.scrollHeight;
    } else {
      this.host.mountInRailOrTimeline(card);
    }
  }

  private finishPromptOverlayCard(card: HTMLDivElement): void {
    if (card.parentElement === this.promptOverlay) {
      card.remove();
      this.syncPromptOverlayVisibility();
    }
  }

  expirePromptCard(id: string, label: string): void {
    const entry = this.openPromptCards.get(id);
    if (entry) {
      this.openPromptCards.delete(id);
      entry.expire(label);
    }
  }

  expireAllOpenPrompts(label: string, includeTrust: boolean): void {
    for (const [id, entry] of Array.from(this.openPromptCards.entries())) {
      if (includeTrust || entry.kind !== 'trust') {
        this.openPromptCards.delete(id);
        entry.expire(label);
      }
    }
  }

  renderPermissionCard(ev: PermissionRequestEvent): void {
    if (this.openPromptCards.has(ev.id)) {
      return;
    }
    const card = document.createElement('div');
    card.className = `prompt-card kind-permission${ev.kind === 'memory' ? ' is-memory-perm' : ''}`;

    const iconChar = ev.kind === 'memory' ? '◈' : '⚠';
    const header = document.createElement('div');
    header.className = 'prompt-card-header';
    header.innerHTML =
      `<span class="prompt-card-title"><span class="prompt-card-icon" aria-hidden="true">${iconChar}</span>` +
      `<span class="prompt-card-title-text">${escapeHtml(ev.title)}</span></span>` +
      '<span class="prompt-resolved-badge"></span>';
    card.appendChild(header);

    const body = document.createElement('div');
    body.className = 'prompt-card-body';

    const detailLines = [...ev.details];
    if (detailLines.length === 0 && ev.memory) {
      detailLines.push(`Namespace: ${ev.memory.namespace}`);
      detailLines.push(`Requested: ${ev.memory.access}`);
      if (ev.memory.current) {
        detailLines.push(`Current: ${ev.memory.current}`);
      }
      if (ev.memory.alsoChanges && ev.memory.alsoChanges.length > 0) {
        detailLines.push(`Note: Also affects ${ev.memory.alsoChanges.join(', ')}`);
      }
    }

    const kvList = document.createElement('div');
    kvList.className = 'prompt-kv-list';
    for (const line of detailLines) {
      const parsed = parseDetailRow(line);
      const row = document.createElement('div');
      row.className = `prompt-kv-row${parsed.isNote ? ' is-note' : ''}`;
      row.innerHTML = `<span class="prompt-kv-key">${escapeHtml(parsed.key)}</span><span class="prompt-kv-val">${escapeHtml(parsed.value)}</span>`;
      kvList.appendChild(row);
    }
    body.appendChild(kvList);

    const controls = document.createElement('div');
    controls.className = 'prompt-controls';

    const primaryRow = document.createElement('div');
    primaryRow.className = 'action-grid';

    const secondaryRow = document.createElement('div');
    secondaryRow.className = ev.saveTarget ? 'action-grid' : 'action-grid single-col';

    const linkRow = document.createElement('div');
    linkRow.className = 'action-link-row';

    const reviseBox = document.createElement('div');
    reviseBox.className = 'revise-box hidden';
    const reviseInput = document.createElement('input');
    reviseInput.type = 'text';
    reviseInput.className = 'revise-input';
    reviseInput.placeholder = 'Tell ATC what to change instead…';
    const reviseSend = document.createElement('button');
    reviseSend.type = 'button';
    reviseSend.className = 'btn btn-primary btn-sm';
    reviseSend.textContent = 'Send';
    reviseBox.appendChild(reviseInput);
    reviseBox.appendChild(reviseSend);

    let settled = false;
    const finalizeCard = (
      label: string,
      outcome: PromptOutcome,
      icon: string,
      noteText?: string,
      expired = false
    ) => {
      if (settled) {
        return;
      }
      settled = true;
      this.openPromptCards.delete(ev.id);
      if (expired) {
        card.classList.add('is-expired');
      }
      controls.remove();
      applyPromptOutcome(card, header, label, outcome, icon);
      if (noteText && noteText.trim().length > 0) {
        appendPromptAnswerBox(body, 'Instructions', noteText);
      }
      this.finishPromptOverlayCard(card);
    };

    const resolve = (
      decision: 'allow_once' | 'allow_session' | 'allow_always' | 'deny' | 'revise',
      label: string,
      outcome: PromptOutcome,
      icon: string,
      instructions?: string
    ) => {
      if (settled || this.host.getConnectionStatus() !== 'ready') {
        return;
      }
      this.host.sendAtc({ type: 'permission_response', id: ev.id, decision, instructions });
      finalizeCard(label, outcome, icon, instructions);
    };

    this.openPromptCards.set(ev.id, {
      kind: 'turn',
      expire: (label) => finalizeCard(label, 'muted', '–', undefined, true),
    });

    const makeBtn = (
      parent: HTMLElement,
      label: string,
      cls: string,
      onClick: () => void,
      tip?: string,
      tipSub?: string
    ) => {
      const b = document.createElement('button');
      b.type = 'button';
      b.className = `btn btn-sm ${cls}`;
      b.textContent = label;
      if (tip) {
        b.dataset.tip = tip;
      }
      if (tipSub) {
        b.dataset.tipSub = tipSub;
      }
      b.addEventListener('click', onClick);
      parent.appendChild(b);
    };

    makeBtn(
      primaryRow,
      'Allow Once',
      'btn-primary',
      () => resolve('allow_once', 'Allowed once', 'allow', '✓'),
      'Allow only inside this request block',
      'Capability expires as soon as the block finishes'
    );
    makeBtn(
      primaryRow,
      'Deny',
      'btn-danger',
      () => resolve('deny', 'Denied', 'deny', '✕'),
      'Deny this permission request',
      'Blocks the operation and reports the refusal to ATC'
    );
    makeBtn(
      secondaryRow,
      'Allow Session',
      'btn-secondary',
      () => resolve('allow_session', 'Allowed for session', 'allow-session', '✓'),
      'Allow until session ends',
      'Can be revoked anytime from the grants chip or /perms revoke'
    );
    if (ev.saveTarget) {
      makeBtn(
        secondaryRow,
        'Always Allow',
        'btn-secondary',
        () => resolve('allow_always', `Saved to ${ev.saveTarget}`, 'allow-always', '★'),
        `Persist grant in ${ev.saveTarget}`,
        'Applies to this session and future sessions in this project'
      );
    }

    const reviseToggle = document.createElement('button');
    reviseToggle.type = 'button';
    reviseToggle.className = 'text-link-btn';
    reviseToggle.textContent = 'Tell ATC what to change instead…';
    reviseToggle.addEventListener('click', () => {
      reviseBox.classList.toggle('hidden');
      if (!reviseBox.classList.contains('hidden')) {
        reviseInput.focus();
      }
    });
    linkRow.appendChild(reviseToggle);

    const submitRevision = () => {
      const txt = reviseInput.value.trim();
      if (!txt) {
        return;
      }
      resolve('revise', 'Revised', 'revise', '↺', txt);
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

    controls.appendChild(primaryRow);
    controls.appendChild(secondaryRow);
    controls.appendChild(linkRow);
    controls.appendChild(reviseBox);
    body.appendChild(controls);
    card.appendChild(body);
    this.mountPromptCard(card);
  }

  renderAskCard(ev: AskRequestEvent): void {
    if (this.openPromptCards.has(ev.id)) {
      return;
    }
    const card = document.createElement('div');
    card.className = 'prompt-card kind-ask';

    const header = document.createElement('div');
    header.className = 'prompt-card-header';
    const headerTitle = ev.startupRememberLabel ? 'Startup' : ev.multiple ? 'Question · Select one or more' : 'Question';
    header.innerHTML =
      `<span class="prompt-card-title"><span class="ask-header-dot" aria-hidden="true">?</span>${headerTitle}</span>` +
      '<span class="prompt-resolved-badge"></span>';
    card.appendChild(header);

    const body = document.createElement('div');
    body.className = 'prompt-card-body';

    const questionEl = document.createElement('div');
    questionEl.className = 'ask-question';
    questionEl.textContent = ev.question;
    body.appendChild(questionEl);

    const controls = document.createElement('div');
    controls.className = 'ask-controls';
    body.appendChild(controls);
    card.appendChild(body);
    let remember: HTMLInputElement | undefined;

    const selected = new Set<string>();
    let settled = false;
    const finalizeCard = (statusBadge: string, outcome: PromptOutcome, answerText?: string, expired = false) => {
      if (settled) {
        return;
      }
      settled = true;
      this.openPromptCards.delete(ev.id);
      if (remember) {
        this.finishPromptOverlayCard(card);
        card.remove();
        return;
      }
      if (expired) {
        card.classList.add('is-expired');
      }
      controls.remove();
      applyPromptOutcome(card, header, statusBadge, outcome);
      if (answerText && answerText.trim().length > 0) {
        appendPromptAnswerBox(body, 'Answer', answerText);
      }
      this.finishPromptOverlayCard(card);
    };

    const resolve = (answer: string | null) => {
      if (settled || this.host.getConnectionStatus() !== 'ready') {
        return;
      }
      this.host.sendAtc({ type: 'ask_response', id: ev.id, answer, remember: remember?.checked });
      if (answer !== null) {
        finalizeCard('Answered', 'revise', answer);
      } else {
        finalizeCard('Skipped', 'muted');
      }
    };

    this.openPromptCards.set(ev.id, {
      kind: 'turn',
      expire: (label) => finalizeCard(label, 'muted', undefined, true),
    });

    const submitBtn = document.createElement('button');
    submitBtn.type = 'button';
    submitBtn.className = 'btn btn-primary btn-sm ask-send-btn';
    submitBtn.textContent = 'Send';

    const syncSubmitLabel = () => {
      if (ev.multiple && selected.size > 0) {
        submitBtn.textContent = `Send (${selected.size})`;
      } else {
        submitBtn.textContent = 'Send';
      }
    };

    if (ev.options.length > 0) {
      const optsWrap = document.createElement('div');
      optsWrap.className = 'ask-options';
      for (const opt of ev.options) {
        const btn = document.createElement('button');
        btn.type = 'button';
        btn.className = 'ask-option-btn';
        btn.innerHTML =
          `<span class="ask-option-label">${escapeHtml(opt)}</span>` +
          `<span class="ask-option-indicator">${ev.multiple ? '○' : '→'}</span>`;
        btn.addEventListener('click', () => {
          if (!ev.multiple) {
            resolve(opt);
          } else {
            const check = mustQueryEl<HTMLSpanElement>(btn, '.ask-option-indicator');
            if (selected.has(opt)) {
              selected.delete(opt);
              btn.classList.remove('selected');
              check.textContent = '○';
            } else {
              selected.add(opt);
              btn.classList.add('selected');
              check.textContent = '✓';
            }
            syncSubmitLabel();
          }
        });
        optsWrap.appendChild(btn);
      }
      controls.appendChild(optsWrap);
    }

    if (ev.startupRememberLabel) {
      card.classList.add('kind-startup');
      remember = document.createElement('input');
      remember.type = 'checkbox';
      const label = document.createElement('label');
      label.className = 'ask-remember';
      label.append(remember, ev.startupRememberLabel);
      controls.appendChild(label);
      this.mountPromptCard(card);
      return;
    }

    const customRow = document.createElement('div');
    customRow.className = 'ask-custom-row';
    const input = document.createElement('textarea');
    input.rows = 1;
    input.className = 'ask-text-input';
    input.placeholder = ev.options.length > 0 ? 'Or write a custom answer…' : 'Type your answer…';

    const autoResizeAskInput = () => {
      input.style.height = 'auto';
      input.style.height = `${Math.min(input.scrollHeight, 120)}px`;
    };
    input.addEventListener('input', autoResizeAskInput);

    const doSubmit = () => {
      const typed = input.value.trim();
      if (ev.multiple && selected.size > 0) {
        const all = typed ? [...selected, typed] : [...selected];
        resolve(all.join(', '));
      } else if (typed) {
        resolve(typed);
      } else if (selected.size > 0) {
        resolve([...selected].join(', '));
      }
    };
    submitBtn.addEventListener('click', doSubmit);
    input.addEventListener('keydown', (e) => {
      if (isImeComposing(e)) {
        return;
      }
      if (e.key === 'Enter' && !e.shiftKey) {
        e.preventDefault();
        doSubmit();
      }
    });

    customRow.appendChild(input);
    customRow.appendChild(submitBtn);
    controls.appendChild(customRow);

    const skipRow = document.createElement('div');
    skipRow.className = 'action-link-row';
    const skipBtn = document.createElement('button');
    skipBtn.type = 'button';
    skipBtn.className = 'text-link-btn';
    skipBtn.textContent = 'Skip question';
    skipBtn.addEventListener('click', () => resolve(null));
    skipRow.appendChild(skipBtn);
    controls.appendChild(skipRow);

    this.mountPromptCard(card);
    if (ev.options.length === 0) {
      input.focus();
    }
  }

  renderSkillCard(ev: SkillRequestEvent): void {
    if (this.openPromptCards.has(ev.id)) {
      return;
    }
    const card = document.createElement('div');
    card.className = 'prompt-card kind-skill';

    const verb = ev.isUpdate ? 'Update' : 'Create';
    const header = document.createElement('div');
    header.className = 'prompt-card-header';
    header.innerHTML = `<span>${verb} Skill /${escapeHtml(ev.name)}</span><span class="prompt-resolved-badge"></span>`;
    card.appendChild(header);

    const body = document.createElement('div');
    body.className = 'prompt-card-body';

    const invocationText = ev.disableModelInvocation
      ? `Manual /${ev.name} only (disabled from model catalog)`
      : `Manual /${ev.name} & model catalog`;
    const meta = document.createElement('div');
    meta.className = 'prompt-meta';
    meta.textContent = ev.reason ? `${ev.displayDir} · ${ev.reason}` : ev.displayDir;
    body.appendChild(meta);

    const invRow = document.createElement('div');
    invRow.className = 'skill-meta-row';
    invRow.innerHTML = `<span class="prompt-kv-key">invocation</span><span class="prompt-kv-val">${escapeHtml(invocationText)}</span>`;
    body.appendChild(invRow);

    if (ev.notes.length > 0) {
      const ul = document.createElement('ul');
      ul.className = 'prompt-notes';
      ul.innerHTML = ev.notes.map((n) => `<li>${escapeHtml(n)}</li>`).join('');
      body.appendChild(ul);
    }

    for (const file of ev.files) {
      if (file.action === 'unchanged') {
        continue;
      }
      const fWrap = document.createElement('div');
      fWrap.className = 'file-diff-item';
      const fHead = document.createElement('div');
      fHead.className = 'file-change-header';
      const actionBadge = `<span class="skill-action-tag is-${escapeHtml(file.action)}">${escapeHtml(file.action)}</span>`;
      const expandBtnHtml =
        file.lines.length > 40
          ? `<button type="button" class="code-action-btn" data-toggle-skill-diff>Full height (${file.lines.length}L)</button>`
          : '';
      fHead.innerHTML = `<span class="skill-file-head-left">${actionBadge}<span class="skill-file-path">${escapeHtml(file.relativePath)}</span></span><span class="skill-file-head-right">${expandBtnHtml}<span class="diff-stat"><span class="diff-stat-add">+${file.addedLines}</span><span class="diff-stat-del">-${file.removedLines}</span></span></span>`;
      fWrap.appendChild(fHead);

      const diffBody = document.createElement('div');
      diffBody.className = 'diff-body is-skill-diff';
      diffBody.innerHTML = file.lines
        .map((l) => {
          const prefix = l.kind === 'added' ? '+ ' : l.kind === 'removed' ? '- ' : l.kind === 'context' ? '  ' : '';
          return `<div class="diff-line diff-${l.kind}">${escapeHtml(prefix + l.text)}</div>`;
        })
        .join('');
      const toggleBtn = fHead.querySelector<HTMLButtonElement>('[data-toggle-skill-diff]');
      if (toggleBtn) {
        toggleBtn.addEventListener('click', () => {
          const expanded = diffBody.classList.toggle('is-expanded');
          toggleBtn.textContent = expanded ? 'Collapse' : `Full height (${file.lines.length}L)`;
        });
      }
      fWrap.appendChild(diffBody);
      body.appendChild(fWrap);
    }

    const controls = document.createElement('div');
    controls.className = 'prompt-controls';

    const actionGrid = document.createElement('div');
    actionGrid.className = 'action-grid';

    const linkRow = document.createElement('div');
    linkRow.className = 'action-link-row';

    const reviseBox = document.createElement('div');
    reviseBox.className = 'revise-box hidden';
    const reviseInput = document.createElement('input');
    reviseInput.type = 'text';
    reviseInput.className = 'revise-input';
    reviseInput.placeholder = 'Tell ATC what to revise in this skill…';
    const reviseSend = document.createElement('button');
    reviseSend.type = 'button';
    reviseSend.className = 'btn btn-primary btn-sm';
    reviseSend.textContent = 'Send';
    reviseBox.appendChild(reviseInput);
    reviseBox.appendChild(reviseSend);

    let settled = false;
    const finalizeCard = (label: string, outcome: PromptOutcome, noteText?: string, expired = false) => {
      if (settled) {
        return;
      }
      settled = true;
      this.openPromptCards.delete(ev.id);
      if (expired) {
        card.classList.add('is-expired');
      }
      controls.remove();
      applyPromptOutcome(card, header, label, outcome);
      if (noteText && noteText.trim().length > 0) {
        appendPromptAnswerBox(body, 'Instructions', noteText);
      }
      this.finishPromptOverlayCard(card);
    };

    const resolve = (
      decision: 'allow_once' | 'deny' | 'revise',
      label: string,
      outcome: PromptOutcome,
      instructions?: string
    ) => {
      if (settled || this.host.getConnectionStatus() !== 'ready') {
        return;
      }
      this.host.sendAtc({ type: 'skill_response', id: ev.id, decision, instructions });
      finalizeCard(label, outcome, instructions);
    };

    this.openPromptCards.set(ev.id, {
      kind: 'turn',
      expire: (label) => finalizeCard(label, 'muted', undefined, true),
    });

    const approveBtn = document.createElement('button');
    approveBtn.type = 'button';
    approveBtn.className = 'btn btn-primary btn-sm';
    approveBtn.textContent = 'Approve Once';
    approveBtn.addEventListener('click', () => resolve('allow_once', 'Approved', 'allow'));

    const denyBtn = document.createElement('button');
    denyBtn.type = 'button';
    denyBtn.className = 'btn btn-danger btn-sm';
    denyBtn.textContent = 'Deny';
    denyBtn.addEventListener('click', () => resolve('deny', 'Denied', 'deny'));

    actionGrid.appendChild(approveBtn);
    actionGrid.appendChild(denyBtn);

    const revToggle = document.createElement('button');
    revToggle.type = 'button';
    revToggle.className = 'text-link-btn';
    revToggle.textContent = 'Request changes to this skill…';
    revToggle.addEventListener('click', () => {
      reviseBox.classList.toggle('hidden');
      if (!reviseBox.classList.contains('hidden')) {
        reviseInput.focus();
      }
    });
    linkRow.appendChild(revToggle);

    const submitRevision = () => {
      const txt = reviseInput.value.trim();
      if (txt) {
        resolve('revise', 'Revised', 'revise', txt);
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

    controls.appendChild(actionGrid);
    controls.appendChild(linkRow);
    controls.appendChild(reviseBox);
    body.appendChild(controls);
    card.appendChild(body);
    this.mountPromptCard(card);
  }

  renderContinueCard(ev: ContinueRequestEvent): void {
    if (this.openPromptCards.has(ev.id)) {
      return;
    }
    const card = document.createElement('div');
    card.className = 'prompt-card kind-permission';

    const header = document.createElement('div');
    header.className = 'prompt-card-header';
    header.innerHTML = `<span>Tool call budget reached (${ev.used} calls)</span><span class="prompt-resolved-badge"></span>`;
    card.appendChild(header);

    const body = document.createElement('div');
    body.className = 'prompt-card-body';

    const grid = document.createElement('div');
    grid.className = 'action-grid';

    let settled = false;
    const finalizeCard = (label: string, outcome: PromptOutcome, expired = false) => {
      if (settled) {
        return;
      }
      settled = true;
      this.openPromptCards.delete(ev.id);
      if (expired) {
        card.classList.add('is-expired');
      }
      body.remove();
      applyPromptOutcome(card, header, label, outcome);
      this.finishPromptOverlayCard(card);
    };

    const resolve = (allow: boolean) => {
      if (settled || this.host.getConnectionStatus() !== 'ready') {
        return;
      }
      this.host.sendAtc({ type: 'continue_response', id: ev.id, allow });
      finalizeCard(allow ? `+${ev.budget} calls` : 'Stopped', allow ? 'allow' : 'deny');
    };

    this.openPromptCards.set(ev.id, {
      kind: 'turn',
      expire: (label) => finalizeCard(label, 'muted', true),
    });

    const allowBtn = document.createElement('button');
    allowBtn.type = 'button';
    allowBtn.className = 'btn btn-primary btn-sm';
    allowBtn.textContent = `Allow +${ev.budget} Calls`;
    allowBtn.addEventListener('click', () => resolve(true));

    const stopBtnEl = document.createElement('button');
    stopBtnEl.type = 'button';
    stopBtnEl.className = 'btn btn-secondary btn-sm';
    stopBtnEl.textContent = 'Stop Here';
    stopBtnEl.addEventListener('click', () => resolve(false));

    grid.appendChild(allowBtn);
    grid.appendChild(stopBtnEl);
    body.appendChild(grid);
    card.appendChild(body);
    this.mountPromptCard(card);
  }

  renderTrustCard(ev: TrustRequestEvent): void {
    if (this.openPromptCards.has(ev.id)) {
      return;
    }
    const card = document.createElement('div');
    card.className = 'prompt-card kind-trust';

    const stateWord = ev.changed ? 'changed since you last trusted it' : 'not yet trusted';
    const header = document.createElement('div');
    header.className = 'prompt-card-header';
    header.innerHTML =
      `<span class="prompt-card-title"><span class="prompt-card-icon" aria-hidden="true">⚠</span>` +
      `<span class="prompt-card-title-text">Untrusted ${escapeHtml(ev.what)}</span></span>` +
      '<span class="prompt-resolved-badge"></span>';
    card.appendChild(header);

    const body = document.createElement('div');
    body.className = 'prompt-card-body';

    const sub = document.createElement('div');
    sub.className = 'prompt-sub';
    sub.innerHTML = `<code class="inline-code">${escapeHtml(ev.configPath)}</code> has ${stateWord}. It:`;
    body.appendChild(sub);

    const diffWrap = document.createElement('div');
    diffWrap.className = 'trust-diff-box';
    diffWrap.innerHTML = ev.diff
      .map(
        (row) =>
          `<div class="trust-diff-row">${row
            .map((span) => `<span class="trust-span-${span.kind}">${escapeHtml(span.text)}</span>`)
            .join('')}</div>`
      )
      .join('');
    body.appendChild(diffWrap);

    if (ev.notes.length > 0) {
      const ul = document.createElement('ul');
      ul.className = 'prompt-notes';
      ul.innerHTML = ev.notes.map((n) => `<li>${escapeHtml(n)}</li>`).join('');
      body.appendChild(ul);
    }

    const controls = document.createElement('div');
    controls.className = 'prompt-controls';

    const grid = document.createElement('div');
    grid.className = 'action-grid';

    let settled = false;
    const finalizeCard = (label: string, outcome: PromptOutcome, icon: string, expired = false) => {
      if (settled) {
        return;
      }
      settled = true;
      this.openPromptCards.delete(ev.id);
      if (expired) {
        card.classList.add('is-expired');
      }
      controls.remove();
      applyPromptOutcome(card, header, label, outcome, icon);
      this.finishPromptOverlayCard(card);
    };

    const resolve = (
      choice: 'trust' | 'without' | 'quit',
      label: string,
      outcome: PromptOutcome,
      icon: string
    ) => {
      if (settled) {
        return;
      }
      this.host.sendAtc({ type: 'trust_response', id: ev.id, choice });
      finalizeCard(label, outcome, icon);
    };

    this.openPromptCards.set(ev.id, {
      kind: 'trust',
      expire: (label) => finalizeCard(label, 'muted', '–', true),
    });

    const withoutBtn = document.createElement('button');
    withoutBtn.type = 'button';
    withoutBtn.className = 'btn btn-primary btn-sm';
    withoutBtn.textContent = 'Run Without Grants';
    withoutBtn.addEventListener('click', () => resolve('without', 'Without grants', 'caution', '–'));

    const trustBtn = document.createElement('button');
    trustBtn.type = 'button';
    trustBtn.className = 'btn btn-secondary btn-sm';
    trustBtn.textContent = 'Trust Config';
    trustBtn.addEventListener('click', () => resolve('trust', 'Trusted', 'allow', '✓'));

    grid.appendChild(withoutBtn);
    grid.appendChild(trustBtn);

    const cancelRow = document.createElement('div');
    cancelRow.className = 'action-link-row';
    const quitBtn = document.createElement('button');
    quitBtn.type = 'button';
    quitBtn.className = 'text-link-btn';
    quitBtn.textContent = 'Cancel startup';
    quitBtn.addEventListener('click', () => resolve('quit', 'Cancelled', 'deny', '✕'));
    cancelRow.appendChild(quitBtn);

    controls.appendChild(grid);
    controls.appendChild(cancelRow);
    body.appendChild(controls);
    card.appendChild(body);
    this.mountPromptCard(card);
  }
}
