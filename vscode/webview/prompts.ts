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
import {
  appendPromptAnswerBox,
  applyPromptOutcome,
  createReviseSection,
  OpenPromptEntry,
  parseDetailRow,
  PromptCardContext,
  PromptOutcome,
} from './prompts/cardHelpers';
import { renderContinueCardView, renderSkillCardView, renderTrustCardView } from './prompts/skillTrustCards';

export interface PromptCardsHost {
  sendAtc(payload: ClientMessage): void;
  getConnectionStatus(): ConnectionStatus;
  isOnboardingVisible(): boolean;
  mountInRailOrTimeline(card: HTMLDivElement): void;
}

/** Manages interactive blocking prompt cards (permission, memory, askUser, skill, continue, project trust). */
export class PromptCardsController {
  private readonly openPromptCards = new Map<string, OpenPromptEntry>();
  private readonly cardContext: PromptCardContext;

  constructor(
    private readonly promptOverlay: HTMLDivElement,
    private readonly host: PromptCardsHost
  ) {
    this.cardContext = {
      openPromptCards: this.openPromptCards,
      sendAtc: (payload) => this.host.sendAtc(payload),
      getConnectionStatus: () => this.host.getConnectionStatus(),
      mountPromptCard: (card) => this.mountPromptCard(card),
      finishPromptOverlayCard: (card) => this.finishPromptOverlayCard(card),
    };
  }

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

    const { linkRow, reviseBox } = createReviseSection(
      'Tell ATC what to change instead…',
      'Tell ATC what to change instead…',
      (txt) => resolve('revise', 'Revised', 'revise', '↺', txt)
    );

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
    renderSkillCardView(ev, this.cardContext);
  }

  renderContinueCard(ev: ContinueRequestEvent): void {
    renderContinueCardView(ev, this.cardContext);
  }

  renderTrustCard(ev: TrustRequestEvent): void {
    renderTrustCardView(ev, this.cardContext);
  }
}
