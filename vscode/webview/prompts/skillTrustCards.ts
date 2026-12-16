import { ContinueRequestEvent, SkillRequestEvent, TrustRequestEvent } from '../../src/protocol';
import { escapeHtml } from '../highlight';
import {
  appendPromptAnswerBox,
  applyPromptOutcome,
  createReviseSection,
  PromptCardContext,
  PromptOutcome,
} from './cardHelpers';

export function renderSkillCardView(ev: SkillRequestEvent, ctx: PromptCardContext): void {
  if (ctx.openPromptCards.has(ev.id)) {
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

  let settled = false;
  const finalizeCard = (label: string, outcome: PromptOutcome, noteText?: string, expired = false) => {
    if (settled) {
      return;
    }
    settled = true;
    ctx.openPromptCards.delete(ev.id);
    if (expired) {
      card.classList.add('is-expired');
    }
    controls.remove();
    applyPromptOutcome(card, header, label, outcome);
    if (noteText && noteText.trim().length > 0) {
      appendPromptAnswerBox(body, 'Instructions', noteText);
    }
    ctx.finishPromptOverlayCard(card);
  };

  const resolve = (
    decision: 'allow_once' | 'deny' | 'revise',
    label: string,
    outcome: PromptOutcome,
    instructions?: string
  ) => {
    if (settled || ctx.getConnectionStatus() !== 'ready') {
      return;
    }
    ctx.sendAtc({ type: 'skill_response', id: ev.id, decision, instructions });
    finalizeCard(label, outcome, instructions);
  };

  ctx.openPromptCards.set(ev.id, {
    kind: 'turn',
    expire: (label) => finalizeCard(label, 'muted', undefined, true),
  });

  const approveBtn = document.createElement('button');
  approveBtn.type = 'button';
  approveBtn.className = 'btn btn-primary btn-sm';
  approveBtn.textContent = 'Approve & Save';
  approveBtn.addEventListener('click', () => resolve('allow_once', 'Approved', 'allow'));

  const denyBtn = document.createElement('button');
  denyBtn.type = 'button';
  denyBtn.className = 'btn btn-danger btn-sm';
  denyBtn.textContent = 'Deny';
  denyBtn.addEventListener('click', () => resolve('deny', 'Denied', 'deny'));

  actionGrid.appendChild(approveBtn);
  actionGrid.appendChild(denyBtn);

  const { linkRow, reviseBox } = createReviseSection(
    'Request changes to this skill…',
    'Tell ATC what to revise in this skill…',
    (txt) => resolve('revise', 'Revised', 'revise', txt)
  );

  controls.appendChild(actionGrid);
  controls.appendChild(linkRow);
  controls.appendChild(reviseBox);
  body.appendChild(controls);
  card.appendChild(body);
  ctx.mountPromptCard(card);
}

export function renderContinueCardView(ev: ContinueRequestEvent, ctx: PromptCardContext): void {
  if (ctx.openPromptCards.has(ev.id)) {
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
    ctx.openPromptCards.delete(ev.id);
    if (expired) {
      card.classList.add('is-expired');
    }
    body.remove();
    applyPromptOutcome(card, header, label, outcome);
    ctx.finishPromptOverlayCard(card);
  };

  const resolve = (allow: boolean) => {
    if (settled || ctx.getConnectionStatus() !== 'ready') {
      return;
    }
    ctx.sendAtc({ type: 'continue_response', id: ev.id, allow });
    finalizeCard(allow ? `+${ev.budget} calls` : 'Stopped', allow ? 'allow' : 'deny');
  };

  ctx.openPromptCards.set(ev.id, {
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
  ctx.mountPromptCard(card);
}

export function renderTrustCardView(ev: TrustRequestEvent, ctx: PromptCardContext): void {
  if (ctx.openPromptCards.has(ev.id)) {
    return;
  }
  const card = document.createElement('div');
  card.className = 'prompt-card kind-trust';

  const statePhrase = ev.changed ? 'has changed since you last trusted it' : 'is not yet trusted';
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
  sub.innerHTML = `<code class="inline-code">${escapeHtml(ev.configPath)}</code> ${statePhrase}. This file:`;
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
    ctx.openPromptCards.delete(ev.id);
    if (expired) {
      card.classList.add('is-expired');
    }
    controls.remove();
    applyPromptOutcome(card, header, label, outcome, icon);
    ctx.finishPromptOverlayCard(card);
  };

  const resolve = (choice: 'trust' | 'without' | 'quit', label: string, outcome: PromptOutcome, icon: string) => {
    if (settled) {
      return;
    }
    ctx.sendAtc({ type: 'trust_response', id: ev.id, choice });
    finalizeCard(label, outcome, icon);
  };

  ctx.openPromptCards.set(ev.id, {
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
  ctx.mountPromptCard(card);
}
