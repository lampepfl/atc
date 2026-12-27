import { ContinueRequestEvent, SkillRequestEvent, TrustRequestEvent } from '../../src/protocol';
import { escapeHtml } from '../highlight';
import {
  actionButton,
  createPromptCard,
  createReviseSection,
  PromptCardContext,
  PromptOutcome,
} from './cardHelpers';

export function renderSkillCardView(ev: SkillRequestEvent, ctx: PromptCardContext): void {
  if (ctx.openPromptCards.has(ev.id)) {
    return;
  }
  const verb = ev.isUpdate ? 'Update' : 'Create';
  const { body, controls, mount, reply } = createPromptCard(ctx, ev, `${verb} Skill /${ev.name}`);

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

  const actionGrid = document.createElement('div');
  actionGrid.className = 'action-grid';
  const resolve = (
    decision: 'allow_once' | 'deny' | 'revise',
    label: string,
    outcome: PromptOutcome,
    instructions?: string
  ) => reply({ type: 'skill_response', id: ev.id, decision, instructions }, { label, outcome, note: instructions });

  actionButton(actionGrid, 'Approve & Save', 'btn btn-primary btn-sm', () => resolve('allow_once', 'Approved', 'allow'));
  actionButton(actionGrid, 'Deny', 'btn btn-danger btn-sm', () => resolve('deny', 'Denied', 'deny'));

  const { linkRow, reviseBox } = createReviseSection(
    'Request changes to this skill…',
    'Tell ATC what to revise in this skill…',
    (txt) => resolve('revise', 'Revised', 'revise', txt)
  );

  controls.appendChild(actionGrid);
  controls.appendChild(linkRow);
  controls.appendChild(reviseBox);
  mount();
}

export function renderContinueCardView(ev: ContinueRequestEvent, ctx: PromptCardContext): void {
  if (ctx.openPromptCards.has(ev.id)) {
    return;
  }
  const { controls, mount, reply } = createPromptCard(ctx, ev, `Tool call budget reached (${ev.used} calls)`);
  const grid = document.createElement('div');
  grid.className = 'action-grid';
  const resolve = (allow: boolean) => reply(
    { type: 'continue_response', id: ev.id, allow },
    { label: allow ? `+${ev.budget} calls` : 'Stopped', outcome: allow ? 'allow' : 'deny' }
  );
  actionButton(grid, `Allow +${ev.budget} Calls`, 'btn btn-primary btn-sm', () => resolve(true));
  actionButton(grid, 'Stop Here', 'btn btn-secondary btn-sm', () => resolve(false));
  controls.appendChild(grid);
  mount();
}

export function renderTrustCardView(ev: TrustRequestEvent, ctx: PromptCardContext): void {
  if (ctx.openPromptCards.has(ev.id)) {
    return;
  }
  const { body, controls, mount, reply } = createPromptCard(ctx, ev, `Untrusted ${ev.what}`, '⚠');
  const statePhrase = ev.changed ? 'has changed since you last trusted it' : 'is not yet trusted';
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
          .map((span) => `<span class="trust-span-${escapeHtml(span.kind)}">${escapeHtml(span.text)}</span>`)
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

  const grid = document.createElement('div');
  grid.className = 'action-grid';
  const resolve = (choice: 'trust' | 'without' | 'quit', label: string, outcome: PromptOutcome, icon: string) =>
    reply({ type: 'trust_response', id: ev.id, choice }, { label, outcome, icon });

  actionButton(grid, 'Run Without Grants', 'btn btn-primary btn-sm', () =>
    resolve('without', 'Without grants', 'caution', '–'));
  actionButton(grid, 'Trust Config', 'btn btn-secondary btn-sm', () => resolve('trust', 'Trusted', 'allow', '✓'));
  const cancelRow = document.createElement('div');
  cancelRow.className = 'action-link-row';
  actionButton(cancelRow, 'Cancel startup', 'text-link-btn', () => resolve('quit', 'Cancelled', 'deny', '✕'));
  controls.appendChild(grid);
  controls.appendChild(cancelRow);
  mount();
}
