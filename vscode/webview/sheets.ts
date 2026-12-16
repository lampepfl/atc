import { formatCompactTokens, formatGroupedNumber } from '../src/format';
import {
  ClientMessage,
  ModeArg,
  MonitorItemInfo,
  PolicyFileRuleInfo,
  PolicyMemoryRuleInfo,
  SandboxMode,
  SessionGrantKind,
  SkillInfo,
  StateEvent,
  TaskNotes,
  TodoItem,
  WebviewToHostMessage,
} from '../src/protocol';
import { WebviewDom } from './dom';
import { escapeHtml } from './highlight';
import { ConfigTab, SettingsUiController } from './settingsUi';

export type SheetKind = 'config' | 'model' | 'effort' | 'cost' | 'mode' | 'perms' | 'skills' | 'todos' | 'bg' | null;

function isSessionGrantKind(value: string | undefined): value is SessionGrantKind {
  return value === 'file' || value === 'memory' || value === 'command' || value === 'host';
}

interface ModeOptionDef {
  id: SandboxMode;
  arg: ModeArg;
  dotClass: string;
  description: string;
  caps: Array<{ label: string; on: boolean }>;
}

const MODE_OPTIONS: readonly ModeOptionDef[] = [
  {
    id: 'read-only',
    arg: 'readonly',
    dotClass: 'mode-read-only',
    description: 'Files can only be read; no writes, commands, or network.',
    caps: [
      { label: 'Read', on: true },
      { label: 'Write', on: false },
      { label: 'Exec', on: false },
      { label: 'Net', on: false },
    ],
  },
  {
    id: 'local',
    arg: 'local',
    dotClass: 'mode-local',
    description: 'Read/write permitted files and run commands; no network.',
    caps: [
      { label: 'Read', on: true },
      { label: 'Write', on: true },
      { label: 'Exec', on: true },
      { label: 'Net', on: false },
    ],
  },
  {
    id: 'full',
    arg: 'full',
    dotClass: 'mode-full',
    description: 'Permitted files, commands, and network hosts.',
    caps: [
      { label: 'Read', on: true },
      { label: 'Write', on: true },
      { label: 'Exec', on: true },
      { label: 'Net', on: true },
    ],
  },
];

const CLASSIFIED_LOCK_SVG =
  '<svg class="perm-lock-icon" width="9" height="9" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><rect x="3" y="7" width="10" height="7" rx="1.5"/><path d="M5.5 7V5a2.5 2.5 0 0 1 5 0v2"/></svg>';

function renderPolicyRuleRow(rule: {
  pattern: string;
  access?: string;
  classified: boolean;
  locked: boolean;
  projectScopedTip?: string;
}): string {
  const badges: string[] = [];
  if (rule.access) {
    const cls = rule.access === 'write' ? 'is-write' : rule.access === 'read' ? 'is-read' : 'is-deny';
    badges.push(`<span class="perm-badge ${cls}">${escapeHtml(rule.access)}</span>`);
  }
  if (rule.classified) {
    badges.push(`<span class="perm-badge is-classified">${CLASSIFIED_LOCK_SVG}classified</span>`);
  }
  if (rule.locked) {
    badges.push('<span class="perm-badge is-locked">locked</span>');
  }
  const projectTag = rule.projectScopedTip
    ? `<span class="perm-scope-tag" data-tip="Project config rule" data-tip-sub="${escapeHtml(rule.projectScopedTip)}">project</span>`
    : '';
  return `<div class="perm-rule-row">
    <div class="perm-rule-left">
      <span class="perm-mono-text" title="${escapeHtml(rule.pattern)}">${escapeHtml(rule.pattern)}</span>
      ${projectTag}
    </div>
    <div class="perm-badge-group">${badges.join('') || '<span class="perm-badge">no constraint</span>'}</div>
  </div>`;
}

function renderClassifiedFold(title: string, patterns: string[]): string {
  if (patterns.length === 0) {
    return '';
  }
  return `<details class="perm-classified-fold">
    <summary class="perm-classified-summary">
      <span class="perm-classified-title"><span class="perm-fold-chevron">›</span>${CLASSIFIED_LOCK_SVG}${escapeHtml(title)} (${patterns.length})</span>
      <span class="perm-classified-preview">${escapeHtml(patterns.slice(0, 3).join(', '))}${patterns.length > 3 ? '…' : ''}</span>
    </summary>
    <div class="perm-chip-cloud">
      ${patterns.map((p) => `<span class="perm-chip is-classified">${escapeHtml(p)}</span>`).join('')}
    </div>
  </details>`;
}

function skillKey(skill: Pick<SkillInfo, 'source' | 'name'>): string {
  return `${skill.source}:${skill.name}`;
}

function renderTaskNotes(task?: TaskNotes): string {
  if (!task) return '';
  const sections: [string, string[]][] = [
    ['Goal', task.goal ? [task.goal] : []],
    ['Constraints', task.constraints],
    ['Completed', task.completed],
    ['Remaining', task.remaining],
  ];
  return sections
    .filter(([, lines]) => lines.length > 0)
    .map(([label, lines]) => `<li class="task-notes"><strong>${label}</strong>${
      lines.map((text) => `<div>${escapeHtml(text)}</div>`).join('')
    }</li>`)
    .join('');
}

export interface SheetsHost {
  sendAtc(payload: ClientMessage): void;
  postHost(msg: WebviewToHostMessage): void;
  getState(): StateEvent | undefined;
  closeMenusAndPopups(): void;
  syncTrayVisibility(): void;
  fillComposerCommand(text: string): void;
  requestProjectInitAndRestart(): void;
}

/** Manages floating overlay sheets above the composer (Config, Model, Effort, Cost, Mode, Permissions, Skills, Tasks, Background). */
export class SheetsController {
  private activeSheet: SheetKind = null;
  private pendingDeleteSkillKey: string | null = null;
  private settingsUi: SettingsUiController | undefined;

  constructor(
    private readonly dom: WebviewDom,
    private readonly host: SheetsHost
  ) {
    this.wireEvents();
  }

  attachSettingsUi(settingsUi: SettingsUiController): void {
    this.settingsUi = settingsUi;
  }

  get current(): SheetKind {
    return this.activeSheet;
  }

  setActiveSheet(next: SheetKind): void {
    if (next !== null) {
      this.host.closeMenusAndPopups();
    }
    this.activeSheet = next;
    if (this.activeSheet !== 'skills') {
      this.pendingDeleteSkillKey = null;
    }

    this.dom.configPanel.classList.toggle('hidden', this.activeSheet !== 'config');
    this.dom.modelPanel.classList.toggle('hidden', this.activeSheet !== 'model');
    this.dom.effortPanel.classList.toggle('hidden', this.activeSheet !== 'effort');
    this.dom.costPanel.classList.toggle('hidden', this.activeSheet !== 'cost');
    this.dom.modePanel.classList.toggle('hidden', this.activeSheet !== 'mode');
    this.dom.permsPanel.classList.toggle('hidden', this.activeSheet !== 'perms');
    this.dom.skillsPanel.classList.toggle('hidden', this.activeSheet !== 'skills');
    this.dom.todosPanel.classList.toggle('hidden', this.activeSheet !== 'todos');
    this.dom.bgPanel.classList.toggle('hidden', this.activeSheet !== 'bg');

    this.dom.configBtn.classList.toggle('active', this.activeSheet === 'config');
    this.dom.configBtn.setAttribute('aria-expanded', String(this.activeSheet === 'config'));
    this.dom.modelBtn.classList.toggle('active', this.activeSheet === 'model');
    this.dom.effortBtn.classList.toggle('active', this.activeSheet === 'effort');
    this.dom.contextMeter.classList.toggle('active', this.activeSheet === 'cost');
    this.dom.contextMeter.setAttribute('aria-expanded', String(this.activeSheet === 'cost'));
    this.dom.modePill.classList.toggle('active', this.activeSheet === 'mode');
    this.dom.modePill.setAttribute('aria-expanded', String(this.activeSheet === 'mode'));
    this.dom.grantsBadge.classList.toggle('active', this.activeSheet === 'perms');
    this.dom.todosChip.classList.toggle('active', this.activeSheet === 'todos');
    this.dom.bgChip.classList.toggle('active', this.activeSheet === 'bg');

    const state = this.host.getState();
    if (this.activeSheet === 'config') {
      this.settingsUi?.renderConfigSheet();
    } else if (this.activeSheet === 'model') {
      this.settingsUi?.renderModelQuickSheet();
      const search = this.dom.modelPanelBody.querySelector<HTMLInputElement>('[data-model-quick-search]');
      search?.focus();
    } else if (this.activeSheet === 'effort') {
      this.settingsUi?.renderEffortQuickSheet();
    } else if (this.activeSheet === 'cost') {
      if (state) {
        this.renderCostSheet(state);
      }
      this.host.sendAtc({ type: 'get_state' });
    } else if (this.activeSheet === 'mode') {
      this.renderModeSheet(state);
    } else if (this.activeSheet === 'perms') {
      if (state) {
        this.renderPermsSheet(state);
      }
      this.host.sendAtc({ type: 'get_state' });
    } else if (this.activeSheet === 'skills') {
      if (state) {
        this.renderSkillsSheet(state);
      }
      this.host.sendAtc({ type: 'get_state' });
    }
  }

  toggleSheet(sheet: Exclude<SheetKind, null>): void {
    this.setActiveSheet(this.activeSheet === sheet ? null : sheet);
  }

  openConfigTab(tab: ConfigTab): void {
    this.setActiveSheet('config');
    this.settingsUi?.setTab(tab);
  }

  refreshForState(state: StateEvent): void {
    this.renderTodos(state.todos, state.task);
    this.renderBackgroundPanel(state);
    if (this.activeSheet === 'cost') {
      this.renderCostSheet(state);
    } else if (this.activeSheet === 'mode') {
      this.renderModeSheet(state);
    } else if (this.activeSheet === 'perms') {
      this.renderPermsSheet(state);
    } else if (this.activeSheet === 'skills') {
      this.renderSkillsSheet(state);
    }
  }

  renderCostSheet(state: StateEvent): void {
    const ctx = state.context;
    const usage = state.usage;
    const tokens = Math.max(0, ctx.tokens ?? 0);
    const windowSize = ctx.window ?? 0;
    const hasWindow = windowSize > 0;
    const ratio = hasWindow ? Math.max(0, Math.min(1, tokens / windowSize)) : 0;
    const pct = hasWindow ? Math.round(ratio * 100) : 0;
    const levelCls = hasWindow ? (pct >= 90 ? 'is-high' : pct >= 70 ? 'is-warn' : '') : '';

    this.dom.costModelTag.textContent = state.model.ref;

    const fixedTokens = ctx.fixedTokens;
    const historyTokens = ctx.historyTokens;
    const outputReserve = ctx.outputReserve;
    const autoCompactRaw = state.settings?.autoCompactThreshold;
    const autoCompactVal = autoCompactRaw !== undefined ? Number.parseFloat(autoCompactRaw) : Number.NaN;
    const hasAutoCompact = Number.isFinite(autoCompactVal) && autoCompactVal > 0 && autoCompactVal < 1;

    let barHtml = '';
    if (hasWindow) {
      const fixedRatio = fixedTokens !== undefined ? Math.max(0, Math.min(1, fixedTokens / windowSize)) : 0;
      const historyRatio =
        historyTokens !== undefined ? Math.max(0, Math.min(1 - fixedRatio, historyTokens / windowSize)) : ratio;
      const reserveRatio = outputReserve !== undefined ? Math.max(0, Math.min(0.5, outputReserve / windowSize)) : 0;
      const thresholdMarker = hasAutoCompact
        ? `<span class="cost-bar-threshold" data-bar-left="${(autoCompactVal * 100).toFixed(1)}"
             data-tip="Auto-compact threshold: ${Math.round(autoCompactVal * 100)}%"
             data-tip-sub="History compacts automatically when context reaches this share"></span>`
        : '';
      barHtml = `
        <div class="cost-bar-track" aria-label="Context window usage ${pct}%">
          ${fixedRatio > 0 ? `<span class="cost-bar-seg is-fixed" data-bar-width="${(fixedRatio * 100).toFixed(2)}"></span>` : ''}
          ${historyRatio > 0 ? `<span class="cost-bar-seg is-history ${levelCls}" data-bar-width="${(historyRatio * 100).toFixed(2)}"></span>` : ''}
          ${reserveRatio > 0 ? `<span class="cost-bar-reserve" data-bar-width="${(reserveRatio * 100).toFixed(2)}"></span>` : ''}
          ${thresholdMarker}
        </div>
      `;
    }

    const breakdownRows: string[] = [];
    if (fixedTokens !== undefined) {
      breakdownRows.push(
        `<div class="cost-kv-row">
          <span class="cost-kv-label"><span class="cost-dot is-fixed"></span>System &amp; tools</span>
          <span class="cost-kv-val" title="${escapeHtml(formatGroupedNumber(fixedTokens))} tokens">~${escapeHtml(formatCompactTokens(fixedTokens))}</span>
        </div>`
      );
    }
    if (historyTokens !== undefined) {
      breakdownRows.push(
        `<div class="cost-kv-row">
          <span class="cost-kv-label"><span class="cost-dot is-history ${levelCls}"></span>Conversation history</span>
          <span class="cost-kv-val" title="${escapeHtml(formatGroupedNumber(historyTokens))} tokens">~${escapeHtml(formatCompactTokens(historyTokens))}</span>
        </div>`
      );
    }
    if (hasWindow && outputReserve !== undefined && outputReserve > 0) {
      breakdownRows.push(
        `<div class="cost-kv-row">
          <span class="cost-kv-label"><span class="cost-dot is-reserve"></span>Output reserve</span>
          <span class="cost-kv-val" title="${escapeHtml(formatGroupedNumber(outputReserve))} tokens">${escapeHtml(formatCompactTokens(outputReserve))}</span>
        </div>`
      );
    }
    if (autoCompactRaw !== undefined) {
      const label = hasAutoCompact ? `${Math.round(autoCompactVal * 100)}%` : 'Off';
      breakdownRows.push(
        `<div class="cost-kv-row">
          <span class="cost-kv-label">Auto-compact</span>
          <span class="cost-kv-val">${escapeHtml(label)}</span>
        </div>`
      );
    }

    const totalTokens = (usage.input ?? 0) + (usage.output ?? 0);
    const cacheHitPct =
      usage.input > 0 && usage.cacheRead > 0 ? Math.min(100, Math.round((usage.cacheRead / usage.input) * 100)) : null;

    const purposes = (usage.byPurpose ?? []).filter((p) => p.input + p.output + p.cacheRead > 0);
    const purposeHtml =
      purposes.length > 0
        ? `<div class="cost-purpose-wrap">
            <div class="cost-purpose-head">
              <span>Purpose</span>
              <span>In</span>
              <span>Out</span>
              <span>Cache</span>
            </div>
            ${purposes
              .map(
                (p) => `<div class="cost-purpose-row">
                  <span class="cost-purpose-name">${escapeHtml(p.purpose)}</span>
                  <span title="${escapeHtml(formatGroupedNumber(p.input))}">${escapeHtml(formatCompactTokens(p.input))}</span>
                  <span title="${escapeHtml(formatGroupedNumber(p.output))}">${escapeHtml(formatCompactTokens(p.output))}</span>
                  <span title="${escapeHtml(formatGroupedNumber(p.cacheRead))}">${p.cacheRead > 0 ? escapeHtml(formatCompactTokens(p.cacheRead)) : '—'}</span>
                </div>`
              )
              .join('')}
          </div>`
        : '';

    this.dom.costPanelBody.innerHTML = `
      <div class="cost-card">
        <div class="cost-head-row">
          <div class="cost-head-metric">
            <span class="cost-big-pct ${levelCls}">${hasWindow ? `${pct}%` : `~${escapeHtml(formatCompactTokens(tokens))}`}</span>
            <span class="cost-head-sub">${
              hasWindow
                ? `${escapeHtml(formatCompactTokens(tokens))} / ${escapeHtml(formatCompactTokens(windowSize))} est.`
                : 'est. next request'
            }</span>
          </div>
          ${
            hasWindow
              ? `<span class="status-pill ${pct >= 90 ? 'is-err' : pct >= 70 ? 'is-warn' : 'is-ok'}">${
                  pct >= 90 ? 'Near limit' : pct >= 70 ? 'Filling' : 'Healthy'
                }</span>`
              : `<button type="button" class="code-action-btn" data-cost-set-window
                  data-tip="Set contextWindow for ${escapeHtml(state.model.ref)}"
                  data-tip-sub="Enables percentage gauge and auto-compaction">Set window…</button>`
          }
        </div>
        ${barHtml}
        ${breakdownRows.length > 0 ? `<div class="cost-kv-list">${breakdownRows.join('')}</div>` : ''}
        ${
          !hasWindow
            ? '<p class="field-help">No <code class="inline-code">contextWindow</code> configured for this model yet.</p>'
            : ''
        }
      </div>

      <div class="cost-card">
        <div class="cost-section-head">
          <span class="cost-section-title">Session Tokens</span>
          <span class="status-pill">${escapeHtml(formatGroupedNumber(usage.toolCalls))} tool call${usage.toolCalls === 1 ? '' : 's'}</span>
        </div>
        <div class="cost-kpi-grid">
          <div class="cost-kpi" title="${escapeHtml(formatGroupedNumber(totalTokens))} total tokens">
            <span class="cost-kpi-label">Total</span>
            <span class="cost-kpi-val">${escapeHtml(formatCompactTokens(totalTokens))}</span>
          </div>
          <div class="cost-kpi" title="${escapeHtml(formatGroupedNumber(usage.input))} input tokens">
            <span class="cost-kpi-label">Input</span>
            <span class="cost-kpi-val">${escapeHtml(formatCompactTokens(usage.input))}</span>
          </div>
          <div class="cost-kpi" title="${escapeHtml(formatGroupedNumber(usage.output))} output tokens">
            <span class="cost-kpi-label">Output</span>
            <span class="cost-kpi-val">${escapeHtml(formatCompactTokens(usage.output))}</span>
          </div>
          <div class="cost-kpi" title="${escapeHtml(formatGroupedNumber(usage.cacheRead))} cached input tokens">
            <span class="cost-kpi-label">Cached</span>
            <span class="cost-kpi-val">${escapeHtml(formatCompactTokens(usage.cacheRead))}${
              cacheHitPct !== null ? `<span class="cost-kpi-sub">${cacheHitPct}%</span>` : ''
            }</span>
          </div>
        </div>
        ${purposeHtml}
      </div>
    `;

    // Apply dynamic chart dimensions via DOM properties rather than inline `style="..."` HTML
    // attributes so strict webview CSP (`style-src ${cspSource}`) never drops bar geometry.
    for (const el of Array.from(this.dom.costPanelBody.querySelectorAll<HTMLElement>('[data-bar-width]'))) {
      const val = Number.parseFloat(el.dataset.barWidth ?? '');
      if (Number.isFinite(val)) {
        el.style.width = `${Math.max(0, Math.min(100, val))}%`;
      }
    }
    for (const el of Array.from(this.dom.costPanelBody.querySelectorAll<HTMLElement>('[data-bar-left]'))) {
      const val = Number.parseFloat(el.dataset.barLeft ?? '');
      if (Number.isFinite(val)) {
        el.style.left = `${Math.max(0, Math.min(100, val))}%`;
      }
    }

    this.dom.costPanelFooter.innerHTML = `
      <button type="button" class="btn btn-secondary btn-xs" data-cost-compact${state.busy ? ' disabled' : ''}
        data-tip="Compact conversation context (/compact)"
        data-tip-sub="Summarizes older turns to free context space">Compact Context</button>
      <button type="button" class="btn btn-secondary btn-xs" data-cost-model-settings
        data-tip="Open model settings"
        data-tip-sub="Configure model defaults, effort, and contextWindow">Model Settings…</button>
    `;
  }

  renderModeSheet(state?: StateEvent): void {
    const activeMode = state?.mode ?? 'full';
    const cards = MODE_OPTIONS.map((opt) => {
      const isActive = opt.id === activeMode;
      const capsHtml = opt.caps
        .map((c) => `<span class="mode-cap-chip${c.on ? ' is-on' : ''}">${c.on ? '✓ ' : ''}${escapeHtml(c.label)}</span>`)
        .join('');
      return `<button type="button" class="mode-option-card${isActive ? ' is-active' : ''}" data-select-mode="${opt.arg}" data-mode-id="${opt.id}">
        <div class="mode-option-top">
          <span class="mode-option-title">
            <span class="mode-dot-wrap ${opt.dotClass}"><span class="mode-dot"></span></span>
            <span>${escapeHtml(opt.id)}</span>
          </span>
          ${isActive ? '<span class="status-pill is-ok">Active</span>' : ''}
        </div>
        <div class="mode-option-desc">${escapeHtml(opt.description)}</div>
        <div class="mode-cap-row">${capsHtml}</div>
      </button>`;
    }).join('');

    this.dom.modePanelBody.innerHTML = `
      <div class="mode-option-list">${cards}</div>
      <div class="mode-sheet-footer-row">
        <p class="field-help mode-sheet-note">Changing mode restarts the Scala REPL with the new compile-time capabilities while keeping chat history.</p>
        <button type="button" class="text-link-btn mode-perms-link" data-mode-open-perms>Permissions…</button>
      </div>
    `;
  }

  renderPermsSheet(state: StateEvent): void {
    this.dom.permsModeTag.textContent = state.mode;

    const blocks: string[] = [];

    if (state.approveAll) {
      blocks.push(
        '<div class="status-banner is-warn">Auto-approve (<code class="inline-code">--approve-all</code>) is active for this session.</div>'
      );
    }
    if (!state.cwdReadable && !state.projectConfigExists) {
      blocks.push(
        `<div class="perm-alert-row">
          <span>No workspace access configured for this folder yet.</span>
          <button type="button" class="btn btn-primary btn-xs" data-perms-init-project>Enable access</button>
        </div>`
      );
    }

    // 1. Session Grants (interactive revoke for file, memory, command, and host grants)
    const grants = state.sessionGrants ?? [];
    const grantRows = grants
      .map((g) => {
        const kindTag =
          g.kind === 'file'
            ? `<span class="perm-kind-tag is-file">${escapeHtml(g.access ?? 'file')}</span>`
            : g.kind === 'memory'
              ? `<span class="perm-kind-tag is-memory">${escapeHtml(g.access ? `mem:${g.access}` : 'memory')}</span>`
              : g.kind === 'command'
                ? '<span class="perm-kind-tag is-cmd">cmd</span>'
                : g.kind === 'host'
                  ? '<span class="perm-kind-tag is-net">net</span>'
                  : '<span class="perm-kind-tag">grant</span>';
        const label = g.target ?? g.description;
        const kindAttr = g.kind ? ` data-revoke-kind="${escapeHtml(g.kind)}"` : '';
        const targetAttr = g.target ? ` data-revoke-target="${escapeHtml(g.target)}"` : '';
        const accessAttr = g.access ? ` data-revoke-access="${escapeHtml(g.access)}"` : '';
        return `<div class="perm-grant-row">
          <div class="perm-grant-main">
            ${kindTag}
            <span class="perm-mono-text" title="${escapeHtml(g.description)}">${escapeHtml(label)}</span>
          </div>
          <button type="button" class="code-action-btn" data-revoke-grant="${g.index}"${kindAttr}${targetAttr}${accessAttr}
            data-tip="Revoke grant"
            data-tip-sub="Removes ${escapeHtml(g.description)} for future tool calls">Revoke</button>
        </div>`;
      })
      .join('');

    blocks.push(`
      <div class="cost-card">
        <div class="cost-section-head">
          <span class="cost-section-title">Session Grants${grants.length > 0 ? ` <span class="sheet-count">(${grants.length})</span>` : ''}</span>
          ${
            grants.length > 1
              ? '<button type="button" class="code-action-btn" data-revoke-all-grants data-tip="Revoke all temporary session grants">Revoke All</button>'
              : grants.length === 1
                ? '<span class="status-pill is-warn">Temporary</span>'
                : '<span class="status-pill">None</span>'
          }
        </div>
        ${
          grants.length > 0
            ? `<div class="perm-list">${grantRows}</div>`
            : '<p class="field-help">Temporary grants you approve during this session appear here and can be revoked anytime.</p>'
        }
      </div>
    `);

    const pol = state.policy;
    if (pol) {
      // 2. File Rules
      const fileRuleRows = pol.fileRules
        .map((r: PolicyFileRuleInfo) =>
          renderPolicyRuleRow({
            pattern: r.pattern,
            access: r.access,
            classified: r.classified,
            locked: r.locked,
            projectScopedTip: r.projectScoped ? `Grants only inside ${r.projectScoped}` : undefined,
          })
        )
        .join('');

      blocks.push(`
        <div class="cost-card">
          <div class="cost-section-head">
            <span class="cost-section-title">Files</span>
            <span class="config-key-tag">strictest match wins</span>
          </div>
          ${
            fileRuleRows
              ? `<div class="perm-list">${fileRuleRows}</div>`
              : '<p class="field-help">No explicit file rules (unmatched paths require approval).</p>'
          }
          ${renderClassifiedFold('Classified patterns', pol.classifiedPatterns)}
        </div>
      `);

      // 3. Memory Rules (when emitted by backend)
      const memRules = pol.memoryRules;
      const memClassified = pol.classifiedMemoryPatterns ?? [];
      if (memRules !== undefined || memClassified.length > 0) {
        const memRuleRows = (memRules ?? [])
          .map((r: PolicyMemoryRuleInfo) =>
            renderPolicyRuleRow({
              pattern: r.pattern,
              access: r.access,
              classified: r.classified,
              locked: r.locked,
              projectScopedTip: r.projectScoped ? 'Grants only within project/ memory namespace' : undefined,
            })
          )
          .join('');
        blocks.push(`
          <div class="cost-card">
            <div class="cost-section-head">
              <span class="cost-section-title">Memory</span>
              <span class="config-key-tag">strictest match wins</span>
            </div>
            ${
              memRuleRows
                ? `<div class="perm-list">${memRuleRows}</div>`
                : '<p class="field-help">No explicit memory rules (unmatched namespaces require approval).</p>'
            }
            ${renderClassifiedFold('Classified memory patterns', memClassified)}
          </div>
        `);
      }

      // 4. Commands, Network & Environment
      const renderChips = (items: string[], emptyText: string, cls = ''): string =>
        items.length > 0
          ? `<div class="perm-chip-cloud">${items.map((x) => `<span class="perm-chip${cls ? ` ${cls}` : ''}">${escapeHtml(x)}</span>`).join('')}</div>`
          : `<span class="field-help">${escapeHtml(emptyText)}</span>`;

      const cmdModeTag =
        state.mode === 'read-only' ? '<span class="status-pill is-warn">Blocked by read-only</span>' : '';
      const netModeTag =
        state.mode !== 'full' ? `<span class="status-pill is-warn">Blocked by ${escapeHtml(state.mode)}</span>` : '';

      const envSection =
        pol.environment || pol.denyEnvironment.length > 0
          ? `<div class="perm-sub-section">
              <div class="perm-sub-head"><span class="perm-sub-title">Environment</span></div>
              ${pol.environment ? `<div class="perm-mono-block">${escapeHtml(pol.environment)}</div>` : '<span class="field-help">No environment rules</span>'}
              ${
                pol.denyEnvironment.length > 0
                  ? `<div class="perm-deny-row"><span class="perm-deny-label">Refused:</span>${renderChips(pol.denyEnvironment, '', 'is-deny')}</div>`
                  : ''
              }
            </div>`
          : '';

      blocks.push(`
        <div class="cost-card">
          <div class="perm-sub-section">
            <div class="perm-sub-head">
              <span class="perm-sub-title">Commands</span>
              ${cmdModeTag}
            </div>
            ${renderChips(pol.commands, 'Ask before running any command')}
            ${
              pol.denyCommands.length > 0
                ? `<div class="perm-deny-row"><span class="perm-deny-label">Refused:</span>${renderChips(pol.denyCommands, '', 'is-deny')}</div>`
                : ''
            }
          </div>
          <hr class="config-divider" />
          <div class="perm-sub-section">
            <div class="perm-sub-head">
              <span class="perm-sub-title">Network Hosts</span>
              ${netModeTag}
            </div>
            ${renderChips(pol.hosts, 'Ask before contacting any host')}
            ${
              pol.denyHosts.length > 0
                ? `<div class="perm-deny-row"><span class="perm-deny-label">Refused:</span>${renderChips(pol.denyHosts, '', 'is-deny')}</div>`
                : ''
            }
          </div>
          ${envSection ? `<hr class="config-divider" />${envSection}` : ''}
        </div>
      `);
    } else if (state.policySummary) {
      blocks.push(`
        <div class="cost-card">
          <div class="cost-section-head">
            <span class="cost-section-title">Active Policy</span>
          </div>
          <pre class="perm-fallback-pre">${escapeHtml(state.policySummary)}</pre>
        </div>
      `);
    }

    this.dom.permsPanelBody.innerHTML = blocks.join('');

    this.dom.permsPanelFooter.innerHTML = `
      <button type="button" class="btn btn-secondary btn-xs" data-perms-switch-mode
        data-tip="Switch sandbox mode (${escapeHtml(state.mode)})"
        data-tip-sub="Change compile-time read-only / local / full capabilities">Mode: ${escapeHtml(state.mode)}…</button>
      <button type="button" class="btn btn-secondary btn-xs" data-perms-open-config
        data-tip="Open .atc/config.json or ~/.atc/config.json"
        data-tip-sub="Edit persistent file, memory, command, and host rules">Open config.json</button>
    `;
  }

  renderSkillsSheet(state: StateEvent): void {
    const skills = state.skills ?? [];
    const enabledCount = skills.filter((s) => s.enabled).length;
    const disabledCount = skills.length - enabledCount;
    if (skills.length === 0) {
      this.dom.skillsCountTag.textContent = '0';
    } else if (disabledCount > 0) {
      this.dom.skillsCountTag.textContent = `${enabledCount} on · ${disabledCount} off`;
    } else {
      this.dom.skillsCountTag.textContent = `${enabledCount}`;
    }

    if (this.pendingDeleteSkillKey && !skills.some((s) => skillKey(s) === this.pendingDeleteSkillKey)) {
      this.pendingDeleteSkillKey = null;
    }

    const renderGroup = (title: string, subtitle: string, items: SkillInfo[]): string => {
      const rows = items
        .map((s) => {
          const key = skillKey(s);
          const confirming = this.pendingDeleteSkillKey === key;
          const badges: string[] = [];
          if (!s.enabled) {
            badges.push('<span class="skill-pill is-off">disabled</span>');
          }
          if (s.disableModelInvocation) {
            badges.push(
              '<span class="skill-pill is-manual" data-tip="Manual only" data-tip-sub="Hidden from agent catalog; invoke explicitly via slash command">manual</span>'
            );
          }
          if (s.shadowed) {
            badges.push(
              '<span class="skill-pill is-warn" data-tip="Shadowed" data-tip-sub="An enabled user skill with the same name takes precedence">shadowed</span>'
            );
          }
          if (s.resourceCount && s.resourceCount > 0) {
            const n = s.resourceCount;
            badges.push(`<span class="skill-pill">+${n} file${n === 1 ? '' : 's'}</span>`);
          }

          const nameHtml = s.enabled
            ? `<button type="button" class="skill-name-btn" data-skill-run="${escapeHtml(s.slashName)}"
                 data-tip="Use ${escapeHtml(s.slashName)}"
                 data-tip-sub="Inserts ${escapeHtml(s.slashName)} into the prompt composer">${escapeHtml(s.slashName)}</button>`
            : `<span class="skill-name-text">${escapeHtml(s.slashName)}</span>`;

          const controlsHtml = confirming
            ? `<span class="skill-confirm-group">
                 <button type="button" class="btn btn-danger btn-xs"
                   data-skill-delete-confirm data-skill-name="${escapeHtml(s.name)}" data-skill-source="${escapeHtml(s.source)}">Delete</button>
                 <button type="button" class="code-action-btn" data-skill-delete-cancel>Cancel</button>
               </span>`
            : `<button type="button" class="config-toggle${s.enabled ? ' is-on' : ''}" role="switch"
                 aria-checked="${s.enabled ? 'true' : 'false'}"
                 aria-label="${s.enabled ? 'Disable' : 'Enable'} ${escapeHtml(s.slashName)}"
                 data-skill-toggle data-skill-name="${escapeHtml(s.name)}" data-skill-source="${escapeHtml(s.source)}"
                 data-skill-enabled="${s.enabled ? 'true' : 'false'}"
                 data-tip="${s.enabled ? 'Disable skill' : 'Enable skill'}"
                 data-tip-sub="${s.enabled ? 'Hides from / commands and the agent catalog' : 'Re-enables this skill in / commands and catalog'}"></button>
               <button type="button" class="code-action-btn skill-delete-btn"
                 data-skill-delete-arm="${escapeHtml(key)}"
                 data-tip="Delete ${escapeHtml(s.slashName)}"
                 data-tip-sub="Removes ${escapeHtml(s.location ?? s.name)} from disk">Delete</button>`;

          const locHtml = s.location
            ? s.source === 'project'
              ? `<button type="button" class="skill-loc-link" data-skill-open-file="${escapeHtml(s.location)}"
                   title="Open ${escapeHtml(s.location)}">${escapeHtml(s.location)}</button>`
              : `<span class="skill-loc-text" title="${escapeHtml(s.location)}">${escapeHtml(s.location)}</span>`
            : '';

          return `<div class="skill-item-row${s.enabled ? '' : ' is-disabled'}${confirming ? ' is-confirming' : ''}">
            <div class="skill-item-top">
              <div class="skill-item-title">
                ${nameHtml}
                ${badges.join('')}
              </div>
              <div class="skill-item-actions">${controlsHtml}</div>
            </div>
            <div class="skill-item-desc">${escapeHtml(s.description)}</div>
            ${locHtml ? `<div class="skill-item-foot">${locHtml}</div>` : ''}
          </div>`;
        })
        .join('');

      return `
        <div class="cost-card">
          <div class="cost-section-head">
            <span class="cost-section-title">${escapeHtml(title)} <span class="sheet-count">(${items.length})</span></span>
            <span class="config-key-tag">${escapeHtml(subtitle)}</span>
          </div>
          <div class="skill-item-list">${rows}</div>
        </div>
      `;
    };

    if (skills.length === 0) {
      this.dom.skillsPanelBody.innerHTML = `
        <div class="cost-card">
          <div class="cost-section-head">
            <span class="cost-section-title">No skills found</span>
          </div>
          <p class="field-help">
            Add Markdown skills in <code class="inline-code">.atc/skills/&lt;name&gt;/SKILL.md</code> (project)
            or <code class="inline-code">~/.atc/skills/&lt;name&gt;/SKILL.md</code> (user), or ask ATC to create one.
          </p>
        </div>
      `;
    } else {
      const projectSkills = skills.filter((s) => s.source === 'project');
      const userSkills = skills.filter((s) => s.source === 'user');
      const blocks: string[] = [];
      if (projectSkills.length > 0) {
        blocks.push(renderGroup('Project Skills', '.atc/skills', projectSkills));
      }
      if (userSkills.length > 0) {
        blocks.push(renderGroup('User Skills', '~/.atc/skills', userSkills));
      }
      this.dom.skillsPanelBody.innerHTML = blocks.join('');
    }

    this.dom.skillsPanelFooter.innerHTML = `
      <span class="skills-footer-hint">Toggle to enable/disable; click a project path to open</span>
      <button type="button" class="btn btn-secondary btn-xs" data-skills-refresh
        data-tip="Rescan skills"
        data-tip-sub="Reload .atc/skills and ~/.atc/skills from disk">Refresh</button>
    `;
  }

  renderTodos(items: TodoItem[], task = this.host.getState()?.task): void {
    const notes = renderTaskNotes(task);
    if (items.length === 0 && !notes) {
      this.dom.todosChip.classList.add('hidden');
      this.dom.todosList.innerHTML = '';
      this.dom.todosProgress.textContent = '';
      if (this.activeSheet === 'todos') {
        this.setActiveSheet(null);
      }
      this.host.syncTrayVisibility();
      return;
    }

    const doneCount = items.filter((t) => t.status === 'Done').length;
    const activeTask = items.find((t) => t.status === 'InProgress');
    this.dom.todosProgress.textContent = items.length ? `${doneCount}/${items.length}` : '';

    const glyph = activeTask ? '◐' : doneCount === items.length ? '✓' : '○';
    const summaryHtml = activeTask
      ? `<span>${glyph} ${doneCount}/${items.length}</span><span class="tray-chip-text">· ${escapeHtml(activeTask.text)}</span>`
      : `<span>${glyph} ${doneCount}/${items.length} tasks</span>`;
    this.dom.todosChip.innerHTML = items.length ? summaryHtml : 'Task notes';
    this.dom.todosChip.classList.remove('hidden');
    this.dom.todosChip.dataset.tip = items.length ? `Tasks: ${doneCount} of ${items.length} done` : 'Task notes';
    this.dom.todosChip.dataset.tipSub = activeTask
      ? `In progress: ${activeTask.text} · Click for full list`
      : notes ? 'Click to view task notes' : 'Click to view task checklist';

    this.dom.todosList.innerHTML = items
      .map((item) => {
        const cls = item.status === 'Done' ? 'done' : item.status === 'InProgress' ? 'in-progress' : 'pending';
        const g = item.status === 'Done' ? '✓' : item.status === 'InProgress' ? '◐' : '○';
        return `<li class="todo-item ${cls}"><span class="todo-glyph">${g}</span><span>${escapeHtml(item.text)}</span></li>`;
      })
      .join('') + notes;

    this.host.syncTrayVisibility();
  }

  renderBackgroundPanel(state: StateEvent): void {
    const procs = state.processes.items ?? state.processes.ids.map((id) => ({ id, command: id }));
    const mons: MonitorItemInfo[] =
      state.monitors.items ?? state.monitors.ids.map((id) => ({ id, name: id, runs: 0 }));
    const heldPending = Boolean(state.monitors.held && (state.monitors.pendingMessages ?? 0) > 0);

    if (procs.length === 0 && mons.length === 0 && !heldPending) {
      this.dom.bgBody.innerHTML = '';
      this.dom.bgSummary.textContent = '';
      return;
    }

    const summaryParts: string[] = [];
    if (procs.length > 0) {
      summaryParts.push(`${procs.length} proc`);
    }
    if (mons.length > 0) {
      summaryParts.push(`${mons.length} mon`);
    }
    this.dom.bgSummary.textContent = summaryParts.join(' · ');

    const rows: string[] = [];
    for (const p of procs) {
      rows.push(
        `<div class="bg-row">
          <div class="bg-row-info">
            <div class="bg-row-main">
              <span class="bg-id">${escapeHtml(p.id)}</span>
              <span class="bg-cmd" title="${escapeHtml(p.command)}">${escapeHtml(p.command)}</span>
            </div>
          </div>
          <button type="button" class="code-action-btn" data-kill-proc="${escapeHtml(p.id)}"
            data-tip="Kill background process ${escapeHtml(p.id)}"
            data-tip-sub="Terminates this spawned process (/kill ${escapeHtml(p.id)})">Kill</button>
        </div>`
      );
    }
    for (const m of mons) {
      const runsLabel = `${m.runs} run${m.runs === 1 ? '' : 's'}`;
      const errLine = m.lastError
        ? `<span class="bg-sub is-err" title="${escapeHtml(m.lastError)}">failed: ${escapeHtml(m.lastError)}</span>`
        : '';
      rows.push(
        `<div class="bg-row">
          <div class="bg-row-info">
            <div class="bg-row-main">
              <span class="bg-id is-monitor">${escapeHtml(m.id)}</span>
              <span class="bg-cmd" title="${escapeHtml(m.name)}">${escapeHtml(m.name)}</span>
              <span class="bg-sub">${escapeHtml(runsLabel)}</span>
            </div>
            ${errLine}
          </div>
          <button type="button" class="code-action-btn" data-stop-mon="${escapeHtml(m.id)}"
            data-tip="Stop background monitor ${escapeHtml(m.id)}"
            data-tip-sub="Stops scheduled ticks (/monitors stop ${escapeHtml(m.id)})">Stop</button>
        </div>`
      );
    }
    if (heldPending) {
      rows.push(
        `<div class="bg-held-note">⏸ ${state.monitors.pendingMessages} monitor message(s) held — send a message to resume.</div>`
      );
    }
    this.dom.bgBody.innerHTML = rows.join('');
  }

  private wireEvents(): void {
    this.dom.modePill.addEventListener('click', () => this.toggleSheet('mode'));
    this.dom.modelBtn.addEventListener('click', () => this.toggleSheet('model'));
    this.dom.effortBtn.addEventListener('click', () => this.toggleSheet('effort'));
    this.dom.modelPanelManageBtn.addEventListener('click', () => this.openConfigTab('providers'));
    this.dom.contextMeter.addEventListener('click', () => this.toggleSheet('cost'));
    this.dom.configBtn.addEventListener('click', () => this.toggleSheet('config'));
    this.dom.todosChip.addEventListener('click', () => this.toggleSheet('todos'));
    this.dom.bgChip.addEventListener('click', () => this.toggleSheet('bg'));
    this.dom.grantsBadge.addEventListener('click', () => this.toggleSheet('perms'));

    for (const btn of Array.from(this.dom.dockWrap.querySelectorAll<HTMLButtonElement>('[data-close-sheet]'))) {
      btn.addEventListener('click', () => this.setActiveSheet(null));
    }

    this.dom.costPanel.addEventListener('click', (e) => {
      const target = e.target as HTMLElement;
      const state = this.host.getState();
      if (target.closest('[data-cost-compact]')) {
        this.setActiveSheet(null);
        this.host.sendAtc({ type: 'compact', instructions: '' });
        return;
      }
      if (target.closest('[data-cost-set-window]')) {
        if (state && this.settingsUi?.openModelEditorByRef(state.model.ref)) {
          this.setActiveSheet('config');
          const ctxInput = this.dom.configPanelBody.querySelector<HTMLInputElement>('#me-contextWindow');
          ctxInput?.focus();
        } else {
          this.openConfigTab('models');
        }
        return;
      }
      if (target.closest('[data-cost-model-settings]')) {
        this.openConfigTab('models');
      }
    });

    this.dom.modePanelBody.addEventListener('click', (e) => {
      const target = e.target as HTMLElement;
      if (target.closest('[data-mode-open-perms]')) {
        this.setActiveSheet('perms');
        return;
      }
      const btn = target.closest<HTMLButtonElement>('[data-select-mode]');
      if (!btn?.dataset.selectMode) {
        return;
      }
      const selectedId = btn.dataset.modeId;
      const modeArg = btn.dataset.selectMode as ModeArg;
      this.setActiveSheet(null);
      if (selectedId !== this.host.getState()?.mode) {
        this.host.sendAtc({ type: 'set_mode', mode: modeArg });
      }
    });

    this.dom.permsPanel.addEventListener('click', (e) => {
      const target = e.target as HTMLElement;
      const revokeBtn = target.closest<HTMLButtonElement>('[data-revoke-grant]');
      if (revokeBtn?.dataset.revokeGrant) {
        const rawKind = revokeBtn.dataset.revokeKind;
        const kind = isSessionGrantKind(rawKind) ? rawKind : undefined;
        const grantTarget = revokeBtn.dataset.revokeTarget;
        const access = revokeBtn.dataset.revokeAccess;
        const idx = Number.parseInt(revokeBtn.dataset.revokeGrant, 10);
        if (kind && grantTarget) {
          this.host.sendAtc({ type: 'revoke_grant', kind, target: grantTarget, access });
        } else if (Number.isFinite(idx)) {
          this.host.sendAtc({ type: 'revoke_grant', index: idx });
        }
        return;
      }
      if (target.closest('[data-revoke-all-grants]')) {
        this.host.sendAtc({ type: 'revoke_grant', all: true });
        return;
      }
      if (target.closest('[data-perms-init-project]')) {
        this.host.requestProjectInitAndRestart();
        return;
      }
      if (target.closest('[data-perms-switch-mode]')) {
        this.setActiveSheet('mode');
        return;
      }
      if (target.closest('[data-perms-open-config]')) {
        this.setActiveSheet(null);
        this.host.postHost({ type: 'run_vscode_command', command: 'atc.openConfig' });
      }
    });

    this.dom.skillsPanel.addEventListener('click', (e) => {
      const target = e.target as HTMLElement;
      const state = this.host.getState();

      const toggleBtn = target.closest<HTMLButtonElement>('[data-skill-toggle]');
      if (toggleBtn?.dataset.skillName && toggleBtn.dataset.skillSource) {
        const enabled = toggleBtn.dataset.skillEnabled !== 'true';
        const source = toggleBtn.dataset.skillSource === 'project' ? 'project' : 'user';
        this.pendingDeleteSkillKey = null;
        this.host.sendAtc({ type: 'toggle_skill', name: toggleBtn.dataset.skillName, source, enabled });
        return;
      }

      const armBtn = target.closest<HTMLButtonElement>('[data-skill-delete-arm]');
      if (armBtn?.dataset.skillDeleteArm) {
        this.pendingDeleteSkillKey = armBtn.dataset.skillDeleteArm;
        if (state) {
          this.renderSkillsSheet(state);
        }
        return;
      }

      if (target.closest('[data-skill-delete-cancel]')) {
        this.pendingDeleteSkillKey = null;
        if (state) {
          this.renderSkillsSheet(state);
        }
        return;
      }

      const confirmBtn = target.closest<HTMLButtonElement>('[data-skill-delete-confirm]');
      if (confirmBtn?.dataset.skillName && confirmBtn.dataset.skillSource) {
        const source = confirmBtn.dataset.skillSource === 'project' ? 'project' : 'user';
        this.pendingDeleteSkillKey = null;
        this.host.sendAtc({ type: 'delete_skill', name: confirmBtn.dataset.skillName, source });
        return;
      }

      const runBtn = target.closest<HTMLButtonElement>('[data-skill-run]');
      if (runBtn?.dataset.skillRun) {
        this.setActiveSheet(null);
        this.host.fillComposerCommand(`${runBtn.dataset.skillRun} `);
        return;
      }

      const openFileBtn = target.closest<HTMLButtonElement>('[data-skill-open-file]');
      if (openFileBtn?.dataset.skillOpenFile) {
        this.host.postHost({ type: 'open_file', path: openFileBtn.dataset.skillOpenFile });
        return;
      }

      if (target.closest('[data-skills-refresh]')) {
        this.host.sendAtc({ type: 'get_state' });
      }
    });

    this.dom.bgBody.addEventListener('click', (e) => {
      const target = e.target as HTMLElement;
      const killBtn = target.closest<HTMLButtonElement>('[data-kill-proc]');
      if (killBtn?.dataset.killProc) {
        this.host.sendAtc({ type: 'kill_process', target: killBtn.dataset.killProc });
        return;
      }
      const stopMonBtn = target.closest<HTMLButtonElement>('[data-stop-mon]');
      if (stopMonBtn?.dataset.stopMon) {
        this.host.sendAtc({ type: 'stop_monitor', target: stopMonBtn.dataset.stopMon });
      }
    });
  }
}
