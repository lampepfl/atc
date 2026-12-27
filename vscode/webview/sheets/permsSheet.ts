import { PolicyFileRuleInfo, PolicyMemoryRuleInfo, StateEvent } from '../../src/protocol';
import { escapeHtml } from '../highlight';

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

export function renderPermsSheetBodyHtml(state: StateEvent): string {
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
                ? `<div class="perm-deny-row"><span class="perm-deny-label">Denied:</span>${renderChips(pol.denyEnvironment, '', 'is-deny')}</div>`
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
              ? `<div class="perm-deny-row"><span class="perm-deny-label">Denied:</span>${renderChips(pol.denyCommands, '', 'is-deny')}</div>`
              : ''
          }
        </div>
        <hr class="config-divider" />
        <div class="perm-sub-section">
          <div class="perm-sub-head">
            <span class="perm-sub-title">Network Hosts</span>
            ${netModeTag}
          </div>
          ${renderChips(pol.hosts, 'Ask before contacting any host or URL')}
          ${
            pol.denyHosts.length > 0
              ? `<div class="perm-deny-row"><span class="perm-deny-label">Denied:</span>${renderChips(pol.denyHosts, '', 'is-deny')}</div>`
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

  return blocks.join('');
}

export function renderPermsSheetFooterHtml(mode: StateEvent['mode']): string {
  return `
    <button type="button" class="btn btn-secondary btn-xs" data-perms-switch-mode
      data-tip="Switch sandbox mode (${escapeHtml(mode)})"
      data-tip-sub="Change compile-time read-only / local / full capabilities">Mode: ${escapeHtml(mode)}…</button>
    <button type="button" class="btn btn-secondary btn-xs" data-perms-open-config
      data-tip="Open .atc/config.json or ~/.atc/config.json"
      data-tip-sub="Edit persistent file, memory, command, and host rules">Open config.json</button>
  `;
}
