import { projectSettingsTarget } from '../../src/format';
import { ConfigScope, SettingSpecInfo, StateEvent } from '../../src/protocol';
import { escapeHtml } from '../highlight';
import { renderScopeGroupHtml, resolveConfigSpecs } from './types';

export function renderGeneralTabHtml(params: {
  state: StateEvent;
  configScope: ConfigScope;
  connectionInfo: { status: string; launchInfo: string };
  settingSpecs?: SettingSpecInfo[];
}): { bodyHtml: string; footerHtml: string } {
  const { state, configScope, connectionInfo, settingSpecs } = params;
  const vals = state.settings ?? {};
  const specs = resolveConfigSpecs(state.settingSpecs ?? settingSpecs);

  const rows: string[] = [
    `<div class="scope-bar-row">
      <span class="config-key-tag">Save edits to</span>
      ${renderScopeGroupHtml(configScope, 'cfg-scope', state)}
    </div>`,
  ];

  for (const spec of specs) {
    const cur = vals[spec.key] ?? '';
    if (spec.kind === 'toggle') {
      const isOn = cur === 'true';
      rows.push(
        `<div class="config-row" data-tip="${escapeHtml(spec.label)} (${escapeHtml(spec.key)})" data-tip-sub="${escapeHtml(spec.help)}">
          <div class="config-row-label">
            <span class="config-title">${escapeHtml(spec.label)}</span>
            <span class="config-key-tag">${escapeHtml(spec.key)}</span>
          </div>
          <button type="button" class="config-toggle${isOn ? ' is-on' : ''}" role="switch" aria-checked="${isOn}"
            aria-label="Toggle ${escapeHtml(spec.label)}"
            data-config-toggle="${escapeHtml(spec.key)}" data-current="${isOn ? 'true' : 'false'}"
            data-tip="Toggle ${escapeHtml(spec.key)} (${configScope})"
            data-tip-sub="${escapeHtml(spec.help)}"></button>
        </div>`
      );
    } else {
      const needsScope = spec.key === 'startup' && configScope === 'session';
      const hint = needsScope
        ? (projectSettingsTarget(state) ? 'Choose Project or Global above' : 'Choose Global above')
        : spec.key;
      const choices = spec.choices ?? [];
      const allChoices = cur && !choices.includes(cur) ? [cur, ...choices] : choices;
      const optionsHtml = allChoices
        .map((c) => `<option value="${escapeHtml(c)}"${c === cur ? ' selected' : ''}>${escapeHtml(c)}</option>`)
        .join('');
      rows.push(
        `<div class="config-row" data-tip="${escapeHtml(spec.label)} (${escapeHtml(spec.key)})" data-tip-sub="${escapeHtml(spec.help)}">
          <div class="config-row-label${needsScope ? ' config-scope-hint' : ''}">
            <span class="config-title">${escapeHtml(spec.label)}</span>
            <span class="config-key-tag">${escapeHtml(hint)}</span>
          </div>
          <select class="config-select" data-config-select="${escapeHtml(spec.key)}"${needsScope ? ' disabled' : ''}
            aria-label="${escapeHtml(spec.label)}"
            data-tip="Set ${escapeHtml(spec.key)} (${configScope})"
            data-tip-sub="${escapeHtml(spec.help)}">${optionsHtml}</select>
        </div>`
      );
    }
  }

  const classifiedLabel = state.classifiedModel ? state.classifiedModel.ref : 'Disabled';
  const grantsCount = state.sessionGrants.length;
  const permsSummary =
    grantsCount > 0 ? `${state.mode} · ${grantsCount} grant${grantsCount === 1 ? '' : 's'}` : state.mode;
  rows.push('<hr class="config-divider" />');
  rows.push(
    `<div class="config-row" data-tip="Permissions & session grants (/perms)" data-tip-sub="Inspect file, memory, command, network rules and revoke temporary session grants">
      <div class="config-row-label">
        <span class="config-title">Permissions</span>
        <span class="config-key-tag">${escapeHtml(permsSummary)}</span>
      </div>
      <button type="button" class="code-action-btn" data-cfg-action="permissions">Inspect…</button>
    </div>`
  );
  rows.push(
    `<div class="config-row" data-tip="Classified model (/classifiedmodel)" data-tip-sub="Isolated trusted model allowed to receive Classified data">
      <div class="config-row-label">
        <span class="config-title">Classified model</span>
        <span class="config-key-tag">${escapeHtml(classifiedLabel)}</span>
      </div>
      <button type="button" class="code-action-btn" data-cfg-action="classified">Change…</button>
    </div>`
  );

  if (state.sandboxConfig || (state.configLayers && state.configLayers.length > 0)) {
    const metaLines: string[] = [];
    if (state.sandboxConfig) {
      const sc = state.sandboxConfig;
      const timeout = sc.executionTimeoutMs !== null ? `${Math.round(sc.executionTimeoutMs / 1000)}s` : 'none';
      metaLines.push(
        `safeMode=${sc.safeMode} · gitignore=${sc.respectGitignore} · maxCalls=${sc.maxToolCalls} · timeout=${timeout}`
      );
    }
    if (state.configLayers && state.configLayers.length > 0) {
      metaLines.push(`layers: ${state.configLayers.join(' ← ')}`);
    }
    if (connectionInfo.launchInfo) {
      metaLines.push(`backend: ${connectionInfo.status} (${connectionInfo.launchInfo})`);
    }
    rows.push(`<div class="config-meta-box">${metaLines.map((l) => `<div>${escapeHtml(l)}</div>`).join('')}</div>`);
  }

  return {
    bodyHtml: rows.join(''),
    footerHtml: `
      <button type="button" class="btn btn-secondary btn-xs" data-cfg-action="open-file"
        data-tip="Open .atc/config.json or ~/.atc/config.json in the editor">Open config.json</button>
      <button type="button" class="btn btn-secondary btn-xs" data-cfg-action="show-full"
        data-tip="Print full merged config & layers (/config show)">Show Full Config</button>
    `,
  };
}
