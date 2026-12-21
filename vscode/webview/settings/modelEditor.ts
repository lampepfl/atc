import { ConfigScope, StateEvent } from '../../src/protocol';
import { escapeHtml } from '../highlight';
import { DEFAULT_EFFORTS, ModelEditState, renderScopeGroupHtml, unavailableBadge } from './types';

export function renderModelsTabListHtml(state: StateEvent, filter: string): string {
  const q = filter.trim().toLowerCase();
  const filtered = state.models.filter((m) => {
    if (!q) {
      return true;
    }
    return (
      m.ref.toLowerCase().includes(q) ||
      m.modelId.toLowerCase().includes(q) ||
      (m.displayName ?? '').toLowerCase().includes(q)
    );
  });

  if (filtered.length === 0) {
    return '<div class="empty-hint">No matching models.</div>';
  }
  return filtered
    .slice(0, 60)
    .map((m) => {
      const isActive = m.ref === state.model.ref;
      const label = m.displayName ?? m.alias;
      const meta: string[] = [m.provider];
      if (m.reasoning) {
        meta.push(m.reasoning);
      }
      if (m.contextWindow) {
        meta.push(m.contextWindow);
      }
      return `<div class="model-tab-row${isActive ? ' is-active' : ''}">
        <button type="button" class="picker-row${isActive ? ' is-active' : ''}" data-models-tab-pick="${escapeHtml(m.ref)}">
          <span class="picker-row-main">
            <span class="picker-check">${isActive ? '✓' : ''}</span>
            <span class="picker-label">${escapeHtml(label)}</span>
            <span class="picker-sub">${escapeHtml(meta.join(' · '))}</span>
          </span>
          ${unavailableBadge(m.unavailableReason)}
        </button>
        <button type="button" class="code-action-btn" data-models-tab-edit="${escapeHtml(m.ref)}"
          data-tip="Configure model defaults"
          data-tip-sub="Edit display name, default effort, context window, or web search">Edit</button>
      </div>`;
    })
    .join('');
}

export function renderModelsTabHtml(params: {
  state: StateEvent;
  effortScope: ConfigScope;
  filter: string;
  editingModel?: ModelEditState;
  reasoningEfforts?: readonly string[];
}): string {
  const { state, effortScope, filter, editingModel, reasoningEfforts } = params;

  if (editingModel) {
    return renderModelEditorHtml(editingModel, '← Models', 'data-model-edit-cancel', reasoningEfforts);
  }

  const efforts = state.model.efforts;
  const effortStrip =
    efforts.length > 0
      ? `<div class="effort-pill-grid">
          ${efforts
            .map(
              (e) =>
                `<button type="button" class="effort-pill${e === state.model.effort ? ' active' : ''}" data-models-tab-effort="${escapeHtml(e)}">${escapeHtml(e)}</button>`
            )
            .join('')}
        </div>`
      : '<span class="config-key-tag">No effort levels for this model</span>';

  return `
    <div class="scope-bar-row">
      <span class="config-key-tag">Save model &amp; effort to</span>
      ${renderScopeGroupHtml(effortScope, 'effort-scope', state.projectConfigExists)}
    </div>
    <div class="active-model-box">
      <div class="config-row">
        <div class="config-row-label">
          <span class="config-title">${escapeHtml(state.model.displayName ?? state.model.label)}</span>
          <span class="config-key-tag">${escapeHtml(state.model.ref)}</span>
        </div>
        ${unavailableBadge(state.model.unavailableReason) || '<span class="status-pill is-ok">active</span>'}
      </div>
      ${effortStrip}
    </div>
    <input type="text" class="sheet-search-input" data-models-tab-search value="${escapeHtml(filter)}"
      placeholder="Filter ${state.models.length} models…" />
    <div class="picker-list is-compact">
      ${renderModelsTabListHtml(state, filter)}
    </div>
  `;
}

export function renderModelEditorHtml(
  m: ModelEditState,
  backLabel: string,
  backAttr: string,
  reasoningEfforts?: readonly string[]
): string {
  const baseEfforts =
    m.efforts && m.efforts.length > 0
      ? m.efforts.includes('default')
        ? m.efforts
        : [...m.efforts, 'default']
      : reasoningEfforts && reasoningEfforts.length > 0
        ? reasoningEfforts.includes('default')
          ? reasoningEfforts
          : [...reasoningEfforts, 'default']
        : DEFAULT_EFFORTS;
  const effortList = m.reasoning && !baseEfforts.includes(m.reasoning) ? [m.reasoning, ...baseEfforts] : baseEfforts;
  const effortOptions = effortList
    .map(
      (e) =>
        `<option value="${escapeHtml(e)}"${m.reasoning === e ? ' selected' : ''}>${e === 'default' ? 'default (provider default)' : escapeHtml(e)}</option>`
    )
    .join('');

  const errHtml = m.saveError ? `<div class="inline-error-box">${escapeHtml(m.saveError)}</div>` : '';

  return `
    <div class="wiz-subhead">
      <button type="button" class="text-link-btn" ${backAttr}>${escapeHtml(backLabel)}</button>
      <span class="wiz-subhead-title">${m.isNew ? `New Model (${escapeHtml(m.provider)})` : escapeHtml(`${m.provider}/${m.alias}`)}</span>
    </div>
    ${errHtml}
    ${
      m.isNew
        ? `<label class="field-group">
            <span class="field-label">Alias</span>
            <input type="text" class="field-input" id="me-alias" value="${escapeHtml(m.alias)}" placeholder="e.g. coder" />
          </label>`
        : ''
    }
    <label class="field-group">
      <span class="field-label">Model ID <span class="field-opt">(sent to provider)</span></span>
      <input type="text" class="field-input" id="me-modelId" value="${escapeHtml(m.modelId)}" placeholder="e.g. claude-sonnet-4-5" />
    </label>
    <label class="field-group">
      <span class="field-label">Display name <span class="field-opt">(optional)</span></span>
      <input type="text" class="field-input" id="me-displayName" value="${escapeHtml(m.displayName)}" placeholder="Friendly name in UI" />
    </label>
    <div class="field-row-2">
      <label class="field-group">
        <span class="field-label">Default effort</span>
        <select class="field-select" id="me-reasoning">${effortOptions}</select>
      </label>
      <label class="field-group">
        <span class="field-label">Context window</span>
        <input type="text" class="field-input" id="me-contextWindow" value="${escapeHtml(m.contextWindow)}" placeholder="e.g. 200k or 1m" />
      </label>
    </div>
    <div class="field-row-2">
      <label class="field-group">
        <span class="field-label">Web search</span>
        <select class="field-select" id="me-webSearch">
          <option value="inherit"${m.webSearch === 'inherit' ? ' selected' : ''}>Inherit default</option>
          <option value="true"${m.webSearch === 'true' ? ' selected' : ''}>Enabled</option>
          <option value="false"${m.webSearch === 'false' ? ' selected' : ''}>Disabled</option>
        </select>
      </label>
      <label class="field-group">
        <span class="field-label">Enabled</span>
        <select class="field-select" id="me-enabled">
          <option value="true"${m.enabled ? ' selected' : ''}>Visible in picker</option>
          <option value="false"${!m.enabled ? ' selected' : ''}>Hidden</option>
        </select>
      </label>
    </div>
    <button type="button" class="btn btn-primary btn-xs" data-model-edit-save${m.saving ? ' disabled' : ''}>
      ${m.saving ? '<span class="spinner"></span> Saving…' : 'Save Model'}
    </button>
  `;
}
