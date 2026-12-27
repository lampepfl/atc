import { ProviderSummary, StateEvent } from '../../src/protocol';
import { escapeHtml } from '../highlight';
import { renderModelEditorHtml } from './modelEditor';
import {
  ChatGptOAuthState,
  ModelEditState,
  ProviderDetailState,
  providerStatusBadge,
  renderChatGptOAuthBox,
  unavailableBadge,
} from './types';

/** The list refreshes every enabled provider. A detail view refreshes its saved endpoint only. */
export function renderProviderFooterHtml(state: StateEvent, provider?: string): string {
  const refresh = state.modelRefresh;
  const available = state.providers?.some((p) => (!provider || p.name === provider) && p.canRefresh);
  const disabled = !available || state.busy || refresh?.running;
  const label = refresh?.running ? 'Refreshing…' : provider ? 'Refresh Models' : 'Refresh All Models';
  const hint = !available
    ? 'No enabled providers with available credentials'
    : provider ? 'Fetch models using the saved provider settings' : 'Fetch model lists and details from all enabled providers';
  const status = refresh
    ? `<div class="status-banner model-refresh-status${refresh.running ? '' : refresh.warning ? ' is-warn' : ' is-ok'}"
           role="status">${escapeHtml(refresh.message)}</div>`
    : '';
  return `${status}
    <button type="button" class="btn btn-secondary btn-xs" data-prov-refresh="${escapeHtml(provider ?? '')}"
      title="${hint}" ${disabled ? 'disabled' : ''}>${label}</button>
    ${provider ? '' : '<button type="button" class="btn btn-primary btn-xs" data-prov-start-add>+ Add Provider</button>'}`;
}

export function renderProvidersListHtml(providers: ProviderSummary[]): string {
  const listHtml =
    providers.length > 0
      ? providers
          .map((p) => {
            const badge = providerStatusBadge(p);
            return `<div class="prov-row">
              <button type="button" class="prov-row-main" data-prov-open="${escapeHtml(p.name)}"
                data-tip="Configure ${escapeHtml(p.name)}"
                data-tip-sub="${escapeHtml(p.url ?? p.canonicalApi)} · click to edit key, URL, or models">
                <div class="prov-row-top">
                  <span class="prov-name">${escapeHtml(p.name)}</span>
                  <span class="status-pill ${badge.cls}">${escapeHtml(badge.text)}</span>
                </div>
                <div class="prov-row-sub">${escapeHtml(p.canonicalApi)} · ${escapeHtml(p.unavailableReason ?? p.offeredSummary)}</div>
              </button>
              <div class="prov-row-right">
                <button type="button" class="config-toggle${p.enabled ? ' is-on' : ''}" role="switch" aria-checked="${p.enabled}"
                  aria-label="Enable ${escapeHtml(p.name)}"
                  data-prov-toggle="${escapeHtml(p.name)}" data-enabled="${p.enabled ? 'true' : 'false'}"
                  data-tip="${p.enabled ? 'Disable' : 'Enable'} ${escapeHtml(p.name)}"
                  data-tip-sub="${p.inUse && p.enabled ? 'In use by active model — switch model first' : 'Toggles whether this provider is offered'}"></button>
                <button type="button" class="sheet-close-btn" data-prov-open="${escapeHtml(p.name)}" aria-label="Configure ${escapeHtml(p.name)}">›</button>
              </div>
            </div>`;
          })
          .join('')
      : '<div class="empty-hint">No providers configured yet. Add one below to connect ATC.</div>';
  return `<div class="prov-list">${listHtml}</div>`;
}

export function renderShortlistItemsHtml(detail: ProviderDetailState): string {
  const q = detail.filter.trim().toLowerCase();
  const filtered = detail.choices.filter((c) => {
    if (!q) {
      return true;
    }
    return (
      c.alias.toLowerCase().includes(q) ||
      c.modelId.toLowerCase().includes(q) ||
      (c.displayName ?? '').toLowerCase().includes(q)
    );
  });

  if (filtered.length === 0) {
    return '<div class="empty-hint">No matching models.</div>';
  }
  return filtered
    .slice(0, 80)
    .map((c) => {
      const checked = detail.selectedIds.has(c.id);
      return `<label class="check-row${c.inUse ? ' is-locked' : ''}">
        <input type="checkbox" data-shortlist-id="${escapeHtml(c.id)}"${checked ? ' checked' : ''}${c.inUse ? ' disabled' : ''} />
        <span class="picker-row-main">
          <span class="picker-label">${escapeHtml(c.displayName ?? c.alias)}</span>
          ${c.displayName && c.displayName !== c.modelId ? `<span class="picker-sub">${escapeHtml(c.modelId)}</span>` : ''}
        </span>
        ${unavailableBadge(c.unavailableReason)}
        ${c.inUse ? '<span class="status-pill is-ok">in use</span>' : ''}
      </label>`;
    })
    .join('');
}

/** Remove button, or its confirmation naming the config files that would change. */
function renderRemoveProviderHtml(p: ProviderSummary, confirming: boolean): string {
  if (!p.configFiles?.length) {
    return '';
  }
  if (!confirming || p.inUse) {
    const hint = p.inUse ? 'In use by an active or configured model. Switch models first.' : 'Delete this provider from the config';
    return `<hr class="config-divider" />
      <button type="button" class="btn btn-danger btn-xs" data-prov-remove title="${hint}"
        ${p.inUse ? 'disabled' : ''}>Remove Provider</button>`;
  }
  const count = p.models.length;
  const models = count > 0 ? ` and its ${count} model ${count === 1 ? 'entry' : 'entries'}` : '';
  const keys = p.keyVariable ? ' Keys saved in keys.properties are kept.' : '';
  return `<hr class="config-divider" />
    <div class="status-banner is-warn" role="alert">Remove ${escapeHtml(p.name + models)} from ${escapeHtml(p.configFiles.join(' and '))}?${keys}</div>
    <div class="action-grid">
      <button type="button" class="btn btn-danger btn-xs" data-prov-remove-confirm>Remove</button>
      <button type="button" class="btn btn-secondary btn-xs" data-prov-remove-cancel>Cancel</button>
    </div>`;
}

export function renderProviderDetailHtml(params: {
  provider: ProviderSummary;
  detail: ProviderDetailState;
  oauth: ChatGptOAuthState;
  editingModel?: ModelEditState;
  reasoningEfforts?: readonly string[];
}): string {
  const { provider: p, detail, oauth, editingModel, reasoningEfforts } = params;

  if (detail.subview === 'shortlist') {
    const content = detail.probing
      ? '<div class="oauth-status"><span class="spinner"></span> Fetching models from provider…</div>'
      : detail.probeError
        ? `<div class="inline-error-box">${escapeHtml(detail.probeError)}</div>`
        : `<input type="text" class="sheet-search-input" data-shortlist-filter value="${escapeHtml(detail.filter)}"
              placeholder="Filter ${detail.choices.length} models…" />
           <div class="picker-list is-compact">
             ${renderShortlistItemsHtml(detail)}
           </div>
           <div class="action-grid">
             <button type="button" class="btn btn-primary btn-xs" data-shortlist-save>Save Shortlist (${detail.selectedIds.size})</button>
             <button type="button" class="btn btn-secondary btn-xs" data-prov-subview="main">Cancel</button>
           </div>`;

    return `
      <div class="wiz-subhead">
        <button type="button" class="text-link-btn" data-prov-subview="main">← ${escapeHtml(p.name)}</button>
        <span class="wiz-subhead-title">Offered Models</span>
      </div>
      ${content}
    `;
  }

  if (detail.subview === 'add_model' && editingModel) {
    return renderModelEditorHtml(editingModel, `← ${p.name}`, 'data-prov-subview="main"', reasoningEfforts);
  }

  // Main provider detail view
  const badge = providerStatusBadge(p);
  let authHtml = '';
  if (p.isChatGPT) {
    authHtml = renderChatGptOAuthBox(oauth, {
      signedIn: Boolean(p.chatGPTEmail || oauth.email),
      email: p.chatGPTEmail ?? oauth.email ?? '',
      variant: 'detail',
    });
  } else if (p.canonicalApi !== 'claude-code' && p.canonicalApi !== 'antigravity' && p.canonicalApi !== 'echo') {
    const keyLink = p.keyUrl
      ? `<button type="button" class="text-link-btn" data-open-url="${escapeHtml(p.keyUrl)}">Get key ↗</button>`
      : '';
    const urlValue = detail.dirtyUrl ? detail.draftUrl : (p.url ?? '');
    authHtml = `
      <label class="field-group">
        <span class="field-label-row">
          <span class="field-label">API key ${p.keyVariable ? `<code class="inline-code">${escapeHtml(p.keyVariable)}</code>` : ''}</span>
          ${keyLink}
        </span>
        <input type="password" class="field-input" id="prov-detail-key" autocomplete="off"
          value="${escapeHtml(detail.draftApiKey)}"
          placeholder="${p.keyBound ? 'Key is set — paste to replace…' : 'Paste API key (saved to keys.properties)…'}" />
      </label>
      <label class="field-group">
        <span class="field-label">Base URL <span class="field-opt">(optional override)</span></span>
        <input type="text" class="field-input" id="prov-detail-url" value="${escapeHtml(urlValue)}"
          placeholder="Provider default URL" />
      </label>
      <button type="button" class="btn btn-primary btn-xs" data-prov-save-detail="${escapeHtml(p.name)}">Save Credentials &amp; URL</button>
    `;
  }

  const explicitRows = p.models
    .map(
      (m) => `<div class="mini-model-row">
        <span class="picker-row-main">
          <span class="picker-label">${escapeHtml(m.displayName ?? m.alias)}</span>
          ${m.reasoning ? `<span class="status-pill">${escapeHtml(m.reasoning)}</span>` : ''}
          ${!m.enabled ? '<span class="status-pill">off</span>' : unavailableBadge(m.unavailableReason)}
        </span>
        <button type="button" class="code-action-btn" data-prov-edit-model="${escapeHtml(m.alias)}">Edit</button>
      </div>`
    )
    .join('');

  return `
    <div class="wiz-subhead">
      <button type="button" class="text-link-btn" data-prov-back>← Providers</button>
      <span class="wiz-subhead-title">${escapeHtml(p.name)} <span class="status-pill ${badge.cls}">${escapeHtml(badge.text)}</span></span>
    </div>
    ${p.unavailableReason ? `<div class="status-banner is-warn">Unavailable — ${escapeHtml(p.unavailableReason)}. Check the saved settings and refresh models.</div>` : ''}
    ${authHtml}
    <hr class="config-divider" />
    <div class="field-group">
      <span class="field-label-row">
        <span class="field-label">Models (${escapeHtml(p.offeredSummary)})</span>
        <button type="button" class="text-link-btn" data-prov-add-model="${escapeHtml(p.name)}">+ Custom model</button>
      </span>
      <div class="action-grid${p.hasExplicitModels ? '' : ' single-col'}">
        <button type="button" class="btn btn-secondary btn-xs" data-prov-choose-models="${escapeHtml(p.name)}">Choose Models…</button>
        ${p.hasExplicitModels ? `<button type="button" class="btn btn-secondary btn-xs" data-prov-show-all="${escapeHtml(p.name)}">Offer All Listed</button>` : ''}
      </div>
      ${explicitRows ? `<div class="mini-model-list">${explicitRows}</div>` : ''}
    </div>
    ${renderRemoveProviderHtml(p, detail.confirmingRemove === true)}
  `;
}
