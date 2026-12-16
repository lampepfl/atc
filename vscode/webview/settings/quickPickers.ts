import { ConfigScope, ModelSpecInfo, StateEvent } from '../../src/protocol';
import { escapeHtml } from '../highlight';
import { renderScopeGroupHtml, unavailableBadge } from './types';

export function renderModelQuickListHtml(state: StateEvent, filter: string): string {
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

  const byProvider = new Map<string, ModelSpecInfo[]>();
  for (const m of filtered) {
    const list = byProvider.get(m.provider) ?? [];
    list.push(m);
    byProvider.set(m.provider, list);
  }

  const groupsHtml: string[] = [];
  for (const [prov, items] of byProvider) {
    const rowsHtml = items
      .map((m) => {
        const isActive = m.ref === state.model.ref;
        const isClassified = state.classifiedModel?.ref === m.ref;
        const label = m.displayName ?? m.alias;
        const sub = m.displayName && m.displayName !== m.modelId ? m.modelId : m.alias !== m.modelId ? m.modelId : '';
        const metaParts: string[] = [];
        if (m.contextWindow) {
          metaParts.push(m.contextWindow);
        }
        if (isClassified) {
          metaParts.push('🔒');
        }
        return `<button type="button" class="picker-row${isActive ? ' is-active' : ''}" data-pick-model="${escapeHtml(m.ref)}">
          <span class="picker-row-main">
            <span class="picker-check">${isActive ? '✓' : ''}</span>
            <span class="picker-label">${escapeHtml(label)}</span>
            ${sub ? `<span class="picker-sub">${escapeHtml(sub)}</span>` : ''}
          </span>
          ${unavailableBadge(m.unavailableReason)}
          ${metaParts.length > 0 ? `<span class="picker-meta">${escapeHtml(metaParts.join(' · '))}</span>` : ''}
        </button>`;
      })
      .join('');
    groupsHtml.push(`<div class="picker-group">
      <div class="picker-group-label">${escapeHtml(prov)}</div>
      ${rowsHtml}
    </div>`);
  }

  return groupsHtml.length > 0 ? groupsHtml.join('') : '<div class="empty-hint">No matching models.</div>';
}

export function renderModelQuickSheetHtml(state: StateEvent | undefined, filter: string): string {
  if (!state) {
    return '<div class="config-meta-box">Connect to ATC to switch models.</div>';
  }
  return `
    <input type="text" class="sheet-search-input" data-model-quick-search value="${escapeHtml(filter)}"
      placeholder="Filter ${state.models.length} model${state.models.length === 1 ? '' : 's'}…" />
    <div class="picker-list">
      ${renderModelQuickListHtml(state, filter)}
    </div>
  `;
}

export function renderEffortQuickSheetHtml(state: StateEvent | undefined, effortScope: ConfigScope): string {
  if (!state) {
    return '<div class="config-meta-box">Connect to ATC to adjust reasoning effort.</div>';
  }
  const efforts = state.model.efforts;
  if (efforts.length === 0) {
    return `
      <div class="empty-hint">${escapeHtml(state.model.ref)} does not expose reasoning effort levels.</div>
      <button type="button" class="btn btn-secondary btn-xs" data-open-tab="models">Configure model settings…</button>
    `;
  }

  const pills = efforts
    .map(
      (level) =>
        `<button type="button" class="effort-pill${level === state.model.effort ? ' active' : ''}" data-pick-effort="${escapeHtml(level)}">${escapeHtml(level)}</button>`
    )
    .join('');

  return `
    <div class="effort-model-caption">
      <span>${escapeHtml(state.model.displayName ?? state.model.label)}</span>
      <span class="config-key-tag">${escapeHtml(state.model.ref)}</span>
    </div>
    <div class="effort-pill-grid">${pills}</div>
    <div class="effort-scope-row">
      <span class="config-key-tag">Save to</span>
      ${renderScopeGroupHtml(effortScope, 'effort-scope', state.projectConfigExists)}
    </div>
  `;
}
