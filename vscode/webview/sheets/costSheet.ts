import { formatCompactTokens, formatGroupedNumber } from '../../src/format';
import { StateEvent } from '../../src/protocol';
import { escapeHtml } from '../highlight';

export function renderCostSheetBodyHtml(state: StateEvent): string {
  const ctx = state.context;
  const usage = state.usage;
  const tokens = Math.max(0, ctx.tokens ?? 0);
  const windowSize = ctx.window ?? 0;
  const hasWindow = windowSize > 0;
  const ratio = hasWindow ? Math.max(0, Math.min(1, tokens / windowSize)) : 0;
  const pct = hasWindow ? Math.round(ratio * 100) : 0;
  const levelCls = hasWindow ? (pct >= 90 ? 'is-high' : pct >= 70 ? 'is-warn' : '') : '';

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

  return `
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
}

export function renderCostSheetFooterHtml(busy: boolean): string {
  return `
    <button type="button" class="btn btn-secondary btn-xs" data-cost-compact${busy ? ' disabled' : ''}
      data-tip="Compact conversation context (/compact)"
      data-tip-sub="Summarizes older turns to free context space">Compact Context</button>
    <button type="button" class="btn btn-secondary btn-xs" data-cost-model-settings
      data-tip="Open model settings"
      data-tip-sub="Configure model defaults, effort, and contextWindow">Model Settings…</button>
  `;
}
