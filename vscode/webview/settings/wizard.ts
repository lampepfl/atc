import { ProviderPresetInfo, ProviderSummary, SetupRequiredEvent } from '../../src/protocol';
import { escapeHtml } from '../highlight';
import {
  ChatGptOAuthState,
  defaultEffortOptions,
  presetBadge,
  ProviderWizardState,
  renderChatGptOAuthBox,
} from './types';

export function renderWizardModelListHtml(w: ProviderWizardState): string {
  const scopeAttr = w.mode;
  const q = w.modelFilter.trim().toLowerCase();
  const filtered = w.models.filter((m) => {
    if (!q) {
      return true;
    }
    return m.modelId.toLowerCase().includes(q) || (m.displayName ?? '').toLowerCase().includes(q);
  });

  if (filtered.length === 0) {
    return '<div class="empty-hint">No matching models.</div>';
  }
  return filtered
    .slice(0, 60)
    .map((m) => {
      const active = m.modelId === w.selectedModelId;
      return `<button type="button" class="picker-row${active ? ' is-active' : ''}" data-wiz-select-model="${escapeHtml(m.modelId)}" data-wiz-mode="${scopeAttr}">
        <span class="picker-row-main">
          <span class="picker-check">${active ? '✓' : ''}</span>
          <span class="picker-label">${escapeHtml(m.displayName ?? m.modelId)}</span>
          ${m.displayName && m.displayName !== m.modelId ? `<span class="picker-sub">${escapeHtml(m.modelId)}</span>` : ''}
        </span>
        ${m.contextWindow ? `<span class="picker-meta">${escapeHtml(m.contextWindow)}</span>` : ''}
      </button>`;
    })
    .join('');
}

export function renderLaunchErrorHtml(launchError: string): string {
  const installCmd = 'curl -fsSL https://raw.githubusercontent.com/lampepfl/atc/refs/heads/main/atc -o atc && chmod +x atc && ./atc setup';
  return `
    <div class="onboard-shell">
      <div class="onboard-hero">
        <div class="empty-emblem" aria-hidden="true">
          <svg width="24" height="24" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
            <path d="M12 2v3" /><path d="M7.5 6.5L16.5 6.5L15 11H9L7.5 6.5Z" />
            <path d="M10 11L8.5 21H15.5L14 11" /><path d="M6 21H18" />
          </svg>
        </div>
        <div class="onboard-title">Set up ATC runtime</div>
        <p class="onboard-desc">Install the ATC CLI (JDK 21+) or point this extension to an existing <code class="inline-code">atc</code> binary or <code class="inline-code">atc.jar</code>.</p>
      </div>
      <div class="onboard-error-box">${escapeHtml(launchError)}</div>
      <div class="onboard-cmd-box">
        <code>${escapeHtml(installCmd)}</code>
        <button type="button" class="code-action-btn" data-copy-text="${encodeURIComponent(installCmd)}">Copy</button>
      </div>
      <div class="onboard-actions-col">
        <button type="button" class="btn btn-primary btn-sm" data-onboard-action="browse-bin">Select atc / atc.jar…</button>
        <div class="action-grid">
          <button type="button" class="btn btn-secondary btn-sm" data-onboard-action="open-settings">Extension Settings</button>
          <button type="button" class="btn btn-secondary btn-sm" data-onboard-action="retry-start">Retry</button>
        </div>
      </div>
    </div>
  `;
}

export function renderOnboardingShellHtml(
  setup: SetupRequiredEvent,
  wizard: ProviderWizardState,
  oauth: ChatGptOAuthState
): string {
  const title = setup.reason === 'no_model' ? 'Connect a model provider' : 'Welcome to ATC';
  const subtitle =
    setup.reason === 'no_model'
      ? setup.message ?? 'No active model is configured yet. Choose a provider to get started.'
      : 'Connect an LLM provider to start your capability-checked Scala 3 coding agent.';

  const bodyHtml = renderProviderWizardHtml(wizard, setup.presets, setup.providers, oauth, {
    showWorkspaceInit: !setup.projectConfigExists && !setup.cwdReadable,
    parentProjectConfig: setup.parentProjectConfig,
    showFirstRunFooters: true,
    canSkip: setup.canSkip,
  });

  return `
    <div class="onboard-shell">
      <div class="onboard-hero">
        <div class="empty-emblem" aria-hidden="true">
          <svg width="24" height="24" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
            <path d="M12 2v3" /><path d="M7.5 6.5L16.5 6.5L15 11H9L7.5 6.5Z" />
            <path d="M10 11L8.5 21H15.5L14 11" /><path d="M6 21H18" />
            <path d="M5.2 4.2a9 9 0 0 0 0 8.6" /><path d="M18.8 4.2a9 9 0 0 1 0 8.6" />
          </svg>
        </div>
        <div class="onboard-title">${escapeHtml(title)}</div>
        <p class="onboard-desc">${escapeHtml(subtitle)}</p>
      </div>
      ${bodyHtml}
    </div>
  `;
}

export function renderProviderWizardHtml(
  w: ProviderWizardState,
  presets: ProviderPresetInfo[],
  existingProviders: ProviderSummary[],
  oauth: ChatGptOAuthState,
  opts: { showWorkspaceInit: boolean; parentProjectConfig?: string; showFirstRunFooters: boolean; canSkip: boolean }
): string {
  const scopeAttr = w.mode;

  if (w.step === 'choose') {
    const configuredNames = new Set(existingProviders.map((p) => p.name));
    const availablePresets = w.mode === 'add' ? presets.filter((p) => !configuredNames.has(p.name)) : presets;

    const cards = availablePresets
      .map((p) => {
        const badge = presetBadge(p);
        return `<button type="button" class="provider-pick-card" data-wiz-preset="${escapeHtml(p.name)}" data-wiz-mode="${scopeAttr}">
          <span class="provider-pick-name">${escapeHtml(p.label)}</span>
          <span class="status-pill ${badge.cls}">${escapeHtml(badge.text)}</span>
        </button>`;
      })
      .join('');

    const footerLinks = opts.showFirstRunFooters
      ? `<div class="onboard-footer-links">
          <button type="button" class="text-link-btn" data-onboard-action="write-starter">Write starter config</button>
          ${opts.canSkip ? '<button type="button" class="text-link-btn" data-onboard-action="skip-setup">Skip for now</button>' : ''}
        </div>`
      : '';

    return `
      <div class="wiz-step">
        <div class="wiz-section-label">Choose a provider</div>
        <div class="provider-pick-list">
          ${cards}
          <button type="button" class="provider-pick-card is-custom" data-wiz-custom="true" data-wiz-mode="${scopeAttr}">
            <span class="provider-pick-name">+ Custom server</span>
            <span class="status-pill">Ollama · vLLM · Gateway</span>
          </button>
        </div>
        ${footerLinks}
      </div>
    `;
  }

  if (w.step === 'auth') {
    const heading = w.isCustom ? 'Custom Server' : (w.preset?.label ?? 'Provider');
    const errorHtml = w.probeError ? `<div class="inline-error-box">${escapeHtml(w.probeError)}</div>` : '';

    let formHtml = '';
    if (w.isCustom) {
      formHtml = `
        <div class="quick-fill-row">
          <button type="button" class="code-action-btn" data-wiz-quickfill="ollama" data-wiz-mode="${scopeAttr}">Ollama</button>
          <button type="button" class="code-action-btn" data-wiz-quickfill="lmstudio" data-wiz-mode="${scopeAttr}">LM Studio</button>
          <button type="button" class="code-action-btn" data-wiz-quickfill="vllm" data-wiz-mode="${scopeAttr}">vLLM</button>
        </div>
        <label class="field-group">
          <span class="field-label">Provider name</span>
          <input type="text" class="field-input" data-wiz-field="customName" data-wiz-mode="${scopeAttr}"
            value="${escapeHtml(w.customName)}" placeholder="e.g. ollama" />
        </label>
        <label class="field-group">
          <span class="field-label">Protocol</span>
          <select class="field-select" data-wiz-field="customApi" data-wiz-mode="${scopeAttr}">
            <option value="openai"${w.customApi === 'openai' ? ' selected' : ''}>OpenAI-compatible (/chat/completions)</option>
            <option value="openai-responses"${w.customApi === 'openai-responses' ? ' selected' : ''}>OpenAI Responses (/responses)</option>
            <option value="anthropic"${w.customApi === 'anthropic' ? ' selected' : ''}>Anthropic-compatible (/v1/messages)</option>
          </select>
        </label>
        <label class="field-group">
          <span class="field-label">Base URL</span>
          <input type="text" class="field-input" data-wiz-field="url" data-wiz-mode="${scopeAttr}"
            value="${escapeHtml(w.url)}" placeholder="http://localhost:11434/v1" />
        </label>
        <label class="field-group">
          <span class="field-label">API key <span class="field-opt">(optional · saved in ~/.atc/keys.properties)</span></span>
          <input type="password" class="field-input" data-wiz-field="apiKey" data-wiz-mode="${scopeAttr}"
            value="${escapeHtml(w.apiKey)}" placeholder="Leave blank if server requires no key" autocomplete="off" />
        </label>
      `;
    } else if (w.preset?.isChatGPT) {
      const signedIn = Boolean(w.preset.chatGPTEmail || oauth.email);
      const email = oauth.email || w.preset.chatGPTEmail || '';
      formHtml = renderChatGptOAuthBox(oauth, { signedIn, email, variant: 'wizard' });
    } else if (w.preset && !w.preset.requiresKey) {
      formHtml = `<p class="field-help">Connects through your locally installed &amp; signed-in <strong>${escapeHtml(w.preset.label)}</strong> CLI. No API key required.</p>`;
    } else if (w.preset) {
      const keyLink = w.preset.keyUrl
        ? `<button type="button" class="text-link-btn" data-open-url="${escapeHtml(w.preset.keyUrl)}">Get API key ↗</button>`
        : '';
      const detected = w.preset.keyBound
        ? `<div class="status-banner is-ok">Detected <code class="inline-code">${escapeHtml(w.preset.keyVariable ?? 'API key')}</code> from environment or keys.properties.</div>`
        : '';
      formHtml = `
        ${detected}
        <label class="field-group">
          <span class="field-label-row">
            <span class="field-label">${w.preset.keyBound ? 'Replace API key (optional)' : `API key (${escapeHtml(w.preset.keyVariable ?? '')})`}</span>
            ${keyLink}
          </span>
          <input type="password" class="field-input" data-wiz-field="apiKey" data-wiz-mode="${scopeAttr}"
            value="${escapeHtml(w.apiKey)}" placeholder="${w.preset.keyBound ? 'Leave blank to use detected key' : 'Paste API key…'}" autocomplete="off" />
        </label>
        <p class="field-help">Stored locally in <code class="inline-code">~/.atc/keys.properties</code> (owner-only 0600).</p>
      `;
    }

    const canContinue = !w.probing && (!w.preset?.isChatGPT || Boolean(w.preset.chatGPTEmail || oauth.email));

    return `
      <div class="wiz-step">
        <div class="wiz-subhead">
          <button type="button" class="text-link-btn" data-wiz-back="choose" data-wiz-mode="${scopeAttr}">← Providers</button>
          <span class="wiz-subhead-title">${escapeHtml(heading)}</span>
        </div>
        ${formHtml}
        ${errorHtml}
        <div class="wiz-actions">
          <button type="button" class="btn btn-primary btn-sm" data-wiz-probe data-wiz-mode="${scopeAttr}"${canContinue ? '' : ' disabled'}>
            ${w.probing ? '<span class="spinner"></span> Connecting…' : 'Connect &amp; Load Models'}
          </button>
          ${
            w.isCustom
              ? `<button type="button" class="btn btn-secondary btn-sm" data-wiz-skip-probe data-wiz-mode="${scopeAttr}"${w.probing ? ' disabled' : ''}>Enter model manually</button>`
              : ''
          }
        </div>
      </div>
    `;
  }

  // Step 3: Pick starter model, effort, and optional workspace access
  const selectedChoice = w.models.find((m) => m.modelId === w.selectedModelId);
  const effortOptions = defaultEffortOptions(selectedChoice);

  const listHtml =
    w.models.length > 0
      ? `<input type="text" class="sheet-search-input" data-wiz-field="modelFilter" data-wiz-mode="${scopeAttr}"
          value="${escapeHtml(w.modelFilter)}" placeholder="Filter ${w.models.length} models…" />
        <div class="picker-list is-compact">
          ${renderWizardModelListHtml(w)}
        </div>`
      : `<label class="field-group">
          <span class="field-label">Model ID</span>
          <input type="text" class="field-input" data-wiz-field="selectedModelId" data-wiz-mode="${scopeAttr}"
            value="${escapeHtml(w.selectedModelId)}" placeholder="e.g. qwen2.5-coder:32b" />
        </label>`;

  const effortHtml =
    effortOptions.length > 0
      ? `<div class="field-group">
          <span class="field-label">Default reasoning effort</span>
          <div class="effort-pill-grid">
            ${effortOptions
              .map(
                (e) =>
                  `<button type="button" class="effort-pill${w.selectedEffort === e ? ' active' : ''}" data-wiz-effort="${escapeHtml(e)}" data-wiz-mode="${scopeAttr}">${escapeHtml(e)}</button>`
              )
              .join('')}
          </div>
        </div>`
      : '';

  const parentWarn = opts.parentProjectConfig
    ? `<span class="checkbox-sub">Note: a parent config already exists at <code class="inline-code">${escapeHtml(opts.parentProjectConfig)}</code>; creating one here overrides it for this folder.</span>`
    : '';
  const wsHtml = opts.showWorkspaceInit
    ? `<label class="checkbox-card">
        <input type="checkbox" data-wiz-init-project data-wiz-mode="${scopeAttr}"${w.initProject ? ' checked' : ''} />
        <span>
          <strong>Initialize &amp; trust starter project config</strong>
          <span class="checkbox-sub">Creates and trusts <code class="inline-code">.atc/config.json</code> granting folder write access, read-only git commands, and documentation hosts.</span>
          ${parentWarn}
        </span>
      </label>`
    : '';

  const errorHtml = w.probeError ? `<div class="inline-error-box">${escapeHtml(w.probeError)}</div>` : '';

  return `
    <div class="wiz-step">
      <div class="wiz-subhead">
        <button type="button" class="text-link-btn" data-wiz-back="auth" data-wiz-mode="${scopeAttr}">← Back</button>
        <span class="wiz-subhead-title">Choose starter model</span>
      </div>
      ${listHtml}
      ${effortHtml}
      ${wsHtml}
      ${errorHtml}
      <button type="button" class="btn btn-primary btn-sm" data-wiz-finish data-wiz-mode="${scopeAttr}"${w.saving ? ' disabled' : ''}>
        ${w.saving ? '<span class="spinner"></span> Saving…' : w.mode === 'onboarding' ? 'Start ATC' : 'Add Provider & Switch'}
      </button>
    </div>
  `;
}
