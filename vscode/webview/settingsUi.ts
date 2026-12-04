import {
  ChatGptLoginResultEvent,
  ChatGptLoginStartedEvent,
  ClientMessage,
  ConfigScope,
  ConfiguredModelEntry,
  ModelSpecInfo,
  ProviderModelChoice,
  ProviderModelsEvent,
  ProviderPresetInfo,
  ProviderSavedEvent,
  ProviderSummary,
  SetupRequiredEvent,
  StateEvent,
  WebviewToHostMessage,
} from '../src/protocol';
import { escapeHtml } from './highlight';

export type ConfigTab = 'general' | 'providers' | 'models';

export interface SettingsUiHost {
  sendAtc(payload: ClientMessage): void;
  postHost(msg: WebviewToHostMessage): void;
  closeSheets(): void;
  openConfigTab(tab: ConfigTab): void;
  openPermissions(): void;
  getConnectionInfo(): { status: string; launchInfo: string };
}

interface ConfigFieldSpec {
  key: string;
  label: string;
  help: string;
  kind: 'toggle' | 'select';
  choices?: string[];
}

const CONFIG_SPECS: ConfigFieldSpec[] = [
  {
    key: 'predictInput',
    label: 'Predict next prompt',
    help: 'Suggest next prompt after each turn as ghost text',
    kind: 'toggle',
  },
  {
    key: 'webSearch',
    label: 'Web search',
    help: 'Enable provider web search unless model overrides',
    kind: 'toggle',
  },
  {
    key: 'apiReference',
    label: 'Sandbox API docs',
    help: 'Sandbox API reference verbosity in the system prompt',
    kind: 'select',
    choices: ['compact', 'full'],
  },
  {
    key: 'autoCompactThreshold',
    label: 'Auto-compact at',
    help: 'Context window ratio triggering auto-compaction (0 disables)',
    kind: 'select',
    choices: ['0', '0.5', '0.6', '0.7', '0.8', '0.85', '0.9', '0.95'],
  },
  {
    key: 'compactKeepRatio',
    label: 'Keep verbatim',
    help: 'Share of recent context kept verbatim when compacting',
    kind: 'select',
    choices: ['0', '0.1', '0.2', '0.25', '0.3', '0.4', '0.5'],
  },
  {
    key: 'notifications',
    label: 'Notifications',
    help: 'Turn-end and input-wait notification mode',
    kind: 'select',
    choices: ['auto', 'system', 'terminal', 'bell', 'off'],
  },
];

const ALL_EFFORTS = ['none', 'minimal', 'low', 'medium', 'high', 'xhigh', 'max', 'default'];

interface ProviderWizardState {
  mode: 'onboarding' | 'add';
  step: 'choose' | 'auth' | 'model';
  isCustom: boolean;
  preset?: ProviderPresetInfo;
  customName: string;
  customApi: 'openai' | 'anthropic';
  url: string;
  apiKey: string;
  probing: boolean;
  probeError: string;
  probeRequestId: string;
  models: ProviderModelChoice[];
  modelFilter: string;
  selectedModelId: string;
  selectedEffort: string;
  initProject: boolean;
  saving: boolean;
}

interface ProviderDetailState {
  name: string;
  subview: 'main' | 'shortlist' | 'add_model';
  probing: boolean;
  probeError: string;
  probeRequestId: string;
  choices: ProviderModelChoice[];
  selectedIds: Set<string>;
  filter: string;
  editModelAlias?: string;
}

interface ChatGptOAuthState {
  active: boolean;
  url: string;
  error: string;
  email: string;
}

interface ModelEditState {
  provider: string;
  alias: string;
  modelId: string;
  displayName: string;
  reasoning: string;
  contextWindow: string;
  webSearch: 'inherit' | 'true' | 'false';
  enabled: boolean;
  isNew: boolean;
}

let probeSeq = 0;
function nextProbeId(): string {
  probeSeq += 1;
  return `probe-${probeSeq}`;
}

function presetBadge(p: ProviderPresetInfo): { text: string; cls: string } {
  if (p.isChatGPT) {
    return p.chatGPTEmail ? { text: 'Signed in', cls: 'is-ok' } : { text: 'Browser login', cls: '' };
  }
  if (!p.requiresKey) {
    return { text: 'Local CLI', cls: '' };
  }
  return p.keyBound ? { text: 'Key ready', cls: 'is-ok' } : { text: 'API key', cls: '' };
}

function providerStatusBadge(p: ProviderSummary): { text: string; cls: string } {
  if (!p.enabled) {
    return { text: 'Off', cls: '' };
  }
  if (p.isChatGPT) {
    return p.chatGPTEmail ? { text: 'Signed in', cls: 'is-ok' } : { text: 'Sign in needed', cls: 'is-warn' };
  }
  if (p.requiresKey) {
    return p.keyBound ? { text: 'Key set', cls: 'is-ok' } : { text: 'Missing key', cls: 'is-warn' };
  }
  return { text: 'Ready', cls: 'is-ok' };
}

function defaultEffortOptions(choice?: ProviderModelChoice): string[] {
  if (!choice) {
    return [];
  }
  if (choice.efforts && choice.efforts.length > 0) {
    return [...choice.efforts, 'default'];
  }
  return [];
}

/** Manages First-Use Onboarding, Tabbed Configuration (General / Providers / Models), and Inline Model/Effort Pickers. */
export class SettingsUiController {
  private state: StateEvent | undefined;
  private setupState: SetupRequiredEvent | undefined;
  private launchError: string | undefined;

  private activeTab: ConfigTab = 'general';
  private configScope: ConfigScope = 'session';
  private effortScope: ConfigScope = 'project';
  private modelQuickFilter = '';
  private modelsTabFilter = '';

  private onboardingWizard: ProviderWizardState | undefined;
  private addProviderWizard: ProviderWizardState | undefined;
  private providerDetail: ProviderDetailState | undefined;
  private editingModel: ModelEditState | undefined;
  private oauth: ChatGptOAuthState = { active: false, url: '', error: '', email: '' };

  constructor(
    private readonly els: {
      onboardingView: HTMLElement;
      timeline: HTMLElement;
      dockWrap: HTMLElement;
      configPanel: HTMLElement;
      configBody: HTMLDivElement;
      configFooter: HTMLDivElement;
      modelBody: HTMLDivElement;
      effortBody: HTMLDivElement;
    },
    private readonly host: SettingsUiHost
  ) {
    this.wireEvents();
  }

  get isOnboardingVisible(): boolean {
    return !this.els.onboardingView.classList.contains('hidden');
  }

  get tab(): ConfigTab {
    return this.activeTab;
  }

  setState(state: StateEvent): void {
    this.state = state;
    this.setupState = undefined;
    this.launchError = undefined;
    this.onboardingWizard = undefined;
    if (!state.projectConfigExists && this.configScope === 'project') {
      this.configScope = 'session';
    }
    if (!state.projectConfigExists && this.effortScope === 'project') {
      this.effortScope = 'global';
    }
    this.syncOnboardingVisibility();
    this.renderVisibleSheets();
  }

  setSetupRequired(ev: SetupRequiredEvent): void {
    this.setupState = ev;
    this.launchError = undefined;
    if (!this.onboardingWizard) {
      // Leave project-config initialization unchecked by default so starter command and network
      // grants are only written and trusted when the user explicitly opts in.
      this.onboardingWizard = this.createEmptyWizard('onboarding', false);
    } else {
      this.onboardingWizard.saving = false;
      if (ev.projectConfigExists || ev.cwdReadable) {
        this.onboardingWizard.initProject = false;
      }
    }
    this.syncOnboardingVisibility();
    this.renderOnboarding();
  }

  setLaunchError(message: string | undefined): void {
    this.launchError = message;
    if (message && !this.state && !this.setupState) {
      this.syncOnboardingVisibility();
      this.renderOnboarding();
    } else if (!message) {
      this.syncOnboardingVisibility();
    }
  }

  setTab(tab: ConfigTab): void {
    this.activeTab = tab;
    this.providerDetail = undefined;
    this.addProviderWizard = undefined;
    this.editingModel = undefined;
    this.syncTabButtons();
    this.renderConfigSheet();
  }

  openModelEditorByRef(ref: string): boolean {
    if (!this.state) {
      return false;
    }
    const spec = this.state.models.find((m) => m.ref === ref);
    if (!spec) {
      return false;
    }
    const prov = this.state.providers?.find((p) => p.name === spec.provider);
    const entry = prov?.models.find((e) => e.alias === spec.alias);
    this.activeTab = 'models';
    this.providerDetail = undefined;
    this.addProviderWizard = undefined;
    this.editingModel = {
      provider: spec.provider,
      alias: spec.alias,
      modelId: entry?.modelId ?? spec.modelId,
      displayName: entry?.displayName ?? spec.displayName ?? '',
      reasoning: entry?.reasoning ?? spec.reasoning ?? 'default',
      contextWindow: entry?.contextWindow ?? spec.contextWindow ?? '',
      webSearch:
        entry?.webSearch === undefined
          ? spec.webSearch === undefined
            ? 'inherit'
            : spec.webSearch
              ? 'true'
              : 'false'
          : entry.webSearch
            ? 'true'
            : 'false',
      enabled: entry?.enabled ?? true,
      isNew: false,
    };
    this.syncTabButtons();
    this.renderConfigSheet();
    return true;
  }

  handleProviderModels(ev: ProviderModelsEvent): void {
    const matchWizard = (w?: ProviderWizardState): boolean => {
      if (!w || w.probeRequestId !== ev.requestId) {
        return false;
      }
      w.probing = false;
      if (ev.ok) {
        w.probeError = '';
        w.models = ev.choices;
        w.modelFilter = '';
        const first = ev.choices[0];
        w.selectedModelId = first ? first.modelId : '';
        w.selectedEffort = first?.reasoning ?? 'default';
        w.step = 'model';
      } else {
        w.probeError = ev.error ?? `Could not connect to ${ev.provider}.`;
      }
      return true;
    };

    if (matchWizard(this.onboardingWizard)) {
      this.renderOnboarding();
      return;
    }
    if (matchWizard(this.addProviderWizard)) {
      this.renderConfigSheet();
      return;
    }
    if (this.providerDetail && this.providerDetail.probeRequestId === ev.requestId) {
      this.providerDetail.probing = false;
      if (ev.ok) {
        this.providerDetail.probeError = '';
        this.providerDetail.choices = ev.choices;
        this.providerDetail.selectedIds = new Set(ev.choices.filter((c) => c.enabled || c.inUse).map((c) => c.id));
      } else {
        this.providerDetail.probeError = ev.error ?? `Could not fetch models for ${ev.provider}.`;
      }
      this.renderConfigSheet();
    }
  }

  handleProviderSaved(_ev: ProviderSavedEvent): void {
    if (this.onboardingWizard) {
      this.onboardingWizard.saving = false;
    }
    if (this.addProviderWizard) {
      this.addProviderWizard = undefined;
      this.renderConfigSheet();
    }
    if (this.providerDetail && this.providerDetail.subview === 'main') {
      this.renderConfigSheet();
    }
  }

  handleServerError(message: string): void {
    if (this.onboardingWizard) {
      this.onboardingWizard.saving = false;
      this.onboardingWizard.probing = false;
      this.onboardingWizard.probeError = message;
      this.renderOnboarding();
    } else if (this.addProviderWizard) {
      this.addProviderWizard.saving = false;
      this.addProviderWizard.probing = false;
      this.addProviderWizard.probeError = message;
      this.renderConfigSheet();
    }
  }

  handleChatGptStarted(ev: ChatGptLoginStartedEvent): void {
    this.oauth = { active: true, url: ev.url, error: '', email: '' };
    this.rerenderActiveViews();
  }

  handleChatGptResult(ev: ChatGptLoginResultEvent): void {
    if (ev.ok) {
      this.oauth = { active: false, url: '', error: '', email: ev.email ?? 'signed in' };
      const activeWizard = this.onboardingWizard ?? this.addProviderWizard;
      if (activeWizard && activeWizard.preset?.isChatGPT && activeWizard.step === 'auth') {
        this.triggerWizardProbe(activeWizard);
      }
    } else {
      this.oauth = { ...this.oauth, error: ev.error ?? 'ChatGPT sign-in failed.' };
    }
    this.rerenderActiveViews();
  }

  renderConfigSheet(): void {
    this.syncTabButtons();
    if (!this.state) {
      this.els.configBody.innerHTML =
        '<div class="config-meta-box">Waiting for ATC session… You can still open config.json below.</div>';
      this.els.configFooter.innerHTML = `<button type="button" class="btn btn-secondary btn-xs" data-cfg-action="open-file">Open config.json</button>`;
      this.els.configFooter.classList.remove('hidden');
      this.els.configFooter.classList.add('is-single');
      return;
    }

    if (this.activeTab === 'general') {
      this.renderGeneralTab(this.state);
    } else if (this.activeTab === 'providers') {
      this.renderProvidersTab(this.state);
    } else {
      this.renderModelsTab(this.state);
    }
  }

  renderModelQuickSheet(): void {
    const state = this.state;
    if (!state) {
      this.els.modelBody.innerHTML = '<div class="config-meta-box">Connect to ATC to switch models.</div>';
      return;
    }
    const q = this.modelQuickFilter.trim().toLowerCase();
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
            ${metaParts.length > 0 ? `<span class="picker-meta">${escapeHtml(metaParts.join(' · '))}</span>` : ''}
          </button>`;
        })
        .join('');
      groupsHtml.push(`<div class="picker-group">
        <div class="picker-group-label">${escapeHtml(prov)}</div>
        ${rowsHtml}
      </div>`);
    }

    this.els.modelBody.innerHTML = `
      <input type="text" class="sheet-search-input" data-model-quick-search value="${escapeHtml(this.modelQuickFilter)}"
        placeholder="Filter ${state.models.length} model${state.models.length === 1 ? '' : 's'}…" />
      <div class="picker-list">
        ${groupsHtml.length > 0 ? groupsHtml.join('') : '<div class="empty-hint">No matching models.</div>'}
      </div>
    `;
  }

  renderEffortQuickSheet(): void {
    const state = this.state;
    if (!state) {
      this.els.effortBody.innerHTML = '<div class="config-meta-box">Connect to ATC to adjust reasoning effort.</div>';
      return;
    }
    const efforts = state.model.efforts;
    if (efforts.length === 0) {
      this.els.effortBody.innerHTML = `
        <div class="empty-hint">${escapeHtml(state.model.ref)} does not expose reasoning effort levels.</div>
        <button type="button" class="btn btn-secondary btn-xs" data-open-tab="models">Configure model settings…</button>
      `;
      return;
    }

    const pills = efforts
      .map(
        (level) =>
          `<button type="button" class="effort-pill${level === state.model.effort ? ' active' : ''}" data-pick-effort="${escapeHtml(level)}">${escapeHtml(level)}</button>`
      )
      .join('');

    this.els.effortBody.innerHTML = `
      <div class="effort-model-caption">
        <span>${escapeHtml(state.model.displayName ?? state.model.label)}</span>
        <span class="config-key-tag">${escapeHtml(state.model.ref)}</span>
      </div>
      <div class="effort-pill-grid">${pills}</div>
      <div class="effort-scope-row">
        <span class="config-key-tag">Save to</span>
        ${this.renderScopeGroupHtml(this.effortScope, 'effort-scope', state.projectConfigExists)}
      </div>
    `;
  }

  // ── Internal Rendering ──────────────────────────────────────────

  private createEmptyWizard(mode: 'onboarding' | 'add', initProject: boolean): ProviderWizardState {
    return {
      mode,
      step: 'choose',
      isCustom: false,
      customName: 'ollama',
      customApi: 'openai',
      url: 'http://localhost:11434/v1',
      apiKey: '',
      probing: false,
      probeError: '',
      probeRequestId: '',
      models: [],
      modelFilter: '',
      selectedModelId: '',
      selectedEffort: 'default',
      initProject,
      saving: false,
    };
  }

  private syncOnboardingVisibility(): void {
    const show = Boolean(this.setupState || (!this.state && this.launchError));
    this.els.onboardingView.classList.toggle('hidden', !show);
    this.els.timeline.classList.toggle('hidden', show);
    this.els.dockWrap.classList.toggle('hidden', show);
  }

  private syncTabButtons(): void {
    for (const btn of Array.from(this.els.configPanel.querySelectorAll<HTMLButtonElement>('[data-config-tab]'))) {
      btn.classList.toggle('active', btn.dataset.configTab === this.activeTab);
    }
  }

  private renderVisibleSheets(): void {
    if (!this.els.configPanel.classList.contains('hidden')) {
      this.renderConfigSheet();
    }
    if (!document.getElementById('model-panel')?.classList.contains('hidden')) {
      this.renderModelQuickSheet();
    }
    if (!document.getElementById('effort-panel')?.classList.contains('hidden')) {
      this.renderEffortQuickSheet();
    }
  }

  private rerenderActiveViews(): void {
    if (this.setupState) {
      this.renderOnboarding();
    } else {
      this.renderVisibleSheets();
    }
  }

  private renderScopeGroupHtml(active: ConfigScope, attrName: string, projectExists: boolean): string {
    return `<div class="config-scope-group" role="radiogroup">
      <button type="button" class="scope-btn${active === 'session' ? ' active' : ''}" data-${attrName}="session"
        data-tip="Apply to this session only" data-tip-sub="Resets when ATC restarts">Session</button>
      <button type="button" class="scope-btn${active === 'project' ? ' active' : ''}" data-${attrName}="project"${projectExists ? '' : ' disabled'}
        data-tip="Save to .atc/config.json" data-tip-sub="${projectExists ? 'Persists for this workspace' : 'No .atc/config.json in this workspace'}">Project</button>
      <button type="button" class="scope-btn${active === 'global' ? ' active' : ''}" data-${attrName}="global"
        data-tip="Save to ~/.atc/config.json" data-tip-sub="Default across all workspaces">Global</button>
    </div>`;
  }

  // ── First-Use Onboarding Views ──────────────────────────────────

  private renderOnboarding(): void {
    if (!this.setupState && this.launchError) {
      const installCmd = 'curl -fsSL https://lampepfl.github.io/atc/install.sh | sh';
      this.els.onboardingView.innerHTML = `
        <div class="onboard-shell">
          <div class="onboard-hero">
            <div class="empty-emblem" aria-hidden="true">
              <svg width="24" height="24" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
                <path d="M12 2v3" /><path d="M7.5 6.5L16.5 6.5L15 11H9L7.5 6.5Z" />
                <path d="M10 11L8.5 21H15.5L14 11" /><path d="M6 21H18" />
              </svg>
            </div>
            <div class="onboard-title">Set up ATC runtime</div>
            <p class="onboard-desc">Install the ATC CLI (JDK 17+) or point this extension to an existing <code class="inline-code">atc</code> binary or <code class="inline-code">atc.jar</code>.</p>
          </div>
          <div class="onboard-error-box">${escapeHtml(this.launchError)}</div>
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
      return;
    }

    const setup = this.setupState;
    const wizard = this.onboardingWizard;
    if (!setup || !wizard) {
      return;
    }

    const title = setup.reason === 'no_model' ? 'Connect a model provider' : 'Welcome to ATC';
    const subtitle =
      setup.reason === 'no_model'
        ? setup.message ?? 'No active model is configured yet. Choose a provider to get started.'
        : 'Connect an LLM provider to start your capability-checked Scala 3 coding agent.';

    const bodyHtml = this.renderProviderWizardHtml(wizard, setup.presets, setup.providers, {
      showWorkspaceInit: !setup.projectConfigExists && !setup.cwdReadable,
      parentProjectConfig: setup.parentProjectConfig,
      showFirstRunFooters: true,
      canSkip: setup.canSkip,
    });

    this.els.onboardingView.innerHTML = `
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

  private renderProviderWizardHtml(
    w: ProviderWizardState,
    presets: ProviderPresetInfo[],
    existingProviders: ProviderSummary[],
    opts: { showWorkspaceInit: boolean; parentProjectConfig?: string; showFirstRunFooters: boolean; canSkip: boolean }
  ): string {
    const scopeAttr = w.mode;

    if (w.step === 'choose') {
      const configuredNames = new Set(existingProviders.map((p) => p.name));
      const availablePresets =
        w.mode === 'add' ? presets.filter((p) => !configuredNames.has(p.name)) : presets;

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
        const signedIn = Boolean(w.preset.chatGPTEmail || this.oauth.email);
        const email = this.oauth.email || w.preset.chatGPTEmail || '';
        const oauthBlock = this.oauth.active
          ? `<div class="oauth-box">
              <div class="oauth-status"><span class="spinner"></span> Waiting for browser sign-in…</div>
              <button type="button" class="text-link-btn" data-open-url="${escapeHtml(this.oauth.url)}">Open sign-in link again ↗</button>
              <div class="oauth-paste-row">
                <input type="text" class="field-input" id="oauth-paste-input" placeholder="Paste callback URL if localhost didn't load…" />
                <button type="button" class="btn btn-secondary btn-xs" data-oauth-paste>Submit</button>
              </div>
              <button type="button" class="text-link-btn" data-oauth-cancel>Cancel sign-in</button>
            </div>`
          : signedIn
            ? `<div class="status-banner is-ok">Signed in to ChatGPT${email && email !== 'signed in' ? ` (${escapeHtml(email)})` : ''}.</div>`
            : `<p class="field-help">Sign in with your ChatGPT plan in the browser. Tokens are stored locally in <code class="inline-code">~/.atc/chatgpt-auth.json</code> (0600).</p>`;
        const oauthErr = this.oauth.error ? `<div class="inline-error-box">${escapeHtml(this.oauth.error)}</div>` : '';
        formHtml = `
          ${oauthBlock}
          ${oauthErr}
          ${
            !this.oauth.active
              ? `<button type="button" class="btn ${signedIn ? 'btn-secondary' : 'btn-primary'} btn-sm" data-oauth-start="${signedIn ? 'again' : 'fresh'}">
                  ${signedIn ? 'Sign in with a different account' : 'Sign in with ChatGPT ↗'}
                </button>`
              : ''
          }
        `;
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

      const canContinue =
        !w.probing &&
        (!w.preset?.isChatGPT || Boolean(w.preset.chatGPTEmail || this.oauth.email));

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
    const q = w.modelFilter.trim().toLowerCase();
    const filtered = w.models.filter((m) => {
      if (!q) {
        return true;
      }
      return (
        m.modelId.toLowerCase().includes(q) ||
        (m.displayName ?? '').toLowerCase().includes(q)
      );
    });
    const selectedChoice = w.models.find((m) => m.modelId === w.selectedModelId);
    const effortOptions = defaultEffortOptions(selectedChoice);

    const listHtml =
      w.models.length > 0
        ? `<input type="text" class="sheet-search-input" data-wiz-field="modelFilter" data-wiz-mode="${scopeAttr}"
            value="${escapeHtml(w.modelFilter)}" placeholder="Filter ${w.models.length} models…" />
          <div class="picker-list is-compact">
            ${
              filtered.length > 0
                ? filtered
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
                    .join('')
                : '<div class="empty-hint">No matching models.</div>'
            }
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

    return `
      <div class="wiz-step">
        <div class="wiz-subhead">
          <button type="button" class="text-link-btn" data-wiz-back="auth" data-wiz-mode="${scopeAttr}">← Back</button>
          <span class="wiz-subhead-title">Choose starter model</span>
        </div>
        ${listHtml}
        ${effortHtml}
        ${wsHtml}
        <button type="button" class="btn btn-primary btn-sm" data-wiz-finish data-wiz-mode="${scopeAttr}"${w.saving ? ' disabled' : ''}>
          ${w.saving ? '<span class="spinner"></span> Saving…' : w.mode === 'onboarding' ? 'Start ATC' : 'Add Provider & Switch'}
        </button>
      </div>
    `;
  }

  // ── Configuration Sheet Tabs ────────────────────────────────────

  private renderGeneralTab(state: StateEvent): void {
    const vals = state.settings ?? {};
    const rows: string[] = [
      `<div class="scope-bar-row">
        <span class="config-key-tag">Save edits to</span>
        ${this.renderScopeGroupHtml(this.configScope, 'cfg-scope', state.projectConfigExists)}
      </div>`,
    ];

    for (const spec of CONFIG_SPECS) {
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
              data-config-toggle="${escapeHtml(spec.key)}" data-current="${isOn ? 'true' : 'false'}"
              data-tip="Toggle ${escapeHtml(spec.key)} (${this.configScope})"
              data-tip-sub="${escapeHtml(spec.help)}"></button>
          </div>`
        );
      } else {
        const choices = spec.choices ?? [];
        const allChoices = cur && !choices.includes(cur) ? [cur, ...choices] : choices;
        const optionsHtml = allChoices
          .map((c) => `<option value="${escapeHtml(c)}"${c === cur ? ' selected' : ''}>${escapeHtml(c)}</option>`)
          .join('');
        rows.push(
          `<div class="config-row" data-tip="${escapeHtml(spec.label)} (${escapeHtml(spec.key)})" data-tip-sub="${escapeHtml(spec.help)}">
            <div class="config-row-label">
              <span class="config-title">${escapeHtml(spec.label)}</span>
              <span class="config-key-tag">${escapeHtml(spec.key)}</span>
            </div>
            <select class="config-select" data-config-select="${escapeHtml(spec.key)}"
              data-tip="Set ${escapeHtml(spec.key)} (${this.configScope})"
              data-tip-sub="${escapeHtml(spec.help)}">${optionsHtml}</select>
          </div>`
        );
      }
    }

    const classifiedLabel = state.classifiedModel ? state.classifiedModel.ref : 'Disabled';
    const grantsCount = state.sessionGrants.length;
    const permsSummary =
      grantsCount > 0
        ? `${state.mode} · ${grantsCount} grant${grantsCount === 1 ? '' : 's'}`
        : state.mode;
    rows.push('<hr class="config-divider" />');
    rows.push(
      `<div class="config-row" data-tip="Permissions & session grants (/perms)" data-tip-sub="Inspect file, command, network rules and revoke temporary session grants">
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

    const conn = this.host.getConnectionInfo();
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
      if (conn.launchInfo) {
        metaLines.push(`backend: ${conn.status} (${conn.launchInfo})`);
      }
      rows.push(`<div class="config-meta-box">${metaLines.map((l) => `<div>${escapeHtml(l)}</div>`).join('')}</div>`);
    }

    this.els.configBody.innerHTML = rows.join('');
    this.els.configFooter.classList.remove('hidden', 'is-single');
    this.els.configFooter.innerHTML = `
      <button type="button" class="btn btn-secondary btn-xs" data-cfg-action="open-file"
        data-tip="Open .atc/config.json or ~/.atc/config.json in the editor">Open config.json</button>
      <button type="button" class="btn btn-secondary btn-xs" data-cfg-action="show-full"
        data-tip="Print full merged config & layers (/config show)">Show Full Config</button>
    `;
  }

  private renderProvidersTab(state: StateEvent): void {
    const providers = state.providers ?? [];
    const presets = state.providerPresets ?? [];

    if (this.addProviderWizard) {
      const html = this.renderProviderWizardHtml(this.addProviderWizard, presets, providers, {
        showWorkspaceInit: false,
        showFirstRunFooters: false,
        canSkip: false,
      });
      this.els.configBody.innerHTML = `
        <div class="wiz-subhead">
          <button type="button" class="text-link-btn" data-prov-cancel-add>← Providers</button>
          <span class="wiz-subhead-title">Add Provider</span>
        </div>
        ${html}
      `;
      this.els.configFooter.classList.add('hidden');
      return;
    }

    if (this.providerDetail) {
      const target = providers.find((p) => p.name === this.providerDetail!.name);
      if (!target) {
        this.providerDetail = undefined;
      } else {
        this.renderProviderDetail(target, this.providerDetail);
        return;
      }
    }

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
                  <div class="prov-row-sub">${escapeHtml(p.canonicalApi)} · ${escapeHtml(p.offeredSummary)}</div>
                </button>
                <div class="prov-row-right">
                  <button type="button" class="config-toggle${p.enabled ? ' is-on' : ''}" role="switch" aria-checked="${p.enabled}"
                    data-prov-toggle="${escapeHtml(p.name)}" data-enabled="${p.enabled ? 'true' : 'false'}"
                    data-tip="${p.enabled ? 'Disable' : 'Enable'} ${escapeHtml(p.name)}"
                    data-tip-sub="${p.inUse && p.enabled ? 'In use by active model — switch model first' : 'Toggles whether this provider is offered'}"></button>
                  <button type="button" class="sheet-close-btn" data-prov-open="${escapeHtml(p.name)}" aria-label="Configure ${escapeHtml(p.name)}">›</button>
                </div>
              </div>`;
            })
            .join('')
        : '<div class="empty-hint">No providers configured yet. Add one below to connect ATC.</div>';

    this.els.configBody.innerHTML = `<div class="prov-list">${listHtml}</div>`;
    this.els.configFooter.classList.remove('hidden');
    this.els.configFooter.classList.add('is-single');
    this.els.configFooter.innerHTML = `
      <button type="button" class="btn btn-primary btn-xs" data-prov-start-add>+ Add Provider</button>
    `;
  }

  private renderProviderDetail(p: ProviderSummary, detail: ProviderDetailState): void {
    this.els.configFooter.classList.add('hidden');

    if (detail.subview === 'shortlist') {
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
      const content = detail.probing
        ? '<div class="oauth-status"><span class="spinner"></span> Fetching models from provider…</div>'
        : detail.probeError
          ? `<div class="inline-error-box">${escapeHtml(detail.probeError)}</div>`
          : `<input type="text" class="sheet-search-input" data-shortlist-filter value="${escapeHtml(detail.filter)}"
                placeholder="Filter ${detail.choices.length} models…" />
             <div class="picker-list is-compact">
               ${filtered
                 .slice(0, 80)
                 .map((c) => {
                   const checked = detail.selectedIds.has(c.id);
                   return `<label class="check-row${c.inUse ? ' is-locked' : ''}">
                     <input type="checkbox" data-shortlist-id="${escapeHtml(c.id)}"${checked ? ' checked' : ''}${c.inUse ? ' disabled' : ''} />
                     <span class="picker-row-main">
                       <span class="picker-label">${escapeHtml(c.displayName ?? c.alias)}</span>
                       ${c.displayName && c.displayName !== c.modelId ? `<span class="picker-sub">${escapeHtml(c.modelId)}</span>` : ''}
                     </span>
                     ${c.inUse ? '<span class="status-pill is-ok">in use</span>' : ''}
                   </label>`;
                 })
                 .join('')}
             </div>
             <div class="action-grid">
               <button type="button" class="btn btn-primary btn-xs" data-shortlist-save>Save Shortlist (${detail.selectedIds.size})</button>
               <button type="button" class="btn btn-secondary btn-xs" data-prov-subview="main">Cancel</button>
             </div>`;

      this.els.configBody.innerHTML = `
        <div class="wiz-subhead">
          <button type="button" class="text-link-btn" data-prov-subview="main">← ${escapeHtml(p.name)}</button>
          <span class="wiz-subhead-title">Offered Models</span>
        </div>
        ${content}
      `;
      return;
    }

    if (detail.subview === 'add_model' && this.editingModel) {
      this.els.configBody.innerHTML = this.renderModelEditorHtml(this.editingModel, `← ${p.name}`, 'data-prov-subview="main"');
      return;
    }

    // Main provider detail view
    const badge = providerStatusBadge(p);
    let authHtml = '';
    if (p.isChatGPT) {
      const oauthBlock = this.oauth.active
        ? `<div class="oauth-box">
            <div class="oauth-status"><span class="spinner"></span> Waiting for browser sign-in…</div>
            <button type="button" class="text-link-btn" data-open-url="${escapeHtml(this.oauth.url)}">Open sign-in link ↗</button>
            <div class="oauth-paste-row">
              <input type="text" class="field-input" id="oauth-paste-input" placeholder="Paste callback URL…" />
              <button type="button" class="btn btn-secondary btn-xs" data-oauth-paste>Submit</button>
            </div>
            <button type="button" class="text-link-btn" data-oauth-cancel>Cancel</button>
          </div>`
        : `<button type="button" class="btn btn-secondary btn-xs" data-oauth-start="again">
            ${p.chatGPTEmail ? `Re-sign in (${escapeHtml(p.chatGPTEmail)})` : 'Sign in with ChatGPT ↗'}
          </button>`;
      authHtml = `<div class="field-group">
        <span class="field-label">ChatGPT Account</span>
        ${oauthBlock}
        ${this.oauth.error ? `<div class="inline-error-box">${escapeHtml(this.oauth.error)}</div>` : ''}
      </div>`;
    } else if (p.canonicalApi !== 'claude-code' && p.canonicalApi !== 'antigravity' && p.canonicalApi !== 'echo') {
      const keyLink = p.keyUrl
        ? `<button type="button" class="text-link-btn" data-open-url="${escapeHtml(p.keyUrl)}">Get key ↗</button>`
        : '';
      authHtml = `
        <label class="field-group">
          <span class="field-label-row">
            <span class="field-label">API key ${p.keyVariable ? `<code class="inline-code">${escapeHtml(p.keyVariable)}</code>` : ''}</span>
            ${keyLink}
          </span>
          <input type="password" class="field-input" id="prov-detail-key" autocomplete="off"
            placeholder="${p.keyBound ? 'Key is set — paste to replace…' : 'Paste API key (saved to keys.properties)…'}" />
        </label>
        <label class="field-group">
          <span class="field-label">Base URL <span class="field-opt">(optional override)</span></span>
          <input type="text" class="field-input" id="prov-detail-url" value="${escapeHtml(p.url ?? '')}"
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
            ${!m.enabled ? '<span class="status-pill">off</span>' : ''}
          </span>
          <button type="button" class="code-action-btn" data-prov-edit-model="${escapeHtml(m.alias)}">Edit</button>
        </div>`
      )
      .join('');

    this.els.configBody.innerHTML = `
      <div class="wiz-subhead">
        <button type="button" class="text-link-btn" data-prov-back>← Providers</button>
        <span class="wiz-subhead-title">${escapeHtml(p.name)} <span class="status-pill ${badge.cls}">${escapeHtml(badge.text)}</span></span>
      </div>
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
    `;
  }

  private renderModelsTab(state: StateEvent): void {
    this.els.configFooter.classList.add('hidden');

    if (this.editingModel) {
      this.els.configBody.innerHTML = this.renderModelEditorHtml(this.editingModel, '← Models', 'data-model-edit-cancel');
      return;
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

    const q = this.modelsTabFilter.trim().toLowerCase();
    const configuredLookup = new Map<string, ConfiguredModelEntry>();
    for (const p of state.providers ?? []) {
      for (const m of p.models) {
        configuredLookup.set(`${p.name}/${m.alias}`, m);
      }
    }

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

    const listRows = filtered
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
          </button>
          <button type="button" class="code-action-btn" data-models-tab-edit="${escapeHtml(m.ref)}"
            data-tip="Configure model defaults"
            data-tip-sub="Edit display name, default effort, context window, or web search">Edit</button>
        </div>`;
      })
      .join('');

    this.els.configBody.innerHTML = `
      <div class="scope-bar-row">
        <span class="config-key-tag">Save model &amp; effort to</span>
        ${this.renderScopeGroupHtml(this.effortScope, 'effort-scope', state.projectConfigExists)}
      </div>
      <div class="active-model-box">
        <div class="config-row">
          <div class="config-row-label">
            <span class="config-title">${escapeHtml(state.model.displayName ?? state.model.label)}</span>
            <span class="config-key-tag">${escapeHtml(state.model.ref)}</span>
          </div>
          <span class="status-pill is-ok">active</span>
        </div>
        ${effortStrip}
      </div>
      <input type="text" class="sheet-search-input" data-models-tab-search value="${escapeHtml(this.modelsTabFilter)}"
        placeholder="Filter ${state.models.length} models…" />
      <div class="picker-list is-compact">
        ${listRows || '<div class="empty-hint">No matching models.</div>'}
      </div>
    `;
  }

  private renderModelEditorHtml(m: ModelEditState, backLabel: string, backAttr: string): string {
    const effortOptions = ALL_EFFORTS.map(
      (e) => `<option value="${e}"${m.reasoning === e ? ' selected' : ''}>${e === 'default' ? 'default (provider default)' : e}</option>`
    ).join('');

    return `
      <div class="wiz-subhead">
        <button type="button" class="text-link-btn" ${backAttr}>${escapeHtml(backLabel)}</button>
        <span class="wiz-subhead-title">${m.isNew ? `New Model (${escapeHtml(m.provider)})` : escapeHtml(`${m.provider}/${m.alias}`)}</span>
      </div>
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
      <button type="button" class="btn btn-primary btn-xs" data-model-edit-save>Save Model</button>
    `;
  }

  // ── Actions & Event Wiring ──────────────────────────────────────

  private getWizard(mode?: string): ProviderWizardState | undefined {
    return mode === 'onboarding' ? this.onboardingWizard : this.addProviderWizard;
  }

  private triggerWizardProbe(w: ProviderWizardState): void {
    w.probing = true;
    w.probeError = '';
    const reqId = nextProbeId();
    w.probeRequestId = reqId;
    this.rerenderActiveViews();
    this.host.sendAtc({
      type: 'probe_provider',
      requestId: reqId,
      name: w.isCustom ? w.customName.trim() : w.preset?.name,
      preset: w.isCustom ? undefined : w.preset?.name,
      api: w.isCustom ? w.customApi : w.preset?.api,
      url: w.isCustom ? w.url.trim() : w.preset?.url,
      apiKey: w.apiKey.trim() || undefined,
      isNew: w.isCustom,
    });
  }

  private finishWizard(w: ProviderWizardState): void {
    w.saving = true;
    this.rerenderActiveViews();
    this.host.sendAtc({
      type: 'save_provider',
      name: w.isCustom ? w.customName.trim() : w.preset?.name,
      preset: w.isCustom ? undefined : w.preset?.name,
      api: w.isCustom ? w.customApi : w.preset?.api,
      url: w.isCustom ? w.url.trim() : w.preset?.url,
      apiKey: w.apiKey.trim() || undefined,
      selectModel: w.selectedModelId.trim() || undefined,
      selectEffort: w.selectedEffort !== 'default' ? w.selectedEffort : undefined,
      initProject: w.mode === 'onboarding' ? w.initProject : false,
    });
  }

  private wireEvents(): void {
    // Tab switches
    this.els.configPanel.addEventListener('click', (e) => {
      const target = e.target as HTMLElement;
      const tabBtn = target.closest<HTMLButtonElement>('[data-config-tab]');
      if (tabBtn?.dataset.configTab) {
        this.setTab(tabBtn.dataset.configTab as ConfigTab);
        return;
      }
      this.handleSharedClick(target);
    });

    this.els.onboardingView.addEventListener('click', (e) => {
      this.handleSharedClick(e.target as HTMLElement);
    });

    this.els.onboardingView.addEventListener('input', (e) => {
      this.handleWizardInput(e.target as HTMLElement);
    });
    this.els.onboardingView.addEventListener('change', (e) => {
      this.handleWizardChange(e.target as HTMLElement);
    });

    this.els.configPanel.addEventListener('input', (e) => {
      const el = e.target as HTMLElement;
      if (this.handleWizardInput(el)) {
        return;
      }
      if (el.matches('[data-shortlist-filter]') && this.providerDetail) {
        this.providerDetail.filter = (el as HTMLInputElement).value;
        this.renderConfigSheet();
        this.refocusInput('[data-shortlist-filter]');
      } else if (el.matches('[data-models-tab-search]')) {
        this.modelsTabFilter = (el as HTMLInputElement).value;
        this.renderConfigSheet();
        this.refocusInput('[data-models-tab-search]');
      }
    });

    this.els.configPanel.addEventListener('change', (e) => {
      const el = e.target as HTMLElement;
      if (this.handleWizardChange(el)) {
        return;
      }
      const select = el.closest<HTMLSelectElement>('[data-config-select]');
      if (select?.dataset.configSelect) {
        this.host.sendAtc({
          type: 'command',
          line: `/config ${select.dataset.configSelect} ${select.value} ${this.configScope}`,
        });
        return;
      }
      const check = el.closest<HTMLInputElement>('[data-shortlist-id]');
      if (check?.dataset.shortlistId && this.providerDetail) {
        if (check.checked) {
          this.providerDetail.selectedIds.add(check.dataset.shortlistId);
        } else {
          this.providerDetail.selectedIds.delete(check.dataset.shortlistId);
        }
        const saveBtn = this.els.configBody.querySelector<HTMLButtonElement>('[data-shortlist-save]');
        if (saveBtn) {
          saveBtn.textContent = `Save Shortlist (${this.providerDetail.selectedIds.size})`;
        }
      }
    });

    // Quick Model sheet
    this.els.modelBody.addEventListener('input', (e) => {
      const el = e.target as HTMLElement;
      if (el.matches('[data-model-quick-search]')) {
        this.modelQuickFilter = (el as HTMLInputElement).value;
        this.renderModelQuickSheet();
        const input = this.els.modelBody.querySelector<HTMLInputElement>('[data-model-quick-search]');
        if (input) {
          input.focus();
          input.setSelectionRange(input.value.length, input.value.length);
        }
      }
    });
    this.els.modelBody.addEventListener('click', (e) => {
      const pick = (e.target as HTMLElement).closest<HTMLButtonElement>('[data-pick-model]');
      if (pick?.dataset.pickModel) {
        this.host.sendAtc({ type: 'set_model', model: pick.dataset.pickModel });
        this.host.closeSheets();
      }
    });

    // Quick Effort sheet
    this.els.effortBody.addEventListener('click', (e) => {
      const target = e.target as HTMLElement;
      const scopeBtn = target.closest<HTMLButtonElement>('[data-effort-scope]');
      if (scopeBtn && !scopeBtn.disabled && scopeBtn.dataset.effortScope) {
        this.effortScope = scopeBtn.dataset.effortScope as ConfigScope;
        this.renderEffortQuickSheet();
        return;
      }
      const effBtn = target.closest<HTMLButtonElement>('[data-pick-effort]');
      if (effBtn?.dataset.pickEffort) {
        this.host.sendAtc({ type: 'set_effort', effort: effBtn.dataset.pickEffort, scope: this.effortScope });
        this.host.closeSheets();
        return;
      }
      const tabBtn = target.closest<HTMLButtonElement>('[data-open-tab]');
      if (tabBtn?.dataset.openTab) {
        this.host.openConfigTab(tabBtn.dataset.openTab as ConfigTab);
      }
    });
  }

  private refocusInput(selector: string): void {
    const root = this.setupState ? this.els.onboardingView : this.els.configBody;
    const input = root.querySelector<HTMLInputElement>(selector);
    if (input) {
      input.focus();
      input.setSelectionRange(input.value.length, input.value.length);
    }
  }

  private handleWizardInput(el: HTMLElement): boolean {
    const field = el.dataset.wizField;
    const mode = el.dataset.wizMode;
    if (!field || !mode) {
      return false;
    }
    const w = this.getWizard(mode);
    if (!w) {
      return false;
    }
    const val = (el as HTMLInputElement).value;
    switch (field) {
      case 'customName':
        w.customName = val;
        break;
      case 'url':
        w.url = val;
        break;
      case 'apiKey':
        w.apiKey = val;
        break;
      case 'selectedModelId':
        w.selectedModelId = val;
        break;
      case 'modelFilter':
        w.modelFilter = val;
        this.rerenderActiveViews();
        this.refocusInput('[data-wiz-field="modelFilter"]');
        break;
    }
    return true;
  }

  private handleWizardChange(el: HTMLElement): boolean {
    if (el.matches('[data-wiz-field="customApi"]')) {
      const w = this.getWizard(el.dataset.wizMode);
      if (w) {
        w.customApi = (el as HTMLSelectElement).value as 'openai' | 'anthropic';
      }
      return true;
    }
    if (el.matches('[data-wiz-init-project]')) {
      const w = this.getWizard(el.dataset.wizMode);
      if (w) {
        w.initProject = (el as HTMLInputElement).checked;
      }
      return true;
    }
    return false;
  }

  private handleSharedClick(target: HTMLElement): void {
    // External links
    const urlBtn = target.closest<HTMLElement>('[data-open-url]');
    if (urlBtn?.dataset.openUrl) {
      this.host.postHost({ type: 'open_external_url', url: urlBtn.dataset.openUrl });
      return;
    }

    // Copy snippet button (onboarding)
    const copyTxt = target.closest<HTMLButtonElement>('[data-copy-text]');
    if (copyTxt?.dataset.copyText) {
      void navigator.clipboard.writeText(decodeURIComponent(copyTxt.dataset.copyText)).then(() => {
        const prev = copyTxt.textContent;
        copyTxt.textContent = 'Copied';
        window.setTimeout(() => {
          copyTxt.textContent = prev;
        }, 1200);
      });
      return;
    }

    // Onboarding actions
    const onboardAct = target.closest<HTMLButtonElement>('[data-onboard-action]');
    if (onboardAct?.dataset.onboardAction) {
      switch (onboardAct.dataset.onboardAction) {
        case 'browse-bin':
          this.host.postHost({ type: 'browse_executable' });
          break;
        case 'open-settings':
          this.host.postHost({ type: 'run_vscode_command', command: 'workbench.action.openSettings' });
          break;
        case 'retry-start':
          this.launchError = undefined;
          this.syncOnboardingVisibility();
          this.host.postHost({ type: 'restart_backend' });
          break;
        case 'write-starter':
          this.host.sendAtc({ type: 'write_starter_config' });
          this.host.postHost({ type: 'run_vscode_command', command: 'atc.openConfig' });
          break;
        case 'skip-setup':
          this.host.sendAtc({ type: 'skip_setup' });
          break;
      }
      return;
    }

    // ChatGPT OAuth controls
    const oauthStart = target.closest<HTMLButtonElement>('[data-oauth-start]');
    if (oauthStart) {
      this.oauth = { active: true, url: '', error: '', email: '' };
      this.host.sendAtc({ type: 'chatgpt_login_start', again: oauthStart.dataset.oauthStart === 'again' });
      this.rerenderActiveViews();
      return;
    }
    if (target.closest('[data-oauth-paste]')) {
      const root = this.setupState ? this.els.onboardingView : this.els.configBody;
      const input = root.querySelector<HTMLInputElement>('#oauth-paste-input');
      if (input?.value.trim()) {
        this.host.sendAtc({ type: 'chatgpt_login_paste', url: input.value.trim() });
      }
      return;
    }
    if (target.closest('[data-oauth-cancel]')) {
      this.oauth = { active: false, url: '', error: '', email: '' };
      this.host.sendAtc({ type: 'chatgpt_login_cancel' });
      this.rerenderActiveViews();
      return;
    }

    // Provider Wizard controls (both onboarding & in-sheet Add Provider)
    const presetBtn = target.closest<HTMLButtonElement>('[data-wiz-preset]');
    if (presetBtn?.dataset.wizPreset) {
      const w = this.getWizard(presetBtn.dataset.wizMode);
      const presets = this.setupState?.presets ?? this.state?.providerPresets ?? [];
      const preset = presets.find((p) => p.name === presetBtn.dataset.wizPreset);
      if (w && preset) {
        w.isCustom = false;
        w.preset = preset;
        w.apiKey = '';
        w.probeError = '';
        w.step = 'auth';
        this.rerenderActiveViews();
      }
      return;
    }
    const customBtn = target.closest<HTMLButtonElement>('[data-wiz-custom]');
    if (customBtn) {
      const w = this.getWizard(customBtn.dataset.wizMode);
      if (w) {
        w.isCustom = true;
        w.preset = undefined;
        w.apiKey = '';
        w.probeError = '';
        w.step = 'auth';
        this.rerenderActiveViews();
      }
      return;
    }
    const quickFill = target.closest<HTMLButtonElement>('[data-wiz-quickfill]');
    if (quickFill?.dataset.wizQuickfill) {
      const w = this.getWizard(quickFill.dataset.wizMode);
      if (w) {
        w.apiKey = '';
        if (quickFill.dataset.wizQuickfill === 'ollama') {
          w.customName = 'ollama';
          w.customApi = 'openai';
          w.url = 'http://localhost:11434/v1';
        } else if (quickFill.dataset.wizQuickfill === 'lmstudio') {
          w.customName = 'lmstudio';
          w.customApi = 'openai';
          w.url = 'http://localhost:1234/v1';
        } else if (quickFill.dataset.wizQuickfill === 'vllm') {
          w.customName = 'vllm';
          w.customApi = 'openai';
          w.url = 'http://localhost:8000/v1';
        }
        this.rerenderActiveViews();
      }
      return;
    }
    const backBtn = target.closest<HTMLButtonElement>('[data-wiz-back]');
    if (backBtn?.dataset.wizBack) {
      const w = this.getWizard(backBtn.dataset.wizMode);
      if (w) {
        w.step = backBtn.dataset.wizBack as 'choose' | 'auth';
        if (w.step === 'choose') {
          w.apiKey = '';
        }
        w.probeError = '';
        this.rerenderActiveViews();
      }
      return;
    }
    const probeBtn = target.closest<HTMLButtonElement>('[data-wiz-probe]');
    if (probeBtn) {
      const w = this.getWizard(probeBtn.dataset.wizMode);
      if (w) {
        this.triggerWizardProbe(w);
      }
      return;
    }
    const skipProbeBtn = target.closest<HTMLButtonElement>('[data-wiz-skip-probe]');
    if (skipProbeBtn) {
      const w = this.getWizard(skipProbeBtn.dataset.wizMode);
      if (w) {
        w.models = [];
        w.probeError = '';
        w.step = 'model';
        this.rerenderActiveViews();
      }
      return;
    }
    const selectModelBtn = target.closest<HTMLButtonElement>('[data-wiz-select-model]');
    if (selectModelBtn?.dataset.wizSelectModel) {
      const w = this.getWizard(selectModelBtn.dataset.wizMode);
      if (w) {
        w.selectedModelId = selectModelBtn.dataset.wizSelectModel;
        const found = w.models.find((m) => m.modelId === w.selectedModelId);
        w.selectedEffort = found?.reasoning ?? 'default';
        this.rerenderActiveViews();
      }
      return;
    }
    const wizEffortBtn = target.closest<HTMLButtonElement>('[data-wiz-effort]');
    if (wizEffortBtn?.dataset.wizEffort) {
      const w = this.getWizard(wizEffortBtn.dataset.wizMode);
      if (w) {
        w.selectedEffort = wizEffortBtn.dataset.wizEffort;
        this.rerenderActiveViews();
      }
      return;
    }
    const finishBtn = target.closest<HTMLButtonElement>('[data-wiz-finish]');
    if (finishBtn) {
      const w = this.getWizard(finishBtn.dataset.wizMode);
      if (w) {
        this.finishWizard(w);
      }
      return;
    }

    // General tab scope & toggles & footer actions
    const cfgScopeBtn = target.closest<HTMLButtonElement>('[data-cfg-scope]');
    if (cfgScopeBtn && !cfgScopeBtn.disabled && cfgScopeBtn.dataset.cfgScope) {
      this.configScope = cfgScopeBtn.dataset.cfgScope as ConfigScope;
      this.renderConfigSheet();
      return;
    }
    const effScopeBtn = target.closest<HTMLButtonElement>('[data-effort-scope]');
    if (effScopeBtn && !effScopeBtn.disabled && effScopeBtn.dataset.effortScope) {
      this.effortScope = effScopeBtn.dataset.effortScope as ConfigScope;
      this.renderConfigSheet();
      return;
    }
    const toggleBtn = target.closest<HTMLButtonElement>('[data-config-toggle]');
    if (toggleBtn?.dataset.configToggle) {
      const next = toggleBtn.dataset.current === 'true' ? 'false' : 'true';
      this.host.sendAtc({
        type: 'command',
        line: `/config ${toggleBtn.dataset.configToggle} ${next} ${this.configScope}`,
      });
      return;
    }
    const cfgAction = target.closest<HTMLButtonElement>('[data-cfg-action]');
    if (cfgAction?.dataset.cfgAction) {
      switch (cfgAction.dataset.cfgAction) {
        case 'permissions':
          this.host.openPermissions();
          break;
        case 'classified':
          this.host.closeSheets();
          this.host.postHost({ type: 'run_vscode_command', command: 'atc.switchClassifiedModel' });
          break;
        case 'open-file':
          this.host.closeSheets();
          this.host.postHost({ type: 'run_vscode_command', command: 'atc.openConfig' });
          break;
        case 'show-full':
          this.host.closeSheets();
          this.host.sendAtc({ type: 'command', line: '/config show' });
          break;
      }
      return;
    }

    // Providers tab actions
    if (target.closest('[data-prov-start-add]')) {
      this.addProviderWizard = this.createEmptyWizard('add', false);
      this.renderConfigSheet();
      return;
    }
    if (target.closest('[data-prov-cancel-add]')) {
      this.addProviderWizard = undefined;
      this.renderConfigSheet();
      return;
    }
    const provToggle = target.closest<HTMLButtonElement>('[data-prov-toggle]');
    if (provToggle?.dataset.provToggle) {
      const next = provToggle.dataset.enabled !== 'true';
      this.host.sendAtc({ type: 'toggle_provider', name: provToggle.dataset.provToggle, enabled: next });
      return;
    }
    const provOpen = target.closest<HTMLElement>('[data-prov-open]');
    if (provOpen?.dataset.provOpen) {
      this.providerDetail = {
        name: provOpen.dataset.provOpen,
        subview: 'main',
        probing: false,
        probeError: '',
        probeRequestId: '',
        choices: [],
        selectedIds: new Set(),
        filter: '',
      };
      this.renderConfigSheet();
      return;
    }
    if (target.closest('[data-prov-back]')) {
      this.providerDetail = undefined;
      this.editingModel = undefined;
      this.renderConfigSheet();
      return;
    }
    const subviewBtn = target.closest<HTMLButtonElement>('[data-prov-subview]');
    if (subviewBtn?.dataset.provSubview && this.providerDetail) {
      this.providerDetail.subview = subviewBtn.dataset.provSubview as 'main' | 'shortlist' | 'add_model';
      if (this.providerDetail.subview === 'main') {
        this.editingModel = undefined;
      }
      this.renderConfigSheet();
      return;
    }
    const saveDetailBtn = target.closest<HTMLButtonElement>('[data-prov-save-detail]');
    if (saveDetailBtn?.dataset.provSaveDetail) {
      const keyInput = this.els.configBody.querySelector<HTMLInputElement>('#prov-detail-key');
      const urlInput = this.els.configBody.querySelector<HTMLInputElement>('#prov-detail-url');
      this.host.sendAtc({
        type: 'save_provider',
        name: saveDetailBtn.dataset.provSaveDetail,
        apiKey: keyInput?.value.trim() || undefined,
        url: urlInput?.value.trim() || undefined,
      });
      if (keyInput) {
        keyInput.value = '';
      }
      return;
    }
    const chooseModelsBtn = target.closest<HTMLButtonElement>('[data-prov-choose-models]');
    if (chooseModelsBtn?.dataset.provChooseModels && this.providerDetail) {
      const reqId = nextProbeId();
      this.providerDetail.subview = 'shortlist';
      this.providerDetail.probing = true;
      this.providerDetail.probeError = '';
      this.providerDetail.probeRequestId = reqId;
      this.providerDetail.filter = '';
      this.renderConfigSheet();
      this.host.sendAtc({
        type: 'probe_provider',
        requestId: reqId,
        name: chooseModelsBtn.dataset.provChooseModels,
      });
      return;
    }
    if (target.closest('[data-shortlist-save]') && this.providerDetail) {
      this.host.sendAtc({
        type: 'shortlist_provider_models',
        name: this.providerDetail.name,
        mode: 'shortlist',
        selectedIds: Array.from(this.providerDetail.selectedIds),
      });
      this.providerDetail.subview = 'main';
      this.renderConfigSheet();
      return;
    }
    const showAllBtn = target.closest<HTMLButtonElement>('[data-prov-show-all]');
    if (showAllBtn?.dataset.provShowAll) {
      this.host.sendAtc({
        type: 'shortlist_provider_models',
        name: showAllBtn.dataset.provShowAll,
        mode: 'all',
      });
      return;
    }
    const addModelBtn = target.closest<HTMLButtonElement>('[data-prov-add-model]');
    if (addModelBtn?.dataset.provAddModel && this.providerDetail) {
      this.editingModel = {
        provider: addModelBtn.dataset.provAddModel,
        alias: '',
        modelId: '',
        displayName: '',
        reasoning: 'default',
        contextWindow: '',
        webSearch: 'inherit',
        enabled: true,
        isNew: true,
      };
      this.providerDetail.subview = 'add_model';
      this.renderConfigSheet();
      return;
    }
    const provEditModel = target.closest<HTMLButtonElement>('[data-prov-edit-model]');
    if (provEditModel?.dataset.provEditModel && this.providerDetail && this.state) {
      const prov = this.state.providers?.find((p) => p.name === this.providerDetail!.name);
      const entry = prov?.models.find((m) => m.alias === provEditModel.dataset.provEditModel);
      if (prov && entry) {
        this.editingModel = {
          provider: prov.name,
          alias: entry.alias,
          modelId: entry.modelId,
          displayName: entry.displayName ?? '',
          reasoning: entry.reasoning ?? 'default',
          contextWindow: entry.contextWindow ?? '',
          webSearch: entry.webSearch === undefined ? 'inherit' : entry.webSearch ? 'true' : 'false',
          enabled: entry.enabled,
          isNew: false,
        };
        this.providerDetail.subview = 'add_model';
        this.renderConfigSheet();
      }
      return;
    }

    // Models tab actions
    const tabPickModel = target.closest<HTMLButtonElement>('[data-models-tab-pick]');
    if (tabPickModel?.dataset.modelsTabPick) {
      this.host.sendAtc({
        type: 'set_model',
        model: tabPickModel.dataset.modelsTabPick,
        scope: this.effortScope,
      });
      return;
    }
    const tabEffort = target.closest<HTMLButtonElement>('[data-models-tab-effort]');
    if (tabEffort?.dataset.modelsTabEffort) {
      this.host.sendAtc({
        type: 'set_effort',
        effort: tabEffort.dataset.modelsTabEffort,
        scope: this.effortScope,
      });
      return;
    }
    const tabEditModel = target.closest<HTMLButtonElement>('[data-models-tab-edit]');
    if (tabEditModel?.dataset.modelsTabEdit && this.state) {
      const ref = tabEditModel.dataset.modelsTabEdit;
      const spec = this.state.models.find((m) => m.ref === ref);
      if (spec) {
        const prov = this.state.providers?.find((p) => p.name === spec.provider);
        const entry = prov?.models.find((e) => e.alias === spec.alias);
        this.editingModel = {
          provider: spec.provider,
          alias: spec.alias,
          modelId: entry?.modelId ?? spec.modelId,
          displayName: entry?.displayName ?? spec.displayName ?? '',
          reasoning: entry?.reasoning ?? spec.reasoning ?? 'default',
          contextWindow: entry?.contextWindow ?? spec.contextWindow ?? '',
          webSearch:
            entry?.webSearch === undefined
              ? spec.webSearch === undefined
                ? 'inherit'
                : spec.webSearch
                  ? 'true'
                  : 'false'
              : entry.webSearch
                ? 'true'
                : 'false',
          enabled: entry?.enabled ?? true,
          isNew: false,
        };
        this.renderConfigSheet();
      }
      return;
    }
    if (target.closest('[data-model-edit-cancel]')) {
      this.editingModel = undefined;
      this.renderConfigSheet();
      return;
    }
    if (target.closest('[data-model-edit-save]') && this.editingModel) {
      const aliasEl = this.els.configBody.querySelector<HTMLInputElement>('#me-alias');
      const modelIdEl = this.els.configBody.querySelector<HTMLInputElement>('#me-modelId');
      const displayEl = this.els.configBody.querySelector<HTMLInputElement>('#me-displayName');
      const reasoningEl = this.els.configBody.querySelector<HTMLSelectElement>('#me-reasoning');
      const ctxEl = this.els.configBody.querySelector<HTMLInputElement>('#me-contextWindow');
      const wsEl = this.els.configBody.querySelector<HTMLSelectElement>('#me-webSearch');
      const enEl = this.els.configBody.querySelector<HTMLSelectElement>('#me-enabled');

      const alias = this.editingModel.isNew ? (aliasEl?.value.trim() ?? '') : this.editingModel.alias;
      if (!alias) {
        aliasEl?.focus();
        return;
      }
      const wsVal = wsEl?.value ?? 'inherit';
      this.host.sendAtc({
        type: 'configure_model',
        provider: this.editingModel.provider,
        alias,
        modelId: modelIdEl?.value.trim() || alias,
        displayName: displayEl?.value.trim() ?? '',
        reasoning: reasoningEl?.value ?? 'default',
        contextWindow: ctxEl?.value.trim() ?? '',
        webSearch: wsVal === 'inherit' ? null : wsVal === 'true',
        enabled: (enEl?.value ?? 'true') === 'true',
      });
      this.editingModel = undefined;
      if (this.providerDetail) {
        this.providerDetail.subview = 'main';
      }
      this.renderConfigSheet();
    }
  }
}
