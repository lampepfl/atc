import {
  ClientMessage,
  ConfigScope,
  ConfiguredModelEntry,
  ModelSpecInfo,
  ProviderModelChoice,
  ProviderPresetInfo,
  ProviderSummary,
  SettingSpecInfo,
  StateEvent,
  WebviewToHostMessage,
} from '../../src/protocol';
import { projectSettingsTarget } from '../../src/format';
import { escapeHtml } from '../highlight';

export type ConfigTab = 'general' | 'providers' | 'models';
export type CustomProviderApi = 'openai' | 'openai-responses' | 'anthropic';

export interface SettingsUiElements {
  onboardingView: HTMLElement;
  timeline: HTMLElement;
  dockWrap: HTMLElement;
  configPanel: HTMLElement;
  configBody: HTMLDivElement;
  configFooter: HTMLDivElement;
  modelPanel: HTMLElement;
  modelBody: HTMLDivElement;
  effortPanel: HTMLElement;
  effortBody: HTMLDivElement;
}

export interface SettingsUiHost {
  sendAtc(payload: ClientMessage): void;
  postHost(msg: WebviewToHostMessage): void;
  closeSheets(): void;
  openConfigTab(tab: ConfigTab): void;
  openPermissions(): void;
  getConnectionInfo(): { status: string; launchInfo: string };
}

export interface ConfigFieldSpec {
  key: string;
  label: string;
  help: string;
  kind: 'toggle' | 'select';
  choices?: string[];
}

export const DEFAULT_CONFIG_SPECS: readonly ConfigFieldSpec[] = [
  {
    key: 'startup',
    label: 'On startup',
    help: 'Choose whether to resume the last session, start fresh, or ask on the next launch.',
    kind: 'select',
    choices: ['resume', 'fresh', 'ask'],
  },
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

export const DEFAULT_EFFORTS: readonly string[] = [
  'none',
  'minimal',
  'low',
  'medium',
  'high',
  'xhigh',
  'max',
  'ultra',
  'persistent',
  'default',
];

export function resolveConfigSpecs(serverSpecs?: SettingSpecInfo[]): readonly ConfigFieldSpec[] {
  if (!serverSpecs || serverSpecs.length === 0) {
    return DEFAULT_CONFIG_SPECS;
  }
  const labelByKey = new Map(DEFAULT_CONFIG_SPECS.map((s) => [s.key, s.label]));
  return serverSpecs.map((spec) => ({
    key: spec.key,
    label: spec.label ?? labelByKey.get(spec.key) ?? spec.key,
    help: spec.help,
    kind: spec.kind,
    choices: spec.choices,
  }));
}

export interface ProviderWizardState {
  mode: 'onboarding' | 'add';
  step: 'choose' | 'auth' | 'model';
  isCustom: boolean;
  preset?: ProviderPresetInfo;
  customName: string;
  customApi: CustomProviderApi;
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

export interface ProviderDetailState {
  name: string;
  subview: 'main' | 'shortlist' | 'add_model';
  probing: boolean;
  probeError: string;
  probeRequestId: string;
  choices: ProviderModelChoice[];
  selectedIds: Set<string>;
  filter: string;
  draftApiKey: string;
  draftUrl: string;
  dirtyUrl: boolean;
  confirmingRemove?: boolean;
}

export interface ChatGptOAuthState {
  active: boolean;
  url: string;
  error: string;
  email: string;
  draftPasteUrl: string;
}

export interface ModelEditState {
  provider: string;
  alias: string;
  modelId: string;
  displayName: string;
  reasoning: string;
  efforts?: string[];
  contextWindow: string;
  webSearch: 'inherit' | 'true' | 'false';
  enabled: boolean;
  isNew: boolean;
  saving?: boolean;
  saveError?: string;
}

export function presetBadge(p: ProviderPresetInfo): { text: string; cls: string } {
  if (p.isChatGPT) {
    return p.chatGPTEmail ? { text: 'Signed in', cls: 'is-ok' } : { text: 'Browser login', cls: '' };
  }
  if (!p.requiresKey) {
    return { text: 'Local CLI', cls: '' };
  }
  return p.keyBound ? { text: 'Key ready', cls: 'is-ok' } : { text: 'API key', cls: '' };
}

export function providerStatusBadge(p: ProviderSummary): { text: string; cls: string } {
  if (!p.enabled) {
    return { text: 'Off', cls: '' };
  }
  if (p.unavailableReason) {
    return { text: 'Unavailable', cls: 'is-warn' };
  }
  if (p.isChatGPT) {
    return p.chatGPTEmail ? { text: 'Signed in', cls: 'is-ok' } : { text: 'Sign in needed', cls: 'is-warn' };
  }
  if (p.requiresKey) {
    return p.keyBound ? { text: 'Key set', cls: 'is-ok' } : { text: 'Missing key', cls: 'is-warn' };
  }
  return { text: 'Ready', cls: 'is-ok' };
}

export function unavailableBadge(reason?: string): string {
  return reason
    ? `<span class="status-pill is-warn" title="${escapeHtml(reason)}">Unavailable</span>`
    : '';
}

export function defaultEffortOptions(choice?: ProviderModelChoice): string[] {
  if (!choice) {
    return [];
  }
  if (choice.efforts && choice.efforts.length > 0) {
    return [...choice.efforts, 'default'];
  }
  return [];
}

export function renderScopeGroupHtml(active: ConfigScope, attrName: string, state: StateEvent): string {
  const project = projectSettingsTarget(state);
  return `<div class="config-scope-group" role="radiogroup" aria-label="Save scope">
    <button type="button" role="radio" aria-checked="${active === 'session'}" class="scope-btn${active === 'session' ? ' active' : ''}" data-${attrName}="session"
      data-tip="Apply to this session only" data-tip-sub="Resets when ATC restarts">Session</button>
    <button type="button" role="radio" aria-checked="${active === 'project'}" class="scope-btn${active === 'project' ? ' active' : ''}" data-${attrName}="project"${project ? '' : ' disabled'}
      data-tip="${project ? 'Save to ' + escapeHtml(project) : 'No project config'}" data-tip-sub="${project ? 'Persists for this project' : 'No project config is available'}">Project</button>
    <button type="button" role="radio" aria-checked="${active === 'global'}" class="scope-btn${active === 'global' ? ' active' : ''}" data-${attrName}="global"
      data-tip="Save to ~/.atc/config.json" data-tip-sub="Default across all workspaces">Global</button>
  </div>`;
}

/** Shared ChatGPT browser OAuth panel used in both the onboarding/add wizard and provider detail view. */
export function renderChatGptOAuthBox(
  oauth: ChatGptOAuthState,
  opts: {
    signedIn: boolean;
    email: string;
    variant: 'wizard' | 'detail';
  }
): string {
  const { signedIn, email, variant } = opts;
  const pastePlaceholder =
    variant === 'wizard' ? "Paste callback URL if localhost didn't load…" : 'Paste callback URL…';
  const openLinkLabel = variant === 'wizard' ? 'Open sign-in link again ↗' : 'Open sign-in link ↗';
  const cancelLabel = variant === 'wizard' ? 'Cancel sign-in' : 'Cancel';

  const activeBox = `<div class="oauth-box">
    <div class="oauth-status"><span class="spinner"></span> Waiting for browser sign-in…</div>
    <button type="button" class="text-link-btn" data-open-url="${escapeHtml(oauth.url)}">${openLinkLabel}</button>
    <div class="oauth-paste-row">
      <input type="text" class="field-input" id="oauth-paste-input" value="${escapeHtml(oauth.draftPasteUrl)}" placeholder="${pastePlaceholder}" />
      <button type="button" class="btn btn-secondary btn-xs" data-oauth-paste>Submit</button>
    </div>
    <button type="button" class="text-link-btn" data-oauth-cancel>${cancelLabel}</button>
  </div>`;

  const errHtml = oauth.error ? `<div class="inline-error-box">${escapeHtml(oauth.error)}</div>` : '';

  if (variant === 'detail') {
    const content = oauth.active
      ? activeBox
      : `<button type="button" class="btn btn-secondary btn-xs" data-oauth-start="again">
          ${email ? `Re-sign in (${escapeHtml(email)})` : 'Sign in with ChatGPT ↗'}
        </button>`;
    return `<div class="field-group">
      <span class="field-label">ChatGPT Account</span>
      ${content}
      ${errHtml}
    </div>`;
  }

  const idleBlock = signedIn
    ? `<div class="status-banner is-ok">Signed in to ChatGPT${email && email !== 'signed in' ? ` (${escapeHtml(email)})` : ''}.</div>`
    : `<p class="field-help">Sign in with your ChatGPT plan in the browser. Tokens are stored locally in <code class="inline-code">~/.atc/chatgpt-auth.json</code> (0600).</p>`;

  const startBtn = !oauth.active
    ? `<button type="button" class="btn ${signedIn ? 'btn-secondary' : 'btn-primary'} btn-sm" data-oauth-start="${signedIn ? 'again' : 'fresh'}">
        ${signedIn ? 'Sign in with a different account' : 'Sign in with ChatGPT ↗'}
      </button>`
    : '';

  return `${oauth.active ? activeBox : idleBlock}${errHtml}${startBtn}`;
}

export function buildModelEditStateFromSpec(
  state: StateEvent,
  spec: ModelSpecInfo
): ModelEditState {
  const prov = state.providers?.find((p) => p.name === spec.provider);
  const entry = prov?.models.find((e) => e.alias === spec.alias);
  return {
    provider: spec.provider,
    alias: spec.alias,
    modelId: entry?.modelId ?? spec.modelId,
    displayName: entry?.displayName ?? spec.displayName ?? '',
    reasoning: entry?.reasoning ?? spec.reasoning ?? 'default',
    efforts: entry?.efforts ?? spec.efforts,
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
}

export function buildModelEditStateFromEntry(providerName: string, entry: ConfiguredModelEntry): ModelEditState {
  return {
    provider: providerName,
    alias: entry.alias,
    modelId: entry.modelId,
    displayName: entry.displayName ?? '',
    reasoning: entry.reasoning ?? 'default',
    efforts: entry.efforts,
    contextWindow: entry.contextWindow ?? '',
    webSearch: entry.webSearch === undefined ? 'inherit' : entry.webSearch ? 'true' : 'false',
    enabled: entry.enabled,
    isNew: false,
  };
}
