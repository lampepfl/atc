import {
  ChatGptLoginResultEvent,
  ChatGptLoginStartedEvent,
  ConfigScope,
  ConfigWrittenEvent,
  ProviderModelsEvent,
  ProviderSavedEvent,
  SettingSpecInfo,
  SetupRequiredEvent,
  StateEvent,
} from '../src/protocol';
import { renderGeneralTabHtml } from './settings/generalTab';
import { renderModelsTabHtml, renderModelsTabListHtml } from './settings/modelEditor';
import {
  renderProviderDetailHtml,
  renderProviderFooterHtml,
  renderProvidersListHtml,
  renderShortlistItemsHtml,
} from './settings/providerDetail';
import {
  renderEffortQuickSheetHtml,
  renderModelQuickListHtml,
  renderModelQuickSheetHtml,
} from './settings/quickPickers';
import {
  buildModelEditStateFromEntry,
  buildModelEditStateFromSpec,
  ChatGptOAuthState,
  ConfigTab,
  CustomProviderApi,
  ModelEditState,
  ProviderDetailState,
  ProviderWizardState,
  SettingsUiElements,
  SettingsUiHost,
} from './settings/types';
import {
  renderLaunchErrorHtml,
  renderOnboardingShellHtml,
  renderProviderWizardHtml,
  renderWizardModelListHtml,
} from './settings/wizard';

export type { ConfigTab, SettingsUiElements, SettingsUiHost } from './settings/types';

let probeSeq = 0;
function nextProbeId(): string {
  probeSeq += 1;
  return `probe-${probeSeq}`;
}

function isInteractiveInputFocused(container: HTMLElement): boolean {
  const active = document.activeElement;
  if (!active || !container.contains(active)) {
    return false;
  }
  return (
    active instanceof HTMLInputElement ||
    active instanceof HTMLTextAreaElement ||
    active instanceof HTMLSelectElement
  );
}

/** Manages First-Use Onboarding, Tabbed Configuration (General / Providers / Models), and Inline Model/Effort Pickers. */
export class SettingsUiController {
  private state: StateEvent | undefined;
  private setupState: SetupRequiredEvent | undefined;
  private launchError: string | undefined;
  private serverSettingSpecs: SettingSpecInfo[] | undefined;
  private serverReasoningEfforts: string[] | undefined;

  private activeTab: ConfigTab = 'general';
  private configScope: ConfigScope = 'session';
  private effortScope: ConfigScope = 'project';
  private modelQuickFilter = '';
  private modelsTabFilter = '';

  private onboardingWizard: ProviderWizardState | undefined;
  private addProviderWizard: ProviderWizardState | undefined;
  private providerDetail: ProviderDetailState | undefined;
  private editingModel: ModelEditState | undefined;
  private oauth: ChatGptOAuthState = { active: false, url: '', error: '', email: '', draftPasteUrl: '' };

  private awaitingConfigOpen = false;
  private configOpenFallbackTimer: number | undefined;

  constructor(
    private readonly els: SettingsUiElements,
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

  setCapabilities(caps: { settingSpecs?: SettingSpecInfo[]; reasoningEfforts?: string[] }): void {
    if (caps.settingSpecs) {
      this.serverSettingSpecs = caps.settingSpecs;
    }
    if (caps.reasoningEfforts) {
      this.serverReasoningEfforts = caps.reasoningEfforts;
    }
  }

  setState(state: StateEvent | undefined): void {
    this.state = state;
    if (!state) {
      this.syncOnboardingVisibility();
      this.renderVisibleSheets(false);
      return;
    }
    if (state.settingSpecs) {
      this.serverSettingSpecs = state.settingSpecs;
    }
    if (state.reasoningEfforts) {
      this.serverReasoningEfforts = state.reasoningEfforts;
    }
    this.setupState = undefined;
    this.launchError = undefined;
    this.onboardingWizard = undefined;
    if (!state.projectConfigExists && this.configScope === 'project') {
      this.configScope = 'session';
    }
    if (!state.projectConfigExists && this.effortScope === 'project') {
      this.effortScope = 'global';
    }

    // Clear the model editor only after an updated state acknowledges a pending save.
    let ackedModelSave = false;
    if (this.editingModel?.saving) {
      this.editingModel = undefined;
      if (this.providerDetail && this.providerDetail.subview === 'add_model') {
        this.providerDetail.subview = 'main';
      }
      ackedModelSave = true;
    }

    this.syncOnboardingVisibility();
    this.renderVisibleSheets(!ackedModelSave);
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
    this.activeTab = 'models';
    this.providerDetail = undefined;
    this.addProviderWizard = undefined;
    this.editingModel = buildModelEditStateFromSpec(this.state, spec);
    this.syncTabButtons();
    this.renderConfigSheet();
    return true;
  }

  handleConfigWritten(_ev: ConfigWrittenEvent): void {
    if (this.awaitingConfigOpen) {
      this.flushPendingConfigOpen();
    }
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
      this.providerDetail.draftApiKey = '';
      this.providerDetail.dirtyUrl = false;
      this.renderConfigSheet();
    }
  }

  handleServerError(message: string): void {
    if (this.editingModel?.saving) {
      this.editingModel.saving = false;
      this.editingModel.saveError = message;
      this.renderConfigSheet();
      return;
    }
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
    this.oauth = { active: true, url: ev.url, error: '', email: '', draftPasteUrl: '' };
    this.rerenderActiveViews();
  }

  handleChatGptResult(ev: ChatGptLoginResultEvent): void {
    if (ev.ok) {
      this.oauth = { active: false, url: '', error: '', email: ev.email ?? 'signed in', draftPasteUrl: '' };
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
      this.els.configFooter.innerHTML =
        '<button type="button" class="btn btn-secondary btn-xs" data-cfg-action="open-file">Open config.json</button>';
      this.els.configFooter.classList.remove('hidden');
      this.els.configFooter.classList.add('is-single');
      return;
    }

    if (this.activeTab === 'general') {
      const { bodyHtml, footerHtml } = renderGeneralTabHtml({
        state: this.state,
        configScope: this.configScope,
        connectionInfo: this.host.getConnectionInfo(),
        settingSpecs: this.serverSettingSpecs,
      });
      this.els.configBody.innerHTML = bodyHtml;
      this.els.configFooter.classList.remove('hidden', 'is-single');
      this.els.configFooter.innerHTML = footerHtml;
      return;
    }

    if (this.activeTab === 'providers') {
      this.renderProvidersTab(this.state);
      return;
    }

    this.els.configFooter.classList.add('hidden');
    this.els.configBody.innerHTML = renderModelsTabHtml({
      state: this.state,
      effortScope: this.effortScope,
      filter: this.modelsTabFilter,
      editingModel: this.editingModel,
      reasoningEfforts: this.state.reasoningEfforts ?? this.serverReasoningEfforts,
    });
  }

  renderModelQuickSheet(): void {
    this.els.modelBody.innerHTML = renderModelQuickSheetHtml(this.state, this.modelQuickFilter);
  }

  renderEffortQuickSheet(): void {
    this.els.effortBody.innerHTML = renderEffortQuickSheetHtml(this.state, this.effortScope);
  }

  // ── Internal Rendering & Draft Preservation ─────────────────────

  private hasActiveConfigForm(): boolean {
    if (this.addProviderWizard || this.editingModel) {
      return true;
    }
    if (this.providerDetail) {
      if (this.providerDetail.subview !== 'main') {
        return true;
      }
      if (this.providerDetail.draftApiKey.length > 0 || this.providerDetail.dirtyUrl) {
        return true;
      }
    }
    if (this.oauth.active && this.oauth.draftPasteUrl.length > 0) {
      return true;
    }
    return isInteractiveInputFocused(this.els.configBody);
  }

  private renderProvidersTab(state: StateEvent): void {
    const providers = state.providers ?? [];
    const presets = state.providerPresets ?? [];

    if (this.addProviderWizard) {
      const html = renderProviderWizardHtml(this.addProviderWizard, presets, providers, this.oauth, {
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
        this.els.configFooter.classList.toggle('hidden', this.providerDetail.subview !== 'main');
        this.els.configFooter.classList.add('is-single');
        this.els.configFooter.innerHTML = renderProviderFooterHtml(state, target.name);
        this.els.configBody.innerHTML = renderProviderDetailHtml({
          provider: target,
          detail: this.providerDetail,
          oauth: this.oauth,
          editingModel: this.editingModel,
          reasoningEfforts: state.reasoningEfforts ?? this.serverReasoningEfforts,
        });
        return;
      }
    }

    this.els.configBody.innerHTML = renderProvidersListHtml(providers);
    this.els.configFooter.classList.remove('hidden', 'is-single');
    this.els.configFooter.innerHTML = renderProviderFooterHtml(state);
  }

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

  private renderVisibleSheets(preserveEditingForms: boolean): void {
    if (!this.els.configPanel.classList.contains('hidden')) {
      if (preserveEditingForms && this.hasActiveConfigForm()) {
        if (this.activeTab === 'providers' && this.providerDetail?.subview === 'main' && this.state) {
          this.els.configFooter.innerHTML = renderProviderFooterHtml(this.state, this.providerDetail.name);
        }
        // Keep the user's in-progress form DOM intact; only refresh filterable model lists if active.
        if (this.activeTab === 'models' && !this.editingModel && this.state) {
          const list = this.els.configBody.querySelector<HTMLElement>('.picker-list');
          if (list) {
            list.innerHTML = renderModelsTabListHtml(this.state, this.modelsTabFilter);
          }
        }
      } else {
        this.renderConfigSheet();
      }
    }
    if (!this.els.modelPanel.classList.contains('hidden')) {
      if (preserveEditingForms && this.state && isInteractiveInputFocused(this.els.modelBody)) {
        const list = this.els.modelBody.querySelector<HTMLElement>('.picker-list');
        if (list) {
          list.innerHTML = renderModelQuickListHtml(this.state, this.modelQuickFilter);
        } else {
          this.renderModelQuickSheet();
        }
      } else {
        this.renderModelQuickSheet();
      }
    }
    if (!this.els.effortPanel.classList.contains('hidden')) {
      this.renderEffortQuickSheet();
    }
  }

  private rerenderActiveViews(): void {
    if (this.setupState) {
      this.renderOnboarding();
    } else {
      this.renderVisibleSheets(false);
    }
  }

  private renderOnboarding(): void {
    if (!this.setupState && this.launchError) {
      this.els.onboardingView.innerHTML = renderLaunchErrorHtml(this.launchError);
      return;
    }
    const setup = this.setupState;
    const wizard = this.onboardingWizard;
    if (!setup || !wizard) {
      return;
    }
    this.els.onboardingView.innerHTML = renderOnboardingShellHtml(setup, wizard, this.oauth);
  }

  private flushPendingConfigOpen(): void {
    this.awaitingConfigOpen = false;
    if (this.configOpenFallbackTimer !== undefined) {
      window.clearTimeout(this.configOpenFallbackTimer);
      this.configOpenFallbackTimer = undefined;
    }
    this.host.postHost({ type: 'run_vscode_command', command: 'atc.openConfig' });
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

  private syncFormFieldToDraft(el: HTMLElement): boolean {
    if (el.id === 'oauth-paste-input') {
      this.oauth.draftPasteUrl = (el as HTMLInputElement).value;
      return true;
    }
    if (this.providerDetail) {
      if (el.id === 'prov-detail-key') {
        this.providerDetail.draftApiKey = (el as HTMLInputElement).value;
        return true;
      }
      if (el.id === 'prov-detail-url') {
        this.providerDetail.draftUrl = (el as HTMLInputElement).value;
        this.providerDetail.dirtyUrl = true;
        return true;
      }
    }
    if (this.editingModel) {
      const m = this.editingModel;
      switch (el.id) {
        case 'me-alias':
          m.alias = (el as HTMLInputElement).value;
          return true;
        case 'me-modelId':
          m.modelId = (el as HTMLInputElement).value;
          return true;
        case 'me-displayName':
          m.displayName = (el as HTMLInputElement).value;
          return true;
        case 'me-reasoning':
          m.reasoning = (el as HTMLSelectElement).value;
          return true;
        case 'me-contextWindow':
          m.contextWindow = (el as HTMLInputElement).value;
          return true;
        case 'me-webSearch':
          m.webSearch = (el as HTMLSelectElement).value as 'inherit' | 'true' | 'false';
          return true;
        case 'me-enabled':
          m.enabled = (el as HTMLSelectElement).value === 'true';
          return true;
      }
    }
    return false;
  }

  private wireEvents(): void {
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
      const el = e.target as HTMLElement;
      if (this.handleWizardInput(el, this.els.onboardingView)) {
        return;
      }
      this.syncFormFieldToDraft(el);
    });
    this.els.onboardingView.addEventListener('change', (e) => {
      const el = e.target as HTMLElement;
      if (this.handleWizardChange(el)) {
        return;
      }
      this.syncFormFieldToDraft(el);
    });

    this.els.configPanel.addEventListener('input', (e) => {
      const el = e.target as HTMLElement;
      if (this.handleWizardInput(el, this.els.configBody)) {
        return;
      }
      if (this.syncFormFieldToDraft(el)) {
        return;
      }
      // Update only `.picker-list` on filter keystrokes so `<input>` focus and caret never jump.
      if (el.matches('[data-shortlist-filter]') && this.providerDetail) {
        this.providerDetail.filter = (el as HTMLInputElement).value;
        const list = this.els.configBody.querySelector<HTMLElement>('.picker-list');
        if (list) {
          list.innerHTML = renderShortlistItemsHtml(this.providerDetail);
        }
      } else if (el.matches('[data-models-tab-search]') && this.state) {
        this.modelsTabFilter = (el as HTMLInputElement).value;
        const list = this.els.configBody.querySelector<HTMLElement>('.picker-list');
        if (list) {
          list.innerHTML = renderModelsTabListHtml(this.state, this.modelsTabFilter);
        }
      }
    });

    this.els.configPanel.addEventListener('change', (e) => {
      const el = e.target as HTMLElement;
      if (this.handleWizardChange(el)) {
        return;
      }
      if (this.syncFormFieldToDraft(el)) {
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

    // Quick Model sheet (update `.picker-list` in place — no `<input>` teardown)
    this.els.modelBody.addEventListener('input', (e) => {
      const el = e.target as HTMLElement;
      if (el.matches('[data-model-quick-search]') && this.state) {
        this.modelQuickFilter = (el as HTMLInputElement).value;
        const list = this.els.modelBody.querySelector<HTMLElement>('.picker-list');
        if (list) {
          list.innerHTML = renderModelQuickListHtml(this.state, this.modelQuickFilter);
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

  private handleWizardInput(el: HTMLElement, container: HTMLElement): boolean {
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
      case 'modelFilter': {
        w.modelFilter = val;
        const list = container.querySelector<HTMLElement>('.picker-list');
        if (list) {
          list.innerHTML = renderWizardModelListHtml(w);
        }
        break;
      }
    }
    return true;
  }

  private handleWizardChange(el: HTMLElement): boolean {
    if (el.matches('[data-wiz-field="customApi"]')) {
      const w = this.getWizard(el.dataset.wizMode);
      if (w) {
        w.customApi = (el as HTMLSelectElement).value as CustomProviderApi;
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
          // Wait for `config_written` from the backend (with a brief fallback timeout for older
          // backends) before opening config.json so the file already exists on disk.
          this.awaitingConfigOpen = true;
          if (this.configOpenFallbackTimer !== undefined) {
            window.clearTimeout(this.configOpenFallbackTimer);
          }
          this.configOpenFallbackTimer = window.setTimeout(() => {
            if (this.awaitingConfigOpen) {
              this.flushPendingConfigOpen();
            }
          }, 450);
          this.host.sendAtc({ type: 'write_starter_config' });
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
      this.oauth = { active: true, url: '', error: '', email: '', draftPasteUrl: '' };
      this.host.sendAtc({ type: 'chatgpt_login_start', again: oauthStart.dataset.oauthStart === 'again' });
      this.rerenderActiveViews();
      return;
    }
    if (target.closest('[data-oauth-paste]')) {
      const root = this.setupState ? this.els.onboardingView : this.els.configBody;
      const input = root.querySelector<HTMLInputElement>('#oauth-paste-input');
      const pasted = (input?.value ?? this.oauth.draftPasteUrl).trim();
      if (pasted) {
        this.oauth.draftPasteUrl = '';
        this.host.sendAtc({ type: 'chatgpt_login_paste', url: pasted });
      }
      return;
    }
    if (target.closest('[data-oauth-cancel]')) {
      this.oauth = { active: false, url: '', error: '', email: '', draftPasteUrl: '' };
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
    const refresh = target.closest<HTMLButtonElement>('[data-prov-refresh]');
    if (refresh && !refresh.disabled) {
      const name = refresh.dataset.provRefresh;
      this.host.sendAtc({ type: 'command', line: name ? `/providers refresh ${name}` : '/providers refresh' });
      return;
    }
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
      const prov = this.state?.providers?.find((p) => p.name === provOpen.dataset.provOpen);
      this.providerDetail = {
        name: provOpen.dataset.provOpen,
        subview: 'main',
        probing: false,
        probeError: '',
        probeRequestId: '',
        choices: [],
        selectedIds: new Set(),
        filter: '',
        draftApiKey: '',
        draftUrl: prov?.url ?? '',
        dirtyUrl: false,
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
      const apiKeyVal = (keyInput?.value ?? this.providerDetail?.draftApiKey ?? '').trim();
      const urlVal = (urlInput?.value ?? this.providerDetail?.draftUrl ?? '').trim();
      this.host.sendAtc({
        type: 'save_provider',
        name: saveDetailBtn.dataset.provSaveDetail,
        apiKey: apiKeyVal || undefined,
        url: urlVal || undefined,
      });
      if (this.providerDetail) {
        this.providerDetail.draftApiKey = '';
        this.providerDetail.dirtyUrl = false;
      }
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
        this.editingModel = buildModelEditStateFromEntry(prov.name, entry);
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
    if (tabEditModel?.dataset.modelsTabEdit) {
      this.openModelEditorByRef(tabEditModel.dataset.modelsTabEdit);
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

      const m = this.editingModel;
      const alias = m.isNew ? (aliasEl?.value ?? m.alias).trim() : m.alias;
      if (!alias) {
        aliasEl?.focus();
        return;
      }
      m.alias = alias;
      m.modelId = (modelIdEl?.value ?? m.modelId).trim();
      m.displayName = (displayEl?.value ?? m.displayName).trim();
      m.reasoning = reasoningEl?.value ?? m.reasoning;
      m.contextWindow = (ctxEl?.value ?? m.contextWindow).trim();
      m.webSearch = (wsEl?.value ?? m.webSearch) as 'inherit' | 'true' | 'false';
      m.enabled = (enEl?.value ?? String(m.enabled)) === 'true';
      m.saving = true;
      m.saveError = undefined;

      // Wait for backend acknowledgement (`state` or `error`) before clearing `editingModel`,
      // so validation errors keep the user's unsaved inputs intact.
      this.renderConfigSheet();
      this.host.sendAtc({
        type: 'configure_model',
        provider: m.provider,
        alias,
        modelId: m.modelId || alias,
        displayName: m.displayName,
        reasoning: m.reasoning,
        contextWindow: m.contextWindow,
        webSearch: m.webSearch === 'inherit' ? null : m.webSearch === 'true',
        enabled: m.enabled,
      });
    }
  }
}
