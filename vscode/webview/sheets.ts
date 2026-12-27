import {
  ClientMessage,
  ModeArg,
  SessionGrantKind,
  StateEvent,
  TodoItem,
  WebviewToHostMessage,
} from '../src/protocol';
import { WebviewDom } from './dom';
import { escapeHtml } from './highlight';
import { ConfigTab, SettingsUiController } from './settingsUi';
import { renderCostSheetBodyHtml, renderCostSheetFooterHtml } from './sheets/costSheet';
import {
  renderBackgroundRowsHtml,
  renderModeSheetHtml,
  renderTaskNotesHtml,
  renderTodoListHtml,
} from './sheets/miscSheets';
import { renderPermsSheetBodyHtml, renderPermsSheetFooterHtml } from './sheets/permsSheet';
import {
  formatSkillsCountTag,
  renderSkillsSheetBodyHtml,
  renderSkillsSheetFooterHtml,
  skillKey,
} from './sheets/skillsSheet';

export type SheetKind = 'config' | 'model' | 'effort' | 'cost' | 'mode' | 'perms' | 'skills' | 'todos' | 'bg' | null;

function isSessionGrantKind(value: string | undefined): value is SessionGrantKind {
  return value === 'file' || value === 'memory' || value === 'command' || value === 'host';
}

export interface SheetsHost {
  sendAtc(payload: ClientMessage): void;
  postHost(msg: WebviewToHostMessage): void;
  getState(): StateEvent | undefined;
  closeMenusAndPopups(): void;
  syncTrayVisibility(): void;
  fillComposerCommand(text: string): void;
  requestProjectInitAndRestart(): void;
}

/** Manages floating overlay sheets above the composer (Config, Model, Effort, Cost, Mode, Permissions, Skills, Tasks, Background). */
export class SheetsController {
  private activeSheet: SheetKind = null;
  private pendingDeleteSkillKey: string | null = null;
  private settingsUi: SettingsUiController | undefined;

  constructor(
    private readonly dom: WebviewDom,
    private readonly host: SheetsHost
  ) {
    this.wireEvents();
  }

  attachSettingsUi(settingsUi: SettingsUiController): void {
    this.settingsUi = settingsUi;
  }

  get current(): SheetKind {
    return this.activeSheet;
  }

  setActiveSheet(next: SheetKind): void {
    if (next !== null) {
      this.host.closeMenusAndPopups();
    }
    this.activeSheet = next;
    if (this.activeSheet !== 'skills') {
      this.pendingDeleteSkillKey = null;
    }

    this.dom.configPanel.classList.toggle('hidden', this.activeSheet !== 'config');
    this.dom.modelPanel.classList.toggle('hidden', this.activeSheet !== 'model');
    this.dom.effortPanel.classList.toggle('hidden', this.activeSheet !== 'effort');
    this.dom.costPanel.classList.toggle('hidden', this.activeSheet !== 'cost');
    this.dom.modePanel.classList.toggle('hidden', this.activeSheet !== 'mode');
    this.dom.permsPanel.classList.toggle('hidden', this.activeSheet !== 'perms');
    this.dom.skillsPanel.classList.toggle('hidden', this.activeSheet !== 'skills');
    this.dom.todosPanel.classList.toggle('hidden', this.activeSheet !== 'todos');
    this.dom.bgPanel.classList.toggle('hidden', this.activeSheet !== 'bg');

    this.dom.configBtn.classList.toggle('active', this.activeSheet === 'config');
    this.dom.configBtn.setAttribute('aria-expanded', String(this.activeSheet === 'config'));
    this.dom.modelBtn.classList.toggle('active', this.activeSheet === 'model');
    this.dom.effortBtn.classList.toggle('active', this.activeSheet === 'effort');
    this.dom.contextMeter.classList.toggle('active', this.activeSheet === 'cost');
    this.dom.contextMeter.setAttribute('aria-expanded', String(this.activeSheet === 'cost'));
    this.dom.modePill.classList.toggle('active', this.activeSheet === 'mode');
    this.dom.modePill.setAttribute('aria-expanded', String(this.activeSheet === 'mode'));
    this.dom.grantsBadge.classList.toggle('active', this.activeSheet === 'perms');
    this.dom.todosChip.classList.toggle('active', this.activeSheet === 'todos');
    this.dom.bgChip.classList.toggle('active', this.activeSheet === 'bg');

    const state = this.host.getState();
    if (this.activeSheet === 'config') {
      this.settingsUi?.renderConfigSheet();
    } else if (this.activeSheet === 'model') {
      this.settingsUi?.renderModelQuickSheet();
      const search = this.dom.modelPanelBody.querySelector<HTMLInputElement>('[data-model-quick-search]');
      search?.focus();
    } else if (this.activeSheet === 'effort') {
      this.settingsUi?.renderEffortQuickSheet();
    } else if (this.activeSheet === 'cost') {
      if (state) {
        this.renderCostSheet(state);
      }
      this.host.sendAtc({ type: 'get_state' });
    } else if (this.activeSheet === 'mode') {
      this.renderModeSheet(state);
    } else if (this.activeSheet === 'perms') {
      if (state) {
        this.renderPermsSheet(state);
      }
      this.host.sendAtc({ type: 'get_state' });
    } else if (this.activeSheet === 'skills') {
      if (state) {
        this.renderSkillsSheet(state);
      }
      this.host.sendAtc({ type: 'get_state' });
    }
  }

  toggleSheet(sheet: Exclude<SheetKind, null>): void {
    this.setActiveSheet(this.activeSheet === sheet ? null : sheet);
  }

  openConfigTab(tab: ConfigTab): void {
    this.setActiveSheet('config');
    this.settingsUi?.setTab(tab);
  }

  refreshForState(state: StateEvent): void {
    this.renderTodos(state.todos, state.task);
    this.renderBackgroundPanel(state);
    if (this.activeSheet === 'cost') {
      this.renderCostSheet(state);
    } else if (this.activeSheet === 'mode') {
      this.renderModeSheet(state);
    } else if (this.activeSheet === 'perms') {
      this.renderPermsSheet(state);
    } else if (this.activeSheet === 'skills') {
      this.renderSkillsSheet(state);
    }
  }

  renderCostSheet(state: StateEvent): void {
    this.dom.costModelTag.textContent = state.model.ref;
    this.dom.costPanelBody.innerHTML = renderCostSheetBodyHtml(state);

    // Apply dynamic chart dimensions via DOM properties rather than inline `style="..."` HTML
    // attributes so strict webview CSP (`style-src ${cspSource}`) never drops bar geometry.
    for (const el of Array.from(this.dom.costPanelBody.querySelectorAll<HTMLElement>('[data-bar-width]'))) {
      const val = Number.parseFloat(el.dataset.barWidth ?? '');
      if (Number.isFinite(val)) {
        el.style.width = `${Math.max(0, Math.min(100, val))}%`;
      }
    }
    for (const el of Array.from(this.dom.costPanelBody.querySelectorAll<HTMLElement>('[data-bar-left]'))) {
      const val = Number.parseFloat(el.dataset.barLeft ?? '');
      if (Number.isFinite(val)) {
        el.style.left = `${Math.max(0, Math.min(100, val))}%`;
      }
    }

    this.dom.costPanelFooter.innerHTML = renderCostSheetFooterHtml(state.busy);
  }

  renderModeSheet(state?: StateEvent): void {
    this.dom.modePanelBody.innerHTML = renderModeSheetHtml(state?.mode ?? 'full');
  }

  renderPermsSheet(state: StateEvent): void {
    this.dom.permsModeTag.textContent = state.mode;
    this.dom.permsPanelBody.innerHTML = renderPermsSheetBodyHtml(state);
    this.dom.permsPanelFooter.innerHTML = renderPermsSheetFooterHtml(state.mode);
  }

  renderSkillsSheet(state: StateEvent): void {
    const skills = state.skills ?? [];
    this.dom.skillsCountTag.textContent = formatSkillsCountTag(skills);
    if (this.pendingDeleteSkillKey && !skills.some((s) => skillKey(s) === this.pendingDeleteSkillKey)) {
      this.pendingDeleteSkillKey = null;
    }
    this.dom.skillsPanelBody.innerHTML = renderSkillsSheetBodyHtml(skills, this.pendingDeleteSkillKey);
    this.dom.skillsPanelFooter.innerHTML = renderSkillsSheetFooterHtml();
  }

  renderTodos(items: TodoItem[], task = this.host.getState()?.task): void {
    const notes = renderTaskNotesHtml(task);
    if (items.length === 0 && !notes) {
      this.dom.todosChip.classList.add('hidden');
      this.dom.todosList.innerHTML = '';
      this.dom.todosProgress.textContent = '';
      if (this.activeSheet === 'todos') {
        this.setActiveSheet(null);
      }
      this.host.syncTrayVisibility();
      return;
    }

    const doneCount = items.filter((t) => t.status === 'Done').length;
    const activeTask = items.find((t) => t.status === 'InProgress');
    this.dom.todosProgress.textContent = items.length ? `${doneCount}/${items.length}` : '';

    const glyph = activeTask ? '◐' : doneCount === items.length ? '✓' : '○';
    const summaryHtml = activeTask
      ? `<span>${glyph} ${doneCount}/${items.length}</span><span class="tray-chip-text">· ${escapeHtml(activeTask.text)}</span>`
      : `<span>${glyph} ${doneCount}/${items.length} tasks</span>`;
    this.dom.todosChip.innerHTML = items.length ? summaryHtml : 'Task notes';
    this.dom.todosChip.classList.remove('hidden');
    this.dom.todosChip.dataset.tip = items.length ? `Tasks: ${doneCount} of ${items.length} done` : 'Task notes';
    this.dom.todosChip.dataset.tipSub = activeTask
      ? `In progress: ${activeTask.text} · Click for full list`
      : notes
        ? 'Click to view task notes'
        : 'Click to view task checklist';

    this.dom.todosList.innerHTML = renderTodoListHtml(items, notes);
    this.host.syncTrayVisibility();
  }

  renderBackgroundPanel(state: StateEvent): void {
    const { summary, html } = renderBackgroundRowsHtml(state);
    this.dom.bgSummary.textContent = summary;
    this.dom.bgBody.innerHTML = html;
  }

  private wireEvents(): void {
    this.dom.modePill.addEventListener('click', () => this.toggleSheet('mode'));
    this.dom.modelBtn.addEventListener('click', () => this.toggleSheet('model'));
    this.dom.effortBtn.addEventListener('click', () => this.toggleSheet('effort'));
    this.dom.modelPanelManageBtn.addEventListener('click', () => this.openConfigTab('providers'));
    this.dom.contextMeter.addEventListener('click', () => this.toggleSheet('cost'));
    this.dom.configBtn.addEventListener('click', () => this.toggleSheet('config'));
    this.dom.todosChip.addEventListener('click', () => this.toggleSheet('todos'));
    this.dom.bgChip.addEventListener('click', () => this.toggleSheet('bg'));
    this.dom.grantsBadge.addEventListener('click', () => this.toggleSheet('perms'));

    for (const btn of Array.from(this.dom.dockWrap.querySelectorAll<HTMLButtonElement>('[data-close-sheet]'))) {
      btn.addEventListener('click', () => this.setActiveSheet(null));
    }

    this.dom.costPanel.addEventListener('click', (e) => {
      const target = e.target as HTMLElement;
      const state = this.host.getState();
      if (target.closest('[data-cost-compact]')) {
        this.setActiveSheet(null);
        this.host.sendAtc({ type: 'compact', instructions: '' });
        return;
      }
      if (target.closest('[data-cost-set-window]')) {
        if (state && this.settingsUi?.openModelEditorByRef(state.model.ref, false)) {
          this.setActiveSheet('config');
          const ctxInput = this.dom.configPanelBody.querySelector<HTMLInputElement>('#me-contextWindow');
          ctxInput?.focus();
        } else {
          this.openConfigTab('models');
        }
        return;
      }
      if (target.closest('[data-cost-model-settings]')) {
        this.openConfigTab('models');
      }
    });

    this.dom.modePanelBody.addEventListener('click', (e) => {
      const target = e.target as HTMLElement;
      if (target.closest('[data-mode-open-perms]')) {
        this.setActiveSheet('perms');
        return;
      }
      const btn = target.closest<HTMLButtonElement>('[data-select-mode]');
      if (!btn?.dataset.selectMode) {
        return;
      }
      const selectedId = btn.dataset.modeId;
      const modeArg = btn.dataset.selectMode as ModeArg;
      this.setActiveSheet(null);
      if (selectedId !== this.host.getState()?.mode) {
        this.host.sendAtc({ type: 'set_mode', mode: modeArg });
      }
    });

    this.dom.permsPanel.addEventListener('click', (e) => {
      const target = e.target as HTMLElement;
      const revokeBtn = target.closest<HTMLButtonElement>('[data-revoke-grant]');
      if (revokeBtn?.dataset.revokeGrant) {
        const rawKind = revokeBtn.dataset.revokeKind;
        const kind = isSessionGrantKind(rawKind) ? rawKind : undefined;
        const grantTarget = revokeBtn.dataset.revokeTarget;
        const access = revokeBtn.dataset.revokeAccess;
        const idx = Number.parseInt(revokeBtn.dataset.revokeGrant, 10);
        if (kind && grantTarget) {
          this.host.sendAtc({ type: 'revoke_grant', kind, target: grantTarget, access });
        } else if (Number.isFinite(idx)) {
          this.host.sendAtc({ type: 'revoke_grant', index: idx });
        }
        return;
      }
      if (target.closest('[data-revoke-all-grants]')) {
        this.host.sendAtc({ type: 'revoke_grant', all: true });
        return;
      }
      if (target.closest('[data-perms-init-project]')) {
        this.host.requestProjectInitAndRestart();
        return;
      }
      if (target.closest('[data-perms-switch-mode]')) {
        this.setActiveSheet('mode');
        return;
      }
      if (target.closest('[data-perms-open-config]')) {
        this.setActiveSheet(null);
        this.host.postHost({ type: 'run_vscode_command', command: 'atc.openConfig' });
      }
    });

    this.dom.skillsPanel.addEventListener('click', (e) => {
      const target = e.target as HTMLElement;
      const state = this.host.getState();

      const toggleBtn = target.closest<HTMLButtonElement>('[data-skill-toggle]');
      if (toggleBtn?.dataset.skillName && toggleBtn.dataset.skillSource) {
        const enabled = toggleBtn.dataset.skillEnabled !== 'true';
        const source = toggleBtn.dataset.skillSource === 'project' ? 'project' : 'user';
        this.pendingDeleteSkillKey = null;
        this.host.sendAtc({ type: 'toggle_skill', name: toggleBtn.dataset.skillName, source, enabled });
        return;
      }

      const armBtn = target.closest<HTMLButtonElement>('[data-skill-delete-arm]');
      if (armBtn?.dataset.skillDeleteArm) {
        this.pendingDeleteSkillKey = armBtn.dataset.skillDeleteArm;
        if (state) {
          this.renderSkillsSheet(state);
        }
        return;
      }

      if (target.closest('[data-skill-delete-cancel]')) {
        this.pendingDeleteSkillKey = null;
        if (state) {
          this.renderSkillsSheet(state);
        }
        return;
      }

      const confirmBtn = target.closest<HTMLButtonElement>('[data-skill-delete-confirm]');
      if (confirmBtn?.dataset.skillName && confirmBtn.dataset.skillSource) {
        const source = confirmBtn.dataset.skillSource === 'project' ? 'project' : 'user';
        this.pendingDeleteSkillKey = null;
        this.host.sendAtc({ type: 'delete_skill', name: confirmBtn.dataset.skillName, source });
        return;
      }

      const runBtn = target.closest<HTMLButtonElement>('[data-skill-run]');
      if (runBtn?.dataset.skillRun) {
        this.setActiveSheet(null);
        this.host.fillComposerCommand(`${runBtn.dataset.skillRun} `);
        return;
      }

      const openFileBtn = target.closest<HTMLButtonElement>('[data-skill-open-file]');
      if (openFileBtn?.dataset.skillOpenFile) {
        this.host.postHost({ type: 'open_file', path: openFileBtn.dataset.skillOpenFile });
        return;
      }

      if (target.closest('[data-skills-refresh]')) {
        this.host.sendAtc({ type: 'get_state' });
      }
    });

    this.dom.bgBody.addEventListener('click', (e) => {
      const target = e.target as HTMLElement;
      const killBtn = target.closest<HTMLButtonElement>('[data-kill-proc]');
      if (killBtn?.dataset.killProc) {
        this.host.sendAtc({ type: 'kill_process', target: killBtn.dataset.killProc });
        return;
      }
      const stopMonBtn = target.closest<HTMLButtonElement>('[data-stop-mon]');
      if (stopMonBtn?.dataset.stopMon) {
        this.host.sendAtc({ type: 'stop_monitor', target: stopMonBtn.dataset.stopMon });
      }
    });
  }
}
