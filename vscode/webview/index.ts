import { formatCompactTokens } from '../src/format';
import {
  ClientMessage,
  ConnectionStatus,
  HostToWebviewMessage,
  StateEvent,
  WebviewToHostMessage,
} from '../src/protocol';
import { ComposerController } from './composer';
import { assertNever, getWebviewDom, isImeComposing } from './dom';
import { dispatchServerEvent } from './events';
import { PromptCardsController } from './prompts';
import { SettingsUiController } from './settingsUi';
import { SheetsController } from './sheets';
import { TimelineController } from './timeline';
import { initTooltip } from './tooltip';

interface VsCodeApi {
  postMessage(message: WebviewToHostMessage): void;
}

declare function acquireVsCodeApi(): VsCodeApi;

const vscode = acquireVsCodeApi();
const dom = getWebviewDom();
const RING_CIRCUMFERENCE = 37.7;

initTooltip(dom.tooltipEl);

// ── Shared Top-Level Session State ──────────────────────────────────

let currentState: StateEvent | undefined;
let lastStateRevision = -1;
let hasConnectedOnce = false;
let lastLaunchInfo = '';
let lastConnectionStatus: ConnectionStatus = 'stopped';
let autoRestartAfterProjectInit = false;

function sendAtc(payload: ClientMessage): void {
  vscode.postMessage({ type: 'send_atc', payload });
}

function postHost(msg: WebviewToHostMessage): void {
  vscode.postMessage(msg);
}

function syncTrayVisibility(): void {
  const hasVisible =
    !dom.statusChip.classList.contains('hidden') ||
    !dom.todosChip.classList.contains('hidden') ||
    !dom.bgChip.classList.contains('hidden') ||
    !dom.grantsBadge.classList.contains('hidden') ||
    !dom.queuedBadge.classList.contains('hidden');
  dom.liveTray.classList.toggle('hidden', !hasVisible);
}

function setLiveStatus(text: string): void {
  if (!text) {
    dom.statusChip.classList.add('hidden');
  } else {
    dom.statusText.textContent = text;
    dom.statusChip.classList.remove('hidden');
  }
  syncTrayVisibility();
}

function cycleSandboxMode(): void {
  const cur = currentState?.mode;
  const next = cur === 'full' ? 'readonly' : cur === 'read-only' ? 'local' : 'full';
  sendAtc({ type: 'set_mode', mode: next });
}

// ── Feature Controllers ─────────────────────────────────────────────

let composer!: ComposerController;
let prompts!: PromptCardsController;

const sheets = new SheetsController(dom, {
  sendAtc,
  postHost,
  getState: () => currentState,
  closeMenusAndPopups: () => {
    composer.closePlusMenu();
    composer.hidePopup();
  },
  syncTrayVisibility,
  fillComposerCommand: (text) => composer.replaceInput(text),
  requestProjectInitAndRestart: () => {
    autoRestartAfterProjectInit = true;
    sendAtc({ type: 'init_project' });
  },
});

const settingsUi = new SettingsUiController(
  {
    onboardingView: dom.onboardingView,
    timeline: dom.timeline,
    dockWrap: dom.dockWrap,
    configPanel: dom.configPanel,
    configBody: dom.configPanelBody,
    configFooter: dom.configPanelFooter,
    modelPanel: dom.modelPanel,
    modelBody: dom.modelPanelBody,
    effortPanel: dom.effortPanel,
    effortBody: dom.effortPanelBody,
  },
  {
    sendAtc,
    postHost,
    closeSheets: () => sheets.setActiveSheet(null),
    openConfigTab: (tab) => sheets.openConfigTab(tab),
    openPermissions: () => sheets.setActiveSheet('perms'),
    getConnectionInfo: () => ({ status: lastConnectionStatus, launchInfo: lastLaunchInfo }),
  }
);
sheets.attachSettingsUi(settingsUi);

const timeline = new TimelineController(dom.timeline, dom.emptyState, {
  sendAtc,
  postHost,
  setLiveStatus,
  openPermissions: () => sheets.setActiveSheet('perms'),
  insertCodeIntoComposer: (code) => composer.insertCodeForRun(code),
  expireTurnPrompts: (label) => prompts.expireAllOpenPrompts(label, false),
});

prompts = new PromptCardsController(dom.promptOverlay, {
  sendAtc,
  getConnectionStatus: () => lastConnectionStatus,
  isOnboardingVisible: () => settingsUi.isOnboardingVisible,
  mountInRailOrTimeline: (card) => {
    if (!timeline.mountPromptStepInRail(card)) {
      timeline.appendCardToTimeline(card);
    }
  },
});

composer = new ComposerController(dom, {
  sendAtc,
  postHost,
  getState: () => currentState,
  getConnectionStatus: () => lastConnectionStatus,
  getActiveSheet: () => sheets.current,
  setActiveSheet: (next) => sheets.setActiveSheet(next),
  isExpandedView: () => timeline.isExpandedView,
  toggleExpandedView: () => timeline.toggleExpandedView(),
  cycleSandboxMode,
  appendNotice: (kind, msg) => timeline.appendNotice(kind, msg),
});

// ── State & Connection Application ──────────────────────────────────

function updateBusyUI(busy: boolean): void {
  composer.setBusy(busy);
  if (!busy) {
    dom.statusChip.classList.add('hidden');
    syncTrayVisibility();
  }
}

function applyState(state: StateEvent): void {
  // Discard out-of-order state snapshots when monotonic revisions are present.
  if (state.revision !== undefined) {
    if (state.revision < lastStateRevision) {
      return;
    }
    lastStateRevision = state.revision;
  }

  hasConnectedOnce = true;
  currentState = state;
  if (state.imageLimits) {
    composer.setImageLimits(state.imageLimits);
  }
  updateBusyUI(state.busy);

  dom.modeLabel.textContent = state.mode;
  dom.modePill.className = `mode-btn mode-${state.mode}${sheets.current === 'mode' ? ' active' : ''}`;
  dom.modePill.dataset.tip = `Sandbox mode: ${state.mode}`;
  dom.modePill.dataset.tipSub = `${state.modeDescription} · Click to choose · Shift+Tab to cycle`;

  const modelName = state.model.displayName ?? state.model.label;
  dom.modelBtn.textContent = state.model.unavailableReason ? `${modelName} · Unavailable` : modelName;
  dom.modelBtn.dataset.tip = `Model: ${state.model.ref}`;
  dom.modelBtn.dataset.tipSub = `${state.model.unavailableReason ?? state.model.description} · Click to switch (/model)`;

  if (state.model.efforts.length > 0) {
    dom.effortBtn.textContent = state.model.effort || 'default';
    dom.effortBtn.classList.remove('hidden');
    dom.effortBtn.dataset.tip = `Reasoning effort: ${state.model.effort || 'default'}`;
    dom.effortBtn.dataset.tipSub = `Options: ${state.model.efforts.join(', ')} · Click to change (/effort)`;
  } else {
    dom.effortBtn.classList.add('hidden');
  }

  const ctxTokens = Math.max(0, state.context.tokens ?? 0);
  const ctxWindow = state.context.window ?? 0;
  dom.contextMeter.classList.remove('hidden');
  if (ctxWindow > 0) {
    const ratio = Math.max(0, Math.min(1, ctxTokens / ctxWindow));
    const pct = Math.round(ratio * 100);
    const visualRatio = ctxTokens > 0 ? Math.max(ratio, 0.06) : 0;
    dom.contextPct.textContent = `${pct}%`;
    dom.ctxRingFill.style.strokeDashoffset = (RING_CIRCUMFERENCE * (1 - visualRatio)).toFixed(2);
    dom.contextMeter.classList.remove('is-unbounded');
    dom.contextMeter.classList.toggle('is-warn', pct >= 70 && pct < 90);
    dom.contextMeter.classList.toggle('is-high', pct >= 90);
    dom.contextMeter.dataset.tip = `Context: ${pct}% (${formatCompactTokens(ctxTokens)} / ${formatCompactTokens(ctxWindow)})`;
    dom.contextMeter.dataset.tipSub = 'Click to open Usage & Context breakdown';
  } else {
    dom.contextPct.textContent = ctxTokens > 0 ? `~${formatCompactTokens(ctxTokens)}` : 'ctx';
    dom.ctxRingFill.style.strokeDashoffset = RING_CIRCUMFERENCE.toFixed(2);
    dom.contextMeter.classList.add('is-unbounded');
    dom.contextMeter.classList.remove('is-warn', 'is-high');
    dom.contextMeter.dataset.tip =
      ctxTokens > 0 ? `Context: ~${formatCompactTokens(ctxTokens)} tokens` : 'Context & Token Usage';
    dom.contextMeter.dataset.tipSub = 'No context window configured · Click for Usage & Context';
  }

  const showSetup = !state.cwdReadable && !state.projectConfigExists;
  dom.setupBanner.classList.toggle('hidden', !showSetup);
  if (!showSetup) {
    dom.initProjectBtn.classList.remove('hidden');
    dom.restartAfterInitBtn.classList.add('hidden');
  }

  // Older backends rely on this card. Current ones handle the startup choice themselves.
  dom.resumeLastCard.classList.toggle('hidden', !state.hasAutoSave || state.settings?.startup !== undefined);

  if (state.sessionGrants.length > 0) {
    dom.grantsBadge.textContent = `${state.sessionGrants.length} grant${state.sessionGrants.length === 1 ? '' : 's'}`;
    dom.grantsBadge.classList.remove('hidden');
    dom.grantsBadge.dataset.tip = `${state.sessionGrants.length} temporary session grant${state.sessionGrants.length === 1 ? '' : 's'}`;
    dom.grantsBadge.dataset.tipSub = 'Click to inspect or revoke grants';
  } else {
    dom.grantsBadge.classList.add('hidden');
  }

  const bgCount = state.processes.count + state.monitors.count;
  if (bgCount > 0) {
    const parts: string[] = [];
    if (state.processes.count > 0) {
      parts.push(`${state.processes.count}p`);
    }
    if (state.monitors.count > 0) {
      parts.push(`${state.monitors.count}m`);
    }
    dom.bgChip.innerHTML = `<span class="bg-live-dot"></span><span>${parts.join(' · ')}</span>`;
    dom.bgChip.classList.remove('hidden');
    dom.bgChip.dataset.tip = `${state.processes.count} process${state.processes.count === 1 ? '' : 'es'}, ${state.monitors.count} monitor${state.monitors.count === 1 ? '' : 's'}`;
    dom.bgChip.dataset.tipSub = 'Click to open Background sheet (Kill / Stop)';
  } else {
    dom.bgChip.classList.add('hidden');
    if (sheets.current === 'bg') {
      sheets.setActiveSheet(null);
    }
  }

  if (state.queuedInputs && state.queuedInputs > 0) {
    dom.queuedBadge.textContent = `${state.queuedInputs} queued`;
    dom.queuedBadge.classList.remove('hidden');
  } else {
    dom.queuedBadge.classList.add('hidden');
  }

  sheets.refreshForState(state);
  settingsUi.setState(state);
  syncTrayVisibility();
}

function applyConnection(status: ConnectionStatus, message?: string, launchInfo?: string): void {
  lastConnectionStatus = status;
  if (launchInfo) {
    lastLaunchInfo = launchInfo;
  }

  if (status !== 'ready') {
    prompts.expireAllOpenPrompts(status === 'error' ? 'Disconnected' : 'Expired', true);
    updateBusyUI(false);
  }

  if (status === 'stopped' || status === 'error') {
    timeline.handleDisconnect(status === 'error' ? 'disconnected' : 'stopped');
    currentState = undefined;
    lastStateRevision = -1;
    dom.modelBtn.textContent = status === 'error' ? 'Disconnected' : 'Stopped';
    dom.effortBtn.classList.add('hidden');
    dom.grantsBadge.classList.add('hidden');
    dom.bgChip.classList.add('hidden');
    dom.queuedBadge.classList.add('hidden');
    syncTrayVisibility();
    settingsUi.setState(undefined);
  }

  if (status === 'ready') {
    dom.connectionBanner.classList.add('hidden');
    settingsUi.setLaunchError(undefined);
  } else if (status === 'starting') {
    timeline.clearTimeline();
    composer.setSuggestion(null);
    dom.connectionBanner.classList.remove('hidden', 'is-error');
    dom.connectionBannerText.textContent = message ?? `Starting ATC${launchInfo ? ` (${launchInfo})` : ''}…`;
    dom.connActionBtn.classList.add('hidden');
    dom.connSettingsBtn.classList.add('hidden');
    dom.modelBtn.textContent = 'Connecting…';
    settingsUi.setLaunchError(undefined);
  } else if (status === 'error') {
    const msg = message ?? 'ATC backend stopped with an error.';
    if (!hasConnectedOnce) {
      dom.connectionBanner.classList.add('hidden');
      settingsUi.setLaunchError(msg);
    } else {
      dom.connectionBanner.classList.remove('hidden');
      dom.connectionBanner.classList.add('is-error');
      dom.connectionBannerText.textContent = msg;
      dom.connActionBtn.textContent = 'Restart';
      dom.connActionBtn.classList.remove('hidden');
      dom.connSettingsBtn.classList.remove('hidden');
    }
  } else {
    dom.connectionBanner.classList.remove('hidden', 'is-error');
    dom.connectionBannerText.textContent = message ?? 'ATC backend is not running.';
    dom.connActionBtn.textContent = 'Start ATC';
    dom.connActionBtn.classList.remove('hidden');
    dom.connSettingsBtn.classList.remove('hidden');
  }
}

// ── Global Shortcuts, Banners & Extension Host Messages ─────────────

window.addEventListener('keydown', (e) => {
  if (isImeComposing(e)) {
    return;
  }
  if (e.ctrlKey && !e.metaKey && !e.altKey && e.key.toLowerCase() === 'o') {
    e.preventDefault();
    timeline.toggleExpandedView();
  } else if (e.key === 'Escape' && (sheets.current !== null || composer.isPlusMenuOpen)) {
    sheets.setActiveSheet(null);
    composer.closePlusMenu();
  }
});

document.addEventListener('mousedown', (e) => {
  const target = e.target as Node;
  if (!dom.dockWrap.contains(target)) {
    if (sheets.current !== null) {
      sheets.setActiveSheet(null);
    }
    if (composer.isPlusMenuOpen) {
      composer.closePlusMenu();
    }
  }
});

dom.initProjectBtn.addEventListener('click', () => {
  autoRestartAfterProjectInit = true;
  sendAtc({ type: 'init_project' });
});

dom.restartAfterInitBtn.addEventListener('click', () => {
  dom.restartAfterInitBtn.classList.add('hidden');
  dom.initProjectBtn.classList.remove('hidden');
  postHost({ type: 'restart_backend' });
});

dom.connActionBtn.addEventListener('click', () => {
  if (dom.connectionBanner.classList.contains('is-error')) {
    postHost({ type: 'restart_backend' });
  } else {
    postHost({ type: 'start_backend' });
  }
});

dom.connSettingsBtn.addEventListener('click', () => {
  postHost({ type: 'run_vscode_command', command: 'workbench.action.openSettings' });
});

const eventCtx = {
  dom,
  timeline,
  prompts,
  composer,
  sheets,
  settingsUi,
  applyState,
  updateBusyUI,
  setLiveStatus,
  postHost,
  consumeAutoRestartAfterProjectInit: () => {
    if (!autoRestartAfterProjectInit) {
      return false;
    }
    autoRestartAfterProjectInit = false;
    return true;
  },
};

window.addEventListener('message', (event: MessageEvent<HostToWebviewMessage>) => {
  const msg = event.data;
  switch (msg.type) {
    case 'connection':
      applyConnection(msg.status, msg.message, msg.launchInfo);
      break;
    case 'atc_event':
      dispatchServerEvent(msg.event, eventCtx);
      break;
    case 'insert_input':
      composer.insertText(msg.text, msg.submit);
      break;
    case 'open_panel':
      if (msg.panel === 'cost') {
        sheets.setActiveSheet('cost');
      } else if (msg.panel === 'permissions') {
        sheets.setActiveSheet('perms');
      } else if (msg.panel === 'skills') {
        sheets.setActiveSheet('skills');
      } else {
        sheets.openConfigTab(msg.panel);
      }
      break;
    case 'file_matches':
      composer.handleFileMatches(msg.query, msg.files);
      break;
    case 'active_editor_context':
      composer.insertText(msg.snippet, false);
      break;
    case 'attached_images':
      for (const img of msg.images) {
        composer.addPendingImage(img);
      }
      dom.promptInput.focus();
      break;
    default:
      assertNever(msg);
  }
});

// Signal extension host that webview is mounted and ready for state/events.
postHost({ type: 'webview_ready' });
