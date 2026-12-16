/** Typed DOM lookup helpers, IME guard, and exhaustiveness helper for the ATC webview. */

export function mustGetEl<T extends HTMLElement | SVGElement>(id: string): T {
  const el = document.getElementById(id);
  if (!el) {
    throw new Error(`Missing required ATC webview element: #${id}`);
  }
  return el as unknown as T;
}

export function mustQueryEl<T extends Element>(root: ParentNode, selector: string): T {
  const el = root.querySelector<T>(selector);
  if (!el) {
    throw new Error(`Missing required ATC webview element matching selector: ${selector}`);
  }
  return el;
}

/** True when a KeyboardEvent is part of an active CJK / dead-key IME composition session. */
export function isImeComposing(e: KeyboardEvent): boolean {
  return e.isComposing || e.keyCode === 229;
}

export function assertNever(value: never): never {
  throw new Error(`Unhandled discriminated union member: ${JSON.stringify(value)}`);
}

export interface WebviewDom {
  setupBanner: HTMLDivElement;
  initProjectBtn: HTMLButtonElement;
  restartAfterInitBtn: HTMLButtonElement;

  connectionBanner: HTMLDivElement;
  connectionBannerText: HTMLSpanElement;
  connActionBtn: HTMLButtonElement;
  connSettingsBtn: HTMLButtonElement;

  promptOverlay: HTMLDivElement;
  onboardingView: HTMLElement;
  timeline: HTMLElement;
  emptyState: HTMLDivElement;
  resumeLastCard: HTMLButtonElement;

  dockWrap: HTMLElement;
  configPanel: HTMLElement;
  configPanelBody: HTMLDivElement;
  configPanelFooter: HTMLDivElement;
  modelPanel: HTMLElement;
  modelPanelBody: HTMLDivElement;
  modelPanelManageBtn: HTMLButtonElement;
  effortPanel: HTMLElement;
  effortPanelBody: HTMLDivElement;
  costPanel: HTMLElement;
  costModelTag: HTMLSpanElement;
  costPanelBody: HTMLDivElement;
  costPanelFooter: HTMLDivElement;
  modePanel: HTMLElement;
  modePanelBody: HTMLDivElement;
  permsPanel: HTMLElement;
  permsModeTag: HTMLSpanElement;
  permsPanelBody: HTMLDivElement;
  permsPanelFooter: HTMLDivElement;
  skillsPanel: HTMLElement;
  skillsCountTag: HTMLSpanElement;
  skillsPanelBody: HTMLDivElement;
  skillsPanelFooter: HTMLDivElement;

  todosPanel: HTMLElement;
  todosProgress: HTMLSpanElement;
  todosList: HTMLUListElement;

  bgPanel: HTMLElement;
  bgSummary: HTMLSpanElement;
  bgBody: HTMLDivElement;

  popupMenu: HTMLDivElement;
  plusMenu: HTMLDivElement;

  liveTray: HTMLDivElement;
  statusChip: HTMLSpanElement;
  statusText: HTMLSpanElement;
  streamSpeed: HTMLSpanElement;
  todosChip: HTMLButtonElement;
  bgChip: HTMLButtonElement;
  grantsBadge: HTMLButtonElement;
  queuedBadge: HTMLSpanElement;

  composerEl: HTMLDivElement;
  composerImagesEl: HTMLDivElement;
  promptInput: HTMLTextAreaElement;
  suggestionTabBtn: HTMLButtonElement;
  plusBtn: HTMLButtonElement;
  modelBtn: HTMLButtonElement;
  effortBtn: HTMLButtonElement;
  contextMeter: HTMLButtonElement;
  ctxRingFill: SVGCircleElement;
  contextPct: HTMLSpanElement;
  modePill: HTMLButtonElement;
  modeLabel: HTMLSpanElement;
  configBtn: HTMLButtonElement;
  stopBtn: HTMLButtonElement;
  sendBtn: HTMLButtonElement;
  tooltipEl: HTMLDivElement;
}

export function getWebviewDom(): WebviewDom {
  return {
    setupBanner: mustGetEl<HTMLDivElement>('setup-banner'),
    initProjectBtn: mustGetEl<HTMLButtonElement>('init-project-btn'),
    restartAfterInitBtn: mustGetEl<HTMLButtonElement>('restart-after-init-btn'),

    connectionBanner: mustGetEl<HTMLDivElement>('connection-banner'),
    connectionBannerText: mustGetEl<HTMLSpanElement>('connection-banner-text'),
    connActionBtn: mustGetEl<HTMLButtonElement>('conn-action-btn'),
    connSettingsBtn: mustGetEl<HTMLButtonElement>('conn-settings-btn'),

    promptOverlay: mustGetEl<HTMLDivElement>('prompt-overlay'),
    onboardingView: mustGetEl<HTMLElement>('onboarding-view'),
    timeline: mustGetEl<HTMLElement>('timeline'),
    emptyState: mustGetEl<HTMLDivElement>('empty-state'),
    resumeLastCard: mustGetEl<HTMLButtonElement>('resume-last-card'),

    dockWrap: mustGetEl<HTMLElement>('dock-wrap'),
    configPanel: mustGetEl<HTMLElement>('config-panel'),
    configPanelBody: mustGetEl<HTMLDivElement>('config-panel-body'),
    configPanelFooter: mustGetEl<HTMLDivElement>('config-panel-footer'),
    modelPanel: mustGetEl<HTMLElement>('model-panel'),
    modelPanelBody: mustGetEl<HTMLDivElement>('model-panel-body'),
    modelPanelManageBtn: mustGetEl<HTMLButtonElement>('model-panel-manage-btn'),
    effortPanel: mustGetEl<HTMLElement>('effort-panel'),
    effortPanelBody: mustGetEl<HTMLDivElement>('effort-panel-body'),
    costPanel: mustGetEl<HTMLElement>('cost-panel'),
    costModelTag: mustGetEl<HTMLSpanElement>('cost-model-tag'),
    costPanelBody: mustGetEl<HTMLDivElement>('cost-panel-body'),
    costPanelFooter: mustGetEl<HTMLDivElement>('cost-panel-footer'),
    modePanel: mustGetEl<HTMLElement>('mode-panel'),
    modePanelBody: mustGetEl<HTMLDivElement>('mode-panel-body'),
    permsPanel: mustGetEl<HTMLElement>('perms-panel'),
    permsModeTag: mustGetEl<HTMLSpanElement>('perms-mode-tag'),
    permsPanelBody: mustGetEl<HTMLDivElement>('perms-panel-body'),
    permsPanelFooter: mustGetEl<HTMLDivElement>('perms-panel-footer'),
    skillsPanel: mustGetEl<HTMLElement>('skills-panel'),
    skillsCountTag: mustGetEl<HTMLSpanElement>('skills-count-tag'),
    skillsPanelBody: mustGetEl<HTMLDivElement>('skills-panel-body'),
    skillsPanelFooter: mustGetEl<HTMLDivElement>('skills-panel-footer'),

    todosPanel: mustGetEl<HTMLElement>('todos-panel'),
    todosProgress: mustGetEl<HTMLSpanElement>('todos-progress'),
    todosList: mustGetEl<HTMLUListElement>('todos-list'),

    bgPanel: mustGetEl<HTMLElement>('bg-panel'),
    bgSummary: mustGetEl<HTMLSpanElement>('bg-summary'),
    bgBody: mustGetEl<HTMLDivElement>('bg-body'),

    popupMenu: mustGetEl<HTMLDivElement>('popup-menu'),
    plusMenu: mustGetEl<HTMLDivElement>('plus-menu'),

    liveTray: mustGetEl<HTMLDivElement>('live-tray'),
    statusChip: mustGetEl<HTMLSpanElement>('status-chip'),
    statusText: mustGetEl<HTMLSpanElement>('status-text'),
    streamSpeed: mustGetEl<HTMLSpanElement>('stream-speed'),
    todosChip: mustGetEl<HTMLButtonElement>('todos-chip'),
    bgChip: mustGetEl<HTMLButtonElement>('bg-chip'),
    grantsBadge: mustGetEl<HTMLButtonElement>('grants-badge'),
    queuedBadge: mustGetEl<HTMLSpanElement>('queued-badge'),

    composerEl: mustGetEl<HTMLDivElement>('composer'),
    composerImagesEl: mustGetEl<HTMLDivElement>('composer-images'),
    promptInput: mustGetEl<HTMLTextAreaElement>('prompt-input'),
    suggestionTabBtn: mustGetEl<HTMLButtonElement>('suggestion-tab-btn'),
    plusBtn: mustGetEl<HTMLButtonElement>('plus-btn'),
    modelBtn: mustGetEl<HTMLButtonElement>('model-btn'),
    effortBtn: mustGetEl<HTMLButtonElement>('effort-btn'),
    contextMeter: mustGetEl<HTMLButtonElement>('context-meter'),
    ctxRingFill: mustGetEl<SVGCircleElement>('ctx-ring-fill'),
    contextPct: mustGetEl<HTMLSpanElement>('context-pct'),
    modePill: mustGetEl<HTMLButtonElement>('mode-pill'),
    modeLabel: mustGetEl<HTMLSpanElement>('mode-label'),
    configBtn: mustGetEl<HTMLButtonElement>('config-btn'),
    stopBtn: mustGetEl<HTMLButtonElement>('stop-btn'),
    sendBtn: mustGetEl<HTMLButtonElement>('send-btn'),
    tooltipEl: mustGetEl<HTMLDivElement>('atc-tooltip'),
  };
}
