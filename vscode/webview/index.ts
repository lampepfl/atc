import {
  AskRequestEvent,
  ClientMessage,
  CommandEntry,
  ConnectionStatus,
  ContinueRequestEvent,
  HostToWebviewMessage,
  ImageAttachmentInfo,
  ImageAttachmentInput,
  ModeArg,
  MonitorItemInfo,
  PermissionRequestEvent,
  RestoredMessage,
  SandboxMode,
  ServerEvent,
  SkillInfo,
  SkillRequestEvent,
  StateEvent,
  TodoItem,
  TrustRequestEvent,
  WebviewToHostMessage,
  WorkspaceFileMatch,
} from '../src/protocol';
import { escapeHtml, highlightScala, parseDiffStartLine, renderDiffHtml } from './highlight';
import { parseMonitorMessage, renderMarkdown } from './markdown';
import { ConfigTab, SettingsUiController } from './settingsUi';

interface VsCodeApi {
  postMessage(message: WebviewToHostMessage): void;
}

declare function acquireVsCodeApi(): VsCodeApi;

const vscode = acquireVsCodeApi();

// ── DOM References ──────────────────────────────────────────────────

const setupBanner = document.getElementById('setup-banner') as HTMLDivElement;
const initProjectBtn = document.getElementById('init-project-btn') as HTMLButtonElement;
const restartAfterInitBtn = document.getElementById('restart-after-init-btn') as HTMLButtonElement;

const connectionBanner = document.getElementById('connection-banner') as HTMLDivElement;
const connectionBannerText = document.getElementById('connection-banner-text') as HTMLSpanElement;
const connActionBtn = document.getElementById('conn-action-btn') as HTMLButtonElement;
const connSettingsBtn = document.getElementById('conn-settings-btn') as HTMLButtonElement;

const promptOverlay = document.getElementById('prompt-overlay') as HTMLDivElement;
const onboardingView = document.getElementById('onboarding-view') as HTMLElement;
const timeline = document.getElementById('timeline') as HTMLElement;
const emptyState = document.getElementById('empty-state') as HTMLDivElement;
const resumeLastCard = document.getElementById('resume-last-card') as HTMLButtonElement;

const dockWrap = document.querySelector('.dock-wrap') as HTMLElement;
const configPanel = document.getElementById('config-panel') as HTMLElement;
const configPanelBody = document.getElementById('config-panel-body') as HTMLDivElement;
const configPanelFooter = document.getElementById('config-panel-footer') as HTMLDivElement;
const modelPanel = document.getElementById('model-panel') as HTMLElement;
const modelPanelBody = document.getElementById('model-panel-body') as HTMLDivElement;
const modelPanelManageBtn = document.getElementById('model-panel-manage-btn') as HTMLButtonElement;
const effortPanel = document.getElementById('effort-panel') as HTMLElement;
const effortPanelBody = document.getElementById('effort-panel-body') as HTMLDivElement;
const costPanel = document.getElementById('cost-panel') as HTMLElement;
const costModelTag = document.getElementById('cost-model-tag') as HTMLSpanElement;
const costPanelBody = document.getElementById('cost-panel-body') as HTMLDivElement;
const costPanelFooter = document.getElementById('cost-panel-footer') as HTMLDivElement;
const modePanel = document.getElementById('mode-panel') as HTMLElement;
const modePanelBody = document.getElementById('mode-panel-body') as HTMLDivElement;
const permsPanel = document.getElementById('perms-panel') as HTMLElement;
const permsModeTag = document.getElementById('perms-mode-tag') as HTMLSpanElement;
const permsPanelBody = document.getElementById('perms-panel-body') as HTMLDivElement;
const permsPanelFooter = document.getElementById('perms-panel-footer') as HTMLDivElement;
const skillsPanel = document.getElementById('skills-panel') as HTMLElement;
const skillsCountTag = document.getElementById('skills-count-tag') as HTMLSpanElement;
const skillsPanelBody = document.getElementById('skills-panel-body') as HTMLDivElement;
const skillsPanelFooter = document.getElementById('skills-panel-footer') as HTMLDivElement;

const todosPanel = document.getElementById('todos-panel') as HTMLElement;
const todosProgress = document.getElementById('todos-progress') as HTMLSpanElement;
const todosList = document.getElementById('todos-list') as HTMLUListElement;

const bgPanel = document.getElementById('bg-panel') as HTMLElement;
const bgSummary = document.getElementById('bg-summary') as HTMLSpanElement;
const bgBody = document.getElementById('bg-body') as HTMLDivElement;

const popupMenu = document.getElementById('popup-menu') as HTMLDivElement;
const plusMenu = document.getElementById('plus-menu') as HTMLDivElement;

const liveTray = document.getElementById('live-tray') as HTMLDivElement;
const statusChip = document.getElementById('status-chip') as HTMLSpanElement;
const statusText = document.getElementById('status-text') as HTMLSpanElement;
const todosChip = document.getElementById('todos-chip') as HTMLButtonElement;
const bgChip = document.getElementById('bg-chip') as HTMLButtonElement;
const grantsBadge = document.getElementById('grants-badge') as HTMLButtonElement;
const queuedBadge = document.getElementById('queued-badge') as HTMLSpanElement;

const composerEl = document.getElementById('composer') as HTMLDivElement;
const composerImagesEl = document.getElementById('composer-images') as HTMLDivElement;
const promptInput = document.getElementById('prompt-input') as HTMLTextAreaElement;
const suggestionTabBtn = document.getElementById('suggestion-tab-btn') as HTMLButtonElement;
const plusBtn = document.getElementById('plus-btn') as HTMLButtonElement;
const modelBtn = document.getElementById('model-btn') as HTMLButtonElement;
const effortBtn = document.getElementById('effort-btn') as HTMLButtonElement;
const contextMeter = document.getElementById('context-meter') as HTMLButtonElement;
const ctxRingFill = document.getElementById('ctx-ring-fill') as unknown as SVGCircleElement;
const contextPct = document.getElementById('context-pct') as HTMLSpanElement;
const modePill = document.getElementById('mode-pill') as HTMLButtonElement;
const modeLabel = document.getElementById('mode-label') as HTMLSpanElement;
const configBtn = document.getElementById('config-btn') as HTMLButtonElement;
const stopBtn = document.getElementById('stop-btn') as HTMLButtonElement;
const sendBtn = document.getElementById('send-btn') as HTMLButtonElement;
const tooltipEl = document.getElementById('atc-tooltip') as HTMLDivElement;

// ── UI State ────────────────────────────────────────────────────────

const DEFAULT_PLACEHOLDER = 'Ask ATC… (/ commands, @ files, paste or drop images)';
const BUSY_PLACEHOLDER = 'Steer ATC mid-turn, or Esc to stop…';
const RING_CIRCUMFERENCE = 37.7;
const MAX_PENDING_IMAGES = 10;
const MAX_WEBVIEW_IMAGE_BYTES = 25 * 1024 * 1024;

interface PendingImage {
  id: string;
  mediaType: string;
  data: string;
  dataUri: string;
  label: string;
}

const pendingImages: PendingImage[] = [];
let pendingImageSeq = 0;

type SheetKind = 'config' | 'model' | 'effort' | 'cost' | 'mode' | 'perms' | 'skills' | 'todos' | 'bg' | null;

let currentState: StateEvent | undefined;
let currentSuggestion: string | null = null;
let isBusy = false;
let expandedView = false;
let activeSheet: SheetKind = null;
let pendingDeleteSkillKey: string | null = null;
let lastLaunchInfo = '';
let lastConnectionStatus: ConnectionStatus = 'stopped';
let autoRestartAfterProjectInit = false;

const promptHistory: string[] = [];
let historyIndex = -1;
let historyDraft = '';

// ── Smart Floating Hover Tooltip Controller ─────────────────────────

let tipTimer: number | undefined;
let tipTarget: HTMLElement | null = null;

function hideTooltip(): void {
  if (tipTimer !== undefined) {
    window.clearTimeout(tipTimer);
    tipTimer = undefined;
  }
  tipTarget = null;
  tooltipEl.classList.remove('visible');
  tooltipEl.classList.add('hidden');
}

function positionTooltip(target: HTMLElement): void {
  const title = target.dataset.tip;
  if (!title) {
    hideTooltip();
    return;
  }
  const sub = target.dataset.tipSub;
  tooltipEl.innerHTML =
    `<div class="atc-tooltip-title">${escapeHtml(title)}</div>` +
    (sub ? `<div class="atc-tooltip-sub">${escapeHtml(sub)}</div>` : '');
  // Reset position before measuring so a previous right-edge anchor cannot compress width
  tooltipEl.style.left = '0px';
  tooltipEl.style.top = '0px';
  tooltipEl.classList.remove('hidden');

  const rect = target.getBoundingClientRect();
  const tipRect = tooltipEl.getBoundingClientRect();
  const pad = 8;

  let left = rect.left + rect.width / 2 - tipRect.width / 2;
  left = Math.max(pad, Math.min(left, window.innerWidth - tipRect.width - pad));

  const placeBelow = rect.top < tipRect.height + 18;
  let top = placeBelow ? rect.bottom + 6 : rect.top - tipRect.height - 6;
  top = Math.max(pad, Math.min(top, window.innerHeight - tipRect.height - pad));

  tooltipEl.style.left = `${Math.round(left)}px`;
  tooltipEl.style.top = `${Math.round(top)}px`;
  tooltipEl.classList.add('visible');
}

document.addEventListener('mouseover', (e) => {
  const target = (e.target as HTMLElement | null)?.closest<HTMLElement>('[data-tip]') ?? null;
  if (target === tipTarget) {
    return;
  }
  hideTooltip();
  if (!target) {
    return;
  }
  tipTarget = target;
  tipTimer = window.setTimeout(() => {
    if (tipTarget === target && document.contains(target)) {
      positionTooltip(target);
    }
  }, 180);
});

document.addEventListener('mouseout', (e) => {
  if (!tipTarget) {
    return;
  }
  const next = (e.relatedTarget as HTMLElement | null)?.closest<HTMLElement>('[data-tip]') ?? null;
  if (next !== tipTarget) {
    hideTooltip();
  }
});

document.addEventListener('mousedown', hideTooltip);
document.addEventListener('keydown', hideTooltip);
window.addEventListener('resize', hideTooltip);
timeline.addEventListener('scroll', hideTooltip, { passive: true });
configPanelBody.addEventListener('scroll', hideTooltip, { passive: true });
costPanelBody.addEventListener('scroll', hideTooltip, { passive: true });
permsPanelBody.addEventListener('scroll', hideTooltip, { passive: true });
skillsPanelBody.addEventListener('scroll', hideTooltip, { passive: true });

// ── Timeline Active Turn Tracking ───────────────────────────────────

interface ActiveAssistantBlock {
  step: HTMLDivElement;
  container: HTMLDivElement;
  markdown: string;
}

interface ActiveThinkingBlock {
  step: HTMLDivElement;
  dot: HTMLSpanElement;
  label: HTMLSpanElement;
  body: HTMLDivElement;
  text: string;
  startedAt: number;
  timerId: number;
}

interface ActiveToolStep {
  id: number;
  step: HTMLDivElement;
  dot: HTMLSpanElement;
  metaBadgeEl: HTMLSpanElement;
  timeEl: HTMLSpanElement;
  outRow: HTMLDivElement;
  outBox: HTMLDivElement;
  diffRow: HTMLDivElement;
  diffContainer: HTMLDivElement;
  code: string;
  diffCount: number;
  hasClassified: boolean;
}

let activeTurnRail: HTMLDivElement | undefined;
let activeAssistant: ActiveAssistantBlock | undefined;
let pendingAssistantRenderTimer: number | undefined;
let activeThinking: ActiveThinkingBlock | undefined;
let activeTool: ActiveToolStep | undefined;

interface OpenPromptEntry {
  kind: 'trust' | 'turn';
  expire: (label: string) => void;
}
const openPromptCards = new Map<string, OpenPromptEntry>();

function syncPromptOverlayVisibility(): void {
  promptOverlay.classList.toggle('hidden', promptOverlay.childElementCount === 0);
}

function mountPromptCard(card: HTMLDivElement): void {
  if (settingsUi.isOnboardingVisible) {
    promptOverlay.appendChild(card);
    syncPromptOverlayVisibility();
    promptOverlay.scrollTop = promptOverlay.scrollHeight;
  } else if (activeTurnRail) {
    // Keep interactive prompts inline inside the turn rail right after the step that requested them,
    // rather than appending to the outer timeline where subsequent turn steps would render above them.
    finishThinking();
    flushAssistantMarkdown(true);
    activeAssistant = undefined;

    const kindCls = Array.from(card.classList).find((c) => c.startsWith('kind-')) ?? '';
    const step = document.createElement('div');
    step.className = `rail-step prompt-step is-pending${kindCls ? ` ${kindCls}` : ''}`;

    const dot = document.createElement('span');
    dot.className = 'rail-dot';
    step.appendChild(dot);
    step.appendChild(card);
    activeTurnRail.appendChild(step);
    scrollToBottom(true);
  } else {
    timeline.appendChild(card);
    scrollToBottom(true);
  }
}

function finishPromptOverlayCard(card: HTMLDivElement): void {
  if (card.parentElement === promptOverlay) {
    card.remove();
    syncPromptOverlayVisibility();
  }
}

function expirePromptCard(id: string, label: string): void {
  const entry = openPromptCards.get(id);
  if (entry) {
    openPromptCards.delete(id);
    entry.expire(label);
  }
}

function expireAllOpenPrompts(label: string, includeTrust: boolean): void {
  for (const [id, entry] of Array.from(openPromptCards.entries())) {
    if (includeTrust || entry.kind !== 'trust') {
      openPromptCards.delete(id);
      entry.expire(label);
    }
  }
}

function hasActiveSelectionInside(container: HTMLElement): boolean {
  const sel = window.getSelection();
  if (!sel || sel.isCollapsed || sel.rangeCount === 0) {
    return false;
  }
  const anchor = sel.anchorNode;
  const focus = sel.focusNode;
  return Boolean((anchor && container.contains(anchor)) || (focus && container.contains(focus)));
}

function flushAssistantMarkdown(force = false): void {
  if (pendingAssistantRenderTimer !== undefined) {
    window.clearTimeout(pendingAssistantRenderTimer);
    pendingAssistantRenderTimer = undefined;
  }
  if (!activeAssistant) {
    return;
  }
  if (!force && hasActiveSelectionInside(activeAssistant.container)) {
    // Preserve the user's active text selection while streaming; retry shortly.
    pendingAssistantRenderTimer = window.setTimeout(() => flushAssistantMarkdown(false), 180);
    return;
  }
  activeAssistant.container.innerHTML = renderMarkdown(activeAssistant.markdown);
  scrollToBottom();
}

type PopupKind = 'slash' | 'file' | null;
interface PopupCandidate {
  label: string;
  description: string;
  insert: string;
}

let popupKind: PopupKind = null;
let popupCandidates: PopupCandidate[] = [];
let popupIndex = 0;
let fileSearchTimer: number | undefined;
let activeAtTokenRange: { start: number; end: number } | undefined;

// ── Helpers ─────────────────────────────────────────────────────────

function sendAtc(payload: ClientMessage): void {
  vscode.postMessage({ type: 'send_atc', payload });
}

function hideEmptyState(): void {
  emptyState.classList.add('hidden');
}

function isNearBottom(): boolean {
  return timeline.scrollHeight - timeline.scrollTop - timeline.clientHeight < 90;
}

function scrollToBottom(force = false): void {
  if (force || isNearBottom()) {
    timeline.scrollTop = timeline.scrollHeight;
  }
}

function formatTime(date: Date): string {
  return date.toLocaleTimeString([], { hour: 'numeric', minute: '2-digit' });
}

function formatCompact(n: number): string {
  const short = (value: number, unit: string): string => {
    const tenths = Math.round(value * 10);
    return tenths % 10 === 0 ? `${tenths / 10}${unit}` : `${(tenths / 10).toFixed(1)}${unit}`;
  };
  if (n >= 999_950) {
    return short(n / 1_000_000, 'M');
  }
  if (n >= 1_000) {
    return short(n / 1_000, 'k');
  }
  return String(Math.round(n));
}

function formatDiffSummaryHtml(summary: string): string {
  const m = summary.match(/\((\+\d+)\s+(-\d+)\)/);
  if (m && m[1] && m[2]) {
    return `<span class="diff-stat"><span class="diff-stat-add">${escapeHtml(m[1])}</span><span class="diff-stat-del">${escapeHtml(m[2])}</span></span>`;
  }
  return `<span class="diff-stat"><span class="diff-stat-plain">${escapeHtml(summary)}</span></span>`;
}

function parseDetailRow(line: string): { key: string; value: string; isNote: boolean } {
  const match = line.match(/^([^:]+):\s*(.*)$/);
  if (match && match[1]) {
    const key = match[1].trim();
    return { key, value: match[2] ?? '', isNote: key.toLowerCase() === 'note' };
  }
  return { key: '', value: line, isNote: false };
}

function summarizeOutputBlock(title: string, content: string): string {
  if (title === 'Usage & Context') {
    const tokMatch = content.match(/Tokens:\s*([^\s(]+)\s+total/i);
    const pctMatch = content.match(/\((\d+%)\)/);
    const parts: string[] = [];
    if (tokMatch?.[1]) {
      parts.push(`${tokMatch[1]} tok`);
    }
    if (pctMatch?.[1]) {
      parts.push(`${pctMatch[1]} ctx`);
    }
    if (parts.length > 0) {
      return parts.join(' · ');
    }
  }
  return (
    content
      .split('\n')
      .map((l) => l.trim())
      .find((l) => l.length > 0)
      ?.slice(0, 56) ?? ''
  );
}

function autoResizeInput(): void {
  promptInput.style.height = 'auto';
  promptInput.style.height = `${Math.min(promptInput.scrollHeight, 144)}px`;
}

function syncTrayVisibility(): void {
  const hasVisible =
    !statusChip.classList.contains('hidden') ||
    !todosChip.classList.contains('hidden') ||
    !bgChip.classList.contains('hidden') ||
    !grantsBadge.classList.contains('hidden') ||
    !queuedBadge.classList.contains('hidden');
  liveTray.classList.toggle('hidden', !hasVisible);
}

function isSafeImageDataUri(uri: string): boolean {
  return /^data:image\/(png|jpeg|gif|webp|bmp|tiff);base64,[A-Za-z0-9+/=\s]+$/i.test(uri);
}

function renderPendingImages(): void {
  composerImagesEl.innerHTML = '';
  if (pendingImages.length === 0) {
    composerImagesEl.classList.add('hidden');
    return;
  }
  composerImagesEl.classList.remove('hidden');
  for (const img of pendingImages) {
    const chip = document.createElement('div');
    chip.className = 'composer-img-chip';
    chip.dataset.tip = img.label || 'Attached image';
    chip.dataset.tipSub = 'Included with your next message';

    const thumb = document.createElement('img');
    thumb.className = 'composer-img-thumb';
    thumb.alt = img.label || 'Attached image';
    if (isSafeImageDataUri(img.dataUri)) {
      thumb.src = img.dataUri;
    }
    chip.appendChild(thumb);

    const name = document.createElement('span');
    name.className = 'composer-img-name';
    name.textContent = img.label || 'image';
    chip.appendChild(name);

    const rm = document.createElement('button');
    rm.type = 'button';
    rm.className = 'composer-img-remove';
    rm.setAttribute('aria-label', `Remove ${img.label || 'image'}`);
    rm.textContent = '×';
    rm.addEventListener('click', () => {
      const idx = pendingImages.findIndex((item) => item.id === img.id);
      if (idx >= 0) {
        pendingImages.splice(idx, 1);
        renderPendingImages();
        syncComposerButtons();
      }
    });
    chip.appendChild(rm);
    composerImagesEl.appendChild(chip);
  }
}

function addPendingImage(input: ImageAttachmentInput): void {
  if (pendingImages.length >= MAX_PENDING_IMAGES) {
    appendNotice('warn', `At most ${MAX_PENDING_IMAGES} images may be attached to one message.`);
    return;
  }
  const cleanData = input.data.replace(/^data:[^;]+;base64,/i, '');
  const mediaType = input.mediaType || 'image/png';
  const dataUri = `data:${mediaType};base64,${cleanData}`;
  pendingImages.push({
    id: `img-${++pendingImageSeq}`,
    mediaType,
    data: cleanData,
    dataUri,
    label: input.label || `image-${pendingImageSeq}.${mediaType.split('/')[1] || 'png'}`,
  });
  renderPendingImages();
  syncComposerButtons();
}

function readImageBlob(blob: Blob, label: string): void {
  if (blob.size > MAX_WEBVIEW_IMAGE_BYTES) {
    appendNotice('warn', `Image "${label}" exceeds the 25 MB limit.`);
    return;
  }
  const reader = new FileReader();
  reader.onload = () => {
    const result = typeof reader.result === 'string' ? reader.result : '';
    const match = /^data:(image\/[^;]+);base64,(.+)$/i.exec(result);
    const mediaType = match?.[1];
    const data = match?.[2];
    if (!mediaType || !data) {
      appendNotice('warn', `Unsupported image format for "${label}".`);
      return;
    }
    addPendingImage({ mediaType: mediaType.toLowerCase(), data, label });
  };
  reader.readAsDataURL(blob);
}

function createImageStrip(images: ImageAttachmentInfo[], extraClass = ''): HTMLDivElement {
  const strip = document.createElement('div');
  strip.className = extraClass ? `msg-images ${extraClass}` : 'msg-images';
  for (const img of images) {
    const card = document.createElement('div');
    card.className = 'msg-img-card';
    const dims = img.width > 0 && img.height > 0 ? `${img.width}×${img.height}` : img.mediaType;
    card.dataset.tip = img.label || 'Image';
    card.dataset.tipSub = `${img.mediaType} · ${dims}`;
    if (isSafeImageDataUri(img.dataUri)) {
      const el = document.createElement('img');
      el.className = 'msg-img-thumb';
      el.src = img.dataUri;
      el.alt = img.label || 'Attached image';
      card.appendChild(el);
    }
    const cap = document.createElement('div');
    cap.className = 'msg-img-caption';
    cap.textContent = img.label || img.mediaType;
    card.appendChild(cap);
    strip.appendChild(card);
  }
  return strip;
}

function syncComposerButtons(): void {
  const hasContent = promptInput.value.trim().length > 0 || pendingImages.length > 0;
  stopBtn.classList.toggle('hidden', !isBusy);
  if (isBusy) {
    sendBtn.classList.toggle('hidden', !hasContent);
    sendBtn.classList.remove('is-idle');
    sendBtn.setAttribute('aria-label', 'Queue steering note');
    sendBtn.dataset.tip = 'Queue steering note';
    sendBtn.dataset.tipSub = 'Redirects ATC before the next tool call (Enter)';
  } else {
    sendBtn.classList.remove('hidden');
    sendBtn.classList.toggle('is-idle', !hasContent);
    sendBtn.setAttribute('aria-label', 'Send prompt');
    sendBtn.dataset.tip = 'Send prompt to ATC';
    sendBtn.dataset.tipSub = 'Enter to send · Shift+Enter for newline';
  }
}

function syncPlaceholderAndSuggestion(): void {
  const isEmpty = promptInput.value.length === 0;
  if (isBusy) {
    promptInput.placeholder = BUSY_PLACEHOLDER;
    promptInput.classList.remove('has-prediction');
    suggestionTabBtn.classList.add('hidden');
  } else if (currentSuggestion && isEmpty) {
    promptInput.placeholder = currentSuggestion;
    promptInput.classList.add('has-prediction');
    suggestionTabBtn.classList.remove('hidden');
  } else {
    promptInput.placeholder = DEFAULT_PLACEHOLDER;
    promptInput.classList.remove('has-prediction');
    suggestionTabBtn.classList.add('hidden');
  }
}

function setSuggestion(text: string | null): void {
  currentSuggestion = text && text.trim().length > 0 ? text.trim() : null;
  syncPlaceholderAndSuggestion();
}

function updateBusyUI(busy: boolean): void {
  isBusy = busy;
  if (!busy) {
    statusChip.classList.add('hidden');
    syncTrayVisibility();
  } else {
    setSuggestion(null);
  }
  syncPlaceholderAndSuggestion();
  syncComposerButtons();
}

function setLiveStatus(text: string): void {
  if (!text) {
    statusChip.classList.add('hidden');
  } else {
    statusText.textContent = text;
    statusChip.classList.remove('hidden');
  }
  syncTrayVisibility();
}

// ── Floating Overlay Sheets (Config / Model / Effort / Tasks / Background) & + Menu ──

function closePlusMenu(): void {
  plusMenu.classList.add('hidden');
  plusBtn.classList.remove('active');
  plusBtn.setAttribute('aria-expanded', 'false');
}

function setActiveSheet(next: SheetKind): void {
  if (next !== null) {
    closePlusMenu();
    hidePopup();
  }
  activeSheet = next;
  if (activeSheet !== 'skills') {
    pendingDeleteSkillKey = null;
  }
  configPanel.classList.toggle('hidden', activeSheet !== 'config');
  modelPanel.classList.toggle('hidden', activeSheet !== 'model');
  effortPanel.classList.toggle('hidden', activeSheet !== 'effort');
  costPanel.classList.toggle('hidden', activeSheet !== 'cost');
  modePanel.classList.toggle('hidden', activeSheet !== 'mode');
  permsPanel.classList.toggle('hidden', activeSheet !== 'perms');
  skillsPanel.classList.toggle('hidden', activeSheet !== 'skills');
  todosPanel.classList.toggle('hidden', activeSheet !== 'todos');
  bgPanel.classList.toggle('hidden', activeSheet !== 'bg');

  configBtn.classList.toggle('active', activeSheet === 'config');
  configBtn.setAttribute('aria-expanded', String(activeSheet === 'config'));
  modelBtn.classList.toggle('active', activeSheet === 'model');
  effortBtn.classList.toggle('active', activeSheet === 'effort');
  contextMeter.classList.toggle('active', activeSheet === 'cost');
  contextMeter.setAttribute('aria-expanded', String(activeSheet === 'cost'));
  modePill.classList.toggle('active', activeSheet === 'mode');
  modePill.setAttribute('aria-expanded', String(activeSheet === 'mode'));
  grantsBadge.classList.toggle('active', activeSheet === 'perms');
  todosChip.classList.toggle('active', activeSheet === 'todos');
  bgChip.classList.toggle('active', activeSheet === 'bg');

  if (activeSheet === 'config') {
    settingsUi.renderConfigSheet();
  } else if (activeSheet === 'model') {
    settingsUi.renderModelQuickSheet();
    const search = modelPanelBody.querySelector<HTMLInputElement>('[data-model-quick-search]');
    search?.focus();
  } else if (activeSheet === 'effort') {
    settingsUi.renderEffortQuickSheet();
  } else if (activeSheet === 'cost') {
    if (currentState) {
      renderCostSheet(currentState);
    }
    sendAtc({ type: 'get_state' });
  } else if (activeSheet === 'mode') {
    renderModeSheet(currentState);
  } else if (activeSheet === 'perms') {
    if (currentState) {
      renderPermsSheet(currentState);
    }
    sendAtc({ type: 'get_state' });
  } else if (activeSheet === 'skills') {
    if (currentState) {
      renderSkillsSheet(currentState);
    }
    sendAtc({ type: 'get_state' });
  }
}

function toggleSheet(sheet: Exclude<SheetKind, null>): void {
  setActiveSheet(activeSheet === sheet ? null : sheet);
}

function openConfigTab(tab: ConfigTab): void {
  setActiveSheet('config');
  settingsUi.setTab(tab);
}

const settingsUi = new SettingsUiController(
  {
    onboardingView,
    timeline,
    dockWrap,
    configPanel,
    configBody: configPanelBody,
    configFooter: configPanelFooter,
    modelBody: modelPanelBody,
    effortBody: effortPanelBody,
  },
  {
    sendAtc,
    postHost: (msg) => vscode.postMessage(msg),
    closeSheets: () => setActiveSheet(null),
    openConfigTab,
    openPermissions: () => setActiveSheet('perms'),
    getConnectionInfo: () => ({ status: lastConnectionStatus, launchInfo: lastLaunchInfo }),
  }
);

function renderPlusMenu(): void {
  const items = [
    { action: 'attach_image', label: 'Attach image…', key: 'Ctrl+V' },
    { action: 'attach', label: 'Attach editor selection / file', key: '@' },
    { action: 'files', label: 'Search workspace files', key: '@' },
    { action: 'slash', label: 'Slash commands & skills', key: '/' },
    {
      action: 'expand',
      label: expandedView ? 'Compact view' : 'Expanded view',
      key: 'Ctrl+O',
    },
    { action: 'cost', label: 'Usage & context breakdown', key: '/cost' },
    { action: 'perms', label: 'Permissions & session grants', key: '/perms' },
    { action: 'skills', label: 'Manage skills', key: '/skills' },
  ];
  plusMenu.innerHTML = items
    .map(
      (item) =>
        `<button type="button" class="plus-menu-item" role="menuitem" data-plus-action="${item.action}">
          <span>${escapeHtml(item.label)}</span>
          <span class="plus-menu-key">${escapeHtml(item.key)}</span>
        </button>`
    )
    .join('');
}

function togglePlusMenu(): void {
  const willOpen = plusMenu.classList.contains('hidden');
  if (willOpen) {
    setActiveSheet(null);
    hidePopup();
    renderPlusMenu();
    plusMenu.classList.remove('hidden');
    plusBtn.classList.add('active');
    plusBtn.setAttribute('aria-expanded', 'true');
  } else {
    closePlusMenu();
  }
}

// ── State, Composer Bar & Sheet Renderers ───────────────────────────

function applyState(state: StateEvent): void {
  currentState = state;
  updateBusyUI(state.busy);

  modeLabel.textContent = state.mode;
  modePill.className = `mode-btn mode-${state.mode}${activeSheet === 'mode' ? ' active' : ''}`;
  modePill.dataset.tip = `Sandbox mode: ${state.mode}`;
  modePill.dataset.tipSub = `${state.modeDescription} · Click to choose · Shift+Tab to cycle`;

  const modelName = state.model.displayName ?? state.model.label;
  modelBtn.textContent = modelName;
  modelBtn.dataset.tip = `Model: ${state.model.ref}`;
  modelBtn.dataset.tipSub = `${state.model.description} · Click to switch (/model)`;

  if (state.model.efforts.length > 0) {
    effortBtn.textContent = state.model.effort || 'default';
    effortBtn.classList.remove('hidden');
    effortBtn.dataset.tip = `Reasoning effort: ${state.model.effort || 'default'}`;
    effortBtn.dataset.tipSub = `Options: ${state.model.efforts.join(', ')} · Click to change (/effort)`;
  } else {
    effortBtn.classList.add('hidden');
  }

  const ctxTokens = Math.max(0, state.context.tokens ?? 0);
  const ctxWindow = state.context.window ?? 0;
  contextMeter.classList.remove('hidden');
  if (ctxWindow > 0) {
    const ratio = Math.max(0, Math.min(1, ctxTokens / ctxWindow));
    const pct = Math.round(ratio * 100);
    const visualRatio = ctxTokens > 0 ? Math.max(ratio, 0.06) : 0;
    contextPct.textContent = `${pct}%`;
    ctxRingFill.style.strokeDashoffset = (RING_CIRCUMFERENCE * (1 - visualRatio)).toFixed(2);
    contextMeter.classList.remove('is-unbounded');
    contextMeter.classList.toggle('is-warn', pct >= 70 && pct < 90);
    contextMeter.classList.toggle('is-high', pct >= 90);
    contextMeter.dataset.tip = `Context: ${pct}% (${formatCompact(ctxTokens)} / ${formatCompact(ctxWindow)})`;
    contextMeter.dataset.tipSub = 'Click to open Usage & Context breakdown';
  } else {
    contextPct.textContent = ctxTokens > 0 ? `~${formatCompact(ctxTokens)}` : 'ctx';
    ctxRingFill.style.strokeDashoffset = RING_CIRCUMFERENCE.toFixed(2);
    contextMeter.classList.add('is-unbounded');
    contextMeter.classList.remove('is-warn', 'is-high');
    contextMeter.dataset.tip =
      ctxTokens > 0
        ? `Context: ~${formatCompact(ctxTokens)} tokens`
        : 'Context & Token Usage';
    contextMeter.dataset.tipSub = 'No context window configured · Click for Usage & Context';
  }

  const showSetup = !state.cwdReadable && !state.projectConfigExists;
  setupBanner.classList.toggle('hidden', !showSetup);
  if (!showSetup) {
    initProjectBtn.classList.remove('hidden');
    restartAfterInitBtn.classList.add('hidden');
  }

  resumeLastCard.classList.toggle('hidden', !state.hasAutoSave);

  if (state.sessionGrants.length > 0) {
    grantsBadge.textContent = `${state.sessionGrants.length} grant${state.sessionGrants.length === 1 ? '' : 's'}`;
    grantsBadge.classList.remove('hidden');
    grantsBadge.dataset.tip = `${state.sessionGrants.length} temporary session grant${state.sessionGrants.length === 1 ? '' : 's'}`;
    grantsBadge.dataset.tipSub = 'Click to inspect or revoke grants';
  } else {
    grantsBadge.classList.add('hidden');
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
    bgChip.innerHTML = `<span class="bg-live-dot"></span><span>${parts.join(' · ')}</span>`;
    bgChip.classList.remove('hidden');
    bgChip.dataset.tip = `${state.processes.count} process${state.processes.count === 1 ? '' : 'es'}, ${state.monitors.count} monitor${state.monitors.count === 1 ? '' : 's'}`;
    bgChip.dataset.tipSub = 'Click to open Background sheet (Kill / Stop)';
  } else {
    bgChip.classList.add('hidden');
    if (activeSheet === 'bg') {
      setActiveSheet(null);
    }
  }

  if (state.queuedInputs && state.queuedInputs > 0) {
    queuedBadge.textContent = `${state.queuedInputs} queued`;
    queuedBadge.classList.remove('hidden');
  } else {
    queuedBadge.classList.add('hidden');
  }

  renderTodos(state.todos);
  renderBackgroundPanel(state);
  if (activeSheet === 'cost') {
    renderCostSheet(state);
  } else if (activeSheet === 'mode') {
    renderModeSheet(state);
  } else if (activeSheet === 'perms') {
    renderPermsSheet(state);
  } else if (activeSheet === 'skills') {
    renderSkillsSheet(state);
  }
  settingsUi.setState(state);
  syncTrayVisibility();
}

function formatGrouped(n: number): string {
  return Math.round(n).toLocaleString('en-US');
}

function renderCostSheet(state: StateEvent): void {
  const ctx = state.context;
  const usage = state.usage;
  const tokens = Math.max(0, ctx.tokens ?? 0);
  const windowSize = ctx.window ?? 0;
  const hasWindow = windowSize > 0;
  const ratio = hasWindow ? Math.max(0, Math.min(1, tokens / windowSize)) : 0;
  const pct = hasWindow ? Math.round(ratio * 100) : 0;
  const levelCls = hasWindow ? (pct >= 90 ? 'is-high' : pct >= 70 ? 'is-warn' : '') : '';

  costModelTag.textContent = state.model.ref;

  const fixedTokens = ctx.fixedTokens;
  const historyTokens = ctx.historyTokens;
  const outputReserve = ctx.outputReserve;
  const autoCompactRaw = state.settings?.autoCompactThreshold;
  const autoCompactVal = autoCompactRaw !== undefined ? Number.parseFloat(autoCompactRaw) : Number.NaN;
  const hasAutoCompact = Number.isFinite(autoCompactVal) && autoCompactVal > 0 && autoCompactVal < 1;

  let barHtml = '';
  if (hasWindow) {
    const fixedRatio =
      fixedTokens !== undefined ? Math.max(0, Math.min(1, fixedTokens / windowSize)) : 0;
    const historyRatio =
      historyTokens !== undefined
        ? Math.max(0, Math.min(1 - fixedRatio, historyTokens / windowSize))
        : ratio;
    const reserveRatio =
      outputReserve !== undefined ? Math.max(0, Math.min(0.5, outputReserve / windowSize)) : 0;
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
        <span class="cost-kv-val" title="${escapeHtml(formatGrouped(fixedTokens))} tokens">~${escapeHtml(formatCompact(fixedTokens))}</span>
      </div>`
    );
  }
  if (historyTokens !== undefined) {
    breakdownRows.push(
      `<div class="cost-kv-row">
        <span class="cost-kv-label"><span class="cost-dot is-history ${levelCls}"></span>Conversation history</span>
        <span class="cost-kv-val" title="${escapeHtml(formatGrouped(historyTokens))} tokens">~${escapeHtml(formatCompact(historyTokens))}</span>
      </div>`
    );
  }
  if (hasWindow && outputReserve !== undefined && outputReserve > 0) {
    breakdownRows.push(
      `<div class="cost-kv-row">
        <span class="cost-kv-label"><span class="cost-dot is-reserve"></span>Output reserve</span>
        <span class="cost-kv-val" title="${escapeHtml(formatGrouped(outputReserve))} tokens">${escapeHtml(formatCompact(outputReserve))}</span>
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
                <span title="${escapeHtml(formatGrouped(p.input))}">${escapeHtml(formatCompact(p.input))}</span>
                <span title="${escapeHtml(formatGrouped(p.output))}">${escapeHtml(formatCompact(p.output))}</span>
                <span title="${escapeHtml(formatGrouped(p.cacheRead))}">${p.cacheRead > 0 ? escapeHtml(formatCompact(p.cacheRead)) : '—'}</span>
              </div>`
            )
            .join('')}
        </div>`
      : '';

  costPanelBody.innerHTML = `
    <div class="cost-card">
      <div class="cost-head-row">
        <div class="cost-head-metric">
          <span class="cost-big-pct ${levelCls}">${hasWindow ? `${pct}%` : `~${escapeHtml(formatCompact(tokens))}`}</span>
          <span class="cost-head-sub">${
            hasWindow
              ? `${escapeHtml(formatCompact(tokens))} / ${escapeHtml(formatCompact(windowSize))} est.`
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
        <span class="status-pill">${escapeHtml(formatGrouped(usage.toolCalls))} tool call${usage.toolCalls === 1 ? '' : 's'}</span>
      </div>
      <div class="cost-kpi-grid">
        <div class="cost-kpi" title="${escapeHtml(formatGrouped(totalTokens))} total tokens">
          <span class="cost-kpi-label">Total</span>
          <span class="cost-kpi-val">${escapeHtml(formatCompact(totalTokens))}</span>
        </div>
        <div class="cost-kpi" title="${escapeHtml(formatGrouped(usage.input))} input tokens">
          <span class="cost-kpi-label">Input</span>
          <span class="cost-kpi-val">${escapeHtml(formatCompact(usage.input))}</span>
        </div>
        <div class="cost-kpi" title="${escapeHtml(formatGrouped(usage.output))} output tokens">
          <span class="cost-kpi-label">Output</span>
          <span class="cost-kpi-val">${escapeHtml(formatCompact(usage.output))}</span>
        </div>
        <div class="cost-kpi" title="${escapeHtml(formatGrouped(usage.cacheRead))} cached input tokens">
          <span class="cost-kpi-label">Cached</span>
          <span class="cost-kpi-val">${escapeHtml(formatCompact(usage.cacheRead))}${
            cacheHitPct !== null ? `<span class="cost-kpi-sub">${cacheHitPct}%</span>` : ''
          }</span>
        </div>
      </div>
      ${purposeHtml}
    </div>
  `;

  // Apply dynamic chart dimensions via DOM properties rather than inline `style="..."` HTML
  // attributes so strict webview CSP (`style-src ${cspSource}`) never drops bar geometry.
  for (const el of Array.from(costPanelBody.querySelectorAll<HTMLElement>('[data-bar-width]'))) {
    const val = Number.parseFloat(el.dataset.barWidth ?? '');
    if (Number.isFinite(val)) {
      el.style.width = `${Math.max(0, Math.min(100, val))}%`;
    }
  }
  for (const el of Array.from(costPanelBody.querySelectorAll<HTMLElement>('[data-bar-left]'))) {
    const val = Number.parseFloat(el.dataset.barLeft ?? '');
    if (Number.isFinite(val)) {
      el.style.left = `${Math.max(0, Math.min(100, val))}%`;
    }
  }

  costPanelFooter.innerHTML = `
    <button type="button" class="btn btn-secondary btn-xs" data-cost-compact${state.busy ? ' disabled' : ''}
      data-tip="Compact conversation context (/compact)"
      data-tip-sub="Summarizes older turns to free context space">Compact Context</button>
    <button type="button" class="btn btn-secondary btn-xs" data-cost-model-settings
      data-tip="Open model settings"
      data-tip-sub="Configure model defaults, effort, and contextWindow">Model Settings…</button>
  `;
}

interface ModeOptionDef {
  id: SandboxMode;
  arg: ModeArg;
  dotClass: string;
  description: string;
  caps: Array<{ label: string; on: boolean }>;
}

const MODE_OPTIONS: ModeOptionDef[] = [
  {
    id: 'read-only',
    arg: 'readonly',
    dotClass: 'mode-read-only',
    description: 'Files can only be read; no writes, commands, or network.',
    caps: [
      { label: 'Read', on: true },
      { label: 'Write', on: false },
      { label: 'Exec', on: false },
      { label: 'Net', on: false },
    ],
  },
  {
    id: 'local',
    arg: 'local',
    dotClass: 'mode-local',
    description: 'Read/write permitted files and run commands; no network.',
    caps: [
      { label: 'Read', on: true },
      { label: 'Write', on: true },
      { label: 'Exec', on: true },
      { label: 'Net', on: false },
    ],
  },
  {
    id: 'full',
    arg: 'full',
    dotClass: 'mode-full',
    description: 'Permitted files, commands, and network hosts.',
    caps: [
      { label: 'Read', on: true },
      { label: 'Write', on: true },
      { label: 'Exec', on: true },
      { label: 'Net', on: true },
    ],
  },
];

function renderModeSheet(state?: StateEvent): void {
  const activeMode = state?.mode ?? 'full';
  const cards = MODE_OPTIONS.map((opt) => {
    const isActive = opt.id === activeMode;
    const capsHtml = opt.caps
      .map((c) => `<span class="mode-cap-chip${c.on ? ' is-on' : ''}">${c.on ? '✓ ' : ''}${escapeHtml(c.label)}</span>`)
      .join('');
    return `<button type="button" class="mode-option-card${isActive ? ' is-active' : ''}" data-select-mode="${opt.arg}" data-mode-id="${opt.id}">
      <div class="mode-option-top">
        <span class="mode-option-title">
          <span class="mode-dot-wrap ${opt.dotClass}"><span class="mode-dot"></span></span>
          <span>${escapeHtml(opt.id)}</span>
        </span>
        ${isActive ? '<span class="status-pill is-ok">Active</span>' : ''}
      </div>
      <div class="mode-option-desc">${escapeHtml(opt.description)}</div>
      <div class="mode-cap-row">${capsHtml}</div>
    </button>`;
  }).join('');

  modePanelBody.innerHTML = `
    <div class="mode-option-list">${cards}</div>
    <div class="mode-sheet-footer-row">
      <p class="field-help mode-sheet-note">Changing mode restarts the Scala REPL with the new compile-time capabilities while keeping chat history.</p>
      <button type="button" class="text-link-btn mode-perms-link" data-mode-open-perms>Permissions…</button>
    </div>
  `;
}

function renderPermsSheet(state: StateEvent): void {
  permsModeTag.textContent = state.mode;

  const blocks: string[] = [];

  if (state.approveAll) {
    blocks.push(
      '<div class="status-banner is-warn">Auto-approve (<code class="inline-code">--approve-all</code>) is active for this session.</div>'
    );
  }
  if (!state.cwdReadable && !state.projectConfigExists) {
    blocks.push(
      `<div class="perm-alert-row">
        <span>No workspace access configured for this folder yet.</span>
        <button type="button" class="btn btn-primary btn-xs" data-perms-init-project>Enable access</button>
      </div>`
    );
  }

  // 1. Session Grants (interactive revoke)
  const grants = state.sessionGrants ?? [];
  const grantRows = grants
    .map((g) => {
      const kindTag =
        g.kind === 'file'
          ? `<span class="perm-kind-tag is-file">${escapeHtml(g.access ?? 'file')}</span>`
          : g.kind === 'command'
            ? '<span class="perm-kind-tag is-cmd">cmd</span>'
            : g.kind === 'host'
              ? '<span class="perm-kind-tag is-net">net</span>'
              : '<span class="perm-kind-tag">grant</span>';
      const label = g.target ?? g.description;
      const kindAttr = g.kind ? ` data-revoke-kind="${escapeHtml(g.kind)}"` : '';
      const targetAttr = g.target ? ` data-revoke-target="${escapeHtml(g.target)}"` : '';
      const accessAttr = g.access ? ` data-revoke-access="${escapeHtml(g.access)}"` : '';
      return `<div class="perm-grant-row">
        <div class="perm-grant-main">
          ${kindTag}
          <span class="perm-mono-text" title="${escapeHtml(g.description)}">${escapeHtml(label)}</span>
        </div>
        <button type="button" class="code-action-btn" data-revoke-grant="${g.index}"${kindAttr}${targetAttr}${accessAttr}
          data-tip="Revoke grant"
          data-tip-sub="Removes ${escapeHtml(g.description)} for future tool calls">Revoke</button>
      </div>`;
    })
    .join('');

  blocks.push(`
    <div class="cost-card">
      <div class="cost-section-head">
        <span class="cost-section-title">Session Grants${grants.length > 0 ? ` <span class="sheet-count">(${grants.length})</span>` : ''}</span>
        ${
          grants.length > 1
            ? '<button type="button" class="code-action-btn" data-revoke-all-grants data-tip="Revoke all temporary session grants">Revoke All</button>'
            : grants.length === 1
              ? '<span class="status-pill is-warn">Temporary</span>'
              : '<span class="status-pill">None</span>'
        }
      </div>
      ${
        grants.length > 0
          ? `<div class="perm-list">${grantRows}</div>`
          : '<p class="field-help">Temporary grants you approve during this session appear here and can be revoked anytime.</p>'
      }
    </div>
  `);

  const pol = state.policy;
  if (pol) {
    // 2. File Rules
    const fileRuleRows = pol.fileRules
      .map((r) => {
        const badges: string[] = [];
        if (r.access) {
          const cls = r.access === 'write' ? 'is-write' : r.access === 'read' ? 'is-read' : 'is-deny';
          badges.push(`<span class="perm-badge ${cls}">${escapeHtml(r.access)}</span>`);
        }
        if (r.classified) {
          badges.push(
            '<span class="perm-badge is-classified"><svg class="perm-lock-icon" width="9" height="9" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><rect x="3" y="7" width="10" height="7" rx="1.5"/><path d="M5.5 7V5a2.5 2.5 0 0 1 5 0v2"/></svg>classified</span>'
          );
        }
        if (r.locked) {
          badges.push('<span class="perm-badge is-locked">locked</span>');
        }
        const projectTag = r.projectScoped
          ? `<span class="perm-scope-tag" data-tip="Project config rule" data-tip-sub="Grants only inside ${escapeHtml(r.projectScoped)}">project</span>`
          : '';
        return `<div class="perm-rule-row">
          <div class="perm-rule-left">
            <span class="perm-mono-text" title="${escapeHtml(r.pattern)}">${escapeHtml(r.pattern)}</span>
            ${projectTag}
          </div>
          <div class="perm-badge-group">${badges.join('') || '<span class="perm-badge">no constraint</span>'}</div>
        </div>`;
      })
      .join('');

    const classifiedFold =
      pol.classifiedPatterns.length > 0
        ? `<details class="perm-classified-fold">
            <summary class="perm-classified-summary">
              <span class="perm-classified-title"><span class="perm-fold-chevron">›</span><svg class="perm-lock-icon" width="10" height="10" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><rect x="3" y="7" width="10" height="7" rx="1.5"/><path d="M5.5 7V5a2.5 2.5 0 0 1 5 0v2"/></svg>Classified patterns (${pol.classifiedPatterns.length})</span>
              <span class="perm-classified-preview">${escapeHtml(pol.classifiedPatterns.slice(0, 3).join(', '))}${pol.classifiedPatterns.length > 3 ? '…' : ''}</span>
            </summary>
            <div class="perm-chip-cloud">
              ${pol.classifiedPatterns.map((p) => `<span class="perm-chip is-classified">${escapeHtml(p)}</span>`).join('')}
            </div>
          </details>`
        : '';

    blocks.push(`
      <div class="cost-card">
        <div class="cost-section-head">
          <span class="cost-section-title">Files</span>
          <span class="config-key-tag">strictest match wins</span>
        </div>
        ${
          fileRuleRows
            ? `<div class="perm-list">${fileRuleRows}</div>`
            : '<p class="field-help">No explicit file rules (unmatched paths require approval).</p>'
        }
        ${classifiedFold}
      </div>
    `);

    // 3. Commands, Network & Environment
    const renderChips = (items: string[], emptyText: string, cls = ''): string =>
      items.length > 0
        ? `<div class="perm-chip-cloud">${items.map((x) => `<span class="perm-chip${cls ? ` ${cls}` : ''}">${escapeHtml(x)}</span>`).join('')}</div>`
        : `<span class="field-help">${escapeHtml(emptyText)}</span>`;

    const cmdModeTag =
      state.mode === 'read-only' ? '<span class="status-pill is-warn">Blocked by read-only</span>' : '';
    const netModeTag =
      state.mode !== 'full' ? `<span class="status-pill is-warn">Blocked by ${escapeHtml(state.mode)}</span>` : '';

    const envSection =
      pol.environment || pol.denyEnvironment.length > 0
        ? `<div class="perm-sub-section">
            <div class="perm-sub-head"><span class="perm-sub-title">Environment</span></div>
            ${pol.environment ? `<div class="perm-mono-block">${escapeHtml(pol.environment)}</div>` : '<span class="field-help">No environment rules</span>'}
            ${
              pol.denyEnvironment.length > 0
                ? `<div class="perm-deny-row"><span class="perm-deny-label">Refused:</span>${renderChips(pol.denyEnvironment, '', 'is-deny')}</div>`
                : ''
            }
          </div>`
        : '';

    blocks.push(`
      <div class="cost-card">
        <div class="perm-sub-section">
          <div class="perm-sub-head">
            <span class="perm-sub-title">Commands</span>
            ${cmdModeTag}
          </div>
          ${renderChips(pol.commands, 'Ask before running any command')}
          ${
            pol.denyCommands.length > 0
              ? `<div class="perm-deny-row"><span class="perm-deny-label">Refused:</span>${renderChips(pol.denyCommands, '', 'is-deny')}</div>`
              : ''
          }
        </div>
        <hr class="config-divider" />
        <div class="perm-sub-section">
          <div class="perm-sub-head">
            <span class="perm-sub-title">Network Hosts</span>
            ${netModeTag}
          </div>
          ${renderChips(pol.hosts, 'Ask before contacting any host')}
          ${
            pol.denyHosts.length > 0
              ? `<div class="perm-deny-row"><span class="perm-deny-label">Refused:</span>${renderChips(pol.denyHosts, '', 'is-deny')}</div>`
              : ''
          }
        </div>
        ${envSection ? `<hr class="config-divider" />${envSection}` : ''}
      </div>
    `);
  } else if (state.policySummary) {
    blocks.push(`
      <div class="cost-card">
        <div class="cost-section-head">
          <span class="cost-section-title">Active Policy</span>
        </div>
        <pre class="perm-fallback-pre">${escapeHtml(state.policySummary)}</pre>
      </div>
    `);
  }

  permsPanelBody.innerHTML = blocks.join('');

  permsPanelFooter.innerHTML = `
    <button type="button" class="btn btn-secondary btn-xs" data-perms-switch-mode
      data-tip="Switch sandbox mode (${escapeHtml(state.mode)})"
      data-tip-sub="Change compile-time read-only / local / full capabilities">Mode: ${escapeHtml(state.mode)}…</button>
    <button type="button" class="btn btn-secondary btn-xs" data-perms-open-config
      data-tip="Open .atc/config.json or ~/.atc/config.json"
      data-tip-sub="Edit persistent file, command, and host rules">Open config.json</button>
  `;
}

function skillKey(skill: Pick<SkillInfo, 'source' | 'name'>): string {
  return `${skill.source}:${skill.name}`;
}

function renderSkillsSheet(state: StateEvent): void {
  const skills = state.skills ?? [];
  const enabledCount = skills.filter((s) => s.enabled).length;
  const disabledCount = skills.length - enabledCount;
  if (skills.length === 0) {
    skillsCountTag.textContent = '0';
  } else if (disabledCount > 0) {
    skillsCountTag.textContent = `${enabledCount} on · ${disabledCount} off`;
  } else {
    skillsCountTag.textContent = `${enabledCount}`;
  }

  if (pendingDeleteSkillKey && !skills.some((s) => skillKey(s) === pendingDeleteSkillKey)) {
    pendingDeleteSkillKey = null;
  }

  const renderGroup = (title: string, subtitle: string, items: SkillInfo[]): string => {
    const rows = items
      .map((s) => {
        const key = skillKey(s);
        const confirming = pendingDeleteSkillKey === key;
        const badges: string[] = [];
        if (!s.enabled) {
          badges.push('<span class="skill-pill is-off">disabled</span>');
        }
        if (s.disableModelInvocation) {
          badges.push(
            '<span class="skill-pill is-manual" data-tip="Manual only" data-tip-sub="Hidden from agent catalog; invoke explicitly via slash command">manual</span>'
          );
        }
        if (s.shadowed) {
          badges.push(
            '<span class="skill-pill is-warn" data-tip="Shadowed" data-tip-sub="An enabled user skill with the same name takes precedence">shadowed</span>'
          );
        }
        if (s.resourceCount && s.resourceCount > 0) {
          const n = s.resourceCount;
          badges.push(`<span class="skill-pill">+${n} file${n === 1 ? '' : 's'}</span>`);
        }

        const nameHtml = s.enabled
          ? `<button type="button" class="skill-name-btn" data-skill-run="${escapeHtml(s.slashName)}"
               data-tip="Use ${escapeHtml(s.slashName)}"
               data-tip-sub="Inserts ${escapeHtml(s.slashName)} into the prompt composer">${escapeHtml(s.slashName)}</button>`
          : `<span class="skill-name-text">${escapeHtml(s.slashName)}</span>`;

        const controlsHtml = confirming
          ? `<span class="skill-confirm-group">
               <button type="button" class="btn btn-danger btn-xs"
                 data-skill-delete-confirm data-skill-name="${escapeHtml(s.name)}" data-skill-source="${escapeHtml(s.source)}">Delete</button>
               <button type="button" class="code-action-btn" data-skill-delete-cancel>Cancel</button>
             </span>`
          : `<button type="button" class="config-toggle${s.enabled ? ' is-on' : ''}" role="switch"
               aria-checked="${s.enabled ? 'true' : 'false'}"
               aria-label="${s.enabled ? 'Disable' : 'Enable'} ${escapeHtml(s.slashName)}"
               data-skill-toggle data-skill-name="${escapeHtml(s.name)}" data-skill-source="${escapeHtml(s.source)}"
               data-skill-enabled="${s.enabled ? 'true' : 'false'}"
               data-tip="${s.enabled ? 'Disable skill' : 'Enable skill'}"
               data-tip-sub="${s.enabled ? 'Hides from / commands and the agent catalog' : 'Re-enables this skill in / commands and catalog'}"></button>
             <button type="button" class="code-action-btn skill-delete-btn"
               data-skill-delete-arm="${escapeHtml(key)}"
               data-tip="Delete ${escapeHtml(s.slashName)}"
               data-tip-sub="Removes ${escapeHtml(s.location ?? s.name)} from disk">Delete</button>`;

        const locHtml = s.location
          ? s.source === 'project'
            ? `<button type="button" class="skill-loc-link" data-skill-open-file="${escapeHtml(s.location)}"
                 title="Open ${escapeHtml(s.location)}">${escapeHtml(s.location)}</button>`
            : `<span class="skill-loc-text" title="${escapeHtml(s.location)}">${escapeHtml(s.location)}</span>`
          : '';

        return `<div class="skill-item-row${s.enabled ? '' : ' is-disabled'}${confirming ? ' is-confirming' : ''}">
          <div class="skill-item-top">
            <div class="skill-item-title">
              ${nameHtml}
              ${badges.join('')}
            </div>
            <div class="skill-item-actions">${controlsHtml}</div>
          </div>
          <div class="skill-item-desc">${escapeHtml(s.description)}</div>
          ${locHtml ? `<div class="skill-item-foot">${locHtml}</div>` : ''}
        </div>`;
      })
      .join('');

    return `
      <div class="cost-card">
        <div class="cost-section-head">
          <span class="cost-section-title">${escapeHtml(title)} <span class="sheet-count">(${items.length})</span></span>
          <span class="config-key-tag">${escapeHtml(subtitle)}</span>
        </div>
        <div class="skill-item-list">${rows}</div>
      </div>
    `;
  };

  if (skills.length === 0) {
    skillsPanelBody.innerHTML = `
      <div class="cost-card">
        <div class="cost-section-head">
          <span class="cost-section-title">No skills found</span>
        </div>
        <p class="field-help">
          Add Markdown skills in <code class="inline-code">.atc/skills/&lt;name&gt;/SKILL.md</code> (project)
          or <code class="inline-code">~/.atc/skills/&lt;name&gt;/SKILL.md</code> (user), or ask ATC to create one.
        </p>
      </div>
    `;
  } else {
    const projectSkills = skills.filter((s) => s.source === 'project');
    const userSkills = skills.filter((s) => s.source === 'user');
    const blocks: string[] = [];
    if (projectSkills.length > 0) {
      blocks.push(renderGroup('Project Skills', '.atc/skills', projectSkills));
    }
    if (userSkills.length > 0) {
      blocks.push(renderGroup('User Skills', '~/.atc/skills', userSkills));
    }
    skillsPanelBody.innerHTML = blocks.join('');
  }

  skillsPanelFooter.innerHTML = `
    <span class="skills-footer-hint">Toggle to enable/disable; click a project path to open</span>
    <button type="button" class="btn btn-secondary btn-xs" data-skills-refresh
      data-tip="Rescan skills"
      data-tip-sub="Reload .atc/skills and ~/.atc/skills from disk">Refresh</button>
  `;
}

function renderTodos(items: TodoItem[]): void {
  if (!items || items.length === 0) {
    todosChip.classList.add('hidden');
    todosList.innerHTML = '';
    if (activeSheet === 'todos') {
      setActiveSheet(null);
    }
    syncTrayVisibility();
    return;
  }

  const doneCount = items.filter((t) => t.status === 'Done').length;
  const activeTask = items.find((t) => t.status === 'InProgress');
  todosProgress.textContent = `${doneCount}/${items.length}`;

  const glyph = activeTask ? '◐' : doneCount === items.length ? '✓' : '○';
  const summaryHtml = activeTask
    ? `<span>${glyph} ${doneCount}/${items.length}</span><span class="tray-chip-text">· ${escapeHtml(activeTask.text)}</span>`
    : `<span>${glyph} ${doneCount}/${items.length} tasks</span>`;
  todosChip.innerHTML = summaryHtml;
  todosChip.classList.remove('hidden');
  todosChip.dataset.tip = `Tasks: ${doneCount} of ${items.length} done`;
  todosChip.dataset.tipSub = activeTask ? `In progress: ${activeTask.text} · Click for full list` : 'Click to view task checklist';

  todosList.innerHTML = items
    .map((item) => {
      const cls =
        item.status === 'Done' ? 'done' : item.status === 'InProgress' ? 'in-progress' : 'pending';
      const g = item.status === 'Done' ? '✓' : item.status === 'InProgress' ? '◐' : '○';
      return `<li class="todo-item ${cls}"><span class="todo-glyph">${g}</span><span>${escapeHtml(item.text)}</span></li>`;
    })
    .join('');

  syncTrayVisibility();
}

function renderBackgroundPanel(state: StateEvent): void {
  const procs = state.processes.items ?? state.processes.ids.map((id) => ({ id, command: id }));
  const mons: MonitorItemInfo[] =
    state.monitors.items ?? state.monitors.ids.map((id) => ({ id, name: id, runs: 0 }));
  const heldPending = Boolean(state.monitors.held && (state.monitors.pendingMessages ?? 0) > 0);

  if (procs.length === 0 && mons.length === 0 && !heldPending) {
    bgBody.innerHTML = '';
    bgSummary.textContent = '';
    return;
  }

  const summaryParts: string[] = [];
  if (procs.length > 0) {
    summaryParts.push(`${procs.length} proc`);
  }
  if (mons.length > 0) {
    summaryParts.push(`${mons.length} mon`);
  }
  bgSummary.textContent = summaryParts.join(' · ');

  const rows: string[] = [];
  for (const p of procs) {
    rows.push(
      `<div class="bg-row">
        <div class="bg-row-info">
          <div class="bg-row-main">
            <span class="bg-id">${escapeHtml(p.id)}</span>
            <span class="bg-cmd" title="${escapeHtml(p.command)}">${escapeHtml(p.command)}</span>
          </div>
        </div>
        <button type="button" class="code-action-btn" data-kill-proc="${escapeHtml(p.id)}"
          data-tip="Kill background process ${escapeHtml(p.id)}"
          data-tip-sub="Terminates this spawned process (/kill ${escapeHtml(p.id)})">Kill</button>
      </div>`
    );
  }
  for (const m of mons) {
    const runsLabel = `${m.runs} run${m.runs === 1 ? '' : 's'}`;
    const errLine = m.lastError
      ? `<span class="bg-sub is-err" title="${escapeHtml(m.lastError)}">failed: ${escapeHtml(m.lastError)}</span>`
      : '';
    rows.push(
      `<div class="bg-row">
        <div class="bg-row-info">
          <div class="bg-row-main">
            <span class="bg-id is-monitor">${escapeHtml(m.id)}</span>
            <span class="bg-cmd" title="${escapeHtml(m.name)}">${escapeHtml(m.name)}</span>
            <span class="bg-sub">${escapeHtml(runsLabel)}</span>
          </div>
          ${errLine}
        </div>
        <button type="button" class="code-action-btn" data-stop-mon="${escapeHtml(m.id)}"
          data-tip="Stop background monitor ${escapeHtml(m.id)}"
          data-tip-sub="Stops scheduled ticks (/monitors stop ${escapeHtml(m.id)})">Stop</button>
      </div>`
    );
  }
  if (heldPending) {
    rows.push(
      `<div class="bg-held-note">⏸ ${state.monitors.pendingMessages} monitor message(s) held — send a message to resume.</div>`
    );
  }
  bgBody.innerHTML = rows.join('');
}

function toggleExpandedView(): void {
  expandedView = !expandedView;
  timeline.classList.toggle('expanded-mode', expandedView);
  for (const step of Array.from(timeline.querySelectorAll<HTMLElement>('.tool-step'))) {
    step.classList.toggle('collapsed', !expandedView);
  }
  for (const mon of Array.from(timeline.querySelectorAll<HTMLElement>('.monitor-card'))) {
    mon.classList.toggle('collapsed', !expandedView);
    mon.querySelector('.monitor-card-header')?.setAttribute('aria-expanded', String(expandedView));
  }
  for (const think of Array.from(timeline.querySelectorAll<HTMLElement>('.thinking-step'))) {
    think.classList.toggle('is-open', expandedView);
  }
}

function cycleSandboxMode(): void {
  const cur = currentState?.mode;
  const next = cur === 'full' ? 'readonly' : cur === 'read-only' ? 'local' : 'full';
  sendAtc({ type: 'set_mode', mode: next });
}

function applyConnection(status: ConnectionStatus, message?: string, launchInfo?: string): void {
  lastConnectionStatus = status;
  if (launchInfo) {
    lastLaunchInfo = launchInfo;
  }

  if (status !== 'ready') {
    expireAllOpenPrompts(status === 'error' ? 'Disconnected' : 'Expired', true);
    updateBusyUI(false);
  }

  if (status === 'ready') {
    connectionBanner.classList.add('hidden');
    settingsUi.setLaunchError(undefined);
  } else if (status === 'starting') {
    connectionBanner.classList.remove('hidden', 'is-error');
    connectionBannerText.textContent = message ?? `Starting ATC${launchInfo ? ` (${launchInfo})` : ''}…`;
    connActionBtn.classList.add('hidden');
    connSettingsBtn.classList.add('hidden');
    settingsUi.setLaunchError(undefined);
  } else if (status === 'error') {
    const msg = message ?? 'ATC backend stopped with an error.';
    if (!currentState) {
      connectionBanner.classList.add('hidden');
      settingsUi.setLaunchError(msg);
    } else {
      connectionBanner.classList.remove('hidden');
      connectionBanner.classList.add('is-error');
      connectionBannerText.textContent = msg;
      connActionBtn.textContent = 'Restart';
      connActionBtn.classList.remove('hidden');
      connSettingsBtn.classList.remove('hidden');
    }
  } else {
    connectionBanner.classList.remove('hidden', 'is-error');
    connectionBannerText.textContent = message ?? 'ATC backend is not running.';
    connActionBtn.textContent = 'Start ATC';
    connActionBtn.classList.remove('hidden');
    connSettingsBtn.classList.remove('hidden');
  }
}

// ── Timeline Builders (Vertical Step Rail + Calm Cards) ─────────────

function ensureTurnRail(): HTMLDivElement {
  if (!activeTurnRail) {
    activeTurnRail = document.createElement('div');
    activeTurnRail.className = 'turn-rail';
    timeline.appendChild(activeTurnRail);
  }
  return activeTurnRail;
}

function appendUserMessage(
  text: string,
  tag?: 'monitor' | 'steer' | 'skill' | 'run',
  images?: ImageAttachmentInfo[]
): void {
  const hasImages = Boolean(images && images.length > 0);
  if (!text.trim() && !hasImages) {
    return;
  }
  hideEmptyState();
  finishThinking();
  flushAssistantMarkdown(true);
  activeAssistant = undefined;
  activeTurnRail = undefined;

  const wrap = document.createElement('div');
  wrap.className = 'user-turn';

  const meta = document.createElement('div');
  const timeStr = formatTime(new Date());
  if (tag === 'monitor') {
    meta.className = 'turn-meta-row';
    meta.innerHTML = `<span class="turn-tag is-monitor">Monitor update</span><span>${escapeHtml(timeStr)}</span>`;
  } else if (tag === 'steer') {
    meta.className = 'turn-meta-row';
    meta.innerHTML = `<span class="turn-tag is-steer">Steered</span><span>${escapeHtml(timeStr)}</span>`;
  } else {
    meta.className = 'turn-meta-row is-right';
    meta.textContent = timeStr;
  }
  wrap.appendChild(meta);

  const box = document.createElement('div');
  box.className = `msg-user-box${tag === 'monitor' ? ' is-monitor' : tag === 'steer' ? ' is-steer' : ''}`;
  if (hasImages && images) {
    box.appendChild(createImageStrip(images));
  }
  if (text.trim()) {
    const textEl = document.createElement('div');
    textEl.className = 'msg-user-text';
    textEl.textContent = text;
    box.appendChild(textEl);
  }
  wrap.appendChild(box);

  timeline.appendChild(wrap);
  scrollToBottom(true);
}

function appendMonitorMessage(raw: string): void {
  if (!raw.trim()) {
    return;
  }
  hideEmptyState();
  finishThinking();
  flushAssistantMarkdown(true);
  activeAssistant = undefined;
  activeTurnRail = undefined;

  const parsed = parseMonitorMessage(raw);
  const timeStr = formatTime(new Date());

  const card = document.createElement('div');
  card.className = `monitor-card${expandedView ? '' : ' collapsed'}${parsed.isFailure ? ' is-failure' : ''}`;

  const header = document.createElement('button');
  header.type = 'button';
  header.className = 'monitor-card-header';
  header.setAttribute('aria-expanded', String(expandedView));
  header.dataset.tip = parsed.monitorName
    ? `Monitor ${parsed.monitorId ?? ''}: ${parsed.monitorName}`.trim()
    : 'Monitor update';
  header.dataset.tipSub = 'Click to expand or fold monitor output';

  const idHtml = parsed.monitorId
    ? `<span class="monitor-id-badge${parsed.isFailure ? ' is-failure' : ''}">${escapeHtml(parsed.monitorId)}</span>`
    : `<span class="monitor-id-badge${parsed.isFailure ? ' is-failure' : ''}">MON</span>`;
  const nameHtml = `<span class="monitor-name">${escapeHtml(parsed.monitorName ?? 'Monitor update')}</span>`;
  const previewHtml = parsed.preview
    ? `<span class="monitor-preview">${escapeHtml(parsed.preview)}</span>`
    : '';
  const metaParts: string[] = [];
  if (parsed.lineCount > 1) {
    metaParts.push(`${parsed.lineCount}L`);
  }
  metaParts.push(timeStr);

  header.innerHTML = `
    <span class="monitor-header-left">
      ${idHtml}
      ${nameHtml}
      ${previewHtml}
    </span>
    <span class="monitor-header-right">
      <span class="monitor-meta">${escapeHtml(metaParts.join(' · '))}</span>
      <span class="monitor-chevron">▾</span>
    </span>
  `;

  header.addEventListener('click', () => {
    const nowCollapsed = card.classList.toggle('collapsed');
    header.setAttribute('aria-expanded', String(!nowCollapsed));
  });

  const bodyWrap = document.createElement('div');
  bodyWrap.className = 'monitor-card-body';

  const bodyBar = document.createElement('div');
  bodyBar.className = 'monitor-body-bar';
  bodyBar.innerHTML = `
    <span class="monitor-untrusted-note">${parsed.isFailure ? 'Monitor error report' : 'Untrusted monitor output'}</span>
    <button type="button" class="code-action-btn" data-copy-code="${encodeURIComponent(parsed.body)}"
      data-tip="Copy monitor message">Copy</button>
  `;
  bodyWrap.appendChild(bodyBar);

  const rendered = document.createElement('div');
  rendered.className = 'monitor-rendered msg-assistant';
  rendered.innerHTML = parsed.body
    ? renderMarkdown(parsed.body, { scalaCodeAction: 'none' })
    : '<p class="md-p"><em>(empty monitor message)</em></p>';
  bodyWrap.appendChild(rendered);

  card.appendChild(header);
  card.appendChild(bodyWrap);
  timeline.appendChild(card);
  scrollToBottom(true);
}

function appendNotice(kind: 'info' | 'success' | 'warn' | 'error', message: string): void {
  hideEmptyState();
  const el = document.createElement('div');
  el.className = `notice notice-${kind}`;
  el.textContent = message;
  if (activeTurnRail) {
    const step = document.createElement('div');
    step.className = `rail-step notice-step notice-step-${kind}`;
    const dot = document.createElement('span');
    dot.className = 'rail-dot';
    step.appendChild(dot);
    step.appendChild(el);
    activeTurnRail.appendChild(step);
  } else {
    timeline.appendChild(el);
  }
  scrollToBottom();
}

function appendThinkingDelta(delta: string): void {
  hideEmptyState();
  if (!activeThinking) {
    const rail = ensureTurnRail();
    const step = document.createElement('div');
    step.className = `rail-step thinking-step${expandedView ? ' is-open' : ''}`;

    const dot = document.createElement('span');
    dot.className = 'rail-dot is-running';

    const toggle = document.createElement('button');
    toggle.type = 'button';
    toggle.className = 'thinking-toggle';
    toggle.innerHTML = '<span class="thinking-label">Thinking…</span><span class="thinking-chevron">›</span>';
    toggle.addEventListener('click', () => {
      step.classList.toggle('is-open');
    });

    const body = document.createElement('div');
    body.className = 'thinking-body';

    step.appendChild(dot);
    step.appendChild(toggle);
    step.appendChild(body);
    rail.appendChild(step);

    const startedAt = Date.now();
    const label = toggle.querySelector('.thinking-label') as HTMLSpanElement;
    const timerId = window.setInterval(() => {
      const secs = Math.max(1, Math.round((Date.now() - startedAt) / 1000));
      label.textContent = `Thinking… ${secs}s`;
    }, 1000);

    activeThinking = { step, dot, label, body, text: '', startedAt, timerId };
  }
  activeThinking.text += delta;
  activeThinking.body.textContent = activeThinking.text;
  scrollToBottom();
}

function finishThinking(): void {
  if (activeThinking) {
    window.clearInterval(activeThinking.timerId);
    const secs = Math.max(1, Math.round((Date.now() - activeThinking.startedAt) / 1000));
    activeThinking.dot.className = 'rail-dot';
    activeThinking.label.textContent = `Thought for ${secs}s`;
    activeThinking = undefined;
  }
}

function appendAssistantDelta(text: string): void {
  hideEmptyState();
  if (!activeAssistant) {
    const rail = ensureTurnRail();
    const step = document.createElement('div');
    step.className = 'rail-step assistant-step';

    const head = document.createElement('div');
    head.className = 'assistant-head';
    head.textContent = formatTime(new Date());
    step.appendChild(head);

    const bodyWrap = document.createElement('div');
    bodyWrap.className = 'assistant-body-wrap';

    const dot = document.createElement('span');
    dot.className = 'rail-dot';
    bodyWrap.appendChild(dot);

    const container = document.createElement('div');
    container.className = 'msg-assistant';
    bodyWrap.appendChild(container);

    step.appendChild(bodyWrap);
    rail.appendChild(step);
    activeAssistant = { step, container, markdown: '' };
  }
  activeAssistant.markdown += text;
  if (pendingAssistantRenderTimer === undefined) {
    pendingAssistantRenderTimer = window.setTimeout(() => flushAssistantMarkdown(false), 60);
  }
}

function startToolStep(
  id: number,
  title: string,
  code: string,
  texts: Array<{ name: string; chars: number }>
): void {
  hideEmptyState();
  finishThinking();
  flushAssistantMarkdown(true);
  activeAssistant = undefined;

  const rail = ensureTurnRail();
  const step = document.createElement('div');
  step.className = 'rail-step tool-step';

  const dot = document.createElement('span');
  dot.className = 'rail-dot is-running';
  step.appendChild(dot);

  const firstLine =
    code
      .split('\n')
      .map((l) => l.trim())
      .find((l) => l.length > 0 && !l.startsWith('//')) ?? '';
  const displayKind = title === 'run_scala' || title === '/run' ? 'Run' : title;

  const header = document.createElement('div');
  header.className = 'tool-row-header';
  header.innerHTML = `
    <div class="tool-row-left">
      <span class="tool-kind-name">${escapeHtml(displayKind)}</span>
      <span class="tool-summary-text">${escapeHtml(firstLine.slice(0, 80))}</span>
    </div>
    <div class="tool-row-meta">
      <span class="tool-meta-badge hidden"></span>
      <span class="tool-time">running</span>
      <span class="tool-chevron">▾</span>
    </div>
  `;
  header.addEventListener('click', () => {
    step.classList.toggle('collapsed');
  });
  step.appendChild(header);

  const card = document.createElement('div');
  card.className = 'tool-io-card';

  // Code Row (full-width Scala source + optional texts pills + Run/Copy actions)
  const encodedCode = encodeURIComponent(code);
  const inRow = document.createElement('div');
  inRow.className = 'tool-io-row is-code';
  const textsHtml =
    texts.length > 0
      ? `<div class="tool-texts-pills">${texts
          .map((t) => `<span class="text-pill">texts("${escapeHtml(t.name)}") · ${t.chars}c</span>`)
          .join('')}</div>`
      : '';
  inRow.innerHTML = `
    <div class="tool-io-content">
      <pre class="tool-code">${highlightScala(code)}</pre>
      ${textsHtml}
    </div>
    <div class="tool-hover-actions">
      <button type="button" class="code-action-btn" data-rerun-code="${encodedCode}"
        data-tip="Re-run in ATC Scala REPL"
        data-tip-sub="Evaluates this snippet in the shared sandbox (/run)">Run</button>
      <button type="button" class="code-action-btn" data-copy-code="${encodedCode}"
        data-tip="Copy code to clipboard">Copy</button>
    </div>
  `;
  card.appendChild(inRow);

  // Output Row (hidden until live prints, command output, classified output, return value, or error)
  const outRow = document.createElement('div');
  outRow.className = 'tool-io-row is-out hidden';
  const outBox = document.createElement('div');
  outBox.className = 'tool-io-content tool-out-content';
  const outActions = document.createElement('div');
  outActions.className = 'tool-hover-actions';
  outActions.innerHTML = `<button type="button" class="code-action-btn" data-copy-output
    data-tip="Copy output to clipboard">Copy</button>`;
  outRow.appendChild(outBox);
  outRow.appendChild(outActions);
  card.appendChild(outRow);

  // Diff Row (hidden until file_changed arrives)
  const diffRow = document.createElement('div');
  diffRow.className = 'tool-io-row is-diff hidden';
  const diffContainer = document.createElement('div');
  diffContainer.className = 'tool-io-content';
  diffRow.appendChild(diffContainer);
  card.appendChild(diffRow);

  step.appendChild(card);
  rail.appendChild(step);

  activeTool = {
    id,
    step,
    dot,
    metaBadgeEl: header.querySelector('.tool-meta-badge') as HTMLSpanElement,
    timeEl: header.querySelector('.tool-time') as HTMLSpanElement,
    outRow,
    outBox,
    diffRow,
    diffContainer,
    code,
    diffCount: 0,
    hasClassified: false,
  };
  scrollToBottom();
}

function createClassifiedBox(text: string): HTMLSpanElement {
  const box = document.createElement('span');
  box.className = text.includes('\n') ? 'classified-box is-multiline' : 'classified-box';
  box.dataset.tip = 'Classified — hidden from model';
  box.dataset.tipSub = 'This content is classified; only you can see it and the model cannot.';
  box.textContent = text;
  return box;
}

function appendToolPrint(text: string, classified: boolean): void {
  const tool = activeTool;
  if (!tool) {
    if (classified) {
      hideEmptyState();
      const pre = document.createElement('pre');
      pre.className = 'tool-output tool-live-pre';
      pre.dataset.rawText = text;
      pre.appendChild(createClassifiedBox(text.replace(/\r?\n$/, '')));
      timeline.appendChild(pre);
      scrollToBottom();
    }
    return;
  }
  tool.outRow.classList.remove('hidden');
  if (classified) {
    tool.hasClassified = true;
  }

  // Keep plain and classified prints in one live stream so inline `print(...)` flows naturally
  // and classified boxes wrap tightly around only the classified content rather than a full line.
  let pre = tool.outBox.lastElementChild as HTMLPreElement | null;
  if (!pre || !pre.classList.contains('tool-live-pre')) {
    pre = document.createElement('pre');
    pre.className = 'tool-output tool-live-pre';
    pre.dataset.rawText = '';
    pre.dataset.trailingNl = '';
    tool.outBox.appendChild(pre);
  }

  if (pre.dataset.trailingNl) {
    pre.appendChild(document.createTextNode(pre.dataset.trailingNl));
    pre.dataset.trailingNl = '';
  }

  let body = text;
  let trailingNl = '';
  if (body.endsWith('\r\n')) {
    body = body.slice(0, -2);
    trailingNl = '\n';
  } else if (body.endsWith('\n')) {
    body = body.slice(0, -1);
    trailingNl = '\n';
  }

  if (classified) {
    const lastNode = pre.lastChild;
    if (lastNode instanceof HTMLSpanElement && lastNode.classList.contains('classified-box')) {
      const merged = (lastNode.textContent ?? '') + body;
      lastNode.textContent = merged;
      if (merged.includes('\n')) {
        lastNode.classList.add('is-multiline');
      }
    } else {
      pre.appendChild(createClassifiedBox(body));
    }
  } else if (body.length > 0) {
    pre.appendChild(document.createTextNode(body));
  }

  pre.dataset.trailingNl = trailingNl;
  pre.dataset.rawText = (pre.dataset.rawText ?? '') + text;
  scrollToBottom();
}

function appendCommandRunning(command: string): void {
  const tool = activeTool;
  if (!tool) {
    setLiveStatus(`running ${command}`);
    return;
  }
  tool.outRow.classList.remove('hidden');
  const el = document.createElement('div');
  el.className = 'cmd-live';
  el.textContent = `$ ${command}`;
  tool.outBox.appendChild(el);
  scrollToBottom();
}

function appendCommandOutput(text: string): void {
  const tool = activeTool;
  if (!tool) {
    return;
  }
  tool.outRow.classList.remove('hidden');
  let pre = tool.outBox.lastElementChild;
  if (!pre || !pre.classList.contains('tool-cmd-pre')) {
    pre = document.createElement('pre');
    pre.className = 'tool-output tool-cmd-pre';
    tool.outBox.appendChild(pre);
  }
  pre.textContent = (pre.textContent ?? '') + text;
  scrollToBottom();
}

function appendFileChange(filePath: string, summary: string, preview: string): void {
  const startLine = parseDiffStartLine(preview);

  const item = document.createElement('div');
  item.className = 'file-diff-item';

  const header = document.createElement('div');
  header.className = 'file-change-header';

  const linkBtn = document.createElement('button');
  linkBtn.type = 'button';
  linkBtn.className = 'file-link-btn';
  linkBtn.textContent = filePath;
  linkBtn.dataset.tip = `Open ${filePath}`;
  linkBtn.dataset.tipSub = startLine ? `Jumps to line ${startLine} in editor` : 'Opens file in editor';
  linkBtn.addEventListener('click', (e) => {
    e.stopPropagation();
    vscode.postMessage({ type: 'open_file', path: filePath, line: startLine });
  });

  const right = document.createElement('div');
  right.className = 'file-change-right';
  right.innerHTML = formatDiffSummaryHtml(summary);

  const diffBtn = document.createElement('button');
  diffBtn.type = 'button';
  diffBtn.className = 'code-action-btn';
  diffBtn.textContent = 'Diff';
  diffBtn.dataset.tip = 'Open side-by-side Git diff';
  diffBtn.dataset.tipSub = `Compares ${filePath} in VS Code's diff viewer`;
  diffBtn.addEventListener('click', (e) => {
    e.stopPropagation();
    vscode.postMessage({ type: 'open_diff', path: filePath });
  });

  right.appendChild(diffBtn);
  header.appendChild(linkBtn);
  header.appendChild(right);
  item.appendChild(header);

  if (preview.trim().length > 0) {
    const diffBody = document.createElement('div');
    diffBody.className = 'diff-body';
    diffBody.innerHTML = renderDiffHtml(preview);
    item.appendChild(diffBody);
  }

  if (activeTool) {
    activeTool.diffCount += 1;
    activeTool.diffRow.classList.remove('hidden');
    activeTool.diffContainer.appendChild(item);
  } else {
    hideEmptyState();
    const wrap = document.createElement('div');
    wrap.className = 'tool-io-card';
    wrap.style.padding = '8px 10px';
    wrap.appendChild(item);
    timeline.appendChild(wrap);
  }
  scrollToBottom();
}

function finishToolStep(
  success: boolean,
  millis: number,
  output: string,
  error?: string,
  images?: ImageAttachmentInfo[]
): void {
  if (!activeTool) {
    return;
  }
  const t = activeTool;
  t.step.classList.add(success ? 'tool-ok' : 'tool-fail');
  t.dot.className = `rail-dot ${success ? 'is-ok' : 'is-fail'}`;
  t.timeEl.textContent = millis > 0 ? `${millis}ms` : '';

  const hasImages = Boolean(images && images.length > 0);
  const badges: string[] = [];
  if (!success) {
    badges.push('error');
    t.metaBadgeEl.classList.add('is-err');
  } else if (t.hasClassified) {
    badges.push('🔒');
    t.metaBadgeEl.classList.add('is-classified');
    t.metaBadgeEl.dataset.tip = 'Contains classified output';
    t.metaBadgeEl.dataset.tipSub = 'Hidden from the model; only visible to you';
  }
  if (hasImages && images) {
    badges.push(`${images.length} image${images.length === 1 ? '' : 's'}`);
  }
  if (t.diffCount > 0) {
    badges.push(`${t.diffCount} file${t.diffCount === 1 ? '' : 's'}`);
  }
  if (badges.length > 0) {
    t.metaBadgeEl.textContent = badges.join(' · ');
    t.metaBadgeEl.classList.remove('hidden');
  }

  const displayText = error && error.trim().length > 0 ? error.trim() : output.trim();
  const livePres = Array.from(t.outBox.querySelectorAll<HTMLElement>('.tool-live-pre'));
  const liveText = livePres.map((el) => el.dataset.rawText ?? el.textContent ?? '').join('').trim();

  if (displayText.length > 0 && (!success || livePres.length === 0 || displayText !== liveText)) {
    t.outRow.classList.remove('hidden');
    if (!success) {
      t.outRow.classList.add('is-error');
    }
    const resPre = document.createElement('pre');
    resPre.className = `tool-output${success ? '' : ' is-error'}`;
    resPre.textContent = displayText;
    t.outBox.appendChild(resPre);
  }

  if (hasImages && images) {
    t.outRow.classList.remove('hidden');
    t.outBox.appendChild(createImageStrip(images, 'is-tool'));
  }

  // Fold finished executions by default unless expanded view (Ctrl+O) is active, the tool
  // printed classified content, or it inspected images.
  if (!expandedView && !t.hasClassified && !hasImages) {
    t.step.classList.add('collapsed');
  }

  activeTool = undefined;
  scrollToBottom();
}

function appendOutputBlock(title: string, content: string, language: 'text' | 'scala' | 'markdown'): void {
  hideEmptyState();
  const foldByDefault = title === 'Usage & Context';
  const summary = summarizeOutputBlock(title, content);

  const host = activeTurnRail ?? timeline;
  const inRail = host === activeTurnRail;

  const block = document.createElement('div');
  block.className = `${inRail ? 'rail-step ' : ''}disclosure-block${foldByDefault ? '' : ' is-open'}`;

  if (inRail) {
    const dot = document.createElement('span');
    dot.className = 'rail-dot';
    block.appendChild(dot);
  }

  const toggle = document.createElement('button');
  toggle.type = 'button';
  toggle.className = 'disclosure-toggle';
  toggle.setAttribute('aria-expanded', String(!foldByDefault));
  toggle.innerHTML = `
    <span class="disclosure-left">
      <span class="disclosure-title">${escapeHtml(title)}</span>
      <span class="disclosure-summary">${escapeHtml(summary)}</span>
    </span>
    <span class="disclosure-chevron">›</span>
  `;
  toggle.addEventListener('click', () => {
    const open = block.classList.toggle('is-open');
    toggle.setAttribute('aria-expanded', String(open));
  });
  block.appendChild(toggle);

  const body = document.createElement('div');
  body.className = 'disclosure-body';
  if (language === 'markdown') {
    const md = document.createElement('div');
    md.className = 'disclosure-body-md msg-assistant';
    md.innerHTML = renderMarkdown(content);
    body.appendChild(md);
  } else if (language === 'scala') {
    const pre = document.createElement('pre');
    pre.className = 'output-card-pre';
    pre.innerHTML = highlightScala(content);
    body.appendChild(pre);
  } else {
    const pre = document.createElement('pre');
    pre.className = 'output-card-pre';
    pre.textContent = content;
    body.appendChild(pre);
  }

  block.appendChild(body);
  host.appendChild(block);
  scrollToBottom(true);
}

// ── Interactive Blocking Prompt Cards ───────────────────────────────

type PromptOutcome =
  | 'allow'
  | 'allow-session'
  | 'allow-always'
  | 'deny'
  | 'revise'
  | 'caution'
  | 'muted';

function applyPromptOutcome(
  card: HTMLElement,
  header: HTMLElement,
  label: string,
  outcome: PromptOutcome,
  icon?: string
): void {
  card.classList.add('resolved');
  if (outcome !== 'muted') {
    card.classList.add(`outcome-${outcome}`);
  }
  const parentStep = card.parentElement;
  if (parentStep?.classList.contains('prompt-step')) {
    parentStep.classList.remove('is-pending');
    if (outcome !== 'muted') {
      parentStep.classList.add(`outcome-${outcome}`);
    }
  }
  const badge = header.querySelector<HTMLSpanElement>('.prompt-resolved-badge');
  if (badge) {
    badge.textContent = label;
    badge.title = label;
  }
  if (icon !== undefined) {
    const iconEl = header.querySelector<HTMLSpanElement>('.prompt-card-icon');
    if (iconEl) {
      iconEl.textContent = icon;
    }
  }
}

function appendPromptAnswerBox(body: HTMLElement, label: string, text: string): void {
  const answerBox = document.createElement('div');
  answerBox.className = 'ask-answer-box';
  const answerLabel = document.createElement('span');
  answerLabel.className = 'ask-answer-label';
  answerLabel.textContent = label;
  const answerVal = document.createElement('div');
  answerVal.className = 'ask-answer-text';
  answerVal.textContent = text;
  answerBox.appendChild(answerLabel);
  answerBox.appendChild(answerVal);
  body.appendChild(answerBox);
}

function renderPermissionCard(ev: PermissionRequestEvent): void {
  if (openPromptCards.has(ev.id)) {
    return;
  }
  hideEmptyState();
  const card = document.createElement('div');
  card.className = 'prompt-card kind-permission';

  const header = document.createElement('div');
  header.className = 'prompt-card-header';
  header.innerHTML =
    `<span class="prompt-card-title"><span class="prompt-card-icon" aria-hidden="true">⚠</span>` +
    `<span class="prompt-card-title-text">${escapeHtml(ev.title)}</span></span>` +
    '<span class="prompt-resolved-badge"></span>';
  card.appendChild(header);

  const body = document.createElement('div');
  body.className = 'prompt-card-body';

  const kvList = document.createElement('div');
  kvList.className = 'prompt-kv-list';
  for (const line of ev.details) {
    const parsed = parseDetailRow(line);
    const row = document.createElement('div');
    row.className = `prompt-kv-row${parsed.isNote ? ' is-note' : ''}`;
    row.innerHTML = `<span class="prompt-kv-key">${escapeHtml(parsed.key)}</span><span class="prompt-kv-val">${escapeHtml(parsed.value)}</span>`;
    kvList.appendChild(row);
  }
  body.appendChild(kvList);

  const controls = document.createElement('div');
  controls.className = 'prompt-controls';

  const primaryRow = document.createElement('div');
  primaryRow.className = 'action-grid';

  const secondaryRow = document.createElement('div');
  secondaryRow.className = ev.saveTarget ? 'action-grid' : 'action-grid single-col';

  const linkRow = document.createElement('div');
  linkRow.className = 'action-link-row';

  const reviseBox = document.createElement('div');
  reviseBox.className = 'revise-box hidden';
  const reviseInput = document.createElement('input');
  reviseInput.type = 'text';
  reviseInput.className = 'revise-input';
  reviseInput.placeholder = 'Tell ATC what to change instead…';
  const reviseSend = document.createElement('button');
  reviseSend.type = 'button';
  reviseSend.className = 'btn btn-primary btn-sm';
  reviseSend.textContent = 'Send';
  reviseBox.appendChild(reviseInput);
  reviseBox.appendChild(reviseSend);

  let settled = false;
  const finalizeCard = (
    label: string,
    outcome: PromptOutcome,
    icon: string,
    noteText?: string,
    expired = false
  ) => {
    if (settled) {
      return;
    }
    settled = true;
    openPromptCards.delete(ev.id);
    if (expired) {
      card.classList.add('is-expired');
    }
    controls.remove();
    applyPromptOutcome(card, header, label, outcome, icon);
    if (noteText && noteText.trim().length > 0) {
      appendPromptAnswerBox(body, 'Instructions', noteText);
    }
    finishPromptOverlayCard(card);
  };

  const resolve = (
    decision: 'allow_once' | 'allow_session' | 'allow_always' | 'deny' | 'revise',
    label: string,
    outcome: PromptOutcome,
    icon: string,
    instructions?: string
  ) => {
    if (settled || lastConnectionStatus !== 'ready') {
      return;
    }
    sendAtc({ type: 'permission_response', id: ev.id, decision, instructions });
    finalizeCard(label, outcome, icon, instructions);
  };

  openPromptCards.set(ev.id, {
    kind: 'turn',
    expire: (label) => finalizeCard(label, 'muted', '–', undefined, true),
  });

  const makeBtn = (parent: HTMLElement, label: string, cls: string, onClick: () => void, tip?: string, tipSub?: string) => {
    const b = document.createElement('button');
    b.type = 'button';
    b.className = `btn btn-sm ${cls}`;
    b.textContent = label;
    if (tip) {
      b.dataset.tip = tip;
    }
    if (tipSub) {
      b.dataset.tipSub = tipSub;
    }
    b.addEventListener('click', onClick);
    parent.appendChild(b);
  };

  makeBtn(
    primaryRow,
    'Allow Once',
    'btn-primary',
    () => resolve('allow_once', 'Allowed once', 'allow', '✓'),
    'Allow only inside this request block',
    'Capability expires as soon as the block finishes'
  );
  makeBtn(
    primaryRow,
    'Deny',
    'btn-danger',
    () => resolve('deny', 'Denied', 'deny', '✕'),
    'Deny this permission request',
    'Blocks the operation and reports the refusal to ATC'
  );
  makeBtn(
    secondaryRow,
    'Allow Session',
    'btn-secondary',
    () => resolve('allow_session', 'Allowed for session', 'allow-session', '✓'),
    'Allow until session ends',
    'Can be revoked anytime from the grants chip or /perms revoke'
  );
  if (ev.saveTarget) {
    makeBtn(
      secondaryRow,
      'Always Allow',
      'btn-secondary',
      () => resolve('allow_always', `Saved to ${ev.saveTarget}`, 'allow-always', '★'),
      `Persist grant in ${ev.saveTarget}`,
      'Applies to this session and future sessions in this project'
    );
  }

  const reviseToggle = document.createElement('button');
  reviseToggle.type = 'button';
  reviseToggle.className = 'text-link-btn';
  reviseToggle.textContent = 'Tell ATC what to change instead…';
  reviseToggle.addEventListener('click', () => {
    reviseBox.classList.toggle('hidden');
    if (!reviseBox.classList.contains('hidden')) {
      reviseInput.focus();
    }
  });
  linkRow.appendChild(reviseToggle);

  const submitRevision = () => {
    const txt = reviseInput.value.trim();
    if (!txt) {
      return;
    }
    resolve('revise', 'Revised', 'revise', '↺', txt);
  };
  reviseSend.addEventListener('click', submitRevision);
  reviseInput.addEventListener('keydown', (e) => {
    if (e.key === 'Enter') {
      e.preventDefault();
      submitRevision();
    }
  });

  controls.appendChild(primaryRow);
  controls.appendChild(secondaryRow);
  controls.appendChild(linkRow);
  controls.appendChild(reviseBox);
  body.appendChild(controls);
  card.appendChild(body);
  mountPromptCard(card);
}

function renderAskCard(ev: AskRequestEvent): void {
  if (openPromptCards.has(ev.id)) {
    return;
  }
  hideEmptyState();
  const card = document.createElement('div');
  card.className = 'prompt-card kind-ask';

  const header = document.createElement('div');
  header.className = 'prompt-card-header';
  const headerTitle = ev.multiple ? 'Question · Select one or more' : 'Question';
  header.innerHTML =
    `<span class="prompt-card-title"><span class="ask-header-dot" aria-hidden="true">?</span>${headerTitle}</span>` +
    '<span class="prompt-resolved-badge"></span>';
  card.appendChild(header);

  const body = document.createElement('div');
  body.className = 'prompt-card-body';

  const questionEl = document.createElement('div');
  questionEl.className = 'ask-question';
  questionEl.textContent = ev.question;
  body.appendChild(questionEl);

  const controls = document.createElement('div');
  controls.className = 'ask-controls';

  const selected = new Set<string>();
  let settled = false;
  const finalizeCard = (statusBadge: string, outcome: PromptOutcome, answerText?: string, expired = false) => {
    if (settled) {
      return;
    }
    settled = true;
    openPromptCards.delete(ev.id);
    if (expired) {
      card.classList.add('is-expired');
    }
    controls.remove();
    applyPromptOutcome(card, header, statusBadge, outcome);
    if (answerText && answerText.trim().length > 0) {
      appendPromptAnswerBox(body, 'Answer', answerText);
    }
    finishPromptOverlayCard(card);
  };

  const resolve = (answer: string | null) => {
    if (settled || lastConnectionStatus !== 'ready') {
      return;
    }
    sendAtc({ type: 'ask_response', id: ev.id, answer });
    if (answer !== null) {
      finalizeCard('Answered', 'revise', answer);
    } else {
      finalizeCard('Skipped', 'muted');
    }
  };

  openPromptCards.set(ev.id, {
    kind: 'turn',
    expire: (label) => finalizeCard(label, 'muted', undefined, true),
  });

  const submitBtn = document.createElement('button');
  submitBtn.type = 'button';
  submitBtn.className = 'btn btn-primary btn-sm ask-send-btn';
  submitBtn.textContent = 'Send';

  const syncSubmitLabel = () => {
    if (ev.multiple && selected.size > 0) {
      submitBtn.textContent = `Send (${selected.size})`;
    } else {
      submitBtn.textContent = 'Send';
    }
  };

  if (ev.options.length > 0) {
    const optsWrap = document.createElement('div');
    optsWrap.className = 'ask-options';
    for (const opt of ev.options) {
      const btn = document.createElement('button');
      btn.type = 'button';
      btn.className = 'ask-option-btn';
      btn.innerHTML =
        `<span class="ask-option-label">${escapeHtml(opt)}</span>` +
        `<span class="ask-option-indicator">${ev.multiple ? '○' : '→'}</span>`;
      btn.addEventListener('click', () => {
        if (!ev.multiple) {
          resolve(opt);
        } else {
          const check = btn.querySelector('.ask-option-indicator') as HTMLSpanElement;
          if (selected.has(opt)) {
            selected.delete(opt);
            btn.classList.remove('selected');
            check.textContent = '○';
          } else {
            selected.add(opt);
            btn.classList.add('selected');
            check.textContent = '✓';
          }
          syncSubmitLabel();
        }
      });
      optsWrap.appendChild(btn);
    }
    controls.appendChild(optsWrap);
  }

  const customRow = document.createElement('div');
  customRow.className = 'ask-custom-row';
  const input = document.createElement('textarea');
  input.rows = 1;
  input.className = 'ask-text-input';
  input.placeholder = ev.options.length > 0 ? 'Or write a custom answer…' : 'Type your answer…';

  const autoResizeAskInput = () => {
    input.style.height = 'auto';
    input.style.height = `${Math.min(input.scrollHeight, 120)}px`;
  };
  input.addEventListener('input', autoResizeAskInput);

  const doSubmit = () => {
    const typed = input.value.trim();
    if (ev.multiple && selected.size > 0) {
      const all = typed ? [...selected, typed] : [...selected];
      resolve(all.join(', '));
    } else if (typed) {
      resolve(typed);
    } else if (selected.size > 0) {
      resolve([...selected].join(', '));
    }
  };
  submitBtn.addEventListener('click', doSubmit);
  input.addEventListener('keydown', (e) => {
    if (e.key === 'Enter' && !e.shiftKey) {
      e.preventDefault();
      doSubmit();
    }
  });

  customRow.appendChild(input);
  customRow.appendChild(submitBtn);
  controls.appendChild(customRow);

  const skipRow = document.createElement('div');
  skipRow.className = 'action-link-row';
  const skipBtn = document.createElement('button');
  skipBtn.type = 'button';
  skipBtn.className = 'text-link-btn';
  skipBtn.textContent = 'Skip question';
  skipBtn.addEventListener('click', () => resolve(null));
  skipRow.appendChild(skipBtn);
  controls.appendChild(skipRow);

  body.appendChild(controls);
  card.appendChild(body);
  mountPromptCard(card);
  if (ev.options.length === 0) {
    input.focus();
  }
}

function renderSkillCard(ev: SkillRequestEvent): void {
  if (openPromptCards.has(ev.id)) {
    return;
  }
  hideEmptyState();
  const card = document.createElement('div');
  card.className = 'prompt-card kind-skill';

  const verb = ev.isUpdate ? 'Update' : 'Create';
  const header = document.createElement('div');
  header.className = 'prompt-card-header';
  header.innerHTML = `<span>${verb} Skill /${escapeHtml(ev.name)}</span><span class="prompt-resolved-badge"></span>`;
  card.appendChild(header);

  const body = document.createElement('div');
  body.className = 'prompt-card-body';

  const invocationText = ev.disableModelInvocation
    ? `Manual /${ev.name} only (disabled from model catalog)`
    : `Manual /${ev.name} & model catalog`;
  const meta = document.createElement('div');
  meta.className = 'prompt-meta';
  meta.textContent = ev.reason ? `${ev.displayDir} · ${ev.reason}` : ev.displayDir;
  body.appendChild(meta);

  const invRow = document.createElement('div');
  invRow.className = 'skill-meta-row';
  invRow.innerHTML = `<span class="prompt-kv-key">invocation</span><span class="prompt-kv-val">${escapeHtml(invocationText)}</span>`;
  body.appendChild(invRow);

  if (ev.notes.length > 0) {
    const ul = document.createElement('ul');
    ul.className = 'prompt-notes';
    ul.innerHTML = ev.notes.map((n) => `<li>${escapeHtml(n)}</li>`).join('');
    body.appendChild(ul);
  }

  for (const file of ev.files) {
    if (file.action === 'unchanged') {
      continue;
    }
    const fWrap = document.createElement('div');
    fWrap.className = 'file-diff-item';
    const fHead = document.createElement('div');
    fHead.className = 'file-change-header';
    const actionBadge = `<span class="skill-action-tag is-${escapeHtml(file.action)}">${escapeHtml(file.action)}</span>`;
    const expandBtnHtml =
      file.lines.length > 40
        ? `<button type="button" class="code-action-btn" data-toggle-skill-diff>Full height (${file.lines.length}L)</button>`
        : '';
    fHead.innerHTML = `<span class="skill-file-head-left">${actionBadge}<span class="skill-file-path">${escapeHtml(file.relativePath)}</span></span><span class="skill-file-head-right">${expandBtnHtml}<span class="diff-stat"><span class="diff-stat-add">+${file.addedLines}</span><span class="diff-stat-del">-${file.removedLines}</span></span></span>`;
    fWrap.appendChild(fHead);

    // Render the complete diff inside a scrollable box so persistent skill instructions are never hidden.
    const diffBody = document.createElement('div');
    diffBody.className = 'diff-body is-skill-diff';
    diffBody.innerHTML = file.lines
      .map((l) => {
        const prefix = l.kind === 'added' ? '+ ' : l.kind === 'removed' ? '- ' : l.kind === 'context' ? '  ' : '';
        return `<div class="diff-line diff-${l.kind}">${escapeHtml(prefix + l.text)}</div>`;
      })
      .join('');
    const toggleBtn = fHead.querySelector<HTMLButtonElement>('[data-toggle-skill-diff]');
    if (toggleBtn) {
      toggleBtn.addEventListener('click', () => {
        const expanded = diffBody.classList.toggle('is-expanded');
        toggleBtn.textContent = expanded ? 'Collapse' : `Full height (${file.lines.length}L)`;
      });
    }
    fWrap.appendChild(diffBody);
    body.appendChild(fWrap);
  }

  const controls = document.createElement('div');
  controls.className = 'prompt-controls';

  const actionGrid = document.createElement('div');
  actionGrid.className = 'action-grid';

  const linkRow = document.createElement('div');
  linkRow.className = 'action-link-row';

  const reviseBox = document.createElement('div');
  reviseBox.className = 'revise-box hidden';
  const reviseInput = document.createElement('input');
  reviseInput.type = 'text';
  reviseInput.className = 'revise-input';
  reviseInput.placeholder = 'Tell ATC what to revise in this skill…';
  const reviseSend = document.createElement('button');
  reviseSend.type = 'button';
  reviseSend.className = 'btn btn-primary btn-sm';
  reviseSend.textContent = 'Send';
  reviseBox.appendChild(reviseInput);
  reviseBox.appendChild(reviseSend);

  let settled = false;
  const finalizeCard = (label: string, outcome: PromptOutcome, noteText?: string, expired = false) => {
    if (settled) {
      return;
    }
    settled = true;
    openPromptCards.delete(ev.id);
    if (expired) {
      card.classList.add('is-expired');
    }
    controls.remove();
    applyPromptOutcome(card, header, label, outcome);
    if (noteText && noteText.trim().length > 0) {
      appendPromptAnswerBox(body, 'Instructions', noteText);
    }
    finishPromptOverlayCard(card);
  };

  const resolve = (
    decision: 'allow_once' | 'deny' | 'revise',
    label: string,
    outcome: PromptOutcome,
    instructions?: string
  ) => {
    if (settled || lastConnectionStatus !== 'ready') {
      return;
    }
    sendAtc({ type: 'skill_response', id: ev.id, decision, instructions });
    finalizeCard(label, outcome, instructions);
  };

  openPromptCards.set(ev.id, {
    kind: 'turn',
    expire: (label) => finalizeCard(label, 'muted', undefined, true),
  });

  const approveBtn = document.createElement('button');
  approveBtn.type = 'button';
  approveBtn.className = 'btn btn-primary btn-sm';
  approveBtn.textContent = 'Approve Once';
  approveBtn.addEventListener('click', () => resolve('allow_once', 'Approved', 'allow'));

  const denyBtn = document.createElement('button');
  denyBtn.type = 'button';
  denyBtn.className = 'btn btn-danger btn-sm';
  denyBtn.textContent = 'Deny';
  denyBtn.addEventListener('click', () => resolve('deny', 'Denied', 'deny'));

  actionGrid.appendChild(approveBtn);
  actionGrid.appendChild(denyBtn);

  const revToggle = document.createElement('button');
  revToggle.type = 'button';
  revToggle.className = 'text-link-btn';
  revToggle.textContent = 'Request changes to this skill…';
  revToggle.addEventListener('click', () => {
    reviseBox.classList.toggle('hidden');
    if (!reviseBox.classList.contains('hidden')) {
      reviseInput.focus();
    }
  });
  linkRow.appendChild(revToggle);

  const submitRevision = () => {
    const txt = reviseInput.value.trim();
    if (txt) {
      resolve('revise', 'Revised', 'revise', txt);
    }
  };
  reviseSend.addEventListener('click', submitRevision);
  reviseInput.addEventListener('keydown', (e) => {
    if (e.key === 'Enter') {
      e.preventDefault();
      submitRevision();
    }
  });

  controls.appendChild(actionGrid);
  controls.appendChild(linkRow);
  controls.appendChild(reviseBox);
  body.appendChild(controls);
  card.appendChild(body);
  mountPromptCard(card);
}

function renderContinueCard(ev: ContinueRequestEvent): void {
  if (openPromptCards.has(ev.id)) {
    return;
  }
  hideEmptyState();
  const card = document.createElement('div');
  card.className = 'prompt-card kind-permission';

  const header = document.createElement('div');
  header.className = 'prompt-card-header';
  header.innerHTML = `<span>Tool call budget reached (${ev.used} calls)</span><span class="prompt-resolved-badge"></span>`;
  card.appendChild(header);

  const body = document.createElement('div');
  body.className = 'prompt-card-body';

  const grid = document.createElement('div');
  grid.className = 'action-grid';

  let settled = false;
  const finalizeCard = (label: string, outcome: PromptOutcome, expired = false) => {
    if (settled) {
      return;
    }
    settled = true;
    openPromptCards.delete(ev.id);
    if (expired) {
      card.classList.add('is-expired');
    }
    body.remove();
    applyPromptOutcome(card, header, label, outcome);
    finishPromptOverlayCard(card);
  };

  const resolve = (allow: boolean) => {
    if (settled || lastConnectionStatus !== 'ready') {
      return;
    }
    sendAtc({ type: 'continue_response', id: ev.id, allow });
    finalizeCard(allow ? `+${ev.budget} calls` : 'Stopped', allow ? 'allow' : 'deny');
  };

  openPromptCards.set(ev.id, {
    kind: 'turn',
    expire: (label) => finalizeCard(label, 'muted', true),
  });

  const allowBtn = document.createElement('button');
  allowBtn.type = 'button';
  allowBtn.className = 'btn btn-primary btn-sm';
  allowBtn.textContent = `Allow +${ev.budget} Calls`;
  allowBtn.addEventListener('click', () => resolve(true));

  const stopBtnEl = document.createElement('button');
  stopBtnEl.type = 'button';
  stopBtnEl.className = 'btn btn-secondary btn-sm';
  stopBtnEl.textContent = 'Stop Here';
  stopBtnEl.addEventListener('click', () => resolve(false));

  grid.appendChild(allowBtn);
  grid.appendChild(stopBtnEl);
  body.appendChild(grid);
  card.appendChild(body);
  mountPromptCard(card);
}

function renderTrustCard(ev: TrustRequestEvent): void {
  if (openPromptCards.has(ev.id)) {
    return;
  }
  hideEmptyState();
  const card = document.createElement('div');
  card.className = 'prompt-card kind-trust';

  const stateWord = ev.changed ? 'changed since you last trusted it' : 'not yet trusted';
  const header = document.createElement('div');
  header.className = 'prompt-card-header';
  header.innerHTML =
    `<span class="prompt-card-title"><span class="prompt-card-icon" aria-hidden="true">⚠</span>` +
    `<span class="prompt-card-title-text">Untrusted ${escapeHtml(ev.what)}</span></span>` +
    '<span class="prompt-resolved-badge"></span>';
  card.appendChild(header);

  const body = document.createElement('div');
  body.className = 'prompt-card-body';

  const sub = document.createElement('div');
  sub.className = 'prompt-sub';
  sub.innerHTML = `<code class="inline-code">${escapeHtml(ev.configPath)}</code> has ${stateWord}. It:`;
  body.appendChild(sub);

  const diffWrap = document.createElement('div');
  diffWrap.className = 'trust-diff-box';
  diffWrap.innerHTML = ev.diff
    .map(
      (row) =>
        `<div class="trust-diff-row">${row
          .map((span) => `<span class="trust-span-${span.kind}">${escapeHtml(span.text)}</span>`)
          .join('')}</div>`
    )
    .join('');
  body.appendChild(diffWrap);

  if (ev.notes.length > 0) {
    const ul = document.createElement('ul');
    ul.className = 'prompt-notes';
    ul.innerHTML = ev.notes.map((n) => `<li>${escapeHtml(n)}</li>`).join('');
    body.appendChild(ul);
  }

  const controls = document.createElement('div');
  controls.className = 'prompt-controls';

  const grid = document.createElement('div');
  grid.className = 'action-grid';

  let settled = false;
  const finalizeCard = (label: string, outcome: PromptOutcome, icon: string, expired = false) => {
    if (settled) {
      return;
    }
    settled = true;
    openPromptCards.delete(ev.id);
    if (expired) {
      card.classList.add('is-expired');
    }
    controls.remove();
    applyPromptOutcome(card, header, label, outcome, icon);
    finishPromptOverlayCard(card);
  };

  const resolve = (
    choice: 'trust' | 'without' | 'quit',
    label: string,
    outcome: PromptOutcome,
    icon: string
  ) => {
    if (settled) {
      return;
    }
    sendAtc({ type: 'trust_response', id: ev.id, choice });
    finalizeCard(label, outcome, icon);
  };

  openPromptCards.set(ev.id, {
    kind: 'trust',
    expire: (label) => finalizeCard(label, 'muted', '–', true),
  });

  const withoutBtn = document.createElement('button');
  withoutBtn.type = 'button';
  withoutBtn.className = 'btn btn-primary btn-sm';
  withoutBtn.textContent = 'Run Without Grants';
  withoutBtn.addEventListener('click', () => resolve('without', 'Without grants', 'caution', '–'));

  const trustBtn = document.createElement('button');
  trustBtn.type = 'button';
  trustBtn.className = 'btn btn-secondary btn-sm';
  trustBtn.textContent = 'Trust Config';
  trustBtn.addEventListener('click', () => resolve('trust', 'Trusted', 'allow', '✓'));

  grid.appendChild(withoutBtn);
  grid.appendChild(trustBtn);

  const cancelRow = document.createElement('div');
  cancelRow.className = 'action-link-row';
  const quitBtn = document.createElement('button');
  quitBtn.type = 'button';
  quitBtn.className = 'text-link-btn';
  quitBtn.textContent = 'Cancel startup';
  quitBtn.addEventListener('click', () => resolve('quit', 'Cancelled', 'deny', '✕'));
  cancelRow.appendChild(quitBtn);

  controls.appendChild(grid);
  controls.appendChild(cancelRow);
  body.appendChild(controls);
  card.appendChild(body);
  mountPromptCard(card);
}

// ── History Restore / Clear ─────────────────────────────────────────

function clearTimeline(): void {
  finishThinking();
  flushAssistantMarkdown(true);
  activeAssistant = undefined;
  activeTool = undefined;
  activeTurnRail = undefined;
  expireAllOpenPrompts('Cleared', false);
  for (const child of Array.from(timeline.children)) {
    if (child !== emptyState) {
      child.remove();
    }
  }
  emptyState.classList.remove('hidden');
}

function renderRestoredHistory(messages: RestoredMessage[]): void {
  clearTimeline();
  if (messages.length === 0) {
    return;
  }
  hideEmptyState();
  const resultsByCallId = new Map<string, { output: string; isError: boolean }>();
  for (const m of messages) {
    if (m.role === 'tools' && m.results) {
      for (const r of m.results) {
        resultsByCallId.set(r.callId, { output: r.output, isError: r.isError });
      }
    }
  }

  let syntheticId = 10000;
  for (const m of messages) {
    if (m.role === 'user' && m.text) {
      appendUserMessage(m.text);
    } else if (m.role === 'monitor' && m.text) {
      appendMonitorMessage(m.text);
    } else if (m.role === 'assistant') {
      if (m.calls && m.calls.length > 0) {
        for (const call of m.calls) {
          const id = syntheticId++;
          startToolStep(id, call.name, call.code, []);
          const res = resultsByCallId.get(call.id);
          finishToolStep(!(res?.isError ?? false), 0, res?.output ?? '', res?.isError ? res.output : undefined);
        }
      }
      if (m.text && m.text.trim().length > 0) {
        appendAssistantDelta(m.text);
        flushAssistantMarkdown(true);
        activeAssistant = undefined;
      }
    }
  }
  activeTurnRail = undefined;
  scrollToBottom(true);
}

// ── Server Event Dispatcher ─────────────────────────────────────────

function handleServerEvent(ev: ServerEvent): void {
  switch (ev.type) {
    case 'ready':
      applyState(ev.state);
      break;
    case 'setup_required':
      connectionBanner.classList.add('hidden');
      setupBanner.classList.add('hidden');
      settingsUi.setSetupRequired(ev);
      break;
    case 'provider_models':
      settingsUi.handleProviderModels(ev);
      break;
    case 'provider_saved':
      settingsUi.handleProviderSaved(ev);
      break;
    case 'chatgpt_login_started':
      settingsUi.handleChatGptStarted(ev);
      break;
    case 'chatgpt_login_result':
      settingsUi.handleChatGptResult(ev);
      break;
    case 'open_panel':
      if (ev.panel === 'providers' || ev.panel === 'models' || ev.panel === 'general') {
        openConfigTab(ev.panel);
      } else if (ev.panel === 'cost') {
        setActiveSheet('cost');
      } else if (ev.panel === 'permissions') {
        setActiveSheet('perms');
      } else if (ev.panel === 'skills') {
        setActiveSheet('skills');
      }
      break;
    case 'state':
      applyState(ev);
      break;
    case 'turn_start':
      setSuggestion(null);
      updateBusyUI(true);
      setLiveStatus(
        ev.source === 'run'
          ? 'Running Scala…'
          : ev.source === 'monitor'
            ? 'Handling monitor update…'
            : 'Thinking…'
      );
      if (ev.source === 'user' || ev.source === 'skill' || ev.source === 'run') {
        appendUserMessage(ev.input, ev.source === 'run' ? 'run' : undefined, ev.images);
      }
      break;
    case 'status':
      setLiveStatus(ev.text);
      break;
    case 'thinking':
      setLiveStatus('Reasoning…');
      appendThinkingDelta(ev.delta);
      break;
    case 'delta':
      finishThinking();
      setLiveStatus('Responding…');
      appendAssistantDelta(ev.text);
      break;
    case 'note':
      if (ev.text === '') {
        if (activeAssistant) {
          appendAssistantDelta('\n\n');
        }
      } else {
        setLiveStatus(ev.text);
        const noteEl = document.createElement('div');
        noteEl.className = 'msg-note';
        noteEl.textContent = `• ${ev.text}`;
        (activeTurnRail ?? timeline).appendChild(noteEl);
        scrollToBottom();
      }
      break;
    case 'assistant_end':
      finishThinking();
      flushAssistantMarkdown(true);
      activeAssistant = undefined;
      break;
    case 'tool_start':
      setLiveStatus(ev.title === 'run_scala' || ev.title === '/run' ? 'Running…' : `Running ${ev.title}…`);
      startToolStep(ev.id, ev.title, ev.code, ev.texts);
      break;
    case 'tool_print':
      appendToolPrint(ev.text, ev.classified);
      break;
    case 'command_running':
      setLiveStatus(`Running ${ev.command}`);
      appendCommandRunning(ev.command);
      break;
    case 'command_output':
      appendCommandOutput(ev.text);
      break;
    case 'file_changed':
      appendFileChange(ev.path, ev.summary, ev.preview);
      break;
    case 'tool_end':
      finishToolStep(ev.success, ev.millis, ev.output, ev.error, ev.images);
      break;
    case 'input_accepted':
      appendUserMessage(ev.text, 'steer', ev.images);
      break;
    case 'monitor_message':
      appendMonitorMessage(ev.text);
      break;
    case 'process_event':
      if (activeTool) {
        appendCommandRunning(ev.text);
      } else {
        hideEmptyState();
        const strip = document.createElement('div');
        strip.className = 'process-strip';
        strip.textContent = ev.text;
        timeline.appendChild(strip);
        scrollToBottom();
      }
      break;
    case 'todos':
      renderTodos(ev.items);
      break;
    case 'suggestion':
      setSuggestion(ev.text);
      break;
    case 'turn_end': {
      finishThinking();
      flushAssistantMarkdown(true);
      activeAssistant = undefined;
      expireAllOpenPrompts('Expired', false);
      updateBusyUI(false);
      if (ev.outcome !== 'finished') {
        const note = document.createElement('div');
        note.className = 'turn-outcome-note';
        note.textContent = `${ev.label} · ${ev.durationSeconds.toFixed(1)}s`;
        (activeTurnRail ?? timeline).appendChild(note);
        scrollToBottom();
      }
      activeTurnRail = undefined;
      break;
    }
    case 'prompt_cancelled':
      for (const id of ev.ids) {
        expirePromptCard(id, ev.reason === 'closed' ? 'Disconnected' : 'Cancelled');
      }
      break;
    case 'info':
      appendNotice('info', ev.message);
      break;
    case 'success':
      if (ev.restartRequired) {
        if (autoRestartAfterProjectInit) {
          autoRestartAfterProjectInit = false;
          vscode.postMessage({ type: 'restart_backend' });
          break;
        }
        initProjectBtn.classList.add('hidden');
        restartAfterInitBtn.classList.remove('hidden');
      }
      appendNotice('success', ev.message);
      break;
    case 'warn':
      appendNotice('warn', ev.message);
      break;
    case 'error':
      if (settingsUi.isOnboardingVisible) {
        settingsUi.handleServerError(ev.message);
      } else {
        settingsUi.handleServerError(ev.message);
        appendNotice('error', ev.message);
      }
      break;
    case 'output_block':
      appendOutputBlock(ev.title, ev.content, ev.language);
      break;
    case 'session_cleared':
      clearTimeline();
      setSuggestion(null);
      if (pendingImages.length > 0) {
        pendingImages.length = 0;
        renderPendingImages();
        syncComposerButtons();
      }
      break;
    case 'history_restored':
      renderRestoredHistory(ev.messages);
      break;
    case 'permission_request':
      renderPermissionCard(ev);
      break;
    case 'ask_request':
      renderAskCard(ev);
      break;
    case 'skill_request':
      renderSkillCard(ev);
      break;
    case 'continue_request':
      renderContinueCard(ev);
      break;
    case 'trust_request':
      renderTrustCard(ev);
      break;
    case 'title':
    case 'sessions_list':
    case 'path_policy':
      break;
  }
}

// ── Autocomplete Popups (`/` slash commands & `@` files) ────────────

function hidePopup(): void {
  popupKind = null;
  popupCandidates = [];
  popupIndex = 0;
  activeAtTokenRange = undefined;
  popupMenu.classList.add('hidden');
  popupMenu.innerHTML = '';
}

function renderPopup(): void {
  if (!popupKind || popupCandidates.length === 0) {
    hidePopup();
    return;
  }
  setActiveSheet(null);
  closePlusMenu();
  popupMenu.innerHTML = popupCandidates
    .map(
      (item, idx) =>
        `<div class="popup-item${idx === popupIndex ? ' active' : ''}" role="option" data-idx="${idx}">
          <span class="popup-item-name">${escapeHtml(item.label)}</span>
          <span class="popup-item-desc">${escapeHtml(item.description)}</span>
        </div>`
    )
    .join('');
  popupMenu.classList.remove('hidden');

  const activeEl = popupMenu.querySelector('.popup-item.active');
  activeEl?.scrollIntoView({ block: 'nearest' });
}

function acceptPopupCandidate(index: number): void {
  const item = popupCandidates[index];
  if (!item) {
    return;
  }
  if (popupKind === 'slash') {
    promptInput.value = `${item.insert} `;
  } else if (popupKind === 'file' && activeAtTokenRange) {
    const before = promptInput.value.slice(0, activeAtTokenRange.start);
    const after = promptInput.value.slice(activeAtTokenRange.end);
    promptInput.value = `${before}\`${item.insert}\` ${after}`;
  }
  hidePopup();
  autoResizeInput();
  syncPlaceholderAndSuggestion();
  syncComposerButtons();
  promptInput.focus();
}

function updateSlashPopup(): boolean {
  const val = promptInput.value;
  if (!val.startsWith('/') || val.includes('\n') || val.includes(' ')) {
    return false;
  }
  const commands: CommandEntry[] = currentState?.commands ?? [];
  const lower = val.toLowerCase();
  const filtered = commands.filter(
    (c) =>
      c.name.toLowerCase().startsWith(lower) ||
      c.aliases.some((a) => a.toLowerCase().startsWith(lower))
  );
  if (filtered.length === 0) {
    return false;
  }
  popupKind = 'slash';
  popupCandidates = filtered.slice(0, 14).map((c) => ({
    label: c.usage,
    description: c.isSkill ? `[skill] ${c.help}` : c.help,
    insert: c.name,
  }));
  popupIndex = 0;
  renderPopup();
  return true;
}

function updateAtFilePopup(): boolean {
  const cursor = promptInput.selectionStart ?? promptInput.value.length;
  const before = promptInput.value.slice(0, cursor);
  const match = before.match(/(^|\s)@([^\s@]*)$/);
  if (!match) {
    return false;
  }
  const query = match[2] ?? '';
  const start = cursor - query.length - 1;
  activeAtTokenRange = { start, end: cursor };
  popupKind = 'file';
  if (fileSearchTimer !== undefined) {
    window.clearTimeout(fileSearchTimer);
  }
  fileSearchTimer = window.setTimeout(() => {
    vscode.postMessage({ type: 'search_files', query });
  }, 80);
  return true;
}

function handleFileMatches(files: WorkspaceFileMatch[]): void {
  if (popupKind !== 'file') {
    return;
  }
  popupCandidates = files.map((f) => ({
    label: f.relativePath,
    description: f.label,
    insert: f.relativePath,
  }));
  popupIndex = 0;
  renderPopup();
}

// ── Submitting Input ────────────────────────────────────────────────

function acceptSuggestion(): void {
  if (!currentSuggestion || isBusy) {
    return;
  }
  promptInput.value = currentSuggestion;
  setSuggestion(null);
  autoResizeInput();
  syncComposerButtons();
  promptInput.focus();
}

function submitComposer(): void {
  const text = promptInput.value.trim();
  const images: ImageAttachmentInput[] = pendingImages.map((img) => ({
    mediaType: img.mediaType,
    data: img.data,
    label: img.label,
  }));
  if (!text && images.length === 0) {
    return;
  }
  if (text && promptHistory[promptHistory.length - 1] !== text) {
    promptHistory.push(text);
    if (promptHistory.length > 100) {
      promptHistory.shift();
    }
  }
  historyIndex = -1;
  historyDraft = '';
  hidePopup();
  closePlusMenu();
  setActiveSheet(null);
  promptInput.value = '';
  pendingImages.length = 0;
  renderPendingImages();
  autoResizeInput();
  setSuggestion(null);
  syncComposerButtons();

  const payload = images.length > 0 ? { text, images } : { text };
  if (isBusy) {
    sendAtc({ type: 'steer', ...payload });
  } else {
    sendAtc({ type: 'prompt', ...payload });
  }
}

// Clipboard image paste into composer
promptInput.addEventListener('paste', (e) => {
  const items = e.clipboardData?.items;
  if (!items) {
    return;
  }
  let handled = false;
  for (const item of Array.from(items)) {
    if (item.kind === 'file' && item.type.startsWith('image/')) {
      const file = item.getAsFile();
      if (file) {
        handled = true;
        const ext = (file.type.split('/')[1] || 'png').replace(/[^a-z0-9]/gi, '');
        const label = file.name && file.name !== 'image.png' ? file.name : `clipboard.${ext}`;
        readImageBlob(file, label);
      }
    }
  }
  if (handled) {
    e.preventDefault();
  }
});

// Drag-and-drop images onto the composer
composerEl.addEventListener('dragover', (e) => {
  const dt = e.dataTransfer;
  if (!dt) {
    return;
  }
  const types = Array.from(dt.types);
  if (types.includes('Files') || types.includes('text/uri-list')) {
    e.preventDefault();
    dt.dropEffect = 'copy';
    composerEl.classList.add('is-drag-over');
  }
});

composerEl.addEventListener('dragleave', (e) => {
  if (!composerEl.contains(e.relatedTarget as Node | null)) {
    composerEl.classList.remove('is-drag-over');
  }
});

composerEl.addEventListener('drop', (e) => {
  composerEl.classList.remove('is-drag-over');
  const dt = e.dataTransfer;
  if (!dt) {
    return;
  }
  const files = Array.from(dt.files).filter((f) => f.type.startsWith('image/'));
  if (files.length > 0) {
    e.preventDefault();
    for (const file of files) {
      readImageBlob(file, file.name || 'dropped-image.png');
    }
    return;
  }
  const uriList = dt.getData('text/uri-list');
  if (uriList) {
    const uris = uriList
      .split(/\r?\n/)
      .map((line) => line.trim())
      .filter((line) => line.length > 0 && !line.startsWith('#'));
    const imageUris = uris.filter((u) => /\.(png|jpe?g|gif|webp|bmp|tiff?)(\?.*)?$/i.test(u));
    if (imageUris.length > 0) {
      e.preventDefault();
      vscode.postMessage({ type: 'attach_image_uris', uris: imageUris });
    }
  }
});

// ── Event Listeners ─────────────────────────────────────────────────

promptInput.addEventListener('input', () => {
  autoResizeInput();
  syncPlaceholderAndSuggestion();
  syncComposerButtons();

  if (!updateSlashPopup() && !updateAtFilePopup()) {
    hidePopup();
  }
});

promptInput.addEventListener('keydown', (e) => {
  if (popupKind && popupCandidates.length > 0) {
    if (e.key === 'ArrowDown') {
      e.preventDefault();
      popupIndex = (popupIndex + 1) % popupCandidates.length;
      renderPopup();
      return;
    }
    if (e.key === 'ArrowUp') {
      e.preventDefault();
      popupIndex = (popupIndex - 1 + popupCandidates.length) % popupCandidates.length;
      renderPopup();
      return;
    }
    if (e.key === 'Tab' || (e.key === 'Enter' && !e.shiftKey)) {
      e.preventDefault();
      acceptPopupCandidate(popupIndex);
      return;
    }
    if (e.key === 'Escape') {
      e.preventDefault();
      hidePopup();
      return;
    }
  }

  if (e.key === 'Tab' && e.shiftKey) {
    e.preventDefault();
    cycleSandboxMode();
    return;
  }

  if (e.key === 'Tab' && !promptInput.value && currentSuggestion && !isBusy) {
    e.preventDefault();
    acceptSuggestion();
    return;
  }

  // Prompt history navigation (Up on first line, Down on last line)
  if (e.key === 'ArrowUp' && promptHistory.length > 0) {
    const cursor = promptInput.selectionStart ?? 0;
    const onFirstLine = !promptInput.value.slice(0, cursor).includes('\n');
    if (onFirstLine) {
      e.preventDefault();
      if (historyIndex === -1) {
        historyDraft = promptInput.value;
        historyIndex = promptHistory.length - 1;
      } else if (historyIndex > 0) {
        historyIndex--;
      }
      promptInput.value = promptHistory[historyIndex] ?? '';
      autoResizeInput();
      syncPlaceholderAndSuggestion();
      syncComposerButtons();
      return;
    }
  }

  if (e.key === 'ArrowDown' && historyIndex !== -1) {
    const cursor = promptInput.selectionStart ?? promptInput.value.length;
    const onLastLine = !promptInput.value.slice(cursor).includes('\n');
    if (onLastLine) {
      e.preventDefault();
      if (historyIndex < promptHistory.length - 1) {
        historyIndex++;
        promptInput.value = promptHistory[historyIndex] ?? '';
      } else {
        historyIndex = -1;
        promptInput.value = historyDraft;
      }
      autoResizeInput();
      syncPlaceholderAndSuggestion();
      syncComposerButtons();
      return;
    }
  }

  if (e.key === 'Enter' && !e.shiftKey) {
    e.preventDefault();
    submitComposer();
    return;
  }

  if (e.key === 'Escape') {
    if (activeSheet !== null || !plusMenu.classList.contains('hidden')) {
      e.preventDefault();
      setActiveSheet(null);
      closePlusMenu();
      return;
    }
    if (isBusy) {
      e.preventDefault();
      sendAtc({ type: 'cancel' });
    }
  }
});

// Global shortcuts: Ctrl+O (expanded view) and Esc (dismiss floating sheets/menus)
window.addEventListener('keydown', (e) => {
  if (e.ctrlKey && !e.metaKey && !e.altKey && e.key.toLowerCase() === 'o') {
    e.preventDefault();
    toggleExpandedView();
  } else if (e.key === 'Escape' && (activeSheet !== null || !plusMenu.classList.contains('hidden'))) {
    setActiveSheet(null);
    closePlusMenu();
  }
});

// Click outside dock closes floating overlay sheets and + menu
document.addEventListener('mousedown', (e) => {
  const target = e.target as Node;
  if (!dockWrap.contains(target)) {
    if (activeSheet !== null) {
      setActiveSheet(null);
    }
    if (!plusMenu.classList.contains('hidden')) {
      closePlusMenu();
    }
  }
});

popupMenu.addEventListener('mousedown', (e) => {
  const target = (e.target as HTMLElement).closest<HTMLElement>('.popup-item');
  if (target && target.dataset.idx !== undefined) {
    e.preventDefault();
    acceptPopupCandidate(Number.parseInt(target.dataset.idx, 10));
  }
});

plusBtn.addEventListener('click', togglePlusMenu);

plusMenu.addEventListener('click', (e) => {
  const btn = (e.target as HTMLElement).closest<HTMLButtonElement>('[data-plus-action]');
  if (!btn) {
    return;
  }
  const action = btn.dataset.plusAction;
  closePlusMenu();
  switch (action) {
    case 'attach_image':
      vscode.postMessage({ type: 'pick_images' });
      break;
    case 'attach':
      vscode.postMessage({ type: 'attach_active_editor' });
      break;
    case 'files': {
      const prefix = promptInput.value && !/\s$/.test(promptInput.value) ? `${promptInput.value} @` : `${promptInput.value}@`;
      promptInput.value = prefix;
      promptInput.focus();
      promptInput.setSelectionRange(prefix.length, prefix.length);
      autoResizeInput();
      syncComposerButtons();
      updateAtFilePopup();
      break;
    }
    case 'slash':
      promptInput.value = '/';
      promptInput.focus();
      autoResizeInput();
      syncComposerButtons();
      updateSlashPopup();
      break;
    case 'expand':
      toggleExpandedView();
      break;
    case 'cost':
      setActiveSheet('cost');
      break;
    case 'perms':
      setActiveSheet('perms');
      break;
    case 'skills':
      setActiveSheet('skills');
      break;
  }
});

suggestionTabBtn.addEventListener('click', acceptSuggestion);
sendBtn.addEventListener('click', submitComposer);
stopBtn.addEventListener('click', () => sendAtc({ type: 'cancel' }));

modePill.addEventListener('click', () => toggleSheet('mode'));
modelBtn.addEventListener('click', () => toggleSheet('model'));
effortBtn.addEventListener('click', () => toggleSheet('effort'));
modelPanelManageBtn.addEventListener('click', () => openConfigTab('providers'));
contextMeter.addEventListener('click', () => toggleSheet('cost'));
configBtn.addEventListener('click', () => toggleSheet('config'));

costPanel.addEventListener('click', (e) => {
  const target = e.target as HTMLElement;
  if (target.closest('[data-cost-compact]')) {
    setActiveSheet(null);
    sendAtc({ type: 'compact', instructions: '' });
    return;
  }
  if (target.closest('[data-cost-set-window]')) {
    if (currentState && settingsUi.openModelEditorByRef(currentState.model.ref)) {
      setActiveSheet('config');
      const ctxInput = configPanelBody.querySelector<HTMLInputElement>('#me-contextWindow');
      ctxInput?.focus();
    } else {
      openConfigTab('models');
    }
    return;
  }
  if (target.closest('[data-cost-model-settings]')) {
    openConfigTab('models');
  }
});

modePanelBody.addEventListener('click', (e) => {
  const target = e.target as HTMLElement;
  if (target.closest('[data-mode-open-perms]')) {
    setActiveSheet('perms');
    return;
  }
  const btn = target.closest<HTMLButtonElement>('[data-select-mode]');
  if (!btn?.dataset.selectMode) {
    return;
  }
  const selectedId = btn.dataset.modeId;
  const modeArg = btn.dataset.selectMode as ModeArg;
  setActiveSheet(null);
  if (selectedId !== currentState?.mode) {
    sendAtc({ type: 'set_mode', mode: modeArg });
  }
});

permsPanel.addEventListener('click', (e) => {
  const target = e.target as HTMLElement;
  const revokeBtn = target.closest<HTMLButtonElement>('[data-revoke-grant]');
  if (revokeBtn?.dataset.revokeGrant) {
    const kind = revokeBtn.dataset.revokeKind as 'file' | 'command' | 'host' | undefined;
    const grantTarget = revokeBtn.dataset.revokeTarget;
    const access = revokeBtn.dataset.revokeAccess;
    const idx = Number.parseInt(revokeBtn.dataset.revokeGrant, 10);
    if (kind && grantTarget) {
      sendAtc({ type: 'revoke_grant', kind, target: grantTarget, access });
    } else if (Number.isFinite(idx)) {
      sendAtc({ type: 'revoke_grant', index: idx });
    }
    return;
  }
  if (target.closest('[data-revoke-all-grants]')) {
    sendAtc({ type: 'revoke_grant', all: true });
    return;
  }
  if (target.closest('[data-perms-init-project]')) {
    autoRestartAfterProjectInit = true;
    sendAtc({ type: 'init_project' });
    return;
  }
  if (target.closest('[data-perms-switch-mode]')) {
    setActiveSheet('mode');
    return;
  }
  if (target.closest('[data-perms-open-config]')) {
    setActiveSheet(null);
    vscode.postMessage({ type: 'run_vscode_command', command: 'atc.openConfig' });
  }
});

skillsPanel.addEventListener('click', (e) => {
  const target = e.target as HTMLElement;

  const toggleBtn = target.closest<HTMLButtonElement>('[data-skill-toggle]');
  if (toggleBtn?.dataset.skillName && toggleBtn.dataset.skillSource) {
    const enabled = toggleBtn.dataset.skillEnabled !== 'true';
    const source = toggleBtn.dataset.skillSource === 'project' ? 'project' : 'user';
    pendingDeleteSkillKey = null;
    sendAtc({ type: 'toggle_skill', name: toggleBtn.dataset.skillName, source, enabled });
    return;
  }

  const armBtn = target.closest<HTMLButtonElement>('[data-skill-delete-arm]');
  if (armBtn?.dataset.skillDeleteArm) {
    pendingDeleteSkillKey = armBtn.dataset.skillDeleteArm;
    if (currentState) {
      renderSkillsSheet(currentState);
    }
    return;
  }

  if (target.closest('[data-skill-delete-cancel]')) {
    pendingDeleteSkillKey = null;
    if (currentState) {
      renderSkillsSheet(currentState);
    }
    return;
  }

  const confirmBtn = target.closest<HTMLButtonElement>('[data-skill-delete-confirm]');
  if (confirmBtn?.dataset.skillName && confirmBtn.dataset.skillSource) {
    const source = confirmBtn.dataset.skillSource === 'project' ? 'project' : 'user';
    pendingDeleteSkillKey = null;
    sendAtc({ type: 'delete_skill', name: confirmBtn.dataset.skillName, source });
    return;
  }

  const runBtn = target.closest<HTMLButtonElement>('[data-skill-run]');
  if (runBtn?.dataset.skillRun) {
    setActiveSheet(null);
    promptInput.value = `${runBtn.dataset.skillRun} `;
    promptInput.focus();
    autoResizeInput();
    syncPlaceholderAndSuggestion();
    syncComposerButtons();
    return;
  }

  const openFileBtn = target.closest<HTMLButtonElement>('[data-skill-open-file]');
  if (openFileBtn?.dataset.skillOpenFile) {
    vscode.postMessage({ type: 'open_file', path: openFileBtn.dataset.skillOpenFile });
    return;
  }

  if (target.closest('[data-skills-refresh]')) {
    sendAtc({ type: 'get_state' });
  }
});

todosChip.addEventListener('click', () => toggleSheet('todos'));
bgChip.addEventListener('click', () => toggleSheet('bg'));
grantsBadge.addEventListener('click', () => toggleSheet('perms'));

// Close buttons on all floating sheets
for (const btn of Array.from(dockWrap.querySelectorAll<HTMLButtonElement>('[data-close-sheet]'))) {
  btn.addEventListener('click', () => setActiveSheet(null));
}

bgBody.addEventListener('click', (e) => {
  const target = e.target as HTMLElement;
  const killBtn = target.closest<HTMLButtonElement>('[data-kill-proc]');
  if (killBtn?.dataset.killProc) {
    sendAtc({ type: 'kill_process', target: killBtn.dataset.killProc });
    return;
  }
  const stopMonBtn = target.closest<HTMLButtonElement>('[data-stop-mon]');
  if (stopMonBtn?.dataset.stopMon) {
    sendAtc({ type: 'stop_monitor', target: stopMonBtn.dataset.stopMon });
  }
});

initProjectBtn.addEventListener('click', () => {
  autoRestartAfterProjectInit = true;
  sendAtc({ type: 'init_project' });
});
restartAfterInitBtn.addEventListener('click', () => {
  restartAfterInitBtn.classList.add('hidden');
  initProjectBtn.classList.remove('hidden');
  vscode.postMessage({ type: 'restart_backend' });
});

connActionBtn.addEventListener('click', () => {
  if (connectionBanner.classList.contains('is-error')) {
    vscode.postMessage({ type: 'restart_backend' });
  } else {
    vscode.postMessage({ type: 'start_backend' });
  }
});
connSettingsBtn.addEventListener('click', () => {
  vscode.postMessage({ type: 'run_vscode_command', command: 'workbench.action.openSettings' });
});

// Delegated clicks inside timeline: quick prompts, copy code, re-run Scala, inline file links
timeline.addEventListener('click', (e) => {
  const target = e.target as HTMLElement;

  const quick = target.closest<HTMLButtonElement>('.quick-card');
  if (quick) {
    if (quick.dataset.action === 'resume-last') {
      sendAtc({ type: 'resume_session', path: '' });
      return;
    }
    if (quick.dataset.action === 'open-perms') {
      setActiveSheet('perms');
      return;
    }
    if (quick.dataset.prompt) {
      sendAtc({ type: 'prompt', text: quick.dataset.prompt });
      return;
    }
  }

  const copyBtn = target.closest<HTMLButtonElement>('[data-copy-code]');
  if (copyBtn && copyBtn.dataset.copyCode) {
    e.stopPropagation();
    const raw = decodeURIComponent(copyBtn.dataset.copyCode);
    void navigator.clipboard.writeText(raw).then(() => {
      const prev = copyBtn.textContent;
      copyBtn.textContent = 'Copied';
      window.setTimeout(() => {
        copyBtn.textContent = prev;
      }, 1200);
    });
    return;
  }

  const copyOutBtn = target.closest<HTMLButtonElement>('[data-copy-output]');
  if (copyOutBtn) {
    e.stopPropagation();
    const outContent = copyOutBtn.closest('.tool-io-row')?.querySelector('.tool-out-content');
    if (outContent) {
      const chunks: string[] = [];
      for (const child of Array.from(outContent.children)) {
        const el = child as HTMLElement;
        const text = (el.dataset.rawText ?? el.textContent ?? '').replace(/\r?\n$/, '');
        if (text) {
          chunks.push(text);
        }
      }
      const raw = chunks.join('\n').trimEnd();
      void navigator.clipboard.writeText(raw).then(() => {
        const prev = copyOutBtn.textContent;
        copyOutBtn.textContent = 'Copied';
        window.setTimeout(() => {
          copyOutBtn.textContent = prev;
        }, 1200);
      });
    }
    return;
  }

  const insertBtn = target.closest<HTMLButtonElement>('[data-insert-code]');
  if (insertBtn && insertBtn.dataset.insertCode) {
    e.stopPropagation();
    const code = decodeURIComponent(insertBtn.dataset.insertCode).trim();
    if (code) {
      promptInput.value = code.includes('\n') ? `/run\n${code}` : `/run ${code}`;
      autoResizeInput();
      syncPlaceholderAndSuggestion();
      syncComposerButtons();
      promptInput.focus();
    }
    return;
  }

  const rerunBtn = target.closest<HTMLButtonElement>('[data-rerun-code]');
  if (rerunBtn && rerunBtn.dataset.rerunCode) {
    e.stopPropagation();
    const code = decodeURIComponent(rerunBtn.dataset.rerunCode);
    sendAtc({ type: 'run_scala', code });
    return;
  }

  const fileLink = target.closest<HTMLElement>('[data-open-file]');
  if (fileLink && fileLink.dataset.openFile) {
    e.stopPropagation();
    const line = fileLink.dataset.line ? Number.parseInt(fileLink.dataset.line, 10) : undefined;
    vscode.postMessage({ type: 'open_file', path: fileLink.dataset.openFile, line });
  }
});

// Messages from extension host
window.addEventListener('message', (event: MessageEvent<HostToWebviewMessage>) => {
  const msg = event.data;
  switch (msg.type) {
    case 'connection':
      applyConnection(msg.status, msg.message, msg.launchInfo);
      break;
    case 'atc_event':
      handleServerEvent(msg.event);
      break;
    case 'insert_input':
      promptInput.value = promptInput.value ? `${promptInput.value}\n${msg.text}` : msg.text;
      autoResizeInput();
      syncPlaceholderAndSuggestion();
      syncComposerButtons();
      promptInput.focus();
      if (msg.submit) {
        submitComposer();
      }
      break;
    case 'open_panel':
      if (msg.panel === 'cost') {
        setActiveSheet('cost');
      } else if (msg.panel === 'permissions') {
        setActiveSheet('perms');
      } else if (msg.panel === 'skills') {
        setActiveSheet('skills');
      } else {
        openConfigTab(msg.panel);
      }
      break;
    case 'file_matches':
      handleFileMatches(msg.files);
      break;
    case 'active_editor_context':
      promptInput.value = promptInput.value ? `${promptInput.value}\n${msg.snippet}` : msg.snippet;
      autoResizeInput();
      syncPlaceholderAndSuggestion();
      syncComposerButtons();
      promptInput.focus();
      break;
    case 'attached_images':
      for (const img of msg.images) {
        addPendingImage(img);
      }
      promptInput.focus();
      break;
  }
});

syncComposerButtons();
syncPlaceholderAndSuggestion();

// Signal extension host that webview is mounted and ready for state/events.
vscode.postMessage({ type: 'webview_ready' });
