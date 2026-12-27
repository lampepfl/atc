/**
 * TypeScript types for the JSONL protocol of ATC's agent server and for the webview bridge.
 * The Scala side is `shared/src/atc/protocol/`; `unit.test.mjs` compares the two.
 */

export type SandboxMode = 'read-only' | 'local' | 'full';
export type ModeArg = 'readonly' | 'local' | 'full';
export type ConfigScope = 'session' | 'project' | 'global';

export interface TokenUsage {
  input: number;
  output: number;
  cacheRead: number;
}

export interface PurposeUsage extends TokenUsage {
  purpose: string;
}

export interface ContextUsage {
  tokens: number;
  window?: number;
  fixedTokens?: number;
  historyTokens?: number;
  outputReserve?: number;
  calibration?: number;
}

export interface TodoItem {
  text: string;
  status: 'Pending' | 'InProgress' | 'Done';
}

export interface TaskNotes {
  goal: string;
  constraints: string[];
  completed: string[];
  remaining: string[];
}

export interface ModelSpecInfo {
  ref: string;
  unavailableReason?: string;
  label: string;
  provider: string;
  alias: string;
  modelId: string;
  displayName?: string;
  reasoning?: string;
  efforts?: string[];
  contextWindow?: string;
  webSearch?: boolean;
}

export interface ConfiguredModelEntry {
  alias: string;
  unavailableReason?: string;
  modelId: string;
  enabled: boolean;
  displayName?: string;
  reasoning?: string;
  efforts?: string[];
  contextWindow?: string;
  webSearch?: boolean;
}

export interface ProviderPresetInfo {
  name: string;
  label: string;
  api: string;
  canonicalApi: string;
  url?: string;
  keyVariable?: string;
  keyUrl?: string;
  keyBound: boolean;
  configured: boolean;
  isChatGPT: boolean;
  requiresKey: boolean;
  chatGPTEmail?: string;
}

export interface ProviderSummary {
  name: string;
  unavailableReason?: string;
  canRefresh?: boolean;
  api: string;
  canonicalApi: string;
  url?: string;
  enabled: boolean;
  keyVariable?: string;
  keyUrl?: string;
  keyBound: boolean;
  requiresKey: boolean;
  isChatGPT: boolean;
  chatGPTEmail?: string;
  inUse: boolean;
  offeredSummary: string;
  hasExplicitModels: boolean;
  models: ConfiguredModelEntry[];
  /** Config files naming the provider. Older servers omit them and cannot remove a provider. */
  configFiles?: string[];
}

export interface ProviderModelChoice {
  id: string;
  unavailableReason?: string;
  alias: string;
  modelId: string;
  displayName?: string;
  enabled: boolean;
  configured: boolean;
  inUse: boolean;
  reasoning?: string;
  efforts?: string[];
  contextWindow?: string;
  webSearch?: boolean;
}

export interface ActiveModelInfo {
  ref: string;
  unavailableReason?: string;
  label: string;
  description: string;
  modelId: string;
  displayName?: string;
  webSearch: boolean;
  effort: string;
  efforts: string[];
}

export interface ClassifiedModelInfo {
  ref: string;
  label: string;
  description: string;
}

export type SessionGrantKind = 'file' | 'memory' | 'command' | 'host';

export interface SessionGrantInfo {
  index: number;
  description: string;
  kind?: SessionGrantKind;
  target?: string;
  access?: string;
}

export interface PolicyFileRuleInfo {
  pattern: string;
  access?: string;
  classified: boolean;
  locked: boolean;
  projectScoped?: string;
}

export interface PolicyMemoryRuleInfo {
  pattern: string;
  access?: string;
  classified: boolean;
  locked: boolean;
  projectScoped?: boolean;
}

export interface PolicyInfo {
  fileRules: PolicyFileRuleInfo[];
  classifiedPatterns: string[];
  memoryRules?: PolicyMemoryRuleInfo[];
  classifiedMemoryPatterns?: string[];
  commands: string[];
  denyCommands: string[];
  hosts: string[];
  denyHosts: string[];
  environment?: string;
  denyEnvironment: string[];
  openScopes: number;
}

export interface SettingSpecInfo {
  key: string;
  label?: string;
  help: string;
  kind: 'toggle' | 'select';
  choices?: string[];
}

export interface ImageLimitsInfo {
  maxImagesPerMessage: number;
  maxRawBytesPerImage: number;
  maxTotalRawBytes?: number;
}

export interface SkillInfo {
  name: string;
  slashName: string;
  usage: string;
  description: string;
  source: 'user' | 'project';
  enabled: boolean;
  disableModelInvocation: boolean;
  shadowed?: boolean;
  location?: string;
  resourceCount?: number;
}

export interface CommandEntry {
  name: string;
  usage: string;
  help: string;
  aliases: string[];
  isSkill: boolean;
}

export interface ProcessItemInfo {
  id: string;
  command: string;
}

export interface MonitorItemInfo {
  id: string;
  name: string;
  runs: number;
  lastError?: string;
}

export interface StateEvent {
  type: 'state';
  revision?: number;
  settingSpecs?: SettingSpecInfo[];
  reasoningEfforts?: string[];
  imageLimits?: ImageLimitsInfo;
  mode: SandboxMode;
  modeDescription: string;
  model: ActiveModelInfo;
  classifiedModel: ClassifiedModelInfo | null;
  models: ModelSpecInfo[];
  classifiedModels: ModelSpecInfo[];
  providers?: ProviderSummary[];
  modelRefresh?: { running: boolean; message: string; warning: boolean };
  providerPresets?: ProviderPresetInfo[];
  globalConfigExists?: boolean;
  defaultModel?: string;
  defaultEffort?: string;
  context: ContextUsage;
  usage: TokenUsage & { toolCalls: number; byPurpose?: PurposeUsage[] };
  todos: TodoItem[];
  task: TaskNotes;
  sessionGrants: SessionGrantInfo[];
  processes: { count: number; ids: string[]; items?: ProcessItemInfo[]; summary: string };
  monitors: {
    count: number;
    ids: string[];
    items?: MonitorItemInfo[];
    summary: string;
    held?: boolean;
    pendingMessages?: number;
  };
  queuedInputs?: number;
  settings?: Record<string, string>;
  sandboxConfig?: {
    safeMode: boolean;
    respectGitignore: boolean;
    maxToolCalls: number;
    executionTimeoutMs: number | null;
  };
  configLayers?: string[];
  skills: SkillInfo[];
  commands: CommandEntry[];
  conventions: string[];
  cwdReadable: boolean;
  projectConfigExists: boolean;
  parentProjectConfig?: string;
  /** Includes an enclosing project config. Older servers only report the two fields above. */
  projectScopeAvailable?: boolean;
  /** Whether ATC is allowed to update the terminal tab title (defaults to true when omitted). */
  terminalTitle?: boolean;
  /** Auto-reject timeout in seconds (0 = immediate, > 0 = countdown, null/omitted = off). */
  autoRejectSeconds?: number | null;
  hasAutoSave: boolean;
  busy: boolean;
  title: string;
  approveAll: boolean;
  policySummary: string;
  policy?: PolicyInfo;
}

export interface ReadyEvent {
  type: 'ready';
  protocolVersion: number;
  version: string;
  cwd: string;
  state: StateEvent;
  settingSpecs?: SettingSpecInfo[];
  reasoningEfforts?: string[];
  imageLimits?: ImageLimitsInfo;
}

export interface ConfigWrittenEvent {
  type: 'config_written';
  path?: string;
  scope?: string;
}

export interface SetupRequiredEvent {
  type: 'setup_required';
  protocolVersion: number;
  version: string;
  cwd: string;
  reason: 'first_run' | 'no_model' | string;
  globalConfigExists: boolean;
  projectConfigExists: boolean;
  parentProjectConfig?: string;
  cwdReadable: boolean;
  canSkip: boolean;
  presets: ProviderPresetInfo[];
  providers: ProviderSummary[];
  message?: string;
}

export interface ProviderModelsEvent {
  type: 'provider_models';
  requestId: string;
  provider: string;
  ok: boolean;
  choices: ProviderModelChoice[];
  error?: string;
}

export interface ProviderSavedEvent {
  type: 'provider_saved';
  provider: string;
  modelRef?: string;
  createdGlobal: boolean;
}

export interface ChatGptLoginStartedEvent {
  type: 'chatgpt_login_started';
  url: string;
}

export interface ChatGptLoginResultEvent {
  type: 'chatgpt_login_result';
  ok: boolean;
  email?: string;
  error?: string;
}

export interface OpenPanelEvent {
  type: 'open_panel';
  panel: 'general' | 'providers' | 'models' | 'cost' | 'permissions' | 'skills' | string;
}

export interface PermissionRequestEvent {
  type: 'permission_request';
  id: string;
  kind: 'file' | 'memory' | 'exec' | 'network';
  title: string;
  reason: string;
  details: string[];
  saveTarget: string | null;
  file?: {
    path: string;
    access: string;
    current: string;
    alsoChanges: string[];
  };
  memory?: {
    namespace: string;
    access: string;
    current?: string;
    alsoChanges?: string[];
  };
  commands?: string[];
  stages?: string[];
  environment?: string[];
  hosts?: string[];
  timeoutSeconds?: number | null;
}

export interface AskRequestEvent {
  type: 'ask_request';
  id: string;
  question: string;
  options: string[];
  multiple: boolean;
  /** Startup has two fixed choices and an optional preference to save. */
  startupRememberLabel?: string;
  /** Optional preview context for the prompt (such as the saved session offered for resume). */
  detail?: string;
}

export interface SkillDiffLine {
  kind: 'hunk' | 'context' | 'added' | 'removed';
  text: string;
}

export interface SkillFilePreview {
  relativePath: string;
  action: 'create' | 'update' | 'delete' | 'unchanged';
  addedLines: number;
  removedLines: number;
  lines: SkillDiffLine[];
}

export interface SkillRequestEvent {
  type: 'skill_request';
  id: string;
  name: string;
  isUpdate: boolean;
  displayDir: string;
  disableModelInvocation: boolean;
  reason: string;
  notes: string[];
  files: SkillFilePreview[];
  timeoutSeconds?: number | null;
}

export interface ContinueRequestEvent {
  type: 'continue_request';
  id: string;
  used: number;
  budget: number;
}

export interface TrustDiffSpan {
  kind: 'plain' | 'added' | 'removed';
  text: string;
}

export interface TrustRequestEvent {
  type: 'trust_request';
  id: string;
  what: string;
  configPath: string;
  changed: boolean;
  diff: TrustDiffSpan[][];
  notes: string[];
}

export interface PromptCancelledEvent {
  type: 'prompt_cancelled';
  ids: string[];
  reason: string;
}

export interface PathPolicyEvent {
  type: 'path_policy';
  requestId: string;
  path: string;
  classified: boolean;
  access: string;
  locked: boolean;
  withinWorkspace: boolean;
}

export interface SavedSessionSummary {
  path: string;
  rawPath: string;
  savedAt: string;
  age: string;
  cwd?: string;
  model: string;
  messages: number;
  preview: string;
  isCurrentDirectory: boolean;
}

export interface ImageAttachmentInput {
  mediaType: string;
  data: string;
  label?: string;
}

export interface ImageAttachmentInfo {
  label: string;
  mediaType: string;
  width: number;
  height: number;
  byteSize: number;
  dataUri: string;
}

export interface ToolTextInfo {
  name: string;
  chars: number;
  content?: string;
}

export interface RestoredMessage {
  role: 'user' | 'continuation' | 'monitor' | 'assistant' | 'tools';
  text?: string;
  images?: ImageAttachmentInfo[];
  imageLabels?: string[];
  imageCount?: number;
  calls?: Array<{ id: string; name: string; code: string; texts?: ToolTextInfo[] }>;
  results?: Array<{ callId: string; output: string; isError: boolean }>;
}

/** Server questions have a string id used for replies and prompt_cancelled. */
export type QuestionEvent = Extract<ServerEvent, { type: `${string}_request` }>;
export type BlockingPromptEvent = Exclude<QuestionEvent, TerminalEvent>;

/** Events not used by the VS Code extension: responses to terminal-only requests and
 * interactive prompts sent to terminal clients (`--client menus` / `plain`). */
export type TerminalEvent =
  | { type: 'request_done'; requestId: string }
  | { type: 'completions'; requestId: string; candidates: string[] }
  | {
      type: 'images_loaded';
      requestId: string;
      images?: ImageAttachmentInfo[];
      error?: string;
      classified?: string[];
      /** Defaults to true when omitted. */
      matched?: boolean;
    }
  | {
      type: 'menu_request';
      id: string;
      title: string;
      options: string[];
      initial?: number;
      multiple?: boolean;
      checked?: number[];
    }
  | { type: 'confirm_request'; id: string; question: string }
  | { type: 'input_request'; id: string; question: string; secret?: boolean };

export type ServerEvent =
  | ReadyEvent
  | SetupRequiredEvent
  | StateEvent
  | ConfigWrittenEvent
  | ProviderModelsEvent
  | ProviderSavedEvent
  | ChatGptLoginStartedEvent
  | ChatGptLoginResultEvent
  | OpenPanelEvent
  | { type: 'turn_start'; input: string; source: string; images?: ImageAttachmentInfo[] }
  | { type: 'status'; text: string }
  | { type: 'thinking'; delta: string; tokensPerSecond?: number }
  | { type: 'delta'; text: string; tokensPerSecond?: number }
  | { type: 'note'; text: string }
  | { type: 'assistant_end' }
  | {
      type: 'tool_start';
      id: number;
      title: string;
      code: string;
      texts: ToolTextInfo[];
    }
  | { type: 'tool_print'; text: string; classified: boolean }
  | { type: 'command_running'; command: string }
  | { type: 'command_output'; text: string }
  /** `hasDiff` defaults to true when omitted. */
  | { type: 'file_changed'; path: string; summary: string; preview: string; hasDiff?: boolean }
  | {
      type: 'tool_end';
      id: number;
      success: boolean;
      millis: number;
      output: string;
      error?: string;
      images?: ImageAttachmentInfo[];
      modelOutput?: string;
    }
  | { type: 'input_accepted'; text: string; images?: ImageAttachmentInfo[] }
  /** Unconsumed steering input from an interrupted turn, returned to the draft buffer. */
  | { type: 'input_returned'; text: string; images?: ImageAttachmentInfo[] }
  | { type: 'monitor_message'; text: string }
  | { type: 'process_event'; text: string }
  | { type: 'todos'; items: TodoItem[] }
  | { type: 'title'; title: string }
  | { type: 'suggestion'; text: string | null }
  | {
      type: 'turn_end';
      outcome: string;
      label: string;
      exitCode: number;
      durationSeconds: number;
      toolCalls: number;
      usage: TokenUsage;
      context: ContextUsage;
    }
  | { type: 'info'; message: string }
  | { type: 'success'; message: string; restartRequired?: boolean }
  | { type: 'warn'; message: string }
  | { type: 'error'; message: string }
  | PromptCancelledEvent
  | PathPolicyEvent
  | { type: 'output_block'; title: string; content: string; language: 'text' | 'scala' | 'markdown' }
  | { type: 'session_cleared' }
  | { type: 'history_restored'; model: string; messages: RestoredMessage[]; title?: string }
  | { type: 'sessions_list'; requestId?: string; sessions: SavedSessionSummary[] }
  | PermissionRequestEvent
  | AskRequestEvent
  | SkillRequestEvent
  | ContinueRequestEvent
  | TrustRequestEvent
  | TerminalEvent;

export type ClientMessage =
  | { type: 'prompt'; text: string; images?: ImageAttachmentInput[] }
  | { type: 'steer'; text: string; images?: ImageAttachmentInput[] }
  | { type: 'cancel' }
  | {
      type: 'permission_response';
      id: string;
      decision: 'allow_once' | 'allow_session' | 'allow_always' | 'deny' | 'revise' | 'timed_out';
      instructions?: string;
      hosts?: string[];
    }
  | { type: 'ask_response'; id: string; answer: string | null; remember?: boolean }
  | {
      type: 'skill_response';
      id: string;
      decision: 'allow_once' | 'deny' | 'revise' | 'timed_out';
      instructions?: string;
    }
  | { type: 'continue_response'; id: string; allow: boolean }
  | { type: 'trust_response'; id: string; choice: 'trust' | 'without' | 'quit' }
  | { type: 'set_mode'; mode: ModeArg }
  | { type: 'set_model'; model: string; scope?: ConfigScope }
  | { type: 'set_effort'; effort: string; scope?: ConfigScope }
  | { type: 'set_classified_model'; model: string }
  | {
      type: 'probe_provider';
      requestId: string;
      name?: string;
      preset?: string;
      api?: string;
      url?: string;
      apiKey?: string;
      isNew?: boolean;
    }
  | {
      type: 'save_provider';
      name?: string;
      preset?: string;
      api?: string;
      url?: string;
      apiKey?: string;
      selectModel?: string;
      selectEffort?: string;
      initProject?: boolean;
    }
  | { type: 'toggle_provider'; name: string; enabled: boolean }
  | { type: 'remove_provider'; name: string }
  | { type: 'shortlist_provider_models'; name: string; mode: 'shortlist' | 'all'; selectedIds?: string[] }
  | {
      type: 'configure_model';
      provider: string;
      alias: string;
      modelId?: string;
      displayName?: string;
      reasoning?: string;
      efforts?: string[];
      contextWindow?: string;
      webSearch?: boolean | null;
      enabled?: boolean;
    }
  | { type: 'chatgpt_login_start'; again?: boolean }
  | { type: 'chatgpt_login_paste'; url: string }
  | { type: 'chatgpt_login_cancel' }
  | { type: 'write_starter_config' }
  | { type: 'skip_setup' }
  | { type: 'run_scala'; code: string }
  | { type: 'command'; line: string }
  | { type: 'new_session' }
  | { type: 'reset_repl' }
  | { type: 'compact'; instructions?: string }
  | { type: 'save_session'; path?: string }
  | { type: 'resume_session'; path?: string }
  | { type: 'list_sessions'; requestId?: string }
  | {
      type: 'revoke_grant';
      kind?: SessionGrantKind;
      target?: string;
      access?: string;
      index?: number;
      all?: boolean;
    }
  | { type: 'kill_process'; target: string }
  | { type: 'stop_monitor'; target: string }
  | { type: 'toggle_skill'; name: string; source: 'user' | 'project'; enabled: boolean }
  | { type: 'delete_skill'; name: string; source: 'user' | 'project' }
  | { type: 'check_path_policy'; requestId: string; path: string }
  | { type: 'init_project' }
  | { type: 'get_state' }
  | { type: 'hold_monitors' }
  | { type: 'complete'; requestId: string; words: string[] }
  | {
      type: 'load_images';
      requestId: string;
      paths?: string[];
      text?: string;
      clipboard?: boolean;
      allowClassified?: boolean;
      literal?: boolean;
    }
  | { type: 'menu_response'; id: string; selected: number[] | null }
  | { type: 'confirm_response'; id: string; yes: boolean }
  | { type: 'input_response'; id: string; text: string | null }
  | { type: 'quit' };

export type ConnectionStatus = 'stopped' | 'starting' | 'ready' | 'error';

export interface WorkspaceFileMatch {
  relativePath: string;
  label: string;
}

/** Messages posted from the extension host to the webview. */
export type HostToWebviewMessage =
  | { type: 'connection'; status: ConnectionStatus; message?: string; launchInfo?: string }
  | { type: 'atc_event'; event: ServerEvent }
  | { type: 'insert_input'; text: string; submit?: boolean }
  | { type: 'open_panel'; panel: 'general' | 'providers' | 'models' | 'cost' | 'permissions' | 'skills' }
  | { type: 'file_matches'; query: string; files: WorkspaceFileMatch[] }
  | { type: 'active_editor_context'; label: string; snippet: string }
  | { type: 'attached_images'; images: ImageAttachmentInput[] };

/** Messages posted from the webview to the extension host. */
export type WebviewToHostMessage =
  | { type: 'webview_ready' }
  | { type: 'send_atc'; payload: ClientMessage }
  | { type: 'open_file'; path: string; line?: number }
  | { type: 'open_diff'; path: string }
  | { type: 'open_external_url'; url: string }
  | { type: 'browse_executable' }
  | { type: 'search_files'; query: string }
  | { type: 'attach_active_editor' }
  | { type: 'pick_images' }
  | { type: 'attach_image_uris'; uris: string[] }
  | { type: 'run_vscode_command'; command: string }
  | { type: 'start_backend' }
  | { type: 'restart_backend' };
