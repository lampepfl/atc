package atc.protocol

import upickle.implicits.key

import Wire.ReadWriter

/** Events emitted by the server to a client. Each `*Request` carries an `id` and waits for the
  * matching response carrying that `id`, unless withdrawn by `PromptCancelled`. */
sealed trait ServerEvent derives ReadWriter

object ServerEvent:
  // ── session ───────────────────────────────────────────────────────

  @key("ready") final case class Ready(
    protocolVersion: Int,
    version: String,
    cwd: String,
    state: State,
    settingSpecs: List[SettingSpec],
    reasoningEfforts: List[String],
    imageLimits: ImageLimits,
  ) extends ServerEvent

  /** Full session state snapshot; later snapshots have strictly higher `revision` numbers. */
  @key("state") final case class State(
    revision: Long,
    mode: String,
    modeDescription: String,
    model: ActiveModelInfo,
    classifiedModel: Option[ClassifiedModelInfo],
    models: List[ModelSpecInfo],
    classifiedModels: List[ModelSpecInfo],
    providers: List[ProviderInfo],
    providerPresets: List[ProviderPresetInfo],
    globalConfigExists: Boolean,
    context: ContextInfo,
    usage: Usage.Session,
    todos: List[TodoItem],
    task: TaskInfo,
    sessionGrants: List[GrantInfo],
    processes: ProcessesInfo,
    monitors: MonitorsInfo,
    queuedInputs: Int,
    settings: Map[String, String],
    sandboxConfig: SandboxInfo,
    configLayers: List[String],
    skills: List[SkillInfo],
    commands: List[CommandInfo],
    conventions: List[String],
    cwdReadable: Boolean,
    projectConfigExists: Boolean,
    hasAutoSave: Boolean,
    busy: Boolean,
    title: String,
    approveAll: Boolean,
    policySummary: String,
    policy: PolicyInfo,
    modelRefresh: Option[ModelRefreshInfo] = None,
    defaultModel: Option[String] = None,
    defaultEffort: Option[String] = None,
    parentProjectConfig: Option[String] = None,
    /** Whether ATC is allowed to update the terminal tab title. */
    terminalTitle: Boolean = true,
    /** Auto-reject timeout in seconds (`0` = immediate, `> 0` = countdown, `None` = off). */
    autoRejectSeconds: Option[Int] = None,
    /** Whether settings can target a project config, including one above the working directory. */
    projectScopeAvailable: Option[Boolean] = None,
  ) extends ServerEvent

  @key("setup_required") final case class SetupRequired(
    protocolVersion: Int,
    version: String,
    cwd: String,
    reason: String,
    globalConfigExists: Boolean,
    projectConfigExists: Boolean,
    cwdReadable: Boolean,
    canSkip: Boolean,
    presets: List[ProviderPresetInfo],
    providers: List[ProviderInfo],
    message: Option[String] = None,
    parentProjectConfig: Option[String] = None,
  ) extends ServerEvent

  @key("config_written") final case class ConfigWritten(path: String, scope: Option[String] = None) extends ServerEvent
  @key("provider_models") final case class ProviderModels(
    requestId: String,
    provider: String,
    ok: Boolean,
    choices: List[ProviderChoiceInfo],
    error: Option[String] = None,
  ) extends ServerEvent
  @key("provider_saved") final case class ProviderSaved(
    provider: String,
    createdGlobal: Boolean,
    modelRef: Option[String] = None,
  ) extends ServerEvent
  @key("chatgpt_login_started") final case class ChatGptLoginStarted(url: String) extends ServerEvent
  @key("chatgpt_login_result") final case class ChatGptLoginResult(
    ok: Boolean,
    email: Option[String] = None,
    error: Option[String] = None,
  ) extends ServerEvent
  @key("open_panel") final case class OpenPanel(panel: String) extends ServerEvent
  @key("session_cleared") final case class SessionCleared() extends ServerEvent
  @key("history_restored") final case class HistoryRestored(
    model: String,
    messages: List[RestoredMessage],
    title: Option[String] = None,
  ) extends ServerEvent
  @key("sessions_list") final case class SessionsList(sessions: List[SavedSession], requestId: Option[String] = None)
      extends ServerEvent
  @key("title") final case class Title(title: String) extends ServerEvent
  /** Predicted next user input, or `None` to clear it. */
  @key("suggestion") final case class Suggestion(text: Option[String]) extends ServerEvent

  // ── turns ─────────────────────────────────────────────────────────

  @key("turn_start") final case class TurnStart(input: String, source: String, images: Option[List[ImageInfo]] = None)
      extends ServerEvent
  @key("turn_end") final case class TurnEnd(
    outcome: String,
    label: String,
    exitCode: Int,
    durationSeconds: Double,
    toolCalls: Int,
    usage: Usage,
    context: ContextInfo,
  ) extends ServerEvent
  @key("status") final case class Status(text: String) extends ServerEvent
  @key("thinking") final case class Thinking(delta: String, tokensPerSecond: Option[Long] = None) extends ServerEvent
  @key("delta") final case class Delta(text: String, tokensPerSecond: Option[Long] = None) extends ServerEvent
  @key("note") final case class Note(text: String) extends ServerEvent
  @key("assistant_end") final case class AssistantEnd() extends ServerEvent
  @key("tool_start") final case class ToolStart(id: Int, title: String, code: String, texts: List[ToolText])
      extends ServerEvent
  @key("tool_print") final case class ToolPrint(text: String, classified: Boolean) extends ServerEvent
  @key("command_running") final case class CommandRunning(command: String) extends ServerEvent
  @key("command_output") final case class CommandOutput(text: String) extends ServerEvent
  @key("file_changed") final case class FileChanged(
    path: String,
    summary: String,
    preview: String,
    /** Whether `preview` is a diff rather than an explanatory note. */
    hasDiff: Boolean = true,
  ) extends ServerEvent
  @key("tool_end") final case class ToolEnd(
    id: Int,
    success: Boolean,
    millis: Long,
    /** REPL diagnostics, value echoes, and traces beyond the `tool_print` chunks already sent. */
    output: String,
    error: Option[String] = None,
    images: Option[List[ImageInfo]] = None,
    /** Full model-visible output when it differs from `output`. */
    modelOutput: Option[String] = None,
  ) extends ServerEvent
  @key("input_accepted") final case class InputAccepted(text: String, images: Option[List[ImageInfo]] = None)
      extends ServerEvent
  /** Unconsumed steering input from an interrupted turn, returned to the user's draft buffer. */
  @key("input_returned") final case class InputReturned(text: String, images: Option[List[ImageInfo]] = None)
      extends ServerEvent
  @key("monitor_message") final case class MonitorMessage(text: String) extends ServerEvent
  @key("process_event") final case class ProcessEvent(text: String) extends ServerEvent
  @key("todos") final case class Todos(items: List[TodoItem]) extends ServerEvent

  // ── notices ───────────────────────────────────────────────────────

  @key("info") final case class Info(message: String) extends ServerEvent
  @key("success") final case class Success(message: String, restartRequired: Boolean = false) extends ServerEvent
  @key("warn") final case class Warn(message: String) extends ServerEvent
  @key("error") final case class Error(message: String) extends ServerEvent
  @key("output_block") final case class OutputBlock(title: String, content: String, language: String)
      extends ServerEvent

  // ── responses to client requests ──────────────────────────────────

  /** Signals that the tracked action with `requestId` (and any turns it started) has completed. */
  @key("request_done") final case class RequestDone(requestId: String) extends ServerEvent
  @key("completions") final case class Completions(requestId: String, candidates: List[String]) extends ServerEvent
  /** Result of a `LoadImages` request. `classified` lists paths requiring user confirmation
    * before loading; `matched` is false when pasted text does not look like image paths. */
  @key("images_loaded") final case class ImagesLoaded(
    requestId: String,
    images: List[ImageInfo] = Nil,
    error: Option[String] = None,
    classified: List[String] = Nil,
    matched: Boolean = true,
  ) extends ServerEvent
  @key("path_policy") final case class PathPolicy(
    requestId: String,
    path: String,
    classified: Boolean,
    access: String,
    locked: Boolean,
    withinWorkspace: Boolean,
  ) extends ServerEvent

  // ── prompts for the user ──────────────────────────────────────────

  @key("prompt_cancelled") final case class PromptCancelled(ids: List[String], reason: String) extends ServerEvent

  /** Prompts stay pending until the client responds or the server withdraws this id. */
  sealed trait Question extends ServerEvent derives ReadWriter:
    def id: String

  /** `saveTarget`: project config path where an "always" grant can be saved, if writable. */
  @key("permission_request") final case class PermissionRequest(
    id: String,
    kind: String,
    title: String,
    reason: String,
    details: List[String],
    saveTarget: Option[String],
    file: Option[FileRequestInfo] = None,
    memory: Option[MemoryRequestInfo] = None,
    commands: Option[List[String]] = None,
    stages: Option[List[String]] = None,
    environment: Option[List[String]] = None,
    hosts: Option[List[String]] = None,
    /** Seconds to wait before auto-rejecting this prompt when unanswered. */
    timeoutSeconds: Option[Int] = None,
  ) extends Question
  @key("ask_request") final case class AskRequest(
    id: String,
    question: String,
    options: List[String],
    multiple: Boolean,
    /** Checkbox label for remembering the startup choice (set only on the startup prompt). */
    startupRememberLabel: Option[String] = None,
    /** Optional preview context for the prompt (such as the saved session offered for resume). */
    detail: Option[String] = None,
  ) extends Question
  @key("skill_request") final case class SkillRequest(
    id: String,
    name: String,
    isUpdate: Boolean,
    displayDir: String,
    disableModelInvocation: Boolean,
    reason: String,
    notes: List[String],
    files: List[SkillFile],
    /** Seconds to wait before auto-rejecting this prompt when unanswered. */
    timeoutSeconds: Option[Int] = None,
  ) extends Question
  @key("continue_request") final case class ContinueRequest(id: String, used: Int, budget: Int) extends Question
  @key("trust_request") final case class TrustRequest(
    id: String,
    what: String,
    configPath: String,
    changed: Boolean,
    diff: List[List[DiffSpan]],
    notes: List[String],
  ) extends Question

  // Sent to terminal clients: `menu_request` for `--client menus`, and `confirm_request` /
  // `input_request` for both `--client menus` and `--client plain`.

  /** Interactive menu for a slash command or first-run setup. */
  @key("menu_request") final case class MenuRequest(
    id: String,
    title: String,
    options: List[String],
    initial: Int = 0,
    multiple: Boolean = false,
    checked: List[Int] = Nil,
  ) extends Question
  @key("confirm_request") final case class ConfirmRequest(id: String, question: String) extends Question
  /** Single-line text prompt, or a secret prompt whose input is masked and not saved to history. */
  @key("input_request") final case class InputRequest(id: String, question: String, secret: Boolean = false)
      extends Question
