package atc.protocol

import upickle.implicits.key

import Wire.ReadWriter

/** What the server tells a client. A `*Request` with an `id` waits for the response that
  * repeats the id, until a `PromptCancelled` names it. */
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

  /** The whole session state; a later one has a higher `revision`. */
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
    /** Whether the user lets atc name the terminal tab. */
    terminalTitle: Boolean = true,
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
  /** The predicted next request; `None` withdraws it. */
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
    /** Whether `preview` is a diff rather than a note saying why there is none. */
    hasDiff: Boolean = true,
  ) extends ServerEvent
  @key("tool_end") final case class ToolEnd(
    id: Int,
    success: Boolean,
    millis: Long,
    /** What the REPL wrote besides the prints already sent. */
    output: String,
    error: Option[String] = None,
    images: Option[List[ImageInfo]] = None,
    /** All output the model reads, where it is more than `output`. */
    modelOutput: Option[String] = None,
  ) extends ServerEvent
  @key("input_accepted") final case class InputAccepted(text: String, images: Option[List[ImageInfo]] = None)
      extends ServerEvent
  /** Corrections an interrupted turn never used, for the user to edit or send again. */
  @key("input_returned") final case class InputReturned(text: String) extends ServerEvent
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

  // ── answers to a client's requests ────────────────────────────────

  /** The action a client sent with this `requestId` is over, with any turns it started. */
  @key("request_done") final case class RequestDone(requestId: String) extends ServerEvent
  @key("completions") final case class Completions(requestId: String, candidates: List[String]) extends ServerEvent
  /** The images a `LoadImages` asked for. `classified` names files the user has to confirm
    * first; `matched` is false when a pasted text names no image file. */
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

  // ── questions to the user ─────────────────────────────────────────

  @key("prompt_cancelled") final case class PromptCancelled(ids: List[String], reason: String) extends ServerEvent
  /** `saveTarget`: the project config an "always" answer is saved to, when it can be. */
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
  ) extends ServerEvent
  @key("ask_request") final case class AskRequest(
    id: String,
    question: String,
    options: List[String],
    multiple: Boolean,
    /** The label of the box that remembers the startup answer, for that question only. */
    startupRememberLabel: Option[String] = None,
    /** What the question is about: the session it offers to resume. */
    detail: Option[String] = None,
  ) extends ServerEvent
  @key("skill_request") final case class SkillRequest(
    id: String,
    name: String,
    isUpdate: Boolean,
    displayDir: String,
    disableModelInvocation: Boolean,
    reason: String,
    notes: List[String],
    files: List[SkillFile],
  ) extends ServerEvent
  @key("continue_request") final case class ContinueRequest(id: String, used: Int, budget: Int) extends ServerEvent
  @key("trust_request") final case class TrustRequest(
    id: String,
    what: String,
    configPath: String,
    changed: Boolean,
    diff: List[List[DiffSpan]],
    notes: List[String],
  ) extends ServerEvent

  // Sent only to a client that asked for menus (`atc --server --client menus`).

  /** A menu of a slash command or of setup. */
  @key("menu_request") final case class MenuRequest(
    id: String,
    title: String,
    options: List[String],
    initial: Int = 0,
    multiple: Boolean = false,
    checked: List[Int] = Nil,
  ) extends ServerEvent
  @key("confirm_request") final case class ConfirmRequest(id: String, question: String) extends ServerEvent
  /** A line of text, or a secret that must not be echoed or kept. */
  @key("input_request") final case class InputRequest(id: String, question: String, secret: Boolean = false)
      extends ServerEvent
