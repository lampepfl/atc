package atc.ide

import atc.TextFiles
import atc.agent.{AgentMessages, ContextManager, ScalaToolRunner, SessionSnapshot, SessionStore, TurnOutcome}
import atc.commands.{ConfigCommands, SessionCommands, SlashCommand}
import atc.config.{
  KeyBindings,
  ModelCatalog,
  ModelConfig,
  ModelSpec,
  ProjectTrust,
  ProviderConfig,
  ProviderEdits,
  ProviderPreset,
}
import atc.host.FileChange
import atc.lib.{MonitorInfo, TaskNotes, Todo}
import atc.llm.{ChatModel, ImageInput, Images, Msg, TokenUsage}
import atc.perms.{
  Decision, ExecRequest, FileRequest, MemoryRequest, NetRequest, PermissionRequest, Policy, SessionGrant
}
import atc.platform.PlatformPath
import atc.sandbox.ExecutionResult
import atc.skills.{DiffLineKind, Skill, SkillFileAction, SkillWritePreview, Skills}

import java.io.PrintStream
import java.nio.file.Path
import java.time.Instant
import java.util.Locale

/** Wire encoding and decoding for ATC's interactive `--ide` JSONL stdio protocol.
  *
  * Every message in either direction is a single UTF-8 JSON object terminated by `\n`,
  * carrying a string `"type"` discriminator. Server-to-client blocking prompts carry
  * a unique `"id"` matched by the client's corresponding `*_response` message. */
private[atc] object IdeProtocol:
  val ProtocolVersion: Int = 1

  /** Write one JSONL message to `out` and flush immediately. Concurrent callers must serialize writes. */
  def writeLine(out: PrintStream, obj: ujson.Obj): Unit =
    out.println(ujson.write(obj))
    out.flush()

  // ── server -> client events ───────────────────────────────────────

  /** Aggregate raw image payload budget staying safely below the 64 MiB JSONL line cap after base64 expansion. */
  val MaxTotalRawImageBytes: Int = 45 * 1024 * 1024

  /** Setting definitions derived from [[ConfigCommands.Setting.values]] so IDE clients stay in sync. */
  def settingSpecsJson: ujson.Arr =
    ujson.Arr.from(ConfigCommands.Setting.values.map: s =>
      val isToggle = s.choices == List("true", "false")
      val obj = ujson.Obj(
        "key" -> s.key,
        "help" -> s.help,
        "kind" -> (if isToggle then "toggle" else "select"),
      )
      if !isToggle then obj("choices") = ujson.Arr.from(s.choices)
      obj)

  /** Canonical reasoning effort levels supported by the backend. */
  def reasoningEffortsJson: ujson.Arr =
    ujson.Arr.from(ModelConfig.ReasoningEfforts)

  /** Image attachment limits enforced by [[Images]] and the IDE JSONL transport. */
  def imageLimitsJson: ujson.Obj =
    ujson.Obj(
      "maxImagesPerMessage" -> Images.MaxImagesPerMessage,
      "maxRawBytesPerImage" -> Images.MaxRawInputBytes,
      "maxTotalRawBytes" -> MaxTotalRawImageBytes,
    )

  /** Build a `state` event tagged with a monotonically increasing `revision`. */
  def state(revision: Long, fields: (String, ujson.Value)*): ujson.Obj =
    ujson.Obj.from(
      List[(String, ujson.Value)](
        "type" -> ujson.Str("state"),
        "revision" -> ujson.Num(revision.toDouble),
      ) ++ fields
    )

  def ready(version: String, cwd: String, state: ujson.Obj): ujson.Obj =
    ujson.Obj(
      "type" -> "ready",
      "protocolVersion" -> ProtocolVersion,
      "version" -> version,
      "cwd" -> cwd,
      "state" -> state,
      "settingSpecs" -> settingSpecsJson,
      "reasoningEfforts" -> reasoningEffortsJson,
      "imageLimits" -> imageLimitsJson,
    )

  def configWritten(path: String, scope: Option[String] = None): ujson.Obj =
    val obj = ujson.Obj("type" -> "config_written", "path" -> path)
    scope.foreach(s => obj("scope") = s)
    obj

  def setupRequired(
    version: String,
    cwd: String,
    reason: String,
    globalConfigExists: Boolean,
    projectConfigExists: Boolean,
    cwdReadable: Boolean,
    canSkip: Boolean,
    presets: ujson.Arr,
    providers: ujson.Arr,
    message: Option[String] = None,
    parentProjectConfig: Option[String] = None,
  ): ujson.Obj =
    val obj = ujson.Obj(
      "type" -> "setup_required",
      "protocolVersion" -> ProtocolVersion,
      "version" -> version,
      "cwd" -> cwd,
      "reason" -> reason,
      "globalConfigExists" -> globalConfigExists,
      "projectConfigExists" -> projectConfigExists,
      "cwdReadable" -> cwdReadable,
      "canSkip" -> canSkip,
      "presets" -> presets,
      "providers" -> providers,
    )
    message.foreach(m => obj("message") = m)
    parentProjectConfig.foreach(p => obj("parentProjectConfig") = p)
    obj

  def providerModelsResult(
    requestId: String,
    provider: String,
    ok: Boolean,
    choices: ujson.Arr,
    error: Option[String] = None,
  ): ujson.Obj =
    val obj = ujson.Obj(
      "type" -> "provider_models",
      "requestId" -> requestId,
      "provider" -> provider,
      "ok" -> ok,
      "choices" -> choices,
    )
    error.foreach(e => obj("error") = e)
    obj

  def providerSaved(provider: String, modelRef: Option[String], createdGlobal: Boolean): ujson.Obj =
    val obj = ujson.Obj(
      "type" -> "provider_saved",
      "provider" -> provider,
      "createdGlobal" -> createdGlobal,
    )
    modelRef.foreach(r => obj("modelRef") = r)
    obj

  def chatGptLoginStarted(url: String): ujson.Obj =
    ujson.Obj("type" -> "chatgpt_login_started", "url" -> url)

  def chatGptLoginResult(ok: Boolean, email: Option[String] = None, error: Option[String] = None): ujson.Obj =
    val obj = ujson.Obj("type" -> "chatgpt_login_result", "ok" -> ok)
    email.foreach(e => obj("email") = e)
    error.foreach(e => obj("error") = e)
    obj

  def openPanel(panel: String): ujson.Obj =
    ujson.Obj("type" -> "open_panel", "panel" -> panel)

  def imageJson(img: ImageInput): ujson.Obj =
    ujson.Obj(
      "label" -> img.label,
      "mediaType" -> img.mediaType,
      "width" -> img.width,
      "height" -> img.height,
      "byteSize" -> img.byteSize,
      "dataUri" -> img.dataUri,
    )

  def imagesJson(images: List[ImageInput]): ujson.Arr =
    ujson.Arr.from(images.map(imageJson))

  def turnStart(input: String, source: String, images: List[ImageInput] = Nil): ujson.Obj =
    val obj = ujson.Obj("type" -> "turn_start", "input" -> input, "source" -> source)
    if images.nonEmpty then obj("images") = imagesJson(images)
    obj

  def status(text: String): ujson.Obj =
    ujson.Obj("type" -> "status", "text" -> text)

  private def withRate(event: ujson.Obj, tokensPerSecond: Option[Long]): ujson.Obj =
    tokensPerSecond.foreach(rate => event("tokensPerSecond") = ujson.Num(rate.toDouble))
    event

  def thinking(delta: String, tokensPerSecond: Option[Long]): ujson.Obj =
    withRate(ujson.Obj("type" -> "thinking", "delta" -> delta), tokensPerSecond)

  def delta(text: String, tokensPerSecond: Option[Long]): ujson.Obj =
    withRate(ujson.Obj("type" -> "delta", "text" -> text), tokensPerSecond)

  def note(text: String): ujson.Obj =
    ujson.Obj("type" -> "note", "text" -> text)

  def assistantEnd(): ujson.Obj =
    ujson.Obj("type" -> "assistant_end")

  private def toolTexts(texts: List[(String, String)]): ujson.Arr =
    ujson.Arr.from(texts.map((name, value) => ujson.Obj("name" -> name, "chars" -> value.length)))

  def toolStart(id: Int, title: String, code: String, texts: List[(String, String)]): ujson.Obj =
    ujson.Obj(
      "type" -> "tool_start",
      "id" -> id,
      "title" -> title,
      "code" -> code,
      "texts" -> toolTexts(texts),
    )

  def toolPrint(text: String, classified: Boolean): ujson.Obj =
    ujson.Obj("type" -> "tool_print", "text" -> text, "classified" -> classified)

  def commandRunning(command: String): ujson.Obj =
    ujson.Obj("type" -> "command_running", "command" -> command)

  def commandOutput(text: String): ujson.Obj =
    ujson.Obj("type" -> "command_output", "text" -> text)

  def fileChanged(change: FileChange): ujson.Obj =
    ujson.Obj(
      "type" -> "file_changed",
      "path" -> change.path,
      "summary" -> change.summary,
      "preview" -> change.preview,
    )

  def toolEnd(id: Int, result: ExecutionResult, millis: Long): ujson.Obj =
    val obj = ujson.Obj(
      "type" -> "tool_end",
      "id" -> id,
      "success" -> result.success,
      "millis" -> ujson.Num(millis.toDouble),
      "output" -> result.output,
    )
    result.error.foreach(err => obj("error") = err)
    if result.images.nonEmpty then obj("images") = imagesJson(result.images)
    obj

  def inputAccepted(text: String, images: List[ImageInput] = Nil): ujson.Obj =
    val obj = ujson.Obj("type" -> "input_accepted", "text" -> text)
    if images.nonEmpty then obj("images") = imagesJson(images)
    obj

  def monitorMessage(text: String): ujson.Obj =
    ujson.Obj("type" -> "monitor_message", "text" -> text)

  def processEvent(text: String): ujson.Obj =
    ujson.Obj("type" -> "process_event", "text" -> PermissionRequest.visible(text))

  def todosJson(items: List[Todo]): ujson.Arr =
    ujson.Arr.from(items.map(t => ujson.Obj("text" -> t.text, "status" -> t.status.toString)))

  def todos(items: List[Todo]): ujson.Obj =
    ujson.Obj("type" -> "todos", "items" -> todosJson(items))

  def title(value: String): ujson.Obj =
    ujson.Obj("type" -> "title", "title" -> value)

  def suggestion(text: Option[String]): ujson.Obj =
    ujson.Obj("type" -> "suggestion", "text" -> text.fold[ujson.Value](ujson.Null)(ujson.Str(_)))

  def turnEnd(
    outcome: TurnOutcome,
    durationSeconds: Double,
    toolCalls: Int,
    usage: TokenUsage,
    context: ContextManager.ContextUsage,
  ): ujson.Obj =
    ujson.Obj(
      "type" -> "turn_end",
      "outcome" -> outcome.toString.toLowerCase(Locale.ROOT),
      "label" -> outcome.label,
      "exitCode" -> outcome.exitCode,
      "durationSeconds" -> durationSeconds,
      "toolCalls" -> toolCalls,
      "usage" -> usageJson(usage),
      "context" -> contextJson(context),
    )

  def info(message: String): ujson.Obj = ujson.Obj("type" -> "info", "message" -> message)
  def success(message: String, restartRequired: Boolean = false): ujson.Obj =
    val obj = ujson.Obj("type" -> "success", "message" -> message)
    if restartRequired then obj("restartRequired") = true
    obj
  def warn(message: String): ujson.Obj = ujson.Obj("type" -> "warn", "message" -> message)
  def error(message: String): ujson.Obj = ujson.Obj("type" -> "error", "message" -> message)

  def promptCancelled(ids: List[String], reason: String): ujson.Obj =
    ujson.Obj("type" -> "prompt_cancelled", "ids" -> ujson.Arr.from(ids), "reason" -> reason)

  def pathPolicyResult(
    requestId: String,
    path: String,
    classified: Boolean,
    access: String,
    locked: Boolean,
    withinWorkspace: Boolean,
  ): ujson.Obj =
    ujson.Obj(
      "type" -> "path_policy",
      "requestId" -> requestId,
      "path" -> path,
      "classified" -> classified,
      "access" -> access,
      "locked" -> locked,
      "withinWorkspace" -> withinWorkspace,
    )

  def outputBlock(title: String, content: String, language: String = "text"): ujson.Obj =
    ujson.Obj("type" -> "output_block", "title" -> title, "content" -> content, "language" -> language)

  def sessionCleared(): ujson.Obj = ujson.Obj("type" -> "session_cleared")

  private val SavedImagePlaceholder =
    raw"^\[image: ((?:[^\]\n]+, )?image/(?:png|jpeg|gif|webp)(?:, \d+x\d+)?)\]$$".r

  private def imagePlaceholderLabel(img: ImageInput): String =
    val label = img.label.trim
    List(
      Option.when(label.nonEmpty)(label),
      Some(img.mediaType),
      Option.when(img.width > 0 && img.height > 0)(s"${img.width}x${img.height}"),
    ).flatten.mkString(", ")

  /** Split trailing `[image: ...]` placeholder lines written by [[SessionStore]] back into
    * clean user text and placeholder labels for restored IDE chat bubbles. */
  private def extractSavedImagePlaceholders(text: String): (String, List[String]) =
    if !text.endsWith("]") || !text.contains("[image: ") then (text, Nil)
    else
      val lines = text.split("\n", -1)
      var idx = lines.length - 1
      val reversedLabels = List.newBuilder[String]
      var matching = true
      while idx >= 0 && matching do
        lines(idx).nn match
          case SavedImagePlaceholder(label) =>
            reversedLabels += label.nn
            idx -= 1
          case _ => matching = false
      val labels = reversedLabels.result().reverse
      if labels.isEmpty then (text, Nil)
      else if idx < 0 then ("", labels)
      else if lines(idx).nn.isEmpty then (lines.take(idx).mkString("\n"), labels)
      else (text, Nil)

  /** Serialize restored conversation messages for display in the IDE after `/resume`. */
  def historyRestored(snapshot: SessionSnapshot): ujson.Obj =
    val entries = snapshot.history.map:
      case Msg.User(raw, images) =>
        val text = AgentMessages.displayedInput(raw)
        val (cleanText, labels) =
          if images.nonEmpty then (text, images.map(imagePlaceholderLabel))
          else extractSavedImagePlaceholders(text)
        val obj = ujson.Obj("role" -> "user", "text" -> cleanText)
        if labels.nonEmpty then
          obj("imageLabels") = ujson.Arr.from(labels)
          obj("imageCount") = labels.size
        obj
      case Msg.Continuation(text) => ujson.Obj("role" -> "continuation", "text" -> text)
      case Msg.Monitor(text) => ujson.Obj("role" -> "monitor", "text" -> text)
      case Msg.Assistant(text, calls, _) =>
        val callObjs = calls.map: c =>
          val (code, texts) = ScalaToolRunner.displayInput(c)
          ujson.Obj("id" -> c.id, "name" -> c.name, "code" -> code, "texts" -> toolTexts(texts))
        ujson.Obj("role" -> "assistant", "text" -> text, "calls" -> ujson.Arr.from(callObjs))
      case Msg.ToolResults(results) =>
        val resObjs = results.map: r =>
          ujson.Obj("callId" -> r.callId, "output" -> r.output, "isError" -> r.isError)
        ujson.Obj("role" -> "tools", "results" -> ujson.Arr.from(resObjs))
    ujson.Obj(
      "type" -> "history_restored",
      "model" -> snapshot.model,
      "messages" -> ujson.Arr.from(entries),
    )

  def sessionsList(
    sessions: List[(SessionStore.Summary, Boolean)],
    now: Instant = Instant.now().nn,
    requestId: Option[String] = None,
  ): ujson.Obj =
    val items = sessions.map: (summary, isCurrentDir) =>
      val obj = ujson.Obj(
        "path" -> PlatformPath.display(summary.path),
        "rawPath" -> summary.path.toAbsolutePath.nn.normalize.nn.toString,
        "savedAt" -> summary.savedAt.toString,
        "age" -> SessionStore.formatRelativeAge(summary.savedAt, now),
        "model" -> summary.model,
        "messages" -> summary.messages,
        "preview" -> summary.preview,
        "isCurrentDirectory" -> isCurrentDir,
      )
      summary.cwd.foreach(dir => obj("cwd") = dir)
      obj
    val obj = ujson.Obj("type" -> "sessions_list", "sessions" -> ujson.Arr.from(items))
    requestId.filter(_.nonEmpty).foreach(id => obj("requestId") = id)
    obj

  // ── server -> client blocking prompts ─────────────────────────────

  /** Encode a permission prompt using [[PermissionRequest.visible]] on every model-supplied
    * string so control characters, line breaks or bidi overrides cannot spoof UI fields. */
  def permissionRequest(id: String, request: PermissionRequest, saveTarget: Option[String]): ujson.Obj =
    val kind = request match
      case _: FileRequest => "file"
      case _: MemoryRequest => "memory"
      case _: ExecRequest => "exec"
      case _: NetRequest => "network"
    val obj = ujson.Obj(
      "type" -> "permission_request",
      "id" -> id,
      "kind" -> kind,
      "title" -> request.title,
      "reason" -> PermissionRequest.visible(TextFiles.collapseWhitespace(request.reason)),
      "details" -> ujson.Arr.from(request.details),
      "saveTarget" -> saveTarget.fold[ujson.Value](ujson.Null)(ujson.Str(_)),
    )
    request match
      case f: FileRequest =>
        obj("file") = ujson.Obj(
          "path" -> PermissionRequest.visible(PlatformPath.portable(f.path)),
          "access" -> f.access.label,
          "current" -> f.current.describe,
          "alsoChanges" -> ujson.Arr.from(f.alsoChanges.map(PermissionRequest.visible)),
        )
      case e: ExecRequest =>
        obj("commands") = ujson.Arr.from(e.commands.map(PermissionRequest.visible))
        if e.stages.nonEmpty then obj("stages") = ujson.Arr.from(e.stages.map(PermissionRequest.visible))
        if e.environment.nonEmpty then obj("environment") = ujson.Arr.from(e.environment.map(PermissionRequest.visible))
      case n: NetRequest =>
        obj("hosts") = ujson.Arr.from(n.hosts.map(PermissionRequest.visible))
      case m: MemoryRequest =>
        obj("memory") = ujson.Obj(
          "namespace" -> PermissionRequest.visible(m.namespace),
          "access" -> m.access.label,
          "current" -> m.current.describe,
          "alsoChanges" -> ujson.Arr.from(m.alsoChanges.map(PermissionRequest.visible)),
        )
    obj

  def askRequest(id: String, question: String, options: List[String], multiple: Boolean): ujson.Obj =
    ujson.Obj(
      "type" -> "ask_request",
      "id" -> id,
      "question" -> PermissionRequest.visible(question),
      "options" -> ujson.Arr.from(options.map(PermissionRequest.visible)),
      "multiple" -> multiple,
    )

  def startupRequest(id: String, rememberLabel: String): ujson.Obj =
    val request = askRequest(id, SessionCommands.ResumeQuestion, SessionCommands.ResumeOptions, multiple = false)
    request("startupRememberLabel") = PermissionRequest.visible(rememberLabel)
    request

  def skillRequest(id: String, preview: SkillWritePreview): ujson.Obj =
    val files = preview.files.map: f =>
      val action = f.action match
        case SkillFileAction.Create => "create"
        case SkillFileAction.Update => "update"
        case SkillFileAction.Delete => "delete"
        case SkillFileAction.Unchanged => "unchanged"
      val lines = f.lines.map: l =>
        val kind = l.kind match
          case DiffLineKind.Hunk => "hunk"
          case DiffLineKind.Context => "context"
          case DiffLineKind.Added => "added"
          case DiffLineKind.Removed => "removed"
        ujson.Obj("kind" -> kind, "text" -> PermissionRequest.visible(l.text))
      ujson.Obj(
        "relativePath" -> PermissionRequest.visible(f.relativePath),
        "action" -> action,
        "addedLines" -> f.addedLines,
        "removedLines" -> f.removedLines,
        "lines" -> ujson.Arr.from(lines),
      )
    ujson.Obj(
      "type" -> "skill_request",
      "id" -> id,
      "name" -> PermissionRequest.visible(preview.name),
      "isUpdate" -> preview.isUpdate,
      "displayDir" -> PermissionRequest.visible(preview.displayDir),
      "disableModelInvocation" -> preview.disableModelInvocation,
      "reason" -> PermissionRequest.visible(preview.reason),
      "notes" -> ujson.Arr.from(preview.notes.map(PermissionRequest.visible)),
      "files" -> ujson.Arr.from(files),
    )

  def continueRequest(id: String, used: Int, budget: Int): ujson.Obj =
    ujson.Obj("type" -> "continue_request", "id" -> id, "used" -> used, "budget" -> budget)

  def trustRequest(
    id: String,
    what: String,
    configPath: String,
    changed: Boolean,
    diff: List[List[ProjectTrust.DiffPart]],
    notes: List[String],
  ): ujson.Obj =
    val diffRows = diff.map: row =>
      ujson.Arr.from(row.map:
        case ProjectTrust.DiffPart.Plain(v) => ujson.Obj("kind" -> "plain", "text" -> PermissionRequest.visible(v))
        case ProjectTrust.DiffPart.Added(v) =>
          ujson.Obj("kind" -> "added", "text" -> PermissionRequest.visible("+ " + v))
        case ProjectTrust.DiffPart.Removed(v) =>
          ujson.Obj("kind" -> "removed", "text" -> PermissionRequest.visible("- " + v)))
    ujson.Obj(
      "type" -> "trust_request",
      "id" -> id,
      "what" -> what,
      "configPath" -> PermissionRequest.visible(configPath),
      "changed" -> changed,
      "diff" -> ujson.Arr.from(diffRows),
      "notes" -> ujson.Arr.from(notes.map(PermissionRequest.visible)),
    )

  // ── structured state fragments ────────────────────────────────────

  def usageJson(usage: TokenUsage): ujson.Obj =
    ujson.Obj(
      "input" -> ujson.Num(usage.input.toDouble),
      "output" -> ujson.Num(usage.output.toDouble),
      "cacheRead" -> ujson.Num(usage.cacheRead.toDouble),
    )

  def contextJson(context: ContextManager.ContextUsage): ujson.Obj =
    val ctx = ujson.Obj("tokens" -> ujson.Num(context.tokens.toDouble))
    context.window.foreach(w => ctx("window") = w)
    ctx

  def contextBreakdownJson(breakdown: ContextManager.ContextBreakdown): ujson.Obj =
    val ctx = ujson.Obj(
      "tokens" -> ujson.Num(breakdown.tokens.toDouble),
      "fixedTokens" -> ujson.Num(breakdown.fixedTokens.toDouble),
      "historyTokens" -> ujson.Num(breakdown.historyTokens.toDouble),
      "calibration" -> ujson.Num(breakdown.calibration),
    )
    breakdown.window.foreach(w => ctx("window") = w)
    breakdown.outputReserve.foreach(r => ctx("outputReserve") = ujson.Num(r.toDouble))
    ctx

  def usageByPurposeJson(entries: List[(String, TokenUsage)]): ujson.Arr =
    ujson.Arr.from(
      entries.map: (purpose, u) =>
        val obj = usageJson(u)
        obj("purpose") = purpose
        obj
    )

  private def appendModelSettings(obj: ujson.Obj, settings: ModelConfig): ujson.Obj =
    settings.displayName.foreach(d => obj("displayName") = d)
    settings.reasoning.foreach(r => obj("reasoning") = r)
    settings.efforts.foreach(es => obj("efforts") = ujson.Arr.from(es))
    settings.contextWindow.foreach(cw => obj("contextWindow") = cw.format)
    settings.webSearch.foreach(ws => obj("webSearch") = ws)
    obj

  def modelSpecJson(spec: ModelSpec, catalog: ModelCatalog): ujson.Obj =
    val obj = appendModelSettings(
      ujson.Obj(
        "ref" -> spec.ref,
        "label" -> catalog.label(spec),
        "provider" -> spec.provider,
        "alias" -> spec.alias,
        "modelId" -> spec.modelId,
      ),
      spec.settings,
    )
    catalog.unavailable(spec).foreach(reason => obj("unavailableReason") = reason)
    obj

  def providerPresetJson(
    preset: ProviderPreset,
    keys: KeyBindings,
    configuredNames: Set[String],
    chatGptEmail: Option[String],
  ): ujson.Obj =
    val canonical = ProviderConfig.canonicalApi(preset.api).getOrElse(preset.api)
    val isChatGpt = canonical == "chatgpt"
    val keyBound = preset.keyVariable.exists(keys.get(_).isDefined)
    val obj = ujson.Obj(
      "name" -> preset.name,
      "label" -> preset.label,
      "api" -> preset.api,
      "canonicalApi" -> canonical,
      "keyBound" -> keyBound,
      "configured" -> configuredNames.contains(preset.name),
      "isChatGPT" -> isChatGpt,
      "requiresKey" -> preset.keyVariable.isDefined,
    )
    preset.url.foreach(u => obj("url") = u)
    preset.keyVariable.foreach(v => obj("keyVariable") = v)
    preset.keyUrl.foreach(u => obj("keyUrl") = u)
    if isChatGpt then chatGptEmail.foreach(e => obj("chatGPTEmail") = e)
    obj

  def configuredModelJson(alias: String, model: ModelConfig): ujson.Obj =
    appendModelSettings(
      ujson.Obj(
        "alias" -> alias,
        "modelId" -> model.name.getOrElse(alias),
        "enabled" -> model.enabled,
      ),
      model,
    )

  def providerSummaryJson(
    name: String,
    provider: ProviderConfig,
    keys: KeyBindings,
    inUse: Boolean,
    offeredSummary: String,
    chatGptEmail: Option[String],
    catalog: Option[ModelCatalog],
  ): ujson.Obj =
    val api = provider.api.getOrElse("")
    val canonical = ProviderConfig.canonicalApi(api).getOrElse(api)
    val isChatGpt = canonical == "chatgpt"
    val preset = ProviderPreset.all.find(_.name == name)
    val keyVar =
      provider.key.flatMap(KeyBindings.envRefName).orElse(provider.keyEnv).orElse(preset.flatMap(_.keyVariable))
    val apiKey = keys.apiKey(provider)
    val keyBound = apiKey.isDefined || keyVar.exists(keys.get(_).isDefined)
    val obj = ujson.Obj(
      "name" -> name,
      "api" -> api,
      "canonicalApi" -> canonical,
      "enabled" -> provider.enabled,
      "canRefresh" -> (provider.enabled && ModelCatalog.canList(provider, apiKey)),
      "keyBound" -> keyBound,
      "requiresKey" -> (provider.key.isDefined || provider.keyEnv.isDefined || preset.exists(_.keyVariable.isDefined)),
      "isChatGPT" -> isChatGpt,
      "inUse" -> inUse,
      "offeredSummary" -> offeredSummary,
      "hasExplicitModels" -> provider.models.nonEmpty,
      "models" -> ujson.Arr.from(
        provider.models.toList.sortBy(_._1).map: (alias, cfg) =>
          val entry = configuredModelJson(alias, cfg)
          if provider.enabled && cfg.enabled then
            catalog.flatMap(_.modelUnavailable(name, cfg.name.getOrElse(alias)))
              .foreach(reason => entry("unavailableReason") = reason)
          entry
      ),
    )
    if provider.enabled then
      catalog.flatMap(_.providerUnavailable(name)).foreach(reason => obj("unavailableReason") = reason)
    provider.url.foreach(u => obj("url") = u)
    keyVar.foreach(v => obj("keyVariable") = v)
    preset.flatMap(_.keyUrl).foreach(u => obj("keyUrl") = u)
    if isChatGpt then chatGptEmail.foreach(e => obj("chatGPTEmail") = e)
    obj

  def providerChoiceJson(choice: ProviderEdits.Choice, inUse: Boolean): ujson.Obj = choice match
    case ProviderEdits.Choice.Configured(alias, m) =>
      val obj = configuredModelJson(alias, m)
      obj("id") = choice.id
      obj("configured") = true
      obj("inUse") = inUse
      obj
    case ProviderEdits.Choice.Listed(spec) =>
      appendModelSettings(
        ujson.Obj(
          "id" -> choice.id,
          "alias" -> spec.alias,
          "modelId" -> spec.modelId,
          "enabled" -> inUse,
          "configured" -> false,
          "inUse" -> inUse,
        ),
        spec.settings,
      )

  def taskJson(task: TaskNotes): ujson.Obj =
    ujson.Obj(
      "goal" -> task.goal,
      "constraints" -> ujson.Arr.from(task.constraints),
      "completed" -> ujson.Arr.from(task.completed),
      "remaining" -> ujson.Arr.from(task.remaining),
    )

  def activeModelJson(
    model: ChatModel,
    label: String,
    description: String,
    displayName: Option[String],
    efforts: List[String],
  ): ujson.Obj =
    val obj = ujson.Obj(
      "ref" -> model.ref,
      "label" -> label,
      "description" -> description,
      "modelId" -> model.modelId,
      "webSearch" -> model.webSearch,
      "effort" -> model.effort.getOrElse(ModelConfig.DefaultEffort),
      "efforts" -> ujson.Arr.from(efforts),
    )
    displayName.foreach(d => obj("displayName") = d)
    obj

  def processesJson(running: List[(Int, String)], summary: String): ujson.Obj =
    ujson.Obj(
      "count" -> running.size,
      "ids" -> ujson.Arr.from(running.map((id, _) => s"p$id")),
      "items" -> ujson.Arr.from(
        running.map((id, cmd) => ujson.Obj("id" -> s"p$id", "command" -> PermissionRequest.visible(cmd)))
      ),
      "summary" -> summary,
    )

  def monitorsJson(
    running: List[MonitorInfo],
    summary: String,
    held: Boolean,
    pendingMessages: Int,
  ): ujson.Obj =
    ujson.Obj(
      "count" -> running.size,
      "ids" -> ujson.Arr.from(running.map(m => s"m${m.id}")),
      "items" -> ujson.Arr.from(
        running.map: m =>
          val obj = ujson.Obj("id" -> s"m${m.id}", "name" -> PermissionRequest.visible(m.name), "runs" -> m.runs)
          m.lastError.foreach(err => obj("lastError") = PermissionRequest.visible(err))
          obj
      ),
      "summary" -> summary,
      "held" -> held,
      "pendingMessages" -> pendingMessages,
    )

  def grantsJson(grants: List[SessionGrant]): ujson.Arr =
    ujson.Arr.from(
      grants.zipWithIndex.map: (g, i) =>
        val obj = ujson.Obj(
          "index" -> (i + 1),
          "description" -> g.describe,
        )
        g match
          case SessionGrant.File(path, access) =>
            obj("kind") = "file"
            obj("target") = PlatformPath.portable(path)
            obj("access") = access.label
          case SessionGrant.Memory(namespace, access) =>
            obj("kind") = "memory"
            obj("target") = namespace
            obj("access") = access.label
          case SessionGrant.Command(pattern) =>
            obj("kind") = "command"
            obj("target") = pattern
          case SessionGrant.Host(pattern) =>
            obj("kind") = "host"
            obj("target") = pattern
        obj
    )

  def policyJson(snapshot: Policy.Snapshot): ujson.Obj =
    val fileRules = snapshot.fileRules.map: r =>
      val obj = ujson.Obj(
        "pattern" -> r.pattern.toString,
        "classified" -> r.classified.contains(true),
        "locked" -> r.locked,
      )
      r.access.foreach(a => obj("access") = a.label)
      r.grantsWithin.filter(_ => r.access.exists(_ != atc.perms.Access.None)).foreach: root =>
        obj("projectScoped") = PlatformPath.portable(root)
      obj
    val memoryRules = snapshot.memoryRules.map: r =>
      val obj = ujson.Obj(
        "pattern" -> r.pattern.toString,
        "classified" -> r.classified.contains(true),
        "locked" -> r.locked,
      )
      r.access.foreach(a => obj("access") = a.label)
      if r.projectOnly && r.access.exists(_ != atc.perms.Access.None) then obj("projectScoped") = true
      obj
    val obj = ujson.Obj(
      "fileRules" -> ujson.Arr.from(fileRules),
      "classifiedPatterns" -> ujson.Arr.from(snapshot.classifiedPatterns),
      "memoryRules" -> ujson.Arr.from(memoryRules),
      "classifiedMemoryPatterns" -> ujson.Arr.from(snapshot.classifiedMemoryPatterns),
      "commands" -> ujson.Arr.from(snapshot.commands),
      "denyCommands" -> ujson.Arr.from(snapshot.denyCommands),
      "hosts" -> ujson.Arr.from(snapshot.hosts),
      "denyHosts" -> ujson.Arr.from(snapshot.denyHosts),
      "denyEnvironment" -> ujson.Arr.from(snapshot.denyEnvironment),
      "openScopes" -> snapshot.openScopes,
    )
    snapshot.environment.foreach(e => obj("environment") = e)
    obj

  def skillsJson(skills: List[Skill], cwd: Path): ujson.Arr =
    ujson.Arr.from(skills.map: s =>
      ujson.Obj(
        "name" -> s.name,
        "slashName" -> s.slashName,
        "usage" -> s.usage,
        "description" -> PermissionRequest.visible(s.description),
        "source" -> s.source.label,
        "enabled" -> s.enabled,
        "disableModelInvocation" -> s.disableModelInvocation,
        "shadowed" -> Skills.isShadowed(s, skills),
        "location" -> Skills.displayLocation(s, cwd),
        "resourceCount" -> s.resourceFiles.size,
      ))

  def commandsJson(skills: List[Skill]): ujson.Arr =
    val builtIn = SlashCommand.values.toList.map: c =>
      ujson.Obj(
        "name" -> c.name,
        "usage" -> c.usage,
        "help" -> c.help,
        "aliases" -> ujson.Arr.from(c.aliases.toList),
        "isSkill" -> false,
      )
    val skillCmds = skills.map: s =>
      ujson.Obj(
        "name" -> s.slashName,
        "usage" -> s.usage,
        "help" -> s.helpDescription,
        "aliases" -> ujson.Arr(),
        "isSkill" -> true,
      )
    ujson.Arr.from(builtIn ++ skillCmds)

  // ── client -> server decoding ─────────────────────────────────────

  /** Decode an optional `"images"` attachment array from a client `prompt` or `steer` message. */
  def parseImages(obj: ujson.Obj, cancelled: () => Boolean = () => false): Either[String, List[ImageInput]] =
    parseImagesValue(obj.value.get("images"), cancelled)

  /** Decode a raw JSON `"images"` field value off the reader thread, aborting early if `cancelled` fires. */
  def parseImagesValue(
    raw: Option[ujson.Value],
    cancelled: () => Boolean = () => false,
  ): Either[String, List[ImageInput]] =
    raw match
      case None | Some(ujson.Null) => Right(Nil)
      case Some(ujson.Arr(items)) =>
        if items.size > Images.MaxImagesPerMessage then
          Left(s"Too many images (${items.size}); at most ${Images.MaxImagesPerMessage} allowed per message.")
        else
          val out = List.newBuilder[ImageInput]
          var failure: Option[String] = None
          val iter = items.iterator
          while iter.hasNext && failure.isEmpty && !cancelled() do
            iter.next() match
              case item: ujson.Obj =>
                val data = item.value.get("data").flatMap(_.strOpt).getOrElse("")
                val label = item.value.get("label").flatMap(_.strOpt).getOrElse("")
                try out += Images.fromBase64(data, label)
                catch
                  case e: IllegalArgumentException =>
                    failure = Some(Option(e.getMessage).filter(_.nonEmpty).getOrElse("Invalid image attachment"))
              case _ => failure = Some("Each entry in 'images' must be a JSON object with a 'data' string.")
          failure.toLeft(out.result())
      case Some(_) => Left("'images' must be a JSON array.")

  /** Decode a permission response; unrecognized decisions fail closed to [[Decision.Deny]]. */
  def parsePermissionDecision(obj: ujson.Obj, allowAlwaysPermitted: Boolean): Decision =
    val raw = obj.value.get("decision").flatMap(_.strOpt).getOrElse("deny").trim.toLowerCase(Locale.ROOT)
    raw match
      case "allow_once" => Decision.AllowOnce
      case "allow_session" => Decision.AllowSession
      case "allow_always" => if allowAlwaysPermitted then Decision.AllowAlways else Decision.AllowSession
      case "revise" =>
        val text = obj.value.get("instructions").flatMap(_.strOpt).map(_.trim).getOrElse("")
        if text.isEmpty then Decision.Deny else Decision.Revise(text)
      case _ => Decision.Deny

  /** Decode a skill approval response; skill creation never permits session-wide approval. */
  def parseSkillDecision(obj: ujson.Obj): Decision =
    val raw = obj.value.get("decision").flatMap(_.strOpt).getOrElse("deny").trim.toLowerCase(Locale.ROOT)
    raw match
      case "allow_once" => Decision.AllowOnce
      case "revise" =>
        val text = obj.value.get("instructions").flatMap(_.strOpt).map(_.trim).getOrElse("")
        if text.isEmpty then Decision.Deny else Decision.Revise(text)
      case _ => Decision.Deny
