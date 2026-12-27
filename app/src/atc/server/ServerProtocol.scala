package atc.server

import atc.TextFiles
import atc.agent.{AgentMessages, ContextManager, ScalaToolRunner, SessionSnapshot, SessionStore, TurnOutcome}
import atc.commands.{ConfigCommands, SessionCommands}
import atc.config.{ModelConfig, ProjectTrust}
import atc.host.FileChange
import atc.lib.Todo
import atc.llm.{ImageInput, Images, Msg, TokenUsage}
import atc.perms.{Decision, ExecRequest, FileRequest, MemoryRequest, NetRequest, PermissionAnswer, PermissionRequest}
import atc.platform.PlatformPath
import atc.protocol.*
import atc.sandbox.ExecutionResult
import atc.skills.{DiffLineKind, SkillFileAction, SkillWritePreview}

import java.time.Instant
import java.util.Locale

/** Builds JSONL protocol events from server-side domain types and decodes client responses.
  * The wire message types live in [[ServerEvent]] and [[ClientMessage]].
  *
  * Every message in either direction is a single UTF-8 JSON object terminated by `\n`,
  * carrying a string `"type"` discriminator. Server-to-client blocking prompts carry
  * a unique `"id"` matched by the client's corresponding `*_response` message.
  * `state` event fragments are encoded in [[StateEncoding]]. */
private[atc] object ServerProtocol extends StateEncoding:
  val ProtocolVersion: Int = 1

  // ── server -> client events ───────────────────────────────────────

  /** Aggregate raw image payload budget staying safely below the 64 MiB JSONL line cap after base64 expansion. */
  val MaxTotalRawImageBytes: Int = 45 * 1024 * 1024

  /** Setting definitions derived from [[ConfigCommands.Setting.values]] so clients stay in sync. */
  private def settingSpecs: List[SettingSpec] =
    ConfigCommands.Setting.values.toList.map: s =>
      val isToggle = s.choices == List("true", "false")
      SettingSpec(s.key, s.help, if isToggle then "toggle" else "select", Option.unless(isToggle)(s.choices))

  /** Image attachment limits enforced by [[Images]] and the JSONL transport. */
  private val imageLimits =
    ImageLimits(Images.MaxImagesPerMessage, Images.MaxRawInputBytes, MaxTotalRawImageBytes)

  def ready(version: String, cwd: String, state: ServerEvent.State): ServerEvent.Ready =
    ServerEvent.Ready(ProtocolVersion, version, cwd, state, settingSpecs, ModelConfig.ReasoningEfforts, imageLimits)

  def imageInfo(img: ImageInput): ImageInfo =
    ImageInfo(img.label, img.mediaType, img.width, img.height, img.byteSize, img.dataUri)

  private def imageInfos(images: List[ImageInput]): Option[List[ImageInfo]] =
    Option.when(images.nonEmpty)(images.map(imageInfo))

  def turnStart(input: String, source: String, images: List[ImageInput] = Nil): ServerEvent =
    ServerEvent.TurnStart(input, source, imageInfos(images))

  private def toolTexts(texts: List[(String, String)]): List[ToolText] =
    texts.map((name, value) => ToolText(name, value.length, Some(value)))

  def toolStart(id: Int, title: String, code: String, texts: List[(String, String)]): ServerEvent.ToolStart =
    ServerEvent.ToolStart(id, title, code, toolTexts(texts))

  def fileChanged(change: FileChange): ServerEvent =
    ServerEvent.FileChanged(change.path, change.summary, change.preview, change.hasDiffPreview)

  def toolEnd(id: Int, result: ExecutionResult, millis: Long): ServerEvent =
    ServerEvent.ToolEnd(
      id = id,
      success = result.success,
      millis = millis,
      output = result.replText,
      error = result.error,
      images = imageInfos(result.images),
      modelOutput = Option.when(result.output != result.replText)(result.output),
    )

  def inputAccepted(text: String, images: List[ImageInput] = Nil): ServerEvent =
    ServerEvent.InputAccepted(text, imageInfos(images))

  def processEvent(text: String): ServerEvent = ServerEvent.ProcessEvent(PermissionRequest.visible(text))

  def todoItems(items: List[Todo]): List[TodoItem] = items.map(t => TodoItem(t.text, t.status.toString))

  def todos(items: List[Todo]): ServerEvent = ServerEvent.Todos(todoItems(items))

  def turnEnd(
    outcome: TurnOutcome,
    durationSeconds: Double,
    toolCalls: Int,
    usage: TokenUsage,
    context: ContextManager.ContextUsage,
  ): ServerEvent =
    ServerEvent.TurnEnd(
      outcome.toString.toLowerCase(Locale.ROOT),
      outcome.label,
      outcome.exitCode,
      durationSeconds,
      toolCalls,
      usageOf(usage),
      ContextInfo(context.tokens, context.window),
    )

  def outputBlock(title: String, content: String, language: String = "text"): ServerEvent =
    ServerEvent.OutputBlock(title, content, language)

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
    * clean user text and placeholder labels for restored chat messages. */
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

  /** Restored conversation messages for a client to show after `/resume`. */
  def historyRestored(snapshot: SessionSnapshot): ServerEvent.HistoryRestored =
    val entries = snapshot.history.map:
      case Msg.User(raw, images) =>
        val text = AgentMessages.displayedInput(raw)
        val (cleanText, labels) =
          if images.nonEmpty then (text, images.map(imagePlaceholderLabel))
          else extractSavedImagePlaceholders(text)
        RestoredMessage(
          "user",
          text = Some(cleanText),
          imageLabels = Option.when(labels.nonEmpty)(labels),
          imageCount = Option.when(labels.nonEmpty)(labels.size),
        )
      case Msg.Continuation(text) => RestoredMessage("continuation", text = Some(text))
      case Msg.Monitor(text) => RestoredMessage("monitor", text = Some(text))
      case Msg.Assistant(text, calls, _) =>
        val restored = calls.map: c =>
          val (code, texts) = ScalaToolRunner.displayInput(c)
          RestoredCall(c.id, c.name, code, toolTexts(texts))
        RestoredMessage("assistant", text = Some(text), calls = Some(restored))
      case Msg.ToolResults(results) =>
        RestoredMessage("tools", results = Some(results.map(r => RestoredResult(r.callId, r.output, r.isError))))
    ServerEvent.HistoryRestored(snapshot.model, entries, snapshot.title)

  def sessionsList(
    sessions: List[(SessionStore.Summary, Boolean)],
    now: Instant = Instant.now().nn,
    requestId: Option[String] = None,
  ): ServerEvent =
    val items = sessions.map: (summary, isCurrentDir) =>
      SavedSession(
        path = PlatformPath.display(summary.path),
        rawPath = summary.path.toAbsolutePath.nn.normalize.nn.toString,
        savedAt = summary.savedAt.toString,
        age = SessionStore.formatRelativeAge(summary.savedAt, now),
        model = summary.model,
        messages = summary.messages,
        preview = summary.preview,
        isCurrentDirectory = isCurrentDir,
        cwd = summary.cwd,
      )
    ServerEvent.SessionsList(items, requestId.filter(_.nonEmpty))

  // ── server -> client blocking prompts ─────────────────────────────

  private def visible(text: String): String = PermissionRequest.visible(text)

  /** Encode a permission prompt using [[PermissionRequest.visible]] on every model-supplied
    * string so control characters, line breaks or bidi overrides cannot spoof UI fields. */
  def permissionRequest(
    id: String,
    request: PermissionRequest,
    saveTarget: Option[String],
    timeoutSeconds: Option[Int] = None,
  ): ServerEvent =
    val kind = request match
      case _: FileRequest => "file"
      case _: MemoryRequest => "memory"
      case _: ExecRequest => "exec"
      case _: NetRequest => "network"
    val base = ServerEvent.PermissionRequest(
      id = id,
      kind = kind,
      title = request.title,
      reason = visible(TextFiles.collapseWhitespace(request.reason)),
      details = request.details,
      saveTarget = saveTarget.map(visible),
      timeoutSeconds = timeoutSeconds,
    )
    def listed(items: List[String]): Option[List[String]] = Option.when(items.nonEmpty)(items.map(visible))
    request match
      case f: FileRequest =>
        val path = visible(PlatformPath.portable(f.path))
        base.copy(file =
          Some(FileRequestInfo(path, f.access.label, f.current.describe, f.alsoChanges.map(visible)))
        )
      case e: ExecRequest =>
        base.copy(
          commands = Some(e.commands.map(visible)),
          stages = listed(e.stages),
          environment = listed(e.environment),
        )
      case n: NetRequest => base.copy(hosts = Some(n.hosts.map(visible)))
      case m: MemoryRequest =>
        base.copy(memory =
          Some(MemoryRequestInfo(
            visible(m.namespace),
            m.access.label,
            m.current.describe,
            m.alsoChanges.map(visible),
          ))
        )

  def askRequest(id: String, question: String, options: List[String], multiple: Boolean): ServerEvent.AskRequest =
    ServerEvent.AskRequest(id, visible(question), options.map(visible), multiple)

  /** Prompt whether to resume the last session, with `detail` summarizing the saved snapshot. */
  def startupRequest(id: String, rememberLabel: String, detail: String): ServerEvent =
    askRequest(id, SessionCommands.ResumeQuestion, SessionCommands.ResumeOptions, multiple = false)
      .copy(startupRememberLabel = Some(visible(rememberLabel)), detail = Some(visible(detail)))

  def skillRequest(id: String, preview: SkillWritePreview, timeoutSeconds: Option[Int] = None): ServerEvent =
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
        SkillLine(kind, visible(l.text))
      SkillFile(visible(f.relativePath), action, f.addedLines, f.removedLines, lines)
    ServerEvent.SkillRequest(
      id = id,
      name = visible(preview.name),
      isUpdate = preview.isUpdate,
      displayDir = visible(preview.displayDir),
      disableModelInvocation = preview.disableModelInvocation,
      reason = visible(preview.reason),
      notes = preview.notes.map(visible),
      files = files,
      timeoutSeconds = timeoutSeconds,
    )

  private def trustRequest(id: String, summary: ProjectTrust.PromptSummary): ServerEvent =
    val rows = summary.rows.map(_.map:
      case part: ProjectTrust.DiffPart.Plain => DiffSpan("plain", visible(part.text))
      case part: ProjectTrust.DiffPart.Added => DiffSpan("added", visible(part.text))
      case part: ProjectTrust.DiffPart.Removed => DiffSpan("removed", visible(part.text)))
    val path = visible(PlatformPath.display(summary.file))
    ServerEvent.TrustRequest(id, summary.what, path, summary.changed, rows, summary.notes.map(visible))

  /** Prompt whether to trust a project's config (`trust`, `quit`, or `without`). */
  def askTrust(transport: ServerTransport, summary: ProjectTrust.PromptSummary): Option[String] =
    transport.requestBlocking("trust_response")(trustRequest(_, summary))
      .flatMap(_.value.get("choice").flatMap(_.strOpt)).map(_.trim.toLowerCase(Locale.ROOT))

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
      case "timed_out" => Decision.TimedOut
      case "revise" =>
        val text = obj.value.get("instructions").flatMap(_.strOpt).map(_.trim).getOrElse("")
        if text.isEmpty then Decision.Deny else Decision.Revise(text)
      case _ => Decision.Deny

  /** Decode a permission response including optional user-edited `hosts` URL patterns. */
  def parsePermissionAnswer(obj: ujson.Obj, allowAlwaysPermitted: Boolean): PermissionAnswer =
    val decision = parsePermissionDecision(obj, allowAlwaysPermitted)
    val isAllow =
      decision == Decision.AllowOnce || decision == Decision.AllowSession || decision == Decision.AllowAlways
    val hosts =
      if !isAllow then None
      else
        obj.value.get("hosts").filterNot(_.isNull).map: value =>
          value.arrOpt match
            case Some(items) if items.forall(_.strOpt.isDefined) => items.toList.flatMap(_.strOpt)
            case _ => Nil
    PermissionAnswer(decision, hosts)

  /** Decode a skill approval response; skill creation never permits session-wide approval. */
  def parseSkillDecision(obj: ujson.Obj): Decision =
    val raw = obj.value.get("decision").flatMap(_.strOpt).getOrElse("deny").trim.toLowerCase(Locale.ROOT)
    raw match
      case "allow_once" => Decision.AllowOnce
      case "timed_out" => Decision.TimedOut
      case "revise" =>
        val text = obj.value.get("instructions").flatMap(_.strOpt).map(_.trim).getOrElse("")
        if text.isEmpty then Decision.Deny else Decision.Revise(text)
      case _ => Decision.Deny
