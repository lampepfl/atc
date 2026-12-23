package atc.agent

import atc.TextFiles
import atc.host.HostInteraction
import atc.lib.{TaskNotes, Todo, TodoStatus}
import atc.llm.{ImageInput, Msg, ToolCall, ToolResult}
import atc.platform.OwnerOnlyFiles
import atc.platform.PlatformPath./

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.nio.file.attribute.BasicFileAttributes
import java.security.MessageDigest
import java.time.{Duration, Instant, ZoneId}
import java.time.format.DateTimeFormatter
import java.util.{HexFormat, Locale}
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

/** Portable conversation state. Runtime capabilities, permissions and native provider payloads are excluded. */
private[atc] final case class SessionSnapshot(
  history: List[Msg],
  pendingNotes: List[String],
  userRequests: List[String],
  task: TaskNotes,
  todos: List[Todo],
  model: String,
  cwd: Option[String] = None,
  title: Option[String] = None,
  mode: Option[String] = None,
):
  def nonEmpty: Boolean =
    history.nonEmpty || pendingNotes.nonEmpty || userRequests.nonEmpty || task != TaskNotes() || todos.nonEmpty ||
      title.exists(_.nonEmpty)

private[atc] object SessionStore:
  private val MaxBytes = 8 * 1024 * 1024
  private val MaxJsonDepth = 32
  private val MaxPendingNotes = 200
  private val MaxTodos = 500
  private val MaxTodoChars = 2000
  private val DateFmt = DateTimeFormatter.ofPattern("yyyy-MM-dd", Locale.ROOT).nn
  private val FileStampFmt = DateTimeFormatter.ofPattern("yyyyMMdd-HHmmss", Locale.ROOT).nn

  /** Lightweight summary of a saved session file for `/resume` menus and previews. */
  final case class Summary(
    path: Path,
    savedAt: Instant,
    cwd: Option[String],
    model: String,
    messages: Int,
    goal: String,
    lastRequest: String,
    title: Option[String] = None,
  ):
    def preview: String =
      val raw = title.getOrElse(if goal.nonEmpty then goal else lastRequest)
      TextFiles.collapseWhitespace(raw)

  /** Strip one layer of matching outer quotes from a `/save` or `/resume` path argument. */
  def unquotePath(arg: String): String = TextFiles.unquote(arg)

  /** Human-readable file name for a bare `/save` (`session-20261201-230512.json`). */
  def timestampedName(now: Instant = Instant.now().nn, zone: ZoneId = ZoneId.systemDefault().nn): String =
    s"session-${FileStampFmt.format(now.atZone(zone))}.json"

  /** Compact relative age for `/resume` menus (`just now`, `5m ago`, `2h ago`, `3d ago`, or `yyyy-MM-dd`). */
  def formatRelativeAge(
    savedAt: Instant,
    now: Instant = Instant.now().nn,
    zone: ZoneId = ZoneId.systemDefault().nn,
  ): String =
    val seconds = Duration.between(savedAt, now).nn.getSeconds.max(0L)
    if seconds < 60 then "just now"
    else if seconds < 3600 then s"${seconds / 60}m ago"
    else if seconds < 86400 then s"${seconds / 3600}h ago"
    else if seconds < 14 * 86400 then s"${seconds / 86400}d ago"
    else DateFmt.format(savedAt.atZone(zone))

  /** List up to `limit` readable saved sessions in `sessionsDir`, newest first. Corrupt or
    * non-regular entries are skipped quietly so one bad file never breaks `/resume`. Stats
    * modification times and sorts descending first so only up to `limit` valid files are parsed. */
  def listSaved(sessionsDir: Path, limit: Int = 20): List[Summary] =
    if limit <= 0 || !Files.isDirectory(sessionsDir) then Nil
    else
      val dated =
        try
          Using.resource(Files.list(sessionsDir).nn): stream =>
            stream.iterator().nn.asScala
              .filter(p => p.getFileName.toString.endsWith(".json"))
              .flatMap: p =>
                try
                  val attrs = Files.readAttributes(p, classOf[BasicFileAttributes]).nn
                  Option.when(attrs.isRegularFile)(p -> attrs.lastModifiedTime().nn.toInstant.nn)
                catch case NonFatal(_) => None
              .toList
        catch case NonFatal(_) => Nil
      dated
        .sortBy(_._2)(using Ordering[Instant].reverse)
        .iterator
        .flatMap: (p, mtime) =>
          try
            val snap = read(p)
            Option.when(snap.nonEmpty)(Summary(
              path = p,
              savedAt = mtime,
              cwd = snap.cwd,
              model = snap.model,
              messages = snap.history.size,
              goal = snap.task.goal,
              lastRequest = snap.userRequests.lastOption.getOrElse(""),
              title = snap.title,
            ))
          catch case NonFatal(_) => None
        .take(limit)
        .toList

  /** Keep automatic saves outside the project and separate them by canonical working directory. */
  def autoSavePath(home: Path, cwd: Path): Path =
    val digest = MessageDigest.getInstance("SHA-256").nn.digest(cwd.toRealPath().nn.toString.getBytes(UTF_8))
    home / ".atc" / "sessions" / s"${HexFormat.of().nn.formatHex(digest)}.json"

  /** Publish a complete checkpoint. A failed write leaves the previous save available. */
  def checkpoint(path: Path, session: SessionSnapshot): Unit =
    val bytes = encodeWithinLimit(session)
    val target = path.toAbsolutePath.nn.normalize.nn
    Option(target.getParent).foreach(OwnerOnlyFiles.createDirectories)
    OwnerOnlyFiles.replace(target, bytes, keepPermissions = false)

  /** Save to a new file; throws `FileAlreadyExistsException` when `path` exists. */
  def write(path: Path, session: SessionSnapshot): Unit =
    val bytes = encodeWithinLimit(session)
    val target = path.toAbsolutePath.nn.normalize.nn
    Option(target.getParent).foreach(OwnerOnlyFiles.createDirectories)
    OwnerOnlyFiles.create(target, bytes)

  /** Refuses what [[read]] would refuse, so that a save never replaces one that can be resumed. */
  private def encodeWithinLimit(session: SessionSnapshot): Array[Byte] =
    validate(session)
    val bytes = encode(session).getBytes(UTF_8)
    if bytes.length > MaxBytes then throw IllegalArgumentException("Saved session exceeds the 8 MiB limit")
    bytes

  def read(path: Path): SessionSnapshot =
    // Refuse FIFOs, devices, and directories before opening so a crafted path cannot block forever.
    val attrs = Files.readAttributes(path, classOf[BasicFileAttributes]).nn
    if !attrs.isRegularFile then throw IllegalArgumentException(s"Saved session is not a regular file: $path")
    val bytes = Using.resource(Files.newInputStream(path).nn)(_.readNBytes(MaxBytes + 1).nn)
    if bytes.length > MaxBytes then throw IllegalArgumentException("Saved session exceeds the 8 MiB limit")
    decode(String(bytes, UTF_8))

  /** A neutral message as saved sessions and the compaction transcript write it, without
    * native replay payloads, raw image bytes, or the internal `needsReplan` flag.
    * Attached images are replaced by compact metadata placeholders so saved sessions
    * remain small and compaction transcripts never serialize base64 blobs. */
  private[agent] def messageJson(message: Msg): ujson.Obj =
    message match
      case Msg.User(text, images) =>
        ujson.Obj("role" -> "user", "text" -> ImageInput.withPlaceholders(text, images))
      case Msg.Continuation(text) => ujson.Obj("role" -> "continuation", "text" -> text)
      case Msg.Monitor(text) => ujson.Obj("role" -> "monitor", "text" -> text)
      case Msg.Assistant(text, calls, _) =>
        val entries = calls.map(call => ujson.Obj("id" -> call.id, "name" -> call.name, "arguments" -> call.arguments))
        ujson.Obj("role" -> "assistant", "text" -> text, "calls" -> ujson.Arr.from(entries))
      case Msg.ToolResults(results) =>
        val entries = results.map: result =>
          ujson.Obj(
            "id" -> result.callId,
            "output" -> ImageInput.withPlaceholders(result.output, result.images, "\n", "\n"),
            "error" -> result.isError,
          )
        ujson.Obj("role" -> "tools", "results" -> ujson.Arr.from(entries))

  private[atc] def encode(session: SessionSnapshot): String =
    def strings(values: List[String]): ujson.Arr = ujson.Arr.from(values)
    val obj = ujson.Obj(
      "version" -> 1,
      "model" -> session.model,
      "history" -> ujson.Arr.from(session.history.map(messageJson)),
      "pendingNotes" -> strings(session.pendingNotes),
      "userRequests" -> strings(session.userRequests),
      "task" -> ujson.Obj(
        "goal" -> session.task.goal,
        "constraints" -> strings(session.task.constraints),
        "completed" -> strings(session.task.completed),
        "remaining" -> strings(session.task.remaining)
      ),
      "todos" ->
        ujson.Arr.from(session.todos.map(todo => ujson.Obj("text" -> todo.text, "status" -> todo.status.toString))),
    )
    session.cwd.foreach(dir => obj("cwd") = dir)
    session.mode.foreach(mode => obj("mode") = mode)
    session.title.foreach(title => obj("title") = title)
    ujson.write(obj, indent = 2)

  /** Every batch of tool calls has distinct IDs and is answered by the next message, one
    * result per call. */
  private def requirePairedCalls(history: List[Msg]): Unit =
    val remaining = history.foldLeft(Set.empty[String]): (pending, message) =>
      message match
        case Msg.ToolResults(results) =>
          if results.map(_.callId).toSet != pending || results.size != pending.size || pending.isEmpty then
            throw IllegalArgumentException("The session has mismatched tool results")
          Set.empty
        case other =>
          if pending.nonEmpty then throw IllegalArgumentException("The session has unanswered tool calls")
          other match
            case Msg.Assistant(_, calls, _) =>
              val ids = calls.map(_.id).toSet
              if ids.size != calls.size then throw IllegalArgumentException("The session has duplicate tool call IDs")
              ids
            case _ => Set.empty
    if remaining.nonEmpty then throw IllegalArgumentException("The session has unanswered tool calls")

  private def validate(session: SessionSnapshot): Unit =
    requirePairedCalls(session.history)
    if HostInteraction.length(session.task) > HostInteraction.MaxTaskNotesChars then
      throw IllegalArgumentException(s"Saved task notes exceed ${HostInteraction.MaxTaskNotesChars} characters")
    val requests = session.userRequests
    if requests.size > Conversation.RecentRequests + 1 || requests.exists(_.length > Conversation.MaxRequestChars) then
      throw IllegalArgumentException("Saved user request history exceeds its limit")
    if session.pendingNotes.size > MaxPendingNotes then
      throw IllegalArgumentException(s"Saved pending notes exceed $MaxPendingNotes entries")
    if session.todos.size > MaxTodos || session.todos.exists(_.text.length > MaxTodoChars) then
      throw IllegalArgumentException(s"Saved TODOs exceed $MaxTodos items or $MaxTodoChars characters")

  private[atc] def decode(text: String): SessionSnapshot =
    TextFiles.checkJsonDepth(text, MaxJsonDepth, "Saved session JSON")
    val data = ujson.read(text)
    if data("version").num != 1 then throw IllegalArgumentException("Unsupported saved-session version")
    def strings(value: ujson.Value): List[String] = value.arr.toList.map(_.str)
    val history = data("history").arr.toList.map: value =>
      value("role").str match
        case "user" => Msg.User(value("text").str)
        case "continuation" => Msg.Continuation(value("text").str)
        case "monitor" => Msg.Monitor(value("text").str)
        case "assistant" =>
          val calls = value("calls").arr.toList.map(c => ToolCall(c("id").str, c("name").str, c("arguments").str))
          Msg.Assistant(value("text").str, calls, None)
        case "tools" =>
          val results = value("results").arr.toList.map(r => ToolResult(r("id").str, r("output").str, r("error").bool))
          Msg.ToolResults(results)
        case other => throw IllegalArgumentException(s"Unknown saved message role: $other")
    val task = data("task")
    val session = SessionSnapshot(
      history,
      strings(data("pendingNotes")),
      strings(data("userRequests")),
      TaskNotes(task("goal").str, strings(task("constraints")), strings(task("completed")), strings(task("remaining"))),
      data("todos").arr.toList.map(t => Todo(t("text").str, TodoStatus.valueOf(t("status").str))),
      data("model").str,
      data.obj.get("cwd").flatMap(_.strOpt).filter(_.nonEmpty),
      data.obj.get("title").flatMap(_.strOpt).map(_.trim).filter(_.nonEmpty),
      data.obj.get("mode").flatMap(_.strOpt),
    )
    validate(session)
    session
