package atc.agent

import atc.host.HostInteraction
import atc.lib.{TaskNotes, Todo, TodoStatus}
import atc.llm.{Msg, ToolCall, ToolResult}
import atc.platform.OwnerOnlyFiles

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
):
  def nonEmpty: Boolean =
    history.nonEmpty || pendingNotes.nonEmpty || userRequests.nonEmpty || task != TaskNotes() || todos.nonEmpty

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
  ):
    def preview: String =
      val raw = if goal.nonEmpty then goal else lastRequest
      raw.replaceAll("\\s+", " ").trim

  /** Strip one layer of matching outer quotes from a `/save` or `/resume` path argument. */
  def unquotePath(arg: String): String =
    val s = arg.trim
    if s.length >= 2 && ((s.head == '"' && s.last == '"') || (s.head == '\'' && s.last == '\'')) then
      s.drop(1).dropRight(1)
    else s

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
    * non-regular entries are skipped quietly so one bad file never breaks `/resume`. */
  def listSaved(sessionsDir: Path, limit: Int = 20): List[Summary] =
    if !Files.isDirectory(sessionsDir) then Nil
    else
      val files =
        try
          Using.resource(Files.list(sessionsDir).nn): stream =>
            stream.iterator().nn.asScala
              .filter(p => p.getFileName.toString.endsWith(".json") && Files.isRegularFile(p))
              .toList
        catch case NonFatal(_) => Nil
      files
        .flatMap: p =>
          try
            val mtime = Files.getLastModifiedTime(p).nn.toInstant.nn
            val snap = read(p)
            if !snap.nonEmpty then None
            else
              Some(Summary(
                path = p,
                savedAt = mtime,
                cwd = snap.cwd,
                model = snap.model,
                messages = snap.history.size,
                goal = snap.task.goal,
                lastRequest = snap.userRequests.lastOption.getOrElse(""),
              ))
          catch case NonFatal(_) => None
        .sortBy(_.savedAt)(using Ordering[Instant].reverse)
        .take(limit)

  /** Keep automatic saves outside the project and separate them by canonical working directory. */
  def autoSavePath(home: Path, cwd: Path): Path =
    val digest = MessageDigest.getInstance("SHA-256").nn.digest(cwd.toRealPath().nn.toString.getBytes(UTF_8))
    home.resolve(".atc/sessions").nn.resolve(s"${HexFormat.of().nn.formatHex(digest)}.json").nn

  /** Publish a complete checkpoint. A failed write leaves the previous save available. */
  def checkpoint(path: Path, session: SessionSnapshot): Unit =
    val target = path.toAbsolutePath.nn.normalize.nn
    Option(target.getParent).foreach(OwnerOnlyFiles.createDirectories)
    OwnerOnlyFiles.replace(target, encodeWithinLimit(session), keepPermissions = false)

  /** Save to a new file; throws `FileAlreadyExistsException` when `path` exists. */
  def write(path: Path, session: SessionSnapshot): Unit =
    val bytes = encodeWithinLimit(session)
    val target = path.toAbsolutePath.nn.normalize.nn
    Option(target.getParent).foreach(OwnerOnlyFiles.createDirectories)
    OwnerOnlyFiles.create(target, bytes)

  /** Refuses what [[read]] would refuse, so that a save never replaces one that can be resumed. */
  private def encodeWithinLimit(session: SessionSnapshot): Array[Byte] =
    requirePairedCalls(session.history)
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
    def withPlaceholders(text: String, images: List[atc.llm.ImageInput], sep: String): String =
      if images.isEmpty then text
      else List(text, images.map(_.placeholder).mkString("\n")).filter(_.nonEmpty).mkString(sep)
    message match
      case Msg.User(text, images) =>
        ujson.Obj("role" -> "user", "text" -> withPlaceholders(text, images, "\n\n"))
      case Msg.Continuation(text) => ujson.Obj("role" -> "continuation", "text" -> text)
      case Msg.Monitor(text) => ujson.Obj("role" -> "monitor", "text" -> text)
      case Msg.Assistant(text, calls, _) =>
        val entries = calls.map(call => ujson.Obj("id" -> call.id, "name" -> call.name, "arguments" -> call.arguments))
        ujson.Obj("role" -> "assistant", "text" -> text, "calls" -> ujson.Arr.from(entries))
      case Msg.ToolResults(results) =>
        val entries = results.map: result =>
          ujson.Obj(
            "id" -> result.callId,
            "output" -> withPlaceholders(result.output, result.images, "\n"),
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

  /** Reject deeply nested JSON before `ujson` parses or renders it (recursive AST formatting
    * otherwise overflows the JVM stack on crafted inputs). */
  private def checkJsonDepth(text: String, maxDepth: Int): Unit =
    var depth = 0
    var inString = false
    var escaped = false
    var i = 0
    while i < text.length do
      val c = text.charAt(i)
      if inString then
        if escaped then escaped = false
        else if c == '\\' then escaped = true
        else if c == '"' then inString = false
      else
        c match
          case '"' => inString = true
          case '{' | '[' =>
            depth += 1
            if depth > maxDepth then throw IllegalArgumentException("Saved session JSON is too deeply nested")
          case '}' | ']' => depth = (depth - 1).max(0)
          case _ => ()
      i += 1

  private[atc] def decode(text: String): SessionSnapshot =
    checkJsonDepth(text, MaxJsonDepth)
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
    requirePairedCalls(history)
    val task = data("task")
    val notes =
      TaskNotes(task("goal").str, strings(task("constraints")), strings(task("completed")), strings(task("remaining")))
    if HostInteraction.length(notes) > HostInteraction.MaxTaskNotesChars then
      throw IllegalArgumentException(s"Saved task notes exceed ${HostInteraction.MaxTaskNotesChars} characters")
    val requests = strings(data("userRequests"))
    if requests.size > Conversation.RecentRequests + 1 || requests.exists(_.length > Conversation.MaxRequestChars) then
      throw IllegalArgumentException("Saved user request history exceeds its limit")
    val pendingNotes = strings(data("pendingNotes"))
    if pendingNotes.size > MaxPendingNotes then
      throw IllegalArgumentException(s"Saved pending notes exceed $MaxPendingNotes entries")
    val todos = data("todos").arr.toList.map(t => Todo(t("text").str, TodoStatus.valueOf(t("status").str)))
    if todos.size > MaxTodos || todos.exists(_.text.length > MaxTodoChars) then
      throw IllegalArgumentException(s"Saved TODOs exceed $MaxTodos items or $MaxTodoChars characters")
    val cwd = data.obj.get("cwd").flatMap(_.strOpt).filter(_.nonEmpty)
    SessionSnapshot(
      history,
      pendingNotes,
      requests,
      notes,
      todos,
      data("model").str,
      cwd,
    )
