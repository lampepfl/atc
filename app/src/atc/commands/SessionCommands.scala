package atc.commands

import atc.{Debug, Models, SandboxRepl, SessionCore, TextFiles}
import atc.agent.{Agent, AgentMessages, InputPredictor, SessionSnapshot, SessionStore}
import atc.config.{ConfigEdits, ConfigValidation, ProjectTrust}
import atc.host.Host
import atc.perms.{Mode, Policy}
import atc.platform.PlatformPath
import atc.platform.PlatformPath./
import atc.ui.Format

import java.nio.file.{FileAlreadyExistsException, Files, Path}
import java.time.Instant
import scala.util.Try
import scala.util.control.NonFatal

/** Saving, resuming and compacting the conversation, and switching the sandbox mode. */
object SessionCommands:
  private val PreviewMaxChars = 48
  private[atc] val ResumeQuestion = "How would you like to start?"
  private[atc] val ResumeLabel = "Resume last session"
  private[atc] val ResumeOptions = List(ResumeLabel, "Start fresh")

  /** Report the project preference after restoring, since clients replace their timeline on resume. */
  private[atc] def startInteractive(
    path: => Path,
    cwd: Path,
    globalDir: Path,
    models: Models,
    restore: SessionSnapshot => Unit,
    warn: String => Unit,
    onSaved: String => Unit,
  )(ask: (SessionSnapshot, String) => Option[(String, Boolean)]): Unit =
    var remember = false
    val previous = startupSession(path, models.configuration.settings.startup, warn): saved =>
      ask(saved, "Don't ask again for this project") match
        case Some((answer, checked)) if ResumeOptions.contains(answer) =>
          remember = checked
          answer == ResumeLabel
        case _ => false
    previous.foreach(restore)
    if remember then
      val value = if previous.isDefined then "resume" else "fresh"
      try
        val target = ConfigEdits.saveProjectStartup(cwd, globalDir, value)(models.reload())
        val message = s"Saved startup preference to ${ConfigEdits.display(cwd, target)}."
        if models.configuration.settings.startup.equalsIgnoreCase(value) then onSaved(message)
        else if value == "resume" && ProjectTrust.pending(cwd, globalDir).isDefined then
          warn(s"$message Automatic resume requires project trust.")
        else warn(s"$message An explicit config overrides it.")
      catch case NonFatal(error) => warn(s"Could not save the startup preference: ${Debug.message(error)}")

  /** One-line summary of the saved session offered by the startup resume prompt. */
  def describeSaved(saved: SessionSnapshot, path: Path): String =
    val age = SessionStore.formatRelativeAge(Files.getLastModifiedTime(path).nn.toInstant.nn)
    val title = saved.title.fold("")(t => s"$t · ")
    val meta = s"${title}Saved $age · ${Format.plural(saved.history.size, "message")} · ${saved.model}"
    val snippet =
      if saved.task.goal.nonEmpty then s"Goal: ${saved.task.goal}"
      else saved.userRequests.lastOption.fold("")(text => s"Last request: $text")
    val detail = if snippet.isEmpty then meta else s"$meta — $snippet"
    TextFiles.truncateEllipsis(TextFiles.collapseWhitespace(detail), 200)

  /** Fresh startup skips the checkpoint entirely. Keep it available for a later manual resume. */
  private[atc] def startupSession(
    path: => Path,
    startup: String,
    warn: String => Unit,
  )(ask: SessionSnapshot => Boolean): Option[SessionSnapshot] =
    if startup.equalsIgnoreCase("fresh") then None
    else
      try
        val file = path
        Option.when(Files.exists(file))(SessionStore.read(file))
          .filter(_.nonEmpty)
          .filter(saved => startup.equalsIgnoreCase("resume") || ask(saved))
      catch
        case NonFatal(error) =>
          warn(s"Could not load the previous session: ${Debug.describe(error)}")
          Debug.trace(error)
          None

  /** Outcome of switching sandbox modes via `/mode`. */
  enum ModeResult:
    case Invalid(message: String)
    case Unchanged(message: String)
    case Changed(mode: Mode, message: String)
    case Failed

  /** UI-neutral classification of an [[Agent.CompactOutcome]]. */
  enum CompactNotice:
    case Success(message: String)
    case Info(message: String)
    case Warn(message: String)

  def describeCompact(outcome: Agent.CompactOutcome): CompactNotice = outcome match
    case Agent.CompactOutcome.Compacted(compacted, kept, before, after) =>
      CompactNotice.Success(AgentMessages.compactedInfo(compacted, kept, before, after))
    case Agent.CompactOutcome.NothingToCompact =>
      CompactNotice.Info("Nothing to compact: the conversation fits the retention budget; history unchanged.")
    case Agent.CompactOutcome.SummaryNotSmaller =>
      CompactNotice.Warn("The summary did not reduce context size; history unchanged.")

  /** Cycle (when `arg` is blank) or parse `arg` as a sandbox mode, restarting the REPL on change. */
  def switchMode(
    policy: Policy,
    sandbox: SandboxRepl,
    agent: Agent,
    predictor: InputPredictor,
    models: Models,
    arg: String,
  ): ModeResult =
    val target =
      if arg.trim.isEmpty then Right(policy.mode.next)
      else
        try Right(Mode.parse(arg))
        catch case e: IllegalArgumentException => Left(Debug.message(e))
    target match
      case Left(err) => ModeResult.Invalid(err)
      case Right(m) if m == policy.mode => ModeResult.Unchanged(s"mode: ${m.describe}")
      case Right(m) =>
        val previous = policy.mode
        policy.mode = m
        if SessionCore.restartRepl(sandbox, agent, predictor, s"the sandbox mode changed to ${m.label}") then
          models.useMode(m)
          ModeResult.Changed(m, s"mode -> ${m.describe} (fresh REPL)")
        else
          policy.mode = previous
          ModeResult.Failed

  /** Parent directory storing automatic and bare `/save` session files. */
  def sessionsDir(autoSaveFile: Path): Path =
    Option(autoSaveFile.toAbsolutePath.nn.normalize.nn.getParent).getOrElse(PlatformPath.userHome / ".atc" / "sessions")

  /** Next unused timestamped save file beside `autoSaveFile`. */
  def nextAutoSaveSibling(autoSaveFile: Path): Path =
    val dir = sessionsDir(autoSaveFile)
    val base = SessionStore.timestampedName()
    val stem = base.stripSuffix(".json")
    val first = dir / base
    if !Files.exists(first) then first
    else Iterator.from(2).map(n => dir / s"$stem-$n.json").find(!Files.exists(_)).get

  /** Resolve a user-supplied `/save` or `/resume` path against `cwd`. */
  def sessionPath(cwd: Path, value: String): Path =
    val path = PlatformPath.parse(value)
    (if path.isAbsolute then path else cwd / path).normalize.nn

  /** Capture the current session snapshot tagged with the display form of `cwd`. */
  def currentSnapshot(agent: Agent, cwd: Path, title: Option[String]): SessionSnapshot =
    agent.snapshot.copy(cwd = Some(PlatformPath.display(cwd)), title = title)

  /** Checkpoint `agent`'s non-empty session to `autoSaveFile`, reporting failures via `onError`. */
  def checkpoint(autoSaveFile: Path, agent: Agent, cwd: Path, onError: String => Unit, title: Option[String]): Boolean =
    val saved = currentSnapshot(agent, cwd, title)
    if !saved.nonEmpty then false
    else
      try
        SessionStore.checkpoint(autoSaveFile, saved)
        true
      catch
        case NonFatal(error) =>
          onError(s"Could not save the session: ${Debug.describe(error)}")
          Debug.trace(error)
          false

  /** Write a new session snapshot to `arg` (or a timestamped sibling when blank). */
  def save(autoSaveFile: Path, cwd: Path, agent: Agent, arg: String, title: Option[String]): Either[String, String] =
    try
      val cleaned = SessionStore.unquotePath(arg)
      val path = if cleaned.isEmpty then nextAutoSaveSibling(autoSaveFile) else sessionPath(cwd, cleaned)
      try
        SessionStore.write(path, currentSnapshot(agent, cwd, title))
        Right(s"Saved conversation to ${PlatformPath.display(path)}")
      catch
        case _: FileAlreadyExistsException =>
          Left(s"Save file already exists: ${PlatformPath.display(path)}. Choose another filename.")
    catch
      case NonFatal(e) =>
        Debug.trace(e)
        Left(s"Could not save session: ${Debug.message(e)}")

  /** Saved sessions in `autoSaveFile`'s directory, with this directory's auto-save first. */
  def listOrdered(autoSaveFile: Path): List[(SessionStore.Summary, Boolean)] =
    val current = autoSaveFile.toAbsolutePath.nn.normalize.nn
    SessionStore.listSaved(sessionsDir(current), first = Some(current)).map(s => s -> (s.path == current))

  /** Restore `saved` into `host` and `agent` (after `startOver()`), returning an optional
    * model-difference notice and the confirmation message. */
  def restoreInto(saved: SessionSnapshot, models: Models, agent: Agent, host: Host): (Option[String], String) =
    host.restoreTaskState(saved.task, saved.todos)
    agent.restore(saved)
    val modelHint = Option.when(saved.model != agent.model.ref):
      val hint =
        if Try(models.catalog.find(saved.model)).isSuccess then s" Run /model ${saved.model} to switch back."
        else ""
      s"Using ${agent.model.ref}; the saved session used ${saved.model}.$hint"
    val msg =
      s"Resumed ${Format.plural(saved.history.size, "message")} with fresh permissions and REPL state. No tool calls were replayed."
    (modelHint, msg)

  /** One picker row for `/resume`: location tag, relative age, message count, model, and snippet. */
  private[atc] def formatEntry(
    summary: SessionStore.Summary,
    isCurrentDirectory: Boolean,
    now: Instant = Instant.now().nn,
  ): String =
    val age = SessionStore.formatRelativeAge(summary.savedAt, now)
    val where =
      if isCurrentDirectory then "[this directory] "
      else summary.cwd.map(shortDir).filter(_.nonEmpty).map(d => s"[$d] ").getOrElse("")
    val raw = summary.preview
    val preview =
      if raw.isEmpty then "(no request)"
      else TextFiles.truncateEllipsis(raw, PreviewMaxChars)
    s"$where$age · ${Format.plural(summary.messages, "msg")} · ${summary.model} · $preview"

  /** Parse the argument to `/auto-reject [sec|off]`: empty toggles between off and `0`
    * (immediate), `on` sets `0`, `off` disables, and an integer in
    * [[ConfigValidation.AutoRejectSeconds]] sets the delay in seconds. */
  private[atc] def parseAutoRejectArg(arg: String, current: Option[Int]): Either[String, Option[Int]] =
    val range = ConfigValidation.AutoRejectSeconds
    arg.trim.toLowerCase(java.util.Locale.ROOT) match
      case "" => Right(if current.isDefined then None else Some(0))
      case "on" => Right(Some(0))
      case "off" => Right(None)
      case s =>
        s.toIntOption match
          case Some(n) if range.contains(n) => Right(Some(n))
          case Some(n) => Left(s"auto-reject seconds must be from ${range.start} to ${range.end} (was $n)")
          case None => Left(s"Usage: /auto-reject [sec|off] (0 = immediate, 1..${range.end} = seconds)")

  private def shortDir(displayPath: String): String =
    val trimmed = displayPath.stripSuffix("/").stripSuffix("\\")
    val slash = math.max(trimmed.lastIndexOf('/'), trimmed.lastIndexOf('\\'))
    if slash >= 0 && slash + 1 < trimmed.length then trimmed.substring(slash + 1) else trimmed
