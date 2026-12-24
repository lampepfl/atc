package atc.commands

import atc.{App, Debug, Models, SandboxRepl, SessionCore, TextFiles}
import atc.agent.{Agent, AgentMessages, InputPredictor, ScalaToolRunner, SessionSnapshot, SessionStore}
import atc.config.{Config, ConfigEdits, ProjectTrust}
import atc.host.Host
import atc.llm.CancelledException
import atc.checkpoint.{Checkpoints, Isolation, RevertReport}
import atc.confine.SandboxPlan
import atc.perms.{Access, Mode, Policy}
import atc.platform.{Platform, PlatformPath}
import atc.platform.PlatformPath./
import atc.ui.Format

import java.nio.file.{FileAlreadyExistsException, Files, Path}
import java.time.Instant
import scala.util.Try
import scala.util.control.NonFatal

/** The conversation and its REPL: starting over, compacting, saving and
  * resuming, `/run` and `/mode`, which needs a new REPL. */
final class SessionCommands(app: App):
  import app.{agent, cwd, host, policy, predictor, sandbox, tui}

  /** Where the conversation is kept between runs in this directory. */
  private lazy val autoSaveFile = SessionStore.autoSavePath(PlatformPath.userHome, app.sessionRoot)

  /** Clear the conversation, task state, output history and session grants; keep the models and mode. */
  private def startOver(): Boolean =
    SessionCore.startOver(
      predictor,
      sandbox,
      agent,
      host,
      policy,
      afterReset = () =>
        app.checkpoints.foreach(_.clear())
        tui.resetTodos()
        tui.clearOutputHistory()
        app.resetMonitorsHeld()
        app.clearStagedImages(),
    )

  /** `/new`: also clears the window, so the new session starts on an empty screen. */
  def newSession(): Unit =
    if startOver() then
      // The next start must not offer the conversation the user just discarded.
      try Files.deleteIfExists(autoSaveFile)
      catch case NonFatal(error) => Debug.trace(error)
      tui.nameTab("")
      app.updateStatus()
      tui.clearScreen()
      tui.success("new session: conversation, task notes and session grants cleared")

  /** `/reset`. */
  def reset(): Unit =
    if SessionCore.restartRepl(sandbox, agent, predictor, "you asked for /reset") then
      tui.success("REPL cleared; starts with the next tool call")

  /** Return input queued during an interrupted command to the next prompt instead of auto-sending it. */
  private def restoreQueuedInput(): Unit =
    val queued = agent.takeQueuedInput()
    if queued.nonEmpty then tui.draft(queued.mkString("\n"))

  /** `/compact`. */
  def compact(instructions: String): Unit =
    predictor.invalidate()
    tui.beginTurn()
    var finished = false
    try
      SessionCommands.describeCompact(agent.compact(instructions, () => tui.isInterrupted)) match
        case SessionCommands.CompactNotice.Success(msg) => tui.success(msg)
        case SessionCommands.CompactNotice.Info(msg) => tui.info(msg)
        case SessionCommands.CompactNotice.Warn(msg) => tui.warn(msg)
      finished = true
    catch
      case _: CancelledException =>
        restoreQueuedInput()
        tui.info("Compaction cancelled; history unchanged.")
    finally
      tui.endTurn()
      app.updateStatus()
      if finished && !app.hasPendingInput then predictor.start()

  /** `/undo`: revert the file changes of the last recorded turn, or only the given
    * paths of it. The agent hears what was reverted, since its view of those files
    * is now out of date. */
  def undo(arg: String): Unit =
    app.checkpoints match
      case None => tui.info("Checkpoints are off: the \"checkpoints\" setting is false.")
      case Some(checkpoints) =>
        predictor.invalidate()
        checkpoints.undo(SessionCommands.splitPaths(arg)) match
          case Left(message) => tui.info(message)
          case Right(done) =>
            report(
              done,
              List(
                "Restored" -> "Restored",
                "Deleted" -> "Deleted",
                "Reverted, keeping your later edits in" -> "Reverted, keeping the user's later edits in"
              ),
              "The files already match their earlier state.",
              agent.noteFilesReverted
            )

  /** `/mode`: choose the sandbox mode from a menu (no argument), cycle it (`next`, which
    * Shift-Tab sends) or set the named one. A new REPL starts with only that mode's
    * capabilities; its definitions are gone, the conversation stays. */
  def switchMode(arg: String): Unit =
    val target = arg.trim match
      case "" => chooseMode()
      case "next" if app.isolatedFrom.isDefined =>
        tui.info("Shift-Tab stays in isolate mode; /mode leaves it.")
        None
      case "next" => Some(policy.mode.next)
      case named =>
        try Some(Mode.parse(named))
        catch
          case e: IllegalArgumentException =>
            tui.error(Debug.message(e))
            None
    target.foreach: m =>
      if m == policy.mode then tui.info(s"mode: ${m.describe}")
      else if m == Mode.Isolate then
        // The session moves to the project's copy; Main starts it there with this conversation.
        val entered =
          try Some(app.isolatedArgs())
          catch
            case e: IllegalStateException =>
              tui.error(Debug.message(e))
              None
        entered.foreach(move)
      else if app.isolatedFrom.isDefined then leaveIsolation(m)
      else
        SessionCommands.switchMode(policy, sandbox, agent, predictor, app.models, m.label) match
          case SessionCommands.ModeResult.Invalid(err) => tui.error(err)
          case SessionCommands.ModeResult.Unchanged(msg) => tui.info(msg)
          case SessionCommands.ModeResult.Changed(_, msg) =>
            app.updateStatus()
            tui.success(msg)
          case SessionCommands.ModeResult.Failed => ()

  /** The mode the user picks from a menu opening on the current one; `None` when they leave it. */
  private def chooseMode(): Option[Mode] =
    val modes = List(Mode.Isolate, Mode.ReadOnly, Mode.Local, Mode.Full)
    val width = modes.map(_.label.length).max
    val rows = modes.map(m => s"${m.label.padTo(width, ' ')}  ${m.description}")
    val chosen =
      tui.chooseIndex("Choose the sandbox mode", rows, modes.indexOf(policy.mode)).flatMap(modes.lift)
    if chosen.isEmpty then
      tui.info(s"mode: ${policy.mode.describe}" +
        (if tui.menusAvailable then "" else s" (/mode ${modes.map(_.label).mkString("|")})"))
    chosen

  /** `/auto`: switch (no argument), or turn on or off, the rejection of every
    * permission request without asking. The REPL and its capabilities stay. */
  def switchAuto(arg: String): Unit =
    val target = arg.trim.toLowerCase(java.util.Locale.ROOT) match
      case "" => Some(!policy.auto)
      case "on" => Some(true)
      case "off" => Some(false)
      case _ =>
        tui.error("Usage: /auto [on|off]")
        None
    target.foreach: on =>
      if on != policy.auto then
        predictor.invalidate()
        policy.auto = on
        agent.noteAutoSwitched(on)
        app.updateStatus()
      tui.success(
        if on then "auto on: permission requests are rejected without asking"
        else "auto off: permission requests are asked again"
      )

  /** Leave isolate mode for `mode`, first offering to apply or drop what the copy changed. When
    * the copy cannot be compared with the project, its changes stay in it. */
  private def leaveIsolation(mode: Mode): Unit =
    val project = app.isolatedFrom.get
    val preview =
      try app.isolation.map(listChanges)
      catch
        case NonFatal(e) =>
          tui.warn(s"Could not compare the copy with the project, so its changes stay there: ${Debug.message(e)}")
          None
    val waiting = preview.fold(Nil)(_.changes)
    val (applyIt, keep, drop) = (s"Apply them and switch to ${mode.label}", "Keep them in the copy", "Discard them")
    val choice =
      if waiting.isEmpty then Some(keep)
      else
        tui.choose(
          s"The copy differs from the project in ${if waiting.size == 1 then "1 file" else s"${waiting.size} files"}.",
          List(applyIt, keep, drop, "Stay here")
        )
    val go = choice match
      case Some(`applyIt`) =>
        for isolation <- app.isolation; shown <- preview do applyNow(isolation, shown)
        true
      case Some(`drop`) => discardIsolated(); true
      case Some(`keep`) => true
      case _ => false
    if go then
      app.isolation.foreach(_.release())
      move(app.argsLeaving(project, mode))

  /** Move the session with `args`, carrying the conversation. It is saved first, in case the
    * session there ends before taking it (a quit at the copy's trust prompt). */
  private def move(args: atc.Cli.Args): Nothing =
    val saved = SessionCommands.currentSnapshot(agent, app.sessionRoot, tui.customTitle)
    if saved.nonEmpty then
      try SessionStore.checkpoint(autoSaveFile, saved)
      catch case NonFatal(error) => Debug.trace(error)
    throw App.Restart(args, Some(saved))

  /** `/apply`: show what the copy would write into the project, and write it once the user agrees. */
  def applyIsolated(): Unit =
    app.isolation match
      case None => tui.info("/apply works in isolate mode (/mode isolate).")
      case Some(isolation) =>
        val preview = listChanges(isolation)
        val count = preview.changes.size
        if count == 0 then tui.info("The project already holds the copy's changes.")
        else if tui.confirm(s"Write ${if count == 1 then "this change" else s"these $count changes"} into the project?")
        then applyNow(isolation, preview)
        else tui.info("Nothing applied; the changes stay in the copy.")

  /** Print the changes the project does not hold yet, marking those that meet the user's own
    * edits, those the project config keeps read-only, and links and files that editors or
    * shells act on, and return them with the state of the copy they come from. */
  private def listChanges(isolation: Isolation): Isolation.Preview =
    val preview = isolation.preview
    val copy = app.isolatedRoots.map(_._2)
    for (change, changedThere) <- preview.changes do
      val notes = List(
        Option.when(changedThere)("you changed it too: merged if clean"),
        copy.filter(root => policy.ceiling(root.resolve(PlatformPath.native(change.path)).nn) != Access.Write)
          .map(_ => "read-only in your config"),
        Option.when(change.after.exists(_.mode == "120000"))("symbolic link"),
        Option.when(SandboxPlan.ProjectProtected.exists(Platform.samePathName(_, change.path.takeWhile(_ != '/'))))(
          "editors or shells act on it"
        ),
      ).flatten
      tui.println(s"  ${Checkpoints.describe(change)}${notes.map(n => s" [$n]").mkString}")
    if preview.changes.nonEmpty then tui.info("Files git ignores, nested repositories and submodules stay in the copy.")
    preview

  /** Write the changes `preview` showed, as the copy was then. */
  private def applyNow(isolation: Isolation, preview: Isolation.Preview): Unit =
    report(
      isolation.apply(preview),
      List(
        "Applied" -> "Applied",
        "Deleted" -> "Deleted",
        "Merged with your edits in" -> "Merged with the user's edits in"
      ),
      "The copy's changes are already in the project.",
      agent.noteIsolationApplied
    )

  /** `/discard`: put the copy back to the project's state. */
  def discardIsolated(): Unit =
    app.isolation match
      case None => tui.info("/discard works in isolate mode (/mode isolate).")
      case Some(isolation) =>
        report(
          isolation.discard(),
          List("Restored" -> "Restored", "Deleted" -> "Deleted", "Merged in" -> "Merged in"),
          "The copy has no changes.",
          agent.noteIsolationDiscarded
        )

  /** Show what an undo, apply or discard did, and tell the agent. `labels` name the restored,
    * deleted and merged paths, as the user reads them and as the agent does. */
  private def report(done: RevertReport, labels: List[(String, String)], nothing: String, note: String => Unit)
    : Unit =
    val groups = labels.zip(List(done.restored, done.deleted, done.merged)).filter(_._2.nonEmpty)
    groups.foreach((label, paths) => tui.success(s"${label._1}: ${paths.mkString(", ")}"))
    done.conflicts.foreach((path, reason) => tui.warn(s"Left unchanged: $path ($reason)"))
    if groups.isEmpty && done.conflicts.isEmpty then tui.info(nothing)
    else
      note(
        (groups.map((label, paths) => s"${label._2}: ${paths.mkString(", ")}.") ++
          done.conflicts.map((path, reason) => s"Left unchanged: $path ($reason).")).mkString(" ")
      )

  /** Continue a conversation carried over from the session this one replaced. */
  def resumeFrom(saved: SessionSnapshot): Unit = restore(saved, withMode = false)

  /** `/run`: the user runs Scala in the sandbox with the same API, givens and
    * permissions as the agent. It is shown as a code block like an agent tool
    * call, with the same keys (Ctrl-C interrupts, Ctrl-O expands). The code is
    * the rest of the line (Enter continues it while brackets are open, see
    * `Continuation`; a pasted block keeps its newlines), or else a block typed
    * next that an empty line submits. The REPL is shared, so the agent is told
    * on its next turn what was run and what came of it. */
  def run(arg: String): Unit =
    // `/run` mutates the persistent REPL and queues a note that is not part of
    // history until the next real user turn. A prediction made before it is stale.
    predictor.invalidate()
    val code = if arg.nonEmpty then arg else readCode()
    if code.trim.nonEmpty then
      tui.beginTurn()
      try
        // The session first: starting it reports progress of its own, and when it fails the
        // code block would otherwise stay open without its closing verdict line.
        val s = sandbox.ensure()
        tui.toolStart(code, "/run", inlineOutput = true)
        val (result, decisions) = ScalaToolRunner.evaluate(s, policy, tui, code, Map.empty, () => tui.isInterrupted)
        agent.noteUserRan(code, result, decisions)
        if tui.isInterrupted then restoreQueuedInput()
      catch
        case _: CancelledException =>
          restoreQueuedInput()
          tui.info("Cancelled.")
        case NonFatal(e) =>
          tui.error(Debug.describe(e))
          Debug.trace(e)
      finally tui.endTurn()

  /** The block of code typed after a bare `/run`; empty when cancelled (Ctrl-C, Ctrl-D). */
  private def readCode(): String =
    tui.info("Scala code; Enter on an empty line runs it, Ctrl-C cancels")
    tui.suggest(None) // no ghost text while typing code
    tui.readBlock(app.prompt).getOrElse("")

  /** `/save`. A bare `/save` writes beside the automatic saves, outside the project, where a
    * transcript cannot be committed with the repository or follow a symlink the repository planted. */
  def save(arg: String): Unit =
    SessionCommands.save(autoSaveFile, cwd, agent, arg, tui.customTitle) match
      case Right(msg) => tui.success(msg)
      case Left(err) => tui.error(err)

  /** `/resume`. With no argument in an interactive terminal, opens a picker over recent saved
    * sessions in `~/.atc/sessions/` (with this directory's auto-save listed first). */
  def resume(arg: String): Unit =
    val cleaned = SessionStore.unquotePath(arg)
    if cleaned.nonEmpty then restore(SessionStore.read(SessionCommands.sessionPath(cwd, cleaned)))
    else if !tui.menusAvailable then
      if !Files.exists(autoSaveFile) then tui.info("No saved session for this directory.")
      else restore(SessionStore.read(autoSaveFile))
    else
      val ordered = SessionCommands.listOrdered(autoSaveFile)
      if ordered.isEmpty then tui.info("No saved sessions found.")
      else
        val now = Instant.now().nn
        val labels = ordered.map((summary, isHere) => SessionCommands.formatEntry(summary, isHere, now))
        tui.chooseIndex("Resume a saved session", labels).flatMap(ordered.lift).foreach: (selected, _) =>
          restore(SessionStore.read(selected.path))

  /** Apply this directory's startup preference before warming the REPL. */
  def offerResume(): Unit =
    SessionCommands.startInteractive(
      autoSaveFile,
      cwd,
      Config.globalDir,
      app.models,
      saved => restore(saved),
      tui.warn,
      tui.success
    ): (saved, rememberLabel) =>
      val age = SessionStore.formatRelativeAge(Files.getLastModifiedTime(autoSaveFile).nn.toInstant.nn)
      val title = saved.title.fold("")(t => s"$t · ")
      val meta = s"${title}Saved $age · ${Format.plural(saved.history.size, "message")} · ${saved.model}"
      val snippet =
        if saved.task.goal.nonEmpty then s"Goal: ${saved.task.goal}"
        else saved.userRequests.lastOption.fold("")(text => s"Last request: $text")
      tui.preview(if snippet.isEmpty then meta else s"$meta — $snippet")
      tui.chooseWithToggle(SessionCommands.ResumeQuestion, SessionCommands.ResumeOptions, rememberLabel)

  /** After a turn: keep the conversation for [[offerResume]]. An empty conversation
    * leaves the previous save in place. True when the conversation was written. */
  def checkpoint(): Boolean =
    SessionCommands.checkpoint(autoSaveFile, agent, app.sessionRoot, tui.error, tui.customTitle)

  /** At the end: save once more and say where the conversation is kept. */
  def saveOnExit(): Unit =
    if checkpoint() then tui.info("Session saved. Start ATC in this directory to resume.")

  /** Continue `saved`, in the mode it was in when `withMode` (unless the command line named a
    * mode). A mode the REPL takes in place is set before the fresh REPL starts; entering or
    * leaving isolate mode moves the session once the conversation is restored. */
  private def restore(saved: SessionSnapshot, withMode: Boolean = true): Unit =
    // A saved session may predate a tighter startup policy.
    val savedMode = Option.when(withMode && app.cliMode.isEmpty)(saved.mode).flatten
      .flatMap(label => scala.util.Try(Mode.parse(label)).toOption)
      .map(mode => app.config.mode.map(Mode.parse).fold(mode)(mode.min))
      .filter(_ != policy.mode)
    val inPlace = savedMode.filter(m => m != Mode.Isolate && app.isolatedFrom.isEmpty)
    val previous = policy.mode
    inPlace.foreach(m => policy.mode = m)
    if startOver() then
      val (modelHint, successMsg) = SessionCommands.restoreInto(saved, app.models, agent, host)
      tui.nameTab(saved.title.getOrElse(""))
      tui.showHistory(saved.history)
      StatusCommands.formatTask(saved.task, saved.todos.size, includeTodosHint = false).foreach(tui.println)
      if saved.todos.nonEmpty then tui.showTodosNow(saved.todos)
      app.updateStatus()
      modelHint.foreach(tui.info)
      tui.success(successMsg)
      inPlace.foreach: m =>
        app.models.useMode(m)
        tui.info(s"mode -> ${m.describe}, as in the saved session")
      savedMode.filterNot(inPlace.contains).foreach(m => switchMode(m.label))
    else policy.mode = previous

object SessionCommands:
  private val PreviewMaxChars = 48
  private[atc] val ResumeQuestion = "How would you like to start?"
  private[atc] val ResumeLabel = "Resume last session"
  private[atc] val ResumeOptions = List(ResumeLabel, "Start fresh")

  /** Report the project preference after restoring, since the IDE replaces its timeline on resume. */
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
      case Right(Mode.Isolate) => ModeResult.Invalid("Use the terminal for isolate mode and /apply.")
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
    val sessions = SessionStore.listSaved(sessionsDir(autoSaveFile))
    val (forHere, others) = sessions.partition(s => Config.samePath(s.path, autoSaveFile))
    forHere.map(_ -> true) ++ others.map(_ -> false)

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
  private[commands] def formatEntry(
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

  private def shortDir(displayPath: String): String =
    val trimmed = displayPath.stripSuffix("/").stripSuffix("\\")
    val slash = math.max(trimmed.lastIndexOf('/'), trimmed.lastIndexOf('\\'))
    if slash >= 0 && slash + 1 < trimmed.length then trimmed.substring(slash + 1) else trimmed

  /** Split path arguments for `/undo`, honoring single and double quotes so filenames with
    * spaces can be named individually. */
  private[atc] def splitPaths(arg: String): List[String] =
    val out = List.newBuilder[String]
    val cur = StringBuilder()
    var quote: Char = 0
    var inToken = false
    for ch <- arg do
      if quote != 0 then
        if ch == quote then quote = 0
        else cur.append(ch)
      else if ch == '"' || ch == '\'' then
        quote = ch
        inToken = true
      else if ch.isWhitespace then
        if inToken then
          out += cur.toString
          cur.clear()
          inToken = false
      else
        cur.append(ch)
        inToken = true
    if inToken then out += cur.toString
    out.result().filter(_.nonEmpty)
