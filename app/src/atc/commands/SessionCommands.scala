package atc.commands

import atc.{App, Debug, TextFiles}
import atc.agent.{Agent, AgentMessages, ScalaToolRunner, SessionSnapshot, SessionStore}
import atc.config.Config
import atc.llm.CancelledException
import atc.perms.Mode
import atc.platform.PlatformPath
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
  private lazy val autoSaveFile = SessionStore.autoSavePath(PlatformPath.userHome, cwd)

  /** Clear the conversation, task state, output history and session grants; keep the models and mode. */
  private def startOver(): Boolean =
    predictor.invalidate()
    val replaced = sandbox.replace("could not clear the sandbox")
    if replaced then
      agent.clear()
      host.clearTodos()
      tui.resetTodos()
      tui.clearOutputHistory()
      policy.resetSession()
      app.resetMonitorsHeld()
      app.clearStagedImages()
    replaced

  /** Replace the REPL; the conversation is kept. `reason` tells the agent why
    * its REPL definitions are gone. */
  private def restartRepl(reason: String): Boolean =
    val ok = sandbox.replace("could not restart the sandbox")
    if ok then
      agent.noteSandboxRestarted(reason)
      // The restart notice is pending, not in history yet; any prediction now
      // would still assume that old REPL definitions exist.
      predictor.invalidate()
    ok

  /** `/new`: also clears the window, so the new session starts on an empty screen. */
  def newSession(): Unit =
    if startOver() then
      // The next start must not offer the conversation the user just discarded.
      try Files.deleteIfExists(autoSaveFile)
      catch case NonFatal(error) => Debug.trace(error)
      app.updateStatus()
      tui.clearScreen()
      tui.success("new session: conversation, task notes and session grants cleared")

  /** `/reset`. */
  def reset(): Unit =
    if restartRepl("you asked for /reset") then tui.success("REPL cleared; starts with the next tool call")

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
      agent.compact(instructions, () => tui.isInterrupted) match
        case Agent.CompactOutcome.Compacted(compacted, kept, before, after) =>
          tui.success(AgentMessages.compactedInfo(compacted, kept, before, after))
        case Agent.CompactOutcome.NothingToCompact =>
          tui.info("Nothing to compact: the conversation fits the retention budget; history unchanged.")
        case Agent.CompactOutcome.SummaryNotSmaller =>
          tui.warn("The summary was no smaller than the history it would replace; history unchanged.")
      finished = true
    catch
      case _: CancelledException =>
        restoreQueuedInput()
        tui.info("Compaction cancelled; history unchanged.")
    finally
      tui.endTurn()
      app.updateStatus()
      if finished && !app.hasPendingInput then predictor.start()

  /** `/mode`: cycle (no argument) or set the sandbox mode. A new REPL starts
    * with only that mode's capabilities; its definitions are gone, the
    * conversation stays. */
  def switchMode(arg: String): Unit =
    val target =
      if arg.isEmpty then Some(policy.mode.next)
      else
        try Some(Mode.parse(arg))
        catch
          case e: IllegalArgumentException =>
            tui.error(Debug.message(e))
            None
    target.foreach: m =>
      if m == policy.mode then tui.info(s"mode: ${m.describe}")
      else
        val previous = policy.mode
        policy.mode = m
        if restartRepl(s"the sandbox mode changed to ${m.label}") then
          app.models.useMode(m)
          app.updateStatus()
          tui.success(s"mode -> ${m.describe} (fresh REPL)")
        else policy.mode = previous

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

  private def currentSnapshot: SessionSnapshot =
    agent.snapshot.copy(cwd = Some(PlatformPath.display(cwd)))

  private def nextAutoSaveSibling(): Path =
    val dir = autoSaveFile.getParent.nn
    val base = SessionStore.timestampedName()
    val stem = base.stripSuffix(".json")
    val first = dir.resolve(base).nn
    if !Files.exists(first) then first
    else
      Iterator.from(2).map(n => dir.resolve(s"$stem-$n.json").nn).find(!Files.exists(_)).get

  /** `/save`. A bare `/save` writes beside the automatic saves, outside the project, where a
    * transcript cannot be committed with the repository or follow a symlink the repository planted. */
  def save(arg: String): Unit =
    val cleaned = SessionStore.unquotePath(arg)
    val path = if cleaned.isEmpty then nextAutoSaveSibling() else sessionPath(cleaned)
    try
      SessionStore.write(path, currentSnapshot)
      tui.success(s"Saved conversation to ${PlatformPath.display(path)}")
    catch
      case _: FileAlreadyExistsException =>
        tui.error(s"Save file already exists: ${PlatformPath.display(path)}. Choose another filename.")

  /** `/resume`. With no argument in an interactive terminal, opens a picker over recent saved
    * sessions in `~/.atc/sessions/` (with this directory's auto-save listed first). */
  def resume(arg: String): Unit =
    val cleaned = SessionStore.unquotePath(arg)
    if cleaned.nonEmpty then restore(SessionStore.read(sessionPath(cleaned)))
    else if !tui.menusAvailable then
      if !Files.exists(autoSaveFile) then tui.info("No saved session for this directory.")
      else restore(SessionStore.read(autoSaveFile))
    else
      val sessions = SessionStore.listSaved(autoSaveFile.getParent.nn)
      if sessions.isEmpty then tui.info("No saved sessions found.")
      else
        val (forHere, others) = sessions.partition(s => Config.samePath(s.path, autoSaveFile))
        val ordered = forHere ++ others
        val now = Instant.now().nn
        val labels = ordered.map(s => SessionCommands.formatEntry(s, Config.samePath(s.path, autoSaveFile), now))
        tui.chooseIndex("Resume a saved session", labels).flatMap(ordered.lift).foreach: selected =>
          restore(SessionStore.read(selected.path))

  private def sessionPath(value: String): Path =
    val path = PlatformPath.parse(value)
    (if path.isAbsolute then path else cwd.resolve(path).nn).normalize.nn

  /** At the start: offer to continue the conversation saved in this directory. */
  def offerResume(): Unit =
    try
      if Files.exists(autoSaveFile) then
        val saved = SessionStore.read(autoSaveFile)
        if saved.nonEmpty then
          val age = SessionStore.formatRelativeAge(Files.getLastModifiedTime(autoSaveFile).nn.toInstant.nn)
          val meta = s"Saved $age · ${Format.plural(saved.history.size, "message")} · ${saved.model}"
          val snippet =
            if saved.task.goal.nonEmpty then s"Goal: ${saved.task.goal}"
            else saved.userRequests.lastOption.fold("")(text => s"Last request: $text")
          tui.preview(if snippet.isEmpty then meta else s"$meta — $snippet")
          tui.choose(
            "Continue your last session in this directory?",
            List("Resume last session", "Start a new session")
          ) match
            case Some("Resume last session") => restore(saved)
            case _ => ()
    catch
      case NonFatal(error) =>
        tui.warn(s"Could not load the previous session: ${Debug.describe(error)}")
        Debug.trace(error)

  /** After a turn: keep the conversation for [[offerResume]]. An empty conversation
    * leaves the previous save in place. True when the conversation was written. */
  def checkpoint(): Boolean =
    val saved = currentSnapshot
    if !saved.nonEmpty then false
    else
      try
        SessionStore.checkpoint(autoSaveFile, saved)
        true
      catch
        case NonFatal(error) =>
          tui.error(s"Could not save the session: ${Debug.describe(error)}")
          Debug.trace(error)
          false

  /** At the end: save once more and say where the conversation is kept. */
  def saveOnExit(): Unit =
    if checkpoint() then tui.info("Session saved. Start ATC in this directory to resume.")

  private def restore(saved: SessionSnapshot): Unit =
    if startOver() then
      host.restoreTaskState(saved.task, saved.todos)
      tui.resetTodos(saved.todos)
      agent.restore(saved)
      app.updateStatus()
      if saved.model != agent.model.ref then
        val hint =
          if Try(app.models.catalog.find(saved.model)).isSuccess then s" Run /model ${saved.model} to switch back."
          else ""
        tui.info(s"Using ${agent.model.ref}; the saved session used ${saved.model}.$hint")
      tui.success(
        s"Resumed ${Format.plural(saved.history.size, "message")} with fresh permissions and REPL state. No tool calls were replayed."
      )

object SessionCommands:
  private val PreviewMaxChars = 48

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
      else if raw.length <= PreviewMaxChars then raw
      else TextFiles.takeChars(raw, PreviewMaxChars) + "…"
    s"$where$age · ${Format.plural(summary.messages, "msg")} · ${summary.model} · $preview"

  private def shortDir(displayPath: String): String =
    val trimmed = displayPath.stripSuffix("/").stripSuffix("\\")
    val slash = math.max(trimmed.lastIndexOf('/'), trimmed.lastIndexOf('\\'))
    if slash >= 0 && slash + 1 < trimmed.length then trimmed.substring(slash + 1) else trimmed
