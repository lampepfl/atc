package atc

import atc.checkpoint.{Checkpoints, Isolation}
import atc.agent.{SessionSnapshot, ToolCallHooks, Agent, AgentUI, InputPredictor, TurnOutcome}
import atc.commands.{Commands, SlashCommand}
import atc.config.{Config, Configuration, ProjectRules, ProjectTrust}
import atc.host.{FileChange, Host}
import atc.lib.Todo
import atc.llm.{CancelledException, ChatGPTAuth, ChatModel, ImageInput, Images, TokenUsage}
import atc.memory.MemoryStore
import atc.perms.*
import atc.platform.PlatformPath
import atc.skills.{Skill, Skills, SkillWritePreview}
import atc.ui.{Notifier, Tui}

import java.nio.file.{Files, Path}
import java.util.Locale
import scala.collection.mutable
import scala.util.control.NonFatal

/** The running application: wires configuration, models, permission policy,
  * host, sandbox, agent loop and terminal UI together, then runs either one
  * non-interactive turn (`-p`) or the interactive loop. [[Commands]] runs the
  * slash commands. */
final class App(args: Cli.Args, val tui: Tui, json: Option[JsonReporter] = None):
  val cwd: Path = args.cwd
  /** In isolate mode, the project this session works on a copy of. */
  val isolatedFrom: Option[Path] = args.isolatedFrom
  /** In isolate mode, the project and this session's copy of it. */
  val isolatedRoots: Option[(Path, Path)] = args.isolatedRoots
  /** The mode the command line named, which a resumed session's mode does not override. */
  val cliMode: Option[Mode] = args.mode
  /** Where the session is saved and resumed: the project, in isolate mode too. */
  val sessionRoot: Path = isolatedFrom.getOrElse(cwd)
  val approveAll: Boolean = args.approveAll
  private val agentUi: AgentUI = json.getOrElse(tui)

  /** Every configuration layer in force (global ← project ← `-c`), after the
    * first-run offers of [[Setup.load]] (which may end the program instead). */
  val configuration: Configuration = Setup.load(args, tui)
  /** The effective settings. The *policy* lists live on `configuration`. */
  val config: Config = configuration.settings

  val models: Models = Models(args, configuration, Config.globalDir)
  private val startupWarnings = mutable.ListBuffer[String]()
  private def startupWarn(msg: String): Unit =
    if json.isDefined then startupWarnings += msg else tui.warn(msg)
  private val (initialModel, initialModelNamed) = models.initialWithSource(startupWarn)
  args.sessionEffort.foreach(e => initialModel.effort = e)
  private val initialClassified: Option[ChatModel] = models.classified(message =>
    startupWarn(s"$message. Classified data is not sent to any model until /classifiedmodel chooses one.")
  )

  /** Set when a turn does not finish (the user stops it, for one) and by Ctrl-C at the
    * prompt: monitor messages then wait for the user's next message instead of starting turns
    * of their own, so Ctrl-C also stops a monitor that keeps the agent busy. */
  @volatile private var monitorsHeld = false

  /** Project root used for discovering and writing `.atc/skills` and scoping project memory. */
  private[atc] val projectSkillsRoot: Path = Skills.projectRoot(cwd, Config.globalDir)

  /** User-private persistent memory store (`~/.atc/memory/`). */
  val memoryStore: MemoryStore = MemoryStore(Config.globalDir, projectSkillsRoot)

  /** Discover active (enabled) global (`~/.atc/skills`) and project (`.atc/skills`) skills dynamically. */
  def loadSkills(): List[Skill] =
    Skills.load(Config.globalDir, Some(projectSkillsRoot), SlashCommand.reservedNames)

  /** Discover all global and project skills (enabled and disabled) for `/skills` management. */
  def loadAllSkills(): List[Skill] =
    Skills.loadAll(Config.globalDir, Some(projectSkillsRoot), SlashCommand.reservedNames)

  private def canPredict: Boolean = tui.suggestionsAvailable && args.prompt.isEmpty

  private inline def onTerminal(inline action: Unit): Unit = if json.isEmpty then action
  private inline def emitProcessEvent(inline text: String): Unit = onTerminal(tui.processEvent(text))

  private def askPermission(request: PermissionRequest): Decision =
    // In isolate mode a grant is saved to the project's own config, which the copy takes on
    // entry, for the project's path that the copy's path stands for.
    val saved = (request, isolatedRoots) match
      case (file: FileRequest, Some((project, copy))) if file.path.startsWith(copy) =>
        file.copy(path = project.resolve(copy.relativize(file.path)).nn)
      case _ => request
    SessionCore.askAndPersist(
      request,
      _ => ProjectRules.plan(sessionRoot, saved).map(plan => ProjectRules.displayTarget(sessionRoot, plan.config)),
      (req, target) => tui.askPermission(req, target),
      _ => ProjectRules.save(sessionRoot, saved),
      tui.info,
      tui.error,
    )

  private val frontend: SessionCore.Frontend = new SessionCore.Frontend:
    def askPermission(request: PermissionRequest): Decision = App.this.askPermission(request)
    def confirmSkill(preview: SkillWritePreview): Decision = tui.confirmSkill(preview)
    def askUser(question: String, options: List[String], multiple: Boolean): Option[String] =
      tui.askUser(question, options, multiple)
    def isInterrupted: Boolean = tui.isInterrupted
    def skills(): List[Skill] = loadSkills()

    override def onSandboxStatus(text: String): Unit = tui.status(text)
    override def onSandboxError(message: String): Unit = tui.error(message)
    override def onTodosChanged(items: List[Todo]): Unit = tui.showTodos(items)
    override def onTitleChanged(title: String): Unit = tui.nameTab(title)
    override def onFileChanged(change: FileChange): Unit = json.fold(tui.fileChanged(change))(_.fileChanged(change))
    override def onAgentPrint(agentText: String, userText: String): Unit =
      onTerminal(tui.agentPrint(agentText, userText))
    override def onCommandRunning(commandLine: String): Unit =
      json.fold(tui.commandRunning(commandLine))(_.status(s"running $commandLine"))
    override def onCommandOutput(text: String): Unit = onTerminal(tui.commandOutput(text))
    override def onProcessStarted(id: Int, commandLine: String): Unit =
      emitProcessEvent(s"$$ $commandLine  [p$id started]")
    override def onProcessInput(id: Int, text: String): Unit =
      emitProcessEvent(s"p$id > ${text.stripSuffix("\n")}")
    override def onProcessExited(id: Int, exitCode: Int): Unit =
      emitProcessEvent(s"[p$id exited $exitCode]")
    override def onMonitorMessage(id: Int, name: String, text: String): Unit =
      if !monitorsHeld then tui.wake()
    override def onMonitorEvent(id: Int, text: String): Unit = emitProcessEvent(s"[m$id $text]")
    override def onBackgroundChanged(processes: Int, monitors: Int): Unit = tui.backgroundChanged(processes, monitors)
    override def onSuggestion(text: Option[String]): Unit = tui.suggest(text)

  private val runtime: SessionCore.Runtime = SessionCore.Runtime(
    args = args,
    cwd = cwd,
    globalDir = Config.globalDir,
    configuration = configuration,
    models = models,
    initialModel = initialModel,
    initialClassified = initialClassified,
    agentUi = agentUi,
    userPresent = args.prompt.isEmpty,
    canPredict = canPredict,
    projectSkillsRoot = projectSkillsRoot,
    memoryStore = memoryStore,
    frontend = frontend,
  )

  val policy: Policy = runtime.policy
  val host: Host = runtime.host
  val sandbox: SandboxRepl = runtime.sandbox
  private val conventions: List[(String, String)] = runtime.conventions
  val agent: Agent = runtime.agent
  private val osSandbox = host.commandSandbox
  /** The copy and its stores, in an isolated session. */
  lazy val isolation: Option[Isolation] = isolatedRoots.map((project, _) => isolationOf(project))

  private def isolationOf(project: Path): Isolation =
    // This session's view of the project root: the project, or the copy's in isolate mode.
    val root = isolatedRoots.fold(project)(_._2)
    // Applying a copy must still respect locked write restrictions.
    def excluded(path: String): Boolean =
      val permission = policy.configPerm(root.resolve(PlatformPath.native(path)).nn)
      permission.classified || (permission.locked && !permission.canWrite)
    Isolation(project, Config.globalDir, Isolation.dataDir(PlatformPath.canonical(PlatformPath.userHome)), excluded)

  /** Make this project's copy current and return the arguments that run the session there. */
  def isolatedArgs(): Cli.Args =
    if !osSandbox.confined then
      throw IllegalStateException(
        s"isolate mode needs the OS sandbox to keep commands off the project, and commands here are ${osSandbox.describe}"
      )
    val here = PlatformPath.canonical(cwd)
    val project = App.projectOf(here)
    val home = PlatformPath.canonical(PlatformPath.userHome)
    if home.startsWith(project) then
      throw IllegalStateException(
        s"isolate mode copies a project, and ${PlatformPath.display(project)} holds your home directory; " +
          "start ATC in a project directory, or give this one a config with `atc --init`"
      )
    val isolation = isolationOf(project)
    tui.info(s"Preparing the copy of ${PlatformPath.display(project)}...")
    val kept = isolation.enter()
    if kept > 0 then
      tui.info(
        s"The copy keeps ${
            if kept == 1 then "1 change" else s"$kept changes"
          } from before; the project's own changes since then reach it after /apply or /discard."
      )
    // The copy's config is the project's: trusted when the project's is.
    val ownConfig = Files.isRegularFile(Config.projectPath(project))
    if ownConfig && ProjectTrust.pending(project, Config.globalDir).isEmpty &&
      ProjectTrust.pending(isolation.copy, Config.globalDir).isDefined
    then ProjectTrust.trust(isolation.copy, Config.globalDir)
    // A directory the copy lacks (new or ignored since the copy was made) is made there.
    val start = isolation.copy.resolve(project.relativize(here)).nn
    if !PlatformPath.within(PlatformPath.canonical(start), isolation.copy) then
      throw IllegalStateException("The working directory would leave the isolated copy")
    Files.createDirectories(start)
    moved(args.copy(
      cwd = start,
      isolatedFrom = Some(here),
      isolatedRoots = Some((project, isolation.copy)),
      sessionMode = Some(Mode.Isolate)
    ))

  /** The arguments that run the session in `project` again, in `mode`. */
  def argsLeaving(project: Path, mode: Mode): Cli.Args =
    moved(args.copy(cwd = project, isolatedFrom = None, isolatedRoots = None, sessionMode = Some(mode)))

  /** A moved session keeps its model, its effort and the `auto` switch. */
  private def moved(next: Cli.Args): Cli.Args =
    next.copy(
      auto = policy.auto,
      sessionAuto = Some(policy.auto),
      model = Some(agent.model.ref),
      sessionEffort = Some(agent.model.effort),
    )

  /** Records the files the agent changes in each turn, for `/undo` (config
    * `checkpoints`). A `-p` run has nobody to undo anything. */
  val checkpoints: Option[Checkpoints] =
    if config.checkpoints && args.prompt.isEmpty then
      Some(Checkpoints(PlatformPath.canonical(cwd), Config.globalDir, host, policy))
    else None

  /** Guesses the next request after each turn (config `predictInput`), shown as
    * ghost text at the prompt. Interactive runs on a real terminal only. */
  val predictor: InputPredictor = runtime.predictor

  // A line typed while the agent works is a correction for it. A slash command is not one:
  // sent on, `/mode read` would reach the model as text and change nothing.
  tui.onSubmit = line =>
    if SlashCommand.isCommandLine(line) then
      val command = line.trim.takeWhile(!_.isWhitespace)
      tui.info(s"$command was not run: commands run between turns. Ctrl-C stops this turn.")
    else agent.submit(line)
  if args.prompt.isEmpty then tui.notifier = Notifier.fromSetting(config.notifications)
  tui.terminalTitle = config.terminalTitle
  tui.queuedInputs = () => agent.queuedInputCount
  tui.onInterrupt = () =>
    agent.interrupt()
    sandbox.interrupt()

  /** Apply the settings `/config` may change to the running session. The
    * models take up `webSearch` when [[Models.reload]] loads it. */
  def useSettings(settings: Config): Unit =
    SessionCore.applyRuntimeSettings(agent, predictor, settings, canPredict)
    if args.prompt.isEmpty then tui.notifier = Notifier.fromSetting(settings.notifications)

  /** Show the mode, the model with its effort, the directory, and current context usage in the status line. */
  def updateStatus(): Unit =
    val directory = Option(cwd.getFileName).fold(PlatformPath.display(cwd))(_.toString)
    val effort = agent.model.effort.fold("")(e => s" ($e)")
    val warning = models.unavailable(agent.model).fold("")(_ => " [unavailable]")
    tui.setContext(
      policy.mode.label + (if policy.auto then " auto" else ""),
      models.label(agent.model) + effort + warning,
      directory
    )
    val ctx = agent.contextUsage
    tui.setContextUsage(ctx.tokens, ctx.window)

  // ── commands ──────────────────────────────────────────────────────

  private val commands = Commands(this)

  private[atc] def clearStagedImages(): Unit = commands.imageCommands.clearStaged()
  private[atc] def resetMonitorsHeld(): Unit = monitorsHeld = false

  /** Input that starts a turn without the user: corrections typed during the last one, and
    * monitor messages unless they are held. */
  private[atc] def hasPendingInput: Boolean =
    agent.queuedInputCount > 0 || (!monitorsHeld && agent.monitorMessageCount > 0)

  // ── running ───────────────────────────────────────────────────────

  private def cleanup(action: => Unit): Unit =
    try action
    catch case NonFatal(e) => Debug.trace(e)

  private def warnIfCwdUnreadable(): Unit =
    SessionCore.warnIfCwdUnreadable(
      policy,
      cwd,
      "Run `atc --init` to give this project a config, or add a rule to ~/.atc/config.json.",
      agentUi.info,
    )

  def run(carried: Option[SessionSnapshot] = None): Int =
    updateStatus()
    tui.completions = commands.complete
    tui.commandList = commands.commandTable
    tui.onPasteImage = () => commands.imageCommands.pasteForPrompt()
    tui.onPastedPaths = text => commands.imageCommands.handlePastedPaths(text)
    tui.remainingImageSlots = () => commands.imageCommands.remainingImageSlots()
    try
      if policy.mode == Mode.Isolate then
        if isolatedFrom.isEmpty then throw App.Restart(isolatedArgs(), None)
        if !osSandbox.confined then throw IllegalStateException("Isolate mode requires OS confinement")
      args.prompt match
        case Some(p) =>
          osSandbox.notice.foreach(startupWarn)
          val cliImages = commands.imageCommands.loadCliImages(args.images, nonInteractive = true)
          json.foreach: reporter =>
            reporter.start(Main.Version, agent.model.ref, policy.mode.label, PlatformPath.display(cwd))
            startupWarnings.foreach(reporter.warn)
            startupWarnings.clear()
          warnIfCwdUnreadable()
          tui.askToContinue = false // nobody to ask: the tool budget is a hard stop here
          // A scripted run has no banner, and without a provider set up the model is one of
          // those that need no key, such as a signed-in Claude Code or Antigravity CLI: say which one answers.
          if !initialModelNamed then
            agentUi.info(s"Using ${models.describe(agent.model)}: no model was named with -m or in a config.")
          sandbox.warm()
          // Report a failed turn through the process exit code so scripts can detect it.
          runTurn(p, cliImages).exitCode
        case None =>
          warnIfCwdUnreadable()
          banner()
          models.catalog.refresh()
          carried match
            case Some(saved) => if saved.nonEmpty then commands.sessionCommands.resumeFrom(saved)
            case None => if tui.menusAvailable then commands.sessionCommands.offerResume()
          checkpoints.foreach(_.warm())
          if carried.isEmpty && args.images.nonEmpty then commands.imageCommands.stageCliImages(args.images)
          sandbox.warm() // after the resume offer: restoring would only discard it
          try interactive()
          finally if tui.menusAvailable then commands.sessionCommands.saveOnExit()
          0
    finally
      cleanup(predictor.invalidate())
      cleanup(sandbox.close())
      cleanup(host.killProcesses())
      cleanup(host.stopMonitors())
      cleanup(models.close())
      cleanup(ChatGPTAuth.closeDefault())

  private def banner(): Unit =
    import Tui.{BannerRow, BannerTone}
    val modeTone = policy.mode match
      case Mode.ReadOnly | Mode.Isolate => BannerTone.Safe
      case Mode.Local => BannerTone.Accent
      case Mode.Full => BannerTone.Caution
    val discoveredSkills = loadSkills()
    val skillsSummary =
      if discoveredSkills.isEmpty then ""
      else
        val shown = discoveredSkills.take(8).map(_.slashName).mkString(", ")
        val extra = if discoveredSkills.size > 8 then s" (+${discoveredSkills.size - 8} more)" else ""
        shown + extra
    tui.banner(
      "ATC",
      Main.Version,
      "Agent with Tracked Capabilities",
      List(
        BannerRow("model", models.describe(agent.model), BannerTone.Accent),
        BannerRow("mode", policy.mode.label, modeTone, s": ${policy.mode.description}"),
        BannerRow("directory", PlatformPath.display(cwd)),
      ) ++ isolatedFrom.map(p => BannerRow("copy of", PlatformPath.display(p) + " (/apply, /discard)"))
        ++ osSandbox.notice.map(msg => BannerRow("OS sandbox", msg, BannerTone.Warning))
        ++ Option.when(policy.auto)(BannerRow("permissions", "requests rejected without asking (/auto)"))
        ++ Option.when(conventions.nonEmpty)(
          BannerRow("conventions", conventions.map(_._1).mkString(", "))
        ) ++ Option.when(skillsSummary.nonEmpty)(
          BannerRow("skills", skillsSummary)
        ) ++
        agent.classifiedModel.map(model => BannerRow("classified model", models.describe(model), BannerTone.Caution))
        ++ Option.when(args.approveAll && !policy.auto)(
          BannerRow("permissions", "every request approved without asking (--approve-all)", BannerTone.Warning)
        ),
      List(
        "/help" -> "commands",
        "Shift-Tab" -> "mode",
        "Ctrl-C" -> "interrupt",
        "Ctrl-O" -> "details",
        "Ctrl-D" -> "quit",
      ) ++ Option.when(predictor.enabled)("Tab or →" -> "accept a suggestion"),
    )

  /** Run one turn and retain its outcome for the terminal summary and scripted exit code. */
  private def runTurn(input: String, images: List[ImageInput] = Nil): TurnOutcome =
    predictor.invalidate()
    tui.beginTurn()
    val started = System.nanoTime()
    val (usageBefore, callsBefore) = (agent.usage, agent.toolCalls)
    var turnEnded = false
    def finishTurn(outcome: TurnOutcome): Unit =
      if !turnEnded then
        turnEnded = true
        val seconds = (System.nanoTime() - started) / 1e9
        val calls = agent.toolCalls - callsBefore
        val deltaUsage = TokenUsage(
          agent.usage.input - usageBefore.input,
          agent.usage.output - usageBefore.output,
          agent.usage.cacheRead - usageBefore.cacheRead,
        )
        val tokens = deltaUsage.input + deltaUsage.output
        val context = agent.contextUsage
        json match
          case Some(reporter) =>
            tui.endTurn(None)
            reporter.result(outcome, seconds, calls, deltaUsage, context)
          case None =>
            tui.endTurn(Some(Tui.TurnStats(
              seconds,
              calls,
              tokens,
              context.tokens,
              context.window,
              outcome,
            )))
    val rejectedBefore = policy.rejectionCount
    checkpoints.foreach(_.beginTurn())
    val outcome =
      try
        val result =
          try
            agent.turn(
              sandbox.ensure(),
              input,
              () => tui.isInterrupted,
              images,
              checkpoints.getOrElse(ToolCallHooks.None)
            )
          catch
            case _: CancelledException | _: InterruptedException =>
              Thread.interrupted()
              TurnOutcome.Interrupted
            case NonFatal(e) =>
              val described = Debug.describe(e)
              json.fold(tui.error(described))(_.error(described))
              Debug.trace(e)
              TurnOutcome.Failed
        finishTurn(result)
        result
      finally
        if !turnEnded then tui.endTurn(None)
    showChanges()
    onTerminal:
      showUnapplied()
      showRejected(rejectedBefore)
    if outcome == TurnOutcome.Finished && !hasPendingInput then predictor.start()
    outcome

  /** After a turn: what the agent changed, which `/undo` can revert. */
  private def showChanges(): Unit =
    for c <- checkpoints do
      val changes = c.endTurn()
      c.takeFailure().foreach(reason => tui.warn(s"Checkpoints are off for this session: $reason"))
      if changes.nonEmpty then
        val shown = changes.take(App.ChangesShown).map(Checkpoints.describe).mkString(", ")
        val more = if changes.size > App.ChangesShown then s" and ${changes.size - App.ChangesShown} more" else ""
        val files = if changes.size == 1 then "1 file" else s"${changes.size} files"
        tui.info(s"Changed $files: $shown$more. Use /undo to revert.")

  /** After a turn in isolate mode: how far the copy is from the project. */
  private def showUnapplied(): Unit =
    for i <- isolation do
      try
        val count = i.unapplied.size
        if count > 0 then
          val files = if count == 1 then "1 file" else s"$count files"
          tui.info(
            s"The copy differs from the project in $files: /apply writes the changes there, /discard drops them."
          )
      catch case NonFatal(e) => tui.warn(s"Could not compare the copy with the project: ${Debug.message(e)}")

  /** After a turn: the requests `auto` rejected in it, which `/perms grant` allows. */
  private def showRejected(since: Int): Unit =
    val rejected = policy.rejectedSince(since)
    if rejected.nonEmpty then
      tui.info(s"Auto rejected ${rejected.map(_._2).mkString("; ")}. /perms grant allows them for the session.")

  private def interactive(): Unit =
    tui.wakeWanted = () => hasPendingInput
    tui.onPromptInterrupt = () => monitorsHeld = true
    var running = true
    while running do
      // A monitor message ends the read (`tui.wake`), which keeps what the user typed.
      val next = if hasPendingInput then Some(Tui.UserInput("")) else tui.readInput(prompt)
      next match
        case Some(Tui.UserInput("", Nil)) if hasPendingInput => afterTurn(runTurn(""))
        case None =>
          Debug.log("input closed, exiting")
          running = false
        case Some(Tui.UserInput(line, Nil)) if line.trim.isEmpty =>
          val staged = commands.imageCommands.stagedCount
          if staged > 0 then
            tui.info(
              s"${atc.ui.Format.plural(staged, "image")} staged — type a message to send, or /image clear to discard."
            )
        // Typed out of habit; not listed in /help.
        case Some(Tui.UserInput(line, Nil)) if App.QuitWords.contains(line.trim.toLowerCase(Locale.ROOT)) =>
          running = false
        case Some(Tui.UserInput(line, Nil)) if SlashCommand.isCommandLine(line) =>
          commands.run(line.trim) match
            case Commands.Action.Continue =>
              tui.commandList = commands.commandTable
            case Commands.Action.Quit =>
              running = false
            case Commands.Action.SendPrompt(expanded) =>
              monitorsHeld = false
              val staged = commands.imageCommands.takeStaged()
              afterTurn(runTurn(expanded, staged))
        case Some(Tui.UserInput(line, inlineImages)) =>
          val combined = commands.imageCommands.staged ++ inlineImages
          if combined.size > Images.MaxImagesPerMessage then
            tui.error(
              s"Too many images (${combined.size}; at most ${Images.MaxImagesPerMessage} allowed). Use /image rm or /image clear."
            )
          else
            commands.imageCommands.clearStaged()
            monitorsHeld = false
            afterTurn(runTurn(line, combined))

  /** After Ctrl-C, a correction typed during the turn goes back to the prompt: starting
    * another turn with it would contact the model right after the user stopped it. Monitor
    * messages are held after every turn that did not finish, so that a monitor starts no
    * turns after the user stopped one, declined more tool calls, or the model failed.
    * The session is saved after every turn, so a closed terminal or a signal loses at
    * most the turn in progress. */
  private def afterTurn(outcome: TurnOutcome): Unit =
    if outcome != TurnOutcome.Finished then monitorsHeld = true
    if outcome == TurnOutcome.Interrupted then
      val queued = agent.takeQueuedInput()
      if queued.nonEmpty then tui.draft(queued.mkString("\n"))
    tui.commandList = commands.commandTable
    if tui.menusAvailable then commands.sessionCommands.checkpoint()

  /** The input prompt names the mode unless it is the full one, plus any staged image count. */
  def prompt: String =
    val count = commands.imageCommands.stagedCount
    val tag = (if policy.auto then "auto " else "") +
      (if count == 0 then "" else s"[${atc.ui.Format.plural(count, "image")}] ")
    policy.mode match
      case Mode.Full => s"$tag> "
      case m => s"${m.label} $tag> "

object App:
  /** The directory isolate mode copies for a session in `dir`: the project root its config
    * belongs to, or `dir` itself when it has none (the global config is not a project's). */
  def projectOf(dir: Path): Path =
    val here = PlatformPath.canonical(dir)
    Config.projectRoot(here).map(PlatformPath.canonical)
      .filterNot(root => root.resolve(".atc").nn == PlatformPath.canonical(Config.globalDir)).getOrElse(here)

  /** Thrown to run the session again with `args` (another directory, entering or leaving
    * isolate mode), carrying the conversation. A control throwable, so no handler of
    * ordinary failures swallows it on the way out. */
  final case class Restart(args: Cli.Args, resume: Option[SessionSnapshot])
      extends scala.util.control.ControlThrowable

  /** Changed files named after a turn; the rest are counted. */
  private val ChangesShown = 6

  /** Bare lines that quit like `/quit`: what shells and editors use. */
  private val QuitWords: Set[String] = Set(":q", "exit", "quit")
