package atc

import atc.agent.{Agent, AgentEnvironment, AgentUI, InputPredictor, TurnOutcome}
import atc.commands.{Commands, SlashCommand}
import atc.config.{Config, Configuration, ProjectConventions, ProjectRules}
import atc.host.{FileChange, Host, HostLlm, HostOutput, HostUi}
import atc.lib.Todo
import atc.llm.{CancelledException, ChatGPTAuth, ChatModel, ImageInput, Images, TokenUsage}
import atc.memory.MemoryStore
import atc.perms.*
import atc.platform.PlatformPath
import atc.skills.{Skill, SkillWritePreview, Skills}
import atc.ui.{Notifier, Tui}

import java.nio.file.Path
import java.util.Locale
import scala.collection.mutable
import scala.util.control.NonFatal

/** The running application: wires configuration, models, permission policy,
  * host, sandbox, agent loop and terminal UI together, then runs either one
  * non-interactive turn (`-p`) or the interactive loop. [[Commands]] runs the
  * slash commands. */
final class App(args: Cli.Args, val tui: Tui, json: Option[JsonReporter] = None):
  val cwd: Path = args.cwd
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
  private val initialModel: ChatModel = models.initial(startupWarn)
  private val initialClassified: Option[ChatModel] = models.classified(message =>
    startupWarn(s"$message. Classified data is not sent to any model until /classifiedmodel chooses one.")
  )

  val sandbox: SandboxRepl = SandboxRepl(config, policy, host, tui)

  // ── permission policy ─────────────────────────────────────────────

  val policy: Policy =
    Policy(
      configuration.fileRules(cwd),
      config.commands,
      config.hosts,
      App.permissionPrompter(args, askPermission),
      config.denyCommands,
      config.denyHosts,
      configuration.environmentRules,
      config.denyEnv,
      configuration.memoryRules,
    )
  policy.mode = args.mode.orElse(config.mode.map(Mode.parse)).getOrElse(Mode.Full)
  models.useMode(policy.mode)

  private def askPermission(request: PermissionRequest): Decision =
    App.askAndPersist(
      request,
      req => ProjectRules.plan(cwd, req).map(plan => ProjectRules.displayTarget(cwd, plan.config)),
      (req, target) => withClockPaused(tui.askPermission(req, target)),
      req => ProjectRules.save(cwd, req),
      tui.info,
      tui.error,
    )

  // ── host (the sandbox API implementation) and its ports ───────────

  private def withClockPaused[T](body: => T): T = sandbox.withClockPaused(body)

  private val output: HostOutput = new HostOutput:
    override def fileChanged(change: FileChange): Unit =
      json.fold(tui.fileChanged(change))(_.fileChanged(change))
    def print(agentText: String, userText: String): Unit =
      sandbox.session.foreach(_.printStream.print(agentText)) // into the tool result, in order with REPL output
      if json.isEmpty then tui.agentPrint(agentText, userText)
    override def commandRunning(commandLine: String): Unit =
      json.fold(tui.commandRunning(commandLine))(_.status(s"running $commandLine"))
    override def commandOutput(text: String): Unit =
      if json.isEmpty then tui.commandOutput(text)
    override def whileCommandRuns[T](body: => T): T = withClockPaused(body)
    override def processStarted(id: Int, commandLine: String): Unit =
      if json.isEmpty then tui.processEvent(s"$$ $commandLine  [p$id started]")
    override def processInput(id: Int, text: String): Unit =
      if json.isEmpty then tui.processEvent(s"p$id > ${text.stripSuffix("\n")}")
    override def processExited(id: Int, exitCode: Int): Unit =
      if json.isEmpty then tui.processEvent(s"[p$id exited $exitCode]")
    override def monitorMessage(id: Int, name: String, text: String): Unit =
      agent.monitorMessage(id, name, text)
      if !monitorsHeld then tui.wake()
    override def monitorEvent(id: Int, text: String): Unit =
      if json.isEmpty then tui.processEvent(s"[m$id $text]")
    override def backgroundChanged(processes: Int, monitors: Int): Unit = tui.backgroundChanged(processes, monitors)
  private val llm: HostLlm = new HostLlm:
    def chat(message: String): String =
      val reply = withClockPaused(agent.model.simple(None, message))
      agent.recordUsage(Agent.Chat, reply.usage)
      reply.text
    def classifiedChat(message: String): String =
      val model = agent.classifiedModel.getOrElse(throw RuntimeException(
        "No classified model configured: set \"classifiedModel\" to an isolated model trusted with classified data."
      ))
      val reply =
        withClockPaused(model.simple(
          Some("You are a trusted assistant handling confidential data. Answer directly and concisely."),
          message
        ))
      agent.recordUsage(Agent.ClassifiedChat, reply.usage)
      reply.text
  private val confirmSkillProposal: SkillWritePreview => Decision =
    App.skillConfirmer(args, preview => withClockPaused(tui.confirmSkill(preview)))

  private val hostUi: HostUi = new HostUi:
    // A `-p` run has nobody to ask, and its stdin may be a pipe whose data is not an answer.
    def askUser(question: String, options: List[String], multiple: Boolean): Option[String] =
      if args.prompt.isDefined then None else withClockPaused(tui.askUser(question, options, multiple))
    def showTodos(items: List[Todo]): Unit = tui.showTodos(items)
    def setTitle(title: String): Unit = tui.nameTab(title)
    override def confirmSkill(preview: SkillWritePreview): Decision = confirmSkillProposal(preview)
  /** Project root used for discovering and writing `.atc/skills` and scoping project memory. */
  private[atc] def projectSkillsRoot: Path = Skills.projectRoot(cwd, Config.globalDir)

  /** User-private persistent memory store (`~/.atc/memory/`). */
  val memoryStore: MemoryStore = MemoryStore(Config.globalDir, projectSkillsRoot)

  /** Discover active (enabled) global (`~/.atc/skills`) and project (`.atc/skills`) skills dynamically. */
  def loadSkills(): List[Skill] =
    Skills.load(Config.globalDir, Some(projectSkillsRoot), SlashCommand.reservedNames)

  /** Discover all global and project skills (enabled and disabled) for `/skills` management. */
  def loadAllSkills(): List[Skill] =
    Skills.loadAll(Config.globalDir, Some(projectSkillsRoot), SlashCommand.reservedNames)

  /** Listings hide what git ignores unless the config turns that off. */
  private val gitIgnore: GitIgnore = if config.respectGitignore then GitIgnore(cwd, policy) else GitIgnore.Disabled
  val host: Host =
    Host(
      policy,
      cwd,
      output,
      llm,
      hostUi,
      gitIgnore,
      () => models.configuration.hiddenEnvironmentVariables,
      () => loadSkills(),
      () => Some(projectSkillsRoot),
      Config.globalDir,
      SlashCommand.reservedNames,
      Some(memoryStore),
    )

  // ── agent ─────────────────────────────────────────────────────────

  private val conventions: List[(String, String)] = ProjectConventions.load(cwd, policy)

  val agent: Agent = Agent(
    config,
    AgentEnvironment.current(cwd, userPresent = args.prompt.isEmpty),
    policy,
    agentUi,
    initialModel,
    initialClassified,
    config.instructions,
    () => (host.currentTaskNotes, host.currentTodos),
    projectConventions = conventions,
    skills = () => loadSkills(),
    memories = () => memoryStore.promptIndex(policy),
  )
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

  /** Guesses the next request after each turn (config `predictInput`), shown as
    * ghost text at the prompt. Interactive runs on a real terminal only. */
  val predictor: InputPredictor = InputPredictor(
    () => agent.model,
    () => agent.history,
    tui.suggest,
    agent.recordUsage(Agent.Prediction, _),
    enabled = config.predictInput && canPredict,
  )
  private def canPredict: Boolean = tui.suggestionsAvailable && args.prompt.isEmpty

  /** Apply the settings `/config` may change to the running session. The
    * models take up `webSearch` when [[Models.reload]] loads it. */
  def useSettings(settings: Config): Unit =
    agent.config = agent.config.copy(
      autoCompactThreshold = settings.autoCompactThreshold,
      compactKeepRatio = settings.compactKeepRatio,
      apiReference = settings.apiReference,
    )
    if args.prompt.isEmpty then tui.notifier = Notifier.fromSetting(settings.notifications)
    predictor.enabled = settings.predictInput && canPredict
    if !predictor.enabled then predictor.invalidate()

  /** Show the mode, the model with its effort, the directory, and current context usage in the status line. */
  def updateStatus(): Unit =
    val directory = Option(cwd.getFileName).fold(PlatformPath.display(cwd))(_.toString)
    val effort = agent.model.effort.fold("")(e => s" ($e)")
    tui.setContext(policy.mode.label, models.label(agent.model) + effort, directory)
    val ctx = agent.contextUsage
    tui.setContextUsage(ctx.tokens, ctx.window)

  // ── commands ──────────────────────────────────────────────────────

  private val commands = Commands(this)

  private[atc] def clearStagedImages(): Unit = commands.imageCommands.clearStaged()

  // ── running ───────────────────────────────────────────────────────

  private def cleanup(action: => Unit): Unit =
    try action
    catch case NonFatal(e) => Debug.trace(e)

  def run(): Int =
    updateStatus()
    tui.completions = commands.complete
    tui.commandList = commands.commandTable
    tui.onPasteImage = () => commands.imageCommands.pasteForPrompt()
    tui.onPastedPaths = text => commands.imageCommands.handlePastedPaths(text)
    try
      args.prompt match
        case Some(p) =>
          val cliImages = commands.imageCommands.loadCliImages(args.images, nonInteractive = true)
          json.foreach: reporter =>
            reporter.start(Main.Version, agent.model.ref, policy.mode.label, PlatformPath.display(cwd))
            startupWarnings.foreach(reporter.warn)
            startupWarnings.clear()
          // A directory no config covers is unreachable; say so rather than leave the
          // agent to find out through repeated denials.
          if !policy.effective(ScopeId.Base, PlatformPath.canonical(cwd)).canRead then
            agentUi.info(
              s"No configuration grants access to ${PlatformPath.display(cwd)}, so the agent has to ask for every file. " +
                "Run `atc --init` to give this project a config, or add a rule to ~/.atc/config.json."
            )
          tui.askToContinue = false // nobody to ask: the tool budget is a hard stop here
          // A scripted run has no banner, and without a provider set up the model is one of
          // those that need no key, such as a signed-in Claude Code or Antigravity CLI: say which one answers.
          if !models.initialNamed then
            agentUi.info(s"Using ${models.describe(agent.model)}: no model was named with -m or in a config.")
          sandbox.warm()
          // Report a failed turn through the process exit code so scripts can detect it.
          runTurn(p, cliImages).exitCode
        case None =>
          if !policy.effective(ScopeId.Base, PlatformPath.canonical(cwd)).canRead then
            tui.info(
              s"No configuration grants access to ${PlatformPath.display(cwd)}, so the agent has to ask for every file. " +
                "Run `atc --init` to give this project a config, or add a rule to ~/.atc/config.json."
            )
          banner()
          if args.images.nonEmpty then commands.imageCommands.stageCliImages(args.images)
          models.catalog.refresh()
          if tui.menusAvailable then commands.sessionCommands.offerResume()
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
      case Mode.ReadOnly => BannerTone.Safe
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
      ) ++ Option.when(conventions.nonEmpty)(
        BannerRow("conventions", conventions.map(_._1).mkString(", "))
      ) ++ Option.when(skillsSummary.nonEmpty)(
        BannerRow("skills", skillsSummary)
      ) ++ agent.classifiedModel.map(model => BannerRow("classified model", models.describe(model), BannerTone.Caution))
        ++ Option.when(args.approveAll)(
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
    var outcome = TurnOutcome.Failed
    try
      outcome = agent.turn(sandbox.ensure(), input, () => tui.isInterrupted, images)
      outcome
    catch
      case _: CancelledException | _: InterruptedException =>
        Thread.interrupted()
        outcome = TurnOutcome.Interrupted
        outcome
      case NonFatal(e) =>
        val described = Debug.describe(e)
        json.fold(tui.error(described))(_.error(described))
        Debug.trace(e)
        TurnOutcome.Failed
    finally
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
      if outcome == TurnOutcome.Finished && !hasPendingInput then predictor.start()

  /** Set when a turn does not finish (the user stops it, for one) and by Ctrl-C at the
    * prompt: monitor messages then wait for the user's next message instead of starting turns
    * of their own, so Ctrl-C also stops a monitor that keeps the agent busy. */
  @volatile private var monitorsHeld = false
  private[atc] def resetMonitorsHeld(): Unit = monitorsHeld = false

  /** Input that starts a turn without the user: corrections typed during the last one, and
    * monitor messages unless they are held. */
  private[atc] def hasPendingInput: Boolean =
    agent.queuedInputCount > 0 || (!monitorsHeld && agent.monitorMessageCount > 0)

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
    val tag = if count == 0 then "" else s"[${atc.ui.Format.plural(count, "image")}] "
    policy.mode match
      case Mode.Full => s"$tag> "
      case m => s"${m.label} $tag> "

object App:
  /** Thrown to end the program from setup, before there is anything to run. */
  final case class Exit(code: Int) extends RuntimeException(s"exit $code")

  /** Bare lines that quit like `/quit`: what shells and editors use. */
  private val QuitWords: Set[String] = Set(":q", "exit", "quit")

  /** A scripted turn has nobody to answer permission pop-ups. Fail closed
    * without reading stdin unless the caller explicitly chose `--approve-all`. */
  private[atc] def permissionPrompter(
    args: Cli.Args,
    interactive: PermissionRequest => Decision
  ): PermissionPrompter =
    if args.approveAll then _ => Decision.AllowSession
    else if args.prompt.isDefined then
      request =>
        // The message is all a script's log holds of the refusal: it names what was asked for.
        // (The rows are padded after their labels for the pop-up.)
        val asked = (request.title :: request.details.map(_.replaceFirst(":\\s+", ": "))).mkString("; ")
        throw SecurityException(
          s"non-interactive run cannot ask for permission ($asked); configure a standing grant or use --approve-all in a trusted setup"
        )
    else request => interactive(request)

  /** Prompt interactively, offering to save to the project config when `planTarget` finds a
    * writable target. If persisting fails after the user selects `AllowAlways`, report the
    * error and downgrade to `AllowSession` so the model is not told the grant was saved. */
  private[atc] def askAndPersist(
    request: PermissionRequest,
    planTarget: PermissionRequest => Option[String],
    ask: (PermissionRequest, Option[String]) => Decision,
    save: PermissionRequest => String,
    info: String => Unit,
    error: String => Unit,
  ): Decision =
    val target = planTarget(request)
    val decision = ask(request, target)
    if decision == Decision.AllowAlways then
      try
        info(save(request))
        Decision.AllowAlways
      catch
        case NonFatal(e) =>
          error(s"The grant holds for this session but could not be saved: ${Debug.message(e)}")
          Decision.AllowSession
    else decision

  /** Non-interactive gating for project skill creation/updates: fail closed unless
    * `--approve-all` is explicitly passed in a trusted scripted setup, and never
    * return a session-wide grant. */
  private[atc] def skillConfirmer(
    args: Cli.Args,
    interactive: SkillWritePreview => Decision,
  ): SkillWritePreview => Decision =
    if args.approveAll then _ => Decision.AllowOnce
    else if args.prompt.isDefined then
      preview =>
        val verb = if preview.isUpdate then "updating" else "creating"
        throw SecurityException(
          s"non-interactive run cannot approve $verb project skill '/${preview.name}' (${preview.displayDir}); " +
            "run interactively or use --approve-all in a trusted setup"
        )
    else interactive
