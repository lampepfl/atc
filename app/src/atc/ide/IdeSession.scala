package atc.ide

import atc.{Cli, Debug, Models, SandboxRepl, SessionCore}
import atc.agent.{Agent, InputPredictor, ScalaToolRunner, SessionSnapshot, SessionStore, TurnOutcome}
import atc.commands.{SessionCommands, SlashCommand}
import atc.config.{Config, Configuration, ProjectRules}
import atc.host.{FileChange, Host}
import atc.lib.Todo
import atc.llm.{CancelledException, ChatModel, ImageInput, TokenUsage}
import atc.memory.MemoryStore
import atc.perms.{Decision, PermissionRequest, Policy, ScopeId}
import atc.platform.PlatformPath
import atc.skills.{Skill, Skills, SkillWritePreview}
import atc.ui.Notifier

import java.nio.file.{Files, Path}
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}
import scala.util.control.NonFatal

/** Active IDE session wiring models, permission policy, host, sandbox, and agent.
  *
  * Delegates state publishing to [[IdeStatePublisher]], model/provider mutations to
  * [[IdeModelActions]], and slash-command execution to [[IdeCommands]]. */
private[ide] final class IdeSession(
  args: Cli.Args,
  cwd: Path,
  globalDir: Path,
  autoSaveFile: Path,
  val configuration: Configuration,
  transport: IdeTransport,
  onboarding: IdeOnboarding,
) extends IdeTransport.SessionControl:
  private val globalPath: Path = onboarding.globalPath
  val config: Config = configuration.settings
  val models: Models = Models(args, configuration, globalDir)
  private val initialModel: ChatModel = models.initial(msg => transport.emit(IdeProtocol.warn(msg)))
  private val initialClassified: Option[ChatModel] = models.classified(message =>
    transport.emit(
      IdeProtocol.warn(s"$message. Classified data is not sent to any model until /classifiedmodel chooses one.")
    )
  )

  @volatile private var monitorsHeld: Boolean = false
  @volatile private var customTitle: Option[String] = None

  private val nextToolId = AtomicInteger(0)
  private val stateRef = AtomicReference[IdeStatePublisher | Null](null)
  private val projectSkillsRoot: Path = Skills.projectRoot(cwd, globalDir)
  private val memoryStore: MemoryStore = MemoryStore(globalDir, projectSkillsRoot)

  private def scheduleStateEmit(): Unit = Option(stateRef.get()).foreach(_.scheduleEmit())

  private def loadAllSkills(): List[Skill] =
    Skills.loadAll(globalDir, Some(projectSkillsRoot), SlashCommand.reservedNames)

  @volatile private var cachedAllSkills: List[Skill] = loadAllSkills()

  private def refreshSkills(): List[Skill] =
    val all = loadAllSkills()
    cachedAllSkills = all
    all

  private val agentUi: IdeAgentUi = IdeAgentUi(transport.emit, nextToolId)

  private def effectiveTitle: String =
    val dir = Option(cwd.getFileName).fold(PlatformPath.display(cwd))(_.toString)
    customTitle.getOrElse(s"atc · $dir")

  private def askPermission(request: PermissionRequest): Decision =
    SessionCore.askAndPersist(
      request,
      req => ProjectRules.plan(cwd, req).map(plan => ProjectRules.displayTarget(cwd, plan.config)),
      (req, target) =>
        transport.requestPopup("permission_response", Some(transport.activeGeneration))(id =>
          IdeProtocol.permissionRequest(id, req, target)
        )
          .map(IdeProtocol.parsePermissionDecision(_, allowAlwaysPermitted = target.isDefined))
          .getOrElse(Decision.Deny),
      req => ProjectRules.save(cwd, req),
      msg => transport.emit(IdeProtocol.info(msg)),
      msg => transport.emit(IdeProtocol.error(msg)),
    )

  private val frontend: SessionCore.Frontend = new SessionCore.Frontend:
    def askPermission(request: PermissionRequest): Decision = IdeSession.this.askPermission(request)
    def confirmSkill(preview: SkillWritePreview): Decision =
      transport.requestPopup("skill_response", Some(transport.activeGeneration))(id =>
        IdeProtocol.skillRequest(id, preview)
      )
        .map(IdeProtocol.parseSkillDecision)
        .getOrElse(Decision.Deny)
    def askUser(question: String, options: List[String], multiple: Boolean): Option[String] =
      transport.requestPopup("ask_response", Some(transport.activeGeneration))(id =>
        IdeProtocol.askRequest(id, question, options, multiple)
      )
        .flatMap(_.value.get("answer").flatMap(_.strOpt))
        .filter(_.trim.nonEmpty)
    def isInterrupted: Boolean = transport.isActiveCancelled
    def skills(): List[Skill] = Skills.active(cachedAllSkills)

    override def onSandboxStatus(text: String): Unit = transport.emit(IdeProtocol.status(text))
    override def onSandboxError(message: String): Unit = transport.emit(IdeProtocol.error(message))
    override def onTodosChanged(items: List[Todo]): Unit = transport.emit(IdeProtocol.todos(items))
    override def onTitleChanged(title: String): Unit =
      customTitle = Some(Notifier.clean(title)).filter(_.nonEmpty)
      transport.emit(IdeProtocol.title(effectiveTitle))
    override def onFileChanged(change: FileChange): Unit = transport.emit(IdeProtocol.fileChanged(change))
    override def onAgentPrint(agentText: String, userText: String): Unit =
      transport.emit(IdeProtocol.toolPrint(userText, classified = agentText != userText))
    override def onCommandRunning(commandLine: String): Unit = transport.emit(IdeProtocol.commandRunning(commandLine))
    override def onCommandOutput(text: String): Unit = transport.emit(IdeProtocol.commandOutput(text))
    override def onProcessStarted(id: Int, commandLine: String): Unit =
      transport.emit(IdeProtocol.processEvent(s"$$ $commandLine  [p$id started]"))
      scheduleStateEmit()
    override def onProcessInput(id: Int, text: String): Unit =
      transport.emit(IdeProtocol.processEvent(s"p$id > ${text.stripSuffix("\n")}"))
    override def onProcessExited(id: Int, exitCode: Int): Unit =
      transport.emit(IdeProtocol.processEvent(s"[p$id exited $exitCode]"))
      scheduleStateEmit()
    override def onMonitorMessage(id: Int, name: String, text: String): Unit =
      scheduleStateEmit()
      if !transport.isClosing && !monitorsHeld && !transport.isBusy then transport.offerAction(IdeAction.WakeMonitor)
    override def onMonitorEvent(id: Int, text: String): Unit =
      transport.emit(IdeProtocol.processEvent(s"[m$id $text]"))
      scheduleStateEmit()
    override def onBackgroundChanged(processes: Int, monitors: Int): Unit = scheduleStateEmit()
    override def onSkillsChanged(): Unit =
      refreshSkills()
      scheduleStateEmit()
    override def onSuggestion(text: Option[String]): Unit = transport.emit(IdeProtocol.suggestion(text))

  private val runtime: SessionCore.Runtime = SessionCore.Runtime(
    args = args,
    cwd = cwd,
    globalDir = globalDir,
    configuration = configuration,
    models = models,
    initialModel = initialModel,
    initialClassified = initialClassified,
    agentUi = agentUi,
    userPresent = true,
    canPredict = true,
    projectSkillsRoot = projectSkillsRoot,
    memoryStore = memoryStore,
    frontend = frontend,
  )

  val policy: Policy = runtime.policy
  val host: Host = runtime.host
  val sandbox: SandboxRepl = runtime.sandbox
  val agent: Agent = runtime.agent
  val predictor: InputPredictor = runtime.predictor

  private val state = IdeStatePublisher(
    cwd = cwd,
    globalPath = globalPath,
    autoSaveFile = autoSaveFile,
    approveAll = args.approveAll,
    startupConfig = config,
    conventions = runtime.conventions,
    models = models,
    policy = policy,
    host = host,
    agent = agent,
    transport = transport,
    onboarding = onboarding,
    allSkills = () => cachedAllSkills,
    monitorsHeld = () => monitorsHeld,
    effectiveTitle = () => effectiveTitle,
  )

  private val modelActions = IdeModelActions(
    cwd = cwd,
    globalDir = globalDir,
    globalPath = globalPath,
    models = models,
    policy = policy,
    sandbox = sandbox,
    agent = agent,
    predictor = predictor,
    transport = transport,
    onboarding = onboarding,
    state = state,
    refreshSkills = () => { val _ = refreshSkills() },
  )

  private val sessionOps: IdeCommands.SessionOps = new IdeCommands.SessionOps:
    def cachedAllSkills: List[Skill] = IdeSession.this.cachedAllSkills
    def refreshSkills(): List[Skill] = IdeSession.this.refreshSkills()
    def effectiveTitle: String = IdeSession.this.effectiveTitle
    def setTitle(title: String): Unit = frontend.onTitleChanged(title)
    def runSkillTurn(prompt: String, displayInput: String, generation: Long): Unit =
      monitorsHeld = false
      afterTurn(runTurn(prompt, "skill", generation, displayInput = Some(displayInput)))
    def runUserScala(code: String, generation: Long): Unit = IdeSession.this.runUserScala(code, generation)
    def newSession(): Unit = IdeSession.this.newSession()
    def resetRepl(): Unit = IdeSession.this.resetRepl()
    def compact(instructions: String, generation: Long): Unit = IdeSession.this.compact(instructions, generation)
    def saveSession(arg: String): Unit = IdeSession.this.saveSession(arg)
    def listSessions(requestId: Option[String]): Unit = IdeSession.this.listSessions(requestId)
    def resumeSession(arg: String): Unit = IdeSession.this.resumeSession(arg)

  private val commands = IdeCommands(
    cwd = cwd,
    globalDir = globalDir,
    globalPath = globalPath,
    projectSkillsRoot = projectSkillsRoot,
    startupConfig = config,
    models = models,
    policy = policy,
    host = host,
    sandbox = sandbox,
    agent = agent,
    predictor = predictor,
    memoryStore = memoryStore,
    transport = transport,
    state = state,
    modelActions = modelActions,
    ops = sessionOps,
  )

  stateRef.set(state)
  state.start()

  private def hasPendingInput: Boolean =
    agent.queuedInputCount > 0 || (!monitorsHeld && agent.monitorMessageCount > 0)

  // ── IdeTransport.SessionControl ───────────────────────────────────

  def interruptActive(): Unit =
    agent.interrupt()
    sandbox.interrupt()

  def steer(line: String, images: List[ImageInput]): Unit =
    if images.isEmpty && SlashCommand.isCommandLine(line) then
      val cmd = line.trim.takeWhile(!_.isWhitespace)
      transport.emit(IdeProtocol.info(s"$cmd was not run: commands run between turns. Cancel the turn first."))
    else
      agent.submit(line, images)
      state.scheduleEmit()

  def revokeGrant(
    kind: Option[String],
    target: Option[String],
    access: Option[String],
    index: Option[Int],
    all: Boolean,
  ): Unit = commands.revokeGrant(kind, target, access, index, all, asyncState = true)

  def killProcess(target: String): Unit = commands.killProcess(target, asyncState = true)

  def stopMonitor(target: String): Unit = commands.stopMonitor(target, asyncState = true)

  def checkPathPolicy(requestId: String, rawPath: String): Unit =
    try
      val canonical = host.canonical(rawPath)
      val perm = policy.effective(ScopeId.Base, canonical)
      val within = PlatformPath.within(canonical, PlatformPath.canonical(cwd))
      transport.emit(
        IdeProtocol.pathPolicyResult(
          requestId = requestId,
          path = rawPath,
          classified = perm.classified,
          access = perm.access.label,
          locked = perm.locked,
          withinWorkspace = within,
        )
      )
    catch
      case NonFatal(_) =>
        transport.emit(
          IdeProtocol.pathPolicyResult(
            requestId = requestId,
            path = rawPath,
            classified = false,
            access = "none",
            locked = false,
            withinWorkspace = false,
          )
        )

  // ── lifecycle & main loop ─────────────────────────────────────────

  def start(): Unit =
    agentUi.onToolCompleted = () => state.scheduleEmit()
    agentUi.onConfirmMoreToolCalls = (used, budget) =>
      sandbox.withClockPaused:
        transport.requestPopup("continue_response", Some(transport.activeGeneration))(id =>
          IdeProtocol.continueRequest(id, used, budget)
        )
          .flatMap(_.value.get("allow").flatMap(_.boolOpt))
          .getOrElse(false)
    state.emitReady()
    state.refreshCatalogsAsync()
    SessionCommands.startInteractive(
      autoSaveFile,
      cwd,
      globalDir,
      models,
      restoreSession,
      msg => transport.emit(IdeProtocol.warn(msg)),
      msg =>
        transport.emit(IdeProtocol.success(msg))
        state.emitState(),
    ): (_, rememberLabel) =>
      transport.requestPopup("ask_response", Some(transport.activeGeneration))(id =>
        IdeProtocol.startupRequest(id, rememberLabel)
      ).flatMap: reply =>
        reply.value.get("answer").flatMap(_.strOpt).map: answer =>
          (answer, reply.value.get("remember").flatMap(_.boolOpt).contains(true))
    sandbox.warm()
    host.commandSandbox.notice.foreach(message => transport.emit(IdeProtocol.info(message)))
    SessionCore.warnIfCwdUnreadable(
      policy,
      cwd,
      "Initialize a project config (.atc/config.json) or add a rule to ~/.atc/config.json.",
      msg => transport.emit(IdeProtocol.info(msg)),
    )

  def loop(): Unit =
    var running = true
    while running && !transport.isClosing do
      if hasPendingInput then
        val source = if agent.queuedInputCount > 0 then "steer" else "monitor"
        afterTurn(runTurn("", source, transport.currentGeneration))
      else
        val action = transport.takeAction()
        if transport.isClosing || action == IdeAction.Quit then running = false
        else
          try running = handleAction(action)
          catch
            case e: SessionCore.Exit => throw e
            case NonFatal(e) =>
              transport.emit(IdeProtocol.error(Debug.message(e)))
              Debug.trace(e)

  private def handleAction(action: IdeAction): Boolean = action match
    case IdeAction.Quit => false
    case IdeAction.Prompt(text, rawImages, gen) =>
      if transport.isCancelled(gen) then true
      else
        IdeProtocol.parseImagesValue(rawImages, () => transport.isCancelled(gen)) match
          case Left(err) =>
            if !transport.isCancelled(gen) then transport.emit(IdeProtocol.error(err))
            true
          case Right(images) =>
            if transport.isCancelled(gen) then true else dispatchDecodedPrompt(text, images, gen)
    case IdeAction.PromptDecoded(text, images, gen) =>
      if transport.isCancelled(gen) then true else dispatchDecodedPrompt(text, images, gen)
    case IdeAction.RunScala(code, gen) =>
      if !transport.isCancelled(gen) then runUserScala(code, gen)
      true
    case IdeAction.Command(line, gen) =>
      if transport.isCancelled(gen) then true else commands.runSlashCommand(line.trim, gen)
    case IdeAction.SetMode(mode) =>
      modelActions.switchMode(mode); true
    case IdeAction.SetModel(ref, scope) =>
      modelActions.switchModel(ref, scope); true
    case IdeAction.SetEffort(effort, scope) =>
      modelActions.switchEffort(effort, scope); true
    case IdeAction.SetClassifiedModel(ref) =>
      modelActions.switchClassified(ref); true
    case IdeAction.ModelsRefreshed(catalog, result) =>
      modelActions.finishModelRefresh(catalog, result); true
    case probe: IdeAction.ProbeProvider =>
      onboarding.handleProbeProvider(
        probe,
        models.configuration,
        Some(models.lists),
        SessionCore.modelsInUse(models, agent).map(_._1),
        catalog = Some(models.catalog),
        onModelsListUpdated = () =>
          state.bumpListVersion()
          state.scheduleEmit()
        ,
      )
      true
    case save: IdeAction.SaveProvider =>
      modelActions.saveProvider(save); true
    case IdeAction.ToggleProvider(name, enabled) =>
      modelActions.toggleProvider(name, enabled); true
    case IdeAction.ShortlistProviderModels(name, mode, selectedIds) =>
      modelActions.shortlistProviderModels(name, mode, selectedIds); true
    case cfg: IdeAction.ConfigureModel =>
      modelActions.configureModel(cfg); true
    case IdeAction.ChatGptLoginStart(again) =>
      onboarding.startChatGptLogin(again); true
    case IdeAction.ChatGptLoginPaste(url) =>
      onboarding.pasteChatGptLogin(url); true
    case IdeAction.ChatGptLoginCancel =>
      onboarding.closeChatGptLogin(); true
    case IdeAction.ChatGptLoginCompleted(ok, email, err) =>
      transport.emit(IdeProtocol.chatGptLoginResult(ok = ok, email = email, error = err))
      if ok then
        modelActions.reloadModels()
        state.emitState()
      true
    case IdeAction.WriteStarterConfig =>
      if onboarding.writeStarterConfig(onCreated = () => modelActions.reloadModels()) then state.emitState()
      true
    case IdeAction.SkipSetup => true
    case IdeAction.NewSession =>
      newSession(); true
    case IdeAction.ResetRepl =>
      resetRepl(); true
    case IdeAction.Compact(instructions, gen) =>
      if !transport.isCancelled(gen) then compact(instructions, gen)
      true
    case IdeAction.SaveSession(path) =>
      saveSession(path); true
    case IdeAction.ResumeSession(path) =>
      resumeSession(path); true
    case IdeAction.ListSessions(requestId) =>
      listSessions(requestId); true
    case IdeAction.ToggleSkill(name, source, enabled) =>
      commands.toggleSkill(name, source, enabled); true
    case IdeAction.DeleteSkill(name, source) =>
      commands.deleteSkillByName(name, source); true
    case IdeAction.InitProject =>
      if onboarding.initProjectConfig(restartRequired = true) then state.emitState()
      true
    case IdeAction.GetState =>
      state.bumpListVersion()
      refreshSkills()
      state.emitState()
      true
    case IdeAction.WakeMonitor =>
      if !transport.isClosing && hasPendingInput then
        val source = if agent.queuedInputCount > 0 then "steer" else "monitor"
        afterTurn(runTurn("", source, transport.currentGeneration))
      true

  private def dispatchDecodedPrompt(text: String, images: List[ImageInput], gen: Long): Boolean =
    val trimmed = text.trim
    if trimmed.isEmpty && images.isEmpty then true
    else if images.isEmpty && SlashCommand.isCommandLine(trimmed) then commands.runSlashCommand(trimmed, gen)
    else
      monitorsHeld = false
      afterTurn(runTurn(text, "user", gen, images = images))
      true

  def shutdown(): Unit =
    def cleanup(action: => Unit): Unit =
      try action
      catch case NonFatal(e) => Debug.trace(e)
    cleanup(state.shutdown())
    cleanup(checkpoint())
    cleanup(predictor.invalidate())
    cleanup(sandbox.close())
    cleanup(host.killProcesses())
    cleanup(host.stopMonitors())
    cleanup(models.close())

  // ── turns, REPL & session lifecycle ───────────────────────────────

  private def discardQueuedSteering(): Unit =
    val queued = agent.takeQueuedInput()
    if queued.nonEmpty then transport.emit(IdeProtocol.info(s"Discarded queued steering: ${queued.mkString("; ")}"))

  private def runTurn(
    input: String,
    source: String,
    generation: Long,
    displayInput: Option[String] = None,
    images: List[ImageInput] = Nil,
  ): TurnOutcome =
    if transport.isCancelled(generation) then TurnOutcome.Interrupted
    else
      predictor.invalidate()
      state.withPublishLock:
        transport.beginTurn(generation)
        transport.emit(IdeProtocol.turnStart(displayInput.getOrElse(input), source, images))
        state.emitStateLocked()
      val started = System.nanoTime()
      val (usageBefore, callsBefore) = (agent.usage, agent.toolCalls)
      var reported = false
      def emitEnd(outcome: TurnOutcome): Unit =
        if !reported then
          reported = true
          if outcome != TurnOutcome.Finished then monitorsHeld = true
          val seconds = (System.nanoTime() - started) / 1e9
          val calls = agent.toolCalls - callsBefore
          val deltaUsage = TokenUsage(
            agent.usage.input - usageBefore.input,
            agent.usage.output - usageBefore.output,
            agent.usage.cacheRead - usageBefore.cacheRead,
          )
          // Keep `endTurn` and `turn_end` atomic under `publishLock` so background
          // state publications can never observe `busy == false` ahead of `turn_end`.
          state.withPublishLock:
            transport.endTurn()
            transport.emit(IdeProtocol.turnEnd(outcome, seconds, calls, deltaUsage, agent.contextUsage))
            if outcome == TurnOutcome.Interrupted then discardQueuedSteering()
            state.clearPending()
      try
        val outcome =
          try agent.turn(sandbox.ensure(), input, () => transport.isCancelled(generation), images)
          catch
            case _: CancelledException | _: InterruptedException =>
              Thread.interrupted()
              TurnOutcome.Interrupted
            case NonFatal(e) =>
              transport.emit(IdeProtocol.error(Debug.describe(e)))
              Debug.trace(e)
              TurnOutcome.Failed
        emitEnd(outcome)
        outcome
      finally
        if !reported then state.withPublishLock(transport.endTurn())

  private def afterTurn(outcome: TurnOutcome): Unit =
    if outcome != TurnOutcome.Finished then monitorsHeld = true
    if outcome == TurnOutcome.Interrupted then discardQueuedSteering()
    checkpoint()
    state.emitState()
    if outcome == TurnOutcome.Finished && !hasPendingInput && !transport.isClosing then predictor.start()

  private def runUserScala(code: String, generation: Long): Unit =
    if code.trim.nonEmpty && !transport.isCancelled(generation) then
      predictor.invalidate()
      state.withPublishLock:
        transport.beginTurn(generation)
        transport.emit(IdeProtocol.turnStart(s"/run $code", "run"))
        state.emitStateLocked()
      val started = System.nanoTime()
      var reported = false
      def emitEnd(outcome: TurnOutcome): Unit =
        if !reported then
          reported = true
          if outcome != TurnOutcome.Finished then monitorsHeld = true
          val seconds = (System.nanoTime() - started) / 1e9
          val turnEnd = IdeProtocol.turnEnd(outcome, seconds, 1, TokenUsage(), agent.contextUsage)
          state.withPublishLock:
            transport.endTurn()
            if outcome == TurnOutcome.Interrupted then discardQueuedSteering()
            transport.emit(turnEnd)
            state.emitStateLocked()
      try
        val outcome =
          try
            val s = sandbox.ensure()
            agentUi.startUserRun(code)
            val (result, decisions) =
              ScalaToolRunner.evaluate(s, policy, agentUi, code, Map.empty, () => transport.isCancelled(generation))
            agent.noteUserRan(code, result, decisions)
            if transport.isCancelled(generation) then TurnOutcome.Interrupted else TurnOutcome.Finished
          catch
            case _: CancelledException | _: InterruptedException =>
              Thread.interrupted()
              transport.emit(IdeProtocol.info("Cancelled."))
              TurnOutcome.Interrupted
            case NonFatal(e) =>
              transport.emit(IdeProtocol.error(Debug.describe(e)))
              Debug.trace(e)
              TurnOutcome.Failed
        emitEnd(outcome)
      finally
        if !reported then state.withPublishLock(transport.endTurn())

  private def startOver(): Boolean =
    SessionCore.startOver(
      predictor,
      sandbox,
      agent,
      host,
      policy,
      afterReset = () =>
        monitorsHeld = false
        transport.emit(IdeProtocol.todos(Nil)),
    )

  private def newSession(): Unit =
    if startOver() then
      frontend.onTitleChanged("")
      try Files.deleteIfExists(autoSaveFile)
      catch case NonFatal(e) => Debug.trace(e)
      refreshSkills()
      transport.emit(IdeProtocol.sessionCleared())
      transport.emit(IdeProtocol.success("new session: conversation, task notes and session grants cleared"))
      state.emitState()

  private def resetRepl(): Unit =
    if SessionCore.restartRepl(sandbox, agent, predictor, "you asked for /reset") then
      transport.emit(IdeProtocol.success("REPL cleared; starts with the next tool call"))
      state.emitState()

  private def compact(instructions: String, generation: Long): Unit =
    if !transport.isCancelled(generation) then
      predictor.invalidate()
      state.withPublishLock:
        transport.beginTurn(generation)
        transport.emit(IdeProtocol.status("compacting context"))
        state.emitStateLocked()
      var finished = false
      var wasCancelled = false
      try
        SessionCommands.describeCompact(agent.compact(instructions, () => transport.isCancelled(generation))) match
          case SessionCommands.CompactNotice.Success(msg) => transport.emit(IdeProtocol.success(msg))
          case SessionCommands.CompactNotice.Info(msg) => transport.emit(IdeProtocol.info(msg))
          case SessionCommands.CompactNotice.Warn(msg) => transport.emit(IdeProtocol.warn(msg))
        finished = true
      catch
        case _: CancelledException | _: InterruptedException =>
          Thread.interrupted()
          wasCancelled = true
          transport.emit(IdeProtocol.info("Compaction cancelled; history unchanged."))
        case NonFatal(e) =>
          transport.emit(IdeProtocol.error(Debug.describe(e)))
          Debug.trace(e)
      finally
        val cancelled = wasCancelled || transport.isCancelled(generation)
        if cancelled then monitorsHeld = true
        state.withPublishLock:
          transport.endTurn()
          if cancelled then discardQueuedSteering()
          state.emitStateLocked()
        if finished && !hasPendingInput && !transport.isClosing then predictor.start()

  private def checkpoint(): Boolean =
    SessionCommands.checkpoint(autoSaveFile, agent, cwd, msg => transport.emit(IdeProtocol.error(msg)), customTitle)

  private def saveSession(arg: String): Unit =
    SessionCommands.save(autoSaveFile, cwd, agent, arg, customTitle) match
      case Right(msg) => transport.emit(IdeProtocol.success(msg))
      case Left(err) => transport.emit(IdeProtocol.error(err))

  private def listSessions(requestId: Option[String]): Unit =
    transport.emit(IdeProtocol.sessionsList(SessionCommands.listOrdered(autoSaveFile), requestId = requestId))

  private def resumeSession(arg: String): Unit =
    try
      val cleaned = SessionStore.unquotePath(arg)
      val target = if cleaned.isEmpty then autoSaveFile else SessionCommands.sessionPath(cwd, cleaned)
      if !Files.exists(target) then
        transport.emit(
          IdeProtocol.info(
            if cleaned.isEmpty then "No saved session for this directory."
            else s"Saved session not found: $cleaned"
          )
        )
      else restoreSession(SessionStore.read(target))
    catch
      case NonFatal(e) =>
        transport.emit(IdeProtocol.error(s"Could not resume session: ${Debug.describe(e)}"))
        Debug.trace(e)

  private def restoreSession(saved: SessionSnapshot): Unit =
    if startOver() then
      refreshSkills()
      val (modelHint, msg) = SessionCommands.restoreInto(saved, models, agent, host)
      transport.emit(IdeProtocol.historyRestored(saved))
      frontend.onTitleChanged(saved.title.getOrElse(""))
      transport.emit(IdeProtocol.todos(saved.todos))
      modelHint.foreach(h => transport.emit(IdeProtocol.info(h)))
      transport.emit(IdeProtocol.success(msg))
      state.emitState()
