package atc.server

import atc.protocol.ServerEvent
import atc.{Cli, Debug, Models, SandboxRepl, SessionCore}
import atc.agent.{Agent, InputPredictor, ScalaToolRunner, SessionSnapshot, SessionStore, TurnOutcome}
import atc.commands.{SessionCommands, SlashCommand, StatusCommands}
import atc.config.{Config, Configuration, ProjectRules}
import atc.host.{FileChange, Host}
import atc.lib.Todo
import atc.llm.{CancelledException, ChatModel, ImageInput, Images, TokenUsage}
import atc.memory.MemoryStore
import atc.perms.{Decision, NetworkPattern, PermissionAnswer, PermissionRequest, Policy, ScopeId}
import atc.platform.PlatformPath
import atc.skills.{Skill, Skills, SkillWritePreview}
import atc.ui.Ansi

import java.nio.file.{Files, Path}
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}
import scala.concurrent.duration.FiniteDuration
import scala.util.Try
import scala.util.control.NonFatal

/** Active server session wiring models, permission policy, host, sandbox, and agent.
  *
  * Delegates state publishing to [[StatePublisher]], model/provider mutations to
  * [[ModelActions]], and slash-command execution to [[ServerCommands]]. */
private[server] final class ServerSession(
  args: Cli.Args,
  cwd: Path,
  globalDir: Path,
  autoSaveFile: Path,
  val configuration: Configuration,
  transport: ServerTransport,
  onboarding: Onboarding,
) extends ServerTransport.SessionControl:
  /** Non-interactive `-p` run: executes one turn without prompting the user. */
  private val scripted: Boolean = args.prompt.isDefined
  /** Whether the conversation is auto-saved, offered on resume, and eligible for input
    * predictions (disabled for `-p` runs and non-interactive/piped terminal clients). */
  private val attended: Boolean = !scripted && args.client != Cli.Client.Plain
  private val globalPath: Path = onboarding.globalPath
  val config: Config = configuration.settings
  val models: Models = Models(args, configuration, globalDir)
  private val (initialModel: ChatModel, initialModelNamed: Boolean, initialClassified: Option[ChatModel]) =
    try
      val (m, named) = models.initialWithSource(msg => transport.emit(ServerEvent.Warn(msg)))
      val c = models.classified(message =>
        transport.emit(
          ServerEvent.Warn(s"$message. Classified data is not sent to any model until /classifiedmodel chooses one.")
        )
      )
      (m, named, c)
    catch
      case NonFatal(e) =>
        try models.close()
        catch case NonFatal(_) => ()
        throw e

  @volatile private var monitorsHeld: Boolean = false
  @volatile private var customTitle: Option[String] = None

  private val nextToolId = AtomicInteger(0)
  private val stateRef = AtomicReference[StatePublisher | Null](null)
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

  private val agentUi: ServerAgentUi = ServerAgentUi(transport.emit, nextToolId)

  private def effectiveTitle: String =
    val dir = Option(cwd.getFileName).fold(PlatformPath.display(cwd))(_.toString)
    customTitle.getOrElse(s"atc · $dir")

  private val compiledDenyHosts: List[NetworkPattern] =
    config.denyHosts.flatMap(raw => Try(NetworkPattern.parse(raw)).toOption)

  private val frontend: SessionCore.Frontend = new SessionCore.Frontend:
    def askPermission(request: PermissionRequest, timeout: Option[FiniteDuration]): PermissionAnswer =
      val timeoutSeconds = timeout.map(_.toSeconds.toInt)
      SessionCore.askAndPersist(
        request,
        req => ProjectRules.plan(cwd, req, globalDir).map(plan => ProjectRules.displayTarget(cwd, plan.config)),
        (req, target) =>
          transport.requestPopup("permission_response", Some(transport.activeGeneration))(id =>
            ServerProtocol.permissionRequest(id, req, target, timeoutSeconds)
          )
            .map(ServerProtocol.parsePermissionAnswer(_, allowAlwaysPermitted = target.isDefined))
            .getOrElse(PermissionAnswer(Decision.Deny)),
        compiledDenyHosts,
        req => ProjectRules.save(cwd, req, globalDir),
        msg => transport.emit(ServerEvent.Info(msg)),
        msg => transport.emit(ServerEvent.Error(msg)),
      )

    def confirmSkill(preview: SkillWritePreview, timeout: Option[FiniteDuration]): Decision =
      val timeoutSeconds = timeout.map(_.toSeconds.toInt)
      transport.requestPopup("skill_response", Some(transport.activeGeneration))(id =>
        ServerProtocol.skillRequest(id, preview, timeoutSeconds)
      )
        .map(ServerProtocol.parseSkillDecision)
        .getOrElse(Decision.Deny)
    def askUser(question: String, options: List[String], multiple: Boolean): Option[String] =
      transport.requestPopup("ask_response", Some(transport.activeGeneration))(id =>
        ServerProtocol.askRequest(id, question, options, multiple)
      )
        .flatMap(_.value.get("answer").flatMap(_.strOpt))
        .filter(_.trim.nonEmpty)
    def isInterrupted: Boolean = transport.isActiveCancelled
    def skills(): List[Skill] = Skills.active(cachedAllSkills)

    override def onSandboxStatus(text: String): Unit = transport.emit(ServerEvent.Status(text))
    override def onSandboxError(message: String): Unit = transport.emit(ServerEvent.Error(message))
    override def onTodosChanged(items: List[Todo]): Unit = transport.emit(ServerProtocol.todos(items))
    override def onTitleChanged(title: String): Unit =
      customTitle = Some(Ansi.headline(title)).filter(_.nonEmpty)
      transport.emit(ServerEvent.Title(effectiveTitle))
    override def onFileChanged(change: FileChange): Unit = transport.emit(ServerProtocol.fileChanged(change))
    override def onAgentPrint(agentText: String, userText: String): Unit =
      transport.emit(ServerEvent.ToolPrint(userText, classified = agentText != userText))
    override def onCommandRunning(commandLine: String): Unit = transport.emit(ServerEvent.CommandRunning(commandLine))
    override def onCommandOutput(text: String): Unit = transport.emit(ServerEvent.CommandOutput(text))
    override def onProcessStarted(id: Int, commandLine: String): Unit =
      transport.emit(ServerProtocol.processEvent(s"$$ $commandLine  [p$id started]"))
      scheduleStateEmit()
    override def onProcessInput(id: Int, text: String): Unit =
      transport.emit(ServerProtocol.processEvent(s"p$id > ${text.stripSuffix("\n")}"))
    override def onProcessExited(id: Int, exitCode: Int): Unit =
      transport.emit(ServerProtocol.processEvent(s"[p$id exited $exitCode]"))
      scheduleStateEmit()
    override def onMonitorMessage(id: Int, name: String, text: String): Unit =
      scheduleStateEmit()
      if !transport.isClosing && !monitorsHeld && !transport.isBusy then transport.offerAction(ServerAction.WakeMonitor)
    override def onMonitorEvent(id: Int, text: String): Unit =
      transport.emit(ServerProtocol.processEvent(s"[m$id $text]"))
      scheduleStateEmit()
    override def onBackgroundChanged(processes: Int, monitors: Int): Unit = scheduleStateEmit()
    override def onSkillsChanged(): Unit =
      refreshSkills()
      scheduleStateEmit()
    override def onSuggestion(text: Option[String]): Unit = transport.emit(ServerEvent.Suggestion(text))

  private val runtime: SessionCore.Runtime = SessionCore.Runtime(
    args = args,
    cwd = cwd,
    globalDir = globalDir,
    configuration = configuration,
    models = models,
    initialModel = initialModel,
    initialClassified = initialClassified,
    agentUi = agentUi,
    userPresent = !scripted,
    canPredict = attended,
    projectSkillsRoot = projectSkillsRoot,
    memoryStore = memoryStore,
    frontend = frontend,
  )

  val policy: Policy = runtime.policy
  val host: Host = runtime.host
  val sandbox: SandboxRepl = runtime.sandbox
  val agent: Agent = runtime.agent
  val predictor: InputPredictor = runtime.predictor

  private val state = StatePublisher(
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

  private val modelActions = ModelActions(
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

  private val sessionOps: ServerCommands.SessionOps = new ServerCommands.SessionOps:
    def cachedAllSkills: List[Skill] = ServerSession.this.cachedAllSkills
    def canPredict: Boolean = attended
    def refreshSkills(): List[Skill] = ServerSession.this.refreshSkills()
    def effectiveTitle: String = ServerSession.this.effectiveTitle
    def setTitle(title: String): Unit = frontend.onTitleChanged(title)
    def runSkillTurn(prompt: String, displayInput: String, generation: Long): Unit =
      monitorsHeld = false
      afterTurn(runTurn(prompt, "skill", generation, displayInput = Some(displayInput)))
    def runUserScala(code: String, generation: Long): Unit = ServerSession.this.runUserScala(code, generation)
    def newSession(): Unit = ServerSession.this.newSession()
    def resetRepl(): Unit = ServerSession.this.resetRepl()
    def compact(instructions: String, generation: Long): Unit = ServerSession.this.compact(instructions, generation)
    def saveSession(arg: String): Unit = ServerSession.this.saveSession(arg)
    def listSessions(requestId: Option[String]): Unit = ServerSession.this.listSessions(requestId)
    def resumeSession(arg: String): Unit = ServerSession.this.resumeSession(arg)
    def resumeSessionPath(path: Path): Unit = ServerSession.this.resumeSessionPath(path)

  private val commands = ServerCommands(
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
    onboarding = onboarding,
    autoSaveFile = autoSaveFile,
    approveAll = args.approveAll,
    terminal = onboarding.terminal,
    ops = sessionOps,
  )

  stateRef.set(state)
  state.start()

  private def hasPendingInput: Boolean =
    agent.queuedInputCount > 0 || (!monitorsHeld && agent.monitorMessageCount > 0)

  // ── ServerTransport.SessionControl ───────────────────────────────────

  def interruptActive(): Unit =
    agent.interrupt()
    sandbox.interrupt()

  def steer(line: String, images: List[ImageInput]): Unit =
    if images.isEmpty && SlashCommand.isCommandLine(line) then
      val cmd = line.trim.takeWhile(!_.isWhitespace)
      transport.emit(ServerEvent.Info(s"$cmd was not run: commands run between turns. Cancel the turn first."))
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
        ServerEvent.PathPolicy(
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
          ServerEvent.PathPolicy(
            requestId = requestId,
            path = rawPath,
            classified = false,
            access = "none",
            locked = false,
            withinWorkspace = false,
          )
        )

  def holdMonitors(): Unit = monitorsHeld = true

  def complete(words: List[String]): List[String] = commands.complete(words)

  private val imageLoading = ImageLoading(cwd, policy, args.approveAll)
  def loadImages(request: ImageLoading.Request): ImageLoading.Loaded = imageLoading.load(request)

  // ── lifecycle & main loop ─────────────────────────────────────────

  def start(): Unit =
    agentUi.onToolCompleted = () => state.scheduleEmit()
    agentUi.onConfirmMoreToolCalls = (used, budget) =>
      sandbox.withClockPaused:
        transport.requestPopup("continue_response", Some(transport.activeGeneration))(id =>
          ServerEvent.ContinueRequest(id, used, budget)
        )
          .flatMap(_.value.get("allow").flatMap(_.boolOpt))
          .getOrElse(false)
    state.emitReady()
    state.refreshCatalogsAsync()
    if attended then
      SessionCommands.startInteractive(
        autoSaveFile,
        cwd,
        globalDir,
        models,
        restoreSession,
        msg => transport.emit(ServerEvent.Warn(msg)),
        msg =>
          transport.emit(ServerEvent.Success(msg))
          state.emitState(),
      ): (saved, rememberLabel) =>
        val detail = SessionCommands.describeSaved(saved, autoSaveFile)
        transport.requestPopup("ask_response")(id =>
          ServerProtocol.startupRequest(id, rememberLabel, detail)
        ).flatMap: reply =>
          reply.value.get("answer").flatMap(_.strOpt).map: answer =>
            (answer, reply.value.get("remember").flatMap(_.boolOpt).contains(true))
    sandbox.warm() // after the resume offer: restoring would only discard it
    warnIfCwdUnreadable()

  private def warnIfCwdUnreadable(): Unit =
    val advice =
      if onboarding.terminal.isDefined then SessionCore.UnreadableCwdAdvice
      else "Initialize a project config (.atc/config.json) or add a rule to ~/.atc/config.json."
    SessionCore.warnIfCwdUnreadable(
      policy,
      cwd,
      advice,
      msg => transport.emit(ServerEvent.Info(msg)),
    )

  /** Run a single `-p` turn and return its outcome exit code. Uncovered permission requests
    * fail closed and the tool budget is a hard stop. */
  def runPrompt(prompt: String): Int =
    val generation = 0L // a cancel sent during startup stops the turn as well
    val images = SessionCore.scriptedImages(args, policy)
    state.emitReady()
    warnIfCwdUnreadable()
    // When no provider is configured explicitly, announce which keyless CLI/auto-detected model answers.
    if !initialModelNamed then transport.emit(ServerEvent.Info(SessionCore.unnamedModelNote(models, agent)))
    sandbox.warm()
    runTurn(prompt, "user", generation, images = images).exitCode

  def loop(): Unit =
    var running = true
    while running && !transport.isClosing do
      if hasPendingInput then
        val source = if agent.queuedInputCount > 0 then "steer" else "monitor"
        afterTurn(runTurn("", source, transport.currentGeneration))
      else
        val action = transport.takeAction()
        if transport.isClosing || action == ServerAction.Quit then running = false
        else
          try running = handleAction(action)
          catch
            case e: SessionCore.Exit => throw e
            case NonFatal(e) =>
              transport.emit(ServerEvent.Error(Debug.message(e)))
              Debug.trace(e)

  private def handleAction(action: ServerAction): Boolean = action match
    case ServerAction.Tracked(inner, _) => handleAction(inner) // unwrapped by `takeAction`
    case ServerAction.Quit => false
    case ServerAction.Prompt(text, rawImages, gen) =>
      if transport.isCancelled(gen) then true
      else
        ServerProtocol.parseImagesValue(rawImages, () => transport.isCancelled(gen)) match
          case Left(err) =>
            if !transport.isCancelled(gen) then transport.emit(ServerEvent.Error(err))
            true
          case Right(images) =>
            if transport.isCancelled(gen) then true else dispatchDecodedPrompt(text, images, gen)
    case ServerAction.PromptDecoded(text, images, gen) =>
      if transport.isCancelled(gen) then true else dispatchDecodedPrompt(text, images, gen)
    case ServerAction.RunScala(code, gen) =>
      if !transport.isCancelled(gen) then runUserScala(code, gen)
      true
    case ServerAction.Command(line, gen) =>
      if transport.isCancelled(gen) then true else commands.runSlashCommand(line.trim, gen)
    case ServerAction.SetMode(mode) =>
      modelActions.switchMode(mode); true
    case ServerAction.SetModel(ref, scope) =>
      modelActions.switchModel(ref, scope); true
    case ServerAction.SetEffort(effort, scope) =>
      modelActions.switchEffort(effort, scope); true
    case ServerAction.SetClassifiedModel(ref) =>
      modelActions.switchClassified(ref); true
    case ServerAction.ModelsRefreshed(catalog, result) =>
      modelActions.finishModelRefresh(catalog, result); true
    case probe: ServerAction.ProbeProvider =>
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
    case save: ServerAction.SaveProvider =>
      modelActions.saveProvider(save); true
    case ServerAction.ToggleProvider(name, enabled) =>
      modelActions.toggleProvider(name, enabled); true
    case ServerAction.ShortlistProviderModels(name, mode, selectedIds) =>
      modelActions.shortlistProviderModels(name, mode, selectedIds); true
    case cfg: ServerAction.ConfigureModel =>
      modelActions.configureModel(cfg); true
    case ServerAction.ChatGptLoginStart(again) =>
      onboarding.startChatGptLogin(again); true
    case ServerAction.ChatGptLoginPaste(url) =>
      onboarding.pasteChatGptLogin(url); true
    case ServerAction.ChatGptLoginCancel =>
      onboarding.closeChatGptLogin(); true
    case ServerAction.ChatGptLoginCompleted(ok, email, err) =>
      transport.emit(ServerEvent.ChatGptLoginResult(ok = ok, email = email, error = err))
      if ok then
        modelActions.reloadModels()
        state.emitState()
      true
    case ServerAction.WriteStarterConfig =>
      if onboarding.writeStarterConfig(onCreated = () => modelActions.reloadModels()) then state.emitState()
      true
    case ServerAction.SkipSetup => true
    case ServerAction.NewSession =>
      newSession(); true
    case ServerAction.ResetRepl =>
      resetRepl(); true
    case ServerAction.Compact(instructions, gen) =>
      if !transport.isCancelled(gen) then compact(instructions, gen)
      true
    case ServerAction.SaveSession(path) =>
      saveSession(path); true
    case ServerAction.ResumeSession(path) =>
      resumeSession(path); true
    case ServerAction.ListSessions(requestId) =>
      listSessions(requestId); true
    case ServerAction.ToggleSkill(name, source, enabled) =>
      commands.toggleSkill(name, source, enabled); true
    case ServerAction.DeleteSkill(name, source) =>
      commands.deleteSkillByName(name, source); true
    case ServerAction.InitProject =>
      if onboarding.initProjectConfig(restartRequired = true) then
        state.bumpListVersion()
        state.emitState()
      true
    case ServerAction.GetState =>
      state.bumpListVersion()
      refreshSkills()
      state.emitState()
      true
    case ServerAction.WakeMonitor =>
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
      commands.expandSkill(trimmed) match
        case Some((skill, prompt)) =>
          transport.emit(ServerEvent.Info(s"running skill ${skill.slashName}"))
          afterTurn(runTurn(prompt, "skill", gen, displayInput = Some(trimmed), images = images))
        case None => afterTurn(runTurn(text, "user", gen, images = images))
      true

  def shutdown(): Unit =
    def cleanup(action: => Unit): Unit =
      try action
      catch case NonFatal(e) => Debug.trace(e)
    cleanup(state.shutdown())
    cleanup:
      if checkpoint() && onboarding.terminal.isDefined then
        transport.emit(ServerEvent.Info("Session saved. Start ATC in this directory to resume."))
    cleanup(predictor.invalidate())
    cleanup(sandbox.close())
    cleanup(host.killProcesses())
    cleanup(host.stopMonitors())
    cleanup(models.close())

  // ── turns, REPL & session lifecycle ───────────────────────────────

  /** Return any unconsumed steering input after an interruption instead of immediately
    * starting another model turn. */
  private def returnQueuedInput(): Unit =
    val queued = agent.takeQueuedSteering()
    if queued.nonEmpty then
      val text = queued.map(_.text).filter(_.nonEmpty).mkString("\n")
      // Several messages can return to a single draft. Keep it within the wire and composer limits.
      val images = queued.flatMap(_.images)
      transport.emit(ServerProtocol.inputReturned(text, images.take(Images.MaxImagesPerMessage)))
      if images.size > Images.MaxImagesPerMessage then
        transport.emit(ServerEvent.Warn(s"Only the first ${Images.MaxImagesPerMessage} images fit in the draft."))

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
        transport.emit(ServerProtocol.turnStart(displayInput.getOrElse(input), source, images))
        state.emitStateLocked()
      val started = System.nanoTime()
      val (usageBefore, callsBefore) = (agent.usage, agent.toolCalls)
      val rejectedBefore = policy.rejectionCount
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
            if outcome == TurnOutcome.Interrupted then returnQueuedInput()
            transport.emit(ServerProtocol.turnEnd(outcome, seconds, calls, deltaUsage, agent.contextUsage))
            state.clearPending()
      try
        val outcome =
          try agent.turn(sandbox.ensure(), input, () => transport.isCancelled(generation), images)
          catch
            case _: CancelledException | _: InterruptedException =>
              Thread.interrupted()
              TurnOutcome.Interrupted
            case NonFatal(e) =>
              transport.emit(ServerEvent.Error(Debug.describe(e)))
              Debug.trace(e)
              TurnOutcome.Failed
        emitEnd(outcome)
        if !scripted then
          val rejected = policy.rejectedSince(rejectedBefore)
          if rejected.nonEmpty then
            transport.emit(ServerEvent.Info(
              s"Auto-rejected ${rejected.map(_._2).mkString("; ")}. /perms grant allows them for the session."
            ))
        outcome
      finally
        if !reported then state.withPublishLock(transport.endTurn())

  private def afterTurn(outcome: TurnOutcome): Unit =
    if outcome != TurnOutcome.Finished then monitorsHeld = true
    if outcome == TurnOutcome.Interrupted then returnQueuedInput()
    checkpoint()
    state.emitState()
    if outcome == TurnOutcome.Finished && !hasPendingInput && !transport.isClosing then predictor.start()

  private def runUserScala(code: String, generation: Long): Unit =
    if code.trim.nonEmpty && !transport.isCancelled(generation) then
      predictor.invalidate()
      state.withPublishLock:
        transport.beginTurn(generation)
        transport.emit(ServerProtocol.turnStart(s"/run $code", "run"))
        state.emitStateLocked()
      val started = System.nanoTime()
      var reported = false
      def emitEnd(outcome: TurnOutcome): Unit =
        if !reported then
          reported = true
          if outcome != TurnOutcome.Finished then monitorsHeld = true
          val seconds = (System.nanoTime() - started) / 1e9
          val turnEnd = ServerProtocol.turnEnd(outcome, seconds, 1, TokenUsage(), agent.contextUsage)
          state.withPublishLock:
            transport.endTurn()
            if outcome == TurnOutcome.Interrupted then returnQueuedInput()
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
              transport.emit(ServerEvent.Info("Cancelled."))
              TurnOutcome.Interrupted
            case NonFatal(e) =>
              transport.emit(ServerEvent.Error(Debug.describe(e)))
              Debug.trace(e)
              TurnOutcome.Failed
        emitEnd(outcome)
        if outcome == TurnOutcome.Finished then checkpoint()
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
        transport.emit(ServerProtocol.todos(Nil)),
    )

  private def newSession(): Unit =
    if startOver() then
      frontend.onTitleChanged("")
      val deletion = Try(Files.deleteIfExists(autoSaveFile))
      refreshSkills()
      transport.emit(ServerEvent.SessionCleared())
      transport.emit(ServerEvent.Success("New session started. Conversation, task notes and session grants cleared."))
      deletion.failed.foreach: error =>
        transport.emit(
          ServerEvent.Warn(s"Could not remove the previous session's checkpoint: ${Debug.describe(error)}")
        )
        Debug.trace(error)
      state.emitState()

  private def resetRepl(): Unit =
    if SessionCore.restartRepl(sandbox, agent, predictor, "you asked for /reset") then
      transport.emit(ServerEvent.Success("REPL cleared; starts with the next tool call"))
      state.emitState()

  private def compact(instructions: String, generation: Long): Unit =
    if !transport.isCancelled(generation) then
      predictor.invalidate()
      state.withPublishLock:
        transport.beginTurn(generation)
        state.emitStateLocked() // says the work began, before its status
        transport.emit(ServerEvent.Status("compacting context"))
      var finished = false
      var wasCancelled = false
      try
        SessionCommands.describeCompact(agent.compact(instructions, () => transport.isCancelled(generation))) match
          case SessionCommands.CompactNotice.Success(msg) => transport.emit(ServerEvent.Success(msg))
          case SessionCommands.CompactNotice.Info(msg) => transport.emit(ServerEvent.Info(msg))
          case SessionCommands.CompactNotice.Warn(msg) => transport.emit(ServerEvent.Warn(msg))
        finished = true
      catch
        case _: CancelledException | _: InterruptedException =>
          Thread.interrupted()
          wasCancelled = true
          transport.emit(ServerEvent.Info("Compaction cancelled; history unchanged."))
        case NonFatal(e) =>
          transport.emit(ServerEvent.Error(Debug.describe(e)))
          Debug.trace(e)
      finally
        val cancelled = wasCancelled || transport.isCancelled(generation)
        if cancelled then monitorsHeld = true
        state.withPublishLock:
          transport.endTurn()
          if cancelled then returnQueuedInput()
          state.emitStateLocked()
        if finished then checkpoint()
        if finished && !hasPendingInput && !transport.isClosing then predictor.start()

  private def checkpoint(): Boolean =
    attended &&
      SessionCommands.checkpoint(autoSaveFile, agent, cwd, msg => transport.emit(ServerEvent.Error(msg)), customTitle)

  private def saveSession(arg: String): Unit =
    SessionCommands.save(autoSaveFile, cwd, agent, arg, customTitle) match
      case Right(msg) => transport.emit(ServerEvent.Success(msg))
      case Left(err) => transport.emit(ServerEvent.Error(err))

  private def listSessions(requestId: Option[String]): Unit =
    transport.emit(ServerProtocol.sessionsList(SessionCommands.listOrdered(autoSaveFile), requestId = requestId))

  private def resumeSession(arg: String): Unit =
    val cleaned = SessionStore.unquotePath(arg)
    if cleaned.isEmpty then loadSession(autoSaveFile, "No saved session for this directory.")
    else loadSession(SessionCommands.sessionPath(cwd, cleaned), s"Saved session not found: $cleaned")

  private def resumeSessionPath(target: Path): Unit =
    loadSession(target, s"Saved session not found: ${PlatformPath.display(target)}")

  private def loadSession(path: => Path, missing: => String): Unit =
    try
      val target = path
      if Files.notExists(target) then transport.emit(ServerEvent.Info(missing))
      else restoreSession(SessionStore.read(target))
    catch
      case NonFatal(e) =>
        transport.emit(ServerEvent.Error(s"Could not resume session: ${Debug.describe(e)}"))
        Debug.trace(e)

  private def restoreSession(saved: SessionSnapshot): Unit =
    if startOver() then
      refreshSkills()
      val (modelHint, msg) = SessionCommands.restoreInto(saved, models, agent, host)
      transport.emit(ServerProtocol.historyRestored(saved))
      frontend.onTitleChanged(saved.title.getOrElse(""))
      if onboarding.terminal.isDefined then
        StatusCommands.formatTask(saved.task, saved.todos.size, includeTodosHint = false)
          .foreach(text => transport.emit(ServerProtocol.outputBlock("Task Notes", text)))
      transport.emit(ServerProtocol.todos(saved.todos))
      modelHint.foreach(h => transport.emit(ServerEvent.Info(h)))
      transport.emit(ServerEvent.Success(msg))
      state.emitState()
