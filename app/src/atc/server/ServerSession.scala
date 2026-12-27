package atc.server

import atc.protocol.ServerEvent
import atc.{Cli, Debug, SessionCore}
import atc.agent.{ScalaToolRunner, SessionSnapshot, SessionStore, TurnOutcome}
import atc.commands.{SessionCommands, SlashCommand, StatusCommands}
import atc.config.Configuration
import atc.host.FileChange
import atc.lib.Todo
import atc.llm.{CancelledException, ImageInput, Images, TokenUsage}
import atc.perms.{Decision, PermissionAnswer, PermissionRequest, ScopeId}
import atc.platform.PlatformPath
import atc.skills.SkillWritePreview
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
  globalDir: Path,
  autoSaveFile: Path,
  configuration: Configuration,
  transport: ServerTransport,
  onboarding: Onboarding,
) extends ServerTransport.SessionControl, ServerCommands.SessionOps:
  private val cwd = args.cwd
  @volatile private var monitorsHeld: Boolean = false
  @volatile private var customTitle: Option[String] = None

  private val stateRef = AtomicReference[StatePublisher | Null](null)
  private def scheduleStateEmit(): Unit = Option(stateRef.get()).foreach(_.scheduleEmit())

  private val agentUi = ServerAgentUi(transport.emit, AtomicInteger(0))

  def setTitle(title: String): Unit = frontend.onTitleChanged(title)

  def effectiveTitle: String =
    val dir = Option(cwd.getFileName).fold(PlatformPath.display(cwd))(_.toString)
    customTitle.getOrElse(s"atc · $dir")

  private val frontend: SessionCore.Frontend = new SessionCore.Frontend:
    override def askPermission(
      request: PermissionRequest,
      target: Option[String],
      timeout: Option[FiniteDuration],
    ): PermissionAnswer =
      transport.requestPopup("permission_response", Some(transport.activeGeneration))(id =>
        ServerProtocol.permissionRequest(id, request, target, timeout.map(_.toSeconds.toInt))
      )
        .map(ServerProtocol.parsePermissionAnswer(_, allowAlwaysPermitted = target.isDefined))
        .getOrElse(PermissionAnswer(Decision.Deny))

    override def confirmSkill(preview: SkillWritePreview, timeout: Option[FiniteDuration]): Decision =
      transport.requestPopup("skill_response", Some(transport.activeGeneration))(id =>
        ServerProtocol.skillRequest(id, preview, timeout.map(_.toSeconds.toInt))
      )
        .map(ServerProtocol.parseSkillDecision)
        .getOrElse(Decision.Deny)

    override def askUser(question: String, options: List[String], multiple: Boolean): Option[String] =
      transport.requestPopup("ask_response", Some(transport.activeGeneration))(id =>
        ServerProtocol.askRequest(id, question, options, multiple)
      )
        .flatMap(_.value.get("answer").flatMap(_.strOpt))
        .filter(_.trim.nonEmpty)
    override def isInterrupted: Boolean = transport.isActiveCancelled

    def onError(message: String): Unit = transport.emit(ServerEvent.Error(message))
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
    override def onSkillsChanged(): Unit = scheduleStateEmit()
    override def onSuggestion(text: Option[String]): Unit = transport.emit(ServerEvent.Suggestion(text))

  private val runtime: SessionCore.Runtime =
    SessionCore.Runtime.open(args, globalDir, configuration, agentUi, frontend, agentUi.warn)
  import runtime.{agent, attended, host, models, policy, predictor, refreshSkills, sandbox, scripted}

  private val state = StatePublisher(
    runtime = runtime,
    autoSaveFile = autoSaveFile,
    transport = transport,
    onboarding = onboarding,
    monitorsHeld = () => monitorsHeld,
    effectiveTitle = () => effectiveTitle,
  )

  private val modelActions = ModelActions(runtime, transport, onboarding, state)

  private val commands = ServerCommands(runtime, transport, state, modelActions, onboarding, autoSaveFile, this)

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
    runtime.announceModel()
    sandbox.warm()
    runTurn(prompt, "user", generation, images = images).exitCode

  def loop(): Unit =
    var running = true
    while running && !transport.isClosing do
      // Finish queued input before takeAction acknowledges the previous request.
      val action = if hasPendingInput then ServerAction.WakeMonitor else transport.takeAction()
      if !transport.isClosing then
        try running = handleAction(action)
        catch
          case e: SessionCore.Exit => throw e
          case NonFatal(e) =>
            transport.emit(ServerEvent.Error(Debug.message(e)))
            Debug.trace(e)

  /** Only quit and slash commands (including those sent as prompts) can end the loop. */
  private def handleAction(action: ServerAction): Boolean =
    var keepRunning = true
    action match
      case ServerAction.Tracked(inner, _) => keepRunning = handleAction(inner)
      case ServerAction.Quit => keepRunning = false
      case ServerAction.Prompt(text, rawImages, gen) =>
        if !transport.isCancelled(gen) then
          ServerProtocol.parseImagesValue(rawImages, () => transport.isCancelled(gen)) match
            case Left(err) =>
              if !transport.isCancelled(gen) then transport.emit(ServerEvent.Error(err))
            case Right(images) => keepRunning = dispatchDecodedPrompt(text, images, gen)
      case ServerAction.PromptDecoded(text, images, gen) => keepRunning = dispatchDecodedPrompt(text, images, gen)
      case ServerAction.Command(line, gen) =>
        if !transport.isCancelled(gen) then keepRunning = commands.runSlashCommand(line.trim, gen)
      case ServerAction.RunScala(code, gen) => runUserScala(code, gen)
      case ServerAction.SetMode(mode) => modelActions.switchMode(mode)
      case ServerAction.SetModel(ref, scope) => modelActions.switchModel(ref, scope)
      case ServerAction.SetEffort(effort, scope) => modelActions.switchEffort(effort, scope)
      case ServerAction.SetClassifiedModel(ref) => modelActions.switchClassified(ref)
      case ServerAction.ModelsRefreshed(catalog, result) => modelActions.finishModelRefresh(catalog, result)
      case probe: ServerAction.ProbeProvider =>
        onboarding.handleProbeProvider(
          probe,
          models.configuration,
          Some(models.lists),
          SessionCore.modelsInUse(models, agent).map(_._1),
          catalog = Some(models.catalog),
          onModelsListUpdated = state.onCatalogUpdate,
        )
      case save: ServerAction.SaveProvider => modelActions.saveProvider(save)
      case ServerAction.ToggleProvider(name, enabled) => modelActions.toggleProvider(name, enabled)
      case ServerAction.RemoveProvider(name) => modelActions.removeProvider(name)
      case ServerAction.ShortlistProviderModels(name, mode, selectedIds) =>
        modelActions.shortlistProviderModels(name, mode, selectedIds)
      case cfg: ServerAction.ConfigureModel => modelActions.configureModel(cfg)
      case ServerAction.ChatGptLoginStart(again) => onboarding.startChatGptLogin(again)
      case ServerAction.ChatGptLoginPaste(url) => onboarding.pasteChatGptLogin(url)
      case ServerAction.ChatGptLoginCancel => onboarding.closeChatGptLogin()
      case ServerAction.ChatGptLoginCompleted(ok, email, err) =>
        transport.emit(ServerEvent.ChatGptLoginResult(ok = ok, email = email, error = err))
        if ok then
          modelActions.reloadModels()
          state.emitState()
      case ServerAction.WriteStarterConfig =>
        if onboarding.writeStarterConfig(onCreated = modelActions.reloadModels) then state.emitState()
      case ServerAction.SkipSetup => ()
      case ServerAction.NewSession => newSession()
      case ServerAction.ResetRepl => resetRepl()
      case ServerAction.Compact(instructions, gen) => compact(instructions, gen)
      case ServerAction.SaveSession(path) => saveSession(path)
      case ServerAction.ResumeSession(path) => resumeSession(path)
      case ServerAction.ListSessions(requestId) => listSessions(requestId)
      case ServerAction.ToggleSkill(name, source, enabled) => commands.toggleSkill(name, source, enabled)
      case ServerAction.DeleteSkill(name, source) => commands.deleteSkillByName(name, source)
      case ServerAction.InitProject =>
        if onboarding.initProjectConfig(restartRequired = true) then
          state.bumpListVersion()
          state.emitState()
      case ServerAction.GetState =>
        state.bumpListVersion()
        refreshSkills()
        state.emitState()
      case ServerAction.WakeMonitor =>
        if hasPendingInput then
          val source = if agent.queuedInputCount > 0 then "steer" else "monitor"
          runTurn("", source, transport.currentGeneration)
    keepRunning

  private def dispatchDecodedPrompt(text: String, images: List[ImageInput], gen: Long): Boolean =
    val trimmed = text.trim
    if transport.isCancelled(gen) || (trimmed.isEmpty && images.isEmpty) then true
    else if images.isEmpty && SlashCommand.isCommandLine(trimmed) then commands.runSlashCommand(trimmed, gen)
    else
      commands.expandSkill(trimmed) match
        case Some((skill, prompt)) =>
          transport.emit(ServerEvent.Info(s"running skill ${skill.slashName}"))
          runSkillTurn(prompt, trimmed, gen, images)
        case None =>
          monitorsHeld = false
          runTurn(text, "user", gen, images = images)
      true

  def shutdown(): Unit =
    import SessionCore.cleanup
    cleanup(state.shutdown())
    cleanup:
      if checkpoint() && onboarding.terminal.isDefined then
        transport.emit(ServerEvent.Info("Session saved. Start ATC in this directory to resume."))
    runtime.close()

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

  /** Both agent turns and /run are busy until their turn_end event. Only the
    * session loop changes the busy flag. Background state publishers share its lock. */
  private def withTurn(generation: Long, start: => ServerEvent.TurnStart, userRun: Boolean = false)(
    body: => TurnOutcome
  ): TurnOutcome =
    predictor.invalidate()
    try
      state.withPublishLock:
        transport.beginTurn(generation)
        transport.emit(start)
        state.emitStateLocked()
      val started = System.nanoTime()
      val usageBefore = agent.usage
      val callsBefore = agent.toolCalls
      val outcome =
        runtime.turnOutcome(body, onInterrupted = if userRun then transport.emit(ServerEvent.Info("Cancelled.")))
      if outcome != TurnOutcome.Finished then monitorsHeld = true
      val seconds = (System.nanoTime() - started) / 1e9
      val calls = if userRun then 1 else agent.toolCalls - callsBefore
      val usage = if userRun then TokenUsage() else agent.usage - usageBefore
      // /run publishes its idle snapshot here. Finish disk I/O before taking the publish lock.
      if userRun && outcome == TurnOutcome.Finished then checkpoint()
      state.withPublishLock:
        transport.endTurn()
        if outcome == TurnOutcome.Interrupted then returnQueuedInput()
        transport.emit(ServerProtocol.turnEnd(outcome, seconds, calls, usage, agent.contextUsage))
        // Agent turns publish their idle state after the checkpoint.
        if userRun then state.emitStateLocked() else state.clearPending()
      outcome
    finally
      if transport.isBusy then state.withPublishLock(transport.endTurn())

  private def runTurn(
    input: String,
    source: String,
    generation: Long,
    displayInput: Option[String] = None,
    images: List[ImageInput] = Nil,
  ): TurnOutcome =
    val rejectedBefore = policy.rejectionCount
    val outcome =
      if transport.isCancelled(generation) then
        monitorsHeld = true
        returnQueuedInput()
        TurnOutcome.Interrupted
      else
        withTurn(generation, ServerProtocol.turnStart(displayInput.getOrElse(input), source, images)):
          agent.turn(sandbox.ensure(), input, () => transport.isCancelled(generation), images)
    if !scripted then
      val rejected = policy.rejectedSince(rejectedBefore)
      if rejected.nonEmpty then
        transport.emit(ServerEvent.Info(
          s"Auto-rejected ${rejected.map(_._2).mkString("; ")}. /perms grant allows them for the session."
        ))
      checkpoint()
      state.emitState()
      if outcome == TurnOutcome.Finished && !hasPendingInput && !transport.isClosing then predictor.start()
    outcome

  def runSkillTurn(prompt: String, displayInput: String, generation: Long, images: List[ImageInput]): Unit =
    monitorsHeld = false
    runTurn(prompt, "skill", generation, displayInput = Some(displayInput), images = images)

  def runUserScala(code: String, generation: Long): Unit =
    if code.trim.nonEmpty && !transport.isCancelled(generation) then
      withTurn(generation, ServerProtocol.turnStart(s"/run $code", "run"), userRun = true):
        val session = sandbox.ensure()
        agentUi.startUserRun(code)
        val (result, decisions) =
          ScalaToolRunner.evaluate(session, policy, agentUi, code, Map.empty, () => transport.isCancelled(generation))
        agent.noteUserRan(code, result, decisions)
        if transport.isCancelled(generation) then TurnOutcome.Interrupted else TurnOutcome.Finished

  private def startOver(): Boolean =
    val replaced = runtime.startOver()
    if replaced then
      monitorsHeld = false
      transport.emit(ServerProtocol.todos(Nil))
    replaced

  def newSession(): Unit =
    if startOver() then
      setTitle("")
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

  def resetRepl(): Unit =
    if runtime.restartRepl("you asked for /reset") then
      transport.emit(ServerEvent.Success("REPL cleared; starts with the next tool call"))
      state.emitState()

  def compact(instructions: String, generation: Long): Unit =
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

  def saveSession(arg: String): Unit =
    SessionCommands.save(autoSaveFile, cwd, agent, arg, customTitle) match
      case Right(msg) => transport.emit(ServerEvent.Success(msg))
      case Left(err) => transport.emit(ServerEvent.Error(err))

  def listSessions(requestId: Option[String]): Unit =
    transport.emit(ServerProtocol.sessionsList(SessionCommands.listOrdered(autoSaveFile), requestId = requestId))

  def resumeSession(arg: String): Unit =
    val cleaned = SessionStore.unquotePath(arg)
    if cleaned.isEmpty then loadSession(autoSaveFile, "No saved session for this directory.")
    else loadSession(SessionCommands.sessionPath(cwd, cleaned), s"Saved session not found: $cleaned")

  def resumeSessionPath(target: Path): Unit =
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
      setTitle(saved.title.getOrElse(""))
      if onboarding.terminal.isDefined then
        StatusCommands.formatTask(saved.task, saved.todos.size, includeTodosHint = false)
          .foreach(text => transport.emit(ServerProtocol.outputBlock("Task Notes", text)))
      transport.emit(ServerProtocol.todos(saved.todos))
      modelHint.foreach(h => transport.emit(ServerEvent.Info(h)))
      transport.emit(ServerEvent.Success(msg))
      state.emitState()
