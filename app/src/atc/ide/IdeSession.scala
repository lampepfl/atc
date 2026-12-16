package atc.ide

import atc.{ApiReference, Cli, Debug, Main, Models, SandboxRepl, SessionCore, Threads}
import atc.agent.{
  Agent, AgentUI, InputPredictor, ScalaToolRunner, SessionSnapshot, SessionStore, StreamRate, TurnOutcome
}
import atc.commands.{
  ConfigCommands,
  MemoryCommands,
  ModelCommands,
  SessionCommands,
  SkillCommands,
  SlashCommand,
  StatusCommands,
}
import atc.concurrent.Locks.withLock
import atc.config.{Config, Configuration, ModelCatalog, ModelConfig, ProjectRules, ProviderEdits}
import atc.host.{FileChange, Host}
import atc.ide.IdeProviderEdits.modelEdit
import atc.lib.Todo
import atc.llm.{CancelledException, ChatModel, ImageInput, TokenUsage}
import atc.memory.MemoryStore
import atc.perms.{Decision, PermissionRequest, Policy, ScopeId, SessionGrant}
import atc.platform.PlatformPath
import atc.sandbox.ExecutionResult
import atc.skills.{Skill, SkillManager, Skills, SkillWritePreview}
import atc.ui.{Format, Notifier}

import ox.channels.{Channel, ChannelClosed}

import java.nio.file.{Files, Path}
import java.util.Locale
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicLong, AtomicReference}
import java.util.concurrent.locks.ReentrantLock
import scala.util.Try
import scala.util.control.NonFatal

/** Active IDE session wired with models, permission policy, host, sandbox, and agent.
  *
  * All `state` publications pass through a single serialized publisher with a strictly
  * monotonic `revision` so background updates can never overtake a newer `turn_end` snapshot. */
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

  private final case class StaticStateKey(
    configuration: Configuration,
    catalog: ModelCatalog,
    grantingCatalog: ModelCatalog,
    listVersion: Long,
    modelRef: String,
    classifiedRef: Option[String],
    globalExists: Boolean,
    projectExists: Boolean,
    parentProjectConfig: Option[String],
    chatGptEmail: Option[String],
  )

  private final case class CachedStaticState(
    globalConfigExists: Boolean,
    projectConfigExists: Boolean,
    parentProjectConfig: Option[String],
    providersJson: ujson.Arr,
    presetsJson: ujson.Arr,
    modelsJson: ujson.Arr,
    classifiedModelsJson: ujson.Arr,
  )

  @volatile private var monitorsHeld: Boolean = false
  @volatile private var customTitle: Option[String] = None

  private val nextToolId = AtomicInteger(0)
  private val statePublishLock = ReentrantLock()
  private val staticCacheLock = ReentrantLock()
  private val listVersion = AtomicLong(0L)
  private final case class ModelRefresh(running: Boolean, message: String, warning: Boolean = false)
  @volatile private var modelRefresh: Option[ModelRefresh] = None
  private var cachedStatic: Option[(StaticStateKey, CachedStaticState)] = None
  private var stateRevision: Long = 0L
  private val stateEmitPending = AtomicBoolean(false)
  private val stateSignals = Channel.unlimited[Unit]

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

  private val projectSkillsRoot: Path = Skills.projectRoot(cwd, globalDir)
  private val memoryStore: MemoryStore = MemoryStore(globalDir, projectSkillsRoot)
  private def loadAllSkills(): List[Skill] =
    Skills.loadAll(globalDir, Some(projectSkillsRoot), SlashCommand.reservedNames)

  @volatile private var cachedAllSkills: List[Skill] = loadAllSkills()

  private def refreshSkills(): List[Skill] =
    val all = loadAllSkills()
    cachedAllSkills = all
    all

  private val agentUi: IdeAgentUi = IdeAgentUi(transport.emit, nextToolId)

  private def scheduleStateEmit(): Unit =
    if !transport.isClosing && stateEmitPending.compareAndSet(false, true) then
      stateSignals.sendOrClosed(()) match
        case _: ChannelClosed => stateEmitPending.set(false)
        case () => ()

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
  private val conventions: List[(String, String)] = runtime.conventions
  val agent: Agent = runtime.agent
  val predictor: InputPredictor = runtime.predictor

  private val stateWorker = AtomicReference[Thread | Null](null)

  private def startStateWorker(): Unit =
    val worker = Threads.startVirtual("atc-ide-state"): () =>
      var running = true
      try
        while running do
          try
            stateSignals.receiveOrClosed() match
              case _: ChannelClosed => running = false
              case () =>
                try emitPendingState()
                catch
                  case _: InterruptedException => running = false
                  case NonFatal(e) => Debug.trace(e)
          catch case _: InterruptedException => running = false
      finally
        stateWorker.compareAndSet(Thread.currentThread(), null)
        if running && !transport.isClosing then startStateWorker()
    stateWorker.set(worker)
    if transport.isClosing then worker.interrupt()

  startStateWorker()

  private def effectiveTitle: String =
    val dir = Option(cwd.getFileName).fold(PlatformPath.display(cwd))(_.toString)
    customTitle.getOrElse(s"atc · $dir")

  private def hasPendingInput: Boolean =
    agent.queuedInputCount > 0 || (!monitorsHeld && agent.monitorMessageCount > 0)

  private def staticStateSnapshot(): CachedStaticState = staticCacheLock.withLock:
    val cfg = models.configuration
    val catalog = models.catalog
    val granting = models.grantingCatalog
    val globalExists = Files.isRegularFile(globalPath)
    val projectExists = onboarding.projectConfigExistsAtCwd
    val parentProject = onboarding.parentProjectConfigDisplay
    val email = onboarding.chatGptEmailOpt
    val key = StaticStateKey(
      configuration = cfg,
      catalog = catalog,
      grantingCatalog = granting,
      listVersion = listVersion.get(),
      modelRef = agent.model.ref,
      classifiedRef = agent.classifiedModel.map(_.ref),
      globalExists = globalExists,
      projectExists = projectExists,
      parentProjectConfig = parentProject,
      chatGptEmail = email,
    )
    cachedStatic match
      case Some((cachedKey, state)) if cachedKey == key => state
      case _ =>
        val inUseProviders = SessionCore.modelsInUse(models, agent).map(_._1.provider).toSet
        val built = CachedStaticState(
          globalConfigExists = globalExists,
          projectConfigExists = projectExists,
          parentProjectConfig = parentProject,
          providersJson = onboarding.buildProvidersJson(cfg, models.lists, inUseProviders, email, Some(catalog)),
          presetsJson = onboarding.buildPresetsJson(cfg.keys, cfg.settings.providers.keySet, email),
          modelsJson = ujson.Arr.from(
            catalog.knownModels.map(spec => IdeProtocol.modelSpecJson(spec, catalog))
          ),
          classifiedModelsJson = ujson.Arr.from(
            granting.knownModels.map(spec => IdeProtocol.modelSpecJson(spec, granting))
          ),
        )
        cachedStatic = Some(key -> built)
        built

  private def refreshCatalogsAsync(): Unit =
    def onUpdate(): Unit =
      listVersion.incrementAndGet()
      scheduleStateEmit()
    val cat = models.catalog
    val granting = models.grantingCatalog
    cat.refreshAsync(onUpdate)
    if granting ne cat then granting.refreshAsync(onUpdate)

  /** Run discovery off the session loop. Rebind active clients only between turns. */
  private def refreshModels(name: String): Unit =
    val catalog = models.catalog
    if modelRefresh.exists(_.running) then transport.emit(IdeProtocol.info("Model refresh already in progress."))
    else
      catalog.refetch(name) match
        case Left(reason) =>
          modelRefresh = Some(ModelRefresh(false, reason, warning = true))
          transport.emit(IdeProtocol.warn(reason))
          emitState()
        case Right(pending) =>
          val message = if name.isEmpty then "Refreshing all provider models…" else s"Refreshing models for $name…"
          modelRefresh = Some(ModelRefresh(true, message))
          emitState()
          val _ = pending.thenAccept(result => transport.offerAction(IdeAction.ModelsRefreshed(catalog, result)))

  private def finishModelRefresh(catalog: ModelCatalog, result: ModelCatalog.RefreshResult): Unit =
    val status =
      if models.catalog ne catalog then ModelRefresh(false, "Providers changed during refresh. Refresh again.", true)
      else
        SessionCore.applyModelRefresh(models, agent, result)
        ModelRefresh(false, result.message, result.failed.nonEmpty)
    modelRefresh = Some(status)
    listVersion.incrementAndGet()
    transport.emit(if status.warning then IdeProtocol.warn(status.message) else IdeProtocol.success(status.message))
    emitState()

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
      scheduleStateEmit()

  def revokeGrant(
    kind: Option[String],
    target: Option[String],
    access: Option[String],
    index: Option[Int],
    all: Boolean,
  ): Unit = revokeGrantInternal(kind, target, access, index, all, asyncState = true)

  def killProcess(target: String): Unit = killProcessInternal(target, asyncState = true)

  def stopMonitor(target: String): Unit = stopMonitorInternal(target, asyncState = true)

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
    agentUi.onToolCompleted = () => scheduleStateEmit()
    agentUi.onConfirmMoreToolCalls = (used, budget) =>
      sandbox.withClockPaused:
        transport.requestPopup("continue_response", Some(transport.activeGeneration))(id =>
          IdeProtocol.continueRequest(id, used, budget)
        )
          .flatMap(_.value.get("allow").flatMap(_.boolOpt))
          .getOrElse(false)
    emitReady()
    refreshCatalogsAsync()
    SessionCommands.startInteractive(
      autoSaveFile,
      cwd,
      globalDir,
      models,
      restoreSession,
      msg => transport.emit(IdeProtocol.warn(msg)),
      msg =>
        transport.emit(IdeProtocol.success(msg))
        emitState(),
    ): (_, rememberLabel) =>
      transport.requestPopup("ask_response", Some(transport.activeGeneration))(id =>
        IdeProtocol.startupRequest(id, rememberLabel)
      ).flatMap: reply =>
        reply.value.get("answer").flatMap(_.strOpt).map: answer =>
          (answer, reply.value.get("remember").flatMap(_.boolOpt).contains(true))
    sandbox.warm()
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
          try
            action match
              case IdeAction.Quit => running = false
              case IdeAction.Prompt(text, rawImages, gen) =>
                if !transport.isCancelled(gen) then
                  IdeProtocol.parseImagesValue(rawImages, () => transport.isCancelled(gen)) match
                    case Left(err) =>
                      if !transport.isCancelled(gen) then transport.emit(IdeProtocol.error(err))
                    case Right(images) =>
                      if !transport.isCancelled(gen) then running = dispatchDecodedPrompt(text, images, gen)
              case IdeAction.PromptDecoded(text, images, gen) =>
                if !transport.isCancelled(gen) then running = dispatchDecodedPrompt(text, images, gen)
              case IdeAction.RunScala(code, gen) =>
                if !transport.isCancelled(gen) then runUserScala(code, gen)
              case IdeAction.Command(line, gen) =>
                if !transport.isCancelled(gen) then running = runSlashCommand(line.trim, gen)
              case IdeAction.SetMode(mode) => switchMode(mode)
              case IdeAction.SetModel(ref, scope) => switchModel(ref, scope)
              case IdeAction.SetEffort(effort, scope) => switchEffort(effort, scope)
              case IdeAction.SetClassifiedModel(ref) => switchClassified(ref)
              case IdeAction.ModelsRefreshed(catalog, result) => finishModelRefresh(catalog, result)
              case probe: IdeAction.ProbeProvider =>
                onboarding.handleProbeProvider(
                  probe,
                  models.configuration,
                  Some(models.lists),
                  SessionCore.modelsInUse(models, agent).map(_._1),
                  catalog = Some(models.catalog),
                  onModelsListUpdated = () =>
                    listVersion.incrementAndGet()
                    scheduleStateEmit()
                  ,
                )
              case save: IdeAction.SaveProvider => saveProviderInSession(save)
              case IdeAction.ToggleProvider(name, enabled) => toggleProviderInSession(name, enabled)
              case IdeAction.ShortlistProviderModels(name, mode, selectedIds) =>
                shortlistProviderModelsInSession(name, mode, selectedIds)
              case cfg: IdeAction.ConfigureModel => configureModelInSession(cfg)
              case IdeAction.ChatGptLoginStart(again) => onboarding.startChatGptLogin(again)
              case IdeAction.ChatGptLoginPaste(url) => onboarding.pasteChatGptLogin(url)
              case IdeAction.ChatGptLoginCancel => onboarding.closeChatGptLogin()
              case IdeAction.ChatGptLoginCompleted(ok, email, err) =>
                transport.emit(IdeProtocol.chatGptLoginResult(ok = ok, email = email, error = err))
                if ok then
                  reloadModels()
                  emitState()
              case IdeAction.WriteStarterConfig =>
                if onboarding.writeStarterConfig(onCreated = () => reloadModels()) then emitState()
              case IdeAction.SkipSetup => ()
              case IdeAction.NewSession => newSession()
              case IdeAction.ResetRepl => resetRepl()
              case IdeAction.Compact(instructions, gen) =>
                if !transport.isCancelled(gen) then compact(instructions, gen)
              case IdeAction.SaveSession(path) => saveSession(path)
              case IdeAction.ResumeSession(path) => resumeSession(path)
              case IdeAction.ListSessions(requestId) => listSessions(requestId)
              case IdeAction.ToggleSkill(name, source, enabled) => toggleSkillInSession(name, source, enabled)
              case IdeAction.DeleteSkill(name, source) => deleteSkillInSession(name, source)
              case IdeAction.InitProject =>
                if onboarding.initProjectConfig(restartRequired = true) then emitState()
              case IdeAction.GetState =>
                listVersion.incrementAndGet()
                refreshSkills()
                emitState()
              case IdeAction.WakeMonitor =>
                if !transport.isClosing && hasPendingInput then
                  val source = if agent.queuedInputCount > 0 then "steer" else "monitor"
                  afterTurn(runTurn("", source, transport.currentGeneration))
          catch
            case e: SessionCore.Exit => throw e
            case NonFatal(e) =>
              transport.emit(IdeProtocol.error(Debug.message(e)))
              Debug.trace(e)

  private def dispatchDecodedPrompt(text: String, images: List[ImageInput], gen: Long): Boolean =
    val trimmed = text.trim
    if trimmed.isEmpty && images.isEmpty then true
    else if images.isEmpty && SlashCommand.isCommandLine(trimmed) then runSlashCommand(trimmed, gen)
    else
      monitorsHeld = false
      afterTurn(runTurn(text, "user", gen, images = images))
      true

  def shutdown(): Unit =
    def cleanup(action: => Unit): Unit =
      try action
      catch case NonFatal(e) => Debug.trace(e)
    cleanup:
      val _ = stateSignals.doneOrClosed()
      Option(stateWorker.get()).foreach(_.interrupt())
    cleanup(checkpoint())
    cleanup(predictor.invalidate())
    cleanup(sandbox.close())
    cleanup(host.killProcesses())
    cleanup(host.stopMonitors())
    cleanup(models.close())

  // ── serialized state publisher ────────────────────────────────────

  private def nextStateSnapshot(): ujson.Obj =
    stateRevision += 1L
    buildState(stateRevision)

  /** Write a `state` snapshot while already holding `statePublishLock`. */
  private def emitStateLocked(): Unit =
    stateEmitPending.set(false)
    transport.emit(nextStateSnapshot())

  /** Build and write a `state` snapshot atomically under `statePublishLock` so revision
    * numbers and wire order are strictly monotonic across background and loop threads. */
  private def emitState(): Unit = statePublishLock.withLock(emitStateLocked())

  private def emitPendingState(): Unit = statePublishLock.withLock:
    if stateEmitPending.getAndSet(false) && !transport.isClosing then
      transport.emit(nextStateSnapshot())

  private def emitReady(): Unit = statePublishLock.withLock:
    stateEmitPending.set(false)
    val initialState = nextStateSnapshot()
    transport.emit(IdeProtocol.ready(Main.Version, PlatformPath.display(cwd), initialState))

  private def buildState(revision: Long): ujson.Obj =
    val allSkills = cachedAllSkills
    val activeSkills = Skills.active(allSkills)
    val activeModel = agent.model
    val modelSpec = Try(models.catalog.find(activeModel.ref)).toOption
    val modelObj = IdeProtocol.activeModelJson(
      activeModel,
      models.label(activeModel),
      models.describe(activeModel),
      modelSpec.flatMap(_.displayName),
      ModelCommands.effortChoices(activeModel),
    )
    models.unavailable(activeModel).foreach(reason => modelObj("unavailableReason") = reason)

    val classifiedObj: ujson.Value = agent.classifiedModel match
      case Some(m) =>
        ujson.Obj("ref" -> m.ref, "label" -> models.label(m), "description" -> models.describe(m))
      case None => ujson.Null

    val currentSettings = models.configuration.settings
    val settingsObj = ujson.Obj.from(
      ConfigCommands.Setting.values.map(s => s.key -> ujson.Str(s.current(currentSettings)))
    )
    val sandboxObj = ujson.Obj(
      "safeMode" -> config.safeMode,
      "respectGitignore" -> config.respectGitignore,
      "maxToolCalls" -> config.maxToolCalls,
      "executionTimeoutMs" -> config.executionTimeoutMs.fold[ujson.Value](ujson.Null)(ms => ujson.Num(ms.toDouble)),
    )
    val configLayers = ujson.Arr.from(models.configuration.layers.map(_.describe))
    val static = staticStateSnapshot()
    val usageObj = IdeProtocol.usageJson(agent.usage)
    usageObj("toolCalls") = agent.toolCalls
    usageObj("byPurpose") = IdeProtocol.usageByPurposeJson(agent.usageByPurpose)

    val stateObj = IdeProtocol.state(
      revision,
      "mode" -> ujson.Str(policy.mode.label),
      "modeDescription" -> ujson.Str(policy.mode.description),
      "model" -> modelObj,
      "classifiedModel" -> classifiedObj,
      "models" -> static.modelsJson,
      "classifiedModels" -> static.classifiedModelsJson,
      "providers" -> static.providersJson,
      "providerPresets" -> static.presetsJson,
      "globalConfigExists" -> ujson.Bool(static.globalConfigExists),
      "context" -> IdeProtocol.contextBreakdownJson(agent.contextBreakdown),
      "usage" -> usageObj,
      "todos" -> IdeProtocol.todosJson(host.currentTodos),
      "task" -> IdeProtocol.taskJson(host.currentTaskNotes),
      "sessionGrants" -> IdeProtocol.grantsJson(policy.sessionGrants),
      "processes" -> IdeProtocol.processesJson(host.runningProcessDetails, host.processSummary),
      "monitors" -> IdeProtocol.monitorsJson(
        host.runningMonitors,
        host.monitorSummary,
        monitorsHeld,
        agent.monitorMessageCount,
      ),
      "queuedInputs" -> ujson.Num(agent.queuedInputCount.toDouble),
      "settings" -> settingsObj,
      "sandboxConfig" -> sandboxObj,
      "configLayers" -> configLayers,
      "skills" -> IdeProtocol.skillsJson(allSkills, cwd),
      "commands" -> IdeProtocol.commandsJson(activeSkills),
      "conventions" -> ujson.Arr.from(conventions.map(_._1)),
      "cwdReadable" -> ujson.Bool(SessionCore.cwdReadable(policy, cwd)),
      "projectConfigExists" -> ujson.Bool(static.projectConfigExists),
      "hasAutoSave" -> ujson.Bool(Files.exists(autoSaveFile)),
      "busy" -> ujson.Bool(transport.isBusy),
      "title" -> ujson.Str(effectiveTitle),
      "approveAll" -> ujson.Bool(args.approveAll),
      "policySummary" -> ujson.Str(policy.summary),
      "policy" -> IdeProtocol.policyJson(policy.snapshot),
    )
    currentSettings.model.foreach(m => stateObj("defaultModel") = m)
    currentSettings.effort.foreach(e => stateObj("defaultEffort") = e)
    modelRefresh.foreach: status =>
      stateObj("modelRefresh") = ujson.Obj(
        "running" -> status.running,
        "message" -> status.message,
        "warning" -> status.warning,
      )
    static.parentProjectConfig.foreach(p => stateObj("parentProjectConfig") = p)
    stateObj

  // ── turns & REPL ──────────────────────────────────────────────────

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
      statePublishLock.withLock:
        transport.beginTurn(generation)
        transport.emit(IdeProtocol.turnStart(displayInput.getOrElse(input), source, images))
        emitStateLocked()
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
          // Keep `endTurn` and `turn_end` atomic under `statePublishLock` so background
          // state publications can never observe `busy == false` and emit an idle `state`
          // frame ahead of `turn_end`.
          statePublishLock.withLock:
            transport.endTurn()
            transport.emit(IdeProtocol.turnEnd(outcome, seconds, calls, deltaUsage, agent.contextUsage))
            if outcome == TurnOutcome.Interrupted then discardQueuedSteering()
            stateEmitPending.set(false)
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
        if !reported then statePublishLock.withLock(transport.endTurn())

  private def afterTurn(outcome: TurnOutcome): Unit =
    if outcome != TurnOutcome.Finished then monitorsHeld = true
    if outcome == TurnOutcome.Interrupted then discardQueuedSteering()
    checkpoint()
    emitState()
    if outcome == TurnOutcome.Finished && !hasPendingInput && !transport.isClosing then predictor.start()

  private def runUserScala(code: String, generation: Long): Unit =
    if code.trim.nonEmpty && !transport.isCancelled(generation) then
      predictor.invalidate()
      statePublishLock.withLock:
        transport.beginTurn(generation)
        transport.emit(IdeProtocol.turnStart(s"/run $code", "run"))
        emitStateLocked()
      val started = System.nanoTime()
      var reported = false
      def emitEnd(outcome: TurnOutcome): Unit =
        if !reported then
          reported = true
          if outcome != TurnOutcome.Finished then monitorsHeld = true
          val seconds = (System.nanoTime() - started) / 1e9
          val turnEnd = IdeProtocol.turnEnd(outcome, seconds, 1, TokenUsage(), agent.contextUsage)
          statePublishLock.withLock:
            transport.endTurn()
            if outcome == TurnOutcome.Interrupted then discardQueuedSteering()
            transport.emit(turnEnd)
            emitStateLocked()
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
        if !reported then statePublishLock.withLock(transport.endTurn())

  // ── slash commands & session actions ──────────────────────────────

  /** Returns `false` when `/quit` ends the session. */
  private def runSlashCommand(line: String, generation: Long): Boolean =
    import SlashCommand as Cmd
    SlashCommand.parse(line) match
      case Left(typed) =>
        val all = refreshSkills()
        Skills.active(all).find(_.slashName == typed) match
          case Some(skill) =>
            val (_, arg) = SlashCommand.splitFirst(line)
            transport.emit(IdeProtocol.info(s"running skill ${skill.slashName}"))
            monitorsHeld = false
            afterTurn(runTurn(skill.expand(arg), "skill", generation, displayInput = Some(line.trim)))
          case None =>
            all.find(s => s.slashName == typed && !s.enabled) match
              case Some(disabled) =>
                transport.emit(IdeProtocol.error(s"Skill ${disabled.slashName} is disabled. Run /skills to enable it."))
              case None =>
                transport.emit(IdeProtocol.error(s"unknown command $typed (try /help)"))
        true
      case Right((Cmd.Quit, _)) => false
      case Right((cmd, arg)) =>
        try
          cmd match
            case Cmd.Help => showHelp()
            case Cmd.Model =>
              if arg.isEmpty then transport.emit(IdeProtocol.openPanel("models")) else switchModel(arg, "")
            case Cmd.ClassifiedModel =>
              if arg.isEmpty then
                val cur = agent.classifiedModel.map(models.describe).getOrElse("(none)")
                transport.emit(IdeProtocol.info(s"classified model: $cur"))
              else switchClassified(arg)
            case Cmd.Models => showModels()
            case Cmd.Providers =>
              val (sub, name) = SlashCommand.splitFirst(arg)
              if sub.isEmpty then transport.emit(IdeProtocol.openPanel("providers"))
              else if sub.equalsIgnoreCase("refresh") then refreshModels(name)
              else transport.emit(IdeProtocol.error(s"Usage: ${cmd.usage}"))
            case Cmd.Effort =>
              if arg.isEmpty then
                val choices = ModelCommands.effortChoices(agent.model)
                if choices.isEmpty then
                  transport.emit(IdeProtocol.info(s"${agent.model.ref} takes no reasoning effort"))
                else
                  val cur = agent.model.effort.getOrElse(ModelConfig.DefaultEffort)
                  transport.emit(IdeProtocol.info(s"effort: $cur (${choices.mkString(" | ")})"))
              else switchEffort(arg, "")
            case Cmd.Mode => switchMode(arg)
            case Cmd.Perms => runPermsCommand(arg)
            case Cmd.Config => runConfigCommand(arg)
            case Cmd.Skills => runSkillsCommand(arg, generation)
            case Cmd.Interface =>
              val ref =
                if arg.isEmpty then ApiReference.full(policy.mode)
                else ApiReference.help(policy.mode, arg)
              val title = if arg.isEmpty then s"Sandbox API (${policy.mode.label})" else s"API: $arg"
              val lang = if ref.startsWith("No API name ") || ref == ApiReference.Unavailable then "text" else "scala"
              transport.emit(IdeProtocol.outputBlock(title, ref, lang))
            case Cmd.Run =>
              if arg.trim.isEmpty then transport.emit(IdeProtocol.info("Usage: /run <scala code>"))
              else runUserScala(arg, generation)
            case Cmd.Image =>
              transport.emit(
                IdeProtocol.info(
                  "Attach images directly in the composer by pasting (Ctrl+V / Cmd+V), dragging and dropping image files, or choosing + → Attach image."
                )
              )
            case Cmd.New => newSession()
            case Cmd.Reset => resetRepl()
            case Cmd.Compact => compact(arg, generation)
            case Cmd.Todos =>
              transport.emit(IdeProtocol.todos(host.currentTodos))
              if host.currentTodos.isEmpty then transport.emit(IdeProtocol.info("No TODO items tracked."))
              else transport.emit(IdeProtocol.info(s"${host.currentTodos.size} TODO item(s) tracked."))
            case Cmd.Title =>
              frontend.onTitleChanged(arg)
              transport.emit(IdeProtocol.info(s"title: $effectiveTitle"))
              emitState()
            case Cmd.Ps => transport.emit(IdeProtocol.outputBlock("Background Processes", host.processSummary))
            case Cmd.Kill => killProcessInternal(arg, asyncState = false)
            case Cmd.Monitors =>
              SlashCommand.words(arg) match
                case Nil => transport.emit(IdeProtocol.outputBlock("Background Monitors", host.monitorSummary))
                case sub :: rest if sub.equalsIgnoreCase("stop") =>
                  stopMonitorInternal(rest.mkString(" "), asyncState = false)
                case _ =>
                  transport.emit(IdeProtocol.info("/monitors lists monitors; /monitors stop m<number>|all stops them"))
            case Cmd.Cost =>
              emitState()
              transport.emit(IdeProtocol.openPanel("cost"))
            case Cmd.Output =>
              transport.emit(
                IdeProtocol.info("Tool outputs are shown inline in the chat view (expand any tool block to inspect).")
              )
            case Cmd.Task => showTask()
            case Cmd.Memory => runMemoryCommand(arg, generation)
            case Cmd.Save => saveSession(arg)
            case Cmd.Resume =>
              if arg.isEmpty then listSessions(None) else resumeSession(arg)
            case Cmd.Quit => ()
        catch
          case NonFatal(e) =>
            transport.emit(IdeProtocol.error(Debug.message(e)))
            Debug.trace(e)
        true

  private def showHelp(): Unit =
    val sb = StringBuilder()
    SlashCommand.helpSections(Skills.active(cachedAllSkills)).filter(_._2.nonEmpty).foreach: (heading, rows) =>
      sb.append(s"### $heading\n")
      rows.foreach((cmd, desc) => sb.append(s"- `$cmd` — $desc\n"))
      sb.append("\n")
    transport.emit(IdeProtocol.outputBlock("ATC Commands", sb.toString.trim, "markdown"))

  private def showModels(): Unit =
    val catalog = models.catalog
    val lines = ModelCommands.formatRows(
      catalog.models,
      agent.model.ref,
      agent.classifiedModel.map(_.ref),
      unavailable = catalog.unavailable
    )
    transport.emit(IdeProtocol.outputBlock("Configured Models", lines.map("  " + _).mkString("\n")))

  private def switchMode(arg: String): Unit =
    SessionCommands.switchMode(policy, sandbox, agent, predictor, models, arg) match
      case SessionCommands.ModeResult.Invalid(err) => transport.emit(IdeProtocol.error(err))
      case SessionCommands.ModeResult.Unchanged(msg) => transport.emit(IdeProtocol.info(msg))
      case SessionCommands.ModeResult.Changed(_, msg) =>
        transport.emit(IdeProtocol.success(msg))
        emitState()
      case SessionCommands.ModeResult.Failed => ()

  private def reloadModels(): Unit =
    SessionCore.reloadModels(models, agent)
    refreshSkills()
    refreshCatalogsAsync()

  private def switchModel(arg: String, scope: String): Unit =
    try
      val spec = models.catalog.find(arg)
      val rememberLast = !scope.trim.equalsIgnoreCase("session")
      val model = ModelCommands.applyModel(models, agent, spec, rememberLast)
      predictor.start()
      val saved = persistScopedTopLevel(
        List("model" -> Some(ujson.Str(models.catalog.label(spec))), "effort" -> None),
        "model",
        scope,
      )
      transport.emit(IdeProtocol.success(s"model -> ${models.describe(model)}$saved"))
      emitState()
    catch case e: IllegalArgumentException => transport.emit(IdeProtocol.error(Debug.message(e)))

  private def switchEffort(arg: String, scope: String): Unit =
    val model = agent.model
    if ModelCommands.effortChoices(model).isEmpty then
      transport.emit(IdeProtocol.info(s"${model.ref} takes no reasoning effort"))
    else
      ModelCommands.applyEffort(model, arg) match
        case Left(err) => transport.emit(IdeProtocol.error(err))
        case Right(level) =>
          val saved = persistScopedTopLevel(List("effort" -> Some(ujson.Str(level))), "effort", scope)
          transport.emit(IdeProtocol.success(s"effort -> $level$saved"))
          emitState()

  private def persistScopedTopLevel(
    updates: List[(String, Option[ujson.Value])],
    reportKey: String,
    scope: String,
  ): String =
    scope.trim.toLowerCase(Locale.ROOT) match
      case "session" => " (this session only)"
      case "global" => persistTopLevelTo(globalPath, updates, reportKey)
      case "project" =>
        val path = Config.projectPath(cwd)
        if !Files.isRegularFile(path) || Config.samePath(path, globalPath) then
          transport.emit(IdeProtocol.warn("No project .atc/config.json exists here; applied for this session only."))
          " (this session only)"
        else persistTopLevelTo(path, updates, reportKey)
      case _ => rememberProjectSettings(updates, reportKey)

  private def persistTopLevelTo(
    path: Path,
    updates: List[(String, Option[ujson.Value])],
    reportKey: String,
  ): String =
    SessionCore.persistTopLevel(
      cwd = cwd,
      globalDir = globalDir,
      path = path,
      updates = updates,
      reportKey = reportKey,
      onReload = () => reloadModels(),
      configuration = () => models.configuration,
      onError = msg => transport.emit(IdeProtocol.error(msg)),
    )

  private def rememberProjectSettings(updates: List[(String, Option[ujson.Value])], reportKey: String): String =
    SessionCore.rememberProjectSettings(
      cwd = cwd,
      globalDir = globalDir,
      updates = updates,
      reportKey = reportKey,
      onReload = () => reloadModels(),
      configuration = () => models.configuration,
      onError = msg => transport.emit(IdeProtocol.error(msg)),
    )

  private def saveProviderInSession(save: IdeAction.SaveProvider): Unit =
    onboarding.handleSaveProvider(save, models.configuration, models.lists) match
      case Right((providerName, modelRefOpt, createdGlobal)) =>
        try
          reloadModels()
          modelRefOpt.foreach: ref =>
            Try(models.catalog.find(ref)).toOption.foreach: spec =>
              val m = ModelCommands.applyModel(models, agent, spec)
              val eff = save.selectEffort.trim.toLowerCase(Locale.ROOT)
              if eff == ModelConfig.DefaultEffort then m.effort = None
              else if eff.nonEmpty && m.efforts.contains(eff) then m.effort = Some(eff)
              predictor.start()
          transport.emit(IdeProtocol.providerSaved(providerName, modelRefOpt, createdGlobal))
          transport.emit(IdeProtocol.success(s"Saved provider '$providerName'."))
          emitState()
        catch
          case NonFatal(e) =>
            transport.emit(
              IdeProtocol.error(s"Saved provider '$providerName' but reload failed: ${Debug.message(e)}")
            )
      case Left(err) =>
        transport.emit(IdeProtocol.error(err))

  private def applyProviderEdit(
    edits: List[ProviderEdits.Edit],
    done: String,
    emitOnError: Boolean = false,
  ): Unit =
    onboarding.applyProviderEdits(models.configuration, edits, into = None) match
      case Right(paths) =>
        reloadModels()
        val shown = paths.map(PlatformPath.display).sorted.mkString(", ")
        transport.emit(IdeProtocol.success(s"$done (saved to $shown)"))
        emitState()
      case Left(err) =>
        transport.emit(IdeProtocol.error(err))
        if emitOnError then emitState()

  private def toggleProviderInSession(name: String, enabled: Boolean): Unit =
    models.configuration.settings.providers.get(name) match
      case None => transport.emit(IdeProtocol.error(s"Unknown provider '$name'."))
      case Some(p) if p.enabled == enabled => emitState()
      case Some(_) =>
        val blocking = Option.when(!enabled)(SessionCore.modelsInUse(models, agent).find(_._1.provider == name)).flatten
        blocking match
          case Some((m, role)) =>
            transport.emit(IdeProtocol.error(s"${m.ref} is $role; switch to another model before disabling $name."))
            emitState()
          case None =>
            applyProviderEdit(
              ProviderEdits.setEnabled(name, enabled),
              s"$name turned ${if enabled then "on" else "off"}",
              emitOnError = true,
            )

  private def shortlistProviderModelsInSession(name: String, mode: String, selectedIds: List[String]): Unit =
    models.configuration.settings.providers.get(name) match
      case None => transport.emit(IdeProtocol.error(s"Unknown provider '$name'."))
      case Some(p) =>
        val used = SessionCore.modelsInUse(models, agent).filter(_._1.provider == name)
        if mode.equalsIgnoreCase("all") then
          used.headOption match
            case Some((m, role)) =>
              transport.emit(
                IdeProtocol.error(s"${m.ref} is $role; switch to another model before dropping model entries.")
              )
            case None => applyProviderEdit(ProviderEdits.showAll(name), s"$name now offers all listed models")
        else
          val stored = ModelCatalog.endpoint(name, p, models.configuration.keys)
            .flatMap(models.lists.load).getOrElse(Nil)
          val choices = ProviderEdits.choices(p, stored)
          val selectedSet = selectedIds.toSet
          val chosen = choices.filter(c => selectedSet.contains(c.id)).toSet
          val droppedUsed = used.find((m, _) => !chosen.exists(_.matches(m)))
          droppedUsed match
            case Some((m, role)) =>
              transport.emit(IdeProtocol.error(s"${m.ref} is $role; switch to another model before turning it off."))
            case None =>
              val edits = ProviderEdits.shortlist(name, p, choices, chosen)
              if edits.isEmpty then transport.emit(IdeProtocol.info("No change."))
              else applyProviderEdit(edits, s"$name: ${Format.plural(chosen.size, "model")} enabled")

  private def configureModelInSession(cfg: IdeAction.ConfigureModel): Unit =
    val providerName = cfg.provider.trim
    val alias = cfg.alias.trim
    if alias.isEmpty || alias.contains('/') || alias.exists(_.isControl) then
      transport.emit(IdeProtocol.error("Model alias must be non-empty and cannot contain '/' or control characters."))
    else
      models.configuration.settings.providers.get(providerName) match
        case None => transport.emit(IdeProtocol.error(s"Unknown provider '$providerName'."))
        case Some(p) =>
          val blocking = Option.when(cfg.enabled.contains(false))(
            SessionCore.modelsInUse(models, agent).find((m, _) => m.provider == providerName && m.alias == alias)
          ).flatten
          blocking match
            case Some((m, role)) =>
              transport.emit(IdeProtocol.error(s"${m.ref} is $role; switch to another model before disabling it."))
            case None =>
              cfg.modelEdit(p.models.get(alias)) match
                case Right(edit) => applyProviderEdit(List(edit), s"Saved model $providerName/$alias")
                case Left(err) => transport.emit(IdeProtocol.error(err))

  private def switchClassified(arg: String): Unit =
    ModelCommands.switchClassified(
      models,
      agent,
      arg,
      value => rememberProjectSettings(List("classifiedModel" -> value), "classifiedModel"),
    ) match
      case Right(msg) =>
        transport.emit(IdeProtocol.success(msg))
        emitState()
      case Left(err) =>
        transport.emit(IdeProtocol.error(err))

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
      emitState()

  private def resetRepl(): Unit =
    if SessionCore.restartRepl(sandbox, agent, predictor, "you asked for /reset") then
      transport.emit(IdeProtocol.success("REPL cleared; starts with the next tool call"))
      emitState()

  private def compact(instructions: String, generation: Long): Unit =
    if !transport.isCancelled(generation) then
      predictor.invalidate()
      statePublishLock.withLock:
        transport.beginTurn(generation)
        transport.emit(IdeProtocol.status("compacting context"))
        emitStateLocked()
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
        statePublishLock.withLock:
          transport.endTurn()
          if cancelled then discardQueuedSteering()
          emitStateLocked()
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
      emitState()

  private def runPermsCommand(arg: String): Unit =
    SlashCommand.words(arg) match
      case Nil =>
        emitState()
        transport.emit(IdeProtocol.openPanel("permissions"))
      case sub :: target :: Nil if sub.equalsIgnoreCase("revoke") && target.equalsIgnoreCase("all") =>
        revokeGrantInternal(None, None, None, None, all = true, asyncState = false)
      case sub :: number :: Nil if sub.equalsIgnoreCase("revoke") =>
        revokeGrantInternal(None, None, None, number.toIntOption, all = false, asyncState = false)
      case _ =>
        transport.emit(IdeProtocol.error("Usage: /perms [revoke <number|all>]"))

  private def runSkillsCommand(arg: String, generation: Long): Unit =
    val all = refreshSkills()
    SlashCommand.words(arg) match
      case Nil =>
        emitState()
        transport.emit(IdeProtocol.openPanel("skills"))
      case sub :: Nil if sub.equalsIgnoreCase("list") =>
        transport.emit(IdeProtocol.outputBlock("Skills", SkillCommands.formatList(all, cwd)))
      case sub :: Nil
          if sub.equalsIgnoreCase("enable") || sub.equalsIgnoreCase("disable") || sub.equalsIgnoreCase("delete") =>
        emitState()
        transport.emit(IdeProtocol.openPanel("skills"))
      case sub :: target :: Nil if sub.equalsIgnoreCase("enable") =>
        SkillManager.resolveTarget(all, target) match
          case Left(err) => transport.emit(IdeProtocol.error(err))
          case Right(skill) => setSkillEnabled(skill, enabled = true)
      case sub :: target :: Nil if sub.equalsIgnoreCase("disable") =>
        SkillManager.resolveTarget(all, target) match
          case Left(err) => transport.emit(IdeProtocol.error(err))
          case Right(skill) => setSkillEnabled(skill, enabled = false)
      case sub :: target :: Nil if sub.equalsIgnoreCase("delete") =>
        SkillManager.resolveTarget(all, target) match
          case Left(err) => transport.emit(IdeProtocol.error(err))
          case Right(skill) =>
            if confirmInIde(SkillCommands.deleteQuestion(skill, cwd), "Delete", generation) then deleteSkill(skill)
            else transport.emit(IdeProtocol.info("Cancelled."))
      case _ =>
        transport.emit(IdeProtocol.error("Usage: /skills [list | enable <name> | disable <name> | delete <name>]"))

  private def confirmInIde(question: String, confirmLabel: String, generation: Long): Boolean =
    sandbox.withClockPaused:
      transport.requestPopup("ask_response", Some(generation))(id =>
        IdeProtocol.askRequest(id, question, List(confirmLabel, "Cancel"), multiple = false)
      )
        .flatMap(_.value.get("answer").flatMap(_.strOpt))
        .exists(_.trim.equalsIgnoreCase(confirmLabel))

  private def withExactSkill(name: String, rawSource: String)(op: Skill => Unit): Unit =
    val all = refreshSkills()
    SkillManager.parseSource(rawSource) match
      case None => transport.emit(IdeProtocol.error(s"Unknown skill scope '$rawSource'."))
      case Some(source) =>
        SkillManager.findExact(all, name, source) match
          case None => transport.emit(IdeProtocol.error(s"Skill '/$name' (${source.label}) was not found."))
          case Some(skill) => op(skill)

  private def toggleSkillInSession(name: String, rawSource: String, enabled: Boolean): Unit =
    withExactSkill(name, rawSource)(setSkillEnabled(_, enabled))

  private def deleteSkillInSession(name: String, rawSource: String): Unit =
    withExactSkill(name, rawSource)(deleteSkill)

  private def setSkillEnabled(skill: Skill, enabled: Boolean): Unit =
    SkillCommands.setEnabled(skill, enabled, globalDir, projectSkillsRoot) match
      case Right((true, msg)) =>
        refreshSkills()
        transport.emit(IdeProtocol.success(msg))
        emitState()
      case Right((false, msg)) =>
        transport.emit(IdeProtocol.info(msg))
        emitState()
      case Left(err) => transport.emit(IdeProtocol.error(err))

  private def deleteSkill(skill: Skill): Unit =
    SkillCommands.delete(skill, globalDir, projectSkillsRoot, cwd) match
      case Right(msg) =>
        refreshSkills()
        transport.emit(IdeProtocol.success(msg))
        emitState()
      case Left(err) => transport.emit(IdeProtocol.error(err))

  private def revokeGrantInternal(
    kind: Option[String],
    target: Option[String],
    access: Option[String],
    index: Option[Int],
    all: Boolean,
    asyncState: Boolean,
  ): Unit =
    val grants = policy.sessionGrants
    def revokeOne(grant: SessionGrant): Unit =
      transport.emit(IdeProtocol.success(StatusCommands.revokeGrant(policy, agent, predictor, grant)))
    if all then
      if grants.isEmpty then transport.emit(IdeProtocol.info("No session grants."))
      else grants.foreach(revokeOne)
    else
      val matched: Option[SessionGrant] = (kind.map(_.trim.toLowerCase(Locale.ROOT)), target) match
        case (Some("file"), Some(t)) =>
          val wantedAccess = access.map(_.trim.toLowerCase(Locale.ROOT))
          grants.collectFirst:
            case g @ SessionGrant.File(path, acc)
                if PlatformPath.portable(path) == t && wantedAccess.forall(_ == acc.label) => g
        case (Some("memory"), Some(t)) =>
          val wantedAccess = access.map(_.trim.toLowerCase(Locale.ROOT))
          grants.collectFirst:
            case g @ SessionGrant.Memory(ns, acc) if ns == t && wantedAccess.forall(_ == acc.label) => g
        case (Some("command"), Some(t)) =>
          grants.collectFirst { case g @ SessionGrant.Command(pat) if pat == t => g }
        case (Some("host"), Some(t)) =>
          grants.collectFirst { case g @ SessionGrant.Host(pat) if pat == t => g }
        case _ => index.flatMap(n => grants.lift(n - 1))
      matched match
        case Some(grant) => revokeOne(grant)
        case None => transport.emit(IdeProtocol.error("Session grant not found (it may already have been revoked)."))
    if asyncState then scheduleStateEmit() else emitState()

  private def killProcessInternal(target: String, asyncState: Boolean): Unit =
    host.killProcess(target) match
      case Right(msg) =>
        agent.noteProcessesKilled(msg)
        transport.emit(IdeProtocol.success(msg))
      case Left(msg) => transport.emit(IdeProtocol.info(msg))
    if asyncState then scheduleStateEmit() else emitState()

  private def stopMonitorInternal(target: String, asyncState: Boolean): Unit =
    host.stopMonitorsByUser(target) match
      case Right(msg) =>
        agent.noteMonitorsStopped(msg)
        transport.emit(IdeProtocol.success(msg))
      case Left(msg) => transport.emit(IdeProtocol.info(msg))
    if asyncState then scheduleStateEmit() else emitState()

  private def runConfigCommand(arg: String): Unit =
    import ConfigCommands.Setting
    SlashCommand.words(arg) match
      case Nil | "show" :: Nil =>
        transport.emit(
          IdeProtocol.outputBlock(
            "Configuration",
            ConfigCommands.formatSummary(models.configuration, config, policy.openScopeCount),
          )
        )
      case name :: rest =>
        Setting.named(name) match
          case None =>
            transport.emit(
              IdeProtocol.error(
                s"Unknown setting '$name'. /config changes ${Setting.values.map(_.key).mkString(", ")}"
              )
            )
          case Some(setting) =>
            rest match
              case Nil =>
                val cur = setting.current(models.configuration.settings)
                transport.emit(IdeProtocol.info(s"${setting.key}: $cur (${setting.choices.mkString(" | ")})"))
              case value :: scopeOpt if scopeOpt.size <= 1 =>
                setting.parse(value) match
                  case Left(problem) => transport.emit(IdeProtocol.error(problem))
                  case Right(parsed) =>
                    val scopeName = scopeOpt.headOption.getOrElse(setting.scopeNames.head).toLowerCase(Locale.ROOT)
                    val scopes = setting.scopes(models.configuration, cwd, globalPath)
                    scopes.find(_.name == scopeName) match
                      case None =>
                        transport.emit(
                          IdeProtocol.error(
                            s"'$scopeName' is not a valid scope here (${scopes.map(_.name).mkString("|")})"
                          )
                        )
                      case Some(scope) =>
                        ConfigCommands.applySetting(cwd, globalDir, models, setting, parsed, scope.path)(next =>
                          SessionCore.applyRuntimeSettings(agent, predictor, next, canPredict = true)
                        ) match
                          case Right(msg) =>
                            transport.emit(IdeProtocol.success(msg))
                            emitState()
                          case Left(err) => transport.emit(IdeProtocol.error(err))
              case _ =>
                transport.emit(IdeProtocol.error(setting.usage))

  private def showTask(): Unit =
    StatusCommands.formatTask(host.currentTaskNotes, host.currentTodos.size, includeTodosHint = false) match
      case Left(info) => transport.emit(IdeProtocol.info(info))
      case Right(text) => transport.emit(IdeProtocol.outputBlock("Task Notes", text))

  private def runMemoryCommand(arg: String, generation: Long): Unit =
    val trimmed = arg.trim
    if trimmed.isEmpty then
      val all = memoryStore.allForUser()
      if all.isEmpty then transport.emit(IdeProtocol.info(MemoryCommands.EmptyMessage))
      else transport.emit(IdeProtocol.outputBlock("Memories", MemoryCommands.formatList(all, policy)))
    else
      val (head, rest) = SlashCommand.splitFirst(trimmed)
      head.toLowerCase(Locale.ROOT) match
        case "list" =>
          MemoryCommands.parseOptionalScope(rest) match
            case Left(err) => transport.emit(IdeProtocol.error(err))
            case Right(scope) =>
              val entries = memoryStore.allForUser(scope)
              if entries.isEmpty then transport.emit(IdeProtocol.info(MemoryCommands.emptyMessage(scope)))
              else transport.emit(IdeProtocol.outputBlock("Memories", MemoryCommands.formatList(entries, policy)))
        case "show" =>
          if rest.isEmpty then transport.emit(IdeProtocol.error("Usage: /memory show <key>"))
          else
            MemoryCommands.lookupKey(memoryStore, rest) match
              case Right(entry) =>
                transport.emit(
                  IdeProtocol.outputBlock(s"Memory: ${entry.key}", MemoryCommands.formatEntry(entry, policy))
                )
              case Left(err) => transport.emit(IdeProtocol.error(err))
        case "search" =>
          if rest.isEmpty then transport.emit(IdeProtocol.error("Usage: /memory search <query>"))
          else
            val matches = MemoryStore.search(rest, memoryStore.allForUser())
            if matches.isEmpty then transport.emit(IdeProtocol.info(s"No memories matched '$rest'."))
            else
              transport.emit(
                IdeProtocol.outputBlock(s"Memory Search: $rest", MemoryCommands.formatList(matches, policy))
              )
        case "add" =>
          MemoryCommands.add(memoryStore, policy, rest) match
            case Right(msg) => transport.emit(IdeProtocol.success(msg))
            case Left(err) => transport.emit(IdeProtocol.error(err))
        case "delete" | "rm" | "forget" =>
          if rest.isEmpty then transport.emit(IdeProtocol.error("Usage: /memory delete <key>"))
          else
            MemoryCommands.lookupKey(memoryStore, rest) match
              case Left(err) => transport.emit(IdeProtocol.error(err))
              case Right(entry) =>
                if confirmInIde(s"Delete memory '${entry.key}'?", "Delete", generation) then
                  val (deleted, msg) = MemoryCommands.delete(memoryStore, entry.key)
                  transport.emit(if deleted then IdeProtocol.success(msg) else IdeProtocol.info(msg))
                else transport.emit(IdeProtocol.info("Cancelled."))
        case "clear" =>
          MemoryCommands.parseClearScopes(rest) match
            case Left(err) => transport.emit(IdeProtocol.error(err))
            case Right(targets) =>
              val count = targets.map(s => memoryStore.allForUser(Some(s)).size).sum
              if count == 0 then transport.emit(IdeProtocol.info("No memories to clear in that scope."))
              else
                val (label, question) = MemoryCommands.clearPrompt(targets, count)
                if confirmInIde(question, "Delete", generation) then
                  transport.emit(IdeProtocol.success(MemoryCommands.clear(memoryStore, targets, label)))
                else transport.emit(IdeProtocol.info("Cancelled."))
        case _ =>
          transport.emit(IdeProtocol.error(MemoryCommands.Usage))

private[ide] final class IdeAgentUi(
  emit: ujson.Obj => Unit,
  nextToolId: AtomicInteger,
  streamRate: StreamRate = StreamRate(),
) extends AgentUI:
  // Cancellation can end the stream on the turn thread while a provider callback is finishing.
  private val streamLock = ReentrantLock()
  @volatile private var currentToolId: Int = 0
  @volatile var onToolCompleted: () => Unit = () => ()
  @volatile var onConfirmMoreToolCalls: (Int, Int) => Boolean = (_, _) => false

  def startUserRun(code: String): Unit =
    val id = nextToolId.incrementAndGet()
    currentToolId = id
    emit(IdeProtocol.toolStart(id, "/run", code, Nil))

  override def assistantDelta(text: String): Unit = streamLock.withLock:
    if text.nonEmpty then emit(IdeProtocol.delta(text, streamRate.record(text)))
  override def assistantNote(text: String): Unit = streamLock.withLock:
    if text.nonEmpty then streamRate.reset()
    emit(IdeProtocol.note(text))
  override def assistantEnd(): Unit = streamLock.withLock:
    streamRate.reset()
    emit(IdeProtocol.assistantEnd())
  override def thinkingDelta(text: String): Unit = streamLock.withLock:
    if text.nonEmpty then emit(IdeProtocol.thinking(text, streamRate.record(text)))
  override def toolStart(code: String, texts: List[(String, String)]): Unit =
    val id = nextToolId.incrementAndGet()
    currentToolId = id
    emit(IdeProtocol.toolStart(id, "run_scala", code, texts))
  override def toolEnd(result: ExecutionResult, millis: Long): Unit =
    emit(IdeProtocol.toolEnd(currentToolId, result.copy(output = result.replText), millis))
    onToolCompleted()
  override def status(text: String): Unit =
    emit(IdeProtocol.status(text))
  override def warn(text: String): Unit =
    emit(IdeProtocol.warn(text))
  override def info(text: String): Unit =
    emit(IdeProtocol.info(text))
  override def inputAccepted(text: String): Unit =
    emit(IdeProtocol.inputAccepted(text))
  override def inputAccepted(text: String, images: List[ImageInput]): Unit =
    emit(IdeProtocol.inputAccepted(text, images))
  override def monitorMessage(text: String): Unit =
    emit(IdeProtocol.monitorMessage(text))
  override def confirmMoreToolCalls(used: Int, budget: Int): Boolean =
    onConfirmMoreToolCalls(used, budget)
