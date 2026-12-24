package atc.server

import atc.{Debug, Main, Models, SessionCore, Threads}
import atc.agent.Agent
import atc.commands.{ConfigCommands, ModelCommands}
import atc.concurrent.Locks.withLock
import atc.config.{Config, Configuration, ModelCatalog}
import atc.host.Host
import atc.perms.Policy
import atc.platform.PlatformPath
import atc.protocol.{
  ClassifiedModelInfo,
  ModelRefreshInfo,
  ModelSpecInfo,
  ProviderInfo,
  ProviderPresetInfo,
  SandboxInfo,
  ServerEvent,
}
import atc.skills.{Skill, Skills}

import ox.channels.{Channel, ChannelClosed}

import java.nio.file.{Files, Path}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicLong, AtomicReference}
import java.util.concurrent.locks.ReentrantLock
import scala.util.Try
import scala.util.control.NonFatal

/** Serialized `state` snapshot builder, static-fragment cache, and coalescing background
  * publisher for an [[ServerSession]].
  *
  * Every `state` emission increments a strictly monotonic `revision` under `publishLock`,
  * ensuring background updates can never overtake a newer `turn_end` snapshot. */
private[server] final class StatePublisher(
  cwd: Path,
  globalPath: Path,
  autoSaveFile: Path,
  approveAll: Boolean,
  startupConfig: Config,
  conventions: List[(String, String)],
  models: Models,
  policy: Policy,
  host: Host,
  agent: Agent,
  transport: ServerTransport,
  onboarding: Onboarding,
  allSkills: () => List[Skill],
  monitorsHeld: () => Boolean,
  effectiveTitle: () => String,
):
  import StatePublisher.{CachedStaticState, StaticStateKey}

  private val publishLock = ReentrantLock()
  private val staticCacheLock = ReentrantLock()
  private val listVersion = AtomicLong(0L)
  @volatile private var modelRefresh: Option[ModelRefreshInfo] = None
  private var cachedStatic: Option[(StaticStateKey, CachedStaticState)] = None
  private var stateRevision: Long = 0L
  private val stateEmitPending = AtomicBoolean(false)
  private val stateSignals = Channel.unlimited[Unit]
  private val stateWorker = AtomicReference[Thread | Null](null)

  def start(): Unit = startStateWorker()

  def shutdown(): Unit =
    val _ = stateSignals.doneOrClosed()
    Option(stateWorker.get()).foreach(_.interrupt())

  def bumpListVersion(): Unit = listVersion.incrementAndGet()

  def modelRefreshStatus: Option[ModelRefreshInfo] = modelRefresh

  def setModelRefresh(status: Option[ModelRefreshInfo]): Unit = modelRefresh = status

  def refreshCatalogsAsync(): Unit =
    def onUpdate(): Unit =
      listVersion.incrementAndGet()
      scheduleEmit()
    val cat = models.catalog
    val granting = models.grantingCatalog
    cat.refreshAsync(onUpdate)
    if granting ne cat then granting.refreshAsync(onUpdate)

  def scheduleEmit(): Unit =
    if !transport.isClosing && stateEmitPending.compareAndSet(false, true) then
      stateSignals.sendOrClosed(()) match
        case _: ChannelClosed => stateEmitPending.set(false)
        case () => ()

  /** Run `body` under the state publish lock so turn boundaries and state snapshots serialize cleanly. */
  def withPublishLock[A](body: => A): A = publishLock.withLock(body)

  def clearPending(): Unit = stateEmitPending.set(false)

  /** Emit a `state` snapshot while already holding [[withPublishLock]]. */
  def emitStateLocked(): Unit =
    stateEmitPending.set(false)
    transport.emit(nextStateSnapshot())

  /** Build and write a `state` snapshot atomically under `publishLock`. */
  def emitState(): Unit = publishLock.withLock(emitStateLocked())

  def emitReady(): Unit = publishLock.withLock:
    stateEmitPending.set(false)
    val initialState = nextStateSnapshot()
    transport.emit(ServerProtocol.ready(Main.Version, PlatformPath.display(cwd), initialState))

  private def startStateWorker(): Unit =
    val worker = Threads.startVirtual("atc-server-state"): () =>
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

  private def emitPendingState(): Unit = publishLock.withLock:
    if stateEmitPending.getAndSet(false) && !transport.isClosing then
      transport.emit(nextStateSnapshot())

  private def nextStateSnapshot(): ServerEvent.State =
    stateRevision += 1L
    buildState(stateRevision)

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
          providers = onboarding.providerInfos(cfg, models.lists, inUseProviders, email, Some(catalog)),
          presets = onboarding.presetInfos(cfg.keys, cfg.settings.providers.keySet, email),
          models = catalog.knownModels.map(ServerProtocol.modelSpecInfo(_, catalog)),
          classifiedModels = granting.knownModels.map(ServerProtocol.modelSpecInfo(_, granting)),
        )
        cachedStatic = Some(key -> built)
        built

  private def buildState(revision: Long): ServerEvent.State =
    val skills = allSkills()
    val activeModel = agent.model
    val settings = models.configuration.settings
    val static = staticStateSnapshot()
    ServerEvent.State(
      revision = revision,
      mode = policy.mode.label,
      modeDescription = policy.mode.description,
      model = ServerProtocol.activeModel(
        activeModel,
        models.label(activeModel),
        models.describe(activeModel),
        Try(models.catalog.find(activeModel.ref)).toOption.flatMap(_.displayName),
        ModelCommands.effortChoices(activeModel),
        models.unavailable(activeModel),
      ),
      classifiedModel =
        agent.classifiedModel.map(m => ClassifiedModelInfo(m.ref, models.label(m), models.describe(m))),
      models = static.models,
      classifiedModels = static.classifiedModels,
      providers = static.providers,
      providerPresets = static.presets,
      globalConfigExists = static.globalConfigExists,
      context = ServerProtocol.contextInfo(agent.contextBreakdown),
      usage = ServerProtocol.sessionUsage(agent.usage, agent.toolCalls, agent.usageByPurpose),
      todos = ServerProtocol.todoItems(host.currentTodos),
      task = ServerProtocol.taskInfo(host.currentTaskNotes),
      sessionGrants = ServerProtocol.grantInfos(policy.sessionGrants),
      processes = ServerProtocol.processesInfo(host.runningProcessDetails, host.processSummary),
      monitors =
        ServerProtocol.monitorsInfo(
          host.runningMonitors,
          host.monitorSummary,
          monitorsHeld(),
          agent.monitorMessageCount,
        ),
      queuedInputs = agent.queuedInputCount,
      settings = ConfigCommands.Setting.values.map(s => s.key -> s.current(settings)).toMap,
      sandboxConfig = SandboxInfo(
        startupConfig.safeMode,
        startupConfig.respectGitignore,
        startupConfig.maxToolCalls,
        startupConfig.executionTimeoutMs.map(_.toLong),
      ),
      configLayers = models.configuration.layers.map(_.describe),
      skills = ServerProtocol.skillInfos(skills, cwd),
      commands = ServerProtocol.commandInfos(Skills.active(skills)),
      conventions = conventions.map(_._1),
      cwdReadable = SessionCore.cwdReadable(policy, cwd),
      projectConfigExists = static.projectConfigExists,
      hasAutoSave = Files.exists(autoSaveFile),
      busy = transport.isBusy,
      title = effectiveTitle(),
      approveAll = approveAll,
      policySummary = policy.summary,
      policy = ServerProtocol.policyInfo(policy.snapshot),
      modelRefresh = modelRefresh,
      defaultModel = settings.model,
      defaultEffort = settings.effort,
      parentProjectConfig = static.parentProjectConfig,
      terminalTitle = settings.terminalTitle,
    )

private[server] object StatePublisher:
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
    providers: List[ProviderInfo],
    presets: List[ProviderPresetInfo],
    models: List[ModelSpecInfo],
    classifiedModels: List[ModelSpecInfo],
  )
