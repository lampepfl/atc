package atc.ide

import atc.{Debug, Main, Models, SessionCore, Threads}
import atc.agent.Agent
import atc.commands.{ConfigCommands, ModelCommands}
import atc.concurrent.Locks.withLock
import atc.config.{Config, Configuration, ModelCatalog}
import atc.host.Host
import atc.perms.Policy
import atc.platform.PlatformPath
import atc.skills.{Skill, Skills}

import ox.channels.{Channel, ChannelClosed}

import java.nio.file.{Files, Path}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicLong, AtomicReference}
import java.util.concurrent.locks.ReentrantLock
import scala.util.Try
import scala.util.control.NonFatal

/** Serialized `state` snapshot builder, static-fragment cache, and coalescing background
  * publisher for an [[IdeSession]].
  *
  * Every `state` emission increments a strictly monotonic `revision` under `publishLock`,
  * ensuring background updates can never overtake a newer `turn_end` snapshot. */
private[ide] final class IdeStatePublisher(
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
  transport: IdeTransport,
  onboarding: IdeOnboarding,
  allSkills: () => List[Skill],
  monitorsHeld: () => Boolean,
  effectiveTitle: () => String,
):
  import IdeStatePublisher.{CachedStaticState, ModelRefresh, StaticStateKey}

  private val publishLock = ReentrantLock()
  private val staticCacheLock = ReentrantLock()
  private val listVersion = AtomicLong(0L)
  @volatile private var modelRefresh: Option[ModelRefresh] = None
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

  def modelRefreshStatus: Option[ModelRefresh] = modelRefresh

  def setModelRefresh(status: Option[ModelRefresh]): Unit = modelRefresh = status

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
    transport.emit(IdeProtocol.ready(Main.Version, PlatformPath.display(cwd), initialState))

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

  private def emitPendingState(): Unit = publishLock.withLock:
    if stateEmitPending.getAndSet(false) && !transport.isClosing then
      transport.emit(nextStateSnapshot())

  private def nextStateSnapshot(): ujson.Obj =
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

  private def buildState(revision: Long): ujson.Obj =
    val skills = allSkills()
    val activeSkills = Skills.active(skills)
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
      "safeMode" -> startupConfig.safeMode,
      "respectGitignore" -> startupConfig.respectGitignore,
      "maxToolCalls" -> startupConfig.maxToolCalls,
      "executionTimeoutMs" ->
        startupConfig.executionTimeoutMs.fold[ujson.Value](ujson.Null)(ms => ujson.Num(ms.toDouble)),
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
        monitorsHeld(),
        agent.monitorMessageCount,
      ),
      "queuedInputs" -> ujson.Num(agent.queuedInputCount.toDouble),
      "settings" -> settingsObj,
      "sandboxConfig" -> sandboxObj,
      "configLayers" -> configLayers,
      "skills" -> IdeProtocol.skillsJson(skills, cwd),
      "commands" -> IdeProtocol.commandsJson(activeSkills),
      "conventions" -> ujson.Arr.from(conventions.map(_._1)),
      "cwdReadable" -> ujson.Bool(SessionCore.cwdReadable(policy, cwd)),
      "projectConfigExists" -> ujson.Bool(static.projectConfigExists),
      "hasAutoSave" -> ujson.Bool(Files.exists(autoSaveFile)),
      "busy" -> ujson.Bool(transport.isBusy),
      "title" -> ujson.Str(effectiveTitle()),
      "approveAll" -> ujson.Bool(approveAll),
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

private[ide] object IdeStatePublisher:
  final case class ModelRefresh(running: Boolean, message: String, warning: Boolean = false)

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
