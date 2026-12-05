package atc.ide

import atc.{ApiReference, App, Cli, Debug, Main, Models, SandboxRepl, Threads}
import atc.agent.{
  Agent,
  AgentEnvironment,
  AgentMessages,
  AgentUI,
  InputPredictor,
  ScalaToolRunner,
  SessionSnapshot,
  SessionStore,
  TurnOutcome,
}
import atc.commands.{ConfigCommands, MemoryCommands, SkillCommands, SlashCommand}
import atc.config.{
  Config,
  Configuration,
  KeyBindings,
  ModelCatalog,
  ModelConfig,
  ModelListStore,
  ModelPresets,
  ModelSpec,
  ObjectText,
  Origin,
  ProjectConventions,
  ProjectRules,
  ProjectTrust,
  ProviderConfig,
  ProviderEdits,
  ProviderPreset,
  Tokens,
}
import atc.host.{FileChange, Host, HostLlm, HostOutput, HostUi}
import atc.lib.{MemoryOptions, TaskNotes, Todo}
import atc.llm.{CancelledException, ChatGPTAuth, ChatModel, ImageInput, TokenUsage}
import atc.memory.MemoryStore
import atc.perms.{Decision, GitIgnore, MemoryKey, MemoryScope, Mode, PermissionRequest, Policy, ScopeId, SessionGrant}
import atc.platform.PlatformPath
import atc.sandbox.{ExecutionResult, ReplSession}
import atc.skills.{Skill, SkillManager, SkillWritePreview, Skills}
import atc.ui.{Format, Notifier, ToolBlock}

import upickle.default.writeJs

import java.io.{BufferedReader, InputStream, InputStreamReader, PrintStream}
import java.net.{URI, URISyntaxException}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{FileAlreadyExistsException, Files, LinkOption, Path}
import java.security.SecureRandom
import java.util.{HexFormat, Locale}
import java.util.concurrent.{
  CancellationException,
  CompletableFuture,
  ConcurrentHashMap,
  ExecutionException,
  Executors,
  ExecutorService,
  LinkedBlockingQueue,
}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicLong}
import java.util.concurrent.locks.ReentrantLock
import scala.util.Try
import scala.util.control.NonFatal

/** Bidirectional JSONL stdio server powering IDE extensions (`atc --ide`).
  *
  * A dedicated reader thread decodes client commands from `in`: prompt responses
  * (`*_response`), `cancel`, and mid-turn steering are handled immediately without
  * waiting on the active turn, while turn/command actions execute sequentially on
  * the server loop thread. All JSONL events are emitted exclusively to `out`. */
private[atc] final class IdeServer(
  args: Cli.Args,
  in: InputStream,
  out: PrintStream,
  globalDir: Path = Config.globalDir,
):
  private val cwd: Path = args.cwd
  private val globalPath: Path = globalDir.resolve("config.json").nn
  private val globalKeysPath: Path = globalDir.resolve(Config.KeysFile).nn
  private val customChatGptAuth: Option[ChatGPTAuth] =
    Option.when(!Config.samePath(globalDir, Config.globalDir))(ChatGPTAuth(globalDir.resolve("chatgpt-auth.json").nn))
  private def chatGptAuth: ChatGPTAuth = customChatGptAuth.getOrElse(ChatGPTAuth.default)
  private val autoSaveFile: Path =
    val home = Option(globalDir.toAbsolutePath.nn.normalize.nn.getParent).getOrElse(PlatformPath.userHome)
    if Config.samePath(globalDir, Config.globalDir) then SessionStore.autoSavePath(PlatformPath.userHome, cwd)
    else SessionStore.autoSavePath(home, cwd)

  private enum Action:
    case Prompt(text: String, images: List[ImageInput], generation: Long)
    case RunScala(code: String, generation: Long)
    case Command(line: String, generation: Long)
    case SetMode(mode: String)
    case SetModel(ref: String, scope: String)
    case SetEffort(effort: String, scope: String)
    case SetClassifiedModel(ref: String)
    case ProbeProvider(
      requestId: String,
      name: String,
      preset: String,
      api: String,
      url: String,
      apiKey: String,
      isNew: Boolean,
    )
    case SaveProvider(
      name: String,
      preset: String,
      api: String,
      url: String,
      apiKey: String,
      selectModel: String,
      selectEffort: String,
      initProject: Boolean,
    )
    case ToggleProvider(name: String, enabled: Boolean)
    case ShortlistProviderModels(name: String, mode: String, selectedIds: List[String])
    case ConfigureModel(
      provider: String,
      alias: String,
      modelId: Option[String],
      displayName: Option[String],
      reasoning: Option[String],
      efforts: Option[List[String]],
      contextWindow: Option[String],
      webSearch: Option[Option[Boolean]],
      enabled: Option[Boolean],
    )
    case ChatGptLoginStart(again: Boolean)
    case ChatGptLoginPaste(url: String)
    case ChatGptLoginCancel
    case ChatGptLoginCompleted(ok: Boolean, email: Option[String], error: Option[String])
    case WriteStarterConfig
    case SkipSetup
    case NewSession
    case ResetRepl
    case Compact(instructions: String, generation: Long)
    case SaveSession(path: String)
    case ResumeSession(path: String)
    case ListSessions
    case RevokeGrant(
      kind: Option[String],
      target: Option[String],
      access: Option[String],
      index: Option[Int],
      all: Boolean
    )
    case KillProcess(target: String)
    case StopMonitor(target: String)
    case ToggleSkill(name: String, source: String, enabled: Boolean)
    case DeleteSkill(name: String, source: String)
    case InitProject
    case GetState
    case WakeMonitor
    case Quit

  private final case class PendingRequest(expectedResponseType: String, future: CompletableFuture[ujson.Obj])

  private val MaxIncomingLineChars = 64 * 1024 * 1024
  private val sessionToken: String =
    val bytes = new Array[Byte](4)
    SecureRandom().nextBytes(bytes)
    HexFormat.of().nn.formatHex(bytes).nn

  private val actions = LinkedBlockingQueue[Action]()
  private val pendingRequests = ConcurrentHashMap[String, PendingRequest]()
  private val probedModels = ConcurrentHashMap[String, (ModelSpec, List[ModelSpec])]()
  private val probeExecutor: ExecutorService = Executors.newFixedThreadPool(4, Threads.daemon("atc-ide-probe")(_))
  private val nextRequestId = AtomicInteger(0)
  private val nextToolId = AtomicInteger(0)
  private val popupLock = ReentrantLock()
  private val turnStateLock = new AnyRef
  private val chatGptLock = new AnyRef
  private val cancelGeneration = AtomicLong(0L)
  private val closing = AtomicBoolean(false)

  @volatile private var busy: Boolean = false
  @volatile private var monitorsHeld: Boolean = false
  @volatile private var customTitle: Option[String] = None
  @volatile private var activeSession: Option[RunningSession] = None
  @volatile private var activeChatGptLogin: Option[ChatGPTAuth#Login] = None
  @volatile private var trustDeclinedRoots: Set[Path] = Set.empty

  private def emit(obj: ujson.Obj): Unit = IdeProtocol.writeLine(out, obj)

  private def isCancelled(generation: Long): Boolean =
    closing.get() || cancelGeneration.get() != generation

  private def requestBlocking(
    expectedResponseType: String,
    generation: Option[Long] = None,
  )(payload: String => ujson.Obj): Option[ujson.Obj] =
    val targetGen = generation.getOrElse(cancelGeneration.get())
    if isCancelled(targetGen) then None
    else
      val id = s"req-$sessionToken-${nextRequestId.incrementAndGet()}"
      val future = CompletableFuture[ujson.Obj]()
      pendingRequests.put(id, PendingRequest(expectedResponseType, future))
      // Re-check after registering so a concurrent cancel/EOF cannot miss this future.
      if isCancelled(targetGen) then
        pendingRequests.remove(id)
        None
      else
        emit(payload(id))
        try Some(future.get().nn)
        catch
          case _: CancellationException => None
          case _: InterruptedException =>
            Thread.interrupted()
            None
          case _: ExecutionException => None
        finally
          pendingRequests.remove(id)
          ()

  private def cancelAllPending(reason: String): Unit =
    val cancelledIds = List.newBuilder[String]
    val iter = pendingRequests.entrySet().nn.iterator().nn
    while iter.hasNext do
      val entry = iter.next().nn
      val id = entry.getKey.nn
      val pending = entry.getValue.nn
      if pendingRequests.remove(id, pending) then
        pending.future.cancel(true)
        cancelledIds += id
    val ids = cancelledIds.result()
    if ids.nonEmpty then emit(IdeProtocol.promptCancelled(ids, reason))

  private def initiateShutdown(): Unit =
    closing.set(true)
    cancelGeneration.incrementAndGet()
    cancelAllPending("closed")
    closeChatGptLogin()
    activeSession.foreach(_.interruptActive())
    actions.clear()
    actions.offer(Action.Quit)
    ()

  /** Run the IDE server until `quit` or stdin EOF. When no global config exists yet
    * (with no `-c` override) or no model is usable, enters interactive setup mode so
    * the IDE plugin can configure a provider and transition seamlessly into a session. */
  def run(): Int =
    val reader = Threads.daemon("atc-ide-reader")(() => readLoop())
    reader.start()
    try
      var configuration = loadConfiguration()
      val initialGlobalMissing = !Files.isRegularFile(globalPath) && args.config.isEmpty
      var sessionOpt: Option[RunningSession] = None
      var setupNeeded: Option[(String, Option[String])] =
        if initialGlobalMissing then Some("first_run" -> None) else None

      while sessionOpt.isEmpty && !closing.get() do
        setupNeeded match
          case Some((reason, msg)) =>
            runSetupLoop(configuration, reason, msg) match
              case None => return 0
              case Some(updated) =>
                configuration = updated
                setupNeeded = None
          case None =>
            try
              sessionOpt = Some(RunningSession(configuration))
            catch
              case e: IllegalArgumentException =>
                setupNeeded = Some("no_model" -> Some(Debug.message(e)))

      sessionOpt match
        case None => 0
        case Some(session) =>
          activeSession = Some(session)
          try
            session.start()
            session.loop()
            0
          finally
            activeSession = None
            session.shutdown()
    finally
      closing.set(true)
      cancelGeneration.incrementAndGet()
      cancelAllPending("closed")
      closeChatGptLogin()
      probeExecutor.shutdownNow()
      customChatGptAuth.foreach: auth =>
        try auth.close()
        catch case NonFatal(_) => ()
      reader.interrupt()

  private def readBoundedLine(br: BufferedReader, maxChars: Int): Either[Int, Option[String]] =
    val sb = StringBuilder()
    var overflow = 0
    var ch = br.read()
    if ch == -1 then Right(None)
    else
      while ch != -1 && ch != '\n' do
        if overflow > 0 then overflow += 1
        else if sb.length < maxChars then
          if ch != '\r' then sb.append(ch.toChar)
        else overflow = sb.length + 1
        ch = br.read()
      if overflow > 0 then Left(overflow)
      else Right(Some(sb.toString))

  private def readLoop(): Unit =
    val br = BufferedReader(InputStreamReader(in, UTF_8))
    try
      var done = false
      while !done && !closing.get() do
        readBoundedLine(br, MaxIncomingLineChars) match
          case Right(None) => done = true
          case Right(Some(line)) =>
            val trimmed = line.trim
            if trimmed.nonEmpty then handleIncomingLine(trimmed)
          case Left(dropped) =>
            emit(IdeProtocol.error(s"Incoming IDE message exceeded maximum size ($dropped chars) and was ignored."))
    catch
      case NonFatal(e) if !closing.get() =>
        Debug.trace(e)
    finally
      initiateShutdown()

  private def handleIncomingLine(line: String): Unit =
    val objOpt =
      try
        ujson.read(line) match
          case o: ujson.Obj => Some(o)
          case _ =>
            emit(IdeProtocol.error("IDE protocol expects JSON object messages"))
            None
      catch
        case NonFatal(e) =>
          emit(IdeProtocol.error(s"Malformed JSON message: ${Debug.message(e)}"))
          None
    objOpt.foreach(dispatchIncoming)

  private def dispatchIncoming(obj: ujson.Obj): Unit =
    def str(key: String): String = obj.value.get(key).flatMap(_.strOpt).getOrElse("")
    def strOpt(key: String): Option[String] = obj.value.get(key).flatMap(_.strOpt)
    def intOpt(key: String): Option[Int] = obj.value.get(key).flatMap(_.numOpt).map(_.toInt)
    def bool(key: String): Boolean = obj.value.get(key).flatMap(_.boolOpt).getOrElse(false)
    def boolOpt(key: String): Option[Boolean] = obj.value.get(key).flatMap(_.boolOpt)
    def strList(key: String): List[String] =
      obj.value.get(key).flatMap(_.arrOpt).map(_.toList.flatMap(_.strOpt)).getOrElse(Nil)
    def strListOpt(key: String): Option[List[String]] =
      obj.value.get(key).flatMap(_.arrOpt).map(_.toList.flatMap(_.strOpt))

    val msgType = str("type").trim.toLowerCase(Locale.ROOT)
    msgType match
      case "permission_response" | "ask_response" | "skill_response" | "continue_response" | "trust_response" =>
        val id = str("id")
        val pending = pendingRequests.get(id)
        if pending != null then
          if pending.expectedResponseType == msgType then
            if pendingRequests.remove(id, pending) then pending.future.complete(obj)
          else
            emit(IdeProtocol.warn(s"Ignoring mismatched response '$msgType' for request '$id'"))
      case "cancel" =>
        cancelGeneration.incrementAndGet()
        cancelAllPending("cancelled")
        activeSession.foreach(_.interruptActive())
      case "steer" | "prompt" =>
        val text = str("text")
        IdeProtocol.parseImages(obj) match
          case Left(err) => emit(IdeProtocol.error(err))
          case Right(images) =>
            turnStateLock.synchronized:
              activeSession match
                case Some(session) if busy =>
                  session.steer(text, images)
                  actions.offer(Action.WakeMonitor)
                case _ =>
                  actions.offer(Action.Prompt(text, images, cancelGeneration.get()))
      case "run_scala" => actions.offer(Action.RunScala(str("code"), cancelGeneration.get()))
      case "command" => actions.offer(Action.Command(str("line"), cancelGeneration.get()))
      case "set_mode" => actions.offer(Action.SetMode(str("mode")))
      case "set_model" => actions.offer(Action.SetModel(str("model"), str("scope")))
      case "set_effort" => actions.offer(Action.SetEffort(str("effort"), str("scope")))
      case "set_classified_model" => actions.offer(Action.SetClassifiedModel(str("model")))
      case "probe_provider" =>
        actions.offer(
          Action.ProbeProvider(
            requestId = str("requestId"),
            name = str("name"),
            preset = str("preset"),
            api = str("api"),
            url = str("url"),
            apiKey = str("apiKey"),
            isNew = bool("isNew"),
          )
        )
      case "save_provider" =>
        actions.offer(
          Action.SaveProvider(
            name = str("name"),
            preset = str("preset"),
            api = str("api"),
            url = str("url"),
            apiKey = str("apiKey"),
            selectModel = str("selectModel"),
            selectEffort = str("selectEffort"),
            initProject = bool("initProject"),
          )
        )
      case "toggle_provider" =>
        actions.offer(Action.ToggleProvider(str("name"), bool("enabled")))
      case "shortlist_provider_models" =>
        actions.offer(Action.ShortlistProviderModels(str("name"), str("mode"), strList("selectedIds")))
      case "configure_model" =>
        val webSearchOpt: Option[Option[Boolean]] = obj.value.get("webSearch").map {
          case ujson.Null => None
          case ujson.Bool(b) => Some(b)
          case _ => None
        }
        actions.offer(
          Action.ConfigureModel(
            provider = str("provider"),
            alias = str("alias"),
            modelId = strOpt("modelId"),
            displayName = strOpt("displayName"),
            reasoning = strOpt("reasoning"),
            efforts = strListOpt("efforts"),
            contextWindow = strOpt("contextWindow"),
            webSearch = webSearchOpt,
            enabled = boolOpt("enabled"),
          )
        )
      case "chatgpt_login_start" => actions.offer(Action.ChatGptLoginStart(bool("again")))
      case "chatgpt_login_paste" => actions.offer(Action.ChatGptLoginPaste(str("url")))
      case "chatgpt_login_cancel" => actions.offer(Action.ChatGptLoginCancel)
      case "write_starter_config" => actions.offer(Action.WriteStarterConfig)
      case "skip_setup" => actions.offer(Action.SkipSetup)
      case "new_session" => actions.offer(Action.NewSession)
      case "reset_repl" => actions.offer(Action.ResetRepl)
      case "compact" => actions.offer(Action.Compact(str("instructions"), cancelGeneration.get()))
      case "save_session" => actions.offer(Action.SaveSession(str("path")))
      case "resume_session" => actions.offer(Action.ResumeSession(str("path")))
      case "list_sessions" => actions.offer(Action.ListSessions)
      case "revoke_grant" =>
        val kind = strOpt("kind")
        val target = strOpt("target")
        val access = strOpt("access")
        val idx = intOpt("index")
        val all = bool("all")
        activeSession match
          case Some(session) => session.revokeGrant(kind, target, access, idx, all, asyncState = true)
          case None => actions.offer(Action.RevokeGrant(kind, target, access, idx, all))
      case "kill_process" =>
        val target = str("target")
        activeSession match
          case Some(session) => session.killProcess(target, asyncState = true)
          case None => actions.offer(Action.KillProcess(target))
      case "stop_monitor" =>
        val target = str("target")
        activeSession match
          case Some(session) => session.stopMonitor(target, asyncState = true)
          case None => actions.offer(Action.StopMonitor(target))
      case "check_path_policy" =>
        val reqId = str("requestId")
        val path = str("path")
        activeSession match
          case Some(session) => session.checkPathPolicy(reqId, path)
          case None =>
            val within =
              try
                val p = PlatformPath.parse(path.trim)
                val resolved = (if p.isAbsolute then p else cwd.resolve(p).nn).normalize.nn
                PlatformPath.within(PlatformPath.canonical(resolved), PlatformPath.canonical(cwd))
              catch case NonFatal(_) => false
            emit(IdeProtocol.pathPolicyResult(reqId, path, classified = false, access = "none", locked = false, within))
      case "toggle_skill" =>
        actions.offer(Action.ToggleSkill(str("name"), str("source"), bool("enabled")))
      case "delete_skill" =>
        actions.offer(Action.DeleteSkill(str("name"), str("source")))
      case "init_project" => actions.offer(Action.InitProject)
      case "get_state" => actions.offer(Action.GetState)
      case "quit" => initiateShutdown()
      case other =>
        emit(IdeProtocol.warn(s"Unknown IDE protocol message type '$other'"))

  // ── shared provider, key, and onboarding helpers ───────────────────

  private val ProviderNameRegex = "[A-Za-z][A-Za-z0-9._-]*".r

  private def validateProviderName(raw: String): Either[String, String] =
    val name = raw.trim
    if ProviderNameRegex.matches(name) then Right(name)
    else Left(s"'$name' cannot be a provider name: start with a letter, then letters, digits, '.', '_' or '-'.")

  private def validateHttpUrl(raw: String): Either[String, String] =
    val url = raw.trim.stripSuffix("/")
    val valid =
      try
        val uri = URI(url)
        Option(uri.getScheme).exists(s => s.equalsIgnoreCase("http") || s.equalsIgnoreCase("https")) &&
        Option(uri.getHost).exists(_.nonEmpty)
      catch case _: URISyntaxException => false
    if valid then Right(url) else Left(s"'$url' is not a valid http or https URL.")

  private def normalizedOrigin(raw: Option[String]): Option[(String, String, Int)] =
    raw.map(_.trim).filter(_.nonEmpty).flatMap: s =>
      try
        val uri = URI(s)
        val scheme = Option(uri.getScheme).map(_.toLowerCase(Locale.ROOT)).filter(_.nonEmpty)
        val host = Option(uri.getHost).map(_.toLowerCase(Locale.ROOT)).filter(_.nonEmpty)
        val port =
          if uri.getPort >= 0 then uri.getPort
          else if scheme.contains("https") then 443
          else if scheme.contains("http") then 80
          else -1
        for sc <- scheme; h <- host yield (sc, h, port)
      catch case _: URISyntaxException => None

  /** True when two optional base URLs point to the same HTTP(S) origin (or both are absent). */
  private def sameOrigin(a: Option[String], b: Option[String]): Boolean =
    (a.map(_.trim).filter(_.nonEmpty), b.map(_.trim).filter(_.nonEmpty)) match
      case (None, None) => true
      case (Some(_), Some(_)) =>
        (normalizedOrigin(a), normalizedOrigin(b)) match
          case (Some(oa), Some(ob)) => oa == ob
          case _ => false
      case _ => false

  private def allocateKeyVariable(name: String, keys: KeyBindings): String =
    val base = name.toUpperCase(Locale.ROOT).map(c => if c.isLetterOrDigit then c else '_') + "_API_KEY"
    (Iterator(base) ++ Iterator.from(2).map(n => s"${base}_$n"))
      .find(v => keys.get(v).isEmpty && !keys.names.contains(v)).get

  private def chatGptEmailOpt: Option[String] =
    chatGptAuth.load().map(saved => saved.email.getOrElse("signed in"))

  private def buildPresetsJson(keys: KeyBindings, configured: Set[String], email: Option[String]): ujson.Arr =
    ujson.Arr.from(ProviderPreset.all.map(IdeProtocol.providerPresetJson(_, keys, configured, email)))

  private def buildProvidersJson(
    configuration: Configuration,
    lists: ModelListStore,
    inUseProviders: Set[String],
    email: Option[String],
  ): ujson.Arr =
    val settings = configuration.settings
    val names = settings.providers.keys.toList.sorted
    val endpoints = names.flatMap: name =>
      val p = settings.providers(name)
      if p.models.isEmpty then None else ModelCatalog.endpoint(name, p, configuration.keys)
    val storedByProvider = if endpoints.isEmpty then Map.empty[String, List[ModelSpec]] else lists.load(endpoints)
    ujson.Arr.from(names.map: name =>
      val p = settings.providers(name)
      val offered =
        if !p.enabled then "disabled"
        else if p.models.isEmpty then "all listed"
        else ProviderEdits.offered(p, storedByProvider.getOrElse(name, Nil))
      IdeProtocol.providerSummaryJson(name, p, configuration.keys, inUseProviders.contains(name), offered, email))

  private def parentProjectConfigDisplay: Option[String] =
    Config.projectRoot(cwd)
      .filterNot(root => Config.samePath(root, cwd) || Config.samePath(root.resolve(".atc").nn, globalDir))
      .map(root => PlatformPath.display(Config.projectPath(root)))

  private def cwdReadableFor(configuration: Configuration): Boolean =
    Policy(configuration.fileRules(cwd), Nil, Nil, _ => Decision.Deny)
      .effective(ScopeId.Base, PlatformPath.canonical(cwd)).canRead

  private def projectConfigExistsAtCwd: Boolean =
    val project = Config.projectPath(cwd)
    Files.exists(project, LinkOption.NOFOLLOW_LINKS) || Config.samePath(project, globalPath)

  private def canSkipSetup(configuration: Configuration): Boolean =
    val catalog =
      ModelCatalog.from(configuration.settings, configuration.keys, store = Some(ModelListStore.in(globalDir)))
    catalog.configured.nonEmpty || catalog.labels.nonEmpty ||
    configuration.settings.providers.values.exists: p =>
      p.enabled &&
        (configuration.keys.apiKey(p).isDefined ||
          (p.api.flatMap(ProviderConfig.canonicalApi).contains("chatgpt") && chatGptAuth.load().isDefined))

  private def emitSetupState(configuration: Configuration, reason: String, message: Option[String]): Unit =
    val lists = ModelListStore.in(globalDir)
    val globalExists = Files.isRegularFile(globalPath)
    val configuredNames = if globalExists then configuration.settings.providers.keySet else Set.empty[String]
    val email = chatGptEmailOpt
    val presets = buildPresetsJson(configuration.keys, configuredNames, email)
    val providers = if globalExists then buildProvidersJson(configuration, lists, Set.empty, email) else ujson.Arr()
    emit(
      IdeProtocol.setupRequired(
        version = Main.Version,
        cwd = PlatformPath.display(cwd),
        reason = reason,
        globalConfigExists = globalExists,
        projectConfigExists = projectConfigExistsAtCwd,
        cwdReadable = cwdReadableFor(configuration),
        canSkip = canSkipSetup(configuration),
        presets = presets,
        providers = providers,
        message = message,
        parentProjectConfig = parentProjectConfigDisplay,
      )
    )

  /** Interactive onboarding loop shown before a [[RunningSession]] starts when no
    * `~/.atc/config.json` exists yet or no usable model is configured. */
  private def runSetupLoop(
    initialConfig: Configuration,
    reason: String,
    message: Option[String],
  ): Option[Configuration] =
    var currentConfig = initialConfig
    val lists = ModelListStore.in(globalDir)
    emitSetupState(currentConfig, reason, message)

    while !closing.get() do
      val action = actions.take()
      if closing.get() || action == Action.Quit then return None
      try
        action match
          case Action.Quit => return None
          case Action.GetState => emitSetupState(currentConfig, reason, message)
          case Action.SkipSetup =>
            return Some(currentConfig)
          case Action.WriteStarterConfig =>
            val created = Config.ensureGlobal(globalPath)
            if created.nonEmpty then
              emit(IdeProtocol.success(s"Wrote ${created.map(PlatformPath.display).mkString(" and ")}."))
            else emit(IdeProtocol.info(s"${PlatformPath.display(globalPath)} already exists."))
            currentConfig = loadConfiguration()
            emitSetupState(currentConfig, reason, None)
          case Action.InitProject =>
            val target = Config.projectPath(cwd)
            if Files.exists(target, LinkOption.NOFOLLOW_LINKS) || Config.samePath(target, globalPath) then
              emit(IdeProtocol.info(s"${PlatformPath.display(target)} already exists."))
            else
              val created = ProjectTrust.initProject(cwd, globalDir).map(p => PlatformPath.portable(cwd.relativize(p)))
              emit(IdeProtocol.success(s"Wrote ${created.mkString(" and ")}."))
              currentConfig = loadConfiguration()
              emitSetupState(currentConfig, reason, None)
          case probe: Action.ProbeProvider =>
            handleProbeProvider(probe, currentConfig, Some(lists), Nil)
          case save: Action.SaveProvider =>
            handleSaveProvider(save, currentConfig, lists) match
              case Right((providerName, modelRefOpt, createdGlobal)) =>
                emit(IdeProtocol.providerSaved(providerName, modelRefOpt, createdGlobal))
                return Some(loadConfiguration())
              case Left(err) =>
                emit(IdeProtocol.error(err))
          case Action.ToggleProvider(name, enabled) =>
            val edits = ProviderEdits.setEnabled(name, enabled)
            applyProviderEdits(currentConfig, edits, None) match
              case Right(_) =>
                currentConfig = loadConfiguration()
                emit(IdeProtocol.success(s"$name turned ${if enabled then "on" else "off"}"))
                emitSetupState(currentConfig, reason, None)
              case Left(err) => emit(IdeProtocol.error(err))
          case Action.ChatGptLoginStart(again) =>
            startChatGptLogin(again)
          case Action.ChatGptLoginPaste(url) =>
            pasteChatGptLogin(url)
          case Action.ChatGptLoginCancel =>
            closeChatGptLogin()
          case Action.ChatGptLoginCompleted(ok, email, err) =>
            emit(IdeProtocol.chatGptLoginResult(ok = ok, email = email, error = err))
            if ok then emitSetupState(currentConfig, reason, None)
          case _ =>
            emit(IdeProtocol.info("Finish setting up a model provider first to start a session."))
      catch
        case e: App.Exit => throw e
        case NonFatal(e) =>
          emit(IdeProtocol.error(Debug.message(e)))
          Debug.trace(e)
    None

  private def handleProbeProvider(
    probe: Action.ProbeProvider,
    configuration: Configuration,
    lists: Option[ModelListStore],
    inUseSpecs: List[ModelSpec],
  ): Unit =
    if closing.get() then return
    val _ = probeExecutor.submit(new Runnable:
      override def run(): Unit =
        try
          val trimmedName = probe.name.trim
          val trimmedPreset = probe.preset.trim
          val trimmedUrl = Option(probe.url.trim).filter(_.nonEmpty)
          val validatedUrl =
            trimmedUrl.map(u => validateHttpUrl(u).fold(msg => throw IllegalArgumentException(msg), identity))
          val typedKey = Option(probe.apiKey.trim).filter(_.nonEmpty)

          // Never inherit an existing provider's stored credentials when creating a new custom server.
          val existingOpt =
            if probe.isNew && trimmedPreset.isEmpty then None
            else Option(trimmedName).filter(_.nonEmpty).flatMap(configuration.settings.providers.get)
          val presetOpt =
            if probe.isNew && trimmedPreset.isEmpty then None
            else
              Option(trimmedPreset).filter(_.nonEmpty).flatMap(n => ProviderPreset.all.find(_.name == n))
                .orElse(Option(trimmedName).filter(_.nonEmpty).flatMap(n => ProviderPreset.all.find(_.name == n)))

          // Bind stored credential reuse strictly to the previously configured/preset origin.
          val (providerName, baseProvider, allowStoredKeys) = existingOpt match
            case Some(p) =>
              val updatedUrl = validatedUrl.orElse(p.url)
              val originMatches = sameOrigin(p.url, updatedUrl)
              val sanitized =
                if originMatches then p.copy(url = updatedUrl)
                else p.copy(url = updatedUrl, key = None, keyEnv = None)
              (trimmedName, sanitized, originMatches)
            case None =>
              presetOpt match
                case Some(preset) =>
                  val updatedUrl = validatedUrl.orElse(preset.url)
                  val originMatches = sameOrigin(preset.url, updatedUrl)
                  val sanitized =
                    if originMatches then preset.config.copy(url = updatedUrl)
                    else preset.config.copy(url = updatedUrl, key = None, keyEnv = None)
                  (preset.name, sanitized, originMatches)
                case None =>
                  val name = if trimmedName.nonEmpty then trimmedName else "custom"
                  val api = Option(probe.api.trim).filter(_.nonEmpty).getOrElse("openai")
                  val url =
                    validatedUrl.getOrElse(throw IllegalArgumentException("Base URL is required for custom providers."))
                  val keyVar = Option.when(typedKey.isDefined)(allocateKeyVariable(name, configuration.keys))
                  (name, ProviderConfig(api = Some(api), url = Some(url), key = keyVar.map(v => s"$${$v}")), false)

          val keyVar = baseProvider.key.flatMap(KeyBindings.envRefName).orElse(baseProvider.keyEnv)
          val effectiveProvider =
            if typedKey.isDefined && keyVar.isEmpty then
              val v = allocateKeyVariable(providerName, configuration.keys)
              baseProvider.copy(key = Some(s"$${$v}"))
            else baseProvider
          val effectiveKeyVar = effectiveProvider.key.flatMap(KeyBindings.envRefName).orElse(effectiveProvider.keyEnv)
          val baseKeys = if allowStoredKeys then configuration.keys else KeyBindings.empty
          val effectiveKeys = (effectiveKeyVar, typedKey) match
            case (Some(v), Some(k)) => KeyBindings((Path.of("(typed)"), Map(v -> k)) :: baseKeys.files)
            case _ => baseKeys

          val endpointOpt = ModelCatalog.endpoint(providerName, effectiveProvider, effectiveKeys)
          val listed: List[ModelSpec] = endpointOpt match
            case None =>
              if existingOpt.exists(_.models.nonEmpty) && allowStoredKeys then Nil
              else
                val varHint = effectiveKeyVar.fold("API key")(v => s"API key ($v)")
                throw IllegalArgumentException(s"Enter an $varHint to fetch models for $providerName.")
            case Some(spec) =>
              val fetched = ChatModel.listModels(spec)
              if existingOpt.isDefined && allowStoredKeys then lists.foreach(_.save(spec, fetched))
              else if fetched.nonEmpty then probedModels.put(providerName, spec -> fetched)
              // What the stored list and the probe keep is what the provider itself said; the
              // preset catalog only describes the choices shown for it.
              fetched.map(ModelPresets.load(globalDir).apply)

          val choices = ProviderEdits.choices(effectiveProvider, listed)
          val usedForProvider = inUseSpecs.filter(_.provider == providerName)
          def isUsed(c: ProviderEdits.Choice): Boolean = usedForProvider.exists: m =>
            c match
              case ProviderEdits.Choice.Configured(alias, _) => m.alias == alias
              case ProviderEdits.Choice.Listed(spec) => spec.modelId == m.modelId

          val jsonChoices = ujson.Arr.from(choices.map(c => IdeProtocol.providerChoiceJson(c, isUsed(c))))
          emit(IdeProtocol.providerModelsResult(probe.requestId, providerName, ok = true, choices = jsonChoices))
        catch
          case NonFatal(e) =>
            val msg = Debug.causes(e).flatMap(t => Option(t.getMessage)).filter(_.nonEmpty).distinct.mkString(": ")
            val detail = if msg.nonEmpty then msg else Debug.message(e)
            val label = Option(probe.name.trim).filter(_.nonEmpty).orElse(Option(probe.preset.trim).filter(_.nonEmpty))
              .getOrElse("provider")
            emit(IdeProtocol.providerModelsResult(
              probe.requestId,
              label,
              ok = false,
              choices = ujson.Arr(),
              error = Some(detail)
            )))

  private def applyProviderEdits(
    configuration: Configuration,
    edits: List[ProviderEdits.Edit],
    into: Option[Path],
  ): Either[String, List[Path]] =
    val files =
      edits.flatMap(e => into.fold(ProviderEdits.files(configuration.layers, e, globalPath))(List(_)).map(_ -> e))
        .groupMap(_._1)(_._2)
    try
      ConfigCommands.editConfigs(cwd, globalDir, files.keys.toList) {
        files.foreach: (path, es) =>
          Config.editFile(path): text =>
            es.foldLeft(text)((t, e) => ObjectText.withMember(t, e.path, e.value, path.toString))
      } {
        // Validate by loading the resulting configuration immediately so rollback triggers on invalid edits.
        Config.load(cwd, args.config, globalPath, bundledGlobal = false, trustProject = args.approveAll)
      }
      Right(files.keys.toList)
    catch
      case NonFatal(e) => Left(s"Nothing changed: ${Debug.message(e)}")

  private def handleSaveProvider(
    save: Action.SaveProvider,
    configuration: Configuration,
    lists: ModelListStore,
  ): Either[String, (String, Option[String], Boolean)] =
    val globalMissing = !Files.isRegularFile(globalPath)
    val presetOpt = Option(save.preset.trim).filter(_.nonEmpty).flatMap(n => ProviderPreset.all.find(_.name == n))
    val rawName = Option(save.name.trim).filter(_.nonEmpty).orElse(presetOpt.map(_.name)).getOrElse("")
    val existingOpt = if globalMissing then None else configuration.settings.providers.get(rawName)
    val typedKey = Option(save.apiKey.trim).filter(_.nonEmpty)
    val trimmedUrl = Option(save.url.trim).filter(_.nonEmpty)

    val validatedResult: Either[String, (String, ProviderConfig, Option[String], Boolean)] = existingOpt match
      case Some(existing) =>
        val urlCheck: Either[String, Option[String]] = trimmedUrl match
          case None => Right(existing.url)
          case Some(u) => validateHttpUrl(u).map(Some(_))
        urlCheck.map: urlOpt =>
          val existingVar = existing.key.flatMap(KeyBindings.envRefName).orElse(existing.keyEnv)
          val keyVar =
            existingVar.orElse(Option.when(typedKey.isDefined)(allocateKeyVariable(rawName, configuration.keys)))
          // When rotating a provider that previously stored a literal `key`, migrate it to `${VAR}`.
          val updatedKey =
            if typedKey.isDefined && existingVar.isEmpty then keyVar.map(v => s"$${$v}")
            else existing.key.orElse(if existing.keyEnv.isDefined then None else keyVar.map(v => s"$${$v}"))
          val updated = existing.copy(url = urlOpt, key = updatedKey)
          (rawName, updated, keyVar, false)
      case None =>
        presetOpt match
          case Some(preset) =>
            val urlCheck: Either[String, Option[String]] = trimmedUrl match
              case None => Right(preset.url)
              case Some(u) => validateHttpUrl(u).map(Some(_))
            urlCheck.map: urlOpt =>
              (preset.name, preset.config.copy(url = urlOpt), preset.keyVariable, true)
          case None =>
            for
              name <- validateProviderName(rawName)
              _ <-
                if !globalMissing && configuration.settings.providers.keys.exists(_.equalsIgnoreCase(name)) then
                  Left(s"Provider '$name' already exists.")
                else Right(())
              api <- ProviderConfig.canonicalApi(Option(save.api.trim).filter(_.nonEmpty).getOrElse("openai"))
                .toRight(s"Unknown provider API '${save.api}' (expected: ${ProviderConfig.apiNames}).")
              urlOpt <- trimmedUrl match
                case None if api == "openai" || api == "anthropic" || api == "openai-responses" =>
                  Left("Base URL is required for custom providers.")
                case None => Right(None)
                case Some(u) => validateHttpUrl(u).map(Some(_))
            yield
              val keyVar = Option.when(typedKey.isDefined)(allocateKeyVariable(name, configuration.keys))
              val cfg = ProviderConfig(api = Some(api), url = urlOpt, key = keyVar.map(v => s"$${$v}"))
              (name, cfg, keyVar, true)

    validatedResult.flatMap: (providerName, providerCfg, keyVarOpt, isNew) =>
      val previousKeyVal: Option[(String, Option[String])] =
        for
          keyVar <- keyVarOpt
          if typedKey.isDefined
        yield
          val prev =
            if Files.isRegularFile(globalKeysPath) then
              Try(KeyBindings.load(List(globalKeysPath)).files.headOption.flatMap(_._2.get(keyVar))).toOption.flatten
            else None
          keyVar -> prev
      def rollbackKeys(): Unit =
        previousKeyVal.foreach: (keyVar, prevVal) =>
          try
            prevVal match
              case Some(old) => KeyBindings.bind(globalKeysPath, keyVar, old)
              case None => KeyBindings.unbind(globalKeysPath, keyVar)
          catch case NonFatal(e) => Debug.trace(e)

      try
        for keyVar <- keyVarOpt; keyValue <- typedKey do KeyBindings.bind(globalKeysPath, keyVar, keyValue)

        val writeOutcome: Either[String, Boolean] =
          if globalMissing then
            val presetForWrite = presetOpt match
              case Some(p) => p.copy(url = providerCfg.url)
              case None =>
                ProviderPreset(
                  name = providerName,
                  label = providerName,
                  api = providerCfg.api.getOrElse("openai"),
                  url = providerCfg.url,
                  key = providerCfg.key,
                )
            Config.writeGlobalConfig(globalPath, List(presetForWrite))
            if providerCfg.api.flatMap(ProviderConfig.canonicalApi).contains("echo") then
              val echoAlias = Option(save.selectModel.trim).filter(_.nonEmpty)
                .map(r => if r.contains("/") then r.drop(r.indexOf('/') + 1) else r).getOrElse("echo")
              Config.editFile(globalPath): text =>
                ObjectText.withMember(
                  text,
                  List("providers", providerName, "models", echoAlias),
                  Some(ujson.Obj()),
                  globalPath.toString,
                )
            Right(true)
          else if isNew then
            val edit = ProviderEdits.Edit(List("providers", providerName), Some(writeJs(providerCfg)))
            applyProviderEdits(configuration, List(edit), into = Some(globalPath)).map(_ => false)
          else
            val edits = List.newBuilder[ProviderEdits.Edit]
            if trimmedUrl.isDefined && providerCfg.url != existingOpt.flatMap(_.url) then
              edits += ProviderEdits.Edit(List("providers", providerName, "url"), providerCfg.url.map(ujson.Str(_)))
            if providerCfg.key != existingOpt.flatMap(_.key) then
              edits += ProviderEdits.Edit(List("providers", providerName, "key"), providerCfg.key.map(ujson.Str(_)))
            val editList = edits.result()
            if editList.isEmpty then Right(false)
            else applyProviderEdits(configuration, editList, into = None).map(_ => false)

        writeOutcome match
          case Left(err) =>
            rollbackKeys()
            Left(err)
          case Right(createdGlobal) =>
            val selectedRef = Option(save.selectModel.trim).filter(_.nonEmpty).map: raw =>
              if raw.toLowerCase(Locale.ROOT).startsWith(providerName.toLowerCase(Locale.ROOT) + "/") then raw
              else s"$providerName/$raw"
            selectedRef.foreach(Models.rememberLast(globalDir, _))

            val selectedEffort = Option(save.selectEffort.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty)
            if createdGlobal then
              selectedEffort.foreach: eff =>
                if eff == ModelConfig.DefaultEffort || ModelConfig.ReasoningEfforts.contains(eff) then
                  Config.setTopLevel(globalPath, "effort", ujson.Str(eff), after = List("model"))

            if save.initProject && !projectConfigExistsAtCwd then
              try ProjectTrust.initProject(cwd, globalDir)
              catch
                case NonFatal(e) =>
                  emit(IdeProtocol.warn(s"Could not initialize .atc/config.json: ${Debug.message(e)}"))

            Option(probedModels.remove(providerName)).foreach { case (spec, fetched) => lists.save(spec, fetched) }
            Right((providerName, selectedRef, createdGlobal))
      catch
        case NonFatal(e) =>
          rollbackKeys()
          Left(s"Could not save provider '$providerName': ${Debug.message(e)}")

  private def closeChatGptLogin(): Unit = chatGptLock.synchronized:
    activeChatGptLogin.foreach: login =>
      try login.close()
      catch case NonFatal(_) => ()
    activeChatGptLogin = None

  private def startChatGptLogin(again: Boolean): Unit =
    if !again then
      chatGptAuth.load() match
        case Some(saved) =>
          actions.offer(Action.ChatGptLoginCompleted(ok = true, email = saved.email, error = None))
          return
        case None => ()
    closeChatGptLogin()
    try
      val login = chatGptAuth.begin()
      chatGptLock.synchronized { activeChatGptLogin = Some(login) }
      emit(IdeProtocol.chatGptLoginStarted(login.url))
      login.completion.whenComplete { (signIn, err) =>
        val claimed = chatGptLock.synchronized:
          val same = activeChatGptLogin.exists(_ eq login)
          if same then activeChatGptLogin = None
          same
        try login.close()
        catch case NonFatal(_) => ()
        if claimed && !closing.get() then
          if err != null then
            val cause = Option(err.getCause).getOrElse(err)
            actions.offer(Action.ChatGptLoginCompleted(ok = false, email = None, error = Some(Debug.message(cause))))
          else if signIn != null then
            actions.offer(Action.ChatGptLoginCompleted(ok = true, email = signIn.email, error = None))
      }
    catch
      case NonFatal(e) =>
        emit(IdeProtocol.chatGptLoginResult(ok = false, error = Some(Debug.message(e))))

  private def pasteChatGptLogin(url: String): Unit =
    val loginOpt = chatGptLock.synchronized(activeChatGptLogin)
    loginOpt match
      case None =>
        emit(IdeProtocol.chatGptLoginResult(ok = false, error = Some("No ChatGPT sign-in is currently in progress.")))
      case Some(login) =>
        login.paste(url) match
          case Right(signIn) =>
            val claimed = chatGptLock.synchronized:
              val same = activeChatGptLogin.exists(_ eq login)
              if same then activeChatGptLogin = None
              same
            try login.close()
            catch case NonFatal(_) => ()
            if claimed then
              actions.offer(Action.ChatGptLoginCompleted(ok = true, email = signIn.email, error = None))
          case Left(why) =>
            emit(IdeProtocol.chatGptLoginResult(ok = false, error = Some(why)))

  /** Load configuration layers with the same security checks as [[atc.Setup.load]]:
    * foreign project configs are ignored and untrusted project grants require explicit
    * user confirmation via `trust_request` (failing closed unless `--approve-all`). */
  private def loadConfiguration(): Configuration =
    val globalMissing = !Files.isRegularFile(globalPath)
    val bundledGlobal = globalMissing && args.config.isEmpty
    if bundledGlobal then
      emit(
        IdeProtocol.info(
          s"Using the built-in starting config (no ${PlatformPath.display(globalPath)} yet; run `atc --init-global` to create it)."
        )
      )

    for (dir, owner) <- Config.foreignProjects(cwd) do
      val shown = PlatformPath.display(dir.resolve(".atc").nn)
      emit(IdeProtocol.warn(s"Ignoring the project config in $shown: it belongs to another user ($owner)."))

    def loadConfig(): Configuration =
      Config.load(cwd, args.config, globalPath, bundledGlobal = bundledGlobal, trustProject = args.approveAll)

    val initial = loadConfig()
    val configuration =
      ProjectTrust.pending(cwd, globalDir)
        .filterNot(_ => args.approveAll)
        .filterNot(p => trustDeclinedRoots.contains(PlatformPath.canonical(p.root))) match
        case None => initial
        case Some(pending) =>
          val (what, file) =
            if Files.isRegularFile(Config.projectPath(pending.root)) then
              "project config" -> Config.projectPath(pending.root)
            else "project key file" -> Config.keysPath(pending.root)
          val rows = pending.diff
          val hasVisibleDiff = rows.exists(_.exists { case _: ProjectTrust.DiffPart.Plain => false; case _ => true })
          val notes = List(
            Option.when(pending.changed && pending.previous.isEmpty)(
              "The previous approval did not record individual grants; showing all current grants."
            ),
            Option.when(pending.changed && !hasVisibleDiff)(
              "The listed grants are unchanged; a key value or classified-model provider setting changed."
            ),
            Option.when(
              pending.changed &&
                (pending.grants.keys.nonEmpty || pending.grants.classifiedModel.isDefined ||
                  pending.previous.exists(p => p.keys.nonEmpty || p.classifiedModel.isDefined))
            )(
              "Key values and classified-model provider settings are not shown and may also have changed."
            ),
          ).flatten
          val answer = requestBlocking("trust_response")(id =>
            IdeProtocol.trustRequest(id, what, PlatformPath.display(file), pending.changed, rows, notes)
          )
          answer.flatMap(_.value.get("choice").flatMap(_.strOpt)).map(_.trim.toLowerCase(Locale.ROOT)) match
            case Some("trust") =>
              ProjectTrust.trust(pending, globalDir)
              loadConfig()
            case Some("quit") =>
              throw App.Exit(0)
            case _ =>
              trustDeclinedRoots += PlatformPath.canonical(pending.root)
              emit(IdeProtocol.info("Running without untrusted project grants; the agent asks for commands and hosts."))
              initial

    Config.projectRoot(cwd)
      .filterNot(root => Config.samePath(root, cwd) || Config.samePath(root.resolve(".atc").nn, globalDir))
      .foreach: root =>
        emit(
          IdeProtocol.info(s"Project config: ${PlatformPath.display(root.resolve(".atc").nn)}, above this directory.")
        )

    configuration

  /** Active IDE session wired with models, permission policy, host, sandbox and agent. */
  private final class RunningSession(val configuration: Configuration):
    val config: Config = configuration.settings
    val models: Models = Models(args, configuration, globalDir)
    private val initialModel: ChatModel = models.initial(msg => emit(IdeProtocol.warn(msg)))
    private val initialClassified: Option[ChatModel] = models.classified(message =>
      emit(IdeProtocol.warn(s"$message. Classified data is not sent to any model until /classifiedmodel chooses one."))
    )

    @volatile private var activeGeneration: Long = 0L
    @volatile private var cachedClassifiedCatalog: ModelCatalog =
      models.configuration.granting.catalog(ChatModel.listModels, models.lists)
    @volatile private var cachedAllSkills: List[Skill] = Nil
    private val stateExecutor: ExecutorService =
      Executors.newSingleThreadExecutor(Threads.daemon("atc-ide-state")(_))
    private val stateEmitPending = AtomicBoolean(false)

    private def isTurnCancelled: Boolean = isCancelled(activeGeneration)

    val sandbox: SandboxRepl = SandboxRepl(
      config,
      policy,
      host,
      onStatus = text => emit(IdeProtocol.status(text)),
      interrupted = () => isTurnCancelled,
      onError = msg => emit(IdeProtocol.error(msg)),
    )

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

    private def withClockPaused[T](body: => T): T = sandbox.withClockPaused(body)

    private def popupBlock[T](body: => T): T =
      popupLock.lockInterruptibly()
      try withClockPaused(body)
      finally popupLock.unlock()

    private def askPermission(request: PermissionRequest): Decision =
      App.askAndPersist(
        request,
        req => ProjectRules.plan(cwd, req).map(plan => ProjectRules.displayTarget(cwd, plan.config)),
        (req, target) =>
          popupBlock:
            requestBlocking("permission_response", Some(activeGeneration))(id =>
              IdeProtocol.permissionRequest(id, req, target)
            )
              .map(IdeProtocol.parsePermissionDecision(_, allowAlwaysPermitted = target.isDefined))
              .getOrElse(Decision.Deny)
        ,
        req => ProjectRules.save(cwd, req),
        msg => emit(IdeProtocol.info(msg)),
        msg => emit(IdeProtocol.error(msg)),
      )

    private val confirmSkillProposal: SkillWritePreview => Decision =
      App.skillConfirmer(
        args,
        preview =>
          val decision = popupBlock:
            requestBlocking("skill_response", Some(activeGeneration))(id => IdeProtocol.skillRequest(id, preview))
              .map(IdeProtocol.parseSkillDecision)
              .getOrElse(Decision.Deny)
          if decision == Decision.AllowOnce then refreshSkills()
          decision,
      )

    private val agentUi: IdeAgentUi = IdeAgentUi(emit, nextToolId)
    private val printLock = new AnyRef

    private val output: HostOutput = new HostOutput:
      override def fileChanged(change: FileChange): Unit =
        emit(IdeProtocol.fileChanged(change))
      def print(agentText: String, userText: String): Unit = printLock.synchronized:
        sandbox.session.foreach(_.printStream.print(agentText))
        agentUi.recordPrinted(agentText)
        emit(IdeProtocol.toolPrint(userText, classified = agentText != userText))
      override def commandRunning(commandLine: String): Unit =
        emit(IdeProtocol.commandRunning(commandLine))
      override def commandOutput(text: String): Unit =
        emit(IdeProtocol.commandOutput(text))
      override def whileCommandRuns[T](body: => T): T = withClockPaused(body)
      override def processStarted(id: Int, commandLine: String): Unit =
        emit(IdeProtocol.processEvent(s"$$ $commandLine  [p$id started]"))
        scheduleStateEmit()
      override def processInput(id: Int, text: String): Unit =
        emit(IdeProtocol.processEvent(s"p$id > ${text.stripSuffix("\n")}"))
      override def processExited(id: Int, exitCode: Int): Unit =
        emit(IdeProtocol.processEvent(s"[p$id exited $exitCode]"))
        scheduleStateEmit()
      override def monitorMessage(id: Int, name: String, text: String): Unit =
        agent.monitorMessage(id, name, text)
        scheduleStateEmit()
        if !closing.get() && !monitorsHeld && !busy then actions.offer(Action.WakeMonitor)
      override def monitorEvent(id: Int, text: String): Unit =
        emit(IdeProtocol.processEvent(s"[m$id $text]"))
        scheduleStateEmit()
      override def backgroundChanged(processes: Int, monitors: Int): Unit =
        scheduleStateEmit()

    private val llm: HostLlm = new HostLlm:
      def chat(message: String): String =
        val reply = withClockPaused(agent.model.simple(None, message))
        agent.recordUsage(Agent.Chat, reply.usage)
        reply.text
      def classifiedChat(message: String): String =
        val model = agent.classifiedModel.getOrElse(throw RuntimeException(
          "No classified model configured: set \"classifiedModel\" to an isolated model trusted with classified data."
        ))
        val reply = withClockPaused(model.simple(
          Some("You are a trusted assistant handling confidential data. Answer directly and concisely."),
          message,
        ))
        agent.recordUsage(Agent.ClassifiedChat, reply.usage)
        reply.text

    private val hostUi: HostUi = new HostUi:
      def askUser(question: String, options: List[String], multiple: Boolean): Option[String] =
        popupBlock:
          requestBlocking("ask_response", Some(activeGeneration))(id =>
            IdeProtocol.askRequest(id, question, options, multiple)
          )
            .flatMap(_.value.get("answer").flatMap(_.strOpt))
            .filter(_.trim.nonEmpty)
      def showTodos(items: List[Todo]): Unit =
        emit(IdeProtocol.todos(items))
      def setTitle(title: String): Unit =
        customTitle = Some(Notifier.clean(title)).filter(_.nonEmpty)
        emit(IdeProtocol.title(effectiveTitle))
      override def confirmSkill(preview: SkillWritePreview): Decision = confirmSkillProposal(preview)

    private def projectSkillsRoot: Path = Skills.projectRoot(cwd, globalDir)
    private val memoryStore: MemoryStore = MemoryStore(globalDir, projectSkillsRoot)
    private def loadAllSkills(): List[Skill] =
      Skills.loadAll(globalDir, Some(projectSkillsRoot), SlashCommand.reservedNames)
    private def loadSkills(): List[Skill] = Skills.active(loadAllSkills())
    private def refreshSkills(): List[Skill] =
      val all = loadAllSkills()
      cachedAllSkills = all
      all

    private val gitIgnore: GitIgnore = if config.respectGitignore then GitIgnore(cwd, policy) else GitIgnore.Disabled

    val host: Host = Host(
      policy,
      cwd,
      output,
      llm,
      hostUi,
      gitIgnore,
      () => models.configuration.hiddenEnvironmentVariables,
      () => loadSkills(),
      () => Some(projectSkillsRoot),
      globalDir,
      SlashCommand.reservedNames,
      Some(memoryStore),
    )

    private val conventions: List[(String, String)] = ProjectConventions.load(cwd, policy)

    val agent: Agent = Agent(
      config,
      AgentEnvironment.current(cwd, userPresent = true),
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

    val predictor: InputPredictor = InputPredictor(
      () => agent.model,
      () => agent.history,
      text => emit(IdeProtocol.suggestion(text)),
      agent.recordUsage(Agent.Prediction, _),
      enabled = config.predictInput,
    )

    private def effectiveTitle: String =
      val dir = Option(cwd.getFileName).fold(PlatformPath.display(cwd))(_.toString)
      customTitle.getOrElse(s"atc · $dir")

    private def classifiedCatalog: ModelCatalog = cachedClassifiedCatalog

    private def cwdReadable: Boolean =
      policy.effective(ScopeId.Base, PlatformPath.canonical(cwd)).canRead

    private def projectConfigExists: Boolean =
      val project = Config.projectPath(cwd)
      Files.exists(project, LinkOption.NOFOLLOW_LINKS) || Config.samePath(project, globalPath)

    private def hasPendingInput: Boolean =
      agent.queuedInputCount > 0 || (!monitorsHeld && agent.monitorMessageCount > 0)

    def interruptActive(): Unit =
      agent.interrupt()
      sandbox.interrupt()

    def steer(line: String, images: List[ImageInput] = Nil): Unit =
      if images.isEmpty && SlashCommand.isCommandLine(line) then
        val cmd = line.trim.takeWhile(!_.isWhitespace)
        emit(IdeProtocol.info(s"$cmd was not run: commands run between turns. Cancel the turn first."))
      else
        agent.submit(line, images)
        scheduleStateEmit()

    private def scheduleStateEmit(): Unit =
      if !closing.get() && stateEmitPending.compareAndSet(false, true) then
        try
          val _ = stateExecutor.submit(new Runnable:
            override def run(): Unit =
              stateEmitPending.set(false)
              if !closing.get() then
                try emitState()
                catch case NonFatal(e) => Debug.trace(e))
        catch
          case NonFatal(_) => stateEmitPending.set(false)

    def start(): Unit =
      refreshSkills()
      agentUi.onToolCompleted = () => scheduleStateEmit()
      agentUi.onConfirmMoreToolCalls = (used, budget) =>
        popupBlock:
          requestBlocking("continue_response", Some(activeGeneration))(id =>
            IdeProtocol.continueRequest(id, used, budget)
          )
            .flatMap(_.value.get("allow").flatMap(_.boolOpt))
            .getOrElse(false)
      models.catalog.refreshAsync(() => scheduleStateEmit())
      cachedClassifiedCatalog.refreshAsync(() => scheduleStateEmit())
      sandbox.warm()
      emit(IdeProtocol.ready(Main.Version, PlatformPath.display(cwd), buildState()))
      if !cwdReadable then
        emit(
          IdeProtocol.info(
            s"No configuration grants access to ${PlatformPath.display(cwd)}, so the agent has to ask for every file. " +
              "Initialize a project config (.atc/config.json) or add a rule to ~/.atc/config.json."
          )
        )

    def loop(): Unit =
      var running = true
      while running && !closing.get() do
        if hasPendingInput then
          val source = if agent.queuedInputCount > 0 then "steer" else "monitor"
          afterTurn(runTurn("", source, cancelGeneration.get()))
        else
          val action = actions.take()
          if closing.get() || action == Action.Quit then running = false
          else
            try
              action match
                case Action.Quit => running = false
                case Action.Prompt(text, images, gen) =>
                  if !isCancelled(gen) then
                    val trimmed = text.trim
                    if trimmed.nonEmpty || images.nonEmpty then
                      if images.isEmpty && SlashCommand.isCommandLine(trimmed) then
                        running = runSlashCommand(trimmed, gen)
                      else
                        monitorsHeld = false
                        afterTurn(runTurn(text, "user", gen, images = images))
                case Action.RunScala(code, gen) =>
                  if !isCancelled(gen) then runUserScala(code, gen)
                case Action.Command(line, gen) =>
                  if !isCancelled(gen) then running = runSlashCommand(line.trim, gen)
                case Action.SetMode(mode) => switchMode(mode)
                case Action.SetModel(ref, scope) => switchModel(ref, scope)
                case Action.SetEffort(effort, scope) => switchEffort(effort, scope)
                case Action.SetClassifiedModel(ref) => switchClassified(ref)
                case probe: Action.ProbeProvider =>
                  handleProbeProvider(probe, models.configuration, Some(models.lists), inUseModels.map(_._1))
                case save: Action.SaveProvider => saveProviderInSession(save)
                case Action.ToggleProvider(name, enabled) => toggleProviderInSession(name, enabled)
                case Action.ShortlistProviderModels(name, mode, selectedIds) =>
                  shortlistProviderModelsInSession(name, mode, selectedIds)
                case cfg: Action.ConfigureModel => configureModelInSession(cfg)
                case Action.ChatGptLoginStart(again) => startChatGptLogin(again)
                case Action.ChatGptLoginPaste(url) => pasteChatGptLogin(url)
                case Action.ChatGptLoginCancel => closeChatGptLogin()
                case Action.ChatGptLoginCompleted(ok, email, err) =>
                  emit(IdeProtocol.chatGptLoginResult(ok = ok, email = email, error = err))
                  if ok then
                    reloadModels()
                    emitState()
                case Action.WriteStarterConfig =>
                  val created = Config.ensureGlobal(globalPath)
                  if created.nonEmpty then
                    reloadModels()
                    emit(IdeProtocol.success(s"Wrote ${created.map(PlatformPath.display).mkString(" and ")}."))
                    emitState()
                  else emit(IdeProtocol.info(s"${PlatformPath.display(globalPath)} already exists."))
                case Action.SkipSetup => ()
                case Action.NewSession => newSession()
                case Action.ResetRepl => resetRepl()
                case Action.Compact(instructions, gen) =>
                  if !isCancelled(gen) then compact(instructions, gen)
                case Action.SaveSession(path) => saveSession(path)
                case Action.ResumeSession(path) => resumeSession(path)
                case Action.ListSessions => listSessions()
                case Action.RevokeGrant(kind, target, access, index, all) =>
                  revokeGrant(kind, target, access, index, all)
                case Action.KillProcess(target) => killProcess(target)
                case Action.StopMonitor(target) => stopMonitor(target)
                case Action.ToggleSkill(name, source, enabled) => toggleSkillInSession(name, source, enabled)
                case Action.DeleteSkill(name, source) => deleteSkillInSession(name, source)
                case Action.InitProject => initProject()
                case Action.GetState =>
                  refreshSkills()
                  emitState()
                case Action.WakeMonitor =>
                  if !closing.get() && hasPendingInput then
                    val source = if agent.queuedInputCount > 0 then "steer" else "monitor"
                    afterTurn(runTurn("", source, cancelGeneration.get()))
            catch
              case e: App.Exit => throw e
              case NonFatal(e) =>
                emit(IdeProtocol.error(Debug.message(e)))
                Debug.trace(e)

    def shutdown(): Unit =
      def cleanup(action: => Unit): Unit =
        try action
        catch case NonFatal(e) => Debug.trace(e)
      cleanup(stateExecutor.shutdownNow())
      cleanup(checkpoint())
      cleanup(predictor.invalidate())
      cleanup(sandbox.close())
      cleanup(host.killProcesses())
      cleanup(host.stopMonitors())
      cleanup(models.close())
      cleanup(ChatGPTAuth.closeDefault())

    // ── state snapshot ──────────────────────────────────────────────

    private def buildState(): ujson.Obj =
      val allSkills = cachedAllSkills
      val activeSkills = Skills.active(allSkills)
      val activeModel = agent.model
      val catalog = models.catalog
      val classifiedCat = classifiedCatalog
      val modelSpec = Try(catalog.find(activeModel.ref)).toOption
      val efforts =
        if activeModel.efforts.isEmpty then Nil else activeModel.efforts :+ ModelConfig.DefaultEffort
      val modelObj = ujson.Obj(
        "ref" -> activeModel.ref,
        "label" -> models.label(activeModel),
        "description" -> models.describe(activeModel),
        "modelId" -> activeModel.modelId,
        "webSearch" -> activeModel.webSearch,
        "effort" -> activeModel.effort.getOrElse(ModelConfig.DefaultEffort),
        "efforts" -> ujson.Arr.from(efforts),
      )
      modelSpec.flatMap(_.displayName).foreach(d => modelObj("displayName") = d)

      val classifiedObj: ujson.Value = agent.classifiedModel match
        case Some(m) =>
          ujson.Obj("ref" -> m.ref, "label" -> models.label(m), "description" -> models.describe(m))
        case None => ujson.Null

      val allModels = catalog.knownModels.map(spec => IdeProtocol.modelSpecJson(spec, catalog.label(spec)))
      val classifiedModels =
        classifiedCat.knownModels.map(spec => IdeProtocol.modelSpecJson(spec, classifiedCat.label(spec)))

      val runningProcs = host.runningProcessDetails
      val runningMons = host.runningMonitors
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
      val inUseProviders = inUseModels.map(_._1.provider).toSet
      val email = chatGptEmailOpt
      val providersJson = buildProvidersJson(models.configuration, models.lists, inUseProviders, email)
      val presetsJson = buildPresetsJson(models.configuration.keys, currentSettings.providers.keySet, email)

      val stateObj = ujson.Obj(
        "type" -> "state",
        "mode" -> policy.mode.label,
        "modeDescription" -> policy.mode.description,
        "model" -> modelObj,
        "classifiedModel" -> classifiedObj,
        "models" -> ujson.Arr.from(allModels),
        "classifiedModels" -> ujson.Arr.from(classifiedModels),
        "providers" -> providersJson,
        "providerPresets" -> presetsJson,
        "globalConfigExists" -> Files.isRegularFile(globalPath),
        "context" -> IdeProtocol.contextBreakdownJson(agent.contextBreakdown),
        "usage" -> ujson.Obj(
          "input" -> ujson.Num(agent.usage.input.toDouble),
          "output" -> ujson.Num(agent.usage.output.toDouble),
          "cacheRead" -> ujson.Num(agent.usage.cacheRead.toDouble),
          "toolCalls" -> agent.toolCalls,
          "byPurpose" -> IdeProtocol.usageByPurposeJson(agent.usageByPurpose),
        ),
        "todos" -> ujson.Arr.from(
          host.currentTodos.map(t => ujson.Obj("text" -> t.text, "status" -> t.status.toString))
        ),
        "task" -> IdeProtocol.taskJson(host.currentTaskNotes),
        "sessionGrants" -> IdeProtocol.grantsJson(policy.sessionGrants),
        "processes" -> ujson.Obj(
          "count" -> runningProcs.size,
          "ids" -> ujson.Arr.from(runningProcs.map((id, _) => s"p$id")),
          "items" -> ujson.Arr.from(
            runningProcs.map((id, cmd) => ujson.Obj("id" -> s"p$id", "command" -> PermissionRequest.visible(cmd)))
          ),
          "summary" -> host.processSummary,
        ),
        "monitors" -> ujson.Obj(
          "count" -> runningMons.size,
          "ids" -> ujson.Arr.from(runningMons.map(m => s"m${m.id}")),
          "items" -> ujson.Arr.from(
            runningMons.map: m =>
              val obj =
                ujson.Obj("id" -> s"m${m.id}", "name" -> PermissionRequest.visible(m.name), "runs" -> m.runs)
              m.lastError.foreach(err => obj("lastError") = PermissionRequest.visible(err))
              obj
          ),
          "summary" -> host.monitorSummary,
          "held" -> monitorsHeld,
          "pendingMessages" -> agent.monitorMessageCount,
        ),
        "queuedInputs" -> agent.queuedInputCount,
        "settings" -> settingsObj,
        "sandboxConfig" -> sandboxObj,
        "configLayers" -> configLayers,
        "skills" -> IdeProtocol.skillsJson(allSkills, cwd),
        "commands" -> IdeProtocol.commandsJson(activeSkills),
        "conventions" -> ujson.Arr.from(conventions.map(_._1)),
        "cwdReadable" -> cwdReadable,
        "projectConfigExists" -> projectConfigExists,
        "hasAutoSave" -> Files.exists(autoSaveFile),
        "busy" -> busy,
        "title" -> effectiveTitle,
        "approveAll" -> args.approveAll,
        "policySummary" -> policy.summary,
        "policy" -> IdeProtocol.policyJson(policy.snapshot),
      )
      currentSettings.model.foreach(m => stateObj("defaultModel") = m)
      currentSettings.effort.foreach(e => stateObj("defaultEffort") = e)
      parentProjectConfigDisplay.foreach(p => stateObj("parentProjectConfig") = p)
      stateObj

    private def emitState(): Unit = emit(buildState())

    // ── turns & REPL ────────────────────────────────────────────────

    private def discardQueuedSteering(): Unit =
      val queued = agent.takeQueuedInput()
      if queued.nonEmpty then emit(IdeProtocol.info(s"Discarded queued steering: ${queued.mkString("; ")}"))

    private def runTurn(
      input: String,
      source: String,
      generation: Long,
      displayInput: Option[String] = None,
      images: List[ImageInput] = Nil,
    ): TurnOutcome =
      if isCancelled(generation) then return TurnOutcome.Interrupted
      predictor.invalidate()
      turnStateLock.synchronized:
        activeGeneration = generation
        busy = true
      emit(IdeProtocol.turnStart(displayInput.getOrElse(input), source, images))
      emitState()
      val started = System.nanoTime()
      val (usageBefore, callsBefore) = (agent.usage, agent.toolCalls)
      var outcome = TurnOutcome.Failed
      try
        outcome = agent.turn(sandbox.ensure(), input, () => isCancelled(generation), images)
        outcome
      catch
        case _: CancelledException | _: InterruptedException =>
          Thread.interrupted()
          outcome = TurnOutcome.Interrupted
          outcome
        case NonFatal(e) =>
          emit(IdeProtocol.error(Debug.describe(e)))
          Debug.trace(e)
          TurnOutcome.Failed
      finally
        turnStateLock.synchronized { busy = false }
        val seconds = (System.nanoTime() - started) / 1e9
        val calls = agent.toolCalls - callsBefore
        val deltaUsage = TokenUsage(
          agent.usage.input - usageBefore.input,
          agent.usage.output - usageBefore.output,
          agent.usage.cacheRead - usageBefore.cacheRead,
        )
        emit(IdeProtocol.turnEnd(outcome, seconds, calls, deltaUsage, agent.contextUsage))
        emitState()
        if outcome == TurnOutcome.Finished && !hasPendingInput && !closing.get() then predictor.start()

    private def afterTurn(outcome: TurnOutcome): Unit =
      if outcome != TurnOutcome.Finished then monitorsHeld = true
      if outcome == TurnOutcome.Interrupted then discardQueuedSteering()
      refreshSkills()
      checkpoint()
      emitState()

    private def runUserScala(code: String, generation: Long): Unit =
      if code.trim.nonEmpty && !isCancelled(generation) then
        predictor.invalidate()
        turnStateLock.synchronized:
          activeGeneration = generation
          busy = true
        emit(IdeProtocol.turnStart(s"/run $code", "run"))
        emitState()
        val started = System.nanoTime()
        var outcome = TurnOutcome.Failed
        try
          val s = sandbox.ensure()
          agentUi.startUserRun(code)
          val (result, decisions) =
            ScalaToolRunner.evaluate(s, policy, agentUi, code, Map.empty, () => isCancelled(generation))
          agent.noteUserRan(code, result, decisions)
          outcome = if isCancelled(generation) then TurnOutcome.Interrupted else TurnOutcome.Finished
        catch
          case _: CancelledException | _: InterruptedException =>
            Thread.interrupted()
            outcome = TurnOutcome.Interrupted
            emit(IdeProtocol.info("Cancelled."))
          case NonFatal(e) =>
            emit(IdeProtocol.error(Debug.describe(e)))
            Debug.trace(e)
        finally
          turnStateLock.synchronized { busy = false }
          if outcome != TurnOutcome.Finished then monitorsHeld = true
          if outcome == TurnOutcome.Interrupted then discardQueuedSteering()
          val seconds = (System.nanoTime() - started) / 1e9
          emit(IdeProtocol.turnEnd(outcome, seconds, 1, TokenUsage(), agent.contextUsage))
          emitState()

    // ── slash commands & session actions ────────────────────────────

    /** Returns `false` when `/quit` ends the session. */
    private def runSlashCommand(line: String, generation: Long): Boolean =
      import SlashCommand as Cmd
      SlashCommand.parse(line) match
        case Left(typed) =>
          val all = refreshSkills()
          Skills.active(all).find(_.slashName == typed) match
            case Some(skill) =>
              val parts = line.trim.split("\\s+", 2)
              val arg = if parts.length > 1 then parts(1).trim else ""
              emit(IdeProtocol.info(s"running skill ${skill.slashName}"))
              monitorsHeld = false
              afterTurn(runTurn(skill.expand(arg), "skill", generation, displayInput = Some(line.trim)))
            case None =>
              all.find(s => s.slashName == typed && !s.enabled) match
                case Some(disabled) =>
                  emit(IdeProtocol.error(s"Skill ${disabled.slashName} is disabled. Run /skills to enable it."))
                case None =>
                  emit(IdeProtocol.error(s"unknown command $typed (try /help)"))
          true
        case Right((Cmd.Quit, _)) => false
        case Right((cmd, arg)) =>
          try
            cmd match
              case Cmd.Help => showHelp()
              case Cmd.Model =>
                if arg.isEmpty then emit(IdeProtocol.openPanel("models")) else switchModel(arg, "")
              case Cmd.ClassifiedModel =>
                if arg.isEmpty then showClassifiedInfo() else switchClassified(arg)
              case Cmd.Models => showModels()
              case Cmd.Providers =>
                emit(IdeProtocol.openPanel("providers"))
              case Cmd.Effort =>
                if arg.isEmpty then
                  val choices =
                    if agent.model.efforts.isEmpty then Nil else agent.model.efforts :+ ModelConfig.DefaultEffort
                  if choices.isEmpty then emit(IdeProtocol.info(s"${agent.model.ref} takes no reasoning effort"))
                  else
                    emit(
                      IdeProtocol.info(
                        s"effort: ${agent.model.effort.getOrElse(ModelConfig.DefaultEffort)} (${choices.mkString(" | ")})"
                      )
                    )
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
                emit(IdeProtocol.outputBlock(title, ref, lang))
              case Cmd.Run =>
                if arg.trim.isEmpty then emit(IdeProtocol.info("Usage: /run <scala code>"))
                else runUserScala(arg, generation)
              case Cmd.Image =>
                emit(
                  IdeProtocol.info(
                    "Attach images directly in the composer by pasting (Ctrl+V / Cmd+V), dragging and dropping image files, or choosing + → Attach image."
                  )
                )
              case Cmd.New => newSession()
              case Cmd.Reset => resetRepl()
              case Cmd.Compact => compact(arg, generation)
              case Cmd.Todos =>
                emit(IdeProtocol.todos(host.currentTodos))
                if host.currentTodos.isEmpty then emit(IdeProtocol.info("No TODO items tracked."))
                else emit(IdeProtocol.info(s"${host.currentTodos.size} TODO item(s) tracked."))
              case Cmd.Title =>
                customTitle = Some(Notifier.clean(arg)).filter(_.nonEmpty)
                emit(IdeProtocol.title(effectiveTitle))
                emit(IdeProtocol.info(s"title: $effectiveTitle"))
                emitState()
              case Cmd.Ps => emit(IdeProtocol.outputBlock("Background Processes", host.processSummary))
              case Cmd.Kill => killProcess(arg)
              case Cmd.Monitors =>
                SlashCommand.words(arg) match
                  case Nil => emit(IdeProtocol.outputBlock("Background Monitors", host.monitorSummary))
                  case sub :: rest if sub.equalsIgnoreCase("stop") => stopMonitor(rest.mkString(" "))
                  case _ => emit(IdeProtocol.info("/monitors lists monitors; /monitors stop m<number>|all stops them"))
              case Cmd.Cost =>
                emitState()
                emit(IdeProtocol.openPanel("cost"))
              case Cmd.Output =>
                emit(
                  IdeProtocol.info("Tool outputs are shown inline in the chat view (expand any tool block to inspect).")
                )
              case Cmd.Task => showTask()
              case Cmd.Memory => runMemoryCommand(arg)
              case Cmd.Save => saveSession(arg)
              case Cmd.Resume =>
                if arg.isEmpty then listSessions() else resumeSession(arg)
              case Cmd.Quit => ()
          catch
            case NonFatal(e) =>
              emit(IdeProtocol.error(Debug.message(e)))
              Debug.trace(e)
          true

    private def showHelp(): Unit =
      val sb = StringBuilder()
      SlashCommand.helpSections(loadSkills()).filter(_._2.nonEmpty).foreach: (heading, rows) =>
        sb.append(s"### $heading\n")
        rows.foreach((cmd, desc) => sb.append(s"- `$cmd` — $desc\n"))
        sb.append("\n")
      emit(IdeProtocol.outputBlock("ATC Commands", sb.toString.trim, "markdown"))

    private def showModels(): Unit =
      val all = models.catalog.models
      val width = all.map(_.ref.length).maxOption.getOrElse(0)
      val lines = all.map: spec =>
        val marks = List(
          Option.when(agent.model.ref == spec.ref)("agent"),
          Option.when(agent.classifiedModel.exists(_.ref == spec.ref))("classified"),
        ).flatten
        val role = if marks.isEmpty then "" else s"  [${marks.mkString(", ")}]"
        val detail = spec.displayName.fold(spec.ref)(n => s"${spec.ref.padTo(width, ' ')}  $n")
        s"  $detail$role"
      emit(IdeProtocol.outputBlock("Configured Models", lines.mkString("\n")))

    private def showClassifiedInfo(): Unit =
      val cur = agent.classifiedModel.map(models.describe).getOrElse("(none)")
      emit(IdeProtocol.info(s"classified model: $cur"))

    private def switchMode(arg: String): Unit =
      val target =
        if arg.trim.isEmpty then Some(policy.mode.next)
        else
          try Some(Mode.parse(arg))
          catch
            case e: IllegalArgumentException =>
              emit(IdeProtocol.error(Debug.message(e)))
              None
      target.foreach: m =>
        if m == policy.mode then emit(IdeProtocol.info(s"mode: ${m.describe}"))
        else
          val previous = policy.mode
          policy.mode = m
          if restartRepl(s"the sandbox mode changed to ${m.label}") then
            models.useMode(m)
            emit(IdeProtocol.success(s"mode -> ${m.describe} (fresh REPL)"))
            emitState()
          else policy.mode = previous

    private def inUseModels: List[(ModelSpec, String)] =
      def spec(ref: String) = Try(models.catalog.find(ref)).toOption
      val settings = models.configuration.settings
      spec(agent.model.ref).map(_ -> "the agent model").toList ++
        agent.classifiedModel.flatMap(m => spec(m.ref)).map(_ -> "the classified model") ++
        settings.model.flatMap(spec).map(_ -> "the config's model") ++
        settings.classifiedModel.flatMap(spec).map(_ -> "the config's classified model")

    private def reloadModels(): Unit =
      models.reload()
      val next = models.catalog
      val granted = models.configuration.granting.catalog(ChatModel.listModels, models.lists)
      cachedClassifiedCatalog = granted
      refreshSkills()
      def moved(m: ChatModel, catalog: ModelCatalog): ChatModel =
        Try(catalog.find(m.ref)).toOption match
          case Some(spec) =>
            val fresh = models.client(spec)
            if fresh ne m then
              fresh.effort = m.effort.filter(fresh.efforts.contains).orElse(fresh.effort)
            fresh
          case None =>
            val provider = m.ref.takeWhile(_ != '/')
            catalog.configured.find(s => s.provider == provider && s.modelId == m.modelId).fold(m): spec =>
              val renamed = models.client(spec)
              renamed.effort = m.effort.filter(renamed.efforts.contains).orElse(renamed.effort)
              renamed
      val nextAgent = moved(agent.model, next)
      if nextAgent ne agent.model then
        agent.model = nextAgent
        models.rememberLast(nextAgent.ref)
      agent.classifiedModel = agent.classifiedModel.map(moved(_, granted))
      next.refreshAsync(() => scheduleStateEmit())
      granted.refreshAsync(() => scheduleStateEmit())

    private def switchModel(arg: String, scope: String): Unit =
      try
        val spec = models.catalog.find(arg)
        val model = models.client(spec)
        model.effort = model.defaultEffort
        agent.model = model
        if !scope.trim.equalsIgnoreCase("session") then models.rememberLast(spec.ref)
        predictor.start()
        val saved = persistScopedTopLevel(
          List("model" -> Some(ujson.Str(models.catalog.label(spec))), "effort" -> None),
          "model",
          scope,
        )
        emit(IdeProtocol.success(s"model -> ${models.describe(model)}$saved"))
        emitState()
      catch case e: IllegalArgumentException => emit(IdeProtocol.error(Debug.message(e)))

    private def switchEffort(arg: String, scope: String): Unit =
      val model = agent.model
      val choices = if model.efforts.isEmpty then Nil else model.efforts :+ ModelConfig.DefaultEffort
      if choices.isEmpty then emit(IdeProtocol.info(s"${model.ref} takes no reasoning effort"))
      else
        val level = arg.trim.toLowerCase(Locale.ROOT)
        if !choices.contains(level) then
          emit(IdeProtocol.error(s"${model.ref} takes ${choices.mkString(" | ")}, not '$level'"))
        else
          model.effort = Option.when(level != ModelConfig.DefaultEffort)(level)
          val saved = persistScopedTopLevel(List("effort" -> Some(ujson.Str(level))), "effort", scope)
          emit(IdeProtocol.success(s"effort -> $level$saved"))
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
            emit(IdeProtocol.warn("No project .atc/config.json exists here; applied for this session only."))
            " (this session only)"
          else persistTopLevelTo(path, updates, reportKey)
        case _ => rememberProjectSettings(updates, reportKey)

    private def persistTopLevelTo(
      path: Path,
      updates: List[(String, Option[ujson.Value])],
      reportKey: String,
    ): String =
      try
        ConfigCommands.editConfigs(cwd, globalDir, List(path)) {
          Config.editFile(path): text =>
            updates.foldLeft(text):
              case (current, (key, Some(v))) =>
                ObjectText.withTopLevel(current, key, v, after = List("model"), where = path.toString)
              case (current, (key, None)) =>
                ObjectText.withMember(current, List(key), None, path.toString)
        } {
          reloadModels()
          ConfigCommands.saved(models.configuration, cwd, reportKey, path)
        }
      catch
        case NonFatal(e) =>
          emit(IdeProtocol.error(
            s"could not save the choice to ${ConfigCommands.display(cwd, path)}: ${Debug.message(e)}"
          ))
          ""

    private def saveProviderInSession(save: Action.SaveProvider): Unit =
      handleSaveProvider(save, models.configuration, models.lists) match
        case Right((providerName, modelRefOpt, createdGlobal)) =>
          try
            reloadModels()
            modelRefOpt.foreach: ref =>
              Try(models.catalog.find(ref)).toOption.foreach: spec =>
                val m = models.client(spec)
                val eff = Option(save.selectEffort.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty)
                eff match
                  case Some(e) if e == ModelConfig.DefaultEffort => m.effort = None
                  case Some(e) if m.efforts.contains(e) => m.effort = Some(e)
                  case _ => m.effort = m.defaultEffort
                agent.model = m
                models.rememberLast(spec.ref)
                predictor.start()
            emit(IdeProtocol.providerSaved(providerName, modelRefOpt, createdGlobal))
            emit(IdeProtocol.success(s"Saved provider '$providerName'."))
            emitState()
          catch
            case NonFatal(e) =>
              emit(IdeProtocol.error(s"Saved provider '$providerName' but reload failed: ${Debug.message(e)}"))
        case Left(err) =>
          emit(IdeProtocol.error(err))

    private def toggleProviderInSession(name: String, enabled: Boolean): Unit =
      models.configuration.settings.providers.get(name) match
        case None => emit(IdeProtocol.error(s"Unknown provider '$name'."))
        case Some(p) if p.enabled == enabled => emitState()
        case Some(_) =>
          if !enabled then
            inUseModels.find(_._1.provider == name) match
              case Some((m, role)) =>
                emit(IdeProtocol.error(s"${m.ref} is $role; switch to another model before disabling $name."))
                emitState()
                return
              case None => ()
          applyProviderEdits(models.configuration, ProviderEdits.setEnabled(name, enabled), into = None) match
            case Right(paths) =>
              reloadModels()
              val shown = paths.map(PlatformPath.display).sorted.mkString(", ")
              emit(IdeProtocol.success(s"$name turned ${if enabled then "on" else "off"} (saved to $shown)"))
              emitState()
            case Left(err) =>
              emit(IdeProtocol.error(err))
              emitState()

    private def shortlistProviderModelsInSession(name: String, mode: String, selectedIds: List[String]): Unit =
      models.configuration.settings.providers.get(name) match
        case None => emit(IdeProtocol.error(s"Unknown provider '$name'."))
        case Some(p) =>
          val used = inUseModels.filter(_._1.provider == name)
          if mode.equalsIgnoreCase("all") then
            used.headOption match
              case Some((m, role)) =>
                emit(IdeProtocol.error(s"${m.ref} is $role; switch to another model before dropping model entries."))
              case None =>
                val edits = ProviderEdits.showAll(name)
                applyProviderEdits(models.configuration, edits, into = None) match
                  case Right(paths) =>
                    reloadModels()
                    val shown = paths.map(PlatformPath.display).sorted.mkString(", ")
                    emit(IdeProtocol.success(s"$name now offers all listed models (saved to $shown)"))
                    emitState()
                  case Left(err) => emit(IdeProtocol.error(err))
          else
            val stored = ModelCatalog.endpoint(name, p, models.configuration.keys)
              .flatMap(models.lists.load).getOrElse(Nil)
            val choices = ProviderEdits.choices(p, stored)
            val selectedSet = selectedIds.toSet
            val chosen = choices.filter {
              case ProviderEdits.Choice.Configured(alias, _) => selectedSet.contains(alias)
              case ProviderEdits.Choice.Listed(spec) => selectedSet.contains(spec.modelId)
            }.toSet
            val droppedUsed = used.find: (m, _) =>
              !chosen.exists:
                case ProviderEdits.Choice.Configured(alias, _) => m.alias == alias
                case ProviderEdits.Choice.Listed(spec) => spec.modelId == m.modelId
            droppedUsed match
              case Some((m, role)) =>
                emit(IdeProtocol.error(s"${m.ref} is $role; switch to another model before turning it off."))
              case None =>
                val edits = ProviderEdits.shortlist(name, p, choices, chosen)
                if edits.isEmpty then emit(IdeProtocol.info("No change."))
                else
                  applyProviderEdits(models.configuration, edits, into = None) match
                    case Right(paths) =>
                      reloadModels()
                      val shown = paths.map(PlatformPath.display).sorted.mkString(", ")
                      emit(
                        IdeProtocol.success(s"$name: ${Format.plural(chosen.size, "model")} enabled (saved to $shown)")
                      )
                      emitState()
                    case Left(err) => emit(IdeProtocol.error(err))

    private def configureModelInSession(cfg: Action.ConfigureModel): Unit =
      val providerName = cfg.provider.trim
      val alias = cfg.alias.trim
      if alias.isEmpty || alias.contains('/') || alias.exists(_.isControl) then
        emit(IdeProtocol.error("Model alias must be non-empty and cannot contain '/' or control characters."))
        return
      models.configuration.settings.providers.get(providerName) match
        case None => emit(IdeProtocol.error(s"Unknown provider '$providerName'."))
        case Some(p) =>
          val existing = p.models.get(alias)
          if cfg.enabled.contains(false) then
            inUseModels.find((m, _) => m.provider == providerName && m.alias == alias) match
              case Some((m, role)) =>
                emit(IdeProtocol.error(s"${m.ref} is $role; switch to another model before disabling it."))
                return
              case None => ()
          try
            val modelIdOpt = cfg.modelId.map(_.trim).filter(_.nonEmpty).filter(_ != alias)
              .orElse(if cfg.modelId.isDefined then None else existing.flatMap(_.name))
            val displayNameOpt = cfg.displayName.map(_.trim).filter(_.nonEmpty)
              .orElse(if cfg.displayName.isDefined then None else existing.flatMap(_.displayName))
            val reasoningOpt = cfg.reasoning match
              case Some(raw) =>
                val norm = raw.trim.toLowerCase(Locale.ROOT)
                if norm.isEmpty || norm == ModelConfig.DefaultEffort then None
                else if ModelConfig.ReasoningEfforts.contains(norm) then Some(norm)
                else throw IllegalArgumentException(s"Unknown reasoning effort '$raw'.")
              case None => existing.flatMap(_.reasoning)
            val effortsOpt = cfg.efforts match
              case Some(list) =>
                val cleaned = list.map(_.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty).distinct
                cleaned.find(!ModelConfig.ReasoningEfforts.contains(_)).foreach: bad =>
                  throw IllegalArgumentException(s"Unknown reasoning effort '$bad'.")
                Some(cleaned)
              case None => existing.flatMap(_.efforts)
            val contextWindowOpt = cfg.contextWindow match
              case Some(raw) =>
                val t = raw.trim
                if t.isEmpty then None else Some(Tokens.parse(t))
              case None => existing.flatMap(_.contextWindow)
            val webSearchOpt = cfg.webSearch.getOrElse(existing.flatMap(_.webSearch))
            val enabledVal = cfg.enabled.getOrElse(existing.forall(_.enabled))

            val updated = existing.getOrElse(ModelConfig()).copy(
              name = modelIdOpt,
              displayName = displayNameOpt,
              reasoning = reasoningOpt,
              efforts = effortsOpt,
              contextWindow = contextWindowOpt,
              webSearch = webSearchOpt,
              enabled = enabledVal,
            )
            val json = ujson.Obj.from(
              updated.name.map("name" -> ujson.Str(_)).toList ++
                updated.displayName.map("displayName" -> ujson.Str(_)) ++
                updated.webSearch.map("webSearch" -> ujson.Bool(_)) ++
                updated.reasoning.map("reasoning" -> ujson.Str(_)) ++
                updated.efforts.map(es => "efforts" -> ujson.Arr.from(es.map(ujson.Str(_)))) ++
                updated.thinking.map("thinking" -> ujson.Bool(_)) ++
                updated.reasoningSummary.map("reasoningSummary" -> ujson.Str(_)) ++
                updated.maxTokens.map("maxTokens" -> ujson.Num(_)) ++
                updated.contextWindow.map(cw => "contextWindow" -> Tokens.toJson(cw)) ++
                updated.temperature.map("temperature" -> ujson.Num(_)) ++
                updated.webSearchVersion.map("webSearchVersion" -> ujson.Str(_)) ++
                Option.when(!updated.enabled)("enabled" -> ujson.False)
            )
            val edit = ProviderEdits.Edit(List("providers", providerName, "models", alias), Some(json))
            applyProviderEdits(models.configuration, List(edit), into = None) match
              case Right(paths) =>
                reloadModels()
                val shown = paths.map(PlatformPath.display).sorted.mkString(", ")
                emit(IdeProtocol.success(s"Saved model $providerName/$alias (saved to $shown)"))
                emitState()
              case Left(err) => emit(IdeProtocol.error(err))
          catch
            case NonFatal(e) => emit(IdeProtocol.error(Debug.message(e)))

    private def switchClassified(arg: String): Unit =
      val trimmed = arg.trim.toLowerCase(Locale.ROOT)
      if trimmed == "none" || trimmed == "off" then
        agent.classifiedModel = None
        val saved = rememberProjectSettings(List("classifiedModel" -> Some(ujson.Null)), "classifiedModel")
        emit(IdeProtocol.success(s"classified model -> (none): classified data is no longer sent to any model$saved"))
        emitState()
      else
        try
          val spec = classifiedCatalog.find(arg)
          val m = models.client(spec)
          agent.classifiedModel = Some(m)
          val matchesMerged =
            Try(models.catalog.find(spec.ref)).toOption.exists(s => s.ref == spec.ref && s.modelId == spec.modelId)
          val saved =
            if matchesMerged then
              rememberProjectSettings(List("classifiedModel" -> Some(ujson.Str(spec.ref))), "classifiedModel")
            else " (this session only; the project config redefines this alias)"
          emit(IdeProtocol.success(s"classified model -> ${models.describe(m)}$saved"))
          emitState()
        catch case e: IllegalArgumentException => emit(IdeProtocol.error(Debug.message(e)))

    private def rememberProjectSettings(updates: List[(String, Option[ujson.Value])], reportKey: String): String =
      val path = Config.projectPath(cwd)
      if !Files.isRegularFile(path) || Config.samePath(path, globalPath) then ""
      else
        try
          ConfigCommands.editConfigs(cwd, globalDir, List(path)) {
            Config.editFile(path): text =>
              updates.foldLeft(text):
                case (current, (key, Some(v))) =>
                  ObjectText.withTopLevel(current, key, v, after = List("model"), where = path.toString)
                case (current, (key, None)) =>
                  ObjectText.withMember(current, List(key), None, path.toString)
          } {
            models.reload()
            ConfigCommands.saved(models.configuration, cwd, reportKey, path)
          }
        catch
          case NonFatal(e) =>
            emit(IdeProtocol.error(
              s"could not save the choice to ${ConfigCommands.display(cwd, path)}: ${Debug.message(e)}"
            ))
            ""

    private def startOver(): Boolean =
      predictor.invalidate()
      val replaced = sandbox.replace("could not clear the sandbox")
      if replaced then
        agent.clear()
        host.clearTodos()
        policy.resetSession()
        monitorsHeld = false
        emit(IdeProtocol.todos(Nil))
      replaced

    private def restartRepl(reason: String): Boolean =
      val ok = sandbox.replace("could not restart the sandbox")
      if ok then
        agent.noteSandboxRestarted(reason)
        predictor.invalidate()
      ok

    private def newSession(): Unit =
      if startOver() then
        try Files.deleteIfExists(autoSaveFile)
        catch case NonFatal(e) => Debug.trace(e)
        refreshSkills()
        emit(IdeProtocol.sessionCleared())
        emit(IdeProtocol.success("new session: conversation, task notes and session grants cleared"))
        emitState()

    private def resetRepl(): Unit =
      if restartRepl("you asked for /reset") then
        emit(IdeProtocol.success("REPL cleared; starts with the next tool call"))
        emitState()

    private def compact(instructions: String, generation: Long): Unit =
      if isCancelled(generation) then return
      predictor.invalidate()
      turnStateLock.synchronized:
        activeGeneration = generation
        busy = true
      emit(IdeProtocol.status("compacting context"))
      emitState()
      var finished = false
      var wasCancelled = false
      try
        agent.compact(instructions, () => isCancelled(generation)) match
          case Agent.CompactOutcome.Compacted(compacted, kept, before, after) =>
            emit(IdeProtocol.success(AgentMessages.compactedInfo(compacted, kept, before, after)))
          case Agent.CompactOutcome.NothingToCompact =>
            emit(IdeProtocol.info("Nothing to compact: the conversation fits the retention budget; history unchanged."))
          case Agent.CompactOutcome.SummaryNotSmaller =>
            emit(IdeProtocol.warn("The summary was no smaller than the history it would replace; history unchanged."))
        finished = true
      catch
        case _: CancelledException | _: InterruptedException =>
          Thread.interrupted()
          wasCancelled = true
          emit(IdeProtocol.info("Compaction cancelled; history unchanged."))
        case NonFatal(e) =>
          emit(IdeProtocol.error(Debug.describe(e)))
          Debug.trace(e)
      finally
        turnStateLock.synchronized { busy = false }
        if wasCancelled || isCancelled(generation) then
          monitorsHeld = true
          discardQueuedSteering()
        emitState()
        if finished && !hasPendingInput && !closing.get() then predictor.start()

    private def currentSnapshot: SessionSnapshot =
      agent.snapshot.copy(cwd = Some(PlatformPath.display(cwd)))

    private def checkpoint(): Boolean =
      val saved = currentSnapshot
      if !saved.nonEmpty then false
      else
        try
          SessionStore.checkpoint(autoSaveFile, saved)
          true
        catch
          case NonFatal(e) =>
            emit(IdeProtocol.error(s"Could not save the session: ${Debug.describe(e)}"))
            Debug.trace(e)
            false

    private def nextAutoSaveSibling(): Path =
      val dir = autoSaveFile.getParent.nn
      val base = SessionStore.timestampedName()
      val stem = base.stripSuffix(".json")
      val first = dir.resolve(base).nn
      if !Files.exists(first) then first
      else Iterator.from(2).map(n => dir.resolve(s"$stem-$n.json").nn).find(!Files.exists(_)).get

    private def sessionPath(value: String): Path =
      val path = PlatformPath.parse(value)
      (if path.isAbsolute then path else cwd.resolve(path).nn).normalize.nn

    private def saveSession(arg: String): Unit =
      try
        val cleaned = SessionStore.unquotePath(arg)
        val path = if cleaned.isEmpty then nextAutoSaveSibling() else sessionPath(cleaned)
        try
          SessionStore.write(path, currentSnapshot)
          emit(IdeProtocol.success(s"Saved conversation to ${PlatformPath.display(path)}"))
        catch
          case _: FileAlreadyExistsException =>
            emit(
              IdeProtocol.error(s"Save file already exists: ${PlatformPath.display(path)}. Choose another filename.")
            )
      catch
        case NonFatal(e) =>
          emit(IdeProtocol.error(s"Could not save session: ${Debug.describe(e)}"))
          Debug.trace(e)

    private def listSessions(): Unit =
      val sessions = SessionStore.listSaved(autoSaveFile.getParent.nn)
      val (forHere, others) = sessions.partition(s => Config.samePath(s.path, autoSaveFile))
      val ordered = forHere.map(_ -> true) ++ others.map(_ -> false)
      emit(IdeProtocol.sessionsList(ordered))

    private def resumeSession(arg: String): Unit =
      try
        val cleaned = SessionStore.unquotePath(arg)
        val target = if cleaned.isEmpty then autoSaveFile else sessionPath(cleaned)
        if !Files.exists(target) then
          emit(IdeProtocol.info(if cleaned.isEmpty then "No saved session for this directory."
          else s"Saved session not found: $cleaned"))
        else
          val saved = SessionStore.read(target)
          if startOver() then
            refreshSkills()
            host.restoreTaskState(saved.task, saved.todos)
            agent.restore(saved)
            emit(IdeProtocol.historyRestored(saved))
            emit(IdeProtocol.todos(saved.todos))
            if saved.model != agent.model.ref then
              val hint =
                if Try(models.catalog.find(saved.model)).isSuccess then s" Run /model ${saved.model} to switch back."
                else ""
              emit(IdeProtocol.info(s"Using ${agent.model.ref}; the saved session used ${saved.model}.$hint"))
            emit(
              IdeProtocol.success(
                s"Resumed ${Format.plural(saved.history.size, "message")} with fresh permissions and REPL state. No tool calls were replayed."
              )
            )
            emitState()
      catch
        case NonFatal(e) =>
          emit(IdeProtocol.error(s"Could not resume session: ${Debug.describe(e)}"))
          Debug.trace(e)

    private def runPermsCommand(arg: String): Unit =
      SlashCommand.words(arg) match
        case Nil =>
          emitState()
          emit(IdeProtocol.openPanel("permissions"))
        case sub :: target :: Nil if sub.equalsIgnoreCase("revoke") && target.equalsIgnoreCase("all") =>
          revokeGrant(None, None, None, None, all = true)
        case sub :: number :: Nil if sub.equalsIgnoreCase("revoke") =>
          revokeGrant(None, None, None, number.toIntOption, all = false)
        case _ =>
          emit(IdeProtocol.error("Usage: /perms [revoke <number|all>]"))

    private def runSkillsCommand(arg: String, generation: Long): Unit =
      val all = refreshSkills()
      SlashCommand.words(arg) match
        case Nil =>
          emitState()
          emit(IdeProtocol.openPanel("skills"))
        case sub :: Nil if sub.equalsIgnoreCase("list") =>
          emit(IdeProtocol.outputBlock("Skills", SkillCommands.formatList(all, cwd)))
        case sub :: Nil
            if sub.equalsIgnoreCase("enable") || sub.equalsIgnoreCase("disable") || sub.equalsIgnoreCase("delete") =>
          emitState()
          emit(IdeProtocol.openPanel("skills"))
        case sub :: target :: Nil if sub.equalsIgnoreCase("enable") =>
          SkillManager.resolveTarget(all, target) match
            case Left(err) => emit(IdeProtocol.error(err))
            case Right(skill) => setSkillEnabled(skill, enabled = true)
        case sub :: target :: Nil if sub.equalsIgnoreCase("disable") =>
          SkillManager.resolveTarget(all, target) match
            case Left(err) => emit(IdeProtocol.error(err))
            case Right(skill) => setSkillEnabled(skill, enabled = false)
        case sub :: target :: Nil if sub.equalsIgnoreCase("delete") =>
          SkillManager.resolveTarget(all, target) match
            case Left(err) => emit(IdeProtocol.error(err))
            case Right(skill) =>
              val loc = Skills.displayLocation(skill, cwd)
              val question = s"Delete ${skill.source.label} skill '/${skill.name}' ($loc)?"
              if confirmInIde(question, "Delete", generation) then deleteSkill(skill)
              else emit(IdeProtocol.info("Cancelled."))
        case _ =>
          emit(IdeProtocol.error("Usage: /skills [list | enable <name> | disable <name> | delete <name>]"))

    private def confirmInIde(question: String, confirmLabel: String, generation: Long): Boolean =
      popupBlock:
        requestBlocking("ask_response", Some(generation))(id =>
          IdeProtocol.askRequest(id, question, List(confirmLabel, "Cancel"), multiple = false)
        )
          .flatMap(_.value.get("answer").flatMap(_.strOpt))
          .exists(_.trim.equalsIgnoreCase(confirmLabel))

    private def toggleSkillInSession(name: String, rawSource: String, enabled: Boolean): Unit =
      val all = refreshSkills()
      SkillManager.parseSource(rawSource) match
        case None => emit(IdeProtocol.error(s"Unknown skill scope '$rawSource'."))
        case Some(source) =>
          SkillManager.findExact(all, name, source) match
            case None => emit(IdeProtocol.error(s"Skill '/$name' (${source.label}) was not found."))
            case Some(skill) => setSkillEnabled(skill, enabled)

    private def deleteSkillInSession(name: String, rawSource: String): Unit =
      val all = refreshSkills()
      SkillManager.parseSource(rawSource) match
        case None => emit(IdeProtocol.error(s"Unknown skill scope '$rawSource'."))
        case Some(source) =>
          SkillManager.findExact(all, name, source) match
            case None => emit(IdeProtocol.error(s"Skill '/$name' (${source.label}) was not found."))
            case Some(skill) => deleteSkill(skill)

    private def setSkillEnabled(skill: Skill, enabled: Boolean): Unit =
      if skill.enabled == enabled then
        val stateWord = if enabled then "enabled" else "disabled"
        emit(IdeProtocol.info(s"Skill /${skill.name} (${skill.source.label}) is already $stateWord."))
        emitState()
      else
        try
          SkillManager.setEnabled(skill, enabled, globalDir, Some(projectSkillsRoot))
          refreshSkills()
          val verb = if enabled then "Enabled" else "Disabled"
          emit(IdeProtocol.success(s"$verb ${skill.source.label} skill /${skill.name}."))
          emitState()
        catch
          case NonFatal(e) =>
            emit(IdeProtocol.error(s"Could not update skill /${skill.name}: ${Debug.message(e)}"))
            Debug.trace(e)

    private def deleteSkill(skill: Skill): Unit =
      try
        val removed = SkillManager.delete(skill, globalDir, Some(projectSkillsRoot), cwd)
        refreshSkills()
        emit(IdeProtocol.success(s"Deleted ${skill.source.label} skill /${skill.name} ($removed)."))
        emitState()
      catch
        case NonFatal(e) =>
          emit(IdeProtocol.error(s"Could not delete skill /${skill.name}: ${Debug.message(e)}"))
          Debug.trace(e)

    def revokeGrant(
      kind: Option[String],
      target: Option[String],
      access: Option[String],
      index: Option[Int],
      all: Boolean,
      asyncState: Boolean = false,
    ): Unit =
      val grants = policy.sessionGrants
      def revokeOne(grant: SessionGrant): Unit =
        predictor.invalidate()
        policy.revoke(grant)
        agent.notePermissionRevoked(grant.describe)
        emit(IdeProtocol.success(s"Revoked ${grant.describe} for future operations."))
      if all then
        if grants.isEmpty then emit(IdeProtocol.info("No session grants."))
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
              case g @ SessionGrant.Memory(ns, acc)
                  if ns == t && wantedAccess.forall(_ == acc.label) => g
          case (Some("command"), Some(t)) =>
            grants.collectFirst { case g @ SessionGrant.Command(pat) if pat == t => g }
          case (Some("host"), Some(t)) =>
            grants.collectFirst { case g @ SessionGrant.Host(pat) if pat == t => g }
          case _ =>
            index.flatMap(n => grants.lift(n - 1))
        matched match
          case Some(grant) => revokeOne(grant)
          case None => emit(IdeProtocol.error("Session grant not found (it may already have been revoked)."))
      if asyncState then scheduleStateEmit() else emitState()

    def killProcess(target: String, asyncState: Boolean = false): Unit =
      val result = host.killProcess(target)
      result match
        case Right(msg) =>
          agent.noteProcessesKilled(msg)
          emit(IdeProtocol.success(msg))
        case Left(msg) => emit(IdeProtocol.info(msg))
      if asyncState then scheduleStateEmit() else emitState()

    def stopMonitor(target: String, asyncState: Boolean = false): Unit =
      val result = host.stopMonitorsByUser(target)
      result match
        case Right(msg) =>
          agent.noteMonitorsStopped(msg)
          emit(IdeProtocol.success(msg))
        case Left(msg) => emit(IdeProtocol.info(msg))
      if asyncState then scheduleStateEmit() else emitState()

    def checkPathPolicy(requestId: String, rawPath: String): Unit =
      try
        val parsed = PlatformPath.parse(rawPath.trim)
        val resolved = (if parsed.isAbsolute then parsed else cwd.resolve(parsed).nn).normalize.nn
        val canonical = PlatformPath.canonical(resolved)
        val canonicalCwd = PlatformPath.canonical(cwd)
        val perm = policy.effective(ScopeId.Base, canonical)
        val within = PlatformPath.within(canonical, canonicalCwd)
        emit(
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
          emit(
            IdeProtocol.pathPolicyResult(
              requestId = requestId,
              path = rawPath,
              classified = false,
              access = "none",
              locked = false,
              withinWorkspace = false,
            )
          )

    private def runConfigCommand(arg: String): Unit =
      import ConfigCommands.Setting
      SlashCommand.words(arg) match
        case Nil | "show" :: Nil =>
          val current = models.configuration
          val sb = StringBuilder()
          sb.append("config layers, in order:\n")
          current.layers.foreach(l => sb.append(l.describe).append("\n"))
          val keys = current.keys
          if keys.sources.nonEmpty then
            sb.append(s"key bindings: ${keys.names.mkString(", ")} (from ${keys.sources.mkString(", ")})\n")
          val settings = List(
            "safeMode" -> config.safeMode.toString,
            "executionTimeoutMs" -> config.executionTimeoutMs.fold("none")(_.toString),
            "maxToolCalls" -> config.maxToolCalls.toString,
            "respectGitignore" -> config.respectGitignore.toString,
          ) ++ Setting.values.map(s => s.key -> s.current(current.settings))
          sb.append(settings.map((k, v) => s"$k=$v").mkString(" ")).append("\n")
          sb.append(s"open permission scopes: ${policy.openScopeCount}")
          emit(IdeProtocol.outputBlock("Configuration", sb.toString))
        case name :: rest =>
          Setting.named(name) match
            case None =>
              emit(IdeProtocol.error(
                s"Unknown setting '$name'. /config changes ${Setting.values.map(_.key).mkString(", ")}"
              ))
            case Some(setting) =>
              rest match
                case Nil =>
                  val cur = setting.current(models.configuration.settings)
                  emit(IdeProtocol.info(s"${setting.key}: $cur (${setting.choices.mkString(" | ")})"))
                case value :: scopeOpt =>
                  if scopeOpt.size > 1 then
                    emit(IdeProtocol.error(
                      s"Usage: /config ${setting.key} <value> [${ConfigCommands.ScopeNames.mkString("|")}]"
                    ))
                  else
                    setting.parse(value) match
                      case Left(problem) => emit(IdeProtocol.error(problem))
                      case Right(parsed) =>
                        applyConfigSetting(setting, parsed, scopeOpt.headOption.getOrElse("session"))

    private def applyConfigSetting(setting: ConfigCommands.Setting, value: ujson.Value, scopeName: String): Unit =
      val project = models.configuration.layers.find(_.origin == Origin.Project).flatMap(_.path)
      val targetPath: Option[Option[Path]] = scopeName.toLowerCase(Locale.ROOT) match
        case "session" => Some(None)
        case "project" => project.map(Some(_))
        case "global" => Some(Some(globalPath))
        case _ => None
      targetPath match
        case None => emit(IdeProtocol.error(s"'$scopeName' is not a valid scope here (session|project|global)"))
        case Some(pathOpt) =>
          try
            def write(): Unit = pathOpt.foreach(Config.setTopLevel(_, setting.key, value))
            ConfigCommands.editConfigs(cwd, globalDir, pathOpt.toList)(write()):
              models.setForSession(setting.key, value)
              val next = models.configuration.settings
              agent.config = agent.config.copy(
                autoCompactThreshold = next.autoCompactThreshold,
                compactKeepRatio = next.compactKeepRatio,
                apiReference = next.apiReference,
              )
              predictor.enabled = next.predictInput
              if !predictor.enabled then predictor.invalidate()
              val shown = setting.current(next)
              val where =
                pathOpt.fold(" (this session only)")(ConfigCommands.saved(models.configuration, cwd, setting.key, _))
              emit(IdeProtocol.success(s"${setting.key} -> $shown$where"))
              emitState()
          catch case NonFatal(e) => emit(IdeProtocol.error(s"Nothing changed: ${Debug.message(e)}"))

    private def showTask(): Unit =
      val notes = host.currentTaskNotes
      if notes == TaskNotes() then
        val todoCount = host.currentTodos.size
        if todoCount > 0 then
          emit(IdeProtocol.info(s"No task notes yet (${Format.plural(todoCount, "TODO item")} tracked)."))
        else emit(IdeProtocol.info("No task notes yet."))
      else
        val sb = StringBuilder()
        if notes.goal.nonEmpty then sb.append(s"Goal: ${notes.goal}\n")
        List("Constraints" -> notes.constraints, "Completed" -> notes.completed, "Remaining" -> notes.remaining)
          .filter(_._2.nonEmpty)
          .foreach: (label, values) =>
            sb.append(s"$label:\n")
            values.foreach(v => sb.append(s"  - $v\n"))
        emit(IdeProtocol.outputBlock("Task Notes", sb.toString.trim))

    private def runMemoryCommand(arg: String): Unit =
      val trimmed = arg.trim
      if trimmed.isEmpty then
        val all = memoryStore.allForUser()
        if all.isEmpty then emit(IdeProtocol.info(MemoryCommands.EmptyMessage))
        else emit(IdeProtocol.outputBlock("Memories", MemoryCommands.formatList(all, policy)))
      else
        val parts = trimmed.split("\\s+", 2)
        val sub = parts(0).toLowerCase(Locale.ROOT)
        val rest = if parts.length > 1 then parts(1).trim else ""
        sub match
          case "list" =>
            MemoryCommands.parseOptionalScope(rest) match
              case Left(err) => emit(IdeProtocol.error(err))
              case Right(scope) =>
                val entries = memoryStore.allForUser(scope)
                if entries.isEmpty then emit(IdeProtocol.info(MemoryCommands.emptyMessage(scope)))
                else emit(IdeProtocol.outputBlock("Memories", MemoryCommands.formatList(entries, policy)))
          case "show" =>
            if rest.isEmpty then emit(IdeProtocol.error("Usage: /memory show <key>"))
            else
              val key = MemoryKey.normalizeKey(rest)
              memoryStore.get(key) match
                case Some(entry) =>
                  emit(IdeProtocol.outputBlock(s"Memory: $key", MemoryCommands.formatEntry(entry, policy)))
                case None => emit(IdeProtocol.error(s"No memory stored at '$key'."))
          case "search" =>
            if rest.isEmpty then emit(IdeProtocol.error("Usage: /memory search <query>"))
            else
              val matches = MemoryStore.search(rest, memoryStore.allForUser())
              if matches.isEmpty then emit(IdeProtocol.info(s"No memories matched '$rest'."))
              else emit(IdeProtocol.outputBlock(s"Memory Search: $rest", MemoryCommands.formatList(matches, policy)))
          case "add" =>
            MemoryCommands.parseAddArgs(rest) match
              case Left(err) => emit(IdeProtocol.error(err))
              case Right(parsed) =>
                val key = MemoryKey.normalizeKey(parsed.rawKey)
                val policyClassified = policy.configMemoryPerm(key).classified
                val options = MemoryOptions(kind = parsed.kind, tags = parsed.tags)
                if parsed.classified || policyClassified then
                  val validOpts = memoryStore.prepareClassifiedSlot(key, options)
                  memoryStore.commitClassifiedContent(key, parsed.content, validOpts)
                  emit(IdeProtocol.success(s"Saved classified memory '$key'."))
                else
                  memoryStore.putPlain(key, parsed.content, options)
                  emit(IdeProtocol.success(s"Saved memory '$key'."))
          case "delete" | "rm" | "forget" =>
            if rest.isEmpty then emit(IdeProtocol.error("Usage: /memory delete <key>"))
            else
              val key = MemoryKey.normalizeKey(rest)
              if memoryStore.delete(key) then emit(IdeProtocol.success(s"Deleted memory '$key'."))
              else emit(IdeProtocol.error(s"No memory stored at '$key'."))
          case "clear" =>
            val scopes = rest.trim.toLowerCase(Locale.ROOT) match
              case "" | "project" => Right(List(MemoryScope.Project))
              case "global" => Right(List(MemoryScope.Global))
              case "all" => Right(List(MemoryScope.Project, MemoryScope.Global))
              case other => Left(s"Unknown scope '$other' (expected project, global, or all).")
            scopes match
              case Left(err) => emit(IdeProtocol.error(err))
              case Right(targets) =>
                val removed = targets.map(memoryStore.clearScope).sum
                emit(IdeProtocol.success(s"Cleared $removed memor${if removed == 1 then "y" else "ies"}."))
          case _ =>
            emit(IdeProtocol.error(MemoryCommands.Usage))

    private def initProject(): Unit =
      val target = Config.projectPath(cwd)
      if Files.exists(target, LinkOption.NOFOLLOW_LINKS) || Config.samePath(target, globalPath) then
        emit(IdeProtocol.info(s"${PlatformPath.display(target)} already exists."))
      else
        try
          val created = ProjectTrust.initProject(cwd, globalDir).map(p => PlatformPath.portable(cwd.relativize(p)))
          emit(
            IdeProtocol.success(
              s"Wrote ${created.mkString(" and ")}. Restart the ATC session to apply the new project permissions.",
              restartRequired = true,
            )
          )
          emitState()
        catch
          case NonFatal(e) =>
            emit(IdeProtocol.error(s"Could not initialize project config: ${Debug.message(e)}"))
            Debug.trace(e)

private final class IdeAgentUi(
  emit: ujson.Obj => Unit,
  nextToolId: AtomicInteger,
) extends AgentUI:
  private val printed = StringBuilder()
  @volatile private var currentToolId: Int = 0
  @volatile var onToolCompleted: () => Unit = () => ()
  @volatile var onConfirmMoreToolCalls: (Int, Int) => Boolean = (_, _) => false

  private def resetPrinted(): Unit = printed.synchronized(printed.clear())

  /** Record agent-visible text written to the REPL stream so `toolEnd` can strip already-emitted
    * live prints (including `Classified(***)` placeholders) and avoid displaying them twice. */
  def recordPrinted(agentText: String): Unit = printed.synchronized:
    val room = ReplSession.MaxOutputBytes - printed.length
    if room > 0 then printed.append(agentText.take(room))

  private def takePrinted(): String = printed.synchronized:
    val text = printed.toString
    printed.clear()
    text

  def startUserRun(code: String): Unit =
    resetPrinted()
    val id = nextToolId.incrementAndGet()
    currentToolId = id
    emit(IdeProtocol.toolStart(id, "/run", code, Nil))

  override def assistantDelta(text: String): Unit =
    if text.nonEmpty then emit(IdeProtocol.delta(text))
  override def assistantNote(text: String): Unit =
    emit(IdeProtocol.note(text))
  override def assistantEnd(): Unit =
    emit(IdeProtocol.assistantEnd())
  override def thinkingDelta(text: String): Unit =
    if text.nonEmpty then emit(IdeProtocol.thinking(text))
  override def toolStart(code: String, texts: List[(String, String)]): Unit =
    resetPrinted()
    val id = nextToolId.incrementAndGet()
    currentToolId = id
    emit(IdeProtocol.toolStart(id, "run_scala", code, texts))
  override def toolEnd(result: ExecutionResult, millis: Long): Unit =
    val remaining = ToolBlock.withoutPrinted(result.output, takePrinted())
    emit(IdeProtocol.toolEnd(currentToolId, result.copy(output = remaining), millis))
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
