package atc.server

import atc.protocol.{ProviderInfo, ProviderPresetInfo, ServerEvent}
import atc.{Cli, Debug, FirstRun, Main, Models, SessionCore, Setup, Threads}
import atc.concurrent.StateRef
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
  ProjectTrust,
  ProviderConfig,
  ProviderEdits,
  ProviderPreset,
}
import atc.llm.{ChatGPTAuth, ChatModel}
import atc.platform.PlatformPath
import atc.platform.PlatformPath./

import upickle.default.writeJs

import java.nio.file.{Files, LinkOption, Path}
import java.util.Locale
import java.util.concurrent.{ConcurrentHashMap, ExecutorService}
import java.util.concurrent.atomic.AtomicLong
import scala.util.control.NonFatal

/** Pre-session onboarding, project trust confirmation, provider probing/persistence,
  * and ChatGPT browser OAuth flow for [[AgentServer]]. */
private[server] final class Onboarding(
  args: Cli.Args,
  cwd: Path,
  globalDir: Path,
  transport: ServerTransport,
  chatGptAuth: => ChatGPTAuth,
):
  import ProviderChanges.*

  /** Menu and prompt UI for terminal clients; editor clients use their own panels. */
  val terminal: Option[ClientUi] =
    Option.when(args.client != Cli.Client.Panels)(ClientUi(transport, args.client == Cli.Client.Menus))

  val globalPath: Path = globalDir / "config.json"
  val globalKeysPath: Path = globalDir / Config.KeysFile

  private final case class ProbeKey(providerLower: String, origin: Option[HttpOrigin])

  private val probedModels = ConcurrentHashMap[ProbeKey, (ModelSpec, List[ModelSpec])]()
  private val probeGeneration = ConcurrentHashMap[String, Long]()
  private val probeSeq = AtomicLong(0L)
  private val probeExecutor: ExecutorService = Threads.virtualExecutor("atc-server-probe")
  private val warnedKeyMessages = ConcurrentHashMap.newKeySet[String]().nn

  private val activeChatGptLogin = StateRef[Option[ChatGPTAuth#Login]](None)
  private val trustDeclinedRoots = StateRef(Set.empty[Path])

  def close(): Unit =
    clearProbedModels()
    closeChatGptLogin()
    probeExecutor.shutdownNow()
    ()

  /** Drop cached probe results and supersede any in-flight probes so canceled or stale probes
    * can never leak models onto another provider URL. */
  def clearProbedModels(): Unit =
    probeGeneration.clear()
    probedModels.clear()

  private def clearProbedFor(providerLower: String): Unit =
    val iter = probedModels.keySet().nn.iterator().nn
    while iter.hasNext do
      val k = iter.next().nn
      if k.providerLower == providerLower then probedModels.remove(k)

  private val chatGptAuthPath: Path = globalDir / "chatgpt-auth.json"
  @volatile private var cachedChatGptEmail: Option[(Option[java.nio.file.attribute.FileTime], Option[String])] = None

  def chatGptEmailOpt: Option[String] =
    val mtime =
      try Option.when(Files.isRegularFile(chatGptAuthPath))(Files.getLastModifiedTime(chatGptAuthPath).nn)
      catch case NonFatal(_) => None
    cachedChatGptEmail match
      case Some((stamp, email)) if stamp == mtime => email
      case _ =>
        val email = chatGptAuth.load().map(saved => saved.email.getOrElse("signed in"))
        cachedChatGptEmail = Some((mtime, email))
        email

  /** Run browser OAuth sign-in using this server's `chatGptAuth` store (respecting `globalDir`). */
  def signIn(ui: FirstRun.Ui, again: Boolean): Boolean = Setup.signIn(ui, again, chatGptAuth)

  def presetInfos(keys: KeyBindings, configured: Set[String], email: Option[String]): List[ProviderPresetInfo] =
    ProviderPreset.all.toList.map(ServerProtocol.providerPresetInfo(_, keys, configured, email))

  def providerInfos(
    configuration: Configuration,
    lists: ModelListStore,
    inUseProviders: Set[String],
    email: Option[String],
    catalog: Option[ModelCatalog] = None,
  ): List[ProviderInfo] =
    val settings = configuration.settings
    val names = settings.providers.keys.toList.sorted
    val endpoints = names.flatMap: name =>
      val p = settings.providers(name)
      if p.models.isEmpty then None else ModelCatalog.endpoint(name, p, configuration.keys)
    val storedByProvider = if endpoints.isEmpty then Map.empty[String, List[ModelSpec]] else lists.load(endpoints)
    names.map: name =>
      val p = settings.providers(name)
      val offered =
        if !p.enabled then "disabled"
        else if p.models.isEmpty then "all listed"
        else ProviderEdits.offered(p, storedByProvider.getOrElse(name, Nil))
      ServerProtocol.providerInfo(
        name,
        p,
        configuration.keys,
        inUseProviders.contains(name),
        offered,
        email,
        catalog,
        editedFiles(configuration, ProviderEdits.remove(name)),
      )

  /** The config files `edits` would change, as shown to the user. */
  def editedFiles(configuration: Configuration, edits: List[ProviderEdits.Edit]): List[String] =
    SessionCore.providerEditFiles(configuration.layers, edits, globalPath).keys.toList.map(PlatformPath.display).sorted

  def parentProjectConfigDisplay: Option[String] =
    Config.projectRoot(cwd)
      .filterNot(root => Config.samePath(root, cwd) || Config.samePath(root / ".atc", globalDir))
      .map(root => PlatformPath.display(Config.projectPath(root)))

  def projectConfigExistsAtCwd: Boolean =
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
    val presets = presetInfos(configuration.keys, configuredNames, email)
    val providers = if globalExists then providerInfos(configuration, lists, Set.empty, email) else Nil
    transport.emit(
      ServerEvent.SetupRequired(
        protocolVersion = ServerProtocol.ProtocolVersion,
        version = Main.Version,
        cwd = PlatformPath.display(cwd),
        reason = reason,
        globalConfigExists = globalExists,
        projectConfigExists = projectConfigExistsAtCwd,
        cwdReadable = SessionCore.cwdReadableFor(configuration, cwd),
        canSkip = canSkipSetup(configuration),
        presets = presets,
        providers = providers,
        message = message,
        parentProjectConfig = parentProjectConfigDisplay,
      )
    )

  /** Load configuration layers with the same security checks as [[atc.Setup.load]]:
    * foreign project configs are ignored, key-file permission warnings surface as server
    * warnings, and untrusted project grants require confirmation via `trust_request`. */
  def loadConfiguration(): Configuration =
    val globalMissing = !Files.isRegularFile(globalPath)
    val bundledGlobal = globalMissing && args.config.isEmpty
    if bundledGlobal then
      transport.emit(
        ServerEvent.Info(
          s"Using the built-in starter config (no ${PlatformPath.display(globalPath)} yet; run `atc --init-global` to create it)."
        )
      )

    for (dir, owner) <- Config.foreignProjects(cwd) do
      val shown = PlatformPath.display(dir / ".atc")
      transport.emit(ServerEvent.Warn(s"Ignoring the project config in $shown: it belongs to another user ($owner)."))

    def loadConfig(): Configuration =
      Config.load(cwd, args.config, globalPath, bundledGlobal = bundledGlobal, trustProject = args.approveAll)

    val initial = loadConfig()
    val configuration =
      ProjectTrust.pending(cwd, globalDir)
        .filterNot(_ => args.approveAll)
        .filterNot(p => trustDeclinedRoots.get.contains(PlatformPath.canonical(p.root))) match
        case None => initial
        case Some(pending) =>
          val summary = ProjectTrust.promptSummary(pending)
          ServerProtocol.askTrust(transport, summary) match
            case Some("trust") =>
              ProjectTrust.trust(pending, globalDir)
              loadConfig()
            case Some("quit") =>
              throw SessionCore.Exit(0)
            case _ =>
              trustDeclinedRoots.update(_ + PlatformPath.canonical(pending.root))
              transport.emit(
                ServerEvent.Info("Running without untrusted project grants; the agent asks for commands and hosts.")
              )
              initial

    for warning <- configuration.keys.warnings if warnedKeyMessages.add(warning) do
      transport.emit(ServerEvent.Warn(warning))

    Config.projectRoot(cwd)
      .filterNot(root => Config.samePath(root, cwd) || Config.samePath(root / ".atc", globalDir))
      .foreach: root =>
        transport.emit(
          ServerEvent.Info(s"Project config: ${PlatformPath.display(root / ".atc")}, above this directory.")
        )

    configuration

  /** Interactive onboarding loop shown before a [[ServerSession]] starts when no
    * `~/.atc/config.json` exists yet or no usable model is configured. */
  def runSetupLoop(
    initialConfig: Configuration,
    reason: String,
    message: Option[String],
  ): Option[Configuration] =
    var currentConfig = initialConfig
    val lists = ModelListStore.in(globalDir)
    emitSetupState(currentConfig, reason, message)

    var result: Option[Configuration] = None
    var running = true
    while running && !transport.isClosing do
      val action = transport.takeAction()
      if transport.isClosing || action == ServerAction.Quit then running = false
      else
        try
          action match
            case ServerAction.GetState => emitSetupState(currentConfig, reason, message)
            case ServerAction.SkipSetup =>
              result = Some(currentConfig)
              running = false
            case ServerAction.WriteStarterConfig =>
              writeStarterConfig(onCreated = () => ())
              currentConfig = loadConfiguration()
              emitSetupState(currentConfig, reason, None)
            case ServerAction.InitProject =>
              if initProjectConfig(restartRequired = false) then
                currentConfig = loadConfiguration()
                emitSetupState(currentConfig, reason, None)
            case probe: ServerAction.ProbeProvider =>
              handleProbeProvider(probe, currentConfig, Some(lists), Nil)
            case save: ServerAction.SaveProvider =>
              handleSaveProvider(save, currentConfig, lists) match
                case Right((providerName, modelRefOpt, createdGlobal)) =>
                  transport.emit(ServerEvent.ProviderSaved(providerName, createdGlobal, modelRefOpt))
                  result = Some(loadConfiguration())
                  running = false
                case Left(err) =>
                  transport.emit(ServerEvent.Error(err))
            case ServerAction.ToggleProvider(name, enabled) =>
              val edits = ProviderEdits.setEnabled(name, enabled)
              applyProviderEdits(currentConfig, edits, None) match
                case Right(_) =>
                  currentConfig = loadConfiguration()
                  transport.emit(ServerEvent.Success(s"$name turned ${if enabled then "on" else "off"}"))
                  emitSetupState(currentConfig, reason, None)
                case Left(err) => transport.emit(ServerEvent.Error(err))
            case ServerAction.ChatGptLoginStart(again) => startChatGptLogin(again)
            case ServerAction.ChatGptLoginPaste(url) => pasteChatGptLogin(url)
            case ServerAction.ChatGptLoginCancel => closeChatGptLogin()
            case ServerAction.ChatGptLoginCompleted(ok, email, err) =>
              transport.emit(ServerEvent.ChatGptLoginResult(ok = ok, email = email, error = err))
              if ok then emitSetupState(currentConfig, reason, None)
            case _ =>
              transport.emit(ServerEvent.Info("Finish setting up a model provider first to start a session."))
        catch
          case e: SessionCore.Exit => throw e
          case NonFatal(e) =>
            transport.emit(ServerEvent.Error(Debug.message(e)))
            Debug.trace(e)
    result

  def handleProbeProvider(
    probe: ServerAction.ProbeProvider,
    configuration: Configuration,
    lists: Option[ModelListStore],
    inUseSpecs: List[ModelSpec],
    catalog: Option[ModelCatalog] = None,
    onModelsListUpdated: () => Unit = () => (),
  ): Unit =
    if !transport.isClosing then
      val nameOpt = probe.name.trimmedOption
      val presetNameOpt = probe.preset.trimmedOption
      val probeKeyName = nameOpt.orElse(presetNameOpt).getOrElse("custom").toLowerCase(Locale.ROOT)
      val seq = probeSeq.incrementAndGet()
      probeGeneration.put(probeKeyName, seq)
      clearProbedFor(probeKeyName)
      def runProbe(): Unit =
        try
          val typedKey = probe.apiKey.trimmedOption
          val requested = probe.url.trimmedOption
          val custom = probe.isNew && presetNameOpt.isEmpty
          val existingOpt = if custom then None else nameOpt.flatMap(configuration.settings.providers.get)
          val presetOpt =
            if custom then None
            else presetNameOpt.orElse(nameOpt).flatMap(n => ProviderPreset.all.find(_.name == n))
          val providerName = nameOpt.orElse(presetOpt.map(_.name)).getOrElse("custom")
          val base = existingOpt.orElse(presetOpt.map(_.config)).getOrElse:
            if requested.isEmpty then throw IllegalArgumentException("Base URL is required for custom providers.")
            ProviderConfig(api = Some(probe.api.trimmedOption.getOrElse("openai")))
          val url = providerUrl(base, requested, typedKey).fold(msg => throw IllegalArgumentException(msg), identity)
          val sameServer = sameOrigin(base.url, url)
          // An unsaved URL or credential must never change the saved provider's availability.
          val saved = catalog.filter(_ => existingOpt.isDefined && typedKey.isEmpty && url == base.url)
          def stillCurrent = !transport.isClosing && Option(probeGeneration.get(probeKeyName)).contains(seq)
          val effectiveProvider =
            if typedKey.isDefined then base.copy(url = url, key = None, keyEnv = None)
            else base.copy(url = url)
          val endpointOpt = ModelCatalog.endpoint(providerName, effectiveProvider, configuration.keys)
            .map(spec => spec.copy(apiKey = typedKey.orElse(spec.apiKey)))
          val listed: List[ModelSpec] = endpointOpt match
            case None =>
              if existingOpt.exists(_.models.nonEmpty) && sameServer then Nil
              else
                val varHint = base.keyVariable.fold("API key")(v => s"API key ($v)")
                throw IllegalArgumentException(s"Enter an $varHint to fetch models for $providerName.")
            case Some(spec) =>
              val fetched =
                try ChatModel.listModels(spec, configuration.hiddenEnvironmentVariables)
                catch
                  case NonFatal(e) =>
                    if stillCurrent then
                      saved.foreach: cat =>
                        cat.recordListing(providerName, None)
                        onModelsListUpdated()
                    throw e
              if stillCurrent then
                if existingOpt.isDefined && sameServer then
                  lists.foreach(_.save(spec, fetched))
                  saved.foreach(_.recordListing(providerName, Some(fetched)))
                  onModelsListUpdated()
                else if fetched.nonEmpty then
                  val key = ProbeKey(providerName.toLowerCase(Locale.ROOT), normalizedOrigin(spec.baseUrl))
                  probedModels.put(key, spec -> fetched)
              // What the stored list and the probe keep is what the provider itself said; the
              // preset catalog only describes the choices shown for it.
              fetched.map(ModelPresets.load(globalDir).apply)

          val choices = ProviderEdits.choices(effectiveProvider, listed)
          val usedForProvider = inUseSpecs.filter(_.provider == providerName)
          val shown = choices.map: choice =>
            val unavailable = choice match
              case ProviderEdits.Choice.Configured(alias, cfg) =>
                saved.flatMap(_.modelUnavailable(providerName, cfg.name.getOrElse(alias)))
              case _ => None
            ServerProtocol.providerChoice(choice, usedForProvider.exists(choice.matches))
              .copy(unavailableReason = unavailable)
          transport.emit(
            ServerEvent.ProviderModels(probe.requestId, providerName, ok = true, choices = shown)
          )
        catch
          case _: InterruptedException => ()
          case NonFatal(e) =>
            val msg = Debug.causes(e).flatMap(t => Option(t.getMessage)).filter(_.nonEmpty).distinct.mkString(": ")
            val detail = if msg.nonEmpty then msg else Debug.message(e)
            val label = nameOpt.orElse(presetNameOpt).getOrElse("provider")
            transport.emit(
              ServerEvent.ProviderModels(
                probe.requestId,
                label,
                ok = false,
                choices = Nil,
                error = Some(detail),
              )
            )
      try probeExecutor.execute(() => runProbe())
      catch case NonFatal(_) => ()

  /** Write the starter global config if missing, emitting status and `config_written`. */
  def writeStarterConfig(onCreated: () => Unit): Boolean =
    val created = Config.ensureGlobal(globalPath)
    if created.nonEmpty then
      onCreated()
      transport.emit(ServerEvent.Success(s"Wrote ${created.map(PlatformPath.display).mkString(" and ")}."))
    else transport.emit(ServerEvent.Info(s"${PlatformPath.display(globalPath)} already exists."))
    transport.emit(ServerEvent.ConfigWritten(PlatformPath.display(globalPath), Some("global")))
    created.nonEmpty

  /** Initialize `.atc/config.json` in `cwd` if absent; returns `true` when created. */
  def initProjectConfig(restartRequired: Boolean): Boolean =
    val target = Config.projectPath(cwd)
    if Files.exists(target, LinkOption.NOFOLLOW_LINKS) || Config.samePath(target, globalPath) then
      transport.emit(ServerEvent.Info(s"${PlatformPath.display(target)} already exists."))
      false
    else
      try
        val created = ProjectTrust.initProject(cwd, globalDir).map(p => PlatformPath.portable(cwd.relativize(p)))
        val suffix =
          if restartRequired then " Restart the ATC session to apply the new project permissions." else ""
        transport.emit(ServerEvent.Success(s"Wrote ${created.mkString(" and ")}.$suffix", restartRequired))
        true
      catch
        case NonFatal(e) =>
          transport.emit(ServerEvent.Error(s"Could not initialize project config: ${Debug.message(e)}"))
          Debug.trace(e)
          false

  def applyProviderEdits(
    configuration: Configuration,
    edits: List[ProviderEdits.Edit],
    into: Option[Path],
  ): Either[String, List[Path]] =
    try
      Right:
        SessionCore.applyProviderEdits(cwd, globalDir, configuration.layers, edits, into): paths =>
          // Validate by loading the resulting configuration immediately so rollback triggers on invalid edits.
          Config.load(cwd, args.config, globalPath, bundledGlobal = false, trustProject = args.approveAll)
          paths
    catch case NonFatal(e) => Left(s"Nothing changed: ${Debug.message(e)}")

  def handleSaveProvider(
    save: ServerAction.SaveProvider,
    configuration: Configuration,
    lists: ModelListStore,
  ): Either[String, (String, Option[String], Boolean)] =
    val globalMissing = !Files.isRegularFile(globalPath)
    // Without a global config the starter's providers are in use. Adding one starts a config with
    // that provider alone, but one named with neither preset nor api is being reconfigured.
    val adding = save.preset.trimmedOption.isDefined || save.api.trimmedOption.isDefined
    val providers =
      if globalMissing && adding then Map.empty[String, ProviderConfig] else configuration.settings.providers
    save.validateProvider(providers, configuration.keys).flatMap: change =>
      val providerName = change.name
      val keyBinding = change.keyVariable.zip(save.apiKey.trimmedOption)
      try
        SessionCore.withBoundKey(globalKeysPath, keyBinding):
          writeProvider(change, configuration, globalMissing, save.selectModel).map: createdGlobal =>
            val selectedRef = save.selectModel.trimmedOption.map: raw =>
              if raw.toLowerCase(Locale.ROOT).startsWith(providerName.toLowerCase(Locale.ROOT) + "/") then raw
              else s"$providerName/$raw"
            selectedRef.foreach(Models.rememberLast(globalDir, _))

            if createdGlobal then
              save.selectEffort.trimmedOption.map(_.toLowerCase(Locale.ROOT)).foreach: eff =>
                if eff == ModelConfig.DefaultEffort || ModelConfig.isValidEffortName(eff) then
                  Config.setTopLevel(globalPath, "effort", ujson.Str(eff), after = List("model"))

            if save.initProject && !projectConfigExistsAtCwd then
              try ProjectTrust.initProject(cwd, globalDir)
              catch
                case NonFatal(e) =>
                  transport.emit(ServerEvent.Warn(s"Could not initialize .atc/config.json: ${Debug.message(e)}"))

            val providerLower = providerName.toLowerCase(Locale.ROOT)
            val probeKey = ProbeKey(providerLower, normalizedOrigin(change.config.url))
            probedModels.remove(probeKey) match
              case (spec, fetched) => lists.save(spec, fetched)
              case null => ()
            clearProbedFor(providerLower)
            (providerName, selectedRef, createdGlobal)
      catch
        case NonFatal(e) =>
          Left(s"Could not save provider '$providerName': ${Debug.message(e)}")

  /** Apply a validated change and report whether it created the initial global config. */
  private def writeProvider(
    change: ProviderChange,
    configuration: Configuration,
    globalMissing: Boolean,
    selectedModel: String,
  ): Either[String, Boolean] = change match
    case ProviderChange.Add(preset) if globalMissing =>
      Config.writeGlobalConfig(globalPath, List(preset))
      if ProviderConfig.canonicalApi(preset.api).contains("echo") then
        val alias = selectedModel.trimmedOption
          .map(ref => ref.drop(ref.indexOf('/') + 1).trim)
          .filter(a => a.nonEmpty && !a.contains('/'))
          .getOrElse("echo")
        Config.editFile(globalPath): text =>
          ObjectText.withMember(
            text,
            List("providers", preset.name, "models", alias),
            Some(ujson.Obj()),
            globalPath.toString
          )
      Right(true)
    case ProviderChange.Add(preset) =>
      val edit = ProviderEdits.Edit(List("providers", preset.name), Some(writeJs(change.config)))
      applyProviderEdits(configuration, List(edit), into = Some(globalPath)).map(_ => false)
    case update: ProviderChange.Update =>
      val edits = update.edits
      if edits.isEmpty then Right(false)
      else applyProviderEdits(configuration, edits, into = None).map(_ => false)

  // ── ChatGPT browser OAuth ─────────────────────────────────────────

  private def closeLoginQuietly(login: ChatGPTAuth#Login): Unit =
    try login.close()
    catch case NonFatal(_) => ()

  private def claimChatGptLogin(login: ChatGPTAuth#Login): Boolean =
    activeChatGptLogin.modify:
      case Some(current) if current eq login => (None, true)
      case other => (other, false)

  def closeChatGptLogin(): Unit =
    activeChatGptLogin.getAndSet(None).foreach(closeLoginQuietly)

  def startChatGptLogin(again: Boolean): Unit =
    val existing = Option.when(!again)(chatGptAuth.load()).flatten
    existing match
      case Some(saved) =>
        transport.offerAction(ServerAction.ChatGptLoginCompleted(ok = true, email = saved.email, error = None))
      case None =>
        closeChatGptLogin()
        try
          val login = chatGptAuth.begin()
          activeChatGptLogin.getAndSet(Some(login)).foreach(closeLoginQuietly)
          transport.emit(ServerEvent.ChatGptLoginStarted(login.url))
          val _ = login.completion.whenComplete: (signIn, err) =>
            val claimed = claimChatGptLogin(login)
            closeLoginQuietly(login)
            if claimed && !transport.isClosing then
              if err != null then
                val cause = Option(err.getCause).getOrElse(err)
                transport.offerAction(
                  ServerAction.ChatGptLoginCompleted(ok = false, email = None, error = Some(Debug.message(cause)))
                )
              else if signIn != null then
                transport.offerAction(ServerAction.ChatGptLoginCompleted(ok = true, email = signIn.email, error = None))
        catch
          case NonFatal(e) =>
            transport.emit(ServerEvent.ChatGptLoginResult(ok = false, error = Some(Debug.message(e))))

  def pasteChatGptLogin(url: String): Unit =
    activeChatGptLogin.get match
      case None =>
        transport.emit(
          ServerEvent.ChatGptLoginResult(ok = false, error = Some("No ChatGPT sign-in is currently in progress."))
        )
      case Some(login) =>
        login.paste(url) match
          case Right(signIn) =>
            val claimed = claimChatGptLogin(login)
            closeLoginQuietly(login)
            if claimed then
              transport.offerAction(ServerAction.ChatGptLoginCompleted(ok = true, email = signIn.email, error = None))
          case Left(why) =>
            transport.emit(ServerEvent.ChatGptLoginResult(ok = false, error = Some(why)))
