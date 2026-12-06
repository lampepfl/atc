package atc.ide

import atc.{Cli, Debug, Main, Models, SessionCore, Threads}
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
  Tokens,
}
import atc.llm.{ChatGPTAuth, ChatModel}
import atc.platform.PlatformPath
import atc.platform.PlatformPath./

import upickle.default.writeJs

import java.net.{URI, URISyntaxException}
import java.nio.file.{Files, LinkOption, Path}
import java.util.Locale
import java.util.concurrent.{ConcurrentHashMap, Executors, ExecutorService}
import java.util.concurrent.atomic.AtomicLong
import scala.util.control.NonFatal

/** Pre-session onboarding, project trust confirmation, provider probing/persistence,
  * and ChatGPT browser OAuth flow for [[IdeServer]]. */
private[ide] final class IdeOnboarding(
  args: Cli.Args,
  cwd: Path,
  globalDir: Path,
  transport: IdeTransport,
  chatGptAuth: => ChatGPTAuth,
):
  val globalPath: Path = globalDir / "config.json"
  val globalKeysPath: Path = globalDir / Config.KeysFile

  private final case class ProbeKey(providerLower: String, origin: Option[(String, String, Int)])

  private val probedModels = ConcurrentHashMap[ProbeKey, (ModelSpec, List[ModelSpec])]()
  private val probeGeneration = ConcurrentHashMap[String, Long]()
  private val probeSeq = AtomicLong(0L)
  private val probeExecutor: ExecutorService = Executors.newFixedThreadPool(4, Threads.daemon("atc-ide-probe")(_))
  private val chatGptLock = Object()
  private val warnedKeyMessages = ConcurrentHashMap.newKeySet[String]().nn

  @volatile private var activeChatGptLogin: Option[ChatGPTAuth#Login] = None
  @volatile private var trustDeclinedRoots: Set[Path] = Set.empty

  private def nonEmpty(raw: String): Option[String] =
    val t = raw.trim
    Option.when(t.nonEmpty)(t)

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

  private def normalizedOrigin(raw: Option[String]): Option[(String, String, Int)] =
    raw.flatMap(nonEmpty).flatMap: s =>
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
    (a.flatMap(nonEmpty), b.flatMap(nonEmpty)) match
      case (None, None) => true
      case (Some(_), Some(_)) =>
        (normalizedOrigin(a), normalizedOrigin(b)) match
          case (Some(oa), Some(ob)) => oa == ob
          case _ => false
      case _ => false

  def chatGptEmailOpt: Option[String] =
    chatGptAuth.load().map(saved => saved.email.getOrElse("signed in"))

  def buildPresetsJson(keys: KeyBindings, configured: Set[String], email: Option[String]): ujson.Arr =
    ujson.Arr.from(ProviderPreset.all.map(IdeProtocol.providerPresetJson(_, keys, configured, email)))

  def buildProvidersJson(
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
    val presets = buildPresetsJson(configuration.keys, configuredNames, email)
    val providers = if globalExists then buildProvidersJson(configuration, lists, Set.empty, email) else ujson.Arr()
    transport.emit(
      IdeProtocol.setupRequired(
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
    * foreign project configs are ignored, key-file permission warnings surface as IDE
    * warnings, and untrusted project grants require confirmation via `trust_request`. */
  def loadConfiguration(): Configuration =
    val globalMissing = !Files.isRegularFile(globalPath)
    val bundledGlobal = globalMissing && args.config.isEmpty
    if bundledGlobal then
      transport.emit(
        IdeProtocol.info(
          s"Using the built-in starting config (no ${PlatformPath.display(globalPath)} yet; run `atc --init-global` to create it)."
        )
      )

    for (dir, owner) <- Config.foreignProjects(cwd) do
      val shown = PlatformPath.display(dir / ".atc")
      transport.emit(IdeProtocol.warn(s"Ignoring the project config in $shown: it belongs to another user ($owner)."))

    def loadConfig(): Configuration =
      Config.load(cwd, args.config, globalPath, bundledGlobal = bundledGlobal, trustProject = args.approveAll)

    val initial = loadConfig()
    val configuration =
      ProjectTrust.pending(cwd, globalDir)
        .filterNot(_ => args.approveAll)
        .filterNot(p => trustDeclinedRoots.contains(PlatformPath.canonical(p.root))) match
        case None => initial
        case Some(pending) =>
          val summary = ProjectTrust.promptSummary(pending)
          val answer = transport.requestBlocking("trust_response")(id =>
            IdeProtocol.trustRequest(
              id,
              summary.what,
              PlatformPath.display(summary.file),
              summary.changed,
              summary.rows,
              summary.notes,
            )
          )
          answer.flatMap(_.value.get("choice").flatMap(_.strOpt)).map(_.trim.toLowerCase(Locale.ROOT)) match
            case Some("trust") =>
              ProjectTrust.trust(pending, globalDir)
              loadConfig()
            case Some("quit") =>
              throw SessionCore.Exit(0)
            case _ =>
              trustDeclinedRoots += PlatformPath.canonical(pending.root)
              transport.emit(
                IdeProtocol.info("Running without untrusted project grants; the agent asks for commands and hosts.")
              )
              initial

    for warning <- configuration.keys.warnings if warnedKeyMessages.add(warning) do
      transport.emit(IdeProtocol.warn(warning))

    Config.projectRoot(cwd)
      .filterNot(root => Config.samePath(root, cwd) || Config.samePath(root / ".atc", globalDir))
      .foreach: root =>
        transport.emit(
          IdeProtocol.info(s"Project config: ${PlatformPath.display(root / ".atc")}, above this directory.")
        )

    configuration

  /** Interactive onboarding loop shown before an [[IdeSession]] starts when no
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
      if transport.isClosing || action == IdeAction.Quit then running = false
      else
        try
          action match
            case IdeAction.GetState => emitSetupState(currentConfig, reason, message)
            case IdeAction.SkipSetup =>
              result = Some(currentConfig)
              running = false
            case IdeAction.WriteStarterConfig =>
              writeStarterConfig(onCreated = () => ())
              currentConfig = loadConfiguration()
              emitSetupState(currentConfig, reason, None)
            case IdeAction.InitProject =>
              if initProjectConfig(restartRequired = false) then
                currentConfig = loadConfiguration()
                emitSetupState(currentConfig, reason, None)
            case probe: IdeAction.ProbeProvider =>
              handleProbeProvider(probe, currentConfig, Some(lists), Nil)
            case save: IdeAction.SaveProvider =>
              handleSaveProvider(save, currentConfig, lists) match
                case Right((providerName, modelRefOpt, createdGlobal)) =>
                  transport.emit(IdeProtocol.providerSaved(providerName, modelRefOpt, createdGlobal))
                  result = Some(loadConfiguration())
                  running = false
                case Left(err) =>
                  transport.emit(IdeProtocol.error(err))
            case IdeAction.ToggleProvider(name, enabled) =>
              val edits = ProviderEdits.setEnabled(name, enabled)
              applyProviderEdits(currentConfig, edits, None) match
                case Right(_) =>
                  currentConfig = loadConfiguration()
                  transport.emit(IdeProtocol.success(s"$name turned ${if enabled then "on" else "off"}"))
                  emitSetupState(currentConfig, reason, None)
                case Left(err) => transport.emit(IdeProtocol.error(err))
            case IdeAction.ChatGptLoginStart(again) => startChatGptLogin(again)
            case IdeAction.ChatGptLoginPaste(url) => pasteChatGptLogin(url)
            case IdeAction.ChatGptLoginCancel => closeChatGptLogin()
            case IdeAction.ChatGptLoginCompleted(ok, email, err) =>
              transport.emit(IdeProtocol.chatGptLoginResult(ok = ok, email = email, error = err))
              if ok then emitSetupState(currentConfig, reason, None)
            case _ =>
              transport.emit(IdeProtocol.info("Finish setting up a model provider first to start a session."))
        catch
          case e: SessionCore.Exit => throw e
          case NonFatal(e) =>
            transport.emit(IdeProtocol.error(Debug.message(e)))
            Debug.trace(e)
    result

  def handleProbeProvider(
    probe: IdeAction.ProbeProvider,
    configuration: Configuration,
    lists: Option[ModelListStore],
    inUseSpecs: List[ModelSpec],
    onModelsListUpdated: () => Unit = () => (),
  ): Unit =
    if !transport.isClosing then
      val nameOpt = nonEmpty(probe.name)
      val presetNameOpt = nonEmpty(probe.preset)
      val probeKeyName = nameOpt.orElse(presetNameOpt).getOrElse("custom").toLowerCase(Locale.ROOT)
      val seq = probeSeq.incrementAndGet()
      probeGeneration.put(probeKeyName, seq)
      clearProbedFor(probeKeyName)
      def runProbe(): Unit =
        try
          val validatedUrl =
            nonEmpty(probe.url).map(u =>
              ProviderEdits.validateHttpUrl(u).fold(msg => throw IllegalArgumentException(msg), identity)
            )
          val typedKey = nonEmpty(probe.apiKey)

          // Never inherit an existing provider's stored credentials when creating a new custom server.
          val existingOpt =
            if probe.isNew && presetNameOpt.isEmpty then None
            else nameOpt.flatMap(configuration.settings.providers.get)
          val presetOpt =
            if probe.isNew && presetNameOpt.isEmpty then None
            else
              presetNameOpt.flatMap(n => ProviderPreset.all.find(_.name == n))
                .orElse(nameOpt.flatMap(n => ProviderPreset.all.find(_.name == n)))

          // Bind stored credential reuse strictly to the previously configured/preset origin.
          val (providerName, baseProvider, allowStoredKeys) = existingOpt match
            case Some(p) =>
              val updatedUrl = validatedUrl.orElse(p.url)
              val originMatches = sameOrigin(p.url, updatedUrl)
              val sanitized =
                if originMatches then p.copy(url = updatedUrl)
                else p.copy(url = updatedUrl, key = None, keyEnv = None)
              (nameOpt.getOrElse(""), sanitized, originMatches)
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
                  val name = nameOpt.getOrElse("custom")
                  val api = nonEmpty(probe.api).getOrElse("openai")
                  val url =
                    validatedUrl.getOrElse(throw IllegalArgumentException("Base URL is required for custom providers."))
                  val keyVar =
                    Option.when(typedKey.isDefined)(KeyBindings.allocateKeyVariable(name, configuration.keys))
                  (name, ProviderConfig(api = Some(api), url = Some(url), key = keyVar.map(v => s"$${$v}")), false)

          val keyVar = baseProvider.key.flatMap(KeyBindings.envRefName).orElse(baseProvider.keyEnv)
          val effectiveProvider =
            if typedKey.isDefined && keyVar.isEmpty then
              val v = KeyBindings.allocateKeyVariable(providerName, configuration.keys)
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
              val stillCurrent =
                !transport.isClosing && Option(probeGeneration.get(probeKeyName)).contains(seq)
              if stillCurrent then
                if existingOpt.isDefined && allowStoredKeys then
                  lists.foreach(_.save(spec, fetched))
                  onModelsListUpdated()
                else if fetched.nonEmpty then
                  val key = ProbeKey(providerName.toLowerCase(Locale.ROOT), normalizedOrigin(spec.baseUrl))
                  probedModels.put(key, spec -> fetched)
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
          transport.emit(
            IdeProtocol.providerModelsResult(probe.requestId, providerName, ok = true, choices = jsonChoices)
          )
        catch
          case _: InterruptedException => ()
          case NonFatal(e) =>
            val msg = Debug.causes(e).flatMap(t => Option(t.getMessage)).filter(_.nonEmpty).distinct.mkString(": ")
            val detail = if msg.nonEmpty then msg else Debug.message(e)
            val label = nameOpt.orElse(presetNameOpt).getOrElse("provider")
            transport.emit(
              IdeProtocol.providerModelsResult(
                probe.requestId,
                label,
                ok = false,
                choices = ujson.Arr(),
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
      transport.emit(IdeProtocol.success(s"Wrote ${created.map(PlatformPath.display).mkString(" and ")}."))
    else transport.emit(IdeProtocol.info(s"${PlatformPath.display(globalPath)} already exists."))
    transport.emit(IdeProtocol.configWritten(PlatformPath.display(globalPath), Some("global")))
    created.nonEmpty

  /** Initialize `.atc/config.json` in `cwd` if absent; returns `true` when created. */
  def initProjectConfig(restartRequired: Boolean): Boolean =
    val target = Config.projectPath(cwd)
    if Files.exists(target, LinkOption.NOFOLLOW_LINKS) || Config.samePath(target, globalPath) then
      transport.emit(IdeProtocol.info(s"${PlatformPath.display(target)} already exists."))
      false
    else
      try
        val created = ProjectTrust.initProject(cwd, globalDir).map(p => PlatformPath.portable(cwd.relativize(p)))
        val suffix =
          if restartRequired then " Restart the ATC session to apply the new project permissions." else ""
        transport.emit(IdeProtocol.success(s"Wrote ${created.mkString(" and ")}.$suffix", restartRequired))
        true
      catch
        case NonFatal(e) =>
          transport.emit(IdeProtocol.error(s"Could not initialize project config: ${Debug.message(e)}"))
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

  /** Validate and construct a model-entry [[ProviderEdits.Edit]] from a `configure_model` action. */
  def buildModelConfigEdit(
    providerName: String,
    alias: String,
    existing: Option[ModelConfig],
    cfg: IdeAction.ConfigureModel,
  ): Either[String, ProviderEdits.Edit] =
    try
      val modelIdOpt = cfg.modelId.flatMap(nonEmpty).filter(_ != alias)
        .orElse(if cfg.modelId.isDefined then None else existing.flatMap(_.name))
      val displayNameOpt = cfg.displayName.flatMap(nonEmpty)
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
        case Some(raw) => nonEmpty(raw).map(Tokens.parse)
        case None => existing.flatMap(_.contextWindow)
      val updated = existing.getOrElse(ModelConfig()).copy(
        name = modelIdOpt,
        displayName = displayNameOpt,
        reasoning = reasoningOpt,
        efforts = effortsOpt,
        contextWindow = contextWindowOpt,
        webSearch = cfg.webSearch.getOrElse(existing.flatMap(_.webSearch)),
        enabled = cfg.enabled.getOrElse(existing.forall(_.enabled)),
      )
      Right(ProviderEdits.Edit(List("providers", providerName, "models", alias), Some(serializeModelConfig(updated))))
    catch case NonFatal(e) => Left(Debug.message(e))

  /** Serialize a [[ModelConfig]] using its derived `ReadWriter`, omitting defaults/nulls and
    * formatting `contextWindow` compactly (`"128k"`, `"1m"`). */
  private def serializeModelConfig(updated: ModelConfig): ujson.Obj =
    val json = writeJs(updated).obj
    json.value.filterInPlace((_, v) => !v.isNull)
    updated.contextWindow.foreach(cw => json("contextWindow") = Tokens.toJson(cw))
    json

  def handleSaveProvider(
    save: IdeAction.SaveProvider,
    configuration: Configuration,
    lists: ModelListStore,
  ): Either[String, (String, Option[String], Boolean)] =
    val globalMissing = !Files.isRegularFile(globalPath)
    val presetOpt = nonEmpty(save.preset).flatMap(n => ProviderPreset.all.find(_.name == n))
    val rawName = nonEmpty(save.name).orElse(presetOpt.map(_.name)).getOrElse("")
    val existingOpt = if globalMissing then None else configuration.settings.providers.get(rawName)
    val typedKey = nonEmpty(save.apiKey)
    val trimmedUrl = nonEmpty(save.url)

    val validatedResult: Either[String, (String, ProviderConfig, Option[String], Boolean)] = existingOpt match
      case Some(existing) =>
        val urlCheck: Either[String, Option[String]] = trimmedUrl match
          case None => Right(existing.url)
          case Some(u) => ProviderEdits.validateHttpUrl(u).map(Some(_))
        urlCheck.map: urlOpt =>
          val existingVar = existing.key.flatMap(KeyBindings.envRefName).orElse(existing.keyEnv)
          val keyVar =
            existingVar.orElse(Option.when(typedKey.isDefined)(KeyBindings.allocateKeyVariable(
              rawName,
              configuration.keys,
            )))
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
              case Some(u) => ProviderEdits.validateHttpUrl(u).map(Some(_))
            urlCheck.map: urlOpt =>
              (preset.name, preset.config.copy(url = urlOpt), preset.keyVariable, true)
          case None =>
            val existingNames = if globalMissing then Set.empty[String] else configuration.settings.providers.keySet
            for
              name <- ProviderEdits.validateProviderName(rawName, existingNames)
              api <- ProviderConfig.canonicalApi(nonEmpty(save.api).getOrElse("openai"))
                .toRight(s"Unknown provider API '${save.api}' (expected: ${ProviderConfig.apiNames}).")
              urlOpt <- trimmedUrl match
                case None if api == "openai" || api == "anthropic" || api == "openai-responses" =>
                  Left("Base URL is required for custom providers.")
                case None => Right(None)
                case Some(u) => ProviderEdits.validateHttpUrl(u).map(Some(_))
            yield
              val keyVar = Option.when(typedKey.isDefined)(KeyBindings.allocateKeyVariable(name, configuration.keys))
              val cfg = ProviderConfig(api = Some(api), url = urlOpt, key = keyVar.map(v => s"$${$v}"))
              (name, cfg, keyVar, true)

    validatedResult.flatMap: (providerName, providerCfg, keyVarOpt, isNew) =>
      val keyBinding = for keyVar <- keyVarOpt; keyValue <- typedKey yield keyVar -> keyValue
      try
        SessionCore.withBoundKey(globalKeysPath, keyBinding):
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
                val echoAlias = nonEmpty(save.selectModel)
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

          writeOutcome.map: createdGlobal =>
            val selectedRef = nonEmpty(save.selectModel).map: raw =>
              if raw.toLowerCase(Locale.ROOT).startsWith(providerName.toLowerCase(Locale.ROOT) + "/") then raw
              else s"$providerName/$raw"
            selectedRef.foreach(Models.rememberLast(globalDir, _))

            if createdGlobal then
              nonEmpty(save.selectEffort).map(_.toLowerCase(Locale.ROOT)).foreach: eff =>
                if eff == ModelConfig.DefaultEffort || ModelConfig.ReasoningEfforts.contains(eff) then
                  Config.setTopLevel(globalPath, "effort", ujson.Str(eff), after = List("model"))

            if save.initProject && !projectConfigExistsAtCwd then
              try ProjectTrust.initProject(cwd, globalDir)
              catch
                case NonFatal(e) =>
                  transport.emit(IdeProtocol.warn(s"Could not initialize .atc/config.json: ${Debug.message(e)}"))

            val providerLower = providerName.toLowerCase(Locale.ROOT)
            val probeKey = ProbeKey(providerLower, normalizedOrigin(providerCfg.url))
            probedModels.remove(probeKey) match
              case (spec, fetched) => lists.save(spec, fetched)
              case null => ()
            clearProbedFor(providerLower)
            (providerName, selectedRef, createdGlobal)
      catch
        case NonFatal(e) =>
          Left(s"Could not save provider '$providerName': ${Debug.message(e)}")

  // ── ChatGPT browser OAuth ─────────────────────────────────────────

  def closeChatGptLogin(): Unit = chatGptLock.synchronized:
    activeChatGptLogin.foreach: login =>
      try login.close()
      catch case NonFatal(_) => ()
    activeChatGptLogin = None

  def startChatGptLogin(again: Boolean): Unit =
    val existing = Option.when(!again)(chatGptAuth.load()).flatten
    existing match
      case Some(saved) =>
        transport.offerAction(IdeAction.ChatGptLoginCompleted(ok = true, email = saved.email, error = None))
      case None =>
        closeChatGptLogin()
        try
          val login = chatGptAuth.begin()
          chatGptLock.synchronized:
            activeChatGptLogin = Some(login)
          transport.emit(IdeProtocol.chatGptLoginStarted(login.url))
          val _ = login.completion.whenComplete: (signIn, err) =>
            val claimed = chatGptLock.synchronized:
              val same = activeChatGptLogin.exists(_ eq login)
              if same then activeChatGptLogin = None
              same
            try login.close()
            catch case NonFatal(_) => ()
            if claimed && !transport.isClosing then
              if err != null then
                val cause = Option(err.getCause).getOrElse(err)
                transport.offerAction(
                  IdeAction.ChatGptLoginCompleted(ok = false, email = None, error = Some(Debug.message(cause)))
                )
              else if signIn != null then
                transport.offerAction(IdeAction.ChatGptLoginCompleted(ok = true, email = signIn.email, error = None))
        catch
          case NonFatal(e) =>
            transport.emit(IdeProtocol.chatGptLoginResult(ok = false, error = Some(Debug.message(e))))

  def pasteChatGptLogin(url: String): Unit =
    chatGptLock.synchronized(activeChatGptLogin) match
      case None =>
        transport.emit(
          IdeProtocol.chatGptLoginResult(ok = false, error = Some("No ChatGPT sign-in is currently in progress."))
        )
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
              transport.offerAction(IdeAction.ChatGptLoginCompleted(ok = true, email = signIn.email, error = None))
          case Left(why) =>
            transport.emit(IdeProtocol.chatGptLoginResult(ok = false, error = Some(why)))
