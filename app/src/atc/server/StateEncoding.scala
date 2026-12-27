package atc.server

import atc.agent.ContextManager
import atc.commands.SlashCommand
import atc.config.{KeyBindings, ModelCatalog, ModelConfig, ModelSpec, ProviderConfig, ProviderEdits, ProviderPreset}
import atc.lib.{MonitorInfo, TaskNotes}
import atc.llm.{ChatModel, TokenUsage}
import atc.perms.{Access, PermissionRequest, Policy, SessionGrant}
import atc.platform.PlatformPath
import atc.protocol.*
import atc.skills.{Skill, Skills}

import java.nio.file.Path

/** Builds the parts of `state` events and onboarding payloads, mixed into [[ServerProtocol]]. */
private[server] trait StateEncoding:
  def usageOf(usage: TokenUsage): Usage = Usage(usage.input, usage.output, usage.cacheRead)

  def contextInfo(breakdown: ContextManager.ContextBreakdown): ContextInfo =
    ContextInfo(
      tokens = breakdown.tokens,
      window = breakdown.window,
      fixedTokens = Some(breakdown.fixedTokens),
      historyTokens = Some(breakdown.historyTokens),
      outputReserve = breakdown.outputReserve,
      calibration = Some(breakdown.calibration),
    )

  /** Prediction can update usage concurrently. Derive the total from the same snapshot as the rows. */
  def sessionUsage(byPurpose: List[(String, TokenUsage)], toolCalls: Int): Usage.Session =
    val rows = byPurpose.map((purpose, u) => Usage.ByPurpose(purpose, u.input, u.output, u.cacheRead))
    val total = rows.foldLeft(Usage.Zero)(_ + _.usage)
    Usage.Session(total.input, total.output, total.cacheRead, toolCalls, rows)

  def modelSpecInfo(spec: ModelSpec, catalog: ModelCatalog): ModelSpecInfo =
    val settings = spec.settings
    ModelSpecInfo(
      ref = spec.ref,
      label = catalog.label(spec),
      provider = spec.provider,
      alias = spec.alias,
      modelId = spec.modelId,
      displayName = settings.displayName,
      reasoning = settings.reasoning,
      efforts = settings.efforts,
      contextWindow = settings.contextWindow.map(_.format),
      webSearch = settings.webSearch,
      unavailableReason = catalog.unavailable(spec),
    )

  def providerPresetInfo(
    preset: ProviderPreset,
    keys: KeyBindings,
    configuredNames: Set[String],
    chatGptEmail: Option[String],
  ): ProviderPresetInfo =
    val canonical = ProviderConfig.canonicalApi(preset.api).getOrElse(preset.api)
    val isChatGpt = canonical == "chatgpt"
    ProviderPresetInfo(
      name = preset.name,
      label = preset.label,
      api = preset.api,
      canonicalApi = canonical,
      keyBound = preset.keyVariable.exists(keys.get(_).isDefined),
      configured = configuredNames.contains(preset.name),
      isChatGPT = isChatGpt,
      requiresKey = preset.keyVariable.isDefined,
      url = preset.url,
      keyVariable = preset.keyVariable,
      keyUrl = preset.keyUrl,
      chatGPTEmail = chatGptEmail.filter(_ => isChatGpt),
    )

  def configuredModel(alias: String, model: ModelConfig): ConfiguredModelInfo =
    ConfiguredModelInfo(
      alias = alias,
      modelId = model.name.getOrElse(alias),
      enabled = model.enabled,
      displayName = model.displayName,
      reasoning = model.reasoning,
      efforts = model.efforts,
      contextWindow = model.contextWindow.map(_.format),
      webSearch = model.webSearch,
    )

  def providerInfo(
    name: String,
    provider: ProviderConfig,
    keys: KeyBindings,
    inUse: Boolean,
    offeredSummary: String,
    chatGptEmail: Option[String],
    catalog: Option[ModelCatalog],
    configFiles: List[String],
  ): ProviderInfo =
    val api = provider.api.getOrElse("")
    val canonical = ProviderConfig.canonicalApi(api).getOrElse(api)
    val isChatGpt = canonical == "chatgpt"
    val preset = ProviderPreset.all.find(_.name == name)
    val keyVar = provider.keyVariable.orElse(preset.flatMap(_.keyVariable))
    val apiKey = keys.apiKey(provider)
    // A disabled provider or model has no availability to report.
    val live = catalog.filter(_ => provider.enabled)
    ProviderInfo(
      name = name,
      api = api,
      canonicalApi = canonical,
      enabled = provider.enabled,
      canRefresh = provider.enabled && ModelCatalog.canList(provider, apiKey),
      keyBound = apiKey.isDefined || keyVar.exists(keys.get(_).isDefined),
      requiresKey = provider.key.isDefined || provider.keyEnv.isDefined || preset.exists(_.keyVariable.isDefined),
      isChatGPT = isChatGpt,
      inUse = inUse,
      offeredSummary = offeredSummary,
      hasExplicitModels = provider.models.nonEmpty,
      models = provider.models.toList.sortBy(_._1).map: (alias, cfg) =>
        configuredModel(alias, cfg).copy(unavailableReason =
          live.filter(_ => cfg.enabled).flatMap(_.modelUnavailable(name, cfg.name.getOrElse(alias)))
        ),
      url = provider.url,
      keyVariable = keyVar,
      keyUrl = preset.flatMap(_.keyUrl),
      chatGPTEmail = chatGptEmail.filter(_ => isChatGpt),
      unavailableReason = live.flatMap(_.providerUnavailable(name)),
      configFiles = configFiles,
    )

  def providerChoice(choice: ProviderEdits.Choice, inUse: Boolean): ProviderChoiceInfo =
    val (alias, modelId, enabled, configured, settings) = choice match
      case ProviderEdits.Choice.Configured(alias, m) => (alias, m.name.getOrElse(alias), m.enabled, true, m)
      case ProviderEdits.Choice.Listed(spec) => (spec.alias, spec.modelId, inUse, false, spec.settings)
    ProviderChoiceInfo(
      id = choice.id,
      alias = alias,
      modelId = modelId,
      enabled = enabled,
      configured = configured,
      inUse = inUse,
      displayName = settings.displayName,
      reasoning = settings.reasoning,
      efforts = settings.efforts,
      contextWindow = settings.contextWindow.map(_.format),
      webSearch = settings.webSearch,
    )

  def taskInfo(task: TaskNotes): TaskInfo = TaskInfo(task.goal, task.constraints, task.completed, task.remaining)

  def activeModel(
    model: ChatModel,
    label: String,
    description: String,
    displayName: Option[String],
    efforts: List[String],
    unavailableReason: Option[String],
  ): ActiveModelInfo =
    ActiveModelInfo(
      ref = model.ref,
      label = label,
      description = description,
      modelId = model.modelId,
      webSearch = model.webSearch,
      effort = model.effort.getOrElse(ModelConfig.DefaultEffort),
      efforts = efforts,
      displayName = displayName,
      unavailableReason = unavailableReason,
    )

  def processesInfo(running: List[(Int, String)], summary: String): ProcessesInfo =
    ProcessesInfo(
      count = running.size,
      ids = running.map((id, _) => s"p$id"),
      items = running.map((id, cmd) => ProcessInfo(s"p$id", PermissionRequest.visible(cmd))),
      summary = summary,
    )

  def monitorsInfo(
    running: List[MonitorInfo],
    summary: String,
    held: Boolean,
    pendingMessages: Int,
  ): MonitorsInfo =
    MonitorsInfo(
      count = running.size,
      ids = running.map(m => s"m${m.id}"),
      items = running.map: m =>
        MonitorItem(s"m${m.id}", PermissionRequest.visible(m.name), m.runs, m.lastError.map(PermissionRequest.visible)),
      summary = summary,
      held = held,
      pendingMessages = pendingMessages,
    )

  def grantInfos(grants: List[SessionGrant]): List[GrantInfo] =
    grants.zipWithIndex.map: (grant, i) =>
      val (kind, target, access) = grant match
        case SessionGrant.File(path, access) => ("file", PlatformPath.portable(path), Some(access.label))
        case SessionGrant.Memory(namespace, access) => ("memory", namespace, Some(access.label))
        case SessionGrant.Command(pattern) => ("command", pattern, None)
        case SessionGrant.Host(pattern) => ("host", pattern, None)
      GrantInfo(i + 1, grant.describe, kind, target, access)

  def policyInfo(snapshot: Policy.Snapshot): PolicyInfo =
    def grantsAccess(access: Option[Access]): Boolean = access.exists(_ != Access.None)
    PolicyInfo(
      fileRules = snapshot.fileRules.map: r =>
        FileRuleInfo(
          pattern = r.pattern.toString,
          classified = r.classified.contains(true),
          locked = r.locked,
          access = r.access.map(_.label),
          projectScoped = r.grantsWithin.filter(_ => grantsAccess(r.access)).map(PlatformPath.portable),
        ),
      classifiedPatterns = snapshot.classifiedPatterns,
      memoryRules = snapshot.memoryRules.map: r =>
        MemoryRuleInfo(
          pattern = r.pattern.toString,
          classified = r.classified.contains(true),
          locked = r.locked,
          access = r.access.map(_.label),
          projectScoped = Option.when(r.projectOnly && grantsAccess(r.access))(true),
        ),
      classifiedMemoryPatterns = snapshot.classifiedMemoryPatterns,
      commands = snapshot.commands,
      denyCommands = snapshot.denyCommands,
      hosts = snapshot.hosts,
      denyHosts = snapshot.denyHosts,
      denyEnvironment = snapshot.denyEnvironment,
      openScopes = snapshot.openScopes,
      environment = snapshot.environment,
    )

  def skillInfos(skills: List[Skill], cwd: Path): List[SkillInfo] =
    skills.map: s =>
      SkillInfo(
        name = s.name,
        slashName = s.slashName,
        usage = s.usage,
        description = PermissionRequest.visible(s.description),
        source = s.source.label,
        enabled = s.enabled,
        disableModelInvocation = s.disableModelInvocation,
        shadowed = Skills.isShadowed(s, skills),
        location = Skills.displayLocation(s, cwd),
        resourceCount = s.resourceFiles.size,
      )

  def commandInfos(
    skills: List[Skill],
    commands: List[SlashCommand] = SlashCommand.values.toList,
  ): List[CommandInfo] =
    commands.map(c => CommandInfo(c.usage, c.help, c.name, c.aliases.toList, isSkill = false)) ++
      skills.map(s => CommandInfo(s.usage, s.helpDescription, s.slashName, Nil, isSkill = true))
