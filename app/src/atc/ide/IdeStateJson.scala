package atc.ide

import atc.agent.ContextManager
import atc.commands.SlashCommand
import atc.config.{KeyBindings, ModelCatalog, ModelConfig, ModelSpec, ProviderConfig, ProviderEdits, ProviderPreset}
import atc.lib.{MonitorInfo, TaskNotes}
import atc.llm.{ChatModel, TokenUsage}
import atc.perms.{PermissionRequest, Policy, SessionGrant}
import atc.platform.PlatformPath
import atc.skills.{Skill, Skills}

import java.nio.file.Path

/** Structured JSON fragment encoders mixed into [[IdeProtocol]] for `state` snapshots and
  * onboarding payloads. */
private[ide] trait IdeStateJson:
  def usageJson(usage: TokenUsage): ujson.Obj =
    ujson.Obj(
      "input" -> ujson.Num(usage.input.toDouble),
      "output" -> ujson.Num(usage.output.toDouble),
      "cacheRead" -> ujson.Num(usage.cacheRead.toDouble),
    )

  def contextJson(context: ContextManager.ContextUsage): ujson.Obj =
    val ctx = ujson.Obj("tokens" -> ujson.Num(context.tokens.toDouble))
    context.window.foreach(w => ctx("window") = w)
    ctx

  def contextBreakdownJson(breakdown: ContextManager.ContextBreakdown): ujson.Obj =
    val ctx = ujson.Obj(
      "tokens" -> ujson.Num(breakdown.tokens.toDouble),
      "fixedTokens" -> ujson.Num(breakdown.fixedTokens.toDouble),
      "historyTokens" -> ujson.Num(breakdown.historyTokens.toDouble),
      "calibration" -> ujson.Num(breakdown.calibration),
    )
    breakdown.window.foreach(w => ctx("window") = w)
    breakdown.outputReserve.foreach(r => ctx("outputReserve") = ujson.Num(r.toDouble))
    ctx

  def usageByPurposeJson(entries: List[(String, TokenUsage)]): ujson.Arr =
    ujson.Arr.from(
      entries.map: (purpose, u) =>
        val obj = usageJson(u)
        obj("purpose") = purpose
        obj
    )

  private def appendModelSettings(obj: ujson.Obj, settings: ModelConfig): ujson.Obj =
    settings.displayName.foreach(d => obj("displayName") = d)
    settings.reasoning.foreach(r => obj("reasoning") = r)
    settings.efforts.foreach(es => obj("efforts") = ujson.Arr.from(es))
    settings.contextWindow.foreach(cw => obj("contextWindow") = cw.format)
    settings.webSearch.foreach(ws => obj("webSearch") = ws)
    obj

  def modelSpecJson(spec: ModelSpec, catalog: ModelCatalog): ujson.Obj =
    val obj = appendModelSettings(
      ujson.Obj(
        "ref" -> spec.ref,
        "label" -> catalog.label(spec),
        "provider" -> spec.provider,
        "alias" -> spec.alias,
        "modelId" -> spec.modelId,
      ),
      spec.settings,
    )
    catalog.unavailable(spec).foreach(reason => obj("unavailableReason") = reason)
    obj

  def providerPresetJson(
    preset: ProviderPreset,
    keys: KeyBindings,
    configuredNames: Set[String],
    chatGptEmail: Option[String],
  ): ujson.Obj =
    val canonical = ProviderConfig.canonicalApi(preset.api).getOrElse(preset.api)
    val isChatGpt = canonical == "chatgpt"
    val keyBound = preset.keyVariable.exists(keys.get(_).isDefined)
    val obj = ujson.Obj(
      "name" -> preset.name,
      "label" -> preset.label,
      "api" -> preset.api,
      "canonicalApi" -> canonical,
      "keyBound" -> keyBound,
      "configured" -> configuredNames.contains(preset.name),
      "isChatGPT" -> isChatGpt,
      "requiresKey" -> preset.keyVariable.isDefined,
    )
    preset.url.foreach(u => obj("url") = u)
    preset.keyVariable.foreach(v => obj("keyVariable") = v)
    preset.keyUrl.foreach(u => obj("keyUrl") = u)
    if isChatGpt then chatGptEmail.foreach(e => obj("chatGPTEmail") = e)
    obj

  def configuredModelJson(alias: String, model: ModelConfig): ujson.Obj =
    appendModelSettings(
      ujson.Obj(
        "alias" -> alias,
        "modelId" -> model.name.getOrElse(alias),
        "enabled" -> model.enabled,
      ),
      model,
    )

  def providerSummaryJson(
    name: String,
    provider: ProviderConfig,
    keys: KeyBindings,
    inUse: Boolean,
    offeredSummary: String,
    chatGptEmail: Option[String],
    catalog: Option[ModelCatalog],
  ): ujson.Obj =
    val api = provider.api.getOrElse("")
    val canonical = ProviderConfig.canonicalApi(api).getOrElse(api)
    val isChatGpt = canonical == "chatgpt"
    val preset = ProviderPreset.all.find(_.name == name)
    val keyVar =
      provider.key.flatMap(KeyBindings.envRefName).orElse(provider.keyEnv).orElse(preset.flatMap(_.keyVariable))
    val apiKey = keys.apiKey(provider)
    val keyBound = apiKey.isDefined || keyVar.exists(keys.get(_).isDefined)
    val obj = ujson.Obj(
      "name" -> name,
      "api" -> api,
      "canonicalApi" -> canonical,
      "enabled" -> provider.enabled,
      "canRefresh" -> (provider.enabled && ModelCatalog.canList(provider, apiKey)),
      "keyBound" -> keyBound,
      "requiresKey" -> (provider.key.isDefined || provider.keyEnv.isDefined || preset.exists(_.keyVariable.isDefined)),
      "isChatGPT" -> isChatGpt,
      "inUse" -> inUse,
      "offeredSummary" -> offeredSummary,
      "hasExplicitModels" -> provider.models.nonEmpty,
      "models" -> ujson.Arr.from(
        provider.models.toList.sortBy(_._1).map: (alias, cfg) =>
          val entry = configuredModelJson(alias, cfg)
          if provider.enabled && cfg.enabled then
            catalog.flatMap(_.modelUnavailable(name, cfg.name.getOrElse(alias)))
              .foreach(reason => entry("unavailableReason") = reason)
          entry
      ),
    )
    if provider.enabled then
      catalog.flatMap(_.providerUnavailable(name)).foreach(reason => obj("unavailableReason") = reason)
    provider.url.foreach(u => obj("url") = u)
    keyVar.foreach(v => obj("keyVariable") = v)
    preset.flatMap(_.keyUrl).foreach(u => obj("keyUrl") = u)
    if isChatGpt then chatGptEmail.foreach(e => obj("chatGPTEmail") = e)
    obj

  def providerChoiceJson(choice: ProviderEdits.Choice, inUse: Boolean): ujson.Obj = choice match
    case ProviderEdits.Choice.Configured(alias, m) =>
      val obj = configuredModelJson(alias, m)
      obj("id") = choice.id
      obj("configured") = true
      obj("inUse") = inUse
      obj
    case ProviderEdits.Choice.Listed(spec) =>
      appendModelSettings(
        ujson.Obj(
          "id" -> choice.id,
          "alias" -> spec.alias,
          "modelId" -> spec.modelId,
          "enabled" -> inUse,
          "configured" -> false,
          "inUse" -> inUse,
        ),
        spec.settings,
      )

  def taskJson(task: TaskNotes): ujson.Obj =
    ujson.Obj(
      "goal" -> task.goal,
      "constraints" -> ujson.Arr.from(task.constraints),
      "completed" -> ujson.Arr.from(task.completed),
      "remaining" -> ujson.Arr.from(task.remaining),
    )

  def activeModelJson(
    model: ChatModel,
    label: String,
    description: String,
    displayName: Option[String],
    efforts: List[String],
  ): ujson.Obj =
    val obj = ujson.Obj(
      "ref" -> model.ref,
      "label" -> label,
      "description" -> description,
      "modelId" -> model.modelId,
      "webSearch" -> model.webSearch,
      "effort" -> model.effort.getOrElse(ModelConfig.DefaultEffort),
      "efforts" -> ujson.Arr.from(efforts),
    )
    displayName.foreach(d => obj("displayName") = d)
    obj

  def processesJson(running: List[(Int, String)], summary: String): ujson.Obj =
    ujson.Obj(
      "count" -> running.size,
      "ids" -> ujson.Arr.from(running.map((id, _) => s"p$id")),
      "items" -> ujson.Arr.from(
        running.map((id, cmd) => ujson.Obj("id" -> s"p$id", "command" -> PermissionRequest.visible(cmd)))
      ),
      "summary" -> summary,
    )

  def monitorsJson(
    running: List[MonitorInfo],
    summary: String,
    held: Boolean,
    pendingMessages: Int,
  ): ujson.Obj =
    ujson.Obj(
      "count" -> running.size,
      "ids" -> ujson.Arr.from(running.map(m => s"m${m.id}")),
      "items" -> ujson.Arr.from(
        running.map: m =>
          val obj = ujson.Obj("id" -> s"m${m.id}", "name" -> PermissionRequest.visible(m.name), "runs" -> m.runs)
          m.lastError.foreach(err => obj("lastError") = PermissionRequest.visible(err))
          obj
      ),
      "summary" -> summary,
      "held" -> held,
      "pendingMessages" -> pendingMessages,
    )

  def grantsJson(grants: List[SessionGrant]): ujson.Arr =
    ujson.Arr.from(
      grants.zipWithIndex.map: (g, i) =>
        val obj = ujson.Obj(
          "index" -> (i + 1),
          "description" -> g.describe,
        )
        g match
          case SessionGrant.File(path, access) =>
            obj("kind") = "file"
            obj("target") = PlatformPath.portable(path)
            obj("access") = access.label
          case SessionGrant.Memory(namespace, access) =>
            obj("kind") = "memory"
            obj("target") = namespace
            obj("access") = access.label
          case SessionGrant.Command(pattern) =>
            obj("kind") = "command"
            obj("target") = pattern
          case SessionGrant.Host(pattern) =>
            obj("kind") = "host"
            obj("target") = pattern
        obj
    )

  def policyJson(snapshot: Policy.Snapshot): ujson.Obj =
    val fileRules = snapshot.fileRules.map: r =>
      val obj = ujson.Obj(
        "pattern" -> r.pattern.toString,
        "classified" -> r.classified.contains(true),
        "locked" -> r.locked,
      )
      r.access.foreach(a => obj("access") = a.label)
      r.grantsWithin.filter(_ => r.access.exists(_ != atc.perms.Access.None)).foreach: root =>
        obj("projectScoped") = PlatformPath.portable(root)
      obj
    val memoryRules = snapshot.memoryRules.map: r =>
      val obj = ujson.Obj(
        "pattern" -> r.pattern.toString,
        "classified" -> r.classified.contains(true),
        "locked" -> r.locked,
      )
      r.access.foreach(a => obj("access") = a.label)
      if r.projectOnly && r.access.exists(_ != atc.perms.Access.None) then obj("projectScoped") = true
      obj
    val obj = ujson.Obj(
      "fileRules" -> ujson.Arr.from(fileRules),
      "classifiedPatterns" -> ujson.Arr.from(snapshot.classifiedPatterns),
      "memoryRules" -> ujson.Arr.from(memoryRules),
      "classifiedMemoryPatterns" -> ujson.Arr.from(snapshot.classifiedMemoryPatterns),
      "commands" -> ujson.Arr.from(snapshot.commands),
      "denyCommands" -> ujson.Arr.from(snapshot.denyCommands),
      "hosts" -> ujson.Arr.from(snapshot.hosts),
      "denyHosts" -> ujson.Arr.from(snapshot.denyHosts),
      "denyEnvironment" -> ujson.Arr.from(snapshot.denyEnvironment),
      "openScopes" -> snapshot.openScopes,
    )
    snapshot.environment.foreach(e => obj("environment") = e)
    obj

  def skillsJson(skills: List[Skill], cwd: Path): ujson.Arr =
    ujson.Arr.from(skills.map: s =>
      ujson.Obj(
        "name" -> s.name,
        "slashName" -> s.slashName,
        "usage" -> s.usage,
        "description" -> PermissionRequest.visible(s.description),
        "source" -> s.source.label,
        "enabled" -> s.enabled,
        "disableModelInvocation" -> s.disableModelInvocation,
        "shadowed" -> Skills.isShadowed(s, skills),
        "location" -> Skills.displayLocation(s, cwd),
        "resourceCount" -> s.resourceFiles.size,
      ))

  def commandsJson(skills: List[Skill]): ujson.Arr =
    val builtIn = SlashCommand.values.toList.map: c =>
      ujson.Obj(
        "name" -> c.name,
        "usage" -> c.usage,
        "help" -> c.help,
        "aliases" -> ujson.Arr.from(c.aliases.toList),
        "isSkill" -> false,
      )
    val skillCmds = skills.map: s =>
      ujson.Obj(
        "name" -> s.slashName,
        "usage" -> s.usage,
        "help" -> s.helpDescription,
        "aliases" -> ujson.Arr(),
        "isSkill" -> true,
      )
    ujson.Arr.from(builtIn ++ skillCmds)
