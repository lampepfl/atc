package atc.ide

import atc.{Debug, Models, SandboxRepl, SessionCore}
import atc.agent.{Agent, InputPredictor}
import atc.commands.{ModelCommands, SessionCommands}
import atc.config.{Config, ModelCatalog, ModelConfig, ProviderEdits}
import atc.ide.IdeProviderEdits.modelEdit
import atc.perms.Policy
import atc.platform.PlatformPath
import atc.ui.Format

import java.nio.file.{Files, Path}
import java.util.Locale
import scala.util.Try
import scala.util.control.NonFatal

/** Model, mode, reasoning-effort, catalog-refresh, and in-session provider configuration
  * actions executed on behalf of [[IdeSession]]. */
private[ide] final class IdeModelActions(
  cwd: Path,
  globalDir: Path,
  globalPath: Path,
  models: Models,
  policy: Policy,
  sandbox: SandboxRepl,
  agent: Agent,
  predictor: InputPredictor,
  transport: IdeTransport,
  onboarding: IdeOnboarding,
  state: IdeStatePublisher,
  refreshSkills: () => Unit,
):
  def reloadModels(): Unit =
    SessionCore.reloadModels(models, agent)
    refreshSkills()
    state.refreshCatalogsAsync()

  /** Run discovery off the session loop. Rebind active clients only between turns. */
  def refreshModels(name: String): Unit =
    val catalog = models.catalog
    if state.modelRefreshStatus.exists(_.running) then
      transport.emit(IdeProtocol.info("Model refresh already in progress."))
    else
      catalog.refetch(name) match
        case Left(reason) =>
          state.setModelRefresh(Some(IdeStatePublisher.ModelRefresh(false, reason, warning = true)))
          transport.emit(IdeProtocol.warn(reason))
          state.emitState()
        case Right(pending) =>
          val message = if name.isEmpty then "Refreshing all provider models…" else s"Refreshing models for $name…"
          state.setModelRefresh(Some(IdeStatePublisher.ModelRefresh(true, message)))
          state.emitState()
          val _ = pending.thenAccept(result => transport.offerAction(IdeAction.ModelsRefreshed(catalog, result)))

  def finishModelRefresh(catalog: ModelCatalog, result: ModelCatalog.RefreshResult): Unit =
    val status =
      if models.catalog ne catalog then
        IdeStatePublisher.ModelRefresh(false, "Providers changed during refresh. Refresh again.", true)
      else
        SessionCore.applyModelRefresh(models, agent, result)
        IdeStatePublisher.ModelRefresh(false, result.message, result.failed.nonEmpty)
    state.setModelRefresh(Some(status))
    state.bumpListVersion()
    transport.emit(if status.warning then IdeProtocol.warn(status.message) else IdeProtocol.success(status.message))
    state.emitState()

  def switchMode(arg: String): Unit =
    SessionCommands.switchMode(policy, sandbox, agent, predictor, models, arg) match
      case SessionCommands.ModeResult.Invalid(err) => transport.emit(IdeProtocol.error(err))
      case SessionCommands.ModeResult.Unchanged(msg) => transport.emit(IdeProtocol.info(msg))
      case SessionCommands.ModeResult.Changed(_, msg) =>
        transport.emit(IdeProtocol.success(msg))
        state.emitState()
      case SessionCommands.ModeResult.Failed => ()

  def switchModel(arg: String, scope: String): Unit =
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
      state.emitState()
    catch case e: IllegalArgumentException => transport.emit(IdeProtocol.error(Debug.message(e)))

  def switchEffort(arg: String, scope: String): Unit =
    val model = agent.model
    if ModelCommands.effortChoices(model).isEmpty then
      transport.emit(IdeProtocol.info(s"${model.ref} does not support reasoning effort"))
    else
      ModelCommands.applyEffort(model, arg) match
        case Left(err) => transport.emit(IdeProtocol.error(err))
        case Right(level) =>
          val saved = persistScopedTopLevel(List("effort" -> Some(ujson.Str(level))), "effort", scope)
          transport.emit(IdeProtocol.success(s"effort -> $level$saved"))
          state.emitState()

  def switchClassified(arg: String): Unit =
    ModelCommands.switchClassified(
      models,
      agent,
      arg,
      value => rememberProjectSettings(List("classifiedModel" -> value), "classifiedModel"),
    ) match
      case Right(msg) =>
        transport.emit(IdeProtocol.success(msg))
        state.emitState()
      case Left(err) =>
        transport.emit(IdeProtocol.error(err))

  def saveProvider(save: IdeAction.SaveProvider): Unit =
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
          state.emitState()
        catch
          case NonFatal(e) =>
            transport.emit(
              IdeProtocol.error(s"Saved provider '$providerName' but reload failed: ${Debug.message(e)}")
            )
      case Left(err) =>
        transport.emit(IdeProtocol.error(err))

  def toggleProvider(name: String, enabled: Boolean): Unit =
    models.configuration.settings.providers.get(name) match
      case None => transport.emit(IdeProtocol.error(s"Unknown provider '$name'."))
      case Some(p) if p.enabled == enabled => state.emitState()
      case Some(_) =>
        val blocking = Option.when(!enabled)(SessionCore.modelsInUse(models, agent).find(_._1.provider == name)).flatten
        blocking match
          case Some((m, role)) =>
            transport.emit(IdeProtocol.error(s"${m.ref} is $role; switch to another model before disabling $name."))
            state.emitState()
          case None =>
            applyProviderEdit(
              ProviderEdits.setEnabled(name, enabled),
              s"$name turned ${if enabled then "on" else "off"}",
              emitOnError = true,
            )

  def shortlistProviderModels(name: String, mode: String, selectedIds: List[String]): Unit =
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

  def configureModel(cfg: IdeAction.ConfigureModel): Unit =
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
        state.emitState()
      case Left(err) =>
        transport.emit(IdeProtocol.error(err))
        if emitOnError then state.emitState()
