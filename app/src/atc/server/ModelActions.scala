package atc.server

import atc.protocol.{ModelRefreshInfo, ServerEvent}
import atc.{Debug, SessionCore}
import atc.commands.{ConfigCommands, ModelCommands, SessionCommands}
import atc.config.{Config, ConfigEdits, ModelCatalog, ModelConfig, ModelSpec, ObjectText, ProviderConfig, ProviderEdits}
import atc.server.ProviderChanges.{modelEdit, trimmedOption}
import atc.platform.PlatformPath
import atc.ui.Format

import java.nio.file.Path
import java.util.Locale
import java.util.concurrent.{TimeUnit, TimeoutException}
import scala.util.Try
import scala.util.control.NonFatal

/** Model, mode, reasoning-effort, catalog-refresh, and in-session provider configuration
  * actions executed on behalf of [[ServerSession]]. */
private[server] final class ModelActions(
  runtime: SessionCore.Runtime,
  transport: ServerTransport,
  onboarding: Onboarding,
  state: StatePublisher,
):
  import onboarding.globalPath
  import runtime.{agent, cwd, globalDir, models, predictor}

  def reloadModels(): Unit =
    SessionCore.reloadModels(models, agent)
    runtime.refreshSkills()
    state.refreshCatalogsAsync()

  /** Emit a fresh state snapshot, optionally bumping the cached catalog list version first. */
  def notifyStateChanged(bumpLists: Boolean = false): Unit =
    if bumpLists then state.bumpListVersion()
    state.emitState()

  /** Run discovery off the session loop, or wait up to [[ModelCatalog.ListWait]] for terminal
    * clients so `/providers` menus and `/providers refresh` show fresh results immediately. */
  def refreshModels(name: String, waitForResult: Boolean = false): Unit =
    def failed(reason: String): Unit =
      state.setModelRefresh(Some(ModelRefreshInfo(running = false, reason, warning = true)))
      transport.emit(ServerEvent.Warn(reason))
      state.emitState()

    val catalog = models.catalog
    if state.modelRefreshStatus.exists(_.running) then
      transport.emit(ServerEvent.Info("Model refresh already in progress."))
    else
      catalog.refetch(name) match
        case Left(reason) => failed(reason)
        case Right(pending) =>
          def finishAsync(): Unit =
            val _ = pending.thenAccept(result => transport.offerAction(ServerAction.ModelsRefreshed(catalog, result)))

          val message = if name.isEmpty then "Refreshing all provider models…" else s"Refreshing models for $name…"
          state.setModelRefresh(Some(ModelRefreshInfo(running = true, message, warning = false)))
          if waitForResult then transport.emit(ServerEvent.Info(message))
          state.emitState()
          if waitForResult then
            try
              val result = pending.get(ModelCatalog.ListWait.toMillis, TimeUnit.MILLISECONDS).nn
              finishModelRefresh(catalog, result)
            catch
              case _: TimeoutException =>
                transport.emit(ServerEvent.Info("Some model lists are still refreshing in the background."))
                finishAsync()
              case _: InterruptedException => finishAsync()
              case NonFatal(e) => failed(Debug.message(e))
          else finishAsync()

  def finishModelRefresh(catalog: ModelCatalog, result: ModelCatalog.RefreshResult): Unit =
    val status =
      if models.catalog ne catalog then
        ModelRefreshInfo(false, "Providers changed during refresh. Refresh again.", true)
      else
        SessionCore.applyModelRefresh(models, agent, result)
        ModelRefreshInfo(false, result.message, result.failed.nonEmpty)
    state.setModelRefresh(Some(status))
    state.bumpListVersion()
    transport.emit(if status.warning then ServerEvent.Warn(status.message) else ServerEvent.Success(status.message))
    state.emitState()

  def switchMode(arg: String): Unit =
    SessionCommands.switchMode(runtime, arg) match
      case SessionCommands.ModeResult.Invalid(err) => transport.emit(ServerEvent.Error(err))
      case SessionCommands.ModeResult.Unchanged(msg) => transport.emit(ServerEvent.Info(msg))
      case SessionCommands.ModeResult.Changed(_, msg) =>
        transport.emit(ServerEvent.Success(msg))
        state.emitState()
      case SessionCommands.ModeResult.Failed => ()

  def switchModel(arg: String, scope: String): Unit =
    try
      val spec = models.catalog.find(arg)
      val target = saveTarget(scope)
      val model = ModelCommands.applyModel(models, agent, spec, target.rememberLast)
      predictor.start()
      val saved = saveModelSettings(
        List("model" -> Some(ujson.Str(models.catalog.label(spec))), "effort" -> None),
        "model",
        target,
      )
      transport.emit(ServerEvent.Success(s"model -> ${models.describe(model)}$saved"))
      state.emitState()
    catch case e: IllegalArgumentException => transport.emit(ServerEvent.Error(Debug.message(e)))

  def switchEffort(arg: String, scope: String): Unit =
    val model = agent.model
    if ModelCommands.effortChoices(model).isEmpty then
      transport.emit(ServerEvent.Info(s"${model.ref} does not support reasoning effort"))
    else
      ModelCommands.applyEffort(model, arg) match
        case Left(err) => transport.emit(ServerEvent.Error(err))
        case Right(level) =>
          val saved = saveModelSettings(List("effort" -> Some(ujson.Str(level))), "effort", saveTarget(scope))
          transport.emit(ServerEvent.Success(s"effort -> $level$saved"))
          state.emitState()

  def switchClassified(arg: String): Unit =
    ModelCommands.switchClassified(
      models,
      agent,
      arg,
      value => saveModelSettings(List("classifiedModel" -> value), "classifiedModel"),
    ) match
      case Right(msg) =>
        transport.emit(ServerEvent.Success(msg))
        state.emitState()
      case Left(err) =>
        transport.emit(ServerEvent.Error(err))

  /** Add or reconfigure a provider. Returns true once it is saved and reloaded. */
  def saveProvider(save: ServerAction.SaveProvider): Boolean =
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
          transport.emit(ServerEvent.ProviderSaved(providerName, createdGlobal, modelRefOpt))
          transport.emit(ServerEvent.Success(s"Saved provider '$providerName'."))
          // The key goes to the global key file, and a project's key file is read before it.
          val keys = models.configuration.keys
          val effective = models.configuration.settings.providers.get(providerName).flatMap(keys.apiKey)
          if save.apiKey.trimmedOption.exists(typed => effective.exists(_ != typed)) then
            transport.emit(
              ServerEvent.Warn(
                s"This project's ${Config.KeysFile} sets another key for $providerName, which is used here."
              )
            )
          state.emitState()
          true
        catch
          case NonFatal(e) =>
            transport.emit(
              ServerEvent.Error(s"Saved provider '$providerName' but reload failed: ${Debug.message(e)}")
            )
            false
      case Left(err) =>
        transport.emit(ServerEvent.Error(err))
        false

  /** Model belonging to `provider` currently referenced by the session or config, with its role. */
  def usedModel(provider: String): Option[(ModelSpec, String)] =
    SessionCore.modelsInUse(models, agent).find(_._1.provider == provider)

  /** Enable or disable a provider. Returns true if it is now in the requested state. */
  def toggleProvider(name: String, enabled: Boolean): Boolean =
    models.configuration.settings.providers.get(name) match
      case None =>
        transport.emit(ServerEvent.Error(s"Unknown provider '$name'."))
        false
      case Some(p) if p.enabled == enabled =>
        state.emitState()
        true
      case Some(_) =>
        Option.unless(enabled)(usedModel(name)).flatten match
          case Some((m, role)) =>
            transport.emit(ServerEvent.Error(s"${m.ref} is $role; switch to another model before disabling $name."))
            state.emitState()
            false
          case None =>
            applyProviderEdit(
              ProviderEdits.setEnabled(name, enabled),
              s"$name turned ${if enabled then "on" else "off"}",
              emitOnError = true,
            )

  /** Delete a provider from every config file naming it. Its key stays bound, since another
    * provider may share it. Returns true if it was removed. */
  def removeProvider(name: String): Boolean =
    if !models.configuration.settings.providers.contains(name) then
      transport.emit(ServerEvent.Error(s"Unknown provider '$name'."))
      false
    else
      usedModel(name) match
        case Some((m, role)) =>
          transport.emit(ServerEvent.Error(s"${m.ref} is $role; switch to another model before removing $name."))
          false
        case None => applyProviderEdit(ProviderEdits.remove(name), s"$name removed")

  /** Restrict a provider to `selectedIds`, or drop its model entries (`mode == "all"`) to offer
    * every listed model. Returns true if the change succeeded. */
  def shortlistProviderModels(name: String, mode: String, selectedIds: List[String]): Boolean =
    models.configuration.settings.providers.get(name) match
      case None =>
        transport.emit(ServerEvent.Error(s"Unknown provider '$name'."))
        false
      case Some(p) =>
        if mode.equalsIgnoreCase("all") then
          usedModel(name) match
            case Some((m, role)) =>
              transport.emit(
                ServerEvent.Error(s"${m.ref} is $role; switch to another model before dropping model entries.")
              )
              false
            case None => applyProviderEdit(ProviderEdits.showAll(name), s"$name now offers all listed models")
        else
          val stored = ModelCatalog.endpoint(name, p, models.configuration.keys)
            .flatMap(models.lists.load).getOrElse(Nil)
          val choices = ProviderEdits.choices(p, stored)
          val selectedSet = selectedIds.toSet
          shortlist(name, p, choices, choices.filter(c => selectedSet.contains(c.id)).toSet)

  /** Restrict a provider to `chosen` entries unless doing so would disable an active model. */
  def shortlist(
    name: String,
    provider: ProviderConfig,
    choices: List[ProviderEdits.Choice],
    chosen: Set[ProviderEdits.Choice],
  ): Boolean =
    val used = SessionCore.modelsInUse(models, agent).filter(_._1.provider == name)
    used.find((m, _) => !chosen.exists(_.matches(m))) match
      case Some((m, role)) =>
        transport.emit(ServerEvent.Error(s"${m.ref} is $role; switch to another model before turning it off."))
        false
      case None =>
        val edits = ProviderEdits.shortlist(name, provider, choices, chosen)
        if edits.isEmpty then
          transport.emit(ServerEvent.Info("No change."))
          true
        else applyProviderEdit(edits, s"$name: ${Format.plural(chosen.size, "model")} enabled")

  def configureModel(cfg: ServerAction.ConfigureModel): Unit =
    val providerName = cfg.provider.trim
    val alias = cfg.alias.trim
    if alias.isEmpty || alias.contains('/') || alias.exists(_.isControl) then
      transport.emit(ServerEvent.Error("Model alias must be non-empty and cannot contain '/' or control characters."))
    else
      models.configuration.settings.providers.get(providerName) match
        case None => transport.emit(ServerEvent.Error(s"Unknown provider '$providerName'."))
        case Some(p) =>
          val blocking = Option.when(cfg.enabled.contains(false))(
            SessionCore.modelsInUse(models, agent).find((m, _) => m.provider == providerName && m.alias == alias)
          ).flatten
          blocking match
            case Some((m, role)) =>
              transport.emit(ServerEvent.Error(s"${m.ref} is $role; switch to another model before disabling it."))
            case None =>
              cfg.modelEdit(p.models.get(alias)) match
                case Right(edit) => applyProviderEdit(List(edit), s"Saved model $providerName/$alias")
                case Left(err) => transport.emit(ServerEvent.Error(err))

  /** The config edit and last-model must agree on whether this selection persists. */
  private enum SaveTarget:
    case Session, MissingProject, Default
    case File(path: Path)

    def rememberLast: Boolean = this match
      case Session | MissingProject => false
      case Default | File(_) => true

  private def saveTarget(scope: String): SaveTarget =
    scope.trim.toLowerCase(Locale.ROOT) match
      case "session" => SaveTarget.Session
      case "global" => SaveTarget.File(globalPath)
      case requested =>
        ConfigCommands.projectSettingsPath(models.configuration, cwd, globalPath) match
          case Some(path) => SaveTarget.File(path)
          case None if requested == "project" => SaveTarget.MissingProject
          case None => SaveTarget.Default // Bare /model still remembers the last selection.

  private def saveModelSettings(
    updates: List[(String, Option[ujson.Value])],
    reportKey: String,
    target: SaveTarget = saveTarget(""),
  ): String =
    def write(path: Path): Unit =
      Config.editFile(path): text =>
        updates.foldLeft(text):
          case (current, (key, Some(v))) =>
            ObjectText.withTopLevel(current, key, v, after = List("model"), where = path.toString)
          case (current, (key, None)) =>
            ObjectText.withMember(current, List(key), None, path.toString)

    def save(path: Path): String =
      try
        ConfigEdits.editConfigs(cwd, globalDir, List(path))(write(path)):
          reloadModels()
          ConfigEdits.saved(models.configuration, cwd, reportKey, path)
      catch
        case NonFatal(e) =>
          val where = ConfigEdits.display(cwd, path)
          transport.emit(ServerEvent.Error(s"could not save the choice to $where: ${Debug.message(e)}"))
          ""

    target match
      case SaveTarget.Session => " (this session only)"
      case SaveTarget.File(path) => save(path)
      case SaveTarget.MissingProject =>
        transport.emit(ServerEvent.Warn("No project .atc/config.json exists here; applied for this session only."))
        " (this session only)"
      case SaveTarget.Default => ""

  /** Write `edits` to their owning config files (or `into`) and reload models; returns true on success. */
  def applyProviderEdit(
    edits: List[ProviderEdits.Edit],
    done: String,
    emitOnError: Boolean = false,
    into: Option[Path] = None,
  ): Boolean =
    onboarding.applyProviderEdits(models.configuration, edits, into) match
      case Right(paths) =>
        reloadModels()
        val shown = paths.map(PlatformPath.display).sorted.mkString(", ")
        transport.emit(ServerEvent.Success(s"$done (saved to $shown)"))
        state.emitState()
        true
      case Left(err) =>
        transport.emit(ServerEvent.Error(err))
        if emitOnError then state.emitState()
        false
