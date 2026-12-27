package atc.server

import atc.{Debug, FirstRun, SessionCore}
import atc.commands.{ConfigCommands, MemoryCommands, MenuUi, ModelCommands, SessionCommands, SkillCommands}
import atc.config.{
  Config, ModelCatalog, ModelConfig, ModelPresets, ModelSpec, ProviderConfig, ProviderEdits, ProviderPreset
}
import atc.llm.ChatModel
import atc.memory.StoredMemory
import atc.perms.{PermissionRequest, SessionGrant}
import atc.platform.PlatformPath
import atc.skills.{Skill, SkillManager, Skills}
import atc.ui.Format

import upickle.default.writeJs

import java.nio.file.{Files, Path}
import java.time.Instant
import java.util.Locale
import scala.annotation.tailrec
import scala.util.control.NonFatal

/** Interactive menus for slash commands invoked without arguments on terminal clients, falling
  * back to printed lists when menus are unavailable. Selections dispatch through the same
  * server actions as explicit CLI arguments and editor panels. */
private[server] final class ServerMenus(
  ui: MenuUi,
  runtime: SessionCore.Runtime,
  autoSaveFile: Path,
  onboarding: Onboarding,
  modelActions: ModelActions,
  actions: ServerMenus.Actions,
):
  import onboarding.globalPath
  import runtime.{agent, cwd, memoryStore, models, policy, refreshSkills}

  // ── models ────────────────────────────────────────────────────────

  private def rows(catalog: ModelCatalog, all: List[ModelSpec], showModelId: Boolean = false): List[String] =
    ModelCommands.formatRows(all, agent.model.ref, agent.classifiedModel.map(_.ref), showModelId, catalog.unavailable)

  /** Pick a model from `catalog`, optionally preceded by a `none` row (`Some(None)` when chosen).
    * Opens on `inUse` (or `none` when absent). Prints the list when menus are unavailable. */
  private def pick(
    catalog: ModelCatalog,
    title: String,
    none: Option[String],
    inUse: Option[String],
    showModelId: Boolean,
  ): Option[Option[ModelSpec]] =
    val all = catalog.models
    val listed = rows(catalog, all, showModelId)
    val initial = inUse.map(ref => all.indexWhere(_.ref == ref)).filter(_ >= 0).fold(0)(_ + none.size)
    ui.chooseIndex(title, none.toList ++ listed, initial) match
      case Some(0) if none.isDefined => Some(None)
      case Some(index) => all.lift(index - none.size).map(Some(_))
      case None =>
        if !ui.menusAvailable && listed.nonEmpty then ui.println(listed.map("  " + _).mkString("\n"))
        None

  def model(): Unit =
    pick(models.catalog, "Choose the model", None, Some(agent.model.ref), showModelId = false).flatten match
      case Some(spec) => modelActions.switchModel(spec.ref, "")
      case None => ui.info(s"model: ${models.describe(agent.model)}")

  /** Choices always come from the granting layers (never project-redefined aliases or display names). */
  def classifiedModel(): Unit =
    val inUse = agent.classifiedModel
    val noneRow = "none  disable classifiedChat (do not send classified data to any model)" +
      (if inUse.isEmpty then "  [classified]" else "")
    pick(
      models.grantingCatalog,
      "Choose the classified model",
      Some(noneRow),
      inUse.map(_.ref),
      showModelId = true,
    ) match
      case Some(chosen) => modelActions.switchClassified(chosen.fold("none")(_.ref))
      case None => ui.info(s"classified model: ${inUse.map(models.describe).getOrElse("(none)")}")

  def effort(): Unit =
    val model = agent.model
    val choices = ModelCommands.effortChoices(model)
    if choices.isEmpty then ui.info(s"${model.ref} does not support reasoning effort")
    else
      val current = model.effort.getOrElse(ModelConfig.DefaultEffort)
      ui.chooseIndex(s"Reasoning effort for ${model.ref}", choices, choices.indexOf(current).max(0)) match
        case Some(index) => modelActions.switchEffort(choices(index), "")
        case None => ui.info(s"effort: $current (${choices.mkString(" | ")})")

  // ── settings ──────────────────────────────────────────────────────

  def settings(): Unit = if !ui.menusAvailable then actions.showConfig()
  else
    import ConfigCommands.Setting
    ui.menuLoop("Settings"): () =>
      val current = models.configuration.settings
      val keyWidth = Setting.values.map(_.key.length).max
      val valueWidth = Setting.values.map(_.current(current).length).max
      Setting.values.toList.map: s =>
        s"${s.key.padTo(keyWidth, ' ')}  ${s.current(current).padTo(valueWidth, ' ')}  ${s.help}" -> (() => setting(s))

  /** Pick a value and then a config scope; selecting Back on the scope step returns to the value list. */
  @tailrec
  def setting(setting: ConfigCommands.Setting): Unit =
    val current = setting.current(models.configuration.settings)
    if !ui.menusAvailable then ui.info(s"${setting.key}: $current (${setting.choices.mkString(" | ")})")
    else
      val rows = setting.choices.map(c => if c == current then s"$c  (current)" else c)
      val initial = setting.choices.indexOf(current).max(0)
      ui.chooseOrBack(s"${setting.key}: ${setting.help}", rows, initial).map(setting.choices) match
        case None => ()
        case Some(value) =>
          settingScope(setting, value) match
            case Some(scope) => actions.applySetting(setting, value, scope)
            case None => this.setting(setting)

  /** Prompt for the scope where `value` should be saved, or return the first available scope without menus. */
  def settingScope(setting: ConfigCommands.Setting, value: String): Option[String] =
    val scopes = setting.scopes(models.configuration, cwd, globalPath)
    if !ui.menusAvailable then scopes.headOption.map(_.name)
    else ui.chooseOrBack(s"Keep ${setting.key} = $value", scopes.map(_.label)).map(scopes(_).name)

  // ── session grants ────────────────────────────────────────────────

  def revokeGrant(): Unit =
    val grants = policy.sessionGrants
    if grants.isEmpty then ui.info("No session grants.")
    else if !ui.menusAvailable then
      val listed = grants.zipWithIndex.map((grant, index) => s"  ${index + 1}. ${grant.describe}")
      ui.println(("Session grants (use /perms revoke <number|all>):" :: listed).mkString("\n"))
    else ui.chooseIndex("Revoke a session grant", grants.map(_.describe)).flatMap(grants.lift).foreach(actions.revoke)

  def grantRejected(): Unit =
    val rejected = policy.rejected
    if rejected.isEmpty then ui.info("No auto-rejected requests.")
    else if !ui.menusAvailable then
      val listed = rejected.zipWithIndex.map((entry, index) => s"  ${index + 1}. ${entry._2}")
      ui.println(("Auto-rejected requests (/perms grant <number|all>):" :: listed).mkString("\n"))
    else
      ui.chooseIndex("Allow an auto-rejected request for the session", rejected.map(_._2))
        .flatMap(rejected.lift)
        .foreach((request, what) => actions.grant(request, what))

  // ── saved sessions ────────────────────────────────────────────────

  /** Pick a saved session (this directory's first), or return this directory's auto-save without menus. */
  def savedSession(): Option[Path] =
    if !ui.menusAvailable then
      if Files.exists(autoSaveFile) then Some(autoSaveFile)
      else
        ui.info("No saved session for this directory.")
        None
    else
      val ordered = SessionCommands.listOrdered(autoSaveFile)
      if ordered.isEmpty then
        ui.info("No saved sessions found.")
        None
      else
        val now = Instant.now().nn
        val labels = ordered.map((summary, isHere) => SessionCommands.formatEntry(summary, isHere, now))
        ui.chooseIndex("Resume a saved session", labels).flatMap(ordered.lift).map(_._1.path)

  // ── skills ────────────────────────────────────────────────────────

  def skills(): Unit =
    val all = refreshSkills()
    if all.isEmpty then ui.info(SkillCommands.EmptyMessage)
    else if !ui.menusAvailable then ui.println(SkillCommands.formatList(all, cwd))
    else
      ui.menuLoop("Skills", exitWhenEmpty = true): () =>
        val all = refreshSkills()
        SkillCommands.formatMenuRows(all, all, maxDesc = 54, includeTags = true).zip(all).map: (row, skill) =>
          row -> (() => skillActions(skill.name, skill.source))

  private def skillActions(name: String, source: Skill.Source): Unit =
    SkillManager.findExact(refreshSkills(), name, source).foreach: skill =>
      val title = s"/${skill.name} (${skill.source.label}) — ${Skills.displayLocation(skill, cwd)}"
      ui.chooseOrBack(title, List(if skill.enabled then "Disable" else "Enable", "Delete")) match
        case Some(0) => actions.setSkillEnabled(skill, !skill.enabled)
        case Some(_) =>
          if ui.chooseOrBack(SkillCommands.deleteQuestion(skill, cwd), List("Delete")).isDefined then
            actions.deleteSkill(skill)
        case None => ()

  /** `/skills enable|disable|delete` without a name. */
  def pickSkill(sub: String): Option[Skill] =
    val all = refreshSkills()
    val (candidates, title, none) = sub.toLowerCase(Locale.ROOT) match
      case "enable" => (all.filterNot(_.enabled), "Enable a skill", "All discovered skills are already enabled.")
      case "disable" => (all.filter(_.enabled), "Disable a skill", "All discovered skills are already disabled.")
      case _ => (all, "Delete a skill", SkillCommands.EmptyMessage)
    if candidates.isEmpty then
      ui.info(if all.isEmpty then SkillCommands.EmptyMessage else none)
      None
    else if !ui.menusAvailable then
      ui.println(SkillCommands.formatList(candidates, cwd))
      None
    else
      val rows = SkillCommands.formatMenuRows(candidates, all, maxDesc = 50, includeTags = false)
      ui.chooseOrBack(title, rows).flatMap(candidates.lift)

  // ── memories ──────────────────────────────────────────────────────

  def memories(): Unit =
    val all = memoryStore.allForUser()
    if all.isEmpty then ui.info(MemoryCommands.EmptyMessage)
    else if !ui.menusAvailable then ui.println(MemoryCommands.formatList(all, policy))
    else
      ui.menuLoop("Memories", exitWhenEmpty = true): () =>
        val all = memoryStore.allForUser()
        MemoryCommands.formatMenuRows(all, policy).zip(all).map((row, entry) => row -> (() => memoryActions(entry.key)))

  private def memoryActions(key: String): Unit =
    memoryStore.get(key).foreach: entry =>
      val badge = if MemoryCommands.isEffectivelyClassified(entry, policy) then " [classified]" else ""
      ui.chooseOrBack(s"${entry.key}$badge", List("Show content", "Delete")) match
        case Some(0) => ui.println(MemoryCommands.formatEntry(entry, policy))
        case Some(_) =>
          if ui.chooseOrBack(s"Delete memory '${entry.key}'?", List("Delete")).isDefined then
            val (deleted, msg) = MemoryCommands.delete(memoryStore, entry.key)
            if deleted then ui.success(msg)
        case None => ()

  /** `/memory show` and `/memory delete` without a key. */
  def pickMemory(title: String): Option[StoredMemory] =
    val all = memoryStore.allForUser()
    if all.isEmpty then
      ui.info(MemoryCommands.EmptyMessage)
      None
    else if !ui.menusAvailable then
      ui.println(MemoryCommands.formatList(all, policy))
      None
    else ui.chooseOrBack(title, MemoryCommands.formatMenuRows(all, policy)).flatMap(all.lift)

  // ── providers ─────────────────────────────────────────────────────

  /** Repeating provider menu; active providers and models cannot be disabled while in use. */
  def providers(): Unit =
    if ui.menusAvailable then ui.menuLoop("Providers")(() => providerRows())
    else ui.println(providerRows().map("  " + _._1).mkString("\n"))

  /** One row per configured provider, followed by catalog-wide actions. */
  private def providerRows(): List[(String, () => Unit)] =
    val settings = models.configuration.settings
    val names = settings.providers.keys.toList.sorted
    val width = names.map(_.length).maxOption.getOrElse(0)
    val endpoints = names.flatMap: name =>
      val p = settings.providers(name)
      if p.models.isEmpty then None else ModelCatalog.endpoint(name, p, models.configuration.keys)
    val storedByProvider = if endpoints.isEmpty then Map.empty else models.lists.load(endpoints)
    val configured = names.map: name =>
      val p = settings.providers(name)
      val offered =
        if p.models.isEmpty then "offers every model it lists"
        else ProviderEdits.offered(p, storedByProvider.getOrElse(name, Nil))
      val status =
        if !p.enabled then "off"
        else models.catalog.providerUnavailable(name).fold("on ")(reason => s"unavailable ($reason)")
      s"${name.padTo(width, ' ')}  $status  $offered" -> (() => providerActions(name))
    val addable = ProviderPreset.all.filterNot(p => settings.providers.contains(p.name))
    configured ++ List(
      "Refresh all models" -> (() => modelActions.refreshModels("", waitForResult = true)),
      "Add a provider" -> (() => addProvider(addable)),
    )

  /** Actions submenu for one provider; stays open until an action succeeds or the user goes back. */
  @tailrec
  private def providerActions(name: String): Unit =
    models.configuration.settings.providers.get(name) match
      case None => ()
      case Some(p) =>
        val toggle = (if p.enabled then "Turn off" else "Turn on") ->
          (() => modelActions.toggleProvider(name, !p.enabled))
        val api = p.api.flatMap(ProviderConfig.canonicalApi)
        // Dropping the entries removes every alias of the provider, so none of its models may be in use.
        val showAll = "Offer every model it lists (drop its model entries)" ->
          (() =>
            !refusedInUse(name, "dropping model entries") && {
              val files = filesOf(ProviderEdits.showAll(name))
              val question = s"Remove $name's ${entriesLabel(p)} (and their settings) from $files?"
              ui.chooseOrBack(question, List("Drop them")).isDefined &&
              modelActions.shortlistProviderModels(name, "all", Nil)
            }
          )
        val setKey = (if models.configuration.keys.apiKey(p).isDefined then "Replace" else "Set") + " API key" +
          p.keyVariable.fold("")(v => s" ($v)")
        val reconfigure = List(
          setKey -> (() => changeKey(name)),
          s"Change base URL (${p.url.getOrElse("provider default")})" -> (() => changeUrl(name, p)),
        )
        val signIn = "Sign in with ChatGPT" ->
          (() =>
            val signedIn = onboarding.signIn(ui, again = true)
            if signedIn then
              modelActions.reloadModels()
              modelActions.notifyStateChanged()
            signedIn
          )
        val offered = List(toggle, "Select models" -> (() => chooseModels(name, p))) ++
          Option.when(canRefresh(name))("Refresh models" ->
            (() =>
              modelActions.refreshModels(name, waitForResult = true)
              true
            )) ++
          Option.when(p.models.nonEmpty)(showAll) ++
          Option.when(api.contains("chatgpt"))(signIn) ++
          (if api.exists(ProviderConfig.KeyApis.contains) then reconfigure else Nil) :+
          ("Remove this provider" -> (() => removeProvider(name, p)))
        ui.chooseOrBack(name, offered.map(_._1)) match
          case Some(index) if !offered(index)._2() => providerActions(name)
          case _ => ()

  private def canRefresh(name: String): Boolean = models.catalog.refreshable.exists(_.provider == name)

  private def entriesLabel(p: ProviderConfig): String =
    Format.plural(p.models.size, "model entry", "model entries")

  /** Report a model of `provider` in use, which must be switched away from before `doing`. */
  private def refusedInUse(provider: String, doing: String): Boolean =
    val used = modelActions.usedModel(provider)
    used.foreach((m, role) => ui.error(s"${m.ref} is $role; switch to another model before $doing."))
    used.isDefined

  /** The config files `edits` would change, for a confirmation. */
  private def filesOf(edits: List[ProviderEdits.Edit]): String =
    onboarding.editedFiles(models.configuration, edits).mkString(" and ")

  private def removeProvider(name: String, p: ProviderConfig): Boolean =
    !refusedInUse(name, s"removing $name") && {
      val files = filesOf(ProviderEdits.remove(name))
      val what = if p.models.isEmpty then name else s"$name and its ${entriesLabel(p)}"
      val kept = p.keyVariable.filter(models.configuration.keys.names.contains)
        .fold("")(v => s" Its key stays in ${Config.KeysFile} as $v.")
      ui.chooseOrBack(s"Remove $what from $files?$kept", List("Remove")).isDefined &&
      modelActions.removeProvider(name)
    }

  private def changeKey(name: String): Boolean =
    ProviderPreset.all.find(_.name == name).flatMap(_.keyUrl).foreach(url => ui.info(s"Create a key at $url"))
    val keyFile = PlatformPath.display(onboarding.globalKeysPath)
    ui.askSecret(s"New API key for $name (saved in $keyFile, readable only by you)")
      .exists(key => reconfigure(name, key = key))

  /** Ask for another base URL, and for a new key when it names a different server. */
  private def changeUrl(name: String, p: ProviderConfig): Boolean =
    ui.askText(s"New base URL for $name (now ${p.url.getOrElse("the provider's default")})").exists: typed =>
      ProviderEdits.validateHttpUrl(typed) match
        case Left(err) =>
          ui.error(err)
          false
        // Custom headers may hold credentials too: saving refuses to move those, whatever the key.
        case Right(url) if p.headers.isEmpty && ProviderChanges.needsNewKey(p, url) =>
          ui.askSecret(s"API key for $url (the stored key belongs to the previous server)")
            .exists(key => reconfigure(name, url = url, key = key))
        case Right(url) => reconfigure(name, url = url)

  /** Save a new key or URL, then fetch the model list to show whether the server accepts it. */
  private def reconfigure(name: String, url: String = "", key: String = ""): Boolean =
    val saved = modelActions.saveProvider(ServerAction.SaveProvider(name = name, url = url, apiKey = key))
    if saved && canRefresh(name) then modelActions.refreshModels(name, waitForResult = true)
    saved

  private def listModels(spec: ModelSpec): List[ModelSpec] =
    ChatModel.listModels(spec, models.configuration.hiddenEnvironmentVariables)

  /** Multi-select picker for a provider's models. Returns true if changes were saved. */
  private def chooseModels(name: String, p: ProviderConfig): Boolean =
    import ProviderEdits.Choice
    var probed = false
    val listed = ModelCatalog.endpoint(name, p, models.configuration.keys).fold(Nil): spec =>
      probed = true
      ui.info(s"Fetching models from $name...")
      try
        val fetched = listModels(spec)
        models.lists.save(spec, fetched)
        models.catalog.recordListing(name, Some(fetched))
        fetched
      catch
        case NonFatal(e) =>
          models.catalog.recordListing(name, None)
          ui.error(s"Could not list models from $name; showing its configured ones (${Debug.message(e)})")
          Nil
    val choices = ProviderEdits.choices(p, listed)
    val presets = ModelPresets.load(globalPath.getParent.nn)
    val used = SessionCore.modelsInUse(models, agent).filter(_._1.provider == name)
    val labels = choices.map:
      case Choice.Configured(alias, m) =>
        val label = s"$alias  ${m.displayName.orElse(m.name).getOrElse("")}".trim
        val issue = models.catalog.modelUnavailable(name, m.name.getOrElse(alias))
        issue.fold(label)(reason => s"$label  [unavailable ($reason)]")
      case Choice.Listed(spec) => presets(spec).displayName.fold(spec.modelId)(n => s"$n  (${spec.modelId})")
    val checked = choices.indices.filter: i =>
      choices(i) match
        case Choice.Configured(_, m) => m.enabled
        case c => used.exists((model, _) => c.matches(model))
    .toSet
    if choices.isEmpty then
      if probed then modelActions.notifyStateChanged(bumpLists = true)
      ui.error(s"$name has no models to choose from")
      false
    else
      val saved = ui.chooseMany(s"Models for $name", labels, checked).exists: ticked =>
        modelActions.shortlist(name, p, choices, ticked.map(choices))
      if !saved && probed then modelActions.notifyStateChanged(bumpLists = true)
      saved

  /** Offer unconfigured presets followed by custom server types. Custom names cannot collide
    * with existing providers or built-in presets. */
  private def addProvider(addable: List[ProviderPreset]): Unit =
    val labels = addable.map(_.label) ++ FirstRun.CustomServers.map(_.label)
    ui.chooseOrBack("Add a provider", labels).foreach: index =>
      val keys = models.configuration.keys
      val outcome = addable.lift(index) match
        case Some(preset) => FirstRun.provider(ui, preset, keys, listModels, Some(onboarding.signIn))
        case None =>
          val taken = models.configuration.settings.providers.keySet ++ ProviderPreset.all.map(_.name)
          FirstRun.custom(ui, FirstRun.CustomServers(index - addable.size), taken, keys, listModels)
      outcome match
        case Some(ready) => saveProvider(ready)
        case None => ui.info("No provider added.")

  private def saveProvider(ready: FirstRun.Outcome.Ready): Unit =
    // Bind the key first so reload constructs the new model with it; any failure rolls back
    // the key file (or deletes it if it did not exist before).
    val keyFile = onboarding.globalKeysPath
    val binding = for variable <- ready.provider.keyVariable; value <- ready.key yield variable -> value
    val globalMissing = !Files.isRegularFile(globalPath)
    val saved = SessionCore.withBoundKey(
      keyFile,
      binding,
      onRestoreError = e => ui.error(s"Could not restore ${PlatformPath.display(keyFile)}: ${Debug.message(e)}"),
    ):
      models.lists.save(ready.endpoint, ready.models)
      if globalMissing then
        try
          Config.writeGlobalConfig(globalPath, List(ready.provider))
          modelActions.reloadModels()
          ui.success(s"${ready.provider.label} added (saved to ${PlatformPath.display(globalPath)})")
          modelActions.notifyStateChanged()
          Right(())
        catch
          case NonFatal(e) =>
            ui.error(s"Nothing changed: ${Debug.message(e)}")
            Left("failed")
      else
        val edit = ProviderEdits.Edit(List("providers", ready.provider.name), Some(writeJs(ready.provider.config)))
        if modelActions.applyProviderEdit(List(edit), s"${ready.provider.label} added", into = Some(globalPath)) then
          Right(())
        else Left("failed")
    if saved.isRight then modelActions.switchModel(ready.model.ref, "")

private[server] object ServerMenus:
  /** Command callbacks invoked by menu selections. */
  trait Actions:
    def showConfig(): Unit
    def applySetting(setting: ConfigCommands.Setting, value: String, scope: String): Unit
    def revoke(grant: SessionGrant): Unit
    def grant(request: PermissionRequest, what: String): Unit
    def setSkillEnabled(skill: Skill, enabled: Boolean): Unit
    def deleteSkill(skill: Skill): Unit
