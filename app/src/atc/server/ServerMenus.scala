package atc.server

import atc.{Debug, FirstRun, Models, SessionCore, Setup}
import atc.agent.Agent
import atc.commands.{ConfigCommands, MemoryCommands, MenuUi, ModelCommands, SessionCommands, SkillCommands}
import atc.config.{ModelCatalog, ModelConfig, ModelSpec, ProviderConfig, ProviderEdits, ProviderPreset}
import atc.llm.ChatModel
import atc.memory.{MemoryStore, StoredMemory}
import atc.perms.{Policy, SessionGrant}
import atc.platform.PlatformPath
import atc.skills.{Skill, SkillManager, Skills}
import atc.ui.Format

import upickle.default.writeJs

import java.nio.file.{Files, Path}
import java.time.Instant
import java.util.Locale
import scala.annotation.tailrec
import scala.util.control.NonFatal

/** What the slash commands do for a terminal client when they are given no argument: menus to
  * choose from, or a printed list on a terminal that cannot draw them. What is chosen goes
  * through the same actions as a typed argument or a panel's message. */
private[server] final class ServerMenus(
  ui: MenuUi,
  cwd: Path,
  globalPath: Path,
  autoSaveFile: Path,
  models: Models,
  policy: Policy,
  agent: Agent,
  memoryStore: MemoryStore,
  onboarding: Onboarding,
  modelActions: ModelActions,
  loadAllSkills: () => List[Skill],
  actions: ServerMenus.Actions,
):
  // ── models ────────────────────────────────────────────────────────

  private def rows(catalog: ModelCatalog, all: List[ModelSpec], showModelId: Boolean = false): List[String] =
    ModelCommands.formatRows(all, agent.model.ref, agent.classifiedModel.map(_.ref), showModelId, catalog.unavailable)

  /** Pick a model from `catalog`, after the `none` row when there is one: `Some(None)`
    * when that was chosen. The menu opens on the model `inUse` (the `none` row when there
    * is none). Without a menu the list is printed instead, so the user can name one. */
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
        if !ui.menusAvailable then ui.println(listed.map("  " + _).mkString("\n"))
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

  /** Pick a value, then where to keep it; Back from the second returns to the first. */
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

  /** Where to keep `value`: the setting's first available scope when there is no menu to ask with. */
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

  // ── saved sessions ────────────────────────────────────────────────

  /** Choose a saved session, this directory's first; without menus, take this directory's. */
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
    val all = loadAllSkills()
    if all.isEmpty || !ui.menusAvailable then ui.println(SkillCommands.formatList(all, cwd))
    else
      ui.menuLoop("Skills", exitWhenEmpty = true): () =>
        val all = loadAllSkills()
        SkillCommands.formatMenuRows(all, all, maxDesc = 54, includeTags = true).zip(all).map: (row, skill) =>
          row -> (() => skillActions(skill.name, skill.source))

  private def skillActions(name: String, source: Skill.Source): Unit =
    SkillManager.findExact(loadAllSkills(), name, source).foreach: skill =>
      val title = s"/${skill.name} (${skill.source.label}) — ${Skills.displayLocation(skill, cwd)}"
      ui.chooseOrBack(title, List(if skill.enabled then "Disable" else "Enable", "Delete")) match
        case Some(0) => actions.setSkillEnabled(skill, !skill.enabled)
        case Some(_) =>
          if ui.chooseOrBack(SkillCommands.deleteQuestion(skill, cwd), List("Delete")).isDefined then
            actions.deleteSkill(skill)
        case None => ()

  /** `/skills enable|disable|delete` without a name. */
  def pickSkill(sub: String): Option[Skill] =
    val all = loadAllSkills()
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

  /** The provider list, back to it after each change until the user leaves it. A provider or
    * model in use cannot be turned off, so the session and the config never name one that is gone. */
  def providers(): Unit =
    if ui.menusAvailable then ui.menuLoop("Providers")(() => providerRows())
    else ui.println(providerRows().map("  " + _._1).mkString("\n"))

  /** A row per provider, followed by actions for the whole catalog. */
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
      "Refresh all models" -> (() => modelActions.refreshModels("")),
      "Add a provider" -> (() => addProvider(addable)),
    )

  /** The actions on one provider, until one of them is carried out (back to the
    * provider list, which shows the change) or the user goes back. An action
    * returns whether it was carried out. */
  @tailrec
  private def providerActions(name: String): Unit =
    models.configuration.settings.providers.get(name) match
      case None => ()
      case Some(p) =>
        val toggle = (if p.enabled then "Turn off" else "Turn on") ->
          (() => modelActions.toggleProvider(name, !p.enabled))
        // Dropping the entries removes every alias of the provider, so none of its models may be in use.
        val showAll = "Offer every model it lists (drop its model entries)" ->
          (() =>
            val files = SessionCore
              .providerEditFiles(models.configuration.layers, ProviderEdits.showAll(name), globalPath)
              .keys.toList.map(PlatformPath.display).sorted.mkString(" and ")
            val entriesLabel = Format.plural(p.models.size, "model entry", "model entries")
            val question = s"Remove $name's $entriesLabel (and their settings) from $files?"
            ui.chooseOrBack(question, List("Drop them")).isDefined &&
            modelActions.shortlistProviderModels(name, "all", Nil)
          )
        val signIn = "Sign in with ChatGPT" ->
          (() =>
            val signedIn = Setup.signIn(ui, again = true)
            if signedIn then modelActions.reloadModels()
            signedIn
          )
        val offered = List(toggle, "Select models" -> (() => chooseModels(name, p))) ++
          Option.when(models.catalog.refreshable.exists(_.provider == name))("Refresh models" ->
            (() =>
              modelActions.refreshModels(name)
              true
            )) ++
          Option.when(p.models.nonEmpty)(showAll) ++
          Option.when(p.api.flatMap(ProviderConfig.canonicalApi).contains("chatgpt"))(signIn)
        ui.chooseOrBack(name, offered.map(_._1)) match
          case Some(index) if !offered(index)._2() => providerActions(name)
          case _ => ()

  private def listModels(spec: ModelSpec): List[ModelSpec] =
    ChatModel.listModels(spec, models.configuration.hiddenEnvironmentVariables)

  /** Tick the models to offer. A provider without entries starts with only the
    * models in use ticked; ticking none keeps offering everything it lists.
    * Whether the choice was confirmed and kept. */
  private def chooseModels(name: String, p: ProviderConfig): Boolean =
    import ProviderEdits.Choice
    val listed = ModelCatalog.endpoint(name, p, models.configuration.keys).fold(Nil): spec =>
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
    val used = SessionCore.modelsInUse(models, agent).filter(_._1.provider == name)
    val labels = choices.map:
      case Choice.Configured(alias, m) =>
        val label = s"$alias  ${m.displayName.orElse(m.name).getOrElse("")}".trim
        val issue = models.catalog.modelUnavailable(name, m.name.getOrElse(alias))
        issue.fold(label)(reason => s"$label  [unavailable ($reason)]")
      case Choice.Listed(spec) => spec.displayName.fold(spec.modelId)(n => s"$n  (${spec.modelId})")
    val checked = choices.indices.filter: i =>
      choices(i) match
        case Choice.Configured(_, m) => m.enabled
        case c => used.exists((model, _) => c.matches(model))
    .toSet
    if choices.isEmpty then
      ui.error(s"$name has no models to choose from")
      false
    else
      ui.chooseMany(s"Models for $name", labels, checked).exists: ticked =>
        modelActions.shortlist(name, p, choices, ticked.map(choices))

  /** The presets not configured yet, then a server at an address the user gives. A custom
    * server's name may be neither a configured provider's nor a preset's, which stays addable. */
  private def addProvider(addable: List[ProviderPreset]): Unit =
    val labels = addable.map(_.label) ++ FirstRun.CustomServers.map(_.label)
    ui.chooseOrBack("Add a provider", labels).foreach: index =>
      val keys = models.configuration.keys
      val outcome = addable.lift(index) match
        case Some(preset) => FirstRun.provider(ui, preset, keys, listModels, Some(Setup.signIn))
        case None =>
          val taken = models.configuration.settings.providers.keySet ++ ProviderPreset.all.map(_.name)
          FirstRun.custom(ui, FirstRun.CustomServers(index - addable.size), taken, keys, listModels)
      outcome match
        case Some(ready) => saveProvider(ready)
        case None => ui.info("No provider added.")

  private def saveProvider(ready: FirstRun.Outcome.Ready): Unit =
    // The key is bound first, since the reload builds the new model with it; a failed
    // edit restores the key file (or deletes it if it did not exist before).
    val keyFile = onboarding.globalKeysPath
    val binding = for variable <- ready.provider.keyVariable; value <- ready.key yield variable -> value
    val edit = ProviderEdits.Edit(List("providers", ready.provider.name), Some(writeJs(ready.provider.config)))
    val saved = SessionCore.withBoundKey(
      keyFile,
      binding,
      onRestoreError = e => ui.error(s"Could not restore ${PlatformPath.display(keyFile)}: ${Debug.message(e)}"),
    ):
      models.lists.save(ready.endpoint, ready.models)
      if modelActions.applyProviderEdit(List(edit), s"${ready.provider.label} added", into = Some(globalPath)) then
        Right(())
      else Left("failed")
    if saved.isRight then modelActions.switchModel(ready.model.ref, "")

private[server] object ServerMenus:
  /** The command handlers a menu's choice runs. */
  trait Actions:
    def showConfig(): Unit
    def applySetting(setting: ConfigCommands.Setting, value: String, scope: String): Unit
    def revoke(grant: SessionGrant): Unit
    def setSkillEnabled(skill: Skill, enabled: Boolean): Unit
    def deleteSkill(skill: Skill): Unit
