package atc.commands

import atc.{App, Debug, FirstRun, SessionCore, Setup}
import atc.config.{Config, ModelCatalog, ModelSpec, ProviderConfig, ProviderEdits, ProviderPreset}
import atc.llm.ChatModel
import atc.platform.PlatformPath
import atc.ui.Format

import upickle.default.writeJs

import java.nio.file.Path
import java.util.concurrent.{TimeUnit, TimeoutException}
import scala.annotation.tailrec
import scala.util.control.NonFatal

/** `/providers`: the provider list, back to it after each change until the
  * user leaves it. A provider or model in use cannot be turned off, so the
  * session and the config never name one that is gone. */
final class ProvidersMenu(app: App, modelCommands: ModelCommands):
  import app.{agent, models, tui}

  def run(arg: String): Unit =
    if arg.nonEmpty then
      val (sub, name) = SlashCommand.splitFirst(arg)
      if sub.equalsIgnoreCase("refresh") then refresh(name)
      else tui.error(s"Usage: ${SlashCommand.Providers.usage}")
    else if tui.menusAvailable then tui.menuLoop("Providers")(() => entries())
    else entries().foreach((row, _) => tui.println("  " + row))

  private def refresh(name: String): Unit =
    models.catalog.refetch(name) match
      case Left(reason) => tui.warn(reason)
      case Right(pending) =>
        tui.info(if name.isEmpty then "Refreshing all provider models…" else s"Refreshing models for $name…")
        try
          val result = pending.get(ModelCatalog.ListWait.toMillis, TimeUnit.MILLISECONDS).nn
          SessionCore.applyModelRefresh(models, agent, result)
          app.updateStatus()
          if result.failed.isEmpty then tui.success(result.message) else tui.warn(result.message)
        catch
          case _: TimeoutException => tui.info("Some model lists are still refreshing in the background.")

  /** A row per provider, followed by actions for the whole catalog. */
  private def entries(): List[(String, () => Unit)] =
    val settings = models.configuration.settings
    val names = settings.providers.keys.toList.sorted
    val width = names.map(_.length).maxOption.getOrElse(0)
    val endpoints = names.flatMap: name =>
      val p = settings.providers(name)
      if p.models.isEmpty then None else ModelCatalog.endpoint(name, p, models.configuration.keys)
    val storedByProvider = if endpoints.isEmpty then Map.empty else models.lists.load(endpoints)
    val providers = names.map: name =>
      val p = settings.providers(name)
      val offered =
        if p.models.isEmpty then "offers every model it lists"
        else ProviderEdits.offered(p, storedByProvider.getOrElse(name, Nil))
      val status =
        if !p.enabled then "off"
        else models.catalog.providerUnavailable(name).fold("on ")(reason => s"unavailable ($reason)")
      s"${name.padTo(width, ' ')}  $status  $offered" -> (() => actions(name))
    val addable = ProviderPreset.all.filterNot(p => settings.providers.contains(p.name))
    providers ++ List("Refresh all models" -> (() => refresh("")), "Add a provider" -> (() => add(addable)))

  /** The actions on one provider, until one of them is carried out (back to the
    * provider list, which shows the change) or the user goes back. An action
    * returns whether it was carried out. */
  @tailrec
  private def actions(name: String): Unit =
    models.configuration.settings.providers.get(name) match
      case None => ()
      case Some(p) =>
        /** Whether no model of this provider is in use; says which one is when one is. */
        def unused(): Boolean =
          modelCommands.inUse.find(_._1.provider == name) match
            case Some((m, role)) =>
              tui.error(s"${m.ref} is $role; switch to another model first")
              false
            case None => true
        val toggle = (if p.enabled then "Turn off" else "Turn on") ->
          (() =>
            (!p.enabled || unused()) &&
              applyEdits(
                ProviderEdits.setEnabled(name, !p.enabled),
                s"$name turned ${if p.enabled then "off" else "on"}"
              )
          )
        // Dropping the entries removes every alias of the provider, so none of its models may be in use.
        val showAll = "Offer every model it lists (drop its model entries)" ->
          (() =>
            val edits = ProviderEdits.showAll(name)
            val files = SessionCore
              .providerEditFiles(models.configuration.layers, edits, Config.globalPath)
              .keys.toList.map(PlatformPath.display).sorted.mkString(" and ")
            val entriesLabel = Format.plural(p.models.size, "model entry", "model entries")
            val question = s"Drop the $entriesLabel of $name and their settings from $files?"
            unused() && tui.chooseOrBack(question, List("Drop them")).isDefined &&
            applyEdits(edits, s"$name offers every model it lists")
          )
        val signIn = "Sign in with ChatGPT" ->
          (() =>
            val signedIn = Setup.signIn(Setup.firstRunUi(tui), again = true)
            if signedIn then modelCommands.reload()
            signedIn
          )
        val offered = List(toggle, "Choose its models" -> (() => chooseModels(name, p))) ++
          Option.when(models.catalog.refreshable.exists(_.provider == name))("Refresh models" ->
            (() =>
              refresh(name)
              true
            )) ++
          Option.when(p.models.nonEmpty)(showAll) ++
          Option.when(p.api.flatMap(ProviderConfig.canonicalApi).contains("chatgpt"))(signIn)
        tui.chooseOrBack(name, offered.map(_._1)) match
          case Some(index) if !offered(index)._2() => actions(name)
          case _ => ()

  /** Tick the models to offer. A provider without entries starts with only the
    * models in use ticked; ticking none keeps offering everything it lists.
    * Whether the choice was confirmed and kept. */
  private def chooseModels(name: String, p: ProviderConfig): Boolean =
    import ProviderEdits.Choice
    val listed = ModelCatalog.endpoint(name, p, models.configuration.keys).fold(Nil): spec =>
      tui.info(s"Fetching the models of $name...")
      try
        val fetched = ChatModel.listModels(spec, models.configuration.hiddenEnvironmentVariables)
        models.lists.save(spec, fetched)
        models.catalog.recordListing(name, Some(fetched))
        fetched
      catch
        case NonFatal(e) =>
          models.catalog.recordListing(name, None)
          tui.error(s"Could not list the models of $name; showing its configured ones (${Debug.message(e)})")
          Nil
    val choices = ProviderEdits.choices(p, listed)
    val used = modelCommands.inUse.filter(_._1.provider == name)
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
      tui.error(s"$name has no models to choose from")
      false
    else
      tui.chooseMany(s"Models $name offers", labels, checked).exists: ticked =>
        val chosen = ticked.map(choices)
        val droppedUsed = used.find((m, _) => !chosen.exists(_.matches(m)))
        droppedUsed match
          case Some((m, role)) =>
            tui.error(s"${m.ref} is $role; switch to another model first")
            false
          case None =>
            val edits = ProviderEdits.shortlist(name, p, choices, chosen)
            if edits.isEmpty then
              tui.info("No change.")
              true
            else applyEdits(edits, s"$name: ${Format.plural(chosen.size, "model")} on")

  /** The presets not configured yet, then a server at an address the user gives. A custom
    * server's name may be neither a configured provider's nor a preset's, which stays addable. */
  private def add(addable: List[ProviderPreset]): Unit =
    val labels = addable.map(_.label) ++ FirstRun.CustomServers.map(_.label)
    tui.chooseOrBack("Add a provider", labels).foreach: index =>
      val ui = Setup.firstRunUi(tui)
      val keys = models.configuration.keys
      def listModels(spec: ModelSpec) = ChatModel.listModels(spec, models.configuration.hiddenEnvironmentVariables)
      val outcome = addable.lift(index) match
        case Some(preset) => FirstRun.provider(ui, preset, keys, listModels, Some(Setup.signIn))
        case None =>
          val taken = models.configuration.settings.providers.keySet ++ ProviderPreset.all.map(_.name)
          FirstRun.custom(ui, FirstRun.CustomServers(index - addable.size), taken, keys, listModels)
      outcome match
        case Some(ready) =>
          // The key is bound first, since the reload builds the new model with it; a failed
          // edit restores the key file (or deletes it if it did not exist before).
          val keyFile = Config.globalKeysPath
          val binding = for variable <- ready.provider.keyVariable; value <- ready.key yield variable -> value
          val edit = ProviderEdits.Edit(List("providers", ready.provider.name), Some(writeJs(ready.provider.config)))
          val saved = SessionCore.withBoundKey(
            keyFile,
            binding,
            onRestoreError = e => tui.error(s"Could not restore ${PlatformPath.display(keyFile)}: ${Debug.message(e)}"),
          ):
            models.lists.save(ready.endpoint, ready.models)
            if applyEdits(List(edit), s"${ready.provider.label} added", into = Some(Config.globalPath)) then Right(())
            else Left("failed")
          if saved.isRight then modelCommands.switchModel(ready.model.ref)
        case None => tui.info("No provider added.")

  /** Write `edits` to their files and reload the models. A change that leaves an
    * invalid config is undone. */
  private def applyEdits(edits: List[ProviderEdits.Edit], done: String, into: Option[Path] = None): Boolean =
    try
      SessionCore.applyProviderEdits(app.cwd, Config.globalDir, models.configuration.layers, edits, into): paths =>
        modelCommands.reload()
        val shown = paths.map(PlatformPath.display).sorted.mkString(", ")
        tui.success(s"$done (saved to $shown)")
      true
    catch
      case NonFatal(e) =>
        // A reload that failed part way may have taken up the edited files already.
        try modelCommands.reload()
        catch case NonFatal(again) => Debug.trace(again)
        tui.error(s"Nothing changed: ${Debug.message(e)}")
        false
