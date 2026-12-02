package atc.commands

import atc.{App, Debug}
import atc.config.{Config, ModelCatalog, ModelConfig, ModelSpec, ObjectText}
import atc.llm.ChatModel

import java.nio.file.Files
import java.util.Locale
import scala.util.Try
import scala.util.control.NonFatal

/** `/model`, `/models`, `/effort` and `/classifiedmodel`: which models the
  * agent uses, and what happens to them when the configuration changes. */
final class ModelCommands(app: App):
  import app.{agent, models, tui}

  /** The granting layers' catalog: a project config's model aliases or display
    * names must not steer `/classifiedmodel` toward an untrusted model. */
  private def classifiedCatalog: ModelCatalog =
    models.configuration.granting.catalog(ChatModel.listModels, models.lists)

  /** Model labels offered for `/classifiedmodel` Tab completion. */
  def classifiedLabels: List[String] = classifiedCatalog.labels

  /** One line per model: its `provider/alias` name, its display name when it has one,
    * and the role it plays now. `width` aligns the display names of a whole list. */
  private def row(spec: ModelSpec, width: Int, showModelId: Boolean = false): String =
    val marks = List(
      Option.when(agent.model.ref == spec.ref)("agent"),
      Option.when(agent.classifiedModel.exists(_.ref == spec.ref))("classified"),
    ).flatten
    val role = if marks.isEmpty then "" else s"  [${marks.mkString(", ")}]"
    val detail =
      spec.displayName match
        case Some(name) if showModelId && name != spec.modelId => Some(s"$name (${spec.modelId})")
        case Some(name) => Some(name)
        case None if showModelId && spec.modelId != spec.alias => Some(spec.modelId)
        case None => None
    detail.fold(spec.ref)(n => s"${spec.ref.padTo(width, ' ')}  $n") + role

  private def rows(all: List[ModelSpec], showModelId: Boolean = false): List[String] =
    val width = all.map(_.ref.length).maxOption.getOrElse(0)
    all.map(row(_, width, showModelId))

  /** `/models`. */
  def show(): Unit = rows(models.catalog.models).foreach(r => tui.println("  " + r))

  /** Pick a model from `catalog`, after the `none` row when there is one: `Some(None)`
    * when that was chosen. The menu opens on the model `inUse` (the `none` row when there
    * is none). Without a menu (plain mode) the list is printed instead, so the user can
    * name one with `/model <ref>`. */
  private def pick(
    catalog: ModelCatalog,
    title: String,
    none: Option[String],
    inUse: Option[String],
    showModelId: Boolean = false,
  ): Option[Option[ModelSpec]] =
    val all = catalog.models
    val listed = rows(all, showModelId)
    val initial = inUse.map(ref => all.indexWhere(_.ref == ref)).filter(_ >= 0).fold(0)(_ + none.size)
    tui.choose(title, none.toList ++ listed, initial) match
      case Some(chosen) if none.contains(chosen) => Some(None)
      case Some(chosen) => all.zip(listed).collectFirst { case (m, r) if r == chosen => Some(m) }
      case None =>
        if !tui.menusAvailable then rows(all, showModelId).foreach(r => tui.println("  " + r))
        None

  /** `/model`: pick from the list, or switch to the named one. The model starts
    * with its configured effort, and a saved `effort` is removed. */
  def switchModel(arg: String): Unit =
    choose(models.catalog, arg, "model", models.describe(agent.model), Some(agent.model.ref)): spec =>
      val model = models.client(spec)
      model.effort = model.defaultEffort
      agent.model = model
      models.rememberLast(spec.ref)
      app.updateStatus()
      app.predictor.start()
      val saved = rememberAll(List("model" -> Some(ujson.Str(models.catalog.label(spec))), "effort" -> None), "model")
      tui.success(s"model -> ${models.describe(model)}" + saved)

  /** `/classifiedmodel`: the trusted isolated model used by `classifiedChat`. `none` (or
    * `off`), also the picker's first row, unsets it. Choices always come from the granting
    * layers (never project-redefined aliases or display names). */
  def switchClassified(arg: String): Unit =
    val current = agent.classifiedModel.map(models.describe).getOrElse("(none)")
    def disable(): Unit =
      agent.classifiedModel = None
      tui.success(
        "classified model -> (none): classified data is no longer sent to any model" +
          remember("classifiedModel", Some(ujson.Null))
      )
    val noneRow = "none  classifiedChat off: classified data goes to no model" +
      (if agent.classifiedModel.isEmpty then "  [classified]" else "")
    if Set("off", "none").contains(arg.trim.toLowerCase(Locale.ROOT)) then disable()
    else
      val granted = classifiedCatalog
      choose(
        granted,
        arg,
        "classified model",
        current,
        agent.classifiedModel.map(_.ref),
        Some(noneRow),
        disable,
        showModelId = true,
      ): spec =>
        val m = models.client(spec)
        agent.classifiedModel = Some(m)
        // Only persist into `.atc/config.json` when the project config does not redefine this
        // `provider/alias` to a different model id (otherwise saving + retrusting would endorse
        // the project's shadowing for the next run).
        val matchesMerged =
          Try(models.catalog.find(spec.ref)).toOption.exists(s => s.ref == spec.ref && s.modelId == spec.modelId)
        val saved =
          if matchesMerged then remember("classifiedModel", Some(ujson.Str(spec.ref)))
          else " (this session only; the project config redefines this alias)"
        val idNote =
          if spec.displayName.exists(_ != spec.modelId) then s" (model id ${spec.modelId})" else ""
        tui.success(s"classified model -> ${models.describe(m)}$idNote" + saved)

  /** Shared by the two switches: an argument names a model, no argument opens
    * the picker (with a `none` row that runs `disable`, when given); the current
    * one is reported when nothing is chosen. */
  private def choose(
    catalog: ModelCatalog,
    arg: String,
    what: String,
    current: String,
    inUse: Option[String],
    none: Option[String] = None,
    disable: () => Unit = () => (),
    showModelId: Boolean = false,
  )(use: ModelSpec => Unit): Unit =
    if arg.nonEmpty then
      try use(catalog.find(arg))
      catch case e: IllegalArgumentException => tui.error(Debug.message(e))
    else
      pick(catalog, s"Choose the $what", none, inUse, showModelId) match
        case Some(Some(spec)) => use(spec)
        case Some(None) => disable()
        case None => tui.info(s"$what: $current")

  /** What `/effort` offers for the agent model: its efforts, and `default`, which sends no effort. */
  def effortChoices: List[String] =
    if agent.model.efforts.isEmpty then Nil else agent.model.efforts :+ ModelConfig.DefaultEffort

  /** `/effort`: pick the agent model's reasoning effort, or set the named one,
    * and save it as the project's `effort`. */
  def switchEffort(arg: String): Unit =
    val model = agent.model
    val current = model.effort.getOrElse(ModelConfig.DefaultEffort)
    val choices = effortChoices
    if choices.isEmpty then tui.info(s"${model.ref} takes no reasoning effort")
    else
      val chosen =
        if arg.nonEmpty then Some(arg.toLowerCase(Locale.ROOT))
        else tui.choose(s"Choose the reasoning effort of ${model.ref}", choices, choices.indexOf(current).max(0))
      chosen match
        case None => tui.info(s"effort: $current (${choices.mkString(" | ")})")
        case Some(e) if !choices.contains(e) => tui.error(s"${model.ref} takes ${choices.mkString(" | ")}, not '$e'")
        case Some(e) =>
          model.effort = Option.when(e != ModelConfig.DefaultEffort)(e)
          app.updateStatus()
          tui.success(s"effort -> $e" + remember("effort", Some(ujson.Str(e))))

  /** The models the session or the config uses, with the role each plays. */
  def inUse: List[(ModelSpec, String)] =
    def spec(ref: String) = Try(models.catalog.find(ref)).toOption
    val settings = models.configuration.settings
    spec(agent.model.ref).map(_ -> "the agent model").toList ++
      agent.classifiedModel.flatMap(m => spec(m.ref)).map(_ -> "the classified model") ++
      settings.model.flatMap(spec).map(_ -> "the config's model") ++
      settings.classifiedModel.flatMap(spec).map(_ -> "the config's classified model")

  /** Load the configuration again. A model in use whose transport changed is
    * replaced with a fresh client, and one that the change renamed (a listed
    * model now an entry) moves to its new name. */
  def reload(): Unit =
    models.reload()
    val next = models.catalog
    val granted = classifiedCatalog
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
    val agentModel = moved(agent.model, next)
    if agentModel ne agent.model then
      agent.model = agentModel
      models.rememberLast(agentModel.ref)
    agent.classifiedModel = agent.classifiedModel.map(moved(_, granted))
    next.refresh()
    app.updateStatus()

  /** Keep a choice as the top-level `key` of the working directory's own config,
    * so the next run here starts with it; `None` removes the key. Only that file
    * is ever written: a project config found in a parent directory governs this
    * run but is not touched from a sub-directory. Returns the note to append to
    * the confirmation. */
  private def remember(key: String, value: Option[ujson.Value]): String =
    rememberAll(List(key -> value), key)

  /** Apply one or more top-level updates to the working directory's project config
    * atomically, reloading configuration so validation and override notes stay current. */
  private def rememberAll(updates: List[(String, Option[ujson.Value])], reportKey: String): String =
    val path = Config.projectPath(app.cwd)
    // In the home directory that path is the global config, which a choice made for one
    // directory must not change for every other.
    if !Files.isRegularFile(path) || Config.samePath(path, Config.globalPath) then ""
    else
      try
        ConfigCommands.editConfigs(app.cwd, Config.globalDir, List(path)) {
          Config.editFile(path): text =>
            updates.foldLeft(text):
              case (current, (key, Some(v))) =>
                ObjectText.withTopLevel(current, key, v, after = List("model"), where = path.toString)
              case (current, (key, None)) =>
                ObjectText.withMember(current, List(key), None, path.toString)
        } {
          models.reload()
          ConfigCommands.saved(models.configuration, app.cwd, reportKey, path)
        }
      catch
        case NonFatal(e) =>
          tui.error(s"could not save the choice to ${ConfigCommands.display(app.cwd, path)}: ${Debug.message(e)}")
          ""
