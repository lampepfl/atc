package atc.commands

import atc.{App, Debug, Models, SessionCore}
import atc.agent.Agent
import atc.config.{Config, ModelCatalog, ModelConfig, ModelSpec}
import atc.llm.ChatModel

import java.util.Locale
import scala.util.Try

/** `/model`, `/models`, `/effort` and `/classifiedmodel`: which models the
  * agent uses, and what happens to them when the configuration changes. */
final class ModelCommands(app: App):
  import app.{agent, models, tui}

  /** Model labels offered for `/classifiedmodel` Tab completion. */
  def classifiedLabels: List[String] = models.grantingCatalog.labels

  private def rows(catalog: ModelCatalog, all: List[ModelSpec], showModelId: Boolean = false): List[String] =
    ModelCommands.formatRows(all, agent.model.ref, agent.classifiedModel.map(_.ref), showModelId, catalog.unavailable)

  /** `/models`. */
  def show(): Unit = rows(models.catalog, models.catalog.models).foreach(r => tui.println("  " + r))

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
    val listed = rows(catalog, all, showModelId)
    val initial = inUse.map(ref => all.indexWhere(_.ref == ref)).filter(_ >= 0).fold(0)(_ + none.size)
    tui.chooseIndex(title, none.toList ++ listed, initial) match
      case Some(0) if none.isDefined => Some(None)
      case Some(index) => all.lift(index - none.size).map(Some(_))
      case None =>
        if !tui.menusAvailable then listed.foreach(r => tui.println("  " + r))
        None

  /** `/model`: pick from the list, or switch to the named one. The model starts
    * with its configured effort, and a saved `effort` is removed. */
  def switchModel(arg: String): Unit =
    choose(models.catalog, arg, "model", models.describe(agent.model), Some(agent.model.ref)): spec =>
      val model = ModelCommands.applyModel(models, agent, spec)
      app.updateStatus()
      app.predictor.start()
      val saved = rememberAll(List("model" -> Some(ujson.Str(models.catalog.label(spec))), "effort" -> None), "model")
      tui.success(s"model -> ${models.describe(model)}" + saved)

  /** `/classifiedmodel`: the trusted isolated model used by `classifiedChat`. `none` (or
    * `off`), also the picker's first row, unsets it. Choices always come from the granting
    * layers (never project-redefined aliases or display names). */
  def switchClassified(arg: String): Unit =
    val current = agent.classifiedModel.map(models.describe).getOrElse("(none)")
    def persist(value: Option[ujson.Value]): String = remember("classifiedModel", value)
    def disable(): Unit = tui.success(ModelCommands.disableClassified(agent, persist))
    val noneRow = "none  disable classifiedChat (do not send classified data to any model)" +
      (if agent.classifiedModel.isEmpty then "  [classified]" else "")
    if ModelCommands.DisableWords.contains(arg.trim.toLowerCase(Locale.ROOT)) then disable()
    else
      choose(
        models.grantingCatalog,
        arg,
        "classified model",
        current,
        agent.classifiedModel.map(_.ref),
        Some(noneRow),
        disable,
        showModelId = true,
      )(spec => tui.success(ModelCommands.applyClassified(models, agent, spec, persist)))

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
  def effortChoices: List[String] = ModelCommands.effortChoices(agent.model)

  /** `/effort`: pick the agent model's reasoning effort, or set the named one,
    * and save it as the project's `effort`. */
  def switchEffort(arg: String): Unit =
    val model = agent.model
    val current = model.effort.getOrElse(ModelConfig.DefaultEffort)
    val choices = effortChoices
    if choices.isEmpty then tui.info(s"${model.ref} does not support reasoning effort")
    else
      val chosen =
        if arg.nonEmpty then Some(arg)
        else tui.choose(s"Reasoning effort for ${model.ref}", choices, choices.indexOf(current).max(0))
      chosen match
        case None => tui.info(s"effort: $current (${choices.mkString(" | ")})")
        case Some(raw) =>
          ModelCommands.applyEffort(model, raw) match
            case Left(err) => tui.error(err)
            case Right(level) =>
              app.updateStatus()
              tui.success(s"effort -> $level" + remember("effort", Some(ujson.Str(level))))

  /** The models the session or the config uses, with the role each plays. */
  def inUse: List[(ModelSpec, String)] = SessionCore.modelsInUse(models, agent)

  /** Load the configuration again. A model in use whose transport changed is
    * replaced with a fresh client, and one that the change renamed (a listed
    * model now an entry) moves to its new name. */
  def reload(): Unit =
    SessionCore.reloadModels(models, agent)
    models.catalog.refresh()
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
    SessionCore.rememberProjectSettings(
      cwd = app.cwd,
      globalDir = Config.globalDir,
      updates = updates,
      reportKey = reportKey,
      onReload = () => models.reload(),
      configuration = () => models.configuration,
      onError = tui.error,
    )

object ModelCommands:
  val DisableWords: Set[String] = Set("off", "none")

  /** Available reasoning effort choices for `model`, including `default` when supported. */
  def effortChoices(model: ChatModel): List[String] =
    if model.efforts.isEmpty then Nil else model.efforts :+ ModelConfig.DefaultEffort

  /** Switch `agent.model` to `spec`, resetting its effort to the model's default. */
  def applyModel(models: Models, agent: Agent, spec: ModelSpec, rememberLast: Boolean = true): ChatModel =
    val model = models.client(spec)
    model.effort = model.defaultEffort
    agent.model = model
    if rememberLast then models.rememberLast(spec.ref)
    model

  /** Validate and apply `rawLevel` as `model.effort`, returning the normalized level or an error. */
  def applyEffort(model: ChatModel, rawLevel: String): Either[String, String] =
    val choices = effortChoices(model)
    val level = rawLevel.trim.toLowerCase(Locale.ROOT)
    if !choices.contains(level) then Left(s"${model.ref} supports ${choices.mkString(" | ")}, not '$level'")
    else
      model.effort = Option.when(level != ModelConfig.DefaultEffort)(level)
      Right(level)

  /** Clear `agent.classifiedModel` and return the confirmation message. */
  def disableClassified(agent: Agent, persist: Option[ujson.Value] => String): String =
    agent.classifiedModel = None
    "classified model -> (none): classified data is no longer sent to any model" + persist(Some(ujson.Null))

  /** Select granting-layer `spec` as `agent.classifiedModel`. Persists into the project config
    * only when the merged catalog resolves `spec.ref` to the same model id (so a project
    * config cannot hijack the saved alias on the next start). */
  def applyClassified(
    models: Models,
    agent: Agent,
    spec: ModelSpec,
    persist: Option[ujson.Value] => String,
  ): String =
    val m = models.client(spec)
    agent.classifiedModel = Some(m)
    val matchesMerged =
      Try(models.catalog.find(spec.ref)).toOption.exists(s => s.ref == spec.ref && s.modelId == spec.modelId)
    val saved =
      if matchesMerged then persist(Some(ujson.Str(spec.ref)))
      else " (this session only; the project config redefines this alias)"
    val idNote =
      if spec.displayName.exists(_ != spec.modelId) then s" (model id ${spec.modelId})" else ""
    s"classified model -> ${models.describe(m)}$idNote$saved"

  /** Switch or disable `agent.classifiedModel` from an explicit reference string. */
  def switchClassified(
    models: Models,
    agent: Agent,
    arg: String,
    persist: Option[ujson.Value] => String,
  ): Either[String, String] =
    if DisableWords.contains(arg.trim.toLowerCase(Locale.ROOT)) then Right(disableClassified(agent, persist))
    else
      try Right(applyClassified(models, agent, models.grantingCatalog.find(arg), persist))
      catch case e: IllegalArgumentException => Left(Debug.message(e))

  /** Format model catalog rows with aligned display names/model IDs and active role tags. */
  private[atc] def formatRows(
    all: List[ModelSpec],
    agentRef: String,
    classifiedRef: Option[String],
    showModelId: Boolean = false,
    unavailable: ModelSpec => Option[String] = _ => None,
  ): List[String] =
    val width = all.map(_.ref.length).maxOption.getOrElse(0)
    all.map: spec =>
      val marks = List(
        Option.when(agentRef == spec.ref)("agent"),
        Option.when(classifiedRef.contains(spec.ref))("classified"),
        unavailable(spec).map(reason => s"unavailable ($reason)"),
      ).flatten
      val role = if marks.isEmpty then "" else s"  [${marks.mkString(", ")}]"
      val detail =
        spec.displayName match
          case Some(name) if showModelId && name != spec.modelId => Some(s"$name (${spec.modelId})")
          case Some(name) => Some(name)
          case None if showModelId && spec.modelId != spec.alias => Some(spec.modelId)
          case None => None
      detail.fold(spec.ref)(n => s"${spec.ref.padTo(width, ' ')}  $n") + role
