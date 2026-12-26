package atc.commands

import atc.{Debug, Models}
import atc.agent.Agent
import atc.config.{ModelConfig, ModelSpec}
import atc.llm.ChatModel

import java.util.Locale
import scala.util.Try

/** What `/model`, `/models`, `/effort` and `/classifiedmodel` do to a session's models. */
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
    if choices.isEmpty then Left(s"${model.ref} does not support reasoning effort")
    else if !choices.contains(level) then Left(s"${model.ref} supports ${choices.mkString(" | ")}, not '$level'")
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
