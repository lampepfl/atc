package atc

import atc.config.{Config, ConfigLayer, Configuration, KeyBindings, ModelCatalog, ModelConfig, ModelListStore}
import atc.config.ModelSpec
import atc.llm.ChatModel
import atc.perms.Mode
import atc.platform.PlatformPath

import java.nio.file.{Files, Path}
import java.util.Locale
import scala.collection.mutable
import scala.util.Try
import scala.util.control.NonFatal

/** Session model registry and client cache. Manages the active [[ModelCatalog]] and
  * instantiates at most one [[ChatModel]] client per model reference on first use.
  * `/providers` and `/config` reload configuration here while the sandbox retains the
  * permission policy loaded at startup. `atcDir` stores global configuration and
  * cross-session state (cached model lists and last selected model). */
final class Models(args: Cli.Args, start: Configuration, atcDir: Path):
  /** Persistent cache of discovered provider model lists across sessions. */
  val lists: ModelListStore = ModelListStore.in(atcDir)
  /** Active catalog combining configured models, resolved keys, and discovered lists. */
  var catalog: ModelCatalog = start.catalog(ChatModel.listModels, lists)
  /** Latest merged configuration after `/providers` or `/config` reloads. */
  var configuration: Configuration = start
  private val clients = mutable.Map[String, ChatModel]()
  /** In-memory narrowing layer for session-scoped `/config` overrides. */
  private var session = Map.empty[String, ujson.Value]

  /** Whether the active sandbox mode permits network access (gating provider web search). */
  @volatile private var networkMode = true

  /** True when `-m` or config `model` explicitly selected the initial model; false on fallback. */
  var initialNamed: Boolean = false

  /** Cached model client for `spec`, instantiated once per session. */
  def client(spec: ModelSpec): ChatModel =
    clients.getOrElseUpdate(
      spec.ref, {
        val model = ChatModel.create(spec)
        if !networkMode then model.useWebSearch(false)
        model
      }
    )

  /** Propagate sandbox mode changes so read-only and local modes disable provider web search. */
  def useMode(mode: Mode): Unit =
    networkMode = mode.allowsNetwork
    applyWebSearch()

  /** The client for a model reference (`alias` or `provider/alias`). */
  def client(reference: String): ChatModel = client(catalog.find(reference))

  /** `-m`, else the config's `model`, else the model last chosen with `/model` (while
    * it still resolves), else the first model, with the config's `effort`. A `-m`
    * that names no model stops the start; the config's `model` is passed over with
    * a warning, and so is an `effort` the model does not take. */
  def initial(warn: String => Unit): ChatModel =
    def last = Models.last(atcDir).flatMap(ref => Try(catalog.find(ref)).toOption)
    val named = args.model.map(client).orElse(configured("model", start.settings.model, warn))
    initialNamed = named.isDefined
    val model = named.getOrElse(client(last.getOrElse(catalog.default)))
    start.settings.effort.map(_.toLowerCase(Locale.ROOT)).foreach: effort =>
      if effort == ModelConfig.DefaultEffort then model.effort = None
      else if model.efforts.contains(effort) then model.effort = Some(effort)
      else
        val takes = if model.efforts.isEmpty then "no effort" else model.efforts.mkString(" | ")
        warn(s"Ignoring effort in ${settingFile("effort")}: ${model.ref} takes $takes, not '$effort'")
    // A key variable that nothing binds leaves the request without the key, and the provider's
    // "401" does not say which variable to set.
    for
      provider <- start.settings.providers.get(catalog.find(model.ref).provider)
      variable <- provider.key.flatMap(KeyBindings.envRefName).orElse(provider.keyEnv)
      if start.keys.get(variable).isEmpty
    do
      warn(
        s"$variable, which the config names as the key of ${model.ref}, is not set in a keys.properties file or the environment"
      )
    model

  /** The client for the model `reference`, the value of a config `setting`
    * (`model`, `classifiedModel`). `None` when it is unset, or names no model:
    * then `warn` says so. */
  def configured(setting: String, reference: Option[String], warn: String => Unit): Option[ChatModel] =
    configured(setting, reference, warn, catalog.find)

  private def configured(
    setting: String,
    reference: Option[String],
    warn: String => Unit,
    lookup: String => ModelSpec,
  ): Option[ChatModel] =
    reference.flatMap: ref =>
      try Some(client(lookup(ref)))
      catch
        case e: IllegalArgumentException =>
          warn(s"Ignoring $setting in ${settingFile(setting)}: ${Debug.message(e)}")
          None

  /** The client for the config's `classifiedModel`, as [[configured]] gives it. A project config
    * may add models to the user's providers and turn providers off, but must not move classified
    * data to another model that way: a reference that a granting layer set must name the same
    * model in the granting layers alone, and is otherwise ignored. */
  def classified(warn: String => Unit): Option[ChatModel] =
    val setting = "classifiedModel"
    val pinned = start.layers.findLast(_.defines(setting)).exists(_.origin.grants) &&
      start.layers.exists(l => !l.origin.grants && l.defines("providers"))
    def granted(ref: String): ModelSpec =
      val spec = catalog.find(ref)
      val own = start.granting.catalog(ChatModel.listModels, lists).find(ref)
      if own.ref != spec.ref || own.modelId != spec.modelId then
        throw IllegalArgumentException(
          s"the project config changes it from ${own.ref} (${own.modelId}) to ${spec.ref} (${spec.modelId})"
        )
      spec
    configured(setting, start.settings.classifiedModel, warn, if pinned then granted else catalog.find)

  /** The file whose value of `setting` is in force, for warnings. */
  private def settingFile(setting: String): String =
    start.layers.findLast(_.defines(setting)).flatMap(_.path).fold("the config")(PlatformPath.display)

  /** `provider/alias — display-name-or-model-id`, how a model in use is named everywhere.
    * Falls back to `model.modelId` when the active model was removed from disk before reload. */
  def describe(m: ChatModel): String =
    findSpec(m.ref).fold(Models.describe(m, None))(spec => Models.describe(m, Some(spec)))

  /** Short label for the status bar, falling back to `m.ref` if the model was removed from the catalog. */
  def label(m: ChatModel): String =
    findSpec(m.ref).fold(m.ref)(catalog.label)

  private def findSpec(ref: String): Option[ModelSpec] = Try(catalog.find(ref)).toOption

  /** Load the configuration again, with this session's settings over it, and
    * rebuild the catalog. The clients made so far take up the new `webSearch`. */
  def reload(): Unit =
    val global = atcDir.resolve("config.json").nn
    val files = Config.load(args.cwd, args.config, global, start.bundledGlobal, trustProject = args.approveAll)
    configuration =
      if session.isEmpty then files
      else Configuration.combine(files.layers :+ ConfigLayer.session(ujson.Obj.from(session)), files.keys)
    catalog = configuration.catalog(ChatModel.listModels, lists)
    applyWebSearch()

  private def applyWebSearch(): Unit =
    val default = configuration.settings.webSearch.getOrElse(false)
    clients.values.foreach: client =>
      client.useWebSearch(
        networkMode && catalog.configured.find(_.ref == client.ref).fold(default)(_.settings.webSearch.contains(true))
      )

  /** Set a top-level `key` for this session only and load the configuration
    * again. A value that leaves the configuration invalid is not kept. */
  def setForSession(key: String, value: ujson.Value): Unit =
    val before = session
    session = session.updated(key, value)
    try reload()
    catch
      case NonFatal(e) =>
        session = before
        throw e

  /** Remember a model choice for the next start ([[Models.rememberLast]]). */
  def rememberLast(ref: String): Unit = Models.rememberLast(atcDir, ref)

  def close(): Unit =
    clients.values.foreach: model =>
      try model.close()
      catch case NonFatal(error) => Debug.trace(error)

object Models:
  /** For display only: references and provider requests use the configured
    * alias and the provider's model id. */
  private[atc] def describe(model: ChatModel, spec: ModelSpec): String =
    describe(model, Some(spec))

  private def describe(model: ChatModel, spec: Option[ModelSpec]): String =
    s"${model.ref} — ${spec.flatMap(_.displayName).getOrElse(model.modelId)}" +
      (if model.webSearch then " (web search)" else "")

  private def lastPath(atcDir: Path): Path = atcDir.resolve("last-model").nn

  /** The model last chosen with `/model`, the default when nothing names one. */
  private def last(atcDir: Path): Option[String] =
    try Some(Files.readString(lastPath(atcDir)).nn.trim).filter(_.nonEmpty)
    catch case NonFatal(_) => None

  /** Remember a model choice in `atcDir`; losing it only loses a default. */
  def rememberLast(atcDir: Path, ref: String): Unit =
    try
      Files.createDirectories(atcDir)
      Files.writeString(lastPath(atcDir), ref + "\n")
    catch case NonFatal(_) => ()
