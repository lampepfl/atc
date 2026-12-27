package atc

import atc.concurrent.Locks.withLock
import atc.concurrent.StateRef
import atc.config.{
  Config, ConfigLayer, Configuration, KeyBindings, ModelCatalog, ModelConfig, ModelListStore, ModelSpec, ReasoningStyle
}
import atc.llm.ChatModel
import atc.perms.Mode
import atc.platform.PlatformPath
import atc.platform.PlatformPath./

import java.nio.file.{Files, Path}
import java.util.Locale
import java.util.concurrent.locks.ReentrantLock
import scala.collection.mutable
import scala.util.Try
import scala.util.control.NonFatal

/** Session model registry and client cache. Manages the active [[ModelCatalog]] and
  * instantiates at most one [[ChatModel]] client per model transport on first use.
  * `/providers` and `/config` reload configuration here while the sandbox retains the
  * permission policy loaded at startup. `atcDir` stores global configuration and
  * cross-session state (cached model lists and last selected model). */
final class Models(args: Cli.Args, start: Configuration, atcDir: Path):
  private val lock = ReentrantLock()
  /** Persistent cache of discovered provider model lists across sessions. */
  val lists: ModelListStore = ModelListStore.in(atcDir)
  private val snapshotRef = StateRef(buildSnapshot(start))

  /** Active catalog combining configured models, resolved keys, and discovered lists. */
  def catalog: ModelCatalog = snapshotRef.get.catalog
  /** Granting-layer catalog (without project overrides), cached per config load/reload. */
  def grantingCatalog: ModelCatalog = snapshotRef.get.grantingCatalog
  /** Latest merged configuration after `/providers` or `/config` reloads. */
  def configuration: Configuration = snapshotRef.get.configuration

  private val clients = mutable.Map[Models.TransportKey, Models.CachedClient]()
  /** Clients evicted during a reload while still referenced by an active agent/classified model. */
  private val retired = mutable.ListBuffer.empty[ChatModel]
  /** In-memory narrowing layer for session-scoped `/config` overrides. */
  private var session = Map.empty[String, ujson.Value]

  /** Whether the active sandbox mode permits network access (gating provider web search). */
  @volatile private var networkMode = true

  private def buildSnapshot(cfg: Configuration): Models.Snapshot =
    def discover(spec: ModelSpec) = ChatModel.listModels(spec, cfg.hiddenEnvironmentVariables)
    val listings = ModelCatalog.Listings()
    val cat = cfg.catalog(discover, lists, listings)
    val granting =
      if cfg.layers.forall(_.origin.grants) then cat
      else cfg.granting.catalog(discover, lists, listings)
    Models.Snapshot(cfg, cat, granting)

  private def createClient(spec: ModelSpec): ChatModel =
    val model = ChatModel.create(spec, configuration.hiddenEnvironmentVariables)
    if !networkMode then model.useWebSearch(false)
    model

  /** Cached model client for `spec`, instantiated once per transport key per session. When a
    * granting lookup (such as `classified`) asks for a spec whose transport differs from a
    * project-overridden client cached under the same ref, its distinct key isolates it. */
  def client(spec: ModelSpec): ChatModel = lock.withLock:
    val key = Models.TransportKey.of(spec)
    clients.getOrElseUpdate(key, Models.CachedClient(createClient(spec), spec.settings.webSearch.contains(true))).model

  /** Propagate sandbox mode changes so read-only and local modes disable provider web search. */
  def useMode(mode: Mode): Unit = lock.withLock:
    networkMode = mode.allowsNetwork
    applyWebSearch()

  /** The client for a model reference (`alias` or `provider/alias`). */
  def client(reference: String): ChatModel = client(catalog.find(reference))

  /** `-m`, else the config's `model`, else the model last chosen with `/model` (while
    * it still resolves), else the first model, with the config's `effort`. A `-m`
    * that names no model stops the start; the config's `model` is passed over with
    * a warning, and so is an `effort` the model does not take. */
  def initial(warn: String => Unit): ChatModel = initialWithSource(warn)._1

  /** Like [[initial]], also returning whether `-m` or config `model` explicitly selected it. */
  def initialWithSource(warn: String => Unit): (ChatModel, Boolean) =
    val snap = snapshotRef.get
    val cfg = snap.configuration
    val cat = snap.catalog
    def last = Models.last(atcDir).flatMap(ref => Try(cat.find(ref)).toOption)
    val named = args.model.map(ref => client(cat.find(ref))).orElse(configured("model", cfg.settings.model, warn))
    val model = named.getOrElse(client(last.getOrElse(cat.default)))
    cfg.settings.effort.map(_.toLowerCase(Locale.ROOT)).foreach: effort =>
      if effort == ModelConfig.DefaultEffort then model.effort = None
      else if model.efforts.contains(effort) then model.effort = Some(effort)
      else
        val reason =
          if model.efforts.isEmpty then "does not support reasoning effort"
          else s"supports ${model.efforts.mkString(" | ")}, not '$effort'"
        warn(s"Ignoring effort in ${settingFile("effort", cfg)}: ${model.ref} $reason")
    // A key variable that nothing binds leaves the request without the key, and the provider's
    // "401" does not say which variable to set.
    val providerName = model.ref.takeWhile(_ != '/')
    for
      provider <- cfg.settings.providers.get(providerName)
      if cfg.keys.apiKey(provider).isEmpty
      variable <- provider.key.flatMap(KeyBindings.envRefName).orElse(provider.keyEnv)
      if cfg.keys.get(variable).isEmpty
    do
      warn(
        s"$variable, which the config names as the key of ${model.ref}, is not set in a keys.properties file or the environment"
      )
    (model, named.isDefined)

  /** The client for the model `reference`, the value of a config `setting`
    * (`model`, `classifiedModel`). `None` when it is unset, or names no model:
    * then `warn` says so. */
  def configured(setting: String, reference: Option[String], warn: String => Unit): Option[ChatModel] =
    val snap = snapshotRef.get
    configured(setting, reference, warn, snap.catalog.find, snap.configuration)

  private def configured(
    setting: String,
    reference: Option[String],
    warn: String => Unit,
    lookup: String => ModelSpec,
    cfg: Configuration,
  ): Option[ChatModel] =
    reference.flatMap: ref =>
      try Some(client(lookup(ref)))
      catch
        case e: IllegalArgumentException =>
          warn(s"Ignoring $setting in ${settingFile(setting, cfg)}: ${Debug.message(e)}")
          None

  /** The client for the config's `classifiedModel`, as [[configured]] gives it. A project config
    * may add models to the user's providers and turn providers off, but must not move classified
    * data to another model that way: a reference that a granting layer set must name the same
    * model in the granting layers alone, and is otherwise ignored. */
  def classified(warn: String => Unit): Option[ChatModel] =
    val snap = snapshotRef.get
    val cfg = snap.configuration
    val cat = snap.catalog
    val setting = "classifiedModel"
    val pinned = cfg.layers.findLast(_.defines(setting)).exists(_.origin.grants) &&
      cfg.layers.exists(l => !l.origin.grants && l.defines("providers"))
    def granted(ref: String): ModelSpec =
      val spec = cat.find(ref)
      val own = snap.grantingCatalog.find(ref)
      if own.ref != spec.ref || own.modelId != spec.modelId then
        throw IllegalArgumentException(
          s"the project config changes it from ${own.ref} (${own.modelId}) to ${spec.ref} (${spec.modelId})"
        )
      // Return the granting layer's spec so a project config cannot alter settings (e.g. webSearch).
      own
    configured(setting, cfg.settings.classifiedModel, warn, if pinned then granted else cat.find, cfg)

  /** The file whose value of `setting` is in force, for warnings. */
  private def settingFile(setting: String, cfg: Configuration): String =
    cfg.layers.findLast(_.defines(setting)).flatMap(_.path).fold("the config")(PlatformPath.display)

  /** `provider/alias — display-name-or-model-id`, how a model in use is named everywhere.
    * Falls back to `model.modelId` when the active model was removed from disk before reload. */
  def describe(m: ChatModel): String =
    findSpec(catalog, m.ref).fold(Models.describe(m, None))(spec => Models.describe(m, Some(spec)))

  /** A model can stay active after its provider stops listing it. */
  def unavailable(m: ChatModel): Option[String] = catalog.modelUnavailable(m.ref.takeWhile(_ != '/'), m.modelId)

  /** Short label for the status bar, falling back to `m.ref` if the model was removed from the catalog. */
  def label(m: ChatModel): String =
    catalog.labelFor(m.ref).getOrElse(m.ref)

  private def findSpec(cat: ModelCatalog, ref: String): Option[ModelSpec] = Try(cat.find(ref)).toOption

  private def matchingSpec(snap: Models.Snapshot, key: Models.TransportKey): Option[ModelSpec] =
    findSpec(snap.catalog, key.ref).filter(s => Models.TransportKey.of(s) == key)
      .orElse(findSpec(snap.grantingCatalog, key.ref).filter(s => Models.TransportKey.of(s) == key))

  private def reloadLocked(keepAlive: Iterable[ChatModel] = Nil): List[ChatModel] =
    val global = atcDir / "config.json"
    val files = Config.load(args.cwd, args.config, global, start.bundledGlobal, trustProject = args.approveAll)
    val nextConfig =
      if session.isEmpty then files
      else Configuration.combine(files.layers :+ ConfigLayer.session(ujson.Obj.from(session)), files.keys)
    val nextSnapshot = buildSnapshot(nextConfig)
    snapshotRef.set(nextSnapshot)
    // Evict cached clients whose ref was deleted or whose transport/model definition changed.
    // `webSearch` and `displayName` changes are handled in place by `applyWebSearch()` and `describe()`.
    val stale = clients.collect:
      case (key, cached) if matchingSpec(nextSnapshot, key).isEmpty => key -> cached.model
    val (kept, closeNow) = stale.values.toList.partition(m => keepAlive.exists(_ eq m))
    stale.foreach((key, _) => clients.remove(key))
    kept.foreach(m => if !retired.exists(_ eq m) then retired += m)
    try applyWebSearch()
    catch
      case NonFatal(e) =>
        closeQuietly(closeNow)
        throw e
    closeNow

  private def closeQuietly(modelsToClose: List[ChatModel], trace: Boolean = false): Unit =
    modelsToClose.foreach: model =>
      try model.close()
      catch case NonFatal(error) => if trace then Debug.trace(error)

  /** Load the configuration again, with this session's settings over it, and
    * rebuild the catalog. The clients made so far take up the new `webSearch`.
    * Evicted clients present in `keepAlive` stay open until [[pruneRetired]] or [[close]]. */
  def reload(keepAlive: Iterable[ChatModel] = Nil): Unit =
    val stale = lock.withLock(reloadLocked(keepAlive))
    closeQuietly(stale)

  /** Close any previously evicted clients that are no longer referenced in `keepAlive`. */
  def pruneRetired(keepAlive: Iterable[ChatModel]): Unit =
    val toClose = lock.withLock:
      val (stillUsed, unused) = retired.partition(m => keepAlive.exists(_ eq m))
      retired.clear()
      retired ++= stillUsed
      unused.toList
    closeQuietly(toClose)

  private def applyWebSearch(): Unit =
    val snap = snapshotRef.get
    for (key, cached) <- clients do
      val wantsSearch = matchingSpec(snap, key).fold(cached.specWebSearch)(_.settings.webSearch.contains(true))
      cached.model.useWebSearch(networkMode && wantsSearch)

  /** Set a top-level `key` for this session only and load the configuration
    * again. A value that leaves the configuration invalid is not kept. */
  def setForSession(key: String, value: ujson.Value): Unit =
    val stale = lock.withLock:
      val before = session
      session = session.updated(key, value)
      try reloadLocked()
      catch
        case NonFatal(e) =>
          session = before
          throw e
    closeQuietly(stale)

  /** Remember a model choice for the next start ([[Models.rememberLast]]). */
  def rememberLast(ref: String): Unit = Models.rememberLast(atcDir, ref)

  def close(): Unit =
    val toClose = lock.withLock:
      val list = clients.values.map(_.model).toList ++ retired.toList
      clients.clear()
      retired.clear()
      list
    closeQuietly(toClose, trace = true)

object Models:
  private final case class Snapshot(
    configuration: Configuration,
    catalog: ModelCatalog,
    grantingCatalog: ModelCatalog,
  )

  private final case class TransportKey(
    ref: String,
    api: String,
    modelId: String,
    baseUrl: Option[String],
    apiKey: Option[String],
    headers: Map[String, String],
    reasoningStyle: Option[ReasoningStyle],
    settings: ModelConfig,
  )

  private object TransportKey:
    def of(spec: ModelSpec): TransportKey = TransportKey(
      spec.ref,
      spec.api,
      spec.modelId,
      spec.baseUrl,
      spec.apiKey,
      spec.headers,
      spec.reasoningStyle,
      spec.settings.copy(webSearch = None, displayName = None),
    )

  private final case class CachedClient(model: ChatModel, specWebSearch: Boolean)

  /** For display only: references and provider requests use the configured
    * alias and the provider's model id. */
  private[atc] def describe(model: ChatModel, spec: ModelSpec): String =
    describe(model, Some(spec))

  private def describe(model: ChatModel, spec: Option[ModelSpec]): String =
    s"${model.ref} — ${spec.flatMap(_.displayName).getOrElse(model.modelId)}" +
      (if model.webSearch then " (web search)" else "")

  private def lastPath(atcDir: Path): Path = atcDir / "last-model"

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
