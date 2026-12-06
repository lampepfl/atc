package atc.config

import atc.{Debug, TextFiles, Threads}
import atc.concurrent.StateRef
import atc.platform.OwnerOnlyFiles
import atc.platform.PlatformPath./

import upickle.default.*

import java.nio.file.{Files, Path}
import java.time.Duration
import java.util.Locale
import java.util.concurrent.{CompletableFuture, ExecutionException, TimeUnit, TimeoutException}
import java.util.concurrent.locks.ReentrantLock
import scala.util.control.NonFatal

/** One model resolved against its provider: everything a client adapter needs
  * to talk to it. */
final case class ModelSpec(
  /** The provider's name in the config (`providers` key). */
  provider: String,
  /** The model's alias within that provider (`models` key). */
  alias: String,
  /** The wire protocol (`ProviderConfig.api`). */
  api: String,
  /** The id the provider knows the model by. */
  modelId: String,
  baseUrl: Option[String],
  /** The resolved key, if the config supplies one. */
  apiKey: Option[String],
  /** The model's own settings (web search, reasoning, limits). */
  settings: ModelConfig,
  /** The provider's extra request headers (`ProviderConfig.headers`, resolved). */
  headers: Map[String, String] = Map.empty,
  /** The provider's way to ask for and return reasoning (`ProviderConfig.reasoningStyle`). */
  reasoningStyle: Option[ReasoningStyle] = None,
):
  /** The unambiguous name of this model, `provider/alias`. */
  def ref: String = s"$provider/$alias"
  /** Optional human-facing name; model identity and lookup never use it. */
  def displayName: Option[String] = settings.displayName

  /** The model `id` of this spec's provider, as the provider lists it: named by its id. */
  def listed(id: String, settings: ModelConfig): ModelSpec = copy(alias = id, modelId = id, settings = settings)

  /** Redact the API key from diagnostics. */
  override def toString: String =
    s"ModelSpec($ref, api=$api, model=$modelId, url=${baseUrl.getOrElse("default")}, " +
      s"key=${if apiKey.isDefined then "<set>" else "<from environment>"})"

/** Every model: the configured ones in a stable order (provider, then alias),
  * then those of the providers that list none, as each provider lists them.
  *
  * A configured model is named by its bare `alias`, or by `provider/alias` when
  * several providers use the same alias; [[label]] gives the shortest
  * unambiguous name and [[find]] accepts either spelling (case-insensitively).
  * A listed model is named `provider/model-id`; [[find]] also accepts its bare
  * id when no configured alias and no other listed model has it.
  *
  * A provider's list is fetched by `discover` at most once per catalog: by
  * [[refresh]] in the background, or when [[models]] needs it. A lookup never
  * fetches: until a list arrives it uses the list `store` kept from an earlier
  * session, and takes a `provider/model-id` it does not know as given; so do
  * lookups after a failed fetch, which is otherwise ignored: the provider keeps
  * its stored list, if any.
  */
final class ModelCatalog(
  val configured: List[ModelSpec],
  /** Providers without configured models, each as a spec with an empty alias
    * and model id and the default settings: what `discover` receives. */
  val discoverable: List[ModelSpec],
  discover: Option[ModelSpec => List[ModelSpec]] = None,
  store: Option[ModelListStore] = None,
  /** How long [[models]] waits for the lists being fetched. */
  listWait: Duration = ModelCatalog.ListWait,
  /** Every configured provider's name, turned off or not: [[find]] reads a reference that
    * starts with one and `/` as naming that provider's model. */
  providerNames: Set[String] = Set.empty,
  /** Metadata for models whose provider reports none, filled in as a model
    * leaves this catalog. Presets are applied here, on the way out, and never
    * before `store` keeps a provider's list: a stored list holds only what the
    * provider itself said, so a corrected preset takes effect at once instead
    * of staying frozen in the cache of an earlier session. */
  presets: ModelPresets = ModelPresets.none,
):
  private def lower(s: String) = s.toLowerCase(Locale.ROOT)

  private val providers: Set[String] = providerNames ++ configured.map(_.provider) ++ discoverable.map(_.provider)

  private lazy val configuredRefs: Set[String] = configured.map(_.ref).toSet

  private lazy val aliasCount: Map[String, Int] =
    configured.groupMapReduce(m => lower(m.alias))(_ => 1)(_ + _)

  /** The lists kept from earlier sessions, read once. */
  private lazy val stored: Map[String, List[ModelSpec]] = store.fold(Map.empty)(_.load(discoverable))

  /** This session's fetches by provider name, `None` for one that failed. */
  private val fetches = StateRef(Map.empty[String, CompletableFuture[Option[List[ModelSpec]]]])

  private def fetching(provider: ModelSpec): Option[CompletableFuture[Option[List[ModelSpec]]]] =
    discover.map: list =>
      def fetch(): Option[List[ModelSpec]] =
        try
          val models = list(provider)
          store.foreach(_.save(provider, models))
          Some(models)
        catch
          case NonFatal(e) =>
            Debug.log(s"could not list the models of ${provider.provider}: ${Debug.describe(e)}")
            None
      val (future, shouldLaunch) = fetches.modify: current =>
        current.get(provider.provider) match
          case Some(existing) => (current, (existing, false))
          case None =>
            val created = CompletableFuture[Option[List[ModelSpec]]]()
            (current.updated(provider.provider, created), (created, true))
      if shouldLaunch then
        ModelCatalog.Listing.execute: () =>
          try future.complete(fetch())
          catch
            case NonFatal(e) => future.completeExceptionally(e)
            case e: InterruptedException =>
              future.completeExceptionally(e)
              Thread.currentThread().interrupt()
            case e: scala.util.control.ControlThrowable =>
              future.completeExceptionally(e)
              throw e
            case e: Error =>
              future.completeExceptionally(e)
              throw e
      future

  /** The finished fetch of `provider`, if any (ignoring exceptionally completed futures). */
  private def fetched(provider: ModelSpec): Option[Option[List[ModelSpec]]] =
    fetches.get.get(provider.provider).filter(f => f.isDone && !f.isCompletedExceptionally).map(_.join())

  /** The newest list of `provider` known without waiting: this session's, else the stored one. */
  private def known(provider: ModelSpec): Option[List[ModelSpec]] =
    fetched(provider).flatten.orElse(stored.get(provider.provider))

  /** Start fetching every provider's list in the background; returns at once. */
  def refresh(): Unit = discoverable.foreach(fetching)

  /** Start fetching every provider's list in the background and invoke `onDone` once when all finish. */
  def refreshAsync(onDone: () => Unit): Unit =
    val pending = discoverable.flatMap(fetching)
    if pending.nonEmpty then
      val _ = CompletableFuture.allOf(pending*).whenComplete((_, _) => onDone())

  /** Every model known without waiting for network discovery: configured models plus each
    * provider's newest fetched or previously cached list. */
  def knownModels: List[ModelSpec] = available

  /** Every model, waiting up to `listWait` for the fetches of this session. A fetch that failed
    * or has not finished by then leaves the stored list; one that finishes later is used from then on. */
  def models: List[ModelSpec] =
    val pending = discoverable.flatMap(fetching)
    try CompletableFuture.allOf(pending*).get(listWait.toMillis, TimeUnit.MILLISECONDS)
    catch
      case _: TimeoutException => Debug.log(s"model lists still loading after ${listWait.toSeconds} s")
      case e: ExecutionException => Debug.log(s"model list fetch failed: ${Debug.describe(e)}")
      case _: InterruptedException => Thread.currentThread().interrupt()
    available

  /** Every model known without waiting: the configured ones, then each provider's newest list,
    * before preset metadata enrichment. */
  private def rawAvailable: List[ModelSpec] =
    configured ++ discoverable.flatMap(known(_).getOrElse(Nil))

  /** Every model known without waiting, enriched with preset metadata. */
  private def available: List[ModelSpec] =
    rawAvailable.map(presets.apply)

  /** The shortest name that identifies `m` on its own. */
  def label(m: ModelSpec): String =
    if !configuredRefs.contains(m.ref) || aliasCount.getOrElse(lower(m.alias), 0) > 1 then m.ref else m.alias

  /** The labels of every model known without waiting for a list, for Tab completion.
    * Labels depend only on provider/alias identity, so preset enrichment is skipped. */
  def labels: List[String] = rawAvailable.map(label)

  /** The model a reference names, without waiting for a list. Throws `IllegalArgumentException`
    * naming the configured models when it matches none, or both candidates when a name is
    * ambiguous. A reference that starts with a provider's name and `/` names a model of that
    * provider only, never a listed id of another one. */
  def find(reference: String): ModelSpec = presets(found(reference))

  private def found(reference: String): ModelSpec =
    val trimmed = reference.trim
    val wanted = lower(trimmed)
    if wanted.isEmpty then throw IllegalArgumentException("No model given")
    findConfigured(reference, wanted).getOrElse {
      provided(wanted) match
        case Some((provider, id)) =>
          known(provider).flatMap(_.find(m => lower(m.alias) == id)).getOrElse {
            if fetched(provider).exists(_.isDefined) then throw unknown(reference)
            val rawId = trimmed.drop(trimmed.indexOf('/') + 1).trim
            provider.listed(rawId, provider.settings)
          }
        case None if providers.exists(p => wanted.startsWith(lower(p) + "/")) => throw unknown(reference)
        case None =>
          discoverable.flatMap(known(_).getOrElse(Nil)).filter(m => lower(m.alias) == wanted) match
            case one :: Nil => one
            case Nil => throw unknown(reference)
            case many => throw ambiguous(reference, many)
    }

  private def findConfigured(reference: String, wanted: String): Option[ModelSpec] =
    configured.find(m => lower(m.ref) == wanted).orElse {
      configured.filter(m => lower(m.alias) == wanted) match
        case Nil => None
        case one :: Nil => Some(one)
        case many => throw ambiguous(reference, many)
    }

  /** The discoverable provider a `provider/model-id` reference names, with the trimmed lowercase id. */
  private def provided(wanted: String): Option[(ModelSpec, String)] =
    discoverable.collectFirst:
      case p if wanted.startsWith(lower(p.provider) + "/") =>
        val id = wanted.drop(lower(p.provider).length + 1).trim
        Option.when(id.nonEmpty)(p -> id)
    .flatten

  /** Names the configured models; listed ones can be too many to name. */
  private def unknown(reference: String) =
    val known = if configured.isEmpty then "(none)" else configured.map(label).mkString(", ")
    val lists =
      if discoverable.isEmpty then ""
      else s"; ${discoverable.map(_.provider).mkString(", ")} list their own (see /models)"
    IllegalArgumentException(s"Unknown model '${reference.trim}'. Configured: $known$lists")

  private def ambiguous(reference: String, many: List[ModelSpec]) =
    IllegalArgumentException(
      s"Ambiguous model '${reference.trim}': defined by ${many.map(_.ref).mkString(" and ")}. Use the full name."
    )

  /** The model used when the config and the command line name none. */
  def default: ModelSpec =
    rawAvailable.headOption.map(presets.apply).orElse(models.headOption).getOrElse(
      throw IllegalArgumentException(
        "No model is available. Set up a provider: start atc in a terminal while there is no " +
          "~/.atc/config.json, or add one under \"providers\" in that file."
      )
    )

object ModelCatalog:
  /** Long enough for an HTTP listing (`Providers.ListTimeout`); Claude Code's can take minutes. */
  val ListWait: Duration = Duration.ofSeconds(30)

  /** Where the fetches run: virtual threads let every provider listing block on HTTP or
    * a CLI without holding platform threads. */
  private val Listing = Threads.virtualExecutor("atc-model-list")

  /** Resolve every model of every provider. A provider's `${VAR}` key is
    * resolved through `keys` (a project's `.atc/keys.properties`, then the global one)
    * and then the environment. A provider without models is listed through
    * `discover` when it can be reached: not `echo`, and not one whose configured
    * key is unset. */
  def from(
    config: Config,
    keys: KeyBindings = KeyBindings.empty,
    discover: Option[ModelSpec => List[ModelSpec]] = None,
    store: Option[ModelListStore] = None,
    presets: ModelPresets = ModelPresets.builtin,
  ): ModelCatalog =
    val defaults = ModelConfig(webSearch = config.webSearch)
    val providers = config.providers.toList.sortBy(_._1).filter(_._2.enabled).map: (name, p) =>
      (
        p,
        ModelSpec(name, "", p.api.getOrElse(""), "", p.url, keys.apiKey(p), defaults, keys.headers(p), p.reasoningStyle)
      )
    val configured = providers.flatMap: (p, endpoint) =>
      p.models.toList.sortBy(_._1).filter(_._2.enabled).map: (alias, m) =>
        endpoint.copy(
          alias = alias,
          modelId = m.name.getOrElse(alias),
          settings = m.copy(webSearch = m.webSearch.orElse(config.webSearch))
        )
    val discoverable = providers.collect:
      case (p, endpoint)
          if p.models.isEmpty && !ProviderConfig.canonicalApi(endpoint.api).contains("echo") &&
            (endpoint.apiKey.isDefined || (p.key.isEmpty && p.keyEnv.isEmpty)) => endpoint
    ModelCatalog(
      configured,
      discoverable,
      discover,
      store,
      providerNames = config.providers.keySet,
      presets = presets,
    )

  /** The provider `name` as an endpoint whose models can be listed, whatever models it
    * configures and whether it is on; `None` when its key is not bound. */
  def endpoint(name: String, provider: ProviderConfig, keys: KeyBindings): Option[ModelSpec] =
    val api = provider.api.getOrElse("")
    val apiKey = keys.apiKey(provider)
    Option.when(
      !ProviderConfig.canonicalApi(api).contains("echo") &&
        (apiKey.isDefined || (provider.key.isEmpty && provider.keyEnv.isEmpty))
    )(
      ModelSpec(name, "", api, "", provider.url, apiKey, ModelConfig(), keys.headers(provider), provider.reasoningStyle)
    )

/** The model lists providers returned, kept in one JSON file (`~/.atc/model-lists.json`)
  * so that a session can name and describe listed models before fetching them
  * again. A list is used again only for a provider of the same name, api and url;
  * the current defaults (`webSearch`) apply to it, not the ones it was saved with.
  * A file that cannot be read or written is only a missing list. */
final class ModelListStore(path: Path):
  import ModelListStore.*

  private def all(): Map[String, Saved] =
    try read[Map[String, Saved]](Files.readString(path).nn)
    catch case NonFatal(_) => Map.empty

  def load(provider: ModelSpec): Option[List[ModelSpec]] = load(List(provider)).get(provider.provider)

  /** The stored lists of `providers` by provider name, from one reading of the file. */
  def load(providers: List[ModelSpec]): Map[String, List[ModelSpec]] =
    val saved = all()
    val found =
      for
        p <- providers
        list <- saved.get(p.provider)
        if sameApi(list.api, p.api) && list.url == p.baseUrl
      yield p.provider -> list.models.map(m => p.listed(m.id, m.settings.copy(webSearch = p.settings.webSearch)))
    found.toMap

  private def sameApi(savedApi: String, currentApi: String): Boolean =
    ProviderConfig.canonicalApi(savedApi).getOrElse(savedApi) ==
      ProviderConfig.canonicalApi(currentApi).getOrElse(currentApi)

  def save(provider: ModelSpec, models: List[ModelSpec]): Unit =
    ModelListStore.saveLock.lock()
    try
      val saved =
        Saved(provider.api, provider.baseUrl, models.map(m => Model(m.modelId, m.settings.copy(webSearch = None))))
      val text = write(all().updated(provider.provider, saved))
      OwnerOnlyFiles.replace(path, TextFiles.strictUtf8(text), keepPermissions = false)
    catch case NonFatal(_) => ()
    finally ModelListStore.saveLock.unlock()

object ModelListStore:
  private val saveLock = ReentrantLock()
  private final case class Model(id: String, settings: ModelConfig) derives ReadWriter
  private final case class Saved(api: String, url: Option[String], models: List[Model]) derives ReadWriter

  /** `model-lists.json` in `atcDir`. */
  def in(atcDir: Path): ModelListStore = ModelListStore(atcDir / "model-lists.json")

  /** `~/.atc/model-lists.json`. */
  def global: ModelListStore = in(Config.globalDir)
