package atc.config

import atc.{Debug, Threads}
import atc.concurrent.StateRef

import java.time.Duration
import java.util.Locale
import java.util.concurrent.{CompletableFuture, ConcurrentHashMap, ExecutionException, TimeUnit, TimeoutException}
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
  * Automatic discovery runs once per provider. [[refetch]] explicitly requests a fresh
  * listing, including for providers with configured models. A lookup never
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
  configuredEndpoints: List[ModelSpec] = Nil,
  listings: ModelCatalog.Listings = ModelCatalog.Listings(),
  missingKeys: Set[String] = Set.empty,
):
  import ModelCatalog.{Listing, RefreshResult}

  private def lower(s: String) = s.toLowerCase(Locale.ROOT)

  private val providers: Set[String] = providerNames ++ configured.map(_.provider) ++ discoverable.map(_.provider)

  private lazy val configuredRefs: Set[String] = configured.map(_.ref).toSet

  private lazy val aliasCount: Map[String, Int] =
    configured.groupMapReduce(m => lower(m.alias))(_ => 1)(_ + _)

  /** Manual refresh also updates the metadata behind an explicit shortlist. */
  val refreshable: List[ModelSpec] = (discoverable ++ configuredEndpoints).sortBy(_.provider)

  /** Monotonic version incremented whenever a provider listing or failure is recorded. */
  def listingVersion: Long = listings.version

  /** Availability is advisory. Cached data alone says nothing about the current session. */
  def providerUnavailable(name: String): Option[String] =
    if missingKeys.contains(name) then Some("missing key")
    else Option.when(listings.state.get.failed.contains(name))("model list failed")

  def modelUnavailable(provider: String, modelId: String): Option[String] =
    providerUnavailable(provider).orElse:
      listings.state.get.latest.get(provider).collect:
        case listing if !listing.ids.contains(lower(modelId)) => "not listed by provider"

  def unavailable(spec: ModelSpec): Option[String] = modelUnavailable(spec.provider, spec.modelId)

  /** Keep the last successful list through a failed request and while a retry is running. */
  private[atc] def recordListing(name: String, result: Option[List[ModelSpec]]): Unit =
    listings.state.update: s =>
      result match
        case Some(models) =>
          s.copy(
            version = s.version + 1L,
            latest = s.latest.updated(name, Listing(models)),
            failed = s.failed - name,
          )
        case None =>
          s.copy(version = s.version + 1L, failed = s.failed + name)

  private lazy val stored = store.fold(Map.empty[String, Listing]): cache =>
    cache.load(refreshable).map((name, models) => name -> Listing(models))

  private def fetching(provider: ModelSpec, force: Boolean = false): Option[CompletableFuture[Option[Int]]] =
    discover.map: list =>
      def fetch(): Option[Int] =
        try
          val models = list(provider)
          store.foreach(_.save(provider, models))
          recordListing(provider.provider, Some(models))
          Some(models.size)
        catch
          case NonFatal(e) =>
            recordListing(provider.provider, None)
            Debug.log(s"could not list the models of ${provider.provider}: ${Debug.describe(e)}")
            None

      listings.fetches.compute(
        provider.provider,
        (_, previous) =>
          if previous != null && (!force || !previous.isDone) then previous
          else CompletableFuture.supplyAsync(() => fetch(), ModelCatalog.ListingExecutor)
      ).nn

  private def latest(name: String): Option[Listing] =
    listings.state.get.latest.get(name).orElse(stored.get(name))

  /** Project and granting catalogs share discovery, but each retains its own web-search policy. */
  private def known(provider: ModelSpec): List[ModelSpec] =
    latest(provider.provider).fold(Nil): listing =>
      listing.models.mapConserve: model =>
        if model.settings.webSearch == provider.settings.webSearch then model
        else model.copy(settings = model.settings.copy(webSearch = provider.settings.webSearch))

  /** Keep aliases and user settings. Only fill missing facts about a configured model. */
  private def enriched(spec: ModelSpec): ModelSpec =
    val metadata =
      if configuredRefs.contains(spec.ref) then latest(spec.provider).flatMap(_.byId.get(lower(spec.modelId)))
      else None
    presets(metadata.fold(spec)(m => spec.copy(settings = ModelPresets.fill(spec.settings, m))))

  /** Reuse a pending request, but never a completed one. Failed requests leave the last good list in place. */
  def refetch(name: String = ""): Either[String, CompletableFuture[RefreshResult]] =
    val targets = refreshable.filter(p => name.isEmpty || p.provider.equalsIgnoreCase(name))
    val pending = targets.flatMap(p => fetching(p, force = true).map(p.provider -> _))
    if pending.isEmpty then
      if name.isEmpty then Left("No enabled providers are available to refresh.")
      else Left(s"Cannot refresh '$name'. Check the provider name, enabled status and credentials.")
    else
      val complete = CompletableFuture.allOf(pending.map(_._2)*).nn
      val report = complete.handle[RefreshResult]: (_, _) =>
        val counts = pending.map: (provider, future) =>
          provider -> (if future.isCompletedExceptionally then None else future.join())
        RefreshResult(counts)
      Right(report.nn)

  /** Start fetching every provider's list in the background; returns at once. */
  def refresh(): Unit = discoverable.foreach(p => fetching(p))

  /** Publish each provider as it finishes, so a slow CLI cannot delay other availability updates. */
  def refreshAsync(onUpdate: () => Unit): Unit =
    discoverable.flatMap(p => fetching(p)).foreach: pending =>
      val _ = pending.whenComplete((_, _) => onUpdate())

  /** Every model known without waiting for network discovery: configured models plus each
    * provider's newest fetched or previously cached list. */
  def knownModels: List[ModelSpec] = available

  /** Every model, waiting up to `listWait` for the fetches of this session. A fetch that failed
    * or has not finished by then leaves the stored list; one that finishes later is used from then on. */
  def models: List[ModelSpec] =
    val pending = discoverable.flatMap(p => fetching(p))
    try CompletableFuture.allOf(pending*).get(listWait.toMillis, TimeUnit.MILLISECONDS)
    catch
      case _: TimeoutException => Debug.log(s"model lists still loading after ${listWait.toSeconds} s")
      case e: ExecutionException => Debug.log(s"model list fetch failed: ${Debug.describe(e)}")
      case _: InterruptedException => Thread.currentThread().interrupt()
    available

  /** Every model known without waiting: the configured ones, then each provider's newest list,
    * before preset metadata enrichment. */
  private def rawAvailable: List[ModelSpec] =
    configured ++ discoverable.flatMap(known)

  /** Every model known without waiting, enriched with preset metadata. */
  private def available: List[ModelSpec] =
    rawAvailable.map(enriched)

  /** The shortest name that identifies `m` on its own. */
  def label(m: ModelSpec): String =
    if !configuredRefs.contains(m.ref) || aliasCount.getOrElse(lower(m.alias), 0) > 1 then m.ref else m.alias

  /** The labels of every model known without waiting for a list, for Tab completion.
    * Labels depend only on provider/alias identity, so preset enrichment is skipped. */
  def labels: List[String] = rawAvailable.map(label)

  /** The shortest label for `reference` without preset enrichment, or `None` when unknown. */
  private[atc] def labelFor(reference: String): Option[String] =
    try Some(label(found(reference)))
    catch case _: IllegalArgumentException => None

  /** The model a reference names, without waiting for a list. Throws `IllegalArgumentException`
    * naming the configured models when it matches none, or both candidates when a name is
    * ambiguous. A reference that starts with a provider's name and `/` names a model of that
    * provider only, never a listed id of another one. */
  def find(reference: String): ModelSpec = enriched(found(reference))

  private def found(reference: String): ModelSpec =
    val trimmed = reference.trim
    val wanted = lower(trimmed)
    if wanted.isEmpty then throw IllegalArgumentException("No model given")
    findConfigured(reference, wanted).getOrElse {
      provided(wanted) match
        case Some((provider, id)) =>
          known(provider).find(m => lower(m.alias) == id).getOrElse {
            if listings.state.get.latest.contains(provider.provider) then throw unknown(reference)
            val rawId = trimmed.drop(trimmed.indexOf('/') + 1).trim
            provider.listed(rawId, provider.settings)
          }
        case None if providers.exists(p => wanted.startsWith(lower(p) + "/")) => throw unknown(reference)
        case None =>
          discoverable.flatMap(known).filter(m => lower(m.alias) == wanted) match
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
    rawAvailable.headOption.map(enriched).orElse(models.headOption).getOrElse(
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
  private val ListingExecutor = Threads.virtualExecutor("atc-model-list")

  private final case class Listing(models: List[ModelSpec]):
    lazy val byId: Map[String, ModelConfig] =
      models.iterator.map(m => m.modelId.toLowerCase(Locale.ROOT) -> m.settings).toMap
    lazy val ids: Set[String] = byId.keySet

  private[ModelCatalog] final case class ListingState(
    version: Long = 0L,
    latest: Map[String, Listing] = Map.empty,
    failed: Set[String] = Set.empty,
  )

  /** Shared only by the two catalogs of one configuration snapshot. Project layers cannot change endpoints. */
  final class Listings:
    private[ModelCatalog] val fetches = ConcurrentHashMap[String, CompletableFuture[Option[Int]]]()
    private[ModelCatalog] val state = StateRef(ListingState())
    def version: Long = state.get.version

  final case class RefreshResult(counts: List[(String, Option[Int])]):
    val failed: List[String] = counts.collect { case (provider, None) => provider }
    def message: String =
      val refreshed = counts.collect { case (provider, Some(n)) => s"$provider ($n)" }
      val success = Option.when(refreshed.nonEmpty)(s"Refreshed models: ${refreshed.mkString(", ")}.")
      val failure = Option.when(failed.nonEmpty)(s"Could not refresh ${failed.mkString(", ")}. Kept previous lists.")
      List(success, failure).flatten.mkString(" ")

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
    listings: Listings = Listings(),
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
    val (listable, skipped) = providers.partition((p, spec) => canList(p, spec.apiKey))
    val missingKeys = skipped.collect:
      case (_, spec) if !ProviderConfig.canonicalApi(spec.api).contains("echo") => spec.provider
    val (automatic, manual) = listable.partition(_._1.models.isEmpty)
    ModelCatalog(
      configured,
      automatic.map(_._2),
      discover,
      store,
      providerNames = config.providers.keySet,
      presets = presets,
      configuredEndpoints = manual.map(_._2),
      listings = listings,
      missingKeys = missingKeys.toSet,
    )

  private[atc] def canList(provider: ProviderConfig, apiKey: Option[String]): Boolean =
    !provider.api.flatMap(ProviderConfig.canonicalApi).contains("echo") &&
      (apiKey.isDefined || (provider.key.isEmpty && provider.keyEnv.isEmpty))

  /** The provider `name` as an endpoint whose models can be listed, whatever models it
    * configures and whether it is on; `None` when its key is not bound. */
  def endpoint(name: String, provider: ProviderConfig, keys: KeyBindings): Option[ModelSpec] =
    val api = provider.api.getOrElse("")
    val apiKey = keys.apiKey(provider)
    Option.when(canList(provider, apiKey))(
      ModelSpec(name, "", api, "", provider.url, apiKey, ModelConfig(), keys.headers(provider), provider.reasoningStyle)
    )
