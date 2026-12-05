package atc.config

import atc.{Debug, Resources}

import upickle.default.*

import java.nio.file.{Files, Path}
import java.util.Locale
import java.util.regex.Pattern
import scala.util.control.NonFatal

/** What a catalog entry applies to.
  *
  * `name` is a regular expression matched against the provider's model id: the
  * whole id, ignoring case. An id a provider lists under a vendor prefix
  * (OpenRouter's `z-ai/glm-5.4`) is also tried with that prefix removed, so
  * `glm-5\.4` covers both spellings and no entry needs to spell the prefix out.
  *
  * `provider` and `api` narrow an entry to one provider of the user's config or
  * to one wire protocol. Both are exact names, matched ignoring case, and both
  * default to every provider and every protocol; `"*"` says that explicitly.
  * Protocol names go through [[ProviderConfig.canonicalApi]], so `claude` and
  * `anthropic` are one scope.
  *
  * `baseUrl` narrows an entry to the providers that reach one address, as a
  * regular expression matched against the whole of `ProviderConfig.url`. It is
  * what describes a gateway rather than a vendor: the same model behind
  * OpenRouter and behind its vendor's own endpoint can differ in context
  * window, and a user's own provider pointing at a gateway is named by its
  * address whatever they called it. A provider that configures no `url` is
  * matched by no `baseUrl`. */
final case class PresetMatch(
  name: String,
  provider: Option[String] = None,
  api: Option[String] = None,
  baseUrl: Option[String] = None,
) derives ReadWriter:
  /** Whether this scope is one provider rather than all of them. */
  private[config] def scopesProvider: Boolean = PresetMatch.narrow(provider)
  /** Whether this scope is one protocol rather than all of them. */
  private[config] def scopesApi: Boolean = PresetMatch.narrow(api)
  /** Whether this scope is one address rather than all of them. */
  private[config] def scopesBaseUrl: Boolean = PresetMatch.narrow(baseUrl)

private[config] object PresetMatch:
  def narrow(value: Option[String]): Boolean = value.exists(v => v.trim.nonEmpty && v.trim != "*")

  /** Whether `value` names `actual`, with an absent or `"*"` scope naming everything. */
  def names(value: Option[String], actual: String): Boolean =
    !narrow(value) || value.exists(_.trim.equalsIgnoreCase(actual.trim))

/** One entry of the preset model catalog: the models it describes and the
  * metadata to fill in for them.
  *
  * `metadata` is a [[ModelConfig]], but only the fields that are facts about a
  * model ([[ModelConfig.contextWindow]], [[ModelConfig.displayName]]) or
  * constraints on what the user may choose ([[ModelConfig.efforts]],
  * [[ModelConfig.thinking]]) are ever applied. A catalog never sets a choice
  * the user owns, such as `reasoning` or `webSearch`: see
  * [[ModelPresets.Settable]].
  *
  * `only` drops every lower-priority entry that also matches the model: the way
  * out when a shipped entry is wrong for one model and a user's own catalog has
  * to replace it rather than refine it. */
final case class PresetEntry(
  @upickle.implicits.key("match") when: PresetMatch,
  metadata: ModelConfig,
  only: Boolean = false,
) derives ReadWriter

/** The preset model catalog: metadata for models whose provider reports none.
  *
  * A provider's own model list is the better source and always wins; these
  * presets only fill in what it leaves out, and what the user configures wins
  * over both. Within the catalog the entries that match a model are merged
  * field by field, the more specific one winning each field: one entry can give
  * a model's effort levels for every provider while another corrects its
  * context window on one of them.
  *
  * Specificity is computed, never the order entries are written in: an entry
  * scoped to a provider beats one scoped to a protocol, which beats an unscoped
  * one, and between two entries of the same scope the one whose `name` spells
  * out more of the id wins. A user's own catalog outranks the shipped one
  * whatever either one's specificity, so that an unscoped correction still
  * takes effect over a shipped entry written for one provider. */
final class ModelPresets private[config] (private val presets: List[ModelPresets.Preset]):

  /** `spec` with every missing field the catalog can supply filled in. */
  def apply(spec: ModelSpec): ModelSpec =
    matching(spec) match
      case Nil => spec
      case found => spec.copy(settings = ModelPresets.fill(spec.settings, merged(found)))

  private def matching(spec: ModelSpec): List[ModelPresets.Preset] =
    presets.filter(_.matches(spec.provider, spec.api, spec.modelId, spec.baseUrl)).sortBy(_.rank)

  /** The matching entries folded into one metadata record, the most specific
    * winning each field, and everything below an `only` entry dropped. */
  private def merged(found: List[ModelPresets.Preset]): ModelConfig =
    val applicable = found.lastIndexWhere(_.entry.only) match
      case -1 => found
      case cut => found.drop(cut)
    applicable.foldLeft(ModelConfig())((under, preset) => ModelPresets.over(under, preset.entry.metadata))

  private[config] def size: Int = presets.size

object ModelPresets:
  /** Where the catalog shipped with the release lives on the classpath. */
  private val Resource = "/atc/models.json"

  /** A user's own catalog, read from `~/.atc/models.json`. */
  val FileName = "models.json"

  /** No presets: every model keeps exactly what its provider and the user's config say. */
  val none: ModelPresets = ModelPresets(Nil)

  /** The fields a catalog entry may fill in: facts about a model and the
    * choices it allows, never a choice the user owns. `maxTokens` is not among
    * them on purpose — an output limit would be sent with every request and
    * reserved from the context window, which is a change in behavior rather
    * than a description of the model. */
  val Settable: List[String] = List("contextWindow", "efforts", "thinking", "displayName")

  /** One entry of a catalog, with its `name` compiled and its source ranked
    * (`0` shipped with the release, `1` the user's own). */
  private[config] final case class Preset(
    entry: PresetEntry,
    source: Int,
    pattern: Pattern,
    address: Option[Pattern],
  ):
    /** Ascending priority: the last of a sorted run wins each field it sets. A
      * provider names one entry of the user's own config and so outranks an
      * address, which names a route, which outranks a bare protocol. */
    def rank: (Int, Int, Int, Int, Int) =
      (
        source,
        if entry.when.scopesProvider then 1 else 0,
        if entry.when.scopesBaseUrl then 1 else 0,
        if entry.when.scopesApi then 1 else 0,
        literals,
      )

    /** How much of a model id the pattern spells out literally, as the count of
      * its plainly literal characters: `glm-4\.7-flash` outranks `glm-4\.7`. */
    private def literals: Int =
      entry.when.name.count(c => c.isLetterOrDigit || c == '-' || c == '_')

    def matches(provider: String, api: String, modelId: String, url: Option[String]): Boolean =
      PresetMatch.names(entry.when.provider, provider) && namesApi(api) && namesUrl(url) &&
        matchesId(modelId)

    /** A provider that configures no address is named by no `baseUrl` scope. */
    private def namesUrl(url: Option[String]): Boolean =
      address.forall(p => url.exists(u => p.matcher(u.trim).matches()))

    private def namesApi(api: String): Boolean =
      if !entry.when.scopesApi then true
      else
        def canonical(name: String) =
          ProviderConfig.canonicalApi(name).getOrElse(name.trim.toLowerCase(Locale.ROOT))
        entry.when.api.exists(wanted => canonical(wanted) == canonical(api))

    /** The whole id, or the id without a vendor prefix such as OpenRouter's `z-ai/`. */
    private def matchesId(modelId: String): Boolean =
      val id = modelId.trim
      pattern.matcher(id).matches() || {
        val slash = id.lastIndexOf('/')
        slash >= 0 && pattern.matcher(id.substring(slash + 1)).matches()
      }

  /** `base` with the fields it leaves unset taken from `preset`. Only
    * [[Settable]] fields are ever taken, so a catalog cannot change behavior
    * the user did not ask for even if an entry sets something else. */
  private[config] def fill(base: ModelConfig, preset: ModelConfig): ModelConfig =
    base.copy(
      contextWindow = base.contextWindow.orElse(preset.contextWindow),
      efforts = base.efforts.orElse(preset.efforts),
      thinking = base.thinking.orElse(preset.thinking),
      displayName = base.displayName.orElse(preset.displayName),
    )

  /** `under` with every [[Settable]] field `over` sets replaced by it. */
  private[config] def over(under: ModelConfig, overriding: ModelConfig): ModelConfig =
    under.copy(
      contextWindow = overriding.contextWindow.orElse(under.contextWindow),
      efforts = overriding.efforts.orElse(under.efforts),
      thinking = overriding.thinking.orElse(under.thinking),
      displayName = overriding.displayName.orElse(under.displayName),
    )

  /** The fields of `metadata` a catalog must not set, by name: reported so that
    * a mistake in a hand-written catalog is visible instead of silently
    * ignored by [[fill]]. `enabled` is left out because its default cannot be
    * told from an explicit `true`. */
  private[config] def unsettable(metadata: ModelConfig): List[String] =
    List(
      "name" -> metadata.name.isDefined,
      "webSearch" -> metadata.webSearch.isDefined,
      "reasoning" -> metadata.reasoning.isDefined,
      "reasoningSummary" -> metadata.reasoningSummary.isDefined,
      "maxTokens" -> metadata.maxTokens.isDefined,
      "temperature" -> metadata.temperature.isDefined,
      "webSearchVersion" -> metadata.webSearchVersion.isDefined,
    ).collect { case (field, true) => field }

  /** Whether `entry` fills nothing in: every [[Settable]] field unset. A
    * hand-written entry like this is a mistake — most often a misspelled field
    * name, which the JSON reader ignores without complaint. */
  private[config] def fillsNothing(entry: PresetEntry): Boolean =
    fill(ModelConfig(), entry.metadata) == ModelConfig()

  /** The entries of one catalog document, with unusable ones dropped: an entry
    * whose `name` is not a valid regular expression, and one that fills nothing
    * in. A broken catalog never fails a session; it is reported and skipped. */
  private[config] def compile(entries: List[PresetEntry], source: Int, origin: String): List[Preset] =
    entries.flatMap: entry =>
      val unsettable = ModelPresets.unsettable(entry.metadata)
      if unsettable.nonEmpty then
        Debug.log(s"$origin: ${entry.when.name} sets ${unsettable.mkString(", ")}, which a catalog cannot set")
      if fillsNothing(entry) then
        Debug.log(s"$origin: ${entry.when.name} fills nothing in; check its field names")
        None
      else
        try
          val address = entry.when.baseUrl.filter(u => PresetMatch.narrow(Some(u)))
            .map(Pattern.compile(_, Pattern.CASE_INSENSITIVE))
          Some(Preset(entry, source, Pattern.compile(entry.when.name, Pattern.CASE_INSENSITIVE), address))
        catch
          case NonFatal(e) =>
            Debug.log(s"$origin: '${entry.when.name}' is not a valid pattern (${Debug.message(e)})")
            None

  private def parse(text: String, source: Int, origin: String): List[Preset] =
    try compile(read[List[PresetEntry]](text), source, origin)
    catch
      case NonFatal(e) =>
        Debug.log(s"could not read $origin: ${Debug.describe(e)}")
        Nil

  /** The catalog shipped with the release; empty when the build did not bundle it. */
  private[config] lazy val shipped: List[Preset] =
    Resources.text(Resource).fold(Nil)(parse(_, 0, s"the preset model catalog ($Resource)"))

  /** The shipped catalog, with a user's own `models.json` in `atcDir` layered
    * over it. A user entry wins over every shipped entry, however specific. */
  def load(atcDir: Path): ModelPresets =
    val file = atcDir.resolve(FileName).nn
    val own =
      if !Files.isRegularFile(file) then Nil
      else
        try parse(Files.readString(file).nn, 1, file.toString)
        catch
          case NonFatal(e) =>
            Debug.log(s"could not read $file: ${Debug.describe(e)}")
            Nil
    ModelPresets(shipped ++ own)

  /** The shipped catalog alone. */
  def builtin: ModelPresets = ModelPresets(shipped)

  /** A catalog of `entries`, for tests and for callers that supply their own. */
  def of(entries: List[PresetEntry]): ModelPresets =
    ModelPresets(compile(entries, 0, "a supplied catalog"))

  /** A shipped catalog with a user's own entries over it, as [[load]] builds it. */
  private[config] def layered(shipped: List[PresetEntry], own: List[PresetEntry]): ModelPresets =
    ModelPresets(compile(shipped, 0, "a supplied catalog") ++ compile(own, 1, "a supplied user catalog"))
