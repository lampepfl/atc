package atc.config

import atc.{Debug, Resources}
import atc.platform.PlatformPath./

import upickle.default.*

import java.nio.file.{Files, Path}
import java.util.Locale
import java.util.concurrent.ConcurrentHashMap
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
  * `anthropic` are one scope. The catalog shipped with the release uses neither:
  * its entries name a model and nothing else, so the same description applies
  * wherever that model is served. The scopes are there for a user's own
  * `models.json`, where one provider is often exactly what needs correcting. */
final case class PresetMatch(
  name: String,
  provider: Option[String] = None,
  api: Option[String] = None,
) derives ReadWriter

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
  private val sorted: List[ModelPresets.Preset] = presets.sortBy(_.rank)
  private val cache = ConcurrentHashMap[(String, String, String), Option[ModelConfig]]()

  /** `spec` with every missing field the catalog can supply filled in. */
  def apply(spec: ModelSpec): ModelSpec =
    resolved(spec.provider, spec.api, spec.modelId) match
      case None => spec
      case Some(meta) => spec.copy(settings = ModelPresets.fill(spec.settings, meta))

  private def resolved(provider: String, api: String, modelId: String): Option[ModelConfig] =
    if sorted.isEmpty then None
    else
      val key = (provider, api, modelId)
      Option(cache.get(key)).getOrElse:
        val computed = matching(provider, api, modelId) match
          case Nil => None
          case found => Some(merged(found))
        if cache.size() < ModelPresets.MaxCacheEntries then cache.putIfAbsent(key, computed)
        computed

  private def matching(provider: String, api: String, modelId: String): List[ModelPresets.Preset] =
    sorted.filter(_.matches(provider, api, modelId))

  /** The matching entries folded into one metadata record, the most specific
    * winning each field, and everything below an `only` entry dropped. */
  private def merged(found: List[ModelPresets.Preset]): ModelConfig =
    val applicable = found.lastIndexWhere(_.entry.only) match
      case -1 => found
      case cut => found.drop(cut)
    applicable.foldLeft(ModelConfig())((under, preset) => ModelPresets.over(under, preset.entry.metadata))

  private[config] def size: Int = sorted.size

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
  private val SettableSet: Set[String] = Settable.toSet
  private val MaxCacheEntries = 4096

  /** One entry of a catalog, with its `name` compiled and its source ranked
    * (`0` shipped with the release, `1` the user's own). */
  private[config] final case class Preset(entry: PresetEntry, source: Int, pattern: Pattern):
    private val scopedProvider: Option[String] =
      entry.when.provider.map(_.trim).filter(v => v.nonEmpty && v != "*")
    private val canonicalApi: Option[String] =
      entry.when.api.map(_.trim).filter(v => v.nonEmpty && v != "*").map(Preset.canonicalApi)

    /** How much of a model id the pattern requires literally (minimum required literal
      * characters across any alternation, excluding character classes and optional groups)
      * and whether it is free of wildcards/quantifiers. */
    val (literals: Int, isExact: Boolean) = Preset.specificity(entry.when.name)

    /** Ascending priority: the last of a sorted run wins each field it sets. A
      * provider names one entry of the user's own config and so outranks a
      * protocol, which names every provider that speaks it. */
    val rank: (Int, Int, Int, Int, Int) =
      (
        source,
        if scopedProvider.isDefined then 1 else 0,
        if canonicalApi.isDefined then 1 else 0,
        literals,
        if isExact then 1 else 0,
      )

    def matches(provider: String, api: String, modelId: String): Boolean =
      scopedProvider.forall(_.equalsIgnoreCase(provider.trim)) &&
        canonicalApi.forall(_ == Preset.canonicalApi(api)) &&
        matchesId(modelId)

    /** The whole id, or the id without a vendor prefix such as OpenRouter's `z-ai/`. */
    private def matchesId(modelId: String): Boolean =
      val id = modelId.trim
      pattern.matcher(id).matches() || {
        val slash = id.lastIndexOf('/')
        slash >= 0 && pattern.matcher(id.substring(slash + 1)).matches()
      }

  private object Preset:
    def canonicalApi(name: String): String =
      ProviderConfig.canonicalApi(name).getOrElse(name.trim.toLowerCase(Locale.ROOT))

    /** Count guaranteed literal characters in a regex without inflating alternations,
      * character classes, or optional groups, and report whether the pattern is exact. */
    def specificity(regex: String): (Int, Boolean) =
      var i = 0
      val n = regex.length
      var exact = true

      def skipQuantifier(): Boolean =
        var optional = false
        if i < n then
          regex.charAt(i) match
            case '?' | '*' =>
              optional = true
              exact = false
              i += 1
            case '+' =>
              exact = false
              i += 1
            case '{' =>
              exact = false
              val start = i + 1
              while i < n && regex.charAt(i) != '}' do i += 1
              if start < i && regex.charAt(start) == '0' &&
                (start + 1 == i || regex.charAt(start + 1) == ',')
              then optional = true
              if i < n then i += 1
            case _ => ()
        if i < n && (regex.charAt(i) == '?' || regex.charAt(i) == '+') then i += 1
        optional

      def parseBranch(): Int =
        var count = 0
        while i < n && regex.charAt(i) != ')' && regex.charAt(i) != '|' do
          val c = regex.charAt(i)
          val atom =
            if c == '\\' && i + 1 < n then
              val next = regex.charAt(i + 1)
              i += 2
              if next.isLetterOrDigit then
                exact = false
                0
              else if next == '.' || next == '-' || next == '_' then 1
              else 0
            else if c == '[' then
              exact = false
              i += 1
              if i < n && regex.charAt(i) == '^' then i += 1
              if i < n && regex.charAt(i) == ']' then i += 1
              while i < n && regex.charAt(i) != ']' do
                if regex.charAt(i) == '\\' && i + 1 < n then i += 2 else i += 1
              if i < n then i += 1
              0
            else if c == '(' then
              i += 1
              if i + 1 < n && regex.charAt(i) == '?' then
                i += 1
                while i < n && regex.charAt(i) != ':' && regex.charAt(i) != ')' && regex.charAt(i) != '=' &&
                  regex.charAt(i) != '!'
                do i += 1
                if i < n && regex.charAt(i) != ')' then i += 1
              val inner = parseAlternation()
              if i < n && regex.charAt(i) == ')' then i += 1
              inner
            else if c == '.' then
              exact = false
              i += 1
              0
            else if c == '^' || c == '$' then
              i += 1
              0
            else
              i += 1
              if c.isLetterOrDigit || c == '-' || c == '_' then 1 else 0
          val optional = skipQuantifier()
          if !optional then count += atom
        count

      def parseAlternation(): Int =
        var minBranch = parseBranch()
        while i < n && regex.charAt(i) == '|' do
          exact = false
          i += 1
          minBranch = math.min(minBranch, parseBranch())
        minBranch

      val count = parseAlternation()
      (count, exact)

  private def mergeSettable(base: ModelConfig, preferred: ModelConfig, fallback: ModelConfig): ModelConfig =
    base.copy(
      contextWindow = preferred.contextWindow.orElse(fallback.contextWindow),
      efforts = preferred.efforts.orElse(fallback.efforts),
      thinking = preferred.thinking.orElse(fallback.thinking),
      displayName = preferred.displayName.orElse(fallback.displayName),
    )

  /** `base` with the fields it leaves unset taken from `preset`. Only
    * [[Settable]] fields are ever taken, so a catalog cannot change behavior
    * the user did not ask for even if an entry sets something else. */
  private[config] def fill(base: ModelConfig, preset: ModelConfig): ModelConfig =
    mergeSettable(base, base, preset)

  /** `under` with every [[Settable]] field `over` sets replaced by it. */
  private[config] def over(under: ModelConfig, overriding: ModelConfig): ModelConfig =
    mergeSettable(under, overriding, under)

  /** The fields of `metadata` a catalog must not set, by name: reported so that
    * a mistake in a hand-written catalog is visible instead of silently
    * ignored by [[fill]]. `enabled` is left out because its default cannot be
    * told from an explicit `true`. */
  private[config] def unsettable(metadata: ModelConfig): List[String] =
    metadata.productElementNames.zip(metadata.productIterator).collect {
      case (field, Some(_)) if !SettableSet.contains(field) => field
    }.toList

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
        try Some(Preset(entry, source, Pattern.compile(entry.when.name, Pattern.CASE_INSENSITIVE)))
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
    val file = atcDir / FileName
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
