package atc.config

import java.net.{URI, URISyntaxException}
import java.nio.file.Path
import java.util.Locale
import scala.collection.mutable

/** Configuration mutations performed by `/providers`. Updates target the layer
  * owning the longest matching key prefix (because layers merge each model entry
  * atomically, writing a partial entry into another layer would shadow the original).
  * Removals apply to every file-backed layer defining the key ([[files]]). */
object ProviderEdits:
  /** JSON member update (`Some`) or removal (`None`) at `path`. */
  final case class Edit(path: List[String], value: Option[ujson.Value])

  /** Model candidate presented by `/providers`: an explicit config entry or a discovered model. */
  enum Choice:
    case Configured(alias: String, model: ModelConfig)
    case Listed(spec: ModelSpec)

    /** Configured models are selected by alias, discovered models by their provider ID. */
    def id: String = this match
      case Configured(alias, _) => alias
      case Listed(spec) => spec.modelId

    def matches(model: ModelSpec): Boolean = this match
      case Configured(alias, _) => model.alias == alias
      case Listed(spec) => model.modelId == spec.modelId

  /** Enable or disable `provider`; enabling removes the key since enabled is the default. */
  def setEnabled(provider: String, on: Boolean): List[Edit] =
    List(Edit(List("providers", provider, "enabled"), Option.when(!on)(ujson.False)))

  /** Clear explicit model entries so the provider falls back to dynamic model discovery. */
  def showAll(provider: String): List[Edit] = List(Edit(List("providers", provider, "models"), None))

  /** Delete `provider`, with its model entries and settings, from every file naming it. */
  def remove(provider: String): List[Edit] = List(Edit(List("providers", provider), None))

  /** Configured model entries sorted by alias, followed by unconfigured discovered models. */
  def choices(provider: ProviderConfig, listed: List[ModelSpec]): List[Choice] =
    val configured = provider.models.toList.sortBy(_._1)
    val named = configured.map((alias, m) => m.name.getOrElse(alias)).toSet
    configured.map(Choice.Configured(_, _)) ++ listed.filterNot(s => named.contains(s.modelId)).map(Choice.Listed(_))

  /** Human-readable summary of enabled models for a `/providers` menu row. */
  def offered(provider: ProviderConfig, listed: List[ModelSpec]): String =
    val on = provider.models.count(_._2.enabled)
    val all = choices(provider, listed).size
    if on == all then s"$on model${if on == 1 then "" else "s"} on"
    else s"$on of $all model${if all == 1 then "" else "s"} on"

  private val LineBreaks = "[\r\n]+".r
  private val ProviderNameRegex = "[A-Za-z][A-Za-z0-9._-]*".r

  /** Validate a custom provider name against syntax rules, `existingProviders`, and all built-in
    * [[ProviderPreset]] names (case-insensitively) so custom servers cannot hijack preset metadata. */
  def validateProviderName(raw: String, existingProviders: Set[String] = Set.empty): Either[String, String] =
    val name = raw.trim
    if !ProviderNameRegex.matches(name) then
      Left(s"'$name' cannot be a provider name: start with a letter, then letters, digits, '.', '_' or '-'.")
    else if ProviderPreset.all.exists(_.name.equalsIgnoreCase(name)) then
      Left(s"Provider name '$name' is taken by a built-in preset; choose another.")
    else if existingProviders.exists(_.equalsIgnoreCase(name)) then
      Left(s"Provider name '$name' is already taken; choose another.")
    else Right(name)

  /** Validate an HTTP or HTTPS provider base URL, trimming whitespace and trailing `/`. */
  def validateHttpUrl(raw: String): Either[String, String] =
    val url = raw.trim.stripSuffix("/")
    val valid =
      try
        val uri = URI(url)
        Option(uri.getScheme).exists(s => s.equalsIgnoreCase("http") || s.equalsIgnoreCase("https")) &&
        Option(uri.getHost).exists(_.nonEmpty) && uri.getRawUserInfo == null &&
        (uri.getPort == -1 || (uri.getPort >= 1 && uri.getPort <= 65535))
      catch case _: URISyntaxException => false
    if valid then Right(url) else Left("Enter a valid http or https URL without embedded credentials.")

  /** Compute the minimal set of edits leaving exactly `chosen` enabled: existing entries
    * toggle `enabled`, while newly chosen discovered models materialize as full entries. */
  def shortlist(providerName: String, provider: ProviderConfig, choices: List[Choice], chosen: Set[Choice])
    : List[Edit] =
    val models = List("providers", providerName, "models")
    val takenLower = mutable.Set.from(provider.models.keysIterator.map(_.toLowerCase(Locale.ROOT)))
    choices.flatMap:
      case c @ Choice.Configured(alias, m) =>
        val on = chosen.contains(c)
        Option.when(on != m.enabled)(Edit(models :+ alias :+ "enabled", Option.when(!on)(ujson.False)))
      case c @ Choice.Listed(spec) if chosen.contains(c) =>
        val alias = aliasForLower(spec.modelId, takenLower)
        takenLower += alias.toLowerCase(Locale.ROOT)
        Some(Edit(models :+ alias, Some(entry(alias, spec))))
      case _ => None

  /** An alias for a listed id: aliases cannot contain `/` or control characters,
    * so an OpenRouter id such as `vendor/model` becomes `model`, or `vendor-model`
    * when taken (compared case-insensitively to match config validation). */
  def aliasFor(id: String, taken: Set[String]): String =
    aliasForLower(id, taken.map(_.toLowerCase(Locale.ROOT)))

  private def aliasForLower(id: String, takenLower: collection.Set[String]): String =
    val cleaned = id.filterNot(_.isControl).trim
    val tail = cleaned.split('/').lastOption.map(_.trim).getOrElse("")
    val dashed = cleaned.replace('/', '-').trim
    val base = if dashed.nonEmpty then dashed else "model"
    val candidates = LazyList(tail, base) ++ LazyList.from(2).map(n => s"$base-$n")
    candidates.find(a => a.nonEmpty && !a.contains('/') && !takenLower.contains(a.toLowerCase(Locale.ROOT))).get

  private def entry(alias: String, spec: ModelSpec): ujson.Value =
    val s = spec.settings
    val displayName = s.displayName.map(LineBreaks.replaceAllIn(_, " ").trim).filter(_.nonEmpty)
    val efforts = s.efforts.map(ModelConfig.normalizeEfforts)
    val reasoning = s.reasoning.flatMap(ModelConfig.normalizeEffort).filter(r => efforts.forall(_.contains(r)))
    ujson.Obj.from(
      Option.when(alias != spec.modelId)("name" -> ujson.Str(spec.modelId)).toList ++
        displayName.map("displayName" -> ujson.Str(_)) ++
        s.contextWindow.map(t => "contextWindow" -> t.toJson) ++
        efforts.map(e => "efforts" -> ujson.Arr.from(e.map(ujson.Str(_)))) ++
        // The default effort the list reported, which the listed model starts with; validation
        // refuses a level the config does not know or that is not in `efforts`.
        reasoning.map("reasoning" -> ujson.Str(_)) ++
        s.thinking.map("thinking" -> ujson.Bool(_))
    )

  /** Owning layer for `path`: the highest-precedence file-backed layer containing the
    * longest prefix of `path` (at least `providers.<name>`). Granting-only provider fields
    * (`url`, `key`, `keyEnv`, `api`, `headers`, `reasoningStyle`) always target a granting layer. */
  def owner(layers: List[ConfigLayer], path: List[String]): Option[ConfigLayer] =
    val grantsOnly = path match
      case "providers" :: _ :: field :: _ => field != "models" && field != "enabled"
      case _ => false
    layers.reverseIterator
      .filter(l => l.origin != Origin.Session && (!grantsOnly || l.origin.grants))
      .map(l => l -> depth(l.json, path))
      .filter(_._2 >= 2)
      .maxByOption(_._2)
      .map(_._1)

  /** Target config files for `edit`. Updates write to the [[owner]] layer's file;
    * removals write to every file-backed layer defining the key because `models` and
    * `enabled` merge across layers. An in-memory template layer maps to `global`. */
  def files(layers: List[ConfigLayer], edit: Edit, global: Path): List[Path] =
    val fileLayers = layers.filter(_.origin != Origin.Session)
    def file(layer: ConfigLayer) = layer.path.getOrElse(global)
    edit.value match
      case Some(_) => List(owner(fileLayers, edit.path).fold(global)(file))
      case None => fileLayers.filter(l => depth(l.json, edit.path) == edit.path.size).map(file).distinct

  /** Length of the longest matching prefix of `path` present in `json`. */
  private def depth(json: ujson.Value, path: List[String]): Int = (json, path) match
    case (o: ujson.Obj, key :: more) if o.value.contains(key) => 1 + depth(o(key), more)
    case _ => 0
