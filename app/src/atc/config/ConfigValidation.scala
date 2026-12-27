package atc.config

import atc.Debug
import atc.perms.{Access, MemoryPattern, Mode, NetworkPattern, PathPattern, PermissionRequest}

import java.nio.file.Paths
import java.util.Locale
import scala.util.control.NonFatal

/** Checks that reject a configuration before anything runs, so a typo is reported
  * against the config rather than as a failure much later. */
object ConfigValidation:
  private val ReasoningSummaries = Set("auto", "concise", "detailed")
  private val NotificationChoices = Set("auto", "system", "terminal", "bell", "off")
  private val ApiReferenceChoices = Set("compact", "full")
  private val AnthropicWebSearchVersions = Set("20250305", "20260209")
  /** `2^63` as an exact `Double`; `Long.MaxValue.toDouble` rounds up to this value. */
  private val LongUpperBoundExclusive = 9223372036854775808.0

  private val HeaderTokenPunctuation = "!#$%&'*+-.^_`|~"

  private def isHeaderTokenChar(c: Char): Boolean =
    val alnum =
      (c >= 'a' && c <= 'z') ||
        (c >= 'A' && c <= 'Z') ||
        (c >= '0' && c <= '9')
    alnum || HeaderTokenPunctuation.indexOf(c) >= 0

  /** Whether `name` is a non-empty RFC 9110 HTTP field name (`1*tchar`). */
  private[atc] def isValidHeaderName(name: String): Boolean =
    name.nonEmpty && name.forall(isHeaderTokenChar)

  private def leafField(path: String): String =
    val dot = path.lastIndexOf('.')
    if dot >= 0 then path.substring(dot + 1) else path

  /** Reject settings that would otherwise fail much later, in output slicing,
    * timeout accounting, or provider request construction. Returns `config`. */
  def validate(config: Config): Config =
    requirePositive("maxToolOutputChars", config.maxToolOutputChars)
    requireValid(config.maxToolCalls >= 0, s"maxToolCalls must be non-negative (was ${config.maxToolCalls})")
    requireValid(
      config.autoCompactThreshold.isFinite && config.autoCompactThreshold >= 0 && config.autoCompactThreshold <= 1,
      s"autoCompactThreshold must be between 0 and 1 (0 disables it; was ${config.autoCompactThreshold})"
    )
    requireValid(
      config.compactKeepRatio.isFinite && config.compactKeepRatio >= 0 && config.compactKeepRatio <= 1,
      s"compactKeepRatio must be between 0 and 1 (was ${config.compactKeepRatio})"
    )
    config.executionTimeoutMs.foreach(requirePositive("executionTimeoutMs", _))
    validateAutoReject(config.autoReject, "")
    validateChoice("notifications", config.notifications, NotificationChoices)
    validateChoice("startup", config.startup, Config.StartupChoices)
    validateChoice("apiReference", config.apiReference, ApiReferenceChoices)
    config.effort.foreach(validateEffort("effort", _, allowDefault = true))
    validateMode(config.mode, "")
    config.providers.foreach(validateProvider)
    // Check uniqueness across all configured providers and models (including disabled ones) so
    // enabling an entry later via `/providers` cannot produce an invalid configuration.
    val duplicateProviders =
      config.providers.keys.toList.groupBy(_.toLowerCase(Locale.ROOT)).values.filter(_.size > 1).toList
    requireValid(
      duplicateProviders.isEmpty,
      s"provider names must be unique ignoring case: ${duplicateProviders.flatten.sorted.mkString(", ")}"
    )
    // `model` and `classifiedModel` are not checked here: a model a provider
    // lists may be named before the list is fetched, and the start warns
    // about a name that resolves to nothing instead of refusing to run.
    val allRefs =
      for
        (providerName, provider) <- config.providers.toList
        alias <- provider.models.keys
      yield s"$providerName/$alias"
    val duplicateRefs = allRefs.groupBy(_.toLowerCase(Locale.ROOT)).values.filter(_.size > 1).toList
    requireValid(
      duplicateRefs.isEmpty,
      s"model references must be unique ignoring case: ${duplicateRefs.flatten.sorted.mkString(", ")}"
    )
    config

  /** Reject an invalid `mode` or `autoReject` and identify the layer that defines it.
    * [[Configuration.combine]] validates every layer first, so combining them can assume
    * valid input and a value narrowed away by a stricter layer is still reported. */
  private[config] def validateLayer(layer: ConfigLayer): Unit =
    val where = " " + layer.path.map(_.toString).getOrElse(s"(${layer.origin.label} layer)")
    validateMode(layer.config.mode, where)
    validateAutoReject(layer.config.autoReject, where)

  /** Allowed `autoReject` values in seconds: `0` rejects immediately without prompting,
    * and `1..86400` rejects unanswered prompts after that many seconds (up to one day). */
  val AutoRejectSeconds: Range.Inclusive = 0 to 86400

  /** Reject an `autoReject` outside [[AutoRejectSeconds]]; `where` follows "Invalid config". */
  private def validateAutoReject(seconds: Option[Int], where: String): Unit =
    seconds.foreach: n =>
      if !AutoRejectSeconds.contains(n) then
        throw IllegalArgumentException(
          s"Invalid config$where: autoReject must be from ${AutoRejectSeconds.start} to ${AutoRejectSeconds.end} " +
            s"seconds (was $n)"
        )

  /** Reject an unknown `mode`; `where` follows "Invalid config" in the message. */
  private def validateMode(mode: Option[String], where: String): Unit =
    mode.foreach: m =>
      try Mode.parse(m)
      catch case e: IllegalArgumentException => throw IllegalArgumentException(s"Invalid config$where: ${e.getMessage}")

  /** Reject JSON shapes that upickle accepts silently:
    *
    *  - unknown keys (which upickle skips, risking silent typos in security settings);
    *  - `null` for a non-optional field (coerced to `null`, `0`, or `false`);
    *  - fractional or out-of-range numbers for integer settings;
    *  - cross-type coercions (`"true"` as `Boolean`, `5` as `String`, `"7"` as `Int`).
    *
    * [[ProjectTrust]] inspects JSON types directly, so every active setting must match its
    * declared type. `null` still unsets optional fields, and arbitrary `ujson.Value` fragments
    * (such as `reasoningStyle.request`) pass through unchanged. */
  private[config] def requireExact(json: ujson.Value, value: Any, path: String = ""): Unit =
    def at(key: String) = if path.isEmpty then key else s"$path.$key"
    def wholeNumber(n: Double, read: Double) =
      if n != read then
        throw IllegalArgumentException(s"$path must be a whole number in range (was ${ujson.write(json)})")
    def mustBe(kind: String) = throw IllegalArgumentException(s"$path must be $kind (was ${ujson.write(json)})")
    (json, value) match
      case (_, _: ujson.Value) => ()
      case (_, option: Option[?]) => option.foreach(requireExact(json, _, path))
      case (ujson.Null, _) => throw IllegalArgumentException(s"$path must not be null")
      case (ujson.Num(n), i: Int) => wholeNumber(n, i.toDouble)
      case (ujson.Num(n), l: Long) =>
        if n < -LongUpperBoundExclusive || n >= LongUpperBoundExclusive then
          throw IllegalArgumentException(s"$path must be a whole number in range (was ${ujson.write(json)})")
        wholeNumber(n, l.toDouble)
      // A context window may be text such as "256k", which `Tokens` reads.
      case (ujson.Str(_), _: Int) if Tokens.TokenFieldNames.contains(leafField(path)) => ()
      case (ujson.Num(_), _: Double) => ()
      case (_: ujson.Bool, _: Boolean) => ()
      case (_: ujson.Str, _: String) => ()
      case (_, _: Int | _: Long | _: Double) => mustBe("a number")
      case (_, _: Boolean) => mustBe("true or false")
      case (_, _: String) => mustBe("a string")
      case (ujson.Obj(members), map: Map[?, ?]) =>
        for (k, v) <- map; item <- members.get(k.toString) do requireExact(item, v, at(k.toString))
      case (ujson.Arr(items), seq: Seq[?]) =>
        for ((item, v), i) <- items.zip(seq).zipWithIndex do requireExact(item, v, s"$path[$i]")
      case (ujson.Obj(members), product: Product) =>
        // uPickle skips unrecognized keys, so a misspelled `denyCommands` would load silently and deny nothing.
        val known = product.productElementNames.toSet
        members.keysIterator.find(!known.contains(_)).foreach: key =>
          throw IllegalArgumentException(
            s"${at(key)} is not a setting; the settings here are ${known.toList.sorted.mkString(", ")}"
          )
        for (k, v) <- product.productElementNames.zip(product.productIterator); item <- members.get(k) do
          requireExact(item, v, at(k))
      case _ => ()

  /** A `files` entry of any layer (the project layer's included, which
    * `settings.files` leaves out): the path must be a usable pattern and the
    * access level one the policy knows, so a typo is reported as a config
    * error here rather than when the policy is built. */
  private[config] def validateRule(r: LayeredRule): Unit =
    val path = r.rule.path
    def invalid(what: String) = IllegalArgumentException(s"Invalid config: files entry '$path': $what")
    if path.trim.isEmpty then throw invalid("the path must not be blank")
    try PathPattern(path, r.base.getOrElse(Paths.get("").nn.toAbsolutePath.nn))
    catch case NonFatal(e) => throw invalid(s"not a valid pattern (${Debug.message(e)})")
    r.rule.access.foreach: a =>
      try Access.parse(a)
      catch case e: IllegalArgumentException => throw invalid(Debug.message(e))

  /** A `memory` entry of any layer: validates its pattern and access level before startup. */
  private[config] def validateMemoryRule(r: LayeredMemoryRule): Unit =
    val pattern = r.rule.pattern
    def invalid(what: String) = IllegalArgumentException(s"Invalid config: memory entry '$pattern': $what")
    if pattern.trim.isEmpty then throw invalid("the pattern must not be blank")
    try MemoryPattern(pattern)
    catch case NonFatal(e) => throw invalid(s"not a valid pattern (${Debug.message(e)})")
    r.rule.access.foreach: a =>
      try Access.parse(a)
      catch case e: IllegalArgumentException => throw invalid(Debug.message(e))

  /** Validate one `hosts` or `denyHosts` entry before startup or after editing a project config. */
  private[config] def validateNetworkPattern(pattern: String, where: String): Unit =
    try NetworkPattern.parse(pattern)
    catch case NonFatal(e) => throw IllegalArgumentException(s"$where: ${Debug.message(e)}")

  private def validateName(kind: String, value: String, blankMessage: String): Unit =
    requireValid(value.trim.nonEmpty, blankMessage)
    requireValid(value == value.trim, s"$kind '$value' must not start or end with whitespace")
    requireValid(!value.contains('/'), s"$kind '$value' must not contain '/'")
    requireValid(
      !value.exists(_.isControl),
      s"$kind '${PermissionRequest.visible(value)}' must not contain control characters"
    )

  private def validateProvider(name: String, provider: ProviderConfig): Unit =
    validateName("provider name", name, "provider names must not be blank")
    // `api` may be absent from a layer that only extends an earlier provider, but
    // the fully merged provider must define it.
    requireValid(
      provider.api.exists(_.trim.nonEmpty),
      s"provider '$name' has no api (expected ${ProviderConfig.apiNames})"
    )
    provider.api.foreach(api => validateChoice(s"providers.$name.api", api, ProviderConfig.Apis.keys))
    provider.url.foreach: url =>
      ProviderEdits.validateHttpUrl(url).left.foreach: reason =>
        throw IllegalArgumentException(s"providers.$name.url: $reason")
    for (headerName, headerValue) <- provider.headers do
      requireValid(
        isValidHeaderName(headerName),
        s"providers.$name.headers: invalid HTTP header name '${PermissionRequest.visible(headerName)}'"
      )
      requireValid(
        !headerValue.exists(c => c == '\r' || c == '\n' || c == '\u0000'),
        s"providers.$name.headers.$headerName must not contain line breaks or NUL"
      )
    provider.reasoningStyle.foreach: style =>
      val where = s"providers.$name.reasoningStyle"
      requireValid(
        provider.api.flatMap(ProviderConfig.canonicalApi).contains("openai"),
        s"$where applies to Chat Completions (api openai) only"
      )
      for (field, fragment) <- List("request" -> style.request, "requestOff" -> style.requestOff); f <- fragment do
        requireValid(f.objOpt.isDefined, s"$where.$field must be a JSON object")
      style.tags.foreach: tags =>
        requireValid(
          tags.size == 2 && tags.forall(_.nonEmpty),
          s"$where.tags must be two non-empty strings: the opening and the closing tag"
        )
    provider.models.foreach((alias, model) => validateModel(name, alias, model))

  private def validateModel(provider: String, alias: String, model: ModelConfig): Unit =
    val where = s"providers.$provider.models.$alias"
    validateName("model alias", alias, s"model aliases of provider '$provider' must not be blank")
    requireValid(!model.name.exists(_.trim.isEmpty), s"$where.name must not be blank")
    requireValid(!model.displayName.exists(_.trim.isEmpty), s"$where.displayName must not be blank")
    requireValid(
      !model.displayName.exists(name => name != name.trim),
      s"$where.displayName must not start or end with whitespace"
    )
    requireValid(
      !model.displayName.exists(name => name.contains('\n') || name.contains('\r')),
      s"$where.displayName must be a single line"
    )
    model.maxTokens.foreach(requirePositive(s"$where.maxTokens", _))
    model.temperature.foreach(value => requireValid(value.isFinite, s"$where.temperature must be finite"))
    model.reasoning.foreach(validateEffort(s"$where.reasoning", _, allowDefault = false))
    model.efforts.foreach: efforts =>
      efforts.foreach(validateEffort(s"$where.efforts", _, allowDefault = false))
      model.reasoning.foreach: r =>
        requireValid(
          efforts.exists(_.equalsIgnoreCase(r)),
          s"$where.reasoning '$r' is not one of its efforts (${efforts.mkString("|")})"
        )
    model.reasoningSummary.foreach(validateChoice(s"$where.reasoningSummary", _, ReasoningSummaries))
    model.webSearchVersion.foreach(validateChoice(s"$where.webSearchVersion", _, AnthropicWebSearchVersions))

  private def validateEffort(where: String, value: String, allowDefault: Boolean): Unit =
    requireValid(value == value.trim, s"$where must not start or end with whitespace (was '$value')")
    val lower = value.toLowerCase(Locale.ROOT)
    val ok = (allowDefault && lower == ModelConfig.DefaultEffort) || ModelConfig.isValidEffortName(lower)
    requireValid(
      ok,
      s"$where must be a valid effort name${
          if allowDefault then s" or '${ModelConfig.DefaultEffort}'" else ""
        } (was '$value')"
    )

  private def validateChoice(where: String, value: String, allowed: Iterable[String]): Unit =
    requireValid(value == value.trim, s"$where must not start or end with whitespace (was '$value')")
    requireValid(
      allowed.exists(_ == value.toLowerCase(Locale.ROOT)),
      s"$where must be one of ${allowed.toList.sorted.mkString("|")} (was '$value')"
    )

  private def requirePositive(name: String, value: Long): Unit =
    requireValid(value > 0, s"$name must be greater than zero (was $value)")

  private inline def requireValid(condition: Boolean, inline message: String): Unit =
    if !condition then invalid(message)

  private def invalid(message: String): Nothing = throw IllegalArgumentException(s"Invalid config: $message")
