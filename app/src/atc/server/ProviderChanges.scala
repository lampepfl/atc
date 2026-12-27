package atc.server

import atc.Debug
import atc.config.{KeyBindings, ModelConfig, ProviderConfig, ProviderEdits, ProviderPreset, Tokens}

import upickle.default.writeJs

import java.net.{URI, URISyntaxException}
import java.util.Locale
import scala.util.control.NonFatal

/** Validate provider and model changes before onboarding writes any keys or configuration. */
private[server] object ProviderChanges:
  extension (raw: String)
    def trimmedOption: Option[String] =
      val text = raw.trim
      Option.when(text.nonEmpty)(text)

  final case class HttpOrigin(scheme: String, host: String, port: Int)

  def normalizedOrigin(raw: Option[String]): Option[HttpOrigin] =
    raw.flatMap(_.trimmedOption).flatMap: s =>
      try
        val uri = URI(s)
        val scheme = Option(uri.getScheme).map(_.toLowerCase(Locale.ROOT)).filter(_.nonEmpty)
        val host = Option(uri.getHost).map(_.toLowerCase(Locale.ROOT)).filter(_.nonEmpty)
        val port =
          if uri.getPort >= 0 then uri.getPort
          else if scheme.contains("https") then 443
          else if scheme.contains("http") then 80
          else -1
        for sc <- scheme; h <- host yield HttpOrigin(sc, h, port)
      catch case _: URISyntaxException => None

  /** True when two optional base URLs point to the same HTTP(S) origin (or both are absent). */
  def sameOrigin(a: Option[String], b: Option[String]): Boolean =
    (a.flatMap(_.trimmedOption), b.flatMap(_.trimmedOption)) match
      case (None, None) => true
      case _ => normalizedOrigin(a).exists(origin => normalizedOrigin(b).contains(origin))

  /** True when `url` is another server than `provider`'s, which must not receive its stored key. */
  def needsNewKey(provider: ProviderConfig, url: String): Boolean =
    !sameOrigin(provider.url, Some(url)) && (provider.key.isDefined || provider.keyEnv.isDefined)

  /** Probing and saving must agree on which credentials may travel to a new server. */
  def providerUrl(
    provider: ProviderConfig,
    requested: Option[String],
    newKey: Option[String],
  ): Either[String, Option[String]] = requested match
    case None => Right(provider.url)
    case Some(raw) =>
      ProviderEdits.validateHttpUrl(raw).flatMap: url =>
        if sameOrigin(provider.url, Some(url)) then Right(Some(url))
        else if provider.api.flatMap(ProviderConfig.canonicalApi).contains("chatgpt") || provider.headers.nonEmpty then
          Left("This provider uses sign-in or custom headers. Add a separate provider for a different server.")
        else if newKey.isEmpty && needsNewKey(provider, url) then
          Left("Enter an API key for the new server. Stored keys belong to the previous server.")
        else Right(Some(url))

  /** New providers supply a full preset. Updates touch only the changed settings in their owning layers. */
  enum ProviderChange(val name: String, val config: ProviderConfig, val keyVariable: Option[String]):
    case Add(preset: ProviderPreset) extends ProviderChange(preset.name, preset.config, preset.keyVariable)
    case Update(provider: String, before: ProviderConfig, after: ProviderConfig, variable: Option[String])
        extends ProviderChange(provider, after, variable)

  extension (update: ProviderChange.Update)
    def edits: List[ProviderEdits.Edit] =
      def changed(key: String, read: ProviderConfig => Option[String]) =
        val value = read(update.after)
        Option.when(value != read(update.before)):
          ProviderEdits.Edit(List("providers", update.name, key), value.map(ujson.Str(_)))
      List(changed("url", _.url), changed("key", _.key), changed("keyEnv", _.keyEnv)).flatten

  extension (save: ServerAction.SaveProvider)
    def validateProvider(
      providers: Map[String, ProviderConfig],
      keys: KeyBindings,
    ): Either[String, ProviderChange] =
      val preset = save.preset.trimmedOption.flatMap(n => ProviderPreset.all.find(_.name == n))
      val name = save.name.trimmedOption.orElse(preset.map(_.name)).getOrElse("")
      val typedKey = save.apiKey.trimmedOption
      val requested = save.url.trimmedOption

      (providers.get(name), preset) match
        case (Some(existing), _) =>
          providerUrl(existing, requested, typedKey).map: url =>
            val updated = existing.copy(url = url)
            val existingVar = existing.key match
              case Some(key) => KeyBindings.envRefName(key)
              case None => existing.keyEnv
            if typedKey.isEmpty then ProviderChange.Update(name, existing, updated, None)
            else if sameOrigin(existing.url, url) && existingVar.isDefined then
              ProviderChange.Update(name, existing, updated, existingVar)
            else
              // A new server must not overwrite a shared key or fall back to the old keyEnv.
              val variable = KeyBindings.allocateKeyVariable(name, keys)
              val rebound = updated.copy(key = Some(s"$${$variable}"), keyEnv = None)
              ProviderChange.Update(name, existing, rebound, Some(variable))
        case (None, Some(p)) =>
          providerUrl(p.config, requested, typedKey).map(url => ProviderChange.Add(p.copy(url = url)))
        case (None, None) =>
          for
            validName <- ProviderEdits.validateProviderName(name, providers.keySet)
            api <- ProviderConfig.canonicalApi(save.api.trimmedOption.getOrElse("openai"))
              .toRight(s"Unknown provider API '${save.api}' (expected: ${ProviderConfig.apiNames}).")
            url <- requested match
              case None if ProviderConfig.KeyApis.contains(api) =>
                Left("Base URL is required for custom providers.")
              case _ => providerUrl(ProviderConfig(api = Some(api)), requested, typedKey)
          yield
            val key = Option.when(typedKey.isDefined)(KeyBindings.allocateKeyVariable(validName, keys))
            ProviderChange.Add(ProviderPreset(validName, validName, api, url, key.map(v => s"$${$v}")))

  extension (cfg: ServerAction.ConfigureModel)
    /** Omitted settings retain their old values. An explicit blank clears the setting. */
    def modelEdit(existing: Option[ModelConfig]): Either[String, ProviderEdits.Edit] =
      val current = existing.getOrElse(ModelConfig())
      val alias = cfg.alias.trim
      try
        val updated = current.copy(
          name = cfg.modelId.fold(current.name)(raw => raw.trimmedOption.filter(_ != alias)),
          displayName = cfg.displayName.fold(current.displayName)(_.trimmedOption),
          reasoning = cfg.reasoning.fold(current.reasoning)(parseReasoning),
          efforts = cfg.efforts.map(parseEfforts).orElse(current.efforts),
          contextWindow = cfg.contextWindow.fold(current.contextWindow)(raw => raw.trimmedOption.map(Tokens.parse)),
          webSearch = cfg.webSearch.getOrElse(current.webSearch),
          enabled = cfg.enabled.getOrElse(current.enabled),
        )
        val json = writeJs(updated).obj
        json.value.filterInPlace((_, v) => !v.isNull)
        updated.contextWindow.foreach(cw => json("contextWindow") = cw.toJson)
        Right(ProviderEdits.Edit(List("providers", cfg.provider.trim, "models", alias), Some(json)))
      catch case NonFatal(e) => Left(Debug.message(e))

  private def parseReasoning(raw: String): Option[String] =
    val effort = raw.trim.toLowerCase(Locale.ROOT)
    Option.unless(effort.isEmpty || effort == ModelConfig.DefaultEffort)(checkedEffort(raw))

  private def parseEfforts(values: List[String]): List[String] =
    values.map(_.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty).distinct.map(checkedEffort)

  private def checkedEffort(raw: String): String =
    ModelConfig.normalizeEffort(raw).getOrElse(throw IllegalArgumentException(s"Invalid reasoning effort '$raw'."))
