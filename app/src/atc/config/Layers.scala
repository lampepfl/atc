package atc.config

import atc.{Debug, TextFiles}
import atc.perms.{Access, FileRule, MemoryPattern, MemoryRule, Mode, PathPattern}
import atc.platform.PlatformPath

import java.nio.file.{Files, Path}
import scala.util.Using
import scala.util.control.NonFatal

/** The source and authority of a configuration layer. Global and explicit
  * layers may grant access anywhere. Project file rules grant access within
  * their project and constrain matching paths elsewhere. Session overrides
  * set with `/config` apply in memory on top of every file layer. */
enum Origin(val label: String):
  /** `~/.atc/config.json`: the global policy and settings. */
  case Global extends Origin("global")
  /** The `.atc/config.json` of the project the working directory belongs to. */
  case Project extends Origin("project")
  /** A file named with `-c`. */
  case Explicit extends Origin("explicit")
  /** What `/config` set for the running session, over every file. */
  case Session extends Origin("session")

  /** Whether this layer may grant anything anywhere: the global and explicit layers. The
    * project layer grants only within its own project and its scalar settings only narrow;
    * the session layer narrows like it, and its settings that are not policy still win. */
  def grants: Boolean = this == Origin.Global || this == Origin.Explicit

/** One configuration file, as read. `json` says which settings it actually
  * [[defines]], so a narrowing layer only narrows what it mentions (a setting
  * it leaves out is not the same as one it sets to its default). */
final case class ConfigLayer(
  origin: Origin,
  path: Option[Path],
  json: ujson.Obj,
  config: Config,
  /** The directory this layer's *relative* path patterns are read against: the
    * folder holding `.atc` for a project config (so it governs its own project
    * however deep atc runs inside it), the working directory otherwise. */
  base: Option[Path] = None
):
  def defines(key: String): Boolean = json.value.contains(key)
  def describe: String =
    val role = origin match
      case Origin.Session => "set with /config"
      case Origin.Global | Origin.Explicit => "grants anywhere"
      case Origin.Project => "grants its own project, otherwise narrows"
    val source = path.map(_.toString).getOrElse(if origin == Origin.Session then "(this session)" else "(bundled)")
    f"  ${origin.label}%-9s $source%-52s $role"

object ConfigLayer:
  private[config] val MaxConfigBytes: Int = 2 * 1024 * 1024
  private[config] val MaxJsonDepth: Int = 32

  /** Read a config file bounded by [[MaxConfigBytes]] and strict UTF-8 decoding so a
    * pathological repository config cannot OOM the JVM before parsing. */
  private[config] def readText(path: Path): String =
    try
      val bytes = Using.resource(Files.newInputStream(path).nn)(_.readNBytes(MaxConfigBytes + 1).nn)
      if bytes.length > MaxConfigBytes then
        throw IllegalArgumentException(s"Config $path exceeds the ${MaxConfigBytes / (1024 * 1024)} MiB size limit")
      TextFiles.decodeStrictUtf8(bytes).getOrElse(
        throw IllegalArgumentException(s"Cannot read config $path: invalid UTF-8")
      )
    catch
      case e: IllegalArgumentException => throw e
      case NonFatal(e) => throw IllegalArgumentException(s"Cannot read config $path: ${Debug.message(e)}")

  /** `text` parsed as a config, which must be a JSON object; `where` names it in errors. */
  private[config] def parse(text: String, where: String): ujson.Obj =
    val json = TextFiles.stripBom(text)
    TextFiles.checkJsonDepth(json, MaxJsonDepth, s"Config $where")
    val parsed =
      try ujson.read(json)
      catch case NonFatal(e) => throw IllegalArgumentException(s"Cannot parse config $where: ${failure(e, json)}")
    parsed match
      case o: ujson.Obj => o
      case _ => throw IllegalArgumentException(s"Config $where must be a JSON object")

  /** The config file at `path`, in the role `origin`. For a project layer, `projectRoot`
    * names the directory holding `.atc` (falling back to the parent of `.atc` when omitted). */
  def read(origin: Origin, path: Path, projectRoot: Option[Path] = None): ConfigLayer =
    val text = readText(path)
    // Relative patterns of a project config are read against the folder its
    // `.atc` sits in; every other layer reads them against the working directory.
    // The policy evaluates canonical paths, so the base is canonical too;
    // otherwise a project reached through a symlink would never grant access.
    val base = Option.when(origin == Origin.Project):
      val root = projectRoot.getOrElse:
        val normalized = path.toAbsolutePath.nn.normalize.nn
        Option(normalized.getParent).flatMap(p => Option(p.getParent)).getOrElse(
          throw IllegalArgumentException(s"Project config $path is not inside a .atc directory")
        )
      PlatformPath.canonical(root)
    val json = parse(text, path.toString)
    ConfigLayer(origin, Some(path), json, settings(json, path.toString), base)

  /** The starter global config as an in-memory layer, for a run without a
    * `~/.atc/config.json`. */
  def bundled: ConfigLayer =
    val where = "the bundled starter config"
    val json = parse(Config.globalTemplate, where)
    ConfigLayer(Origin.Global, None, json, settings(json, where), None)

  /** The settings `/config` changed for this session only, as a layer. */
  def session(json: ujson.Obj): ConfigLayer =
    ConfigLayer(Origin.Session, None, json, settings(json, "the settings of this session"), None)

  private[config] def settings(json: ujson.Obj, where: String): Config =
    try
      val config = upickle.default.read[Config](json)
      ConfigValidation.requireExact(json, config)
      config.env.foreach((name, value) => atc.perms.EnvironmentRule.parse(name, value))
      config.denyEnv.zipWithIndex.foreach((pattern, index) =>
        atc.perms.EnvironmentRule.validateNamePattern(pattern, s"denyEnv[$index]")
      )
      config
    catch case NonFatal(e) => throw IllegalArgumentException(s"Invalid config $where: ${failure(e, "")}")

  /** What a failed reading says. The JSON reader's exception carries only the place, as a JSON
    * path, and the reason is its cause. A syntax error in `text` is given by line and column
    * instead: the path of one may name a member that ended before it. */
  private def failure(e: Throwable, text: String): String =
    val causes = Debug.causes(e).toList
    val reason = causes.last match
      case n: NumberFormatException => s"must be a number (was ${Debug.message(n)})"
      case other => Debug.message(other)
    causes.collectFirst { case syntax: ujson.ParseException => syntax } match
      case Some(syntax) =>
        val before = text.take(syntax.index)
        s"line ${before.count(_ == '\n') + 1}, column ${syntax.index - before.lastIndexOf('\n')}: ${syntax.clue}"
      case None =>
        e match
          case _: upickle.core.TraceVisitor.TraceException =>
            val setting = Debug.message(e).stripPrefix("$").replaceAll("\\['([^']*)'\\]", ".$1").stripPrefix(".")
            if setting.isEmpty then reason else s"$setting: $reason"
          case _ => reason

/** A file rule with the folder its layer is anchored at: the folder holding
  * `.atc` for a project config (whose rules are read against it and grant only
  * inside it) and `None` for a granting layer, which grants wherever it
  * matches. Either way the rule's access is also a ceiling. */
final case class LayeredRule(rule: FileRuleConfig, base: Option[Path])

/** A memory rule annotated with whether it came from a project config (`projectOnly = true`,
  * granting only within `project/...`, while its ceilings, classification, and locking apply everywhere). */
final case class LayeredMemoryRule(rule: MemoryRuleConfig, projectOnly: Boolean)

/** The configuration in force: every layer, combined.
  *
  * The file rules are [[rules]], kept per layer with their anchor, the memory
  * rules are [[layeredMemoryRules]], and the environment pre-approvals are
  * [[environmentRules]], kept from every active layer; the `files` / `memory` / `env`
  * fields of [[settings]] must not be used to build the policy. `settings.commands`
  * / `settings.hosts` and `settings.denyCommands` / `settings.denyHosts` /
  * `settings.denyEnv` are the union over every layer and are what the policy uses.
  */
final case class Configuration(
  layers: List[ConfigLayer],
  settings: Config,
  rules: List[LayeredRule],
  /** The `${VAR}` bindings from `.atc/keys.properties`; kept apart from the settings. */
  keys: KeyBindings = KeyBindings.empty,
  layeredMemoryRules: List[LayeredMemoryRule] = Nil,
):
  /** Whether the bundled starter config stands in for a missing global one. */
  def bundledGlobal: Boolean = layers.exists(l => l.origin == Origin.Global && l.path.isEmpty)

  /** The configured file rules, in layer order. Nothing is granted here or
    * anywhere else in the program; a path is reachable only because a config
    * says so, `~/.atc/config.json` for anything and a project's own
    * `.atc/config.json` for paths inside that project. */
  def fileRules(cwd: Path): List[FileRule] =
    rules.map: r =>
      FileRule(
        // A project layer reads its relative patterns against its own folder,
        // and grants only inside it.
        PathPattern(r.rule.path, r.base.getOrElse(cwd)),
        r.rule.access.map(Access.parse),
        r.rule.classified,
        r.rule.locked,
        grantsWithin = r.base,
      )

  /** The configured memory rules, in layer order. Project-layer rules grant only within
    * `project/...`, while their ceilings, classification, and locking apply everywhere. */
  def memoryRules: List[MemoryRule] =
    layeredMemoryRules.map: r =>
      MemoryRule(
        MemoryPattern(r.rule.pattern),
        r.rule.access.map(Access.parse),
        r.rule.classified,
        r.rule.locked,
        projectOnly = r.projectOnly,
      )

  /** The environment variables that hold provider credentials, which commands must not inherit. */
  def keyVariables: Set[String] = settings.providers.values.flatMap(KeyBindings.variables).toSet

  /** All credential environment variables to strip from spawned commands and CLI subprocesses:
    * configured provider variables, bound key names, and all known preset/SDK default key vars. */
  def hiddenEnvironmentVariables: Set[String] = keyVariables ++ keys.names ++ KeyBindings.KnownSecretVariables

  /** Every configured model, resolved, with its provider's key. */
  def catalog: ModelCatalog = ModelCatalog.from(settings, keys, presets = presets)

  /** As [[catalog]], with the providers that configure no models listed by `discover`
    * and their lists kept in `store` between sessions. */
  def catalog(
    discover: ModelSpec => List[ModelSpec],
    store: ModelListStore,
    listings: ModelCatalog.Listings = ModelCatalog.Listings(),
  ): ModelCatalog =
    ModelCatalog.from(settings, keys, Some(discover), Some(store), presets, listings)

  /** The preset model catalog: the one shipped with the release, with the
    * user's own `~/.atc/models.json` layered over it. */
  private lazy val presets: ModelPresets = ModelPresets.load(Config.globalDir)

  /** Configured child-process environment override pre-approvals from every active layer. */
  def environmentRules: List[atc.perms.EnvironmentRule] = layers.flatMap: layer =>
    layer.config.env.toList.sortBy(_._1).map((name, value) =>
      atc.perms.EnvironmentRule.parse(name, value)
    )

  /** The granting layers alone, without what a project layer adds or turns off. */
  def granting: Configuration = Configuration.combine(layers.filter(_.origin.grants), keys)

object Configuration:
  /** Settings that are policy: a narrowing layer may only make these stricter,
    * so they are taken from the granting layers and then tightened. Everything
    * else (models, providers, instructions, and the `commands` / `hosts` / `env`
    * grants, which every trusted layer may add to) merges in layer order. */
  private val PolicyKeys = Set(
    "files",
    "memory",
    "denyCommands",
    "denyHosts",
    "denyEnv",
    "mode",
    "safeMode",
    "auto",
    "osSandbox",
    "checkpoints",
    "respectGitignore",
    "executionTimeoutMs",
    "maxToolCalls",
    "maxToolOutputChars",
  )

  /** Combine the layers.
    *
    *  - **models, providers, instructions** (nothing to do with permissions)
    *    merge in layer order, the later layer winning; providers merge per
    *    provider and then per model alias, so a project config can add a model
    *    to a provider the global config defined. A project config may set
    *    nothing else of a provider (see [[requireOwnProviders]]).
    *  - **`commands` / `hosts` / `env`** are additive grants across active
    *    layers: a trusted project config may pre-approve the commands, hosts,
    *    and child environment overrides its work needs, the way it may open
    *    its own files. Deny rules restrict all grants.
    *  - **policy settings** come from the *granting* layers (global, `-c`)
    *    merged the same way, and are then narrowed by the project layer:
    *    limits, the sandbox mode and `osSandbox` by the stricter value,
    *    `auto`, `safeMode`, `respectGitignore` and `checkpoints` only towards "on".
    *  - **file rules** from every layer are kept with their anchor: a project
    *    layer's rules grant only inside its own folder, and clamp everywhere
    *    (see [[LayeredRule]] and `Policy.configPerm`).
    *  - **`denyCommands` / `denyHosts` / `denyEnv`** are refusals, so every
    *    layer's patterns apply; a narrowing layer can add to them but never
    *    drop one.
    *
    * Narrowing is order-independent (every combination is a minimum, a logical
    * `or`, or a union of restrictions), so only the granting layers care about
    * their order.
    */
  def combine(layers: List[ConfigLayer], keys: KeyBindings = KeyBindings.empty): Configuration =
    // Validate each layer before merging so an invalid mode is attributed to the
    // file that contains it rather than to whichever layer narrows it later.
    layers.foreach(ConfigValidation.validateLayerMode)
    val (granting, narrowing) = layers.partition(_.origin.grants)
    def merged(ls: List[ConfigLayer]) = ls.map(_.json).foldLeft(ujson.Obj())(mergeJson)
    val everything = merged(layers)
    val granted = merged(granting)
    narrowing.foreach(requireOwnProviders(_, granted))
    preserveDisabledWebSearch(everything, granted)
    // Non-policy settings from every layer, policy settings from the granting ones.
    val effective = ujson.Obj.from(
      everything.value.iterator.filterNot((k, _) => PolicyKeys.contains(k)) ++
        granted.value.iterator.filter((k, _) => PolicyKeys.contains(k))
    )
    val base = ConfigLayer.settings(effective, "the merged configuration")
    val settings = narrowing.foldLeft(base)(tighten)
    val rules = layers.flatMap(l => l.config.files.map(LayeredRule(_, base = l.base)))
    rules.foreach(ConfigValidation.validateRule)
    val memRules = layers.flatMap(l => l.config.memory.map(LayeredMemoryRule(_, projectOnly = !l.origin.grants)))
    memRules.foreach(ConfigValidation.validateMemoryRule)
    Configuration(layers, ConfigValidation.validate(settings), rules, keys, memRules)

  /** What a narrowing layer may set on a provider: which models it offers and whether it is on. */
  private val NarrowingProviderKeys = Set("models", "enabled")

  /** A project config may add models to the providers a granting layer defines, or turn them
    * off, and nothing else: with a provider's `url`, `key`, or `headers`, or a provider of its
    * own, a cloned repository could send the user's keys and prompts wherever it names, and
    * by turning a provider on it could use one the user turned off. */
  private def requireOwnProviders(layer: ConfigLayer, granted: ujson.Obj): Unit =
    val where = layer.path.map(_.toString).getOrElse(s"(${layer.origin.label} layer)")
    def refuse(what: String, why: String) = throw IllegalArgumentException(
      s"Invalid config $where: $what: $why; endpoints and keys belong in ~/.atc/config.json"
    )
    val known = granted.value.get("providers").flatMap(_.objOpt).fold(Set.empty[String])(_.keySet.toSet)
    for
      providers <- layer.json.value.get("providers").flatMap(_.objOpt)
      (name, provider) <- providers
    do
      if !known.contains(name) then
        refuse(s"providers.$name", "a project config may not define a provider, only add models to one")
      for fields <- provider.objOpt; key <- fields.keys.find(!NarrowingProviderKeys.contains(_)) do
        refuse(s"providers.$name.$key", "a project config may set only a provider's models and enabled")
      for fields <- provider.objOpt; on <- fields.get("enabled") if on != ujson.False do
        refuse(s"providers.$name.enabled", "a project config may turn a provider off, not on")

  /** Keep an explicit `"webSearch": false` from a granting layer when a narrowing layer
    * redefines the same model entry without setting `"webSearch"`, so an untrusted project
    * config cannot silently re-inherit a global `"webSearch": true` onto that model. */
  private def preserveDisabledWebSearch(everything: ujson.Obj, granted: ujson.Obj): Unit =
    for
      grantedProviders <- granted.value.get("providers").flatMap(_.objOpt)
      allProviders <- everything.value.get("providers").flatMap(_.objOpt)
      (providerName, grantedProvider) <- grantedProviders
      grantedModels <- grantedProvider.objOpt.flatMap(_.get("models")).flatMap(_.objOpt)
      allModels <- allProviders.get(providerName).flatMap(_.objOpt).flatMap(_.get("models")).flatMap(_.objOpt)
      (alias, grantedModel) <- grantedModels
      if grantedModel.objOpt.flatMap(_.get("webSearch")).contains(ujson.False)
      mergedModel <- allModels.get(alias).flatMap(_.objOpt)
      if !mergedModel.contains("webSearch")
    do mergedModel("webSearch") = ujson.False

  /** Apply one narrowing layer to the settings it defines. Every field moves
    * towards "stricter" or stays put, so this can never widen the policy. */
  private def tighten(base: Config, layer: ConfigLayer): Config =
    val n = layer.config
    inline def onlyIfSet[T](key: String)(inline stricter: T)(inline keep: T): T =
      if layer.defines(key) then stricter else keep
    base.copy(
      mode = onlyIfSet("mode")(stricterMode(base.mode, n.mode))(base.mode),
      auto = base.auto || (layer.defines("auto") && n.auto),
      safeMode = base.safeMode || (layer.defines("safeMode") && n.safeMode),
      respectGitignore = base.respectGitignore || (layer.defines("respectGitignore") && n.respectGitignore),
      checkpoints = base.checkpoints || (layer.defines("checkpoints") && n.checkpoints),
      osSandbox =
        onlyIfSet("osSandbox")(stricterSandbox(base.osSandbox, n.osSandbox))(base.osSandbox),
      // A missing timeout means "no limit", so it is the *least* strict value.
      executionTimeoutMs =
        if !layer.defines("executionTimeoutMs") then base.executionTimeoutMs
        else
          (base.executionTimeoutMs, n.executionTimeoutMs) match
            case (Some(a), Some(b)) => Some(a.min(b))
            case (a, None) => a
            case (None, b) => b,
      maxToolCalls = onlyIfSet("maxToolCalls")(base.maxToolCalls.min(n.maxToolCalls))(base.maxToolCalls),
      maxToolOutputChars =
        onlyIfSet("maxToolOutputChars")(base.maxToolOutputChars.min(n.maxToolOutputChars))(base.maxToolOutputChars),
      // Refusals only ever add (the same pattern in two layers is still one rule).
      denyCommands = (base.denyCommands ++ n.denyCommands).distinct,
      denyHosts = (base.denyHosts ++ n.denyHosts).distinct,
      denyEnv = (base.denyEnv ++ n.denyEnv).distinct,
    )

  /** The stricter of two sandbox modes, `readonly` < `isolate` < `local` < `full`: isolate
    * writes a copy and runs any confined command there, which read-only mode does not, and
    * leaves the project untouched, which local mode does not. An unset mode means the most
    * permissive one. Both are already validated per layer. */
  private def stricterMode(a: Option[String], b: Option[String]): Option[String] =
    def parsed(o: Option[String]) = o.map(Mode.parse).getOrElse(Mode.Full)
    Some(parsed(a).min(parsed(b)).label)

  /** The stricter of two `osSandbox` values: off < auto < required. An unknown
    * value is left for validation to report. */
  private def stricterSandbox(a: String, b: String): String =
    val order = List("off", "auto", "required")
    val left = order.indexOf(a.toLowerCase(java.util.Locale.ROOT))
    val right = order.indexOf(b.toLowerCase(java.util.Locale.ROOT))
    if left < 0 then a else if right < 0 then b else order(left.max(right))

  /** List settings extend rather than replace (a later layer can add a deny
    * pattern, and cannot drop one an earlier layer set). */
  private val ListKeys = Set("files", "memory", "commands", "hosts", "denyCommands", "denyHosts", "denyEnv")

  /** `over` on top of `base`: list settings are concatenated, `providers` are
    * merged by name (and within one, its `models` by alias, a redefined alias
    * replacing the whole model entry), everything else is overwritten. So a
    * project config can add a model to a provider the global config defined
    * without repeating its url and key. */
  private[atc] def mergeJson(base: ujson.Obj, over: ujson.Obj): ujson.Obj =
    overlay(base, over): (k, a, b) =>
      (a, b) match
        case (x: ujson.Arr, y: ujson.Arr) if ListKeys.contains(k) =>
          ujson.Arr.from(x.value.iterator.map(ujson.copy) ++ y.value.iterator.map(ujson.copy))
        case (x: ujson.Obj, y: ujson.Obj) if k == "providers" => mergeProviders(x, y)
        case _ => ujson.copy(b)

  private def mergeProviders(base: ujson.Obj, over: ujson.Obj): ujson.Obj =
    overlay(base, over): (_, a, b) =>
      (a, b) match
        case (x: ujson.Obj, y: ujson.Obj) => mergeProvider(x, y)
        case _ => ujson.copy(b)

  private def mergeProvider(base: ujson.Obj, over: ujson.Obj): ujson.Obj =
    overlay(base, over): (k, a, b) =>
      (a, b) match
        case (x: ujson.Obj, y: ujson.Obj) if k == "models" => overlay(x, y)((_, _, m) => ujson.copy(m))
        case _ => ujson.copy(b)

  /** `over` laid over `base` key by key, deep-copying unmerged subtrees so downstream
    * adjustments (such as [[preserveDisabledWebSearch]]) never mutate a layer's JSON in place. */
  private def overlay(base: ujson.Obj, over: ujson.Obj)(
    join: (String, ujson.Value, ujson.Value) => ujson.Value
  ): ujson.Obj =
    val out = ujson.Obj()
    for (k, v) <- base.value do out(k) = if over.value.contains(k) then v else ujson.copy(v)
    for (k, v) <- over.value do
      out(k) = out.value.get(k) match
        case Some(old) => join(k, old, v)
        case None => ujson.copy(v)
    out
