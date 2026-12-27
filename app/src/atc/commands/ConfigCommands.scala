package atc.commands

import atc.{Debug, Models}
import atc.config.{Config, ConfigEdits, Configuration, Origin}
import atc.platform.PlatformPath

import java.nio.file.{Files, Path}
import java.util.Locale
import scala.util.control.NonFatal

/** The settings `/config` changes, which leave the sandbox as it is. Startup preferences apply
  * on the next launch. Other changes take effect immediately. */
object ConfigCommands:
  /** The scopes `/config <setting> <value> <scope>` accepts. */
  val ScopeNames: List[String] = List("session", "project", "global")

  private[atc] final case class Scope(name: String, label: String, path: Option[Path])

  /** Prefer the loaded project layer, including an enclosing one. A local config
    * created during setup may not be in the loaded layers yet. */
  private[atc] def projectSettingsPath(configuration: Configuration, cwd: Path, globalPath: Path): Option[Path] =
    val candidate =
      configuration.layers.find(_.origin == Origin.Project).flatMap(_.path).getOrElse(Config.projectPath(cwd))
    Option.when(Files.isRegularFile(candidate) && !Config.samePath(candidate, globalPath))(candidate)

  /** Where a setting can be kept: this session, the project config in force (when
    * there is one) and the global config. */
  private[atc] def availableScopes(configuration: Configuration, cwd: Path, globalPath: Path): List[Scope] =
    val project = projectSettingsPath(configuration, cwd, globalPath)
    List(Scope("session", "This session only", None)) ++
      project.map(p => Scope("project", s"Project config  ${ConfigEdits.display(cwd, p)}", Some(p))) :+
      Scope("global", s"Global config  ${PlatformPath.display(globalPath)}", Some(globalPath))

  /** Multi-line summary of active config layers, key bindings, settings, and open scopes. */
  private[atc] def formatSummary(configuration: Configuration, startupConfig: Config, openScopeCount: Int): String =
    val keys = configuration.keys
    // The sandbox keeps the settings it started with; `/config` changes only the rest.
    val settings = List(
      "safeMode" -> startupConfig.safeMode.toString,
      "executionTimeoutMs" -> startupConfig.executionTimeoutMs.fold("none")(_.toString),
      "maxToolCalls" -> startupConfig.maxToolCalls.toString,
      "respectGitignore" -> startupConfig.respectGitignore.toString,
    ) ++ Setting.values.map(s => s.key -> s.current(configuration.settings))
    val lines = ("config layers, in order:" :: configuration.layers.map(_.describe)) ++
      Option.when(keys.sources.nonEmpty)(
        s"key bindings: ${keys.names.mkString(", ")} (from ${keys.sources.mkString(", ")})"
      ) ++
      List(
        settings.map((key, value) => s"$key=$value").mkString(" "),
        s"open permission scopes: $openScopeCount",
      )
    lines.mkString("\n")

  /** Write `setting` to `scopePath` (when defined) and return a confirmation or rollback error. */
  private[atc] def applySetting(
    cwd: Path,
    globalDir: Path,
    models: Models,
    setting: Setting,
    value: ujson.Value,
    scopePath: Option[Path],
  )(onApplied: Config => Unit): Either[String, String] =
    try
      def write(): Unit = scopePath.foreach(Config.setTopLevel(_, setting.key, value))
      Right:
        ConfigEdits.editConfigs(cwd, globalDir, scopePath.toList)(write()):
          if setting == Setting.Startup then models.reload()
          else models.setForSession(setting.key, value)
          val next = models.configuration.settings
          onApplied(next)
          val shown = setting.current(next)
          val where =
            scopePath.fold(" (this session only)")(ConfigEdits.saved(models.configuration, cwd, setting.key, _))
          if setting == Setting.Startup then s"startup = ${value.str}$where. Next launch uses $shown."
          else s"${setting.key} -> $shown$where"
    catch case NonFatal(e) => Left(s"Nothing changed: ${Debug.message(e)}")

  /** A setting `/config` changes: none of them loosens the sandbox. */
  enum Setting(val key: String, val help: String, val choices: List[String]):
    case Startup extends Setting("startup", "what to do with the last session on startup", Config.StartupChoices)
    case PredictInput extends Setting("predictInput", "suggest the next request after each turn", List("true", "false"))
    case Notifications
        extends Setting(
          "notifications",
          "how to notify you when a turn finishes",
          List("auto", "system", "terminal", "bell", "off"),
        )
    case WebSearch
        extends Setting("webSearch", "enable provider web search unless overridden by a model", List("true", "false"))
    case AutoCompactThreshold
        extends Setting(
          "autoCompactThreshold",
          "compact at this share of the context window; 0 is off",
          List("0", "0.5", "0.7", "0.8", "0.9"),
        )
    case CompactKeepRatio
        extends Setting(
          "compactKeepRatio",
          "share of the context window compaction keeps verbatim",
          List("0", "0.1", "0.2", "0.3", "0.5"),
        )
    case ApiReference
        extends Setting(
          "apiReference",
          "how much API documentation to include in the system prompt",
          List("compact", "full")
        )

    /** A session-only startup preference would expire before it could take effect. */
    def scopeNames: List[String] = if this == Startup then List("global", "project") else ScopeNames

    private[atc] def scopes(configuration: Configuration, cwd: Path, globalPath: Path): List[Scope] =
      val available = availableScopes(configuration, cwd, globalPath)
      scopeNames.flatMap(name => available.find(_.name == name))

    def usage: String = s"Usage: /config $key <value> [${scopeNames.mkString("|")}]"

    def current(config: Config): String = this match
      case Startup => config.startup.toLowerCase(Locale.ROOT)
      case PredictInput => config.predictInput.toString
      case Notifications => config.notifications
      case WebSearch => config.webSearch.contains(true).toString
      case AutoCompactThreshold => fraction(config.autoCompactThreshold)
      case CompactKeepRatio => fraction(config.compactKeepRatio)
      case ApiReference => config.apiReference

    /** Parse `text` as a JSON config value for this setting, or return an error message. */
    def parse(text: String): Either[String, ujson.Value] =
      val typed = text.trim.toLowerCase(Locale.ROOT)
      this match
        case PredictInput | WebSearch =>
          typed match
            case "true" | "on" => Right(ujson.True)
            case "false" | "off" => Right(ujson.False)
            case _ => Left(s"$key is true or false, not '${text.trim}'")
        case Startup | Notifications | ApiReference =>
          if choices.contains(typed) then Right(ujson.Str(typed))
          else Left(s"$key is one of ${choices.mkString(" | ")}, not '${text.trim}'")
        case AutoCompactThreshold | CompactKeepRatio =>
          typed.toDoubleOption.filter(d => d >= 0 && d <= 1).map(d => ujson.Num(if d == 0.0 then 0.0 else d)).toRight:
            s"$key is a number from 0 to 1, not '${text.trim}'"

  object Setting:
    def named(name: String): Option[Setting] = values.find(_.key.equalsIgnoreCase(name))

  private def fraction(value: Double): String = BigDecimal(value).bigDecimal.stripTrailingZeros.nn.toPlainString
