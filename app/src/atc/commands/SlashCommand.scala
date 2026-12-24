package atc.commands

import atc.skills.Skill

import java.util.Locale

/** Slash-command names, aliases and help text. Parsing and completion share
  * this table; [[Commands]] runs the commands. */
enum SlashCommand(
  val usage: String,
  val help: String,
  val section: SlashCommand.Section,
  val aliases: String*,
):
  case Help extends SlashCommand("/help", "show commands", SlashCommand.Section.ToolsBackground, "/h", "/?")
  case Model
      extends SlashCommand("/model [ref]", "choose or switch the agent model", SlashCommand.Section.ModelsConfig)
  case ClassifiedModel
      extends SlashCommand(
        "/classifiedmodel [ref]",
        "choose a classified model, or none",
        SlashCommand.Section.ModelsConfig,
        "/classified",
      )
  case Models extends SlashCommand("/models", "list configured models", SlashCommand.Section.ModelsConfig)
  case Providers
      extends SlashCommand(
        "/providers [refresh [name]]",
        "manage providers or refresh model lists and metadata",
        SlashCommand.Section.ModelsConfig,
      )
  case Effort
      extends SlashCommand(
        "/effort [level]",
        "choose the agent model's reasoning effort",
        SlashCommand.Section.ModelsConfig,
      )
  case Mode
      extends SlashCommand("/mode [name]", "change mode and restart the REPL", SlashCommand.Section.SandboxPerms)
  case Auto extends SlashCommand(
        "/auto [on|off]",
        "reject permission requests without prompting",
        SlashCommand.Section.SandboxPerms
      )
  case Undo extends SlashCommand(
        "/undo [paths]",
        "revert changes from the last recorded turn",
        SlashCommand.Section.SessionContext
      )
  case Apply extends SlashCommand(
        "/apply",
        "review and apply changes from the isolated copy",
        SlashCommand.Section.SandboxPerms
      )
  case Discard
      extends SlashCommand("/discard", "reset the isolated copy to the project", SlashCommand.Section.SandboxPerms)
  case Perms
      extends SlashCommand(
        "/perms [grant|revoke [number|all]]",
        "show permissions, grant rejected requests or revoke session grants",
        SlashCommand.Section.SandboxPerms,
        "/permissions",
      )
  case Config
      extends SlashCommand(
        "/config [show|setting value]",
        "change a setting, or show the configuration",
        SlashCommand.Section.ModelsConfig,
      )
  case Skills
      extends SlashCommand(
        "/skills [list|enable|disable|delete <name>]",
        "list, enable, disable, or delete skills",
        SlashCommand.Section.ModelsConfig,
      )
  case Interface
      extends SlashCommand(
        "/interface [name]",
        "show the sandbox API reference",
        SlashCommand.Section.SandboxPerms,
        "/api",
      )
  case Run
      extends SlashCommand(
        "/run [code]",
        "run Scala; omit code for multiline input",
        SlashCommand.Section.ToolsBackground,
        "/scala",
      )
  case Image
      extends SlashCommand(
        "/image [path|paste|clear|rm <n>]",
        "attach, paste, list, or clear images for the next message",
        SlashCommand.Section.ToolsBackground,
        "/attach",
      )
  case New
      extends SlashCommand(
        "/new",
        "clear conversation, task state, REPL and session grants",
        SlashCommand.Section.SessionContext,
      )
  case Reset
      extends SlashCommand("/reset", "restart the REPL; keep the conversation", SlashCommand.Section.SessionContext)
  case Compact
      extends SlashCommand(
        "/compact [focus]",
        "summarize conversation context; keep the REPL",
        SlashCommand.Section.SessionContext,
      )
  case Todos extends SlashCommand("/todos", "show tasks and progress", SlashCommand.Section.ToolsBackground, "/todo")
  case Title
      extends SlashCommand(
        "/title [name]",
        "name the terminal tab; omit the name for the default",
        SlashCommand.Section.ModelsConfig,
      )
  case Ps
      extends SlashCommand("/ps", "list background processes", SlashCommand.Section.ToolsBackground, "/processes")
  case Kill
      extends SlashCommand(
        "/kill <id|all>",
        "stop one or all background processes",
        SlashCommand.Section.ToolsBackground
      )
  case Monitors
      extends SlashCommand(
        "/monitors [stop <id|all>]",
        "list the agent's monitors, or stop them",
        SlashCommand.Section.ToolsBackground,
      )
  case Cost
      extends SlashCommand(
        "/cost",
        "show token usage and context",
        SlashCommand.Section.SessionContext,
        "/usage",
        "/context",
      )
  case Output
      extends SlashCommand(
        "/output [number|last] [line]",
        "inspect retained tool output and file changes",
        SlashCommand.Section.ToolsBackground,
      )
  case Task
      extends SlashCommand("/task", "show the task goal, constraints and progress", SlashCommand.Section.SessionContext)
  case Memory
      extends SlashCommand(
        "/memory [list|show|add|search|delete|clear]",
        "inspect, add, or delete persistent memories",
        SlashCommand.Section.SessionContext,
        "/mem",
      )
  case Save
      extends SlashCommand(
        "/save [file]",
        "save conversation and task notes to a new file",
        SlashCommand.Section.SessionContext,
      )
  case Resume
      extends SlashCommand(
        "/resume [file]",
        "restore the last session or a saved file",
        SlashCommand.Section.SessionContext,
      )
  case Quit
      extends SlashCommand(
        "/quit",
        "save the session and exit",
        SlashCommand.Section.SessionContext,
        "/exit",
        "/q",
      )

  /** The name as typed, e.g. `/help`. */
  val name: String = usage.takeWhile(_ != ' ')
  /** Usage line with aliases shown for `/help`, e.g. `/quit (/exit, /q)`. */
  val helpUsage: String = if aliases.isEmpty then usage else s"$usage (${aliases.mkString(", ")})"

  private def answersTo(typed: String): Boolean = typed == name || aliases.contains(typed)

object SlashCommand:
  /** Functional grouping for `/help`. */
  enum Section(val title: String):
    case ModelsConfig extends Section("Models & config")
    case SessionContext extends Section("Session & context")
    case SandboxPerms extends Section("Sandbox & permissions")
    case ToolsBackground extends Section("Tools & background")

  /** Primary command names in `/help` order; aliases are offered when the typed prefix
    * matches an alias rather than the primary name. */
  val names: List[String] = values.toList.map(_.name)

  /** All built-in command spellings (names and aliases, lowercase), so skills never shadow them. */
  val reservedNames: Set[String] =
    values.toList.flatMap(c => c.name :: c.aliases.toList).map(_.toLowerCase(Locale.ROOT)).toSet

  val ideCommands: List[SlashCommand] = values.toList.filterNot(Set(Auto, Undo, Apply, Discard))

  /** Commands grouped by section for `/help`, showing aliases and any discovered skills. */
  def helpSections(
    skills: List[Skill] = Nil,
    commands: List[SlashCommand] = values.toList
  ): List[(String, List[(String, String)])] =
    val builtIn = Section.values.toList.map: sec =>
      sec.title -> commands.filter(_.section == sec).map(c => c.helpUsage -> c.help)
    val skillSection = Option.when(skills.nonEmpty)(
      "Skills" -> skills.map(s => s.usage -> s.helpDescription)
    )
    builtIn ++ skillSection

  /** Split a trimmed line into its first whitespace-delimited token and the trimmed remainder. */
  def splitFirst(line: String): (String, String) =
    val s = line.trim
    val idx = s.indexWhere(_.isWhitespace)
    if idx < 0 then (s, "")
    else (s.substring(0, idx), s.substring(idx).trim)

  /** Split a command's argument string into whitespace-delimited tokens. */
  def words(arg: String): List[String] = arg.trim.split("\\s+").toList.filter(_.nonEmpty)

  /** Whether a typed line is meant as a command: its first word starts with `/` and holds no
    * other `/`. A line that starts with an absolute path, such as a pasted `/Users/me/a.txt`,
    * is a request for the agent; a mistyped name such as `/hlep` is still a command. */
  def isCommandLine(line: String): Boolean =
    val word = line.trim.takeWhile(!_.isWhitespace)
    word.startsWith("/") && !word.drop(1).contains('/')

  /** Resolve a single command token (case-insensitively) to its [[SlashCommand]]. */
  def resolve(typed: String): Option[SlashCommand] =
    val lower = typed.toLowerCase(Locale.ROOT)
    values.find(_.answersTo(lower))

  /** The command a typed line names (case-insensitively), with its argument:
    * the rest of the line, trimmed. `Left(typed)` when nothing answers to it. */
  def parse(line: String): Either[String, (SlashCommand, String)] =
    val (head, arg) = splitFirst(line)
    val typed = head.toLowerCase(Locale.ROOT)
    values.find(_.answersTo(typed)).toRight(typed).map(_ -> arg)
