package atc.commands

import atc.skills.Skill

import java.util.Locale

/** Slash-command names, aliases and help text. Parsing and completion share
  * this table; [[Commands]] runs the commands. */
enum SlashCommand(val usage: String, val help: String, val aliases: String*):
  case Help extends SlashCommand("/help", "show commands", "/h", "/?")
  case Model extends SlashCommand("/model [ref]", "choose or switch the agent model")
  case ClassifiedModel
      extends SlashCommand("/classifiedmodel [ref]", "choose a classified model, or none", "/classified")
  case Models extends SlashCommand("/models", "list configured models")
  case Providers extends SlashCommand("/providers", "turn providers and models on or off, or add a provider")
  case Effort extends SlashCommand("/effort [level]", "choose the agent model's reasoning effort")
  case Mode extends SlashCommand("/mode [name]", "change mode and restart the REPL")
  case Perms
      extends SlashCommand("/perms [revoke [number|all]]", "show permissions or revoke session grants", "/permissions")
  case Config extends SlashCommand("/config [show|setting value]", "change a setting, or show the configuration")
  case Skills
      extends SlashCommand("/skills [list|enable|disable|delete <name>]", "list, enable, disable, or delete skills")
  case Interface extends SlashCommand("/interface [name]", "show the sandbox API reference", "/api")
  case Run extends SlashCommand("/run [code]", "run Scala; omit code for multiline input", "/scala")
  case Image
      extends SlashCommand(
        "/image [path|paste|clear|rm <n>]",
        "attach, paste, list, or clear images for the next message",
        "/attach",
      )
  case New extends SlashCommand("/new", "clear conversation, task state, REPL and session grants")
  case Reset extends SlashCommand("/reset", "restart the REPL; keep the conversation")
  case Compact extends SlashCommand("/compact [focus]", "summarize conversation context; keep the REPL")
  case Todos extends SlashCommand("/todos", "show tasks and progress", "/todo")
  case Title extends SlashCommand("/title [name]", "name the terminal tab; omit the name for the default")
  case Ps extends SlashCommand("/ps", "list background processes", "/processes")
  case Kill extends SlashCommand("/kill <id|all>", "stop one or all background processes")
  case Monitors extends SlashCommand("/monitors [stop <id|all>]", "list the agent's monitors, or stop them")
  case Cost extends SlashCommand("/cost", "show token usage and context", "/usage", "/context")
  case Output extends SlashCommand("/output [number|last] [line]", "inspect retained tool output and file changes")
  case Task extends SlashCommand("/task", "show the task goal, constraints and progress")
  case Memory
      extends SlashCommand(
        "/memory [list|show|add|search|delete|clear]",
        "inspect, add, or delete persistent memories",
        "/mem"
      )
  case Save extends SlashCommand("/save [file]", "save conversation and task notes to a new file")
  case Resume extends SlashCommand("/resume [file]", "restore the last session or a saved file")
  case Quit extends SlashCommand("/quit", "save the session and exit", "/exit", "/q")

  /** The name as typed, e.g. `/help`. */
  val name: String = usage.takeWhile(_ != ' ')
  /** Usage line with aliases shown for `/help`, e.g. `/quit (/exit, /q)`. */
  val helpUsage: String = if aliases.isEmpty then usage else s"$usage (${aliases.mkString(", ")})"
  /** Group under which `/help` displays this command. */
  def section: SlashCommand.Section = this match
    case Model | ClassifiedModel | Models | Providers | Effort | Config | Skills | Title =>
      SlashCommand.Section.ModelsConfig
    case New | Reset | Compact | Save | Resume | Task | Memory | Cost | Quit => SlashCommand.Section.SessionContext
    case Mode | Perms | Interface => SlashCommand.Section.SandboxPerms
    case Run | Image | Output | Todos | Ps | Kill | Monitors | Help => SlashCommand.Section.ToolsBackground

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

  /** Commands grouped by section for `/help`, showing aliases and any discovered skills. */
  def helpSections(skills: List[Skill] = Nil): List[(String, List[(String, String)])] =
    val builtIn = Section.values.toList.map: sec =>
      sec.title -> values.toList.filter(_.section == sec).map(c => c.helpUsage -> c.help)
    val skillSection = Option.when(skills.nonEmpty)(
      "Skills" -> skills.map(s => s.usage -> s.helpDescription)
    )
    builtIn ++ skillSection

  /** Split a command's argument string into whitespace-delimited tokens. */
  def words(arg: String): List[String] = arg.trim.split("\\s+").toList.filter(_.nonEmpty)

  /** Whether a typed line is meant as a command: its first word starts with `/` and holds no
    * other `/`. A line that starts with an absolute path, such as a pasted `/Users/me/a.txt`,
    * is a request for the agent; a mistyped name such as `/hlep` is still a command. */
  def isCommandLine(line: String): Boolean =
    val word = line.trim.takeWhile(!_.isWhitespace)
    word.startsWith("/") && !word.drop(1).contains('/')

  /** The command a typed line names (case-insensitively), with its argument:
    * the rest of the line, trimmed. `Left(typed)` when nothing answers to it. */
  def parse(line: String): Either[String, (SlashCommand, String)] =
    val parts = line.trim.split("\\s+", 2)
    val typed = parts(0).toLowerCase(Locale.ROOT)
    val arg = if parts.length > 1 then parts(1).trim else ""
    values.find(_.answersTo(typed)).toRight(typed).map(_ -> arg)
