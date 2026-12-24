package atc.commands

import atc.{App, Debug}
import atc.commands.SlashCommand as Cmd
import atc.perms.Mode
import atc.skills.{Skill, Skills}
import atc.ui.Tui

import java.util.Locale
import scala.util.control.NonFatal

/** The slash commands of a session: Tab completion, and running a typed
  * command line. [[SlashCommand]] is the table of commands; the `*Commands`
  * classes and [[ProvidersMenu]] implement them. */
final class Commands(app: App):
  import app.{agent, host, models, policy, tui}

  private val modelCommands = ModelCommands(app)
  private val statusCommands = StatusCommands(app)
  private val providersMenu = ProvidersMenu(app, modelCommands)
  private val configCommands = ConfigCommands(app)
  private val skillCommands = SkillCommands(app)
  private val memoryCommands = MemoryCommands(app)
  /** Manages staged images, clipboard paste, and dragged image paths. */
  val imageCommands: ImageCommands = ImageCommands(app)
  /** Also used at the start and end of an interactive run, to resume and save the session. */
  val sessionCommands: SessionCommands = SessionCommands(app)

  private def skills: List[Skill] = app.loadSkills()

  private val completionSource = Commands.CompletionSource(
    labels = () => models.catalog.labels,
    providerNames = () => models.catalog.refreshable.map(_.provider),
    efforts = () => modelCommands.effortChoices,
    classifiedLabels = () => modelCommands.classifiedLabels,
    scopes = () => configCommands.availableScopeNames,
    skillNames = () => skills.map(_.slashName),
    rejectedTargets = () => "all" :: (1 to policy.rejected.size).map(_.toString).toList,
    grantTargets = () => "all" :: (1 to policy.sessionGrants.size).map(_.toString).toList,
    processIds = () => "all" :: host.runningProcessIds,
    monitorIds = () => "all" :: host.runningMonitorIds,
    outputIds = () => "last" :: tui.outputHistory.ids.map(_.toString),
    skillTargets = skillCommands.targetsFor,
    memoryTargets = memoryCommands.targetsFor,
    imageTargets = imageCommands.targetsFor,
  )

  /** Combined command and skill entries (including aliases) for the interactive `/` prompt popup. */
  def commandTable: List[Tui.CommandEntry] =
    SlashCommand.values.toList.map(c => Tui.CommandEntry(c.usage, c.help, c.aliases.toList)) ++
      skills.map(s => Tui.CommandEntry(s.usage, s.helpDescription))

  /** Completion candidates for the words typed so far: command names, then a command's choices. */
  def complete(words: List[String]): List[String] =
    Commands.complete(words, completionSource)

  /** Handle a slash command line; returns [[Commands.Action]] indicating whether to continue,
    * quit, or send a skill-expanded prompt to the agent. */
  def run(line: String): Commands.Action =
    val (head, arg) = SlashCommand.splitFirst(line)
    val typed = head.toLowerCase(Locale.ROOT)
    SlashCommand.resolve(typed) match
      case None =>
        val all = app.loadAllSkills()
        Skills.active(all).find(_.slashName == typed) match
          case Some(skill) =>
            tui.info(s"running skill ${skill.slashName}")
            Commands.Action.SendPrompt(skill.expand(arg))
          case None =>
            all.find(s => s.slashName == typed && !s.enabled) match
              case Some(disabled) =>
                tui.error(s"Skill ${disabled.slashName} is disabled. Run /skills enable ${disabled.name} to enable it.")
              case None =>
                tui.error(s"unknown command $typed (try /help)")
            Commands.Action.Continue
      case Some(Cmd.Quit) => Commands.Action.Quit
      case Some(cmd) =>
        try dispatch(cmd, arg)
        catch
          case NonFatal(error) =>
            tui.error(Debug.message(error))
            Debug.trace(error)
        Commands.Action.Continue

  private def dispatch(cmd: SlashCommand, arg: String): Unit = cmd match
    case Cmd.Help => tui.showHelpSections(SlashCommand.helpSections(skills))
    case Cmd.Model => modelCommands.switchModel(arg)
    case Cmd.ClassifiedModel => modelCommands.switchClassified(arg)
    case Cmd.Models => modelCommands.show()
    case Cmd.Effort => modelCommands.switchEffort(arg)
    case Cmd.Providers => providersMenu.run(arg)
    case Cmd.Mode => sessionCommands.switchMode(arg)
    case Cmd.Auto => sessionCommands.switchAuto(arg)
    case Cmd.Apply => sessionCommands.applyIsolated()
    case Cmd.Discard => sessionCommands.discardIsolated()
    case Cmd.Perms => statusCommands.permissions(arg)
    case Cmd.Config => configCommands.run(arg)
    case Cmd.Skills => skillCommands.run(arg)
    case Cmd.Interface =>
      val ref =
        if arg.isEmpty then atc.ApiReference.full(app.policy.mode)
        else atc.ApiReference.help(app.policy.mode, arg)
      if ref.startsWith("No API name ") || ref == atc.ApiReference.Unavailable then tui.println(ref)
      else tui.showScala(ref)
    case Cmd.Run => sessionCommands.run(arg)
    case Cmd.Image => imageCommands.run(arg)
    case Cmd.New => sessionCommands.newSession()
    case Cmd.Reset => sessionCommands.reset()
    case Cmd.Compact => sessionCommands.compact(arg)
    case Cmd.Undo => sessionCommands.undo(arg)
    case Cmd.Todos => tui.showTodosNow(host.currentTodos)
    case Cmd.Title =>
      tui.info(tui.nameTab(arg).fold("Terminal tab titles are not enabled here (see `terminalTitle`).")("tab title: " +
        _))
    // Model-generated process names: `println` strips terminal controls.
    case Cmd.Ps => tui.println(host.processSummary)
    case Cmd.Kill =>
      val result = host.killProcess(arg)
      tui.println(result.merge)
      // The agent's handles to those processes are dead now; it should hear why.
      result.foreach(agent.noteProcessesKilled)
    // Model-written monitor names and errors: `println` strips terminal controls.
    case Cmd.Monitors =>
      SlashCommand.words(arg) match
        case Nil => tui.println(host.monitorSummary)
        case sub :: rest if sub.equalsIgnoreCase("stop") =>
          val result = host.stopMonitorsByUser(rest.mkString(" "))
          tui.println(result.merge)
          result.foreach(agent.noteMonitorsStopped)
        case _ => tui.println("/monitors lists the monitors; /monitors stop m<number>|all stops them")
    case Cmd.Cost => statusCommands.showCost()
    case Cmd.Output => statusCommands.output(arg)
    case Cmd.Task => statusCommands.showTask()
    case Cmd.Memory => memoryCommands.run(arg)
    case Cmd.Save => sessionCommands.save(arg)
    case Cmd.Resume => sessionCommands.resume(arg)
    case Cmd.Quit => () // `run` ends the loop instead

object Commands:
  private val SkillTargetSubs: Set[String] = Set("enable", "disable", "delete")
  private val MemoryTargetSubs: Set[String] = Set("list", "show", "delete", "rm", "forget", "clear")
  private val ImageTargetSubs: Set[String] = Set("rm", "remove")

  /** Outcome of executing one slash command line. */
  enum Action:
    case Continue
    case Quit
    case SendPrompt(prompt: String)

  /** Lazy completion providers for [[Commands.complete]]; each supplier is evaluated only
    * when completing an argument position that uses it. */
  final case class CompletionSource(
    labels: () => List[String] = () => Nil,
    efforts: () => List[String] = () => Nil,
    classifiedLabels: () => List[String] = () => Nil,
    scopes: () => List[String] = () => ConfigCommands.ScopeNames,
    skillNames: () => List[String] = () => Nil,
    grantTargets: () => List[String] = () => Nil,
    rejectedTargets: () => List[String] = () => Nil,
    processIds: () => List[String] = () => Nil,
    monitorIds: () => List[String] = () => Nil,
    outputIds: () => List[String] = () => Nil,
    skillTargets: String => List[String] = _ => Nil,
    memoryTargets: String => List[String] = _ => Nil,
    imageTargets: String => List[String] = _ => Nil,
    providerNames: () => List[String] = () => Nil,
  )

  /** Completion candidates for `words` using lazy suppliers in `source`. A command is
    * named as [[SlashCommand.parse]] reads it, so its aliases complete too. */
  def complete(words: List[String], source: CompletionSource = CompletionSource()): List[String] = words match
    case typed :: Nil =>
      val lower = typed.toLowerCase(Locale.ROOT)
      val matchingAliases =
        if !lower.startsWith("/") then Nil
        else
          SlashCommand.values.toList.flatMap: cmd =>
            if cmd.name.startsWith(lower) then Nil
            else cmd.aliases.filter(_.startsWith(lower)).toList
      SlashCommand.names ++ matchingAliases ++ source.skillNames()
    case typed :: args =>
      SlashCommand.parse(typed).toOption.fold(Nil): (command, _) =>
        (command, args) match
          case (Cmd.Model, _ :: Nil) => source.labels()
          case (Cmd.Providers, _ :: Nil) => List("refresh")
          case (Cmd.Providers, sub :: _ :: Nil) if sub.equalsIgnoreCase("refresh") => source.providerNames()
          case (Cmd.Effort, _ :: Nil) => source.efforts()
          case (Cmd.ClassifiedModel, _ :: Nil) => "none" +: source.classifiedLabels()
          case (Cmd.Mode, _ :: Nil) => Mode.values.toList.map(_.label)
          case (Cmd.Auto, _ :: Nil) => List("on", "off")
          case (Cmd.Perms, _ :: Nil) => List("grant", "revoke")
          case (Cmd.Perms, sub :: _ :: Nil) if sub.equalsIgnoreCase("grant") => source.rejectedTargets()
          case (Cmd.Perms, sub :: _ :: Nil) if sub.toLowerCase(Locale.ROOT) == "revoke" => source.grantTargets()
          case (Cmd.Skills, _ :: Nil) => SkillCommands.Subcommands
          case (Cmd.Skills, sub :: _ :: Nil) if SkillTargetSubs(sub.toLowerCase(Locale.ROOT)) =>
            source.skillTargets(sub)
          case (Cmd.Memory, _ :: Nil) => MemoryCommands.Subcommands
          case (Cmd.Memory, sub :: _ :: Nil) if MemoryTargetSubs(sub.toLowerCase(Locale.ROOT)) =>
            source.memoryTargets(sub)
          case (Cmd.Image, _ :: Nil) => ImageCommands.Subcommands
          case (Cmd.Image, sub :: _ :: Nil) if ImageTargetSubs(sub.toLowerCase(Locale.ROOT)) =>
            source.imageTargets(sub)
          case (Cmd.Kill, _ :: Nil) => source.processIds()
          case (Cmd.Monitors, _ :: Nil) => List("stop")
          case (Cmd.Monitors, sub :: _ :: Nil) if sub.toLowerCase(Locale.ROOT) == "stop" => source.monitorIds()
          case (Cmd.Output, _ :: Nil) => source.outputIds()
          case (Cmd.Config, _ :: Nil) => "show" :: ConfigCommands.Setting.values.toList.map(_.key)
          case (Cmd.Config, key :: _ :: Nil) => ConfigCommands.Setting.named(key).fold(Nil)(_.choices)
          case (Cmd.Config, key :: _ :: _ :: Nil) =>
            ConfigCommands.Setting.named(key).fold(Nil)(setting => setting.scopeNames.intersect(source.scopes()))
          case _ => Nil
    case Nil => Nil
