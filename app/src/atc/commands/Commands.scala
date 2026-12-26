package atc.commands

import atc.commands.SlashCommand as Cmd
import atc.perms.Mode

import java.util.Locale

/** Tab completion of slash commands. [[SlashCommand]] is the table of commands. */
object Commands:
  private val SkillTargetSubs: Set[String] = Set("enable", "disable", "delete")
  private val MemoryTargetSubs: Set[String] = Set("list", "show", "delete", "rm", "forget", "clear")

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
    skillTargets: String => List[String] = _ => Nil,
    memoryTargets: String => List[String] = _ => Nil,
    providerNames: () => List[String] = () => Nil,
  )

  /** Completion candidates for `words` using lazy suppliers in `source`. Commands are resolved
    * via [[SlashCommand.parse]] so aliases complete too. Arguments to `/image` and `/output`
    * refer to client-local state, so the client completes them itself. */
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
          case (Cmd.AutoReject, _ :: Nil) => List("off", "0", "30", "60")
          case (Cmd.Perms, _ :: Nil) => List("grant", "revoke")
          case (Cmd.Perms, sub :: _ :: Nil) if sub.equalsIgnoreCase("grant") => source.rejectedTargets()
          case (Cmd.Perms, sub :: _ :: Nil) if sub.equalsIgnoreCase("revoke") => source.grantTargets()
          case (Cmd.Skills, _ :: Nil) => SkillCommands.Subcommands
          case (Cmd.Skills, sub :: _ :: Nil) if SkillTargetSubs(sub.toLowerCase(Locale.ROOT)) =>
            source.skillTargets(sub)
          case (Cmd.Memory, _ :: Nil) => MemoryCommands.Subcommands
          case (Cmd.Memory, sub :: _ :: Nil) if MemoryTargetSubs(sub.toLowerCase(Locale.ROOT)) =>
            source.memoryTargets(sub)
          case (Cmd.Kill, _ :: Nil) => source.processIds()
          case (Cmd.Monitors, _ :: Nil) => List("stop")
          case (Cmd.Monitors, sub :: _ :: Nil) if sub.equalsIgnoreCase("stop") => source.monitorIds()
          case (Cmd.Config, _ :: Nil) => "show" :: ConfigCommands.Setting.values.toList.map(_.key)
          case (Cmd.Config, key :: _ :: Nil) => ConfigCommands.Setting.named(key).fold(Nil)(_.choices)
          case (Cmd.Config, key :: _ :: _ :: Nil) =>
            ConfigCommands.Setting.named(key).fold(Nil)(setting => setting.scopeNames.intersect(source.scopes()))
          case _ => Nil
    case Nil => Nil
