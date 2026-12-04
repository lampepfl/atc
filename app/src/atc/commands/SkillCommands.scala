package atc.commands

import atc.{App, Debug}
import atc.config.Config
import atc.skills.{Skill, SkillManager, Skills}
import atc.ui.Menus

import java.nio.file.Path
import java.util.Locale
import scala.util.control.NonFatal

/** `/skills`: list discovered skills, enable or disable them, or delete them from disk.
  * With no arguments in an interactive terminal, opens a repeating menu like `/providers`. */
final class SkillCommands(app: App):
  import app.tui

  def run(arg: String): Unit =
    val all = app.loadAllSkills()
    SlashCommand.words(arg) match
      case Nil =>
        if all.isEmpty then tui.info(SkillCommands.EmptyMessage)
        else if tui.menusAvailable then menu()
        else list(all)
      case sub :: Nil if sub.equalsIgnoreCase("list") =>
        if all.isEmpty then tui.info(SkillCommands.EmptyMessage) else list(all)
      case sub :: Nil if sub.equalsIgnoreCase("enable") =>
        pickTarget(all.filterNot(_.enabled), "Enable a skill", "All discovered skills are already enabled.")
          .foreach(setEnabled(_, enabled = true))
      case sub :: target :: Nil if sub.equalsIgnoreCase("enable") =>
        resolveAndRun(all, target)(setEnabled(_, enabled = true))
      case sub :: Nil if sub.equalsIgnoreCase("disable") =>
        pickTarget(all.filter(_.enabled), "Disable a skill", "All discovered skills are already disabled.")
          .foreach(setEnabled(_, enabled = false))
      case sub :: target :: Nil if sub.equalsIgnoreCase("disable") =>
        resolveAndRun(all, target)(setEnabled(_, enabled = false))
      case sub :: Nil if sub.equalsIgnoreCase("delete") =>
        pickTarget(all, "Delete a skill", SkillCommands.EmptyMessage)
          .foreach(confirmAndDelete)
      case sub :: target :: Nil if sub.equalsIgnoreCase("delete") =>
        resolveAndRun(all, target)(confirmAndDelete)
      case _ =>
        tui.error("Usage: /skills [list | enable <name> | disable <name> | delete <name>]")

  /** Completion candidates for `/skills <subcommand> <target>`. */
  def targetsFor(sub: String): List[String] =
    val all = app.loadAllSkills()
    val filtered = sub.toLowerCase(Locale.ROOT) match
      case "enable" => all.filterNot(_.enabled)
      case "disable" => all.filter(_.enabled)
      case "delete" => all
      case _ => Nil
    filtered.map(SkillManager.refFor(_, all))

  private def list(all: List[Skill]): Unit =
    tui.println(SkillCommands.formatList(all, app.cwd))

  private def menu(): Unit =
    var open = true
    var last = 0
    while open do
      val rows = entries()
      if rows.isEmpty then open = false
      else
        val initial = math.min(last, rows.size - 1)
        tui.chooseIndex("Skills", rows.map(_._1) :+ Menus.DoneLabel, initial)
          .flatMap(i => rows.lift(i).map(i -> _)) match
          case Some((i, (_, act))) =>
            last = i
            act()
          case None => open = false

  private def entries(): List[(String, () => Unit)] =
    val all = app.loadAllSkills()
    val nameWidth = all.map(_.name.length).maxOption.getOrElse(0)
    all.map: skill =>
      val status = if skill.enabled then "on " else "off"
      val scope = skill.source.label.padTo(7, ' ')
      val tags = SkillCommands.statusTags(skill, all)
      val desc = Skills.truncateDescription(skill.description, 54)
      val row = s"${skill.name.padTo(nameWidth, ' ')}  $status  $scope  $desc$tags"
      row -> (() => actions(skill.name, skill.source))

  private def actions(name: String, source: Skill.Source): Unit =
    val all = app.loadAllSkills()
    SkillManager.findExact(all, name, source).foreach: skill =>
      val location = Skills.displayLocation(skill, app.cwd)
      val toggleLabel = if skill.enabled then "Disable" else "Enable"
      val offered: List[(String, () => Unit)] = List(
        toggleLabel -> (() => setEnabled(skill, !skill.enabled)),
        "Delete" -> (() => confirmAndDeleteFromMenu(skill, location)),
      )
      val title = s"/${skill.name} (${skill.source.label}) — $location"
      tui.chooseOrBack(title, offered.map(_._1)).foreach(i => offered(i)._2())

  private def pickTarget(candidates: List[Skill], title: String, emptyMessage: String): Option[Skill] =
    if candidates.isEmpty then
      tui.info(emptyMessage)
      None
    else if !tui.menusAvailable then
      list(candidates)
      None
    else
      val nameWidth = candidates.map(_.name.length).maxOption.getOrElse(0)
      val rows = candidates.map: s =>
        val status = if s.enabled then "on " else "off"
        val scope = s.source.label.padTo(7, ' ')
        s"${s.name.padTo(nameWidth, ' ')}  $status  $scope  ${Skills.truncateDescription(s.description, 50)}"
      tui.chooseOrBack(title, rows).flatMap(candidates.lift)

  private def resolveAndRun(all: List[Skill], rawRef: String)(op: Skill => Unit): Unit =
    SkillManager.resolveTarget(all, rawRef) match
      case Left(err) => tui.error(err)
      case Right(skill) => op(skill)

  private def setEnabled(skill: Skill, enabled: Boolean): Unit =
    if skill.enabled == enabled then
      val state = if enabled then "enabled" else "disabled"
      tui.info(s"Skill /${skill.name} (${skill.source.label}) is already $state.")
    else
      try
        SkillManager.setEnabled(skill, enabled, Config.globalDir, Some(app.projectSkillsRoot))
        val verb = if enabled then "Enabled" else "Disabled"
        tui.success(s"$verb ${skill.source.label} skill /${skill.name}.")
      catch
        case NonFatal(e) =>
          tui.error(s"Could not update skill /${skill.name}: ${Debug.message(e)}")
          Debug.trace(e)

  private def confirmAndDelete(skill: Skill): Unit =
    val location = Skills.displayLocation(skill, app.cwd)
    val question = s"Delete ${skill.source.label} skill '/${skill.name}' ($location)?"
    if tui.confirm(question) then deleteSkill(skill)
    else tui.info("Cancelled.")

  private def confirmAndDeleteFromMenu(skill: Skill, location: String): Unit =
    val question = s"Delete ${skill.source.label} skill '/${skill.name}' ($location)?"
    if tui.chooseOrBack(question, List("Delete")).isDefined then deleteSkill(skill)

  private def deleteSkill(skill: Skill): Unit =
    try
      val removed = SkillManager.delete(skill, Config.globalDir, Some(app.projectSkillsRoot), app.cwd)
      tui.success(s"Deleted ${skill.source.label} skill /${skill.name} ($removed).")
    catch
      case NonFatal(e) =>
        tui.error(s"Could not delete skill /${skill.name}: ${Debug.message(e)}")
        Debug.trace(e)

object SkillCommands:
  val Subcommands: List[String] = List("list", "enable", "disable", "delete")

  val EmptyMessage: String =
    "No skills found in ~/.atc/skills or .atc/skills."

  /** Tags appended to a skill row when manual-only or shadowed by a user skill. */
  def statusTags(skill: Skill, all: List[Skill]): String =
    val parts =
      Option.when(skill.disableModelInvocation)("manual only").toList ++
        Option.when(Skills.isShadowed(skill, all))("shadowed by user skill").toList
    if parts.isEmpty then "" else s" [${parts.mkString(", ")}]"

  /** Human-readable skill table shared by TUI `/skills list` and IDE `/skills list`. */
  def formatList(all: List[Skill], cwd: Path): String =
    if all.isEmpty then EmptyMessage
    else
      val nameWidth = all.map(_.slashName.length).maxOption.getOrElse(0)
      val rows = all.map: s =>
        val status = if s.enabled then "on " else "off"
        val scope = s.source.label.padTo(7, ' ')
        val tags = statusTags(s, all)
        val location = Skills.displayLocation(s, cwd)
        val desc = Skills.truncateDescription(s.description, 72)
        s"  ${s.slashName.padTo(nameWidth, ' ')}  $status  $scope  $desc$tags\n" +
          s"  ${" " * nameWidth}  $location"
      ("Skills (use /skills enable|disable|delete <name>):" :: rows).mkString("\n")
