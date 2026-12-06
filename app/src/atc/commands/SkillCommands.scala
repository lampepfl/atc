package atc.commands

import atc.{App, Debug}
import atc.config.Config
import atc.skills.{Skill, SkillManager, Skills}

import java.nio.file.Path
import java.util.Locale
import scala.util.control.NonFatal

/** `/skills`: list discovered skills, enable or disable them, or delete them from disk.
  * With no arguments in an interactive terminal, opens a repeating menu like `/providers`. */
final class SkillCommands(app: App):
  import app.tui

  def run(arg: String): Unit =
    SlashCommand.words(arg) match
      case Nil =>
        val all = app.loadAllSkills()
        if all.isEmpty then tui.info(SkillCommands.EmptyMessage)
        else if tui.menusAvailable then menu()
        else list(all)
      case sub :: Nil if sub.equalsIgnoreCase("list") =>
        val all = app.loadAllSkills()
        if all.isEmpty then tui.info(SkillCommands.EmptyMessage) else list(all)
      case sub :: Nil if sub.equalsIgnoreCase("enable") =>
        val all = app.loadAllSkills()
        pickTarget(all.filterNot(_.enabled), all, "Enable a skill", "All discovered skills are already enabled.")
          .foreach(setEnabled(_, enabled = true))
      case sub :: target :: Nil if sub.equalsIgnoreCase("enable") =>
        resolveAndRun(app.loadAllSkills(), target)(setEnabled(_, enabled = true))
      case sub :: Nil if sub.equalsIgnoreCase("disable") =>
        val all = app.loadAllSkills()
        pickTarget(all.filter(_.enabled), all, "Disable a skill", "All discovered skills are already disabled.")
          .foreach(setEnabled(_, enabled = false))
      case sub :: target :: Nil if sub.equalsIgnoreCase("disable") =>
        resolveAndRun(app.loadAllSkills(), target)(setEnabled(_, enabled = false))
      case sub :: Nil if sub.equalsIgnoreCase("delete") =>
        val all = app.loadAllSkills()
        pickTarget(all, all, "Delete a skill", SkillCommands.EmptyMessage)
          .foreach(confirmAndDelete)
      case sub :: target :: Nil if sub.equalsIgnoreCase("delete") =>
        resolveAndRun(app.loadAllSkills(), target)(confirmAndDelete)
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
    tui.menuLoop("Skills", exitWhenEmpty = true): () =>
      val all = app.loadAllSkills()
      SkillCommands.formatMenuRows(all, all, maxDesc = 54, includeTags = true).zip(all).map: (row, skill) =>
        row -> (() => actions(skill.name, skill.source))

  private def actions(name: String, source: Skill.Source): Unit =
    val all = app.loadAllSkills()
    SkillManager.findExact(all, name, source).foreach: skill =>
      val location = Skills.displayLocation(skill, app.cwd)
      val toggleLabel = if skill.enabled then "Disable" else "Enable"
      val offered: List[(String, () => Unit)] = List(
        toggleLabel -> (() => setEnabled(skill, !skill.enabled)),
        "Delete" -> (() => confirmAndDeleteFromMenu(skill)),
      )
      val title = s"/${skill.name} (${skill.source.label}) — $location"
      tui.chooseOrBack(title, offered.map(_._1)).foreach(i => offered(i)._2())

  private def pickTarget(
    candidates: List[Skill],
    all: List[Skill],
    title: String,
    emptyMessage: String,
  ): Option[Skill] =
    if candidates.isEmpty then
      tui.info(emptyMessage)
      None
    else if !tui.menusAvailable then
      list(candidates)
      None
    else
      val rows = SkillCommands.formatMenuRows(candidates, all, maxDesc = 50, includeTags = false)
      tui.chooseOrBack(title, rows).flatMap(candidates.lift)

  private def resolveAndRun(all: List[Skill], rawRef: String)(op: Skill => Unit): Unit =
    SkillManager.resolveTarget(all, rawRef) match
      case Left(err) => tui.error(err)
      case Right(skill) => op(skill)

  private def setEnabled(skill: Skill, enabled: Boolean): Unit =
    SkillCommands.setEnabled(skill, enabled, Config.globalDir, app.projectSkillsRoot) match
      case Right((true, msg)) => tui.success(msg)
      case Right((false, msg)) => tui.info(msg)
      case Left(err) => tui.error(err)

  private def confirmAndDelete(skill: Skill): Unit =
    if tui.confirm(SkillCommands.deleteQuestion(skill, app.cwd)) then deleteSkill(skill)
    else tui.info("Cancelled.")

  private def confirmAndDeleteFromMenu(skill: Skill): Unit =
    if tui.chooseOrBack(SkillCommands.deleteQuestion(skill, app.cwd), List("Delete")).isDefined then deleteSkill(skill)

  private def deleteSkill(skill: Skill): Unit =
    SkillCommands.delete(skill, Config.globalDir, app.projectSkillsRoot, app.cwd) match
      case Right(msg) => tui.success(msg)
      case Left(err) => tui.error(err)

object SkillCommands:
  val Subcommands: List[String] = List("list", "enable", "disable", "delete")

  val EmptyMessage: String =
    "No skills found in ~/.atc/skills or .atc/skills."

  def deleteQuestion(skill: Skill, cwd: Path): String =
    s"Delete ${skill.source.label} skill '/${skill.name}' (${Skills.displayLocation(skill, cwd)})?"

  /** Enable or disable `skill`, returning `Right((changed, message))` or `Left(error)`. */
  def setEnabled(
    skill: Skill,
    enabled: Boolean,
    globalDir: Path,
    projectSkillsRoot: Path,
  ): Either[String, (Boolean, String)] =
    if skill.enabled == enabled then
      val state = if enabled then "enabled" else "disabled"
      Right((false, s"Skill /${skill.name} (${skill.source.label}) is already $state."))
    else
      try
        SkillManager.setEnabled(skill, enabled, globalDir, Some(projectSkillsRoot))
        val verb = if enabled then "Enabled" else "Disabled"
        Right((true, s"$verb ${skill.source.label} skill /${skill.name}."))
      catch
        case NonFatal(e) =>
          Debug.trace(e)
          Left(s"Could not update skill /${skill.name}: ${Debug.message(e)}")

  /** Delete `skill` from disk, returning the confirmation message or an error. */
  def delete(skill: Skill, globalDir: Path, projectSkillsRoot: Path, cwd: Path): Either[String, String] =
    try
      val removed = SkillManager.delete(skill, globalDir, Some(projectSkillsRoot), cwd)
      Right(s"Deleted ${skill.source.label} skill /${skill.name} ($removed).")
    catch
      case NonFatal(e) =>
        Debug.trace(e)
        Left(s"Could not delete skill /${skill.name}: ${Debug.message(e)}")

  /** Tags appended to a skill row when manual-only or shadowed by a user skill. */
  def statusTags(skill: Skill, all: List[Skill]): String =
    val parts =
      Option.when(skill.disableModelInvocation)("manual only").toList ++
        Option.when(Skills.isShadowed(skill, all))("shadowed by user skill").toList
    if parts.isEmpty then "" else s" [${parts.mkString(", ")}]"

  /** Aligned menu rows for interactive `/skills` menus and target pickers. */
  private[commands] def formatMenuRows(
    candidates: List[Skill],
    all: List[Skill],
    maxDesc: Int,
    includeTags: Boolean,
  ): List[String] =
    val nameWidth = candidates.map(_.name.length).maxOption.getOrElse(0)
    candidates.map: skill =>
      val status = if skill.enabled then "on " else "off"
      val scope = skill.source.label.padTo(7, ' ')
      val tags = if includeTags then statusTags(skill, all) else ""
      val desc = Skills.truncateDescription(skill.description, maxDesc)
      s"${skill.name.padTo(nameWidth, ' ')}  $status  $scope  $desc$tags"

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
