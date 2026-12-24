package atc.commands

import atc.Debug
import atc.skills.{Skill, SkillManager, Skills}

import java.nio.file.Path
import java.util.Locale
import scala.util.control.NonFatal

/** What `/skills` shows and changes. */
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

  /** Completion candidates for `/skills <sub> <target>`. */
  def targetsFor(sub: String, all: List[Skill]): List[String] =
    val targets = sub.toLowerCase(Locale.ROOT) match
      case "enable" => all.filterNot(_.enabled)
      case "disable" => all.filter(_.enabled)
      case "delete" => all
      case _ => Nil
    targets.map(SkillManager.refFor(_, all))

  /** Tags appended to a skill row when manual-only or shadowed by a user skill. */
  def statusTags(skill: Skill, all: List[Skill]): String =
    val parts =
      Option.when(skill.disableModelInvocation)("manual only").toList ++
        Option.when(Skills.isShadowed(skill, all))("shadowed by user skill").toList
    if parts.isEmpty then "" else s" [${parts.mkString(", ")}]"

  /** Aligned menu rows for interactive `/skills` menus and target pickers. */
  private[atc] def formatMenuRows(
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

  /** Human-readable skill table of `/skills list`. */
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
