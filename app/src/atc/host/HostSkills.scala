package atc.host

import atc.lib.UserIO
import atc.skills.Skill

import java.util.Locale

/** Host-mediated read-only access to discovered skills and their companion files,
  * keeping `~/.atc` and `.atc` inaccessible to general sandbox file operations. */
private[host] trait HostSkills:
  self: Host =>

  private def resolveSkill(name: String): Skill =
    val normalized = name.trim.toLowerCase(Locale.ROOT).stripPrefix("/")
    val available = skills().filter(_.modelInvocable)
    available.find(_.name == normalized).getOrElse:
      if available.isEmpty then throw IllegalArgumentException(s"Unknown skill '$name' (no skills are available).")
      else
        throw IllegalArgumentException(
          s"Unknown skill '$name'. Available skills: ${available.map(_.name).mkString(", ")}."
        )

  def readSkill(name: String)(using UserIO): String =
    resolveSkill(name).template

  def skillFiles(name: String)(using UserIO): List[String] =
    resolveSkill(name).resourceFiles

  def readSkillFile(name: String, path: String)(using UserIO): String =
    resolveSkill(name).readResource(path)
