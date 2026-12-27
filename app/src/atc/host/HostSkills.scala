package atc.host

import atc.Debug
import atc.lib.{FileSystem, Skill as LibSkill, UserIO}
import atc.perms.{Decision, ScopeId}
import atc.skills.{SkillFileAction, SkillWriter, Skills}

import scala.util.control.NonFatal

/** Host-mediated access to discovered skills (`readSkill`, `searchSkill`) and
  * user-approved project skill creation/updates (`createSkill`), keeping `~/.atc`
  * and `.atc` inaccessible to general sandbox file operations. */
private[host] trait HostSkills:
  self: Host =>

  private def isClassifiedSkillPath(path: java.nio.file.Path): Boolean =
    policy.effective(ScopeId.Base, path).classified

  def readSkill(name: String): Option[LibSkill] =
    val normalized = Skills.normalizeName(name)
    skills().filter(_.modelInvocable).find(_.name == normalized).map(_.toLibSkill(isClassifiedSkillPath))

  def searchSkill(): List[LibSkill] =
    searchSkill("")

  def searchSkill(query: String): List[LibSkill] =
    Skills.search(skills(), query, isClassifiedSkillPath)

  def createSkill(skill: LibSkill)(using UserIO, FileSystem): String =
    createSkill(skill, "")

  def createSkill(skill: LibSkill, reason: String)(using user: UserIO, fs: FileSystem): String =
    if Host.inMonitor then
      throw SecurityException("Access denied: background monitors cannot create or update skills.")
    if ClassifiedImpl.running then
      throw SecurityException("Access denied: classified computations cannot create or update skills.")
    if policy.autoReject.contains(0) then
      throw SecurityException(
        "Access denied: auto-reject is on, so skill changes are rejected without asking the user."
      )
    if !policy.mode.allowsWrite then
      throw SecurityException(
        s"Access denied: the sandbox is in ${policy.mode.label} mode; project skills cannot be created or updated."
      )
    policy.requireScopeOpen(scopeOf(fs))

    val prepared =
      SkillWriter.prepare(
        skillProjectRoot().getOrElse(cwd),
        skillGlobalDir,
        reservedSkillNames,
        skill,
        reason,
        isClassified = isClassifiedSkillPath,
      )
    prepared.writes.find(file => isClassifiedSkillPath(file.target)).foreach: classifiedFile =>
      throw SecurityException(
        s"Access denied: refusing to modify classified file path '${classifiedFile.relativePath}' inside a project skill."
      )

    val preview = prepared.preview
    val verb = if preview.isUpdate then "updating" else "creating"
    val what = s"$verb project skill '/${preview.name}'"
    // Skill writes are always one-shot approvals: never treat or record a standing grant.
    val decision = ui.confirmSkill(preview) match
      case Decision.AllowSession | Decision.AllowAlways => Decision.AllowOnce
      case other => other
    policy.recordDecision(decision, what)

    decision match
      case Decision.AllowOnce =>
        val beforeSnaps = prepared.writes
          .filterNot(_.action == SkillFileAction.Unchanged)
          .map(f => f.relativePath -> FileChange.snapshot(f.target))
          .toMap
        val changed = SkillWriter.applyWrite(prepared)
        try output.skillsChanged()
        catch case NonFatal(e) => Debug.trace(e)
        try
          changed.foreach: file =>
            val before = beforeSnaps.getOrElse(file.relativePath, FileChange.Snapshot(false, Some("")))
            val after = FileChange.snapshot(file.target)
            val op = file.action match
              case SkillFileAction.Delete => "deleted"
              case SkillFileAction.Update => "updated"
              case _ => "created"
            FileChange.between(file.displayPath, op, before, after).foreach(output.fileChanged)
        catch case NonFatal(e) => Debug.trace(e)
        val past = if preview.isUpdate then "Updated" else "Created"
        val writtenCompanions = changed.count(f => f.relativePath != "SKILL.md" && f.action != SkillFileAction.Delete)
        val deletedCompanions = changed.count(_.action == SkillFileAction.Delete)
        val detailParts =
          Option.when(writtenCompanions > 0)(
            if writtenCompanions == 1 then "1 companion file written" else s"$writtenCompanions companion files written"
          ).toList ++
            Option.when(deletedCompanions > 0)(
              if deletedCompanions == 1 then "1 companion file deleted"
              else s"$deletedCompanions companion files deleted"
            ).toList
        val extras = if detailParts.isEmpty then "" else s" (${detailParts.mkString(", ")})"
        val visibility =
          if preview.disableModelInvocation then s"Available manually via /${preview.name}."
          else s"Available via /${preview.name} and readSkill(\"${preview.name}\")."
        s"$past project skill '/${preview.name}' at ${preview.displayDir}SKILL.md$extras. $visibility"
      case Decision.Deny =>
        throw SecurityException(s"Access denied by the user: $what")
      case Decision.TimedOut =>
        throw SecurityException(
          s"Access denied: nobody answered the skill approval request for $what in time, so it was auto-rejected"
        )
      case Decision.Revise(_) =>
        throw SecurityException(s"Skill proposal not approved: $what. The user supplied instructions to revise it.")
      case Decision.AllowSession | Decision.AllowAlways =>
        // Unreachable after normalization above.
        throw SecurityException(s"Access denied: $what")
