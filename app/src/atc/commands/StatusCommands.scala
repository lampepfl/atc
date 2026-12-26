package atc.commands

import atc.agent.{Agent, InputPredictor}
import atc.lib.TaskNotes
import atc.perms.{Policy, SessionGrant}
import atc.ui.Format

/** Revoking session grants and showing the task notes. */
object StatusCommands:
  /** Revoke `grant`, invalidate predictions, notify the agent, and return the confirmation text. */
  def revokeGrant(policy: Policy, agent: Agent, predictor: InputPredictor, grant: SessionGrant): String =
    predictor.invalidate()
    policy.revoke(grant)
    agent.notePermissionRevoked(grant.describe)
    s"Revoked ${grant.describe} for future operations."

  /** Format `/task` notes, returning `Left(emptyInfo)` when empty or `Right(formattedText)`. */
  def formatTask(notes: TaskNotes, todoCount: Int, includeTodosHint: Boolean): Either[String, String] =
    if notes == TaskNotes() then
      if todoCount > 0 then
        val hint = if includeTodosHint then " — run /todos to view" else ""
        Left(s"No task notes yet (${Format.plural(todoCount, "TODO item")} tracked$hint).")
      else Left("No task notes yet.")
    else
      val sections = Option.when(notes.goal.nonEmpty)(s"Goal: ${notes.goal}").toList ++
        List("Constraints" -> notes.constraints, "Completed" -> notes.completed, "Remaining" -> notes.remaining)
          .filter(_._2.nonEmpty)
          .flatMap((label, values) => s"$label:" :: values.map(v => s"  - $v"))
      Right(sections.mkString("\n"))
