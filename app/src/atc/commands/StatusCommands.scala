package atc.commands

import atc.App
import atc.agent.{Agent, InputPredictor}
import atc.lib.TaskNotes
import atc.perms.{PermissionRequest, Policy, SessionGrant}
import atc.ui.Format

/** `/perms`, `/cost`, `/task` and `/output`: what the session has been granted, has
  * spent and is working on, and what its tool calls returned. */
final class StatusCommands(app: App):
  import app.{agent, policy, tui}

  /** `/perms`: the permissions, granting requests `auto` rejected, and revoking session
    * grants; the configured policy is unchanged. */
  def permissions(arg: String): Unit =
    val grants = policy.sessionGrants
    val rejected = policy.rejected
    def list(): Unit =
      if grants.isEmpty then tui.info("No session grants.")
      else
        tui.println("Session grants (use /perms revoke <number|all>):")
        grants.zipWithIndex.foreach((grant, index) => tui.println(s"  ${index + 1}. ${grant.describe}"))
    def revoke(grant: SessionGrant): Unit =
      tui.success(StatusCommands.revokeGrant(policy, agent, app.predictor, grant))
    def listRejected(): Unit =
      if rejected.isEmpty then tui.info("No requests rejected by auto.")
      else rejected.zipWithIndex.foreach((entry, index) => tui.println(s"  ${index + 1}. ${entry._2}"))
    def grant(request: PermissionRequest, what: String): Unit =
      if policy.grant(request) then
        app.predictor.invalidate()
        agent.notePermissionGranted(what)
        tui.success(s"Allowed $what for the rest of the session.")
      else tui.warn(s"Cannot grant $what in ${policy.mode.label} mode.")
    SlashCommand.words(arg) match
      case Nil =>
        if rejected.nonEmpty then
          tui.info("Requests rejected by auto (/perms grant <number|all>):")
          listRejected()
        tui.showPermissions(policy.mode, policy.snapshot, grants, app.approveAll)
      case sub :: target :: Nil if sub.equalsIgnoreCase("grant") && target.equalsIgnoreCase("all") =>
        if rejected.isEmpty then listRejected() else rejected.foreach((request, what) => grant(request, what))
      case sub :: number :: Nil if sub.equalsIgnoreCase("grant") =>
        number.toIntOption.flatMap(n => rejected.lift(n - 1)) match
          case Some((request, what)) => grant(request, what)
          case None => tui.error("Unknown request number. Run /perms to list the rejected requests.")
      case sub :: Nil if sub.equalsIgnoreCase("grant") =>
        if !tui.menusAvailable || rejected.isEmpty then listRejected()
        else
          tui.chooseIndex("Allow a rejected request for the session", rejected.map(_._2))
            .flatMap(rejected.lift)
            .foreach((request, what) => grant(request, what))
      case sub :: target :: Nil if sub.equalsIgnoreCase("revoke") && target.equalsIgnoreCase("all") =>
        if grants.isEmpty then list() else grants.foreach(revoke)
      case sub :: number :: Nil if sub.equalsIgnoreCase("revoke") =>
        number.toIntOption.flatMap(n => grants.lift(n - 1)) match
          case Some(grant) => revoke(grant)
          case None => tui.error("Unknown grant number. Run /perms to list current grants.")
      case sub :: Nil if sub.equalsIgnoreCase("revoke") =>
        if !tui.menusAvailable || grants.isEmpty then list()
        else tui.chooseIndex("Revoke a session grant", grants.map(_.describe)).flatMap(grants.lift).foreach(revoke)
      case _ => tui.error("Usage: /perms [grant|revoke [number|all]]")

  /** `/cost`: context usage gauge, session token summary, and per-purpose breakdown. */
  def showCost(): Unit =
    tui.showCost(
      agent.model.ref,
      agent.usageByPurpose,
      agent.toolCalls,
      agent.contextBreakdown,
      agent.config.autoCompactThreshold,
    )

  /** `/output [id|last] [line]`: list the retained tool results, or show one from a line on. */
  def output(arg: String): Unit =
    val history = tui.outputHistory
    SlashCommand.words(arg) match
      case Nil => if history.latest.isEmpty then tui.info("No retained tool output.") else tui.listOutput()
      case id :: line
          if (id.equalsIgnoreCase("last") || id.toIntOption.exists(_ >= 1)) &&
            line.size <= 1 && line.forall(_.toIntOption.exists(_ >= 1)) =>
        val entry = if id.equalsIgnoreCase("last") then history.latest else id.toIntOption.flatMap(history.get)
        entry match
          case Some(e) => tui.showOutput(e, line.headOption.fold(1)(_.toInt))
          case None => tui.error("Output is unavailable. Use /output to list retained results.")
      case _ => tui.error("Use /output <id|last> [line], with a positive line number.")

  /** `/task`: the agent's task notes. */
  def showTask(): Unit =
    StatusCommands.formatTask(app.host.currentTaskNotes, app.host.currentTodos.size, includeTodosHint = true) match
      case Left(info) => tui.info(info)
      case Right(text) => tui.println(text)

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
