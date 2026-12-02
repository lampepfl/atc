package atc.commands

import atc.App
import atc.lib.TaskNotes
import atc.llm.TokenUsage
import atc.perms.SessionGrant
import atc.ui.Format

/** `/perms`, `/cost`, `/task` and `/output`: what the session has been granted, has
  * spent and is working on, and what its tool calls returned. */
final class StatusCommands(app: App):
  import app.{agent, policy, tui}

  /** `/perms`: session grant selection and revocation; configured policy is unchanged. */
  def permissions(arg: String): Unit =
    val grants = policy.sessionGrants
    def list(): Unit =
      if grants.isEmpty then tui.info("No session grants.")
      else
        tui.println("Session grants (use /perms revoke <number|all>):")
        grants.zipWithIndex.foreach((grant, index) => tui.println(s"  ${index + 1}. ${grant.describe}"))
    def revoke(grant: SessionGrant): Unit =
      app.predictor.invalidate()
      policy.revoke(grant)
      agent.notePermissionRevoked(grant.describe)
      tui.success(s"Revoked ${grant.describe} for future operations.")
    SlashCommand.words(arg) match
      case Nil =>
        tui.showIndented(policy.summary)
        list()
        if grants.nonEmpty then
          tui.info("Revoking a grant applies to future operations; /kill stops running processes.")
      case sub :: target :: Nil if sub.equalsIgnoreCase("revoke") && target.equalsIgnoreCase("all") =>
        if grants.isEmpty then list() else grants.foreach(revoke)
      case sub :: number :: Nil if sub.equalsIgnoreCase("revoke") =>
        number.toIntOption.flatMap(n => grants.lift(n - 1)) match
          case Some(grant) => revoke(grant)
          case None => tui.error("Unknown grant number. Run /perms to list current grants.")
      case sub :: Nil if sub.equalsIgnoreCase("revoke") =>
        if !tui.menusAvailable || grants.isEmpty then list()
        else
          val rows = grants.zipWithIndex.map((grant, index) => s"${index + 1}. ${grant.describe}")
          tui.choose("Revoke a session grant", rows).flatMap(row => grants.lift(rows.indexOf(row))).foreach(revoke)
      case _ => tui.error("Usage: /perms [revoke [number|all]]")

  /** `/cost`: token usage in total and, when there is more than one purpose, by purpose. */
  def showCost(): Unit =
    val by = agent.usageByPurpose
    val total = by.foldLeft(TokenUsage())((acc, entry) => acc + entry._2)
    val totalSum = total.input + total.output
    val summary =
      if totalSum >= 1000 then s"${Format.count(totalSum)} total (${StatusCommands.formatUsage(total)})"
      else StatusCommands.formatUsage(total)
    tui.println(s"Tokens: $summary; tool calls: ${Format.grouped(agent.toolCalls)}")
    if by.size > 1 then
      val pad = by.map(_._1.length).max.max(12)
      by.foreach: (purpose, u) =>
        tui.println(s"  ${purpose.padTo(pad, ' ')}  ${StatusCommands.formatUsage(u)}")
    val breakdown = agent.contextBreakdown
    val window = breakdown.window.fold(" (no contextWindow configured for this model)")(_ => "")
    val split =
      s" (system + tools ~${Format.count(breakdown.fixedTokens)}, history ~${Format.count(breakdown.historyTokens)})"
    tui.println(
      s"${Format.contextUsage(breakdown.tokens, breakdown.window)} estimated for the next request$split$window"
    )
    for
      _ <- breakdown.window
      reserve <- breakdown.outputReserve
    do
      val thresholdPct = math.round(agent.config.autoCompactThreshold * 100)
      tui.info(s"Auto-compact at $thresholdPct% of context window; output reserve ~${Format.count(reserve)} tokens.")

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
    val notes = app.host.currentTaskNotes
    if notes == TaskNotes() then
      val todoCount = app.host.currentTodos.size
      if todoCount > 0 then
        tui.info(s"No task notes yet (${Format.plural(todoCount, "TODO item")} tracked — run /todos to view).")
      else tui.info("No task notes yet.")
    else
      if notes.goal.nonEmpty then tui.println(s"Goal: ${notes.goal}")
      val lists =
        List("Constraints" -> notes.constraints, "Completed" -> notes.completed, "Remaining" -> notes.remaining)
      lists.filter(_._2.nonEmpty).foreach: (label, values) =>
        tui.println(s"$label:")
        values.foreach(value => tui.println(s"  - $value"))

object StatusCommands:
  /** Format token usage including cache hit rate when cached prompt tokens were read. */
  private[commands] def formatUsage(u: TokenUsage): String =
    val cache =
      if u.cacheRead <= 0 then ""
      else
        val pct =
          if u.input > 0 then s", ${math.min(100L, math.round(u.cacheRead.toDouble * 100.0 / u.input))}%"
          else ""
        s" (cached ${Format.grouped(u.cacheRead)}$pct)"
    s"input ${Format.grouped(u.input)}$cache, output ${Format.grouped(u.output)}"
