package atc.ui

import atc.Letters.lowerCase

/** The user's answer to a permission request or a proposed skill. */
enum Decision:
  case AllowOnce, AllowSession, AllowAlways, Deny
  /** Denied, with instructions for the agent. */
  case Revise(instructions: String)
  /** Auto-rejected because nobody answered before the countdown expired. */
  case TimedOut

  /** The answer as the server reads it, and its instructions. */
  def answer: (String, Option[String]) = this match
    case AllowOnce => ("allow_once", None)
    case AllowSession => ("allow_session", None)
    case AllowAlways => ("allow_always", None)
    case Deny => ("deny", None)
    case Revise(instructions) => ("revise", Some(instructions))
    case TimedOut => ("timed_out", None)

/** A permission decision paired with optional user-edited network URL patterns. */
final case class PermissionDecision(decision: Decision, hosts: Option[List[String]] = None)

/** Shared labels for dialog menus, plus plain-terminal permission reply parsing. */
private[ui] object Menus:
  val AllowOnce = "Allow once"
  val AllowSession = "Allow for this session"
  /** Saving to the project config; `target` is the config path shown to the user. */
  def allowAlways(target: String): String = s"Always allow in this project (save to $target)"
  val ApproveSkill = "Approve and save"
  val DenyLabel = "Deny this request"
  val EditUrlsLabel = "Edit URLs / narrow scope"
  val ReviseLabel = "Tell the agent what to change"
  val OtherLabel = "Write a different answer"
  val AddAnswerLabel = "Add an answer or instructions"
  val YesLabel = "Yes"
  val NoLabel = "No"

  /** Parse a plain-terminal approval reply: exact approvals grant access; any other
    * non-empty input returns revision feedback rather than implicit approval. */
  private[ui] def approvalReply(
    answer: Option[String],
    allowSession: Boolean,
    canSave: Boolean = false,
  ): Decision =
    answer.map(_.trim).filter(_.nonEmpty) match
      case None => Decision.Deny
      case Some(text) => text.lowerCase match
          case "y" | "yes" => Decision.AllowOnce
          case "s" | "session" if allowSession => Decision.AllowSession
          case "a" | "always" if canSave => Decision.AllowAlways
          case "n" | "no" => Decision.Deny
          case _ => Decision.Revise(text)

  /** Parse a plain-terminal permission reply: exact approvals grant access; any other
    * non-empty input returns revision feedback rather than implicit approval.
    * `always` (or `a`) saves the grant only where the prompt offered it (`canSave`). */
  private[ui] def permissionReply(answer: Option[String], canSave: Boolean = false): Decision =
    approvalReply(answer, allowSession = true, canSave = canSave)

  /** Parse a plain-terminal skill approval reply: never accepts session-wide approval. */
  private[ui] def skillReply(answer: Option[String]): Decision =
    approvalReply(answer, allowSession = false)
