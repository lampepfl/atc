package atc.perms

import atc.TextFiles
import atc.platform.PlatformPath

import java.nio.file.Path
import scala.concurrent.duration.FiniteDuration

/** What the user answers to a permission prompt. */
enum Decision:
  case AllowOnce, AllowSession, Deny
  /** Allow for the session and save the grant to the project config, so later sessions have it. */
  case AllowAlways
  /** Do not grant the request; return the user's instructions to the agent. */
  case Revise(instructions: String)
  /** Denied because nobody answered within the auto-reject timeout: the user did not
    * decide, and is probably away. */
  case TimedOut

  def allows: Boolean = this match
    case AllowOnce | AllowSession | AllowAlways => true
    case Deny | Revise(_) | TimedOut => false

/** One pop-up put to the user. Subclasses supply the `label -> value` rows;
  * [[rows]] sanitizes them after the reason, and [[details]] aligns them for the UI. */
sealed trait PermissionRequest:
  def title: String
  def reason: String
  protected def fields: List[(String, String)]

  /** Sanitized `label -> value` rows the user decides on. The model writes every value,
    * so none may draw a row of its own or hide part of itself: line breaks, tabs and
    * invisible characters are shown as escapes. The reason is one line, capped, and comes
    * first, so that what is granted stays next to the question. */
  final def rows: List[(String, String)] =
    val collapsed = TextFiles.collapseWhitespace(reason)
    val shortWhy = PermissionRequest.visibleCapped(collapsed, PermissionRequest.MaxReason)
    Option.when(shortWhy.nonEmpty)("reason" -> shortWhy).toList ++
      fields.map((label, value) => label -> PermissionRequest.visible(value))

  /** Aligned single-line formatting of [[rows]] for terminal prompts. */
  final def details: List[String] =
    val items = rows
    val width = items.map(_._1.length).maxOption.getOrElse(0) + 1
    items.map((label, value) => s"${(label + ":").padTo(width, ' ')} $value")

object PermissionRequest:
  private val MaxReason = 300

  /** `value` with controls, line separators, lone surrogates, and format characters (zero-width
    * and bidi controls among them) written as `\n`, `\r`, `\t`, `\uXXXX`, or `\u{XXXXX}`. */
  def visible(value: String): String =
    val out = StringBuilder(value.length)
    var i = 0
    while i < value.length do
      val cp = value.codePointAt(i)
      appendVisible(out, cp)
      i += Character.charCount(cp)
    out.toString

  /** [[visible]] capped at `maxChars` UTF-16 code units without splitting an escape sequence
    * or a surrogate pair; appends `…` when truncated. */
  private[perms] def visibleCapped(value: String, maxChars: Int): String =
    val out = StringBuilder(value.length.min(maxChars + 1))
    val token = StringBuilder(12)
    var i = 0
    var truncated = false
    while i < value.length && !truncated do
      val cp = value.codePointAt(i)
      token.clear()
      appendVisible(token, cp)
      if out.length + token.length > maxChars then truncated = true
      else
        out.append(token)
        i += Character.charCount(cp)
    if truncated then out.append('…')
    out.toString

  private def appendVisible(out: StringBuilder, cp: Int): Unit =
    val kind = Character.getType(cp)
    cp match
      case '\n' => out.append("\\n")
      case '\r' => out.append("\\r")
      case '\t' => out.append("\\t")
      case _
          if Character.isISOControl(cp) || kind == Character.FORMAT || kind == Character.LINE_SEPARATOR ||
            kind == Character.PARAGRAPH_SEPARATOR || kind == Character.SURROGATE =>
        if cp <= 0xffff then out.append(f"\\u$cp%04x") else out.append(f"\\u{$cp%x}")
      case _ =>
        if Character.isBmpCodePoint(cp) then out.append(cp.toChar)
        else out.append(Character.highSurrogate(cp)).append(Character.lowSurrogate(cp))

/** `ceiling` is the most that configured rules allow at `path`: a rule saved for it can grant no more. */
final case class FileRequest(
  path: Path,
  access: Access,
  current: Perm,
  reason: String,
  alsoChanges: List[String] = Nil,
  ceiling: Access = Access.Write,
) extends PermissionRequest:
  def title: String = s"File access: ${access.label}"
  protected def fields: List[(String, String)] =
    List("path" -> PlatformPath.portable(path), "current" -> current.describe) ++
      Option.when(alsoChanges.nonEmpty)(
        "note" -> s"approving this also changes configured access under this path: ${alsoChanges.mkString(", ")}"
      )

final case class ExecRequest(
  commands: List[String],
  reason: String,
  environment: List[String] = Nil,
  stages: List[String] = Nil
) extends PermissionRequest:
  def title: String = "Run commands"
  protected def fields: List[(String, String)] =
    (if stages.isEmpty then commands else stages).zipWithIndex.map((command, index) =>
      s"command ${index + 1}" -> command
    ) ++
      (environment ++ commands.flatMap(GlobMatcher.leadingAssignments)).distinct.map("env override" -> _) ++
      Option.when(commands.exists(_.contains('*')))("note" ->
        "* matches any arguments; for an interpreter, any code") ++
      Option.when(environment.nonEmpty || commands.exists(GlobMatcher.startsWithAssignment))(
        "note" ->
          "NAME=value sets a variable for the command; PATH, LD_PRELOAD or GIT_CONFIG_* can make it run other code"
      )

final case class NetRequest(hosts: List[String], reason: String) extends PermissionRequest:
  def title: String = "Network access"
  protected def fields: List[(String, String)] =
    val entries = hosts.zipWithIndex.map: (entry, index) =>
      val kind = if NetworkPattern.isUrlPattern(entry) then "url" else "host"
      s"$kind ${index + 1}" -> entry
    entries ++
      Option.when(hosts.exists(NetworkPattern.hasHostWildcard))(
        "note" -> "* in a host matches multiple domains; confirm every matching host is trusted"
      ) ++
      Option.when(hosts.exists(NetworkPattern.isUnrestrictedPath))(
        "note" -> "without a path, this permits any path on that host (use a URL like https://host/path to restrict it)"
      )

/** `ceiling` is the most that configured rules allow at `namespace`: a rule saved for it can grant no more. */
final case class MemoryRequest(
  namespace: String,
  access: Access,
  current: Perm,
  reason: String,
  alsoChanges: List[String] = Nil,
  ceiling: Access = Access.Write,
) extends PermissionRequest:
  def title: String = s"Memory access: ${access.label}"
  protected def fields: List[(String, String)] =
    List("memory" -> namespace, "current" -> current.describe) ++
      Option.when(alsoChanges.nonEmpty)(
        "note" -> s"approving this also changes configured access under this namespace: ${alsoChanges.mkString(", ")}"
      )

/** A user's reply to a permission prompt. For a [[NetRequest]], `hosts` may carry
  * user-edited (e.g. URL-narrowed) patterns to approve instead of the originally requested ones. */
final case class PermissionAnswer(decision: Decision, hosts: Option[List[String]] = None)

/** Shows the permission pop-up to the user. */
trait PermissionPrompter:
  def ask(request: PermissionRequest): Decision
  /** Ask with an optional auto-reject timeout; defaults to ignoring the timeout. */
  def ask(request: PermissionRequest, timeout: Option[FiniteDuration]): Decision = ask(request)
  /** Ask returning a [[PermissionAnswer]] that may carry user-edited network targets. */
  def askAnswer(request: PermissionRequest, timeout: Option[FiniteDuration]): PermissionAnswer =
    PermissionAnswer(ask(request, timeout))
