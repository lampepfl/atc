package atc.commands

import atc.{Debug, TextFiles}
import atc.lib.{MemoryKind, MemoryOptions}
import atc.memory.{MemoryStore, StoredMemory}
import atc.perms.{MemoryKey, MemoryScope, Policy}

import java.util.Locale
import scala.annotation.tailrec
import scala.util.control.NonFatal

/** What `/memory` shows and changes: the user's private persistent memories. It runs directly
  * for the trusted user and never enters conversation history, so the user can also inspect or
  * seed classified memories safely without exposing them to the untrusted model. */
object MemoryCommands:
  val Subcommands: List[String] = List("list", "show", "search", "add", "delete", "clear")
  val Usage: String =
    "Usage: /memory [list [project|global] | show <key> | search <query> | add [--classified] [--kind <kind>] [--tags a,b] [--summary <text>] <key> <content> | delete <key> | clear [project|global|all]]"
  val EmptyMessage: String = "No memories stored yet (project or global)."

  /** Completion candidates for `/memory <sub> <target>`. */
  def targetsFor(memoryStore: MemoryStore, sub: String): List[String] = sub.toLowerCase(Locale.ROOT) match
    case "list" => List("project", "global")
    case "show" | "delete" | "rm" | "forget" => memoryStore.allForUser().map(_.key)
    case "clear" => List("project", "global", "all")
    case _ => Nil

  def emptyMessage(scope: Option[MemoryScope]): String = scope match
    case None => EmptyMessage
    case Some(s) => s"No ${s.label} memories stored yet."

  def isEffectivelyClassified(entry: StoredMemory, policy: Policy): Boolean =
    entry.classified || policy.configMemoryPerm(entry.key).classified

  def parseOptionalScope(arg: String): Either[String, Option[MemoryScope]] =
    arg.trim.toLowerCase(Locale.ROOT) match
      case "" | "all" => Right(None)
      case "project" => Right(Some(MemoryScope.Project))
      case "global" => Right(Some(MemoryScope.Global))
      case other => Left(s"Unknown memory scope '$other' (expected project or global).")

  def parseClearScopes(raw: String): Either[String, List[MemoryScope]] =
    raw.trim.toLowerCase(Locale.ROOT) match
      case "" | "project" => Right(List(MemoryScope.Project))
      case "global" => Right(List(MemoryScope.Global))
      case "all" => Right(List(MemoryScope.Project, MemoryScope.Global))
      case other => Left(s"Unknown scope '$other' (expected project, global, or all).")

  def clearPrompt(targets: List[MemoryScope], count: Int): (String, String) =
    val label = if targets.size == 2 then "project and global" else targets.head.label
    val noun = if count == 1 then "memory" else "memories"
    label -> s"Delete $count $label $noun?"

  def clear(memoryStore: MemoryStore, targets: List[MemoryScope], label: String): String =
    val removed = targets.map(memoryStore.clearScope).sum
    val noun = if removed == 1 then "memory" else "memories"
    s"Cleared $removed $label $noun."

  def lookupKey(memoryStore: MemoryStore, rawKey: String): Either[String, StoredMemory] =
    val normalized =
      try Right(MemoryKey.normalizeKey(rawKey))
      catch case e: IllegalArgumentException => Left(Debug.message(e))
    normalized.flatMap(key => memoryStore.get(key).toRight(s"No memory stored at '$key'."))

  def delete(memoryStore: MemoryStore, key: String): (Boolean, String) =
    if memoryStore.delete(key) then (true, s"Deleted memory '$key'.")
    else (false, s"Memory '$key' was already removed.")

  /** Parse and persist a `/memory add ...` command, honoring both explicit `--classified`
    * and configured policy classification rules. */
  def add(memoryStore: MemoryStore, policy: Policy, rest: String): Either[String, String] =
    parseAddArgs(rest).flatMap: parsed =>
      try
        val key = MemoryKey.normalizeKey(parsed.rawKey)
        val policyClassified = policy.configMemoryPerm(key).classified
        val options = MemoryOptions(kind = parsed.kind, summary = parsed.summary, tags = parsed.tags)
        if parsed.classified || policyClassified then
          // Validate content before preparing the slot so a user typo never deletes an existing
          // plain entry or leaves an empty classified placeholder behind.
          val cleanContent = MemoryStore.validateClassifiedContent(parsed.content)
          val validOpts = memoryStore.prepareClassifiedSlot(key, options)
          memoryStore.commitClassifiedContent(key, cleanContent, validOpts)
          val note = if policyClassified && !parsed.classified then " (marked classified by policy)" else ""
          Right(s"Saved classified memory '$key'$note.")
        else
          memoryStore.putPlain(key, parsed.content, options)
          Right(s"Saved memory '$key'.")
      catch
        case NonFatal(e) =>
          Debug.trace(e)
          Left(s"Could not save memory: ${Debug.message(e)}")

  final case class ParsedAdd(
    rawKey: String,
    content: String,
    classified: Boolean,
    kind: MemoryKind,
    tags: List[String],
    summary: String = "",
  )

  /** Parse `/memory add [--classified] [--kind <kind>] [--tags a,b] [--summary <text>] <key> <content>`. */
  def parseAddArgs(rest: String): Either[String, ParsedAdd] =
    def nextToken(s: String): Option[(String, String)] =
      val trimmed = s.trim
      if trimmed.isEmpty then None else Some(SlashCommand.splitFirst(trimmed))

    def nextQuotedOrWord(s: String): Option[(String, String)] =
      val trimmed = s.trim
      if trimmed.isEmpty then None
      else if trimmed.startsWith("\"") || trimmed.startsWith("'") then
        val quote = trimmed.charAt(0)
        val sb = StringBuilder()
        var i = 1
        var closed = false
        while i < trimmed.length && !closed do
          val c = trimmed.charAt(i)
          if c == '\\' && i + 1 < trimmed.length && (trimmed.charAt(i + 1) == quote || trimmed.charAt(i + 1) == '\\')
          then
            sb.append(trimmed.charAt(i + 1))
            i += 2
          else if c == quote then
            closed = true
            i += 1
          else
            sb.append(c)
            i += 1
        if closed then Some(sb.toString -> trimmed.substring(i).trim) else None
      else Some(SlashCommand.splitFirst(trimmed))

    @tailrec
    def loop(
      remaining: String,
      classified: Boolean,
      kind: MemoryKind,
      tags: List[String],
      summary: String,
    ): Either[String, ParsedAdd] =
      nextToken(remaining) match
        case Some((tok, after)) if tok == "--classified" || tok == "-c" =>
          loop(after, classified = true, kind, tags, summary)
        case Some((tok, after)) if tok == "--kind" || tok == "-k" =>
          nextToken(after) match
            case None => Left("Missing value after --kind.")
            case Some((kindStr, afterKind)) =>
              val parsedKind =
                try Right(MemoryStore.parseKind(kindStr))
                catch case e: IllegalArgumentException => Left(Debug.message(e))
              parsedKind match
                case Left(err) => Left(err)
                case Right(k) => loop(afterKind, classified, k, tags, summary)
        case Some((tok, after)) if tok == "--tags" || tok == "-t" =>
          nextToken(after) match
            case None => Left("Missing value after --tags.")
            case Some((tagStr, afterTags)) =>
              loop(afterTags, classified, kind, tagStr.split(',').toList.map(_.trim).filter(_.nonEmpty), summary)
        case Some((tok, after)) if tok == "--summary" || tok == "-s" =>
          nextQuotedOrWord(after) match
            case None => Left("Missing or unterminated value after --summary.")
            case Some((sumStr, afterSum)) =>
              loop(afterSum, classified, kind, tags, sumStr)
        case Some((tok, _)) if tok.startsWith("-") =>
          Left(s"Unknown option '$tok'. $Usage")
        case Some((key, content)) if content.nonEmpty =>
          Right(ParsedAdd(key, content, classified, kind, tags, summary))
        case _ =>
          Left(
            "Usage: /memory add [--classified] [--kind <kind>] [--tags a,b] [--summary <text>] <key> <content>"
          )

    loop(rest.trim, classified = false, kind = MemoryKind.Note, tags = Nil, summary = "")

  /** Aligned menu rows for interactive `/memory` menus and pickers. */
  private[atc] def formatMenuRows(entries: List[StoredMemory], policy: Policy): List[String] =
    val keyWidth = entries.map(_.key.length).maxOption.getOrElse(0).min(42)
    entries.map: entry =>
      val classified = isEffectivelyClassified(entry, policy)
      val kind = MemoryStore.kindLabel(entry.kind).padTo(10, ' ')
      val preview =
        if classified then "[classified]"
        else truncate(entry.summary, 48)
      s"${entry.key.padTo(keyWidth, ' ')}  $kind  $preview"

  def formatList(entries: List[StoredMemory], policy: Policy): String =
    if entries.isEmpty then EmptyMessage
    else
      val keyWidth = entries.map(_.key.length).maxOption.getOrElse(0).min(48)
      val rows = entries.map: entry =>
        val classified = isEffectivelyClassified(entry, policy)
        val kind = MemoryStore.kindLabel(entry.kind)
        val perm = policy.configMemoryPerm(entry.key)
        val accessBadge = if perm.canRead then "" else " [no config access]"
        val tags = if !classified && entry.tags.nonEmpty then s" #${entry.tags.mkString(" #")}" else ""
        val detail =
          if classified then "[classified — use /memory show <key>]"
          else truncate(entry.summary, 72) + tags
        s"  ${entry.key.padTo(keyWidth, ' ')}  [${kind.padTo(10, ' ')}]  $detail$accessBadge"
      ("Memories (use /memory show|add|delete|clear):" :: rows).mkString("\n")

  def formatEntry(entry: StoredMemory, policy: Policy): String =
    val perm = policy.configMemoryPerm(entry.key)
    val classLabel =
      if entry.classified && perm.classified then "classified (partition + policy)"
      else if entry.classified then "classified (partition)"
      else if perm.classified then "classified (policy)"
      else "unclassified"
    val header = List(
      s"Key:        ${entry.key}",
      s"Scope:      ${entry.scope.label}",
      s"Kind:       ${MemoryStore.kindLabel(entry.kind)}",
      s"Status:     $classLabel (config access: ${perm.access.label}${if perm.locked then ", locked" else ""})",
      s"Updated:    ${entry.updatedAt}",
    ) ++
      Option.when(entry.tags.nonEmpty)(s"Tags:       ${entry.tags.mkString(", ")}") ++
      Option.when(entry.summary.nonEmpty)(s"Summary:    ${entry.summary}")
    (header :+ "" :+ entry.content).mkString("\n")

  private[commands] def truncate(text: String, maxChars: Int): String =
    TextFiles.truncateEllipsis(TextFiles.collapseWhitespace(text), maxChars)
