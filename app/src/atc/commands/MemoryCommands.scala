package atc.commands

import atc.{App, Debug, TextFiles}
import atc.lib.{MemoryKind, MemoryOptions}
import atc.memory.{MemoryStore, StoredMemory}
import atc.perms.{MemoryKey, MemoryScope, Policy}
import atc.ui.Menus

import java.util.Locale
import scala.util.control.NonFatal

/** `/memory`: inspect, search, add, delete, or clear user-private persistent memories.
  * Runs directly for the trusted user in the terminal and never enters conversation history,
  * so the user can also inspect or seed classified memories safely without exposing them to
  * the untrusted model. */
final class MemoryCommands(app: App):
  import app.{memoryStore, policy, tui}

  def run(arg: String): Unit =
    val trimmed = arg.trim
    if trimmed.isEmpty then
      val all = memoryStore.allForUser()
      if all.isEmpty then tui.info(MemoryCommands.EmptyMessage)
      else if tui.menusAvailable then menu()
      else tui.println(MemoryCommands.formatList(all, policy))
    else
      val parts = trimmed.split("\\s+", 2)
      val sub = parts(0).toLowerCase(Locale.ROOT)
      val rest = if parts.length > 1 then parts(1).trim else ""
      sub match
        case "list" =>
          val scope = MemoryCommands.parseOptionalScope(rest) match
            case Left(err) => tui.error(err); return
            case Right(s) => s
          val entries = memoryStore.allForUser(scope)
          if entries.isEmpty then tui.info(MemoryCommands.emptyMessage(scope))
          else tui.println(MemoryCommands.formatList(entries, policy))
        case "show" =>
          if rest.isEmpty then
            pickEntry(memoryStore.allForUser(), "Inspect a memory", MemoryCommands.EmptyMessage).foreach(showEntry)
          else showKey(rest)
        case "search" =>
          if rest.isEmpty then tui.error("Usage: /memory search <query>")
          else
            val matches = MemoryStore.search(rest, memoryStore.allForUser())
            if matches.isEmpty then tui.info(s"No memories matched '$rest'.")
            else tui.println(MemoryCommands.formatList(matches, policy))
        case "add" =>
          addMemory(rest)
        case "delete" | "rm" | "forget" =>
          if rest.isEmpty then
            pickEntry(memoryStore.allForUser(), "Delete a memory", MemoryCommands.EmptyMessage)
              .foreach(confirmAndDelete)
          else
            val key =
              try MemoryKey.normalizeKey(rest)
              catch
                case e: IllegalArgumentException =>
                  tui.error(Debug.message(e))
                  return
            memoryStore.get(key) match
              case Some(entry) => confirmAndDelete(entry)
              case None => tui.error(s"No memory stored at '$key'.")
        case "clear" =>
          clearScope(rest)
        case _ =>
          tui.error(MemoryCommands.Usage)

  /** Completion candidates for `/memory <subcommand> <target>`. */
  def targetsFor(sub: String): List[String] =
    sub.toLowerCase(Locale.ROOT) match
      case "list" => List("project", "global")
      case "show" | "delete" | "rm" | "forget" => memoryStore.allForUser().map(_.key)
      case "clear" => List("project", "global", "all")
      case _ => Nil

  private def showKey(rawKey: String): Unit =
    val key =
      try MemoryKey.normalizeKey(rawKey)
      catch
        case e: IllegalArgumentException =>
          tui.error(Debug.message(e))
          return
    memoryStore.get(key) match
      case Some(entry) => showEntry(entry)
      case None => tui.error(s"No memory stored at '$key'.")

  private def showEntry(entry: StoredMemory): Unit =
    tui.println(MemoryCommands.formatEntry(entry, policy))

  private def addMemory(rest: String): Unit =
    MemoryCommands.parseAddArgs(rest) match
      case Left(err) => tui.error(err)
      case Right(parsed) =>
        try
          val key = MemoryKey.normalizeKey(parsed.rawKey)
          val policyClassified = policy.configMemoryPerm(key).classified
          val storeAsClassified = parsed.classified || policyClassified
          val options = MemoryOptions(kind = parsed.kind, tags = parsed.tags)
          if storeAsClassified then
            val validOpts = memoryStore.prepareClassifiedSlot(key, options)
            memoryStore.commitClassifiedContent(key, parsed.content, validOpts)
            val note =
              if policyClassified && !parsed.classified then " (marked classified by policy)"
              else ""
            tui.success(s"Saved classified memory '$key'$note.")
          else
            memoryStore.putPlain(key, parsed.content, options)
            tui.success(s"Saved memory '$key'.")
        catch
          case NonFatal(e) =>
            tui.error(s"Could not save memory: ${Debug.message(e)}")
            Debug.trace(e)

  private def confirmAndDelete(entry: StoredMemory): Unit =
    if tui.confirm(s"Delete memory '${entry.key}'?") then
      if memoryStore.delete(entry.key) then tui.success(s"Deleted memory '${entry.key}'.")
      else tui.info(s"Memory '${entry.key}' was already removed.")
    else tui.info("Cancelled.")

  private def clearScope(raw: String): Unit =
    val targets: List[MemoryScope] = raw.trim.toLowerCase(Locale.ROOT) match
      case "" | "project" => List(MemoryScope.Project)
      case "global" => List(MemoryScope.Global)
      case "all" => List(MemoryScope.Project, MemoryScope.Global)
      case other =>
        tui.error(s"Unknown scope '$other' (expected project, global, or all).")
        return
    val count = targets.map(s => memoryStore.allForUser(Some(s)).size).sum
    if count == 0 then tui.info("No memories to clear in that scope.")
    else
      val label = if targets.size == 2 then "all project and global" else targets.head.label
      if tui.confirm(s"Delete $count $label memor${if count == 1 then "y" else "ies"}?") then
        val removed = targets.map(memoryStore.clearScope).sum
        tui.success(s"Cleared $removed $label memor${if removed == 1 then "y" else "ies"}.")
      else tui.info("Cancelled.")

  private def menu(): Unit =
    var open = true
    var last = 0
    while open do
      val all = memoryStore.allForUser()
      if all.isEmpty then open = false
      else
        val keyWidth = all.map(_.key.length).maxOption.getOrElse(0).min(42)
        val rows = all.map: entry =>
          val classified = MemoryCommands.isEffectivelyClassified(entry, policy)
          val kind = MemoryStore.kindLabel(entry.kind).padTo(10, ' ')
          val preview =
            if classified then "[classified]"
            else MemoryCommands.truncate(entry.summary, 48)
          val row = s"${entry.key.padTo(keyWidth, ' ')}  $kind  $preview"
          row -> entry
        val initial = math.min(last, rows.size - 1)
        tui.chooseIndex("Memories", rows.map(_._1) :+ Menus.DoneLabel, initial)
          .flatMap(i => rows.lift(i).map(i -> _._2)) match
          case Some((i, entry)) =>
            last = i
            entryActions(entry.key)
          case None => open = false

  private def entryActions(key: String): Unit =
    memoryStore.get(key).foreach: entry =>
      val classified = MemoryCommands.isEffectivelyClassified(entry, policy)
      val badge = if classified then " [classified]" else ""
      val offered: List[(String, () => Unit)] = List(
        "Show content" -> (() => showEntry(entry)),
        "Delete" ->
          (() =>
            if tui.chooseOrBack(s"Delete memory '${entry.key}'?", List("Delete")).isDefined then
              if memoryStore.delete(entry.key) then tui.success(s"Deleted memory '${entry.key}'.")
          ),
      )
      tui.chooseOrBack(s"${entry.key}$badge", offered.map(_._1)).foreach(i => offered(i)._2())

  private def pickEntry(candidates: List[StoredMemory], title: String, emptyMsg: String): Option[StoredMemory] =
    if candidates.isEmpty then
      tui.info(emptyMsg)
      None
    else if !tui.menusAvailable then
      tui.println(MemoryCommands.formatList(candidates, policy))
      None
    else
      val keyWidth = candidates.map(_.key.length).maxOption.getOrElse(0).min(42)
      val rows = candidates.map: entry =>
        val classified = MemoryCommands.isEffectivelyClassified(entry, policy)
        val kind = MemoryStore.kindLabel(entry.kind).padTo(10, ' ')
        val preview = if classified then "[classified]" else MemoryCommands.truncate(entry.summary, 48)
        s"${entry.key.padTo(keyWidth, ' ')}  $kind  $preview"
      tui.chooseOrBack(title, rows).flatMap(candidates.lift)

object MemoryCommands:
  val Subcommands: List[String] = List("list", "show", "search", "add", "delete", "clear")
  val Usage: String =
    "Usage: /memory [list [project|global] | show <key> | search <query> | add [--classified] [--kind <kind>] [--tags a,b] <key> <content> | delete <key> | clear [project|global|all]]"
  val EmptyMessage: String = "No memories stored yet (project or global)."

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

  final case class ParsedAdd(
    rawKey: String,
    content: String,
    classified: Boolean,
    kind: MemoryKind,
    tags: List[String],
  )

  /** Parse `/memory add [--classified] [--kind <kind>] [--tags a,b] <key> <content>`. */
  def parseAddArgs(rest: String): Either[String, ParsedAdd] =
    var remaining = rest.trim
    var classified = false
    var kind = MemoryKind.Note
    var tags = List.empty[String]
    var parsingFlags = true
    def nextToken(): Option[(String, String)] =
      val s = remaining.trim
      if s.isEmpty then None
      else
        val idx = s.indexWhere(_.isWhitespace)
        if idx < 0 then Some((s, ""))
        else Some((s.substring(0, idx), s.substring(idx).trim))

    while parsingFlags do
      nextToken() match
        case Some((tok, after)) if tok == "--classified" || tok == "-c" =>
          classified = true
          remaining = after
        case Some((tok, after)) if tok == "--kind" || tok == "-k" =>
          remaining = after
          nextToken() match
            case Some((kindStr, afterKind)) =>
              try
                kind = MemoryStore.parseKind(kindStr)
                remaining = afterKind
              catch case e: IllegalArgumentException => return Left(Debug.message(e))
            case None => return Left("Missing value after --kind.")
        case Some((tok, after)) if tok == "--tags" || tok == "-t" =>
          remaining = after
          nextToken() match
            case Some((tagStr, afterTags)) =>
              tags = tagStr.split(',').toList.map(_.trim).filter(_.nonEmpty)
              remaining = afterTags
            case None => return Left("Missing value after --tags.")
        case Some((tok, _)) if tok.startsWith("-") =>
          return Left(s"Unknown option '$tok'. $Usage")
        case _ =>
          parsingFlags = false

    nextToken() match
      case Some((key, content)) if content.nonEmpty =>
        Right(ParsedAdd(key, content, classified, kind, tags))
      case _ =>
        Left("Usage: /memory add [--classified] [--kind <kind>] [--tags a,b] <key> <content>")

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
    val classified = isEffectivelyClassified(entry, policy)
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
    val oneLine = text.replaceAll("\\s+", " ").trim
    if oneLine.length <= maxChars then oneLine
    else TextFiles.takeChars(oneLine, maxChars - 1).trim + "…"
