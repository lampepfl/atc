package atc.ui

import org.jline.reader.Buffer
import org.jline.utils.{AttributedString, AttributedStringBuilder, AttributedStyle}

import java.util.Locale

/** State machine for the interactive `/` command popup shown under the main prompt:
  * matches commands and aliases for the current buffer, renders aligned popup rows,
  * and coordinates Tab/Shift-Tab cycling and ↑/↓ navigation. */
private[ui] final class CommandPopup:
  import CommandPopup.*

  /** The slash commands and skills offered under the prompt while typing a `/` command. */
  @volatile var commandList: List[Tui.CommandEntry] = Nil

  /** The buffer the selection was made for; typing resets the selection. */
  private var listedFor = ""
  private var selected = 0
  /** ↑/↓ recalled the buffer from history: it is not listed until edited, so they keep browsing. */
  private var recalled = false
  /** Tab is going through the list: what was typed before the first Tab. The list stays
    * the one for that text while the buffer holds the selected name, until another edit. */
  private var cycleBase: Option[String] = None

  def reset(): Unit =
    listedFor = ""
    selected = 0
    recalled = false
    cycleBase = None

  /** The listed commands for the current buffer, and the selected index. */
  def listState(buffer: String, mainPrompt: Boolean): (List[MatchedCommand], Int) =
    val edited = buffer != listedFor
    if edited then
      listedFor = buffer
      recalled = false
      cycleBase = None
    val query = cycleBase.getOrElse(buffer)
    val rows = if mainPrompt then matchingCommands(query, commandList) else Nil
    if edited then selected = rows.indexWhere(row => matchesCompletion(row, buffer)).max(0)
    (if recalled then Nil else rows, selected)

  /** Mark the current buffer as recalled from history so the popup stays hidden until edited. */
  def markRecalled(buffer: String, mainPrompt: Boolean): Unit =
    listState(buffer, mainPrompt)
    recalled = true

  /** The selected command match while the list is shown. */
  def selectedCommand(buffer: String, mainPrompt: Boolean): Option[MatchedCommand] =
    val (rows, index) = listState(buffer, mainPrompt)
    rows.lift(index)

  /** Replace the buffer with `text`, as part of the selection made for the buffer it replaces. */
  private def fill(buf: Buffer, text: String): Unit =
    buf.clear()
    buf.write(text)
    if cycleBase.isDefined then listedFor = text

  /** ↑/↓: move the selection, and while Tab goes through the list fill it in as Tab does. */
  def moveSelection(buf: Buffer, mainPrompt: Boolean, delta: Int): Boolean =
    val (rows, index) = listState(buf.toString, mainPrompt)
    if rows.isEmpty then false
    else
      selected = Math.floorMod(index + delta, rows.size)
      if cycleBase.isDefined then fill(buf, rows(selected).completion)
      true

  /** Tab (`delta` 1) and Shift-Tab (-1) on the list. The only match is filled in with the
    * space its arguments follow. Among several, the first Tab fills in the selected name
    * and each further one the next, around the list, as a shell's menu completion does.
    * The names get no space, which would read as a choice made; typing one makes it.
    * A first Tab on a name already typed in full, and a first Shift-Tab, move at once. */
  def cycleSelection(buf: Buffer, mainPrompt: Boolean, delta: Int): Boolean =
    val buffer = buf.toString
    val (rows, index) = listState(buffer, mainPrompt)
    rows match
      case Nil => false
      case _ :: Nil if cycleBase.isEmpty => fillSelected(buf, mainPrompt, withSpace = true)
      case _ =>
        val moves = cycleBase.isDefined || delta < 0 || matchesCompletion(rows(index), buffer)
        if cycleBase.isEmpty then cycleBase = Some(buffer)
        if moves then selected = Math.floorMod(index + delta, rows.size)
        fill(buf, rows(selected).completion)
        true

  /** Replace the buffer with the selected command or alias, plus a space when it takes arguments. */
  def fillSelected(buf: Buffer, mainPrompt: Boolean, withSpace: Boolean): Boolean =
    selectedCommand(buf.toString, mainPrompt) match
      case Some(cmd) =>
        fill(buf, if withSpace && cmd.takesArgs then cmd.completion + " " else cmd.completion)
        true
      case None => false

private[ui] object CommandPopup:
  /** A command row matched for the current `/` prefix: `usage` as displayed in the popup
    * (e.g. `/quit (/exit)` when matched via an alias), `help`, the `completion` token Tab
    * or Enter fills in, and whether the command `takesArgs`. */
  final case class MatchedCommand(
    usage: String,
    help: String,
    completion: String,
    takesArgs: Boolean,
  )

  /** The command a usage line names: `/model` for `/model [ref]`. */
  def commandName(usage: String): String = usage.takeWhile(_ != ' ')

  /** Whether `typed` matches `row`'s completion token in any case. */
  def matchesCompletion(row: MatchedCommand, typed: String): Boolean =
    row.completion.equalsIgnoreCase(typed)

  /** Matching rows of `commands` for a prompt holding `buffer` (a single word starting with `/`):
    * commands whose primary name starts with `buffer` keep their plain `usage` and complete to
    * the primary name; commands matched only through an alias display `usage (/alias)` and
    * complete to that alias. */
  def matchingCommands(buffer: String, commands: List[Tui.CommandEntry]): List[MatchedCommand] =
    if !buffer.startsWith("/") || buffer.exists(_.isWhitespace) then Nil
    else
      val typed = buffer.toLowerCase(Locale.ROOT)
      commands.flatMap: cmd =>
        val primary = commandName(cmd.usage)
        val takesArgs = cmd.usage != primary
        if primary.toLowerCase(Locale.ROOT).startsWith(typed) then
          List(MatchedCommand(cmd.usage, cmd.help, primary, takesArgs))
        else
          cmd.aliases
            .filter(_.toLowerCase(Locale.ROOT).startsWith(typed))
            .map(alias => MatchedCommand(s"${cmd.usage} ($alias)", cmd.help, alias, takesArgs))

  /** At most `height` of `rows`, scrolled to show `selected`, in aligned columns
    * cut to `width`; the selected row is highlighted and marked with `marker`. */
  def renderCommands(
    rows: List[(String, String)],
    selected: Int,
    marker: String,
    width: Int,
    height: Int,
  ): AttributedString =
    val cleanRows = rows.map((u, h) => Ansi.sanitizeInline(u) -> Ansi.sanitizeInline(h))
    val first = (selected - height + 1).max(0).min((cleanRows.size - height).max(0))
    val usageWidth = cleanRows.map((u, _) => Screen.displayWidth(u)).maxOption.getOrElse(0)
    val markerWidth = Screen.displayWidth(marker)
    val text = AttributedStringBuilder()
    cleanRows.zipWithIndex.slice(first, first + height).foreach: (row, index) =>
      val (usage, help) = row
      val chosen = index == selected
      val line = AttributedStringBuilder()
      line.append(
        if chosen then marker + " " else " " * (markerWidth + 1),
        AttributedStyle.BOLD.foreground(AttributedStyle.CYAN)
      )
      val paddedUsage = usage + (" " * (usageWidth - Screen.displayWidth(usage)).max(0))
      line.append(
        paddedUsage,
        if chosen then AttributedStyle.BOLD.foreground(AttributedStyle.CYAN) else AttributedStyle.DEFAULT
      )
      line.append("  ")
      line.append(help, if chosen then AttributedStyle.DEFAULT else AttributedStyle.DEFAULT.faint())
      if index > first then text.append("\n")
      text.append(line.toAttributedString.nn.columnSubSequence(0, (width - 1).max(1)))
    text.toAttributedString.nn
