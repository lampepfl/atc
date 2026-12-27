package atc.ui

import atc.TextFiles
import atc.commands.SlashCommand
import atc.protocol.ImageInfo

import java.nio.file.Path
import scala.annotation.tailrec

import Ansi.{Bold, Cyan, Dim, Esc}

/** The line editor of the prompt and of typed answers: history, ghost text for the
  * predicted next message, slash-command completion, multi-line input ([[Continuation]]),
  * placeholders for long pastes ([[PastedText]]) and images. Keys typed and focus reports
  * go to `alerts`. `dismissed` says whether the question an answer is typed for was withdrawn.
  *
  * Only the reading thread edits; it does so under the screen's lock, where other threads
  * read the buffer to draw it again ([[above]]). What a key asks of the server
  * (`completions`, images) runs without the lock, or the answer could not arrive. */
private[ui] final class PromptReader(
  screen: Screen,
  historyFile: Option[Path],
  alerts: Alerts,
  dismissed: () => Boolean = () => false,
):
  import PromptReader.*
  import screen.{plain, styled, terminal}

  /** Ctrl-O in a read: `Tui` switches between the compact and the expanded view. */
  @volatile var onToggle: () => Unit = () => ()
  /** Ctrl-L: clear the window, footer included. */
  @volatile var onClear: () => Unit = () => ()
  /** Ctrl-V at the main prompt: read an image from the clipboard. */
  @volatile var onPasteImage: () => Either[String, ImageInfo] = () => Left("No image in clipboard.")
  /** A paste at the main prompt: the images it names, if it is a list of image files. */
  @volatile var onPastedPaths: String => Option[Either[String, List[ImageInfo]]] = _ => None
  /** How many images one message may carry, and how many more this one can take. */
  @volatile var maxImages: Int = 10
  @volatile var remainingImageSlots: () => Int = () => (maxImages - pastedImageCount).max(0)
  /** The predicted next message, drawn as ghost text after what is typed as long as that is
    * a prefix of it, at the main prompt only. */
  @volatile var suggestion: Option[String] = None
  /** Tab completion for slash commands: given the words typed so far (the last one possibly
    * empty or partial), the values the last word may take. They can be model aliases from a
    * project config or ids a provider listed, so terminal controls are removed from them. */
  @volatile var completions: List[String] => List[String] = _ => Nil
  /** `readBlock` is reading: Enter continues until an empty line. */
  @volatile var blockMode = false

  private val popup = CommandPopup()
  /** The slash commands and skills offered under the prompt while typing a `/` command. */
  def commandList: List[Tui.CommandEntry] = popup.commandList
  def commandList_=(value: List[Tui.CommandEntry]): Unit = popup.commandList = value

  // ── the read in progress ──────────────────────────────────────────

  val history: PromptHistory = PromptHistory(historyFile)
  private var buffer = LineBuffer()
  /** The long pastes of the current read, which the buffer shows as placeholders, and its images. */
  private val pasted = PastedText()
  private val pastedImages = PastedImages()
  def pastedImageCount: Int = screen.withLock(if reading then pastedImages.spans(buffer.toString).size else 0)

  private var kind = Kind.Main
  private var promptText = ""
  @volatile private var reading = false
  @volatile private var wakeRequested = false
  private def mainPrompt: Boolean = kind == Kind.Main

  /** Browsing the history: the entry shown, and what was typed before. */
  private var historyAt = 0
  private var typedBefore = ""
  private var search: Option[Search] = None
  private var completing: Option[Completing] = None

  /** What the ghost text would add to `typed`. Answers and secrets get none, so Tab or →
    * cannot put the prediction into an API key. */
  private def ghost(typed: String): Option[String] =
    suggestion.filter(s => mainPrompt && s.length > typed.length && s.startsWith(typed)).map(_.drop(typed.length))

  /** Read a line with `typed` already in the buffer (the turn's type-ahead). */
  def read(prompt: String, typed: String): Outcome =
    read(prompt, typed, if blockMode then Kind.Block else Kind.Main)

  /** Read a typed answer, kept out of the prompt history; `None` when it is empty or cancelled. */
  def readAnswer(prompt: String): Option[String] = answerOf(read(prompt, "", Kind.Answer))

  /** Read a typed answer, stopping early if `stop()` becomes true (e.g. a countdown expired). */
  def readAnswer(prompt: String, stop: () => Boolean): Option[String] =
    answerOf(read(prompt, "", Kind.Answer, Some(stop)))

  /** Read a secret: echoed as `*` and kept out of the history. */
  def readSecret(prompt: String): Option[String] =
    // Isolate undo and Ctrl-Y as well as the visible text, including on cancellation.
    val previous = buffer
    screen.withLock { buffer = LineBuffer() }
    try answerOf(read(prompt, "", Kind.Secret))
    finally screen.withLock { buffer = previous }

  /** End the main prompt's read, or the one about to begin, with what is typed so far. */
  def wake(): Unit = wakeRequested = true
  /** Forget a [[wake]] that no read took. */
  def clearWake(): Unit = wakeRequested = false

  def isReading: Boolean = reading

  private def read(prompt: String, typed: String, kind: Kind, stop: Option[() => Boolean] = None): Outcome =
    screen.withLock:
      this.kind = kind
      promptText = prompt
      buffer.reset(typed)
      pasted.clear()
      pastedImages.clear()
      popup.reset()
      search = None
      completing = None
      historyAt = history.entries.size
    val outcome = if plain then readPlain(stop) else readKeys(stop)
    outcome match
      case Outcome.Line(line) =>
        val text = pasted.expand(line)
        if kind.keepsHistory then history.add(text)
        Outcome.Line(text)
      case Outcome.Woken(partial) => Outcome.Woken(pasted.expand(partial))
      case other => other

  /** Piped input: a line at a time, continued as at a terminal. */
  private def readPlain(stop: Option[() => Boolean]): Outcome =
    val stopped = stop.map(fn => () => dismissed() || fn())
    @tailrec def more(typed: String, prompt: String): Outcome =
      screen.withLock:
        terminal.write(prompt)
        terminal.flush()
      stopped.fold(terminal.readLine())(terminal.readLine(_)) match
        case None => if typed.isEmpty then Outcome.Eof else Outcome.Line(typed)
        case Some(line) =>
          val text = typed + line
          if kind != Kind.Secret && text.endsWith("\\") then more(text.dropRight(1) + "\n", "| ")
          else if kind.isRequest && Continuation.pending(text, blockMode).isDefined then more(text + "\n", "| ")
          else Outcome.Line(text)
    val result = more(buffer.toString, promptText)
    screen.withLock(screen.markNewline())
    result

  private def readKeys(stop: Option[() => Boolean]): Outcome =
    screen.withLock:
      reading = true
      resetDrawn()
      draw()
    var outcome: Option[Outcome] = None
    try
      while outcome.isEmpty do
        if wakeRequested && kind.isRequest then outcome = Some(Outcome.Woken(buffer.toString))
        else if (dismissed() || stop.exists(_())) && !kind.isRequest then outcome = Some(Outcome.Interrupted)
        else
          terminal.read(PollMillis) match
            case Terminal.Expired => ()
            case Terminal.Eof => outcome = Some(Outcome.Eof)
            case key =>
              outcome = press(key)
              if outcome.isEmpty then screen.withLock(draw())
    finally
      screen.withLock:
        if outcome.exists { case Outcome.Woken(_) => true; case _ => false } then erase()
        else
          search = None
          draw(closing = true)
          screen.writeStyle("\n")
          screen.markNewline()
        screen.flush()
        reading = false
    if kind.isRequest then wakeRequested = false
    outcome.getOrElse(Outcome.Eof)

  // ── keys ──────────────────────────────────────────────────────────

  private def edit(action: => Unit): Option[Outcome] =
    screen.withLock(buffer.undoably(action))
    None

  /** Act on `key`; what it ends the read with, if it does. */
  private def press(key: Int): Option[Outcome] =
    val name = key match
      case 27 => Esc + KeyReader.readEscapeSequence(() => terminal.read(EscapeMillis))
      case c => String(Character.toChars(c))
    name match
      case FocusIn => alerts.focusChanged(true); None
      case FocusOut => alerts.focusChanged(false); None
      case _ =>
        alerts.touch()
        val searched = search.exists(searchKey(_, name))
        if searched then None
        else
          if name != "\t" && name != ShiftTab then screen.withLock { completing = None }
          act(name)

  private def act(name: String): Option[Outcome] = name match
    case "\r" | "\n" => enter(name)
    case "\u001b[13;2u" | "\u001b[27;2;13~" | "\u001b\r" => // Shift+Enter and Alt+Enter
      if kind == Kind.Secret then None else edit(buffer.insert("\n"))
    case "\u0003" | "\u001b\u0003" => Some(Outcome.Interrupted)
    case "\u0004" => if buffer.length == 0 then Some(Outcome.Eof) else edit(buffer.delete())
    case "\t" =>
      if !edited(popup.cycleSelection(buffer, mainPrompt, 1)) && !edited(acceptGhost()) then complete(1)
      None
    case ShiftTab => backTab()
    case "\u000f" => onToggle(); None
    case "\u000c" =>
      screen.withLock:
        onClear()
        resetDrawn()
      None
    // Alt-V helps on Windows Terminal, where Ctrl-V pastes text.
    case "\u0016" | "\u001bv" => if mainPrompt then pasteImage(); None
    case "\u001b[200~" => paste(); None
    case "\u0012" =>
      if kind.isRequest then screen.withLock { search = Some(Search("", buffer.toString)) }
      None
    case "\u001b[A" | "\u001bOA" | "\u0010" => arrow(-1, buffer.up())
    case "\u001b[B" | "\u001bOB" | "\u000e" => arrow(1, buffer.down())
    case "\u001b[C" | "\u001bOC" | "\u0006" =>
      if edited(acceptGhost()) then None else edit(buffer.right())
    case "\u001b[D" | "\u001bOD" | "\u0002" => edit(buffer.left())
    case "\u0001" | "\u001b[H" | "\u001bOH" | "\u001b[1~" | "\u001b[7~" => edit(buffer.home())
    case "\u0005" | "\u001b[F" | "\u001bOF" | "\u001b[4~" | "\u001b[8~" => edit(buffer.end())
    case "\u001bb" | "\u001b[1;5D" | "\u001b[1;3D" => edit(buffer.wordLeft())
    case "\u001bf" | "\u001b[1;5C" | "\u001b[1;3C" => edit(buffer.wordRight())
    case "\u007f" | "\u0008" => edit(backspace())
    case "\u001b[3~" => edit(buffer.delete())
    case "\u0017" => edit(buffer.killWord())
    case "\u001b\u007f" | "\u001b\u0008" => edit(buffer.killWordBefore())
    case "\u001bd" => edit(buffer.killWordAfter())
    case "\u0015" => edit(buffer.killToStart())
    case "\u000b" => edit(buffer.killToEnd())
    case "\u0019" => edit(buffer.yank())
    case "\u001f" => screen.withLock(buffer.undo()); None
    case Esc =>
      screen.withLock(popup.markRecalled(buffer.toString, mainPrompt))
      None
    case text if text.startsWith(Esc) || Character.isISOControl(text.head) => None
    case text => edit(buffer.insert(text))

  /** Run `action`, which says whether it applied, as one edit. */
  private def edited(action: => Boolean): Boolean =
    var applied = false
    edit { applied = action }
    applied

  private def enter(key: String): Option[Outcome] =
    val text = buffer.toString
    if kind != Kind.Secret && buffer.cursor == text.length && text.endsWith("\\") then
      edit { buffer.deleteBefore(1); buffer.insert("\n") }
      // VS Code's Shift+Enter (as Claude Code's terminal setup binds it) sends `\`, CR, LF:
      // drop the LF, or it would submit the new empty line.
      if key == "\r" then
        val next = terminal.read(EscapeMillis)
        if next >= 0 && next != '\n' then terminal.unread(List(next))
      None
    else
      screen.withLock(popup.fillSelected(buffer, mainPrompt, withSpace = false))
      // The pasted text itself: its brackets, not the placeholder's, say whether the input is complete.
      val open =
        if kind.isRequest then Continuation.pending(pasted.expand(buffer.toString), blockMode) else None
      open match
        case Some(depth) => edit(buffer.insert("\n" + "  " * depth))
        case None => Some(Outcome.Line(buffer.toString))

  /** At an empty main prompt Shift-Tab submits `/mode`; on the command list it goes back
    * through it. In answers and secrets the line would be taken as the answer or the key. */
  private def backTab(): Option[Outcome] =
    if mainPrompt && buffer.length == 0 then
      edit(buffer.set(CycleModeLine))
      Some(Outcome.Line(CycleModeLine))
    else
      if !edited(popup.cycleSelection(buffer, mainPrompt, -1)) && completing.isDefined then complete(-1)
      None

  private def acceptGhost(): Boolean = ghost(buffer.toString) match
    case Some(rest) if buffer.cursor == buffer.length => buffer.insert(rest); true
    case _ => false

  /** Backspace after a placeholder removes all of it: a part would stand for nothing. */
  private def backspace(): Unit =
    val prefix = buffer.beforeCursor
    pasted.endingWith(prefix).orElse(pastedImages.endingWith(prefix)) match
      case Some(placeholder) => buffer.deleteBefore(placeholder.length)
      case None => buffer.backspace()

  /** ↑ and ↓ move through the command list while it is shown, then between the lines of the
    * input, then through the history. */
  private def arrow(delta: Int, moveLine: => Boolean): Option[Outcome] =
    screen.withLock:
      if !popup.moveSelection(buffer, mainPrompt, delta) && !moveLine && kind.isRequest then
        val entries = history.entries
        val next = historyAt + delta
        if next >= 0 && next <= entries.size then
          if historyAt == entries.size then typedBefore = buffer.toString
          historyAt = next
          buffer.set(entries.lift(next).getOrElse(typedBefore))
          popup.markRecalled(buffer.toString, mainPrompt)
    None

  /** Preview matches without moving the history cursor until a match is accepted. */
  private def searchKey(current: Search, name: String): Boolean = screen.withLock:
    val entries = history.entries
    def find(query: String, before: Int, keepOnMiss: Boolean = false): Unit =
      val at = if query.isEmpty then -1 else entries.lastIndexWhere(_.contains(query), before - 1)
      if at >= 0 || !keepOnMiss then
        buffer.set(entries.lift(at).getOrElse(current.saved))
        popup.markRecalled(buffer.toString, mainPrompt)
        search = Some(current.copy(query = query, at = at))
    name match
      case "\u0012" =>
        if current.at > 0 then find(current.query, current.at, keepOnMiss = true)
        true
      case "\u007f" | "\u0008" =>
        val query = current.query
        if query.nonEmpty then find(query.substring(0, query.offsetByCodePoints(query.length, -1)), entries.size)
        true
      case "\u0007" | Esc | "\u0003" | "\u001b\u0003" =>
        search = None
        buffer.set(current.saved)
        true
      case "\r" | "\n" if current.noMatch => true
      case text if !Character.isISOControl(text.codePointAt(0)) =>
        find(current.query + text, if current.at >= 0 then current.at + 1 else entries.size)
        true
      case _ =>
        if current.at >= 0 then
          if historyAt == entries.size then typedBefore = current.saved
          historyAt = current.at
        search = None
        false

  // ── completion ────────────────────────────────────────────────────

  /** Tab on a command's argument: fill shared prefix, then cycle through candidates. */
  private def complete(delta: Int): Unit = screen.withLock(completing) match
    case Some(c) =>
      val index =
        if c.index < 0 && delta < 0 then c.candidates.size - 1
        else Math.floorMod(c.index + delta, c.candidates.size)
      edit:
        buffer.deleteBefore(buffer.cursor - c.start)
        buffer.insert(c.candidates(index))
        completing = Some(c.copy(index = index))
    case None if mainPrompt && buffer.toString.startsWith("/") =>
      val before = buffer.beforeCursor
      val start = before.lastIndexWhere(_.isWhitespace) + 1
      val word = before.substring(start)
      val words = before.substring(0, start).split("\\s+").toList.filter(_.nonEmpty) :+ word
      val candidates = completions(words).map(Ansi.sanitizeInline).distinct
        .filter(_.regionMatches(true, 0, word, 0, word.length)).toVector
      if candidates.nonEmpty then
        val rawShared = candidates.reduce((a, b) => a.zip(b).takeWhile(_ == _).map(_._1).mkString)
        val shared =
          if rawShared.nonEmpty && rawShared.last.isHighSurrogate then rawShared.dropRight(1) else rawShared
        edit:
          if candidates.size == 1 || shared.length > word.length then
            buffer.deleteBefore(word.length)
            buffer.insert(if candidates.size == 1 then shared + " " else shared)
          if candidates.size > 1 then completing = Some(Completing(start, candidates, -1))
    case None => ()

  // ── pastes ────────────────────────────────────────────────────────

  private def paste(): Unit =
    val text = java.lang.StringBuilder()
    var pasting = true
    while pasting do
      terminal.read(PasteMillis) match
        case key if key < 0 => pasting = false
        case 27 =>
          KeyReader.readEscapeSequence(() => terminal.read(EscapeMillis)) match
            case "[201~" => pasting = false
            case _ => ()
        case c => text.appendCodePoint(c)
    val rawChunk = Ansi.sanitize(TextFiles.normalizeLf(text.toString))
    val chunk = if kind == Kind.Secret then rawChunk.replace("\n", "") else rawChunk
    val images =
      if mainPrompt && !buffer.beforeCursor.trim.startsWith("/") then onPastedPaths(chunk) else None
    images match
      case Some(Right(found)) if found.nonEmpty => insertImages(found)
      case Some(Left(warning)) =>
        edit(buffer.insert(chunk))
        warn(warning)
      case _ =>
        // Collapse long pastes inside `edit` so `pasted`'s map is mutated only under `screen`'s lock.
        val _ = edit:
          val shown = if kind.collapsesPastes then pasted.collapse(chunk).getOrElse(chunk) else chunk
          buffer.insert(shown)

  private def warn(text: String): Unit =
    above(screen.write(styled(s"${screen.g.warn} ${Ansi.sanitize(text)}", Ansi.Yellow) + "\n"))

  private def warnTooManyImages(): Unit = warn(s"At most $maxImages images may be attached to one message.")

  private def pasteImage(): Unit =
    if remainingImageSlots() <= 0 then warnTooManyImages()
    else
      onPasteImage() match
        case Right(image) => insertImages(List(image))
        case Left(message) => above(screen.write(styled(Ansi.sanitize(message), Dim) + "\n"))

  /** Insert `images` as chips at the cursor, as far as the message has room for them. */
  private def insertImages(images: List[ImageInfo]): Unit =
    if images.size > remainingImageSlots() then warnTooManyImages()
    else
      val _ = edit:
        val chips = images.map(pastedImages.add).mkString(" ")
        val apart = buffer.beforeCursor.lastOption.exists(!_.isWhitespace)
        buffer.insert((if apart then " " else "") + chips)

  /** The images whose chips are left in a finished line, and the text to send with them. */
  def extractPastedImages(line: String, keepChips: Boolean = true): (String, List[ImageInfo]) =
    pastedImages.extract(line, keepChips)

  // ── drawing ───────────────────────────────────────────────────────

  /** The rows on the screen, cursor coordinates, and terminal width when last drawn. */
  private var drawn = List.empty[String]
  private var drawnRow = 0
  private var drawnColumn = 0
  private var drawnWidth = 0

  private def resetDrawn(): Unit =
    drawn = Nil
    drawnRow = 0
    drawnColumn = 0
    drawnWidth = 0

  /** Write `body` above the prompt while it reads, keeping the user's input. */
  def above(body: => Unit): Unit = screen.frame:
    if !reading then body
    else
      erase()
      screen.markNewline()
      body
      screen.ensureNewline()
      draw()

  /** Erase the prompt before Ctrl-Z suspension so resuming draws cleanly below shell output. */
  def beforeSuspend(): Unit = screen.withLock:
    if reading then erase()

  /** Draw the prompt again where something it shows changed (new ghost text), or all of it. */
  def redisplay(anew: Boolean = false): Unit = screen.withLock:
    if reading then
      if anew then erase()
      draw()

  private def up(rows: Int): String = if rows > 0 then s"$Esc[${rows}A" else ""

  /** Take the prompt off the screen, leaving the cursor where it began. */
  private def erase(): Unit =
    if drawn.nonEmpty then
      val reflowed = screen.terminal.reflowsOnResize && drawnWidth > 0 && screen.width < drawnWidth
      val (cursorPhysRow, totalPhysRows) =
        if !reflowed then (drawnRow, drawn.size)
        else
          val w = screen.width
          val heights = drawn.map(Screen.wrappedRows(_, w))
          val before = heights.take(drawnRow).sum
          val inRow = if drawnColumn > 0 && w > 0 then (drawnColumn - 1) / w else 0
          val maxRows = (screen.height - 1).max(1).max(drawn.size)
          val total = heights.sum.min(maxRows)
          val at = (before + inRow).min(total - 1)
          (at, total)
      val rows = (0 until totalPhysRows).map(_ => s"$Esc[2K").mkString("\n")
      screen.writeStyle("\r" + up(cursorPhysRow) + rows + up(totalPhysRows - 1) + "\r")
    resetDrawn()

  /** Bring the screen up to date, writing only the rows that changed. `closing`: this is what
    * stays there, in full, without a list or ghost text, and with the cursor at its end. */
  private def draw(closing: Boolean = false): Unit =
    val (all, cursorRow, cursorColumn) = layout(closing)
    // Rows scrolled out of the window cannot be redrawn: only those around the cursor are shown.
    val room = (screen.height - 2).max(1)
    val first = if closing then 0 else (cursorRow - room + 1).max(0)
    val rows = if closing then all else all.slice(first, first + room)
    val update = StringBuilder("\r").append(up(drawnRow))
    val count = rows.size.max(drawn.size)
    val before = drawn.toIndexedSeq
    val after = rows.toIndexedSeq
    for i <- 0 until count do
      if i > 0 then update.append('\n')
      if i >= after.size then update.append(Ansi.ClearLine)
      else if i >= before.size || before(i) != after(i) then update.append(Ansi.ClearLine).append(after(i))
    val row = cursorRow - first
    update.append(up(count - 1 - row)).append('\r')
    if cursorColumn > 0 then update.append(s"$Esc[${cursorColumn}C")
    screen.writeStyle(update.toString)
    screen.flush()
    drawn = rows
    drawnRow = row
    drawnColumn = cursorColumn
    drawnWidth = screen.width

  /** Lay out the prompt, input text, ghost text, and popup rows, along with the cursor position. */
  private def layout(closing: Boolean): (List[String], Int, Int) =
    val rawPrompt = search.fold(promptText): s =>
      val label = if s.noMatch then "no match" else "history search"
      styled(s"$label: ${s.query} ", if s.noMatch then Ansi.Yellow else Cyan) + styled("> ", Cyan, Bold)
    val prompt = screen.fit(rawPrompt, 2)
    val promptWidth = Screen.displayWidth(prompt)
    val bar = " " * (promptWidth - 2).max(0) + styled("| ", Cyan, Bold)
    val text = buffer.toString
    val cursor = if closing then text.length else buffer.cursor
    val spans = pasted.spans(text) ++ pastedImages.spans(text)
    val rows = List.newBuilder[String]
    var rowCount = 0
    val row = java.lang.StringBuilder(prompt)
    var column = promptWidth
    var style = 0
    var cursorAt = (0, promptWidth)
    def restyle(next: Int): Unit = if next != style then
      if style != 0 then row.append(Ansi.Reset)
      if next != 0 then row.append(Ansi.sgr(next))
      style = next
    def breakRow(start: String, startWidth: Int): Unit =
      val open = style
      restyle(0)
      rows += row.toString
      rowCount += 1
      row.setLength(0)
      row.append(start)
      column = startWidth
      restyle(open)
    def put(cp: Int, code: Int, atCursor: Boolean = false): Unit =
      if cp == '\n' then
        if atCursor then cursorAt = (rowCount, column)
        breakRow(bar, promptWidth)
      else if !Character.isISOControl(cp) || cp == '\t' then
        restyle(code)
        if column > 0 && column + Screen.cellWidth(cp, column) > screen.width - 1 then breakRow("", 0)
        if atCursor then cursorAt = (rowCount, column)
        column += Screen.cellWidth(cp, column)
        row.appendCodePoint(cp)
      else if atCursor then cursorAt = (rowCount, column)
    var i = 0
    while i < text.length do
      val cp = text.codePointAt(i)
      val atCursor = i == cursor
      if kind == Kind.Secret then put('*', 0, atCursor)
      else put(cp, if spans.exists((from, until) => i >= from && i < until) then Cyan else 0, atCursor)
      i += Character.charCount(cp)
    if cursor == text.length then cursorAt = (rowCount, column)
    if !closing && search.isEmpty then
      ghost(text).foreach: rest =>
        var k = 0
        while k < rest.length do
          val cp = rest.codePointAt(k)
          put(cp, Dim)
          k += Character.charCount(cp)
    restyle(0)
    rows += row.toString
    if !closing then rows ++= listed(text)
    (rows.result(), cursorAt._1, cursorAt._2)

  /** What is offered under the text: commands, or the values Tab goes through. */
  private def listed(text: String): List[String] =
    val height = (screen.height / 2).max(3).min(12)
    completing match
      case Some(c) =>
        val values = c.candidates.zipWithIndex.map: (value, index) =>
          if index == c.index then styled(value, Cyan, Bold) else value
        TextLayout.wrap(values.mkString("  "), screen.width - 1).take(height)
      case None =>
        val (rows, index) = popup.listState(text, mainPrompt)
        CommandPopup.renderCommands(screen, rows.map(r => r.usage -> r.help), index, height)

private[ui] object PromptReader:
  /** The line `read` returns when the user presses Shift-Tab on an empty prompt: the
    * `/mode` command, which cycles the sandbox mode. */
  val CycleModeLine: String = SlashCommand.Mode.name

  /** How a read ended. */
  enum Outcome:
    case Line(text: String)
    /** Ctrl-C, or the question was withdrawn. */
    case Interrupted
    case Eof
    /** [[PromptReader.wake]] ended it, with what was typed. */
    case Woken(partial: String)

  private enum Kind:
    /** The prompt, a block of code typed after a bare `/run`, an answer, a secret. */
    case Main, Block, Answer, Secret
    def isRequest: Boolean = this == Main || this == Block
    def keepsHistory: Boolean = isRequest
    def collapsesPastes: Boolean = this == Main || this == Answer

  private final case class Search(query: String, saved: String, at: Int = -1):
    def noMatch: Boolean = query.nonEmpty && at < 0

  /** Tab goes through `candidates` for the word at `start`; `index` is -1 before the first. */
  private final case class Completing(start: Int, candidates: Vector[String], index: Int)

  private val PollMillis = 100L
  private val EscapeMillis = 30L
  /** How long a paste may pause before it counts as over. */
  private val PasteMillis = 1000L

  private val FocusIn = Esc + "[I"
  private val FocusOut = Esc + "[O"
  private val ShiftTab = Esc + "[Z"

  /** What `read` returns, trimmed; `None` when it is empty or cancelled. */
  private[ui] def answerOf(outcome: Outcome): Option[String] = outcome match
    case Outcome.Line(text) => Some(text.trim).filter(_.nonEmpty)
    case _ => None
