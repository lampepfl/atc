package atc.ui

import atc.Debug
import atc.concurrent.Locks.withLock as acquireLock
import atc.concurrent.StateRef

import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}
import java.util.concurrent.locks.ReentrantLock
import scala.util.control.NonFatal

import Ansi.{ClearLine, Dim, Reset}

/** The terminal output shared by the TUI's views: styles and glyphs, the
  * terminal width, and writes that track the last two characters so blocks
  * know whether they start a line or follow a blank one.
  *
  * The screen owns the TUI's `ReentrantLock`. Every view writes inside `frame`
  * (or `withLock`), and a frame flushes once when the outermost one ends. */
private[ui] final class Screen(
  val terminal: Terminal,
  val g: Glyphs,
  /** Where the model's own answer goes when that is not the terminal ([[writeAnswer]]). */
  answer: Option[Utf8Output] = None,
):
  val plain: Boolean = terminal.plain
  private val lock = ReentrantLock()

  /** Run `body` while holding the screen's lock. */
  inline def withLock[A](inline body: A): A = lock.acquireLock(body)

  /** Whether text is styled: only on a real terminal. */
  val colors: Boolean = !plain
  def styled(s: String, code: Int): String = if !colors then s else Ansi.styled(s, code)
  def styled(s: String, a: Int, b: Int): String = if !colors then s else Ansi.styled(s, a, b)
  def styled(s: String, codes: Int*): String = if !colors then s else Ansi.styled(s, codes*)

  val Indent = "  "
  /** Terminal dimensions, measured once per resize (`resized`): the size is a system
    * call, and the live views ask for the width for every line of every token. */
  private def measure(): (Int, Int) =
    val now = terminal.size
    terminal.recordSize(now)
    val (columns, rows) = now
    (if columns <= 0 then 80 else columns, if rows <= 0 then 24 else rows)
  private val dimensions = StateRef(measure())
  def width: Int = dimensions.get._1
  /** Terminal rows, footer included; a live region must stay shorter to be redrawn. */
  def height: Int = dimensions.get._2
  /** Measure the terminal again; whether its size changed. */
  def resized(): Boolean =
    val next = measure()
    dimensions.getAndSet(next) != next

  // ── writing ───────────────────────────────────────────────────────

  /** The last two characters written: tells whether we are at a line start / after a blank line. */
  @volatile private var _tail = "\n\n"
  def tail: String = _tail
  /** Record that external terminal activity (such as the line editor) left the cursor at a fresh line. */
  def markNewline(): Unit = withLock:
    _tail = "\n"
  private var outputDirty = false
  private var frameDepth = 0

  /** Flush complete updates rather than every gutter, style and text fragment. */
  def frame[A](body: => A): A = withLock:
    frameDepth += 1
    try body
    finally
      frameDepth -= 1
      if frameDepth == 0 then flush()

  def flush(): Unit = if outputDirty then
    terminal.flush()
    outputDirty = false

  def write(s: String): Unit =
    if s.nonEmpty then
      terminal.write(s)
      outputDirty = true
      written(s)

  private def written(s: String): Unit = _tail = if s.length >= 2 then s.takeRight(2) else (_tail + s).takeRight(2)

  /** Write text of the model's own answer. A scripted run sends it to its standard output,
    * which then carries the answer alone, while everything else goes to the terminal on
    * standard error. The two may be one terminal, so they share the line position, and what
    * was written before goes out first. */
  def writeAnswer(s: String): Unit = answer match
    case None => write(s)
    case Some(stream) =>
      if s.nonEmpty then
        flush()
        stream.write(s)
        stream.flush()
        written(s)

  /** A style or control sequence: printed like `write`, but it takes no columns and leaves `tail` alone. */
  def writeStyle(s: String): Unit =
    terminal.write(s)
    outputDirty = true

  /** What goes before clearing the window: the footer's scroll region lifted and its row
    * erased. VS Code moves a cleared window into the scrollback instead of erasing it, and
    * only the rows inside the scroll region; without this the old footer would stay below
    * the cleared rows, and the footer drawn again would scroll it into view a second time. */
  def beforeClear: String = s"${Ansi.Esc}[r${Ansi.Esc}[$height;1H${Ansi.Esc}[2K"

  /** Clear the window, and its scrollback too; what follows starts at the top. */
  def clear(scrollback: Boolean = true): Unit =
    writeStyle(s"$beforeClear${Ansi.Esc}[H${Ansi.Esc}[2J" + (if scrollback then s"${Ansi.Esc}[3J" else ""))
    _tail = "\n\n"

  def atLineStart: Boolean = _tail.endsWith("\n")
  def ensureNewline(): Unit = if !atLineStart then write("\n")
  /** Make sure the previous content is followed by an empty line. */
  def blankLine(): Unit =
    ensureNewline()
    if _tail != "\n\n" then write("\n")

  /** Write text that may arrive in chunks and span lines, putting `gutter` at
    * every line start. Empty lines get the gutter too unless it is blank
    * (indentation), so boxes stay closed and prose has no trailing spaces. */
  def writeGuttered(text: String, gutter: String): Unit = writeGuttered(text, gutter, isAnswer = false)

  /** `isAnswer`: the text, though not the gutters, is the model's answer ([[writeAnswer]]). */
  def writeGuttered(text: String, gutter: String, isAnswer: Boolean): Unit =
    if isAnswer && answer.isDefined then
      val parts = text.split("\n", -1)
      var lineStart = atLineStart
      for (seg, i) <- parts.zipWithIndex do
        val last = i == parts.length - 1
        if lineStart && (seg.nonEmpty || (!last && !gutter.isBlank)) then write(gutter)
        writeAnswer(if last then seg else seg + "\n")
        lineStart = !last
    else if !text.contains('\n') then
      if atLineStart && text.nonEmpty then write(gutter + text) else write(text)
    else
      val parts = text.split("\n", -1)
      val rendered = StringBuilder()
      var lineStart = atLineStart
      var i = 0
      while i < parts.length do
        val seg = parts(i)
        val last = i == parts.length - 1
        if lineStart && (seg.nonEmpty || (!last && !gutter.isBlank)) then rendered.append(gutter)
        rendered.append(seg)
        if !last then rendered.append('\n')
        lineStart = !last
        i += 1
      write(rendered.toString)

  private val dimGutter = Indent + styled(g.bar, Dim) + " "
  private val magentaGutter = Indent + styled(g.bar, Ansi.Magenta) + " "
  private val redGutter = Indent + styled(g.bar, Ansi.Red) + " "
  private val blueGutter = Indent + styled(g.bar, Ansi.Blue) + " "

  def gutter(code: Int): String = code match
    case Dim => dimGutter
    case Ansi.Magenta => magentaGutter
    case Ansi.Red => redGutter
    case Ansi.Blue => blueGutter
    case _ => Indent + styled(g.bar, code) + " "
  /** Visible width of `gutter`: the indent plus the bar and its space. */
  val GutterWidth: Int = Indent.length + 2

  /** The ellipsis's actual width: "…" is one cell but ASCII "..." is three, so budgeting a
    * single column would let a truncated ASCII line overflow and wrap. */
  private val EllipsisWidth = math.max(1, Screen.displayWidth(g.ellipsis))

  /** Cut a line that starts at column `used` so it fits on one terminal row (region lines
    * must not wrap). A newline becomes a space. The scan stops once the row is full, so
    * a very long line costs no more than a short one. */
  def fit(line: String, used: Int): String =
    val room = width - used - 1
    if room <= 0 then ""
    else
      // A cut keeps the text before `cut`, the first code point that leaves no room for the ellipsis.
      val budget = room - EllipsisWidth
      var cut = -1
      var w = 0
      var i = 0
      while i < line.length && w <= room do
        val styleEnd = Screen.sgrEnd(line, i)
        if styleEnd > 0 then i = styleEnd // no cells
        else
          val cp = line.codePointAt(i)
          w += (if cp == '\n' then 1 else Screen.cellWidth(cp, used + w))
          if w > budget && cut < 0 then cut = i
          i += Character.charCount(cp)
      if w <= room then line.replace('\n', ' ')
      else if room <= EllipsisWidth then g.ellipsis.take(room)
      else
        val text = line.substring(0, cut).replace('\n', ' ')
        // A cut may have dropped the line's own reset: never let its style leak into the next row.
        text + (if text.contains('\u001b') then Reset else "") + g.ellipsis

  /** Update only changed rows in a live preview. Clearing the rest of the screen would
    * also erase the footer, forcing unrelated output to be repainted on every token.
    * Each line is cut to one row here, measured from column 0 with its gutter: the next
    * redraw moves the cursor up one row per line, so a line that wrapped would shift it. */
  final class LiveRegion:
    private var tailBefore = _tail
    /** The rows this region owns, and what is on them. */
    private var previousLines = List.empty[String]
    /** Terminal width when `previousLines` was drawn; narrowing below this can wrap lines. */
    private var drawnWidth = 0
    def redraw(lines: List[String], force: Boolean = false, preFitted: Boolean = false): Unit =
      val currentWidth = width
      val rows = if preFitted then lines else lines.map(fit(_, 0))
      val narrowed = previousLines.nonEmpty && drawnWidth > 0 && currentWidth < drawnWidth
      val beforeRows =
        if narrowed && terminal.reflowsOnResize then
          val maxRows = (height - 1).max(1).max(previousLines.size)
          previousLines.map(Screen.wrappedRows(_, currentWidth)).sum.min(maxRows)
        else previousLines.size
      if force || narrowed || rows != previousLines then
        if previousLines.isEmpty then
          ensureNewline()
          tailBefore = _tail
        write(Screen.replaceRows(previousLines, rows, force || narrowed, beforeRows))
        _tail = rows.lastOption match
          case Some("") => "\n\n"
          case Some(last) => last.takeRight(1) + "\n"
          case None => tailBefore
        previousLines = rows
        drawnWidth = if rows.isEmpty then 0 else currentWidth
    def clear(): Unit = redraw(Nil)
    /** Keep what is drawn as ordinary output. */
    def freeze(): Unit =
      previousLines = Nil
      drawnWidth = 0

  // ── spinner ───────────────────────────────────────────────────────

  private var spinnerGen = 0L
  private var spinner: Option[ActiveSpinner] = None

  /** An animated "the agent is working" line (`prefix ⠋ text… 12 s`) that
    * lives on the current (empty) line until something else is written. */
  private final class ActiveSpinner(val gen: Long, prefix: String, text: String):
    private val started = System.nanoTime()
    private var step = 0
    private val stopped = AtomicBoolean(false)
    private val worker = AtomicReference[Thread | Null](null)

    def start(): Unit =
      val t = Background.start("atc-spinner"):
        try
          while !stopped.get() && tick() do Thread.sleep(80L)
        catch
          case _: InterruptedException => ()
          case NonFatal(e) => Debug.trace(e)
      worker.set(t)
      if stopped.get() then t.interrupt()

    private def tick(): Boolean = withLock:
      if stopped.get() || !spinner.exists(_.gen == gen) then false
      else
        val secs = (System.nanoTime() - started) / 1_000_000_000L
        val elapsed = if secs >= 2 then s" $secs s" else ""
        val line = fit(prefix + styled(s"${g.spinner(step % g.spinner.length)} $text${g.ellipsis}$elapsed", Dim), 0)
        terminal.write(ClearLine + line)
        terminal.flush()
        step += 1
        true

    def stopAndClear(): Unit =
      stopped.set(true)
      Option(worker.get()).foreach(_.interrupt())
      terminal.write(ClearLine) // back to the line start we began on; `_tail` still ends with "\n"
      if frameDepth == 0 then terminal.flush() else outputDirty = true

  def spin(prefix: String, text: String): Unit = withLock:
    stopSpinner()
    spinnerGen += 1L
    val active = ActiveSpinner(spinnerGen, prefix, text)
    spinner = Some(active)
    active.start()

  def stopSpinner(): Unit = withLock:
    spinner.foreach(_.stopAndClear())
    spinner = None

object Screen:
  /** Replace owned rows with the cursor initially just below them. Leave everything below
    * that region intact and finish immediately below the replacement. `beforeRows` is the
    * physical row count occupied by `before` on screen (which can exceed `before.size` when
    * a reflowing terminal wraps lines on horizontal narrow). */
  private[ui] def replaceRows(
    before: List[String],
    after: List[String],
    force: Boolean = false,
    beforeRows: Int = -1,
  ): String =
    val physicalBefore = if beforeRows >= 0 then beforeRows else before.size
    val wrapped = physicalBefore != before.size
    val prefix = if force || wrapped then 0 else before.zip(after).takeWhile((a, b) => a == b).size
    val update = StringBuilder()
    if physicalBefore > prefix then update.append(s"\r${Ansi.Esc}[${physicalBefore - prefix}A")
    after.drop(prefix).foreach(line => update.append(Ansi.ClearLine).append(line).append('\n'))
    val removed = (physicalBefore - after.size).max(0)
    for row <- 0 until removed do
      if row > 0 then update.append(s"${Ansi.Esc}[1B")
      update.append(Ansi.ClearLine)
    if removed > 1 then update.append(s"${Ansi.Esc}[${removed - 1}A")
    update.toString

  /** Physical terminal rows a previously single-row string occupies after a reflowing
    * terminal narrows to `columns`. Trailing spaces do not add wrapped rows because
    * terminals do not reflow empty cells past the last visible glyph. */
  private[ui] def wrappedRows(line: String, columns: Int): Int =
    if columns <= 0 then 1
    else
      var rows = 1
      var visibleRows = 1
      var col = 0
      var i = 0
      while i < line.length do
        val styleEnd = sgrEnd(line, i)
        if styleEnd > 0 then i = styleEnd
        else
          val cp = line.codePointAt(i)
          val w = cellWidth(cp, col)
          if w > 0 then
            if col > 0 && col + w > columns then
              rows += 1
              col = w
            else col += w
            if cp != ' ' then visibleRows = rows
          i += Character.charCount(cp)
      visibleRows

  /** Width in terminal cells of one code point placed at column `col`: a tab
    * advances to the next multiple of 8, wide (CJK) code points count 2, other
    * controls 0. `String.length` counts UTF-16 units and undercounts all of these,
    * which would let "one row" lines wrap and corrupt the live regions. */
  private[ui] inline def cellWidth(cp: Int, col: Int): Int =
    if cp == '\t' then 8 - (col % 8) else CharWidth.of(cp)

  /** `text` with a line break wherever it would pass `room` cells, for a row that already
    * holds `column` cells, and the column it ends at. Output is shown verbatim, so it breaks
    * where the row ends rather than between words; left to the terminal, the rest of a long
    * line would continue at column 0, outside its block's gutter. Rows are written from
    * screen column `origin`, which tab stops count from. */
  def breakLines(text: String, column: Int, room: Int, origin: Int = 0): (String, Int) =
    val out = java.lang.StringBuilder(text.length)
    var active = ""
    var col = column
    var i = 0
    while i < text.length do
      val styleEnd = sgrEnd(text, i)
      if styleEnd > 0 then
        out.append(text, i, styleEnd)
        active = applySgr(active, text, i, styleEnd)
        i = styleEnd
      else
        val cp = text.codePointAt(i)
        val count = Character.charCount(cp)
        if cp == '\n' then col = 0
        else
          val w = cellWidth(cp, origin + col)
          if col > 0 && col + w > room then
            if active.nonEmpty then out.append(Reset)
            out.append('\n')
            if active.nonEmpty then out.append(active)
            col = 0
          col += cellWidth(cp, origin + col)
        out.append(text, i, i + count)
        i += count
    (out.toString, col)

  /** Display width in terminal cells of `s` starting at column 0; SGR sequences take none. */
  def displayWidth(s: String): Int = displayWidth(s, 0)

  /** As [[displayWidth]] for text written from screen column `origin`, which tab stops count from. */
  def displayWidth(s: String, origin: Int): Int =
    var w = 0
    var i = 0
    while i < s.length do
      val styleEnd = sgrEnd(s, i)
      if styleEnd > 0 then i = styleEnd
      else
        val cp = s.codePointAt(i)
        w += cellWidth(cp, origin + w)
        i += Character.charCount(cp)
    w

  /** The end of the SGR sequence (`ESC [ ... m`) starting at `i`, or -1 when there is none. */
  private[ui] def sgrEnd(s: String, i: Int): Int =
    if i + 1 < s.length && s.charAt(i) == '\u001b' && s.charAt(i + 1) == '[' then
      var k = i + 2
      while k < s.length && { val c = s.charAt(k); (c >= '0' && c <= '9') || c == ';' } do k += 1
      if k < s.length && s.charAt(k) == 'm' then k + 1 else -1
    else -1

  /** Split `text` on `\n`, closing any active SGR style before each break and reopening it
    * on the next line so multi-line styled strings never leak or lose color across lines.
    * When `closeUnclosed` is true, also resets an active style at the end of the final line. */
  private[ui] def splitLinesCarrying(text: String, closeUnclosed: Boolean = false): List[String] =
    if !text.contains('\u001b') || (!closeUnclosed && !text.contains('\n')) then text.split("\n", -1).toList
    else
      val lines = List.newBuilder[String]
      val current = java.lang.StringBuilder()
      var active = ""
      var i = 0
      while i < text.length do
        val styleEnd = sgrEnd(text, i)
        if styleEnd > 0 then
          current.append(text, i, styleEnd)
          active = applySgr(active, text, i, styleEnd)
          i = styleEnd
        else if text.charAt(i) == '\n' then
          if active.nonEmpty then current.append(Reset)
          lines += current.toString
          current.setLength(0)
          if active.nonEmpty then current.append(active)
          i += 1
        else
          current.append(text.charAt(i))
          i += 1
      if closeUnclosed && active.nonEmpty then current.append(Reset)
      lines += current.toString
      lines.result()

  /** Update the active SGR state after applying `s[start, end)`: clears on `ESC[m`/`ESC[0m`,
    * replaces prior state on `ESC[0;...m`, and otherwise stacks onto `active`. */
  private[ui] def applySgr(active: String, s: String, start: Int, end: Int): String =
    val isReset = (end == start + 3 && s.charAt(start + 2) == 'm') ||
      (end == start + Reset.length && s.startsWith(Reset, start))
    if isReset then ""
    else if end > start + 4 && s.startsWith(s"${Ansi.Esc}[0;", start) then s.substring(start, end)
    else active + s.substring(start, end)

/** Coalesces rapid live-region redraws to at most one per `intervalNanos` (~30 fps). */
private[ui] final class RedrawThrottle(intervalNanos: Long = RedrawThrottle.DefaultIntervalNanos):
  private var lastNanos = 0L
  private var pending = false

  /** Run `draw` immediately when `immediate` is true or the throttle window has elapsed;
    * otherwise record a pending redraw for the next [[flush]]. */
  def run(immediate: Boolean = false)(draw: => Unit): Unit =
    val now = System.nanoTime()
    if immediate || lastNanos == 0L || now - lastNanos >= intervalNanos then
      draw
      lastNanos = now
      pending = false
    else pending = true

  /** Run `draw` if a previous redraw was deferred. */
  def flush(draw: => Unit): Unit =
    if pending then run(immediate = true)(draw)

  def reset(): Unit =
    lastNanos = 0L
    pending = false

private[ui] object RedrawThrottle:
  /** Minimum interval between compact live-region redraws (~30 fps). */
  val DefaultIntervalNanos: Long = 33_000_000L
