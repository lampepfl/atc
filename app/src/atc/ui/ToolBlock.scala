package atc.ui

import atc.host.FileChange
import atc.sandbox.{ExecutionResult, ReplOutput}

import scala.annotation.tailrec
import scala.collection.mutable

import Ansi.{Bold, Cyan, Dim, Green, Magenta, Red, Yellow}

/** The block of one tool call: its code, the program output shown live, then what the
  * REPL returned, the files it changed and the verdict. Results are kept for `/output`
  * in [[history]]. Called with the screen's lock held.
  *
  * In the compact view (the default on a terminal) the running block is one live
  * region: the start of the code and the tail of the output, kept shorter than the
  * screen so it can always be redrawn. When the call ends the region is replaced by a
  * summary: the code's first line, the files changed and the verdict, with the rest in
  * `/output`. The expanded view (Ctrl-O) and a plain terminal write everything out. */
private[ui] final class ToolBlock(
  screen: Screen,
  expanded: () => Boolean,
  redrawIntervalNanos: Long = RedrawThrottle.DefaultIntervalNanos,
):
  import screen.{GutterWidth, Indent, ensureNewline, g, gutter, plain, styled, width, write}

  /** Recent results for `/output`. */
  val history: ToolHistory = ToolHistory()
  /** A tool block is open; `outputStarted` once its output section has begun. */
  private var open = false
  private var outputStarted = false
  /** Cells on the output's current row, where the expanded view breaks long lines. */
  private var outputColumn = 0
  private val liveCaptured = StringBuilder()
  private var liveTruncated = false
  private val fileChanges = mutable.ListBuffer[FileChange]()
  private var currentCode = ""
  private var currentTexts = List.empty[(String, String)]
  private var title = ""
  /** The code as the block shows it, one (highlighted) line each. */
  private var codeLines = List.empty[String]
  /** The block's display-ready output: every line counted, the tail kept. */
  private val output = TailBuffer(TailBuffer.MaxChars)

  /** The compact view draws this block in `region`. `headed` while the region still
    * holds the title and code; a pop-up or Ctrl-O leaves them above it, and the region
    * then shows only the output after `shownFrom` lines. */
  private var compact = false
  private var inlineOutput = false
  private var region: Option[screen.LiveRegion] = None
  private var headed = false
  private var shownFrom = 0L
  private val throttle = RedrawThrottle(redrawIntervalNanos)

  def isOpen: Boolean = open

  /** Open a code block titled `title` for `code` and the `texts` its call sent.
    * When `inlineOutput` is true (e.g. user `/run`), compact summaries keep bounded
    * output and result lines visible instead of collapsing them behind `/output`. */
  def start(code: String, title: String, texts: List[(String, String)], inlineOutput: Boolean = false): Unit =
    this.title = Ansi.sanitize(title)
    currentCode = code
    currentTexts = texts
    // The code is model-written: sanitize before highlighting/printing.
    val clean = Ansi.sanitize(code)
    codeLines = if screen.colors > 0 then Highlight.scala(clean) else clean.linesIterator.toList
    wrappedWidth = -1
    open = true
    outputStarted = false
    this.inlineOutput = inlineOutput
    liveCaptured.clear()
    liveTruncated = false
    fileChanges.clear()
    output.clear()
    throttle.reset()
    // While the block is open, `compact == !plain && !expanded()`: Ctrl-O flips `expanded` and
    // calls `reattach` in one frame. So `end` writes the result out only on a plain terminal
    // or in the expanded view.
    compact = !plain && !expanded()
    if compact then
      headed = true
      shownFrom = 0
      redraw(immediate = true)
    else writeHead()

  private def titleRow(title: String): String =
    val clean = Ansi.sanitize(title)
    styled(g.bullet, Magenta) + " " + styled(clean, Magenta, Bold)

  /** The code's rows at `wrappedWidth`, kept: the compact view redraws on every output chunk. */
  private var wrapped = List.empty[String]
  private var wrappedWidth = -1
  private def codeRows: List[String] =
    if wrappedWidth != width then
      wrapped =
        if plain then codeLines.map(gutter(Magenta) + _)
        else
          codeLines.flatMap(line => TextLayout.wrap(line, width - GutterWidth - 1, GutterWidth)).map(gutter(Magenta) +
            _)
      wrappedWidth = width
    wrapped

  /** The title, the code and the texts, as the expanded view writes them. */
  private def writeHead(): Unit =
    write(titleRow(title) + "\n")
    codeRows.foreach(row => write(row + "\n"))
    currentTexts.foreach: (name, text) =>
      write(textHeading(name))
      text.linesIterator.map(Ansi.sanitize).flatMap(outputRows).foreach(row => write(gutter(Dim) + row + "\n"))

  /** The heading of a text: how the code names it, on one row whatever the name holds. */
  private def textHeading(name: String): String =
    section(Ansi.sanitizeInline(s"""texts("$name")"""), Dim)

  def fileChanged(change: FileChange): Unit =
    if open && fileChanges.size < 50 then fileChanges += change

  /** The agent's `println`. Classified content, where the two texts differ, is marked so
    * the user knows the model cannot see it. Only the display is sanitized. */
  def print(agentText: String, userText: String): Unit =
    if agentText == userText then emit(Ansi.sanitize(userText))
    else
      // Every line is marked: the gutter at each line start resets the style.
      val marked = Ansi.sanitize(userText).split("\n", -1).map: line =>
        if line.isEmpty then line else styled("[classified] ", Yellow, Bold) + styled(line, Yellow)
      emit(marked.mkString("\n"))

  /** What a command the agent runs writes, kept for `/output` but not part of the tool result. */
  def commandOutput(text: String): Unit =
    val room = TailBuffer.MaxChars - liveCaptured.length
    if room > 0 then liveCaptured.append(text.take(room))
    if text.length > room then liveTruncated = true
    emit(Ansi.sanitize(text))

  /** Display-ready text in the output section, which the first output opens. While a
    * pop-up reads (`hold`), the text waits in `held` for `release`. */
  def emit(text: String): Unit =
    if text.nonEmpty then
      if holding then held.append(text)
      else
        screen.stopSpinner()
        output.append(text)
        if compact then
          outputStarted = true
          redraw(immediate = region.isEmpty)
        else writeOutput(text)

  /** Write `text` out in the output section, which the first output opens. Long lines break
    * at the row's end, so they stay inside the gutter. */
  private def writeOutput(text: String): Unit =
    if open && !outputStarted then
      ensureNewline()
      write(section("output", Dim))
      outputStarted = true
      outputColumn = 0
    val (rows, column) =
      if plain then (text, 0) else Screen.breakLines(text, outputColumn, width - GutterWidth - 1, GutterWidth)
    outputColumn = column
    screen.writeGuttered(rows, gutter(Dim))

  /** Output of `parallel` tasks that arrives while a pop-up is drawn, which writing it
    * would break; the last [[TailBuffer.MaxChars]] characters are kept. */
  private val held = TailBuffer(TailBuffer.MaxChars)
  private var holding = false

  def hold(): Unit = holding = true

  /** The pop-up closed: write what arrived meanwhile. */
  def release(): Unit =
    holding = false
    val text = held.text
    held.clear()
    if text.nonEmpty then emit(text)

  private def section(label: String, code: Int): String =
    Indent + styled(s"${g.tee} $label", code) + "\n"

  // ── the compact view ──────────────────────────────────────────────

  private def liveRegion(): screen.LiveRegion = region.getOrElse:
    val r = screen.LiveRegion()
    region = Some(r)
    r

  private def redraw(force: Boolean = false, immediate: Boolean = false): Unit =
    throttle.run(force || immediate)(liveRegion().redraw(liveRows(), force, preFitted = true))

  /** Flush any throttled compact redraw (called periodically on key-reader ticks). */
  def flushPending(): Unit =
    if compact && open then throttle.flush(liveRegion().redraw(liveRows(), preFitted = true))

  /** The running block: the title and the start of the code, then the tail of the
    * output. Code gives way first when the screen is short: the rows must fit
    * above the footer, or the region could not be redrawn. The output's tail is
    * read and cut to the width once; a line can be as long as the whole buffer. */
  private def liveRows(): List[String] =
    val room = (screen.height - 3).max(4)
    val code = codeRows
    val lines = output.lineCount - shownFrom
    val lastLines =
      output.tail(ToolBlock.OutputTailRows.toLong.min(lines).toInt).map(l => gutter(Dim) + screen.fit(l, GutterWidth))
    def moreLines(hidden: Long, bar: Int): String =
      screen.fit(gutter(bar) + styled(s"${g.ellipsis} ${Format.plural(hidden, "more line")}", Dim), 0)
    def outputRowCount(tailMax: Int): Int =
      if !outputStarted then 0
      else
        val shown = math.min(lastLines.size, tailMax)
        1 + (if lines > shown then 1 else 0) + shown
    val initialOutCount = outputRowCount(ToolBlock.OutputTailRows)
    val codeMax =
      if !headed then ToolBlock.CodePreviewRows
      else math.max(1, math.min(ToolBlock.CodePreviewRows, room - 1 - initialOutCount))
    val codeCount = if headed then 1 + math.min(code.size, codeMax) else 0
    val tailMax =
      if !outputStarted || codeCount + initialOutCount <= room then ToolBlock.OutputTailRows
      else math.max(1, math.min(ToolBlock.OutputTailRows, room - codeCount - 2))

    val codePart =
      if !headed then Nil
      else
        val body =
          if code.size <= codeMax then code
          else code.take(codeMax - 1) :+ moreLines(code.size - codeMax + 1, Magenta)
        screen.fit(titleRow(title), 0) :: body
    val outputPart =
      if !outputStarted then Nil
      else
        val tail = lastLines.takeRight(tailMax)
        val hidden = lines - tail.size
        screen.fit(Indent + styled(s"${g.tee} output", Dim), 0) ::
          Option.when(hidden > 0)(moreLines(hidden, Dim)).toList ++ tail
    codePart ++ outputPart

  /** First non-empty sanitized line of `code`, with a trailing ellipsis when more non-empty lines follow. */
  private def codeHeadline(code: String): String =
    val it = Ansi.sanitize(code).linesIterator.map(_.trim).filter(_.nonEmpty)
    if !it.hasNext then ""
    else
      val first = it.next()
      if it.hasNext then s"$first ${g.ellipsis}" else first

  /** The finished block: the title with the code's first line, the files changed and
    * the verdict, each cut to one row by the region. Blocks with `inlineOutput` (such as
    * `/run`) also render bounded output and result lines directly in the compact summary. */
  private def summaryRows(r: ExecutionResult, millis: Long, id: Int): List[String] =
    val head = Option.when(headed)(titleRow(title) + "  " + styled(codeHeadline(currentCode), Dim))
    val inlineRows = if inlineOutput then inlineOutputRows(r, id) else Nil
    val start = verdict(r.success, millis)
    val link = outputLink(id)
    val detail =
      if inlineRows.nonEmpty then ""
      else if r.success then
        val lines = output.lineCount
        if lines > 0 then styled(s" ${g.dot} ${Format.plural(lines, "line")} of output", Dim) else ""
      else
        ReplOutput.firstProblem(r).map(Ansi.sanitize).fold(""): problem =>
          val used = Screen.displayWidth(start) + Screen.displayWidth(link) + 3
          styled(s" ${g.dot} ", Red) + styled(screen.fit(problem, used), Red)
    head.toList ++ inlineRows ++ compactChangeRows(fileChanges.toList) :+ (start + detail + link)

  private def extraResultLines(r: ExecutionResult): Iterator[String] =
    val repl = r.replText
    List(Option.when(repl.nonEmpty)(repl), r.error).flatten.mkString("\n").linesIterator

  /** Bounded output/result lines shown inline in compact mode for user `/run` blocks. */
  private def inlineOutputRows(r: ExecutionResult, id: Int): List[String] =
    val maxRows = ToolBlock.InlineOutputRows
    val (streamedHead, streamedCount) = if output.lineCount == 0 then (Nil, 0) else output.headLines(maxRows)
    val droppedBeforeTail = (output.lineCount - streamedCount).max(0L)
    val extraIt = extraResultLines(r)
    val shown = List.newBuilder[String]
    var shownCount = 0
    val dimGutter = gutter(Dim)
    val extraBar = gutter(if r.success then Dim else Red)
    streamedHead.foreach: line =>
      shown += dimGutter + screen.fit(line, GutterWidth)
      shownCount += 1
    var extraCount = 0L
    while extraIt.hasNext do
      val raw = extraIt.next()
      extraCount += 1L
      if shownCount < maxRows then
        val fitted = screen.fit(Ansi.sanitize(raw), GutterWidth)
        shown += extraBar + (if r.success then styled(fitted, Dim) else fitted)
        shownCount += 1
    val totalRetained = streamedCount.toLong + extraCount
    if totalRetained == 0L then Nil
    else if totalRetained <= maxRows && droppedBeforeTail == 0L then shown.result()
    else
      val hidden = droppedBeforeTail + (totalRetained - shownCount)
      shown.result() :+
        (dimGutter + styled(s"${g.ellipsis} ${Format.plural(hidden, "more line")} ${g.dot} /output $id", Dim))

  /** The start of the verdict row: `└ ok 12 ms` or `└ failed 12 ms`. */
  private def verdict(success: Boolean, millis: Long): String =
    val (word, color) = if success then ("ok", Green) else ("failed", Red)
    Indent + styled(s"${g.end} $word $millis ms", color)

  /** Where the whole result can be read again. */
  private def outputLink(id: Int): String = styled(s" ${g.dot} /output $id", Dim)

  /** One-line sanitized heading text for a file change. */
  private def changeLabel(change: FileChange): String =
    Ansi.sanitizeInline(s"${change.path}: ${change.summary}")

  /** A row per file change, with a change repeated in a row (four one-line edits of a
    * file) folded into one row that counts them. */
  private def changeRows(changes: List[FileChange]): List[String] =
    val folded =
      changes.map(changeLabel).foldRight(List.empty[(String, Int)]):
        case (line, (same, n) :: rest) if same == line => (same, n + 1) :: rest
        case (line, rest) => (line, 1) :: rest
    folded.map((line, n) => Indent + styled(if n == 1 then line else s"$line, $n times", Cyan))

  /** Walk `changes`, batching consecutive entries without rendered diff previews through
    * `emitPlain` (folded by [[changeRows]]) while passing previewed entries to `emitDiff`. */
  private def visitChanges(
    changes: List[FileChange],
    previewLines: FileChange => List[String],
    emitPlain: List[String] => Unit,
    emitDiff: (FileChange, List[String]) => Unit,
  ): Unit =
    val plainBatch = mutable.ListBuffer[FileChange]()
    def flushPlain(): Unit =
      if plainBatch.nonEmpty then
        emitPlain(changeRows(plainBatch.toList))
        plainBatch.clear()
    changes.foreach: change =>
      val lines = previewLines(change)
      if lines.nonEmpty then
        flushPlain()
        emitDiff(change, lines)
      else plainBatch += change
    flushPlain()

  /** Compact file-change rows: show a bounded inline colored diff for text edits, and
    * fold consecutive preview-less or over-budget changes into counted summary rows. */
  private def compactChangeRows(changes: List[FileChange]): List[String] =
    val out = mutable.ListBuffer[String]()
    var remaining = ToolBlock.CompactDiffRows
    visitChanges(
      changes,
      change =>
        if remaining > 0 && change.hasDiffPreview && change.preview.nonEmpty then
          change.preview.linesIterator.map(Ansi.sanitize).toList
        else Nil,
      rows => out ++= rows,
      (change, lines) =>
        out += Indent + styled(s"${g.tee} ${changeLabel(change)}", Cyan)
        val shown = lines.take(remaining)
        shown.foreach(line => out += gutter(Dim) + diffLine(line))
        if lines.size > shown.size then
          out += gutter(Dim) + styled(s"${g.ellipsis} ${Format.plural(lines.size - shown.size, "more diff line")}", Dim)
        remaining -= shown.size,
    )
    out.toList

  /** Expanded file-change sections: full colored diff previews when available, summary rows otherwise. */
  private def writeChanges(changes: List[FileChange]): Unit =
    visitChanges(
      changes,
      _.preview.linesIterator.map(Ansi.sanitize).toList,
      rows => rows.foreach(row => write(row + "\n")),
      (change, lines) =>
        write(section(changeLabel(change), Cyan))
        lines.map(diffLine).flatMap(outputRows).foreach(row => write(gutter(Dim) + row + "\n")),
    )

  // ── the end of a block ────────────────────────────────────────────

  /** Close the block. The compact view replaces it with its summary; otherwise what
    * the REPL produced besides the agent's own prints (those were shown live), meaning
    * diagnostics, echoed values and exceptions, follows, then the verdict. */
  def end(r: ExecutionResult, millis: Long): Unit =
    val liveText = liveCaptured.toString + (if liveTruncated then "\n[retained live output limit reached]" else "")
    val record = history.add(title, currentCode, currentTexts, r, millis, liveText, fileChanges.toList)
    screen.stopSpinner()
    if compact then
      val live = liveRegion()
      live.redraw(summaryRows(r, millis, record.id), force = true)
      live.freeze()
      region = None
    else writeResult(r, millis, record.id)
    resetState()

  private def resetState(): Unit =
    open = false
    compact = false
    inlineOutput = false
    throttle.reset()
    liveCaptured.clear()
    liveTruncated = false
    fileChanges.clear()
    output.clear()
    held.clear()
    holding = false
    currentCode = ""
    currentTexts = Nil
    codeLines = Nil
    wrapped = Nil
    wrappedWidth = -1

  private def writeResult(r: ExecutionResult, millis: Long, id: Int): Unit =
    ensureNewline()
    val lines = extraResultLines(r).toList
    if lines.nonEmpty then
      // REPL output holds diagnostics, echoes, and exception traces: sanitize before display.
      val cleaned = lines.map(Ansi.sanitize).flatMap(outputRows)
      if r.success then
        write(section("result", Dim))
        cleaned.foreach(l => write(gutter(Dim) + styled(l, Dim) + "\n"))
      else
        write(section("error", Red))
        cleaned.foreach(l => write(gutter(Red) + l + "\n"))
    writeChanges(fileChanges.toList)
    write(verdict(r.success, millis) + outputLink(id) + "\n")

  /** A line of output in rows inside the gutter. A compiler heading wider than the row
    * (`-- [E007] Type Mismatch Error: ----`) has its rule cut to the row instead of wrapped. */
  private[ui] def outputRows(line: String): List[String] =
    if plain then List(line)
    else
      val room = width - GutterWidth - 1
      if line.startsWith("-- ") && line.endsWith("---") && Screen.displayWidth(line) > room then
        var end = line.length
        while end > 0 && line.charAt(end - 1) == '-' do end -= 1
        val heading = line.substring(0, end)
        val headingWidth = Screen.displayWidth(heading)
        if headingWidth + 3 <= room then List(heading + "-" * (room - headingWidth))
        else TextLayout.wrap(line, room, GutterWidth)
      else TextLayout.wrap(line, room, GutterWidth)

  /** Something else takes the screen (a pop-up, a notice): what the running block shows
    * stays as ordinary output, and what follows is drawn below it. */
  def endOutput(): Unit = region.foreach: live =>
    if compact then throttle.flush(live.redraw(liveRows(), preFitted = true))
    live.freeze()
    region = None
    throttle.reset()
    headed = false
    outputStarted = false
    shownFrom = output.lineCount

  /** The turn is over: what the block shows stays, and no block is open. */
  def endTurn(): Unit =
    endOutput()
    resetState()

  def resize(): Unit = if region.isDefined then redraw(force = true)

  /** Ctrl-O, first half: take the compact view's region down. */
  def detach(): Unit = region.foreach: live =>
    live.clear()
    region = None
    throttle.reset()

  /** Ctrl-O, second half. The expanded view writes out the running block in full (its
    * output as far as it is kept) and continues directly; the compact view draws what
    * follows in a region under what is already written. */
  def reattach(): Unit = if open then
    if expanded() then
      if compact then
        compact = false
        if headed then writeHead()
        val lines = output.lineCount - shownFrom
        val started = outputStarted
        outputStarted = false // the region's output section is gone: a new one opens
        if started && lines > 0 then
          val suffix = if output.endsWithNewline then "\n" else ""
          writeOutput(output.tail(lines.min(Int.MaxValue).toInt).mkString("", "\n", suffix))
    else if !compact then
      compact = true
      headed = false
      outputStarted = false
      shownFrom = output.lineCount

  // ── /output ───────────────────────────────────────────────────────

  /** `/output`: a row per retained call, its number, title, verdict and the code's first line. */
  def writeIndex(): Unit =
    val entries = history.entries
    /** The cells padded to one width, on the left for numbers. */
    def column(cells: Vector[String], numbers: Boolean): Vector[String] =
      val w = cells.map(Screen.displayWidth(_)).maxOption.getOrElse(0)
      cells.map: c =>
        val pad = " " * (w - Screen.displayWidth(c))
        if numbers then pad + c else c + pad
    val ids = column(entries.map(_.id.toString), numbers = true)
    val titles = column(entries.map(e => Ansi.sanitize(e.title)), numbers = false)
    val times = column(entries.map(_.millis.toString), numbers = true)
    entries.indices.foreach: i =>
      val e = entries(i)
      val (word, color) = if e.success then ("ok    ", Green) else ("failed", Red)
      val head = Indent + styled(ids(i), Bold) + "  " + styled(titles(i), Magenta) + "  " +
        styled(word, color) + " " + styled(s"${times(i)} ms", Dim) + "  "
      write(head + screen.fit(codeHeadline(e.code), Screen.displayWidth(head)) + "\n")

  /** Render retained call `e` for `/output <id> [line]` in expanded block layout.
    * Code, texts, output, command output, and file previews are numbered continuously
    * and paginated [[RetainedPage]] lines at a time starting at 1-based line `from`.
    * Returns the total line count (writing nothing if `from` exceeds it). */
  def writeRetained(e: ToolHistory.Entry, from: Int): Int =
    def lines(text: String) = text.linesIterator.map(Ansi.sanitize).toList
    val code = Ansi.sanitize(e.code)
    val (result, resultBar) = if e.success then ("output", Dim) else ("error", Red)
    // Each section pairs an optional heading, gutter SGR color, and sanitized lines.
    val parts: List[(Option[String], Int, List[String])] =
      (None, Magenta, if screen.colors > 0 then Highlight.scala(code) else code.linesIterator.toList) ::
        e.texts.map((name, text) => (Some(textHeading(name)), Dim, lines(text))) :::
        (Some(section(result, resultBar)), resultBar, lines(e.output)) ::
        Option.when(e.live.nonEmpty)((Some(section("command output", Dim)), Dim, lines(e.live))).toList :::
        e.changes.map: c =>
          (Some(section(changeLabel(c), Cyan)), Dim, lines(c.preview).map(diffLine))
    val total = parts.map(_._3.size).sum
    val start = from.max(1)
    if start <= total then
      val end = (start.toLong - 1 + ToolBlock.RetainedPage).min(total.toLong).toInt
      val page = if start > 1 || end < total then s" ${g.dot} lines $start to $end of $total" else ""
      write(titleRow(e.title) + styled(s"  /output ${e.id}$page", Dim) + "\n")
      var first = 1 // the number of the part's first line
      parts.foreach: (heading, bar, partLines) =>
        val shown = partLines.slice(start - first, end - first + 1)
        if shown.nonEmpty then
          heading.foreach(h => write(h))
          shown.flatMap(outputRows).foreach(row => write(gutter(bar) + row + "\n"))
        first += partLines.size
      if end < total then
        val more = s"${g.end} ${Format.plural(total - end, "more line")} ${g.dot} /output ${e.id} ${end + 1}"
        write(Indent + styled(more, Dim) + "\n")
      else write(verdict(e.success, e.millis) + "\n")
    total

  /** A line of a file-change preview: additions green, removals red, the hunk and notes dim. */
  private def diffLine(line: String): String =
    if line.startsWith("@@") || line.startsWith("[") then styled(line, Dim)
    else if line.startsWith("+") then styled(line, Green)
    else if line.startsWith("-") then styled(line, Red)
    else line

private[atc] object ToolBlock:
  /** Rows of code and of output tail a running block shows in the compact view. */
  private val CodePreviewRows = 8
  private val OutputTailRows = 10
  /** Maximum inline diff lines shown in a compact summary before truncating to `/output`. */
  private val CompactDiffRows = 8
  /** Maximum output/result lines shown inline in compact mode for user `/run` calls. */
  private val InlineOutputRows = 12
  /** Lines of a retained call that one `/output` page shows. */
  val RetainedPage = 200

  /** Retained temporarily for legacy `IdeServer` until it migrates to `ExecutionResult.replText`. */
  def withoutPrinted(body: String, printed: String): String =
    val p = printed.stripTrailing()
    if p.isEmpty then body
    else
      def skipHws(i: Int): Int =
        var k = i
        while k < body.length && (body.charAt(k) == ' ' || body.charAt(k) == '\t' || body.charAt(k) == '\r') do k += 1
        k
      val endsLine = printed.endsWith("\n") || printed.endsWith("\r")
      @tailrec
      def findMatch(from: Int): Option[(Int, Int)] =
        val candidate = body.indexOf(p, from)
        if candidate < 0 then None
        else
          val atLineStart = candidate == 0 || body.charAt(candidate - 1) == '\n'
          val afterWs = skipHws(candidate + p.length)
          val atLineEnd = !endsLine || afterWs == body.length || body.charAt(afterWs) == '\n'
          if atLineStart && atLineEnd then Some((candidate, afterWs))
          else findMatch(candidate + 1)
      findMatch(0) match
        case None => body
        case Some((matchAt, afterWs)) =>
          val before = body.substring(0, matchAt).stripTrailing()
          val afterStart =
            if afterWs < body.length && body.charAt(afterWs) == '\n' then
              body.indexWhere(_ != '\n', afterWs + 1) match
                case -1 => body.length
                case idx => idx
            else afterWs
          val after = body.substring(afterStart)
          if before.isEmpty then after
          else if after.isEmpty then before
          else s"$before\n$after"
