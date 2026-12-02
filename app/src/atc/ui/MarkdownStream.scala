package atc.ui

import java.util.Locale
import scala.collection.mutable

/** Incremental Markdown-to-ANSI renderer tuned for model output in a terminal:
  * tiered headings (`#`, `##`, `###`), `- `/`* `/`1. ` lists, `> ` blockquotes, `---` rules,
  * fenced code blocks (with a dim language label when tagged, and syntax highlighting for
  * `scala`/`sc`; other languages and untagged blocks stay verbatim), pipe tables, and inline
  * `**bold**`, `*italic*`, `~~strikethrough~~`, `` `code` ``, and `[label](url)` links.
  * Accepts arbitrary streaming chunks: `push` emits ready output while buffering only ambiguous
  * prefixes (line-leading markers, trailing odd `*` or `~`, incomplete links, incomplete fenced
  * lines, and tables awaiting column widths); `finish` flushes remaining buffered content.
  *
  * Inline styles are scoped to one line so an unclosed marker never leaks into subsequent
  * lines. All styling emits raw SGR escape sequences.
  *
  * Paragraphs, headings, lists, and blockquotes wrap at word boundaries to `columns` with
  * hanging indents for list items and quotes, keeping wrapped lines inside the prose gutter.
  * Each word buffers until its boundary so wrapping knows whether it fits.
  *
  * @param glyphs    glyphs used for bullets, quote bars, rules, code gutters, and tables
  * @param highlight highlights the last line of a fenced Scala block given its context lines
  *                  and reports whether a block comment or triple-quoted string remains open
  */
class MarkdownStream(
  glyphs: MarkdownStream.Glyphs,
  highlight: String => (String, Boolean),
  columns: () => Int = () => Int.MaxValue,
):
  import MarkdownStream.*
  import Ansi.{sgr, Bold, Cyan, Dim, Italic, Reset, Strike, Underline}

  private val pending = StringBuilder()
  private var decided = false
  private var lineStyle: List[Int] = Nil // heading → bold/cyan, quote → dim
  private var bold = false
  private var italic = false
  private var strike = false
  private var link = false
  private var code = false
  /** Last character processed by `spans` on the current line, used to guard single-`*` italics. */
  private var prevChar: Char = '\n'
  private var inFence = false
  /** Inside a dropped ```markdown wrapper: its bare closing fence must not open a code block. */
  private var droppedFence = false
  private var fenceScala = false
  /** The context the next fenced line is highlighted with (see [[fenceLine]]). */
  private val fenceLines = mutable.ArrayBuffer[String]()
  private var restStart = 0
  /** The current line produces no output at all (a dropped fence marker). */
  private var dropLine = false
  /** Terminal cells written on the current line, its prefix included. */
  private var col = 0
  /** What a wrapped row of the current line starts with (spaces as wide as a list marker, or the
    * quote bar), and its width in cells. */
  private var hang = ""
  private var hangCells = 0
  /** The rendered word being written (with its style sequences), and its width in cells. */
  private val word = StringBuilder()
  private var wordCells = 0
  /** Spaces before the held word: written with it, or dropped when it starts a new row. */
  private var spaces = 0
  /** A `|` line held back until the next line tells whether a table starts (a delimiter row). */
  private var tableHead: Option[String] = None
  /** The rows (header, delimiter, body) of the table being collected. */
  private val table = mutable.ListBuffer[String]()

  /** Render what `chunk` completes; may return "" (waiting for more). */
  def push(chunk: String): String =
    pending.append(chunk)
    val out = StringBuilder()
    var progress = true
    while progress do
      progress = false
      val nl = pending.indexOf("\n")
      if inFence then
        if nl >= 0 then
          val line = takeLine(nl)
          if CloseFenceRe.matches(line) then inFence = false
          else out.append(fenceLine(line))
          progress = true
      else if !decided then
        if nl >= 0 then
          out.append(completeLine(takeLine(nl)))
          progress = true
        else if !couldStillBeMarker(pending.toString) then
          val line = pending.toString; pending.clear()
          out.append(leaveTable()) // not a `|` line (those wait): a table in progress ends here
          out.append(startLine(line))
          if !inFence && !dropLine then
            decided = true
            out.append(styledText(withhold(line.drop(restStart))))
      else if nl >= 0 then
        val line = takeLine(nl)
        out.append(styledText(line)).append(endLine())
        progress = true
      else
        val text = pending.toString; pending.clear()
        out.append(styledText(withhold(text)))
    out.toString

  /** Flush whatever is still held (end of the message). */
  def finish(): String =
    val out = StringBuilder()
    if pending.nonEmpty then
      val text = pending.toString; pending.clear()
      if inFence then
        if !CloseFenceRe.matches(text) then out.append(fenceLine(text))
      else if !decided then out.append(completeLine(text))
      else out.append(styledText(text)).append(endLine())
    else if decided then out.append(endLine())
    out.append(leaveTable())
    decided = false
    inFence = false
    droppedFence = false
    prevChar = '\n'
    hang = ""
    hangCells = 0
    out.toString

  // ── lines ─────────────────────────────────────────────────────────

  private def takeLine(nl: Int): String =
    val line = pending.substring(0, nl)
    pending.delete(0, nl + 1)
    decided = false
    line

  /** A whole line (outside a fence) whose start has not been rendered yet:
    * table bookkeeping first, then ordinary line rendering. */
  private def completeLine(line: String): String =
    if table.nonEmpty then
      if isTableRow(line) then { table += line; "" }
      else renderTable() + renderLine(line)
    else
      tableHead match
        case Some(head) if isDelimiterRow(line) => tableHead = None; table += head; table += line; ""
        case Some(head) => tableHead = None; renderLine(head) + completeLine(line)
        case None if isTableRow(line) => tableHead = Some(line); ""
        case None => renderLine(line)

  /** End a table in progress (or release a held `|` line that never became one). */
  private def leaveTable(): String =
    val held = tableHead.map(renderLine).getOrElse("")
    tableHead = None
    held + (if table.nonEmpty then renderTable() else "")

  private def renderLine(line: String): String =
    val prefix = startLine(line)
    if inFence || dropLine then prefix else prefix + styledText(line.drop(restStart)) + endLine()

  /** Decide the kind of a line and emit its prefix; sets `restStart` to where the text begins. */
  private def startLine(line: String): String =
    restStart = 0
    lineStyle = Nil
    dropLine = false
    prevChar = '\n'
    val prefix = linePrefix(line)
    col = Screen.displayWidth(prefix)
    hang = if lineStyle == List(Dim) && prefix.nonEmpty then sgr(Dim) + glyphs.quote + " " else " " * col
    hangCells = Screen.displayWidth(hang)
    prefix

  private def linePrefix(line: String): String =
    line match
      case FenceRe(lang0) =>
        val lang = lang0.nn.toLowerCase(Locale.ROOT)
        restStart = line.length
        // A whole answer wrapped in ```markdown: render its content, drop the fence.
        if lang == "markdown" || lang == "md" then { droppedFence = true; dropLine = true; "" }
        else if droppedFence && lang.isEmpty then { droppedFence = false; dropLine = true; "" }
        else
          inFence = true
          fenceScala = lang == "scala" || lang == "sc" // other languages render verbatim
          fenceLines.clear()
          if lang.nonEmpty then glyphs.codeGutter + sgr(Dim) + lang + Reset + "\n" else ""
      case RuleRe() =>
        restStart = line.length
        sgr(Dim) + glyphs.rule * 40 + Reset
      case HeadingRe(hashes0) =>
        val hashes = hashes0.nn
        restStart = line.indexOf(hashes) + hashes.length
        while restStart < line.length && line(restStart) == ' ' do restStart += 1
        lineStyle = hashes.length match
          case 1 => List(Bold, Cyan, Underline)
          case 2 => List(Bold, Cyan)
          case _ => List(Bold)
        sgr(lineStyle*)
      case BulletRe(indent0) =>
        val indent = indent0.nn
        restStart = indent.length + 2
        indent + glyphs.bullet + " "
      case OrderedRe(indent0, num0) =>
        val (indent, num) = (indent0.nn, num0.nn)
        restStart = indent.length + num.length + 1
        indent + num + " "
      case QuoteRe() =>
        restStart = line.indexOf('>') + 1
        if restStart < line.length && line(restStart) == ' ' then restStart += 1
        lineStyle = List(Dim)
        sgr(Dim) + glyphs.quote + " "
      case _ => ""

  private def hasStyle: Boolean = bold || italic || strike || link || code || lineStyle.nonEmpty

  /** Close inline styles at the end of a line so mistakes stay local. */
  private def endLine(): String =
    val rest = endWord()
    val close = if hasStyle then Reset else ""
    bold = false; italic = false; strike = false; link = false; code = false; lineStyle = Nil
    prevChar = '\n'
    col = 0
    hang = ""
    hangCells = 0
    rest + close + "\n"

  /** Inline text, rendered and wrapped (see the class comment). */
  private def styledText(text: String): String = flow(spans(text))

  /** Lay rendered text out in rows of `columns` cells, breaking before a word that does not
    * fit; style sequences take no cells and travel with their word. */
  private def flow(rendered: String): String =
    if columns() == Int.MaxValue then rendered // rows never end: nothing to hold back
    else
      val out = StringBuilder()
      var i = 0
      while i < rendered.length do
        val styleEnd = Screen.sgrEnd(rendered, i)
        if styleEnd > 0 then
          word.append(rendered.substring(i, styleEnd))
          i = styleEnd
        else
          val cp = rendered.codePointAt(i)
          val size = Character.charCount(cp)
          if cp == ' ' then
            out.append(endWord())
            spaces += 1
          else
            word.append(rendered.substring(i, i + size))
            wordCells += Screen.cellWidth(cp, col + wordCells)
          i += size
      out.toString

  /** Write the held word after its spaces, or start a new row with it when it does not fit on
    * this one. Spaces with no word after them end the line and are dropped. */
  private def endWord(): String =
    val wrap = wordCells > 0 && col > hangCells && col + spaces + wordCells > columns()
    val lead =
      if wrap then (if hasStyle then Reset else "") + "\n" + hang + (if hasStyle then current() else "")
      else if word.isEmpty then ""
      else " " * spaces
    col = (if wrap then hangCells else col + (if word.isEmpty then 0 else spaces)) + wordCells
    val text = lead + word
    word.clear()
    wordCells = 0
    spaces = 0
    text

  /** Highlight a fenced code line using lines since any open block comment or string
    * (up to [[OpenFenceContext]]), or the last [[FenceContext]] lines otherwise, keeping
    * per-line highlighting cost bounded on long blocks. */
  private def fenceLine(line: String): String =
    val shown =
      if fenceScala then
        fenceLines += line
        val (colored, open) = highlight(fenceLines.mkString("\n"))
        val keep = if open then OpenFenceContext else FenceContext
        fenceLines.dropInPlace((fenceLines.size - keep).max(0))
        colored
      else line
    glyphs.codeGutter + shown + "\n"

  // ── tables ────────────────────────────────────────────────────────

  private def isTableRow(line: String): Boolean = TableRow.matches(line) // the same shape `WholeLine` holds back
  private def isDelimiterRow(line: String): Boolean = DelimiterRow.matches(line)

  /** The cells of a row: outer pipes dropped, `\|` kept as a literal pipe. */
  private def cells(row: String): List[String] =
    val inner = row.trim.stripPrefix("|").stripSuffix("|")
    inner.split("""(?<!\\)\|""", -1).toList.map(_.trim.replace("\\|", "|"))

  private def alignmentOf(delimiter: String): Align =
    val d = delimiter.trim
    if d.startsWith(":") && d.endsWith(":") then Align.Center
    else if d.endsWith(":") then Align.Right
    else Align.Left

  /** Draw the collected table: bold header, a rule with junctions, cells
    * padded to the column width and aligned as the delimiter row says. */
  private def renderTable(): String =
    val rows = table.toList.map(cells)
    table.clear()
    val aligns = rows(1).map(alignmentOf)
    val (header, body) = (rows.head, rows.drop(2))
    val count = (header :: body).map(_.length).max
    def renderCell(text: String, isHeader: Boolean): String =
      lineStyle = if isHeader then List(Bold) else Nil
      prevChar = '\n'
      val rendered = current() + spans(text) + Reset
      bold = false; italic = false; strike = false; link = false; code = false; lineStyle = Nil
      prevChar = '\n'
      rendered
    val natural = (0 until count).map: c =>
      (header :: body).map(r => Screen.displayWidth(renderCell(r.lift(c).getOrElse(""), isHeader = false))).max
    val available = columns().max(10) - (count - 1) * 3
    val minimum = natural.map(_.min(12))
    val cramped = natural.sum > available && count >= 3 && available / count < 24
    if body.nonEmpty && (minimum.sum > available || cramped) then
      renderTableRecords(header, body, renderCell)
    else
      renderTableGrid(header, body, aligns, count, natural, minimum, available, renderCell)

  private def renderTableRecords(
    header: List[String],
    body: List[List[String]],
    renderCell: (String, Boolean) => String,
  ): String =
    body.map: row =>
      val fields = header.zipAll(row, "", "").map((label, text) => renderCell(label, true) -> renderCell(text, false))
      TextLayout.fields(fields, columns()).mkString("\n") + "\n"
    .mkString("\n")

  private def renderTableGrid(
    header: List[String],
    body: List[List[String]],
    aligns: List[Align],
    count: Int,
    natural: IndexedSeq[Int],
    minimum: IndexedSeq[Int],
    available: Int,
    renderCell: (String, Boolean) => String,
  ): String =
    // Find a common column cap, allowing short columns to leave room for longer text.
    var low = 0
    var high = natural.max
    while low < high do
      val mid = low + (high - low + 1) / 2
      if natural.indices.map(c => natural(c).min(mid).max(minimum(c))).sum <= available then low = mid
      else high = mid - 1
    val widths = natural.indices.map(c => natural(c).min(low).max(minimum(c)))
    def edge(c: Int): (String, String) = (if c == 0 then "" else " ", if c == count - 1 then "" else " ")
    val bar = Reset + sgr(Dim) + glyphs.bar + Reset
    def draw(row: List[String], isHeader: Boolean): String =
      val cells = (0 until count).map: c =>
        TextLayout.wrap(renderCell(row.lift(c).getOrElse(""), isHeader), widths(c))
      (0 until cells.map(_.size).max).map { line =>
        (0 until count).map { c =>
          val text = cells(c).lift(line).getOrElse("")
          val padding = (widths(c) - Screen.displayWidth(text)).max(0)
          val (left, right) = aligns.lift(c).getOrElse(Align.Left) match
            case Align.Left => (0, padding)
            case Align.Right => (padding, 0)
            case Align.Center => (padding / 2, padding - padding / 2)
          val (before, after) = edge(c)
          before + " " * left + text + " " * (if c == count - 1 then 0 else right) + after
        }.mkString(bar) + "\n"
      }.mkString
    val rule = sgr(Dim) + (0 until count).map { c =>
      val (before, after) = edge(c)
      glyphs.rule * (widths(c) + before.length + after.length)
    }.mkString(glyphs.junction) + Reset + "\n"
    draw(header, isHeader = true) + rule + body.map(draw(_, isHeader = false)).mkString

  // ── inline ────────────────────────────────────────────────────────

  /** Hold back trailing syntax prefixes that may complete in the next chunk:
    * an incomplete `[label](url)` link, or a trailing odd `*` or `~` outside inline code. */
  private def withhold(text: String): String =
    var cut = incompleteLinkStart(text, code).getOrElse(text.length)
    val prefix = text.substring(0, cut)
    val endsInCode = prefix.foldLeft(code)((inCode, ch) => if ch == '`' then !inCode else inCode)
    if !endsInCode && cut > 0 then
      val last = text.charAt(cut - 1)
      if last == '*' || last == '~' then
        var count = 0
        var i = cut - 1
        while i >= 0 && text.charAt(i) == last do
          count += 1
          i -= 1
        if count % 2 == 1 then cut -= 1
    if cut < text.length then
      pending.insert(0, text.substring(cut))
      text.substring(0, cut)
    else text

  private def spans(text: String): String =
    val out = StringBuilder()
    var i = 0
    while i < text.length do
      val c = text(i)
      if c == '`' then
        code = !code
        out.append(current())
        prevChar = c
        i += 1
      else if !code && c == '*' && i + 1 < text.length && text(i + 1) == '*' then
        bold = !bold
        out.append(current())
        prevChar = c
        i += 2
      else if !code && c == '~' && i + 1 < text.length && text(i + 1) == '~' then
        strike = !strike
        out.append(current())
        prevChar = c
        i += 2
      else if !code && c == '*' && canToggleItalic(text, i) then
        italic = !italic
        out.append(current())
        prevChar = c
        i += 1
      else if !code && c == '[' then
        inspectLink(text, i) match
          case Some(Right((label, url, next))) =>
            val saved = (bold, italic, strike, code)
            link = true
            prevChar = '\n'
            out.append(current()).append(spans(label))
            bold = saved._1; italic = saved._2; strike = saved._3; code = saved._4
            link = false
            if url.nonEmpty && url != label then
              out.append(Reset).append(sgr(Dim)).append(" (").append(url).append(')').append(current())
            else out.append(current())
            prevChar = ')'
            i = next
          case _ =>
            out.append(c)
            prevChar = c
            i += 1
      else
        out.append(c)
        prevChar = c
        i += 1
    out.toString

  /** Require a non-alphanumeric left boundary and non-space right boundary to open italic so
    * arithmetic like `2 * 3` or `2*3` stays literal. */
  private def canToggleItalic(text: String, i: Int): Boolean =
    if italic then !prevChar.isWhitespace
    else !prevChar.isLetterOrDigit && i + 1 < text.length && !text.charAt(i + 1).isWhitespace

  /** The SGR sequence for the styles in force (reset first: SGR has no portable "bold off"). */
  private def current(): String =
    val codes =
      (lineStyle ++
        Option.when(bold)(Bold) ++
        Option.when(italic)(Italic) ++
        Option.when(strike)(Strike) ++
        Option.when(link)(Underline) ++
        Option.when(code || link)(CodeColor)).distinct
    if codes.isEmpty then Reset else Reset + sgr(codes*)

object MarkdownStream:
  /** Rendered pieces the stream needs from the terminal layer. `codeGutter`
    * is the already-styled gutter put before fenced code lines; `bar` and
    * `junction` draw table columns and the header rule (`│`, `┼`). */
  final case class Glyphs(
    bullet: String,
    quote: String,
    rule: String,
    codeGutter: String,
    bar: String = "|",
    junction: String = "+"
  )

  /** Lines of context kept for the highlighter after every comment and string is closed. */
  private val FenceContext = 8
  /** Lines of an open comment or string kept as context; an unclosed one must not make
    * every further line cost the whole block. */
  private val OpenFenceContext = 200

  /** Pass-through highlighter that returns the last line unchanged. */
  val verbatim: String => (String, Boolean) = code => (code.substring(code.lastIndexOf('\n') + 1), false)

  /** Plain pass-through renderer used when terminal styling is disabled. */
  def plain: MarkdownStream = new MarkdownStream(Glyphs("-", ">", "-", ""), verbatim):
    override def push(chunk: String): String = chunk
    override def finish(): String = ""

  private enum Align:
    case Left, Right, Center

  /** Inline `` `code` `` and link labels. */
  private val CodeColor = Ansi.Cyan
  private val MaxLinkLabel = 200
  private val MaxLinkUrl = 500

  /** Inspect a `[` at `start`:
    * `Some(Right(...))` for a complete `[label](url)`,
    * `Some(Left(()))` for a prefix that may complete in a later chunk,
    * `None` when it cannot be a link. */
  private def inspectLink(text: String, start: Int): Option[Either[Unit, (label: String, url: String, next: Int)]] =
    var i = start + 1
    var inBacktick = false
    var closeBracket = -1
    var aborted = false
    while i < text.length && closeBracket < 0 && !aborted do
      val ch = text.charAt(i)
      if ch == '`' then inBacktick = !inBacktick
      else if !inBacktick && ch == '[' then aborted = true
      else if !inBacktick && ch == ']' then closeBracket = i
      if i - start > MaxLinkLabel then aborted = true
      i += 1
    if aborted then None
    else if closeBracket < 0 then Some(Left(()))
    else if closeBracket == start + 1 then None
    else if closeBracket == text.length - 1 then Some(Left(()))
    else if text.charAt(closeBracket + 1) != '(' then None
    else
      var u = closeBracket + 2
      var closeParen = -1
      var parenDepth = 0
      while u < text.length && closeParen < 0 && !aborted do
        val ch = text.charAt(u)
        if ch.isWhitespace then aborted = true
        else if ch == '(' then parenDepth += 1
        else if ch == ')' then
          if parenDepth == 0 then closeParen = u
          else parenDepth -= 1
        if u - closeBracket > MaxLinkUrl then aborted = true
        u += 1
      if aborted then None
      else if closeParen < 0 then Some(Left(()))
      else if closeParen == closeBracket + 2 then None
      else
        val label = text.substring(start + 1, closeBracket)
        val url = text.substring(closeBracket + 2, closeParen)
        Some(Right((label, url, closeParen + 1)))

  /** Index of an incomplete link at the tail of `text` outside inline code, if any. */
  private def incompleteLinkStart(text: String, initialCode: Boolean): Option[Int] =
    var inCode = initialCode
    var i = 0
    while i < text.length do
      val ch = text.charAt(i)
      if ch == '`' then
        inCode = !inCode
        i += 1
      else if !inCode && ch == '[' then
        inspectLink(text, i) match
          case Some(Left(())) => return Some(i)
          case Some(Right((_, _, next))) => i = next
          case None => i += 1
      else i += 1
    None

  private val FenceRe = """^ {0,3}```+\s*([A-Za-z0-9_+-]*).*$""".r
  private val CloseFenceRe = """^ {0,3}```+\s*$""".r
  private val RuleRe = """^ {0,3}(?:-{3,}|\*{3,}|_{3,}) *$""".r
  private val HeadingRe = """^ {0,3}(#{1,6}) +.*$""".r
  private val BulletRe = """^( *)[-*+] .*$""".r
  private val OrderedRe = """^( *)(\d{1,3}\.) .*$""".r
  private val QuoteRe = """^ {0,3}> ?.*$""".r
  /** `| --- | :---: | ---: |`, outer pipes optional. Some pipe must appear
    * (the lookahead): a bare `---` is a horizontal rule, not a one-column
    * delimiter row. */
  private val DelimiterRow = """^(?=[^\n]*\|)\s*\|?(?:\s*:?-+:?\s*\|)*\s*:?-+:?\s*\|?\s*$""".r

  /** Whether `s` (a line so far, without newline) may still turn into a line
    * marker once more characters arrive, in which case it is held back rather
    * than rendered. Fence lines (their language matters) and `|` lines (table
    * rows are laid out together) are always waited for in full. */
  private val MarkerPrefix = """^ {0,3}(?:#{0,6} ?|> ?|`{0,3}|-{0,3}|\*{0,3}|_{0,3})$""".r
  private val ListPrefix = """^ *(?:[-*+] ?|\d{0,3}\.? ?)$""".r
  private val TableRow = """^ {0,3}\|.*$""".r
  private val WholeLine = """^ {0,3}(?:```|\|).*$""".r
  def couldStillBeMarker(s: String): Boolean = (s.length < 16 && MarkerPrefix.matches(s)) ||
    (s.length < 256 && ListPrefix.matches(s)) ||
    RuleRe.matches(s) ||
    WholeLine.matches(s)
