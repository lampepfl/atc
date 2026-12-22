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
  * @param image     when inline images are enabled, the output drawing image `key` with `alt`
  *                  text for a line holding only `![alt](key)`, or `None` to render the line as text
  */
final class MarkdownStream(
  glyphs: MarkdownStream.Glyphs,
  highlight: String => (String, Boolean),
  columns: () => Int = () => Int.MaxValue,
  image: Option[(String, String) => Option[String]] = None,
):
  import MarkdownStream.*
  import Ansi.{sgr, Bold, Cyan, Dim, Italic, Reset, Strike, Underline}

  private val pending = java.lang.StringBuilder()
  private var decided = false
  private val style = InlineStyle()
  private val wrapper = WordWrapper(columns)
  private val tableState = MarkdownTable(glyphs)
  private var inFence = false
  /** Inside a dropped ```markdown wrapper: its bare closing fence must not open a code block. */
  private var droppedFence = false
  private var fenceScala = false
  /** The context the next fenced line is highlighted with (see [[fenceLine]]). */
  private val fenceLines = mutable.ArrayDeque[String]()
  private var restStart = 0
  /** The current line produces no output at all (a dropped fence marker). */
  private var dropLine = false

  /** Render what `chunk` completes; may return "" (waiting for more). */
  def push(chunk: String): String =
    pending.append(chunk)
    val out = java.lang.StringBuilder()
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
          completeLine(takeLine(nl), out)
          progress = true
        else if !couldStillBeMarker(pending) && !couldStillBeImage(pending) then
          val line = pending.toString; pending.setLength(0)
          leaveTable(out) // not a `|` line (those wait): a table in progress ends here
          out.append(startLine(line))
          if !inFence && !dropLine then
            decided = true
            styledText(withhold(line.substring(restStart)), out)
      else if nl >= 0 then
        val line = takeLine(nl)
        styledText(line, out)
        endLine(out)
        progress = true
      else
        val text = pending.toString; pending.setLength(0)
        styledText(withhold(text), out)
    out.toString

  /** Flush whatever is still held (end of the message). */
  def finish(): String =
    val out = java.lang.StringBuilder()
    if pending.length > 0 then
      val text = pending.toString; pending.setLength(0)
      if inFence then
        if !CloseFenceRe.matches(text) then out.append(fenceLine(text))
      else if !decided then completeLine(text, out)
      else
        styledText(text, out)
        endLine(out)
    else if decided then endLine(out)
    leaveTable(out)
    decided = false
    inFence = false
    droppedFence = false
    style.resetLine()
    wrapper.reset()
    out.toString

  // ── lines ─────────────────────────────────────────────────────────

  private def takeLine(nl: Int): String =
    val line = pending.substring(0, nl)
    pending.delete(0, nl + 1)
    decided = false
    line

  /** A whole line (outside a fence) whose start has not been rendered yet:
    * table bookkeeping first, then ordinary line rendering. */
  private def completeLine(line: String, out: java.lang.StringBuilder): Unit =
    if tableState.inTable then
      if isTableRow(line) then tableState.addRow(line)
      else
        out.append(tableState.render(columns(), renderCell))
        renderLine(line, out)
    else
      tableState.takeHead() match
        case Some(head) if isDelimiterRow(line) =>
          tableState.start(head, line)
        case Some(head) =>
          renderLine(head, out)
          completeLine(line, out)
        case None if isTableRow(line) =>
          tableState.holdHead(line)
        case None =>
          renderLine(line, out)

  /** End a table in progress (or release a held `|` line that never became one). */
  private def leaveTable(out: java.lang.StringBuilder): Unit =
    tableState.takeHead().foreach(renderLine(_, out))
    if tableState.inTable then out.append(tableState.render(columns(), renderCell))

  private def renderLine(line: String, out: java.lang.StringBuilder): Unit =
    imageLine(line) match
      case Some(drawn) => out.append(drawn)
      case None =>
        out.append(startLine(line))
        if !inFence && !dropLine then
          styledText(line.substring(restStart), out)
          endLine(out)

  /** The drawn image for a line holding only `![alt](key)`, when images are enabled and `key` resolves. */
  private def imageLine(line: String): Option[String] =
    image.flatMap: resolve =>
      line match
        case ImageLineRe(alt, key) => resolve(alt.nn, key.nn)
        case _ => None

  /** Whether a line start may still become an image line, which must be seen whole. */
  private def couldStillBeImage(s: CharSequence): Boolean =
    image.isDefined && s.length < MaxImageLine && ImagePrefix.matches(s)

  /** Decide the kind of a line and emit its prefix; sets `restStart` to where the text begins. */
  private def startLine(line: String): String =
    restStart = 0
    style.lineKind = LineKind.Normal
    dropLine = false
    style.prevChar = '\n'
    val prefix = linePrefix(line)
    val prefixWidth = Screen.displayWidth(prefix)
    val hang =
      if style.lineKind == LineKind.Quote && prefix.nonEmpty then sgr(Dim) + glyphs.quote + " "
      else " " * prefixWidth
    wrapper.startLine(prefixWidth, hang, Screen.displayWidth(hang))
    prefix

  private def linePrefix(line: String): String =
    line match
      case FenceRe(lang0) =>
        val lang = lang0.nn.toLowerCase(Locale.ROOT)
        restStart = line.length
        // A whole answer wrapped in ```markdown: render its content, drop the fence.
        if lang == "markdown" || lang == "md" then
          droppedFence = true
          dropLine = true
          ""
        else if droppedFence && lang.isEmpty then
          droppedFence = false
          dropLine = true
          ""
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
        while restStart < line.length && line.charAt(restStart) == ' ' do restStart += 1
        hashes.length match
          case 1 =>
            style.lineKind = LineKind.H1
            sgr(Bold, Cyan, Underline)
          case 2 =>
            style.lineKind = LineKind.H2
            sgr(Bold, Cyan)
          case _ =>
            style.lineKind = LineKind.H3
            sgr(Bold)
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
        if restStart < line.length && line.charAt(restStart) == ' ' then restStart += 1
        style.lineKind = LineKind.Quote
        sgr(Dim) + glyphs.quote + " "
      case _ => ""

  /** Close inline styles at the end of a line so mistakes stay local. */
  private def endLine(out: java.lang.StringBuilder): Unit =
    wrapper.endWord(out, style)
    if style.hasStyle then out.append(Reset)
    style.resetLine()
    wrapper.reset()
    out.append('\n')

  /** Inline text, rendered and wrapped (see the class comment). */
  private def styledText(text: String, out: java.lang.StringBuilder): Unit =
    if columns() == Int.MaxValue then appendSpans(text, out)
    else
      val rendered = java.lang.StringBuilder(text.length)
      appendSpans(text, rendered)
      wrapper.flow(rendered.toString, out, style)

  /** Highlight a fenced code line using lines since any open block comment or string
    * (up to [[OpenFenceContext]]), or the last [[FenceContext]] lines otherwise, keeping
    * per-line highlighting cost bounded on long blocks. */
  private def fenceLine(line: String): String =
    val shown =
      if fenceScala then
        fenceLines.append(line)
        val (colored, open) = highlight(fenceLines.mkString("\n"))
        val keep = if open then OpenFenceContext else FenceContext
        while fenceLines.size > keep do fenceLines.removeHead()
        colored
      else line
    glyphs.codeGutter + shown + "\n"

  private def renderCell(text: String, isHeader: Boolean): String =
    style.lineKind = if isHeader then LineKind.H3 else LineKind.Normal
    style.prevChar = '\n'
    val sb = java.lang.StringBuilder(text.length + 16)
    style.appendCurrent(sb)
    appendSpans(text, sb)
    sb.append(Reset)
    style.resetLine()
    sb.toString

  // ── inline ────────────────────────────────────────────────────────

  /** Hold back trailing syntax prefixes that may complete in the next chunk:
    * an incomplete `[label](url)` link, or a trailing odd `*` or `~` outside inline code. */
  private def withhold(text: String): String =
    val (linkStart, endsInCode) = incompleteLinkStart(text, style.code)
    var cut = linkStart.getOrElse(text.length)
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
      pending.insert(0, text, cut, text.length)
      text.substring(0, cut)
    else text

  private def appendSpans(text: String, out: java.lang.StringBuilder): Unit =
    var i = 0
    val n = text.length
    while i < n do
      val c = text.charAt(i)
      if c == '`' then
        style.code = !style.code
        style.appendCurrent(out)
        style.prevChar = c
        i += 1
      else if !style.code && c == '*' && i + 1 < n && text.charAt(i + 1) == '*' then
        style.bold = !style.bold
        style.appendCurrent(out)
        style.prevChar = c
        i += 2
      else if !style.code && c == '~' && i + 1 < n && text.charAt(i + 1) == '~' then
        style.strike = !style.strike
        style.appendCurrent(out)
        style.prevChar = c
        i += 2
      else if !style.code && c == '*' && canToggleItalic(text, i) then
        style.italic = !style.italic
        style.appendCurrent(out)
        style.prevChar = c
        i += 1
      else if !style.code && c == '[' then
        inspectLink(text, i) match
          case Some(Right((label, url, next))) =>
            val savedBold = style.bold
            val savedItalic = style.italic
            val savedStrike = style.strike
            val savedCode = style.code
            style.link = true
            style.prevChar = '\n'
            style.appendCurrent(out)
            appendSpans(label, out)
            style.bold = savedBold
            style.italic = savedItalic
            style.strike = savedStrike
            style.code = savedCode
            style.link = false
            if url.nonEmpty && url != label then
              out.append(Reset).append(sgr(Dim)).append(" (").append(url).append(')')
            style.appendCurrent(out)
            style.prevChar = ')'
            i = next
          case _ =>
            out.append(c)
            style.prevChar = c
            i += 1
      else
        out.append(c)
        style.prevChar = c
        i += 1

  /** Require a non-alphanumeric left boundary and non-space right boundary to open italic so
    * arithmetic like `2 * 3` or `2*3` stays literal. */
  private def canToggleItalic(text: String, i: Int): Boolean =
    if style.italic then !style.prevChar.isWhitespace
    else !style.prevChar.isLetterOrDigit && i + 1 < text.length && !text.charAt(i + 1).isWhitespace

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

  private enum Align:
    case Left, Right, Center

  private enum LineKind:
    case Normal, H1, H2, H3, Quote

  /** Active inline and line-level Markdown style flags with allocation-free SGR rendering. */
  private final class InlineStyle:
    import Ansi.{Bold, Dim, Italic, Reset, Strike, Underline}
    var lineKind: LineKind = LineKind.Normal
    var bold = false
    var italic = false
    var strike = false
    var link = false
    var code = false
    /** Last character processed on the current line, used to guard single-`*` italics. */
    var prevChar: Char = '\n'

    def hasStyle: Boolean = bold || italic || strike || link || code || lineKind != LineKind.Normal

    def resetLine(): Unit =
      bold = false
      italic = false
      strike = false
      link = false
      code = false
      lineKind = LineKind.Normal
      prevChar = '\n'

    /** Append the SGR sequence for the styles in force (reset first: SGR has no portable "bold off"). */
    def appendCurrent(out: java.lang.StringBuilder): Unit =
      out.append(Reset)
      val isDim = lineKind == LineKind.Quote
      val lineBold = lineKind == LineKind.H1 || lineKind == LineKind.H2 || lineKind == LineKind.H3
      val lineCyan = lineKind == LineKind.H1 || lineKind == LineKind.H2
      val lineUnderline = lineKind == LineKind.H1
      var any = false
      inline def emit(c: Int): Unit =
        if !any then
          out.append(Ansi.Esc).append('[')
          any = true
        else out.append(';')
        out.append(c)
      if isDim then emit(Dim)
      if lineBold then emit(Bold)
      if lineCyan then emit(CodeColor)
      if lineUnderline then emit(Underline)
      if bold && !lineBold then emit(Bold)
      if italic then emit(Italic)
      if strike then emit(Strike)
      if link && !lineUnderline then emit(Underline)
      if (code || link) && !lineCyan then emit(CodeColor)
      if any then out.append('m')

  /** Word-boundary wrapper for a single styled line, buffering only the current word. */
  private final class WordWrapper(columns: () => Int):
    /** Terminal cells written on the current line, its prefix included. */
    private var col = 0
    /** What a wrapped row of the current line starts with (spaces or quote bar) and its cell width. */
    private var hang = ""
    private var hangCells = 0
    /** The rendered word being written (with its style sequences), and its width in cells. */
    private val word = java.lang.StringBuilder()
    private var wordCells = 0
    /** Spaces before the held word: written with it, or dropped when it starts a new row. */
    private var spaces = 0

    def startLine(prefixWidth: Int, hangText: String, hangWidth: Int): Unit =
      col = prefixWidth
      hang = hangText
      hangCells = hangWidth

    def reset(): Unit =
      col = 0
      hang = ""
      hangCells = 0
      word.setLength(0)
      wordCells = 0
      spaces = 0

    /** Lay rendered text out in rows of `columns` cells, breaking before a word that does not
      * fit; style sequences take no cells and travel with their word. */
    def flow(rendered: String, out: java.lang.StringBuilder, style: InlineStyle): Unit =
      var i = 0
      val n = rendered.length
      while i < n do
        val styleEnd = Screen.sgrEnd(rendered, i)
        if styleEnd > 0 then
          word.append(rendered, i, styleEnd)
          i = styleEnd
        else
          val cp = rendered.codePointAt(i)
          val size = Character.charCount(cp)
          if cp == ' ' then
            endWord(out, style)
            spaces += 1
          else
            word.append(rendered, i, i + size)
            wordCells += Screen.cellWidth(cp, col + wordCells)
          i += size

    /** Write the held word after its spaces, or start a new row with it when it does not fit on
      * this one. Spaces with no word after them end the line and are dropped. */
    def endWord(out: java.lang.StringBuilder, style: InlineStyle): Unit =
      val hasWord = word.length > 0
      val wrap = wordCells > 0 && col > hangCells && col + spaces + wordCells > columns()
      if wrap then
        if style.hasStyle then out.append(Ansi.Reset)
        out.append('\n').append(hang)
        if style.hasStyle then style.appendCurrent(out)
      else if hasWord then
        var k = 0
        while k < spaces do
          out.append(' ')
          k += 1
      col = (if wrap then hangCells else col + (if hasWord then spaces else 0)) + wordCells
      if hasWord then out.append(word)
      word.setLength(0)
      wordCells = 0
      spaces = 0

  /** Collects and formats Markdown pipe tables, rendering each cell once for width calculation and layout. */
  private final class MarkdownTable(glyphs: Glyphs):
    import Ansi.{sgr, Dim, Reset}
    /** A `|` line held back until the next line tells whether a table starts (a delimiter row). */
    private var head: Option[String] = None
    /** The rows (header, delimiter, body) of the table being collected. */
    private val rows = mutable.ListBuffer[String]()

    def inTable: Boolean = rows.nonEmpty
    def holdHead(line: String): Unit = head = Some(line)
    def takeHead(): Option[String] =
      val h = head
      head = None
      h
    def start(headerLine: String, delimiterLine: String): Unit =
      rows += headerLine
      rows += delimiterLine
    def addRow(line: String): Unit = rows += line

    /** Draw the collected table: bold header, a rule with junctions, cells
      * padded to the column width and aligned as the delimiter row says. */
    def render(columns: Int, renderCell: (String, Boolean) => String): String =
      val parsed = rows.toList.map(cells)
      rows.clear()
      val aligns = parsed(1).map(alignmentOf)
      val (headerRaw, bodyRaw) = (parsed.head, parsed.drop(2))
      val count = (headerRaw :: bodyRaw).map(_.length).max
      val emptyHeader = renderCell("", true)
      val emptyCell = renderCell("", false)
      val renderedHeader = headerRaw.map(renderCell(_, true)).toVector
      val renderedBody = bodyRaw.map(_.map(renderCell(_, false)).toVector)
      val natural = (0 until count).map: c =>
        val headW = Screen.displayWidth(renderedHeader.lift(c).getOrElse(emptyHeader))
        renderedBody.foldLeft(headW)((maxW, r) => maxW.max(Screen.displayWidth(r.lift(c).getOrElse(emptyCell))))
      val available = columns.max(10) - (count - 1) * 3
      val minimum = natural.map(_.min(12))
      val cramped = natural.sum > available && count >= 3 && available / count < 24
      if renderedBody.nonEmpty && (minimum.sum > available || cramped) then
        renderRecords(renderedHeader, renderedBody, emptyHeader, emptyCell, columns)
      else
        renderGrid(renderedHeader, renderedBody, emptyHeader, emptyCell, aligns, count, natural, minimum, available)

    private def renderRecords(
      header: Vector[String],
      body: List[Vector[String]],
      emptyHeader: String,
      emptyCell: String,
      columns: Int,
    ): String =
      body.map: row =>
        val fields = header.toList.zipAll(row.toList, emptyHeader, emptyCell)
        TextLayout.fields(fields, columns).mkString("\n") + "\n"
      .mkString("\n")

    private def renderGrid(
      header: Vector[String],
      body: List[Vector[String]],
      emptyHeader: String,
      emptyCell: String,
      aligns: List[Align],
      count: Int,
      natural: IndexedSeq[Int],
      minimum: IndexedSeq[Int],
      available: Int,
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
      def draw(row: Vector[String], empty: String): String =
        val wrapped = (0 until count).map: c =>
          TextLayout.wrap(row.lift(c).getOrElse(empty), widths(c))
        (0 until wrapped.map(_.size).max).map { line =>
          (0 until count).map { c =>
            val text = wrapped(c).lift(line).getOrElse("")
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
      draw(header, emptyHeader) + rule + body.map(draw(_, emptyCell)).mkString

  private def isTableRow(line: String): Boolean = TableRow.matches(line)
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

  /** Single-pass scan returning `(incompleteLinkStart, endsInCode)` over `text`. */
  private def incompleteLinkStart(text: String, initialCode: Boolean): (Option[Int], Boolean) =
    var inCode = initialCode
    var i = 0
    val n = text.length
    while i < n do
      val ch = text.charAt(i)
      if ch == '`' then
        inCode = !inCode
        i += 1
      else if !inCode && ch == '[' then
        inspectLink(text, i) match
          case Some(Left(())) => return (Some(i), inCode)
          case Some(Right((_, _, next))) => i = next
          case None => i += 1
      else i += 1
    (None, inCode)

  private val FenceRe = """^ {0,3}```+\s*([A-Za-z0-9_+-]*).*$""".r
  private val CloseFenceRe = """^ {0,3}```+\s*$""".r
  private val RuleRe = """^ {0,3}(?:-{3,}|\*{3,}|_{3,}) *$""".r
  private val HeadingRe = """^ {0,3}(#{1,6}) +.*$""".r
  private val BulletRe = """^( *)[-*+] .*$""".r
  private val OrderedRe = """^( *)(\d{1,3}\.) .*$""".r
  private val QuoteRe = """^ {0,3}> ?.*$""".r
  /** A line holding nothing but `![alt](key)`. */
  private val ImageLineRe = """^ {0,3}!\[([^\]\n]*)\]\(([^()\s]+)\)\s*$""".r
  /** A line start that may still complete into an [[ImageLineRe]] line. */
  private val ImagePrefix = """^ {0,3}!(?:\[[^\]\n]*(?:\](?:\([^()\s]*(?:\)\s*)?)?)?)?$""".r
  private val MaxImageLine = 512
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

  def couldStillBeMarker(s: CharSequence): Boolean =
    val len = s.length
    var k = 0
    while k < len && s.charAt(k) == ' ' do k += 1
    if k == len then len < 256
    else
      val c = s.charAt(k)
      val maybeMarker =
        c == '#' || c == '>' || c == '`' || c == '-' || c == '*' || c == '_' ||
          c == '+' || c == '.' || c == '|' ||
          (c >= '0' && c <= '9')
      if !maybeMarker then false
      else
        (len < 16 && k <= 3 && MarkerPrefix.matches(s)) ||
        (len < 256 && ListPrefix.matches(s)) ||
        (k <= 3 && RuleRe.matches(s)) ||
        (k <= 3 && WholeLine.matches(s))
