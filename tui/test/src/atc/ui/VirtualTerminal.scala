package atc.ui

import atc.concurrent.Locks.withLock

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}
import java.util.concurrent.locks.ReentrantLock
import scala.collection.mutable

/** Pure 2D VT100/ANSI screen emulator compiled for both JVM and Scala Native.
  *
  * Tracks a character grid, scrollback, cursor, DECSC/DECRC (`ESC 7`/`8`), DECSTBM scroll
  * regions (`ESC[t;br` / `ESC[r`), index/reverse-index (`ESC D`/`M`), cursor motion, line/screen
  * erases (`EL`/`ED`), DEC private modes (cursor visibility, synchronized output `?2026`,
  * bracketed paste `?2004`, focus reporting `?1004`), OSC titles/status/notifications, wide CJK
  * characters, and configurable horizontal-resize reflow. */
final class ScreenEmulator(initialCols: Int = 80, initialRows: Int = 24, val reflows: Boolean = true):
  import ScreenEmulator.*

  private val lock = ReentrantLock()
  private var _cols = initialCols.max(1)
  private var _rows = initialRows.max(1)
  private var grid: Array[Row] = Array.fill(_rows)(Row.empty(_cols))
  private val _scrollback = mutable.ArrayBuffer.empty[Row]
  private var curRow = 0
  private var curCol = 0
  private var wrapPending = false
  private var savedRow = 0
  private var savedCol = 0
  private var savedWrap = false
  private var scrollTop = 0
  private var scrollBottom = _rows - 1

  private var _cursorVisible = true
  private var _bracketedPaste = false
  private var _focusReporting = false
  private var syncDepth = 0
  private var _syncCount = 0
  private var _syncUnbalanced = false
  private var _bellCount = 0
  private val _titles = mutable.ArrayBuffer.empty[String]
  private val _programStatuses = mutable.ArrayBuffer.empty[String]
  private val _notifications = mutable.ArrayBuffer.empty[String]
  private val _raw = java.lang.StringBuilder()

  private enum ParseState:
    case Ground, Escape, Csi, Osc, OscEsc
  private var parseState = ParseState.Ground
  private val seqBuf = java.lang.StringBuilder()

  def cols: Int = lock.withLock(_cols)
  def rows: Int = lock.withLock(_rows)
  /** Current 0-indexed `(row, col)` cursor position. */
  def cursor: (Int, Int) = lock.withLock((curRow, curCol))
  /** Current 1-indexed `(top, bottom)` scroll region. */
  def scrollRegion: (Int, Int) = lock.withLock((scrollTop + 1, scrollBottom + 1))
  def cursorVisible: Boolean = lock.withLock(_cursorVisible)
  def bracketedPaste: Boolean = lock.withLock(_bracketedPaste)
  def focusReporting: Boolean = lock.withLock(_focusReporting)
  def syncCount: Int = lock.withLock(_syncCount)
  def syncBalanced: Boolean = lock.withLock(syncDepth == 0 && !_syncUnbalanced)
  def bellCount: Int = lock.withLock(_bellCount)
  def titles: List[String] = lock.withLock(_titles.toList)
  def programStatuses: List[String] = lock.withLock(_programStatuses.toList)
  def notifications: List[String] = lock.withLock(_notifications.toList)
  def rawOutput: String = lock.withLock(_raw.toString)
  def clearRaw(): Unit = lock.withLock(_raw.setLength(0))

  /** Reset screen contents, scrollback, cursor, and raw output log while preserving dimensions. */
  def reset(): Unit = lock.withLock:
    grid = Array.fill(_rows)(Row.empty(_cols))
    _scrollback.clear()
    curRow = 0
    curCol = 0
    wrapPending = false
    savedRow = 0
    savedCol = 0
    savedWrap = false
    scrollTop = 0
    scrollBottom = _rows - 1
    parseState = ParseState.Ground
    seqBuf.setLength(0)
    _raw.setLength(0)

  /** Visible rows `0 until rows`, right-trimmed of unwritten/trailing blank cells. */
  def screenRows: List[String] = lock.withLock(grid.iterator.map(_.text).toList)
  def row(index: Int): String = lock.withLock(grid(index).text)
  def bottomRow: String = lock.withLock(grid(_rows - 1).text)
  def scrollbackRows: List[String] = lock.withLock(_scrollback.iterator.map(_.text).toList)
  /** Scrollback followed by visible rows up to the last non-empty row. */
  def allLines: List[String] = lock.withLock:
    val visible = grid.iterator.map(_.text).toList.reverse.dropWhile(_.isEmpty).reverse
    _scrollback.iterator.map(_.text).toList ++ visible
  /** Visible screen joined with newlines, useful for failure diagnostics. */
  def renderScreen: String = screenRows.zipWithIndex.map((line, i) => f"$i%2d|$line").mkString("\n")

  /** Feed UTF-8 terminal output into the emulator (may split escape sequences across chunks). */
  def feed(text: String): Unit = lock.withLock:
    val _ = _raw.append(text)
    var i = 0
    while i < text.length do
      val cp = text.codePointAt(i)
      i += Character.charCount(cp)
      process(cp)

  /** Resize the terminal viewport to `newCols x newRows`, reflowing wrapped lines when `reflows` is true. */
  def resize(newCols: Int, newRows: Int): Unit = lock.withLock:
    val targetCols = newCols.max(1)
    val targetRows = newRows.max(1)
    val wasFullScroll = scrollTop == 0 && scrollBottom == _rows - 1
    if reflows && targetCols != _cols then reflowTo(targetCols, targetRows)
    else clipTo(targetCols, targetRows)
    _cols = targetCols
    _rows = targetRows
    if wasFullScroll || scrollBottom >= _rows || scrollTop >= scrollBottom then
      scrollTop = 0
      scrollBottom = _rows - 1
    savedRow = savedRow.max(0).min(_rows - 1)
    savedCol = savedCol.max(0).min(_cols - 1)
    wrapPending = false

  private def clipTo(targetCols: Int, targetRows: Int): Unit =
    val resizedGrid = grid.map(_.resized(targetCols))
    if targetRows < _rows then
      val drop = (curRow - targetRows + 1).max(0)
      var i = 0
      while i < drop do
        _scrollback += resizedGrid(i)
        i += 1
      grid = resizedGrid.slice(drop, drop + targetRows)
      curRow = (curRow - drop).max(0).min(targetRows - 1)
    else if targetRows > _rows then
      val pull = (targetRows - _rows).min(_scrollback.size)
      val pulled =
        if pull > 0 then
          val start = _scrollback.size - pull
          val slice = _scrollback.slice(start, _scrollback.size).map(_.resized(targetCols)).toArray
          _scrollback.remove(start, pull)
          slice
        else Array.empty[Row]
      val extra = Array.fill(targetRows - _rows - pull)(Row.empty(targetCols))
      grid = pulled ++ resizedGrid ++ extra
      curRow = (curRow + pull).min(targetRows - 1)
    else grid = resizedGrid
    curCol = curCol.max(0).min(targetCols - 1)

  private def reflowTo(targetCols: Int, targetRows: Int): Unit =
    val all = (_scrollback.iterator ++ grid.iterator).toVector
    val absCursorRow = _scrollback.size + curRow
    // Trim trailing completely empty rows below the cursor so blank screen space does not inflate scrollback.
    var lastUsed = absCursorRow
    var idx = all.size - 1
    while idx > lastUsed do
      if all(idx).usedLength > 0 then lastUsed = idx
      idx -= 1
    val active = all.take(lastUsed + 1)

    // Group soft-wrapped physical rows back into logical lines, tracking the cursor and scrollback boundary.
    val oldScrollbackCount = _scrollback.size
    val newRows = mutable.ArrayBuffer.empty[Row]
    var scrollbackNewCount = 0
    var newCursorAbsRow = 0
    var newCursorCol = 0
    var r = 0
    while r < active.size do
      if r == oldScrollbackCount then scrollbackNewCount = newRows.size
      val logical = mutable.ArrayBuffer.empty[Int]
      var cursorOffset = -1
      var continuing = true
      while continuing && r < active.size do
        val row = active(r)
        val limit = if row.wrapped then row.cells.length else row.usedLength
        if r == absCursorRow then
          // Map physical cursor column into the logical code-point sequence.
          var c = 0
          var offsetInRow = 0
          while c < curCol.min(row.cells.length) do
            val cell = row.cells(c)
            if cell != Continuation then offsetInRow += 1
            c += 1
          cursorOffset = logical.size + offsetInRow
        var c = 0
        while c < limit do
          val cell = row.cells(c)
          if cell != Continuation then logical += (if cell == Empty then ' '.toInt else cell)
          c += 1
        // Drop trailing spaces on the final physical row of a logical line only past any cursor position.
        continuing = row.wrapped
        r += 1

      // Wrap the logical line into `targetCols`-wide physical rows.
      var cur = Row.empty(targetCols)
      var col = 0
      var pos = 0
      if cursorOffset == 0 && logical.isEmpty then
        newCursorAbsRow = newRows.size
        newCursorCol = 0
      while pos < logical.size do
        if pos == cursorOffset then
          newCursorAbsRow = newRows.size
          newCursorCol = col
        val cp = logical(pos)
        val w = CharWidth.of(cp).max(1)
        if col > 0 && col + w > targetCols then
          cur.wrapped = true
          newRows += cur
          cur = Row.empty(targetCols)
          col = 0
        if pos == cursorOffset && col == 0 && newCursorAbsRow < newRows.size then
          newCursorAbsRow = newRows.size
          newCursorCol = 0
        placeCodePoint(cur, col, cp, w, targetCols)
        col += w
        pos += 1
      if cursorOffset >= logical.size then
        newCursorAbsRow = newRows.size
        newCursorCol = col.min(targetCols - 1)
      newRows += cur

    // Split reflowed lines into scrollback + visible viewport, keeping the cursor on screen
    // without letting blank rows above a bottom footer scroll visible content off the top.
    val minVisibleStart = (newCursorAbsRow - targetRows + 1).max(0)
    val growPull = (targetRows - _rows).max(0)
    val visibleStart = (scrollbackNewCount - growPull).max(0).max(minVisibleStart).min(newRows.size)
    _scrollback.clear()
    var i = 0
    while i < visibleStart do
      _scrollback += newRows(i)
      i += 1
    val visible = Array.fill(targetRows)(Row.empty(targetCols))
    var v = 0
    while v < targetRows && visibleStart + v < newRows.size do
      visible(v) = newRows(visibleStart + v)
      v += 1
    grid = visible
    curRow = (newCursorAbsRow - visibleStart).max(0).min(targetRows - 1)
    curCol = newCursorCol.max(0).min(targetCols - 1)

  private def process(cp: Int): Unit = parseState match
    case ParseState.Ground =>
      cp match
        case 0x1b => parseState = ParseState.Escape
        case '\r' =>
          curCol = 0
          wrapPending = false
        case '\n' =>
          // Match standard Unix PTY `ONLCR` output processing used by ATC's terminal output.
          curCol = 0
          wrapPending = false
          lineFeed()
        case '\b' =>
          curCol = (curCol - 1).max(0)
          wrapPending = false
        case '\t' =>
          wrapPending = false
          curCol = (((curCol / 8) + 1) * 8).min(_cols - 1)
        case 0x07 => _bellCount += 1
        case c if c >= 32 => putPrintable(c)
        case _ => ()

    case ParseState.Escape =>
      cp match
        case '[' =>
          seqBuf.setLength(0)
          parseState = ParseState.Csi
        case ']' =>
          seqBuf.setLength(0)
          parseState = ParseState.Osc
        case '7' =>
          savedRow = curRow
          savedCol = curCol
          savedWrap = wrapPending
          parseState = ParseState.Ground
        case '8' =>
          curRow = savedRow.max(0).min(_rows - 1)
          curCol = savedCol.max(0).min(_cols - 1)
          wrapPending = savedWrap
          parseState = ParseState.Ground
        case 'D' =>
          wrapPending = false
          lineFeed()
          parseState = ParseState.Ground
        case 'M' =>
          wrapPending = false
          reverseIndex()
          parseState = ParseState.Ground
        case _ =>
          parseState = ParseState.Ground

    case ParseState.Csi =>
      if cp >= 0x40 && cp <= 0x7e then
        handleCsi(seqBuf.toString, cp.toChar)
        parseState = ParseState.Ground
      else if cp >= 0x20 && cp <= 0x3f then
        val _ = seqBuf.append(cp.toChar)
      else parseState = ParseState.Ground

    case ParseState.Osc =>
      if cp == 0x07 then
        handleOsc(seqBuf.toString)
        parseState = ParseState.Ground
      else if cp == 0x1b then parseState = ParseState.OscEsc
      else
        val _ = seqBuf.appendCodePoint(cp)

    case ParseState.OscEsc =>
      if cp == '\\' then
        handleOsc(seqBuf.toString)
        parseState = ParseState.Ground
      else
        parseState = ParseState.Escape
        process(cp)

  private def putPrintable(cp: Int): Unit =
    val w = CharWidth.of(cp)
    if w <= 0 then ()
    else
      if wrapPending || (w == 2 && curCol == _cols - 1 && _cols >= 2) then
        grid(curRow).wrapped = true
        curCol = 0
        wrapPending = false
        lineFeed()
      placeCodePoint(grid(curRow), curCol, cp, w, _cols)
      if curCol + w >= _cols then
        curCol = _cols - 1
        wrapPending = true
      else curCol += w

  private def lineFeed(): Unit =
    if curRow == scrollBottom then scrollUp(scrollTop, scrollBottom)
    else if curRow < _rows - 1 then curRow += 1

  private def reverseIndex(): Unit =
    if curRow == scrollTop then scrollDown(scrollTop, scrollBottom)
    else if curRow > 0 then curRow -= 1

  private def scrollUp(top: Int, bottom: Int): Unit =
    if top == 0 then _scrollback += grid(0)
    var r = top
    while r < bottom do
      grid(r) = grid(r + 1)
      r += 1
    grid(bottom) = Row.empty(_cols)

  private def scrollDown(top: Int, bottom: Int): Unit =
    var r = bottom
    while r > top do
      grid(r) = grid(r - 1)
      r -= 1
    grid(top) = Row.empty(_cols)

  private def handleCsi(rawParams: String, finalChar: Char): Unit =
    val isPrivate = rawParams.startsWith("?")
    val paramStr = if isPrivate then rawParams.drop(1) else rawParams
    val params =
      if paramStr.isEmpty then Array.emptyIntArray
      else paramStr.split(";", -1).map(s => s.toIntOption.getOrElse(0))
    def param(idx: Int, default: Int): Int =
      if idx < params.length && params(idx) > 0 then params(idx) else default
    def paramZero(idx: Int): Int =
      if idx < params.length then params(idx) else 0

    if isPrivate then
      finalChar match
        case 'h' => params.foreach(setPrivateMode(_, enabled = true))
        case 'l' => params.foreach(setPrivateMode(_, enabled = false))
        case _ => ()
    else
      finalChar match
        case 'A' =>
          val minRow = if curRow >= scrollTop then scrollTop else 0
          curRow = (curRow - param(0, 1)).max(minRow)
          wrapPending = false
        case 'B' =>
          val maxRow = if curRow <= scrollBottom then scrollBottom else _rows - 1
          curRow = (curRow + param(0, 1)).min(maxRow)
          wrapPending = false
        case 'C' =>
          curCol = (curCol + param(0, 1)).min(_cols - 1)
          wrapPending = false
        case 'D' =>
          curCol = (curCol - param(0, 1)).max(0)
          wrapPending = false
        case 'G' =>
          curCol = (param(0, 1) - 1).max(0).min(_cols - 1)
          wrapPending = false
        case 'H' | 'f' =>
          curRow = (param(0, 1) - 1).max(0).min(_rows - 1)
          curCol = (param(1, 1) - 1).max(0).min(_cols - 1)
          wrapPending = false
        case 'K' =>
          wrapPending = false
          paramZero(0) match
            case 0 => grid(curRow).clearRange(curCol, _cols)
            case 1 => grid(curRow).clearRange(0, curCol + 1)
            case 2 => grid(curRow).clearAll()
            case _ => ()
        case 'J' =>
          wrapPending = false
          paramZero(0) match
            case 0 =>
              grid(curRow).clearRange(curCol, _cols)
              for r <- (curRow + 1) until _rows do grid(r).clearAll()
            case 1 =>
              for r <- 0 until curRow do grid(r).clearAll()
              grid(curRow).clearRange(0, curCol + 1)
            case 2 =>
              for r <- 0 until _rows do grid(r).clearAll()
            case 3 =>
              _scrollback.clear()
            case _ => ()
        case 'r' =>
          val top = (param(0, 1) - 1).max(0).min(_rows - 1)
          val bottom = (param(1, _rows) - 1).max(0).min(_rows - 1)
          if top < bottom then
            scrollTop = top
            scrollBottom = bottom
          else
            scrollTop = 0
            scrollBottom = _rows - 1
          curRow = 0
          curCol = 0
          wrapPending = false
        case 's' =>
          savedRow = curRow
          savedCol = curCol
          savedWrap = wrapPending
        case 'u' =>
          curRow = savedRow.max(0).min(_rows - 1)
          curCol = savedCol.max(0).min(_cols - 1)
          wrapPending = savedWrap
        case 'm' => () // SGR styling ignored in plain character grid (kept in rawOutput)
        case _ => ()

  private def setPrivateMode(mode: Int, enabled: Boolean): Unit = mode match
    case 25 => _cursorVisible = enabled
    case 2004 => _bracketedPaste = enabled
    case 1004 => _focusReporting = enabled
    case 2026 =>
      if enabled then
        syncDepth += 1
        _syncCount += 1
      else
        syncDepth -= 1
        if syncDepth < 0 then _syncUnbalanced = true
    case _ => ()

  private def handleOsc(payload: String): Unit =
    val semi = payload.indexOf(';')
    if semi > 0 then
      val code = payload.substring(0, semi)
      val body = payload.substring(semi + 1)
      code match
        case "0" | "2" => _titles += body
        case "7501" => _programStatuses += body
        case "9" | "99" | "777" => _notifications += body
        case _ => ()

object ScreenEmulator:
  private val Empty = 0
  private val Continuation = -1

  private final class Row(val cells: Array[Int], var wrapped: Boolean = false):
    def clearAll(): Unit =
      java.util.Arrays.fill(cells, Empty)
      wrapped = false

    def clearRange(from: Int, until: Int): Unit =
      val lo = from.max(0).min(cells.length)
      val hi = until.max(lo).min(cells.length)
      if lo > 0 && lo < cells.length && cells(lo) == Continuation then cells(lo - 1) = Empty
      var i = lo
      while i < hi do
        cells(i) = Empty
        i += 1
      if hi < cells.length && cells(hi) == Continuation then cells(hi) = Empty
      if hi >= cells.length then wrapped = false

    def usedLength: Int =
      var end = cells.length
      while end > 0 && (cells(end - 1) == Empty || cells(end - 1) == ' '.toInt) do end -= 1
      end

    def text: String =
      val end = usedLength
      val sb = java.lang.StringBuilder(end)
      var i = 0
      while i < end do
        val cell = cells(i)
        if cell == Empty then sb.append(' ')
        else if cell > 0 then sb.appendCodePoint(cell)
        i += 1
      sb.toString

    def resized(newCols: Int): Row =
      val next = Array.fill(newCols)(Empty)
      val copy = cells.length.min(newCols)
      System.arraycopy(cells, 0, next, 0, copy)
      if newCols > 0 && next(newCols - 1) > 0 && CharWidth.of(next(newCols - 1)) == 2 then
        next(newCols - 1) = Empty
      Row(next, wrapped = false)

  private object Row:
    def empty(cols: Int): Row = Row(Array.fill(cols)(Empty))

  private def placeCodePoint(row: Row, col: Int, cp: Int, width: Int, cols: Int): Unit =
    if col >= 0 && col < cols then
      if row.cells(col) == Continuation && col > 0 then row.cells(col - 1) = Empty
      if col + 1 < cols && row.cells(col + 1) == Continuation then row.cells(col + 1) = Empty
      row.cells(col) = cp
      if width == 2 && col + 1 < cols then
        if col + 2 < cols && row.cells(col + 2) == Continuation then row.cells(col + 2) = Empty
        row.cells(col + 1) = Continuation

/** A [[Terminal]] backed by a real 2D [[ScreenEmulator]] for cross-platform (JVM & Native)
  * TUI rendering, resize, footer, prompt, menu, and Ctrl-Z suspend/resume tests. */
final class VirtualTerminal(
  width: Int = 80,
  height: Int = 24,
  val plain: Boolean = false,
  override val hasScrollRegion: Boolean = true,
  reflows: Boolean = true,
  suspendable: Boolean = false,
  onSuspend: () => Unit = () => (),
) extends ByteTerminal, AutoCloseable:
  val emulator: ScreenEmulator = ScreenEmulator(width, height, reflows)
  override def reflowsOnResize: Boolean = !plain && reflows
  override val unicode: Boolean = true
  override protected def canSuspend: Boolean = suspendable
  override protected def suspend(): Boolean =
    if suspendable then
      onSuspend()
      true
    else false

  private val keys = LinkedBlockingQueue[Int]()
  @volatile private var ended = false
  @volatile var closed: Boolean = false
  private var pushedReadLineByte = -1

  def cols: Int = emulator.cols
  def rows: Int = emulator.rows
  def size: (Int, Int) = (emulator.cols, emulator.rows)

  /** Resize the virtual terminal viewport (and reflow/clip existing screen content).
    * When a reader loop is active, `Terminal.noticeResize()` invokes `onResize()` automatically. */
  def resize(newWidth: Int, newHeight: Int): Unit = emulator.resize(newWidth, newHeight)

  def send(text: String): Unit = sendBytes(text.getBytes(UTF_8))
  def sendBytes(bytes: Array[Byte]): Unit = bytes.foreach(b => keys.put(b & 0xff))
  def end(): Unit = keys.put(Terminal.Eof)

  protected def nextByte(timeoutMillis: Long): Int =
    if pushedReadLineByte >= 0 then
      val b = pushedReadLineByte
      pushedReadLineByte = -1
      b
    else if ended then Terminal.Eof
    else
      val key = Option(keys.poll(timeoutMillis, TimeUnit.MILLISECONDS)).fold(Terminal.Expired)(identity)
      if key == Terminal.Eof then ended = true
      key

  override def readLine(): Option[String] =
    val buf = ByteArrayOutputStream()
    var last = 0
    var reading = true
    while reading do
      val b = nextByte(5000L)
      if b < 0 || b == '\r' || b == '\n' then
        last = b
        reading = false
      else buf.write(b)
    if last == '\r' then
      val after = nextByte(50L)
      if after >= 0 && after != '\n' then pushedReadLineByte = after
    if buf.size == 0 && last < 0 then None
    else Some(String(buf.toByteArray, UTF_8))

  def write(text: String): Unit = emulator.feed(text)
  def flush(): Unit = ()
  def close(): Unit =
    closed = true
    end()

  // Convenience views delegating to the emulator.
  def screenRows: List[String] = emulator.screenRows
  def row(index: Int): String = emulator.row(index)
  def bottomRow: String = emulator.bottomRow
  def scrollbackRows: List[String] = emulator.scrollbackRows
  def allLines: List[String] = emulator.allLines
  def cursor: (Int, Int) = emulator.cursor
  def scrollRegion: (Int, Int) = emulator.scrollRegion
  def rawOutput: String = emulator.rawOutput
  def reset(): Unit = emulator.reset()
  def renderScreen: String = emulator.renderScreen

object VirtualTerminal:
  /** A virtual terminal pre-loaded with `input` followed by EOF. */
  def apply(
    width: Int = 80,
    height: Int = 24,
    input: String = "",
    plain: Boolean = false,
    reflows: Boolean = true,
  ): VirtualTerminal =
    val term = open(width, height, plain = plain, reflows = reflows)
    term.send(input)
    term.end()
    term

  /** An open virtual terminal whose user types and resizes asynchronously. */
  def open(
    width: Int = 80,
    height: Int = 24,
    plain: Boolean = false,
    hasScrollRegion: Boolean = true,
    reflows: Boolean = true,
    suspendable: Boolean = false,
    onSuspend: () => Unit = () => (),
  ): VirtualTerminal =
    new VirtualTerminal(width, height, plain, hasScrollRegion, reflows, suspendable, onSuspend)

  /** A screen backed by a [[VirtualTerminal]]. */
  def screen(
    width: Int = 80,
    height: Int = 24,
    glyphs: Glyphs = Glyphs.unicode,
    reflows: Boolean = true,
  ): (VirtualTerminal, Screen) =
    val term = open(width, height, reflows = reflows)
    (term, Screen(term, glyphs))
