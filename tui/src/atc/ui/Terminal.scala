package atc.ui

import atc.Debug
import atc.concurrent.Locks.withLock

import java.io.{BufferedReader, InputStream, InputStreamReader, IOException, OutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}
import java.util.concurrent.atomic.AtomicReference
import java.util.concurrent.locks.ReentrantLock

/** Abstraction over the underlying terminal: decoded key input and text/escape output.
  * An interactive terminal stays in raw mode while open, reporting bracketed pastes and
  * (where supported) focus changes so Ctrl-C and Ctrl-Z arrive as keys without driver echo.
  *
  * Only one thread reads at a time; writes are serialized by [[Screen]]'s lock. */
abstract class Terminal:
  /** Non-interactive terminal (piped, `-p`, or `TERM=dumb`): line-based input, no color or cursor control. */
  def plain: Boolean
  /** Whether the terminal supports Unicode glyphs. */
  def unicode: Boolean
  /** Whether the terminal reports focus changes (`ESC[I` / `ESC[O`). */
  def reportsFocus: Boolean = false
  /** Whether the terminal reflows (wraps) existing lines when narrowed. */
  def reflowsOnResize: Boolean = !plain
  /** Whether the terminal supports scroll regions for pinning the footer. */
  def hasScrollRegion: Boolean = !plain
  /** Columns and rows, or `(0, 0)` when unknown. */
  def size: (Int, Int)

  def write(text: String): Unit
  def flush(): Unit

  /** Read the next Unicode code point, waiting up to `timeoutMillis`. Returns [[Terminal.Expired]]
    * on timeout or [[Terminal.Eof]] at end of input. */
  protected def poll(timeoutMillis: Long): Int

  /** Read one line from a [[plain]] terminal, or `None` at EOF. */
  def readLine(): Option[String] = None

  /** Read one line from a [[plain]] terminal, returning `None` at EOF or once `stop()` holds. */
  def readLine(stop: () => Boolean): Option[String] =
    if stop() then None else readLine()

  /** Invoked on the reader thread when the terminal size changes. */
  @volatile var onResize: () => Unit = () => ()
  /** Invoked just before suspending via Ctrl-Z (e.g. to clear scroll regions before returning to the shell). */
  @volatile var onBeforeSuspend: () => Unit = () => ()
  /** Invoked after resuming from Ctrl-Z to redraw the terminal UI. */
  @volatile var onResume: () => Unit = () => ()
  @volatile private var lastSize = (0, 0)

  /** Seed the baseline size when the caller first measures the terminal so resizes occurring
    * before the first [[read]] still invoke [[onResize]]. */
  private[ui] def recordSize(current: (Int, Int)): Unit =
    if lastSize == (0, 0) && current != (0, 0) then lastSize = current

  private def noticeResize(): Unit =
    val now = size
    if now != (0, 0) && now != lastSize then
      val first = lastSize == (0, 0)
      lastSize = now
      if !first then onResize()

  private val givenBack = AtomicReference(List.empty[Int])
  /** Push `keys` back so subsequent [[read]] calls return them before reading new input. */
  final def unread(keys: List[Int]): Unit = if keys.nonEmpty then
    val _ = givenBack.updateAndGet(keys ::: _)

  /** Read a code point, [[Terminal.Expired]] after `timeoutMillis`, or [[Terminal.Eof]].
    * Ctrl-Z suspends the job on terminals that support it instead of returning as a key. */
  final def read(timeoutMillis: Long): Int =
    noticeResize()
    val again = givenBack.getAndUpdate(_.drop(1))
    if again.nonEmpty then again.head
    else
      val key = poll(timeoutMillis)
      if key == Terminal.CtrlZ && canSuspend then
        onBeforeSuspend()
        if suspend() then onResume()
        Terminal.Expired
      else key

  /** Whether this terminal supports POSIX job suspension on Ctrl-Z. */
  protected def canSuspend: Boolean = false

  /** Hand the terminal back to the shell until resumed (`fg`); returns false if unsupported. */
  protected def suspend(): Boolean = false

  def close(): Unit

object Terminal:
  val Eof: Int = -1
  val Expired: Int = -2
  private val CtrlZ = 26

  /** Terminal reporting modes enabled while an interactive terminal is open, and their cleanup. */
  private[ui] def reportsOn(focus: Boolean): String = Ansi.PasteOn + (if focus then Ansi.FocusOn else "")
  private[ui] def reportsOff(focus: Boolean): String =
    s"${Ansi.Esc}7${Ansi.Esc}[r${Ansi.Esc}8" + (if focus then Ansi.FocusOff else "") + Ansi.PasteOff + Ansi.ShowCursor

  /** Whether terminals of type `term` support focus reporting. */
  private[ui] def reportsFocus(term: String): Boolean = term.startsWith("xterm")

  /** Whether a terminal of type `term` reflows existing lines on horizontal narrow.
    * Modern emulators and `tmux` reflow; classic `screen`, `linux` console, and `vt*` clip. */
  private[ui] def reflowsOnResize(term: String, inTmux: Boolean): Boolean =
    val lower = atc.Letters.lowerCase(term)
    !isDumb(lower) &&
    !lower.startsWith("linux") &&
    !lower.startsWith("vt") &&
    (!lower.startsWith("screen") || inTmux)

  /** Whether `term` indicates a dumb/non-interactive terminal unsuitable for menus. */
  private[ui] def isDumb(term: String): Boolean = term.isEmpty || term.startsWith("dumb")

/** Line-oriented non-interactive terminal (piped stdin/stdout, `-p`, or `TERM=dumb`).
  * When `echo` is true, each read line is echoed back so piped input remains visible in logs. */
final class PlainTerminal(in: InputStream, out: OutputStream, val unicode: Boolean = true, echo: Boolean = true)
    extends Terminal:
  private lazy val reader = BufferedReader(InputStreamReader(in, UTF_8))
  private val output = Utf8Output(out)
  private val linesLock = ReentrantLock()
  private var lineQueue: Option[LinkedBlockingQueue[Option[String]]] = None

  private def ensureLineQueue(): LinkedBlockingQueue[Option[String]] = linesLock.withLock:
    lineQueue.getOrElse:
      val q = LinkedBlockingQueue[Option[String]]()
      lineQueue = Some(q)
      val _ = Background.start("atc-plain-input"):
        try
          var more = true
          while more do
            val next = Option(reader.readLine())
            q.put(next)
            if next.isEmpty then more = false
        catch case _: IOException => q.put(None)
      q

  def plain: Boolean = true
  def size: (Int, Int) = (0, 0)
  def write(text: String): Unit = output.write(text)
  def flush(): Unit = output.flush()
  override def readLine(): Option[String] =
    val line = linesLock.withLock(lineQueue) match
      case Some(q) => q.take().nn
      case None => Option(reader.readLine())
    if echo then
      write(line.getOrElse("") + "\n")
      flush()
    line
  override def readLine(stop: () => Boolean): Option[String] =
    val q = ensureLineQueue()
    var result: Option[Option[String]] = None
    while result.isEmpty && !stop() do
      val next = q.poll(100L, TimeUnit.MILLISECONDS)
      if next != null then result = Some(next)
    result match
      case Some(Some(line)) =>
        if echo then
          write(line + "\n")
          flush()
        Some(line)
      case Some(None) =>
        if echo then
          write("\n")
          flush()
        None
      case None => None
  protected def poll(timeoutMillis: Long): Int = Terminal.Eof
  def close(): Unit = output.flush()

/** Buffered UTF-8 text writer over a raw byte stream, independent of the platform default encoding. */
final class Utf8Output(out: OutputStream):
  private val pending = java.lang.StringBuilder()
  def write(text: String): Unit =
    val _ = pending.append(text)
  def flush(): Unit =
    if pending.length > 0 then
      val bytes = pending.toString.getBytes(UTF_8)
      pending.setLength(0)
      // Downstream readers may close early (`atc -p ... | head`); keep running to turn end.
      try
        out.write(bytes)
        out.flush()
      catch case e: IOException => Debug.trace(e)

/** Terminal whose raw input arrives as a UTF-8 byte stream. */
private[ui] abstract class ByteTerminal extends Terminal:
  private var pushedByte: Int = -1

  /** Next raw unsigned byte (`0..255`), [[Terminal.Expired]], or [[Terminal.Eof]]. */
  protected def nextByte(timeoutMillis: Long): Int

  private def readByte(timeoutMillis: Long): Int =
    if pushedByte >= 0 then
      val byte = pushedByte
      pushedByte = -1
      byte
    else nextByte(timeoutMillis)

  protected final def poll(timeoutMillis: Long): Int =
    val first = readByte(timeoutMillis)
    if first < 0x80 then first // ASCII (0..0x7f), Eof (-1), or Expired (-2)
    else if first < 0xc2 || first > 0xf4 then ByteTerminal.Replacement
    else
      val (more, minCp) =
        if first >= 0xf0 then (3, 0x10000)
        else if first >= 0xe0 then (2, 0x800)
        else (1, 0x80)
      var cp = first & (0x3f >> more)
      var left = more
      var valid = true
      while left > 0 && valid do
        val byte = readByte(ByteTerminal.RestMillis)
        if byte >= 0x80 && byte < 0xc0 then
          cp = (cp << 6) | (byte & 0x3f)
          left -= 1
        else
          if byte >= 0 then pushedByte = byte
          valid = false
      if valid && cp >= minCp && cp <= 0x10ffff && !(cp >= 0xd800 && cp <= 0xdfff) then cp
      else ByteTerminal.Replacement

private[ui] object ByteTerminal:
  /** Maximum wait for trailing bytes of a multi-byte UTF-8 sequence. */
  private val RestMillis = 100L
  private val Replacement = 0xfffd
