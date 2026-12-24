package atc.ui

import atc.Debug

import java.io.{BufferedReader, InputStream, InputStreamReader, IOException, OutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.atomic.AtomicReference

/** The terminal under the UI: keys in, text and control sequences out. An interactive one is
  * in raw mode for as long as it is open, reporting pastes and (where it can) its focus, so a
  * Ctrl-C arrives as a key and nothing typed is echoed by the terminal driver.
  *
  * One thread reads at a time; writes are ordered by [[Screen]]'s lock. */
abstract class Terminal:
  /** Not a real terminal (piped, `-p`, `TERM=dumb`): lines in, no colours or cursor movement. */
  def plain: Boolean
  /** Whether the terminal shows Unicode. */
  def unicode: Boolean
  /** Whether the terminal can report focus changes (`ESC[I` / `ESC[O`). */
  def reportsFocus: Boolean = false
  /** Whether the terminal has scroll regions, which keep the footer in place. */
  def hasScrollRegion: Boolean = !plain
  /** Columns and rows; 0 when unknown. */
  def size: (Int, Int)

  def write(text: String): Unit
  def flush(): Unit

  /** The next code point typed, waiting at most `timeoutMillis`: [[Terminal.Expired]] when
    * there is none, [[Terminal.Eof]] at the end of the input. */
  protected def poll(timeoutMillis: Long): Int

  /** A line from a [[plain]] terminal; `None` at the end of the input. */
  def readLine(): Option[String] = None

  /** Called on the reading thread when the terminal's size changed, or when the program goes
    * on after Ctrl-Z, with a screen that has to be drawn again. */
  @volatile var onResize: () => Unit = () => ()
  private var lastSize = (0, 0)
  private def noticeResize(): Unit =
    val now = size
    if now != lastSize then
      val first = lastSize == (0, 0)
      lastSize = now
      if !first then onResize()

  private val givenBack = AtomicReference(List.empty[Int])
  /** Give `keys` back: the next reads return them again, before anything new. */
  final def unread(keys: List[Int]): Unit = if keys.nonEmpty then
    val _ = givenBack.updateAndGet(keys ::: _)

  /** Read a key: a code point, [[Terminal.Expired]] after `timeoutMillis`, or [[Terminal.Eof]].
    * Ctrl-Z stops the program instead of arriving as a key. */
  final def read(timeoutMillis: Long): Int =
    noticeResize()
    val again = givenBack.getAndUpdate(_.drop(1))
    if again.nonEmpty then again.head
    else
      val key = poll(timeoutMillis)
      if key == Terminal.CtrlZ && suspend() then
        onResize()
        Terminal.Expired
      else key

  /** Hand the terminal back to the shell until the job continues; false where jobs cannot stop. */
  protected def suspend(): Boolean = false

  def close(): Unit

object Terminal:
  val Eof: Int = -1
  val Expired: Int = -2
  private val CtrlZ = 26

  /** What an interactive terminal is asked to report while it is open, and its undoing. */
  private[ui] def reportsOn(focus: Boolean): String = Ansi.PasteOn + (if focus then Ansi.FocusOn else "")
  private[ui] def reportsOff(focus: Boolean): String =
    (if focus then Ansi.FocusOff else "") + Ansi.PasteOff + Ansi.ShowCursor

  /** Whether terminals of type `term` report focus. */
  private[ui] def reportsFocus(term: String): Boolean = term.startsWith("xterm")

  /** Whether terminals of type `term` are too plain for menus. */
  private[ui] def isDumb(term: String): Boolean = term.isEmpty || term.startsWith("dumb")

/** A terminal that is no terminal: lines in, text out. `echo` writes each line read, for
  * input that is piped and so not shown by a terminal driver. */
final class PlainTerminal(in: InputStream, out: OutputStream, val unicode: Boolean = true, echo: Boolean = true)
    extends Terminal:
  private lazy val reader = BufferedReader(InputStreamReader(in, UTF_8))
  private val output = Utf8Output(out)
  def plain: Boolean = true
  def size: (Int, Int) = (0, 0)
  def write(text: String): Unit = output.write(text)
  def flush(): Unit = output.flush()
  override def readLine(): Option[String] =
    val line = Option(reader.readLine())
    if echo then
      write(line.getOrElse("") + "\n")
      flush()
    line
  protected def poll(timeoutMillis: Long): Int = Terminal.Eof
  def close(): Unit = output.flush()

/** Buffered UTF-8 text on a byte stream, whatever the platform's encoding is. */
final class Utf8Output(out: OutputStream):
  private val pending = java.lang.StringBuilder()
  def write(text: String): Unit =
    val _ = pending.append(text)
  def flush(): Unit =
    if pending.length > 0 then
      val bytes = pending.toString.getBytes(UTF_8)
      pending.setLength(0)
      // Whoever read this may be gone (`atc -p … | head`): the turn still runs to its end.
      try
        out.write(bytes)
        out.flush()
      catch case e: IOException => Debug.trace(e)

/** A terminal whose keys arrive as UTF-8 bytes. */
private[ui] abstract class ByteTerminal extends Terminal:
  /** The next byte, [[Terminal.Expired]] or [[Terminal.Eof]]. */
  protected def nextByte(timeoutMillis: Long): Int

  protected final def poll(timeoutMillis: Long): Int =
    val first = nextByte(timeoutMillis)
    if first < 0xc0 then first
    else
      val more = if first >= 0xf0 then 3 else if first >= 0xe0 then 2 else 1
      var cp = first & (0x3f >> more)
      var left = more
      while left > 0 do
        val byte = nextByte(ByteTerminal.RestMillis)
        if byte >= 0x80 && byte < 0xc0 then
          cp = (cp << 6) | (byte & 0x3f)
          left -= 1
        else
          cp = ByteTerminal.Replacement
          left = 0
      if Character.isValidCodePoint(cp) then cp else ByteTerminal.Replacement

private[ui] object ByteTerminal:
  /** How long the rest of a character may take. */
  private val RestMillis = 100L
  private val Replacement = 0xfffd
