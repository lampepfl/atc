package atc.ui

import java.io.OutputStream
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

/** The terminal on standard input and output, through `atc_terminal.c`. */
private[atc] final class NativeTerminal private (out: OutputStream, val unicode: Boolean, focus: Boolean)
    extends ByteTerminal:
  private val output = Utf8Output(out)
  def plain: Boolean = false
  override def reportsFocus: Boolean = focus
  def size: (Int, Int) =
    val packed = TerminalCalls.atc_terminal_size()
    (packed >>> 16, packed & 0xffff)
  def write(text: String): Unit = output.write(text)
  def flush(): Unit = output.flush()

  // Read by one thread at a time.
  private val buffer = new Array[Byte](4096)
  private var next = 0
  private var filled = 0
  protected def nextByte(timeoutMillis: Long): Int =
    if next >= filled then
      val n = TerminalCalls.atc_terminal_read(buffer.at(0), buffer.length, timeoutMillis.toInt)
      next = 0
      filled = n.max(0)
      if n == 0 then return Terminal.Eof
    if next < filled then
      val byte = buffer(next) & 0xff
      next += 1
      byte
    else Terminal.Expired

  override protected def suspend(): Boolean =
    flush()
    TerminalCalls.atc_suspend()
    true

  def close(): Unit =
    flush()
    TerminalCalls.atc_terminal_close()

private[atc] object NativeTerminal:
  /** The terminal, unless input or output is none, or it is too plain for menus. */
  def open(out: OutputStream): Option[NativeTerminal] =
    val term = Option(System.getenv("TERM")).getOrElse("")
    if !isTerminal(0) || !isTerminal(1) || Terminal.isDumb(term) then None
    else
      val focus = Terminal.reportsFocus(term)
      val opened = Zone:
        TerminalCalls.atc_terminal_open(toCString(Terminal.reportsOn(focus)), toCString(Terminal.reportsOff(focus)))
      Option.when(opened == 0)(NativeTerminal(out, unicodeLocale, focus))

  def isTerminal(descriptor: Int): Boolean = scala.scalanative.posix.unistd.isatty(descriptor) == 1

  /** Whether the locale's character encoding is UTF-8, as the C library decides it. */
  def unicodeLocale: Boolean =
    List("LC_ALL", "LC_CTYPE", "LANG").flatMap(name => Option(System.getenv(name))).find(_.nonEmpty)
      .exists(_.toUpperCase.contains("UTF"))

  /** The signal that ended the program's input, if one did. */
  def endedBy: Option[Int] = Some(TerminalCalls.atc_ended_by()).filter(_ != 0)

@extern
private[atc] object TerminalCalls:
  def atc_terminal_open(on: CString, off: CString): CInt = extern
  def atc_terminal_close(): Unit = extern
  def atc_terminal_size(): CInt = extern
  @blocking def atc_terminal_read(into: Ptr[Byte], capacity: CInt, timeout: CInt): CInt = extern
  @blocking def atc_suspend(): Unit = extern
  def atc_ended_by(): CInt = extern
  def atc_report_broken_pipes(): Unit = extern
