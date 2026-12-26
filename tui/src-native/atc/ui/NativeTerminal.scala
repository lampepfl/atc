package atc.ui

import atc.Letters.lowerCase

import java.io.OutputStream
import scala.scalanative.unsafe.*

/** Interactive POSIX terminal on stdin/stdout backed by `atc_terminal.c`. */
private[atc] final class NativeTerminal private (
  out: OutputStream,
  val unicode: Boolean,
  focus: Boolean,
  reflows: Boolean,
) extends ByteTerminal:
  private val output = Utf8Output(out)
  def plain: Boolean = false
  override def reportsFocus: Boolean = focus
  override def reflowsOnResize: Boolean = reflows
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
      val clamped = timeoutMillis.max(0L).min(Int.MaxValue.toLong).toInt
      val n = TerminalCalls.atc_terminal_read(buffer.at(0), buffer.length, clamped)
      next = 0
      filled = n.max(0)
      if n == 0 then return Terminal.Eof
    if next < filled then
      val byte = buffer(next) & 0xff
      next += 1
      byte
    else Terminal.Expired

  override protected def canSuspend: Boolean = true
  override protected def suspend(): Boolean =
    TerminalCalls.atc_suspend()
    true

  def close(): Unit =
    flush()
    TerminalCalls.atc_terminal_close()

private[atc] object NativeTerminal:
  /** Open the interactive terminal unless stdin/stdout is not a TTY or `TERM` is dumb. */
  def open(out: OutputStream): Option[NativeTerminal] =
    val term = Option(System.getenv("TERM")).getOrElse("")
    if !isTerminal(0) || !isTerminal(1) || Terminal.isDumb(term) then None
    else
      val focus = Terminal.reportsFocus(term)
      val reflows = Terminal.reflowsOnResize(term, Option(System.getenv("TMUX")).exists(_.nonEmpty))
      val opened = Zone:
        TerminalCalls.atc_terminal_open(toCString(Terminal.reportsOn(focus)), toCString(Terminal.reportsOff(focus)))
      Option.when(opened == 0)(NativeTerminal(out, unicodeLocale, focus, reflows))

  def isTerminal(descriptor: Int): Boolean = scala.scalanative.posix.unistd.isatty(descriptor) == 1

  /** Whether the POSIX locale environment variables (`LC_ALL`, `LC_CTYPE`, `LANG`) specify a UTF encoding. */
  def unicodeLocale: Boolean =
    List("LC_ALL", "LC_CTYPE", "LANG").flatMap(name => Option(System.getenv(name))).find(_.nonEmpty)
      .exists(_.lowerCase.contains("utf"))

  /** Signal number that terminated terminal input, if any. */
  def endedBy: Option[Int] = Some(TerminalCalls.atc_ended_by()).filter(_ != 0)

@extern
private[atc] object TerminalCalls:
  @blocking def atc_terminal_open(on: CString, off: CString): CInt = extern
  @blocking def atc_terminal_close(): Unit = extern
  def atc_terminal_size(): CInt = extern
  @blocking def atc_terminal_read(into: Ptr[Byte], capacity: CInt, timeout: CInt): CInt = extern
  @blocking def atc_suspend(): Unit = extern
  def atc_ended_by(): CInt = extern
  def atc_report_broken_pipes(): Unit = extern
