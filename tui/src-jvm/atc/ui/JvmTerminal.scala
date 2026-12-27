package atc.ui

import atc.Debug
import atc.Letters.lowerCase
import org.jline.terminal.{Attributes, TerminalBuilder}
import org.jline.terminal.Attributes.{ControlChar, InputFlag, LocalFlag}

import java.io.IOException
import java.util.EnumSet
import java.util.concurrent.atomic.AtomicBoolean
import scala.util.control.NonFatal

/** JLine-backed terminal used when the UI and server run in the same JVM (e.g. Windows). */
private[atc] final class JvmTerminal private[ui] (terminal: org.jline.terminal.Terminal) extends Terminal:
  // Write through `terminal.writer()` rather than UTF-8 bytes into `terminal.output()` so
  // Windows consoles with non-UTF-8 legacy code pages use Win32 Unicode output without mojibake.
  private val writer = terminal.writer().nn
  private val pending = java.lang.StringBuilder()
  private val original: Attributes = terminal.getAttributes.nn
  def plain: Boolean = false
  val unicode: Boolean = Option(terminal.encoding()).exists(_.name.nn.lowerCase.contains("utf"))
  private val termType = Option(terminal.getType).getOrElse("")
  override val reportsFocus: Boolean = Terminal.reportsFocus(termType)
  override val reflowsOnResize: Boolean =
    Terminal.reflowsOnResize(termType, Option(System.getenv("TMUX")).exists(_.nonEmpty))
  def size: (Int, Int) = (terminal.getColumns, terminal.getRows)
  def write(text: String): Unit =
    val _ = pending.append(text)
  def flush(): Unit =
    if pending.length > 0 then
      val chunk = pending.toString
      pending.setLength(0)
      try
        writer.write(chunk)
        writer.flush()
      catch case NonFatal(e) => Debug.trace(e)
    try terminal.flush()
    catch case NonFatal(e) => Debug.trace(e)

  private val reader = terminal.reader().nn
  private val closed = AtomicBoolean(false)
  private lazy val onExit = Thread((() => close()): Runnable, "atc-restore-terminal")

  locally:
    try
      val raw = Attributes(original)
      raw.setLocalFlags(EnumSet.of(LocalFlag.ICANON, LocalFlag.ECHO, LocalFlag.IEXTEN, LocalFlag.ISIG), false)
      raw.setInputFlags(EnumSet.of(InputFlag.IXON, InputFlag.ICRNL, InputFlag.INLCR, InputFlag.IGNCR), false)
      raw.setControlChar(ControlChar.VMIN, 1)
      raw.setControlChar(ControlChar.VTIME, 0)
      terminal.setAttributes(raw)
      Runtime.getRuntime.nn.addShutdownHook(onExit)
      writer.write(Terminal.reportsOn(reportsFocus))
      writer.flush()
      terminal.flush()
    catch
      case NonFatal(e) =>
        close()
        throw e

  /** JLine delivers UTF-16 code units; reassemble surrogate pairs into full code points. */
  protected def poll(timeoutMillis: Long): Int =
    try
      val unit = reader.read(timeoutMillis)
      if unit >= 0 && Character.isHighSurrogate(unit.toChar) then
        val low = reader.read(JvmTerminal.PairMillis)
        if low >= 0 && Character.isLowSurrogate(low.toChar) then Character.toCodePoint(unit.toChar, low.toChar)
        else
          if low >= 0 then unread(List(low))
          JvmTerminal.Replacement
      else if unit >= 0 && Character.isLowSurrogate(unit.toChar) then JvmTerminal.Replacement
      else unit
    catch
      case _: IOException => Terminal.Eof
      case NonFatal(e) =>
        Debug.trace(e)
        Terminal.Eof

  def close(): Unit = if closed.compareAndSet(false, true) then
    def step(action: => Unit): Unit =
      try action
      catch case NonFatal(e) => Debug.trace(e)
    if Thread.currentThread() ne onExit then
      try Runtime.getRuntime.nn.removeShutdownHook(onExit)
      catch
        case _: IllegalStateException => ()
    // Write `reportsOff` directly to `writer` to avoid racing with unsynchronized `pending` during shutdown hooks.
    step:
      writer.write(Terminal.reportsOff(reportsFocus))
      writer.flush()
      terminal.flush()
    step(terminal.setAttributes(original))
    step(terminal.close())

private[atc] object JvmTerminal:
  private val PairMillis = 100L
  private val Replacement = 0xfffd

  /** Open the system terminal unless none is attached or `TERM` is dumb. Grapheme-cluster
    * probing is disabled because it queries the terminal and waits for a reply, which swallows
    * early input on PTYs that do not answer. */
  def open(): Option[JvmTerminal] =
    val terminal =
      TerminalBuilder.builder().nn.system(true).nn.dumb(true).nn.graphemeCluster(false).nn.build().nn
    if Terminal.isDumb(Option(terminal.getType).getOrElse("")) then
      terminal.close()
      None
    else Some(JvmTerminal(terminal))
