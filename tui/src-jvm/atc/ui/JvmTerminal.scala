package atc.ui

import org.jline.terminal.{Attributes, TerminalBuilder}
import org.jline.terminal.Attributes.{InputFlag, LocalFlag}

import java.io.OutputStream
import java.util.EnumSet

/** The terminal through JLine, for running the UI and the server in one JVM, as on Windows. */
private[atc] final class JvmTerminal private (terminal: org.jline.terminal.Terminal) extends Terminal:
  private val output = Utf8Output(terminal.output().nn: OutputStream)
  private val original: Attributes = terminal.getAttributes.nn
  def plain: Boolean = false
  val unicode: Boolean = Option(terminal.encoding()).exists(_.name.nn.contains("UTF"))
  override val reportsFocus: Boolean = Terminal.reportsFocus(terminal.getType.nn)
  def size: (Int, Int) = (terminal.getColumns, terminal.getRows)
  def write(text: String): Unit = output.write(text)
  def flush(): Unit =
    output.flush()
    terminal.flush()

  locally:
    val raw = Attributes(original)
    raw.setLocalFlags(EnumSet.of(LocalFlag.ICANON, LocalFlag.ECHO, LocalFlag.IEXTEN, LocalFlag.ISIG), false)
    raw.setInputFlags(EnumSet.of(InputFlag.IXON, InputFlag.ICRNL, InputFlag.INLCR), false)
    terminal.setAttributes(raw)
    write(Terminal.reportsOn(reportsFocus))
    flush()

  private val reader = terminal.reader().nn
  /** JLine gives UTF-16 units; the two of a pair arrive together. */
  protected def poll(timeoutMillis: Long): Int =
    val unit = reader.read(timeoutMillis)
    if unit >= 0 && Character.isHighSurrogate(unit.toChar) then
      val low = reader.read(JvmTerminal.PairMillis)
      if low >= 0 && Character.isLowSurrogate(low.toChar) then Character.toCodePoint(unit.toChar, low.toChar)
      else JvmTerminal.Replacement
    else unit

  @volatile private var closed = false
  private val onExit = Thread((() => close()): Runnable, "atc-restore-terminal")
  Runtime.getRuntime.nn.addShutdownHook(onExit)

  def close(): Unit = synchronized:
    if !closed then
      closed = true
      write(Terminal.reportsOff(reportsFocus))
      flush()
      terminal.setAttributes(original)
      terminal.close()

private[atc] object JvmTerminal:
  private val PairMillis = 100L
  private val Replacement = 0xfffd

  /** The system's terminal, unless there is none or it is too plain for menus. There is no
    * grapheme-cluster probing: it queries the terminal and waits for a reply, which swallows
    * early input on ptys that do not answer. */
  def open(): Option[JvmTerminal] =
    val terminal =
      TerminalBuilder.builder().nn.system(true).nn.dumb(true).nn.graphemeCluster(false).nn.build().nn
    if Terminal.isDumb(terminal.getType.nn) then
      terminal.close()
      None
    else Some(JvmTerminal(terminal))
