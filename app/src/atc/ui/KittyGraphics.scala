package atc.ui

import atc.{Debug, ProcessEnvironment}
import atc.platform.Platform

import org.jline.terminal.Terminal

import java.util.Base64
import scala.util.control.NonFatal

/** Inline images through the kitty graphics protocol, which kitty, Ghostty, WezTerm and
  * Konsole implement. Support is detected by asking the terminal rather than trusting
  * `TERM`, so a multiplexer that does not pass the protocol through (tmux) turns it off. */
private[ui] object KittyGraphics:
  /** Size in pixels of one terminal cell, which turns image pixels into rows and columns. */
  final case class CellSize(width: Int, height: Int)

  /** Assumed when the terminal does not report its cell size (`CSI 16 t`). */
  val DefaultCell: CellSize = CellSize(10, 20)

  private val Esc = "\u001b"

  /** A query that loads nothing (`a=q`, a 1x1 RGB pixel), a cell-size request, and primary
    * device attributes. Every terminal answers the last one, which ends the wait. */
  val Probe: String = s"${Esc}_Gi=31,s=1,v=1,a=q,t=d,f=24;AAAA$Esc\\$Esc[16t$Esc[c"

  private val ProbeTimeoutMs = 500L
  private val KittyOk = s"${Esc}_Gi=31;OK"
  private val DeviceAttributes = """\u001b\[\?[0-9;]*c""".r
  private val CellReport = """\u001b\[6;(\d+);(\d+)t""".r
  /** Payload bytes per escape sequence, as the protocol requires for chunked transmission. */
  private val ChunkSize = 4096

  /** Ask the terminal whether it draws kitty graphics, and its cell size if so. Run once at
    * startup before anything else reads input, so the reply cannot reach the prompt. */
  def detect(terminal: Terminal): Option[CellSize] =
    // Legacy Windows consoles print APC sequences instead of ignoring them.
    val skip = terminal.getType == Terminal.TYPE_DUMB || terminal.getType == Terminal.TYPE_DUMB_COLOR ||
      (Platform.isWindows && !ProcessEnvironment.contains("WT_SESSION"))
    if skip then None
    else
      try
        val saved = terminal.enterRawMode()
        try
          terminal.writer().print(Probe)
          terminal.writer().flush()
          parseReply(readReply(terminal))
        finally terminal.setAttributes(saved)
      catch
        case NonFatal(e) =>
          Debug.trace(e)
          None

  /** Read until the device-attributes reply or the timeout. */
  private def readReply(terminal: Terminal): String =
    val reader = terminal.reader()
    val reply = java.lang.StringBuilder()
    val deadline = System.nanoTime() + ProbeTimeoutMs * 1_000_000L
    var done = false
    while !done do
      val left = (deadline - System.nanoTime()) / 1_000_000L
      val c = if left <= 0 then -1 else reader.read(left)
      if c < 0 then done = true
      else
        reply.append(c.toChar)
        done = c == 'c' && isComplete(reply.toString)
    reply.toString

  private[ui] def isComplete(reply: String): Boolean = DeviceAttributes.findFirstIn(reply).isDefined

  /** The cell size when `reply` confirms kitty graphics support, else `None`. */
  private[ui] def parseReply(reply: String): Option[CellSize] =
    Option.when(reply.contains(KittyOk)):
      CellReport.findFirstMatchIn(reply)
        .flatMap(m =>
          (m.group(2).nn.toIntOption, m.group(1).nn.toIntOption) match
            case (Some(w), Some(h)) if w > 0 && h > 0 => Some(CellSize(w, h))
            case _ => None
        )
        .getOrElse(DefaultCell)

  /** Columns and rows an image of `width` x `height` pixels takes: its natural size, shrunk to
    * fit `maxColumns` x `maxRows` cells with its aspect ratio kept. */
  private[ui] def cells(width: Int, height: Int, cell: CellSize, maxColumns: Int, maxRows: Int): (Int, Int) =
    def rowsFor(columns: Int): Int =
      math.ceil(columns.toDouble * cell.width * height / width / cell.height).toInt.max(1)
    val columns = math.ceil(width.toDouble / cell.width).toInt.max(1).min(maxColumns)
    val rows = rowsFor(columns)
    if rows <= maxRows then (columns, rows)
    else
      val narrower = math.floor(maxRows.toDouble * cell.height * width / height / cell.width).toInt.max(1)
      (narrower, rowsFor(narrower).min(maxRows))

  /** Output drawing `png` at screen column `column` (0-based) in `columns` x `rows` cells below
    * the cursor, which starts and ends at a line start. The rows are made first (scrolling if
    * needed), so the image is placed where they are without moving the cursor (`C=1`), and no
    * reply is requested (`q=2`) so nothing reaches the input. Ends with a newline. */
  private[ui] def draw(png: Array[Byte], column: Int, columns: Int, rows: Int): String =
    val data = Base64.getEncoder.nn.encodeToString(png).nn
    val chunks = data.grouped(ChunkSize).toList
    val out = java.lang.StringBuilder(data.length + chunks.size * 16 + rows + 64)
    out.append("\n" * rows)
    out.append(s"$Esc[${rows}A$Esc[${column + 1}G")
    chunks.zipWithIndex.foreach: (chunk, i) =>
      val more = if i < chunks.size - 1 then 1 else 0
      val control = if i == 0 then s"a=T,f=100,t=d,q=2,C=1,c=$columns,r=$rows,m=$more" else s"m=$more"
      out.append(Esc).append("_G").append(control).append(';').append(chunk).append(Esc).append('\\')
    if rows > 1 then out.append(s"$Esc[${rows - 1}B")
    out.append('\n')
    out.toString
