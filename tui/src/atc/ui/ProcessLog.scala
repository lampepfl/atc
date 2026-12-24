package atc.ui

import atc.TextFiles

import scala.collection.mutable

import Ansi.Cyan

/** Queues and routes background process/monitor notifications to the active TUI surface
  * (above an idle prompt, inside an open tool block, or held until a pop-up or streaming
  * prose block finishes). */
private[ui] final class ProcessLog(
  screen: Screen,
  tool: ToolBlock,
  isBusy: () => Boolean,
  isPopupOpen: () => Boolean,
  isClosed: () => Boolean,
  renderedLine: String => Unit,
):
  import screen.{frame, styled}

  private val pending = mutable.Queue[String]()

  private def canPrintNow: Boolean = !isPopupOpen() && !isBusy() && !tool.isOpen
  private def canEmitToTool: Boolean = !isPopupOpen() && tool.isOpen

  /** Enqueue and immediately route a process/monitor notification when safe to display. */
  def enqueue(text: String): Unit = if !isClosed() then
    frame:
      if pending.size >= 100 then pending.dequeue()
      pending.enqueue(TextFiles.takeChars(text, 2000))
      flush()

  /** Flush queued notifications into the active tool block or as rendered lines. Must hold `screen`'s lock. */
  def flush(): Unit =
    if canPrintNow || canEmitToTool then
      while pending.nonEmpty do
        val line = styled(Ansi.sanitize(pending.dequeue()), Cyan)
        if tool.isOpen then tool.emit(line + "\n")
        else renderedLine(line)
