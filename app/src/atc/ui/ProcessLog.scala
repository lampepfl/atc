package atc.ui

import scala.collection.mutable

import Ansi.Cyan

/** Queues and routes background process/monitor notifications to the active TUI surface
  * (above an idle prompt, inside an open tool block, or held until a pop-up or streaming
  * prose block finishes). Maintains lock ordering by calling `prompt.printAbove` outside
  * `screen`'s monitor. */
private[ui] final class ProcessLog(
  screen: Screen,
  prompt: PromptReader,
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
  def enqueue(text: String): Unit =
    if !isClosed() then
      val above = screen.synchronized:
        pushBounded(text.take(2000))
        if canPrintNow then
          val items = pending.toList
          pending.clear()
          items.map(e => e -> styled(Ansi.sanitize(e), Cyan))
        else
          flush()
          Nil
      // Call `prompt.printAbove` outside `screen`'s lock so it never inverts lock order with JLine widgets.
      above.foreach: (raw, line) =>
        if !prompt.printAbove(line) then
          frame:
            if canPrintNow then renderedLine(line)
            else if canEmitToTool then tool.emit(line + "\n")
            else pushBounded(raw)

  /** Flush queued notifications into the active tool block or as rendered lines. Must hold `screen`'s lock. */
  def flush(): Unit =
    if canPrintNow || canEmitToTool then
      while pending.nonEmpty do
        val line = styled(Ansi.sanitize(pending.dequeue()), Cyan)
        if tool.isOpen then tool.emit(line + "\n")
        else renderedLine(line)

  private def pushBounded(raw: String): Unit =
    if pending.size >= 100 then pending.dequeue()
    pending.enqueue(raw)
