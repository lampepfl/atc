package atc.ui

import Ansi.Dim

/** The model's reasoning as it streams. Compact view: a live window over the
  * last lines that collapses to a one-line summary when the reasoning ends.
  * Plain or expanded view: written out in full, the block staying open so
  * later deltas append. Called with the screen's lock held. */
private[ui] final class ThinkingView(
  screen: Screen,
  expanded: () => Boolean,
  beginBlock: () => Unit,
):
  import screen.{g, styled, Indent}

  private val buf = TailBuffer(TailBuffer.MaxChars)
  private var region: Option[screen.LiveRegion] = None
  /** Written out in full (plain/expanded), so the block is still open. */
  private var streaming = false
  private var started = 0L
  private val throttle = RedrawThrottle()

  def active: Boolean = streaming || region.isDefined

  /** Clear the live window before Ctrl-Z suspension so resuming draws cleanly below shell output. */
  def beforeSuspend(): Unit = region.foreach: live =>
    live.clear()
    throttle.reset()

  def resize(): Unit = region.foreach: live =>
    throttle.run(immediate = true)(live.redraw(window(), force = true, preFitted = true))

  private def dimChunk(text: String): String =
    if !screen.colors || text.isEmpty then text
    else text.split("\n", -1).map(seg => if seg.isEmpty then "" else styled(seg, Dim)).mkString("\n")

  def delta(text: String): Unit = if text.nonEmpty then
    screen.stopSpinner()
    if started == 0L then started = System.nanoTime()
    buf.append(text)
    if streaming then screen.writeGuttered(dimChunk(text), Indent)
    else render(immediate = region.isEmpty)

  /** (Re)draw everything gathered so far in the current view. */
  def render(): Unit = render(immediate = true)

  private def render(immediate: Boolean): Unit =
    if screen.plain || expanded() then
      clearRegion()
      beginBlock()
      screen.write(styled(g.bullet, Dim) + " " + styled("thinking", Dim) + "\n")
      streaming = true
      screen.writeGuttered(dimChunk(buf.text.dropWhile(_ == '\n')), Indent)
    else
      val live = region.getOrElse:
        beginBlock()
        val r = screen.LiveRegion()
        region = Some(r)
        r
      throttle.run(immediate)(live.redraw(window(), preFitted = true))

  /** Flush any throttled compact redraw (called periodically on key-reader ticks). */
  def flushPending(): Unit =
    region.foreach(live => throttle.flush(live.redraw(window(), preFitted = true)))

  /** Take the rendering off the screen but keep the reasoning (Ctrl-O). */
  def detach(): Unit =
    clearRegion()
    if streaming then
      screen.ensureNewline()
      streaming = false

  /** Thinking ended (answer text or a tool call follows): a window collapses
    * to a summary line, reasoning shown in full ends. */
  def end(): Unit = if active then
    val collapses = region.isDefined
    detach()
    if collapses then screen.write(summary())
    buf.clear()
    started = 0L

  private def clearRegion(): Unit =
    region.foreach(_.clear())
    region = None
    throttle.reset()

  private def summary(): String =
    val secs = (System.nanoTime() - started) / 1e9
    styled(s"${g.bullet} reasoning ${g.dot} ${Format.duration(secs)}", Dim) + "\n"

  /** Header + the last few lines of the reasoning so far, each pre-fitted to screen width. */
  private def window(): List[String] =
    val maxLines = (screen.height - 4).min(ThinkingView.Lines).max(1)
    screen.fit(styled(s"${g.bullet} thinking${g.ellipsis} (Ctrl-O to expand)", Dim), 0) ::
      buf.tail(maxLines).map(l => Indent + styled(screen.fit(l, Indent.length), Dim))

private[ui] object ThinkingView:
  /** Lines of reasoning shown live in the thinking window. */
  val Lines = 5
