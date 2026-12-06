package atc.ui

import atc.{Debug, Threads}
import atc.agent.TurnOutcome
import atc.concurrent.Locks.withLock
import atc.concurrent.StateRef

import org.jline.terminal.Terminal

import java.util.concurrent.TimeUnit
import java.util.concurrent.locks.ReentrantLock
import scala.util.control.NonFatal

/** Notifications for moments when atc waits for the user, and the terminal
  * focus they depend on. An alert is sent only after a wait in which the user
  * neither typed nor had the terminal focused: [[Alerts.QuestionDelayMillis]] for
  * a question or permission request, [[Alerts.TurnDelayMillis]] for a finished
  * turn. `emit` writes control text to the terminal (for terminal notifications
  * and the bell).
  *
  * Focus reports are on only while a raw-mode reader that consumes them runs
  * (the prompt, the turn's key reader): in line mode the terminal driver would
  * echo them as `^[[I` text. Focus counts only once the terminal has reported
  * it: a terminal may claim focus reporting (any `xterm*` type) and send none. */
private[ui] final class Alerts(
  terminal: Terminal,
  plain: Boolean,
  emit: String => Unit,
  questionDelayMillis: Long = Alerts.QuestionDelayMillis,
  turnDelayMillis: Long = Alerts.TurnDelayMillis,
):
  @volatile var notifier: Notifier = Notifier.Off
  /** The notification title, naming the working directory once it is known. */
  @volatile var title = "atc"

  private val stateLock = ReentrantLock()
  private val stateChanged = stateLock.newCondition().nn
  private var closed = false
  private var focused = true
  private var focusKnown = false
  private var pending: Option[(Long, String)] = None
  private var workerRunning = false
  /** Fast-path flag so [[touch]] avoids locking on every keystroke when no alert is pending. */
  @volatile private var hasPending = false

  private def loop(): Unit =
    try
      var running = true
      while running do
        val toSend: Option[String] = stateLock.withLock:
          var due: Option[String] = None
          while !closed && due.isEmpty && pending.isDefined do
            val (deadline, body) = pending.get
            val remaining = deadline - System.nanoTime()
            if remaining <= 0L then
              pending = None
              hasPending = false
              due = Some(body)
            else
              try
                val _ = stateChanged.awaitNanos(remaining)
              catch case _: InterruptedException => ()
          if closed || (pending.isEmpty && due.isEmpty) then
            workerRunning = false
            running = false
          due
        toSend.foreach: body =>
          try send(body)
          catch case NonFatal(e) => Debug.trace(e)
    finally
      stateLock.withLock:
        workerRunning = false
        if !closed && pending.isDefined then
          workerRunning = true
          val _ = Threads.startVirtual("atc-alert")(() => loop())

  /** Tell the user that a question or permission request waits for them. */
  def alert(body: String): Unit = schedule(body, questionDelayMillis)

  /** Tell the user after `delayMillis` unless they type or focus the terminal
    * first. Nothing is sent while the terminal is known to be focused: they are
    * looking at it. Until the terminal reports focus, only typing counts. */
  private def schedule(body: String, delayMillis: Long): Unit =
    if !plain && notifier != Notifier.Off then
      stateLock.withLock:
        if !closed then
          if !(focusKnown && focused) then
            pending = Some((System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(delayMillis), body))
            hasPending = true
            if !workerRunning then
              workerRunning = true
              val _ = Threads.startVirtual("atc-alert")(() => loop())
            stateChanged.signalAll()
          else if pending.isDefined then
            pending = None
            hasPending = false
            stateChanged.signalAll()

  /** The user typed or answered, so they have seen what waits. */
  def touch(): Unit =
    if hasPending then
      stateLock.withLock:
        if pending.isDefined then
          pending = None
          hasPending = false
          stateChanged.signalAll()

  /** Coming back to the terminal counts as seeing what waits; leaving it sends nothing early. */
  def focusChanged(in: Boolean): Unit =
    if !plain then
      stateLock.withLock:
        focused = in
        focusKnown = true
        if in && pending.isDefined then
          pending = None
          hasPending = false
          stateChanged.signalAll()

  private def send(body: String): Unit = notifier.send(title, body, emit)

  // ── focus reporting ───────────────────────────────────────────────

  /** Whether the terminal can report focus changes (`ESC[I` / `ESC[O`). */
  val focusSupported: Boolean = !plain && terminal.hasFocusSupport
  private val focusLock = ReentrantLock()
  private var reporting = false

  def reportFocus(on: Boolean): Unit = if focusSupported then
    focusLock.withLock:
      if on != reporting then
        reporting = on
        terminal.trackFocus(on)

  /** Run `body` with focus reports on (a menu, which reads them), as they were after it. */
  def withFocusReports[T](body: => T): T =
    val was = focusLock.withLock:
      val previous = reporting
      if focusSupported && !reporting then
        reporting = true
        terminal.trackFocus(true)
      previous
    try body
    finally reportFocus(was)

  // ── the turn's text ───────────────────────────────────────────────

  private final case class TurnText(prose: String = "", error: String = "")
  private val turnTextRef = StateRef(TurnText())

  def beginTurn(): Unit = turnTextRef.set(TurnText())

  /** Streamed prose; `newBlock` starts the block the alert quotes. */
  def proseDelta(text: String, newBlock: Boolean): Unit = turnTextRef.update: cur =>
    val base = if newBlock then "" else cur.prose
    if base.length >= Alerts.ProseChars then if newBlock then cur.copy(prose = "") else cur
    else cur.copy(prose = base + text)

  def turnError(message: String): Unit = turnTextRef.update(_.copy(error = message))

  /** What the ended turn said or why it stopped ([[Alerts.turnText]]). */
  def turnText(stats: Tui.TurnStats): String =
    val cur = turnTextRef.get
    Alerts.turnText(stats, cur.prose, cur.error)

  def turnEnded(stats: Tui.TurnStats): Unit = schedule(turnText(stats), turnDelayMillis)

  def close(): Unit =
    stateLock.withLock:
      closed = true
      pending = None
      hasPending = false
      stateChanged.signalAll()
    reportFocus(false)

private[ui] object Alerts:
  /** How long a question or permission request waits for input or focus before it notifies the user. */
  val QuestionDelayMillis: Long = 10_000L
  /** The same for a finished turn, whose answer may take a while to read. */
  val TurnDelayMillis: Long = 30_000L
  /** How much of the turn's last prose block is kept for its alert. */
  val ProseChars = 1000

  /** The alert text for an ended turn: the start of the agent's last reply,
    * after the outcome unless the turn finished normally, or the error that
    * ended it. The outcome and duration alone when there is neither. */
  private[ui] def turnText(stats: Tui.TurnStats, prose: String, error: String): String =
    val outcome = stats.outcome.label.capitalize
    val reply = Notifier.plainText(prose)
    stats.outcome match
      case TurnOutcome.Finished if reply.nonEmpty => reply
      case TurnOutcome.Failed | TurnOutcome.Blocked if error.nonEmpty => s"$outcome: $error"
      case TurnOutcome.Interrupted => s"$outcome after ${Format.duration(stats.seconds)}"
      case _ if reply.nonEmpty => s"$outcome: $reply"
      case _ => s"$outcome in ${Format.duration(stats.seconds)}"
