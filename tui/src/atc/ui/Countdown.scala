package atc.ui

import scala.concurrent.duration.FiniteDuration

/** How long a pop-up waits for someone to answer before auto-rejecting on its own
  * (`--auto-reject <sec>` / config `autoReject`). It runs from when it is created until the
  * time is up or [[stop]] stops it, as any input in a menu except the terminal losing focus
  * does: someone is there, so the pop-up waits for them from then on. One countdown serves
  * the whole pop-up, so a menu opened again after a stop waits too. `clock` reads
  * nanoseconds, as `System.nanoTime` does. */
private[ui] final class Countdown(val limit: FiniteDuration, clock: () => Long = () => System.nanoTime()):
  private val end = clock() + limit.toNanos
  @volatile private var stopped = false

  /** Stop counting: the pop-up waits for the user from now on. */
  def stop(): Unit = stopped = true

  def running: Boolean = !stopped

  /** Whether the time ran out before the countdown was stopped. */
  def expired: Boolean = !stopped && clock() - end >= 0

  /** Whole seconds left, rounded up: what a countdown shows. */
  def secondsLeft: Long = ((end - clock()).max(0L) + 999_999_999L) / 1_000_000_000L
