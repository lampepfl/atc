package atc.ui

import atc.TestHelpers
import atc.agent.TurnOutcome

import org.jline.terminal.TerminalBuilder

import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.util.concurrent.ConcurrentLinkedQueue

/** When an alert reaches the user: only after a wait in which they neither typed
  * nor had the terminal focused, longer for a finished turn than for a question. */
class AlertsSuite extends munit.FunSuite:
  private val QuestionDelay = 50L
  private val TurnDelay = 250L

  /** Run `body` with an [[Alerts]] on a terminal of `termType` (`xterm*` claims focus reports),
    * ringing the bell into `sent`, and close both the alerts scheduler and terminal afterwards. */
  private def withAlerts[A](termType: String = "xterm-256color")(
    body: (Alerts, ConcurrentLinkedQueue[String]) => A
  ): A =
    val terminal = TerminalBuilder.builder().nn.system(false).nn.`type`(termType).nn
      .streams(ByteArrayInputStream(Array.emptyByteArray), ByteArrayOutputStream()).nn.build().nn
    val sent = ConcurrentLinkedQueue[String]()
    val a = Alerts(terminal, plain = false, text => sent.add(text), QuestionDelay, TurnDelay)
    a.notifier = Notifier.Bell
    try body(a, sent)
    finally
      a.close()
      terminal.close()

  /** Assert nothing is sent within `millis` (for negative timing assertions). */
  private def assertNothingSent(sent: ConcurrentLinkedQueue[String], millis: Long)(using munit.Location): Unit =
    Thread.sleep(millis)
    assert(sent.isEmpty, s"unexpected alert sent: $sent")

  private def awaitAlert(sent: ConcurrentLinkedQueue[String], label: String = "alert")(using munit.Location): Unit =
    TestHelpers.eventually(label, timeoutMs = TurnDelay * 6, pollMs = 10L)(!sent.isEmpty)

  test("nothing is sent while the terminal is known to be focused, even after it loses focus"):
    withAlerts(): (a, sent) =>
      a.focusChanged(true)
      a.alert("question")
      a.focusChanged(false)
      assert(sent.isEmpty, "leaving sends nothing early")
      assertNothingSent(sent, QuestionDelay * 3)

  test("an alert raised while unfocused waits, then is sent"):
    withAlerts(): (a, sent) =>
      a.focusChanged(false)
      a.alert("question")
      assert(sent.isEmpty, "not at once")
      awaitAlert(sent, "question alert")

  test("coming back to the terminal or typing during the wait drops the alert"):
    withAlerts(): (back, backSent) =>
      back.focusChanged(false)
      back.alert("question")
      back.focusChanged(true)
      assertNothingSent(backSent, QuestionDelay * 3)
    withAlerts(): (typed, typedSent) =>
      typed.focusChanged(false)
      typed.alert("question")
      typed.touch()
      assertNothingSent(typedSent, QuestionDelay * 3)

  test("until the terminal reports focus only typing counts, whatever its type claims"):
    for termType <- List("xterm-256color", "vt100") do
      withAlerts(termType): (a, sent) =>
        a.alert("question")
        awaitAlert(sent, s"question alert ($termType)")
        sent.clear()
        a.alert("again")
        a.touch()
        assertNothingSent(sent, QuestionDelay * 3)

  test("a finished turn waits longer than a question"):
    withAlerts(): (a, sent) =>
      a.focusChanged(false)
      a.turnEnded(Tui.TurnStats(1.0, 0, 0, 0, None, TurnOutcome.Finished))
      assertNothingSent(sent, QuestionDelay * 2)
      awaitAlert(sent, "turn-ended alert")

  test("an exception in emit does not break subsequent alerts"):
    val terminal = TerminalBuilder.builder().nn.system(false).nn.`type`("xterm-256color").nn
      .streams(ByteArrayInputStream(Array.emptyByteArray), ByteArrayOutputStream()).nn.build().nn
    val sent = ConcurrentLinkedQueue[String]()
    val attempts = java.util.concurrent.atomic.AtomicInteger(0)
    val a = Alerts(
      terminal,
      plain = false,
      text =>
        if attempts.incrementAndGet() == 1 then throw IllegalStateException("emit failed")
        else sent.add(text),
      QuestionDelay,
      TurnDelay,
    )
    a.notifier = Notifier.Bell
    try
      a.focusChanged(false)
      a.alert("first")
      TestHelpers.eventually("first emit attempted", timeoutMs = TurnDelay * 6, pollMs = 10L)(attempts.get() >= 1)
      a.alert("second")
      awaitAlert(sent, "second alert after failure")
    finally
      a.close()
      terminal.close()
