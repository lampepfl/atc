package atc.ui

import atc.TestHelpers

import java.io.ByteArrayInputStream
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.{ConcurrentLinkedQueue, LinkedBlockingQueue}
import java.util.concurrent.atomic.AtomicInteger
import scala.jdk.CollectionConverters.*

/** The key reader of a turn: corrections typed or pasted while the agent works,
  * and the escape sequences it reads. */
class KeyReaderSuite extends munit.FunSuite:
  test("a paste reports its text once, when it ends"):
    val input = "\u001b[200~first line\rsecond\tcolumn\u001b[201~"
    val terminal = TestTerminal(input = ByteArrayInputStream(input.getBytes(UTF_8)))
    val drafts = ConcurrentLinkedQueue[String]()
    val submitted = ConcurrentLinkedQueue[String]()
    val alerts = Alerts(terminal, plain = false, _ => ())
    val keys =
      KeyReader(terminal, plain = false, alerts, () => (), s => { submitted.add(s); () }, s => { drafts.add(s); () })
    keys.start()
    try TestHelpers.eventually("pasted draft")(drafts.contains("first line\nsecond\tcolumn"))
    finally
      keys.stop()
      alerts.close()
      terminal.close()
    assert(submitted.isEmpty, "a pasted newline submits nothing")
    // A tab is kept, as in a pasted Makefile line.
    assertEquals(drafts.asScala.toList.filter(_.nonEmpty).distinct, List("first line\nsecond\tcolumn"))

  test("a backslash before Enter continues the correction instead of sending it"):
    // What a terminal sends for Shift-Enter when it cannot report the key itself.
    val input = "also update\\\r\nthe tests\r"
    val terminal = TestTerminal(input = ByteArrayInputStream(input.getBytes(UTF_8)))
    val submitted = ConcurrentLinkedQueue[String]()
    val alerts = Alerts(terminal, plain = false, _ => ())
    val keys = KeyReader(terminal, plain = false, alerts, () => (), s => { submitted.add(s); () }, _ => ())
    keys.start()
    try TestHelpers.eventually("submitted correction")(!submitted.isEmpty)
    finally
      keys.stop()
      alerts.close()
      terminal.close()
    assertEquals(submitted.asScala.toList, List("also update\nthe tests"))

  test("a pop-up that reads the end of a paste leaves the key reader out of paste mode"):
    val queue = LinkedBlockingQueue[Int]()
    // Bytes as they are sent, so a read never waits for more than one.
    val terminal = TestTerminal(input = TestTerminal.oneByteAtATime(() => queue.take()))
    def send(text: String): Unit = text.getBytes(UTF_8).foreach(b => queue.put(b & 0xff))
    val drafts = ConcurrentLinkedQueue[String]()
    val submitted = ConcurrentLinkedQueue[String]()
    val alerts = Alerts(terminal, plain = false, _ => ())
    val keys =
      KeyReader(terminal, plain = false, alerts, () => (), s => { submitted.add(s); () }, s => { drafts.add(s); () })
    keys.start()
    try
      send("\u001b[200~first")
      TestHelpers.eventually("initial pasted draft")(drafts.contains("first"))
      keys.withPaused:
        send("\u001b[201~")
        val reader = terminal.reader()
        for _ <- 1 to 6 do reader.read(1000L)
      send(" more\r")
      TestHelpers.eventually("submission after paste")(!submitted.isEmpty)
    finally
      keys.stop()
      queue.put(-1)
      alerts.close()
      terminal.close()
    assertEquals(submitted.asScala.toList, List("first more"))

  test("escape sequences stop at their final byte, timeout or EOF"):
    val expired = org.jline.utils.NonBlockingReader.READ_EXPIRED
    for sequence <- List(
        List('['.toInt, '1'.toInt, ';'.toInt, '5'.toInt, 'A'.toInt),
        List('O'.toInt, 'B'.toInt),
        List('['.toInt, expired),
        List('['.toInt, -1),
        List(expired),
      )
    do
      val input = (sequence :+ 'x'.toInt).iterator
      KeyReader.readEscapeSequence(() => input.next())
      assertEquals(input.next(), 'x'.toInt)

  test("malformed escape sequences cannot retain the terminal reader indefinitely"):
    var reads = 0
    val sequence = KeyReader.readEscapeSequence(() =>
      reads += 1
      if reads == 1 then '['.toInt else ';'.toInt
    )
    assertEquals(reads, 64)
    assertEquals(sequence.length, 64)

  test("Ctrl-W deletes the last word, and Ctrl-U or lone Esc clears an unsent draft"):
    val queue = LinkedBlockingQueue[Int]()
    val terminal = TestTerminal(input = TestTerminal.oneByteAtATime(() => queue.take()))
    def send(text: String): Unit = text.getBytes(UTF_8).foreach(b => queue.put(b & 0xff))
    val drafts = ConcurrentLinkedQueue[String]()
    val submitted = ConcurrentLinkedQueue[String]()
    val alerts = Alerts(terminal, plain = false, _ => ())
    val keys =
      KeyReader(terminal, plain = false, alerts, () => (), s => { submitted.add(s); () }, s => { drafts.add(s); () })
    keys.start()
    try
      send("skip slow tests   \u0017unit\r")
      TestHelpers.eventually("Ctrl-W submission")(submitted.contains("skip slow unit"))
      send("discard me\u0015fresh\r")
      TestHelpers.eventually("Ctrl-U submission")(submitted.contains("fresh"))
      send("cancel via esc")
      TestHelpers.eventually("draft before Esc")(drafts.contains("cancel via esc"))
      drafts.clear()
      send("\u001b")
      TestHelpers.eventually("cleared draft after Esc")(drafts.contains(""))
      send("after esc\r")
      TestHelpers.eventually("submission after Esc")(submitted.contains("after esc"))
    finally
      keys.stop()
      queue.put(-1)
      alerts.close()
      terminal.close()
    assertEquals(submitted.asScala.toList, List("skip slow unit", "fresh", "after esc"))

  test(
    "idle polls call onTick without emitting duplicate unchanged drafts, and backspace/Ctrl-W handle surrogate pairs"
  ):
    val queue = LinkedBlockingQueue[Int]()
    val terminal = TestTerminal(input = TestTerminal.oneByteAtATime(() => queue.take()))
    def send(text: String): Unit = text.getBytes(UTF_8).foreach(b => queue.put(b & 0xff))
    val drafts = ConcurrentLinkedQueue[String]()
    val submitted = ConcurrentLinkedQueue[String]()
    val ticks = AtomicInteger(0)
    val alerts = Alerts(terminal, plain = false, _ => ())
    val keys = KeyReader(
      terminal,
      plain = false,
      alerts,
      () => (),
      s => { submitted.add(s); () },
      s => { drafts.add(s); () },
      onTick = () => { ticks.incrementAndGet(); () },
    )
    keys.start()
    try
      TestHelpers.eventually("two idle ticks")(ticks.get() >= 2)
      assert(drafts.isEmpty, s"idle ticks should not fire onDraft when text is unchanged: $drafts")
      // Surrogate pair backspace + Ctrl-W over non-BMP word.
      send("ok 😀🚀\u007f \uD83D\uDE80\u0017!\r")
      TestHelpers.eventually("surrogate submission")(!submitted.isEmpty)
    finally
      keys.stop()
      queue.put(-1)
      alerts.close()
      terminal.close()
    assertEquals(submitted.asScala.toList, List("ok 😀 !"))
