package atc.ui

import atc.TestEnv
import atc.agent.AgentMessages
import atc.llm.Msg

import java.io.{ByteArrayInputStream, ByteArrayOutputStream, InputStream, PrintStream}
import java.nio.charset.StandardCharsets
import scala.util.Using

/** The terminal front-end on a non-interactive terminal, and the helpers no other
  * ui suite owns: formatting, sanitizing, the tail buffer and multi-line input. */
class TuiSuite extends munit.FunSuite:

  test("glyphs fall back to ASCII when a dumb terminal has no encoding"):
    assertEquals(Tui.glyphs(null, forceAscii = false), Glyphs.ascii)
    assertEquals(Tui.glyphs(StandardCharsets.UTF_8, forceAscii = false), Glyphs.unicode)
    assertEquals(Tui.glyphs(StandardCharsets.UTF_8, forceAscii = true), Glyphs.ascii)

  test("non-interactive terminals are explicitly dumb UTF-8 terminals"):
    val terminal = Tui.openTerminal(
      nonInteractive = true,
      input = ByteArrayInputStream(Array.emptyByteArray),
      output = ByteArrayOutputStream(),
    )
    try
      assertEquals(terminal.getType, org.jline.terminal.Terminal.TYPE_DUMB)
      assertEquals(terminal.encoding(), StandardCharsets.UTF_8)
    finally terminal.close()

  /** A scripted (`-p`) Tui writing the model's answer to `answer` and everything else to `rest`. */
  private def scripted(answer: ByteArrayOutputStream, rest: ByteArrayOutputStream): Tui =
    val terminal = Tui.openTerminal(nonInteractive = true, InputStream.nullInputStream().nn, rest)
    Tui.onTerminal(
      terminal,
      TestEnv.tempDir("atc-tui").resolve("history").nn,
      answerStream = Some(PrintStream(answer, true, StandardCharsets.UTF_8)),
    )

  test("diffLine styles additions green and removals red, preserves plain markers, and escapes controls"):
    val spans = List(
      Tui.DiffSpan.Plain("unchanged, "),
      Tui.DiffSpan.Added("added\u001b[31m\u202e\nnext"),
      Tui.DiffSpan.Plain(", "),
      Tui.DiffSpan.Removed("removed"),
    )
    val colored = Tui.formatDiffLine(spans, (text, code) => Ansi.styled(text, code))
    assertEquals(
      colored,
      s"    unchanged, ${Ansi.styled("+ added\\u001b[31m\\u202e\\nnext", Ansi.Green)}, ${Ansi.styled("- removed", Ansi.Red)}",
    )
    val out = ByteArrayOutputStream()
    val tui = scripted(out, out)
    try
      tui.diffLine(spans)
      assertEquals(
        out.toString(StandardCharsets.UTF_8),
        "    unchanged, + added\\u001b[31m\\u202e\\nnext, - removed\n",
      )
    finally tui.close()

  test("showScala syntax-highlights /interface code on color terminals and stays plain on dumb ones"):
    val colorOut = ByteArrayOutputStream()
    val history = TestEnv.tempDir("atc-tui").resolve("h").nn
    val colorTui = Tui.onTerminal(TestTerminal(width = 160, output = colorOut), history)
    try
      colorTui.showScala(atc.ApiReference.full(atc.perms.Mode.Full))
      val rendered = colorOut.toString(StandardCharsets.UTF_8)
      assert(rendered.contains(Ansi.Esc + "["), "expected ANSI syntax highlighting")
      assert(org.jline.utils.AttributedString.fromAnsi(rendered).nn.toString.contains("def exec("))
    finally colorTui.close()

    val plainOut = ByteArrayOutputStream()
    val plainTui = scripted(plainOut, plainOut)
    try
      plainTui.showScala("/** doc */\ndef read(path: String): String\u001b[31m\n")
      val plainRendered = plainOut.toString(StandardCharsets.UTF_8)
      assert(!plainRendered.contains(Ansi.Esc), plainRendered)
      assert(plainRendered.contains("def read(path: String): String[31m"), plainRendered)
    finally plainTui.close()

  test("reply images registered for the turn are drawn with kitty graphics only where supported"):
    val png = atc.TestImages.pngBytes(40, 20)
    val img = atc.llm.Images.prepare(png, "chart.png")
    def reply(graphics: Option[KittyGraphics.CellSize], share: Boolean, newTurn: Boolean = false): (Boolean, String) =
      val out = ByteArrayOutputStream()
      val tui = Tui.onTerminal(
        TestTerminal(width = 80, output = out),
        TestEnv.tempDir("atc-tui").resolve("h").nn,
        graphics = graphics
      )
      try
        val shown = share && tui.shareImages(Map("chart" -> img))
        if newTurn then
          tui.beginTurn()
          tui.endTurn()
        out.reset()
        "Here:\n![A chart](chart)\nDone.".grouped(5).foreach(tui.assistantDelta)
        tui.assistantEnd()
        (shown, out.toString(StandardCharsets.UTF_8))
      finally tui.close()
    val (shown, drawn) = reply(Some(KittyGraphics.CellSize(10, 20)), share = true)
    assert(shown)
    assert(drawn.contains("\u001b_Ga=T,f=100,t=d,q=2,C=1,c=4,r=1,"), drawn)
    assert(!drawn.contains("A chart") && drawn.contains("Done."), drawn)
    val (unsupported, asText) = reply(None, share = true)
    assert(!unsupported)
    assert(!asText.contains("\u001b_G") && asText.contains("A chart"), asText)
    // A new turn forgets the previous turn's images.
    val (_, forgotten) = reply(Some(KittyGraphics.CellSize(10, 20)), share = true, newTurn = true)
    assert(!forgotten.contains("\u001b_G"), forgotten)

  test("resumed prompts and Markdown replies look like completed turns"):
    val out = ByteArrayOutputStream()
    val tui = Tui.onTerminal(TestTerminal(width = 44, output = out), TestEnv.tempDir("atc-tui").resolve("h").nn)
    try
      val reply = "## Result\n\n- **Bold** with `code` and enough text to wrap over a line.\n\n```scala\nval x = 1\n```"
      tui.assistantDelta("") // let the footer update before capturing the reply
      out.reset()
      reply.grouped(7).foreach(tui.assistantDelta)
      tui.assistantEnd()
      val live = out.toString(StandardCharsets.UTF_8)
      out.reset()
      val input = AgentMessages.userMessage(AgentMessages.resumeNotices, "Show me\nthe result")
      tui.showHistory(List(Msg.User(input), Msg.Assistant(reply, Nil, None), Msg.Continuation("internal")))
      val restored = out.toString(StandardCharsets.UTF_8)
      assert(restored.contains(live), restored)
      val plain = Ansi.Sgr.replaceAllIn(restored, "")
      assert(plain.contains("> Show me\n| the result"), plain)
      for hidden <- List("Assistant", "**Bold**", "```", "[sandbox notice]", "[permissions]", "internal") do
        assert(!plain.contains(hidden), plain)
    finally tui.close()

  test("a scripted run writes the model's answer to standard output and the rest to standard error"):
    val (answer, rest) = (ByteArrayOutputStream(), ByteArrayOutputStream())
    val tui = scripted(answer, rest)
    try
      tui.info("a notice")
      tui.beginTurn()
      tui.assistantDelta("First line\nsecond ")
      tui.assistantDelta("line")
      tui.toolStart("1 + 1", Nil)
      tui.toolEnd(atc.sandbox.ExecutionResult(true, "val res0: Int = 2"), 5)
      tui.assistantDelta("Done.")
      tui.endTurn()
      // The answer alone, without bullets or indentation, each block on lines of its own.
      assertEquals(answer.toString(StandardCharsets.UTF_8), "First line\nsecond line\nDone.\n")
      val other = rest.toString(StandardCharsets.UTF_8)
      assert(other.contains("a notice") && other.contains("res0: Int = 2"), other)
      assert(!other.contains("First line") && !other.contains("Done."), other)
    finally tui.close()

  test("a process event during streaming prose waits for the end of the turn, on a line of its own"):
    val out = ByteArrayOutputStream()
    val tui = scripted(out, out)
    try
      tui.beginTurn()
      tui.assistantDelta("Hello ")
      tui.processEvent("[p1 exited 0]")
      tui.assistantDelta("world")
      tui.endTurn()
      val lines = out.toString(StandardCharsets.UTF_8).linesIterator.toList
      assert(lines.exists(_.endsWith(" Hello world")), lines)
      assert(lines.contains("[p1 exited 0]"), lines)
    finally tui.close()

  test("a TODO status change shows the items that changed and the progress, a new list the whole list"):
    val out = ByteArrayOutputStream()
    val tui = scripted(out, out)
    try
      import atc.lib.{Todo, TodoStatus}
      val plan = List(Todo("read"), Todo("fix"), Todo("test"))
      def shown(todos: List[Todo]): List[String] =
        out.reset()
        tui.beginTurn()
        tui.showTodos(todos)
        tui.endTurn() // draws what is pending
        out.toString(StandardCharsets.UTF_8).linesIterator.map(_.trim).filter(_.nonEmpty).toList
      assertEquals(shown(plan).count(_.contains(" read")) + shown(Nil).size, 2) // whole list; then empty
      shown(plan)
      val update = shown(plan.updated(1, Todo("fix", TodoStatus.Done)))
      assert(update.exists(_.contains("1 of 3 done")), update)
      assert(update.exists(_.endsWith("fix")) && !update.exists(_.endsWith("read")), update)
      assertEquals(shown(plan.updated(1, Todo("fix", TodoStatus.Done))), Nil) // nothing changed
      assert(shown(plan :+ Todo("ship")).exists(_.endsWith("read")), "a new list is shown whole")
    finally tui.close()

  test("showHelpSections lists both slash commands and keyboard shortcuts"):
    val out = ByteArrayOutputStream()
    val tui = scripted(out, out)
    try
      tui.showHelpSections(List("Commands" -> List("/help" -> "Show this help")))
      val text = out.toString(StandardCharsets.UTF_8)
      assert(text.contains("Commands:") && text.contains("/help"), text)
      assert(text.contains("Shortcuts:") && text.contains("Shift-Tab") && text.contains("Ctrl-O"), text)
      assert(text.contains("Ctrl-U / Ctrl-W / Esc"), text)
    finally tui.close()

  test("count: short forms, without a pointless .0"):
    assertEquals(Format.count(999), "999")
    assertEquals(Format.count(1234), "1.2k")
    assertEquals(Format.count(200_000), "200k")
    assertEquals(Format.count(1_000_000), "1M")
    assertEquals(Format.count(1_234_567), "1.2M")

  test("grouped: locale-independent thousands separators"):
    assertEquals(Format.grouped(0), "0")
    assertEquals(Format.grouped(999), "999")
    assertEquals(Format.grouped(12_345), "12,345")
    assertEquals(Format.grouped(1_234_567), "1,234,567")

  test("contextUsage: against the window when known, an estimate otherwise"):
    assertEquals(Format.contextUsage(45_200, Some(200_000)), "context 45.2k/200k (23%)")
    assertEquals(Format.contextUsage(199_000, Some(200_000)), "context 199k/200k (100%)")
    assertEquals(Format.contextUsage(45_200, None), "context ~45.2k")

  // ── sanitization, widths, durations, the tail buffer ─────────────

  test("sanitize strips terminal control, keeps text, newlines and tabs"):
    val esc = 27.toChar.toString
    assertEquals(Ansi.sanitize("plain text\nmore"), "plain text\nmore")
    assertEquals(Ansi.sanitize("a" + 13.toChar + "b"), "ab") // a bare CR cannot reset the column
    assertEquals(Ansi.sanitize("a\tb\nc"), "a\tb\nc")
    assertEquals(Ansi.sanitize("unicode: héllo 中文"), "unicode: héllo 中文")
    // an injected clear-screen / OSC-52 clipboard write loses its ESC byte and goes inert
    assertEquals(Ansi.sanitize("before" + esc + "[2Jafter"), "before[2Jafter")
    assertEquals(Ansi.sanitize("x" + esc + "]52;c;eGk=" + 7.toChar + "y"), "x]52;c;eGk=y")
    assertEquals(Ansi.sanitize("c1: " + 0x85.toChar), "c1: ")
    assertEquals(Ansi.sanitize("del: " + 0x7f.toChar), "del: ")
    assertEquals(Ansi.sanitize("safe\u202eevil\u202c.txt"), "safeevil.txt")
    assertEquals(Ansi.sanitize("a\u2066b\u2069c\u200fd"), "abcd")
    assertEquals(Ansi.sanitize(""), "")

  test("duration never prints 60 seconds"):
    assertEquals(Format.duration(119.6), "2 min 0 s") // the seconds round up into the minute, not to "1 min 60 s"
    assertEquals(Format.duration(65.4), "1 min 5 s")
    assertEquals(Format.duration(60.0), "1 min 0 s")

  test("TailBuffer: the tail is the last n lines; a trailing newline is not a line"):
    val b = TailBuffer(1000)
    b.append("a\nb\nc")
    assertEquals(b.tail(2), List("b", "c")) // the unfinished last line counts
    assertEquals(b.lineCount, 3L)
    b.append("d\ne\n")
    assertEquals(b.tail(2), List("cd", "e"))
    assertEquals(b.lineCount, 4L)
    b.append("f\n")
    assertEquals(b.tail(10), List("a", "b", "cd", "e", "f"))

  test("TailBuffer: past half again the cap the front goes, the counts stay exact"):
    val b = TailBuffer(10)
    b.append("01234\n67890\n")
    assertEquals(b.text, "01234\n67890\n", "cut only once it grows past 15")
    b.append("abcd\n")
    assertEquals(b.text, "abcd\n")
    assertEquals(b.lineCount, 3L) // the dropped lines still count
    assertEquals(b.tail(5), List("abcd"))
    assertEquals(b.tail(0), Nil)
    b.append("unfinished")
    assertEquals(b.tail(0), Nil)

  test("TailBuffer: cutting in batches keeps the tails the live views show"):
    // A reference that cuts back to the cap on every append.
    final class EveryAppend(cap: Int):
      val sb = StringBuilder()
      def append(text: String): Unit =
        sb.append(text)
        if sb.length > cap then
          val nl = sb.indexOf("\n", sb.length - cap)
          sb.delete(0, if nl >= 0 then nl + 1 else sb.length - cap)
      def tail(n: Int): List[String] = sb.toString.split("\n", -1).toList match
        case init :+ "" => init.takeRight(n)
        case ls => ls.takeRight(n)
    // Both keep the whole lines of about the last `cap` characters, so the last ten short lines agree.
    val random = scala.util.Random(7)
    val batched = TailBuffer(1000)
    val reference = EveryAppend(1000)
    for _ <- 1 to 20000 do
      val chunk = random.alphanumeric.take(random.nextInt(12)).mkString + (if random.nextInt(3) == 0 then "\n" else "")
      batched.append(chunk)
      reference.append(chunk)
      assert(batched.text.length <= 1500)
      for n <- 1 to 10 do assertEquals(batched.tail(n), reference.tail(n))

  test("TailBuffer: a single over-cap line ending in newline is retained without splitting surrogate pairs"):
    val b = TailBuffer(10)
    b.append("x" * 20 + "\n")
    assertEquals(b.text, "x" * 9 + "\n")
    assertEquals(b.tail(1), List("x" * 9))
    val s = TailBuffer(10)
    // Length 17 (> 15): minKeepStart = 7, which falls on the low surrogate of "\ud83d\ude00" at indices 6..7.
    s.append("012345\ud83d\ude0089abcdefg")
    assert(!Character.isLowSurrogate(s.text.charAt(0)))
    assertEquals(s.text, "89abcdefg")

  // ── multi-line input (Continuation) ───────────────────────────────

  import Continuation.{pending, unclosed}

  test("unclosed: brackets nest, innermost first; balanced code leaves nothing open"):
    assertEquals(unclosed("foo(a, List(1"), List(")", ")"))
    assertEquals(unclosed("def f = { x.map { y => (y, "), List(")", "}", "}"))
    assertEquals(unclosed("foo(List(1, 2)).map(_ + 1)"), Nil)
    assertEquals(unclosed("1 + 1"), Nil)
    assertEquals(unclosed("Map(1 -> 2)))"), Nil) // a stray closer is not waited on

  test("unclosed: strings, char literals and comments hide brackets"):
    assertEquals(unclosed("println(\"a (b\")"), Nil)
    assertEquals(unclosed("\"(\\\"\" + x"), Nil) // an escaped quote does not close the string
    assertEquals(unclosed("println(\"abc"), List("\"", ")"))
    assertEquals(unclosed("println(\"abc\nfoo)"), Nil) // an unterminated string ends at its line
    assertEquals(unclosed("\"\"\"a ( \" b"), List("\"\"\""))
    assertEquals(unclosed("\"\"\"a\"\"\"\" + (1"), List(")")) // `""""` closes it
    assertEquals(unclosed("List('(', '\\'', 'x')"), Nil)
    assertEquals(unclosed("x // a comment with (\nfoo"), Nil)
    assertEquals(unclosed("/* a ( comment"), List("*/"))
    assertEquals(unclosed("/* nested /* ( */ still open"), List("*/"))
    assertEquals(unclosed("/* ( */ ok(1)"), Nil)

  test("pending: a /run continues while brackets are open, indented by their depth; other input does not"):
    assertEquals(pending("/run foo(List(1,", block = false), Some(2))
    assertEquals(pending("/RUN x.map { y =>", block = false), Some(1))
    assertEquals(pending("/scala \"\"\"multi", block = false), Some(0)) // a string: continue, no indent
    assertEquals(pending("/run 1 + 1", block = false), None)
    assertEquals(pending("please fix foo(", block = false), None) // a request, not code
    assertEquals(pending("/mode local", block = false), None)

  test("pending: an empty last line always submits"):
    assertEquals(pending("/run foo(\n  ", block = false), None) // Enter on the (indented) empty line: submit anyway
    assertEquals(pending("/run foo(\nbar", block = false), Some(1))
    assertEquals(pending("first line \\", block = false), None) // a backslash is a key sequence, not a parse rule

  test("pending: block mode continues until an empty line"):
    assertEquals(pending("val x = 1", block = true), Some(0))
    assertEquals(pending("val x = 1\nx + 1", block = true), Some(0))
    assertEquals(pending("val x = 1\n", block = true), None)
    assertEquals(pending("", block = true), None)

  test("TailBuffer.endsWithNewline and headLines work without full buffer copies"):
    val empty = TailBuffer(100)
    assert(!empty.endsWithNewline)
    assertEquals(empty.headLines(5), (Nil, 0))

    val b = TailBuffer(1000)
    b.append("one\ntwo\r\nthree\nfour")
    assert(!b.endsWithNewline)
    assertEquals(b.headLines(2), (List("one", "two"), 4))
    assertEquals(b.headLines(10), (List("one", "two", "three", "four"), 4))

    b.append("\n")
    assert(b.endsWithNewline)
    assertEquals(b.headLines(3), (List("one", "two", "three"), 4))

  test("Ansi.sanitizeInline flattens newlines/tabs and strips controls; fixed-arity sgr/styled match varargs"):
    val clean = "hello world"
    assertEquals(Ansi.sanitizeInline(clean), clean)
    assertEquals(Ansi.sanitizeInline("a\nb\tc\r\u001b[31md\u202e"), "a b c[31md")
    assertEquals(Ansi.sgr(Ansi.Cyan), "\u001b[36m")
    assertEquals(Ansi.sgr(Ansi.Cyan, Ansi.Bold), "\u001b[36;1m")
    assertEquals(Ansi.styled("hi", Ansi.Green), "\u001b[32mhi\u001b[0m")
    assertEquals(Ansi.styled("hi", Ansi.Yellow, Ansi.Bold), "\u001b[33;1mhi\u001b[0m")
    assertEquals(Ansi.styled("", Ansi.Red), "")

  test("Screen.markNewline updates tail safely and Tui.modeColor matches Mode exhaustively"):
    Using.resource(TestTerminal()): terminal =>
      val screen = Screen(terminal, plain = false, Glyphs.unicode)
      screen.write("abc")
      assert(!screen.atLineStart)
      screen.markNewline()
      assert(screen.atLineStart)
    assertEquals(Tui.modeColor(atc.perms.Mode.ReadOnly), Ansi.Green)
    assertEquals(Tui.modeColor(atc.perms.Mode.Local), Ansi.Cyan)
    assertEquals(Tui.modeColor(atc.perms.Mode.Full), Ansi.Yellow)
    assertEquals(Tui.modeColor("read-only"), Some(Ansi.Green))
    assertEquals(Tui.modeColor("unknown"), None)

  test("Tui.menuLoop exits when empty if requested and clamps cursor when entries shrink"):
    val out = ByteArrayOutputStream()
    // Select item 2 (index 1), which deletes itself so 1 item remains, then press Enter to delete item 1,
    // after which exitWhenEmpty closes the loop automatically.
    val terminal = TestTerminal(input = ByteArrayInputStream("2\r".getBytes(StandardCharsets.UTF_8)), output = out)
    val tui = Tui.onTerminal(terminal, TestEnv.tempDir("atc-menuloop").resolve("h").nn, enterDelayNanos = 0L)
    try
      var items = List("first", "second")
      val deleted = scala.collection.mutable.ListBuffer[String]()
      tui.menuLoop("Items", exitWhenEmpty = true): () =>
        items.map: item =>
          item -> (() => { deleted += item; items = items.filterNot(_ == item) })
      assertEquals(deleted.toList, List("second", "first"))
      assertEquals(items, Nil)
    finally tui.close()
