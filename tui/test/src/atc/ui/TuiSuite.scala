package atc.ui

import atc.protocol.{RestoredMessage, TodoItem}

import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.nio.charset.StandardCharsets

/** The terminal front-end on a non-interactive terminal, and the helpers no other
  * ui suite owns: formatting, sanitizing, the tail buffer and multi-line input. */
class TuiSuite extends munit.FunSuite:

  test("glyphs fall back to ASCII on a terminal without Unicode"):
    def terminal(unicode: Boolean) =
      PlainTerminal(ByteArrayInputStream(Array.emptyByteArray), ByteArrayOutputStream(), unicode)
    assertEquals(Glyphs.of(terminal(unicode = false), forceAscii = false), Glyphs.ascii)
    assertEquals(Glyphs.of(terminal(unicode = true), forceAscii = false), Glyphs.unicode)
    assertEquals(Glyphs.of(terminal(unicode = true), forceAscii = true), Glyphs.ascii)

  /** A Tui on `terminal` that knows nothing of the environment the tests run in. */
  private def tui(terminal: Terminal, answer: Option[Utf8Output] = None): Tui =
    Tui(terminal, historyFile = None, answer, enterDelayNanos = 0L, env = _ => None)

  /** A scripted (`-p`) Tui writing the model's answer to `answer` and everything else to `rest`. */
  private def scripted(answer: ByteArrayOutputStream, rest: ByteArrayOutputStream): Tui =
    val terminal = PlainTerminal(ByteArrayInputStream(Array.emptyByteArray), rest)
    tui(terminal, Some(Utf8Output(answer)))

  test("diffLine styles additions green and removals red, preserves plain markers, and drops controls"):
    val spans = List(
      Tui.DiffSpan.Plain("unchanged, "),
      Tui.DiffSpan.Added("added\u001b[31m\u202e\nnext"),
      Tui.DiffSpan.Plain(", "),
      Tui.DiffSpan.Removed("removed"),
    )
    val colored = Tui.formatDiffLine(spans, (text, code) => Ansi.styled(text, code))
    assertEquals(
      colored,
      s"    unchanged, ${Ansi.styled("+ added[31m next", Ansi.Green)}, ${Ansi.styled("- removed", Ansi.Red)}",
    )
    val out = ByteArrayOutputStream()
    val tui = scripted(out, out)
    try
      tui.diffLine(spans)
      assertEquals(
        out.toString(StandardCharsets.UTF_8),
        "    unchanged, + added[31m next, - removed\n",
      )
    finally tui.close()

  test("showScala syntax-highlights /interface code on color terminals and stays plain on dumb ones"):
    val colorOut = ByteArrayOutputStream()
    val colorTui = tui(TestTerminal(width = 160, output = colorOut))
    try
      colorTui.showScala("/** Run a command. */\ndef exec(command: String): Int")
      val rendered = colorOut.toString(StandardCharsets.UTF_8)
      assert(rendered.contains(Ansi.styled("def", Ansi.Yellow)), rendered)
      assert(Ansi.Sgr.replaceAllIn(rendered, "").contains("def exec("), rendered)
    finally colorTui.close()

    val plainOut = ByteArrayOutputStream()
    val plainTui = scripted(plainOut, plainOut)
    try
      plainTui.showScala("/** doc */\ndef read(path: String): String\u001b[31m\n")
      val plainRendered = plainOut.toString(StandardCharsets.UTF_8)
      assert(!plainRendered.contains(Ansi.Esc), plainRendered)
      assert(plainRendered.contains("def read(path: String): String[31m"), plainRendered)
    finally plainTui.close()

  test("DiffSpan.of strips existing wire prefixes so added/removed lines are not double-prefixed"):
    assertEquals(Tui.DiffSpan.of(atc.protocol.DiffSpan("added", "+ rm *")).text, "+ rm *")
    assertEquals(Tui.DiffSpan.of(atc.protocol.DiffSpan("removed", "- ls")).text, "- ls")
    assertEquals(Tui.DiffSpan.of(atc.protocol.DiffSpan("added", "bare")).text, "+ bare")

  test("resumed prompts and Markdown replies look like completed turns"):
    val out = ByteArrayOutputStream()
    val tui = this.tui(TestTerminal(width = 44, output = out))
    try
      val reply = "## Result\n\n- **Bold** with `code` and enough text to wrap over a line.\n\n```scala\nval x = 1\n```"
      tui.assistantDelta("") // let the footer update before capturing the reply
      out.reset()
      reply.grouped(7).foreach(tui.assistantDelta)
      tui.assistantEnd()
      val live = out.toString(StandardCharsets.UTF_8)
      out.reset()
      val messages = List("user" -> "Show me\nthe result", "assistant" -> reply, "continuation" -> "internal")
      tui.showHistory(messages.map((role, text) => RestoredMessage(role, Some(text))), None)
      val restored = out.toString(StandardCharsets.UTF_8)
      assert(restored.contains(live), restored)
      val plain = Ansi.Sgr.replaceAllIn(restored, "")
      assert(plain.contains("> Show me\n| the result"), plain)
      for hidden <- List("Assistant", "**Bold**", "```", "internal") do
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
      tui.toolStart("1 + 1", "run_scala")
      tui.toolEnd(ToolResult(true, "val res0: Int = 2"), 5)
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
      def item(text: String, status: String = TodoItem.Pending) = TodoItem(text, status)
      val plan = List(item("read"), item("fix"), item("test"))
      def shown(todos: List[TodoItem]): List[String] =
        out.reset()
        tui.beginTurn()
        tui.showTodos(todos)
        tui.endTurn() // draws what is pending
        out.toString(StandardCharsets.UTF_8).linesIterator.map(_.trim).filter(_.nonEmpty).toList
      assertEquals(shown(plan).count(_.contains(" read")) + shown(Nil).size, 2) // whole list; then empty
      shown(plan)
      val update = shown(plan.updated(1, item("fix", TodoItem.Done)))
      assert(update.exists(_.contains("1 of 3 done")), update)
      assert(update.exists(_.endsWith("fix")) && !update.exists(_.endsWith("read")), update)
      assertEquals(shown(plan.updated(1, item("fix", TodoItem.Done))), Nil) // nothing changed
      assert(shown(plan :+ item("ship")).exists(_.endsWith("read")), "a new list is shown whole")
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

  // ── sanitization and the tail buffer ──────────────────────────────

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
      def lines: List[String] = sb.toString.split("\n", -1).toList match
        case init :+ "" => init
        case ls => ls
    // Both keep the whole lines of about the last `cap` characters, so the last ten short lines agree.
    val random = scala.util.Random(7)
    val batched = TailBuffer(1000)
    val reference = EveryAppend(1000)
    for _ <- 1 to 20000 do
      val chunk = random.alphanumeric.take(random.nextInt(12)).mkString + (if random.nextInt(3) == 0 then "\n" else "")
      batched.append(chunk)
      reference.append(chunk)
      assert(batched.text.length <= 1500)
      // Split once a step: an unoptimized native build is too slow to do it for each `n`.
      val expected = reference.lines.takeRight(10)
      for n <- 1 to 10 do assertEquals(batched.tail(n), expected.takeRight(n))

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
    assertEquals(unclosed("val s = \"abc\\\n"), Nil)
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

  test("Screen.markNewline updates tail safely and Tui.modeColor knows the modes"):
    val screen = TestTerminal.screen()
    screen.write("abc")
    assert(!screen.atLineStart)
    screen.markNewline()
    assert(screen.atLineStart)
    assertEquals(Tui.modeColor("local"), Some(Ansi.Cyan))
    assertEquals(Tui.modeColor("full"), Some(Ansi.Yellow))
    assertEquals(Tui.modeColor("read-only"), Some(Ansi.Green))
    assertEquals(Tui.modeColor("unknown"), None)

  // ── 2D VirtualTerminal layout, resize, suspend/resume, and pop-ups ─

  test("VirtualTerminal: footer stays pinned across turns, clearScreen, and Ctrl-L"):
    val term = VirtualTerminal.open(width = 72, height = 16)
    val t = tui(term)
    try
      t.setContext("full", "echo", "proj")
      t.setContextUsage(50_000L, Some(200_000))
      t.beginTurn()
      for i <- 1 to 20 do t.assistantDelta(s"Line $i\n")
      t.assistantEnd()
      t.endTurn()
      assertEquals(term.scrollRegion, (1, 15))
      assert(term.bottomRow.contains("full") && term.bottomRow.contains("25% ctx"), term.renderScreen)
      assert(term.scrollbackRows.nonEmpty, "overflowing prose scrolled into scrollback")

      // `/new` clears both viewport and scrollback and restores the footer on the bottom row.
      t.clearScreen()
      assertEquals(term.scrollbackRows, Nil)
      assert(term.screenRows.dropRight(1).forall(_.isEmpty), term.renderScreen)
      assert(term.bottomRow.contains("full"), term.renderScreen)

      // Ctrl-L during a prompt keeps scrollback, clears the viewport, and redraws prompt + footer.
      t.println("before prompt")
      val worker = Background.start("test-ctrl-l")(assertEquals(t.readInput("> "), Some(Tui.Input.Sent("fixed"))))
      atc.TuiHelpers.eventually("prompt drawn")(term.screenRows.exists(_.startsWith(">")))
      term.send("fix\fed\r")
      worker.join(5000)
      assert(!worker.isAlive)
      assert(term.screenRows.exists(_.contains("> fixed")), term.renderScreen)
      assert(term.bottomRow.contains("full"), term.renderScreen)
    finally t.close()

  test("VirtualTerminal: narrowing and shrinking during an active permission menu leaves no stale rows"):
    val term = VirtualTerminal.open(width = 80, height = 20, reflows = true)
    val t = tui(term)
    try
      t.setContext("full", "echo", "proj")
      val req = atc.protocol.ServerEvent.PermissionRequest(
        "p1",
        "command",
        "Run commands",
        "clean",
        List("reason:    clean", "command 1: rm -rf build"),
        Some(".atc/config.json"),
      )
      @volatile var decision = Option.empty[Decision]
      val worker = Background.start("test-perm-resize") { decision = Some(t.askPermission(req)) }
      atc.TuiHelpers.eventually("menu visible")(
        term.screenRows.exists(_.contains("Always allow in this project"))
      )
      // Narrow horizontally and shrink vertically while the menu is open.
      term.resize(38, 14)
      atc.TuiHelpers.eventually("narrowed menu redrawn"):
        term.rows == 14 && term.bottomRow.contains("Arrows move") &&
        term.screenRows.exists(r => r.contains("3. Always allow") && r.endsWith("…"))
      // No duplicate/orphaned rows remain on screen below the 5 menu options.
      assertEquals(term.screenRows.count(_.contains("4. Deny")), 1, term.renderScreen)
      assertEquals(term.screenRows.count(_.contains("5. Tell the agent")), 1, term.renderScreen)
      assert(term.screenRows.slice(8, 13).forall(_.isEmpty), term.renderScreen)
      assertEquals(term.scrollRegion, (1, 13))
      term.send("4")
      worker.join(5000)
      assertEquals(decision, Some(Decision.Deny))
    finally t.close()

  test("VirtualTerminal: Ctrl-Z suspend releases scroll region and resume restores footer and prompt"):
    var suspended = false
    var regionDuringSuspend = (0, 0)
    var termRef: VirtualTerminal | Null = null
    val term = VirtualTerminal.open(
      width = 70,
      height = 14,
      suspendable = true,
      onSuspend = () =>
        suspended = true
        regionDuringSuspend = termRef.nn.scrollRegion
    )
    termRef = term
    val t = tui(term)
    try
      t.setContext("local", "echo", "proj")
      @volatile var got = Option.empty[Tui.Input]
      val worker = Background.start("test-suspend") { got = t.readInput("> ") }
      atc.TuiHelpers.eventually("prompt ready")(term.screenRows.exists(_.startsWith(">")) &&
        term.bottomRow.contains("local"))
      term.send("hello\u001a")
      atc.TuiHelpers.eventually("suspended")(suspended)
      // Before handing back to the shell, the footer must release its scroll region.
      assertEquals(regionDuringSuspend, (1, 14))
      // After resuming, footer and typed prompt are restored cleanly.
      atc.TuiHelpers.eventually("resumed with footer")(
        term.scrollRegion == (1, 13) && term.bottomRow.contains("local") &&
          term.screenRows.exists(_.contains("> hello"))
      )
      term.send(" world\r")
      worker.join(5000)
      assertEquals(got, Some(Tui.Input.Sent("hello world")))
    finally t.close()

  test("VirtualTerminal: Ctrl-O mid-turn toggles expanded view on live thinking and tool output"):
    val term = VirtualTerminal.open(width = 80, height = 18)
    val t = tui(term)
    try
      t.setContext("full", "echo", "proj")
      t.beginTurn()
      t.whileWaiting:
        t.thinkingDelta((1 to 8).map(i => s"thought $i").mkString("\n"))
        atc.TuiHelpers.eventually("compact thinking window")(term.screenRows.exists(_.contains("thinking…")))
        term.send("\u000f") // Ctrl-O -> expanded
        atc.TuiHelpers.eventually("expanded note")(
          term.allLines.exists(_.contains("expanded view (Ctrl-O to collapse)")) &&
            term.allLines.exists(_.contains("thought 1")) &&
            term.bottomRow.contains("expanded")
        )
        t.thinkingDelta("\nthought 9")
        atc.TuiHelpers.eventually("expanded delta")(term.allLines.exists(_.contains("thought 9")))
      t.endTurn()
    finally t.close()

  test("confirmMoreToolCalls, readBlock, and ProcessLog popup holding/capping work cleanly"):
    val term = VirtualTerminal.open(width = 80, height = 16)
    val t = tui(term)
    try
      // confirmMoreToolCalls returns true on '1' (Yes) and false on Esc.
      term.send("1")
      assert(t.confirmMoreToolCalls(20, 20))
      term.send("\u001b")
      assert(!t.confirmMoreToolCalls(20, 20))

      // readBlock collects multi-line input until an empty line.
      term.send("val a = 1\rval b = 2\r\r")
      assertEquals(t.readBlock("scala> "), Some("val a = 1\nval b = 2"))

      // Process events enqueued while a popup is open wait for the popup to close, capped at 100.
      @volatile var confirmed = false
      val worker = Background.start("test-proclog") { confirmed = t.confirm("Proceed?") }
      atc.TuiHelpers.eventually("confirm popup")(term.screenRows.exists(_.contains("Proceed?")))
      for i <- 1 to 105 do t.processEvent(s"[p$i done]")
      assert(!term.allLines.exists(_.contains("[p105 done]")), "held while popup is open")
      term.send("1")
      worker.join(5000)
      assert(confirmed)
      assert(!term.allLines.exists(_.contains("[p1 done]")), "oldest items dropped past 100-item cap")
      assert(term.allLines.exists(_.contains("[p6 done]")) && term.allLines.exists(_.contains("[p105 done]")))
    finally t.close()
