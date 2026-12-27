package atc.ui

import atc.TuiHelpers
import atc.protocol.ImageInfo

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets.UTF_8

import PromptReader.Outcome

/** The main prompt: what the terminal shows, pastes, completion, and its command list. */
class PromptReaderSuite extends munit.FunSuite:
  /** A prompt on an 80x24 xterm that reads `input`, and what it writes. */
  private def promptOn(input: String): (PromptReader, TestTerminal, ByteArrayOutputStream) =
    val out = ByteArrayOutputStream()
    val terminal = TestTerminal(input = input, output = out)
    val screen = Screen(terminal, Glyphs.unicode)
    val alerts = Alerts(plain = false, _ => ())
    val prompt = PromptReader(screen, None, alerts)
    // The Tui's own, which also takes care of the footer.
    prompt.onClear = () => screen.frame(screen.clear(scrollback = false))
    (prompt, terminal, out)

  /** The line the main prompt returns. */
  private def line(prompt: PromptReader): String = prompt.read("> ", "") match
    case Outcome.Line(text) => text
    case other => fail(s"no line was read: $other")

  test("Ctrl-L clears the window and draws the prompt again with what was typed"):
    val (prompt, _, out) = promptOn("fix\f it\r")
    assertEquals(line(prompt), "fix it")
    val text = out.toString(UTF_8)
    val cleared = text.indexOf("\u001b[2J")
    assert(cleared >= 0 && text.indexOf("fix", cleared) > cleared, text.replace("\u001b", "ESC"))
    assert(!text.contains("\u001b[3J"), "the scrollback stays")

  test("the ghost suggestion is not left on the prompt line when the read ends"):
    val (prompt, _, out) = promptOn("\u0004")
    prompt.suggestion = Some("rename word_count")
    assertEquals(prompt.read("> ", ""), Outcome.Eof)
    // Drawn while the prompt waits, then erased by the redraw that stays on screen, so the
    // transcript does not show a request the user never sent.
    val text = out.toString(UTF_8)
    val ghost = text.lastIndexOf("rename word_count")
    assert(ghost >= 0, text)
    assert(text.indexOf("\u001b[2K", ghost) > ghost, text.replace("\u001b", "ESC"))

  test("completion lists and inserts model names without terminal controls"):
    val (prompt, _, out) = promptOn("/model x\t\r")
    prompt.completions = _ => List("x\u001b]0;pwned\u0007y")
    assertEquals(line(prompt).trim, "/model x]0;pwnedy")
    assert(!out.toString(UTF_8).contains("\u001b]0;pwned"), out.toString(UTF_8).replace("\u001b", "ESC"))

  test("answers stay out of the prompt history; prompts go in"):
    val (prompt, _, _) = promptOn("my answer\rhello\r")
    assertEquals(prompt.readAnswer("answer> "), Some("my answer"))
    assertEquals(line(prompt), "hello")
    assertEquals(prompt.history.entries.toList, List("hello"))

  test("answer and secret fields show no ghost text, and → or Tab does not insert it"):
    val (prompt, _, out) = promptOn("\u001b[C\r\t\r")
    prompt.suggestion = Some("rename word_count")
    assertEquals(prompt.readSecret("key> "), None)
    assertEquals(prompt.readAnswer("answer> "), None)
    assert(!out.toString(UTF_8).contains("rename word_count"), out.toString(UTF_8).replace("\u001b", "ESC"))

  test("a secret field has its own Ctrl-Y and undo history, even when cancelled"):
    for finish <- List("\r", "\u0003") do
      val (prompt, _, out) = promptOn(s"draft\u0015\r\u0019private\u0015$finish\u0019\r")
      assertEquals(line(prompt), "")
      assertEquals(prompt.readSecret("key> "), None)
      assertEquals(line(prompt), "draft")
      assert(!out.toString(UTF_8).contains("private"))
      assertEquals(prompt.history.entries.toList, List("draft"))

  test("Shift-Tab cycles the mode at the main prompt only, not in an answer or a secret"):
    // The key map is shared: in the other fields the `/mode` line would be sent as the answer.
    val (prompt, _, _) = promptOn("\u001b[Z\r\u001b[Z\r\u001b[Z")
    assertEquals(prompt.readAnswer("instructions> "), None)
    assertEquals(prompt.readSecret("key> "), None)
    assertEquals(line(prompt), PromptReader.CycleModeLine)

  test("Ctrl-O switches the view and leaves the line being typed alone"):
    val (prompt, _, _) = promptOn("fix the bug in\u000f this\r")
    var toggled = 0
    prompt.onToggle = () => toggled += 1
    assertEquals(line(prompt), "fix the bug in this")
    assertEquals(toggled, 1)

  /** `text` as a terminal sends a bracketed paste: its line ends as carriage returns. */
  private def paste(text: String): String = s"\u001b[200~${text.replace('\n', '\r')}\u001b[201~"
  private def pastedLines: String = (1 to 12).map(n => s"pasted line $n").mkString("\n")

  test("a long paste shows as a placeholder; the read returns its text, and so does the history"):
    val (prompt, _, out) = promptOn(s"see ${paste(pastedLines)} and this\r")
    assertEquals(line(prompt), s"see $pastedLines and this")
    assertEquals(prompt.history.entries.toList, List(s"see $pastedLines and this"))
    val drawn = out.toString(UTF_8)
    assert(drawn.contains("[Pasted text #1: 12 lines]"), drawn.replace("\u001b", "ESC"))
    assert(!drawn.contains("pasted line 1"), drawn.replace("\u001b", "ESC"))

  test("Backspace after a placeholder removes it and its text"):
    val (prompt, _, _) = promptOn(s"see ${paste(pastedLines)}\u007f\u007fnothing\r")
    assertEquals(line(prompt), "seenothing")

  test("the pastes of one read are not known to the next"):
    val (prompt, _, _) = promptOn(s"${paste(pastedLines)}\r[Pasted text #1: 12 lines]\r")
    assertEquals(line(prompt), pastedLines)
    assertEquals(line(prompt), "[Pasted text #1: 12 lines]")

  test("a short paste is shown as it is"):
    val (prompt, _, out) = promptOn(s"see ${paste("line 1\nline 2\nline 3")}\r")
    assertEquals(line(prompt), "see line 1\nline 2\nline 3")
    assert(!out.toString(UTF_8).contains("[Pasted text"), out.toString(UTF_8).replace("\u001b", "ESC"))

  test("a code block shows a long paste in full"):
    val code = "val a = 1\nval b = 2\nval c = 3\nval d = 4"
    val (prompt, _, out) = promptOn(s"${paste(code)}\r\r")
    prompt.blockMode = true
    assertEquals(line(prompt).trim, code)
    assert(!out.toString(UTF_8).contains("[Pasted text"), out.toString(UTF_8).replace("\u001b", "ESC"))

  test("an answer shows a long paste as a placeholder and a secret does not"):
    val (answer, _, answerOut) = promptOn(s"${paste(pastedLines)}\r")
    assertEquals(answer.readAnswer("answer> "), Some(pastedLines))
    assert(answerOut.toString(UTF_8).contains("[Pasted text #1: 12 lines]"))
    val (secret, _, secretOut) = promptOn(s"${paste("k" * 900)}\r")
    assertEquals(secret.readSecret("key> "), Some("k" * 900))
    assert(!secretOut.toString(UTF_8).contains("[Pasted text"))

  test("an open bracket inside pasted code continues a /run, although the placeholder's are closed"):
    val code = "List(1,\n2,\n3,\n4"
    val (prompt, _, _) = promptOn(s"/run ${paste(code)}\r)\r")
    assertEquals(line(prompt), s"/run $code\n  )")

  test("a cancelled answer is none, and other answers are trimmed"):
    assertEquals(PromptReader.answerOf(Outcome.Interrupted), None)
    assertEquals(PromptReader.answerOf(Outcome.Eof), None)
    assertEquals(PromptReader.answerOf(Outcome.Line(" revised instructions ")), Some("revised instructions"))

  test("a wake ends the read with what was typed, and the prompt's line stays as it is"):
    val terminal = TestTerminal.open()
    val prompt = PromptReader(Screen(terminal, Glyphs.unicode), None, Alerts(plain = false, _ => ()))
    var outcome = Option.empty[Outcome]
    val reader = Background.start("test-prompt") { outcome = Some(prompt.read("> ", "")) }
    TuiHelpers.eventually("the read")(prompt.isReading)
    terminal.send("half a thought")
    Thread.sleep(200)
    prompt.wake()
    reader.join(5000)
    assertEquals(outcome, Some(Outcome.Woken("half a thought")))

  test("lines written while the prompt reads go above it, and it is drawn again below them"):
    val out = ByteArrayOutputStream()
    val terminal = TestTerminal.open(output = out)
    val screen = Screen(terminal, Glyphs.unicode)
    val prompt = PromptReader(screen, None, Alerts(plain = false, _ => ()))
    val reader = Background.start("test-prompt") { val _ = prompt.read("> ", "typed") }
    TuiHelpers.eventually("the prompt")(out.toString(UTF_8).contains("typed"))
    out.reset()
    prompt.above(screen.write("a notice\n"))
    val text = out.toString(UTF_8)
    val notice = text.indexOf("a notice")
    assert(notice >= 0 && text.indexOf("typed", notice) > notice, text.replace("\u001b", "ESC"))
    terminal.end()
    reader.join(5000)

  private def commandRows: List[Tui.CommandEntry] =
    List(
      Tui.CommandEntry("/model [ref]", "choose a model"),
      Tui.CommandEntry("/models", "list models"),
      Tui.CommandEntry("/mode [name]", "change mode"),
    )

  /** What the main prompt returns for the keys `input`, with `rows` to list. */
  private def typed(input: String, rows: List[Tui.CommandEntry] = commandRows): String =
    val (prompt, _, _) = promptOn(input)
    prompt.commandList = rows
    line(prompt)

  test("Tab fills in the selected command, then the next one each time, around the list"):
    assertEquals(typed("/mo\t\r"), "/model")
    assertEquals(typed("/mo\t\t\r"), "/models")
    assertEquals(typed("/mo\t\t\t\r"), "/mode")
    assertEquals(typed("/mo\t\t\t\t\r"), "/model")

  test("Shift-Tab goes back through the command list, from its end when it is the first key"):
    assertEquals(typed("/mo\u001b[Z\r"), "/mode")
    assertEquals(typed("/mo\t\t\u001b[Z\r"), "/model")

  test("Tab on a name typed in full moves to the next command that starts with it"):
    assertEquals(typed("/model\t\r"), "/models")

  test("Tab fills in the only matching command with the space its arguments follow"):
    assertEquals(typed("/e\t\r", commandRows :+ Tui.CommandEntry("/effort [level]", "choose the effort")), "/effort ")
    assertEquals(typed("/models\tx\r"), "/modelsx")

  test("typing an alias prefix suggests `usage (/alias)` and completes to that alias on Tab"):
    val rows = commandRows ++ List(
      Tui.CommandEntry("/effort [level]", "choose the effort"),
      Tui.CommandEntry("/run [code]", "run Scala", List("/scala")),
      Tui.CommandEntry("/quit", "save the session and exit", List("/exit", "/q")),
    )
    // `/ex` matches only `/exit` (not `/q`), shows `/quit (/exit)`, and completes to `/exit`.
    assertEquals(CommandPopup.matchingCommands("/ex", rows).map(_.usage), List("/quit (/exit)"))
    val (prompt, _, out) = promptOn("/ex\t\r")
    prompt.commandList = rows
    assertEquals(line(prompt), "/exit")
    assert(out.toString(UTF_8).contains("quit (/exit)"), out.toString(UTF_8).replace("\u001b", "ESC"))
    assert(!out.toString(UTF_8).contains("/q)"), out.toString(UTF_8).replace("\u001b", "ESC"))

    // Argument-taking alias (`/scala` for `/run [code]`) gets a trailing space when it is the sole match.
    assertEquals(typed("/sc\t\r", rows), "/scala ")
    // Multiple matches mixing primary (`/effort`) and alias (`/exit`) cycle cleanly on Tab.
    assertEquals(typed("/e\t\r", rows), "/effort")
    assertEquals(typed("/e\t\t\r", rows), "/exit")
    // Typing `/qu` matches the primary name `/quit`, keeping plain `/quit` without alias suffix.
    assertEquals(CommandPopup.matchingCommands("/qu", rows).map(_.usage), List("/quit"))
    assertEquals(typed("/qu\t\r", rows), "/quit")

  test("an edit ends Tab's round: the list is the one for the new text"):
    // The space chooses `/models`; Tab then completes arguments, and there are none.
    assertEquals(typed("/mo\t\t \t\r"), "/models ")
    // Backspace leaves `/model`, which lists two commands again.
    assertEquals(typed("/mo\t\t\u007f\t\r"), "/models")

  test("↑/↓ fill in the selection too once Tab has started"):
    // The space shows what the buffer held: Enter alone would fill in the selection.
    assertEquals(typed("/mo\t\u001b[B \r"), "/models ")
    assertEquals(typed("/mo\u001b[B \r"), "/mo ")

  test("matchingCommands: a single word starting with / lists the names it starts, case-insensitively"):
    assertEquals(CommandPopup.matchingCommands("/", commandRows).map(_.usage), commandRows.map(_.usage))
    assertEquals(
      CommandPopup.matchingCommands("/MODE", commandRows).map(_.usage),
      List("/model [ref]", "/models", "/mode [name]")
    )
    assertEquals(CommandPopup.matchingCommands("/models", commandRows).map(_.usage), List("/models"))
    assertEquals(CommandPopup.matchingCommands("/x", commandRows), Nil)
    assertEquals(CommandPopup.matchingCommands("/model ", commandRows), Nil) // arguments: Tab completion instead
    assertEquals(CommandPopup.matchingCommands("/mo\nx", commandRows), Nil)
    assertEquals(CommandPopup.matchingCommands("model", commandRows), Nil)
    assertEquals(CommandPopup.matchingCommands("", commandRows), Nil)

  test("renderCommands: aligned rows cut to the width, scrolled to keep the selection in view"):
    val pairs = commandRows.map(r => r.usage -> r.help)
    def plain(selected: Int, width: Int, height: Int) =
      val screen = Screen(TestTerminal(width, plain = true), Glyphs.ascii)
      CommandPopup.renderCommands(screen, pairs, selected, height)
    assertEquals(
      plain(0, 80, 5),
      List("> /model [ref]  choose a model", "  /models       list models", "  /mode [name]  change mode"),
    )
    assertEquals(plain(2, 80, 2), List("  /models       list models", "> /mode [name]  change mode"))
    assertEquals(plain(0, 80, 2).head, "> /model [ref]  choose a model")
    assert(plain(1, 12, 5).forall(_.length <= 11))
    val untrusted = List("/evil" -> "desc \u001b]52;c;aGk=\u0007\u202ehidden\nnext")
    val sanitized = CommandPopup.renderCommands(TestTerminal.screen(), untrusted, 0, 5).mkString
    assert(!sanitized.contains("\u001b]52") && !sanitized.contains("\u202e") && !sanitized.contains("\n"), sanitized)

  test("Ctrl-V pastes an inline image chip, Backspace deletes it whole, and dragged image paths auto-attach"):
    val img1 = ImageInfo("clip.png", "image/png", 640, 480, 3, "data:image/png;base64,AAAA")
    val img2 = ImageInfo("drop.png", "image/png", 320, 240, 3, "data:image/png;base64,BBBB")

    def sent(prompt: PromptReader): (String, List[ImageInfo]) = prompt.extractPastedImages(line(prompt))
    val dropped = (chunk: String) => Option.when(chunk.trim == "/tmp/drop.png")(Right(List(img2)))

    // 1. Ctrl-V inserts an inline placeholder chip and extracts the image on submit.
    val (p1, _, _) = promptOn("check \u0016 please\r")
    p1.onPasteImage = () => Right(img1)
    assertEquals(sent(p1), ("check [Image #1: clip.png 640x480] please", List(img1)))

    // 2. Image-only Ctrl-V submission yields empty text + the attached image.
    val (p2, _, _) = promptOn("\u0016\r")
    p2.onPasteImage = () => Right(img1)
    assertEquals(sent(p2), ("", List(img1)))

    // 3. Backspace immediately after an image chip removes the whole chip and drops the attachment.
    val (p3, _, _) = promptOn("hi \u0016\u007fthere\r")
    p3.onPasteImage = () => Right(img1)
    assertEquals(sent(p3), ("hi there", Nil))

    // 4. Dragged/pasted image file path becomes an image chip; pasting after `/image ` stays literal.
    val (p4, _, _) = promptOn(s"look at ${paste("/tmp/drop.png")}\r")
    p4.onPastedPaths = dropped
    assertEquals(sent(p4), ("look at [Image #1: drop.png 320x240]", List(img2)))

    val (p5, _, _) = promptOn(s"/image ${paste("/tmp/drop.png")}\r")
    p5.onPastedPaths = dropped
    assertEquals(sent(p5), ("/image /tmp/drop.png", Nil))

    // 5. Shared remainingImageSlots prevents Ctrl-V when staged images fill the limit.
    val (p6, _, _) = promptOn("hi \u0016there\r")
    var clipboardReads = 0
    p6.remainingImageSlots = () => 0
    p6.onPasteImage = () => { clipboardReads += 1; Right(img1) }
    assertEquals(sent(p6), ("hi there", Nil))
    assertEquals(clipboardReads, 0, "should not even read clipboard when remainingImageSlots is 0")

  test("CommandPopup matches rows consistently across repeated lookups and updates on edits"):
    val popup = CommandPopup()
    popup.commandList = commandRows
    val (firstRows, firstIdx) = popup.listState("/mo", mainPrompt = true)
    val (secondRows, secondIdx) = popup.listState("/mo", mainPrompt = true)
    assertEquals(firstRows, secondRows)
    assertEquals(firstIdx, secondIdx)
    val (editedRows, editedIdx) = popup.listState("/models", mainPrompt = true)
    assertEquals(editedRows.map(_.completion), List("/models"))
    assertEquals(editedIdx, 0)
    assertEquals(popup.listState("/mo", mainPrompt = false)._1, Nil)

  test("Ctrl-R searches history from the end and restores the pre-search buffer on cancel"):
    // Press Ctrl-R, type "first", then Ctrl-G to cancel -> restores "draft".
    val (p1, _, _) = promptOn("draft\u0012first\u0007\r")
    p1.history.add("first entry")
    p1.history.add("second entry")
    assertEquals(line(p1), "draft")

    // Browse up to oldest entry, then Ctrl-R still finds newer entries.
    val (p2, _, _) = promptOn("\u001b[A\u001b[A\u0012second\r")
    p2.history.add("first entry")
    p2.history.add("second entry")
    assertEquals(line(p2), "second entry")

  test("a failed search cannot submit a stale match and cancelling restores history navigation"):
    val (prompt, _, out) = promptOn("draft\u0012firstx\r\u0007\u001b[A\r")
    prompt.history.add("first entry")
    prompt.history.add("second entry")
    assertEquals(line(prompt), "second entry")
    assert(out.toString(UTF_8).contains("no match"))

  test("Down after accepting a history search returns to the draft"):
    val (prompt, _, _) = promptOn("draft\u0012entry\u001b[B\r")
    prompt.history.add("entry")
    assertEquals(line(prompt), "draft")

  test("Shift-Tab after initial Tab completion selects the last candidate"):
    val (prompt, _, _) = promptOn("/model \t\u001b[Z\r")
    prompt.completions = _ => List("alpha", "beta", "gamma")
    assertEquals(line(prompt), "/model gamma")

  test("redisplay(anew = true) clears all wrapped physical rows after narrowing a long prompt"):
    val terminal = VirtualTerminal.open(80, 12, reflows = true)
    val screen = Screen(terminal, Glyphs.ascii)
    val alerts = Alerts(plain = false, _ => ())
    val prompt = PromptReader(screen, None, alerts)
    terminal.onResize = () =>
      screen.frame:
        screen.resized()
        prompt.redisplay(anew = true)
    try
      screen.frame(screen.write("previous line above\n"))
      @volatile var result: PromptReader.Outcome | Null = null
      val worker = Background.start("test-prompt-narrow"):
        result = prompt.read("> ", "please refactor the authentication module")
      atc.TuiHelpers.eventually("initial prompt")(terminal.screenRows.exists(_.contains("authentication module")))
      terminal.resize(30, 12)
      // At 30 cols, "> please refactor the authentication module" wraps to 2 rows;
      // after redrawing, the line above stays intact and no stale wrapped fragment remains below.
      atc.TuiHelpers.eventually("narrow prompt redrawn"):
        terminal.cols == 30 && terminal.row(0) == "previous line above" &&
        terminal.row(1).startsWith("> please refactor") &&
        terminal.row(2).contains("module") &&
        terminal.row(3).isEmpty
      terminal.send("\r")
      worker.join(5000)
      assertEquals(result, PromptReader.Outcome.Line("please refactor the authentication module"))
    finally
      terminal.end()
      alerts.close()
      terminal.close()

  test("deleting an inline image chip frees its image slot and Esc dismisses the command popup"):
    val img1 = ImageInfo("a.png", "image/png", 10, 10, 3, "data:image/png;base64,AAAA")
    val img2 = ImageInfo("b.png", "image/png", 10, 10, 3, "data:image/png;base64,BBBB")
    var next = 0
    val (p, _, _) = promptOn("\u0016\u007f\u0016\r")
    p.maxImages = 1
    p.onPasteImage = () =>
      next += 1
      Right(if next == 1 then img1 else img2)
    assertEquals(p.extractPastedImages(line(p))._2, List(img2))

    // Esc dismisses the `/` popup so Enter submits the literal buffer instead of filling a match.
    val terminal = VirtualTerminal.open(80, 12)
    val screen = Screen(terminal, Glyphs.ascii)
    val alerts = Alerts(plain = false, _ => ())
    val p2 = PromptReader(screen, None, alerts)
    p2.commandList = commandRows
    try
      @volatile var res: PromptReader.Outcome | Null = null
      val worker = Background.start("test-prompt-esc-popup"):
        res = p2.read("> ", "")
      atc.TuiHelpers.eventually("prompt ready")(terminal.screenRows.exists(_.startsWith(">")))
      terminal.send("/mo")
      atc.TuiHelpers.eventually("command popup shown")(terminal.screenRows.exists(_.contains("/models")))
      terminal.send("\u001b")
      atc.TuiHelpers.eventually("command popup dismissed")(!terminal.screenRows.exists(_.contains("/models")))
      terminal.send("\r")
      worker.join(5000)
      assertEquals(res, PromptReader.Outcome.Line("/mo"))
    finally
      terminal.end()
      alerts.close()
      terminal.close()

    // Woken extraction strips chips so carried-over text does not retain dead placeholders.
    val (p3, _, _) = promptOn("check \u0016 please\r")
    p3.onPasteImage = () => Right(img1)
    assertEquals(p3.extractPastedImages(line(p3), keepChips = false), ("check please", List(img1)))
