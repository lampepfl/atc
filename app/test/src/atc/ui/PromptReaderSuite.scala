package atc.ui

import atc.TestEnv
import atc.platform.OwnerOnlyFiles

import org.jline.terminal.impl.ExternalTerminal

import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import scala.jdk.CollectionConverters.*

/** The main prompt: what the terminal shows, its history file and its command list. */
class PromptReaderSuite extends munit.FunSuite:
  /** A prompt on an 80x24 xterm that reads `input`, and what it writes. */
  private def promptOn(input: String): (PromptReader, ExternalTerminal, ByteArrayOutputStream) =
    val out = ByteArrayOutputStream()
    val terminal = TestTerminal.external(ByteArrayInputStream(input.getBytes(UTF_8)), out)
    val screen = Screen(terminal, plain = false, Glyphs.unicode)
    val alerts = Alerts(terminal, plain = false, _ => ())
    (PromptReader(screen, TestEnv.tempDir("atc-prompt").resolve("history").nn, alerts), terminal, out)

  test("Ctrl-L lifts the footer's scroll region and erases its row before clearing"):
    val (prompt, terminal, out) = promptOn("\f\u0004")
    try
      intercept[org.jline.reader.EndOfFileException](prompt.read("> ", ""))
      val text = out.toString(UTF_8)
      val lifted = text.indexOf("\u001b[r\u001b[24;1H\u001b[2K")
      assert(lifted >= 0 && lifted < text.indexOf("\u001b[2J"), text.replace("\u001b", "ESC"))
    finally terminal.close()

  test("the ghost suggestion is not left on the prompt line when the read ends"):
    val (prompt, terminal, out) = promptOn("\u0004")
    prompt.suggestion = Some("rename word_count")
    try
      intercept[org.jline.reader.EndOfFileException](prompt.read("> ", ""))
      // Drawn while the prompt waits, then erased by the redraw that stays on screen, so the
      // transcript does not show a request the user never sent.
      val text = out.toString(UTF_8)
      val ghost = text.lastIndexOf("rename word_count")
      assert(ghost >= 0, text)
      assert(text.indexOf("\u001b[K", ghost) > ghost, text.replace("\u001b", "ESC"))
    finally terminal.close()

  test("completion lists and inserts model names without terminal controls"):
    val (prompt, terminal, out) = promptOn("/model x\t\r")
    prompt.completions = _ => List("x\u001b]0;pwned\u0007y")
    try
      assertEquals(prompt.read("> ", "").trim, "/model x]0;pwnedy")
      assert(!out.toString(UTF_8).contains("\u001b]0;pwned"), out.toString(UTF_8).replace("\u001b", "ESC"))
    finally terminal.close()

  test("answers stay out of the prompt history; prompts go in"):
    val (prompt, terminal, _) = promptOn("my answer\rhello\r")
    try
      assertEquals(prompt.readAnswer("answer> "), Some("my answer"))
      assertEquals(prompt.read("> ", ""), "hello")
      assertEquals(prompt.reader.getHistory.asScala.map(_.line).toList, List("hello"))
    finally terminal.close()

  test("answer and secret fields show no ghost text, and → or Tab does not insert it"):
    val (prompt, terminal, out) = promptOn("\u001b[C\r\t\r")
    prompt.suggestion = Some("rename word_count")
    try
      assertEquals(prompt.readSecret("key> "), None)
      assertEquals(prompt.readAnswer("answer> "), None)
      assert(!out.toString(UTF_8).contains("rename word_count"), out.toString(UTF_8).replace("\u001b", "ESC"))
    finally terminal.close()

  test("Shift-Tab cycles the mode at the main prompt only, not in an answer or a secret"):
    // The key map is shared: in the other fields the `/mode` line would be sent as the answer.
    val (prompt, terminal, _) = promptOn("\u001b[Z\r\u001b[Z\r\u001b[Z")
    try
      assertEquals(prompt.readAnswer("instructions> "), None)
      assertEquals(prompt.readSecret("key> "), None)
      assertEquals(prompt.read("> ", ""), PromptReader.CycleModeLine)
    finally terminal.close()

  test("Ctrl-O switches the view and leaves the line being typed alone"):
    // JLine's own binding for the key accepts the line.
    val (prompt, terminal, _) = promptOn("fix the bug in\u000f this\r")
    var toggled = 0
    prompt.onToggle = () => toggled += 1
    try
      assertEquals(prompt.read("> ", ""), "fix the bug in this")
      assertEquals(toggled, 1)
    finally terminal.close()

  /** `text` as a terminal sends a bracketed paste: its line ends as carriage returns. One paste
    * per prompt: JLine 4.7.0 repeats the end of a second paste it reads in one piece with the
    * first (`BindingReader.readStringUntil` keeps the characters it read ahead). */
  private def paste(text: String): String = s"\u001b[200~${text.replace('\n', '\r')}\u001b[201~"
  private def pastedLines: String = (1 to 12).map(n => s"pasted line $n").mkString("\n")

  test("a long paste shows as a placeholder; the read returns its text, and so does the history"):
    val (prompt, terminal, out) = promptOn(s"see ${paste(pastedLines)} and this\r")
    try
      assertEquals(prompt.read("> ", ""), s"see $pastedLines and this")
      assertEquals(prompt.reader.getHistory.asScala.map(_.line).toList, List(s"see $pastedLines and this"))
      // What the prompt drew: before it, the test terminal echoes the input as it arrives.
      val drawn = out.toString(UTF_8).split("> see ", 2).last
      assert(drawn.contains("[Pasted text #1: 12 lines]"), drawn.replace("\u001b", "ESC"))
      assert(!drawn.contains("pasted line 1"), drawn.replace("\u001b", "ESC"))
    finally terminal.close()

  test("Backspace after a placeholder removes it and its text"):
    val (prompt, terminal, _) = promptOn(s"see ${paste(pastedLines)}\u007f\u007fnothing\r")
    try assertEquals(prompt.read("> ", ""), "seenothing")
    finally terminal.close()

  test("the pastes of one read are not known to the next"):
    val (prompt, terminal, _) = promptOn(s"${paste(pastedLines)}\r[Pasted text #1: 12 lines]\r")
    try
      assertEquals(prompt.read("> ", ""), pastedLines)
      assertEquals(prompt.read("> ", ""), "[Pasted text #1: 12 lines]")
    finally terminal.close()

  test("a short paste is shown as it is"):
    val (prompt, terminal, out) = promptOn(s"see ${paste("line 1\nline 2\nline 3")}\r")
    try
      assertEquals(prompt.read("> ", ""), "see line 1\nline 2\nline 3")
      assert(!out.toString(UTF_8).contains("[Pasted text"), out.toString(UTF_8).replace("\u001b", "ESC"))
    finally terminal.close()

  test("a code block shows a long paste in full"):
    val code = "val a = 1\nval b = 2\nval c = 3\nval d = 4"
    val (prompt, terminal, out) = promptOn(s"${paste(code)}\r\r")
    prompt.blockMode = true
    try
      assertEquals(prompt.read("| ", "").trim, code)
      assert(!out.toString(UTF_8).contains("[Pasted text"), out.toString(UTF_8).replace("\u001b", "ESC"))
    finally terminal.close()

  test("an answer shows a long paste as a placeholder and a secret does not"):
    val (answer, answerTerminal, answerOut) = promptOn(s"${paste(pastedLines)}\r")
    try
      assertEquals(answer.readAnswer("answer> "), Some(pastedLines))
      assert(answerOut.toString(UTF_8).contains("[Pasted text #1: 12 lines]"))
    finally answerTerminal.close()
    val (secret, secretTerminal, secretOut) = promptOn(s"${paste("k" * 900)}\r")
    try
      assertEquals(secret.readSecret("key> "), Some("k" * 900))
      assert(!secretOut.toString(UTF_8).contains("[Pasted text"))
    finally secretTerminal.close()

  test("an open bracket inside pasted code continues a /run, although the placeholder's are closed"):
    val code = "List(1,\n2,\n3,\n4"
    val (prompt, terminal, _) = promptOn(s"/run ${paste(code)}\r)\r")
    try assertEquals(prompt.read("> ", ""), s"/run $code\n  )")
    finally terminal.close()

  test("cancelling a text answer clears JLine's interrupt before returning to the menu"):
    try
      val answer = PromptReader.answerOf {
        Thread.currentThread().interrupt()
        throw org.jline.reader.UserInterruptException("unfinished")
      }
      assertEquals(answer, None)
      assert(!Thread.currentThread().isInterrupted)
      assertEquals(PromptReader.answerOf(" revised instructions "), Some("revised instructions"))
      assertEquals(PromptReader.answerOf(throw org.jline.reader.EndOfFileException()), None)
    finally Thread.interrupted()

  test("history is an owner-only regular file where POSIX permissions exist"):
    val dir = TestEnv.tempDir("atc-history")
    val history = dir.resolve("nested/history").nn
    assertEquals(OwnerOnlyFiles.secureHistoryFile(history), history.toRealPath())
    assert(Files.isRegularFile(history))
    val view = Files.getFileAttributeView(history, classOf[java.nio.file.attribute.PosixFileAttributeView])
    if view != null then
      val permissive = java.nio.file.attribute.PosixFilePermissions.fromString("rw-r--r--")
      Files.setPosixFilePermissions(history, permissive)
      OwnerOnlyFiles.secureHistoryFile(history)
      val perms = Files.getPosixFilePermissions(history).nn
      assertEquals(perms, java.nio.file.attribute.PosixFilePermissions.fromString("rw-------"))

  test("history refuses a final symbolic link"):
    val dir = TestEnv.tempDir("atc-history-link")
    val target = dir.resolve("target").nn
    Files.writeString(target, "do not append here")
    val link = dir.resolve("history-link").nn
    assume(TestEnv.trySymbolicLink(link, target), "symbolic links are unavailable for this account")
    val e = intercept[IllegalArgumentException](OwnerOnlyFiles.secureHistoryFile(link))
    assert(e.getMessage.nn.contains("symbolic link"), e.getMessage)
    assertEquals(Files.readString(target), "do not append here")

  private def commandRows: List[Tui.CommandEntry] =
    List(
      Tui.CommandEntry("/model [ref]", "choose a model"),
      Tui.CommandEntry("/models", "list models"),
      Tui.CommandEntry("/mode [name]", "change mode"),
    )

  /** What the main prompt returns for the keys `input`, with `rows` to list. */
  private def typed(input: String, rows: List[Tui.CommandEntry] = commandRows): String =
    val (prompt, terminal, _) = promptOn(input)
    prompt.commandList = rows
    try prompt.read("> ", "")
    finally terminal.close()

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
    val (prompt, terminal, out) = promptOn("/ex\t\r")
    prompt.commandList = rows
    try
      assertEquals(prompt.read("> ", ""), "/exit")
      assert(out.toString(UTF_8).contains("quit (/exit)"), out.toString(UTF_8).replace("\u001b", "ESC"))
      assert(!out.toString(UTF_8).contains("/q)"), out.toString(UTF_8).replace("\u001b", "ESC"))
    finally terminal.close()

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
      CommandPopup.renderCommands(pairs, selected, ">", width, height).toString.split("\n").toList
    assertEquals(
      plain(0, 80, 5),
      List("> /model [ref]  choose a model", "  /models       list models", "  /mode [name]  change mode"),
    )
    assertEquals(plain(2, 80, 2), List("  /models       list models", "> /mode [name]  change mode"))
    assertEquals(plain(0, 80, 2).head, "> /model [ref]  choose a model")
    assert(plain(1, 12, 5).forall(_.length <= 11))
    val untrusted = List("/evil" -> "desc \u001b]52;c;aGk=\u0007\u202ehidden\nnext")
    val sanitized = CommandPopup.renderCommands(untrusted, 0, ">", 80, 5).toString
    assert(!sanitized.contains("\u001b]52") && !sanitized.contains("\u202e") && !sanitized.contains("\n"), sanitized)

  test("Ctrl-V pastes an inline image chip, Backspace deletes it whole, and dragged image paths auto-attach"):
    val img1 = atc.llm.ImageInput("image/png", "AAAA", label = "clip.png", width = 640, height = 480, byteSize = 3)
    val img2 = atc.llm.ImageInput("image/png", "BBBB", label = "drop.png", width = 320, height = 240, byteSize = 3)

    // 1. Ctrl-V inserts an inline placeholder chip and extracts the image on submit.
    val (p1, t1, _) = promptOn("check \u0016 please\r")
    p1.onPasteImage = () => Right(img1)
    try
      val line = p1.read("> ", "")
      val (text, images) = p1.extractPastedImages(line)
      assertEquals(text, "check [Image #1: clip.png 640x480] please")
      assertEquals(images, List(img1))
    finally t1.close()

    // 2. Image-only Ctrl-V submission yields empty text + the attached image.
    val (p2, t2, _) = promptOn("\u0016\r")
    p2.onPasteImage = () => Right(img1)
    try
      val line = p2.read("> ", "")
      val (text, images) = p2.extractPastedImages(line)
      assertEquals(text, "")
      assertEquals(images, List(img1))
    finally t2.close()

    // 3. Backspace immediately after an image chip removes the whole chip and drops the attachment.
    val (p3, t3, _) = promptOn("hi \u0016\u007fthere\r")
    p3.onPasteImage = () => Right(img1)
    try
      val line = p3.read("> ", "")
      val (text, images) = p3.extractPastedImages(line)
      assertEquals(text, "hi there")
      assertEquals(images, Nil)
    finally t3.close()

    // 4. Dragged/pasted image file path becomes an image chip; pasting after `/image ` stays literal.
    val (p4, t4, _) = promptOn(s"look at ${paste("/tmp/drop.png")}\r")
    p4.onPastedPaths = chunk => Option.when(chunk.trim == "/tmp/drop.png")(Right(List(img2)))
    try
      val line = p4.read("> ", "")
      val (text, images) = p4.extractPastedImages(line)
      assertEquals(text, "look at [Image #1: drop.png 320x240]")
      assertEquals(images, List(img2))
    finally t4.close()

    val (p5, t5, _) = promptOn(s"/image ${paste("/tmp/drop.png")}\r")
    p5.onPastedPaths = chunk => Option.when(chunk.trim == "/tmp/drop.png")(Right(List(img2)))
    try
      val line = p5.read("> ", "")
      val (text, images) = p5.extractPastedImages(line)
      assertEquals(text, "/image /tmp/drop.png")
      assertEquals(images, Nil)
    finally t5.close()

    // 5. Shared remainingImageSlots prevents Ctrl-V when staged images fill the limit.
    val (p6, t6, _) = promptOn("hi \u0016there\r")
    var clipboardReads = 0
    p6.remainingImageSlots = () => 0
    p6.onPasteImage = () => { clipboardReads += 1; Right(img1) }
    try
      val line = p6.read("> ", "")
      val (text, images) = p6.extractPastedImages(line)
      assertEquals(text, "hi there")
      assertEquals(images, Nil)
      assertEquals(clipboardReads, 0, "should not even read clipboard when remainingImageSlots is 0")
    finally t6.close()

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
