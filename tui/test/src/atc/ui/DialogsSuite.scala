package atc.ui

import atc.protocol.{SkillFile, SkillLine}
import atc.protocol.ServerEvent.{PermissionRequest, SkillRequest}

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.AtomicLong
import scala.concurrent.duration.*

/** Pop-ups as the user meets them: what they show and what a key does. */
class DialogsSuite extends munit.FunSuite:

  /** Run `body` with [[Dialogs]] on a `width`-column terminal sending `input`, closing
    * `StatusLine`, `Alerts`, and `Terminal` afterwards. */
  private def withDialogs[A](
    input: String,
    width: Int = 80,
    plain: Boolean = false,
    enterDelayNanos: Long = 0L,
  )(body: (Dialogs, ByteArrayOutputStream) => A): A =
    val out = ByteArrayOutputStream()
    val terminal = TestTerminal(width, input = input, output = out, plain = plain)
    val screen = Screen(terminal, Glyphs.unicode)
    val alerts = Alerts(plain = false, _ => ())
    val status = StatusLine(screen, () => true, () => true, () => 0)
    val prompt = PromptReader(screen, None, alerts)
    try body(Dialogs(screen, alerts, status, prompt, enterDelayNanos), out)
    finally
      status.close()
      alerts.close()
      terminal.close()

  /** Run `body` with [[Dialogs]] on an open [[TestTerminal]] where tests send input asynchronously. */
  private def withOpenDialogs[A](
    width: Int = 80,
    plain: Boolean = false,
    enterDelayNanos: Long = 0L,
  )(body: (Dialogs, TestTerminal, ByteArrayOutputStream) => A): A =
    val out = ByteArrayOutputStream()
    val terminal = TestTerminal.open(width, output = out, plain = plain)
    val screen = Screen(terminal, Glyphs.unicode)
    val alerts = Alerts(plain = false, _ => ())
    val status = StatusLine(screen, () => true, () => true, () => 0)
    val prompt = PromptReader(screen, None, alerts)
    try body(Dialogs(screen, alerts, status, prompt, enterDelayNanos), terminal, out)
    finally
      status.close()
      alerts.close()
      terminal.close()

  /** A request to run `commands`, as the server describes it. */
  private def exec(commands: List[String], reason: String, saveTarget: Option[String] = None): PermissionRequest =
    val rows = commands.zipWithIndex.map((command, index) => s"command ${index + 1}: $command")
    val notes = Option.when(commands.exists(_.contains('*')))("note:      * matches any arguments").toList
    PermissionRequest("p1", "command", "Run commands", reason, s"reason:    $reason" :: rows ++ notes, saveTarget)

  private def written(out: ByteArrayOutputStream): String = Ansi.Sgr.replaceAllIn(out.toString(UTF_8), "")

  test("a stray Enter does not approve a permission request, and Esc is shown to deny"):
    // Generous delay so a busy CI runner never expires the guard before `\r` is read.
    withDialogs("\r", enterDelayNanos = 10_000_000_000L): (d, out) =>
      assertEquals(d.permission(exec(List("rm -rf build"), "clean the build")), Decision.Deny)
      assert(written(out).contains("Esc deny"), written(out))

  test("a long question wraps with its lines under the first one's text"):
    val question = "Which of the three build directories should be removed before the next release is cut?"
    withDialogs("", width = 40): (d, out) =>
      assertEquals(d.answer(question, List("all", "none"), multiple = false), None)
      val lines = TextLayout.wrap(question, 35)
      assert(lines.size > 1)
      val expected = (("  ? " + lines.head) :: lines.tail.map("    " + _)).mkString("\n")
      assert(written(out).contains(expected), written(out))

  test("a request too long for the window says so and opens on the denial"):
    // Its first rows, the title among them, have scrolled out of sight: Enter must not allow them.
    val many = exec((1 to 40).map(i => s"tool$i --flag").toList, "run the build")
    withDialogs("\r"): (long, out) =>
      assertEquals(long.permission(many), Decision.Deny)
      assert(written(out).contains("the top lines scrolled out of view"), written(out))
    withDialogs("\r"): (short, shortOut) =>
      assertEquals(short.permission(exec(List("npm test"), "run the tests")), Decision.AllowOnce)
      assert(!written(shortOut).contains("scrolled out of view"), written(shortOut))

  test("after empty instructions the permission menu opens again on that row, not on Allow once"):
    // Up from the first row reaches the last, the instructions; Enter with nothing typed goes back
    // to the menu, where Enter must not allow the request.
    withDialogs("\u001b[A\r\r\ronly run the tests\r"): (d, _) =>
      assertEquals(d.permission(exec(List("npm test"), "run the tests")), Decision.Revise("only run the tests"))

  test("ticked answers stay when the added answer is left empty"):
    // Tick the first, move to "Add an answer", tick it, save, then Enter on an empty line.
    withDialogs(" \u001b[B\u001b[B \r\r"): (d, _) =>
      assertEquals(d.answer("Which?", List("a", "b"), multiple = true), Some("a"))

  test("a line of setup text is read under its question, and empty means none"):
    withDialogs("http://localhost:11434/v1\r"): (d, out) =>
      assertEquals(d.text("Its base URL"), Some("http://localhost:11434/v1"))
      assert(written(out).contains("? Its base URL"), written(out))
    withDialogs("\r"): (empty, _) =>
      assertEquals(empty.text("A name for it"), None)

  test("a typed confirmation takes only y or yes"):
    for (reply, expected) <- List("y" -> true, "YES" -> true, "yes, but later" -> false, "yolo" -> false, "" -> false)
    do
      withDialogs(s"$reply\r", plain = true): (d, _) =>
        assertEquals(d.confirm("Trust this project's config?"), expected, reply)

  test("plain permission prompts require an exact approval and preserve qualified answers as instructions"):
    for answer <- List("y", "YES", " yes ") do
      assertEquals(Menus.permissionReply(Some(answer)), Decision.AllowOnce)
    for answer <- List("s", "SESSION", " session ") do
      assertEquals(Menus.permissionReply(Some(answer)), Decision.AllowSession)
    for answer <- List(None, Some(""), Some("  "), Some("n"), Some("NO")) do
      assertEquals(Menus.permissionReply(answer), Decision.Deny)
    for answer <- List("yes, except the fifth command", "skip deployment", "session only for tests", "只运行测试") do
      assertEquals(Menus.permissionReply(Some(answer)), Decision.Revise(answer))
    // `always` saves the grant only where the prompt offered it.
    assertEquals(Menus.permissionReply(Some("a"), canSave = true), Decision.AllowAlways)
    assertEquals(Menus.permissionReply(Some(" Always "), canSave = true), Decision.AllowAlways)
    assertEquals(Menus.permissionReply(Some("always")), Decision.Revise("always"))
    assertEquals(Menus.permissionReply(Some("a")), Decision.Revise("a"))

  test("permission dialogs offer saving to the project config when eligible and sanitize target paths"):
    // Option 3 selects AllowAlways when saveTarget is present; option 4 selects Deny.
    withDialogs("3", width = 100): (saveDialog, saveOut) =>
      assertEquals(
        saveDialog.permission(exec(List("npm test"), "run tests", Some(".atc/config.json"))),
        Decision.AllowAlways,
      )
      assert(written(saveOut).contains("Always allow in this project (save to .atc/config.json)"), written(saveOut))

    withDialogs("4", width = 100): (denyDialog, _) =>
      assertEquals(
        denyDialog.permission(exec(List("npm test"), "run tests", Some(".atc/config.json"))),
        Decision.Deny,
      )

    // The server escapes the target visibly; whatever is left of a control never reaches the terminal.
    withDialogs("3", width = 100): (d, out) =>
      val target = Some("bad\u001b[31m\n/.atc/config.json")
      assertEquals(d.permission(exec(List("npm test"), "run tests", target)), Decision.AllowAlways)
      assert(written(out).contains("save to bad[31m /.atc/config.json"), written(out))

    // A tall prompt with saveTarget still opens on Deny.
    val many = exec((1 to 40).map(i => s"tool$i --flag").toList, "run the build")
    withDialogs("\r"): (tallDialog, _) =>
      assertEquals(tallDialog.permission(many.copy(saveTarget = Some(".atc/config.json"))), Decision.Deny)

    // Plain terminal accepts `a` when saveTarget is present and echoes confirmation.
    withDialogs("a\r", plain = true): (plainDialog, plainOut) =>
      assertEquals(
        plainDialog.permission(exec(List("npm test"), "run tests", Some(".atc/config.json"))),
        Decision.AllowAlways,
      )
      assert(written(plainOut).contains("[a]lways (save to .atc/config.json)"), written(plainOut))
      assert(written(plainOut).contains("allowed, and saved to the project config"), written(plainOut))

  test("permission dialogs support number shortcuts and highlight field labels and wildcard notes"):
    withDialogs("3"): (d, out) =>
      assertEquals(d.permission(exec(List("npm *"), "install deps")), Decision.Deny)
      val raw = out.toString(UTF_8)
      assert(raw.contains(Ansi.styled("reason:    ", Ansi.Dim)), raw)
      assert(raw.contains(Ansi.styled("npm *", Ansi.Yellow)), raw)
      assert(raw.contains(Ansi.styled("note:      ", Ansi.Yellow, Ansi.Bold)), raw)

  test("plain skill approval replies never accept session-wide approval"):
    for answer <- List("y", "YES", " yes ") do
      assertEquals(Menus.skillReply(Some(answer)), Decision.AllowOnce)
    for answer <- List(None, Some(""), Some("  "), Some("n"), Some("NO")) do
      assertEquals(Menus.skillReply(answer), Decision.Deny)
    for answer <- List("s", "session", "a", "always", "add a rollback step") do
      assertEquals(Menus.skillReply(Some(answer)), Decision.Revise(answer))

  test("skill approval dialog renders colored diffs, omits AllowSession, and supports Approve/Deny/Revise"):
    val preview = SkillRequest(
      id = "s1",
      name = "review",
      isUpdate = true,
      displayDir = ".atc/skills/review/",
      disableModelInvocation = false,
      reason = "Tighten checklist",
      files = List(
        SkillFile(
          relativePath = "SKILL.md",
          action = "update",
          addedLines = 1,
          removedLines = 1,
          lines = List(
            SkillLine("hunk", "@@ -4,3 +4,3 @@"),
            SkillLine("context", "Step 1: check types"),
            SkillLine("removed", "Step 2: skip tests"),
            SkillLine("added", "Step 2: run tests\u001b[31m"),
          ),
        ),
        SkillFile(
          relativePath = "references/old.md",
          action = "delete",
          addedLines = 0,
          removedLines = 1,
          lines = List(SkillLine("removed", "obsolete note")),
        ),
      ),
      notes = List("a global skill /review in ~/.atc/skills currently takes precedence"),
    )
    // Press '1' to approve -> AllowOnce.
    withDialogs("1", width = 100): (approveDialog, out) =>
      assertEquals(approveDialog.confirmSkill(preview), Decision.AllowOnce)
      val raw = out.toString(UTF_8)
      val plainText = written(out)
      assert(plainText.contains("Update project skill: /review"), plainText)
      assert(!plainText.contains(Menus.AllowSession), plainText)
      assert(raw.contains(Ansi.styled("- Step 2: skip tests", Ansi.Red)), raw)
      assert(raw.contains(Ansi.styled("+ Step 2: run tests[31m", Ansi.Green)), raw)
      assert(raw.contains(Ansi.styled("── references/old.md (deleted, -1)", Ansi.Red, Ansi.Bold)), raw)
      assert(raw.contains(Ansi.styled("- obsolete note", Ansi.Red)), raw)
      assert(raw.contains(Ansi.styled("note:       ", Ansi.Yellow, Ansi.Bold)), raw)

    // Press '2' to deny -> Deny.
    withDialogs("2", width = 100): (denyDialog, _) =>
      assertEquals(denyDialog.confirmSkill(preview), Decision.Deny)

    // Press '3' then type revision instructions -> Revise.
    withDialogs("3keep it shorter\r", width = 100): (reviseDialog, _) =>
      assertEquals(reviseDialog.confirmSkill(preview), Decision.Revise("keep it shorter"))

  test("skill approval dialog too tall for the window warns and opens cursor on Deny"):
    val tallPreview = SkillRequest(
      id = "s1",
      name = "big",
      isUpdate = false,
      displayDir = ".atc/skills/big/",
      disableModelInvocation = false,
      reason = "",
      files = List(
        SkillFile(
          relativePath = "SKILL.md",
          action = "create",
          addedLines = 40,
          removedLines = 0,
          lines = (1 to 40).map(i => SkillLine("added", s"Instruction line $i")).toList,
        )
      ),
      notes = Nil,
    )
    withDialogs("\r"): (d, out) =>
      assertEquals(d.confirmSkill(tallPreview), Decision.Deny)
      assert(written(out).contains("the top lines scrolled out of view"), written(out))

  test("a permission request nobody answers counts down, then is auto-rejected as timed out"):
    val clock = AtomicLong(0L)
    val done = CountDownLatch(1)
    withOpenDialogs(): (d, _, out) =>
      val driver = Background.start("atc-test-away"):
        var steps = 0
        while steps < 3 && done.getCount > 0 do
          Thread.sleep(250)
          clock.addAndGet(1.minute.toNanos)
          steps += 1
      try
        val countdown = Countdown(150.seconds, () => clock.get)
        assertEquals(d.permission(exec(List("npm test"), "run the tests"), Some(countdown)), Decision.TimedOut)
        val text = written(out)
        val first = "Esc deny · auto-reject in 2 min 30 s"
        assert(text.contains(first), text)
        val ticks = text.slice(text.indexOf(first) + first.length, text.indexOf("→ auto-rejected"))
        assert(ticks.contains("30 s"), text)
        assert(text.contains("→ auto-rejected: no answer within 2 min 30 s"), text)
        assert(text.contains(Ansi.ShowCursor), "the menu restored the cursor")
      finally
        done.countDown()
        driver.join(2000)

  test("any input except the terminal losing focus stops the countdown, and the request then waits"):
    def decide(input: String, stops: Boolean): Decision =
      val clock = AtomicLong(0L)
      val countdown = Countdown(10.seconds, () => clock.get)
      val done = CountDownLatch(1)
      withOpenDialogs(enterDelayNanos = 10_000_000_000L): (d, terminal, _) =>
        val driver = Background.start("atc-test-stop"):
          Thread.sleep(150)
          if input.nonEmpty then terminal.send(input)
          Thread.sleep(150)
          clock.set(1.minute.toNanos)
          if stops then
            Thread.sleep(300)
            terminal.send("\u001b")
        try d.permission(exec(List("npm test"), "run the tests"), Some(countdown))
        finally
          done.countDown()
          driver.join(2000)
    assertEquals(decide("\u001b[B", stops = true), Decision.Deny, "Down")
    assertEquals(decide("y", stops = true), Decision.Deny, "text")
    assertEquals(decide("\r", stops = true), Decision.Deny, "an early Enter")
    assertEquals(decide("\u001b[200~npm test\u001b[201~", stops = true), Decision.Deny, "a paste")
    assertEquals(decide("\u001b[I", stops = true), Decision.Deny, "the terminal gaining focus")
    assertEquals(decide("", stops = false), Decision.TimedOut, "no input")
    assertEquals(decide("\u001b[O", stops = false), Decision.TimedOut, "the terminal losing focus")

  test("a plain terminal names the auto-reject limit, and an unanswered reply times out cleanly"):
    val clock = AtomicLong(0L)
    val done = CountDownLatch(1)
    withOpenDialogs(plain = true): (d, _, out) =>
      val driver = Background.start("atc-test-plain-away"):
        Thread.sleep(200)
        clock.addAndGet(1.minute.toNanos)
      try
        val countdown = Countdown(45.seconds, () => clock.get)
        assertEquals(d.permission(exec(List("npm test"), "run the tests"), Some(countdown)), Decision.TimedOut)
        val text = written(out)
        assert(text.contains("type instructions (auto-reject in 45 s): "), text)
        assert(text.contains("→ auto-rejected: no answer within 45 s"), text)
      finally
        done.countDown()
        driver.join(2000)
    withDialogs("s\r", plain = true): (answered, _) =>
      val countdown = Countdown(45.seconds)
      assertEquals(answered.permission(exec(List("npm test"), "run the tests"), Some(countdown)), Decision.AllowSession)

  test("a countdown shows whole seconds left, rounded up, and once stopped never runs out"):
    val clock = AtomicLong(0L)
    val countdown = Countdown(5.seconds, () => clock.get)
    assertEquals((countdown.secondsLeft, countdown.expired), (5L, false))
    clock.set(4_000_000_001L)
    assertEquals((countdown.secondsLeft, countdown.expired), (1L, false))
    clock.set(5_000_000_000L)
    assertEquals((countdown.secondsLeft, countdown.expired), (0L, true))
    countdown.stop()
    assert(!countdown.expired && !countdown.running)

  test("a skill approval dialog also honors an auto-reject countdown"):
    val clock = AtomicLong(0L)
    val preview = SkillRequest(
      id = "s1",
      name = "lint",
      isUpdate = false,
      displayDir = ".atc/skills/lint/",
      disableModelInvocation = false,
      reason = "Add lint skill",
      files = List(SkillFile("SKILL.md", "create", 1, 0, List(SkillLine("added", "Run lint")))),
      notes = Nil,
    )
    withOpenDialogs(): (d, _, out) =>
      val driver = Background.start("atc-test-skill-away"):
        Thread.sleep(200)
        clock.addAndGet(2.minutes.toNanos)
      try
        val countdown = Countdown(60.seconds, () => clock.get)
        assertEquals(d.confirmSkill(preview, Some(countdown)), Decision.TimedOut)
        assert(written(out).contains("→ auto-rejected: no answer within 1 min 0 s"), written(out))
      finally driver.join(2000)

  test("network permission dialogs allow editing URLs before approving and drop edits on deny"):
    val netReq = PermissionRequest(
      id = "p-net",
      kind = "network",
      title = "Network access",
      reason = "read ATC docs",
      details = List("reason: read ATC docs", "host 1: github.com", "host 2: raw.githubusercontent.com"),
      saveTarget = Some(".atc/config.json"),
      hosts = Some(List("github.com", "raw.githubusercontent.com")),
    )
    // Option 5 is "Edit URLs / narrow scope" (1=Once, 2=Session, 3=Always, 4=Deny, 5=Edit, 6=Revise);
    // enter narrowed URLs, then pick option 3 (Always allow).
    withDialogs("5https://github.com/lampepfl/atc, https://raw.githubusercontent.com/lampepfl/atc\r3", width = 100):
      (d, out) =>
        assertEquals(
          d.permissionAnswer(netReq),
          PermissionDecision(
            Decision.AllowAlways,
            Some(List("https://github.com/lampepfl/atc", "https://raw.githubusercontent.com/lampepfl/atc")),
          ),
        )
        assert(written(out).contains("targets: https://github.com/lampepfl/atc"), written(out))

    // Empty edit returns to the Edit row (Enter does not approve), then Esc denies without edited hosts.
    withDialogs("5\r\u001b", width = 100): (d, _) =>
      assertEquals(d.permissionAnswer(netReq), PermissionDecision(Decision.Deny, None))

    // Editing then denying discards the edited hosts.
    withDialogs("5https://github.com/lampepfl/atc\r4", width = 100): (d, _) =>
      assertEquals(d.permissionAnswer(netReq), PermissionDecision(Decision.Deny, None))
