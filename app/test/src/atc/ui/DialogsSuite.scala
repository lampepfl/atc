package atc.ui

import atc.TestEnv
import atc.perms.{Decision, ExecRequest}
import atc.skills.{DiffLineKind, SkillDiffLine, SkillFileAction, SkillFilePreview, SkillWritePreview}

import java.io.{ByteArrayInputStream, ByteArrayOutputStream, InputStream}
import java.nio.charset.StandardCharsets.UTF_8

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
    withDialogsReading(ByteArrayInputStream(input.getBytes(UTF_8)), width, plain, enterDelayNanos)(body)

  private def withDialogsReading[A](
    source: InputStream,
    width: Int,
    plain: Boolean,
    enterDelayNanos: Long = 0L,
  )(body: (Dialogs, ByteArrayOutputStream) => A): A =
    val out = ByteArrayOutputStream()
    val terminal = TestTerminal(width, input = source, output = out)
    val screen = Screen(terminal, plain, Glyphs.unicode)
    val alerts = Alerts(terminal, plain = false, _ => ())
    val status = StatusLine(screen, () => true, () => true, () => 0)
    val prompt = PromptReader(screen, TestEnv.tempDir("atc-dialogs").resolve("history").nn, alerts)
    try body(Dialogs(screen, alerts, status, prompt, enterDelayNanos), out)
    finally
      status.close()
      alerts.close()
      terminal.close()

  private def written(out: ByteArrayOutputStream): String = Ansi.Sgr.replaceAllIn(out.toString(UTF_8), "")

  test("a stray Enter does not approve a permission request, and Esc is shown to deny"):
    // Generous delay so a busy CI runner never expires the guard before `\r` is read.
    withDialogs("\r", enterDelayNanos = 10_000_000_000L): (d, out) =>
      assertEquals(d.permission(ExecRequest(List("rm -rf build"), "clean the build")), Decision.Deny)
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
    val many = ExecRequest((1 to 40).map(i => s"tool$i --flag").toList, "run the build")
    withDialogs("\r"): (long, out) =>
      assertEquals(long.permission(many), Decision.Deny)
      assert(written(out).contains("the top lines scrolled out of view"), written(out))
    withDialogs("\r"): (short, shortOut) =>
      assertEquals(short.permission(ExecRequest(List("npm test"), "run the tests")), Decision.AllowOnce)
      assert(!written(shortOut).contains("scrolled out of view"), written(shortOut))

  test("after empty instructions the permission menu opens again on that row, not on Allow once"):
    // Up from the first row reaches the last, the instructions; Enter with nothing typed goes back
    // to the menu, where Enter must not allow the request.
    withDialogs("\u001b[A\r\r\ronly run the tests\r"): (d, _) =>
      assertEquals(d.permission(ExecRequest(List("npm test"), "run the tests")), Decision.Revise("only run the tests"))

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
        saveDialog.permission(ExecRequest(List("npm test"), "run tests"), saveTarget = Some(".atc/config.json")),
        Decision.AllowAlways,
      )
      assert(written(saveOut).contains("Always allow in this project (save to .atc/config.json)"), written(saveOut))

    withDialogs("4", width = 100): (denyDialog, _) =>
      assertEquals(
        denyDialog.permission(ExecRequest(List("npm test"), "run tests"), saveTarget = Some(".atc/config.json")),
        Decision.Deny,
      )

    // Control characters in saveTarget are escaped visibly.
    withDialogs("3", width = 100): (escapedDialog, escapedOut) =>
      assertEquals(
        escapedDialog.permission(
          ExecRequest(List("npm test"), "run tests"),
          saveTarget = Some("bad\u001b[31m\n/.atc/config.json")
        ),
        Decision.AllowAlways,
      )
      assert(written(escapedOut).contains("bad\\u001b[31m\\n/.atc/config.json"), written(escapedOut))

    // A tall prompt with saveTarget still opens on Deny.
    val many = ExecRequest((1 to 40).map(i => s"tool$i --flag").toList, "run the build")
    withDialogs("\r"): (tallDialog, _) =>
      assertEquals(tallDialog.permission(many, saveTarget = Some(".atc/config.json")), Decision.Deny)

    // Plain terminal accepts `a` when saveTarget is present and echoes confirmation.
    withDialogs("a\r", plain = true): (plainDialog, plainOut) =>
      assertEquals(
        plainDialog.permission(ExecRequest(List("npm test"), "run tests"), saveTarget = Some(".atc/config.json")),
        Decision.AllowAlways,
      )
      assert(written(plainOut).contains("[a]lways (save to .atc/config.json)"), written(plainOut))
      assert(written(plainOut).contains("allowed, and saved to the project config"), written(plainOut))

  test("permission dialogs support number shortcuts and highlight field labels and wildcard notes"):
    withDialogs("3"): (d, out) =>
      assertEquals(d.permission(ExecRequest(List("npm *"), "install deps")), Decision.Deny)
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
    val preview = SkillWritePreview(
      name = "review",
      isUpdate = true,
      displayDir = ".atc/skills/review/",
      disableModelInvocation = false,
      reason = "Tighten checklist",
      files = List(
        SkillFilePreview(
          relativePath = "SKILL.md",
          action = SkillFileAction.Update,
          addedLines = 1,
          removedLines = 1,
          lines = List(
            SkillDiffLine(DiffLineKind.Hunk, "@@ -4,3 +4,3 @@"),
            SkillDiffLine(DiffLineKind.Context, "Step 1: check types"),
            SkillDiffLine(DiffLineKind.Removed, "Step 2: skip tests"),
            SkillDiffLine(DiffLineKind.Added, "Step 2: run tests\u001b[31m"),
          ),
        ),
        SkillFilePreview(
          relativePath = "references/old.md",
          action = SkillFileAction.Delete,
          addedLines = 0,
          removedLines = 1,
          lines = List(SkillDiffLine(DiffLineKind.Removed, "obsolete note")),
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
      assert(raw.contains(Ansi.styled("+ Step 2: run tests\\u001b[31m", Ansi.Green)), raw)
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
    val tallPreview = SkillWritePreview(
      name = "big",
      isUpdate = false,
      displayDir = ".atc/skills/big/",
      disableModelInvocation = false,
      reason = "",
      files = List(
        SkillFilePreview(
          relativePath = "SKILL.md",
          action = SkillFileAction.Create,
          addedLines = 40,
          removedLines = 0,
          lines = (1 to 40).map(i => SkillDiffLine(DiffLineKind.Added, s"Instruction line $i")).toList,
        )
      ),
      notes = Nil,
    )
    withDialogs("\r"): (d, out) =>
      assertEquals(d.confirmSkill(tallPreview), Decision.Deny)
      assert(written(out).contains("the top lines scrolled out of view"), written(out))

  test("Dialogs.runApproval handles zero-delay approval, empty-revision retry, and cancellation"):
    def runWith(d: Dialogs): Decision =
      d.runApproval(
        choices = List(Menus.AllowOnce, Menus.DenyLabel, Menus.ReviseLabel),
        reviseNote = "Say what to adjust.",
        plainPrompt = "Approve? ",
        parsePlain = Menus.skillReply,
        mapChoice = { case Menus.AllowOnce => Decision.AllowOnce; case _ => Decision.Deny },
        echoLabel = { case Decision.AllowOnce => "ok"; case _ => "no" },
      )(1)

    withDialogs("\r")((d, _) => assertEquals(runWith(d), Decision.AllowOnce))
    withDialogs("\u001b")((d, _) => assertEquals(runWith(d), Decision.Deny))
    withDialogs("3\r\rkeep it brief\r")((d, _) => assertEquals(runWith(d), Decision.Revise("keep it brief")))
    withDialogs("y\r", plain = true): (plainD, plainOut) =>
      assertEquals(runWith(plainD), Decision.AllowOnce)
      assert(written(plainOut).contains("ok"), written(plainOut))
