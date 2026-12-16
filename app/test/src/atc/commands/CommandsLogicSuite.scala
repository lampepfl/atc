package atc.commands

import atc.{App, Cli, TestEnv, TestImages}
import atc.agent.{SessionSnapshot, SessionStore}
import atc.config.{ConfigEdits, ModelConfig, ModelSpec}
import atc.lib.{TaskNotes, Todo, TodoStatus}
import atc.llm.{ImageInput, Images, Msg, ToolCall, ToolResult}
import atc.perms.{ScopeId, SessionGrant}
import atc.skills.Skill
import atc.ui.{Ansi, TestTerminal, Tui}

import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.time.Instant

/** Unit tests for command logic: `/perms revoke` single-numbering, `ImageCommands` atomic clear
  * and shared capacity, and `ModelCommands` / `SkillCommands` / `SessionCommands` pure formatting. */
class CommandsLogicSuite extends munit.FunSuite:

  private def writeTempConfig(dir: Path): Path =
    val cfg = dir.resolve("test-config.json").nn
    Files.writeString(
      cfg,
      """{
        |  "providers": { "testecho": { "api": "echo", "models": { "echo": { "name": "echo" } } } },
        |  "model": "testecho/echo",
        |  "files": [{ "path": ".", "access": "rw" }]
        |}""".stripMargin,
    )
    cfg

  private def writeTinyPng(path: Path): Path =
    Files.write(path, TestImages.pngBytes(2, 2))
    path

  private def withTestApp[A](input: String = "")(body: (App, ByteArrayOutputStream) => A): A =
    val dir = TestEnv.tempDir("atc-cmd-app").toRealPath().nn
    val cfg = writeTempConfig(dir)
    val out = ByteArrayOutputStream()
    val terminal = TestTerminal(
      width = 100,
      height = 24,
      input = ByteArrayInputStream(input.getBytes(UTF_8)),
      output = out,
    )
    val tui = Tui.onTerminal(terminal, dir.resolve("history").nn, enterDelayNanos = 0L)
    val app = App(
      Cli.Args(cwd = dir, config = Some(cfg), approveAll = true),
      tui,
    )
    try body(app, out)
    finally
      app.sandbox.close()
      app.models.close()
      tui.close()

  test("/perms revoke menu renders single numbering (no `1. 1.`) and revokes the selected grant"):
    // Press '2' to revoke the second grant cleanly via ListMenu's built-in 1..N numbering.
    withTestApp("2"): (app, out) =>
      // With approveAll = true, requests install session grants cleanly via the policy API.
      app.policy.requestExec(ScopeId.Base, List("echo hi"), "run echo")
      app.policy.requestNet(ScopeId.Base, List("docs.scala-lang.org"), "read docs")
      assertEquals(app.policy.sessionGrants.size, 2)

      val status = StatusCommands(app)
      status.permissions("revoke")

      val plain = Ansi.Sgr.replaceAllIn(out.toString(UTF_8), "")
      assert(!plain.contains("1. 1."), s"menu must not double-number entries:\n$plain")
      assert(!plain.contains("2. 2."), s"menu must not double-number entries:\n$plain")
      assert(plain.contains("1. commands: echo hi"), plain)
      assert(plain.contains("2. hosts: docs.scala-lang.org"), plain)
      assertEquals(app.policy.sessionGrants, List(SessionGrant.Command("echo hi")))

  test("ImageCommands.clearStaged atomically returns the cleared count and shares remainingImageSlots"):
    withTestApp(): (app, _) =>
      val cmds = Commands(app)
      val imgCmds = cmds.imageCommands
      val png = writeTinyPng(app.cwd.resolve("shot.png").nn)

      // Wire capacity directly as App.run does and stage 2 images.
      app.tui.remainingImageSlots = () => imgCmds.remainingImageSlots()
      imgCmds.stageCliImages(List(png, png))
      assertEquals(imgCmds.stagedCount, 2)
      assertEquals(imgCmds.remainingImageSlots(), Images.MaxImagesPerMessage - 2)
      assertEquals(app.tui.remainingImageSlots(), Images.MaxImagesPerMessage - 2)

      // Exceeding remaining slots via handlePastedPaths fails cleanly.
      val manyPaths = List.fill(Images.MaxImagesPerMessage - 1)(png.toString).mkString(" ")
      val rejected = imgCmds.handlePastedPaths(manyPaths)
      assert(rejected.exists(_.isLeft), s"expected capacity rejection, got $rejected")

      // Atomic clearStaged returns exact count once, then 0.
      assertEquals(imgCmds.clearStaged(), 2)
      assertEquals(imgCmds.clearStaged(), 0)
      assertEquals(imgCmds.stagedCount, 0)
      assertEquals(imgCmds.remainingImageSlots(), Images.MaxImagesPerMessage)

  test("ImageCommands.describe formats dimensions, media type, and byte size"):
    val withDims = ImageInput("image/png", "AA", label = "shot.png", width = 1280, height = 720, byteSize = 2048)
    assertEquals(ImageCommands.describe(withDims), "shot.png (image/png, 1280x720, 2 KB)")
    val bare = ImageInput("image/jpeg", "AA", label = "clip", width = 0, height = 0, byteSize = 0)
    assertEquals(ImageCommands.describe(bare), "clip (image/jpeg)")

  test("ModelCommands.formatRows aligns display names, optional model IDs, and active roles"):
    def spec(alias: String, modelId: String, displayName: Option[String] = None): ModelSpec =
      ModelSpec("p", alias, "echo", modelId, None, None, ModelConfig(displayName = displayName))
    val specs = List(
      spec("fast", "model-fast-v1", Some("Fast")),
      spec("smart-long", "smart-long"),
      spec("alias", "underlying-id"),
    )
    val normal = ModelCommands.formatRows(specs, agentRef = "p/fast", classifiedRef = Some("p/fast"))
    val marked = ModelCommands.formatRows(
      specs,
      "p/fast",
      None,
      unavailable = m =>
        Option.when(m.alias == "fast")("not listed by provider")
    )
    assert(marked.head.endsWith("[agent, unavailable (not listed by provider)]"))
    assertEquals(marked.tail, normal.tail)
    assertEquals(
      normal,
      List(
        "p/fast        Fast  [agent, classified]",
        "p/smart-long",
        "p/alias",
      ),
    )
    val withIds =
      ModelCommands.formatRows(specs, agentRef = "p/smart-long", classifiedRef = Some("p/alias"), showModelId = true)
    assertEquals(
      withIds,
      List(
        "p/fast        Fast (model-fast-v1)",
        "p/smart-long  [agent]",
        "p/alias       underlying-id  [classified]",
      ),
    )

  test("SkillCommands formats menu rows, list output, and status tags consistently"):
    val cwd = TestEnv.tempDir("atc-skill-fmt").toRealPath().nn
    val globalSkill = Skill(
      name = "review",
      description = "Review diffs carefully",
      template = "check $ARGUMENTS",
      source = Skill.Source.Global,
      disableModelInvocation = true,
      dir = Some(cwd.resolve("global/review").nn),
      enabled = true,
    )
    val projectSkill = Skill(
      name = "review",
      description = "Project review override",
      template = "check",
      source = Skill.Source.Project,
      dir = Some(cwd.resolve(".atc/skills/review").nn),
      enabled = false,
    )
    val all = List(globalSkill, projectSkill)
    assertEquals(SkillCommands.statusTags(globalSkill, all), " [manual only]")
    assertEquals(SkillCommands.statusTags(projectSkill, all), " [shadowed by user skill]")

    val rowsWithTags = SkillCommands.formatMenuRows(all, all, maxDesc = 54, includeTags = true)
    assertEquals(rowsWithTags.size, 2)
    assert(rowsWithTags(0).contains("on ") && rowsWithTags(0).contains("[manual only]"), rowsWithTags(0))
    assert(rowsWithTags(1).contains("off") && rowsWithTags(1).contains("[shadowed by user skill]"), rowsWithTags(1))

    val rowsNoTags = SkillCommands.formatMenuRows(all, all, maxDesc = 50, includeTags = false)
    assert(!rowsNoTags(0).contains("[manual only]"), rowsNoTags(0))

    val listText = SkillCommands.formatList(all, cwd)
    assert(listText.contains("/review") && listText.contains("[manual only]"), listText)
    assertEquals(SkillCommands.formatList(Nil, cwd), SkillCommands.EmptyMessage)

  test("manual resume displays saved turns and replaces the title, tasks and temporary permissions"):
    withTestApp(): (app, out) =>
      val cmds = Commands(app)
      val saved = app.cwd.resolve("saved.json").nn
      val notes = TaskNotes("Finish the review", List("Keep it small"), List("Read the code"), List("Test it"))
      val todos = List(Todo("Review", TodoStatus.Done), Todo("Run tests", TodoStatus.InProgress))
      def turn(question: String, answer: String, result: String) = List(
        Msg.User(question),
        Msg.Assistant(answer, List(ToolCall("same", "run_scala", """{"code":"1 + 1"}""")), None),
        Msg.ToolResults(List(ToolResult("same", result, false))),
      )
      val history = turn("First question", "First reply", "First result") ++
        turn("Second question", "Second reply", "Second result") :+ Msg.Assistant("Done\u001b[2J", Nil, None)
      // A full set of pending notes must still fit after ATC adds its own restart reminders.
      val pending = List.tabulate(200)(i => s"saved note $i")
      val session = SessionSnapshot(
        history,
        pending,
        Nil,
        notes,
        todos,
        app.agent.model.ref,
        title = Some("Review session")
      )
      SessionStore.write(saved, session)
      cmds.run("/title Old title")
      app.host.restoreTaskState(TaskNotes(goal = "old goal"), List(Todo("old item")))
      val scope = app.policy.requestExec(ScopeId.Base, List("echo hi"), "run echo")
      assert(app.policy.sessionGrants.nonEmpty)
      val configured = app.policy.configPerm(app.cwd)
      out.reset()
      cmds.run(s"/resume $saved")
      val shown = Ansi.Sgr.replaceAllIn(out.toString(UTF_8), "")
      val ordered = List(
        "> First question",
        "First reply",
        "/output 1",
        "> Second question",
        "Second reply",
        "/output 2",
        "Finish the review",
        "Run tests"
      )
      val positions = ordered.map(shown.indexOf(_))
      assert(positions.forall(_ >= 0) && positions == positions.sorted, shown)
      assert(shown.replace("\r\n", "\n").endsWith("replayed.\n\n"), shown)
      assert(!shown.contains("\u001b[2J"), "saved control sequences must not reach the terminal")
      assertEquals(app.tui.customTitle, session.title)
      assertEquals(app.host.currentTaskState, (notes, todos))
      assertEquals(app.agent.history, history)
      assertEquals(app.agent.snapshot.pendingNotes, pending)
      assertEquals(app.policy.sessionGrants, Nil)
      assertEquals(app.policy.configPerm(app.cwd), configured)
      intercept[SecurityException](app.policy.requireScopeOpen(scope))
      out.reset()
      cmds.run("/output 1")
      assert(out.toString(UTF_8).contains("First result"))
      out.reset()
      cmds.run("/output last")
      assert(out.toString(UTF_8).contains("Second result"))
      val copy = app.cwd.resolve("copy.json").nn
      cmds.run(s"/save $copy")
      val resaved = SessionStore.read(copy)
      assertEquals(resaved.title, session.title)
      assertEquals(resaved.pendingNotes, pending)
      val legacy = app.cwd.resolve("legacy.json").nn
      SessionStore.write(legacy, session.copy(title = None, task = TaskNotes(), todos = Nil))
      cmds.run(s"/resume $legacy")
      assertEquals(app.tui.customTitle, None)
      assertEquals(app.host.currentTaskState, (TaskNotes(), Nil))

  test("startup only prompts for a usable checkpoint and a fresh start preserves it"):
    val path = TestEnv.tempDir("atc-startup").resolve("last.json").nn
    val warnings = scala.collection.mutable.ListBuffer.empty[String]
    def load(mode: String, answer: => Boolean = fail("unexpected prompt")) =
      SessionCommands.startupSession(path, mode, msg => warnings += msg)(_ => answer)
    assertEquals(load("resume"), None)
    assertEquals(load("ask"), None)
    val empty = atc.agent.SessionSnapshot(Nil, Nil, Nil, atc.lib.TaskNotes(), Nil, "echo/echo")
    SessionStore.checkpoint(path, empty)
    assertEquals(load("ask"), None)
    assertEquals(load("resume"), None)
    val saved = empty.copy(history = List(atc.llm.Msg.User("continue this")))
    SessionStore.checkpoint(path, saved)
    assertEquals(load("RESUME"), Some(saved))
    assertEquals(load("ask", true), Some(saved))
    assertEquals(load("ask", false), None)
    assertEquals(load("fresh"), None)
    assertEquals(SessionStore.read(path), saved)
    Files.writeString(path, "broken")
    assertEquals(load("fresh"), None)
    assert(warnings.isEmpty)
    assertEquals(load("resume"), None)
    assertEquals(warnings.size, 1)

  test("SessionCommands.formatEntry handles empty previews and surrogate-safe truncation"):
    val now = Instant.parse("2026-12-01T12:00:00Z").nn
    val emptySummary = SessionStore.Summary(
      path = Path.of("s.json").nn,
      savedAt = now.minusSeconds(30).nn,
      cwd = None,
      model = "echo/echo",
      messages = 1,
      goal = "",
      lastRequest = "",
    )
    assertEquals(
      SessionCommands.formatEntry(emptySummary, isCurrentDirectory = false, now = now),
      "just now · 1 msg · echo/echo · (no request)",
    )
    val longEmoji = emptySummary.copy(goal = "🚀" * 30, cwd = Some("C:\\Users\\dev\\proj\\"))
    val formatted = SessionCommands.formatEntry(longEmoji, isCurrentDirectory = false, now = now)
    assert(formatted.startsWith("[proj] "), formatted)
    assert(formatted.endsWith("…"), formatted)
    // 48-char cap including ellipsis leaves 47 UTF-16 units = 23 complete surrogate-pair rockets without splitting.
    assert(formatted.contains("🚀" * 23 + "…"), formatted)

  test("SlashCommand.splitFirst, resolve, and section metadata stay consistent"):
    assertEquals(SlashCommand.splitFirst("  /model   gpt-5   extra  "), ("/model", "gpt-5   extra"))
    assertEquals(SlashCommand.splitFirst("/help"), ("/help", ""))
    assertEquals(SlashCommand.resolve("/EXIT"), Some(SlashCommand.Quit))
    assertEquals(SlashCommand.resolve("/unknown"), None)
    assertEquals(SlashCommand.Help.section, SlashCommand.Section.ToolsBackground)
    assertEquals(SlashCommand.Model.section, SlashCommand.Section.ModelsConfig)
    assertEquals(SlashCommand.Perms.section, SlashCommand.Section.SandboxPerms)
    assertEquals(SlashCommand.Memory.section, SlashCommand.Section.SessionContext)

  test("ConfigEdits.display formats relative paths under cwd and display paths outside"):
    val dir = TestEnv.tempDir("atc-cfgedits").toRealPath().nn
    val inside = dir.resolve(".atc/config.json").nn
    val outside = TestEnv.tempDir("atc-cfgedits-out").toRealPath().nn.resolve("config.json").nn
    assertEquals(ConfigEdits.display(dir, inside), ".atc/config.json")
    assert(!ConfigEdits.display(dir, outside).startsWith(".."), ConfigEdits.display(dir, outside))
