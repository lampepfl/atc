package atc.commands

import atc.TestEnv
import atc.agent.SessionStore
import atc.config.{ConfigEdits, ModelConfig, ModelSpec}
import atc.skills.Skill

import java.nio.file.{Files, Path}
import java.time.Instant

/** Unit tests for the formatting and startup choices of `ModelCommands`, `SkillCommands` and `SessionCommands`. */
class CommandsLogicSuite extends munit.FunSuite:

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

  test("the resume picker keeps this directory's checkpoint even after 20 newer saves"):
    val dir = TestEnv.tempDir("atc-resume")
    val current = dir.resolve("current.json").nn
    val saved = atc.agent.SessionSnapshot(Nil, Nil, List("first\nsecond " * 80), atc.lib.TaskNotes(), Nil, "echo")
    SessionStore.write(current, saved)
    Files.setLastModifiedTime(current, java.nio.file.attribute.FileTime.fromMillis(1000))
    for i <- 1 to 20 do SessionStore.write(dir.resolve(s"$i.json").nn, saved)
    val sessions = SessionCommands.listOrdered(current)
    assertEquals(sessions.size, 20)
    assertEquals(sessions.head._1.path, current)
    assertEquals(sessions.filter(_._2), sessions.take(1))
    val detail = SessionCommands.describeSaved(saved, current)
    assert(detail.contains("first second") && !detail.contains('\n') && detail.endsWith("…"))
    Files.writeString(current, "broken")
    assertEquals(SessionCommands.listOrdered(current).count(!_._2), 20)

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

  test("MenuUi.menuLoop clamps cursor on shrinking entries and exits when empty"):
    val items = scala.collection.mutable.ListBuffer("a", "b", "c")
    val initials = scala.collection.mutable.ListBuffer.empty[Int]
    val picks = scala.collection.mutable.Queue(Some(2), Some(1), Some(0))
    val ui = new MenuUi:
      def menusAvailable: Boolean = true
      def chooseIndex(title: String, options: List[String], initial: Int): Option[Int] =
        initials += initial
        picks.dequeue()
      def chooseMany(title: String, options: List[String], checked: Set[Int]): Option[Set[Int]] = None
      def confirm(question: String): Boolean = false
      def askText(question: String): Option[String] = None
      def askSecret(question: String): Option[String] = None
      def println(text: String): Unit = ()
      def info(text: String): Unit = ()
      def success(text: String): Unit = ()
      def warn(text: String): Unit = ()
      def error(text: String): Unit = ()
    ui.menuLoop("Items", exitWhenEmpty = true)(() => items.toList.map(x => x -> (() => { val _ = items -= x })))
    assertEquals(initials.toList, List(0, 1, 0))
    assert(items.isEmpty)
