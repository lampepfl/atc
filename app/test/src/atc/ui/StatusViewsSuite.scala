package atc.ui

import atc.agent.ContextManager
import atc.llm.TokenUsage
import atc.perms.{Access, FileRule, MemoryPattern, MemoryRule, Mode, PathPattern, Policy, SessionGrant}

import java.nio.file.Path

/** Unit tests for [[StatusViews]] (`/cost` and `/perms` TUI displays): Unicode/ASCII glyphs,
  * semantic colors, narrow terminal wrapping, and untrusted input sanitization. */
class StatusViewsSuite extends munit.FunSuite:
  private def plainText(lines: List[String]): List[String] =
    lines.map(Ansi.Sgr.replaceAllIn(_, ""))

  private val sampleUsage = List(
    "turns" -> TokenUsage(input = 39200, output = 4100, cacheRead = 29800),
    "prediction" -> TokenUsage(input = 2400, output = 180, cacheRead = 1400),
    "compaction" -> TokenUsage(input = 1200, output = 320, cacheRead = 0),
  )

  private val sampleBreakdown = ContextManager.ContextBreakdown(
    tokens = 48400L,
    fixedTokens = 14200L,
    historyTokens = 34200L,
    window = Some(200000),
    outputReserve = Some(25000L),
    calibration = 1.0,
  )

  private val projBase = Path.of("/proj").nn
  private val sampleSnapshot = Policy.Snapshot(
    fileRules = List(
      FileRule(
        PathPattern(".", projBase),
        Some(Access.Write),
        None,
        locked = false,
        grantsWithin = Some(projBase),
      ),
      FileRule(PathPattern("secrets/**", projBase), Some(Access.Read), Some(true), locked = false),
      FileRule(PathPattern("/etc/shadow", projBase), Some(Access.None), Some(true), locked = true),
    ),
    classifiedPatterns = List(".env", ".env.*", "*.pem", "*.key", "id_rsa"),
    commands = List("git status", "git diff *", "./mill *"),
    denyCommands = List("rm -rf /*", "sudo *"),
    hosts = List("api.github.com"),
    denyHosts = List("169.254.169.254"),
    environment = Some("PATH, HOME"),
    denyEnvironment = List("AWS_SECRET_ACCESS_KEY"),
    openScopes = 0,
    memoryRules = List(
      MemoryRule(MemoryPattern("project"), Some(Access.Write), None, projectOnly = true),
      MemoryRule(MemoryPattern("global/locked"), Some(Access.Read), None, locked = true),
    ),
    classifiedMemoryPatterns = List("secrets", "credentials"),
  )

  private val sampleGrants = List(
    SessionGrant.Command("./mill app.test"),
    SessionGrant.File(Path.of("../shared/spec.md").nn, Access.Read),
    SessionGrant.Memory("global/prefs", Access.Read),
    SessionGrant.Host("docs.scala-lang.org"),
  )

  test("/cost renders segmented context bar, semantic colors, and aligned per-purpose table"):
    val screen = TestTerminal.screen(width = 80)
    val lines = StatusViews.renderCost(screen, "anthropic/claude-sonnet-4-5", sampleUsage, 6, sampleBreakdown, 0.8)
    val text = plainText(lines).mkString("\n")

    assert(text.contains("Usage & Context"), text)
    assert(text.contains("anthropic/claude-sonnet-4-5"), text)
    assert(text.contains("24%"), text)
    assert(text.contains("48.4k / 200k est."), text)
    assert(text.contains("[healthy]"), text)
    assert(text.contains("▓") && text.contains("█") && text.contains("░") && text.contains("▒"), text)
    assert(text.contains("47.4k total"), text)
    assert(text.contains("6 tool calls"), text)
    assert(text.contains("cached 31,200 (73%)"), text)
    assert(text.contains("Purpose") && text.contains("turns") && text.contains("prediction"), text)
    assert(text.contains("auto-compact at 80%"), text)
    assert(lines.exists(_.contains(Ansi.styled("24%", Ansi.Green, Ansi.Bold))), lines.mkString("\n"))
    lines.foreach(l => assert(Screen.displayWidth(l) <= 79, s"width=${Screen.displayWidth(l)}: $l"))

  test("/cost warns at >=70% and alerts red at >=90%, and handles unknown contextWindow"):
    val screen = TestTerminal.screen(width = 80)
    val high = sampleBreakdown.copy(tokens = 184000L, historyTokens = 169800L)
    val highLines = StatusViews.renderCost(screen, "openai/gpt-5", sampleUsage.take(1), 1, high, 0.0)
    assert(plainText(highLines).mkString("\n").contains("[near limit]"))
    assert(plainText(highLines).mkString("\n").contains("auto-compact off"))
    assert(!plainText(highLines).mkString("\n").contains("Purpose"))
    assert(highLines.exists(_.contains(Ansi.styled("92%", Ansi.Red, Ansi.Bold))))

    val unbounded = sampleBreakdown.copy(window = None, outputReserve = None)
    val unbLines = StatusViews.renderCost(screen, "ollama/qwen", sampleUsage.take(1), 0, unbounded, 0.8)
    val unbText = plainText(unbLines).mkString("\n")
    assert(unbText.contains("no contextWindow configured"), unbText)
    assert(unbText.contains("~48.4k"), unbText)

  test("/cost supports ASCII plain mode and narrow 46-column terminals"):
    val asciiScreen = Screen(TestTerminal(width = 80), plain = true, Glyphs.ascii)
    val asciiLines = StatusViews.renderCost(asciiScreen, "anthropic/claude", sampleUsage, 6, sampleBreakdown, 0.8)
    assert(asciiLines.forall(_.forall(_ < 128)), asciiLines.mkString("\n"))
    assert(asciiLines.forall(!_.contains("\u001b[")), "plain screen emits no ANSI escapes")
    assert(asciiLines.exists(_.contains("[=")), asciiLines.mkString("\n"))

    val narrow = TestTerminal.screen(width = 46)
    val narrowLines =
      StatusViews.renderCost(narrow, "anthropic/claude-sonnet-4-5", sampleUsage, 6, sampleBreakdown, 0.8)
    narrowLines.foreach(l => assert(Screen.displayWidth(l) <= 45, s"width=${Screen.displayWidth(l)}: $l"))

  test("/perms renders mode, grants, colored file badges, classified patterns, commands, network, and env"):
    val screen = TestTerminal.screen(width = 80)
    val lines = StatusViews.renderPermissions(screen, Mode.Local, sampleSnapshot, sampleGrants, approveAll = true)
    val text = plainText(lines).mkString("\n")

    assert(text.contains("Permissions"), text)
    assert(text.contains("local"), text)
    assert(text.contains("Auto-approve (--approve-all)"), text)
    assert(text.contains("Session grants (4)"), text)
    assert(text.contains("[cmd]") && text.contains("./mill app.test"), text)
    assert(text.contains("[read]") && text.contains("../shared/spec.md"), text)
    assert(text.contains("[mem:read]") && text.contains("global/prefs"), text)
    assert(text.contains("[net]") && text.contains("docs.scala-lang.org"), text)
    assert(text.contains("Memory") && text.contains("global/locked") && text.contains("classified (2): secrets"), text)
    assert(text.contains("[write]") && text.contains("project"), text)
    assert(text.contains("[classified]") && text.contains("[locked]") && text.contains("[none]"), text)
    assert(text.contains("classified (5): .env"), text)
    assert(text.contains("blocked by local mode"), text)
    assert(text.contains("rm -rf /*") && text.contains("169.254.169.254"), text)
    assert(text.contains("Environment") && text.contains("AWS_SECRET_ACCESS_KEY"), text)
    assert(lines.exists(_.contains(Ansi.styled("[classified]", Ansi.Magenta))), lines.mkString("\n"))
    assert(lines.exists(_.contains(Ansi.styled("[write]", Ansi.Cyan))), lines.mkString("\n"))
    lines.foreach(l => assert(Screen.displayWidth(l) <= 79, s"width=${Screen.displayWidth(l)}: $l"))

  test("/perms supports ASCII plain mode, narrow terminals, and sanitizes untrusted escapes"):
    val asciiScreen = Screen(TestTerminal(width = 80), plain = true, Glyphs.ascii)
    val asciiLines = StatusViews.renderPermissions(asciiScreen, Mode.ReadOnly, sampleSnapshot, Nil)
    assert(asciiLines.forall(_.forall(_ < 128)), asciiLines.mkString("\n"))
    assert(asciiLines.forall(!_.contains("\u001b[")), "plain screen emits no ANSI escapes")
    assert(asciiLines.mkString("\n").contains("blocked by read-only mode"))
    assert(asciiLines.mkString("\n").contains("Session grants  none"))

    val evilSnapshot = sampleSnapshot.copy(
      commands = List("echo \u001b[31mevil\u202e"),
      hosts = List("bad\u0007host.example"),
    )
    val narrow = TestTerminal.screen(width = 44)
    val narrowLines = StatusViews.renderPermissions(narrow, Mode.Full, evilSnapshot, sampleGrants)
    val plainNarrow = plainText(narrowLines).mkString("\n")
    assert(!plainNarrow.contains("\u001b"), plainNarrow)
    assert(!plainNarrow.contains("\u0007"), plainNarrow)
    assert(!plainNarrow.contains("\u202e"), plainNarrow)
    narrowLines.foreach(l => assert(Screen.displayWidth(l) <= 43, s"width=${Screen.displayWidth(l)}: $l"))
