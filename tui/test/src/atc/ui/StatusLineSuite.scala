package atc.ui

import atc.agent.StreamRate

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets.UTF_8

/** The window title and the footer. */
class StatusLineSuite extends munit.FunSuite:
  test("the window title is one line"):
    val out = ByteArrayOutputStream()
    val screen = TestTerminal.screen(output = out)
    val status = StatusLine(screen, () => false, () => false, () => 0)
    screen.frame(status.setTitle(Some("atc · a\nb\tc")))
    assert(out.toString(UTF_8).contains("\u001b]0;atc · a b c\u0007"), out.toString(UTF_8))

  test("the title also names the tmux window, when it changes; without one, neither is touched"):
    val out = ByteArrayOutputStream()
    val screen = TestTerminal.screen(output = out)
    val named = scala.collection.mutable.Buffer[String]()
    val run: List[String] => Option[String] =
      case "display-message" :: _ => Some("1")
      case "rename-window" :: arguments => named += arguments.last; Some("")
      case _ => Some("")
    var busy = false
    val status = StatusLine(screen, () => busy, () => false, () => 0, Some(TmuxWindow("%1", run, _.run())))
    def titles(): List[String] =
      val sent = "\u001b\\]0;([^\u0007]*)\u0007".r.findAllMatchIn(out.toString(UTF_8)).map(_.group(1).nn).toList
      out.reset()
      sent

    // Before the config says whether the tab is named, and when it says no.
    screen.frame(status.setContext("model"))
    screen.frame(status.setTitle(None))
    assertEquals(titles(), Nil)
    assertEquals(named.toList, Nil)
    screen.frame(status.setTitle(Some("atc · project")))
    screen.frame(status.refresh())
    busy = true
    screen.frame(status.beginTurn())
    screen.frame(status.setOperation("reasoning"))
    busy = false
    screen.frame(status.setTitle(Some("my tab")))
    val expected = List("atc · project", "● atc · project", "my tab")
    assertEquals(titles(), expected)
    assertEquals(named.toList, expected)

  test("a terminal that cannot draw a footer gets none, so the spinner shows progress"):
    val vt52 = new TestTerminal((80, 24), ByteArrayOutputStream(), hasScrollRegion = false)
    val screen = Screen(vt52, Glyphs.unicode)
    assert(!StatusLine(screen, () => false, () => false, () => 0).shown)
    assert(StatusLine(TestTerminal.screen(), () => false, () => false, () => 0).shown)

  test("the footer names the live processes and monitors after the context, when there are any"):
    val status = StatusLine(TestTerminal.screen(), () => false, () => false, () => 0)
    status.setContext("full · echo · proj")
    assertEquals(status.label, "full · echo · proj")
    status.background = (2, 1)
    assertEquals(status.label, "full · echo · proj · 2 processes · 1 monitor")
    status.background = (1, 0)
    assertEquals(status.label, "full · echo · proj · 1 process")
    status.background = (0, 3)
    assertEquals(status.label, "full · echo · proj · 3 monitors")

  test("the footer right-aligns context usage, colors fields semantically, and hides ctx on drafts/hints"):
    val screen = TestTerminal.screen(width = 80)
    var busy = false
    val status = StatusLine(screen, () => busy, () => false, () => 0)
    status.setContext("full", "echo", "proj")
    status.contextUsage = Some(46_000L -> Some(200_000))
    assertEquals(Screen.displayWidth(status.label), 79)
    assert(status.label.startsWith("full · echo · proj  "), status.label)
    assert(status.label.endsWith("  23% ctx"), status.label)
    assertEquals(Screen.displayWidth(status.renderedLabel), 79)
    assert(status.renderedLabel.contains(Ansi.styled("full", Ansi.Yellow)), status.renderedLabel)
    assert(status.renderedLabel.contains(Ansi.styled("echo", Ansi.Cyan)), status.renderedLabel)
    assert(status.renderedLabel.contains(Ansi.styled("proj", Ansi.Dim)), status.renderedLabel)
    assert(status.renderedLabel.endsWith(Ansi.styled("23% ctx", Ansi.Green)), status.renderedLabel)

    status.setContext("read-only", "echo", "proj")
    assert(status.renderedLabel.contains(Ansi.styled("read-only", Ansi.Green)), status.renderedLabel)

    status.contextUsage = Some(150_000L -> Some(200_000))
    assertEquals(Screen.displayWidth(status.label), 79)
    assert(status.label.endsWith("  75% ctx"), status.label)
    assertEquals(Screen.displayWidth(status.renderedLabel), 79)
    assert(status.renderedLabel.endsWith(Ansi.styled("75% ctx", Ansi.Yellow)), status.renderedLabel)

    status.contextUsage = Some(184_000L -> Some(200_000))
    assertEquals(Screen.displayWidth(status.renderedLabel), 79)
    assert(status.renderedLabel.endsWith(Ansi.styled("92% ctx", Ansi.Red, Ansi.Bold)), status.renderedLabel)

    status.setContext("full · echo · proj")
    status.contextUsage = Some(12_000L -> None)
    status.expandedView = true
    assertEquals(Screen.displayWidth(status.label), 79)
    assert(status.label.startsWith("full · echo · proj · expanded  "), status.label)
    assert(status.label.endsWith("  ~12k ctx"), status.label)
    assert(status.renderedLabel.contains(Ansi.styled("expanded", Ansi.Dim)), status.renderedLabel)
    assert(status.renderedLabel.endsWith(Ansi.styled("~12k ctx", Ansi.Dim)), status.renderedLabel)

    // Active turns keep context usage pinned on the right edge and style the spinner.
    busy = true
    status.beginTurn()
    status.setOperation("reasoning")
    assertEquals(Screen.displayWidth(status.label), 79)
    assert(status.label.endsWith("  ~12k ctx"), status.label)
    assertEquals(Screen.displayWidth(status.renderedLabel), 79)
    assert(status.renderedLabel.contains(Ansi.sgr(Ansi.Cyan, Ansi.Bold)), status.renderedLabel)

    // Drafts and pop-up key hints replace the footer without a right-aligned ctx badge.
    status.draft = "stop there"
    assertEquals(status.label, "Update: stop there · Enter send · Esc clear")
    assert(status.renderedLabel.contains(Ansi.styled("Update:", Ansi.Cyan, Ansi.Bold)), status.renderedLabel)
    status.draft = ""
    status.withHint("↑↓ select · Enter confirm"):
      assertEquals(status.label, "↑↓ select · Enter confirm")

  test("live speed sits beside context, expires on a stall and clears between responses"):
    var now = 0L
    val status = StatusLine(TestTerminal.screen(), () => true, () => false, () => 0, streamRate = StreamRate(() => now))
    status.beginTurn()
    status.setOperation("reasoning", "first chunk")
    assert(!status.label.contains("tok/s"), status.label)
    now += 500_000_000L
    status.setOperation("responding", "x" * 240)
    assert(status.label.endsWith("  120 tok/s"), status.label)
    status.contextUsage = Some(46_000L -> Some(200_000))
    assertEquals(Screen.displayWidth(status.renderedLabel), 79)
    assert(status.label.endsWith("  120 tok/s · 23% ctx"), status.label)
    now += 2_000_000_000L
    assert(!status.label.contains("tok/s"), status.label)
    status.setOperation("responding", "resumed")
    now += 500_000_000L
    status.setOperation("responding", "x" * 80)
    assert(status.label.endsWith("  40 tok/s · 23% ctx"), status.label)
    status.endStream()
    assert(!status.label.contains("tok/s"), status.label)

  test("narrow footers keep context when speed would crowd out the operation"):
    var now = 0L
    val screen = TestTerminal.screen(width = 20)
    val status = StatusLine(screen, () => true, () => false, () => 0, streamRate = StreamRate(() => now))
    status.beginTurn()
    status.contextUsage = Some(46_000L -> Some(200_000))
    status.setOperation("reasoning", "first")
    now += 500_000_000L
    status.setOperation("reasoning", "x" * 240)
    assertEquals(Screen.displayWidth(status.renderedLabel), 19)
    assert(status.label.endsWith("  23% ctx"), status.label)
    assert(!status.label.contains("tok/s"), status.label)

  test("a long left footer truncates to preserve the right-aligned context badge, and drops it on tiny terminals"):
    val narrow = TestTerminal.screen(width = 36)
    val status = StatusLine(narrow, () => false, () => false, () => 0)
    status.setContext("full · anthropic/claude-sonnet · /very/long/project/path")
    status.contextUsage = Some(150_000L -> Some(200_000))
    assertEquals(Screen.displayWidth(status.label), 35)
    assert(status.label.contains("…  75% ctx"), status.label)
    assertEquals(Screen.displayWidth(status.renderedLabel), 35)
    assert(status.renderedLabel.endsWith(Ansi.styled("75% ctx", Ansi.Yellow)), status.renderedLabel)

    val tiny = TestTerminal.screen(width = 10)
    val tinyStatus = StatusLine(tiny, () => false, () => false, () => 0)
    tinyStatus.setContext("full · echo")
    tinyStatus.contextUsage = Some(46_000L -> Some(200_000))
    assertEquals(tinyStatus.label, "full · echo")

  test("a program status report encodes its message on one line"):
    val report = StatusLine.programStatus("blocked", "permission", "Run command\n(sbt test)")
    val msg = java.util.Base64.getEncoder.nn.encodeToString("Run command (sbt test)".getBytes(UTF_8))
    assertEquals(report, s"\u001b]7501;state=blocked:kind=permission:app=atc:msg=$msg\u0007")
    assertEquals(StatusLine.programStatus("idle", "", ""), "\u001b]7501;state=idle:app=atc\u0007")

  test("the program status follows the turn and is sent only when it changes"):
    val out = ByteArrayOutputStream()
    val screen = TestTerminal.screen(output = out)
    var busy = false
    var popup = false
    val status = StatusLine(screen, () => busy, () => popup, () => 0)
    def reports(): List[String] =
      val sent = "\u001b\\]7501;([^\u0007]*)\u0007".r.findAllMatchIn(out.toString(UTF_8)).map(_.group(1).nn).toList
      out.reset()
      sent
    def encoded(text: String) = java.util.Base64.getEncoder.nn.encodeToString(text.getBytes(UTF_8))

    screen.frame(status.setContext("model"))
    assertEquals(reports(), List("state=idle:app=atc"))
    busy = true
    screen.frame(status.beginTurn())
    screen.frame(status.refresh())
    assertEquals(reports(), List(s"state=working:app=atc:msg=${encoded("starting turn")}"))
    popup = true
    status.waitingFor = ("permission", "Run command")
    screen.frame(status.refreshTitle())
    assertEquals(reports(), List(s"state=blocked:kind=permission:app=atc:msg=${encoded("Run command")}"))
    popup = false
    busy = false
    screen.frame:
      status.turnEnded(Some(atc.agent.TurnOutcome.Finished -> "All tests pass"))
      status.refresh()
    assertEquals(reports(), List(s"state=done:app=atc:msg=${encoded("All tests pass")}"))
    screen.frame:
      status.turnEnded(Some(atc.agent.TurnOutcome.Interrupted -> "Interrupted after 3s"))
      status.refresh()
    assertEquals(reports(), List("state=idle:app=atc"))
    status.close()
    assertEquals(reports(), List("state=clear"))

  test("the footer pins the bottom row, handles resize and height 1 safely, and releases on close"):
    val (term, screen) = VirtualTerminal.screen(80, 24)
    val footer = Footer(screen)
    screen.frame(footer.draw("ready"))
    screen.frame(footer.draw("reasoning"))
    assertEquals(term.scrollRegion, (1, 23))
    assertEquals(term.bottomRow, "reasoning")
    assert(term.emulator.syncBalanced && term.emulator.syncCount == 2)
    assertEquals("\u001b\\[1;23r".r.findAllIn(term.rawOutput).size, 1, "the region is set once")

    // Resizing height re-establishes the scroll region and clears the old footer position.
    term.resize(80, 10)
    screen.frame:
      screen.resized()
      footer.resized()
      footer.draw("smaller")
    assertEquals(term.scrollRegion, (1, 9))
    assertEquals(term.bottomRow, "smaller")

    // Closing after resized() still lifts the scroll region cleanly.
    screen.frame:
      footer.resized()
      footer.close()
    assertEquals(term.scrollRegion, (1, 10))
    assertEquals(term.bottomRow, "")

    // Height 1 avoids invalid scroll regions like `[1;0r`.
    term.emulator.clearRaw()
    term.resize(80, 1)
    screen.frame:
      screen.resized()
      footer.draw("tiny")
    assert(!term.rawOutput.contains("[1;0r"), term.rawOutput)
