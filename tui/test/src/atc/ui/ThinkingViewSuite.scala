package atc.ui

/** Unit tests for [[ThinkingView]]: compact live window, collapse to summary, expanded/plain
  * streaming, Ctrl-O detach/re-render toggling, and narrowing-resize cleanup. */
class ThinkingViewSuite extends munit.FunSuite:

  test("compact view shows a bounded 5-line live window and collapses to a duration summary on end"):
    val (term, screen) = VirtualTerminal.screen(80, 14)
    val view = ThinkingView(screen, () => false, () => screen.blankLine())
    val lines = (1 to 8).map(i => s"step $i").mkString("\n")
    screen.frame:
      view.delta(lines)
      view.flushPending()
    assert(view.active)
    assertEquals(
      term.allLines,
      List(
        "● thinking… (Ctrl-O to expand)",
        "  step 4",
        "  step 5",
        "  step 6",
        "  step 7",
        "  step 8",
      ),
    )
    screen.frame(view.end())
    assert(!view.active)
    assertEquals(term.allLines.size, 1, term.renderScreen)
    assert(term.allLines.head.startsWith("● reasoning · "), term.allLines)

  test("expanded and plain views stream full reasoning without collapsing on end"):
    for plain <- List(false, true) do
      val term = VirtualTerminal.open(80, 14, plain = plain)
      val screen = Screen(term, Glyphs.unicode)
      val view = ThinkingView(screen, () => !plain, () => screen.blankLine())
      screen.frame:
        view.delta("first line\n")
        view.delta("second line")
        view.end()
      assert(!view.active)
      assertEquals(term.allLines, List("● thinking", "  first line", "  second line"))

  test("detach and render toggle cleanly between compact and expanded views while keeping buffered lines"):
    var expanded = false
    val (term, screen) = VirtualTerminal.screen(80, 16)
    val view = ThinkingView(screen, () => expanded, () => screen.blankLine())
    screen.frame(view.delta((1 to 7).map(i => s"line $i").mkString("\n")))
    assert(term.allLines.head.contains("thinking…"), term.allLines)
    assert(!term.allLines.exists(_.contains("line 1")), term.allLines)

    expanded = true
    screen.frame:
      view.detach()
      view.render()
    assert(term.allLines.exists(_.contains("line 1")) && term.allLines.exists(_.contains("line 7")), term.allLines)

    expanded = false
    screen.frame:
      view.detach()
      view.render()
    assert(term.allLines.exists(_.contains("thinking…")), term.allLines)

  test("resize on a reflowing terminal redraws the compact thinking window without stale wrapped lines"):
    val (term, screen) = VirtualTerminal.screen(80, 14, Glyphs.ascii, reflows = true)
    val view = ThinkingView(screen, () => false, () => ())
    val longThought = "investigating the authentication token refresh race condition across retries"
    screen.frame:
      screen.write("header above\n")
      view.delta(s"short\n$longThought")
      view.flushPending()

    term.resize(35, 14)
    screen.frame:
      assert(screen.resized())
      view.resize()
    assertEquals(term.row(0), "header above", term.renderScreen)
    assert(term.row(1).contains("thinking..."), term.renderScreen)
    assertEquals(term.row(2), "  short")
    assert(term.row(3).startsWith("  investigating") && term.row(3).endsWith("..."), term.renderScreen)
    assertEquals(term.row(4), "", s"stale wrapped row remained:\n${term.renderScreen}")
