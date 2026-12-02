package atc.ui

import Tui.{BannerRow, BannerTone}

/** The start-up banner: 8-line heavy ATC tower emblem, colors, side-by-side and narrow layouts, ASCII fallback, and
  * sanitization. */
class BannerSuite extends munit.FunSuite:
  private val sampleRows = List(
    BannerRow("model", "anthropic/claude-sonnet-4-5", BannerTone.Accent),
    BannerRow("mode", "full", BannerTone.Caution, ": files, commands and network"),
    BannerRow("directory", "~/Work/atc"),
  )
  private val sampleHints = List(
    "/help" -> "commands",
    "Shift-Tab" -> "mode",
    "Ctrl-C" -> "interrupt",
    "Ctrl-O" -> "details",
    "Ctrl-D" -> "quit",
    "Tab or →" -> "accept a suggestion",
  )

  private def plainText(lines: List[String]): List[String] =
    lines.map(Ansi.Sgr.replaceAllIn(_, ""))

  test("the Unicode banner places the 8-line heavy ATC tower beside the title, subtitle, colored rows, and key hints"):
    val screen = TestTerminal.screen(width = 80)
    val lines = Banner.render(screen, "ATC", "0.2.3", "Agent with Tracked Capabilities", sampleRows, sampleHints)
    val text = plainText(lines)

    // Row 0: raised red aviation beacon above the title, with no trailing spaces.
    assertEquals(text(0), "     · • ·")
    assert(lines(0).contains(Ansi.styled("•", Ansi.Red, Ansi.Bold)), lines(0))
    // Rows 1-7: heavy cab, mullioned panoramic windows, 3-row shaft with window, and grounded base.
    assert(text(1).contains("┏━━━━┻━━━━┓") && text(1).contains("ATC 0.2.3"), text.mkString("\n"))
    assert(text(2).contains("╲ ░┃░▒░┃░ ╱") && text(2).contains("Agent with Tracked Capabilities"), text.mkString("\n"))
    assertEquals(text(3), "   ┗━━┳━┳━━┛")
    assert(text(4).contains("┃ ┃") && text(4).contains("model"), text.mkString("\n"))
    assert(text(5).contains("┃░┃") && text(5).contains("mode"), text.mkString("\n"))
    assert(text(6).contains("┃ ┃") && text(6).contains("directory"), text.mkString("\n"))
    assertEquals(text(7), "  ━━━━┻━┻━━━━")
    // Right-hand text aligns on column 16 for every non-blank row alongside the tower.
    assertEquals(text(1).indexOf("ATC 0.2.3"), 16)
    assertEquals(text(2).indexOf("Agent with Tracked Capabilities"), 16)
    assertEquals(text(4).indexOf("model"), 16)
    assertEquals(text(5).indexOf("mode"), 16)
    assertEquals(text(6).indexOf("directory"), 16)
    // Semantic colors are applied to tower parts, title, rows, and key hints.
    assert(lines(1).contains(Ansi.styled("ATC", Ansi.Cyan, Ansi.Bold)), lines(1))
    assert(lines(2).contains(Ansi.styled("▒", Ansi.Yellow, Ansi.Bold)), lines(2))
    assert(lines(4).contains(Ansi.styled("anthropic/claude-sonnet-4-5", Ansi.Cyan)), lines(4))
    assert(lines(5).contains(Ansi.styled("full", Ansi.Yellow, Ansi.Bold)), lines(5))
    assert(lines.exists(_.contains(Ansi.styled("/help", Ansi.Cyan))), lines.mkString("\n"))
    // Every line fits inside the terminal width without wrapping.
    lines.foreach(line => assert(Screen.displayWidth(line) <= 79, s"width=${Screen.displayWidth(line)}: $line"))
    assert(text.exists(_.contains("/help commands · Shift-Tab mode")), text.mkString("\n"))

  test("ASCII glyphs render a pure ASCII 8-line tower and replace arrow key hints"):
    val terminal = TestTerminal(width = 80)
    val screen = Screen(terminal, plain = true, Glyphs.ascii)
    val lines = Banner.render(screen, "ATC", "0.2.3", "Agent with Tracked Capabilities", sampleRows, sampleHints)

    assert(lines.forall(_.forall(_ < 128)), lines.mkString("\n"))
    assertEquals(lines(0), "     . * .")
    assert(lines(1).contains("+====+====+") && lines(1).contains("ATC 0.2.3"), lines.mkString("\n"))
    assert(lines(2).contains("\\ :|:#:|: /"), lines.mkString("\n"))
    assertEquals(lines(7), "  ====+=+====")
    assert(lines.exists(_.contains("Tab or Right accept a suggestion")), lines.mkString("\n"))
    assert(lines.forall(!_.contains("\u001b[")), "plain screen emits no ANSI escapes")

  test("narrow terminals stack the tower above the metadata and keep every line within the width"):
    val narrow = TestTerminal.screen(width = 44)
    val lines = Banner.render(narrow, "ATC", "0.2.3", "Agent with Tracked Capabilities", sampleRows, sampleHints)
    val text = plainText(lines)

    assertEquals(text(0), "     · • ·")
    assertEquals(text(1), "  ┏━━━━┻━━━━┓")
    assertEquals(text(7), "  ━━━━┻━┻━━━━")
    assertEquals(text(9), "  ATC 0.2.3")
    lines.foreach(line => assert(Screen.displayWidth(line) <= 43, s"width=${Screen.displayWidth(line)}: $line"))

    // Tiny terminals skip the tower so it never wraps.
    val tiny = TestTerminal.screen(width = 12)
    val tinyLines = Banner.render(tiny, "ATC", "0.2.3", "", List(BannerRow("mode", "full")), Nil)
    assert(!plainText(tinyLines).exists(_.contains("┏━━━━┻━━━━┓")), tinyLines.mkString("\n"))
    tinyLines.foreach(line => assert(Screen.displayWidth(line) <= 11, s"width=${Screen.displayWidth(line)}: $line"))

  test("untrusted values in the banner are sanitized before display"):
    val screen = TestTerminal.screen(width = 80)
    val lines = Banner.render(
      screen,
      "ATC\u001b[2J",
      "0.2.3",
      "Sub\u001b]52;c;eGk=\u0007",
      List(BannerRow("directory", "/tmp/\u202eevil\u001b[31m", BannerTone.Accent)),
      List("Ctrl-D\u0007" -> "quit"),
    )
    val text = plainText(lines).mkString("\n")
    assert(!text.contains("\u001b"), text)
    assert(!text.contains("\u0007"), text)
    assert(!text.contains("\u202e"), text)
    assert(text.contains("/tmp/evil[31m"), text)
