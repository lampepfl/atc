package atc.ui

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets.UTF_8

/** The screen: its measured size, rows fitted and broken to the width, live
  * regions and the row updates that keep the footer in place. */
class ScreenSuite extends munit.FunSuite:
  test("measuring again reports whether the terminal's size changed"):
    val terminal = TestTerminal(100, 30)
    val screen = Screen(terminal, Glyphs.unicode)
    assertEquals((screen.width, screen.height), (100, 30))
    assert(!screen.resized(), "nothing changed")
    terminal.size = (60, 30)
    assertEquals(screen.width, 100, "measured only when asked")
    assert(screen.resized())
    assertEquals((screen.width, screen.height), (60, 30))

  test("fit counts tab stops from the column the text starts at, and a newline as a space"):
    val screen = TestTerminal.screen(80)
    // After a four-column gutter the tab reaches column 16, so the line would end at column 83.
    val tabbed = "xxxxx\t" + "y" * 67
    val cut = screen.fit(tabbed, 4)
    assert(cut.endsWith("…"), cut)
    assert(Screen.displayWidth("    " + cut) < 80, cut)
    assertEquals(screen.fit(tabbed, 0), tabbed, "from column 0 it fits")
    assertEquals(screen.fit("a\nb", 0), "a b")
    assertEquals(screen.fit("\u001b[2m" + "z" * 200 + "\u001b[0m", 0), "\u001b[2m" + "z" * 78 + "\u001b[0m…")

  test("output breaks count tab stops from the screen column after the gutter"):
    // From column 4 the tab after five cells reaches column 16: twelve cells, the whole room.
    assertEquals(Screen.breakLines("abcde\tfghij", 0, 12, origin = 4), ("abcde\t\nfghij", 5))

  test("a live region cuts every row to the width from column 0, gutter and all"):
    val out = ByteArrayOutputStream()
    val screen = TestTerminal.screen(24, out)
    val region = screen.LiveRegion()
    val rows =
      List(screen.gutter(Ansi.Dim) + "xxxxx\t" + "y" * 10, "• thinking… (Ctrl-O to expand)", "a label\nwith a newline")
    screen.frame(region.redraw(rows))
    val drawn = out.toString(UTF_8).split("\r\u001b\\[2K").toList.drop(1).map(_.stripSuffix("\n"))
    assertEquals(drawn.size, 3)
    assert(drawn.forall(row => !row.contains('\n') && Screen.displayWidth(row) < 24), drawn)
    assertEquals(drawn(2), "a label with a newline")

  test("live row updates preserve the footer while growing, shrinking and clearing the preview"):
    val cases = List(
      List("header", "old") -> List("header", "new"),
      List("first") -> List("first", "second"),
      List("first", "second", "third") -> List("first"),
      List("first", "second") -> Nil,
      Nil -> List("first"),
      List("same") -> List("same"),
    )
    val control = "\u001b\\[([0-9]+)([ABK])".r
    for
      (before, after) <- cases
      force <- List(false, true)
    do
      val rows = Array.fill(12)("")
      before.zipWithIndex.foreach((line, index) => rows(index) = line)
      rows(11) = "footer must remain"
      var row = before.size
      var column = 0
      var remaining = Screen.replaceRows(before, after, force)
      while remaining.nonEmpty do
        control.findPrefixMatchOf(remaining) match
          case Some(sequence) =>
            val count = sequence.group(1).nn.toInt
            sequence.group(2) match
              case "A" => row -= count
              case "B" => row += count
              case "K" => assertEquals(count, 2); rows(row) = ""
              case _ => fail("Unexpected cursor operation")
            remaining = remaining.drop(sequence.end)
          case None =>
            remaining.head match
              case '\r' => column = 0
              case '\n' => row += 1; column = 0
              case '\u001b' => fail("A row update must not erase the screen")
              case char =>
                rows(row) = rows(row).take(column).padTo(column, ' ') + char + rows(row).drop(column + 1)
                column += 1
            remaining = remaining.tail
      assertEquals(rows.take(after.size).toList, after)
      assert(rows.slice(after.size, 11).forall(_.isEmpty))
      assertEquals(rows(11), "footer must remain")
      assertEquals(row, after.size)
    assert(!Screen.replaceRows(List("header", "old"), List("header", "new")).contains("header"))

  test("displayWidth counts wide (CJK) characters as two columns"):
    assertEquals(Screen.displayWidth("abc"), 3)
    assertEquals(Screen.displayWidth("中文"), 4)
    assertEquals(Screen.displayWidth("\u001b[36m$ git status\u001b[0m"), 12) // styles take no cells

  test("breakLines closes and reopens active SGR styles across wrapped lines"):
    assertEquals(
      Screen.breakLines("\u001b[36mabcdef\u001b[0m", 0, 4),
      ("\u001b[36mabcd\u001b[0m\n\u001b[36mef\u001b[0m", 2),
    )

  test("Format handles rounding boundaries and irregular plurals"):
    assertEquals(Format.count(999_950L), "1M")
    assertEquals(Format.duration(9.96), "10 s")
    assertEquals(Format.duration(59.6), "1 min 0 s")
    assertEquals(Format.plural(1, "process", "processes"), "1 process")
    assertEquals(Format.plural(2, "process", "processes"), "2 processes")

  test("spinner renders frames and stops writing after stopSpinner"):
    val out = ByteArrayOutputStream()
    val screen = TestTerminal.screen(output = out)
    screen.spin("", "working")
    atc.TestHelpers.eventually("spinner frame")(out.toString(UTF_8).contains("working"))
    screen.stopSpinner()
    val afterStop = out.size()
    Thread.sleep(200)
    assertEquals(out.size(), afterStop)

  test("ByteTerminal rejects invalid UTF-8 and preserves following ASCII bytes"):
    val term = TestTerminal.open()
    // Overlong 2-byte Ctrl-C (0xC0 0x83), stray continuation (0x80), UTF-16 surrogate (0xED 0xA0 0x80),
    // truncated 2-byte sequence followed by 'a' (0xC3 'a'), and valid 4-byte emoji '😀' (0xF0 0x9F 0x98 0x80).
    term.sendBytes(
      Array(
        0xc0.toByte,
        0x83.toByte,
        0x80.toByte,
        0xed.toByte,
        0xa0.toByte,
        0x80.toByte,
        0xc3.toByte,
        'a'.toByte,
        0xf0.toByte,
        0x9f.toByte,
        0x98.toByte,
        0x80.toByte,
      )
    )
    term.end()
    val got = Iterator.continually(term.read(100L)).takeWhile(_ != Terminal.Eof).toList
    // 0xC0 -> U+FFFD, 0x83 -> U+FFFD, 0x80 -> U+FFFD, 0xED 0xA0 0x80 -> U+FFFD, 0xC3+'a' -> U+FFFD + 'a', emoji -> 0x1F600
    assertEquals(got, List(0xfffd, 0xfffd, 0xfffd, 0xfffd, 0xfffd, 'a'.toInt, 0x1f600))

  test("splitLinesCarrying preserves stacked SGR attributes across line breaks"):
    val stacked = s"${Ansi.sgr(Ansi.Bold)}${Ansi.sgr(Ansi.Cyan)}line1\nline2${Ansi.Reset}"
    val lines = Screen.splitLinesCarrying(stacked)
    assertEquals(
      lines,
      List(
        s"${Ansi.sgr(Ansi.Bold)}${Ansi.sgr(Ansi.Cyan)}line1${Ansi.Reset}",
        s"${Ansi.sgr(Ansi.Bold)}${Ansi.sgr(Ansi.Cyan)}line2${Ansi.Reset}",
      ),
    )

  test("Footer avoids invalid scroll regions at height 1 and closes cleanly after resized()"):
    val out = ByteArrayOutputStream()
    val term = TestTerminal.open(80, 10, out)
    val screen = Screen(term, Glyphs.unicode)
    val footer = Footer(screen)
    footer.draw("ok")
    footer.resized()
    footer.close()
    assert(out.toString(UTF_8).contains(s"${Ansi.Esc}[r"), out.toString(UTF_8))
    out.reset()
    term.size = (80, 1)
    screen.resized()
    footer.draw("tiny")
    assert(!out.toString(UTF_8).contains("[1;0r"), out.toString(UTF_8))

  test("LineBuffer handles supplementary Unicode words and clamped deleteBefore"):
    val buf = LineBuffer()
    buf.set("hello 😀 world")
    buf.wordLeft()
    assertEquals(buf.cursor, "hello 😀 ".length)
    buf.deleteBefore(100)
    assertEquals(buf.toString, "world")

  test("wrappedRows counts reflowed physical rows accurately including SGR, wide chars, and trailing spaces"):
    assertEquals(Screen.wrappedRows("", 35), 1)
    assertEquals(Screen.wrappedRows("a" * 35, 35), 1)
    assertEquals(Screen.wrappedRows("a" * 36, 35), 2)
    assertEquals(Screen.wrappedRows("a" * 35 + "   ", 35), 1)
    assertEquals(Screen.wrappedRows("a" * 34 + "中", 35), 2)
    assertEquals(Screen.wrappedRows(s"${Ansi.sgr(Ansi.Cyan)}${"a" * 41}${Ansi.Reset}", 35), 2)
    assertEquals(Screen.wrappedRows("a" * 80, 35), 3)

  test("Terminal.reflowsOnResize distinguishes reflowing emulators from clipping terminals"):
    assert(Terminal.reflowsOnResize("xterm-256color", inTmux = false))
    assert(Terminal.reflowsOnResize("xterm-ghostty", inTmux = false))
    assert(Terminal.reflowsOnResize("tmux-256color", inTmux = true))
    assert(Terminal.reflowsOnResize("screen-256color", inTmux = true))
    assert(!Terminal.reflowsOnResize("screen-256color", inTmux = false))
    assert(!Terminal.reflowsOnResize("linux", inTmux = false))
    assert(!Terminal.reflowsOnResize("vt100", inTmux = false))
    assert(!Terminal.reflowsOnResize("dumb", inTmux = false))

  test("LiveRegion leaves no stale line when a reflowing terminal narrows over a long menu option"):
    val out = ByteArrayOutputStream()
    val term = TestTerminal.open(80, 24, out, reflows = true)
    val screen = Screen(term, Glyphs.ascii)
    val region = screen.LiveRegion()
    val initial = List(
      "    > 1. Allow once",
      "      2. Allow for this session",
      "      3. Always allow in .atc/config.json",
      "      4. Deny",
      "      5. Revise with instructions",
    )
    screen.frame(region.redraw(initial))
    out.reset()

    // Simulate a reflowing terminal narrowing 80 -> 35: row 3 (41 cols) wraps onto 2 rows,
    // so rows 2..7 hold the 6 physical lines and the cursor sits at row 8.
    val grid = Array.fill(12)("")
    grid(0) = "Permission request: Run commands"
    grid(1) = "  command 1: rm -rf build"
    grid(2) = initial(0)
    grid(3) = initial(1)
    grid(4) = initial(2).take(35)
    grid(5) = initial(2).drop(35)
    grid(6) = initial(3)
    grid(7) = initial(4)
    grid(11) = "footer"
    var row = 8
    var col = 0

    term.size = (35, 24)
    assert(screen.resized())
    screen.frame(region.redraw(initial, force = true))

    val control = "\u001b\\[([0-9]+)([ABK])".r
    var remaining = out.toString(UTF_8)
    while remaining.nonEmpty do
      control.findPrefixMatchOf(remaining) match
        case Some(seq) =>
          val count = seq.group(1).nn.toInt
          seq.group(2) match
            case "A" => row -= count
            case "B" => row += count
            case "K" => assertEquals(count, 2); grid(row) = ""
            case _ => fail("Unexpected cursor op")
          remaining = remaining.drop(seq.end)
        case None =>
          remaining.head match
            case '\r' => col = 0
            case '\n' => row += 1; col = 0
            case '\u001b' => fail("Unexpected escape")
            case ch =>
              grid(row) = grid(row).take(col).padTo(col, ' ') + ch + grid(row).drop(col + 1)
              col += 1
          remaining = remaining.tail

    assertEquals(grid(0), "Permission request: Run commands")
    assertEquals(grid(1), "  command 1: rm -rf build")
    assertEquals(grid(2), initial(0))
    assertEquals(grid(3), initial(1))
    assert(grid(4).startsWith("      3. Always allow in") && grid(4).endsWith("..."), grid(4))
    assertEquals(grid(5), initial(3))
    assertEquals(grid(6), initial(4))
    assertEquals(grid(7), "", "wrapped sixth row must be cleared")
    assertEquals(grid(11), "footer")
    assertEquals(row, 7)

  test("LiveRegion on a non-reflowing terminal moves up only logical rows so lines above stay intact"):
    val out = ByteArrayOutputStream()
    val term = TestTerminal.open(80, 24, out, reflows = false)
    val screen = Screen(term, Glyphs.ascii)
    val region = screen.LiveRegion()
    val lines = List("    > 1. Allow once", "      2. Always allow in .atc/config.json")
    screen.frame(region.redraw(lines))
    out.reset()
    term.size = (30, 24)
    assert(screen.resized())
    screen.frame(region.redraw(lines, force = true))
    assert(out.toString(UTF_8).startsWith(s"\r${Ansi.Esc}[2A"), out.toString(UTF_8).replace("\u001b", "ESC"))
