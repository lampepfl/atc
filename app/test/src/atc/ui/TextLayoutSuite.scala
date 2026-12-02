package atc.ui

class TextLayoutSuite extends munit.FunSuite:
  private def plain(text: String): String = Ansi.Sgr.replaceAllIn(text, "")

  test("wrapping preserves styled text, Unicode and word boundaries"):
    val input = Ansi.styled("Read the 中文 source and check the result", Ansi.Cyan)
    val lines = TextLayout.wrap(input, 16)
    assert(lines.forall(line => Screen.displayWidth(line) <= 16))
    assertEquals(lines.map(plain).mkString(" "), "Read the 中文 source and check the result")
    assert(lines.forall(_.contains("\u001b[36m")))

  test("tabs measure as tab stops, so a tabbed line is wrapped rather than let through"):
    assertEquals(Screen.displayWidth("a\tb"), 9)
    assertEquals(TextLayout.wrap("a\tb", 4).map(plain), List("a", "b"))

  test("rows written after a gutter count tab stops from the screen column"):
    // From column 4 the tab after five cells reaches column 16, so `fghij` needs a row of its own.
    val rows = TextLayout.wrap("abcde\tfghij", 12, origin = 4)
    assertEquals(rows, List("abcde", "fghij"))
    assert(rows.forall(row => Screen.displayWidth(row, 4) <= 12), rows)

  test("long unbroken text wraps without dropping characters"):
    for text <- List("abcdefghijklmnopqrstuvwxyz", "中文漢字" * 8, "e\u0301" * 20) do
      val lines = TextLayout.wrap(text, 7)
      assert(lines.forall(line => Screen.displayWidth(line) <= 7))
      assertEquals(lines.map(plain).mkString, text)

  test("field layouts keep continuation lines aligned and adapt to narrow terminals"):
    val rows =
      List("/long-command [argument]" -> "Read and inspect the retained command output without running it again")
    for columns <- List(40, 80, 120) do
      val lines = TextLayout.fields(rows, columns)
      assert(lines.forall(line => Screen.displayWidth(line) < columns))
      assert(lines.forall(_.startsWith("  ")))
      assert(lines.mkString(" ").contains("/long-command [argument]"))
    assert(TextLayout.fields(rows, 40)(1).startsWith("    Read"))

  test("wrapping carries active ANSI styling across embedded newlines"):
    val input = Ansi.styled("line one\nline two", Ansi.Cyan)
    val lines = TextLayout.wrap(input, 40)
    assertEquals(lines.map(plain), List("line one", "line two"))
    assert(lines.forall(_.contains("\u001b[36m")), lines.toString)

  test("hanging layout aligns wrapped values beneath their field prefix"):
    val summary =
      "Commands: git status, git diff, git log, cargo test, mill app.test\n" +
        "  classified patterns: **/.env, **/*.pem, **/*.key, **/*.p12, **/.aws/**"
    val lines = TextLayout.hanging(summary, 46)
    assert(lines.forall(l => Screen.displayWidth(l) < 46), lines)
    assert(lines.head.startsWith("Commands: "))
    assert(lines(1).startsWith(" " * "Commands: ".length), lines)
    val classifiedIdx = lines.indexWhere(_.startsWith("  classified patterns:"))
    assert(classifiedIdx >= 0, lines)
    assert(lines(classifiedIdx + 1).startsWith("    "), lines)
