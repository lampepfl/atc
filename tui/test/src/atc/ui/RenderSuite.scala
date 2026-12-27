package atc.ui

/** The streaming Markdown renderer and the Scala highlighter (pure). */
class RenderSuite extends munit.FunSuite:
  val E = "\u001b"
  val R = s"$E[0m"
  val B = s"$E[1m"
  val D = s"$E[2m"
  val I = s"$E[3m"
  val U = s"$E[4m"
  val S = s"$E[9m"
  val C = s"$E[36m"
  val H1 = s"$E[1;36;4m"
  val H2 = s"$E[1;36m"
  val L = s"$E[4;36m"
  private val glyphs = MarkdownStream.Glyphs("•", "▎", "─", "G ", "│", "┼")
  private def md() = MarkdownStream(glyphs, code => ("H:" + code.substring(code.lastIndexOf('\n') + 1), false))
  private def render(chunks: String*): String =
    val m = md()
    chunks.map(m.push).mkString + m.finish()
  private def plain(s: String): String = Ansi.Sgr.replaceAllIn(s, "")

  test("plain text streams through immediately, chunk by chunk"):
    val m = md()
    assertEquals(m.push("Hello world, "), "Hello world, ")
    assertEquals(m.push("more"), "more")
    assertEquals(m.finish(), "\n")

  test("bold and code spans, also when the markers are split across chunks"):
    assertEquals(render("Hello **wor", "ld** and `x`\n"), s"Hello ${R}${B}world${R} and ${R}${C}x${R}\n")
    val m = md()
    assertEquals(m.push("a *"), "a ") // lone trailing `*` is held back
    assertEquals(m.push("* b **\n"), s"${R}${B} b ${R}\n")

  test("unclosed styles are reset at the end of the line"):
    assertEquals(render("**oops\nnext\n"), s"${R}${B}oops${R}\nnext\n")

  test("headings, bullets, ordered lists, quotes, rules"):
    assertEquals(render("# Main\n"), s"${H1}Main${R}\n")
    assertEquals(render("## Title\n"), s"${H2}Title${R}\n")
    assertEquals(render("### Sub\n"), s"${B}Sub${R}\n")
    assertEquals(render("- item\n  * nested\n1. one\n"), "• item\n  • nested\n1. one\n")
    assertEquals(render("> quoted\n"), s"${D}▎ quoted${R}\n")
    assertEquals(render("---\n"), s"${D}${"─" * 40}${R}\n")
    assertEquals(plain(render("- **bold** item\n")), "• bold item\n")

  test("long lines wrap at word boundaries, list items and quotes under their text"):
    def wrapped(text: String, columns: Int) =
      val m = MarkdownStream(glyphs, MarkdownStream.verbatim, () => columns)
      plain(text.grouped(3).map(m.push).mkString + m.finish()) // words split across chunks
    assertEquals(wrapped("one two three four five six\n", 14), "one two three\nfour five six\n")
    assertEquals(wrapped("- alpha beta gamma delta\n", 14), "• alpha beta\n  gamma delta\n")
    assertEquals(wrapped("> alpha beta gamma delta\n", 14), "▎ alpha beta\n▎ gamma delta\n")
    assertEquals(wrapped("keep **bold words** apart\n", 12), "keep bold\nwords apart\n")
    // a word longer than a row stays whole, on a row of its own
    assertEquals(wrapped("a verylongwordthatcannotfit b\n", 10), "a\nverylongwordthatcannotfit\nb\n")

  test("the start of a line waits until it cannot be a marker any more"):
    val m = md()
    assertEquals(m.push("#"), "")
    assertEquals(m.push("# H\n"), s"${H2}H${R}\n")
    assertEquals(m.push("- "), "")
    assertEquals(m.push("x\n"), "• x\n")
    assertEquals(m.push("1"), "")
    assertEquals(m.push("0 apples\n"), "10 apples\n")
    assertEquals(m.push("Hi"), "Hi") // cannot be a marker: rendered at once

  test("fenced code: coloured only when tagged scala, with a dim language label for tagged blocks"):
    assertEquals(
      render("```scala\nval x = 1\nval y = 2\n```\nafter\n"),
      s"G ${D}scala${R}\nG H:val x = 1\nG H:val y = 2\nafter\n",
    )
    assertEquals(render("```sh\nls -la\n```\n"), s"G ${D}sh${R}\nG ls -la\n")
    assertEquals(
      render("```scala\na\n\nb\n```\n"),
      s"G ${D}scala${R}\nG H:a\nG H:\nG H:b\n"
    ) // blank lines inside stay blank (not repeats)
    assertEquals(render("```json\n{\"a\": 1}\n```\n"), s"G ${D}json${R}\nG {\"a\": 1}\n")
    assertEquals(render("```\nplain\n"), "G plain\n") // untagged: verbatim; unterminated fence flushed by finish
    // a fence line arriving in pieces
    val m = md()
    assertEquals(m.push("``"), "")
    assertEquals(m.push("`\nval a = 1\n"), "G val a = 1\n")
    assertEquals(m.push("```\ndone\n"), "done\n")

  test("a fenced line is highlighted with the lines since an open comment, else a few lines of context"):
    // The fake highlighter reports how many lines it was given and keeps a `/*` comment open.
    val seen = collection.mutable.ListBuffer[Int]()
    val m = MarkdownStream(
      glyphs,
      code => { seen += code.count(_ == '\n') + 1; ("", code.contains("/*") && !code.contains("*/")) }
    )
    m.push("```scala\n")
    (1 to 10).foreach(_ => m.push("val a = 1\n"))
    m.push("/* open\n")
    (1 to 3).foreach(_ => m.push("still\n"))
    m.push("*/\n")
    m.push("val z = 1\n```\n")
    assertEquals(seen.toList, List(1, 2, 3, 4, 5, 6, 7, 8, 9, 9, 9, 10, 11, 12, 13, 9))

  test("a ```markdown wrapper is transparent and a fence line is waited for in full"):
    assertEquals(render("```markdown\n# T\n- a\n```\n"), s"${H1}T${R}\n• a\n")
    val m = md()
    assertEquals(m.push("```mark"), "")
    assertEquals(m.push("down\nx\n"), "x\n")
    assertEquals(m.push("```sca"), "")
    assertEquals(m.push("la\nval a = 1\n```\n"), s"G ${D}scala${R}\nG H:val a = 1\n")

  test("the closing fence of a ```markdown wrapper does not open a code block"):
    assertEquals(render("```markdown\n# T\n```\nplain text after\n"), s"${H1}T${R}\nplain text after\n")
    // A real fence inside the wrapper still opens and closes on its own.
    assertEquals(
      render("```md\nx\n```scala\nval a = 1\n```\ny\n```\nz\n"),
      s"x\nG ${D}scala${R}\nG H:val a = 1\ny\nz\n"
    )

  test("pipe tables are laid out in columns once complete, with the delimiter's alignment"):
    val src = "| Name | N | Where |\n|:--|--:|:-:|\n| Alice | 30 | Paris |\n| **Bob** | 7 | `Rome` |\n"
    val out = render(src)
    assertEquals(
      plain(out),
      "Name  │  N │ Where\n" +
        "──────┼────┼──────\n" +
        "Alice │ 30 │ Paris\n" +
        "Bob   │  7 │ Rome\n"
    )
    assert(out.startsWith(s"$R${B}Name"), out) // bold header cells
    assert(out.contains(s"${R}${B}Bob"), out) // inline bold inside a cell
    assert(out.contains(s"$C"), out) // inline code inside a cell
    // arriving in arbitrary chunks gives the same result, and nothing shows before the table is complete
    val m = md()
    val chunks = src.grouped(7).toList
    val early = chunks.init.map(m.push).mkString
    assertEquals(early, "")
    assertEquals(m.push(chunks.last) + m.finish(), out)

  test("table columns align wide and combining characters by terminal width"):
    val text = "| 名 | N |\n|---|---|\n| e\u0301 | 1 |\n"
    assertEquals(plain(render(text)), "名 │ N\n───┼──\ne\u0301  │ 1\n")

  test("wide tables wrap within the terminal width without losing cell content"):
    val table = "| File | Finding | Action |\n|---|---|---|\n" +
      "| source.py | A long description of the observed failure | Add a regression test before changing behavior |\n"
    for columns <- List(24, 64, 100) do
      val renderer = MarkdownStream(glyphs, MarkdownStream.verbatim, () => columns)
      val output = renderer.push(table) + renderer.finish()
      val lines = plain(output).linesIterator.toList
      assert(lines.forall(line => Screen.displayWidth(line) <= columns), output)
      assert(output.contains("source.py"), output)
      assert(output.contains("regression"), output)
      assert(output.contains("behavior"), output)

  test("a table ends at the first non-row line, an unterminated one at finish, and a lone | line is text"):
    assertEquals(plain(render("| a | b |\n|---|---|\n| 1 | 2 |\nafter\n")), "a │ b\n──┼──\n1 │ 2\nafter\n")
    assertEquals(plain(render("| a | b |\n|---|---|\n| 1 | 2 |")), "a │ b\n──┼──\n1 │ 2\n")
    assertEquals(render("| not a table\nnext\n"), "| not a table\nnext\n")
    assertEquals(render("| held\n"), "| held\n")
    // text streaming after a table is not emitted before the table itself
    val m = md()
    assertEquals(plain(m.push("| a |\n|---|\n| 1 |\nSome longer text")), "a\n─\n1\nSome longer text")
    assertEquals(m.finish(), "\n")

  test("blank lines and empty pushes are harmless"):
    assertEquals(render("a\n\nb\n"), "a\n\nb\n")
    assertEquals(render("", "x", ""), "x\n")
    assertEquals(md().finish(), "")

  test("a rule line under a |-line is a horizontal rule, not a one-column table"):
    // `---` has no pipe: it must not be taken as the delimiter row of a table.
    assertEquals(plain(render("| a | b |\n---\n")), "| a | b |\n" + "─" * 40 + "\n")
    // a one-column table (pipes around the delimiter cell) still renders as a table
    assertEquals(plain(render("| a |\n|---|\n| 1 |\n")), "a\n─\n1\n")

  test("Highlight.scala colours keywords and carries a multi-line string; broken code survives"):
    val lines = Highlight.scala("val s = \"\"\"a\nb\"\"\"\nval y = 1")
    assertEquals(lines.length, 3)
    assert(lines.head.contains(s"$E[33mval"), lines.head)
    assert(lines(1).startsWith(s"$E[32m"), lines(1)) // string colour reopened
    assert(!lines(1).contains(s"$E[33m"))
    assertEquals(plain(lines.mkString("\n")), "val s = \"\"\"a\nb\"\"\"\nval y = 1")
    assertEquals(plain(Highlight.scala("val = (((\"x").mkString), "val = (((\"x")
    assert(!Highlight.scala("// c").head.contains(s"$E[34m")) // comments not blue
    // Code nested this deep would overflow the stack of a recursive parser.
    val nested = "val x = " + "(" * 20000 + "1" + ")" * 20000
    assertEquals(plain(Highlight.scala(nested).mkString), nested)

  test("a long comment in a scala fence stays a comment to its end"):
    val m = MarkdownStream(glyphs, Highlight.scalaTail)
    val comment = (1 to 12).map(i => s"val x$i = $i").mkString("/*\n", "\n", "\n*/")
    val lines = (m.push(s"```scala\n$comment\nval y = 1\n```\n") + m.finish()).split("\n").toList
    for line <- lines.slice(2, 14) do
      assert(line.contains(s"$E[2m") && !line.contains(s"$E[33m"), line) // dim like a comment, no keyword colour
    assert(lines(15).contains(s"$E[33mval"), lines(15))
    assert(Highlight.scalaTail("/* open\nstill")._2)
    assert(Highlight.scalaTail("val s = \"\"\"a\nb")._2)
    assert(!Highlight.scalaTail("/* closed */ val x = \"\"\"a\"\"\"")._2)

  test("closing fence at EOF without newline is consumed and odd star runs hold back safely"):
    assertEquals(render("```sh\necho hi\n```"), s"G ${D}sh${R}\nG echo hi\n")
    val m = md()
    assertEquals(m.push("a ***"), s"a ${R}${B}")
    assertEquals(m.push("*b\n"), s"${R}b\n")

  test("italic, strikethrough, and links stream cleanly across chunk boundaries"):
    assertEquals(render("Hello *world*!\n"), s"Hello ${R}${I}world${R}!\n")
    assertEquals(render("2 * 3 and 2*3\n"), "2 * 3 and 2*3\n")
    assertEquals(render("Use ~~old~~ new\n"), s"Use ${R}${S}old${R} new\n")
    assertEquals(
      render("See [docs](https://example.com) now\n"),
      s"See ${R}${L}docs${R}${D} (https://example.com)${R} now\n",
    )
    assertEquals(
      render("Visit [https://example.com](https://example.com)\n"),
      s"Visit ${R}${L}https://example.com${R}\n",
    )
    // Balanced parentheses in URLs and non-link brackets stay clean.
    assertEquals(
      plain(render("See [Scala](https://en.wikipedia.org/wiki/Scala_(programming_language)) and [info] ok\n")),
      "See Scala (https://en.wikipedia.org/wiki/Scala_(programming_language)) and [info] ok\n",
    )
    // Arbitrary chunk splits (single characters) match whole-line rendering.
    val sample = "Try *italic*, ~~strike~~, and [guide](https://a.b/c) plus [plain] text\n"
    assertEquals(render(sample.map(_.toString)*), render(sample))
    // Table columns align styled links and italics cleanly.
    val table = "| Item | Link |\n|---|---|\n| *a* | [docs](https://a.b) |\n"
    assertEquals(plain(render(table)), "Item │ Link\n─────┼───────────────────\na    │ docs (https://a.b)\n")

  test("horizontal rules split across chunks stay single rules, and wrapped H1 headings reset before newline"):
    assertEquals(render("----", "----\n"), s"${D}${"─" * 40}${R}\n")
    assertEquals(render("--- ", "not a rule\n"), "--- not a rule\n")
    assertEquals(render("****", "bold****\n"), render("****bold****\n"))
    assertEquals(render(" " * 18, "- deep bullet\n"), " " * 18 + "• deep bullet\n")
    val m = MarkdownStream(glyphs, MarkdownStream.verbatim, () => 8)
    val h1 = m.push("# Alpha Beta\n") + m.finish()
    assertEquals(h1, s"${H1}Alpha$R\n$R${H1}Beta$R\n")

  test("couldStillBeMarker inspects CharSequence directly"):
    assert(MarkdownStream.couldStillBeMarker(java.lang.StringBuilder("##")))
    assert(MarkdownStream.couldStillBeMarker(java.lang.StringBuilder("  - ")))
    assert(MarkdownStream.couldStillBeMarker(java.lang.StringBuilder("| col")))
    assert(!MarkdownStream.couldStillBeMarker(java.lang.StringBuilder("Hello world")))

  test("Highlight handles trailing backslash before newline, backticks, unicode chars, and scientific numbers"):
    val lines = Highlight.scala("val s = \"a\\\nval x = 1")
    assertEquals(lines.size, 2)
    assert(lines(1).contains(Ansi.styled("val", Ansi.Yellow)), lines)

    val bt = Highlight.scala("val `if` = 1e-5")
    assert(!bt.head.contains(Ansi.styled("if", Ansi.Yellow)), bt)
    assert(bt.head.contains(Ansi.styled("1e-5", Ansi.Red)), bt)

    val uChar = Highlight.scala("val c = '\\u0041'")
    assert(uChar.head.contains(Ansi.styled("'\\u0041'", Ansi.Red)), uChar)

  test("MarkdownStream wrapping tracks inline style at the wrap point without bleeding future bold"):
    val m = MarkdownStream(glyphs, code => (code, false), () => 10)
    val out = m.push("aaaa bbbb **bold**\n") + m.finish()
    val lines = out.stripSuffix("\n").split("\n", -1).toList
    assert(lines.size >= 2, lines)
    // "bbbb" appears before **bold**, so it must not inherit Bold styling on wrap.
    assert(!lines.exists(l => l.contains(s"${Ansi.sgr(Ansi.Bold)}bbbb")), lines)

  test("MarkdownStream caps horizontal rules to narrow columns and honors backtick count on nested fences"):
    val narrow = MarkdownStream(glyphs, MarkdownStream.verbatim, () => 20)
    assertEquals(plain(narrow.push("---\n") + narrow.finish()), "─" * 18 + "\n")

    val nested = render("````markdown\n```scala\nval x = 1\n```\n````\n")
    assertEquals(nested, s"G ${D}scala${R}\nG H:val x = 1\n")
