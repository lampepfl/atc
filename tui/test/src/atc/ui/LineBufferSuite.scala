package atc.ui

/** Unit tests for [[LineBuffer]]: cursor navigation, surrogate-pair safety, kill/yank,
  * multi-line movement, and undo history. */
class LineBufferSuite extends munit.FunSuite:

  test("basic editing, word movement, supplementary Unicode, and clamped deleteBefore"):
    val buf = LineBuffer()
    buf.set("hello 😀 world")
    buf.wordLeft()
    assertEquals(buf.cursor, "hello 😀 ".length)
    buf.wordLeft()
    assertEquals(buf.cursor, 0)
    buf.wordRight()
    assertEquals(buf.cursor, "hello".length)
    buf.wordRight()
    assertEquals(buf.cursor, "hello 😀 world".length)
    buf.wordLeft()
    buf.deleteBefore(100)
    assertEquals(buf.toString, "world")
    buf.home()
    buf.delete()
    assertEquals(buf.toString, "orld")
    buf.end()
    buf.backspace()
    assertEquals(buf.toString, "orl")

  test("multi-line up/down preserves column, clamps to shorter lines, and never splits surrogate pairs"):
    val buf = LineBuffer()
    buf.set("a😀bcde\nxy\n123456")
    assert(!buf.down(), "already on last line")
    assertEquals(buf.cursor, buf.length)
    // Up from col 6 of line 3 lands at end of shorter line 2 ("xy").
    assert(buf.up())
    assertEquals(buf.beforeCursor, "a😀bcde\nxy")
    // Up from col 2 of line 2 would split the surrogate pair "😀" (indices 1..2) on line 1, so it steps back to index 1.
    assert(buf.up())
    assertEquals(buf.cursor, 1)
    assertEquals(buf.beforeCursor, "a")
    assert(!buf.up(), "already on first line")

  test("kill operations and yank move deleted spans cleanly across line boundaries"):
    val buf = LineBuffer()
    buf.set("alpha beta/gamma\nsecond")
    buf.up()
    buf.end()
    buf.killWordBefore()
    assertEquals(buf.toString, "alpha beta/\nsecond")
    buf.yank()
    assertEquals(buf.toString, "alpha beta/gamma\nsecond")

    buf.killWord()
    assertEquals(buf.toString, "alpha \nsecond")
    buf.home()
    buf.killWordAfter()
    assertEquals(buf.toString, " \nsecond")

    buf.set("one two\nthree")
    buf.home()
    buf.up()
    buf.right()
    buf.right()
    buf.right() // after "one"
    buf.killToEnd()
    assertEquals(buf.toString, "one\nthree")
    buf.killToEnd() // at line break: joins the next line
    assertEquals(buf.toString, "onethree")
    buf.end()
    buf.killToStart()
    assertEquals(buf.toString, "")
    buf.yank()
    assertEquals(buf.toString, "onethree")

  test("undoably tracks edits, ignores no-ops, and reset clears the undo stack"):
    val buf = LineBuffer()
    buf.undoably(buf.insert("first"))
    buf.undoably(()) // no change must not push a redundant entry
    buf.undoably(buf.insert(" second"))
    assertEquals(buf.toString, "first second")
    buf.undo()
    assertEquals(buf.toString, "first")
    assertEquals(buf.cursor, 5)
    buf.undo()
    assertEquals(buf.toString, "")
    buf.undo() // safe when empty
    assertEquals(buf.toString, "")

    buf.undoably(buf.insert("kept"))
    buf.reset("fresh")
    buf.undo()
    assertEquals(buf.toString, "fresh")
