package atc.ui

/** Self-tests for [[ScreenEmulator]] covering cursor motion, scroll regions, wide characters,
  * split escape sequences, and reflowing vs clipping resize. */
class VirtualTerminalSuite extends munit.FunSuite:

  test("cursor motion, DECSC/DECRC, scroll regions, and index keep the footer pinned"):
    val emu = ScreenEmulator(40, 5)
    // Pin a footer on row 5 with scroll region 1..4, just as Footer does.
    emu.feed("\u001bD\u001b[A\u001b7\u001b[1;4r\u001b8\u001b7\u001b[5;1H\u001b[2Kstatus bar\u001b8")
    assertEquals(emu.scrollRegion, (1, 4))
    assertEquals(emu.bottomRow, "status bar")
    assertEquals(emu.cursor, (0, 0))
    for i <- 1 to 6 do emu.feed(s"line $i\n")
    assertEquals(emu.bottomRow, "status bar")
    assertEquals(emu.scrollbackRows, List("line 1", "line 2", "line 3"))
    assertEquals(emu.screenRows.take(4), List("line 4", "line 5", "line 6", ""))

  test("escape sequences split across chunks, DEC private modes, and OSC payloads parse cleanly"):
    val emu = ScreenEmulator(40, 5)
    val stream =
      "\u001b[?2004h\u001b[?1004h\u001b[?25l\u001b[?2026h\u001b]0;my tab\u0007\u001b]7501;state=idle\u0007" +
        "\u001b[36mhello 中文\u001b[0m\u001b[?2026l\u001b[?25h"
    stream.grouped(2).foreach(emu.feed)
    assert(emu.bracketedPaste && emu.focusReporting && emu.cursorVisible)
    assert(emu.syncBalanced && emu.syncCount == 1)
    assertEquals(emu.titles, List("my tab"))
    assertEquals(emu.programStatuses, List("state=idle"))
    assertEquals(emu.row(0), "hello 中文")
    assertEquals(emu.cursor, (0, 10)) // "hello " (6) + "中文" (4)

  test("reflowing resize wraps long lines and shifts cursor down while clipping resize keeps row count"):
    val reflow = ScreenEmulator(40, 8, reflows = true)
    reflow.feed("header\n" + "a" * 35 + "\nlast\n")
    assertEquals(reflow.cursor, (3, 0))
    reflow.resize(20, 8)
    assertEquals(reflow.screenRows.take(4), List("header", "a" * 20, "a" * 15, "last"))
    assertEquals(reflow.cursor, (4, 0))

    val clip = ScreenEmulator(40, 8, reflows = false)
    clip.feed("header\n" + "a" * 35 + "\nlast\n")
    clip.resize(20, 8)
    assertEquals(clip.screenRows.take(3), List("header", "a" * 20, "last"))
    assertEquals(clip.cursor, (3, 0))

  test("clear screen (2J) and clear scrollback (3J) behave independently"):
    val emu = ScreenEmulator(20, 3)
    for i <- 1 to 5 do emu.feed(s"r$i\n")
    assert(emu.scrollbackRows.nonEmpty)
    emu.feed("\u001b[H\u001b[2Jfresh")
    assertEquals(emu.row(0), "fresh")
    assert(emu.scrollbackRows.nonEmpty, "2J must preserve scrollback")
    emu.feed("\u001b[3J")
    assertEquals(emu.scrollbackRows, Nil, "3J clears scrollback")
