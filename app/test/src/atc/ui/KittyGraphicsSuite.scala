package atc.ui

import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.Base64

/** Kitty graphics detection and image drawing (see [[KittyGraphics]]). */
class KittyGraphicsSuite extends munit.FunSuite:
  private val E = "\u001b"
  private val Ok = s"${E}_Gi=31;OK$E\\"
  private val Attributes = s"$E[?62;22c"

  test("a reply confirms support only with the graphics OK, and carries the cell size when reported"):
    import KittyGraphics.{parseReply, isComplete, CellSize, DefaultCell}
    assertEquals(parseReply(s"$Ok$E[6;18;9t$Attributes"), Some(CellSize(9, 18)))
    assertEquals(parseReply(s"$Ok$Attributes"), Some(DefaultCell))
    assertEquals(parseReply(s"$E[6;18;9t$Attributes"), None) // tmux, xterm.js: no graphics reply
    assertEquals(parseReply(s"${E}_Gi=31;ENOTSUPPORTED:x$E\\$Attributes"), None)
    assert(isComplete(s"$Ok$Attributes") && !isComplete(Ok))

  test("detect sends the probe in raw mode and reads the terminal's answer"):
    val out = ByteArrayOutputStream()
    val reply = ByteArrayInputStream(s"$Ok$E[6;20;10t$Attributes".getBytes(UTF_8))
    val terminal = TestTerminal.external(reply, out)
    try
      assertEquals(KittyGraphics.detect(terminal), Some(KittyGraphics.CellSize(10, 20)))
      assert(out.toString(UTF_8).contains(KittyGraphics.Probe))
    finally terminal.close()
    // No answer at all: off after the timeout.
    val silent = TestTerminal.external()
    try assertEquals(KittyGraphics.detect(silent), None)
    finally silent.close()

  test("cells keep the natural size and aspect ratio inside the bounds"):
    val cell = KittyGraphics.CellSize(10, 20)
    assertEquals(KittyGraphics.cells(100, 40, cell, 80, 30), (10, 2))
    assertEquals(KittyGraphics.cells(1600, 400, cell, 80, 30), (80, 10)) // narrowed to the width
    assertEquals(KittyGraphics.cells(400, 1600, cell, 80, 30), (15, 30)) // shortened to the height
    assertEquals(KittyGraphics.cells(3, 3, cell, 80, 30), (1, 1))

  test("draw makes room, places the image without moving the cursor, chunks the data, and ends a line"):
    val png = Array.tabulate[Byte](5000)(_.toByte)
    val drawn = KittyGraphics.draw(png, column = 2, columns = 12, rows = 3)
    assert(drawn.startsWith(s"\n\n\n$E[3A$E[3G${E}_Ga=T,f=100,t=d,q=2,C=1,c=12,r=3,m=1;"), drawn.take(80))
    assert(drawn.endsWith(s"$E\\$E[2B\n"), drawn.takeRight(20))
    val payload = """_G[^;]*;([^\u001b]*)""".r.findAllMatchIn(drawn).map(_.group(1).nn).toList
    assertEquals(payload.map(_.length).max, 4096)
    assertEquals(Base64.getDecoder.decode(payload.mkString).toList, png.toList)
    assert(drawn.contains(s"${E}_Gm=0;"), "the last chunk ends the transmission")
    assert(!KittyGraphics.draw(png, 0, 4, 1).contains(s"$E[0B"), "one row needs no move down")
