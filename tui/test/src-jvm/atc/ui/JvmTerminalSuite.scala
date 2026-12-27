package atc.ui

import org.jline.terminal.Attributes
import org.jline.terminal.Attributes.{InputFlag, LocalFlag}
import org.jline.terminal.impl.ExternalTerminal

import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.nio.charset.StandardCharsets.UTF_8

/** JVM platform tests for [[JvmTerminal]]: raw mode entry and restoration, terminal reporting
  * toggles, UTF-16 surrogate pair reassembly, and idempotent close. */
class JvmTerminalSuite extends munit.FunSuite:

  private final class RecordingTerminal(in: ByteArrayInputStream, out: ByteArrayOutputStream)
      extends ExternalTerminal("test", "xterm-256color", in, out, UTF_8):
    @volatile private var recorded: Attributes | Null = null
    def lastAttributes: Attributes = Option(recorded).getOrElse(super.getAttributes.nn)
    override def setAttributes(attr: Attributes | Null): Unit =
      if attr != null then recorded = Attributes(attr)
      super.setAttributes(attr)

  private def openExternal(inputBytes: Array[Byte]): (JvmTerminal, RecordingTerminal, ByteArrayOutputStream) =
    val in = ByteArrayInputStream(inputBytes)
    val out = ByteArrayOutputStream()
    val jline = RecordingTerminal(in, out)
    val attrs = jline.getAttributes.nn
    attrs.setLocalFlag(LocalFlag.ICANON, true)
    attrs.setLocalFlag(LocalFlag.ECHO, true)
    attrs.setInputFlag(InputFlag.ICRNL, true)
    jline.setAttributes(attrs)
    (JvmTerminal(jline), jline, out)

  test("enters raw mode, writes reportsOn/reportsOff, flushes UTF-8, and restores attributes on close"):
    val (term, jline, out) = openExternal(Array.emptyByteArray)
    try
      assert(!term.plain)
      assert(term.unicode)
      assert(term.reportsFocus)
      val raw = jline.lastAttributes
      assert(!raw.getLocalFlag(LocalFlag.ICANON) && !raw.getLocalFlag(LocalFlag.ECHO))
      assert(!raw.getLocalFlag(LocalFlag.ISIG) && !raw.getInputFlag(InputFlag.ICRNL))
      assert(out.toString(UTF_8).contains(Terminal.reportsOn(focus = true)))

      term.write("hello 中文")
      term.flush()
      assert(out.toString(UTF_8).contains("hello 中文"))
    finally
      term.close()
      term.close() // idempotent

    val restored = jline.lastAttributes
    assert(restored.getLocalFlag(LocalFlag.ICANON) && restored.getLocalFlag(LocalFlag.ECHO))
    assert(restored.getInputFlag(InputFlag.ICRNL))
    assert(out.toString(UTF_8).contains(Terminal.reportsOff(focus = true)))

  test("reassembles UTF-16 surrogate pairs into full code points and preserves ASCII"):
    val (term, _, _) = openExternal("a😀b".getBytes(UTF_8))
    try
      assertEquals(term.read(100L), 'a'.toInt)
      assertEquals(term.read(100L), 0x1f600)
      assertEquals(term.read(100L), 'b'.toInt)
      assertEquals(term.read(100L), Terminal.Eof)
    finally term.close()
