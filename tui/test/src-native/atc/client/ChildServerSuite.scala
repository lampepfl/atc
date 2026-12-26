package atc.client

import java.nio.charset.StandardCharsets.UTF_8

/** Scala Native platform tests for [[ChildServer]]: stdio piping, UTF-8-safe stderr tail
  * capture (`lastWords`), and forcible termination (`destroy`). */
class ChildServerSuite extends munit.FunSuite:

  test("pipes stdin/stdout to child process and reports exit code"):
    val child = ChildServer(List("/bin/sh", "-c", "read line; echo \"got:$line\"; exit 7"), showErrors = false)
    child.messages.write("hello\n".getBytes(UTF_8))
    child.messages.flush()
    child.messages.close()
    val out = String(child.events.readAllBytes(), UTF_8).trim
    assertEquals(out, "got:hello")
    assertEquals(child.exitCode(), 7)

  test("captures bounded stderr tail in lastWords without splitting multi-byte UTF-8"):
    // Emit >40 KiB of 3-byte UTF-8 characters on stderr so ChildServer trims its 32 KiB ring buffer.
    val script =
      """i=0; while [ "$i" -lt 400 ]; do printf '中中中中中中中中中中中中中中中中中中中中中中中中中中中中中中中中 %d\n' "$i" >&2; i=$((i+1)); done; exit 1"""
    val child = ChildServer(List("/bin/sh", "-c", script), showErrors = false)
    assertEquals(child.exitCode(), 1)
    val words = child.lastWords
    val lines = words.linesIterator.toList
    assertEquals(lines.size, 12)
    assert(lines.last.endsWith(" 399"), lines)
    assert(!words.contains('\ufffd'), s"ring buffer split a UTF-8 sequence:\n$words")

  test("destroy forcibly terminates a long-running child process"):
    val child = ChildServer(List("/bin/sh", "-c", "sleep 30"), showErrors = false)
    child.destroy()
    val code = child.exitCode()
    assertNotEquals(code, 0)
