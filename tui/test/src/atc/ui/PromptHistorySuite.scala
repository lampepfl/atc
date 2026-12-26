package atc.ui

import atc.TuiHelpers

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files

/** Unit tests for [[PromptHistory]]: persistence, escaping, filtering, atomic trimming,
  * malformed UTF-8 resilience, owner-only permissions, and symlink refusal. */
class PromptHistorySuite extends munit.FunSuite:

  test("round-trips multi-line, backslash, CR, and Unicode entries and filters blank/space/duplicate inputs"):
    val dir = TuiHelpers.tempDir("atc-history-rw")
    val file = PromptHistory.secure(dir.resolve("history").nn)
    val h1 = PromptHistory(Some(file))
    h1.add("   ") // blank: ignored
    h1.add(" secret") // leading space: ignored
    h1.add("first line\nsecond\\path\rwith 中文")
    h1.add("first line\nsecond\\path\rwith 中文") // consecutive duplicate: ignored
    h1.add("second entry")
    assertEquals(h1.entries, Vector("first line\nsecond\\path\rwith 中文", "second entry"))

    val h2 = PromptHistory(Some(file))
    assertEquals(h2.entries, h1.entries)

  test("trims oversized history files back to MaxEntries and tolerates corrupt UTF-8 bytes"):
    val dir = TuiHelpers.tempDir("atc-history-trim")
    val file = PromptHistory.secure(dir.resolve("history").nn)
    val lines = (1 to 5010).map(i => s"${1000L + i}:entry-$i").mkString("", "\n", "\n")
    Files.writeString(file, lines, UTF_8)

    val loaded = PromptHistory(Some(file))
    assertEquals(loaded.entries.size, 1000)
    assertEquals(loaded.entries.head, "entry-4011")
    assertEquals(loaded.entries.last, "entry-5010")
    // The file on disk was trimmed down to 1000 lines as well.
    assertEquals(Files.readAllLines(file, UTF_8).nn.size, 1000)

    // Corrupt UTF-8 bytes inside one line degrade gracefully without dropping surrounding entries.
    val raw = "100:good-before\n200:bad-".getBytes(UTF_8) ++ Array(0xff.toByte, 0xfe.toByte) ++
      "\n300:good-after\n"
        .getBytes(UTF_8)
    Files.write(file, raw)
    val recovered = PromptHistory(Some(file))
    assertEquals(recovered.entries.head, "good-before")
    assert(recovered.entries(1).startsWith("bad-"), recovered.entries(1))
    assertEquals(recovered.entries.last, "good-after")

  test("history is an owner-only regular file where POSIX permissions exist"):
    val dir = TuiHelpers.tempDir("atc-history-perms")
    val history = dir.resolve("nested/history").nn
    assertEquals(PromptHistory.secure(history), history.toRealPath())
    assert(Files.isRegularFile(history))
    val view = Files.getFileAttributeView(history, classOf[java.nio.file.attribute.PosixFileAttributeView])
    if view != null then
      val permissive = java.nio.file.attribute.PosixFilePermissions.fromString("rw-r--r--")
      Files.setPosixFilePermissions(history, permissive)
      PromptHistory.secure(history)
      val perms = Files.getPosixFilePermissions(history).nn
      assertEquals(perms, java.nio.file.attribute.PosixFilePermissions.fromString("rw-------"))

  test("history refuses a final symbolic link"):
    val dir = TuiHelpers.tempDir("atc-history-link")
    val target = dir.resolve("target").nn
    Files.writeString(target, "do not append here")
    val link = dir.resolve("history-link").nn
    val linked =
      try Files.createSymbolicLink(link, target) != null
      catch case _: Exception => false
    assume(linked, "symbolic links are unavailable for this account")
    val e = intercept[IllegalArgumentException](PromptHistory.secure(link))
    assert(e.getMessage.nn.contains("symbolic link"), e.getMessage)
    assertEquals(Files.readString(target), "do not append here")
