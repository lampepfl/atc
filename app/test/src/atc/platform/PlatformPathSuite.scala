package atc.platform

import atc.{ProcessFixture, TestEnv}
import atc.platform.PlatformPath./

import java.nio.file.{Files, Path}

/** Unit tests for `PlatformPath`, `Interruptible`, and `Clipboard.runCommand`. */
class PlatformPathSuite extends munit.FunSuite:
  test("Path./ extension resolves string and Path children cleanly"):
    val dir = TestEnv.tempDir("atc-platform-path")
    val child = dir / "sub" / Path.of("file.txt").nn
    assertEquals(child, dir.resolve("sub").nn.resolve("file.txt").nn)

  test("relativeTo and displayRelative format paths under and outside cwd"):
    val dir = TestEnv.tempDir("atc-display-relative")
    val nested = dir / ".atc" / "config.json"
    val outside = TestEnv.tempDir("atc-display-outside") / "other.json"
    assertEquals(PlatformPath.relativeTo(dir, dir), Some("."))
    assertEquals(PlatformPath.relativeTo(dir, nested), Some(".atc/config.json"))
    assertEquals(PlatformPath.relativeTo(dir, outside), None)
    assertEquals(PlatformPath.displayRelative(dir, nested), ".atc/config.json")
    assertEquals(
      PlatformPath.displayRelative(dir, outside),
      PlatformPath.display(outside.toAbsolutePath.nn.normalize.nn)
    )

  test("expandHome preserves literal POSIX backslashes under ~/ while accepting ~\\"):
    if !Platform.isWindows then
      assertEquals(PlatformPath.expandHome("~/a\\b.txt"), (PlatformPath.userHome / "a\\b.txt").toString)
    assertEquals(
      PlatformPath.expandHome("~\\nested\\config.json"),
      (PlatformPath.userHome / "nested" / "config.json").toString,
    )
    assertEquals(PlatformPath.expandHome("~"), PlatformPath.userHome.toString)

  test("samePath delegates to within using platform case semantics"):
    val dir = TestEnv.tempDir("atc-same-path")
    val sub = Files.createDirectories(dir / "SubDir").nn
    val file = Files.writeString(sub / "Test.txt", "hi").nn
    assert(PlatformPath.samePath(file, dir / "SubDir" / ".." / "SubDir" / "Test.txt"))
    assert(!PlatformPath.samePath(file, sub))
    if Platform.caseInsensitivePaths then
      assert(PlatformPath.samePath(file, dir / "subdir" / "test.txt"))

  test("windowsValidationError detects reserved stems with trailing spaces"):
    assert(PlatformPath.windowsValidationError("NUL   .txt").exists(_.contains("reserved")))
    assert(PlatformPath.windowsValidationError("COM1 .log").exists(_.contains("reserved")))
    assertEquals(PlatformPath.windowsValidationError(".env"), None)

  test("Interruptible checks thread interruption on the very first character read"):
    val seq = Interruptible("ab")
    assertEquals(seq.charAt(0), 'a')
    Thread.currentThread().interrupt()
    val interrupted =
      try
        val interruptedSeq = Interruptible("ab")
        interruptedSeq.charAt(0)
        false
      catch case _: InterruptedException => true
      finally Thread.interrupted() // clear interrupt flag for subsequent tests
    assert(interrupted, "expected InterruptedException on first charAt(0)")

  test("Clipboard.runCommand enforces timeout while reading stdout"):
    val cmd = ProcessFixture.argv(ProcessFixture.command("sleep", "15000"))
    val start = System.nanoTime()
    val res = Clipboard.runCommand(cmd, timeoutMillis = 300L, maxBytes = 1024)
    val elapsedMs = (System.nanoTime() - start) / 1_000_000L
    assertEquals(res, Left("Reading the clipboard timed out."))
    assert(elapsedMs < 5000L, s"timeout took ${elapsedMs}ms")

  test("Clipboard.runCommand reports size limit before checking process exit code"):
    val cmd =
      if !Platform.isWindows then List("sh", "-c", "yes 0123456789")
      else ProcessFixture.argv(ProcessFixture.command("echo", "x" * 200))
    val res = Clipboard.runCommand(cmd, timeoutMillis = 5000L, maxBytes = 16)
    res match
      case Left(msg) => assert(msg.contains("exceeds the"), msg)
      case Right(bytes) => fail(s"expected size limit error, got ${bytes.length} bytes")
