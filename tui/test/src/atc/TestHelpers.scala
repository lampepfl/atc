package atc

import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit

object TestHelpers:
  def eventually(what: String, timeoutMs: Long = 5000L, pollMs: Long = 10L)(condition: => Boolean)(using
    munit.Location
  ): Unit =
    val deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(timeoutMs)
    while !condition && System.nanoTime() < deadline do Thread.sleep(pollMs)
    if !condition then munit.Assertions.fail(s"timed out waiting for $what")

  /** A new directory below the system's temporary one. */
  def tempDir(prefix: String): Path = Files.createTempDirectory(prefix).nn.toRealPath().nn
