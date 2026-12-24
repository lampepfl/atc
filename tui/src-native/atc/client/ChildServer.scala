package atc.client

import atc.Debug
import atc.concurrent.Locks.withLock
import atc.ui.Background

import java.io.{InputStream, IOException, OutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.locks.ReentrantLock

/** Agent server spawned as a child process. When `showErrors` is true, stderr is inherited;
  * otherwise (while the TUI owns the screen) only the tail of stderr is buffered in case the
  * server exits unexpectedly. */
final class ChildServer(command: List[String], showErrors: Boolean) extends AgentProcess:
  private val process =
    val builder = ProcessBuilder(command*)
    if showErrors then builder.redirectError(ProcessBuilder.Redirect.INHERIT)
    builder.start().nn
  def events: InputStream = process.getInputStream.nn
  def messages: OutputStream = process.getOutputStream.nn
  def exitCode(): Int = process.waitFor()
  def destroy(): Unit =
    val _ = process.destroyForcibly()

  private val tailLock = ReentrantLock()
  private val tail = java.io.ByteArrayOutputStream()
  private val drain = Option.unless(showErrors)(Background.start("atc-server-errors")(collect()))
  private def collect(): Unit =
    val in = process.getErrorStream.nn
    val buffer = new Array[Byte](4096)
    try
      var n = in.read(buffer)
      while n >= 0 do
        tailLock.withLock:
          if tail.size > ChildServer.MaxErrorBytes then
            val raw = tail.toByteArray.nn
            var start = raw.length - ChildServer.MaxErrorBytes / 2
            while start < raw.length && (raw(start) & 0xc0) == 0x80 do start += 1
            tail.reset()
            tail.write(raw, start, raw.length - start)
          tail.write(buffer, 0, n)
        n = in.read(buffer)
    catch case e: IOException => Debug.trace(e)
    finally
      try in.close()
      catch case _: IOException => ()

  override def lastWords: String =
    drain.foreach: thread =>
      try thread.join(500)
      catch case _: InterruptedException => Thread.currentThread().interrupt()
    tailLock.withLock(String(tail.toByteArray.nn, UTF_8)).linesIterator.toList.takeRight(12).mkString("\n")

object ChildServer:
  private val MaxErrorBytes = 32 * 1024
