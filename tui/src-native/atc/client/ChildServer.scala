package atc.client

import atc.Debug
import atc.ui.Background

import java.io.{InputStream, IOException, OutputStream}
import java.nio.charset.StandardCharsets.UTF_8

/** The server as a child process. With `showErrors` its standard error is this process's own;
  * otherwise, where the UI owns the screen, only its end is kept. */
final class ChildServer(command: List[String], showErrors: Boolean) extends AgentProcess:
  private val process =
    val builder = ProcessBuilder(command*)
    if showErrors then builder.redirectError(ProcessBuilder.Redirect.INHERIT)
    builder.start().nn
  def events: InputStream = process.getInputStream.nn
  def messages: OutputStream = process.getOutputStream.nn
  def exitCode(): Int = process.waitFor()
  def destroy(): Unit = process.destroy()

  private val tail = java.io.ByteArrayOutputStream()
  private val drain = Option.unless(showErrors)(Background.start("atc-server-errors")(collect()))
  private def collect(): Unit =
    val in = process.getErrorStream.nn
    val buffer = new Array[Byte](4096)
    try
      var n = in.read(buffer)
      while n >= 0 do
        tail.synchronized:
          if tail.size > ChildServer.MaxErrorBytes then
            val kept = tail.toByteArray.nn.takeRight(ChildServer.MaxErrorBytes / 2)
            tail.reset()
            tail.write(kept)
          tail.write(buffer, 0, n)
        n = in.read(buffer)
    catch case e: IOException => Debug.trace(e)

  override def lastWords: String =
    drain.foreach(_.join(500))
    tail.synchronized(String(tail.toByteArray, UTF_8)).linesIterator.toList.takeRight(12).mkString("\n")

object ChildServer:
  private val MaxErrorBytes = 32 * 1024
