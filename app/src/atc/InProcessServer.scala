package atc

import atc.client.AgentProcess

import java.io.{IOException, InputStream, OutputStream, PrintStream}
import java.nio.channels.{Channels, Pipe}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.CompletableFuture

/** Runs the agent server on a daemon thread in this JVM over in-memory pipes, used by the
  * JVM terminal client (e.g. on Windows or when `ATC_TUI=jvm`). */
private[atc] final class InProcessServer(serve: (InputStream, PrintStream) => Int) extends AgentProcess:
  private val toClient = Pipe.open().nn
  private val toServer = Pipe.open().nn
  val events: InputStream = Channels.newInputStream(toClient.source()).nn
  val messages: OutputStream = Channels.newOutputStream(toServer.sink()).nn
  private val ended = CompletableFuture[Int]()

  // Platform thread: the session owns the Scala compiler/REPL, which requires one.
  private val thread = Threads.daemon("atc-server")(() => runServer())
  thread.start()

  private def runServer(): Unit =
    val in = Channels.newInputStream(toServer.source()).nn
    val out = PrintStream(Channels.newOutputStream(toClient.sink()).nn, true, UTF_8)
    var code = 1
    try code = serve(in, out)
    finally
      try in.close()
      catch case _: IOException => ()
      out.close()
      ended.complete(code)

  def exitCode(): Int = ended.get()

  /** Stop the in-process server immediately without waiting for graceful shutdown. */
  def destroy(): Unit =
    ended.complete(130)
    for ch <- List(toClient.sink().nn, toClient.source().nn, toServer.sink().nn, toServer.source().nn) do
      try ch.close()
      catch case _: IOException => ()
    thread.interrupt()
