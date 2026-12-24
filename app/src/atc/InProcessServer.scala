package atc

import atc.client.AgentProcess
import atc.server.AgentServer

import java.io.{InputStream, OutputStream, PrintStream}
import java.nio.channels.{Channels, Pipe}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.CompletableFuture

/** The server on a thread of this process, for the terminal UI that runs on the JVM. It
  * speaks the same protocol, over pipes; `serve` is [[Main]]'s. */
private[atc] final class InProcessServer(serve: (InputStream, PrintStream) => Int)
    extends AgentProcess:
  private val toClient = Pipe.open().nn
  private val toServer = Pipe.open().nn
  val events: InputStream = Channels.newInputStream(toClient.source()).nn
  val messages: OutputStream = Channels.newOutputStream(toServer.sink()).nn
  private val ended = CompletableFuture[Int]()

  // A platform thread: it runs the session, whose Scala compiler needs one.
  private val thread = Thread((() => runServer()): Runnable, "atc-server")
  thread.setDaemon(true)
  thread.start()

  private def runServer(): Unit =
    val out = PrintStream(Channels.newOutputStream(toClient.sink()).nn, true, UTF_8)
    try ended.complete(serve(Channels.newInputStream(toServer.source()).nn, out))
    finally
      ended.complete(1)
      out.close()

  def exitCode(): Int = ended.get()
  /** The user does not want to wait: the client ends, and the process with it. */
  def destroy(): Unit =
    ended.complete(130)
    toClient.sink().nn.close()
