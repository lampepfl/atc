package atc.client

import atc.Debug
import atc.concurrent.Locks.withLock
import atc.protocol.{ClientMessage, ServerEvent, Wire}

import java.io.{BufferedReader, InputStream, InputStreamReader, IOException, OutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.locks.ReentrantLock

/** The two streams to a server (`atc --server`), one JSON message a line on each. */
final class ServerConnection(events: InputStream, messages: OutputStream):
  private val lock = ReentrantLock()

  /** Send `message`; one the server is no longer there to read is dropped. */
  def send(message: ClientMessage): Unit = lock.withLock:
    try
      messages.write((ujson.write(Wire.encode(message)) + "\n").getBytes(UTF_8))
      messages.flush()
    catch case e: IOException => Debug.trace(e)

  /** Tell the server that nothing more will come, which ends it. */
  def close(): Unit = lock.withLock:
    try messages.close()
    catch case e: IOException => Debug.trace(e)

  /** Hand every event to `handle` until the server ends. */
  def receive(handle: ServerEvent => Unit): Unit =
    val reader = BufferedReader(InputStreamReader(events, UTF_8))
    try
      Iterator.continually(reader.readLine()).takeWhile(_ != null).map(_.nn).filter(_.nonEmpty).foreach: line =>
        Wire.decodeEvent(line) match
          case Right(event) => handle(event)
          case Left(why) => Debug.log(s"skipped a server event: $why")
    catch case e: IOException => Debug.trace(e)
