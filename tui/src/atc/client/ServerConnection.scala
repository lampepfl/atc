package atc.client

import atc.Debug
import atc.concurrent.Locks.withLock
import atc.protocol.{ClientMessage, ServerEvent, Wire}

import java.io.{BufferedReader, InputStream, InputStreamReader, IOException, OutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.locks.ReentrantLock

/** Bidirectional JSONL connection to an agent server (`atc --server`), one JSON object per line. */
final class ServerConnection(events: InputStream, messages: OutputStream):
  private val lock = ReentrantLock()

  /** Send `message` to the server, ignoring writes once the pipe has closed. */
  def send(message: ClientMessage): Unit = lock.withLock:
    try
      messages.write((ujson.write(Wire.encode(message)) + "\n").getBytes(UTF_8))
      messages.flush()
    catch case e: IOException => Debug.trace(e)

  /** Close the outgoing stream to signal EOF to the server. */
  def close(): Unit = lock.withLock:
    try messages.close()
    catch case e: IOException => Debug.trace(e)

  /** Read server events and dispatch each to `handle` until EOF or I/O failure. */
  def receive(handle: ServerEvent => Unit): Unit =
    val reader = BufferedReader(InputStreamReader(events, UTF_8))
    try
      Iterator.continually(reader.readLine()).takeWhile(_ != null).map(_.nn).filter(_.nonEmpty).foreach: line =>
        Wire.decodeEvent(line) match
          case Right(event) => handle(event)
          case Left(why) => Debug.log(s"skipped a server event: $why")
    catch case e: IOException => Debug.trace(e)
    finally
      try reader.close()
      catch case _: IOException => ()
