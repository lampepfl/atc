package atc.client

import java.io.{InputStream, OutputStream}

/** A running agent server (`atc --server`), either as a child process or in-process on the JVM. */
trait AgentProcess:
  /** Incoming JSONL event stream from the server. */
  def events: InputStream
  /** Outgoing JSONL message stream to the server. */
  def messages: OutputStream
  /** Block until the server exits and return its exit code. */
  def exitCode(): Int
  /** Terminate the server immediately without waiting for graceful shutdown. */
  def destroy(): Unit
  /** Trailing stderr lines captured from the server when stderr is not inherited. */
  def lastWords: String = ""

object AgentProcess:
  /** Client modes passed via `--client` to `atc --server`. */
  val Menus = "menus"
  val Plain = "plain"
