package atc.client

import java.io.{InputStream, OutputStream}

/** A running server: `atc --server` as a child process, or one in this process. */
trait AgentProcess:
  /** The events it writes, and the messages it reads. */
  def events: InputStream
  def messages: OutputStream
  /** Wait for its end: the exit code. */
  def exitCode(): Int
  /** End it without waiting for its cleanup. */
  def destroy(): Unit
  /** The last of what it wrote to its standard error, where that is not shown already. */
  def lastWords: String = ""

object AgentProcess:
  /** The kind of client a server is told it has (`--client`). */
  val Menus = "menus"
  val Plain = "plain"
