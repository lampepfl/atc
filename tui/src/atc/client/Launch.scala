package atc.client

import atc.Debug
import atc.ui.{Ansi, PlainTerminal, Terminal, Tui, Utf8Output}

import java.io.{InputStream, OutputStream}
import java.nio.file.{Files, Path, Paths}
import scala.util.control.NonFatal

/** Opens the terminal, starts the server for it and runs the client. */
object Launch:
  /** The process's streams and what they are connected to. */
  final case class Streams(
    in: InputStream,
    out: OutputStream,
    err: OutputStream,
    inIsTerminal: Boolean,
    /** An interactive terminal on standard input and output, when they are one. */
    interactive: () => Option[Terminal],
    unicode: Boolean = true,
  )

  /** Run the UI against the server that `connect` starts for a client of the given kind
    * ([[AgentProcess.Menus]] or [[AgentProcess.Plain]]); the exit code. */
  def run(options: ClientOptions, streams: Streams)(connect: String => AgentProcess): Int =
    val interactive = if options.prompt then None else streams.interactive()
    val terminal = interactive.getOrElse:
      // A scripted run keeps standard output for the answer.
      val out = if options.prompt then streams.err else streams.out
      PlainTerminal(streams.in, out, streams.unicode, echo = !streams.inIsTerminal)
    try
      val history = home.map(_.resolve(".atc").nn.resolve("history").nn)
      val answer = Option.when(options.prompt)(Utf8Output(streams.out))
      val tui = Tui(terminal, history, answer)
      try TerminalClient(
          tui,
          connect(if interactive.isDefined then AgentProcess.Menus else AgentProcess.Plain),
          options
        ).run()
      finally tui.close()
    catch
      case NonFatal(e) =>
        terminal.close()
        System.err.println(Ansi.sanitize(s"atc: ${Debug.message(e)}"))
        Debug.trace(e)
        1

  /** The user's home directory, as the server has it. */
  private def home: Option[Path] =
    List(System.getProperty("user.home"), System.getenv("HOME")).flatMap(Option(_)).filter(_.nonEmpty)
      .map(Paths.get(_).nn).find(Files.isDirectory(_))
