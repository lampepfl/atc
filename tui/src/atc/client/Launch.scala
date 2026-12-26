package atc.client

import atc.Debug
import atc.ui.{Ansi, PlainTerminal, Terminal, Tui, Utf8Output}

import java.io.{InputStream, OutputStream}
import java.nio.file.{Files, Path, Paths}
import scala.util.control.NonFatal

/** Opens the terminal, launches the agent server, and runs [[TerminalClient]]. */
object Launch:
  /** Process streams and terminal-capability probes supplied by the native or JVM entry point. */
  final case class Streams(
    in: InputStream,
    out: OutputStream,
    err: OutputStream,
    inIsTerminal: Boolean,
    /** Open an interactive terminal on stdin/stdout when both are attached to a TTY. */
    interactive: () => Option[Terminal],
    unicode: Boolean = true,
  )

  /** Run the terminal UI against the server created by `connect` for `kind`
    * ([[AgentProcess.Menus]] or [[AgentProcess.Plain]]), returning its exit code. */
  def run(options: ClientOptions, streams: Streams)(connect: String => AgentProcess): Int =
    val interactive = if options.prompt then None else streams.interactive()
    val terminal = interactive.getOrElse:
      // Scripted (`-p`) runs keep stdout reserved for the model's answer.
      val out = if options.prompt then streams.err else streams.out
      PlainTerminal(streams.in, out, streams.unicode, echo = !streams.inIsTerminal)
    var tuiOpt = Option.empty[Tui]
    try
      val history = Option.when(!options.prompt)(home.map(_.resolve(".atc").nn.resolve("history").nn)).flatten
      val answer = Option.when(options.prompt)(Utf8Output(streams.out))
      val tui = Tui(terminal, history, answer)
      tuiOpt = Some(tui)
      val kind = if interactive.isDefined then AgentProcess.Menus else AgentProcess.Plain
      TerminalClient(tui, connect(kind), options).run()
    catch
      case NonFatal(e) =>
        val errOut = Utf8Output(streams.err)
        errOut.write(Ansi.sanitize(s"atc: ${Debug.message(e)}") + "\n")
        errOut.flush()
        Debug.trace(e)
        1
    finally
      tuiOpt match
        case Some(tui) => tui.close()
        case None => terminal.close()

  /** Locate the user's home directory consistently with the server, ignoring malformed env values. */
  private def home: Option[Path] =
    List(System.getProperty("user.home"), System.getenv("HOME"))
      .flatMap(Option(_))
      .filter(_.nonEmpty)
      .flatMap: raw =>
        try Some(Paths.get(raw).nn)
        catch case NonFatal(_) => None
      .find(Files.isDirectory(_))
