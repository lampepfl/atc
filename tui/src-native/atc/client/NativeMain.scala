package atc.client

import atc.ui.{Ansi, NativeTerminal, TerminalCalls}

import java.io.{FileDescriptor, FileInputStream, FileOutputStream}
import scala.scalanative.libc.errno as cErrno
import scala.scalanative.libc.string.strerror
import scala.scalanative.posix.errno as posixErrno
import scala.scalanative.posix.unistd
import scala.scalanative.unsafe.*

/** Entry point for the native terminal client (`atc-tui <server command> -- [atc options]`).
  * Starts the agent server with the command supplied by the launcher; invocations that need no
  * terminal UI (`--help`, `--server`, `--output json`, ...) are handed directly to that command
  * via `execvp`. */
object NativeMain:
  def main(argv: Array[String]): Unit =
    val (command, rest) = argv.toList.span(_ != Separator)
    if command.isEmpty || rest.isEmpty then
      System.err.println("Usage: atc-tui <server command> -- [atc options] (normally started by the atc launcher)")
      sys.exit(2)
    val args = rest.tail
    ClientOptions.of(args) match
      case None => become(command ++ args)
      case Some(options) =>
        TerminalCalls.atc_report_broken_pipes()
        val out = FileOutputStream(FileDescriptor.out)
        val err = FileOutputStream(FileDescriptor.err)
        val code = Launch.run(
          options,
          Launch.Streams(
            in = FileInputStream(FileDescriptor.in),
            out = out,
            err = err,
            inIsTerminal = NativeTerminal.isTerminal(0),
            interactive = () => NativeTerminal.open(out),
            unicode = options.prompt || NativeTerminal.unicodeLocale,
          ),
        ): kind =>
          // Preserve redirected stderr (e.g. `2>log`) so diagnostics go where the caller sent them.
          val showErrors = kind == AgentProcess.Plain || !NativeTerminal.isTerminal(2)
          ChildServer(command ++ options.serverArguments(args, kind), showErrors)
        sys.exit(NativeTerminal.endedBy.fold(code)(128 + _))

  private val Separator = "--"

  /** Replace this process with `command` via `execvp`. */
  private def become(command: List[String]): Nothing =
    val err = Zone:
      val arguments = alloc[CString](command.size + 1)
      command.zipWithIndex.foreach((argument, index) => arguments(index) = toCString(argument))
      arguments(command.size) = null.asInstanceOf[CString]
      val _ = unistd.execvp(arguments(0), arguments)
      cErrno.errno
    val detail =
      val raw = strerror(err)
      if raw != null then fromCString(raw) else s"errno $err"
    System.err.println(Ansi.sanitize(s"atc: cannot run ${command.head}: $detail"))
    val exitCode = if err == posixErrno.EACCES || err == posixErrno.ENOEXEC then 126 else 127
    sys.exit(exitCode)
