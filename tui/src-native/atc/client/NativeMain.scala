package atc.client

import atc.ui.{NativeTerminal, TerminalCalls}

import java.io.{FileDescriptor, FileInputStream, FileOutputStream}
import scala.scalanative.libc.string.strerror
import scala.scalanative.posix.unistd
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

/** `atc-tui <server command> -- [atc options]`: the terminal UI, which starts the server with
  * the command the launcher gives. What needs no UI, such as `--help`, `--server` or
  * `--output json`, is handed to that command as it is. */
object NativeMain:
  def main(argv: Array[String]): Unit =
    val (command, rest) = argv.toList.span(_ != Separator)
    if command.isEmpty || rest.isEmpty then
      System.err.println("atc-tui: started by the atc launcher, as atc-tui <server command> -- [atc options]")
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
          // A user who sends the errors elsewhere (`2>log`) wants them there.
          val showErrors = kind == AgentProcess.Plain || !NativeTerminal.isTerminal(2)
          ChildServer(command ++ options.serverArguments(args, kind), showErrors)
        sys.exit(NativeTerminal.endedBy.fold(code)(128 + _))

  private val Separator = "--"

  /** Replace this program by `command`. */
  private def become(command: List[String]): Nothing =
    Zone:
      val arguments = alloc[CString](command.size + 1)
      command.zipWithIndex.foreach((argument, index) => arguments(index) = toCString(argument))
      arguments(command.size) = null.asInstanceOf[CString]
      val _ = unistd.execvp(arguments(0), arguments)
      System.err.println(
        s"atc: cannot run ${command.head}: ${fromCString(strerror(scala.scalanative.libc.errno.errno))}"
      )
    sys.exit(127)
