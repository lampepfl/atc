package atc

import atc.client.{AgentProcess, ClientOptions, Launch}
import atc.config.{Config, ProjectTrust}
import atc.protocol.ServerEvent
import atc.server.{AgentServer, ServerTransport}
import atc.ui.{Ansi, JvmTerminal}

import java.io.{FileDescriptor, FileOutputStream, InputStream, PrintStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path
import scala.util.control.NonFatal

/** Command line entry point: parses the flags and starts the server, a scripted run or the terminal UI. */
object Main:
  /** Written by the build (`Versions.atc` in `build.mill`) into `atc/version.txt`. */
  lazy val Version: String = Resources.text("/atc/version.txt").map(_.trim).filter(_.nonEmpty).getOrElse("dev")

  lazy val usage: String =
    s"""atc $Version: a safety-first coding agent with tracked capabilities
       |
       |Usage: atc [options]
       |  -c, --config <file>      extra config file (merged over ~/.atc/config.json and the project's .atc/config.json)
       |  -C, --cwd <dir>          working directory (default: current)
       |  -m, --model <ref>        model to use: an alias from the config, or provider/alias
       |  -p, --prompt <text>      run one turn non-interactively and exit
       |  -i, --image <file>       attach an image file (repeatable; use with -p or interactive start)
       |      --output <fmt>       output format for -p: text (default) | json (JSONL events on stdout)
       |      --server             serve a UI or an editor plugin: JSONL protocol on stdin/stdout (alias: --ide)
       |      --client <kind>      client type for --server: panels (editors; default) | menus | plain
       |      --mode <mode>        sandbox mode: readonly | local | full (default: the config's "mode", else full)
       |      --auto-reject [sec]  auto-reject unanswered permission requests after <sec> seconds (default: 0, immediate)
       |      --approve-all        auto-approve permission requests (trusted setups only)
       |      --init               write a starter ./.atc/config.json (project layer) and exit
       |      --init-global        write a starter ~/.atc/config.json (global layer) and exit
       |  -h, --help               show this help
       |  -v, --version            show the version
       |""".stripMargin

  def main(argv: Array[String]): Unit =
    val args: Cli.Args =
      try
        val launched = LauncherEnvironment.arguments(argv.toList, ProcessEnvironment.get)
        Cli.validate(Cli.parse(launched))
      catch
        case e: IllegalArgumentException =>
          System.err.println(Ansi.sanitize(Debug.message(e)))
          sys.exit(2)
    val exitCode =
      if args.help then
        println(usage)
        0
      else if args.version then
        println(s"atc $Version")
        0
      else if args.initGlobal then
        initializing(report(Config.globalPath, Config.ensureGlobal(), "fill in the API keys and edit the permissions"))
      else if args.init then
        initializing:
          report(
            Config.projectPath(args.cwd),
            ProjectTrust.initProject(args.cwd, Config.globalDir),
            "edit the project's permissions"
          )
      else if args.server then serve(args)
      else if args.outputJson then runHeadless(args)
      else runTui(args)
    sys.exit(exitCode)

  /** Run `--init` or `--init-global`, reporting failures sanitized to stderr rather than
    * exposing raw JVM stack traces (which may contain untrusted paths). */
  private def initializing(body: => Int): Int =
    try body
    catch
      case NonFatal(e) =>
        System.err.println(Ansi.sanitize(s"atc: ${Debug.message(e)}"))
        Debug.trace(e)
        1

  /** Capture the process's stdout as an explicit UTF-8 stream and redirect `System.out`
    * to stderr so stray JVM/SDK writes or REPL stream swaps can never corrupt JSONL framing,
    * and non-ASCII output never depends on the platform stdout encoding. */
  private def captureUtf8Stdout(): PrintStream =
    val out = PrintStream(FileOutputStream(FileDescriptor.out), true, UTF_8)
    System.setOut(System.err)
    out

  private def serve(args: Cli.Args): Int =
    val protocolIn = System.in.nn
    serve(args, protocolIn, captureUtf8Stdout())

  private def serve(args: Cli.Args, in: InputStream, out: PrintStream): Int =
    // The terminal client shows the event; anyone else may only see stderr.
    reporting(
      message => ServerTransport.write(out, ServerEvent.Error(message)),
      log = args.client == Cli.Client.Panels
    ):
      AgentServer(args, in, out).run()

  private def runHeadless(args: Cli.Args): Int =
    val reporter = JsonReporter(captureUtf8Stdout())
    reporting(reporter.error)(HeadlessRun(args, reporter, System.err.nn))

  /** Run `body` and return its exit code; failures are reported via `tell` and, when `log` is true, to stderr. */
  private def reporting(tell: String => Unit, log: Boolean = true)(body: => Int): Int =
    try body
    catch
      case SessionCore.Exit(code) => code
      case e: Throwable =>
        val msg = Debug.message(e)
        tell(msg)
        if log then System.err.println(Ansi.sanitize(s"atc: $msg"))
        Debug.trace(e)
        1

  /** Run the terminal UI in-process when the native client is unavailable. */
  private def runTui(args: Cli.Args): Int =
    val options = ClientOptions(prompt = args.prompt.isDefined, images = args.images.map(_.toString))
    val in = System.in.nn
    val out = captureUtf8Stdout()
    val streams = Launch.Streams(
      in = in,
      out = out,
      err = PrintStream(FileOutputStream(FileDescriptor.err), true, UTF_8),
      inIsTerminal = System.console() != null,
      interactive = () => JvmTerminal.open(),
    )
    Launch.run(options, streams): kind =>
      val client = if kind == AgentProcess.Menus then Cli.Client.Menus else Cli.Client.Plain
      val images = if options.prompt then args.images else Nil
      InProcessServer(serve(args.copy(server = true, client = client, images = images), _, _))

  /** Report created starter files or fail if the target already exists. */
  private def report(target: Path, created: List[Path], todo: String): Int =
    if created.isEmpty then
      System.err.println(Ansi.sanitize(s"$target already exists"))
      1
    else
      println(Ansi.sanitize(s"Wrote ${created.mkString(" and ")}; $todo, then run atc again."))
      0
