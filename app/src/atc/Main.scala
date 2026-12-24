package atc

import atc.agent.SessionSnapshot

import atc.config.{Config, ProjectTrust}
import atc.ide.{IdeProtocol, IdeServer}
import atc.platform.PlatformPath./
import atc.ui.{Ansi, Tui}

import java.io.{FileDescriptor, FileOutputStream, PrintStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path
import scala.util.control.NonFatal

/** Command line entry point: parses the flags and starts [[App]]. */
object Main:
  /** Written by the build (`Versions.atc` in `build.mill`) into `atc/version.txt`. */
  lazy val Version: String = Resources.text("/atc/version.txt").map(_.trim).filter(_.nonEmpty).getOrElse("dev")

  lazy val usage: String =
    s"""atc $Version: a safety-first coding agent with tracked capabilities
       |
       |Usage: atc [options]
       |  -c, --config <file>   extra config file (merged over ~/.atc/config.json and the project's .atc/config.json)
       |  -C, --cwd <dir>       working directory (default: current)
       |  -m, --model <ref>     model to use: an alias from the config, or provider/alias
       |  -p, --prompt <text>   run one turn non-interactively and exit
       |  -i, --image <file>    attach an image file (repeatable; use with -p or interactive start)
       |      --output <fmt>    output format for -p: text (default) | json (JSONL events on stdout)
       |      --ide             run interactive JSONL protocol over stdin/stdout (for IDE plugins)
       |      --mode <mode>     sandbox mode: isolate | readonly | local | full (default: the config's "mode", else full)
       |      --auto            reject permission requests without asking
       |      --approve-all     auto-approve permission requests (trusted setups only)
       |      --init            write a starter ./.atc/config.json (project layer) and exit
       |      --init-global     write a starter ~/.atc/config.json (global layer) and exit
       |  -h, --help            show this help
       |  -v, --version         show the version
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
      else if args.ide then runIde(args)
      else run(args)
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

  private def runIde(args: Cli.Args): Int =
    val protocolIn = System.in.nn
    val protocolOut = captureUtf8Stdout()
    try IdeServer(args, protocolIn, protocolOut).run()
    catch
      case SessionCore.Exit(code) => code
      case e: Throwable =>
        val msg = Debug.message(e)
        IdeProtocol.writeLine(protocolOut, IdeProtocol.error(msg))
        System.err.println(Ansi.sanitize(s"atc: $msg"))
        Debug.trace(e)
        1

  private def run(args: Cli.Args): Int =
    // Open Tui outside App construction so signal handlers and the footer clean up even if
    // configuration or model initialization fails. In `--output json` mode, keep stdout strictly
    // reserved for JSONL events by capturing UTF-8 stdout and routing plain TUI messages to stderr.
    val json = Option.when(args.outputJson)(JsonReporter(captureUtf8Stdout()))
    val historyPath = Config.globalDir / "history"
    val tui =
      if args.outputJson then Tui.plainOn(System.err.nn, historyPath)
      else Tui(historyPath, nonInteractive = args.prompt.nonEmpty)
    try
      // Entering or leaving isolate mode moves the session to another directory: a new App
      // there, with the conversation carried over.
      var next: Option[(Cli.Args, Option[SessionSnapshot])] = Some((args, None))
      var code = 0
      while next.isDefined do
        val (current, resume) = next.get
        next = None
        try code = App(current, tui, json).run(resume)
        catch case App.Restart(moved, carried) => next = Some((moved, carried))
      code
    catch
      case SessionCore.Exit(code) => code
      case e: Throwable =>
        val msg = Debug.message(e)
        json.foreach(_.error(msg))
        System.err.println(Ansi.sanitize(s"atc: $msg"))
        Debug.trace(e)
        1
    finally tui.close()

  /** Report created starter files or fail if the target already exists. */
  private def report(target: Path, created: List[Path], todo: String): Int =
    if created.isEmpty then
      System.err.println(Ansi.sanitize(s"$target already exists"))
      1
    else
      println(Ansi.sanitize(s"Wrote ${created.mkString(" and ")}; $todo, then run atc again."))
      0
