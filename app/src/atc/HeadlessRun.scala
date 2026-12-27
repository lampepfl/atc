package atc

import atc.config.{Config, ProjectTrust}
import atc.host.FileChange
import atc.llm.ChatGPTAuth
import atc.platform.PlatformPath
import atc.ui.Ansi

import java.io.PrintStream
import java.nio.file.Path
import scala.util.Using

/** Executes `atc -p ... --output json`: a single non-interactive turn reported via `reporter`.
  * Setup notices go to `messages` so the JSONL event stream on stdout stays unpolluted. */
private[atc] object HeadlessRun:
  def apply(args: Cli.Args, reporter: JsonReporter, messages: PrintStream, globalDir: Path = Config.globalDir): Int =
    val prompt = args.prompt.getOrElse(throw IllegalArgumentException("--output json requires -p / --prompt"))
    val configuration = Setup.load(args, SetupMessages(messages), globalDir)
    // Warnings must follow the start event on the JSON stream.
    val startupWarnings = List.newBuilder[String]
    def warn(message: String): Unit = startupWarnings += message
    val frontend = new SessionCore.Frontend:
      def onError(message: String): Unit = reporter.error(message)
      override def onFileChanged(change: FileChange): Unit = reporter.fileChanged(change)
      override def onCommandRunning(commandLine: String): Unit = reporter.status(s"running $commandLine")

    try
      Using.resource(SessionCore.Runtime.open(args, globalDir, configuration, reporter, frontend, warn)): runtime =>
        import runtime.{agent, policy, sandbox}
        val images = SessionCore.scriptedImages(args, policy)
        reporter.start(Main.Version, agent.model.ref, policy.mode.label, PlatformPath.display(args.cwd))
        startupWarnings.result().foreach(reporter.warn)
        SessionCore.warnIfCwdUnreadable(policy, args.cwd, SessionCore.UnreadableCwdAdvice, reporter.info)
        runtime.announceModel()
        sandbox.warm()
        val started = System.nanoTime()
        val outcome = runtime.turnOutcome(agent.turn(sandbox.ensure(), prompt, () => false, images))
        val seconds = (System.nanoTime() - started) / 1e9
        reporter.result(outcome, seconds, agent.toolCalls, agent.usage, agent.contextUsage)
        outcome.exitCode
    finally if globalDir == Config.globalDir then SessionCore.cleanup(ChatGPTAuth.closeDefault())

  /** Non-interactive setup UI: prints notices to `out` and declines all prompts. */
  private final class SetupMessages(out: PrintStream) extends Setup.Ui:
    def menusAvailable: Boolean = false
    def chooseIndex(title: String, options: List[String], initial: Int): Option[Int] = None
    def chooseMany(title: String, options: List[String], checked: Set[Int]): Option[Set[Int]] = None
    def confirm(question: String): Boolean = false
    def askTrust(summary: ProjectTrust.PromptSummary): Option[String] = None
    def askText(question: String): Option[String] = None
    def askSecret(question: String): Option[String] = None
    def println(text: String): Unit = out.println(Ansi.sanitize(text))
    def info(text: String): Unit = println(text)
    def success(text: String): Unit = println(text)
    def warn(text: String): Unit = println(s"! $text")
    def error(text: String): Unit = println(s"x $text")
