package atc

import atc.agent.TurnOutcome
import atc.commands.SlashCommand
import atc.config.{Config, ProjectTrust}
import atc.host.FileChange
import atc.llm.{CancelledException, ChatGPTAuth, TokenUsage}
import atc.memory.MemoryStore
import atc.perms.{Decision, PermissionAnswer, PermissionRequest}
import atc.platform.PlatformPath
import atc.skills.{Skill, Skills, SkillWritePreview}
import atc.ui.Ansi

import java.io.PrintStream
import java.nio.file.Path
import scala.concurrent.duration.FiniteDuration
import scala.util.control.NonFatal

/** Executes `atc -p ... --output json`: a single non-interactive turn reported via `reporter`.
  * Setup notices go to `messages` so the JSONL event stream on stdout stays unpolluted. */
private[atc] object HeadlessRun:
  def apply(args: Cli.Args, reporter: JsonReporter, messages: PrintStream, globalDir: Path = Config.globalDir): Int =
    val prompt = args.prompt.getOrElse(throw IllegalArgumentException("--output json requires -p / --prompt"))
    val configuration = Setup.load(args, SetupMessages(messages), globalDir)
    val models = Models(args, configuration, globalDir)
    def cleanup(action: => Unit): Unit =
      try action
      catch case NonFatal(e) => Debug.trace(e)
    var runtimeOpt = Option.empty[SessionCore.Runtime]
    try
      // Emitted only after the `start` event, which must come first.
      val startupWarnings = List.newBuilder[String]
      val (model, modelNamed) = models.initialWithSource(startupWarnings += _)
      val classified = models.classified: message =>
        startupWarnings += s"$message. Classified data is not sent to any model until /classifiedmodel chooses one."
      val projectRoot = Skills.projectRoot(args.cwd, globalDir)
      val cachedSkills = Skills.load(globalDir, Some(projectRoot), SlashCommand.reservedNames)
      val runtime = SessionCore.Runtime(
        args = args,
        cwd = args.cwd,
        globalDir = globalDir,
        configuration = configuration,
        models = models,
        initialModel = model,
        initialClassified = classified,
        agentUi = reporter,
        userPresent = false,
        canPredict = false,
        projectSkillsRoot = projectRoot,
        memoryStore = MemoryStore(globalDir, projectRoot),
        frontend = new SessionCore.Frontend:
          // Never reached: non-interactive runs decide these without prompting.
          def askPermission(request: PermissionRequest, timeout: Option[FiniteDuration]): PermissionAnswer =
            PermissionAnswer(Decision.Deny)
          def confirmSkill(preview: SkillWritePreview, timeout: Option[FiniteDuration]): Decision = Decision.Deny
          def askUser(question: String, options: List[String], multiple: Boolean): Option[String] = None
          def isInterrupted: Boolean = false
          def skills(): List[Skill] = cachedSkills
          override def onSandboxStatus(text: String): Unit = reporter.status(text)
          override def onSandboxError(message: String): Unit = reporter.error(message)
          override def onFileChanged(change: FileChange): Unit = reporter.fileChanged(change)
          override def onCommandRunning(commandLine: String): Unit = reporter.status(s"running $commandLine"),
      )
      runtimeOpt = Some(runtime)
      import runtime.{agent, policy, sandbox}
      val images = SessionCore.scriptedImages(args, policy)
      reporter.start(Main.Version, agent.model.ref, policy.mode.label, PlatformPath.display(args.cwd))
      startupWarnings.result().foreach(reporter.warn)
      SessionCore.warnIfCwdUnreadable(policy, args.cwd, SessionCore.UnreadableCwdAdvice, reporter.info)
      if !modelNamed then reporter.info(SessionCore.unnamedModelNote(models, agent))
      sandbox.warm()
      val started = System.nanoTime()
      val outcome =
        try agent.turn(sandbox.ensure(), prompt, () => false, images)
        catch
          case _: CancelledException | _: InterruptedException =>
            Thread.interrupted()
            TurnOutcome.Interrupted
          case NonFatal(e) =>
            reporter.error(Debug.describe(e))
            Debug.trace(e)
            TurnOutcome.Failed
      val usage = TokenUsage(agent.usage.input, agent.usage.output, agent.usage.cacheRead)
      reporter.result(outcome, (System.nanoTime() - started) / 1e9, agent.toolCalls, usage, agent.contextUsage)
      outcome.exitCode
    finally
      runtimeOpt.foreach: runtime =>
        cleanup(runtime.sandbox.close())
        cleanup(runtime.host.killProcesses())
        cleanup(runtime.host.stopMonitors())
      cleanup(models.close())
      if globalDir == Config.globalDir then cleanup(ChatGPTAuth.closeDefault())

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
