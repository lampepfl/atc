package atc

import atc.agent.{Agent, AgentEnvironment, AgentUI, InputPredictor, TurnOutcome}
import atc.commands.SlashCommand
import atc.concurrent.Locks.withLock
import atc.config.{
  Config,
  ConfigEdits,
  ConfigLayer,
  Configuration,
  KeyBindings,
  ModelCatalog,
  ModelSpec,
  ObjectText,
  ProjectConventions,
  ProjectRules,
  ProviderEdits,
}
import atc.host.{FileChange, Host, HostLlm, HostOutput, HostUi}
import atc.lib.Todo
import atc.llm.{CancelledException, ChatModel, ImageInput, Images}
import atc.memory.MemoryStore
import atc.perms.{
  Decision,
  GitIgnore,
  Mode,
  NetRequest,
  NetworkPattern,
  PermissionAnswer,
  PermissionPrompter,
  PermissionRequest,
  Policy,
  ScopeId,
}
import atc.platform.{OwnerOnlyFiles, PlatformPath}
import atc.platform.PlatformPath./
import atc.skills.{Skill, Skills, SkillWritePreview}

import java.nio.file.{Files, Path}
import java.util.concurrent.locks.ReentrantLock
import scala.concurrent.duration.FiniteDuration
import scala.util.Try
import scala.util.control.NonFatal

/** UI-free session runtime, permission gating, model-reload, and configuration persistence
  * helpers shared by the server ([[atc.server.AgentServer]]) and `--output json` runs ([[HeadlessRun]]). */
private[atc] object SessionCore:
  /** Thrown to end the program cleanly from setup or onboarding before a session runs. */
  final case class Exit(code: Int) extends RuntimeException(s"exit $code")

  /** System prompt used for trusted `classifiedChat` one-shot completions. */
  val ClassifiedSystemPrompt: String =
    "You are a trusted assistant handling confidential data. Answer directly and concisely."

  /** A scripted turn has nobody to answer permission pop-ups. Fail closed
    * without reading stdin unless the caller explicitly chose `--approve-all`. */
  final class SessionPrompter(
    args: Cli.Args,
    interactive: (PermissionRequest, Option[FiniteDuration]) => PermissionAnswer,
  ) extends PermissionPrompter:
    def ask(request: PermissionRequest): Decision = ask(request, None)

    override def ask(request: PermissionRequest, timeout: Option[FiniteDuration]): Decision =
      askAnswer(request, timeout).decision

    override def askAnswer(request: PermissionRequest, timeout: Option[FiniteDuration]): PermissionAnswer =
      if args.approveAll then PermissionAnswer(Decision.AllowSession)
      else if args.prompt.isDefined then
        // A script's log needs to identify the request that failed.
        val asked = (request.title :: request.rows.map((k, v) => s"$k: $v")).mkString("; ")
        throw SecurityException(
          s"non-interactive run cannot ask for permission ($asked); configure a standing grant or use --approve-all in a trusted setup"
        )
      else interactive(request, timeout)

  /** Load `-i` images for a scripted (`-p`) run; classified files require `--approve-all`. */
  def scriptedImages(args: Cli.Args, policy: Policy): List[ImageInput] =
    args.images.map: path =>
      val canonical = PlatformPath.canonical(path)
      val shown = PlatformPath.display(canonical)
      if policy.effective(ScopeId.Base, canonical).classified && !args.approveAll then
        throw IllegalArgumentException(
          s"'$shown' is marked classified by ATC policy; a non-interactive run sends it to the model only with --approve-all"
        )
      Images.fromFile(canonical, shown)

  /** Advice for making the working directory readable from the CLI. */
  val UnreadableCwdAdvice: String =
    "Run `atc --init` to give this project a config, or add a rule to ~/.atc/config.json."

  /** Prompt interactively, offering to save to the project config when `planTarget` finds a
    * writable target. If persisting fails after the user selects `AllowAlways`, report the
    * error and downgrade to `AllowSession` so the model is not told the grant was saved. */
  def askAndPersist(
    request: PermissionRequest,
    planTarget: PermissionRequest => Option[String],
    ask: (PermissionRequest, Option[String]) => PermissionAnswer,
    denyHosts: List[NetworkPattern],
    save: PermissionRequest => String,
    info: String => Unit,
    error: String => Unit,
  ): PermissionAnswer =
    val target = planTarget(request)
    val answer = ask(request, target)
    val (effectiveRequest, validatedAnswer) = (request, answer.hosts) match
      case (net: NetRequest, Some(edited)) if answer.decision.allows =>
        NetworkPattern.validateGrant(edited, denyHosts) match
          case Left(reason) =>
            error(s"Edited network pattern was rejected: $reason")
            (request, PermissionAnswer(Decision.Deny))
          case Right(patterns) =>
            val canonical = patterns.map(_.canonical)
            (NetRequest(canonical, net.reason), answer.copy(hosts = Some(canonical)))
      case _ => (request, answer.copy(hosts = None))
    if validatedAnswer.decision == Decision.AllowAlways then
      try
        info(save(effectiveRequest))
        validatedAnswer
      catch
        case NonFatal(e) =>
          error(s"The grant holds for this session but could not be saved: ${Debug.message(e)}")
          validatedAnswer.copy(decision = Decision.AllowSession)
    else validatedAnswer

  /** Non-interactive gating for project skill creation/updates: fail closed unless
    * `--approve-all` is explicitly passed in a trusted scripted setup, and never
    * return a session-wide grant. */
  def skillConfirmer(
    args: Cli.Args,
    interactive: SkillWritePreview => Decision,
  ): SkillWritePreview => Decision =
    if args.approveAll then _ => Decision.AllowOnce
    else if args.prompt.isDefined then
      preview =>
        val verb = if preview.isUpdate then "updating" else "creating"
        throw SecurityException(
          s"non-interactive run cannot approve $verb project skill '/${preview.name}' (${preview.displayDir}); " +
            "run interactively or use --approve-all in a trusted setup"
        )
    else interactive

  /** Frontend-supplied callbacks wired into [[Runtime]]. Blocking user prompts
    * (`askPermission`, `confirmSkill`, `askUser`) are automatically wrapped with
    * `sandbox.withClockPaused` by [[Runtime]]. */
  trait Frontend:
    // Blocking prompts & execution control
    def askPermission(
      request: PermissionRequest,
      target: Option[String],
      timeout: Option[FiniteDuration],
    ): PermissionAnswer = PermissionAnswer(Decision.Deny)
    def confirmSkill(preview: SkillWritePreview, timeout: Option[FiniteDuration]): Decision = Decision.Deny
    def askUser(question: String, options: List[String], multiple: Boolean): Option[String] = None
    def isInterrupted: Boolean = false

    def onError(message: String): Unit

    // Optional UI & lifecycle notifications
    def onTodosChanged(items: List[Todo]): Unit = ()
    def onTitleChanged(title: String): Unit = ()
    def onFileChanged(change: FileChange): Unit = ()
    def onAgentPrint(agentText: String, userText: String): Unit = ()
    def onCommandRunning(commandLine: String): Unit = ()
    def onCommandOutput(text: String): Unit = ()
    def onProcessStarted(id: Int, commandLine: String): Unit = ()
    def onProcessInput(id: Int, text: String): Unit = ()
    def onProcessExited(id: Int, exitCode: Int): Unit = ()
    def onMonitorMessage(id: Int, name: String, text: String): Unit = ()
    def onMonitorEvent(id: Int, text: String): Unit = ()
    def onBackgroundChanged(processes: Int, monitors: Int): Unit = ()
    def onSkillsChanged(): Unit = ()
    def onSuggestion(text: Option[String]): Unit = ()

  /** A failure in one shutdown step must not skip the remaining resources. */
  def cleanup(action: => Unit): Unit =
    try action
    catch case NonFatal(e) => Debug.trace(e)

  object Runtime:
    def open(
      args: Cli.Args,
      globalDir: Path,
      configuration: Configuration,
      agentUi: AgentUI,
      frontend: Frontend,
      warn: String => Unit,
    ): Runtime =
      val models = Models(args, configuration, globalDir)
      try Runtime(args, globalDir, models, agentUi, frontend, warn)
      catch
        case NonFatal(e) =>
          cleanup(models.close())
          throw e

  /** Session resources shared by the server and JSON runner. The sandbox keeps the
    * startup configuration even when provider or model settings are reloaded. */
  final class Runtime private (
    args: Cli.Args,
    val globalDir: Path,
    val models: Models,
    agentUi: AgentUI,
    frontend: Frontend,
    warn: String => Unit,
  ) extends AutoCloseable:
    val cwd: Path = args.cwd
    val scripted: Boolean = args.prompt.isDefined
    /** Only interactive sessions resume, checkpoint, and predict the next input. */
    val attended: Boolean = !scripted && args.client != Cli.Client.Plain
    val approveAll: Boolean = args.approveAll
    private val configuration = models.configuration
    val startupConfig: Config = configuration.settings

    private val (initialModel, modelNamed) = models.initialWithSource(warn)
    private val initialClassified = models.classified: message =>
      warn(s"$message. Classified data is not sent to any model until /classifiedmodel chooses one.")

    val projectSkillsRoot: Path = Skills.projectRoot(cwd, globalDir)
    val memoryStore: MemoryStore = MemoryStore(globalDir, projectSkillsRoot)
    private def loadSkills(): List[Skill] =
      Skills.loadAll(globalDir, Some(projectSkillsRoot), SlashCommand.reservedNames)
    @volatile private var cachedSkills = loadSkills()
    def allSkills: List[Skill] = cachedSkills
    def refreshSkills(): List[Skill] =
      val all = loadSkills()
      cachedSkills = all
      all

    private val printLock = ReentrantLock()

    val sandbox: SandboxRepl = SandboxRepl(
      startupConfig,
      policy,
      host,
      agentUi.status,
      () => frontend.isInterrupted,
      frontend.onError,
    )

    private def withClockPaused[T](body: => T): T = sandbox.withClockPaused(body)

    private def askPermission(request: PermissionRequest, timeout: Option[FiniteDuration]): PermissionAnswer =
      withClockPaused:
        askAndPersist(
          request,
          req => ProjectRules.plan(cwd, req, globalDir).map(plan => ProjectRules.displayTarget(cwd, plan.config)),
          (req, target) => frontend.askPermission(req, target, timeout),
          policy.compiledDenyHosts,
          req => ProjectRules.save(cwd, req, globalDir),
          agentUi.info,
          frontend.onError,
        )

    // The permission callback reads this policy's compiled deny list when a prompt is answered.
    lazy val policy: Policy =
      val p = Policy(
        configuration.fileRules(cwd),
        startupConfig.commands,
        startupConfig.hosts,
        SessionPrompter(args, askPermission),
        startupConfig.denyCommands,
        startupConfig.denyHosts,
        configuration.environmentRules,
        startupConfig.denyEnv,
        configuration.memoryRules,
      )
      p.mode = args.mode.orElse(startupConfig.mode.map(Mode.parse)).getOrElse(Mode.Full)
      val isPanels = args.server && args.client == Cli.Client.Panels
      if isPanels && args.autoReject.isDefined then
        throw IllegalArgumentException("Use the terminal for --auto-reject and /perms grant.")
      p.autoReject = if isPanels then None else args.autoReject.orElse(startupConfig.autoReject)
      if args.approveAll && p.autoReject.isDefined then
        throw IllegalArgumentException("--approve-all conflicts with autoReject in configuration; pick one")
      models.useMode(p.mode)
      p

    private val output: HostOutput = new HostOutput:
      override def fileChanged(change: FileChange): Unit = frontend.onFileChanged(change)
      def print(agentText: String, userText: String): Unit = printLock.withLock:
        sandbox.session.foreach(_.recordAgentPrint(agentText))
        frontend.onAgentPrint(agentText, userText)
      override def commandRunning(commandLine: String): Unit = frontend.onCommandRunning(commandLine)
      override def commandOutput(text: String): Unit = frontend.onCommandOutput(text)
      override def whileCommandRuns[T](body: => T): T = withClockPaused(body)
      override def processStarted(id: Int, commandLine: String): Unit = frontend.onProcessStarted(id, commandLine)
      override def processInput(id: Int, text: String): Unit = frontend.onProcessInput(id, text)
      override def processExited(id: Int, exitCode: Int): Unit = frontend.onProcessExited(id, exitCode)
      override def monitorMessage(id: Int, name: String, text: String): Unit =
        agent.monitorMessage(id, name, text)
        frontend.onMonitorMessage(id, name, text)
      override def monitorEvent(id: Int, text: String): Unit = frontend.onMonitorEvent(id, text)
      override def backgroundChanged(processes: Int, monitors: Int): Unit =
        frontend.onBackgroundChanged(processes, monitors)
      override def skillsChanged(): Unit =
        // JSON runs keep the skills loaded at startup for their single turn.
        if args.server then refreshSkills()
        frontend.onSkillsChanged()

    private val llm: HostLlm = new HostLlm:
      def chat(message: String): String =
        val reply = withClockPaused(agent.model.simple(None, message))
        agent.recordUsage(Agent.Chat, reply.usage)
        reply.text
      def classifiedChat(message: String): String =
        val model = agent.classifiedModel.getOrElse(
          throw RuntimeException(
            "No classified model configured: set \"classifiedModel\" to an isolated model trusted with classified data."
          )
        )
        val reply = withClockPaused(model.simple(Some(ClassifiedSystemPrompt), message))
        agent.recordUsage(Agent.ClassifiedChat, reply.usage)
        reply.text

    private val confirmSkillProposal: SkillWritePreview => Decision =
      skillConfirmer(args, preview => withClockPaused(frontend.confirmSkill(preview, policy.autoRejectTimeout)))

    private val hostUi: HostUi = new HostUi:
      // A `-p` run has nobody to ask, and its stdin may be a pipe whose data is not an answer.
      def askUser(question: String, options: List[String], multiple: Boolean): Option[String] =
        if scripted then None else withClockPaused(frontend.askUser(question, options, multiple))
      def showTodos(items: List[Todo]): Unit = frontend.onTodosChanged(items)
      def setTitle(title: String): Unit = frontend.onTitleChanged(title)
      override def confirmSkill(preview: SkillWritePreview): Decision = confirmSkillProposal(preview)

    private val gitIgnore: GitIgnore =
      if startupConfig.respectGitignore then GitIgnore(cwd, policy) else GitIgnore.Disabled

    val host: Host = Host(
      policy,
      cwd,
      output,
      llm,
      hostUi,
      gitIgnore,
      () => models.configuration.hiddenEnvironmentVariables,
      () => Skills.active(allSkills),
      () => Some(projectSkillsRoot),
      globalDir,
      SlashCommand.reservedNames,
      Some(memoryStore),
    )

    val conventions: List[(String, String)] = ProjectConventions.load(cwd, policy)

    val agent: Agent = Agent(
      startupConfig,
      AgentEnvironment.current(cwd, userPresent = !scripted),
      policy,
      agentUi,
      initialModel,
      initialClassified,
      startupConfig.instructions,
      () => host.currentTaskState,
      projectConventions = conventions,
      skills = () => Skills.active(allSkills),
      memories = () => memoryStore.promptIndex(policy),
    )

    val predictor: InputPredictor = InputPredictor(
      () => agent.model,
      () => agent.history,
      frontend.onSuggestion,
      agent.recordUsage(Agent.Prediction, _),
      enabled = startupConfig.predictInput && attended,
    )

    /** Scripted runs announce the auto-selected model after their start event. */
    def announceModel(): Unit =
      if !modelNamed then
        agentUi.info(s"Using ${models.describe(agent.model)}: no model was named with -m or in a config.")

    /** Turn failures are reported through the active frontend. Consume an interrupt
      * before returning to the session loop so it cannot cancel the next action. */
    def turnOutcome(body: => TurnOutcome, onInterrupted: => Unit = ()): TurnOutcome =
      try body
      catch
        case _: CancelledException | _: InterruptedException =>
          Thread.interrupted()
          onInterrupted
          TurnOutcome.Interrupted
        case NonFatal(e) =>
          frontend.onError(Debug.describe(e))
          Debug.trace(e)
          TurnOutcome.Failed

    /** Apply live non-sandbox settings from `/config`. */
    def applySettings(settings: Config): Unit =
      agent.config = agent.config.copy(
        autoCompactThreshold = settings.autoCompactThreshold,
        compactKeepRatio = settings.compactKeepRatio,
        apiReference = settings.apiReference,
      )
      predictor.enabled = settings.predictInput && attended
      if !predictor.enabled then predictor.invalidate()

    /** Clear history and grants only after replacing the REPL successfully. */
    def startOver(): Boolean =
      predictor.invalidate()
      val replaced = sandbox.replace("could not clear the sandbox")
      if replaced then
        agent.clear()
        host.clearTodos()
        policy.resetSession()
      replaced

    /** Replace the REPL while preserving conversation history (`/reset` and `/mode`). */
    def restartRepl(reason: String): Boolean =
      val ok = sandbox.replace("could not restart the sandbox")
      if ok then
        agent.noteSandboxRestarted(reason)
        predictor.invalidate()
      ok

    def close(): Unit =
      cleanup(predictor.invalidate())
      cleanup(sandbox.close())
      cleanup(host.killProcesses())
      cleanup(host.stopMonitors())
      cleanup(models.close())

  // ── directory readability ────────────────────────────────────────

  /** Whether `policy` currently grants read access to `cwd`. */
  def cwdReadable(policy: Policy, cwd: Path): Boolean =
    policy.effective(ScopeId.Base, PlatformPath.canonical(cwd)).canRead

  /** Whether `configuration`'s file rules grant read access to `cwd`. */
  def cwdReadableFor(configuration: Configuration, cwd: Path): Boolean =
    Policy(configuration.fileRules(cwd), Nil, Nil, _ => Decision.Deny)
      .effective(ScopeId.Base, PlatformPath.canonical(cwd)).canRead

  /** Emit a clear notice when no configuration grants read access to `cwd`. */
  def warnIfCwdUnreadable(policy: Policy, cwd: Path, hint: String, emitInfo: String => Unit): Unit =
    if !cwdReadable(policy, cwd) then
      emitInfo(
        s"No configuration grants access to ${PlatformPath.display(cwd)}, so the agent has to ask for every file. $hint"
      )

  // ── model service & config persistence ────────────────────────────

  /** The models currently referenced by the active session or merged configuration, with roles. */
  def modelsInUse(models: Models, agent: Agent): List[(ModelSpec, String)] =
    def spec(ref: String) = Try(models.catalog.find(ref)).toOption
    val settings = models.configuration.settings
    spec(agent.model.ref).map(_ -> "the agent model").toList ++
      agent.classifiedModel.flatMap(m => spec(m.ref)).map(_ -> "the classified model") ++
      settings.model.flatMap(spec).map(_ -> "the config's model") ++
      settings.classifiedModel.flatMap(spec).map(_ -> "the config's classified model")

  /** Pick up changed metadata without switching models or saving a new default. A provider
    * may temporarily omit the active model, in which case its current client stays usable. */
  def applyModelRefresh(models: Models, agent: Agent, result: ModelCatalog.RefreshResult): Unit =
    val refreshed = result.counts.collect { case (name, Some(_)) => name }.toSet
    def update(current: ChatModel, catalog: ModelCatalog): ChatModel =
      if !refreshed.contains(current.ref.takeWhile(_ != '/')) then current
      else
        Try(catalog.find(current.ref)).toOption.filter(_.modelId == current.modelId).fold(current): spec =>
          val fresh = models.client(spec)
          if (fresh ne current) && current.effort.forall(fresh.efforts.contains) then fresh.effort = current.effort
          fresh
    val next = update(agent.model, models.catalog)
    if next ne agent.model then agent.model = next
    agent.classifiedModel = agent.classifiedModel.map(update(_, models.grantingCatalog))

  /** Reload `models` from disk and update `agent.model` and `agent.classifiedModel` when
    * a model's transport changed or its alias was renamed. */
  def reloadModels(models: Models, agent: Agent): Unit =
    models.reload(keepAlive = agent.model :: agent.classifiedModel.toList)
    def moved(m: ChatModel, catalog: ModelCatalog): ChatModel =
      val target = Try(catalog.find(m.ref)).toOption.orElse:
        val provider = m.ref.takeWhile(_ != '/')
        catalog.configured.find(s => s.provider == provider && s.modelId == m.modelId)
      target.fold(m): spec =>
        val fresh = models.client(spec)
        if fresh ne m then m.effort.filter(fresh.efforts.contains).foreach(level => fresh.effort = Some(level))
        fresh
    val nextAgent = moved(agent.model, models.catalog)
    if nextAgent ne agent.model then
      agent.model = nextAgent
      models.rememberLast(nextAgent.ref)
    agent.classifiedModel = agent.classifiedModel.map(moved(_, models.grantingCatalog))
    models.pruneRetired(agent.model :: agent.classifiedModel.toList)

  /** Group provider `edits` by target config file (`into` when specified, else [[ProviderEdits.files]]). */
  def providerEditFiles(
    layers: List[ConfigLayer],
    edits: List[ProviderEdits.Edit],
    globalPath: Path,
    into: Option[Path] = None,
  ): Map[Path, List[ProviderEdits.Edit]] =
    edits.flatMap(e => into.fold(ProviderEdits.files(layers, e, globalPath))(List(_)).map(_ -> e))
      .groupMap(_._1)(_._2)

  /** Apply provider `edits` atomically across their owning config files and run `afterWrite`
    * (which validates/reloads the configuration so any failure rolls back all file edits). */
  def applyProviderEdits[A](
    cwd: Path,
    globalDir: Path,
    layers: List[ConfigLayer],
    edits: List[ProviderEdits.Edit],
    into: Option[Path] = None,
  )(afterWrite: List[Path] => A): A =
    val files = providerEditFiles(layers, edits, globalDir / "config.json", into)
    val paths = files.keys.toList
    def write(): Unit =
      files.foreach: (path, es) =>
        Config.editFile(path): text =>
          es.foldLeft(text)((t, e) => ObjectText.withMember(t, e.path, e.value, path.toString))
    ConfigEdits.editConfigs(cwd, globalDir, paths)(write())(afterWrite(paths))

  /** Bind `binding` (`(variable, value)`) in `keysPath` for the duration of `body`; if `body`
    * returns `Left` or throws a non-fatal exception, restore `keysPath` to its exact prior bytes
    * (or delete it if it did not exist before). */
  def withBoundKey[A](
    keysPath: Path,
    binding: Option[(String, String)],
    onRestoreError: Throwable => Unit = Debug.trace,
  )(body: => Either[String, A]): Either[String, A] =
    binding match
      case None => body
      case Some((name, value)) =>
        val previous: Option[(Path, Array[Byte])] =
          if Files.exists(keysPath) then
            val real = keysPath.toRealPath().nn
            Some(real -> Files.readAllBytes(real).nn)
          else None
        def rollback(): Unit =
          try
            previous match
              case Some((real, bytes)) => OwnerOnlyFiles.replace(real, bytes, keepPermissions = false)
              case None => Files.deleteIfExists(keysPath)
          catch case NonFatal(err) => onRestoreError(err)
        KeyBindings.bind(keysPath, name, value)
        val result =
          try body
          catch
            case NonFatal(e) =>
              rollback()
              throw e
        if result.isLeft then rollback()
        result
