package atc

import atc.agent.{Agent, AgentEnvironment, AgentUI, InputPredictor}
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
  ProviderEdits,
}
import atc.host.{FileChange, Host, HostLlm, HostOutput, HostUi}
import atc.lib.Todo
import atc.llm.{ChatModel, ImageInput, Images}
import atc.memory.MemoryStore
import atc.perms.{
  Decision,
  GitIgnore,
  Mode,
  NetRequest,
  PermissionAnswer,
  PermissionPrompter,
  PermissionRequest,
  Policy,
  ScopeId,
}
import atc.platform.{OwnerOnlyFiles, PlatformPath}
import atc.platform.PlatformPath./
import atc.skills.{Skill, SkillWritePreview}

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
  def permissionPrompter(
    args: Cli.Args,
    interactive: PermissionRequest => Decision,
  ): PermissionPrompter =
    permissionPrompter(args, (req, _) => interactive(req))

  /** As [[permissionPrompter]], forwarding the policy's active auto-reject timeout to
    * interactive prompts. */
  def permissionPrompter(
    args: Cli.Args,
    interactive: (PermissionRequest, Option[FiniteDuration]) => Decision,
  ): PermissionPrompter =
    if args.approveAll then _ => Decision.AllowSession
    else if args.prompt.isDefined then
      request =>
        // The message is all a script's log holds of the refusal: it names what was asked for.
        val asked = (request.title :: request.rows.map((k, v) => s"$k: $v")).mkString("; ")
        throw SecurityException(
          s"non-interactive run cannot ask for permission ($asked); configure a standing grant or use --approve-all in a trusted setup"
        )
    else
      new PermissionPrompter:
        def ask(request: PermissionRequest): Decision = interactive(request, None)
        override def ask(request: PermissionRequest, timeout: Option[FiniteDuration]): Decision =
          interactive(request, timeout)

  /** As [[permissionPrompter]], returning a [[PermissionAnswer]] so interactive clients may
    * narrow/edit network URL patterns before approving. */
  def permissionPrompterAnswer(
    args: Cli.Args,
    interactive: (PermissionRequest, Option[FiniteDuration]) => PermissionAnswer,
  ): PermissionPrompter =
    if args.approveAll || args.prompt.isDefined then permissionPrompter(args, (_, _) => Decision.Deny)
    else
      new PermissionPrompter:
        def ask(request: PermissionRequest): Decision = interactive(request, None).decision
        override def ask(request: PermissionRequest, timeout: Option[FiniteDuration]): Decision =
          interactive(request, timeout).decision
        override def askAnswer(request: PermissionRequest, timeout: Option[FiniteDuration]): PermissionAnswer =
          interactive(request, timeout)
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

  /** Notice naming the auto-selected model in a scripted run when no model was configured. */
  def unnamedModelNote(models: Models, agent: Agent): String =
    s"Using ${models.describe(agent.model)}: no model was named with -m or in a config."

  /** Prompt interactively, offering to save to the project config when `planTarget` finds a
    * writable target. If persisting fails after the user selects `AllowAlways`, report the
    * error and downgrade to `AllowSession` so the model is not told the grant was saved. */
  def askAndPersist(
    request: PermissionRequest,
    planTarget: PermissionRequest => Option[String],
    ask: (PermissionRequest, Option[String]) => Decision,
    save: PermissionRequest => String,
    info: String => Unit,
    error: String => Unit,
  ): Decision =
    askAndPersistAnswer(
      request,
      planTarget,
      (req, target) => PermissionAnswer(ask(req, target)),
      Right(_),
      save,
      info,
      error,
    ).decision

  /** As [[askAndPersist]], validating user-edited network URL patterns before saving or returning. */
  def askAndPersistAnswer(
    request: PermissionRequest,
    planTarget: PermissionRequest => Option[String],
    ask: (PermissionRequest, Option[String]) => PermissionAnswer,
    validateEditedHosts: List[String] => Either[String, List[String]],
    save: PermissionRequest => String,
    info: String => Unit,
    error: String => Unit,
  ): PermissionAnswer =
    val target = planTarget(request)
    val answer = ask(request, target)
    val isAllow =
      answer.decision == Decision.AllowOnce ||
        answer.decision == Decision.AllowSession ||
        answer.decision == Decision.AllowAlways
    val (effectiveRequest, validatedAnswer) = (request, answer.hosts) match
      case (net: NetRequest, Some(edited)) if isAllow =>
        validateEditedHosts(edited) match
          case Left(reason) =>
            error(s"Edited network pattern was rejected: $reason")
            (request, PermissionAnswer(Decision.Deny))
          case Right(canonical) =>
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
    def askPermission(request: PermissionRequest, timeout: Option[FiniteDuration] = None): Decision
    def askPermissionAnswer(request: PermissionRequest, timeout: Option[FiniteDuration] = None): PermissionAnswer =
      PermissionAnswer(askPermission(request, timeout))
    def confirmSkill(preview: SkillWritePreview, timeout: Option[FiniteDuration] = None): Decision
    def askUser(question: String, options: List[String], multiple: Boolean): Option[String]
    def isInterrupted: Boolean
    def skills(): List[Skill]

    // Optional UI & lifecycle notifications
    def onSandboxStatus(text: String): Unit = ()
    def onSandboxError(message: String): Unit = ()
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

  /** Shared runtime bundle (`policy`, `host`, `sandbox`, `agent`, `predictor`) wired once for
    * [[atc.server.AgentServer]] and [[HeadlessRun]]. */
  final class Runtime(
    args: Cli.Args,
    cwd: Path,
    globalDir: Path,
    configuration: Configuration,
    models: Models,
    initialModel: ChatModel,
    initialClassified: Option[ChatModel],
    agentUi: AgentUI,
    userPresent: Boolean,
    canPredict: Boolean,
    projectSkillsRoot: Path,
    memoryStore: MemoryStore,
    frontend: Frontend,
  ):
    private val config: Config = configuration.settings
    private val printLock = ReentrantLock()

    val sandbox: SandboxRepl = SandboxRepl(
      config,
      policy,
      host,
      frontend.onSandboxStatus,
      () => frontend.isInterrupted,
      frontend.onSandboxError,
    )

    private def withClockPaused[T](body: => T): T = sandbox.withClockPaused(body)

    val policy: Policy =
      val p = Policy(
        configuration.fileRules(cwd),
        config.commands,
        config.hosts,
        permissionPrompterAnswer(args, (req, timeout) => withClockPaused(frontend.askPermissionAnswer(req, timeout))),
        config.denyCommands,
        config.denyHosts,
        configuration.environmentRules,
        config.denyEnv,
        configuration.memoryRules,
      )
      p.mode = args.mode.orElse(config.mode.map(Mode.parse)).getOrElse(Mode.Full)
      val isPanels = args.server && args.client == Cli.Client.Panels
      if isPanels && args.autoReject.isDefined then
        throw IllegalArgumentException("Use the terminal for --auto-reject and /perms grant.")
      p.autoReject = if isPanels then None else args.autoReject.orElse(config.autoReject)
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
      override def skillsChanged(): Unit = frontend.onSkillsChanged()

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
        if !userPresent then None else withClockPaused(frontend.askUser(question, options, multiple))
      def showTodos(items: List[Todo]): Unit = frontend.onTodosChanged(items)
      def setTitle(title: String): Unit = frontend.onTitleChanged(title)
      override def confirmSkill(preview: SkillWritePreview): Decision = confirmSkillProposal(preview)

    private val gitIgnore: GitIgnore = if config.respectGitignore then GitIgnore(cwd, policy) else GitIgnore.Disabled

    val host: Host = Host(
      policy,
      cwd,
      output,
      llm,
      hostUi,
      gitIgnore,
      () => models.configuration.hiddenEnvironmentVariables,
      () => frontend.skills(),
      () => Some(projectSkillsRoot),
      globalDir,
      SlashCommand.reservedNames,
      Some(memoryStore),
    )

    val conventions: List[(String, String)] = ProjectConventions.load(cwd, policy)

    val agent: Agent = Agent(
      config,
      AgentEnvironment.current(cwd, userPresent = userPresent),
      policy,
      agentUi,
      initialModel,
      initialClassified,
      config.instructions,
      () => host.currentTaskState,
      projectConventions = conventions,
      skills = () => frontend.skills(),
      memories = () => memoryStore.promptIndex(policy),
    )

    val predictor: InputPredictor = InputPredictor(
      () => agent.model,
      () => agent.history,
      frontend.onSuggestion,
      agent.recordUsage(Agent.Prediction, _),
      enabled = config.predictInput && canPredict,
    )

  /** Apply live non-sandbox `/config` setting changes to `agent` and `predictor`. */
  def applyRuntimeSettings(agent: Agent, predictor: InputPredictor, settings: Config, canPredict: Boolean): Unit =
    agent.config = agent.config.copy(
      autoCompactThreshold = settings.autoCompactThreshold,
      compactKeepRatio = settings.compactKeepRatio,
      apiReference = settings.apiReference,
    )
    predictor.enabled = settings.predictInput && canPredict
    if !predictor.enabled then predictor.invalidate()

  // ── directory readability & session lifecycle ─────────────────────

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

  /** Clear conversation, task notes/TODOs, session grants, and REPL state (`/new` and `/resume`). */
  def startOver(
    predictor: InputPredictor,
    sandbox: SandboxRepl,
    agent: Agent,
    host: Host,
    policy: Policy,
    afterReset: () => Unit = () => (),
  ): Boolean =
    predictor.invalidate()
    val replaced = sandbox.replace("could not clear the sandbox")
    if replaced then
      agent.clear()
      host.clearTodos()
      policy.resetSession()
      afterReset()
    replaced

  /** Replace the REPL while preserving conversation history (`/reset` and `/mode`). */
  def restartRepl(
    sandbox: SandboxRepl,
    agent: Agent,
    predictor: InputPredictor,
    reason: String,
  ): Boolean =
    val ok = sandbox.replace("could not restart the sandbox")
    if ok then
      agent.noteSandboxRestarted(reason)
      predictor.invalidate()
    ok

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
    models.reload()
    def moved(m: ChatModel, catalog: ModelCatalog): ChatModel =
      Try(catalog.find(m.ref)).toOption match
        case Some(spec) =>
          val fresh = models.client(spec)
          if fresh ne m then
            fresh.effort = m.effort.filter(fresh.efforts.contains).orElse(fresh.effort)
          fresh
        case None =>
          val provider = m.ref.takeWhile(_ != '/')
          catalog.configured.find(s => s.provider == provider && s.modelId == m.modelId).fold(m): spec =>
            val renamed = models.client(spec)
            renamed.effort = m.effort.filter(renamed.efforts.contains).orElse(renamed.effort)
            renamed
    val nextAgent = moved(agent.model, models.catalog)
    if nextAgent ne agent.model then
      agent.model = nextAgent
      models.rememberLast(nextAgent.ref)
    agent.classifiedModel = agent.classifiedModel.map(moved(_, models.grantingCatalog))

  /** Atomically apply top-level JSON updates to `path`, invoke `onReload` so callers refresh
    * every dependent catalog/cache, and return the override-aware saved note. */
  def persistTopLevel(
    cwd: Path,
    globalDir: Path,
    path: Path,
    updates: List[(String, Option[ujson.Value])],
    reportKey: String,
    onReload: () => Unit,
    configuration: () => Configuration,
    onError: String => Unit,
  ): String =
    def write(): Unit =
      Config.editFile(path): text =>
        updates.foldLeft(text):
          case (current, (key, Some(v))) =>
            ObjectText.withTopLevel(current, key, v, after = List("model"), where = path.toString)
          case (current, (key, None)) =>
            ObjectText.withMember(current, List(key), None, path.toString)
    try
      ConfigEdits.editConfigs(cwd, globalDir, List(path))(write()):
        onReload()
        ConfigEdits.saved(configuration(), cwd, reportKey, path)
    catch
      case NonFatal(e) =>
        onError(s"could not save the choice to ${ConfigEdits.display(cwd, path)}: ${Debug.message(e)}")
        ""

  /** Persist top-level model/effort settings to `cwd/.atc/config.json` when present and distinct
    * from the global config in `globalDir`. Always invokes `onReload` so caches stay consistent. */
  def rememberProjectSettings(
    cwd: Path,
    globalDir: Path,
    updates: List[(String, Option[ujson.Value])],
    reportKey: String,
    onReload: () => Unit,
    configuration: () => Configuration,
    onError: String => Unit,
  ): String =
    val path = Config.projectPath(cwd)
    val globalPath = globalDir / "config.json"
    if !Files.isRegularFile(path) || Config.samePath(path, globalPath) then ""
    else persistTopLevel(cwd, globalDir, path, updates, reportKey, onReload, configuration, onError)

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
